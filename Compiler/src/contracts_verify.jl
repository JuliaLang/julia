# This file is a part of Julia. License is MIT: https://julialang.org/license

# Stage 1 Native Julia `IRCode` Verifier & Phase 0 Read-Only `@inbounds` Auditor.
# Included inside `module ContractsVerifier` under `Compiler` (alongside `TrimVerifier`).
# NOTE: During bootstrap this file is loaded during `Compiler.load_irshow!()` BEFORE
# `Base.Experimental.Contracts` is defined, so `Base.Experimental.Contracts` is
# resolved dynamically via `_contracts_mod()` inside functions rather than at top-level.

using Base
using ..Compiler: IRCode, CFG, BasicBlock, SSAValue, Argument, PhiNode, PiNode,
                  GotoNode, GotoIfNot, ReturnNode, EnterNode, QuoteNode,
                  Effects, ALWAYS_TRUE, ALWAYS_FALSE, NOUB_IF_NOINBOUNDS,
                  IR_FLAG_INBOUNDS, IR_FLAG_EFFECT_FREE, IR_FLAG_NOTHROW,
                  has_flag, block_for_inst, argextype, singleton_type, widenconst,
                  get_ci_mi, decode_effects, construct_domtree, dominates,
                  DFSTree, DFS!, stmt_effect_flags,
                  NativeInterpreter, AbstractInterpreter,
                  CachedMethodTable, InternalMethodTable, InferenceCache,
                  InferenceParams, OptimizationParams, CallInfo, hasgenerator,
                  may_invoke_generator, is_stmt_inline, userefs
using ..Compiler: Compiler as CC
using ..IRShow: buildLineInfoNode

@inline _contracts_mod() = Base.Experimental.Contracts

# Shared trusted-contract lookup:
# - Foreign `@axiom`s (root module != target method's root module) are NEVER trusted.
# - Foreign `@contract`s are ignored in `for_codegen` mode.
function _trusted_contract_of(m::Method; world::UInt=Base.get_world_counter(), for_codegen::Bool=false)
    isdefined(Base.Experimental, :Contracts) || return nothing
    cmeta = _contracts_mod().contract_of(m; world=world)
    cmeta === nothing && return nothing
    if (cmeta.is_axiom || for_codegen) && Base.moduleroot(cmeta.mod) !== Base.moduleroot(m.module)
        return nothing
    end
    return cmeta
end

struct _VerifyCacheOwner end

struct _VerifyInterpreter <: AbstractInterpreter
    world::UInt
    method_table::CachedMethodTable{InternalMethodTable}
    inf_cache::InferenceCache
    inf_params::InferenceParams
    opt_params::OptimizationParams
end

function _VerifyInterpreter(world::UInt = Base.get_world_counter())
    curr_max_world = Base.get_world_counter()
    if world == typemax(UInt)
        world = curr_max_world
    end
    mt = CachedMethodTable(InternalMethodTable(world))
    return _VerifyInterpreter(world, mt, InferenceCache(), InferenceParams(), OptimizationParams())
end

CC.InferenceParams(interp::_VerifyInterpreter) = interp.inf_params
CC.OptimizationParams(interp::_VerifyInterpreter) = interp.opt_params
CC.get_inference_world(interp::_VerifyInterpreter) = interp.world
CC.get_inference_cache(interp::_VerifyInterpreter) = interp.inf_cache
CC.cache_owner(::_VerifyInterpreter) = _VerifyCacheOwner()
CC.method_table(interp::_VerifyInterpreter) = interp.method_table
CC.may_discard_trees(::_VerifyInterpreter) = false

# Treat `@axiom` methods as modular `:invoke` boundaries during static `verify` so
# ground-truth Base mutators (`Base._push!`, `Base.pop!`, `Base.empty!`, etc.) are
# consumed via their `@axiom` specs instead of exposing internal `@inbounds` loops.
function CC.src_inlining_policy(interp::_VerifyInterpreter, mi::Core.MethodInstance,
                                @nospecialize(src), @nospecialize(info::CallInfo), stmt_flag::UInt32)
    if mi.def isa Method
        if hasgenerator(mi) && !may_invoke_generator(mi)
            return false
        end
        if isdefined(Base.Experimental, :Contracts) && !is_stmt_inline(stmt_flag)
            cmeta = _contracts_mod().contract_of(mi.def::Method; world=interp.world)
            if cmeta !== nothing && cmeta.is_axiom
                return false
            end
        end
    end
    return CC.src_inlining_policy(interp, src, info, stmt_flag)
end

function _get_ircode(@nospecialize(f), @nospecialize(argtypes::Tuple);
                     optimize_until::Union{Int, String, Nothing}=nothing,
                     world::UInt=Base.get_world_counter())
    return Base.code_ircode(f, argtypes; interp=_VerifyInterpreter(world), optimize_until=optimize_until)
end

function _get_effects(@nospecialize(f), @nospecialize(argtypes::Tuple))
    return Base.infer_effects(f, argtypes; interp=NativeInterpreter())
end

# ============================================================================
# 1. Report & Diagnostic Types
# ============================================================================

struct LostFact
    fact_desc::String
    established_line::Int
    lost_line::Int
    reason::String
end

"""
    AuditSite

Diagnostic record for a single `@inbounds`-elided bounds check, propagated
`@boundscheck`, or uninlined `IR_FLAG_INBOUNDS` call site.

`status` is one of:
- `:proved`              — bounds check is statically discharged by Stage 1 solver
- `:needs_precondition`  — unproved, with a concrete suggested `@requires` clause
- `:unproved`            — unproved (with fact-loss provenance if a fact was invalidated)
- `:skipped`             — skipped in v1 (floating-point/NaN, closure, or non-vector target)
"""
struct AuditSite
    kind::Symbol              # :boundscheck_false | :boundscheck_propagate | :inbounds_call
    status::Symbol            # :proved | :needs_precondition | :unproved | :skipped
    stmt_idx::Int
    file::Symbol
    line::Int
    need_desc::String
    suggestion::String
    provenance::Vector{String}
end

struct AuditReport
    func_name::Symbol
    method::Union{Method, Nothing}
    argtypes::Tuple
    sites::Vector{AuditSite}
    warnings::Vector{String}
    inference_ok::Bool
end

struct VerificationObligation
    kind::Symbol              # :boundscheck | :inbounds_call | :callee_requires | :ensures | :inference | :rcjulia
    status::Symbol            # :proved | :needs_precondition | :failed | :skipped | :trusted
    stmt_idx::Int
    file::Symbol
    line::Int
    need_desc::String
    suggestion::String
    provenance::Vector{String}
end

struct VerificationReport
    func_name::Symbol
    method::Union{Method, Nothing}
    argtypes::Tuple
    obligations::Vector{VerificationObligation}
    warnings::Vector{String}
    rcjulia_ok::Bool
end

function Base.show(io::IO, r::AuditReport)
    n_proved = count(s -> s.status === :proved, r.sites)
    n_needs  = count(s -> s.status === :needs_precondition, r.sites)
    n_unp    = count(s -> s.status === :unproved, r.sites)
    n_skip   = count(s -> s.status === :skipped, r.sites)
    println(io, "AuditReport for ", r.func_name, r.argtypes,
            " — ", length(r.sites), " site(s): ",
            n_proved, " proved, ", n_needs, " needs precondition, ",
            n_unp, " unproved, ", n_skip, " skipped")
    for s in r.sites
        tag, color = s.status === :proved             ? ("PROVED", :green) :
                     s.status === :needs_precondition ? ("NEEDS ", :yellow) :
                     s.status === :skipped            ? ("SKIP  ", :cyan) :
                                                        ("FAILED", :red)
        print(io, "  ")
        printstyled(io, tag; bold=true, color=color)
        println(io, "  ", s.file, ":", s.line, "  (", s.kind, " %", s.stmt_idx, ")  needs ", s.need_desc)
        if !isempty(s.suggestion)
            printstyled(io, "          suggest: "; color=:yellow)
            println(io, s.suggestion)
        end
        for p in s.provenance
            println(io, "          ", p)
        end
    end
    for w in r.warnings
        printstyled(io, "  NOTE    "; color=:light_black)
        println(io, w)
    end
end

function Base.show(io::IO, r::VerificationReport)
    n_proved = count(o -> o.status === :proved, r.obligations)
    n_needs  = count(o -> o.status === :needs_precondition, r.obligations)
    n_failed = count(o -> o.status === :failed, r.obligations)
    n_skip   = count(o -> o.status === :skipped, r.obligations)
    n_trust  = count(o -> o.status === :trusted, r.obligations)
    trust_str = n_trust > 0 ? ", $n_trust trusted" : ""
    println(io, "VerificationReport for ", r.func_name, r.argtypes,
            " — ", length(r.obligations), " obligation(s): ",
            n_proved, " proved, ", n_needs, " needs precondition, ",
            n_failed, " failed, ", n_skip, " skipped", trust_str)
    for o in r.obligations
        tag, color = o.status === :proved             ? ("PROVED", :green) :
                     o.status === :needs_precondition ? ("NEEDS ", :yellow) :
                     o.status === :skipped            ? ("SKIP  ", :cyan) :
                     o.status === :trusted            ? ("TRUST ", :magenta) :
                                                        ("FAILED", :red)
        print(io, "  ")
        printstyled(io, tag; bold=true, color=color)
        println(io, "  ", o.file, ":", o.line, "  (", o.kind, " %", o.stmt_idx, ")  needs ", o.need_desc)
        if !isempty(o.suggestion)
            printstyled(io, "          suggest: "; color=:yellow)
            println(io, o.suggestion)
        end
        for p in o.provenance
            println(io, "          ", p)
        end
    end
    for w in r.warnings
        printstyled(io, "  NOTE    "; color=:light_black)
        println(io, w)
    end
end

# ============================================================================
# 2. RCJulia Per-Specialization Conformance Checker
# ============================================================================

function _is_finite_quantifier_container(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    return t <: Array || t <: GenericMemory || t <: UnitRange
end

function _is_recognized_terminating_quantifier(st, ir::IRCode, @nospecialize(callee))
    args = _call_args(st)
    if callee === Base.checkbounds
        return length(args) >= 3 &&
               _is_finite_quantifier_container(ir, args[2]) &&
               (_is_finite_quantifier_container(ir, args[3]) ||
                (try widenconst(argextype(args[3], ir)) catch; Any end) <: Integer)
    elseif callee === Base.all || callee === Base.any
        if length(args) == 1
            return _is_finite_quantifier_container(ir, args[1])
        elseif length(args) == 2 && _is_finite_quantifier_container(ir, args[2])
            f_arg = try singleton_type(argextype(args[1], ir)) catch; nothing end
            f_arg === nothing && return false
            elT = try eltype(widenconst(argextype(args[2], ir))) catch; Any end
            elT === Any && return false
            peff = try _get_effects(f_arg, (elT,)) catch; return false end
            return peff.terminates
        end
    end
    return false
end

"""
    check_rcjulia(f, argtypes::Tuple) -> NamedTuple{(:ok, :reasons), Tuple{Bool, Vector{String}}}

Check whether the specialization `(f, argtypes)` conforms to the RCJulia static
specification subset (read-only, terminating, no task state, no runtime calls,
no `@ccall`/`foreigncall`). Recognizes finite-container `Base.checkbounds(Bool, A, I)`
and `Base.all`/`Base.any` over concrete `Array`/`Memory` containers with terminating
element predicates as terminating primitives.
"""
function check_rcjulia(@nospecialize(f), @nospecialize(argtypes::Tuple))
    reasons = String[]
    eff = try
        _get_effects(f, argtypes)
    catch
        return (ok=false, reasons=["effect inference failed for specialization"])
    end
    if eff.effect_free !== ALWAYS_TRUE
        push!(reasons, "not provably effect-free (effect_free=$(eff.effect_free))")
    end
    if !eff.notaskstate
        push!(reasons, "depends on task state")
    end
    if !eff.nortcall
        push!(reasons, "contains runtime calls")
    end
    # Check IR for raw `:foreigncall` / `:cfunction`, and recognize finite-container
    # `checkbounds(Bool, Array, Array{<:Integer})` / `all` / `any` as structurally terminating!
    # SOUNDNESS: Inspect BOTH `:call` AND `:invoke` (and reject loops directly in the predicate CFG)
    # so `checkbounds(Bool, x, y) && nonterminating_invoked_fn(x)` cannot bypass `!eff.terminates`!
    irs = try
        _get_ircode(f, argtypes; optimize_until="CC: COMPACT_1")
    catch
        Any[]
    end
    only_recognized_terminating = false
    if !isempty(irs) && irs[1].first isa IRCode
        ir = irs[1].first::IRCode
        has_foreign = false
        has_unrecognized_call = !isempty(_find_natural_loops(ir))
        has_recognized_quant = false
        for i in 1:length(ir.stmts)
            st = ir.stmts.stmt[i]
            if Meta.isexpr(st, :foreigncall) || Meta.isexpr(st, :cfunction)
                has_foreign = true
                push!(reasons, "contains foreigncall/cfunction at %$i")
                break
            end
            callee = _resolve_callee(st, ir)
            if (Meta.isexpr(st, :call) || Meta.isexpr(st, :invoke)) &&
               _is_recognized_terminating_quantifier(st, ir, callee)
                has_recognized_quant = true
            elseif Meta.isexpr(st, :invoke)
                if !isempty(st.args) && st.args[1] isa Core.CodeInstance
                    ieff = decode_effects((st.args[1]::Core.CodeInstance).ipo_purity_bits)
                    ieff.terminates || (has_unrecognized_call = true)
                else
                    has_unrecognized_call = true
                end
            elseif Meta.isexpr(st, :call) && !(callee isa Core.Builtin || callee isa Core.IntrinsicFunction ||
                    callee === Base.mightalias || callee === Base.length || callee === Base.isempty ||
                    callee === Base.:(<=) || callee === Base.:(<) || callee === Base.:(>=) ||
                    callee === Base.:(>) || callee === Base.:(==) || callee === Base.:(!=) ||
                    callee === Base.:(!) || callee === Base.:(+) || callee === Base.:(-))
                has_unrecognized_call = true
            end
        end
        if !has_foreign && has_recognized_quant && !has_unrecognized_call
            only_recognized_terminating = true
        end
    end
    if !eff.terminates && !only_recognized_terminating
        push!(reasons, "not provably terminating")
    end
    return (ok=isempty(reasons), reasons=reasons)
end

# ============================================================================
# 3. Symbolic Terms, Type/Field-Split Heap & Stage 1 Abstract Domain
# ============================================================================

abstract type AbstractTerm end

struct ConstTerm <: AbstractTerm
    val::Int64
end

struct ArgTerm <: AbstractTerm
    id::Int           # 1-based Julia Argument index (2 = first user arg)
end

struct SSATerm <: AbstractTerm
    id::Int
end

# Separate SSA namespace strictly for `@requires` / `@ensures` predicate IR (prevents SSA ID leaks!)
struct PredSSATerm <: AbstractTerm
    id::Int
end

# Return-value placeholder term used in `@ensures` predicate summaries
struct RetTerm <: AbstractTerm end

# Entry-state snapshot term (evaluated at entry `h_size = 0`, never shifted to post-call `h_size`!)
struct EntryTerm <: AbstractTerm
    inner::AbstractTerm
end

# Versioned 1-D structural length term: strictly for `Vector` (`Array{T,1}`) or `GenericMemory`
struct LenTerm <: AbstractTerm
    arr::AbstractTerm
    h_size::Int
end

# Versioned N-D structural dimension term: `size(A, dim)` for N-D `Array`
struct DimTerm <: AbstractTerm
    arr::AbstractTerm
    dim::Int
    h_size::Int
end

# Versioned bounded-element invariant: `∀ k, lo <= arr[k] <= hi`
struct ElemBound
    lo::AbstractTerm
    hi::AbstractTerm
    h_size::Int
    h_data::Int
    elem_type::Any
    established_line::Int
    desc::String
end

"""
    FactState

Stage 1 native abstract state combining:
1. Integer intervals (`lo <= t <= hi`) with exact `Int64` overflow awareness,
2. Difference bounds (`a - b <= c`) over symbolic terms,
3. Bounded-element array facts (`∀ k, lo <= arr[k] <= hi`),
4. Type- & field-split versioned heap (`h_size` vs `h_data[T]`) + `!mightalias` pairs,
5. Edge-sensitive boolean & integer merge `PhiNode` tracking,
6. Fact-loss provenance log for actionable diagnostics.
"""
# Runtime-enforced upper bounds:
# - `GenericMemory` / `Vector` length (`src/genericmemory.c`: `nel < MAXINTVAL - 1`): `typemax - 2`.
# - Individual dimensions of N>=2 arrays (`Core.checked_dims` rejects `>= typemax(Int)` when
#   another dimension is 0, allowing `typemax - 1`).
const _MAX_ARRAY_LEN = typemax(Int64) - Int64(2)
const _MAX_DIM       = typemax(Int64) - Int64(1)

mutable struct FactState
    aliases::Dict{AbstractTerm, AbstractTerm}
    intervals::Dict{AbstractTerm, Tuple{Int64, Int64}}
    diffs::Dict{Tuple{AbstractTerm, AbstractTerm}, Int64}   # (a, b) => c means a - b <= c
    elem_bounds::Dict{AbstractTerm, ElemBound}
    non_aliasing::Set{Tuple{AbstractTerm, AbstractTerm}}
    not_egal::Set{Tuple{AbstractTerm, AbstractTerm}}      # object-identity `a !== b` on Arrays/Memory (immutable across resizes)
    h_size::Int
    h_data::Dict{Any, Int}
    h_data_any::Int
    lost_facts::Vector{LostFact}
    # Map SSA `MemoryRef` -> `(owning Array/Memory term, h_size when loaded, 1-based slot index or nothing)`
    memref_owner::Dict{AbstractTerm, Tuple{AbstractTerm, Int, Union{AbstractTerm, Nothing}}}
    # Map SSA `size_tuple` -> `(owning_arr, is_1d_vector, h_size_at_load)` (prevents stale `:size`!)
    size_tuple_info::Dict{AbstractTerm, Tuple{AbstractTerm, Bool, Int}}
    # Map SSA `Core.tuple(n)` -> `n` (for `%new(Vector, ref, tuple(n))` allocation length tracking!)
    tuple1_elem::Dict{AbstractTerm, AbstractTerm}
    # Boolean expressions for path-sensitivity (with captured heap versions where needed)
    bool_exprs::Dict{Int, Any}
    # Edge-sensitive `Bool` merge `PhiNode`s: `phi_id => Vector{Tuple{Bool, FactState}}`
    bool_phi_branches::Dict{Int, Vector{Tuple{Bool, FactState}}}
    # Edge-sensitive `Int64` merge `PhiNode`s: `phi_id => Vector{Tuple{AbstractTerm, FactState}}`
    int_phi_branches::Dict{Int, Vector{Tuple{AbstractTerm, FactState}}}
    # Optional argument display names (Argument(id) => Symbol)
    arg_names::Dict{Int, Symbol}
    # Provenance notes for established facts
    established_notes::Dict{AbstractTerm, String}
    # 2-variable sum upper bounds: `(a, b) => (u, c)` means `a + b <= u + c` in Z
    sum_upper::Dict{Tuple{AbstractTerm, AbstractTerm}, Tuple{AbstractTerm, Int64}}
    # 2-variable sum lower bounds: `(a, b, e1, e2)` means `a + b >= e1 + e2` in Z
    sum_lower::Vector{Tuple{AbstractTerm, AbstractTerm, AbstractTerm, AbstractTerm}}
    # Exact no-overflow sum decomposition: `t => (x, y, off)` means `t == x + y + off` in Z
    add_decomp::Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm, Int64}}
    # Unsigned difference `d = sub_int(hi, lo)` with `lo <= hi`: `UInt64(d) == hi - lo >= 0`
    unsigned_diff::Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}
    # Non-negative sum `s = add_int(a, b)` with `a >= 0, b >= 0`: `UInt64(s) == a + b`
    nonneg_sum::Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}
    # Halved unsigned difference `h = (hi - lo) >>> 1` with `lo <= hi`: `0 <= h && 2*h <= hi - lo`
    half_diff::Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}
    # Midpoint upper bound `m => (u1, u2)` means `2 * m <= u1 + u2` in Z
    midpoint_upper::Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}
end

function FactState(arg_names::Dict{Int, Symbol}=Dict{Int, Symbol}())
    return FactState(
        Dict{AbstractTerm, AbstractTerm}(),
        Dict{AbstractTerm, Tuple{Int64, Int64}}(),
        Dict{Tuple{AbstractTerm, AbstractTerm}, Int64}(),
        Dict{AbstractTerm, ElemBound}(),
        Set{Tuple{AbstractTerm, AbstractTerm}}(),
        Set{Tuple{AbstractTerm, AbstractTerm}}(),
        0,
        Dict{Any, Int}(),
        0,
        LostFact[],
        Dict{AbstractTerm, Tuple{AbstractTerm, Int, Union{AbstractTerm, Nothing}}}(),
        Dict{AbstractTerm, Tuple{AbstractTerm, Bool, Int}}(),
        Dict{AbstractTerm, AbstractTerm}(),
        Dict{Int, Any}(),
        Dict{Int, Vector{Tuple{Bool, FactState}}}(),
        Dict{Int, Vector{Tuple{AbstractTerm, FactState}}}(),
        arg_names,
        Dict{AbstractTerm, String}(),
        Dict{Tuple{AbstractTerm, AbstractTerm}, Tuple{AbstractTerm, Int64}}(),
        Tuple{AbstractTerm, AbstractTerm, AbstractTerm, AbstractTerm}[],
        Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm, Int64}}(),
        Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}(),
        Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}(),
        Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}(),
        Dict{AbstractTerm, Tuple{AbstractTerm, AbstractTerm}}(),
    )
end

function _copy_state(st::FactState)
    return FactState(
        copy(st.aliases),
        copy(st.intervals),
        copy(st.diffs),
        copy(st.elem_bounds),
        copy(st.non_aliasing),
        copy(st.not_egal),
        st.h_size,
        copy(st.h_data),
        st.h_data_any,
        copy(st.lost_facts),
        copy(st.memref_owner),
        copy(st.size_tuple_info),
        copy(st.tuple1_elem),
        copy(st.bool_exprs),
        copy(st.bool_phi_branches),
        copy(st.int_phi_branches),
        st.arg_names,
        copy(st.established_notes),
        copy(st.sum_upper),
        copy(st.sum_lower),
        copy(st.add_decomp),
        copy(st.unsigned_diff),
        copy(st.nonneg_sum),
        copy(st.half_diff),
        copy(st.midpoint_upper),
    )
end

function _canon(st::FactState, t::AbstractTerm)
    seen = 0
    while haskey(st.aliases, t) && seen < 16
        nxt = st.aliases[t]
        nxt == t && break
        t = nxt
        seen += 1
    end
    if t isa LenTerm
        ca = _canon(st, t.arr)
        ca == t.arr || return LenTerm(ca, t.h_size)
    elseif t isa DimTerm
        ca = _canon(st, t.arr)
        ca == t.arr || return DimTerm(ca, t.dim, t.h_size)
    elseif t isa EntryTerm
        ci = _canon(st, t.inner)
        ci == t.inner || return EntryTerm(ci)
    end
    return t
end

_data_ver(st::FactState, @nospecialize(T)) = get(st.h_data, T, 0) + st.h_data_any

function _term_name(st::FactState, t::AbstractTerm)
    t = _canon(st, t)
    if t isa ConstTerm
        return string(t.val)
    elseif t isa ArgTerm
        nm = get(st.arg_names, t.id, nothing)
        return nm === nothing ? "_$(t.id)" : string(nm)
    elseif t isa RetTerm
        return "result"
    elseif t isa EntryTerm
        return "@old(" * _term_name(st, t.inner) * ")"
    elseif t isa SSATerm
        return "%$(t.id)"
    elseif t isa PredSSATerm
        return "p%$(t.id)"
    elseif t isa LenTerm
        return "length(" * _term_name(st, t.arr) * ")"
    elseif t isa DimTerm
        return "size(" * _term_name(st, t.arr) * ", $(t.dim))"
    end
    return string(t)
end

function _get_interval(st::FactState, t::AbstractTerm)
    t = _canon(st, t)
    t isa ConstTerm && return (t.val, t.val)
    haskey(st.intervals, t) && return st.intervals[t]
    inner = t isa EntryTerm ? t.inner : t
    inner isa LenTerm && return (Int64(0), _MAX_ARRAY_LEN)
    inner isa DimTerm && return (Int64(0), _MAX_DIM)
    return (typemin(Int64), typemax(Int64))
end

function _tighten_interval!(st::FactState, t::AbstractTerm, lo::Int64, hi::Int64, depth::Int=0)
    depth >= 8 && return st
    t = _canon(st, t)
    t isa ConstTerm && return st
    cur_lo, cur_hi = _get_interval(st, t)
    new_lo, new_hi = max(cur_lo, lo), min(cur_hi, hi)
    st.intervals[t] = (new_lo, new_hi)
    # Stop propagation on contradictory/dead intervals (`new_lo > new_hi`) to avoid negative-cycle loops
    new_lo > new_hi && return st
    # If `t` became non-negative (or tightened lower bound >= 0), tighten any `sum_upper` partner
    if new_lo >= 0 && new_lo > cur_lo && !isempty(st.sum_upper)
        for ((a, b), (u, c)) in collect(st.sum_upper)
            if a == t
                nc, ovf = Base.Checked.sub_with_overflow(c, new_lo)
                !ovf && _add_diff!(st, b, u, nc, depth + 1)
            elseif b == t
                nc, ovf = Base.Checked.sub_with_overflow(c, new_lo)
                !ovf && _add_diff!(st, a, u, nc, depth + 1)
            end
        end
    end
    return st
end

function _safe_add_diff(a::Int64, b::Int64)
    r, ovf = Base.Checked.add_with_overflow(a, b)
    return ovf ? nothing : r
end

# Add difference bound `a - b <= c`, with bounded deterministic 1-hop transitive closure
function _add_diff!(st::FactState, a::AbstractTerm, b::AbstractTerm, c::Int64, depth::Int=0)
    depth >= 8 && return st
    a = _canon(st, a)
    b = _canon(st, b)
    a == b && return st
    if a isa ConstTerm && b isa ConstTerm
        return st
    elseif b isa ConstTerm
        hi = _safe_add_diff(b.val, c)
        hi !== nothing && _tighten_interval!(st, a, typemin(Int64), hi, depth + 1)
        return st
    elseif a isa ConstTerm
        lo, ovf = Base.Checked.sub_with_overflow(a.val, c)
        !ovf && _tighten_interval!(st, b, lo, typemax(Int64), depth + 1)
        return st
    end

    prev = get(st.diffs, (a, b), typemax(Int64))
    c >= prev && return st
    st.diffs[(a, b)] = c

    a_lo, a_hi = _get_interval(st, a)
    b_lo, b_hi = _get_interval(st, b)
    if b_hi < typemax(Int64) || c < 0
        nhi = _safe_add_diff(b_hi, c)
        nhi !== nothing && _tighten_interval!(st, a, typemin(Int64), nhi, depth + 1)
    end
    if a_lo > typemin(Int64) || c < 0
        nlo, ovf = Base.Checked.sub_with_overflow(a_lo, c)
        !ovf && _tighten_interval!(st, b, nlo, typemax(Int64), depth + 1)
    end

    if length(st.diffs) <= 256
        new_edges = Tuple{AbstractTerm, AbstractTerm, Int64}[]
        for ((x, y), cxy) in st.diffs
            if y == a && x != b
                nc = _safe_add_diff(cxy, c)
                if nc !== nothing && nc < get(st.diffs, (x, b), typemax(Int64))
                    push!(new_edges, (x, b, nc))
                end
            elseif x == b && y != a
                nc = _safe_add_diff(c, cxy)
                if nc !== nothing && nc < get(st.diffs, (a, y), typemax(Int64))
                    push!(new_edges, (a, y, nc))
                end
            end
        end
        for (u, v, cuv) in new_edges
            if cuv < get(st.diffs, (u, v), typemax(Int64))
                st.diffs[(u, v)] = cuv
            end
        end
    end
    return st
end

function _add_eq!(st::FactState, a::AbstractTerm, b::AbstractTerm)
    _add_diff!(st, a, b, Int64(0))
    _add_diff!(st, b, a, Int64(0))
    return st
end

# Tightest proved `c::Int64` such that `a - b <= c` in Z (or `nothing` if unproved).
function _best_diff(st::FactState, a::AbstractTerm, b::AbstractTerm)
    a = _canon(st, a)
    b = _canon(st, b)
    a == b && return Int64(0)
    best = typemax(Int64)
    found = false

    a_lo, a_hi = _get_interval(st, a)
    b_lo, b_hi = _get_interval(st, b)
    d_int, ovf = Base.Checked.sub_with_overflow(a_hi, b_lo)
    if !ovf
        best = d_int
        found = true
    end

    d_ab = get(st.diffs, (a, b), typemax(Int64))
    if d_ab < typemax(Int64) && (!found || d_ab < best)
        best = d_ab
        found = true
    end

    for ((x, y), c1) in st.diffs
        if x == a
            c2 = get(st.diffs, (y, b), typemax(Int64))
            if c2 < typemax(Int64)
                s = _safe_add_diff(c1, c2)
                if s !== nothing && (!found || s < best)
                    best = s
                    found = true
                end
            end
        end
    end
    return found ? best : nothing
end

function _proves_diff(st::FactState, a::AbstractTerm, b::AbstractTerm, c::Int64)
    d = _best_diff(st, a, b)
    return d !== nothing && d <= c
end

# Record `a + b <= u + c` in Z and propagate single-variable bounds when `a >= 0` or `b >= 0`.
function _add_sum_upper!(st::FactState, a::AbstractTerm, b::AbstractTerm, u::AbstractTerm, c::Int64)
    a = _canon(st, a)
    b = _canon(st, b)
    u = _canon(st, u)
    if haskey(st.sum_upper, (a, b))
        u0, c0 = st.sum_upper[(a, b)]
        if u0 == u && c >= c0
            return st
        end
    elseif haskey(st.sum_upper, (b, a))
        u0, c0 = st.sum_upper[(b, a)]
        if u0 == u && c >= c0
            return st
        end
        st.sum_upper[(b, a)] = (u, c)
    else
        length(st.sum_upper) < 128 && (st.sum_upper[(a, b)] = (u, c))
    end
    if haskey(st.sum_upper, (a, b))
        st.sum_upper[(a, b)] = (u, c)
    end
    a_lo = _get_interval(st, a)[1]
    if a_lo >= 0
        nc, ovf = Base.Checked.sub_with_overflow(c, a_lo)
        !ovf && _add_diff!(st, b, u, nc)
    end
    b_lo = _get_interval(st, b)[1]
    if b_lo >= 0
        nc, ovf = Base.Checked.sub_with_overflow(c, b_lo)
        !ovf && _add_diff!(st, a, u, nc)
    end
    return st
end

function _proves_sum_upper(st::FactState, a::AbstractTerm, b::AbstractTerm, u::AbstractTerm, c::Int64)
    a = _canon(st, a)
    b = _canon(st, b)
    u = _canon(st, u)
    for ((x, y), (u0, c0)) in st.sum_upper
        du = _best_diff(st, u0, u)
        du === nothing && continue
        cu = _safe_add_diff(c0, du)
        cu === nothing && continue
        # Match (a <= x + d1, b <= y + d2)
        d1 = _best_diff(st, a, x)
        d2 = _best_diff(st, b, y)
        if d1 !== nothing && d2 !== nothing
            d12 = _safe_add_diff(d1, d2)
            tot = d12 === nothing ? nothing : _safe_add_diff(cu, d12)
            tot !== nothing && tot <= c && return true
        end
        # Symmetric match (a <= y + d1, b <= x + d2)
        e1 = _best_diff(st, a, y)
        e2 = _best_diff(st, b, x)
        if e1 !== nothing && e2 !== nothing
            e12 = _safe_add_diff(e1, e2)
            tot = e12 === nothing ? nothing : _safe_add_diff(cu, e12)
            tot !== nothing && tot <= c && return true
        end
    end
    return false
end

# Propagate consequences of `sum_lower` (`p1 + p2 >= e1 + e2`) with `midpoint_upper` (`2*m <= u1 + u2`):
# If `u1 + u2 <= e1 + e2 + c_u` and `p1 <= m + d`, then `2*m <= (m + d) + p2 + c_u => m - p2 <= d + c_u`.
function _propagate_sum_lower!(st::FactState)
    (isempty(st.sum_lower) || isempty(st.midpoint_upper)) && return st
    for (p1, p2, e1, e2) in st.sum_lower
        for (m, (u1, u2)) in st.midpoint_upper
            # Try both pairings `(u1 vs e1, u2 vs e2)` and `(u1 vs e2, u2 vs e1)`
            best_cu = nothing
            d_a1 = _best_diff(st, u1, e1)
            d_a2 = _best_diff(st, u2, e2)
            if d_a1 !== nothing && d_a2 !== nothing
                s = _safe_add_diff(d_a1, d_a2)
                s !== nothing && (best_cu = s)
            end
            d_b1 = _best_diff(st, u1, e2)
            d_b2 = _best_diff(st, u2, e1)
            if d_b1 !== nothing && d_b2 !== nothing
                s = _safe_add_diff(d_b1, d_b2)
                if s !== nothing && (best_cu === nothing || s < best_cu)
                    best_cu = s
                end
            end
            best_cu === nothing && continue

            d1 = _best_diff(st, p1, m)
            if d1 !== nothing && d1 <= Int64(1024)
                rhs = _safe_add_diff(best_cu, d1)
                rhs !== nothing && rhs <= Int64(1024) && _add_diff!(st, m, p2, rhs)
            end
            d2 = _best_diff(st, p2, m)
            if d2 !== nothing && d2 <= Int64(1024)
                rhs = _safe_add_diff(best_cu, d2)
                rhs !== nothing && rhs <= Int64(1024) && _add_diff!(st, m, p1, rhs)
            end
        end
    end
    return st
end

_proves_le(st::FactState, a::AbstractTerm, b::AbstractTerm) = _proves_diff(st, a, b, Int64(0))
_proves_lt(st::FactState, a::AbstractTerm, b::AbstractTerm) = _proves_diff(st, a, b, Int64(-1))
_proves_ge(st::FactState, a::AbstractTerm, lo::Int64) = _get_interval(st, a)[1] >= lo || _proves_diff(st, ConstTerm(lo), a, Int64(0))

function _proves_inbounds(st::FactState, idx::AbstractTerm, len::AbstractTerm)
    return _proves_ge(st, idx, Int64(1)) && _proves_le(st, idx, len)
end

function _is_not_egal(st::FactState, a::AbstractTerm, b::AbstractTerm)
    a = _canon(st, a)
    b = _canon(st, b)
    a == b && return false
    return (a, b) in st.not_egal || (b, a) in st.not_egal
end

function _is_non_aliasing(st::FactState, a::AbstractTerm, b::AbstractTerm)
    a = _canon(st, a)
    b = _canon(st, b)
    a == b && return false
    return (a, b) in st.non_aliasing || (b, a) in st.non_aliasing
end

# Type- & field-split heap update on element write to `arr` of element type `elT`
function _record_element_write!(st::FactState, arr::Union{AbstractTerm, Nothing}, @nospecialize(elT), line::Int, reason::String)
    if elT === Any
        # Monotonic global data bump advances EVERY seen and future/unseen element-type version in O(1)!
        st.h_data_any += 1
    else
        st.h_data[elT] = get(st.h_data, elT, 0) + 1
    end
    for (k, eb) in collect(st.elem_bounds)
        # Type-based alias separation: Memory{Float64} write cannot change Memory{Int}
        if !(elT === Any || eb.elem_type === Any || elT == eb.elem_type)
            continue
        end
        target_ver = _data_ver(st, eb.elem_type)
        if arr !== nothing && _is_non_aliasing(st, arr, k)
            # Survives non-aliasing store: advance its data version cleanly
            st.elem_bounds[k] = ElemBound(eb.lo, eb.hi, eb.h_size, target_ver,
                                          eb.elem_type, eb.established_line, eb.desc)
            continue
        end
        delete!(st.elem_bounds, k)
        push!(st.lost_facts, LostFact(eb.desc, eb.established_line, line, reason))
    end
    return st
end

# Full heap havoc (for unmodeled writes, non-ALWAYS_TRUE calls, raw pointer stores, catch blocks)
function _havoc_all_heap!(st::FactState, line::Int, reason::String)
    st.h_size += 1
    st.h_data_any += 1
    # `:ref` of mutable Vectors may change on opaque writes, so clear `!mightalias` pairs!
    # (`st.not_egal` tracks object identity `a !== b`, which is immutable across all heap writes.)
    empty!(st.non_aliasing)
    for (k, eb) in collect(st.elem_bounds)
        delete!(st.elem_bounds, k)
        push!(st.lost_facts, LostFact(eb.desc, eb.established_line, line, reason))
    end
    return st
end

function _collect_arr_terms_at_hsize!(arrs::Set{AbstractTerm}, dims::Set{Tuple{AbstractTerm, Int}},
                                      st::FactState, t::AbstractTerm, h_size::Int)
    if t isa LenTerm && t.h_size == h_size
        push!(arrs, _canon(st, t.arr))
    elseif t isa DimTerm && t.h_size == h_size
        ca = _canon(st, t.arr)
        push!(arrs, ca)
        push!(dims, (ca, t.dim))
    end
    return nothing
end

function _rewrite_preserved_term(st::FactState, t::AbstractTerm, old_h_size::Int, preserved::Set{AbstractTerm})
    if t isa LenTerm && t.h_size == old_h_size
        ca = _canon(st, t.arr)
        return (ca in preserved) ? LenTerm(ca, st.h_size) : nothing
    elseif t isa DimTerm && t.h_size == old_h_size
        ca = _canon(st, t.arr)
        return (ca in preserved) ? DimTerm(ca, t.dim, st.h_size) : nothing
    elseif t isa ConstTerm || t isa ArgTerm || t isa SSATerm || t isa EntryTerm
        return t
    end
    return nothing
end

# Framed heap havoc for a call with verified/axiomatized `@modifies mod_terms`:
# Advances `h_size` and `h_data` so any potentially-aliasing array is safely havoc'd,
# while preserving:
# - lengths/dims of any `Array`/`GenericMemory` `cw` provably `cw !== cm` for every
#   modified `Array`/`GenericMemory` `cm` (distinct `Array` structs have distinct `:size` fields),
# - `elem_bounds` on `ck` ONLY when `ck`'s bounds rewrite through preserved lengths AND either
#   `size_only` is true or for every `cm`, `!Base.mightalias(ck, cm)` AND `length(cm) >= 1`
#   (preventing empty-vector shared-Memory aliasing via `Base.wrap(Array, mem, 0)`).
function _havoc_with_modifies!(st::FactState, mod_terms::Vector{AbstractTerm}, line::Int, reason::String;
                               all_mods_arr_mem::Bool=true, size_only::Bool=false)
    old_h_size = st.h_size
    cmods = AbstractTerm[_canon(st, m) for m in mod_terms]

    cand_arrs = Set{AbstractTerm}()
    cand_dims = Set{Tuple{AbstractTerm, Int}}()
    for t in keys(st.intervals)
        _collect_arr_terms_at_hsize!(cand_arrs, cand_dims, st, t, old_h_size)
    end
    for (a, b) in keys(st.diffs)
        _collect_arr_terms_at_hsize!(cand_arrs, cand_dims, st, a, old_h_size)
        _collect_arr_terms_at_hsize!(cand_arrs, cand_dims, st, b, old_h_size)
    end
    for (k, eb) in st.elem_bounds
        push!(cand_arrs, _canon(st, k))
        _collect_arr_terms_at_hsize!(cand_arrs, cand_dims, st, eb.lo, old_h_size)
        _collect_arr_terms_at_hsize!(cand_arrs, cand_dims, st, eb.hi, old_h_size)
    end
    for (a, b) in st.not_egal
        push!(cand_arrs, _canon(st, a))
        push!(cand_arrs, _canon(st, b))
    end

    # SOUNDNESS: ONLY `a !== b` between `Array`/`GenericMemory` targets preserves `length`/`size`
    # across resizes (never `Base.mightalias`, which returns `false` on `mightalias(Int[], Int[])`!).
    preserved_len = Set{AbstractTerm}()
    if all_mods_arr_mem || isempty(cmods)
        for cw in cand_arrs
            all_distinct = true
            for cm in cmods
                if !_is_not_egal(st, cw, cm)
                    all_distinct = false
                    break
                end
            end
            all_distinct && push!(preserved_len, cw)
        end
    end

    # SOUNDNESS: `elem_bounds` on `ck` survives a resizing `@modifies` ONLY if for every `cm`,
    # `!Base.mightalias(ck, cm)` AND `length(cm) >= 1` held BEFORE the call (or `size_only`).
    preserved_elems = Set{AbstractTerm}()
    if all_mods_arr_mem || isempty(cmods)
        for (k, _) in st.elem_bounds
            ck = _canon(st, k)
            if isempty(cmods)
                push!(preserved_elems, ck)
            elseif size_only
                (ck in preserved_len) && push!(preserved_elems, ck)
            else
                ok = true
                for cm in cmods
                    if !(_is_non_aliasing(st, ck, cm) && _proves_ge(st, LenTerm(cm, old_h_size), Int64(1)))
                        ok = false
                        break
                    end
                end
                ok && push!(preserved_elems, ck)
            end
        end
    end

    old_non_aliasing = copy(st.non_aliasing)
    old_elem_bounds = copy(st.elem_bounds)

    st.h_size += 1
    st.h_data_any += 1
    # Clear `mightalias` pairs whenever any target is modified, retaining `(a, b)` ONLY when:
    # - neither `a` nor `b` was modified (`a_unmod && b_unmod`), OR
    # - exactly one of `a`, `b` is unmodified AND BOTH were provably non-empty (`length >= 1`)
    #   before the call (guaranteeing `!Base.mightalias` proved disjoint backing `Memory`s, and
    #   `@modifies` promises no new memory sharing with unmodified arrays).
    # `st.not_egal` (`a !== b`) is object identity and stays valid across all mutations!
    if !isempty(cmods)
        empty!(st.non_aliasing)
        if all_mods_arr_mem
            for (a, b) in old_non_aliasing
                ca, cb = _canon(st, a), _canon(st, b)
                a_unmod = ca in preserved_len
                b_unmod = cb in preserved_len
                if (a_unmod && b_unmod) ||
                   ((a_unmod || b_unmod) &&
                    _proves_ge(st, LenTerm(ca, old_h_size), Int64(1)) &&
                    _proves_ge(st, LenTerm(cb, old_h_size), Int64(1)))
                    push!(st.non_aliasing, (a, b))
                end
            end
        end
    end

    for cw in preserved_len
        old_lt = LenTerm(cw, old_h_size)
        new_lt = LenTerm(cw, st.h_size)
        lo, hi = _get_interval(st, old_lt)
        _tighten_interval!(st, new_lt, lo, hi)
        _add_eq!(st, new_lt, old_lt)
    end
    for (cw, d) in cand_dims
        if cw in preserved_len
            old_dt = DimTerm(cw, d, old_h_size)
            new_dt = DimTerm(cw, d, st.h_size)
            lo, hi = _get_interval(st, old_dt)
            _tighten_interval!(st, new_dt, lo, hi)
            _add_eq!(st, new_dt, old_dt)
        end
    end

    empty!(st.elem_bounds)
    for (k, eb) in old_elem_bounds
        ck = _canon(st, k)
        if ck in preserved_elems
            nlo = _rewrite_preserved_term(st, eb.lo, old_h_size, preserved_len)
            nhi = _rewrite_preserved_term(st, eb.hi, old_h_size, preserved_len)
            if nlo !== nothing && nhi !== nothing
                st.elem_bounds[ck] = ElemBound(nlo, nhi, st.h_size, _data_ver(st, eb.elem_type),
                                               eb.elem_type, eb.established_line, eb.desc)
                continue
            end
        end
        push!(st.lost_facts, LostFact(eb.desc, eb.established_line, line, reason))
    end
    return st
end

function _lift_hsize_for_join(s_low::FactState, s_high::FactState)
    target_h = s_high.h_size
    low_h = s_low.h_size
    low_h < target_h || return s_low
    arrs = Set{AbstractTerm}()
    dims = Set{Tuple{AbstractTerm, Int}}()
    for t in keys(s_high.intervals)
        _collect_arr_terms_at_hsize!(arrs, dims, s_high, t, target_h)
    end
    for (a, b) in keys(s_high.diffs)
        _collect_arr_terms_at_hsize!(arrs, dims, s_high, a, target_h)
        _collect_arr_terms_at_hsize!(arrs, dims, s_high, b, target_h)
    end
    (isempty(arrs) && isempty(dims)) && return s_low
    lifted = _copy_state(s_low)
    for arr in arrs
        ca = _canon(lifted, arr)
        old_lt = LenTerm(ca, low_h)
        new_lt = LenTerm(ca, target_h)
        lo, hi = _get_interval(lifted, old_lt)
        _tighten_interval!(lifted, new_lt, lo, hi)
        _add_eq!(lifted, new_lt, old_lt)
    end
    for (arr, d) in dims
        ca = _canon(lifted, arr)
        old_dt = DimTerm(ca, d, low_h)
        new_dt = DimTerm(ca, d, target_h)
        lo, hi = _get_interval(lifted, old_dt)
        _tighten_interval!(lifted, new_dt, lo, hi)
        _add_eq!(lifted, new_dt, old_dt)
    end
    return lifted
end

function _lift_bound_term_for_join(t::AbstractTerm, from_h::Int, to_h::Int)
    from_h == to_h && return t
    if t isa LenTerm && t.h_size == from_h
        return LenTerm(t.arr, to_h)
    elseif t isa DimTerm && t.h_size == from_h
        return DimTerm(t.arr, t.dim, to_h)
    end
    return t
end

# Conservative join (intersection of facts) of two FactStates at a CFG merge point
function _join_states(s1::FactState, s2::FactState)
    h1_orig = s1.h_size
    h2_orig = s2.h_size
    if s1.h_size < s2.h_size
        s1 = _lift_hsize_for_join(s1, s2)
    elseif s2.h_size < s1.h_size
        s2 = _lift_hsize_for_join(s2, s1)
    end
    out = FactState(s1.arg_names)
    out.h_size = max(s1.h_size, s2.h_size)
    out.h_data_any = max(s1.h_data_any, s2.h_data_any)
    for (T, _) in s1.h_data
        v = max(_data_ver(s1, T), _data_ver(s2, T)) - out.h_data_any
        v > 0 && (out.h_data[T] = v)
    end
    for (T, _) in s2.h_data
        haskey(out.h_data, T) && continue
        v = max(_data_ver(s1, T), _data_ver(s2, T)) - out.h_data_any
        v > 0 && (out.h_data[T] = v)
    end
    for (k, v) in s1.aliases
        get(s2.aliases, k, nothing) == v && (out.aliases[k] = v)
    end
    for (k, v) in s1.memref_owner
        get(s2.memref_owner, k, nothing) == v && (out.memref_owner[k] = v)
    end
    for (k, v) in s1.size_tuple_info
        get(s2.size_tuple_info, k, nothing) == v && (out.size_tuple_info[k] = v)
    end
    for (k, v) in s1.tuple1_elem
        get(s2.tuple1_elem, k, nothing) == v && (out.tuple1_elem[k] = v)
    end
    for (k, (lo1, hi1)) in s1.intervals
        if haskey(s2.intervals, k)
            lo2, hi2 = s2.intervals[k]
            out.intervals[k] = (min(lo1, lo2), max(hi1, hi2))
        end
    end
    for (pair, c1) in s1.diffs
        if haskey(s2.diffs, pair)
            out.diffs[pair] = max(c1, s2.diffs[pair])
        end
    end
    for (k, eb1) in s1.elem_bounds
        if haskey(s2.elem_bounds, k)
            eb2 = s2.elem_bounds[k]
            if eb1.elem_type == eb2.elem_type &&
               eb1.h_size == h1_orig && eb1.h_data == _data_ver(s1, eb1.elem_type) &&
               eb2.h_size == h2_orig && eb2.h_data == _data_ver(s2, eb2.elem_type)
                lo1 = _lift_bound_term_for_join(eb1.lo, h1_orig, out.h_size)
                hi1 = _lift_bound_term_for_join(eb1.hi, h1_orig, out.h_size)
                lo2 = _lift_bound_term_for_join(eb2.lo, h2_orig, out.h_size)
                hi2 = _lift_bound_term_for_join(eb2.hi, h2_orig, out.h_size)
                if lo1 == lo2 && hi1 == hi2
                    out.elem_bounds[k] = ElemBound(lo1, hi1, out.h_size, _data_ver(out, eb1.elem_type),
                                                   eb1.elem_type, eb1.established_line, eb1.desc)
                end
            end
        end
    end
    for p in s1.non_aliasing
        p in s2.non_aliasing && push!(out.non_aliasing, p)
    end
    for p in s1.not_egal
        p in s2.not_egal && push!(out.not_egal, p)
    end
    # Only keep bool_exprs and int_phi_branches that agree across both branches
    for (k, v1) in s1.bool_exprs
        get(s2.bool_exprs, k, nothing) == v1 && (out.bool_exprs[k] = v1)
    end
    for (k, v1) in s1.int_phi_branches
        get(s2.int_phi_branches, k, nothing) === v1 && (out.int_phi_branches[k] = v1)
    end
    for (pair, (u1, c1)) in s1.sum_upper
        if haskey(s2.sum_upper, pair)
            u2, c2 = s2.sum_upper[pair]
            u1 == u2 && (out.sum_upper[pair] = (u1, max(c1, c2)))
        elseif haskey(s2.sum_upper, (pair[2], pair[1]))
            u2, c2 = s2.sum_upper[(pair[2], pair[1])]
            u1 == u2 && (out.sum_upper[pair] = (u1, max(c1, c2)))
        end
    end
    for sl in s1.sum_lower
        sl in s2.sum_lower && push!(out.sum_lower, sl)
    end
    for (k, v) in s1.add_decomp
        get(s2.add_decomp, k, nothing) == v && (out.add_decomp[k] = v)
    end
    for (k, v) in s1.unsigned_diff
        get(s2.unsigned_diff, k, nothing) == v && (out.unsigned_diff[k] = v)
    end
    for (k, v) in s1.nonneg_sum
        get(s2.nonneg_sum, k, nothing) == v && (out.nonneg_sum[k] = v)
    end
    for (k, v) in s1.half_diff
        get(s2.half_diff, k, nothing) == v && (out.half_diff[k] = v)
    end
    for (k, v) in s1.midpoint_upper
        get(s2.midpoint_upper, k, nothing) == v && (out.midpoint_upper[k] = v)
    end
    append!(out.lost_facts, s1.lost_facts)
    for lf in s2.lost_facts
        lf in out.lost_facts || push!(out.lost_facts, lf)
    end
    merge!(out.established_notes, s1.established_notes)
    return out
end

# Import pure numerical (interval + diff) facts from an edge-sensitive phi branch
# into `dst` (safe even when heap versions have moved, since `LenTerm` carries its exact `h_size`!).
function _import_pure_facts!(dst::FactState, src::FactState)
    for (k, (lo, hi)) in src.intervals
        _tighten_interval!(dst, k, lo, hi)
    end
    for ((a, b), c) in src.diffs
        _add_diff!(dst, a, b, c)
    end
    for ((a, b), (u, c)) in src.sum_upper
        _add_sum_upper!(dst, a, b, u, c)
    end
    for (k, v) in src.midpoint_upper
        haskey(dst.midpoint_upper, k) || (dst.midpoint_upper[k] = v)
    end
    # Also import elem_bounds and non_aliasing ONLY if heap versions match!
    for (k, eb) in src.elem_bounds
        if eb.h_size == dst.h_size && eb.h_data == _data_ver(dst, eb.elem_type) && !haskey(dst.elem_bounds, k)
            dst.elem_bounds[k] = eb
        end
    end
    for p in src.not_egal
        push!(dst.not_egal, p)
    end
    if src.h_size == dst.h_size
        for p in src.non_aliasing
            push!(dst.non_aliasing, p)
        end
    end
    return dst
end

# ============================================================================
# 4. Shared Statement Effect Classifier & IR Utilities (Default = HAVOC!)
# ============================================================================

function _val_to_term(x; pred_mode::Bool=false)
    if x isa SSAValue
        return pred_mode ? PredSSATerm(x.id) : SSATerm(x.id)
    elseif x isa Argument
        return ArgTerm(x.n)
    elseif x isa Int64
        return ConstTerm(x)
    elseif x isa Core.Const && x.val isa Int64
        return ConstTerm(x.val)
    end
    return nothing
end

function _is_int64(ir::IRCode, x)
    x isa Int64 && return true
    x isa Core.Const && return x.val isa Int64
    t = try widenconst(argextype(x, ir)) catch; Any end
    return t === Int64
end

function _resolve_callee(stmt, ir::IRCode)
    if Meta.isexpr(stmt, :call) && !isempty(stmt.args)
        c = stmt.args[1]
        (c isa Function || c isa Core.Builtin || c isa Core.IntrinsicFunction) && return c
        t = try argextype(c, ir) catch; Any end
        return singleton_type(t)
    elseif Meta.isexpr(stmt, :invoke) && length(stmt.args) >= 2
        c = stmt.args[2]
        t = try argextype(c, ir) catch; Any end
        s = singleton_type(t)
        s !== nothing && return s
        ci = stmt.args[1]
        if ci isa Core.CodeInstance
            mi = get_ci_mi(ci)
            ft = Base.unwrap_unionall(mi.specTypes).parameters[1]
            return isdefined(ft, :instance) ? ft.instance : ft
        end
    end
    return nothing
end

function _call_args(stmt)
    if Meta.isexpr(stmt, :call)
        return stmt.args[2:end]
    elseif Meta.isexpr(stmt, :invoke)
        return stmt.args[3:end]
    end
    return Any[]
end

function _array_eltype(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    (t <: AbstractArray || t <: GenericMemory || t <: GenericMemoryRef) && return eltype(t)
    return Any
end

function _is_array_or_memory_type(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    return t <: Array || t <: GenericMemory
end

function _is_vector_type(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    return t <: Vector
end

function _is_memory_type(ir::IRCode, val)
    t = try widenconst(argextype(val, ir)) catch; Any end
    return t <: GenericMemory
end

function _trace_memref_owner_in_ir(ir::IRCode, val)
    seen = 0
    cur = val
    while cur isa SSAValue && cur.id >= 1 && cur.id <= length(ir.stmts) && seen < 8
        st = ir.stmts.stmt[cur.id]
        callee = _resolve_callee(st, ir)
        args = _call_args(st)
        if callee === Core.memoryrefnew && length(args) >= 1
            cur = args[1]
            seen += 1
        elseif callee === Core.getfield && length(args) >= 2 &&
               (args[2] === QuoteNode(:ref) || args[2] === :ref) &&
               _is_array_or_memory_type(ir, args[1])
            return _val_to_term(args[1])
        else
            break
        end
    end
    return _is_array_or_memory_type(ir, cur) ? _val_to_term(cur) : nothing
end

# Single shared effect classifier used by BOTH `_step_stmt!` and `_loop_written_effects`.
# SOUNDNESS RULE: Default is `:havoc`! Only explicitly allowlisted pure statements or
# `ALWAYS_TRUE` `:effect_free` calls are `:pure`.
function _classify_stmt_effect(ir::IRCode, idx::Int)
    stmt = ir.stmts.stmt[idx]
    (stmt === nothing || stmt isa PhiNode || stmt isa PiNode || stmt isa GotoNode ||
     stmt isa GotoIfNot || stmt isa ReturnNode || stmt isa EnterNode ||
     stmt isa GlobalRef || stmt isa QuoteNode || stmt isa Core.BindingPartition ||
     stmt isa SSAValue || stmt isa Argument || stmt isa Number || stmt isa Symbol ||
     stmt isa String || stmt isa Bool || stmt isa DataType) && return (:pure, nothing, Any)

    if stmt isa Expr
        h = stmt.head
        (h === :boundscheck || h === :new || h === :splatnew || h === :isdefined ||
         h === :static_parameter || h === :meta || h === :loopinfo || h === :leave ||
         h === :pop_exception || h === :the_exception || h === :gc_preserve_begin ||
         h === :gc_preserve_end || h === :aliasscope || h === :popaliasscope ||
         h === :throw_undef_if_not) && return (:pure, nothing, Any)

        callee = _resolve_callee(stmt, ir)
        args = _call_args(stmt)

        # Element write via `Core.memoryrefset!` or `Core.memoryrefunset!` (does NOT resize; element-type partitioned)
        if (callee === Core.memoryrefset! || callee === Core.memoryrefunset!) && !isempty(args)
            owner = _trace_memref_owner_in_ir(ir, args[1])
            return (:element_write, owner, _array_eltype(ir, args[1]))
        end

        # Check `CodeInstance` effects for `:invoke` (ONLY `ALWAYS_TRUE` preserves heap!)
        if h === :invoke && !isempty(stmt.args) && stmt.args[1] isa Core.CodeInstance
            ci = stmt.args[1]::Core.CodeInstance
            eff = decode_effects(ci.ipo_purity_bits)
            eff.effect_free === ALWAYS_TRUE && return (:pure, nothing, Any)
            # Known non-resizing `setindex!` strictly for Base methods on `Array`/`Memory`
            # with `Int` index and value type `<: eltype` (never user-overloaded `setindex!`)!
            mi = get_ci_mi(ci)
            if callee === Base.setindex! && mi.def isa Method && mi.def.module === Base &&
               length(args) >= 3 && _is_array_or_memory_type(ir, args[1])
                elT = _array_eltype(ir, args[1])
                valT = try widenconst(argextype(args[2], ir)) catch; Any end
                all_int_idx = all(a -> _is_int64(ir, a), args[3:end])
                if valT <: elT && all_int_idx
                    return (:element_write, _val_to_term(args[1]), elT)
                end
            end
            cname = mi.def isa Method ? string(mi.def.name) : "invoke"
            return (:havoc, cname, Any)
        end

        # Rely on Compiler's own `IR_FLAG_EFFECT_FREE` and `stmt_effect_flags` instead of
        # hand-maintained pure intrinsic/builtin lists (while still guarding raw foreign/atomic/setfield).
        if !(h === :foreigncall || h === :invoke_modify || h === :cfunction) &&
           callee !== Core.setfield! && callee !== Core._apply_iterate &&
           callee !== Core.invoke && callee !== Core.invokelatest &&
           callee !== Core.memoryrefswap! && callee !== Core.memoryrefmodify! &&
           callee !== Core.memoryrefreplace! && callee !== Core.memoryrefsetonce!
            if has_flag(ir.stmts.flag[idx], IR_FLAG_EFFECT_FREE)
                return (:pure, nothing, Any)
            end
            if callee isa Core.IntrinsicFunction || callee isa Core.Builtin
                _, removable, _ = stmt_effect_flags(CC.fallback_lattice, stmt, ir.stmts.type[idx], ir)
                removable && return (:pure, nothing, Any)
                if callee === Base.Intrinsics.checked_sdiv_int || callee === Base.Intrinsics.checked_srem_int ||
                   callee === Base.Intrinsics.checked_udiv_int || callee === Base.Intrinsics.checked_urem_int ||
                   callee === Core.memorynew
                    return (:pure, nothing, Any)
                end
            end
        end

        # Everything else (`setfield!`, `foreigncall`, `memoryrefswap!/modify!`,
        # `atomic_pointer*`, `llvmcall`, `_apply_iterate`, `Core.invoke`, dynamic `:call`) -> HAVOC!
        cname = callee === nothing ? string(h) : string(callee)
        return (:havoc, cname, Any)
    end

    return (:havoc, "unknown stmt", Any)
end

function _stmt_line_info(ir::IRCode, idx::Int, fallback_file::Symbol, fallback_line::Int)
    try
        linetable = buildLineInfoNode(ir.debuginfo, nothing, idx)
        if !isempty(linetable)
            ln = linetable[end]
            return (ln.file, Int(ln.line))
        end
    catch
    end
    return (fallback_file, fallback_line)
end

function _arg_names_for_method(m::Union{Method, Nothing})
    d = Dict{Int, Symbol}()
    m === nothing && return d
    try
        syms = Base.method_argnames(m)
        for (i, s) in enumerate(syms)
            s !== Symbol("#self#") && s !== :_ && (d[i] = s)
        end
    catch
    end
    return d
end

# Compute iterative Reverse Post-Order (RPO) over `cfg` using Compiler's `DFSTree`/`DFS!`,
# plus an iterative fallback for unreachable / catch blocks (with virtual pred 0).
function _compute_rpo(cfg::CFG)
    nbb = length(cfg.blocks)
    nbb == 0 && return Int[]
    D = DFSTree(nbb)
    DFS!(D, cfg.blocks, false)
    visited = falses(nbb)
    rpo = Int[]
    sizehint!(rpo, nbb)
    for k in length(D.from_post):-1:1
        b = D.from_post[k]
        if b >= 1 && b <= nbb && !visited[b]
            visited[b] = true
            push!(rpo, b)
        end
    end
    extra_post = Int[]
    work = Tuple{Int, Bool}[]
    for seed in 1:nbb
        visited[seed] && continue
        empty!(extra_post)
        push!(work, (seed, false))
        while !isempty(work)
            u, done = pop!(work)
            if done
                push!(extra_post, u)
            elseif !visited[u]
                visited[u] = true
                push!(work, (u, true))
                for v in cfg.blocks[u].succs
                    if v >= 1 && v <= nbb && !visited[v]
                        push!(work, (v, false))
                    end
                end
            end
        end
        for k in length(extra_post):-1:1
            push!(rpo, extra_post[k])
        end
    end
    return rpo
end

# ============================================================================
# 5. Sound Precondition, Snapshot & Postcondition Fact Analysis
# ============================================================================

function _ingest_own_requires!(st::FactState, meta, argtypes::Tuple;
                               world::UInt=Base.get_world_counter())
    cmod = _contracts_mod()
    ingested = false
    for cl in meta.requires
        pf = cmod.predicate_function(meta, cl)
        pf === nothing && continue
        pirs = try
            _get_ircode(pf, argtypes; optimize_until="CC: COMPACT_1", world=world)
        catch
            Any[]
        end
        isempty(pirs) && continue
        pir = pirs[1].first
        pir isa IRCode || continue
        _extract_predicate_facts_sound!(st, pir, cl.line, cl.expr_str)
        ingested = true
    end
    return ingested
end

function _is_exportable_term(t::AbstractTerm)
    t isa ConstTerm && return true
    t isa ArgTerm && return true
    t isa RetTerm && return true
    t isa EntryTerm && return _is_exportable_term(t.inner)
    t isa LenTerm && return _is_exportable_term(t.arr)
    t isa DimTerm && return _is_exportable_term(t.arr)
    return false
end

function _constraint_is_exportable(cf)
    k = cf[1]
    if k === :and
        return _constraint_is_exportable(cf[2]) && _constraint_is_exportable(cf[3])
    elseif k === :not
        return _constraint_is_exportable(cf[2])
    elseif k === :le || k === :lt || k === :eq || k === :mightalias || k === :egal_arr ||
           k === :checkbounds_arr || k === :checkbounds_scalar
        return _is_exportable_term(cf[2]) && _is_exportable_term(cf[3])
    elseif k === :le_off || k === :lt_off || k === :eq_off
        return _is_exportable_term(cf[2]) && _is_exportable_term(cf[4])
    end
    return false
end

# Substitute `RetTerm` -> `ret_term`, `EntryTerm(inner)` -> `_subst_term(inner, nothing, arg_map, old_h_size, old_h_size)`,
# and `ArgTerm(k)` -> `arg_map[k]`.
function _subst_term(t::AbstractTerm, ret_term::Union{AbstractTerm, Nothing}, arg_map::Dict{Int, AbstractTerm},
                     h_size::Int, old_h_size::Int=0)
    if t isa ConstTerm
        return t
    elseif t isa RetTerm
        return ret_term
    elseif t isa EntryTerm
        return _subst_term(t.inner, nothing, arg_map, old_h_size, old_h_size)
    elseif t isa ArgTerm
        return get(arg_map, t.id, nothing)
    elseif t isa LenTerm
        inner = _subst_term(t.arr, ret_term, arg_map, h_size, old_h_size)
        return inner === nothing ? nothing : LenTerm(inner, h_size)
    elseif t isa DimTerm
        inner = _subst_term(t.arr, ret_term, arg_map, h_size, old_h_size)
        return inner === nothing ? nothing : DimTerm(inner, t.dim, h_size)
    end
    return nothing
end

# Extract entry-state symbolic terms for each slot `k` of `OldState((v1, v2, ...))`
# returned by a clause's snapshot function `sf`. Maps `@old(length(v))` to
# `EntryTerm(LenTerm(ArgTerm(k), 0))` (at entry `h_size = 0`).
function _extract_snapshot_terms(sir::IRCode)
    cmod = _contracts_mod()
    s_terms = Dict{Int, AbstractTerm}()
    s_tuples = Dict{Int, Vector{Union{AbstractTerm, Nothing}}}()
    s_oldstates = Dict{Int, Vector{Union{AbstractTerm, Nothing}}}()

    function resolve_sval(x)
        if x isa SSAValue
            return get(s_terms, x.id, nothing)
        elseif x isa Argument
            return ArgTerm(x.n)
        elseif x isa Int64
            return ConstTerm(x)
        elseif x isa Core.Const && x.val isa Int64
            return ConstTerm(x.val)
        end
        return nothing
    end

    ret_slots = nothing
    n_returns = 0

    for i in 1:length(sir.stmts)
        stmt = sir.stmts.stmt[i]
        if stmt isa ReturnNode && isdefined(stmt, :val)
            n_returns += 1
            rv = stmt.val
            if rv isa SSAValue && haskey(s_oldstates, rv.id)
                ret_slots = s_oldstates[rv.id]
            else
                ret_slots = nothing
            end
            continue
        end
        if Meta.isexpr(stmt, :new) && length(stmt.args) >= 2
            lt = try widenconst(argextype(SSAValue(i), sir)) catch; Any end
            if lt <: cmod.OldState && stmt.args[2] isa SSAValue && haskey(s_tuples, stmt.args[2].id)
                s_oldstates[i] = s_tuples[stmt.args[2].id]
            end
            continue
        end
        callee = _resolve_callee(stmt, sir)
        args = _call_args(stmt)
        if callee === Base.length && length(args) == 1 &&
           (_is_vector_type(sir, args[1]) || _is_memory_type(sir, args[1]))
            at = resolve_sval(args[1])
            at !== nothing && (s_terms[i] = EntryTerm(LenTerm(at, 0)))
        elseif callee === cmod._old_capture && length(args) >= 1
            t = resolve_sval(args[1])
            t !== nothing && (s_terms[i] = t)
        elseif callee === Core.tuple
            elems = Union{AbstractTerm, Nothing}[resolve_sval(a) for a in args]
            s_tuples[i] = elems
        elseif callee === cmod.OldState && length(args) == 1 &&
               args[1] isa SSAValue && haskey(s_tuples, args[1].id)
            s_oldstates[i] = s_tuples[args[1].id]
        end
    end

    out = Dict{Int, AbstractTerm}()
    if n_returns == 1 && ret_slots !== nothing
        for (k, t) in enumerate(ret_slots)
            if t !== nothing && _is_exportable_term(t)
                out[k] = t
            end
        end
    end
    return out
end

# Analyze a predicate's `COMPACT_1` IR into a `FactState` (for assuming necessary facts)
# AND an optional `Vector{Any}` of exact conjunctive constraints (only populated when the
# predicate has a single pure conjunctive true-return path with all exportable terms —
# sound for proving `@ensures` and callee `@requires`!).
# When `is_ensures=true`:
# - without snapshots (`snap_terms === nothing`): `Argument(2)` is `RetTerm()`, `Argument(k >= 3)` -> `ArgTerm(k - 1)`.
# - with snapshots (`snap_terms !== nothing`): `Argument(2)` is `RetTerm()`, `Argument(3)` is `OldState`,
#   `Argument(k >= 4)` -> `ArgTerm(k - 2)`, and `Argument(3).values[slot]` -> `snap_terms[slot]`.
function _analyze_predicate_ir(pir::IRCode, arg_names::Dict{Int, Symbol}, line::Int, desc::String;
                               is_ensures::Bool=false,
                               snap_terms::Union{Dict{Int, AbstractTerm}, Nothing}=nothing)
    rpo = _compute_rpo(pir.cfg)
    nbb = length(pir.cfg.blocks)
    in_edges = Dict{Tuple{Int, Int}, FactState}()
    true_return_states = FactState[]
    has_unmodeled_cond = false

    p_len = Dict{Int, AbstractTerm}()
    p_affine = Dict{Int, Tuple{AbstractTerm, Int64}}()
    p_bool = Dict{Int, Any}()
    old_values_ssas = Set{Int}()
    has_snap = snap_terms !== nothing

    function map_val(x)
        if x isa Argument
            if is_ensures
                if x.n == 2
                    return RetTerm()
                elseif has_snap
                    return x.n >= 4 ? ArgTerm(x.n - 2) : nothing
                else
                    return x.n >= 3 ? ArgTerm(x.n - 1) : nothing
                end
            else
                return ArgTerm(x.n)
            end
        end
        return _val_to_term(x; pred_mode=true)
    end

    pterm(x) = (x isa SSAValue && haskey(p_len, x.id)) ? p_len[x.id] : map_val(x)
    function paffine(x)
        if x isa SSAValue && haskey(p_affine, x.id)
            return p_affine[x.id]
        end
        t = pterm(x)
        return t === nothing ? nothing : (t, Int64(0))
    end

    for i in 1:length(pir.stmts)
        stmt = pir.stmts.stmt[i]
        callee = _resolve_callee(stmt, pir)
        args = _call_args(stmt)

        if has_snap && (callee === Base.getproperty || callee === Core.getfield) &&
           length(args) == 2 && args[1] isa Argument && args[1].n == 3 &&
           (args[2] === QuoteNode(:values) || args[2] === :values || args[2] === 1)
            push!(old_values_ssas, i)
        elseif has_snap && (callee === Base.getindex || callee === Core.getfield) &&
               length(args) == 2 && args[1] isa SSAValue && (args[1].id in old_values_ssas) &&
               args[2] isa Integer
            slot = Int(args[2])
            if haskey(snap_terms, slot)
                p_len[i] = snap_terms[slot]
            end
        elseif callee === Base.length && length(args) == 1 &&
               (_is_vector_type(pir, args[1]) || _is_memory_type(pir, args[1]))
            at = map_val(args[1])
            at !== nothing && (p_len[i] = LenTerm(at, 0))
        elseif (callee === Base.:(+) || callee === Base.Intrinsics.add_int) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                if a2[1] isa ConstTerm
                    c_add, o1 = Base.Checked.add_with_overflow(a2[1].val, a2[2])
                    if !o1
                        if a1[1] isa ConstTerm
                            v1, o2 = Base.Checked.add_with_overflow(a1[1].val, a1[2])
                            v2, o3 = Base.Checked.add_with_overflow(v1, c_add)
                            (!o2 && !o3) && (p_len[i] = ConstTerm(v2))
                        else
                            noff, o2 = Base.Checked.add_with_overflow(a1[2], c_add)
                            !o2 && (p_affine[i] = (a1[1], noff))
                        end
                    end
                elseif a1[1] isa ConstTerm
                    c_add, o1 = Base.Checked.add_with_overflow(a1[1].val, a1[2])
                    if !o1
                        noff, o2 = Base.Checked.add_with_overflow(a2[2], c_add)
                        !o2 && (p_affine[i] = (a2[1], noff))
                    end
                end
            end
        elseif (callee === Base.:(-) || callee === Base.Intrinsics.sub_int) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing && a2[1] isa ConstTerm
                c_sub, o1 = Base.Checked.add_with_overflow(a2[1].val, a2[2])
                if !o1
                    if a1[1] isa ConstTerm
                        v1, o2 = Base.Checked.add_with_overflow(a1[1].val, a1[2])
                        v2, o3 = Base.Checked.sub_with_overflow(v1, c_sub)
                        (!o2 && !o3) && (p_len[i] = ConstTerm(v2))
                    else
                        noff, o2 = Base.Checked.sub_with_overflow(a1[2], c_sub)
                        !o2 && (p_affine[i] = (a1[1], noff))
                    end
                end
            end
        elseif callee === Base.isempty && length(args) == 1 &&
               (_is_vector_type(pir, args[1]) || _is_memory_type(pir, args[1]))
            at = map_val(args[1])
            # `isempty(v)` <==> `length(v) <= 0` (since `length(v) >= 0`); `!isempty(v)` <==> `1 <= length(v)`!
            at !== nothing && (p_bool[i] = (:le, LenTerm(at, 0), ConstTerm(0)))
        elseif callee === Base.checkbounds && length(args) == 3
            a1t = try singleton_type(argextype(args[1], pir)) catch; nothing end
            if a1t === Bool && _is_array_or_memory_type(pir, args[2])
                tgt = map_val(args[2])
                idx = map_val(args[3])
                if tgt !== nothing && idx !== nothing
                    elT = _array_eltype(pir, args[3])
                    if elT <: Integer && elT !== Bool && _is_array_or_memory_type(pir, args[3])
                        p_bool[i] = (:checkbounds_arr, tgt, idx, elT, 0, 0)
                    elseif (try widenconst(argextype(args[3], pir)) catch; Any end) <: Integer
                        p_bool[i] = (:checkbounds_scalar, tgt, idx, 0)
                    end
                end
            end
        elseif callee === Base.mightalias && length(args) == 2
            t1, t2 = map_val(args[1]), map_val(args[2])
            if t1 !== nothing && t2 !== nothing &&
               _is_array_or_memory_type(pir, args[1]) && _is_array_or_memory_type(pir, args[2])
                p_bool[i] = (:mightalias, t1, t2, 0)
            end
        elseif (callee === Core.:(===) || callee === Base.:(!==)) && length(args) == 2 &&
               _is_array_or_memory_type(pir, args[1]) && _is_array_or_memory_type(pir, args[2])
            t1, t2 = map_val(args[1]), map_val(args[2])
            if t1 !== nothing && t2 !== nothing
                p_bool[i] = callee === Core.:(===) ? (:egal_arr, t1, t2) : (:not, (:egal_arr, t1, t2))
            end
        elseif (callee === Base.:(!) || callee === Base.Intrinsics.not_int) && length(args) == 1
            if args[1] isa SSAValue && haskey(p_bool, args[1].id)
                p_bool[i] = (:not, p_bool[args[1].id])
            end
        elseif (callee === Base.:(&) || callee === Base.Intrinsics.and_int) && length(args) == 2
            if args[1] isa SSAValue && args[2] isa SSAValue &&
               haskey(p_bool, args[1].id) && haskey(p_bool, args[2].id)
                p_bool[i] = (:and, p_bool[args[1].id], p_bool[args[2].id])
            end
        elseif (callee === Base.:(<=) || callee === Base.Intrinsics.sle_int) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                p_bool[i] = (a1[2] == 0 && a2[2] == 0) ? (:le, a1[1], a2[1]) :
                            (:le_off, a1[1], a1[2], a2[1], a2[2])
            end
        elseif (callee === Base.:(<) || callee === Base.Intrinsics.slt_int) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                p_bool[i] = (a1[2] == 0 && a2[2] == 0) ? (:lt, a1[1], a2[1]) :
                            (:lt_off, a1[1], a1[2], a2[1], a2[2])
            end
        elseif callee === Base.:(>=) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                p_bool[i] = (a1[2] == 0 && a2[2] == 0) ? (:le, a2[1], a1[1]) :
                            (:le_off, a2[1], a2[2], a1[1], a1[2])
            end
        elseif callee === Base.:(>) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                p_bool[i] = (a1[2] == 0 && a2[2] == 0) ? (:lt, a2[1], a1[1]) :
                            (:lt_off, a2[1], a2[2], a1[1], a1[2])
            end
        elseif (callee === Base.:(==) || callee === Core.:(===)) && length(args) == 2 &&
               _is_int64(pir, args[1]) && _is_int64(pir, args[2])
            a1, a2 = paffine(args[1]), paffine(args[2])
            if a1 !== nothing && a2 !== nothing
                p_bool[i] = (a1[2] == 0 && a2[2] == 0) ? (:eq, a1[1], a2[1]) :
                            (:eq_off, a1[1], a1[2], a2[1], a2[2])
            end
        end
    end

    # Collect exact conjunctive constraints along a single-path conjunctive predicate
    exact_conjuncts = Any[]
    is_pure_conjunction = true

    for bb_idx in rpo
        bb = pir.cfg.blocks[bb_idx]
        if bb_idx == 1
            st = FactState(arg_names)
        else
            inc = FactState[]
            missing_pred = false
            for p in bb.preds
                p == 0 && continue
                haskey(in_edges, (p, bb_idx)) ? push!(inc, in_edges[(p, bb_idx)]) : (missing_pred = true)
            end
            if isempty(inc) || missing_pred
                st = FactState(arg_names)
                is_pure_conjunction = false
            else
                length(inc) > 1 && (is_pure_conjunction = false)
                st = _copy_state(inc[1])
                for k in 2:length(inc); st = _join_states(st, inc[k]); end
            end
        end

        last_st = pir.stmts.stmt[bb.stmts.stop]
        if last_st isa GotoIfNot
            cf = last_st.cond isa SSAValue ? get(p_bool, last_st.cond.id, nothing) : nothing
            if cf === nothing
                has_unmodeled_cond = true
                is_pure_conjunction = false
            else
                # In `a && b`, `GotoIfNot(a, ret_false)` jumps to `return false`
                dest_bb = pir.cfg.blocks[last_st.dest]
                dest_last = pir.stmts.stmt[dest_bb.stmts.stop]
                if dest_last isa ReturnNode && isdefined(dest_last, :val) && dest_last.val === false
                    push!(exact_conjuncts, cf)
                else
                    is_pure_conjunction = false
                end
            end
            if bb_idx + 1 <= nbb && (bb_idx + 1) in bb.succs
                st_t = _copy_state(st)
                cf !== nothing && _apply_bool_fact!(st_t, cf, true, line, desc)
                in_edges[(bb_idx, bb_idx + 1)] = st_t
            end
            if last_st.dest in bb.succs
                st_f = _copy_state(st)
                cf !== nothing && _apply_bool_fact!(st_f, cf, false, line, desc)
                in_edges[(bb_idx, last_st.dest)] = st_f
            end
        elseif last_st isa GotoNode
            last_st.label in bb.succs && (in_edges[(bb_idx, last_st.label)] = _copy_state(st))
        elseif last_st isa ReturnNode && isdefined(last_st, :val)
            rv = last_st.val
            if rv === true
                push!(true_return_states, st)
            elseif rv isa SSAValue
                st_t = _copy_state(st)
                cf = get(p_bool, rv.id, nothing)
                if cf !== nothing
                    _apply_bool_fact!(st_t, cf, true, line, desc)
                    push!(exact_conjuncts, cf)
                else
                    has_unmodeled_cond = true
                    is_pure_conjunction = false
                end
                push!(true_return_states, st_t)
            elseif rv !== false
                has_unmodeled_cond = true
                is_pure_conjunction = false
                push!(true_return_states, st)
            end
        else
            bb_idx + 1 <= nbb && (bb_idx + 1) in bb.succs && (in_edges[(bb_idx, bb_idx + 1)] = _copy_state(st))
        end
    end

    joined = if isempty(true_return_states)
        nothing
    else
        j = _copy_state(true_return_states[1])
        for k in 2:length(true_return_states); j = _join_states(j, true_return_states[k]); end
        j
    end
    sufficient = (is_pure_conjunction && !has_unmodeled_cond && length(true_return_states) == 1 &&
                  !isempty(exact_conjuncts) && all(_constraint_is_exportable, exact_conjuncts)) ?
                 exact_conjuncts : nothing
    return (necessary=joined, sufficient=sufficient)
end

function _export_state_facts!(dst::FactState, src::FactState, ret_term::Union{AbstractTerm, Nothing},
                              arg_map::Dict{Int, AbstractTerm}, line::Int, desc::String;
                              old_h_size::Int=0)
    for (t, (lo, hi)) in src.intervals
        _is_exportable_term(t) || continue
        st_t = _subst_term(t, ret_term, arg_map, dst.h_size, old_h_size)
        st_t !== nothing && _tighten_interval!(dst, st_t, lo, hi)
    end
    for ((a, b), c) in src.diffs
        (_is_exportable_term(a) && _is_exportable_term(b)) || continue
        sa = _subst_term(a, ret_term, arg_map, dst.h_size, old_h_size)
        sb = _subst_term(b, ret_term, arg_map, dst.h_size, old_h_size)
        (sa !== nothing && sb !== nothing) && _add_diff!(dst, sa, sb, c)
    end
    for (arr, eb) in src.elem_bounds
        (_is_exportable_term(arr) && _is_exportable_term(eb.lo) && _is_exportable_term(eb.hi)) || continue
        sarr = _subst_term(arr, ret_term, arg_map, dst.h_size, old_h_size)
        slo  = _subst_term(eb.lo, ret_term, arg_map, dst.h_size, old_h_size)
        shi  = _subst_term(eb.hi, ret_term, arg_map, dst.h_size, old_h_size)
        if sarr !== nothing && slo !== nothing && shi !== nothing
            dst.elem_bounds[_canon(dst, sarr)] = ElemBound(
                slo, shi, dst.h_size, _data_ver(dst, eb.elem_type),
                eb.elem_type, line, desc)
            dst.established_notes[_canon(dst, sarr)] = "known at line $line: $desc"
        end
    end
    for (a, b) in src.non_aliasing
        (_is_exportable_term(a) && _is_exportable_term(b)) || continue
        sa = _subst_term(a, ret_term, arg_map, dst.h_size, old_h_size)
        sb = _subst_term(b, ret_term, arg_map, dst.h_size, old_h_size)
        (sa !== nothing && sb !== nothing && sa != sb) && push!(dst.non_aliasing, (_canon(dst, sa), _canon(dst, sb)))
    end
    for (a, b) in src.not_egal
        (_is_exportable_term(a) && _is_exportable_term(b)) || continue
        sa = _subst_term(a, ret_term, arg_map, dst.h_size, old_h_size)
        sb = _subst_term(b, ret_term, arg_map, dst.h_size, old_h_size)
        (sa !== nothing && sb !== nothing && sa != sb) && push!(dst.not_egal, (_canon(dst, sa), _canon(dst, sb)))
    end
    return dst
end

# Check whether `t + off` provably cannot overflow or underflow `Int64` in `st`.
function _term_offset_no_ovf(st::FactState, t::AbstractTerm, off::Int64)
    off == 0 && return true
    lo, hi = _get_interval(st, t)
    if off > 0
        _, ovf = Base.Checked.add_with_overflow(hi, off)
        return !ovf
    else
        _, ovf = Base.Checked.add_with_overflow(lo, off)
        return !ovf
    end
end

# Check whether a single conjunctive constraint `cf` is proved by `st` under `(ret_term, arg_map)`
function _proves_constraint(st::FactState, cf, ret_term::Union{AbstractTerm, Nothing}, arg_map::Dict{Int, AbstractTerm})
    k = cf[1]
    if k === :and
        return _proves_constraint(st, cf[2], ret_term, arg_map) && _proves_constraint(st, cf[3], ret_term, arg_map)
    elseif k === :not
        inner = cf[2]
        if inner[1] === :le
            return _proves_constraint(st, (:lt, inner[3], inner[2]), ret_term, arg_map)
        elseif inner[1] === :lt
            return _proves_constraint(st, (:le, inner[3], inner[2]), ret_term, arg_map)
        elseif inner[1] === :le_off
            return _proves_constraint(st, (:lt_off, inner[4], inner[5], inner[2], inner[3]), ret_term, arg_map)
        elseif inner[1] === :lt_off
            return _proves_constraint(st, (:le_off, inner[4], inner[5], inner[2], inner[3]), ret_term, arg_map)
        elseif inner[1] === :mightalias
            sa = _subst_term(inner[2], ret_term, arg_map, st.h_size)
            sb = _subst_term(inner[3], ret_term, arg_map, st.h_size)
            return sa !== nothing && sb !== nothing && _is_non_aliasing(st, sa, sb)
        elseif inner[1] === :egal_arr
            sa = _subst_term(inner[2], ret_term, arg_map, st.h_size)
            sb = _subst_term(inner[3], ret_term, arg_map, st.h_size)
            return sa !== nothing && sb !== nothing && _is_not_egal(st, sa, sb)
        end
        return false
    elseif k === :le
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        sb = _subst_term(cf[3], ret_term, arg_map, st.h_size)
        return sa !== nothing && sb !== nothing && _proves_le(st, sa, sb)
    elseif k === :lt
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        sb = _subst_term(cf[3], ret_term, arg_map, st.h_size)
        return sa !== nothing && sb !== nothing && _proves_lt(st, sa, sb)
    elseif k === :eq
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        sb = _subst_term(cf[3], ret_term, arg_map, st.h_size)
        return sa !== nothing && sb !== nothing && _proves_le(st, sa, sb) && _proves_le(st, sb, sa)
    elseif k === :le_off
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        o1 = cf[3]::Int64
        sb = _subst_term(cf[4], ret_term, arg_map, st.h_size)
        o2 = cf[5]::Int64
        (sa === nothing || sb === nothing) && return false
        (_term_offset_no_ovf(st, sa, o1) && _term_offset_no_ovf(st, sb, o2)) || return false
        c, ovf = Base.Checked.sub_with_overflow(o2, o1)
        return !ovf && _proves_diff(st, sa, sb, c)
    elseif k === :lt_off
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        o1 = cf[3]::Int64
        sb = _subst_term(cf[4], ret_term, arg_map, st.h_size)
        o2 = cf[5]::Int64
        (sa === nothing || sb === nothing) && return false
        (_term_offset_no_ovf(st, sa, o1) && _term_offset_no_ovf(st, sb, o2)) || return false
        c1, ovf1 = Base.Checked.sub_with_overflow(o2, o1)
        c, ovf2 = Base.Checked.sub_with_overflow(c1, Int64(1))
        return !ovf1 && !ovf2 && _proves_diff(st, sa, sb, c)
    elseif k === :eq_off
        sa = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        o1 = cf[3]::Int64
        sb = _subst_term(cf[4], ret_term, arg_map, st.h_size)
        o2 = cf[5]::Int64
        (sa === nothing || sb === nothing) && return false
        (_term_offset_no_ovf(st, sa, o1) && _term_offset_no_ovf(st, sb, o2)) || return false
        c, ovf1 = Base.Checked.sub_with_overflow(o2, o1)
        nc, ovf2 = Base.Checked.sub_with_overflow(o1, o2)
        return !ovf1 && !ovf2 && _proves_diff(st, sa, sb, c) && _proves_diff(st, sb, sa, nc)
    elseif k === :checkbounds_arr
        stgt = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        sidx = _subst_term(cf[3], ret_term, arg_map, st.h_size)
        if stgt !== nothing && sidx !== nothing
            cidx = _canon(st, sidx)
            if haskey(st.elem_bounds, cidx)
                eb = st.elem_bounds[cidx]
                return eb.h_size == st.h_size && eb.h_data == _data_ver(st, eb.elem_type) &&
                       _proves_le(st, ConstTerm(1), eb.lo) && _proves_le(st, eb.hi, LenTerm(_canon(st, stgt), st.h_size))
            end
        end
        return false
    elseif k === :checkbounds_scalar
        stgt = _subst_term(cf[2], ret_term, arg_map, st.h_size)
        sidx = _subst_term(cf[3], ret_term, arg_map, st.h_size)
        if stgt !== nothing && sidx !== nothing
            return _proves_inbounds(st, sidx, LenTerm(_canon(st, stgt), st.h_size))
        end
        return false
    end
    return false
end

# Thread-safe memoized predicate summary cache: `(pf, pf_argtypes, world, is_ensures, sf)` -> `(necessary, sufficient)`
const _CACHE_LOCK = Base.ReentrantLock()
const _PRED_SUMMARY_CACHE = Dict{Tuple{Any, Tuple, UInt, Bool, Any}, Any}()

function _get_pred_summary(@nospecialize(pf), @nospecialize(pf_argtypes::Tuple),
                           world::UInt, is_ensures::Bool,
                           @nospecialize(sf), @nospecialize(sf_argtypes::Tuple),
                           arg_names::Dict{Int, Symbol}, line::Int, desc::String)
    key = (pf, pf_argtypes, world, is_ensures, sf)
    cached = Base.@lock _CACHE_LOCK get(_PRED_SUMMARY_CACHE, key, nothing)
    cached !== nothing && return cached

    snap_terms = nothing
    eff_argtypes = pf_argtypes
    if sf !== nothing
        sirs = try _get_ircode(sf, sf_argtypes; optimize_until="CC: COMPACT_1", world=world) catch; Any[] end
        (isempty(sirs) || !(sirs[1].first isa IRCode)) && return nothing
        sir = sirs[1].first::IRCode
        srt = sirs[1].second
        st_extracted = _extract_snapshot_terms(sir)
        isempty(st_extracted) && return nothing
        snap_terms = st_extracted
        eff_argtypes = (pf_argtypes[1], srt, pf_argtypes[2:end]...)
    end

    pirs = try _get_ircode(pf, eff_argtypes; optimize_until="CC: COMPACT_1", world=world) catch; Any[] end
    (isempty(pirs) || !(pirs[1].first isa IRCode)) && return nothing
    pir = pirs[1].first::IRCode
    res = _analyze_predicate_ir(pir, arg_names, line, desc; is_ensures=is_ensures, snap_terms=snap_terms)
    Base.@lock _CACHE_LOCK begin
        length(_PRED_SUMMARY_CACHE) > 2048 && empty!(_PRED_SUMMARY_CACHE)
        _PRED_SUMMARY_CACHE[key] = res
    end
    return res
end

function _extract_predicate_facts_sound!(caller_st::FactState, pir::IRCode, line::Int, desc::String)
    res = _analyze_predicate_ir(pir, caller_st.arg_names, line, "@requires $desc"; is_ensures=false)
    res.necessary === nothing && return caller_st
    arg_map = Dict{Int, AbstractTerm}(i => ArgTerm(i) for i in 2:max(length(pir.argtypes), 16))
    return _export_state_facts!(caller_st, res.necessary, nothing, arg_map, line, "@requires $desc")
end

# Refine an integer merge `PhiNode` `%phi_id` when a comparison (`a <= b` or `a < b`)
# rules out all incoming branches except one (handles `UnitRange(c1, c2)` diamond PHIs!).
function _refine_int_phi_from_cmp!(st::FactState, a::AbstractTerm, b::AbstractTerm, is_strict::Bool)
    if a isa SSATerm && haskey(st.int_phi_branches, a.id)
        branches = st.int_phi_branches[a.id]
        surviving = Tuple{AbstractTerm, FactState}[]
        for (vt, pst) in branches
            # We learned `a <= b` (or `a < b`). Branch is contradicted if `pst` proves `b < vt` (or `b <= vt`).
            contradicted = is_strict ? _proves_le(pst, b, vt) : _proves_lt(pst, b, vt)
            contradicted || push!(surviving, (vt, pst))
        end
        if length(surviving) == 1
            vt, pst = surviving[1]
            _add_eq!(st, a, vt)
            _import_pure_facts!(st, pst)
        end
    end
    if b isa SSATerm && haskey(st.int_phi_branches, b.id)
        branches = st.int_phi_branches[b.id]
        surviving = Tuple{AbstractTerm, FactState}[]
        for (vt, pst) in branches
            # We learned `a <= b` (or `a < b`). Branch is contradicted if `pst` proves `vt < a` (or `vt <= a`).
            contradicted = is_strict ? _proves_le(pst, vt, a) : _proves_lt(pst, vt, a)
            contradicted || push!(surviving, (vt, pst))
        end
        if length(surviving) == 1
            vt, pst = surviving[1]
            _add_eq!(st, b, vt)
            _import_pure_facts!(st, pst)
        end
    end
    return st
end

function _apply_bool_fact!(st::FactState, fact, truth::Bool, line::Int, desc::String)
    fact === nothing && return st
    kind = fact[1]
    if kind === :not
        return _apply_bool_fact!(st, fact[2], !truth, line, desc)
    elseif kind === :and
        if truth
            _apply_bool_fact!(st, fact[2], true, line, desc)
            _apply_bool_fact!(st, fact[3], true, line, desc)
        end
        return st
    elseif kind === :le
        a, b = fact[2], fact[3]
        if truth
            _add_diff!(st, a, b, Int64(0))
            _refine_int_phi_from_cmp!(st, a, b, false)
        else
            _add_diff!(st, b, a, Int64(-1))
            _refine_int_phi_from_cmp!(st, b, a, true)
        end
    elseif kind === :lt
        a, b = fact[2], fact[3]
        if truth
            _add_diff!(st, a, b, Int64(-1))
            _refine_int_phi_from_cmp!(st, a, b, true)
        else
            _add_diff!(st, b, a, Int64(0))
            # If `a` is a `UnitRange(start, stop)` clamped stop (`ifelse(start <= stop, stop, start - 1)`)
            # and `!(a < start)` (i.e. `a >= start`), then `a == stop` and `start <= stop`!
            if a isa SSATerm && haskey(st.bool_exprs, a.id)
                uf = st.bool_exprs[a.id]
                if uf[1] === :unitrange_stop && _canon(st, uf[2]) == _canon(st, b)
                    _add_eq!(st, a, uf[3])
                    _add_diff!(st, uf[2], uf[3], Int64(0))
                end
            end
            _refine_int_phi_from_cmp!(st, b, a, false)
        end
    elseif kind === :eq
        a, b = fact[2], fact[3]
        if truth
            _add_eq!(st, a, b)
        else
            if _proves_le(st, a, b)
                _add_diff!(st, a, b, Int64(-1))
            elseif _proves_le(st, b, a)
                _add_diff!(st, b, a, Int64(-1))
            end
        end
    elseif kind === :le_off
        a, o1, b, o2 = fact[2], fact[3]::Int64, fact[4], fact[5]::Int64
        if !truth
            return _apply_bool_fact!(st, (:lt_off, b, o2, a, o1), true, line, desc)
        end
        # Soundness under Int64 wrap:
        # - LHS `a + o1`: safe if `o1 <= 0` (underflow makes LHS larger, strengthening `<=`), or no-overflow when `o1 > 0`.
        # - RHS `b + o2`: safe if `o2 >= 0` (overflow makes RHS smaller, strengthening `<=`), or no-underflow when `o2 < 0`.
        lhs_safe = o1 <= 0 || _term_offset_no_ovf(st, a, o1)
        rhs_safe = o2 >= 0 || _term_offset_no_ovf(st, b, o2)
        if lhs_safe && rhs_safe
            c, ovf = Base.Checked.sub_with_overflow(o2, o1)
            !ovf && _add_diff!(st, a, b, c)
        end
    elseif kind === :lt_off
        a, o1, b, o2 = fact[2], fact[3]::Int64, fact[4], fact[5]::Int64
        if !truth
            return _apply_bool_fact!(st, (:le_off, b, o2, a, o1), true, line, desc)
        end
        lhs_safe = o1 <= 0 || _term_offset_no_ovf(st, a, o1)
        rhs_safe = o2 >= 0 || _term_offset_no_ovf(st, b, o2)
        if lhs_safe && rhs_safe
            c1, ovf1 = Base.Checked.sub_with_overflow(o2, o1)
            c, ovf2 = Base.Checked.sub_with_overflow(c1, Int64(1))
            (!ovf1 && !ovf2) && _add_diff!(st, a, b, c)
        end
    elseif kind === :eq_off
        a, o1, b, o2 = fact[2], fact[3]::Int64, fact[4], fact[5]::Int64
        if truth
            _apply_bool_fact!(st, (:le_off, a, o1, b, o2), true, line, desc)
            _apply_bool_fact!(st, (:le_off, b, o2, a, o1), true, line, desc)
        end
    elseif kind === :ult_bounds
        # SOUNDNESS: `ult_int(UInt(idx - 1), UInt(len))` implies `1 <= idx <= len` ONLY when `len >= 0`!
        idx, len = fact[2], fact[3]
        if truth && _proves_ge(st, len, Int64(0))
            _tighten_interval!(st, idx, Int64(1), typemax(Int64))
            _add_diff!(st, idx, len, Int64(0))
        end
    elseif kind === :checkbounds_scalar
        tgt, idx, hs = fact[2], fact[3], fact[4]
        if truth && hs == st.h_size
            lt = LenTerm(tgt, st.h_size)
            _tighten_interval!(st, idx, Int64(1), typemax(Int64))
            _add_diff!(st, idx, lt, Int64(0))
        end
    elseif kind === :checkbounds_arr
        tgt, idx_arr, elT, hs, hd = fact[2], fact[3], fact[4], fact[5], fact[6]
        if truth && hs == st.h_size && hd == _data_ver(st, elT)
            lt = LenTerm(tgt, st.h_size)
            st.elem_bounds[_canon(st, idx_arr)] = ElemBound(
                ConstTerm(1), lt, st.h_size, hd, elT, line, desc)
            st.established_notes[_canon(st, idx_arr)] = "known at line $line: $desc"
        end
    elseif kind === :mightalias
        a, b, hs = _canon(st, fact[2]), _canon(st, fact[3]), fact[4]
        if !truth && hs == st.h_size && a != b
            push!(st.non_aliasing, (a, b))
        end
    elseif kind === :egal_arr
        a, b = _canon(st, fact[2]), _canon(st, fact[3])
        if !truth && a != b
            push!(st.not_egal, (a, b))
        end
    end
    return st
end

# ============================================================================
# 6. Natural Loops & Sound Inductive Loop Invariant Verification
# ============================================================================

function _unwrap_trivial_phi(ir::IRCode, x)
    seen = 0
    while x isa SSAValue && x.id >= 1 && x.id <= length(ir.stmts) && seen < 8
        st = ir.stmts.stmt[x.id]
        if st isa PhiNode
            uniq = nothing
            n_assigned = 0
            all_same = true
            for k in 1:length(st.edges)
                isassigned(st.values, k) || continue
                v = st.values[k]
                if n_assigned == 0
                    uniq = v
                elseif uniq != v
                    all_same = false
                    break
                end
                n_assigned += 1
            end
            if n_assigned >= 1 && all_same
                x = uniq
                seen += 1
                continue
            end
        elseif st isa PiNode
            x = st.val
            seen += 1
            continue
        end
        break
    end
    return x
end

function _find_natural_loops(ir::IRCode)
    domtree = construct_domtree(ir)
    nbb = length(ir.cfg.blocks)
    loop_bodies = Dict{Int, Set{Int}}()
    for bb_idx in 1:nbb
        for succ in ir.cfg.blocks[bb_idx].succs
            if dominates(domtree, succ, bb_idx)
                body = get!(loop_bodies, succ, Set{Int}([succ]))
                work = Int[bb_idx]
                while !isempty(work)
                    cur = pop!(work)
                    if !(cur in body)
                        push!(body, cur)
                        for p in ir.cfg.blocks[cur].preds
                            p > 0 && !(p in body) && push!(work, p)
                        end
                    end
                end
            end
        end
    end
    return loop_bodies
end

# Uses the shared `_classify_stmt_effect` classifier with staleness checks for loop writes!
# SOUNDNESS: If a `memoryrefset!`/`memoryrefunset!` inside `body_bbs` writes through a ref loaded
# outside `body_bbs` that is stale relative to `pre_st.h_size`, or cannot be traced strictly inside
# `body_bbs` to a fresh `getfield(arr, :ref)`, conservatively report `owner = nothing` (havocs all `elT`).
function _loop_written_effects(ir::IRCode, body_bbs::Set{Int}, pre_st::Union{FactState, Nothing}=nothing)
    written_targets = Tuple{Union{AbstractTerm, Nothing}, Any}[]
    has_havoc = false
    havoc_reason = ""
    for bb_idx in body_bbs
        for i in ir.cfg.blocks[bb_idx].stmts
            eff_kind, info, elT = _classify_stmt_effect(ir, i)
            if eff_kind === :havoc
                has_havoc = true
                isempty(havoc_reason) && (havoc_reason = string(info))
            elseif eff_kind === :element_write
                owner = info
                stmt = ir.stmts.stmt[i]
                callee = _resolve_callee(stmt, ir)
                args = _call_args(stmt)
                if (callee === Core.memoryrefset! || callee === Core.memoryrefunset!) && !isempty(args)
                    ref_arg = args[1]
                    owner = nothing
                    cur = ref_arg
                    seen = 0
                    while cur isa SSAValue && cur.id >= 1 && cur.id <= length(ir.stmts) && seen < 8
                        cur_bb = block_for_inst(ir, cur.id)
                        if !(cur_bb in body_bbs)
                            if pre_st !== nothing
                                rinfo = get(pre_st.memref_owner, _canon(pre_st, SSATerm(cur.id)), nothing)
                                if rinfo !== nothing && rinfo[2] == pre_st.h_size
                                    owner = _canon(pre_st, rinfo[1])
                                end
                            end
                            break
                        end
                        cst = ir.stmts.stmt[cur.id]
                        ccallee = _resolve_callee(cst, ir)
                        cargs = _call_args(cst)
                        if ccallee === Core.memoryrefnew && length(cargs) >= 1
                            cur = cargs[1]
                            seen += 1
                        elseif ccallee === Core.getfield && length(cargs) >= 2 &&
                               (cargs[2] === QuoteNode(:ref) || cargs[2] === :ref) &&
                               _is_array_or_memory_type(ir, cargs[1])
                            owner = _val_to_term(cargs[1])
                            break
                        else
                            break
                        end
                    end
                    if owner === nothing && !(ref_arg isa SSAValue) && _is_array_or_memory_type(ir, ref_arg)
                        owner = _val_to_term(ref_arg)
                    end
                end
                push!(written_targets, (owner, elT))
            end
        end
    end
    return (written_targets=written_targets, has_havoc=has_havoc, havoc_reason=havoc_reason)
end

struct _InductiveCand
    kind::Symbol         # :var_lb | :var_ub | :phi_diff | :sum_lb | :sum_ub
    phi1_id::Int         # primary header phi SSA id
    phi2_id::Int         # secondary header phi SSA id (0 for :var_lb / :var_ub)
    bound1::AbstractTerm # bound for :var_lb/:var_ub, e1 for :sum_lb, upper u for :sum_ub, ConstTerm(0) for :phi_diff
    bound2::AbstractTerm # e2 for :sum_lb, ConstTerm(0) otherwise
    offset::Int64        # c for :phi_diff (phi1 - phi2 <= c) or :sum_ub (phi1 + phi2 <= bound1 + c)
end

function _phi_back_term(ir::IRCode, phi::PhiNode, bp::Int)
    for k in 1:length(phi.edges)
        if Int(phi.edges[k]) == bp && isassigned(phi.values, k)
            v = _unwrap_trivial_phi(ir, phi.values[k])
            return _val_to_term(v)
        end
    end
    return nothing
end

function _check_cand(st::FactState, c::_InductiveCand, val1::AbstractTerm, val2::Union{AbstractTerm, Nothing}=nothing)
    if c.kind === :var_lb
        return _proves_le(st, c.bound1, val1)
    elseif c.kind === :var_ub
        return _proves_le(st, val1, c.bound1)
    elseif c.kind === :phi_diff
        val2 === nothing && return false
        return _proves_diff(st, val1, val2, c.offset)
    elseif c.kind === :sum_lb
        val2 === nothing && return false
        # Prove `val1 + val2 >= phi1 + phi2` (which by IH >= bound1 + bound2):
        # `(phi1 - val1) + (phi2 - val2) <= 0`
        d1 = _best_diff(st, SSATerm(c.phi1_id), val1)
        d2 = _best_diff(st, SSATerm(c.phi2_id), val2)
        if d1 !== nothing && d2 !== nothing
            s = _safe_add_diff(d1, d2)
            s !== nothing && s <= 0 && return true
        end
        return false
    elseif c.kind === :sum_ub
        val2 === nothing && return false
        return _proves_sum_upper(st, val1, val2, c.bound1, c.offset)
    end
    return false
end

function _apply_cand!(st::FactState, c::_InductiveCand)
    pt1 = SSATerm(c.phi1_id)
    if c.kind === :var_lb
        _add_diff!(st, c.bound1, pt1, Int64(0))
    elseif c.kind === :var_ub
        _add_diff!(st, pt1, c.bound1, Int64(0))
    elseif c.kind === :phi_diff
        _add_diff!(st, pt1, SSATerm(c.phi2_id), c.offset)
    elseif c.kind === :sum_lb
        push!(st.sum_lower, (pt1, SSATerm(c.phi2_id), c.bound1, c.bound2))
    elseif c.kind === :sum_ub
        _add_sum_upper!(st, pt1, SSATerm(c.phi2_id), c.bound1, c.offset)
    end
    return st
end

function _apply_all_cands!(st::FactState, cands::Vector{_InductiveCand})
    for c in cands
        c.kind === :sum_lb || _apply_cand!(st, c)
    end
    for c in cands
        c.kind === :sum_lb && _apply_cand!(st, c)
    end
    _propagate_sum_lower!(st)
    return st
end

function _propose_loop_candidates(ir::IRCode, header_bb::Int, body_bbs::Set{Int},
                                  entry_st::FactState, in_edges::Dict{Tuple{Int, Int}, FactState},
                                  dead_edges::Set{Tuple{Int, Int}})
    hblock = ir.cfg.blocks[header_bb]
    cands = _InductiveCand[]

    sorted_bbs = sort!(collect(body_bbs))
    cmp_targets = Dict{Int, Vector{AbstractTerm}}()
    for bb_idx in sorted_bbs
        for i in ir.cfg.blocks[bb_idx].stmts
            st = ir.stmts.stmt[i]
            callee = _resolve_callee(st, ir)
            args = _call_args(st)
            length(args) == 2 || continue
            if callee === Core.:(===) || callee === Base.Intrinsics.eq_int ||
               callee === Base.Intrinsics.sle_int || callee === Base.Intrinsics.slt_int
                a1 = _unwrap_trivial_phi(ir, args[1])
                a2 = _unwrap_trivial_phi(ir, args[2])
                if a1 isa SSAValue
                    t2 = _val_to_term(a2)
                    t2 !== nothing && push!(get!(cmp_targets, a1.id, AbstractTerm[]), _canon(entry_st, t2))
                end
                if a2 isa SSAValue
                    t1 = _val_to_term(a1)
                    t1 !== nothing && push!(get!(cmp_targets, a2.id, AbstractTerm[]), _canon(entry_st, t1))
                end
            end
        end
    end

    # Collect known structural `LenTerm`s at `entry_st.h_size` as candidate upper bounds
    known_lens = AbstractTerm[]
    for t in keys(entry_st.intervals)
        if t isa LenTerm && t.h_size == entry_st.h_size && !(t in known_lens)
            push!(known_lens, t)
        end
    end
    for ((a, b), _) in entry_st.diffs
        if a isa LenTerm && a.h_size == entry_st.h_size && !(a in known_lens)
            push!(known_lens, a)
        end
        if b isa LenTerm && b.h_size == entry_st.h_size && !(b in known_lens)
            push!(known_lens, b)
        end
    end
    for (_, (arr_t, is_vec, hs)) in entry_st.size_tuple_info
        if is_vec && hs == entry_st.h_size
            lt = LenTerm(arr_t, hs)
            lt in known_lens || push!(known_lens, lt)
        end
    end

    header_phis = Int[]
    int_header_phis = Int[]
    phi_entry_terms = Dict{Int, Vector{Tuple{Int, AbstractTerm}}}()
    phi_entry_map = Dict{Int, Dict{Int, AbstractTerm}}()
    phi_sig = Dict{Int, Tuple{Any, Any}}()
    for idx in hblock.stmts
        phi = ir.stmts.stmt[idx]
        phi isa PhiNode || break
        push!(header_phis, idx)
        _is_int64(ir, SSAValue(idx)) && push!(int_header_phis, idx)
        ent = Tuple{Int, AbstractTerm}[]
        emap = Dict{Int, AbstractTerm}()
        e_raw = Any[]
        b_raw = Any[]
        for k in 1:length(phi.edges)
            isassigned(phi.values, k) || continue
            pred = Int(phi.edges[k])
            v = _unwrap_trivial_phi(ir, phi.values[k])
            if pred in body_bbs
                push!(b_raw, (pred, v))
            else
                push!(e_raw, (pred, v))
                vt = _val_to_term(v)
                if vt !== nothing
                    push!(ent, (pred, vt))
                    emap[pred] = vt
                end
            end
        end
        # SOUNDNESS: Only propose invariants for a header PHI if EVERY live non-body
        # entry predecessor has a valid entry term (never drop `nothing` / `#undef` edges!).
        complete = !(0 in hblock.preds) && all(hblock.preds) do p
            (p in body_bbs) || ((p, header_bb) in dead_edges) || haskey(emap, p)
        end
        if !complete
            empty!(ent)
            empty!(emap)
        end
        phi_entry_terms[idx] = ent
        phi_entry_map[idx] = emap
        phi_sig[idx] = (e_raw, b_raw)
    end

    # 1. Single-variable lower/upper bound candidates
    c0 = ConstTerm(0)
    c1 = ConstTerm(1)
    for idx in header_phis
        ent = phi_entry_terms[idx]
        isempty(ent) && continue

        bound_terms = AbstractTerm[]
        for (_, et) in ent
            cet = _canon(entry_st, et)
            cet in bound_terms || push!(bound_terms, cet)
        end
        for oid in header_phis
            if oid == idx || phi_sig[oid] == phi_sig[idx]
                for bt in get(cmp_targets, oid, AbstractTerm[])
                    bt in bound_terms || push!(bound_terms, bt)
                end
            end
        end
        for lt in known_lens
            lt in bound_terms || push!(bound_terms, lt)
        end
        c0 in bound_terms || push!(bound_terms, c0)
        c1 in bound_terms || push!(bound_terms, c1)

        for bt in bound_terms
            lb_ok = true
            for (pred, et) in ent
                pst = get(in_edges, (pred, header_bb), entry_st)
                if !_proves_le(pst, bt, et)
                    lb_ok = false
                    break
                end
            end
            lb_ok && push!(cands, _InductiveCand(:var_lb, idx, 0, bt, c0, Int64(0)))

            ub_ok = true
            for (pred, et) in ent
                pst = get(in_edges, (pred, header_bb), entry_st)
                if !_proves_le(pst, et, bt)
                    ub_ok = false
                    break
                end
            end
            ub_ok && push!(cands, _InductiveCand(:var_ub, idx, 0, bt, c0, Int64(0)))
        end
    end

    # 2. 2-variable relational candidates across Int64 header PHIs (capped at 8 PHIs for O(1) cost)
    n_int = min(length(int_header_phis), 8)
    for i in 1:n_int
        p1 = int_header_phis[i]
        ent1 = phi_entry_terms[p1]
        emap1 = phi_entry_map[p1]
        isempty(ent1) && continue
        for j in 1:n_int
            i == j && continue
            p2 = int_header_phis[j]
            emap2 = phi_entry_map[p2]
            length(emap1) == length(emap2) || continue

            # 2a. Ordered difference invariants: `p1 < p2` (offset -1) and `p1 <= p2` (offset 0)
            lt_ok = true
            le_ok = true
            all_shared = true
            for (pred, e1) in ent1
                if !haskey(emap2, pred)
                    all_shared = false
                    break
                end
                e2 = emap2[pred]
                pst = get(in_edges, (pred, header_bb), entry_st)
                _proves_diff(pst, e1, e2, Int64(-1)) || (lt_ok = false)
                _proves_le(pst, e1, e2) || (le_ok = false)
                (!lt_ok && !le_ok) && break
            end
            if all_shared
                lt_ok && push!(cands, _InductiveCand(:phi_diff, p1, p2, c0, c0, Int64(-1)))
                le_ok && push!(cands, _InductiveCand(:phi_diff, p1, p2, c0, c0, Int64(0)))
            end

            # Unordered pair invariants (`i < j` only): `:sum_lb` and `:sum_ub`
            i < j || continue
            all_shared || continue

            # 2b. `:sum_lb` (`p1 + p2 >= e1 + e2`) when all entry edges agree on `(e1, e2)`
            if length(ent1) == 1 && phi_sig[p1] != phi_sig[p2]
                pred, e1 = ent1[1]
                e2 = emap2[pred]
                pst = get(in_edges, (pred, header_bb), entry_st)
                ce1, ce2 = _canon(pst, e1), _canon(pst, e2)
                push!(cands, _InductiveCand(:sum_lb, p1, p2, ce1, ce2, Int64(0)))
            end

            # 2c. `:sum_ub` (`p1 + p2 <= u + c`) from entry `sum_upper` bounds
            first_pred, first_e1 = ent1[1]
            first_pst = get(in_edges, (first_pred, header_bb), entry_st)
            seen_su = Set{Tuple{AbstractTerm, Int64}}()
            for ((sx, sy), (su, sc)) in first_pst.sum_upper
                (su, sc) in seen_su && continue
                all_su_ok = true
                for (pred, e1) in ent1
                    e2 = emap2[pred]
                    pst = get(in_edges, (pred, header_bb), entry_st)
                    if !_proves_sum_upper(pst, e1, e2, su, sc)
                        all_su_ok = false
                        break
                    end
                end
                if all_su_ok
                    push!(seen_su, (su, sc))
                    push!(cands, _InductiveCand(:sum_ub, p1, p2, su, c0, sc))
                end
            end
        end
    end

    return cands
end

# ============================================================================
# 7. Task-Local Verify Stack, Callee Cleanliness & Statement Transfer (`_step_stmt!`)
# ============================================================================

const _VERIFY_STACK_KEY = :_ContractsVerifier_verify_stack
const _VERIFY_CYCLE_KEY = :_ContractsVerifier_cycle_hit
# Key includes full `tt_full` (`Tuple{Core.Typeof(f), argtypes...}`) so callable structs with
# different type parameters (`Act{Int}` vs `Act{String}`) NEVER collide in the memo cache!
const _VERIFY_MEMO = Dict{Tuple{Any, UInt, Bool, Any}, VerificationReport}()

function _get_verify_stack()
    tls = task_local_storage()
    st = get(tls, _VERIFY_STACK_KEY, nothing)
    if st isa Vector{Method}
        return st
    end
    v = Method[]
    tls[_VERIFY_STACK_KEY] = v
    return v
end

function _mark_verify_cycle_hit!()
    tls = task_local_storage()
    flags = get(tls, _VERIFY_CYCLE_KEY, nothing)
    if flags isa Vector{Bool}
        for i in 1:length(flags)
            flags[i] = true
        end
    end
    return nothing
end

function _push_cycle_tracker!()
    tls = task_local_storage()
    flags = get(tls, _VERIFY_CYCLE_KEY, nothing)
    if !(flags isa Vector{Bool})
        flags = Bool[]
        tls[_VERIFY_CYCLE_KEY] = flags
    end
    push!(flags, false)
    return flags
end

# Shared call-site contract resolution used by `_step_stmt!`, `_verify_modifies`, and `ContractsPass`.
function _resolve_contract_call(stmt, ir::IRCode, st::FactState, world::UInt, for_codegen::Bool)
    (Meta.isexpr(stmt, :invoke) && !isempty(stmt.args) && stmt.args[1] isa Core.CodeInstance) || return nothing
    ci = stmt.args[1]::Core.CodeInstance
    mi = get_ci_mi(ci)
    mi.def isa Method || return nothing
    cm = mi.def::Method
    cmeta = _trusted_contract_of(cm; world=world, for_codegen=for_codegen)
    cmeta === nothing && return nothing
    raw_params = Base.unwrap_unionall(mi.specTypes).parameters
    callee_argtypes = Tuple(raw_params[2:end])
    args = _call_args(stmt)
    arg_map = Dict{Int, AbstractTerm}()
    if cmeta.has_self_param
        pred_argtypes = Tuple(raw_params[1:end])
        st_self = _val_to_term(stmt.args[2])
        st_self !== nothing && (arg_map[2] = _canon(st, st_self))
        for (ai, av) in enumerate(args)
            at = _val_to_term(av)
            at !== nothing && (arg_map[ai + 2] = _canon(st, at))
        end
    else
        pred_argtypes = callee_argtypes
        for (ai, av) in enumerate(args)
            at = _val_to_term(av)
            at !== nothing && (arg_map[ai + 1] = _canon(st, at))
        end
    end
    return (ci=ci, mi=mi, method=cm, meta=cmeta,
            callee_argtypes=callee_argtypes, pred_argtypes=pred_argtypes, arg_map=arg_map)
end

function _is_report_clean_for_callee(rep::VerificationReport)
    rep.rcjulia_ok || return false
    for o in rep.obligations
        if o.status === :failed || o.status === :needs_precondition
            return false
        end
        if o.status === :skipped &&
           (o.kind === :boundscheck || o.kind === :inbounds_call || o.kind === :callee_requires || o.kind === :modifies)
            return false
        end
    end
    return true
end

# Evaluate all `@requires` clauses of callee `cmeta` against pre-call state `st_pre`.
# Returns `(all_proved::Bool, obligations::Vector{VerificationObligation})`.
function _check_callee_requires_at(st_pre::FactState, cmeta, callee_argtypes::Tuple,
                                   arg_map::Dict{Int, AbstractTerm},
                                   stmt_idx::Int, f_sym::Symbol, ln::Int;
                                   world::UInt=Base.get_world_counter())
    cmod = _contracts_mod()
    obs = VerificationObligation[]
    all_proved = true
    for req_cl in cmeta.requires
        pf = cmod.predicate_function(cmeta, req_cl)
        if pf === nothing
            all_proved = false
            push!(obs, VerificationObligation(:callee_requires, :skipped, stmt_idx, f_sym, ln,
                                              "callee `$(cmeta.func_name)` `@requires $(req_cl.expr_str)` (predicate unavailable)", "", String[]))
            continue
        end
        pres = _get_pred_summary(pf, callee_argtypes, world, false, nothing, (), st_pre.arg_names, ln, req_cl.expr_str)
        if pres === nothing
            all_proved = false
            push!(obs, VerificationObligation(:callee_requires, :skipped, stmt_idx, f_sym, ln,
                                              "callee `$(cmeta.func_name)` `@requires $(req_cl.expr_str)` (predicate IR unavailable)", "", String[]))
            continue
        end
        if pres.sufficient === nothing
            all_proved = false
            push!(obs, VerificationObligation(:callee_requires, :skipped, stmt_idx, f_sym, ln,
                                              "callee `$(cmeta.func_name)` `@requires $(req_cl.expr_str)` (outside Stage 1)", "", String[]))
        else
            ok = true
            for cf in pres.sufficient
                if !_proves_constraint(st_pre, cf, nothing, arg_map)
                    ok = false
                    break
                end
            end
            ok || (all_proved = false)
            push!(obs, VerificationObligation(:callee_requires, ok ? :proved : :failed, stmt_idx, f_sym, ln,
                                              "callee `$(cmeta.func_name)` `@requires $(req_cl.expr_str)`", "", String[]))
        end
    end
    return (all_proved=all_proved, obligations=obs)
end

function _step_stmt!(st::FactState, ir::IRCode, idx::Int, fallback_file::Symbol, fallback_line::Int,
                     warnings::Vector{String}, arg_terms::Vector{ArgTerm},
                     callee_obs::Union{Dict{Int, Vector{VerificationObligation}}, Nothing};
                     world::UInt=Base.get_world_counter(),
                     for_codegen::Bool=false)
    stmt = ir.stmts.stmt[idx]
    lhs = SSATerm(idx)
    f_sym, ln = _stmt_line_info(ir, idx, fallback_file, fallback_line)

    if stmt isa PiNode
        vt = _val_to_term(stmt.val)
        vt !== nothing && (st.aliases[lhs] = _canon(st, vt))
        return st
    elseif stmt isa EnterNode
        return st
    end

    # Track `Expr(:new, Vector{T}, ref, size_tuple)`:
    # Sets `LenTerm(lhs, h_size) == tuple1[size_tuple]`.
    # SOUNDNESS: `%new(Vector, ref, ...)` wraps `ref` (e.g. `vec`/`reshape`), so it is NOT
    # fresh memory! Only copy non-aliasing pairs from `owner(ref)` (created by `memorynew`).
    if Meta.isexpr(stmt, :new) && length(stmt.args) >= 3
        lt = try widenconst(argextype(SSAValue(idx), ir)) catch; Any end
        if lt <: Vector
            sz_t = _val_to_term(stmt.args[3])
            if sz_t !== nothing
                csz = _canon(st, sz_t)
                if haskey(st.tuple1_elem, csz)
                    n_term = st.tuple1_elem[csz]
                    lterm = LenTerm(lhs, st.h_size)
                    _add_eq!(st, lterm, n_term)
                    _tighten_interval!(st, lterm, Int64(0), _MAX_ARRAY_LEN)
                end
            end
            ref_t = _val_to_term(stmt.args[2])
            if ref_t !== nothing
                rinfo = get(st.memref_owner, _canon(st, ref_t), nothing)
                owner = rinfo !== nothing ? _canon(st, rinfo[1]) : _canon(st, ref_t)
                st.memref_owner[lhs] = (owner, st.h_size, ConstTerm(Int64(1)))
                for (a, b) in collect(st.non_aliasing)
                    if a == owner
                        push!(st.non_aliasing, (lhs, b))
                    elseif b == owner
                        push!(st.non_aliasing, (a, lhs))
                    end
                end
            end
            return st
        end
    end

    callee = _resolve_callee(stmt, ir)
    args = _call_args(stmt)

    # Track `Core.tuple(n)` (1-element Int tuple for Vector `:size` field)
    if callee === Core.tuple && length(args) == 1
        nt = _val_to_term(args[1])
        nt !== nothing && (st.tuple1_elem[lhs] = _canon(st, nt))
        return st
    end

    # Track `Core.memorynew(Memory{T}, n)` -> freshly allocated Memory of length `n`!
    if callee === Core.memorynew && length(args) >= 2
        nt = _val_to_term(args[2])
        if nt !== nothing
            lterm = LenTerm(lhs, st.h_size)
            _add_eq!(st, lterm, _canon(st, nt))
            _tighten_interval!(st, lterm, Int64(0), _MAX_ARRAY_LEN)
        end
        for at in arg_terms
            push!(st.non_aliasing, (lhs, at))
        end
        return st
    end

    # Track `Core.getfield` (SOUNDNESS: `LenTerm` strictly for `Vector` / `GenericMemory`,
    # with `h_size` captured at `:size` load time!)
    if callee === Core.getfield && length(args) >= 2
        obj = _val_to_term(args[1])
        fld = args[2] isa QuoteNode ? args[2].value : args[2]
        if obj !== nothing
            cobj = _canon(st, obj)
            if fld === :size && _is_array_or_memory_type(ir, args[1])
                st.size_tuple_info[lhs] = (cobj, _is_vector_type(ir, args[1]), st.h_size)
            elseif fld === :length && _is_memory_type(ir, args[1])
                lt = LenTerm(cobj, st.h_size)
                st.aliases[lhs] = lt
                _tighten_interval!(st, lt, Int64(0), _MAX_ARRAY_LEN)
            elseif fld isa Integer && haskey(st.size_tuple_info, cobj)
                arr_t, is_vec, loaded_hsize = st.size_tuple_info[cobj]
                if is_vec && fld == 1
                    lt = LenTerm(arr_t, loaded_hsize)
                    st.aliases[lhs] = lt
                    _tighten_interval!(st, lt, Int64(0), _MAX_ARRAY_LEN)
                else
                    dt = DimTerm(arr_t, Int(fld), loaded_hsize)
                    st.aliases[lhs] = dt
                    _tighten_interval!(st, dt, Int64(0), _MAX_DIM)
                end
            elseif fld === :ref && _is_array_or_memory_type(ir, args[1])
                st.memref_owner[lhs] = (cobj, st.h_size, ConstTerm(Int64(1)))
            end
        end
        return st
    end

    if callee === Core.memoryrefnew && length(args) >= 1
        rt = _val_to_term(args[1])
        if rt !== nothing
            cr = _canon(st, rt)
            base_info = get(st.memref_owner, cr, nothing)
            if base_info === nothing && _is_memory_type(ir, args[1])
                base_info = (cr, st.h_size, ConstTerm(Int64(1)))
            end
            if base_info !== nothing
                owner_b, hsize_b, idx_b = base_info
                if length(args) == 1
                    st.memref_owner[lhs] = (owner_b, hsize_b, idx_b)
                else
                    new_idx = nothing
                    if idx_b isa ConstTerm && idx_b.val == Int64(1) && _is_int64(ir, args[2])
                        it = _val_to_term(args[2])
                        it !== nothing && (new_idx = _canon(st, it))
                    end
                    st.memref_owner[lhs] = (owner_b, hsize_b, new_idx)
                end
            end
        end
        return st
    end

    if callee === Core.memoryrefget && length(args) >= 1
        rt = _val_to_term(args[1])
        if rt !== nothing
            cr = _canon(st, rt)
            rinfo = get(st.memref_owner, cr, nothing)
            if rinfo !== nothing
                owner_raw, ref_hsize, idx_term = rinfo
                owner = _canon(st, owner_raw)
                # SOUNDNESS: require ref is current (`ref_hsize == st.h_size`) AND slot is
                # provably inbounds (`1 <= idx_term <= length(owner)`) before applying `elem_bounds`!
                if ref_hsize == st.h_size && idx_term !== nothing &&
                   haskey(st.elem_bounds, owner) &&
                   _proves_inbounds(st, idx_term, LenTerm(owner, st.h_size))
                    eb = st.elem_bounds[owner]
                    if eb.h_size == st.h_size && eb.h_data == _data_ver(st, eb.elem_type)
                        _add_diff!(st, eb.lo, lhs, Int64(0))
                        _add_diff!(st, lhs, eb.hi, Int64(0))
                        st.established_notes[lhs] = "loaded from $(_term_name(st, owner)) ($(eb.desc))"
                    end
                end
            end
        end
        return st
    end

    # Arithmetic & bitwise intrinsics (overflow-safe `Int64`)
    if callee === Base.Intrinsics.bitcast && length(args) == 2
        vt = _val_to_term(args[2])
        vt !== nothing && (st.bool_exprs[idx] = (:bitcast_uint, _canon(st, vt)))
        return st
    elseif callee === Base.Intrinsics.sub_int && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        if t1 !== nothing && t2 !== nothing
            t1, t2 = _canon(st, t1), _canon(st, t2)
            t2 isa ConstTerm && t2.val == 1 && (st.bool_exprs[idx] = (:sub1, t1))
            t2_le_t1 = _proves_le(st, t2, t1)
            if t2_le_t1
                st.unsigned_diff[lhs] = (t1, t2)
            end
            lo1, hi1 = _get_interval(st, t1)
            lo2, hi2 = _get_interval(st, t2)
            rlo, o1 = Base.Checked.sub_with_overflow(lo1, hi2)
            rhi, o2 = Base.Checked.sub_with_overflow(hi1, lo2)
            exact_sub = false
            exact_lo = typemin(Int64)
            exact_hi = typemax(Int64)
            if t2_le_t1 && _proves_le(st, t1, t2)
                exact_sub = true
                exact_lo = Int64(0)
                exact_hi = Int64(0)
            elseif !o1 && !o2
                exact_sub = true
                exact_lo = t2_le_t1 ? max(rlo, Int64(0)) : rlo
                exact_hi = rhi
            elseif t2_le_t1 && lo1 >= 0 && lo2 >= 0
                # `0 <= t2 <= t1 <= hi1 <= typemax(Int64)` => `0 <= t1 - t2 <= hi1 - lo2 <= hi1` (no overflow!)
                exact_sub = true
                exact_lo = Int64(0)
                exact_hi = !o2 ? rhi : hi1
            end
            if exact_sub
                _tighten_interval!(st, lhs, exact_lo, exact_hi)
                if t2 isa ConstTerm
                    t2.val != typemin(Int64) && _add_diff!(st, lhs, t1, -t2.val)
                    _add_diff!(st, t1, lhs, t2.val)
                else
                    lo2 >= 0 && _add_diff!(st, lhs, t1, -lo2)
                    _add_sum_upper!(st, lhs, t2, t1, Int64(0))
                    # Sum-upper cancellation: if `t1 + other <= su + sc` and `z == other + w + aoff`
                    # with `w - t2 <= dw`, then `lhs + z == (t1 - t2) + (other + w + aoff) <= su + sc + dw + aoff`!
                    if !isempty(st.sum_upper) && !isempty(st.add_decomp)
                        for ((sx, sy), (su, sc)) in collect(st.sum_upper)
                            if sx == t1 || sy == t1
                                other = sx == t1 ? sy : sx
                                for (z, (ax, ay, aoff)) in st.add_decomp
                                    w = ax == other ? ay : (ay == other ? ax : nothing)
                                    w === nothing && continue
                                    dw = _best_diff(st, w, t2)
                                    dw === nothing && continue
                                    d1 = _safe_add_diff(dw, aoff)
                                    d2 = d1 === nothing ? nothing : _safe_add_diff(sc, d1)
                                    if d2 !== nothing && d2 <= Int64(1024)
                                        _add_sum_upper!(st, lhs, z, su, d2)
                                    end
                                end
                            end
                        end
                    end
                end
            end
        end
        return st
    elseif callee === Base.Intrinsics.add_int && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        if t1 !== nothing && t2 !== nothing
            t1, t2 = _canon(st, t1), _canon(st, t2)
            lo1, hi1 = _get_interval(st, t1)
            lo2, hi2 = _get_interval(st, t2)
            if lo1 >= 0 && lo2 >= 0
                st.nonneg_sum[lhs] = (t1, t2)
            end

            # Midpoint pattern: `lo + ((hi - lo) >>> 1)` when `lo <= hi` (never overflows Int64!)
            hd_pair = nothing
            if haskey(st.half_diff, t2) && st.half_diff[t2][2] == t1
                hd_pair = st.half_diff[t2]
            elseif haskey(st.half_diff, t1) && st.half_diff[t1][2] == t2
                hd_pair = st.half_diff[t1]
            end
            if hd_pair !== nothing
                hi_m, lo_m = hd_pair
                _add_diff!(st, lo_m, lhs, Int64(0))
                _add_diff!(st, lhs, hi_m, Int64(0))
                _proves_lt(st, lo_m, hi_m) && _add_diff!(st, lhs, hi_m, Int64(-1))
                _proves_diff(st, lo_m, hi_m, Int64(-2)) && _add_diff!(st, lo_m, lhs, Int64(-1))
                _tighten_interval!(st, lhs, _get_interval(st, lo_m)[1], _get_interval(st, hi_m)[2])
                st.midpoint_upper[lhs] = (lo_m, hi_m)
            end

            # Sum-upper overflow-free addition: if `t1 + t2 <= su + rhs_off` and `lo1 + lo2` / `hi(su) + rhs_off` don't overflow
            if !isempty(st.sum_upper) && !(t1 isa ConstTerm) && !(t2 isa ConstTerm)
                rlo_s, o_lo_s = Base.Checked.add_with_overflow(lo1, lo2)
                if !o_lo_s
                    for ((sx, sy), (su, sc)) in collect(st.sum_upper)
                        d_tot = nothing
                        d1 = _best_diff(st, t1, sx)
                        d2 = _best_diff(st, t2, sy)
                        if d1 !== nothing && d2 !== nothing
                            d12 = _safe_add_diff(d1, d2)
                            s = d12 === nothing ? nothing : _safe_add_diff(sc, d12)
                            s !== nothing && (d_tot = s)
                        end
                        e1 = _best_diff(st, t1, sy)
                        e2 = _best_diff(st, t2, sx)
                        if e1 !== nothing && e2 !== nothing
                            e12 = _safe_add_diff(e1, e2)
                            s = e12 === nothing ? nothing : _safe_add_diff(sc, e12)
                            if s !== nothing && (d_tot === nothing || s < d_tot)
                                d_tot = s
                            end
                        end
                        d_tot === nothing && continue
                        d_tot <= Int64(1024) || continue
                        hi_u = _get_interval(st, su)[2]
                        rhi_s, o_hi_s = Base.Checked.add_with_overflow(hi_u, d_tot)
                        if !o_hi_s
                            _tighten_interval!(st, lhs, rlo_s, rhi_s)
                            _add_diff!(st, lhs, su, d_tot)
                            lo2 >= 0 && _add_diff!(st, t1, lhs, -lo2)
                            lo1 >= 0 && _add_diff!(st, t2, lhs, -lo1)
                            st.add_decomp[lhs] = (t1, t2, Int64(0))
                        end
                    end
                end
            end

            rlo, o1 = Base.Checked.add_with_overflow(lo1, lo2)
            rhi, o2 = Base.Checked.add_with_overflow(hi1, hi2)
            if !o1 && !o2
                _tighten_interval!(st, lhs, rlo, rhi)
                if t2 isa ConstTerm
                    _add_diff!(st, lhs, t1, t2.val)
                    t2.val != typemin(Int64) && _add_diff!(st, t1, lhs, -t2.val)
                    if haskey(st.add_decomp, t1)
                        ax, ay, aoff = st.add_decomp[t1]
                        noff = _safe_add_diff(aoff, t2.val)
                        noff !== nothing && (st.add_decomp[lhs] = (ax, ay, noff))
                    end
                elseif t1 isa ConstTerm
                    _add_diff!(st, lhs, t2, t1.val)
                    t1.val != typemin(Int64) && _add_diff!(st, t2, lhs, -t1.val)
                    if haskey(st.add_decomp, t2)
                        ax, ay, aoff = st.add_decomp[t2]
                        noff = _safe_add_diff(aoff, t1.val)
                        noff !== nothing && (st.add_decomp[lhs] = (ax, ay, noff))
                    end
                else
                    st.add_decomp[lhs] = (t1, t2, Int64(0))
                end
            elseif t2 isa ConstTerm && t2.val == 1
                can_no_ovf = hi1 < typemax(Int64)
                if !can_no_ovf
                    for ((x, _), c) in st.diffs
                        if x == t1 && c <= -1
                            can_no_ovf = true
                            break
                        end
                    end
                end
                if can_no_ovf
                    _add_diff!(st, lhs, t1, Int64(1))
                    _add_diff!(st, t1, lhs, Int64(-1))
                    lo1 > typemin(Int64) && _tighten_interval!(st, lhs, lo1 + 1, typemax(Int64))
                    if haskey(st.add_decomp, t1)
                        ax, ay, aoff = st.add_decomp[t1]
                        noff = _safe_add_diff(aoff, Int64(1))
                        noff !== nothing && (st.add_decomp[lhs] = (ax, ay, noff))
                    end
                end
            end
        end
        return st
    elseif (callee === Base.Intrinsics.lshr_int || callee === Base.Intrinsics.ashr_int) && length(args) == 2 &&
           _is_int64(ir, args[1])
        t1 = _val_to_term(args[1])
        if t1 !== nothing && args[2] isa Integer && args[2] >= 0 && args[2] < 64
            t1 = _canon(st, t1)
            sh = Int(args[2])
            if callee === Base.Intrinsics.lshr_int && sh == 1
                if haskey(st.unsigned_diff, t1)
                    hi_d, lo_d = st.unsigned_diff[t1]
                    _tighten_interval!(st, lhs, Int64(0), typemax(Int64))
                    st.half_diff[lhs] = (hi_d, lo_d)
                end
                if haskey(st.nonneg_sum, t1)
                    a, b = st.nonneg_sum[t1]
                    _tighten_interval!(st, lhs, Int64(0), typemax(Int64))
                    if _proves_le(st, a, b)
                        _add_diff!(st, a, lhs, Int64(0))
                        _add_diff!(st, lhs, b, Int64(0))
                        _proves_lt(st, a, b) && _add_diff!(st, lhs, b, Int64(-1))
                        _proves_diff(st, a, b, Int64(-2)) && _add_diff!(st, a, lhs, Int64(-1))
                        st.midpoint_upper[lhs] = (a, b)
                    elseif _proves_le(st, b, a)
                        _add_diff!(st, b, lhs, Int64(0))
                        _add_diff!(st, lhs, a, Int64(0))
                        _proves_lt(st, b, a) && _add_diff!(st, lhs, a, Int64(-1))
                        _proves_diff(st, b, a, Int64(-2)) && _add_diff!(st, b, lhs, Int64(-1))
                        st.midpoint_upper[lhs] = (b, a)
                    end
                end
            end
            lo1, hi1 = _get_interval(st, t1)
            if lo1 >= 0
                _tighten_interval!(st, lhs, lo1 >>> sh, hi1 >>> sh)
                sh >= 1 && lo1 >= 1 && _add_diff!(st, lhs, t1, Int64(-1))
                sh >= 1 && lo1 == 0 && _add_diff!(st, lhs, t1, Int64(0))
            end
        end
        return st
    elseif (callee === Base.Intrinsics.sdiv_int || callee === Base.Intrinsics.checked_sdiv_int ||
            callee === Base.div) && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        if t1 !== nothing && t2 !== nothing
            t1, t2 = _canon(st, t1), _canon(st, t2)
            if t2 isa ConstTerm && t2.val >= 2
                lo1, hi1 = _get_interval(st, t1)
                if lo1 >= 0
                    d = t2.val
                    _tighten_interval!(st, lhs, div(lo1, d), div(hi1, d))
                    lo1 >= 1 && _add_diff!(st, lhs, t1, Int64(-1))
                    lo1 == 0 && _add_diff!(st, lhs, t1, Int64(0))
                end
            end
        end
        return st
    elseif callee === Base.midpoint && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        if t1 !== nothing && t2 !== nothing
            t1, t2 = _canon(st, t1), _canon(st, t2)
            if _proves_le(st, t1, t2)
                _add_diff!(st, t1, lhs, Int64(0))
                _add_diff!(st, lhs, t2, Int64(0))
                _proves_lt(st, t1, t2) && _add_diff!(st, lhs, t2, Int64(-1))
                _proves_diff(st, t1, t2, Int64(-2)) && _add_diff!(st, t1, lhs, Int64(-1))
                _tighten_interval!(st, lhs, _get_interval(st, t1)[1], _get_interval(st, t2)[2])
                st.midpoint_upper[lhs] = (t1, t2)
            end
        end
        return st
    elseif callee === Base.Intrinsics.and_int && length(args) == 2
        t1_typ = try widenconst(argextype(args[1], ir)) catch; Any end
        if t1_typ === Bool
            if args[1] isa SSAValue && args[2] isa SSAValue &&
               haskey(st.bool_exprs, args[1].id) && haskey(st.bool_exprs, args[2].id)
                st.bool_exprs[idx] = (:and, st.bool_exprs[args[1].id], st.bool_exprs[args[2].id])
            end
        elseif _is_int64(ir, args[1]) && _is_int64(ir, args[2])
            t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
            if t1 !== nothing && t2 !== nothing
                lo2, hi2 = _get_interval(st, t2)
                if lo2 >= 0
                    _tighten_interval!(st, lhs, Int64(0), hi2)
                    _add_diff!(st, lhs, t2, Int64(0))
                end
            end
        end
        return st
    elseif callee === Core.ifelse && length(args) == 3
        t2, t3 = _val_to_term(args[2]), _val_to_term(args[3])
        c_fact = args[1] isa SSAValue ? get(st.bool_exprs, args[1].id, nothing) : nothing
        resolved = false
        if c_fact !== nothing && c_fact[1] === :le
            if _proves_le(st, c_fact[2], c_fact[3]) && t2 !== nothing
                st.aliases[lhs] = _canon(st, t2)
                resolved = true
            elseif _proves_lt(st, c_fact[3], c_fact[2]) && t3 !== nothing
                st.aliases[lhs] = _canon(st, t3)
                resolved = true
            end
        elseif c_fact !== nothing && c_fact[1] === :lt
            if _proves_lt(st, c_fact[2], c_fact[3]) && t2 !== nothing
                st.aliases[lhs] = _canon(st, t2)
                resolved = true
            elseif _proves_le(st, c_fact[3], c_fact[2]) && t3 !== nothing
                st.aliases[lhs] = _canon(st, t3)
                resolved = true
            end
        end
        if !resolved && t2 !== nothing && t3 !== nothing
            c2, c3 = _canon(st, t2), _canon(st, t3)
            lo2, hi2 = _get_interval(st, c2)
            lo3, hi3 = _get_interval(st, c3)
            _tighten_interval!(st, lhs, min(lo2, lo3), max(hi2, hi3))
            # Propagate common relational bounds across both branches of `ifelse(cond, c2, c3)`
            if _is_int64(ir, SSAValue(idx))
                cand_tgts = Set{AbstractTerm}()
                push!(cand_tgts, c2)
                push!(cand_tgts, c3)
                for ((a, b), _) in st.diffs
                    (a == c2 || a == c3) && push!(cand_tgts, b)
                    (b == c2 || b == c3) && push!(cand_tgts, a)
                end
                for tgt in cand_tgts
                    tgt isa ConstTerm && continue
                    d2 = _best_diff(st, c2, tgt)
                    d3 = _best_diff(st, c3, tgt)
                    if d2 !== nothing && d3 !== nothing
                        dm = max(d2, d3)
                        dm <= Int64(1024) && _add_diff!(st, lhs, tgt, dm)
                    end
                    e2 = _best_diff(st, tgt, c2)
                    e3 = _best_diff(st, tgt, c3)
                    if e2 !== nothing && e3 !== nothing
                        em = max(e2, e3)
                        em <= Int64(1024) && _add_diff!(st, tgt, lhs, em)
                    end
                end
            end
            if c_fact !== nothing && c_fact[1] === :le && c2 == _canon(st, c_fact[3]) &&
               _proves_diff(st, c3, _canon(st, c_fact[2]), Int64(-1)) &&
               _proves_ge(st, _canon(st, c_fact[2]), typemin(Int64) + 1)
                st.bool_exprs[idx] = (:unitrange_stop, _canon(st, c_fact[2]), c2)
            end
        end
        return st
    end

    # Boolean comparisons tracked for path-sensitivity at `GotoIfNot`
    if callee === Base.Intrinsics.ult_int && length(args) == 2
        a1 = args[1] isa SSAValue ? get(st.bool_exprs, args[1].id, nothing) : nothing
        a2 = args[2] isa SSAValue ? get(st.bool_exprs, args[2].id, nothing) : nothing
        if a1 !== nothing && a1[1] === :bitcast_uint && a2 !== nothing && a2[1] === :bitcast_uint
            inner1 = a1[2]
            len_t = _canon(st, a2[2])
            if inner1 isa SSATerm && haskey(st.bool_exprs, inner1.id) && st.bool_exprs[inner1.id][1] === :sub1
                idx_t = _canon(st, st.bool_exprs[inner1.id][2])
                st.bool_exprs[idx] = (:ult_bounds, idx_t, len_t)
            end
        end
        return st
    elseif callee === Base.Intrinsics.slt_int && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        t1 !== nothing && t2 !== nothing && (st.bool_exprs[idx] = (:lt, _canon(st, t1), _canon(st, t2)))
        return st
    elseif callee === Base.Intrinsics.sle_int && length(args) == 2 &&
           _is_int64(ir, args[1]) && _is_int64(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        t1 !== nothing && t2 !== nothing && (st.bool_exprs[idx] = (:le, _canon(st, t1), _canon(st, t2)))
        return st
    elseif (callee === Core.:(===) || callee === Base.Intrinsics.eq_int) && length(args) == 2
        if args[1] isa SSAValue && args[2] isa Bool
            if haskey(st.bool_exprs, args[1].id)
                st.bool_exprs[idx] = args[2] ? st.bool_exprs[args[1].id] : (:not, st.bool_exprs[args[1].id])
            elseif haskey(st.bool_phi_branches, args[1].id)
                st.bool_phi_branches[idx] = args[2] ? st.bool_phi_branches[args[1].id] :
                    Tuple{Bool, FactState}[(!b, bs) for (b, bs) in st.bool_phi_branches[args[1].id]]
            end
        elseif args[2] isa SSAValue && args[1] isa Bool
            if haskey(st.bool_exprs, args[2].id)
                st.bool_exprs[idx] = args[1] ? st.bool_exprs[args[2].id] : (:not, st.bool_exprs[args[2].id])
            elseif haskey(st.bool_phi_branches, args[2].id)
                st.bool_phi_branches[idx] = args[1] ? st.bool_phi_branches[args[2].id] :
                    Tuple{Bool, FactState}[(!b, bs) for (b, bs) in st.bool_phi_branches[args[2].id]]
            end
        elseif _is_int64(ir, args[1]) && _is_int64(ir, args[2])
            t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
            t1 !== nothing && t2 !== nothing && (st.bool_exprs[idx] = (:eq, _canon(st, t1), _canon(st, t2)))
        elseif callee === Core.:(===) && _is_array_or_memory_type(ir, args[1]) && _is_array_or_memory_type(ir, args[2])
            t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
            t1 !== nothing && t2 !== nothing && (st.bool_exprs[idx] = (:egal_arr, _canon(st, t1), _canon(st, t2)))
        end
        return st
    elseif callee === Base.:(!==) && length(args) == 2 &&
           _is_array_or_memory_type(ir, args[1]) && _is_array_or_memory_type(ir, args[2])
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        t1 !== nothing && t2 !== nothing && (st.bool_exprs[idx] = (:not, (:egal_arr, _canon(st, t1), _canon(st, t2))))
        return st
    elseif callee === Base.Intrinsics.not_int && length(args) == 1 && args[1] isa SSAValue
        if haskey(st.bool_exprs, args[1].id)
            st.bool_exprs[idx] = (:not, st.bool_exprs[args[1].id])
        elseif haskey(st.bool_phi_branches, args[1].id)
            st.bool_phi_branches[idx] = Tuple{Bool, FactState}[(!b, bs) for (b, bs) in st.bool_phi_branches[args[1].id]]
        end
        return st
    elseif callee === Base.mightalias && length(args) == 2
        t1, t2 = _val_to_term(args[1]), _val_to_term(args[2])
        if t1 !== nothing && t2 !== nothing &&
           _is_array_or_memory_type(ir, args[1]) && _is_array_or_memory_type(ir, args[2])
            st.bool_exprs[idx] = (:mightalias, _canon(st, t1), _canon(st, t2), st.h_size)
        end
        return st
    elseif callee === Base.checkbounds && length(args) == 3
        a1t = try singleton_type(argextype(args[1], ir)) catch; nothing end
        if a1t === Bool && _is_array_or_memory_type(ir, args[2])
            tgt, idx_a = _val_to_term(args[2]), _val_to_term(args[3])
            if tgt !== nothing && idx_a !== nothing
                elT = _array_eltype(ir, args[3])
                if elT <: Integer && elT !== Bool && _is_array_or_memory_type(ir, args[3])
                    st.bool_exprs[idx] = (:checkbounds_arr, _canon(st, tgt), _canon(st, idx_a),
                                          elT, st.h_size, _data_ver(st, elT))
                elseif (try widenconst(argextype(args[3], ir)) catch; Any end) <: Integer
                    st.bool_exprs[idx] = (:checkbounds_scalar, _canon(st, tgt), _canon(st, idx_a), st.h_size)
                end
            end
        end
        return st
    end

    # SOUNDNESS: For `:invoke` calls to contracted callees, check ALL callee `@requires`
    # against the PRE-CALL state BEFORE any heap havoc! Never ingest callee `@ensures`
    # unless EVERY callee `@requires` clause is statically proved here!
    cmod = _contracts_mod()
    invoke_cm = nothing
    invoke_cmeta = nothing
    invoke_callee_argtypes = ()
    invoke_pred_argtypes = ()
    invoke_arg_map = Dict{Int, AbstractTerm}()
    all_callee_req_proved = true

    rc = _resolve_contract_call(stmt, ir, st, world, for_codegen)
    if rc !== nothing
        invoke_cm = rc.method
        invoke_cmeta = rc.meta
        invoke_callee_argtypes = rc.callee_argtypes
        invoke_pred_argtypes = rc.pred_argtypes
        invoke_arg_map = rc.arg_map
        if !isempty(invoke_cmeta.requires)
            req_res = _check_callee_requires_at(st, invoke_cmeta, invoke_pred_argtypes, invoke_arg_map, idx, f_sym, ln; world=world)
            all_callee_req_proved = req_res.all_proved
            if callee_obs !== nothing
                callee_obs[idx] = req_res.obligations
            end
        end
    end

    # Capture inlined `Core.setfield!(v::Vector, :size, tuple(n))` with `0 <= n <= _MAX_DIM`.
    # SOUNDNESS: Only mutates `v.size` (cannot change `v.ref` or any non-aliasing array),
    # so framed havoc `_havoc_with_modifies!(st, [setfield_vec_term], ...)` preserves lengths
    # and element bounds of provably non-aliasing arrays while updating `v`'s length cleanly.
    setfield_vec_term = nothing
    setfield_new_len = nothing
    if callee === Core.setfield! && length(args) >= 3 && _is_vector_type(ir, args[1])
        fld_sf = args[2] isa QuoteNode ? args[2].value : args[2]
        if fld_sf === :size
            vt_sf = _val_to_term(args[1])
            szt_sf = _val_to_term(args[3])
            if vt_sf !== nothing && szt_sf !== nothing
                csz_sf = _canon(st, szt_sf)
                if haskey(st.tuple1_elem, csz_sf)
                    nt_sf = _canon(st, st.tuple1_elem[csz_sf])
                    if _proves_ge(st, nt_sf, Int64(0)) && _proves_le(st, nt_sf, ConstTerm(_MAX_DIM))
                        setfield_vec_term = _canon(st, vt_sf)
                        setfield_new_len = nt_sf
                    end
                end
            end
        end
    end

    # Lazy recursive callee verification (shared between `@modifies` framing and `@ensures` ingestion)
    cached_sub_rep = nothing
    sub_rep_computed = false
    vstack = _get_verify_stack()

    # Check whether callee has an established `@modifies` frame at this call site
    callee_mod_terms = nothing
    callee_mod_all_arr_mem = true
    if all_callee_req_proved && invoke_cmeta !== nothing && invoke_cmeta.modifies !== nothing
        mod_est = invoke_cmeta.is_axiom
        if !mod_est
            if !sub_rep_computed
                sub_rep_computed = true
                if callee !== nothing && invoke_cm !== nothing
                    if invoke_cm in vstack
                        _mark_verify_cycle_hit!()
                    else
                        cached_sub_rep = verify(callee, invoke_callee_argtypes; world=world, for_codegen=for_codegen)
                    end
                end
            end
            if cached_sub_rep !== nothing && cached_sub_rep.method === invoke_cm &&
               _is_report_clean_for_callee(cached_sub_rep)
                for o in cached_sub_rep.obligations
                    if o.kind === :modifies && o.status === :proved
                        mod_est = true
                        break
                    end
                end
            end
        end
        if mod_est
            mterms = AbstractTerm[]
            all_mapped = true
            all_arr_mem = true
            for k in invoke_cmeta.modifies
                mt = get(invoke_arg_map, k, nothing)
                if mt === nothing
                    all_mapped = false
                    break
                end
                if 1 <= k - 1 <= length(invoke_pred_argtypes)
                    pT = invoke_pred_argtypes[k - 1]
                    if !(pT isa Type && (pT <: Array || pT <: GenericMemory))
                        all_arr_mem = false
                    end
                else
                    all_arr_mem = false
                end
                push!(mterms, mt)
            end
            if all_mapped
                callee_mod_terms = mterms
                callee_mod_all_arr_mem = all_arr_mem
            end
        end
    end

    # Apply the shared sound effect classifier for ALL remaining statements!
    old_h_size = st.h_size
    eff_kind, info, elT = _classify_stmt_effect(ir, idx)
    if eff_kind === :element_write
        owner = info === nothing ? nothing : _canon(st, info)
        # SOUNDNESS: for direct `memoryrefset!`/`memoryrefunset!`, verify the ref wasn't loaded
        # before an intervening resize/havoc; stale refs must conservatively invalidate all `elT` bounds.
        if (callee === Core.memoryrefset! || callee === Core.memoryrefunset!) && !isempty(args)
            rt_w = _val_to_term(args[1])
            rinfo_w = rt_w === nothing ? nothing : get(st.memref_owner, _canon(st, rt_w), nothing)
            if rinfo_w === nothing || rinfo_w[2] != st.h_size
                owner = nothing
            else
                owner = _canon(st, rinfo_w[1])
            end
        end
        _record_element_write!(st, owner, elT, ln, "element store to Memory{$elT} at line $ln")
    elseif eff_kind === :havoc
        if setfield_vec_term !== nothing
            _havoc_with_modifies!(st, AbstractTerm[setfield_vec_term], ln,
                                  "setfield!(:size) at line $ln modifies $(_term_name(st, setfield_vec_term))";
                                  all_mods_arr_mem=true, size_only=true)
        elseif callee_mod_terms !== nothing
            _havoc_with_modifies!(st, callee_mod_terms, ln,
                                  "$info at line $ln modifies declared `@modifies` target(s)";
                                  all_mods_arr_mem=callee_mod_all_arr_mem, size_only=false)
        else
            _havoc_all_heap!(st, ln, "$info at line $ln is not effect_free and may mutate memory")
            if callee !== nothing && string(callee) == "threading_run"
                push!(warnings, "line $ln: closure boundary (`Threads.@threads`) prevents propagating outer facts; consider extracting a `@contract` kernel function")
            end
        end
    end

    # Record post-havoc length effect for inlined `setfield!(:size, ...)` ONLY if `h_size` advanced!
    if st.h_size > old_h_size && setfield_vec_term !== nothing && setfield_new_len !== nothing
        new_len = LenTerm(setfield_vec_term, st.h_size)
        _add_eq!(st, new_len, setfield_new_len)
        _tighten_interval!(st, new_len, Int64(0), min(_get_interval(st, setfield_new_len)[2], _MAX_DIM))
    end

    # Modular cross-call contract ingestion: ONLY if ALL callee `@requires` were proved
    # at this exact call site AND the callee's `@ensures` is established (axiom OR
    # recursively verified with a completely clean `sub_rep`!), ingest its postcondition
    # (including `@old(...)` snapshots resolved against `old_h_size`) strictly AFTER heap havoc!
    if all_callee_req_proved && invoke_cmeta !== nothing && !isempty(invoke_cmeta.ensures)
        ret_t = try widenconst(argextype(SSAValue(idx), ir)) catch; Any end

        for cl in invoke_cmeta.ensures
            # Trust rules:
            # - `@axiom` (`is_axiom == true`): trusted once callee `@requires` are proved
            # - `@contract` (`is_axiom == false`): untrusted; established ONLY when proved by `verify`
            is_est = invoke_cmeta.is_axiom
            if !is_est
                if !sub_rep_computed
                    sub_rep_computed = true
                    if callee !== nothing && invoke_cm !== nothing
                        if invoke_cm in vstack
                            _mark_verify_cycle_hit!()
                        else
                            cached_sub_rep = verify(callee, invoke_callee_argtypes; world=world, for_codegen=for_codegen)
                        end
                    end
                end
                if cached_sub_rep !== nothing && cached_sub_rep.method === invoke_cm &&
                   _is_report_clean_for_callee(cached_sub_rep)
                    cl_desc = "`@ensures $(cl.expr_str)`"
                    for o in cached_sub_rep.obligations
                        if o.kind === :ensures && o.status === :proved && o.line == cl.line && o.need_desc == cl_desc
                            is_est = true
                            break
                        end
                    end
                end
            end
            is_est || continue
            pf = cmod.predicate_function(invoke_cmeta, cl)
            pf === nothing && continue
            sf = cl.snap_fn
            pres = _get_pred_summary(pf, (ret_t, invoke_pred_argtypes...), world, true,
                                     sf, invoke_pred_argtypes, st.arg_names, ln,
                                     "@ensures $(cl.expr_str) of $(invoke_cmeta.func_name)")
            pres === nothing && continue
            pres.necessary !== nothing && _export_state_facts!(st, pres.necessary, lhs, invoke_arg_map, ln,
                                                               "@ensures $(cl.expr_str) of $(invoke_cmeta.func_name)";
                                                               old_h_size=old_h_size)
        end
    end

    return st
end

# Helper to propagate a single BB's statements and update `in_edges` + `stmt_states`
function _run_block!(bb_idx::Int, st::FactState, ir::IRCode, in_edges::Dict{Tuple{Int, Int}, FactState},
                     dead_edges::Set{Tuple{Int, Int}},
                     stmt_states::Dict{Int, FactState}, fallback_file::Symbol, fallback_line::Int,
                     warnings::Vector{String}, arg_terms::Vector{ArgTerm},
                     callee_obs::Union{Dict{Int, Vector{VerificationObligation}}, Nothing};
                     world::UInt=Base.get_world_counter(),
                     for_codegen::Bool=false)
    bb = ir.cfg.blocks[bb_idx]
    nbb = length(ir.cfg.blocks)

    for idx in bb.stmts
        stmt = ir.stmts.stmt[idx]
        stmt isa PhiNode && continue

        if Meta.isexpr(stmt, :boundscheck) || stmt isa GotoIfNot || stmt isa ReturnNode ||
           Meta.isexpr(stmt, :invoke) || has_flag(ir.stmts.flag[idx], IR_FLAG_INBOUNDS) ||
           _classify_stmt_effect(ir, idx)[1] !== :pure
            stmt_states[idx] = _copy_state(st)
        end

        if stmt isa GotoIfNot
            cond_fact = stmt.cond isa SSAValue ? get(st.bool_exprs, stmt.cond.id, nothing) : nothing
            phi_branches = stmt.cond isa SSAValue ? get(st.bool_phi_branches, stmt.cond.id, nothing) : nothing
            _, ln = _stmt_line_info(ir, idx, fallback_file, fallback_line)

            # Check if `cond_fact` is already statically decided (dead-branch pruning!)
            cond_known = nothing
            if cond_fact !== nothing
                ck = cond_fact[1]
                if ck === :le
                    if _proves_le(st, cond_fact[2], cond_fact[3])
                        cond_known = true
                    elseif _proves_lt(st, cond_fact[3], cond_fact[2])
                        cond_known = false
                    end
                elseif ck === :lt
                    if _proves_lt(st, cond_fact[2], cond_fact[3])
                        cond_known = true
                    elseif _proves_le(st, cond_fact[3], cond_fact[2])
                        cond_known = false
                    end
                end
            end

            # Fallthrough edge (bb_idx + 1): condition is TRUE
            if bb_idx + 1 <= nbb && (bb_idx + 1) in bb.succs
                if cond_known === false
                    push!(dead_edges, (bb_idx, bb_idx + 1))
                else
                    st_true = _copy_state(st)
                    cond_fact !== nothing && _apply_bool_fact!(st_true, cond_fact, true, ln, "branch at line $ln")
                    if phi_branches !== nothing
                        t_states = FactState[bs for (b, bs) in phi_branches if b === true]
                        if !isempty(t_states)
                            j = _copy_state(t_states[1])
                            for k in 2:length(t_states); j = _join_states(j, t_states[k]); end
                            _import_pure_facts!(st_true, j)
                        end
                    end
                    in_edges[(bb_idx, bb_idx + 1)] = st_true
                end
            end

            # Taken edge (stmt.dest): condition is FALSE
            if stmt.dest in bb.succs
                if cond_known === true
                    push!(dead_edges, (bb_idx, stmt.dest))
                else
                    st_false = _copy_state(st)
                    cond_fact !== nothing && _apply_bool_fact!(st_false, cond_fact, false, ln, "branch at line $ln")
                    if cond_fact !== nothing && cond_fact[1] === :eq
                        a, b = cond_fact[2], cond_fact[3]
                        if _proves_le(st_false, a, b)
                            _add_diff!(st_false, a, b, Int64(-1))
                        elseif _proves_le(st_false, b, a)
                            _add_diff!(st_false, b, a, Int64(-1))
                        end
                    end
                    if phi_branches !== nothing
                        f_states = FactState[bs for (b, bs) in phi_branches if b === false]
                        if !isempty(f_states)
                            j = _copy_state(f_states[1])
                            for k in 2:length(f_states); j = _join_states(j, f_states[k]); end
                            _import_pure_facts!(st_false, j)
                        end
                    end
                    in_edges[(bb_idx, stmt.dest)] = st_false
                end
            end
        elseif stmt isa GotoNode
            if stmt.label in bb.succs
                in_edges[(bb_idx, stmt.label)] = _copy_state(st)
            end
        elseif stmt isa ReturnNode
            # Terminal
        else
            _step_stmt!(st, ir, idx, fallback_file, fallback_line, warnings, arg_terms, callee_obs;
                        world=world, for_codegen=for_codegen)
        end
    end

    last_st = ir.stmts.stmt[bb.stmts.stop]
    if !(last_st isa GotoNode || last_st isa GotoIfNot || last_st isa ReturnNode)
        if bb_idx + 1 <= nbb && (bb_idx + 1) in bb.succs
            in_edges[(bb_idx, bb_idx + 1)] = _copy_state(st)
        end
    end
    return st
end

# Populate non-loop merge PhiNodes (edge-sensitive `Bool` phis, 1-entry alias phis, integer hulls + `int_phi_branches`)
# SOUNDNESS: pass `dead_edges`; if ANY predecessor is neither in `in_edges` nor in `dead_edges`
# (e.g., an irreducible CFG back-edge), leave the phi completely unconstrained!
function _handle_nonloop_phis!(bb_idx::Int, st::FactState, ir::IRCode,
                               in_edges::Dict{Tuple{Int, Int}, FactState},
                               dead_edges::Set{Tuple{Int, Int}})
    bb = ir.cfg.blocks[bb_idx]
    has_catch_pred = 0 in bb.preds
    live_preds = Int[p for p in bb.preds if p != 0 && !((p, bb_idx) in dead_edges)]
    int_phi_edge_info = Tuple{Int, Vector{Tuple{Int, AbstractTerm, FactState}}}[]
    for idx in bb.stmts
        phi = ir.stmts.stmt[idx]
        phi isa PhiNode || break

        assigned = Tuple{Int, Any}[]
        for k in 1:length(phi.edges)
            isassigned(phi.values, k) || continue
            push!(assigned, (Int(phi.edges[k]), phi.values[k]))
        end
        isempty(assigned) && continue

        # Check for any unvisited non-dead predecessor (irreducible CFG guard!)
        has_unvisited_live = false
        for (pred, _) in assigned
            if !haskey(in_edges, (pred, bb_idx)) && !((pred, bb_idx) in dead_edges)
                has_unvisited_live = true
                break
            end
        end
        has_unvisited_live && continue

        # 1. Single-entry alias PhiNode (Union-split / `iterate`)
        if length(assigned) == 1
            pred, val = assigned[1]
            (pred, bb_idx) in dead_edges && continue
            vt = _val_to_term(val)
            if vt !== nothing
                pst = in_edges[(pred, bb_idx)]
                st.aliases[SSATerm(idx)] = _canon(pst, vt)
            end
            continue
        end

        # 2. Edge-sensitive `Bool` merge `PhiNode` (handles both `φ(#5 => false, #6 => true)`
        #    and short-circuit `&&`/`||` merges like `φ(#3 => %8, #4 => false)`)!
        phi_typ = try widenconst(argextype(SSAValue(idx), ir)) catch; Any end
        if phi_typ === Bool
            # SOUNDNESS: require all live predecessors to be assigned (no partial `#undef` merge!)
            bool_covers_all = !has_catch_pred && all(p -> any(av -> av[1] == p, assigned), live_preds)
            bool_covers_all || continue
            branches = Tuple{Bool, FactState}[]
            _, pln = _stmt_line_info(ir, idx, :unknown, 0)
            for (pred, val) in assigned
                (pred, bb_idx) in dead_edges && continue
                pst = in_edges[(pred, bb_idx)]
                if val isa Bool
                    push!(branches, (val::Bool, pst))
                elseif val isa SSAValue
                    cf = get(pst.bool_exprs, val.id, nothing)
                    pb = get(pst.bool_phi_branches, val.id, nothing)
                    if cf !== nothing
                        st_t = _copy_state(pst)
                        _apply_bool_fact!(st_t, cf, true, pln, "phi merge")
                        push!(branches, (true, st_t))
                        st_f = _copy_state(pst)
                        _apply_bool_fact!(st_f, cf, false, pln, "phi merge")
                        push!(branches, (false, st_f))
                    elseif pb !== nothing
                        for (b, bs) in pb
                            st_b = _copy_state(pst)
                            _import_pure_facts!(st_b, bs)
                            push!(branches, (b, st_b))
                        end
                    else
                        push!(branches, (true, pst))
                        push!(branches, (false, pst))
                    end
                else
                    push!(branches, (true, pst))
                    push!(branches, (false, pst))
                end
            end
            !isempty(branches) && (st.bool_phi_branches[idx] = branches)
            continue
        end

        # 3. Integer merge PhiNode (Int64 only!): edge-sensitive interval hull + relational diffs + branch tracking
        _is_int64(ir, SSAValue(idx)) || continue
        feasible = Tuple{Int, Any, FactState}[]
        for (pred, val) in assigned
            (pred, bb_idx) in dead_edges && continue
            haskey(in_edges, (pred, bb_idx)) && push!(feasible, (pred, val, in_edges[(pred, bb_idx)]))
        end
        isempty(feasible) && continue

        if length(feasible) == 1
            _, val, pst = feasible[1]
            vt = _val_to_term(val)
            vt !== nothing && (st.aliases[SSATerm(idx)] = _canon(pst, vt))
            continue
        end

        # SOUNDNESS: Only emit relational diffs / coupled `sum_upper` / `int_phi_branches`
        # if EVERY live predecessor in `bb.preds` is covered by `feasible`! Otherwise a
        # partial `#undef` merge PHI would bridge `1 <= x <= n` onto paths where `x` is `#undef`!
        covers_all_live = !has_catch_pred && all(p -> any(e -> e[1] == p, feasible), live_preds)
        if !covers_all_live
            continue
        end

        lo_hull = typemax(Int64)
        hi_hull = typemin(Int64)
        any_valid = true
        int_branches = Tuple{AbstractTerm, FactState}[]
        edge_terms = Tuple{Int, AbstractTerm, FactState}[]
        for (pred, val, pst) in feasible
            vt = _val_to_term(val)
            if vt === nothing
                any_valid = false
                break
            end
            cvt = _canon(pst, vt)
            push!(int_branches, (cvt, pst))
            push!(edge_terms, (pred, cvt, pst))
            vlo, vhi = _get_interval(pst, cvt)
            lo_hull = min(lo_hull, vlo)
            hi_hull = max(hi_hull, vhi)
        end
        if any_valid && lo_hull <= hi_hull
            _tighten_interval!(st, SSATerm(idx), lo_hull, hi_hull)
        end
        if any_valid && 2 <= length(int_branches) <= 4
            st.int_phi_branches[idx] = int_branches
            push!(int_phi_edge_info, (idx, edge_terms))
        end

        if any_valid
            cand_targets = Set{AbstractTerm}()
            for (cvt, pst) in int_branches
                push!(cand_targets, cvt)
                for ((a, b), _) in pst.diffs
                    a == cvt && push!(cand_targets, b)
                    b == cvt && push!(cand_targets, a)
                end
            end
            for tgt in cand_targets
                tgt isa ConstTerm && continue
                all_le = true
                all_ge = true
                for (cvt, pst) in int_branches
                    _proves_le(pst, cvt, tgt) || (all_le = false)
                    _proves_le(pst, tgt, cvt) || (all_ge = false)
                    (!all_le && !all_ge) && break
                end
                all_le && _add_diff!(st, SSATerm(idx), tgt, Int64(0))
                all_ge && _add_diff!(st, tgt, SSATerm(idx), Int64(0))
            end
        end
    end

    # 4. Coupled 2-variable `sum_upper` preservation across parallel Int64 merge PHIs in the same BB
    n_ip = min(length(int_phi_edge_info), 8)
    for i in 1:n_ip
        p1, et1 = int_phi_edge_info[i]
        for j in (i + 1):n_ip
            p2, et2 = int_phi_edge_info[j]
            length(et1) == length(et2) || continue
            # Build map pred -> v2 for et2
            m2 = Dict{Int, AbstractTerm}(pred => v2 for (pred, v2, _) in et2)
            all(e -> haskey(m2, e[1]), et1) || continue
            # Candidate `(u, c)` bounds from the first branch's `sum_upper`
            _, _, first_pst = et1[1]
            seen_su = Set{Tuple{AbstractTerm, Int64}}()
            for (_, (su, sc)) in first_pst.sum_upper
                (su, sc) in seen_su && continue
                all_ok = true
                for (pred, v1, pst) in et1
                    v2 = m2[pred]
                    if !_proves_sum_upper(pst, v1, v2, su, sc)
                        all_ok = false
                        break
                    end
                end
                if all_ok
                    push!(seen_su, (su, sc))
                    _add_sum_upper!(st, SSATerm(p1), SSATerm(p2), su, sc)
                end
            end
        end
    end

    return st
end

function _join_predecessors(bb_idx::Int, ir::IRCode, in_edges::Dict{Tuple{Int, Int}, FactState},
                            dead_edges::Set{Tuple{Int, Int}},
                            skip_preds::Union{Set{Int}, Nothing}, arg_names::Dict{Int, Symbol},
                            catch_bbs::Set{Int}, warnings::Vector{String})
    bb = ir.cfg.blocks[bb_idx]
    incoming = FactState[]
    missing_forward_pred = false
    for p in bb.preds
        p == 0 && continue
        if skip_preds !== nothing && (p in skip_preds)
            continue
        end
        if (p, bb_idx) in dead_edges
            continue
        end
        if haskey(in_edges, (p, bb_idx))
            push!(incoming, in_edges[(p, bb_idx)])
        else
            # SOUNDNESS: never silently skip an unvisited feasible forward predecessor!
            missing_forward_pred = true
        end
    end
    if isempty(incoming) || missing_forward_pred
        st = FactState(arg_names)
        max_h = 0
        for s in incoming
            max_h = max(max_h, s.h_size)
        end
        # SOUNDNESS: NEVER reset to entry heap version `0` (which aliases `@old` snapshots)!
        st.h_size = bb_idx in catch_bbs ? max(999, max_h + 1) : max(1, max_h + 1)
        if bb_idx in catch_bbs
            push!(warnings, "BB #$bb_idx is an exception catch block; heap facts forgotten conservatively at catch entry")
        end
        return st
    end
    st = _copy_state(incoming[1])
    for k in 2:length(incoming)
        st = _join_states(st, incoming[k])
    end
    return st
end

function _apply_loop_header_havoc!(st::FactState, ir::IRCode, header_bb::Int, body_bbs::Set{Int},
                                   fallback_file::Symbol, fallback_line::Int)
    hblock = ir.cfg.blocks[header_bb]
    effs = _loop_written_effects(ir, body_bbs, st)
    _, hln = _stmt_line_info(ir, hblock.stmts.start, fallback_file, fallback_line)
    if effs.has_havoc
        _havoc_all_heap!(st, hln, "loop at line $hln contains $(effs.havoc_reason) which may mutate memory")
    else
        for (owner_t, elT) in effs.written_targets
            _record_element_write!(st, owner_t, elT, hln, "loop at line $hln writes to Memory{$elT}")
        end
    end
    return st
end

# Main sound forward RPO abstract interpreter with inductive loop invariant verification.
# Shared by both `ContractsVerifier` (`for_codegen=false`) and `ContractsPass` (`for_codegen=true`).
function _analyze_ircode(ir::IRCode, m::Union{Method, Nothing}, argtypes::Tuple,
                         fallback_file::Symbol, fallback_line::Int;
                         world::UInt=Base.get_world_counter(),
                         for_codegen::Bool=false,
                         allow_own_requires::Bool=true,
                         own_meta_override=nothing)
    cmod = _contracts_mod()
    arg_names = _arg_names_for_method(m)
    arg_terms = ArgTerm[ArgTerm(i) for i in 2:length(ir.argtypes)]
    warnings = String[]

    # 1. Initialize entry FactState + seed type-disjoint `a !== b` pairs + ingest own `@requires`
    entry_state = FactState(arg_names)
    for i in 2:length(ir.argtypes)
        ti = widenconst(ir.argtypes[i])
        (ti isa Type && (ti <: Array || ti <: GenericMemory)) || continue
        for j in (i + 1):length(ir.argtypes)
            tj = widenconst(ir.argtypes[j])
            (tj isa Type && (tj <: Array || tj <: GenericMemory)) || continue
            if !CC.hasintersect(ti, tj)
                push!(entry_state.not_egal, (ArgTerm(i), ArgTerm(j)))
            end
        end
    end
    own_meta = own_meta_override !== nothing ? own_meta_override :
               (m !== nothing ? _trusted_contract_of(m; world=world, for_codegen=for_codegen) : nothing)
    ingested_own_requires = false
    if allow_own_requires && own_meta !== nothing
        req_argtypes = own_meta.has_self_param ? (widenconst(ir.argtypes[1]), argtypes...) : argtypes
        ingested_own_requires = _ingest_own_requires!(entry_state, own_meta, req_argtypes; world=world)
    end

    # 2. Compute true RPO and natural loops
    rpo = _compute_rpo(ir.cfg)
    loop_bodies = _find_natural_loops(ir)
    nbb = length(ir.cfg.blocks)

    catch_bbs = Set{Int}()
    for bb_idx in 2:nbb
        0 in ir.cfg.blocks[bb_idx].preds && push!(catch_bbs, bb_idx)
    end

    in_edges = Dict{Tuple{Int, Int}, FactState}()
    dead_edges = Set{Tuple{Int, Int}}()
    stmt_states = Dict{Int, FactState}()
    callee_obs = Dict{Int, Vector{VerificationObligation}}()

    verified_loop_cands = Dict{Int, Vector{_InductiveCand}}()
    processed_headers = Set{Int}()

    for bb_idx in rpo
        if bb_idx == 1
            st = _copy_state(entry_state)
        else
            body_set = get(loop_bodies, bb_idx, nothing)
            bb_cur = ir.cfg.blocks[bb_idx]
            all_preds_dead = !isempty(bb_cur.preds) && !(0 in bb_cur.preds)
            if all_preds_dead
                for p in bb_cur.preds
                    if !((body_set !== nothing && p in body_set) || ((p, bb_idx) in dead_edges))
                        all_preds_dead = false
                        break
                    end
                end
            end
            if all_preds_dead
                for s in bb_cur.succs
                    push!(dead_edges, (bb_idx, s))
                end
                continue
            end
            st = _join_predecessors(bb_idx, ir, in_edges, dead_edges, body_set, arg_names, catch_bbs, warnings)
        end

        if haskey(loop_bodies, bb_idx) && !(bb_idx in processed_headers)
            push!(processed_headers, bb_idx)
            body_bbs = loop_bodies[bb_idx]
            hblock = ir.cfg.blocks[bb_idx]

            cands = _propose_loop_candidates(ir, bb_idx, body_bbs, st, in_edges, dead_edges)
            base_header_st = _copy_state(st)
            _apply_loop_header_havoc!(base_header_st, ir, bb_idx, body_bbs, fallback_file, fallback_line)

            loop_rpo = Int[b for b in rpo if b in body_bbs]
            back_preds = Int[p for p in hblock.preds if p in body_bbs]

            for _iter in 1:8
                trial_edges = copy(in_edges)
                trial_dead = copy(dead_edges)
                trial_stmts = Dict{Int, FactState}()
                trial_warns = String[]

                hst = _copy_state(base_header_st)
                _apply_all_cands!(hst, cands)

                _run_block!(bb_idx, hst, ir, trial_edges, trial_dead, trial_stmts, fallback_file, fallback_line, trial_warns, arg_terms, nothing; world=world, for_codegen=for_codegen)

                for b in loop_rpo
                    b == bb_idx && continue
                    inner_body = get(loop_bodies, b, nothing)
                    bst = _join_predecessors(b, ir, trial_edges, trial_dead, inner_body, arg_names, catch_bbs, trial_warns)
                    if inner_body !== nothing
                        _apply_loop_header_havoc!(bst, ir, b, inner_body, fallback_file, fallback_line)
                    else
                        _handle_nonloop_phis!(b, bst, ir, trial_edges, trial_dead)
                    end
                    _run_block!(b, bst, ir, trial_edges, trial_dead, trial_stmts, fallback_file, fallback_line, trial_warns, arg_terms, nothing; world=world, for_codegen=for_codegen)
                end

                surviving = _InductiveCand[]
                for c in cands
                    phi1 = ir.stmts.stmt[c.phi1_id]
                    phi1 isa PhiNode || continue
                    phi2 = c.phi2_id != 0 ? ir.stmts.stmt[c.phi2_id] : nothing
                    (c.phi2_id != 0 && !(phi2 isa PhiNode)) && continue
                    all_ok = true
                    for bp in back_preds
                        if !haskey(trial_edges, (bp, bb_idx))
                            all_ok = false
                            break
                        end
                        bp_st = trial_edges[(bp, bb_idx)]
                        bt1 = _phi_back_term(ir, phi1, bp)
                        bt2 = phi2 isa PhiNode ? _phi_back_term(ir, phi2, bp) : nothing
                        if bt1 === nothing || (c.phi2_id != 0 && bt2 === nothing) ||
                           !_check_cand(bp_st, c, bt1, bt2)
                            all_ok = false
                            break
                        end
                    end
                    all_ok && push!(surviving, c)
                end

                if length(surviving) == length(cands)
                    verified_loop_cands[bb_idx] = surviving
                    break
                end
                cands = surviving
                isempty(cands) && (verified_loop_cands[bb_idx] = cands; break)
            end

            final_hst = _copy_state(base_header_st)
            _apply_all_cands!(final_hst, get(verified_loop_cands, bb_idx, _InductiveCand[]))
            _run_block!(bb_idx, final_hst, ir, in_edges, dead_edges, stmt_states, fallback_file, fallback_line, warnings, arg_terms, callee_obs; world=world, for_codegen=for_codegen)
        else
            if !haskey(loop_bodies, bb_idx)
                _handle_nonloop_phis!(bb_idx, st, ir, in_edges, dead_edges)
            end
            _run_block!(bb_idx, st, ir, in_edges, dead_edges, stmt_states, fallback_file, fallback_line, warnings, arg_terms, callee_obs; world=world, for_codegen=for_codegen)
        end
    end

    return (stmt_states=stmt_states, warnings=warnings, own_meta=own_meta,
            callee_obs=callee_obs, ingested_own_requires=ingested_own_requires)
end

# ============================================================================
# 8. Phase 0 Read-Only `@inbounds` Auditor & Single-Pass Analysis
# ============================================================================

# Compute all SSA use counts in a single O(N) pass over `ir.stmts`.
function _compute_ssa_use_counts(ir::IRCode)
    n = length(ir.stmts)
    counts = zeros(Int, n)
    for i in 1:n
        stmt = ir.stmts.stmt[i]
        stmt === nothing && continue
        for ur in userefs(stmt)
            v = ur[]
            if v isa SSAValue && 1 <= v.id <= n
                counts[v.id] += 1
            end
        end
    end
    return counts
end

function _count_ssa_uses(ir::IRCode, target_id::Int)
    n = 0
    target = SSAValue(target_id)
    for i in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[i]
        stmt === nothing && continue
        for ur in userefs(stmt)
            if ur[] === target
                n += 1
            end
        end
    end
    return n
end

function _phi_val_from_pred(phi::PhiNode, pred_bb::Int)
    for k in 1:length(phi.edges)
        if Int(phi.edges[k]) == pred_bb
            return isassigned(phi.values, k) ? (true, phi.values[k]) : (false, nothing)
        end
    end
    return (false, nothing)
end

function _find_all_bounds_checks_in_region(ir::IRCode, bc_idx::Int, st_map::Dict{Int, FactState};
                                           use_counts::Union{Vector{Int}, Nothing}=nothing,
                                           domtree=nothing)
    bc_bb_idx = block_for_inst(ir, bc_idx)
    bc_bb = ir.cfg.blocks[bc_bb_idx]
    term = ir.stmts.stmt[bc_bb.stmts.stop]
    if !(term isa GotoIfNot && term.cond isa SSAValue && term.cond.id == bc_idx)
        return (Any[], true)
    end
    # Soundness guard: `%bc` must ONLY feed this `GotoIfNot` (never an unverified
    # `memoryrefnew` / `getfield` or return value!).
    n_uses = use_counts !== nothing ? use_counts[bc_idx] : _count_ssa_uses(ir, bc_idx)
    n_uses == 1 || return (Any[], true)
    skip_bb = term.dest
    check_bb_idx = bc_bb_idx + 1
    check_bb_idx <= length(ir.cfg.blocks) || return (Any[], true)

    dt = domtree !== nothing ? domtree : construct_domtree(ir)
    visited = Set{Int}()
    work = Int[check_bb_idx]
    checks = Any[]
    has_unrecognized_throw = false
    throw_bbs = Set{Int}()

    while !isempty(work)
        b = pop!(work)
        (b == skip_bb || b in visited || b in throw_bbs) && continue
        if !dominates(dt, check_bb_idx, b)
            # Control flow escaped outside the check region to a block other than `skip_bb`!
            has_unrecognized_throw = true
            continue
        end
        push!(visited, b)
        bb = ir.cfg.blocks[b]
        for i in bb.stmts
            st = ir.stmts.stmt[i]
            if st isa GotoIfNot
                dest_bb = ir.cfg.blocks[st.dest]
                dest_last = ir.stmts.stmt[dest_bb.stmts.stop]
                dest_is_throw = dest_last isa ReturnNode && !isdefined(dest_last, :val)
                st_at = get(st_map, i, nothing)
                fact = (st_at !== nothing && st.cond isa SSAValue) ? get(st_at.bool_exprs, st.cond.id, nothing) : nothing
                if dest_is_throw && fact !== nothing && fact[1] === :ult_bounds
                    push!(checks, (check_idx=i, idx_term=fact[2], len_term=fact[3], state=st_at))
                    push!(throw_bbs, st.dest)
                else
                    has_unrecognized_throw = true
                end
            elseif st isa ReturnNode
                # ANY return (early value return OR unreachable/throw) inside the check region is observable!
                has_unrecognized_throw = true
            elseif st isa EnterNode || Meta.isexpr(st, :foreigncall) || Meta.isexpr(st, :cfunction) ||
                   Meta.isexpr(st, :invoke_modify)
                has_unrecognized_throw = true
            elseif Meta.isexpr(st, :invoke) && !isempty(st.args) && st.args[1] isa Core.CodeInstance
                eff = decode_effects((st.args[1]::Core.CodeInstance).ipo_purity_bits)
                (eff.nothrow && eff.effect_free === ALWAYS_TRUE) || (has_unrecognized_throw = true)
            elseif st isa Expr || st isa GlobalRef
                # SOUNDNESS: Every non-branch expression inside `@boundscheck` must be BOTH
                # effect-free AND provably nothrow (rejects `typeassert`, undef `getfield`, writes, etc.)!
                is_ef = _classify_stmt_effect(ir, i)[1] === :pure
                is_nt = has_flag(ir.stmts.flag[i], IR_FLAG_NOTHROW) ||
                        stmt_effect_flags(CC.fallback_lattice, st, ir.stmts.type[i], ir)[3]
                (is_ef && is_nt) || (has_unrecognized_throw = true)
            end
        end
        for succ in bb.succs
            if succ != skip_bb && !(succ in visited) && !(succ in throw_bbs)
                push!(work, succ)
            end
        end
    end

    # SOUNDNESS: Ensure no SSA value defined inside `visited` escapes outside `visited`,
    # and no `PhiNode` in `skip_bb` observes a different incoming value from `visited` vs `bc_bb_idx`!
    if !has_unrecognized_throw && !isempty(visited)
        region_defs = Set{Int}()
        for b in visited
            for i in ir.cfg.blocks[b].stmts
                push!(region_defs, i)
            end
        end
        for b_out in 1:length(ir.cfg.blocks)
            (b_out in visited || b_out in throw_bbs) && continue
            for i in ir.cfg.blocks[b_out].stmts
                st_out = ir.stmts.stmt[i]
                st_out === nothing && continue
                for ur in userefs(st_out)
                    v = ur[]
                    if v isa SSAValue && (v.id in region_defs)
                        has_unrecognized_throw = true
                        break
                    end
                end
                has_unrecognized_throw && break
            end
            has_unrecognized_throw && break
        end
        if !has_unrecognized_throw && 1 <= skip_bb <= length(ir.cfg.blocks)
            skip_block = ir.cfg.blocks[skip_bb]
            for i in skip_block.stmts
                phi = ir.stmts.stmt[i]
                phi isa PhiNode || break
                has_bc, val_bc = _phi_val_from_pred(phi, bc_bb_idx)
                for b in visited
                    if skip_bb in ir.cfg.blocks[b].succs
                        has_b, val_b = _phi_val_from_pred(phi, b)
                        if has_bc != has_b || (has_bc && val_bc !== val_b)
                            has_unrecognized_throw = true
                            break
                        end
                    end
                end
                has_unrecognized_throw && break
            end
        end
    end

    return (checks, has_unrecognized_throw)
end

function _suggest_precondition(st::FactState, idx_t::AbstractTerm, len_t::AbstractTerm, ir::IRCode)
    idx_c = _canon(st, idx_t)
    len_c = _canon(st, len_t)
    idx_nm = _term_name(st, idx_c)
    len_nm = _term_name(st, len_c)

    if idx_c isa SSATerm && idx_c.id <= length(ir.stmts)
        src_stmt = ir.stmts.stmt[idx_c.id]
        if _resolve_callee(src_stmt, ir) === Core.memoryrefget
            args = _call_args(src_stmt)
            rt = !isempty(args) ? _val_to_term(args[1]) : nothing
            if rt !== nothing
                rinfo = get(st.memref_owner, _canon(st, rt), nothing)
                owner = rinfo !== nothing ? _canon(st, rinfo[1]) : _canon(st, rt)
                if owner isa ArgTerm && len_c isa LenTerm && len_c.arr isa ArgTerm
                    arr_nm = _term_name(st, len_c.arr)
                    perm_nm = _term_name(st, owner)
                    was_lost_alias = any(lf -> occursin("checkbounds", lf.fact_desc) && occursin("writes to Memory{", lf.reason), st.lost_facts)
                    if was_lost_alias
                        return "@requires !Base.mightalias(dest, $perm_nm)  # prevent aliasing with written array"
                    end
                    return "@requires checkbounds(Bool, $arr_nm, $perm_nm)"
                end
            end
        end
    end

    if len_c isa LenTerm && len_c.arr isa ArgTerm
        for ((a, b), c) in st.diffs
            if a == idx_c && b isa LenTerm && b.arr isa ArgTerm && b.arr != len_c.arr && c <= 0
                a_nm = _term_name(st, b.arr)
                b_nm = _term_name(st, len_c.arr)
                return "@requires length($a_nm) <= length($b_nm)"
            end
        end
    end

    if idx_c isa ArgTerm && len_c isa LenTerm
        return "@requires 1 <= $idx_nm <= $len_nm"
    end

    return ""
end

# Shared single-pass IR retrieval + analysis used by BOTH `audit_inbounds` and `verify`
# so `verify` never runs `code_ircode` or `_analyze_ircode` twice!
function _audit_and_analyze(@nospecialize(f), @nospecialize(argtypes::Tuple);
                            world::UInt=Base.get_world_counter(),
                            for_codegen::Bool=false)
    fname = f isa Function ? nameof(f) : Symbol(string(f))
    tt_full = Tuple{Core.Typeof(f), argtypes...}
    matches = try Base._methods_by_ftype(tt_full, -1, world) catch; nothing end
    m = (matches !== nothing && length(matches) == 1) ? matches[1].method : (try which(f, argtypes) catch; nothing end)

    irs = try
        _get_ircode(f, argtypes; world=world)
    catch e
        rep = AuditReport(fname, m, argtypes, AuditSite[], ["failed to obtain IRCode: $(typeof(e))"], false)
        return (audit=rep, analyses=Any[])
    end
    if isempty(irs)
        rep = AuditReport(fname, m, argtypes, AuditSite[], ["inference produced no IRCode"], false)
        return (audit=rep, analyses=Any[])
    end

    sites = AuditSite[]
    all_warnings = String[]
    inference_ok = true
    analyses = Any[]

    for (match_idx, entry) in enumerate(irs)
        ir = entry.first
        ret_t = entry.second
        if !(ir isa IRCode)
            inference_ok = false
            push!(all_warnings, "inference did not produce IRCode for matching method $(ir)")
            continue
        end
        cur_m = (matches !== nothing && match_idx <= length(matches)) ? matches[match_idx].method :
                (length(irs) == 1 ? m : nothing)
        fb_file = cur_m === nothing ? :unknown : cur_m.file
        fb_line = cur_m === nothing ? 0 : Int(cur_m.line)
        res = _analyze_ircode(ir, cur_m, argtypes, fb_file, fb_line; world=world, for_codegen=for_codegen)
        append!(all_warnings, res.warnings)
        push!(analyses, (ir=ir, ret_t=ret_t, method=cur_m, res=res))
        stmt_states = res.stmt_states
        use_counts = _compute_ssa_use_counts(ir)
        dt = construct_domtree(ir)

        for idx in 1:length(ir.stmts)
            stmt = ir.stmts.stmt[idx]
            if Meta.isexpr(stmt, :boundscheck)
                is_false = length(stmt.args) == 1 && stmt.args[1] === false
                is_prop  = isempty(stmt.args)
                (is_false || is_prop) || continue

                kind = is_false ? :boundscheck_false : :boundscheck_propagate
                f_sym, ln = _stmt_line_info(ir, idx, fb_file, fb_line)
                checks, has_unrec = _find_all_bounds_checks_in_region(ir, idx, stmt_states;
                                                                      use_counts=use_counts, domtree=dt)
                if isempty(checks) || has_unrec
                    push!(sites, AuditSite(kind, :skipped, idx, f_sym, ln,
                                           has_unrec ? "compound or custom @boundscheck with unmodeled check" :
                                                       "non-vector or custom @boundscheck block",
                                           "", String[]))
                    continue
                end

                st_bc = get(stmt_states, idx, checks[1].state)
                all_proved = true
                first_unproved = nothing
                need_parts = String[]
                prov = String[]

                for ch in checks
                    st_use = get(stmt_states, ch.check_idx, st_bc)
                    nd = "1 <= $(_term_name(st_use, ch.idx_term)) <= $(_term_name(st_use, ch.len_term))"
                    push!(need_parts, nd)
                    if _proves_inbounds(st_use, ch.idx_term, ch.len_term)
                        ic = _canon(st_use, ch.idx_term)
                        haskey(st_use.established_notes, ic) && push!(prov, st_use.established_notes[ic])
                    else
                        all_proved = false
                        first_unproved === nothing && (first_unproved = (ch, st_use))
                    end
                end

                need_desc = join(need_parts, " && ")
                if all_proved
                    push!(sites, AuditSite(kind, :proved, idx, f_sym, ln, need_desc, "", unique(prov)))
                else
                    ch, st_use = first_unproved
                    uprov = String[]
                    for lf in st_use.lost_facts
                        push!(uprov, "known at line $(lf.established_line): $(lf.fact_desc)")
                        push!(uprov, "lost at line $(lf.lost_line): $(lf.reason)")
                    end
                    sug = _suggest_precondition(st_use, ch.idx_term, ch.len_term, ir)
                    status = isempty(sug) ? :unproved : :needs_precondition
                    push!(sites, AuditSite(kind, status, idx, f_sym, ln, need_desc, sug, uprov))
                end
            elseif has_flag(ir.stmts.flag[idx], IR_FLAG_INBOUNDS) && (Meta.isexpr(stmt, :invoke) || Meta.isexpr(stmt, :call))
                callee = _resolve_callee(stmt, ir)
                (callee isa Core.Builtin || callee isa Core.IntrinsicFunction) && continue
                f_sym, ln = _stmt_line_info(ir, idx, fb_file, fb_line)
                cname = callee === nothing ? "dynamic call" : string(callee)
                push!(sites, AuditSite(:inbounds_call, :skipped, idx, f_sym, ln,
                                       "uninlined `@inbounds` call to `$cname`", "", String[]))
            end
        end
    end

    return (audit=AuditReport(fname, m, argtypes, sites, all_warnings, inference_ok), analyses=analyses)
end

"""
    audit_inbounds(f, argtypes::Tuple) -> AuditReport

Read-only Phase 0 auditor for existing `@inbounds` sites in `(f, argtypes)`.
Audits ALL matching specializations returned by `code_ircode(f, argtypes)`.
"""
function audit_inbounds(@nospecialize(f), @nospecialize(argtypes::Tuple);
                        world::UInt=Base.get_world_counter(),
                        for_codegen::Bool=false)
    return _audit_and_analyze(f, argtypes; world=world, for_codegen=for_codegen).audit
end

# ============================================================================
# 9. Modular Verifier (`verify`)
# ============================================================================

"""
    verify(f, argtypes::Tuple) -> VerificationReport

Run the Stage 1 native verifier on specialization `(f, argtypes)`.
Fails closed: inference failure produces an explicit `:failed` obligation.
Checks:
1. All `@inbounds`-elided / propagated `@boundscheck` sites,
2. Direct callees' own `@requires` obligations at `:invoke` call sites,
3. Own `@ensures` postconditions (including `@old(length(v))`) across every reachable `ReturnNode`,
4. RCJulia conformance of statically consumed `@requires` predicates,
5. Inherited-contract obligations.
"""
function verify(@nospecialize(f), @nospecialize(argtypes::Tuple);
                world::UInt=Base.get_world_counter(),
                for_codegen::Bool=false)
    tt_full = Tuple{Core.Typeof(f), argtypes...}
    matches = try Base._methods_by_ftype(tt_full, -1, world) catch; nothing end
    m_top = (matches !== nothing && length(matches) == 1) ? matches[1].method : nothing
    own_meta = m_top !== nothing ? _trusted_contract_of(m_top; world=world, for_codegen=for_codegen) : nothing
    memo_key = m_top !== nothing ? (tt_full, world, for_codegen, own_meta) : nothing
    if memo_key !== nothing
        cached = Base.@lock _CACHE_LOCK get(_VERIFY_MEMO, memo_key, nothing)
        cached !== nothing && return cached
    end

    vstack = _get_verify_stack()
    pushed = false
    if m_top !== nothing && !(m_top in vstack)
        push!(vstack, m_top)
        pushed = true
    end
    cycle_flags = _push_cycle_tracker!()
    try
        rep = _verify_impl(f, argtypes; world=world, for_codegen=for_codegen)
        hit_cycle = cycle_flags[end]
        if memo_key !== nothing && !hit_cycle
            Base.@lock _CACHE_LOCK begin
                length(_VERIFY_MEMO) > 2048 && empty!(_VERIFY_MEMO)
                _VERIFY_MEMO[memo_key] = rep
            end
        end
        return rep
    finally
        pop!(cycle_flags)
        pushed && pop!(vstack)
    end
end

function _is_allowed_modifies_target(st::FactState, t, allowed_args::Set{AbstractTerm}, fresh_allocs::Set{Int})
    t === nothing && return false
    ct = _canon(st, t)
    (ct in allowed_args) && return true
    (ct isa SSATerm && ct.id in fresh_allocs) && return true
    return false
end

# Verify that every reachable mutating statement in `ir` modifies ONLY arguments listed
# in `own_meta.modifies` (or freshly allocated local arrays), and never assigns an unknown
# external `:ref` into any modified array (preserving caller `!mightalias` invariants).
function _verify_modifies(ir::IRCode, own_meta, stmt_states::Dict{Int, FactState}, world::UInt;
                          for_codegen::Bool=false)
    own_meta.modifies === nothing && return true
    cmod = _contracts_mod()
    allowed_args = Set{AbstractTerm}(ArgTerm(own_meta.has_self_param ? k - 1 : k) for k in own_meta.modifies)

    # Identify strictly fresh local allocations (`Core.memorynew` and `Vector`s constructed from them)
    fresh_allocs = Set{Int}()
    for idx in 1:length(ir.stmts)
        stmt = ir.stmts.stmt[idx]
        callee = _resolve_callee(stmt, ir)
        args = _call_args(stmt)
        if callee === Core.memorynew
            push!(fresh_allocs, idx)
        elseif callee === Core.memoryrefnew && !isempty(args) && args[1] isa SSAValue && (args[1].id in fresh_allocs)
            push!(fresh_allocs, idx)
        elseif Meta.isexpr(stmt, :new) && length(stmt.args) >= 2 &&
               _is_array_or_memory_type(ir, SSAValue(idx)) &&
               stmt.args[2] isa SSAValue && (stmt.args[2].id in fresh_allocs)
            push!(fresh_allocs, idx)
        end
    end

    vstack = _get_verify_stack()
    for idx in 1:length(ir.stmts)
        haskey(stmt_states, idx) || continue
        st = stmt_states[idx]
        eff_kind, info, _ = _classify_stmt_effect(ir, idx)
        eff_kind === :pure && continue

        if eff_kind === :element_write
            target = info
            stmt_w = ir.stmts.stmt[idx]
            callee_w = _resolve_callee(stmt_w, ir)
            args_w = _call_args(stmt_w)
            if (callee_w === Core.memoryrefset! || callee_w === Core.memoryrefunset!) && !isempty(args_w)
                rt_w = _val_to_term(args_w[1])
                rinfo_w = rt_w === nothing ? nothing : get(st.memref_owner, _canon(st, rt_w), nothing)
                target = (rinfo_w !== nothing && rinfo_w[2] == st.h_size) ? rinfo_w[1] : nothing
            end
            _is_allowed_modifies_target(st, target, allowed_args, fresh_allocs) || return false
            continue
        end

        # `eff_kind === :havoc`: check allowlisted target-scoped mutations and `@modifies`-bounded callees
        stmt = ir.stmts.stmt[idx]
        callee = _resolve_callee(stmt, ir)
        args = _call_args(stmt)

        if callee === Core.setfield! && length(args) >= 3 && _is_vector_type(ir, args[1])
            fld = args[2] isa QuoteNode ? args[2].value : args[2]
            obj_t = _val_to_term(args[1])
            if fld === :size && _is_allowed_modifies_target(st, obj_t, allowed_args, fresh_allocs)
                continue
            elseif fld === :ref && _is_allowed_modifies_target(st, obj_t, allowed_args, fresh_allocs) &&
                   args[3] isa SSAValue && (args[3].id in fresh_allocs)
                continue
            end
            return false
        end

        rc_m = _resolve_contract_call(stmt, ir, st, world, for_codegen)
        if rc_m !== nothing
            cm = rc_m.method
            cmeta = rc_m.meta
            cmeta.modifies === nothing && return false
            c_callee_argtypes = rc_m.callee_argtypes
            c_pred_argtypes = rc_m.pred_argtypes
            c_arg_map = rc_m.arg_map

            if !isempty(cmeta.requires)
                req_res = _check_callee_requires_at(st, cmeta, c_pred_argtypes, c_arg_map, idx, :unknown, 0; world=world)
                req_res.all_proved || return false
            end

            mod_est = cmeta.is_axiom
            if !mod_est && callee !== nothing
                if cm in vstack
                    _mark_verify_cycle_hit!()
                else
                    srep = verify(callee, c_callee_argtypes; world=world, for_codegen=for_codegen)
                    if srep.method === cm && _is_report_clean_for_callee(srep)
                        for o in srep.obligations
                            if o.kind === :modifies && o.status === :proved
                                mod_est = true
                                break
                            end
                        end
                    end
                end
            end
            mod_est || return false

            for k in cmeta.modifies
                mt = get(c_arg_map, k, nothing)
                _is_allowed_modifies_target(st, mt, allowed_args, fresh_allocs) || return false
            end
            continue
        end

        return false
    end
    return true
end

function _verify_impl(@nospecialize(f), @nospecialize(argtypes::Tuple);
                      world::UInt=Base.get_world_counter(),
                      for_codegen::Bool=false)
    cmod = _contracts_mod()
    aa = _audit_and_analyze(f, argtypes; world=world, for_codegen=for_codegen)
    audit = aa.audit
    analyses = aa.analyses
    obs = VerificationObligation[]

    # SOUNDNESS: fail closed if inference failed!
    if !audit.inference_ok
        push!(obs, VerificationObligation(:inference, :failed, 0, :unknown, 0,
                                          "inference must produce typed IRCode", "", copy(audit.warnings)))
    end

    for s in audit.sites
        st = s.status === :unproved ? :failed : s.status
        ob_kind = s.kind === :inbounds_call ? :inbounds_call : :boundscheck
        push!(obs, VerificationObligation(ob_kind, st, s.stmt_idx, s.file, s.line,
                                          s.need_desc, s.suggestion, s.provenance))
    end

    rc_ok = true
    warnings = copy(audit.warnings)

    # Reuse the SINGLE analysis pass from `_audit_and_analyze` for callee `@requires`
    # and own `@ensures` postconditions!
    for entry in analyses
        ir = entry.ir::IRCode
        ret_t = entry.ret_t
        cur_m = entry.method
        res = entry.res
        stmt_states = res.stmt_states
        own_meta = res.own_meta

        # 1. Emit callee `@requires` obligations recorded during the single analysis pass
        for idx in sort!(collect(keys(res.callee_obs)))
            append!(obs, res.callee_obs[idx])
        end

        # 2. Verify own `@ensures` postconditions across every reachable `ReturnNode`!
        if own_meta !== nothing && !isempty(own_meta.ensures)
            ret_nodes = Tuple{Int, Any, FactState}[]
            for idx in 1:length(ir.stmts)
                stmt = ir.stmts.stmt[idx]
                if stmt isa ReturnNode && isdefined(stmt, :val) && haskey(stmt_states, idx)
                    push!(ret_nodes, (idx, stmt.val, stmt_states[idx]))
                end
            end
            id_arg_map = Dict{Int, AbstractTerm}(i => ArgTerm(i) for i in 2:length(ir.argtypes))
            pred_base_argtypes = own_meta.has_self_param ? (Core.Typeof(f), argtypes...) : argtypes
            # When `has_self_param`, predicate `Argument(2)` is `ret`, `Argument(3)` is `self` (`ArgTerm(1)`),
            # `Argument(k >= 4)` is user arg (`ArgTerm(k - 2)`), so shift arg_map appropriately.
            ens_arg_map = own_meta.has_self_param ?
                Dict{Int, AbstractTerm}(i + 1 => ArgTerm(i) for i in 1:length(ir.argtypes)) : id_arg_map
            m_arg_names = _arg_names_for_method(cur_m)

            for cl in own_meta.ensures
                pf = cmod.predicate_function(own_meta, cl)
                if pf === nothing
                    push!(obs, VerificationObligation(:ensures, :skipped, 0, cl.file, cl.line,
                                                      "`@ensures $(cl.expr_str)` (predicate unavailable)", "", String[]))
                    continue
                end

                sf = cl.snap_fn
                pres = _get_pred_summary(pf, (ret_t, pred_base_argtypes...), world, true,
                                         sf, pred_base_argtypes, m_arg_names, cl.line, cl.expr_str)
                if pres === nothing
                    push!(obs, VerificationObligation(:ensures, :skipped, 0, cl.file, cl.line,
                                                      "`@ensures $(cl.expr_str)` (predicate/snapshot IR unavailable)", "", String[]))
                    continue
                end
                if pres.sufficient === nothing || isempty(ret_nodes)
                    push!(obs, VerificationObligation(:ensures, :skipped, 0, cl.file, cl.line,
                                                      "`@ensures $(cl.expr_str)` (outside Stage 1)", "", String[]))
                    continue
                end
                all_ret_ok = true
                for (_, rval, rst) in ret_nodes
                    rt_term = _val_to_term(rval)
                    crt = rt_term === nothing ? nothing : _canon(rst, rt_term)
                    for cf in pres.sufficient
                        if !_proves_constraint(rst, cf, crt, ens_arg_map)
                            all_ret_ok = false
                            break
                        end
                    end
                    all_ret_ok || break
                end
                push!(obs, VerificationObligation(:ensures, all_ret_ok ? :proved : :failed, 0, cl.file, cl.line,
                                                  "`@ensures $(cl.expr_str)`", "", String[]))
            end
        end

        # 3. Verify own `@modifies` framing clause (for untrusted `@contract`; `@axiom` is trusted)
        if own_meta !== nothing && own_meta.modifies !== nothing
            mod_ok = own_meta.is_axiom || _verify_modifies(ir, own_meta, stmt_states, world; for_codegen=for_codegen)
            mod_desc = isempty(own_meta.modifies) ? "`@modifies ()`" :
                "`@modifies " * join([_term_name(FactState(_arg_names_for_method(cur_m)),
                                                 ArgTerm(own_meta.has_self_param ? k - 1 : k))
                                      for k in own_meta.modifies], ", ") * "`"
            push!(obs, VerificationObligation(:modifies, own_meta.is_axiom ? :trusted : (mod_ok ? :proved : :failed),
                                              0, own_meta.file, own_meta.line, mod_desc, "", String[]))
        end
    end

    if audit.method !== nothing
        meta = cmod.contract_of(audit.method; world=world)
        if meta !== nothing
            req_argtypes = meta.has_self_param ? (Core.Typeof(f), argtypes...) : argtypes
            for cl in meta.requires
                pf = cmod.predicate_function(meta, cl)
                pf === nothing && continue
                rc = check_rcjulia(pf, req_argtypes)
                if !rc.ok
                    rc_ok = false
                    push!(obs, VerificationObligation(:rcjulia, :failed, 0, cl.file, cl.line,
                                                      "RCJulia conformance of `@requires $(cl.expr_str)`",
                                                      "", rc.reasons))
                end
            end
        end
        inh = cmod.inherited_contracts(audit.method)
        if !isempty(inh) && (meta === nothing || meta.inherit)
            for (sm, smeta) in inh
                push!(warnings, "method inherits contract from `$(sm)` ($(length(smeta.ensures)) ensures clause(s)); verify against parent contract or use `@contract inherit=false \"reason\"`")
            end
        end
    end

    return VerificationReport(audit.func_name, audit.method, argtypes, obs, warnings, rc_ok)
end
