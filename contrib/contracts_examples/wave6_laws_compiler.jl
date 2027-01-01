# This file is a part of Julia. License is MIT: https://julialang.org/license
#
# Wave 6A — Multi-Function Relational & Algebraic Laws for `Compiler`
#
# Expresses all laws strictly as plain named Julia helper functions + out-of-line
# `@contract` and `@axiom` declarations (using `Base.Experimental.Contracts` and
# `Compiler.ContractsPass`, including call-site `@old`, `@modifies`,
# `Contracts.disjoint`, and `nothing`-return `@ensures`).
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_compiler.jl

using Test
using InteractiveUtils: @activate
using Compiler

@activate Compiler

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using Compiler.ContractsPass

const C = Compiler
const EA = Compiler.EscapeAnalysis
const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

function invoked_targets(ir::Compiler.IRCode)
    out = Tuple{Symbol, Any}[]
    for i in 1:length(ir.stmts)
        st = ir.stmts.stmt[i]
        if Meta.isexpr(st, :invoke) && !isempty(st.args) && st.args[1] isa Core.CodeInstance
            ci = st.args[1]::Core.CodeInstance
            mi = Compiler.get_ci_mi(ci)
            if mi.def isa Method
                push!(out, (mi.def.name, ci.owner))
            end
        end
    end
    return out
end

# ============================================================================
# Part 1: Type-Lattice Algebraic Laws (Plain Named Functions + `@contract`)
# ============================================================================

function law_lattice_reflexivity(L::C.AbstractLattice, @nospecialize(a))
    return C.:(⊑)(L, a, a) && C.is_lattice_equal(L, a, a)
end
@contract law_lattice_reflexivity(L::C.AbstractLattice, a) begin
    @requires C.is_valid_lattice(L, a)
    @ensures r -> r === true
end

function law_lattice_antisymmetry(L::C.AbstractLattice, @nospecialize(a), @nospecialize(b))
    return C.is_lattice_equal(L, a, b) == (C.:(⊑)(L, a, b) && C.:(⊑)(L, b, a))
end
@contract law_lattice_antisymmetry(L::C.AbstractLattice, a, b) begin
    @requires C.is_valid_lattice(L, a) && C.is_valid_lattice(L, b)
    @ensures r -> r === true
end

function law_lattice_transitivity(L::C.AbstractLattice, @nospecialize(a), @nospecialize(b), @nospecialize(c))
    return !(C.:(⊑)(L, a, b) && C.:(⊑)(L, b, c)) || C.:(⊑)(L, a, c)
end
@contract law_lattice_transitivity(L::C.AbstractLattice, a, b, c) begin
    @requires C.is_valid_lattice(L, a) && C.is_valid_lattice(L, b) && C.is_valid_lattice(L, c)
    @ensures r -> r === true
end

function law_tmerge_upper_bounds(L::C.AbstractLattice, @nospecialize(a), @nospecialize(b))
    m = C.tmerge(L, a, b)
    return C.is_valid_lattice(L, m) && C.:(⊑)(L, a, m) && C.:(⊑)(L, b, m)
end
@contract law_tmerge_upper_bounds(L::C.AbstractLattice, a, b) begin
    @requires C.is_valid_lattice(L, a) && C.is_valid_lattice(L, b)
    @ensures r -> r === true
end

function law_tmerge_idempotence(L::C.AbstractLattice, @nospecialize(a))
    return C.is_lattice_equal(L, C.tmerge(L, a, a), a)
end
@contract law_tmerge_idempotence(L::C.AbstractLattice, a) begin
    @requires C.is_valid_lattice(L, a)
    @ensures r -> r === true
end

function law_tmerge_commutativity(L::C.AbstractLattice, @nospecialize(a), @nospecialize(b))
    return C.is_lattice_equal(L, C.tmerge(L, a, b), C.tmerge(L, b, a))
end
@contract law_tmerge_commutativity(L::C.AbstractLattice, a, b) begin
    @requires C.is_valid_lattice(L, a) && C.is_valid_lattice(L, b)
    @ensures r -> r === true
end

function law_tmeet_lower_bounds(L::C.AbstractLattice, @nospecialize(a), @nospecialize(t::Type))
    m = C.tmeet(L, a, t)
    return C.is_valid_lattice(L, m) &&
           C.:(⊑)(L, m, a) &&
           C.:(⊑)(L, m, t) &&
           (C.widenconst(m) <: t)
end
@contract law_tmeet_lower_bounds(L::C.AbstractLattice, a, t::Type) begin
    @requires C.is_valid_lattice(L, a)
    @ensures r -> r === true
end

function law_tmeet_idempotence(L::C.AbstractLattice, @nospecialize(a))
    w = C.widenconst(a)
    m = C.tmeet(L, a, w)
    return C.is_lattice_equal(L, m, a)
end
@contract law_tmeet_idempotence(L::C.AbstractLattice, a) begin
    @requires C.is_valid_lattice(L, a)
    @ensures r -> r === true
end

function law_widenconst_monotonicity(L::C.AbstractLattice, @nospecialize(a), @nospecialize(b))
    return !C.:(⊑)(L, a, b) || (C.widenconst(a) <: C.widenconst(b))
end
@contract law_widenconst_monotonicity(L::C.AbstractLattice, a, b) begin
    @requires C.is_valid_lattice(L, a) && C.is_valid_lattice(L, b)
    @ensures r -> r === true
end

function law_typejoin_typeintersect_consistency(@nospecialize(a::Type), @nospecialize(b::Type))
    j = typejoin(a, b)
    ti = typeintersect(a, b)
    return (a <: j) && (b <: j) && (C.hasintersect(a, b) == (ti !== Union{}))
end
@contract law_typejoin_typeintersect_consistency(a::Type, b::Type) begin
    @ensures r -> r === true
end

function law_limit_type_size_soundness(@nospecialize(t::Type), @nospecialize(c::Type),
                                       @nospecialize(s::Type), d::Int, l::Int)
    r = C.limit_type_size(t, c, s, d, l)
    return t <: r
end
@contract law_limit_type_size_soundness(t::Type, c::Type, s::Type, d::Int, l::Int) begin
    @requires d >= 0 && l >= 0
    @ensures r -> r === true
end

# ============================================================================
# Part 2: Effects Algebra & Inference-vs-Runtime Soundness Laws
# ============================================================================

function law_effects_encode_decode_roundtrip(e::C.Effects)
    return C.decode_effects(C.encode_effects(e)) === e
end
@contract law_effects_encode_decode_roundtrip(e::C.Effects) begin
    @ensures r -> r === true
end

function law_effects_merge_algebra(a::C.Effects, b::C.Effects, c::C.Effects)
    idemp = C.merge_effects(a, a) === a
    comm = C.merge_effects(a, b) === C.merge_effects(b, a)
    assoc = C.merge_effects(C.merge_effects(a, b), c) === C.merge_effects(a, C.merge_effects(b, c))
    ident = C.merge_effects(a, C.EFFECTS_TOTAL) === a && C.merge_effects(C.EFFECTS_TOTAL, a) === a
    absorb = C.merge_effects(a, C.EFFECTS_MINIMAL) === C.EFFECTS_MINIMAL
    return idemp && comm && assoc && ident && absorb
end
@contract law_effects_merge_algebra(a::C.Effects, b::C.Effects, c::C.Effects) begin
    @ensures r -> r === true
end

function law_effects_better_order(a::C.Effects, b::C.Effects)
    m = C.merge_effects(a, b)
    return C.is_better_effects(a, b) == (a !== b && m === b)
end
@contract law_effects_better_order(a::C.Effects, b::C.Effects) begin
    @ensures r -> r === true
end

function law_effects_predicate_monotonicity(a::C.Effects, b::C.Effects)
    m = C.merge_effects(a, b)
    fold_ok = !C.is_foldable(m) || (C.is_foldable(a) && C.is_foldable(b))
    rem_ok = !C.is_removable_if_unused(m) || (C.is_removable_if_unused(a) && C.is_removable_if_unused(b))
    cons_ok = !C.is_consistent(m) || (C.is_consistent(a) && C.is_consistent(b))
    ef_ok = !C.is_effect_free(m) || (C.is_effect_free(a) && C.is_effect_free(b))
    nt_ok = !C.is_nothrow(m) || (C.is_nothrow(a) && C.is_nothrow(b))
    return fold_ok && rem_ok && cons_ok && ef_ok && nt_ok
end
@contract law_effects_predicate_monotonicity(a::C.Effects, b::C.Effects) begin
    @ensures r -> r === true
end

function law_infer_runtime_soundness(f, sig::Tuple, args::Tuple)
    tt = Tuple{sig...}
    rt = Base.infer_return_type(f, tt)
    eff = Base.infer_effects(f, tt)
    exct = Base.infer_exception_type(f, tt)
    try
        val = Base.invokelatest(f, args...)
        return (rt !== Union{}) && (val isa rt)
    catch e
        return (!C.is_nothrow(eff)) && (e isa exct)
    end
end
@contract law_infer_runtime_soundness(f, sig::Tuple, args::Tuple) begin
    @requires length(sig) == length(args)
    @ensures r -> r === true
end

function law_consistent_effect_soundness(f, sig::Tuple, args::Tuple, mutator!)
    tt = Tuple{sig...}
    eff = Base.infer_effects(f, tt)
    C.is_consistent(eff) || return true
    v1 = f(args...)
    mutator!()
    v2 = f(args...)
    return v1 === v2
end
@contract law_consistent_effect_soundness(f, sig::Tuple, args::Tuple, mutator!) begin
    @requires length(sig) == length(args)
    @ensures r -> r === true
end

function law_effect_free_soundness(f, sig::Tuple, state_ref::Ref{Int}, args::Tuple)
    tt = Tuple{sig...}
    eff = Base.infer_effects(f, tt)
    C.is_effect_free(eff) || return true
    before = state_ref[]
    f(args...)
    return state_ref[] === before
end
@contract law_effect_free_soundness(f, sig::Tuple, state_ref::Ref{Int}, args::Tuple) begin
    @requires length(sig) == length(args)
    @ensures r -> r === true
end

function law_opt_runtime_equivalence(f, args::Tuple)
    opt_threw = nothing
    opt_val = nothing
    try
        opt_val = f(args...)
    catch e
        opt_threw = typeof(e)
    end
    dyn_threw = nothing
    dyn_val = nothing
    try
        dyn_val = Base.invokelatest(f, Base.inferencebarrier(args)...)
    catch e
        dyn_threw = typeof(e)
    end
    if opt_threw === nothing && dyn_threw === nothing
        return opt_val === dyn_val
    end
    return opt_threw === dyn_threw
end
@contract law_opt_runtime_equivalence(f, args::Tuple) begin
    @ensures r -> r === true
end

# ============================================================================
# Part 3: SSAIR Pass Pipeline, DomTree & EscapeAnalysis Laws
# ============================================================================

function law_verify_ir_pass_pipeline(f, tt::Tuple)
    ir, _ = only(Base.code_ircode(f, tt))
    C.verify_ir(ir)
    ir1 = C.compact!(copy(ir))
    C.verify_ir(ir1)
    ir2 = C.cfg_simplify!(copy(ir1))
    C.verify_ir(ir2)
    ir3, _ = C.adce_pass!(copy(ir2))
    C.verify_ir(ir3)
    ir4 = C.sroa_pass!(copy(ir3))
    C.verify_ir(ir4)
    # Round-trip replace_code_newstyle! -> inflate_ir -> verify_ir
    ci = ccall(:jl_new_code_info_uninit, Ref{Core.CodeInfo}, ())
    nargs = length(tt) + 1
    ci.slotnames = [Symbol(:arg, i) for i in 1:nargs]
    ci.slotflags = fill(UInt8(0), nargs)
    ci.slottypes = copy(ir4.argtypes)
    ci.nargs = nargs
    ci.isva = false
    ci.min_world = 1
    ci.max_world = typemax(UInt)
    C.replace_code_newstyle!(ci, copy(ir4))
    ir5 = C.inflate_ir(ci)
    C.verify_ir(ir5)
    return true
end
@contract law_verify_ir_pass_pipeline(f, tt::Tuple) begin
    @ensures r -> r === true
end

function law_domtree_exact_dominance(bbs::Vector{C.BasicBlock})
    dt = C.construct_domtree(bbs)
    n = length(bbs)
    # BFS reachability from entry block 1
    reach = falses(n)
    q = Int[1]
    reach[1] = true
    while !isempty(q)
        u = popfirst!(q)
        for v in bbs[u].succs
            if !reach[v]
                reach[v] = true
                push!(q, v)
            end
        end
    end
    for a in 1:n, b in 1:n
        (reach[a] && reach[b]) || continue
        d = C.dominates(dt, a, b)
        # Path-cut definition: a dominates b iff removing a disconnects 1 from b
        can_avoid = false
        if a != 1
            vis = falses(n)
            vis[1] = true
            qq = Int[1]
            while !isempty(qq)
                u = popfirst!(qq)
                if u == b
                    can_avoid = true
                    break
                end
                for v in bbs[u].succs
                    if v != a && !vis[v]
                        vis[v] = true
                        push!(qq, v)
                    end
                end
            end
        end
        d == (!can_avoid) || return false
    end
    return true
end
@contract law_domtree_exact_dominance(bbs::Vector{C.BasicBlock}) begin
    @requires !isempty(bbs)
    @ensures r -> r === true
end

function law_escape_lattice_algebra(a::EA.EscapeInfo, b::EA.EscapeInfo)
    antisym = (a == b) == (EA.:(⊑ₑ)(a, b) && EA.:(⊑ₑ)(b, a))
    hash_ok = !(a == b) || (hash(a) == hash(b))
    j = EA.:(⊔ₑ)(a, b)
    ub = EA.:(⊑ₑ)(a, j) && EA.:(⊑ₑ)(b, j)
    comm = (j == EA.:(⊔ₑ)(b, a))
    return antisym && hash_ok && ub && comm
end
@contract law_escape_lattice_algebra(a::EA.EscapeInfo, b::EA.EscapeInfo) begin
    @ensures r -> r === true
end

# ============================================================================
# Part 4: Static Stage 1 Multi-Function Framing Contracts (`@modifies`,
#         `Contracts.disjoint`, call-site `@old`, `nothing`-return `@ensures`)
#         on Real `Compiler` Data Structure Kernels
# ============================================================================

# --- 4.1 `IntDisjointSet` (Compiler/src/ssair/disjoint_set.jl) ---
# Primitives + composed multi-function sequence preserving `length(parents) == length(ranks)`
@noinline function ids_push_parent!(parents::Vector{Int}, x::Int)
    push!(parents, x)
    return nothing
end
@contract ids_push_parent!(parents::Vector{Int}, x::Int) begin
    @modifies parents
    @ensures length(parents) == @old(length(parents)) + 1
    @ensures !isempty(parents)
end

@noinline function ids_push_rank!(ranks::Vector{Int})
    push!(ranks, 0)
    return nothing
end
@contract ids_push_rank!(ranks::Vector{Int}) begin
    @modifies ranks
    @ensures length(ranks) == @old(length(ranks)) + 1
    @ensures !isempty(ranks)
end

function ids_push_both!(parents::Vector{Int}, ranks::Vector{Int})
    n = length(parents) + 1
    ids_push_parent!(parents, n)
    ids_push_rank!(ranks)
    return n
end
@contract ids_push_both!(parents::Vector{Int}, ranks::Vector{Int}) begin
    @requires disjoint(parents, ranks)
    @requires length(parents) == length(ranks)
    @modifies parents, ranks
    @ensures length(parents) == @old(length(parents)) + 1
    @ensures length(ranks) == @old(length(ranks)) + 1
    @ensures length(parents) == length(ranks)
end

function ids_root_union_step!(parents::Vector{Int}, ranks::Vector{Int}, x::Int, y::Int)
    xrank = ranks[x]
    yrank = ranks[y]
    if xrank < yrank
        x, y = y, x
    elseif xrank == yrank
        ranks[x] = xrank + 1
    end
    parents[y] = x
    return x
end
@contract ids_root_union_step!(parents::Vector{Int}, ranks::Vector{Int}, x::Int, y::Int) begin
    @requires disjoint(parents, ranks)
    @requires length(parents) == length(ranks)
    @requires 1 <= x <= length(parents)
    @requires 1 <= y <= length(parents)
    @modifies parents, ranks
    @ensures length(parents) == @old(length(parents))
    @ensures length(ranks) == @old(length(ranks))
end

function proved_ids_root_union_caller!(parents::Vector{Int}, ranks::Vector{Int}, x::Int, y::Int)
    disjoint(parents, ranks) || throw(ArgumentError("parents and ranks must be disjoint"))
    length(parents) == length(ranks) || throw(DimensionMismatch("length mismatch"))
    (1 <= x <= length(parents) && 1 <= y <= length(parents)) || throw(BoundsError(parents, (x, y)))
    return ids_root_union_step!(parents, ranks, x, y)
end

# --- 4.2 `TwoPhaseDefUseMap` (Compiler/src/ssair/ir.jl) ---
# Disjoint `complete` and `incomplete` index vectors with framed `@modifies` + `@old`
@noinline function tpdu_append!(buf::Vector{Int}, val::Int)
    push!(buf, val)
    return nothing
end
@contract tpdu_append!(buf::Vector{Int}, val::Int) begin
    @modifies buf
    @ensures length(buf) == @old(length(buf)) + 1
    @ensures !isempty(buf)
end

@noinline function tpdu_pop!(buf::Vector{Int})
    return pop!(buf)
end
@axiom tpdu_pop!(buf::Vector{Int}) begin
    @requires !isempty(buf)
    @modifies buf
    @ensures length(buf) == @old(length(buf)) - 1
end

function tpdu_stage_and_drain!(complete::Vector{Int}, incomplete::Vector{Int}, use1::Int, use2::Int)
    tpdu_append!(incomplete, use1)
    tpdu_append!(complete, use2)
    return tpdu_pop!(incomplete)
end
@contract tpdu_stage_and_drain!(complete::Vector{Int}, incomplete::Vector{Int}, use1::Int, use2::Int) begin
    @requires disjoint(complete, incomplete)
    @modifies complete, incomplete
    @ensures length(incomplete) == @old(length(incomplete))
    @ensures length(complete) == @old(length(complete)) + 1
end

# Negative framing soundness witnesses (must fail verification!)
function tpdu_missing_disjoint!(complete::Vector{Int}, incomplete::Vector{Int}, use1::Int, use2::Int)
    tpdu_append!(incomplete, use1)
    tpdu_append!(complete, use2)
    return tpdu_pop!(incomplete)
end

function tpdu_bogus_modifies!(complete::Vector{Int}, incomplete::Vector{Int}, use1::Int)
    tpdu_append!(incomplete, use1)
    return nothing
end
@contract tpdu_bogus_modifies!(complete::Vector{Int}, incomplete::Vector{Int}, use1::Int) begin
    @modifies complete
end

# --- 4.3 `BitSetBoundedMinPrioritySet` (Compiler/src/ssair/ir.jl) ---
# Disjoint worklist + heap buffer sequence with call-site `@old` conservation
function bbmps_enqueue_dequeue_pair!(work::Vector{Int}, seen::Vector{Int}, a::Int, b::Int)
    tpdu_append!(work, a)
    tpdu_append!(work, b)
    tpdu_append!(seen, a)
    x = tpdu_pop!(work)
    y = tpdu_pop!(work)
    return x + y
end
@contract bbmps_enqueue_dequeue_pair!(work::Vector{Int}, seen::Vector{Int}, a::Int, b::Int) begin
    @requires disjoint(work, seen)
    @modifies work, seen
    @ensures length(work) == @old(length(work))
    @ensures length(seen) == @old(length(seen)) + 1
end

# --- 4.4 `IncrementalCompact` (Compiler/src/ssair/ir.jl) ---
# Disjoint `result_flags` and `used_ssas` + `late_fixup` with `@modifies`, `disjoint`, and `@boundscheck` folding
function compact_record_use!(used_ssas::Vector{Int}, late_fixup::Vector{Int}, ssa_id::Int)
    used_ssas[ssa_id] = used_ssas[ssa_id] + 1
    tpdu_append!(late_fixup, ssa_id)
    return nothing
end
@contract compact_record_use!(used_ssas::Vector{Int}, late_fixup::Vector{Int}, ssa_id::Int) begin
    @requires disjoint(used_ssas, late_fixup)
    @requires 1 <= ssa_id <= length(used_ssas)
    @modifies used_ssas, late_fixup
    @ensures length(used_ssas) == @old(length(used_ssas))
    @ensures length(late_fixup) == @old(length(late_fixup)) + 1
end

function proved_compact_record_use_caller!(used_ssas::Vector{Int}, late_fixup::Vector{Int}, ssa_id::Int)
    disjoint(used_ssas, late_fixup) || throw(ArgumentError("buffers must be disjoint"))
    (1 <= ssa_id <= length(used_ssas)) || throw(BoundsError(used_ssas, ssa_id))
    return compact_record_use!(used_ssas, late_fixup, ssa_id)
end

# --- 4.5 `CFG` / `BasicBlock` pred/succ edge sequences (Compiler/src/ssair/ir.jl) ---
@noinline function cfg_push_edge!(edges::Vector{Int}, bb::Int)
    push!(edges, bb)
    return nothing
end
@contract cfg_push_edge!(edges::Vector{Int}, bb::Int) begin
    @modifies edges
    @ensures length(edges) == @old(length(edges)) + 1
    @ensures !isempty(edges)
end

@noinline function cfg_pop_edge!(edges::Vector{Int})
    return pop!(edges)
end
@axiom cfg_pop_edge!(edges::Vector{Int}) begin
    @requires !isempty(edges)
    @modifies edges
    @ensures length(edges) == @old(length(edges)) - 1
end

function cfg_insert_and_rollback_edge!(from_succs::Vector{Int}, to_preds::Vector{Int}, from::Int, to::Int)
    cfg_push_edge!(from_succs, to)
    cfg_push_edge!(to_preds, from)
    cfg_pop_edge!(from_succs)
    cfg_pop_edge!(to_preds)
    return nothing
end
@contract cfg_insert_and_rollback_edge!(from_succs::Vector{Int}, to_preds::Vector{Int}, from::Int, to::Int) begin
    @requires disjoint(from_succs, to_preds)
    @modifies from_succs, to_preds
    @ensures length(from_succs) == @old(length(from_succs))
    @ensures length(to_preds) == @old(length(to_preds))
end

# ============================================================================
# Part 5: Helper Definitions for Wave 6A Bug Witnesses & Runtime Soundness Tests
# ============================================================================

struct W6Empty end
struct W6Pair; a::Any; b::Any; end
struct W6Sing; x::Nothing; end
mutable struct W6MutBox; x::Int; end
mutable struct W6AtomicBox
    @atomic x::Int
    @atomic y::Any
    W6AtomicBox(x) = new(x)
end
struct W6BoxF1; x::Float64; end
struct W6BoxF2; x::Float64; end

# Optimization equivalence test targets
function w6_sroa_atomic_ops(v::Int)
    b = W6AtomicBox(v)
    old = swapfield!(b, :x, v + 1, :sequentially_consistent)
    r = replacefield!(b, :x, v + 1, v + 10, :sequentially_consistent)
    ok1 = setfieldonce!(b, :y, v, :sequentially_consistent)
    ok2 = setfieldonce!(b, :y, v + 1, :sequentially_consistent)
    p = modifyfield!(b, :x, +, 5, :sequentially_consistent)
    return (old, r, ok1, ok2, p, getfield(b, :x, :sequentially_consistent))
end

function w6_lift_float_edge(c::Bool)
    b = c ? W6BoxF1(0.0) : W6BoxF2(-0.0)
    return b.x === 0.0
end

function w6_irr_loop(n::Int)
    s = 0
    n < 0 && @goto test
    @label body
    s += n
    n -= 1
    @label test
    n > 0 && @goto body
    return s
end

function w6_try_catch_finally(x::Any)
    y = 0
    try
        y = x isa Int ? x + 1 : error("bad")
    catch e
        y = e isa ErrorException ? -1 : -2
    finally
        y += 10
    end
    return y
end

function w6_opaque_closure(x::Int)
    oc = Base.Experimental.@opaque (y::Int) -> x + y
    return oc(1) + oc(2)
end

function w6_make_oc(x)
    return Base.Experimental.@opaque (y::Int) -> (x, y)
end

# Bug 1 witnesses: Core.TypeEgal{Union{}} === Core.TypeofBottom::DataType type confusion
w6_bug1_getfield_T(T::Type) = getfield(Core.TypeEgal{T}, :T)
w6_bug1_typeof(T::Type) = typeof(Core.TypeEgal{T})
w6_bug1_isa(T::Type) = Core.TypeEgal{T} isa Core.TypeEgal
w6_bug1_egal(T::Type) = (x = Core.TypeEgal{T}; x === Core.TypeofBottom)

# Bug 2 witness: intrinsic_exct / intrinsic_effects on sdiv_int / udiv_int / srem_int / urem_int
w6_bug2_sdiv_try(a::Bool, b::Bool) = (try; Core.Intrinsics.sdiv_int(a, b); return :ok; catch e; return e; end)
w6_bug2_udiv_try(a::Bool, b::Bool) = (try; Core.Intrinsics.udiv_int(a, b); return :ok; catch e; return e; end)

# Bug 3 witness: EscapeAnalysis.escape_call! on unsafe_store! / pointerset / atomic_pointerset
w6_bug3_unsafe_store(p::Ptr{Any}) = (b = W6MutBox(42); unsafe_store!(p, b); nothing)
w6_bug3_atomic_ptrset(p::Ptr{Any}) = (b = W6MutBox(42); Core.Intrinsics.atomic_pointerset(p, b, :sequentially_consistent); nothing)

# Bug 6 witness: isdefined_tfunc on empty struct with non-Symbol/non-Int field argument
w6_bug6_isdef_tuple(k::String) = isdefined((), k)
w6_bug6_isdef_empty(x::W6Empty, k::Float64) = isdefined(x, k)

# ============================================================================
# Part 6: Runnable Verification & Law-Checking Test Suite
# ============================================================================

@testset "Wave 6A — Compiler Multi-Function Relational & Algebraic Laws" begin

    @testset "1. Type-Lattice Algebraic Laws across ALL Lattice Kinds" begin
        L_jl = C.JLTypeLattice()
        L_const = C.ConstsLattice()
        L_part = C.PartialsLattice(L_const)
        L_cond = C.ConditionalsLattice(L_part)
        L_icond = C.InterConditionalsLattice(L_part)
        L_ma = C.MustAliasesLattice(L_cond)
        L_ima = C.InterMustAliasesLattice(L_icond)
        L_inf = C.InferenceLattice(L_ma)

        ir_oc, _ = only(Base.code_ircode(w6_make_oc, (Int,)))
        po_elem = first(t for t in ir_oc.stmts.type if t isa C.PartialOpaque)
        ptv = C.PartialTypeVar(TypeVar(:T, Union{}, Real), true, true)

        interp = C.NativeInterpreter()
        w = C.get_inference_world(interp)
        mi1 = Base.method_instances(+, (Int, Int), w)[1]
        sv1 = C.InferenceState(C.InferenceResult(mi1), C.retrieve_code_info(mi1, w), :no, interp)
        causes1 = C.IdSet{C.InferenceState}([sv1])

        core_types = Any[
            Union{}, Any, Bool, Int, Float64, Nothing, Symbol, String, Type, Task, TypeVar,
            Core.TypeofBottom, Type{Int}, Core.TypeEgal{Int}, Core.TypeEgal{Union{Int, Float64}},
            Union{Int, Float64}, Union{Bool, Nothing}, Tuple{}, Tuple{Int}, Tuple{Int, Float64},
            Tuple{Vararg{Int}}, Vector{Int}, Vector, W6Empty, W6Pair,
        ]
        std_elems = Any[
            Union{}, Any, Bool, Int, Float64, Nothing, Symbol, Task, TypeVar,
            Union{Int, Float64}, Tuple{Int, Float64}, Tuple{Int, Any}, W6Pair,
            C.Const(1), C.Const(2), C.Const(true), C.Const(false), C.Const(Int),
            ptv,
            C.PartialStruct(L_part, Tuple{Int, Float64}, Union{Nothing,Bool}[false, false], Any[C.Const(1), Float64]),
            C.PartialStruct(L_part, W6Pair, Union{Nothing,Bool}[false, false], Any[C.Const(1), Float64]),
            C.PartialTask(Int), C.PartialTask(Union{Int, Float64}),
            po_elem,
        ]
        cond_elems = Any[
            C.Conditional(2, 0, Int, Float64),
            C.Conditional(2, 0, Int, Union{}),
            C.Conditional(2, 0, Union{}, Float64),
            C.Conditional(3, 0, Int, Float64),
        ]
        icond_elems = Any[
            C.InterConditional(2, Int, Float64),
            C.InterConditional(2, Int, Union{}),
            C.InterConditional(3, Int, Float64),
        ]
        ma_elems = Any[
            C.MustAlias(2, 0, W6Pair, 1, Int),
            C.MustAlias(2, 0, W6Pair, 1, Union{Int, Float64}),
            C.MustAlias(2, 0, W6Pair, 2, Float64),
        ]
        ima_elems = Any[
            C.InterMustAlias(2, W6Pair, 1, Int),
            C.InterMustAlias(2, W6Pair, 2, Float64),
        ]

        # Reflexivity across ALL lattice kinds (including LimitedAccuracy, InterConditional, InterMustAlias)
        for a in vcat(std_elems, cond_elems, ma_elems, [C.LimitedAccuracy(Int, causes1), C.LimitedAccuracy(C.Const(1), causes1)])
            @test law_lattice_reflexivity(L_inf, a)
        end
        for a in vcat(icond_elems, ima_elems)
            @test law_lattice_reflexivity(L_ima, a)
        end

        # Antisymmetry, transitivity, tmerge upper-bounds, idempotence, widenconst monotonicity
        # (excluding known BUG-286 PartialOpaque vs PartialTask pair)
        safe_part_elems = filter(x -> !(x isa C.PartialTask), std_elems)
        for a in safe_part_elems
            @test law_tmerge_idempotence(L_part, a)
            for b in safe_part_elems
                @test law_lattice_antisymmetry(L_part, a, b)
                @test law_tmerge_upper_bounds(L_part, a, b)
                @test law_widenconst_monotonicity(L_part, a, b)
            end
        end
        for a in safe_part_elems[1:12], b in safe_part_elems[1:12], c in safe_part_elems[1:12]
            @test law_lattice_transitivity(L_part, a, b, c)
        end

        # Conditionals & MustAliases lattice laws
        for a in vcat(cond_elems, ma_elems, Any[Union{}, Any, Bool, Int, C.Const(true), C.Const(false)])
            @test law_tmerge_idempotence(L_ma, a)
            for b in vcat(cond_elems, ma_elems, Any[Union{}, Any, Bool, Int, C.Const(true), C.Const(false)])
                @test law_lattice_antisymmetry(L_ma, a, b)
                @test law_tmerge_upper_bounds(L_ma, a, b)
                @test law_widenconst_monotonicity(L_ma, a, b)
            end
        end

        # tmeet lower-bound & idempotence laws (on concrete/union/conditional/mustalias elements)
        meet_targets = Any[Union{}, Any, Bool, Int, Float64, Real, Tuple{Int, Float64}, W6Pair, Task]
        for a in Any[Union{}, Any, Bool, Int, Union{Int, Float64}, C.Const(1), C.Const(true),
                     C.PartialStruct(L_part, Tuple{Int, Float64}, Union{Nothing,Bool}[false, false], Any[C.Const(1), Float64]),
                     C.PartialTask(Int), C.Conditional(2, 0, Int, Float64), C.MustAlias(2, 0, W6Pair, 1, Union{Int, Float64})]
            @test law_tmeet_idempotence(L_ma, a)
            for t in meet_targets
                @test law_tmeet_lower_bounds(L_ma, a, t)
            end
        end

        # typejoin / typeintersect & limit_type_size soundness
        for a in core_types[1:15], b in core_types[1:15]
            @test law_typejoin_typeintersect_consistency(a, b)
        end
        complex_ts = Any[
            Tuple{Tuple{Tuple{Tuple{Int}}}}, Tuple{Int, Float64, String, Symbol, Bool},
            Type{Vector{Vector{Int}}}, Core.TypeEgal{Vector{Int}},
            Union{Vector{Int}, Vector{Float64}, Vector{String}, Vector{Symbol}},
            Pair{T, Vector{T}} where T<:Real,
        ]
        for t in complex_ts, c in complex_ts
            @test law_limit_type_size_soundness(t, c, c, 2, 2)
        end
    end

    @testset "2. Effects Algebra & Inference-vs-Runtime Soundness Laws" begin
        c_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.CONSISTENT_IF_NOTRETURNED,
                  C.CONSISTENT_IF_INACCESSIBLEMEMONLY,
                  C.CONSISTENT_IF_NOTRETURNED | C.CONSISTENT_IF_INACCESSIBLEMEMONLY)
        e_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.EFFECT_FREE_IF_INACCESSIBLEMEMONLY)
        re_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.RESET_SAFE_IF_INACCESSIBLEMEMONLY)
        m_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.INACCESSIBLEMEM_OR_ARGMEMONLY)
        u_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.NOUB_IF_NOINBOUNDS)
        o_vals = (C.ALWAYS_TRUE, C.ALWAYS_FALSE, C.CONSISTENT_OVERLAY)

        eff_sample = C.Effects[]
        for c in c_vals, e in e_vals, m in m_vals, u in u_vals
            push!(eff_sample, C.Effects(c, e, C.ALWAYS_TRUE, true, true, true, m, u, C.ALWAYS_TRUE, true))
        end
        for re in re_vals, o in o_vals
            push!(eff_sample, C.Effects(C.ALWAYS_TRUE, C.ALWAYS_TRUE, re, false, true, false, C.ALWAYS_TRUE, C.ALWAYS_TRUE, o, false))
        end

        for a in eff_sample
            @test law_effects_encode_decode_roundtrip(a)
        end
        for a in eff_sample[1:20], b in eff_sample[1:20]
            @test law_effects_better_order(a, b)
            @test law_effects_predicate_monotonicity(a, b)
        end
        for a in eff_sample[1:10], b in eff_sample[1:10], c in eff_sample[1:10]
            @test law_effects_merge_algebra(a, b, c)
        end

        # Inference-vs-runtime return/throw/exct soundness across normal & throwing calls
        @test law_infer_runtime_soundness(+, (Int, Int), (3, 4))
        @test law_infer_runtime_soundness(div, (Int, Int), (10, 0))
        @test law_infer_runtime_soundness(getindex, (Vector{Int}, Int), ([1, 2], 5))
        @test law_infer_runtime_soundness(Core.apply_type, (Type{Vector}, Type{Int}), (Vector, Int))
        @test law_infer_runtime_soundness(Core.apply_type, (Type{Tuple}, Any), (Tuple, 1))
        @test law_infer_runtime_soundness(fieldtype, (Type{W6Pair}, Symbol), (W6Pair, :a))
        @test law_infer_runtime_soundness(fieldtype, (Type{W6Pair}, Symbol), (W6Pair, :nope))
        @test law_infer_runtime_soundness(Core.typeassert, (Any, Type{Int}), ("bad", Int))
        @test law_infer_runtime_soundness(Core.Intrinsics.checked_sdiv_int, (Int, Int), (10, 2))
        @test law_infer_runtime_soundness(Core.Intrinsics.checked_sdiv_int, (Int, Int), (10, 0))

        # Consistency & effect-free soundness laws
        ref_state = Ref(10)
        @test law_consistent_effect_soundness(+, (Int, Int), (3, 4), () -> (ref_state[] += 1))
        @test law_consistent_effect_soundness(w6_irr_loop, (Int,), (5,), () -> (ref_state[] += 1))
        @test law_effect_free_soundness(+, (Int, Int), ref_state, (3, 4))
        @test law_effect_free_soundness(w6_sroa_atomic_ops, (Int,), ref_state, (7,))

        # Optimization-vs-unoptimized equivalence laws
        @test law_opt_runtime_equivalence(w6_sroa_atomic_ops, (10,))
        @test law_opt_runtime_equivalence(w6_lift_float_edge, (true,))
        @test law_opt_runtime_equivalence(w6_lift_float_edge, (false,))
        @test law_opt_runtime_equivalence(w6_irr_loop, (5,))
        @test law_opt_runtime_equivalence(w6_irr_loop, (-3,))
        @test law_opt_runtime_equivalence(w6_try_catch_finally, (10,))
        @test law_opt_runtime_equivalence(w6_try_catch_finally, ("bad",))
        @test law_opt_runtime_equivalence(w6_opaque_closure, (7,))
    end

    @testset "3. SSAIR Pass Pipeline, DomTree & EscapeAnalysis Laws" begin
        for (fn, tt) in Any[
            (w6_sroa_atomic_ops, (Int,)),
            (w6_lift_float_edge, (Bool,)),
            (w6_irr_loop, (Int,)),
            (w6_try_catch_finally, (Any,)),
            (w6_opaque_closure, (Int,)),
        ]
            @test law_verify_ir_pass_pipeline(fn, tt)
        end

        # DomTree exact dominance on diamond, irreducible loop, infinite loop, multi-exit CFGs
        @test law_domtree_exact_dominance([
            C.BasicBlock(C.StmtRange(1, 1), Int[], Int[2, 3]),
            C.BasicBlock(C.StmtRange(2, 2), Int[1], Int[4]),
            C.BasicBlock(C.StmtRange(3, 3), Int[1], Int[4]),
            C.BasicBlock(C.StmtRange(4, 4), Int[2, 3], Int[]),
        ])
        @test law_domtree_exact_dominance([
            C.BasicBlock(C.StmtRange(1, 1), Int[], Int[2, 3]),
            C.BasicBlock(C.StmtRange(2, 2), Int[1, 3], Int[3, 4]),
            C.BasicBlock(C.StmtRange(3, 3), Int[1, 2], Int[2, 4]),
            C.BasicBlock(C.StmtRange(4, 4), Int[2, 3], Int[]),
        ])
        @test law_domtree_exact_dominance([
            C.BasicBlock(C.StmtRange(1, 1), Int[], Int[2, 3]),
            C.BasicBlock(C.StmtRange(2, 2), Int[1, 2], Int[2]),
            C.BasicBlock(C.StmtRange(3, 3), Int[1], Int[]),
        ])

        # EscapeInfo lattice algebra
        ea_elems = EA.EscapeInfo[
            EA.NotAnalyzed(), EA.NoEscape(), EA.ArgEscape(),
            EA.ReturnEscape(1), EA.ReturnEscape(2),
            EA.ThrownEscape(1), EA.AllEscape(),
        ]
        for a in ea_elems, b in ea_elems
            @test law_escape_lattice_algebra(a, b)
        end
    end

    @testset "4. Static Stage 1 Multi-Function Framing Contracts on Compiler Data Structures" begin
        # 4.1 IntDisjointSet push_both! & root_union_step!
        r_push_p = verify(ids_push_parent!, (Vector{Int}, Int))
        @test all(o -> o.status === :proved, r_push_p.obligations)
        r_push_r = verify(ids_push_rank!, (Vector{Int},))
        @test all(o -> o.status === :proved, r_push_r.obligations)
        r_push_both = verify(ids_push_both!, (Vector{Int}, Vector{Int}))
        @test all(o -> o.status === :proved, r_push_both.obligations)
        r_ru = verify(ids_root_union_step!, (Vector{Int}, Vector{Int}, Int, Int))
        @test all(o -> o.status === :proved, r_ru.obligations)

        # Dual-CodeInstance handoff + unchecked @boundscheck folding on ids_root_union_step!
        tt_ru = (Vector{Int}, Vector{Int}, Int, Int)
        nat_ru = count_boundschecks(code_ircode_verified(ids_root_union_step!, tt_ru; interp=C.NativeInterpreter())[1])
        unc_ru = count_boundschecks(code_ircode_unchecked(ids_root_union_step!, tt_ru)[1])
        if !CHECK_BOUNDS_YES
            @test nat_ru.bc_true >= 3
            @test unc_ru.bc_true == 0 && unc_ru.bc_false == nat_ru.bc_true
        end
        interp_ru = ContractVerifyingInterpreter()
        ir_ru_caller, _ = code_ircode_verified(proved_ids_root_union_caller!, tt_ru; interp=interp_ru)
        @test any(t -> t[1] === :ids_root_union_step! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_ru_caller))
        @test interp_ru.stats.dual_entry_handoffs >= 1
        comp_ru = compile_verified(proved_ids_root_union_caller!, tt_ru; interp=ContractVerifyingInterpreter())
        ps, rs = [1, 2, 3], [0, 0, 0]
        @test invoke(proved_ids_root_union_caller!, comp_ru.ci, ps, rs, 1, 2) === 1
        @test ps == [1, 1, 3] && rs == [1, 0, 0]
        @test_throws BoundsError invoke(proved_ids_root_union_caller!, comp_ru.ci, ps, rs, 1, 9)

        # 4.2 TwoPhaseDefUseMap stage_and_drain! + negative soundness tests
        r_tpdu = verify(tpdu_stage_and_drain!, (Vector{Int}, Vector{Int}, Int, Int))
        @test all(o -> o.status === :proved, r_tpdu.obligations)
        # Missing `disjoint(complete, incomplete)` must fail closed!
        r_nodisj = verify(tpdu_missing_disjoint!, (Vector{Int}, Vector{Int}, Int, Int))
        @test any(o -> o.kind === :callee_requires && o.status !== :proved, r_nodisj.obligations)
        # Bogus `@modifies complete` when mutating `incomplete` must fail closed!
        r_bogus = verify(tpdu_bogus_modifies!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :modifies && o.status === :failed, r_bogus.obligations)

        # 4.3 BitSetBoundedMinPrioritySet enqueue/dequeue length conservation
        r_bbmps = verify(bbmps_enqueue_dequeue_pair!, (Vector{Int}, Vector{Int}, Int, Int))
        @test all(o -> o.status === :proved, r_bbmps.obligations)

        # 4.4 IncrementalCompact record_use! + dual-CodeInstance handoff
        tt_cru = (Vector{Int}, Vector{Int}, Int)
        r_cru = verify(compact_record_use!, tt_cru)
        @test all(o -> o.status === :proved, r_cru.obligations)
        unc_cru = count_boundschecks(code_ircode_unchecked(compact_record_use!, tt_cru)[1])
        if !CHECK_BOUNDS_YES
            @test unc_cru.bc_true == 0 && unc_cru.bc_false >= 2
        end
        interp_cru = ContractVerifyingInterpreter()
        ir_cru_caller, _ = code_ircode_verified(proved_compact_record_use_caller!, tt_cru; interp=interp_cru)
        @test any(t -> t[1] === :compact_record_use! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_cru_caller))
        comp_cru = compile_verified(proved_compact_record_use_caller!, tt_cru; interp=ContractVerifyingInterpreter())
        u_vec, lf_vec = [0, 0, 0], Int[]
        @test invoke(proved_compact_record_use_caller!, comp_cru.ci, u_vec, lf_vec, 2) === nothing
        @test u_vec == [0, 1, 0] && lf_vec == [2]

        # 4.5 CFG / BasicBlock edge insert + rollback roundtrip (`nothing`-return `@ensures`)
        r_cfg = verify(cfg_insert_and_rollback_edge!, (Vector{Int}, Vector{Int}, Int, Int))
        @test all(o -> o.status === :proved, r_cfg.obligations)
    end

    @testset "5. Wave 6A Newly Discovered & Live-Verified Bug Witnesses" begin
        # Bug 1: `typeegal_apply_type_tfunc` ignores `Core.TypeEgal{Union{}} === Core.TypeofBottom::DataType`
        @test Core.TypeEgal{Union{}} === Core.TypeofBottom
        @test typeof(Core.TypeEgal{Union{}}) === DataType
        @test !(Core.TypeEgal{Union{}} isa Core.TypeEgal)
        @test_throws FieldError getfield(Core.TypeEgal{Union{}}, :T)
        # Compiled functions experience full type confusion & read DataType.name as Core.AnyType!
        @test_broken w6_bug1_typeof(Union{}) === DataType
        @test_broken w6_bug1_isa(Union{}) === false
        @test_broken w6_bug1_egal(Union{}) === true
        @test w6_bug1_getfield_T(Union{}) === Core.TypeofBottom.name # OOB/wrong-type field read!

        # Bug 2: `intrinsic_exct` & `intrinsic_effects` mark sdiv_int/udiv_int/srem_int/urem_int EFFECTS_TOTAL (+n,+u)
        @test Base.infer_effects(Core.Intrinsics.sdiv_int, (Bool, Bool)).nothrow === true
        @test Base.infer_exception_type(Core.Intrinsics.sdiv_int, (Bool, Bool)) === Union{}
        @test_throws DivideError Base.invokelatest(Core.Intrinsics.sdiv_int, true, true)
        @test_throws DivideError Base.invokelatest(Core.Intrinsics.udiv_int, true, false)
        @test_broken w6_bug2_sdiv_try(true, true) isa DivideError  # ADCE deleted call -> returns :ok!
        @test_broken w6_bug2_udiv_try(true, false) isa DivideError # ADCE deleted call -> returns :ok!

        # Bug 3: `EscapeAnalysis.escape_call!` fails to escape allocations stored via unsafe_store! / atomic_pointerset
        ir_us, _ = only(Base.code_ircode(w6_bug3_unsafe_store, (Ptr{Any},)))
        est_us = EA.analyze_escapes(ir_us, 2, C.optimizer_lattice(C.NativeInterpreter()), _ -> false)
        alloc_pc = findfirst(i -> Meta.isexpr(ir_us.stmts.stmt[i], :new) && C.widenconst(ir_us.stmts.type[i]) === W6MutBox, 1:length(ir_us.stmts))
        @test alloc_pc !== nothing
        @test_broken !EA.has_no_escape(est_us[Core.SSAValue(alloc_pc)]) # falsely reports NoEscape()!

        ir_ap, _ = only(Base.code_ircode(w6_bug3_atomic_ptrset, (Ptr{Any},)))
        est_ap = EA.analyze_escapes(ir_ap, 2, C.optimizer_lattice(C.NativeInterpreter()), _ -> false)
        alloc_pc2 = findfirst(i -> Meta.isexpr(ir_ap.stmts.stmt[i], :new) && C.widenconst(ir_ap.stmts.type[i]) === W6MutBox, 1:length(ir_ap.stmts))
        @test alloc_pc2 !== nothing
        @test_broken EA.has_all_escape(est_ap[Core.SSAValue(alloc_pc2)]) # only ThrownEscape, missing AllEscape!

        # Bug 4: `merge_causes` / `tmerge_limited` takes union of equal-length causes -> violates join upper bound
        interp = C.NativeInterpreter()
        w = C.get_inference_world(interp)
        mi1 = Base.method_instances(+, (Int, Int), w)[1]
        mi2 = Base.method_instances(-, (Int, Int), w)[1]
        sv1 = C.InferenceState(C.InferenceResult(mi1), C.retrieve_code_info(mi1, w), :no, interp)
        sv2 = C.InferenceState(C.InferenceResult(mi2), C.retrieve_code_info(mi2, w), :no, interp)
        L_inf = C.typeinf_lattice(interp)
        la1 = C.LimitedAccuracy(Int, C.IdSet{C.InferenceState}([sv1]))
        la2 = C.LimitedAccuracy(Int, C.IdSet{C.InferenceState}([sv2]))
        @test_broken law_tmerge_upper_bounds(L_inf, la1, la2)
        m_la = C.tmerge(L_inf, la1, la2)
        @test C.:(⊑)(L_inf, m_la, la1) && C.:(⊑)(L_inf, m_la, la2) # moved DOWNWARD in the lattice!

        # Bug 5: `tmeet(::ConditionalsLattice, ::Conditional, t)` omits `has_free_typevars(t)` guard,
        # violating monotonicity of `tmeet` against `Const(true) ⊑ Conditional(2, 0, Any, Union{})`!
        L = C.fallback_lattice
        U_free = Union{TypeVar(:T), Int}
        c_elem = C.Conditional(2, 0, Any, Union{})
        @test C.:(⊑)(L, C.Const(true), c_elem)
        @test C.tmeet(L, C.Const(true), U_free) == C.Const(true)
        @test C.tmeet(L, C.PartialTask(Int), U_free) == C.PartialTask(Int)
        @test_broken C.:(⊑)(L, C.tmeet(L, C.Const(true), U_free), C.tmeet(L, c_elem, U_free)) # Const(true) ⋢ Union{}!

        # Bug 6: `isdefined_tfunc` returns Const(false) instead of Union{} on zero-field struct + non-Symbol/non-Int key
        @test_throws TypeError w6_bug6_isdef_tuple("bad")
        @test_throws TypeError w6_bug6_isdef_empty(W6Empty(), 1.5)
        @test_broken Base.infer_return_type(w6_bug6_isdef_tuple, (String,)) === Union{}
        @test_broken Base.infer_return_type(w6_bug6_isdef_empty, (W6Empty, Float64)) === Union{}

        # Bug 7: `⊑` transitivity & `is_lattice_equal` antisymmetry violations across PartialStruct/Type{Union{}}/Conditional
        ps_sing = C.PartialStruct(L, Tuple{Nothing}, Union{Nothing,Bool}[false], Any[C.Const(nothing)])
        c_sing = C.Const((nothing,))
        @test_broken law_lattice_transitivity(L, ps_sing, Tuple{Nothing}, c_sing)
        @test_broken law_lattice_transitivity(L, Type{Union{}}, Core.TypeofBottom, C.Const(Union{}))
        c_bot = C.Conditional(2, 0, Union{}, Union{})
        c_true = C.Conditional(2, 0, Int, Union{})
        @test_broken law_lattice_transitivity(L, c_bot, c_true, C.Const(true))
    end

end

println("Wave 6A Compiler multi-function relational & algebraic laws suite passed cleanly!")
