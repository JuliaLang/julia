# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    Base.Experimental.Contracts

Experimental out-of-line modular Design-by-Contract and static `IRCode`
verification surface for Julia.

Core surface:
- `@contract` — attach a statically verifiable contract to an existing method
- `@axiom` — attach an own-only trusted ground-truth contract to an existing concrete method
- `@requires` / `@ensures` / `@old` — contract clause syntax
- `@code_verified` / `@test_verified` / `verify` / `audit_inbounds` — static verification & auditing
  (delegated to `Compiler.ContractsVerifier`)

!!! warning
    Experimental API. Subject to change or removal without deprecation.
"""
module Contracts

using Base: Meta, code_ircode_by_type, Compiler

export @contract, @axiom, @law, @requires, @ensures, @modifies, @old,
       @code_verified, @test_verified, disjoint,
       ContractDefinitionError, ClauseMeta, ContractMetadata,
       contract_of, inherited_contracts,
       check_contract_cycles, audit_inbounds, verify, check_rcjulia

"""
    disjoint(a, b) -> Bool

Return `true` when mutable containers `a` and `b` are distinct objects whose
backing storage cannot alias across resizes. Unlike `Base.mightalias` (which
returns `false` for `mightalias(z, z)` when `z` is empty), `disjoint(z, z)` is
always `false`, making it sound for `@modifies` framing across resizes.
"""
@inline function disjoint(a::Array, b::Array)
    a === b && return false
    ma = a.ref.mem
    mb = b.ref.mem
    if ma === mb
        return length(ma) == 0
    end
    return !Base.mightalias(ma, mb)
end
@inline disjoint(a::GenericMemory, b::GenericMemory) = a !== b && !Base.mightalias(a, b)

# ============================================================================
# 1. Error Type & `@old` Immutability Helpers
# ============================================================================

struct ContractDefinitionError <: Exception
    msg::String
    file::Symbol
    line::Int
end

function Base.showerror(io::IO, e::ContractDefinitionError)
    print(io, "ContractDefinitionError (", e.file, ":", e.line, "): ", e.msg)
end

@noinline function _throw_mutable_old_error(file::Symbol, line::Int)
    throw(ContractDefinitionError(
        "`@old` captured a mutable or pointer-bearing value that may alias post-call mutations; " *
        "capture an immutable projection (e.g. `@old(length(v))`), `@old(copy(v))` for immutable-element arrays, or `@old(deepcopy(v))`",
        file, line))
end

# Deep immutability check for `@old`:
# - Accepts `isbits` (excluding `Ptr`), `String`, `Symbol`, `BigInt`, `Type`.
# - Accepts immutable structs (`isstructtype(T) && !ismutabletype(T)`) whose defined
#   fields are recursively deeply immutable (with cycle guard for recursive types).
# - Rejects `Ptr`, mutable objects, `MemoryRef`, `SubArray`/`view`, and tuples/structs
#   referencing mutable memory.
@inline function _is_deeply_immutable(val)
    val isa Ptr && return false
    (isbits(val) || val isa String || val isa Symbol || val isa BigInt || val isa Type) && return true
    T = typeof(val)
    if isstructtype(T) && !ismutabletype(T)
        return _fields_deeply_immutable(val, Any[])
    end
    return false
end

function _fields_deeply_immutable(val, seen::Vector{Any})
    for prev in seen
        prev === val && return true
    end
    push!(seen, val)
    nf = nfields(val)
    for i in 1:nf
        isdefined(val, i) || continue
        fv = getfield(val, i)
        fv isa Ptr && return false
        (isbits(fv) || fv isa String || fv isa Symbol || fv isa BigInt || fv isa Type) && continue
        FT = typeof(fv)
        if isstructtype(FT) && !ismutabletype(FT)
            _fields_deeply_immutable(fv, seen) || return false
        else
            return false
        end
    end
    return true
end

function _is_deeply_immutable_eltype(@nospecialize(T))
    T isa DataType || return false
    T <: Ptr && return false
    (isbitstype(T) || T === String || T === Symbol || T === BigInt) && return true
    if isstructtype(T) && !ismutabletype(T) && !isabstracttype(T)
        for ft in fieldtypes(T)
            _is_deeply_immutable_eltype(ft) || return false
        end
        return true
    end
    return false
end

@inline function _check_immutable_old(val, file::Symbol, line::Int)
    _is_deeply_immutable(val) || _throw_mutable_old_error(file, line)
    return val
end

@inline function _check_copy_old(arr, file::Symbol, line::Int)
    if (arr isa Array || arr isa GenericMemory) && _is_deeply_immutable_eltype(eltype(arr))
        return copy(arr)
    end
    _throw_mutable_old_error(file, line)
end

# ============================================================================
# 2. Method-Bound Contract Metadata (Precompile-Safe Out-of-Line Dispatch)
# ============================================================================

struct OldState{T}
    values::T
end

struct ClauseMeta
    kind::Symbol               # :requires | :ensures
    expr_str::String           # cleaned source text of the clause
    file::Symbol
    line::Int
    pred_sym::Symbol           # generated standalone predicate function name in `mod`
    snap_sym::Symbol           # generated per-clause snapshot function name (or :nothing)
    has_return_binder::Bool    # true when `@ensures res -> ...` or `((a, b),) -> ...`
    tuple_arity::Int           # >0 when `@ensures ((a, b),) -> ...` exact tuple destructuring
end

"""
    ContractMetadata

Immutable contract descriptor attached out-of-line to a `Method` via exact-signature
dispatch:
- `is_axiom == false` (`@contract`): untrusted; must be proved against the method body
  by `verify`, and survives method redefinition so the new body is re-proved.
- `is_axiom == true` (`@axiom`): trusted ground truth bound to the specific `Method`
  object; invalidated automatically if the method is redefined.
"""
struct ContractMetadata
    func_name::Symbol
    mod::Module
    requires::Tuple{Vararg{ClauseMeta}}
    ensures::Tuple{Vararg{ClauseMeta}}
    modifies::Union{Nothing, Tuple{Vararg{Int}}}  # 1-based predicate arg indices (2 = first helper param), or nothing = unconstrained
    inherit::Bool
    inherit_reason::String
    is_axiom::Bool
    is_law::Bool
    file::Symbol
    line::Int
    has_self_param::Bool       # true if predicates take callable `self` as leading arg
end

# Precompile-safe own-only out-of-line dispatch tables:
# - `_axiom_for(::Type{sig})    -> (Method, ContractMetadata)` (dies on method redefinition)
# - `_contract_for(::Type{sig}) -> (Type, ContractMetadata)`   (survives redefinition so new body is re-proved)
_axiom_for(@nospecialize(::Type)) = nothing
_contract_for(@nospecialize(::Type)) = nothing

"""
    contract_of(m::Method; world::Union{UInt, Nothing}=nothing) -> Union{ContractMetadata, Nothing}

Return the **own** `ContractMetadata` attached to `m` (via `@contract`, `@axiom`,
or `@law`), or `nothing`. Pass `world` when querying from compiler inference at a
specific world age.
"""
function contract_of(m::Method; world::Union{UInt, Nothing}=nothing)
    ax = world === nothing ? _axiom_for(m.sig) : Base.invoke_in_world(world, _axiom_for, m.sig)
    if ax isa Tuple{Method, ContractMetadata}
        ax_m, ax_meta = ax
        if ax_m === m
            return ax_meta
        end
    end
    ct = world === nothing ? _contract_for(m.sig) : Base.invoke_in_world(world, _contract_for, m.sig)
    if ct isa Tuple{Type, ContractMetadata}
        decl_sig, ct_meta = ct
        if m.sig == decl_sig || (m.sig <: decl_sig && decl_sig <: m.sig)
            return ct_meta
        end
    end
    return nothing
end

function predicate_function(meta::ContractMetadata, clause::ClauseMeta)
    clause.pred_sym === :nothing && return nothing
    return isdefined(meta.mod, clause.pred_sym) ? getfield(meta.mod, clause.pred_sym) : nothing
end

function snapshot_function(meta::ContractMetadata, clause::ClauseMeta)
    clause.snap_sym === :nothing && return nothing
    return isdefined(meta.mod, clause.snap_sym) ? getfield(meta.mod, clause.snap_sym) : nothing
end

"""
    inherited_contracts(m::Method) -> Vector{Pair{Method, ContractMetadata}}

Find non-axiom contracts attached to strictly less-specific methods of the same
generic function as `m`. Inherited contracts act strictly as **obligations**,
never as caller assumptions.
"""
function inherited_contracts(m::Method)
    out = Pair{Method, ContractMetadata}[]
    tvs = TypeVar[]
    sig_u = m.sig
    while sig_u isa UnionAll
        push!(tvs, sig_u.var)
        sig_u = sig_u.body
    end
    ft = sig_u.parameters[1]
    query_tt = Tuple{ft, Vararg{Any}}
    for tv in reverse(tvs)
        query_tt = UnionAll(tv, query_tt)
    end
    mt = Base._methods_by_ftype(query_tt, -1, Base.get_world_counter())
    mt === nothing && return out
    for mm in mt
        other = mm.method
        other === m && continue
        if m.sig <: other.sig && !(other.sig <: m.sig)
            c = contract_of(other)
            if c !== nothing && !c.is_axiom
                push!(out, other => c)
            end
        end
    end
    return out
end

# ============================================================================
# 3. Macro AST Parsing Helpers
# ============================================================================

function _deterministic_id(mod::Module, sig_ex, file::Symbol)
    return string(hash((nameof(mod), _strip_lnns(sig_ex), file)), base=16)
end

function _strip_where(sig)
    where_params = Any[]
    cur = sig
    while Meta.isexpr(cur, :where)
        append!(where_params, cur.args[2:end])
        cur = cur.args[1]
    end
    return cur, where_params
end

_wrap_where(sig, where_params) = isempty(where_params) ? sig : Expr(:where, sig, where_params...)

function _extract_func_name(call_sig)
    f = call_sig.args[1]
    if f isa Symbol
        return f
    elseif Meta.isexpr(f, :(.)) && length(f.args) == 2 && f.args[2] isa QuoteNode
        return f.args[2].value::Symbol
    elseif Meta.isexpr(f, :curly)
        return _extract_func_name(Expr(:call, f.args[1]))
    elseif Meta.isexpr(f, :(::))
        return length(f.args) == 2 && f.args[1] isa Symbol ? f.args[1] : :callable
    end
    return :anonymous
end

function _collect_bound_names!(s::Set{Symbol}, pat)
    if pat isa Symbol
        pat !== :_ && push!(s, pat)
    elseif Meta.isexpr(pat, :tuple) || Meta.isexpr(pat, :parameters)
        for a in pat.args
            _collect_bound_names!(s, a)
        end
    elseif Meta.isexpr(pat, :(::)) && length(pat.args) == 2
        _collect_bound_names!(s, pat.args[1])
    elseif Meta.isexpr(pat, :(...))
        _collect_bound_names!(s, pat.args[1])
    end
    return s
end

function _has_free_symbol(ex, target::Symbol, bound::Set{Symbol}=Set{Symbol}())
    ex isa Symbol && return ex === target && !(ex in bound)
    ex isa Expr || return false
    (ex.head === :quote || ex.head === :inert || ex.head === :line) && return false
    if ex.head === :(.) && length(ex.args) == 2
        return ex.args[2] isa QuoteNode ? _has_free_symbol(ex.args[1], target, bound) :
               (_has_free_symbol(ex.args[1], target, bound) || _has_free_symbol(ex.args[2], target, bound))
    elseif ex.head === :kw && length(ex.args) == 2
        return _has_free_symbol(ex.args[2], target, bound)
    elseif ex.head === :(->)
        nb = copy(bound)
        _collect_bound_names!(nb, ex.args[1])
        return _has_free_symbol(ex.args[2], target, nb)
    elseif ex.head === :let
        nb = copy(bound)
        binds = ex.args[1]
        if Meta.isexpr(binds, :block)
            for b in binds.args
                if Meta.isexpr(b, :(=))
                    _has_free_symbol(b.args[2], target, nb) && return true
                    _collect_bound_names!(nb, b.args[1])
                end
            end
        elseif Meta.isexpr(binds, :(=))
            _has_free_symbol(binds.args[2], target, nb) && return true
            _collect_bound_names!(nb, binds.args[1])
        end
        return _has_free_symbol(ex.args[2], target, nb)
    elseif ex.head === :generator || ex.head === :for
        nb = copy(bound)
        for a in ex.args[2:end]
            if Meta.isexpr(a, :(=))
                _has_free_symbol(a.args[2], target, nb) && return true
                _collect_bound_names!(nb, a.args[1])
            else
                _has_free_symbol(a, target, nb) && return true
            end
        end
        return _has_free_symbol(ex.args[1], target, nb)
    end
    for a in ex.args
        _has_free_symbol(a, target, bound) && return true
    end
    return false
end

function _strip_lnns(ex)
    ex isa Expr || return ex
    if ex.head === :block
        stmts = Any[_strip_lnns(a) for a in ex.args if !(a isa LineNumberNode)]
        return length(stmts) == 1 ? stmts[1] : Expr(:block, stmts...)
    elseif ex.head === :(->) && length(ex.args) == 2
        return Expr(:(->), _strip_lnns(ex.args[1]), _strip_lnns(ex.args[2]))
    elseif ex.head === :macrocall && length(ex.args) >= 2
        return Expr(:macrocall, _strip_lnns(ex.args[1]), nothing,
                    Any[_strip_lnns(a) for a in ex.args[3:end] if !(a isa LineNumberNode)]...)
    end
    return Expr(ex.head, Any[_strip_lnns(a) for a in ex.args if !(a isa LineNumberNode)]...)
end

function _clean_expr_str(ex)
    cleaned = _strip_lnns(ex)
    if Meta.isexpr(cleaned, :(->)) && length(cleaned.args) == 2
        return string(cleaned.args[1]) * " -> " * string(cleaned.args[2])
    end
    return string(cleaned)
end

function _normalize_param(arg, idx::Int)
    synth() = Symbol("#contract_arg_", idx)
    if arg isa Symbol
        nm = arg === :_ ? synth() : arg
        return (param=nm, type_expr=:Any, user_names=(arg === :_ ? Symbol[] : Symbol[arg]))
    elseif Meta.isexpr(arg, :(...))
        inner = _normalize_param(arg.args[1], idx)
        return (param=Expr(:(...), inner.param), type_expr=:(Vararg{$(inner.type_expr)}), user_names=inner.user_names)
    elseif Meta.isexpr(arg, :(::)) && length(arg.args) == 1
        nm = synth()
        t = arg.args[1]
        return (param=Expr(:(::), nm, t), type_expr=t, user_names=Symbol[])
    elseif Meta.isexpr(arg, :(::)) && length(arg.args) == 2
        lhs, t = arg.args[1], arg.args[2]
        if lhs isa Symbol
            nm = lhs === :_ ? synth() : lhs
            return (param=Expr(:(::), nm, t), type_expr=t, user_names=(lhs === :_ ? Symbol[] : Symbol[lhs]))
        end
    end
    nm = synth()
    return (param=nm, type_expr=:Any, user_names=Symbol[])
end

function _classify_old_capture(inner)
    if Meta.isexpr(inner, :call) && length(inner.args) == 2
        fn = inner.args[1]
        sym = fn isa Symbol ? fn :
              (Meta.isexpr(fn, :(.)) && length(fn.args) == 2 && fn.args[2] isa QuoteNode ? fn.args[2].value : nothing)
        sym === :deepcopy && return (:deepcopy, inner)
        sym === :copy && return (:copy, inner.args[2])
    end
    return (:imm, inner)
end

function _emit_old_capture_expr(cap_kind::Symbol, cap_arg, ofile::Symbol, oline::Int)
    if cap_kind === :deepcopy
        return cap_arg
    elseif cap_kind === :copy
        return :($(_check_copy_old)($cap_arg, $(QuoteNode(ofile)), $oline))
    else
        return :($(_check_immutable_old)($cap_arg, $(QuoteNode(ofile)), $oline))
    end
end

function _hoist_old_exprs(ex, local_bound::Set{Symbol},
                          old_exprs::Vector{Tuple{Symbol, Symbol, Any, Symbol, Int}},
                          file::Symbol, line::Int)
    ex isa Expr || return ex
    (ex.head === :quote || ex.head === :inert || ex.head === :line) && return ex
    if ex.head === :macrocall && (ex.args[1] === Symbol("@old") ||
            (Meta.isexpr(ex.args[1], :(.)) && ex.args[1].args[2] === QuoteNode(Symbol("@old"))))
        macro_lnn = ex.args[2]
        mfile = macro_lnn isa LineNumberNode && macro_lnn.file !== nothing ? macro_lnn.file : file
        mline = macro_lnn isa LineNumberNode ? macro_lnn.line : line
        length(ex.args) == 3 || throw(ContractDefinitionError("`@old` expects exactly one expression argument", mfile, mline))
        inner = ex.args[3]
        for b in local_bound
            if _has_free_symbol(inner, b)
                throw(ContractDefinitionError(
                    "`@old` cannot reference bound variable `$b` which does not exist before the call",
                    mfile, mline))
            end
        end
        cap_kind, cap_arg = _classify_old_capture(inner)
        sym = Symbol("#contract_old_", length(old_exprs) + 1)
        push!(old_exprs, (sym, cap_kind, cap_arg, mfile, mline))
        return sym
    end
    if ex.head === :(->)
        nb = copy(local_bound)
        _collect_bound_names!(nb, ex.args[1])
        return Expr(:(->), ex.args[1], _hoist_old_exprs(ex.args[2], nb, old_exprs, file, line))
    elseif ex.head === :let
        nb = copy(local_bound)
        binds = ex.args[1]
        if Meta.isexpr(binds, :block)
            new_binds = Any[]
            for b in binds.args
                if Meta.isexpr(b, :(=))
                    push!(new_binds, Expr(:(=), b.args[1], _hoist_old_exprs(b.args[2], nb, old_exprs, file, line)))
                    _collect_bound_names!(nb, b.args[1])
                else
                    push!(new_binds, b)
                end
            end
            return Expr(:let, Expr(:block, new_binds...), _hoist_old_exprs(ex.args[2], nb, old_exprs, file, line))
        elseif Meta.isexpr(binds, :(=))
            rhs = _hoist_old_exprs(binds.args[2], nb, old_exprs, file, line)
            _collect_bound_names!(nb, binds.args[1])
            return Expr(:let, Expr(:(=), binds.args[1], rhs), _hoist_old_exprs(ex.args[2], nb, old_exprs, file, line))
        end
    elseif ex.head === :generator
        nb = copy(local_bound)
        new_iters = Any[]
        for a in ex.args[2:end]
            if Meta.isexpr(a, :(=))
                push!(new_iters, Expr(:(=), a.args[1], _hoist_old_exprs(a.args[2], nb, old_exprs, file, line)))
                _collect_bound_names!(nb, a.args[1])
            else
                push!(new_iters, _hoist_old_exprs(a, nb, old_exprs, file, line))
            end
        end
        return Expr(:generator, _hoist_old_exprs(ex.args[1], nb, old_exprs, file, line), new_iters...)
    end
    return Expr(ex.head, Any[_hoist_old_exprs(a, local_bound, old_exprs, file, line) for a in ex.args]...)
end

struct _ParsedClause
    kind::Symbol               # :requires | :ensures
    expr_str::String
    file::Symbol
    line::Int
    binder_kind::Symbol        # :none | :single | :tuple
    binder_syms::Vector{Symbol}
    body_expr::Any
end

function _is_contract_clause_call(ex)
    Meta.isexpr(ex, :macrocall) || return nothing
    mname = ex.args[1]
    sym = mname isa Symbol ? mname :
          (Meta.isexpr(mname, :(.)) && length(mname.args) == 2 && mname.args[2] isa QuoteNode ? mname.args[2].value : nothing)
    sym === Symbol("@requires") && return :requires
    sym === Symbol("@ensures") && return :ensures
    sym === Symbol("@modifies") && return :modifies
    return nothing
end

function _parse_modifies_clause(ex::Expr, default_file::Symbol, default_line::Int,
                                param_to_idx::Dict{Symbol, Int})
    lnn = ex.args[2]
    file = lnn isa LineNumberNode && lnn.file !== nothing ? lnn.file : default_file
    line = lnn isa LineNumberNode ? lnn.line : default_line
    raw_items = Any[]
    for a in ex.args[3:end]
        if Meta.isexpr(a, :tuple)
            append!(raw_items, a.args)
        else
            push!(raw_items, a)
        end
    end
    idxs = Int[]
    for item in raw_items
        item isa Symbol || throw(ContractDefinitionError(
            "`@modifies` expects parameter names (e.g. `@modifies v` or `@modifies v, w`), got `$item`",
            file, line))
        haskey(param_to_idx, item) || throw(ContractDefinitionError(
            "`@modifies` target `$item` is not a named parameter of this signature",
            file, line))
        push!(idxs, param_to_idx[item])
    end
    return idxs
end

function _parse_clause_macrocall(ex::Expr, default_file::Symbol, default_line::Int, param_names::Set{Symbol})
    kind = _is_contract_clause_call(ex)
    kind === nothing && return nothing
    lnn = ex.args[2]
    file = lnn isa LineNumberNode && lnn.file !== nothing ? lnn.file : default_file
    line = lnn isa LineNumberNode ? lnn.line : default_line
    cargs = ex.args[3:end]
    length(cargs) == 1 || throw(ContractDefinitionError("`@$kind` expects exactly one predicate expression", file, line))
    pred_raw = cargs[1]
    expr_str = _clean_expr_str(pred_raw)

    kind === :requires && return _ParsedClause(:requires, expr_str, file, line, :none, Symbol[], pred_raw)

    # `@ensures` forms:
    # 1. `@ensures expr`              (unused return value)
    # 2. `@ensures res -> expr`       (single return value)
    # 3. `@ensures ((a, b),) -> expr` (standard Julia 1-tuple destructuring with exact arity check)
    if Meta.isexpr(pred_raw, :(->))
        lhs, rhs = pred_raw.args[1], pred_raw.args[2]
        if lhs isa Symbol
            return _ParsedClause(:ensures, expr_str, file, line, :single, Symbol[lhs], rhs)
        elseif Meta.isexpr(lhs, :tuple) && length(lhs.args) == 1 && Meta.isexpr(lhs.args[1], :tuple)
            tsyms = Symbol[]
            for e in lhs.args[1].args
                e isa Symbol || throw(ContractDefinitionError(
                    "`@ensures` tuple binder must contain plain identifiers, got `$e`", file, line))
                push!(tsyms, e)
            end
            isempty(tsyms) && throw(ContractDefinitionError("`@ensures` tuple binder cannot be empty", file, line))
            return _ParsedClause(:ensures, expr_str, file, line, :tuple, tsyms, rhs)
        elseif Meta.isexpr(lhs, :tuple)
            hint = "((" * join(string.(lhs.args), ", ") * "),) -> ..."
            throw(ContractDefinitionError(
                "`@ensures` receives a single return value; for tuple destructuring use standard Julia syntax `$hint`",
                file, line))
        else
            throw(ContractDefinitionError("unsupported `@ensures` binder `$lhs`; use `res -> expr` or `((a, b),) -> expr`", file, line))
        end
    else
        if !(:result in param_names) && _has_free_symbol(pred_raw, :result)
            throw(ContractDefinitionError(
                "`@ensures` references `result` without binding it; use `@ensures result -> $expr_str`",
                file, line))
        end
        return _ParsedClause(:ensures, expr_str, file, line, :none, Symbol[], pred_raw)
    end
end

# Exact-signature method lookup supporting functions, `where T`, `Vararg`, and callable structs.
function _find_exact_method(@nospecialize(decl_sig::Type), tag_name::String, file::Symbol, line::Int)
    mt = Base._methods_by_ftype(decl_sig, -1, Base.get_world_counter())
    if mt !== nothing
        for mm in mt
            m = mm.method
            if m.sig == decl_sig || (m.sig <: decl_sig && decl_sig <: m.sig)
                return m
            end
        end
    end
    throw(ContractDefinitionError(
        "`$tag_name` requires exact signature equality with an existing method (no method matching `$decl_sig`)",
        file, line))
end

# ============================================================================
# 4. Core Macros: `@contract`, `@axiom`, `@requires`, `@ensures`, `@old`
# ============================================================================

macro requires(args...)
    throw(ContractDefinitionError("`@requires` must be used inside `@contract` or `@axiom`",
                                  __source__.file === nothing ? :none : __source__.file, __source__.line))
end

macro ensures(args...)
    throw(ContractDefinitionError("`@ensures` must be used inside `@contract` or `@axiom`",
                                  __source__.file === nothing ? :none : __source__.file, __source__.line))
end

macro modifies(args...)
    throw(ContractDefinitionError("`@modifies` must be used inside `@contract`, `@axiom`, or `@law`",
                                  __source__.file === nothing ? :none : __source__.file, __source__.line))
end

macro old(args...)
    throw(ContractDefinitionError("`@old` must be used inside an `@ensures` clause",
                                  __source__.file === nothing ? :none : __source__.file, __source__.line))
end

"""
    @law name(args...) [where ...] = body begin
        @requires ...
        @ensures ...
    end

Define a named check-only algebraic/relational law as an ordinary Julia function
together with a check-only `@contract` (`is_law = true`). Codegen never assumes
`@law` contracts, so laws can safely relate arbitrary `Base` or cross-package
operations without type piracy or invalidation hazards.
"""
macro law(def_expr, block_expr)
    file = __source__.file === nothing ? :none : __source__.file
    line = __source__.line
    sig_expr = if Meta.isexpr(def_expr, :(=)) && length(def_expr.args) == 2
        lhs = def_expr.args[1]
        lhs_nw, _ = _strip_where(lhs)
        Meta.isexpr(lhs_nw, :call) || throw(ContractDefinitionError(
            "`@law` expects a function definition before the clause block, e.g. `@law f(x::Int) = g(x) begin @ensures ... end`",
            file, line))
        lhs
    elseif Meta.isexpr(def_expr, :function) && length(def_expr.args) == 2
        def_expr.args[1]
    else
        throw(ContractDefinitionError(
            "`@law` expects a function definition followed by a clause block",
            file, line))
    end
    contract_expr = _expand_contract_decl(__module__, __source__, (sig_expr, block_expr), false; is_law=true)
    return Expr(:block, esc(def_expr), contract_expr)
end

"""
    @contract [inherit=false "reason"] f(x::T, ...) begin
        @requires ...
        @ensures res -> ...
    end

Attach an out-of-line, statically verifiable contract (`is_axiom = false`) to an
existing method matching `f(x::T, ...)` exactly. Untrusted: callers may assume
its `@ensures` only after `verify` proves it against the method's body. Survives
method redefinition so the new implementation is automatically re-verified.
"""
macro contract(args...)
    return _expand_contract_decl(__module__, __source__, args, false)
end

"""
    @axiom f(x::T, ...) begin
        @requires ...
        @ensures res -> ...
    end

Attach an out-of-line, own-only trusted ground-truth contract (`is_axiom = true`)
to an existing concrete method matching `f(x::T, ...)` exactly. Bound to the
specific `Method` object so redefining the method invalidates the axiom.
"""
macro axiom(sig_expr, block_expr)
    return _expand_contract_decl(__module__, __source__, (sig_expr, block_expr), true)
end

function _expand_contract_decl(mod::Module, src::LineNumberNode, raw_args::Tuple, is_axiom::Bool;
                               is_law::Bool=false)
    file = src.file === nothing ? :none : src.file
    line = src.line
    tag_name = is_axiom ? "@axiom" : (is_law ? "@law" : "@contract")

    inherit = true
    inherit_reason = ""
    idx = 1
    n = length(raw_args)
    while idx <= n - 2
        arg = raw_args[idx]
        if !is_axiom && Meta.isexpr(arg, :(=)) && arg.args[1] === :inherit
            arg.args[2] isa Bool || throw(ContractDefinitionError("`inherit` option must be a Bool literal", file, line))
            inherit = arg.args[2]::Bool
            if !inherit
                if idx + 1 <= n - 2 && raw_args[idx + 1] isa String
                    inherit_reason = raw_args[idx + 1]::String
                    idx += 1
                else
                    throw(ContractDefinitionError("`@contract inherit=false` requires a mandatory reason string", file, line))
                end
            end
        else
            throw(ContractDefinitionError("unexpected option `$arg` to `$tag_name`", file, line))
        end
        idx += 1
    end

    if n - idx + 1 != 2
        throw(ContractDefinitionError(
            "`$tag_name` expects a method signature and a clause block, e.g. `$tag_name f(x::Int) begin @requires x > 0 end`",
            file, line))
    end
    sig_expr = raw_args[idx]
    block_expr = raw_args[idx + 1]

    sig_no_where, where_params = _strip_where(sig_expr)
    Meta.isexpr(sig_no_where, :call) ||
        throw(ContractDefinitionError("`$tag_name` signature must be a call form like `f(x::Int)` or `(s::MyType)(x::Int)`", file, line))

    call_head = sig_no_where.args[1]
    func_name = _extract_func_name(sig_no_where)
    raw_params = Any[]
    for a in sig_no_where.args[2:end]
        Meta.isexpr(a, :parameters) && throw(ContractDefinitionError("`$tag_name` does not support keyword signatures in v1", file, line))
        push!(raw_params, a)
    end

    param_names = Set{Symbol}()
    helper_params = Any[]
    has_self_param = false
    if Meta.isexpr(call_head, :(::))
        has_self_param = true
        if length(call_head.args) == 2 && call_head.args[1] isa Symbol && call_head.args[1] !== :_
            self_sym = call_head.args[1]
            self_type = call_head.args[2]
            push!(param_names, self_sym)
            push!(helper_params, call_head)
        else
            self_sym = Symbol("#contract_self")
            self_type = call_head.args[end]
            push!(helper_params, Expr(:(::), self_sym, self_type))
        end
        head_type_expr = self_type
    else
        head_type_expr = :(Core.Typeof($(call_head)))
    end

    arg_types = Any[]
    for (pidx, p) in enumerate(raw_params)
        np = _normalize_param(p, pidx)
        push!(helper_params, np.param)
        push!(arg_types, np.type_expr)
        for u in np.user_names; push!(param_names, u); end
    end
    for wp in where_params
        wnm = wp isa Symbol ? wp : (Meta.isexpr(wp, :(<:)) || Meta.isexpr(wp, :(>:)) ? wp.args[1] : nothing)
        wnm isa Symbol && push!(param_names, wnm)
    end

    # Map each named helper parameter to its 1-based predicate argument index (2 = first helper param),
    # tracking which parameters are `Vararg` (disallowed in `@modifies` to avoid partial framing).
    param_to_idx = Dict{Symbol, Int}()
    vararg_params = Set{Symbol}()
    for (hi, hp) in enumerate(helper_params)
        pnm = hp isa Symbol ? hp :
              (Meta.isexpr(hp, :(::)) && length(hp.args) == 2 && hp.args[1] isa Symbol ? hp.args[1] : nothing)
        if pnm isa Symbol
            param_to_idx[pnm] = hi + 1
            if Meta.isexpr(hp, :(::)) && length(hp.args) == 2
                pt = hp.args[2]
                if pt === :Vararg || (Meta.isexpr(pt, :curly) && pt.args[1] === :Vararg) ||
                   (Meta.isexpr(pt, :(.)) && length(pt.args) == 2 && pt.args[2] === QuoteNode(:Vararg))
                    push!(vararg_params, pnm)
                end
            end
        end
    end

    stmts = Meta.isexpr(block_expr, :block) ? block_expr.args : Any[block_expr]
    req_metas = ClauseMeta[]
    ens_metas = ClauseMeta[]
    modifies_idxs = nothing
    helper_defs = Any[]
    uid = _deterministic_id(mod, sig_expr, file)
    pfx = is_axiom ? "axiom" : (is_law ? "law" : "contract")

    for st in stmts
        st isa LineNumberNode && continue
        if _is_contract_clause_call(st) === :modifies
            for a in st.args[3:end]
                items = Meta.isexpr(a, :tuple) ? a.args : Any[a]
                for item in items
                    if item isa Symbol && (item in vararg_params)
                        throw(ContractDefinitionError(
                            "`@modifies` does not support `Vararg` parameter `$item`", file, line))
                    end
                end
            end
            m_idxs = _parse_modifies_clause(st, file, line, param_to_idx)
            if modifies_idxs === nothing
                modifies_idxs = Int[]
            end
            for mi in m_idxs
                mi in modifies_idxs || push!(modifies_idxs, mi)
            end
            continue
        end
        cl = _parse_clause_macrocall(st, file, line, param_names)
        cl === nothing && throw(ContractDefinitionError("unexpected statement in `$tag_name`: `$st`", file, line))

        if cl.kind === :requires
            psym = Symbol("#", pfx, "_req_", func_name, "_", uid, "_", length(req_metas) + 1)
            psig = _wrap_where(Expr(:call, psym, helper_params...), where_params)
            push!(helper_defs, esc(Expr(:function, psig, Expr(:block, LineNumberNode(cl.line, cl.file), Expr(:meta, :inline), cl.body_expr))))
            push!(req_metas, ClauseMeta(:requires, cl.expr_str, cl.file, cl.line, psym, :nothing, false, 0))
        else
            old_exprs = Tuple{Symbol, Symbol, Any, Symbol, Int}[]
            rewritten_body = _hoist_old_exprs(cl.body_expr, Set{Symbol}(cl.binder_syms), old_exprs, cl.file, cl.line)

            needs_snap = !isempty(old_exprs)
            ssym = :nothing
            old_arg_raw = nothing
            snap_unpack = Any[]
            if needs_snap
                ssym = Symbol("#", pfx, "_snap_", func_name, "_", uid, "_", length(ens_metas) + 1)
                ssig = _wrap_where(Expr(:call, ssym, helper_params...), where_params)
                snap_elems = Any[]
                snap_stmts = Any[LineNumberNode(cl.line, cl.file), Expr(:meta, :inline)]
                for (osym, cap_kind, cap_arg, ofile, oline) in old_exprs
                    push!(snap_stmts, :(local $osym = $(_emit_old_capture_expr(cap_kind, cap_arg, ofile, oline))))
                    push!(snap_elems, osym)
                end
                push!(snap_stmts, :(return $(OldState)(($(snap_elems...),))))
                push!(helper_defs, esc(Expr(:function, ssig, Expr(:block, snap_stmts...))))
                old_arg_raw = gensym(:old_state)
                for (k, (osym, _, _, _, _)) in enumerate(old_exprs)
                    push!(snap_unpack, :(local $osym = $(old_arg_raw).values[$k]))
                end
            end

            psym = Symbol("#", pfx, "_ens_", func_name, "_", uid, "_", length(ens_metas) + 1)
            ret_arg_raw = gensym(:ret_val)
            extra = needs_snap ? Any[ret_arg_raw, Expr(:(::), old_arg_raw, OldState)] : Any[ret_arg_raw]
            psig = _wrap_where(Expr(:call, psym, extra..., helper_params...), where_params)
            unpack = Any[LineNumberNode(cl.line, cl.file), Expr(:meta, :inline)]
            if cl.binder_kind === :single
                push!(unpack, :(local $(cl.binder_syms[1]) = $ret_arg_raw))
            elseif cl.binder_kind === :tuple
                arity = length(cl.binder_syms)
                push!(unpack, :(($ret_arg_raw isa Tuple && length($ret_arg_raw) == $arity) || return false))
                for (ti, tsym) in enumerate(cl.binder_syms)
                    push!(unpack, :(local $tsym = $ret_arg_raw[$ti]))
                end
            end
            push!(helper_defs, esc(Expr(:function, psig, Expr(:block, unpack..., snap_unpack..., rewritten_body))))
            push!(ens_metas, ClauseMeta(:ensures, cl.expr_str, cl.file, cl.line,
                                        psym, ssym, cl.binder_kind !== :none,
                                        cl.binder_kind === :tuple ? length(cl.binder_syms) : 0))
        end
    end

    modifies_tuple = modifies_idxs === nothing ? nothing : Tuple(sort!(modifies_idxs))
    meta = ContractMetadata(func_name, mod, Tuple(req_metas), Tuple(ens_metas),
                            modifies_tuple, inherit, inherit_reason, is_axiom, is_law,
                            file, line, has_self_param)

    decl_sig_expr = _wrap_where(Expr(:curly, :Tuple, head_type_expr, arg_types...), where_params)
    dsym, msym, prevsym = esc(gensym(:decl_sig)), esc(gensym(:target_m)), esc(gensym(:prev_meta))
    reg_expr = if is_axiom
        quote
            let $dsym = $(esc(decl_sig_expr))
                $msym = $(_find_exact_method)($dsym, "@axiom", $(QuoteNode(file)), $line)
                $prevsym = $(contract_of)($msym)
                if $prevsym !== nothing && !($prevsym.is_axiom && $prevsym.mod === $mod && $prevsym.file === $(QuoteNode(file)) && $prevsym.line == $line)
                    throw($(ContractDefinitionError)(
                        "method already has a `@contract` or `@axiom`; duplicate contracts are disallowed",
                        $(QuoteNode(file)), $line))
                end
                $(Contracts)._axiom_for(::Type{$msym.sig}) = ($msym, $meta)
                $msym
            end
        end
    else
        quote
            let $dsym = $(esc(decl_sig_expr))
                $msym = $(_find_exact_method)($dsym, "@contract", $(QuoteNode(file)), $line)
                $prevsym = $(contract_of)($msym)
                if $prevsym !== nothing && !(!$prevsym.is_axiom && $prevsym.mod === $mod && $prevsym.file === $(QuoteNode(file)) && $prevsym.line == $line)
                    throw($(ContractDefinitionError)(
                        "method already has a `@contract` or `@axiom`; duplicate contracts are disallowed",
                        $(QuoteNode(file)), $line))
                end
                $(Contracts)._contract_for(::Type{$dsym}) = ($dsym, $meta)
                $msym
            end
        end
    end
    return Expr(:block, helper_defs..., reg_expr)
end

# ============================================================================
# 5. SSA-Aware Static Cycle Detection
# ============================================================================

@inline function _active_compiler()
    rc = Base.REFLECTION_COMPILER[]
    return rc === nothing ? Compiler : rc
end

function check_contract_cycles(m::Method)
    meta = contract_of(m)
    meta === nothing && return true
    visited = Set{Method}()
    for cl in (meta.requires..., meta.ensures...)
        pf = predicate_function(meta, cl)
        pf === nothing && continue
        for pm in methods(pf)
            _check_cycles_walk(m, meta, cl, pm, visited, 0)
        end
    end
    return true
end

function _check_cycles_walk(root::Method, root_meta::ContractMetadata, cl::ClauseMeta,
                            cur_m::Method, visited::Set{Method}, depth::Int)
    depth > 16 && return true
    cur_m in visited && return true
    push!(visited, cur_m)

    CC = _active_compiler()
    irs = try code_ircode_by_type(cur_m.sig; optimize_until="CC: COMPACT_1") catch; Any[] end
    if !isempty(irs) && irs[1].first isa CC.IRCode
        ir = irs[1].first
        for i in 1:length(ir.stmts)
            st = ir.stmts.stmt[i]
            if Meta.isexpr(st, :invoke) && st.args[1] isa Core.CodeInstance
                mi = CC.get_ci_mi(st.args[1])
                if mi.def isa Method
                    cm = mi.def::Method
                    cm === root && throw(ContractDefinitionError(
                        "cyclic contract dependency detected: predicate `$(cl.expr_str)` transitively invokes `$(root_meta.func_name)`",
                        cl.file, cl.line))
                    _check_cycles_walk(root, root_meta, cl, cm, visited, depth + 1)
                end
            elseif Meta.isexpr(st, :call) && !isempty(st.args)
                c = try CC.singleton_type(CC.argextype(st.args[1], ir)) catch; nothing end
                if c isa Function
                    at = Any[Core.Typeof(c)]
                    for a in st.args[2:end]
                        push!(at, try CC.widenconst(CC.argextype(a, ir)) catch; Any end)
                    end
                    mt = try Base._methods_by_ftype(Tuple{at...}, 8, Base.get_world_counter()) catch; nothing end
                    if mt !== nothing
                        for mm in mt
                            cm = mm.method
                            cm === root && throw(ContractDefinitionError(
                                "cyclic contract dependency detected: predicate `$(cl.expr_str)` transitively invokes `$(root_meta.func_name)`",
                                cl.file, cl.line))
                            _check_cycles_walk(root, root_meta, cl, cm, visited, depth + 1)
                        end
                    end
                end
            end
        end
    end
    return true
end

# ============================================================================
# 6. Verifier Delegation Layer (`Compiler.ContractsVerifier`)
# ============================================================================

const _VERIFIER_MODULE = Ref{Union{Nothing, Module}}(nothing)

function set_verifier_module!(mod::Union{Nothing, Module})
    _VERIFIER_MODULE[] = mod
    return mod
end

function _verifier_module()
    m = _VERIFIER_MODULE[]
    m !== nothing && return m
    rc = Base.REFLECTION_COMPILER[]
    if rc !== nothing && isdefined(rc, :ContractsVerifier)
        return getfield(rc, :ContractsVerifier)::Module
    end
    if isdefined(Base.Compiler, :ContractsVerifier)
        return Base.Compiler.ContractsVerifier
    end
    for (_, lmod) in Base.loaded_modules
        if nameof(lmod) === :Compiler && isdefined(lmod, :ContractsVerifier)
            return getfield(lmod, :ContractsVerifier)::Module
        end
    end
    error("`Compiler.ContractsVerifier` is not loaded; load `Compiler` or call `Base.Experimental.Contracts.set_verifier_module!`")
end

audit_inbounds(@nospecialize(f), @nospecialize(argtypes::Tuple); kwargs...) =
    _verifier_module().audit_inbounds(f, argtypes; kwargs...)

verify(@nospecialize(f), @nospecialize(argtypes::Tuple); kwargs...) =
    _verifier_module().verify(f, argtypes; kwargs...)

check_rcjulia(@nospecialize(f), @nospecialize(argtypes::Tuple)) =
    _verifier_module().check_rcjulia(f, argtypes)

function _parse_call_macro_expr(ex)
    Meta.isexpr(ex, :call) || error("expected a call expression like `f(args...)`, got `$ex`")
    return ex.args[1], ex.args[2:end]
end

macro code_verified(ex)
    f, args = _parse_call_macro_expr(ex)
    quote
        $(verify)($(esc(f)), ($(map(a -> :(Core.Typeof($(esc(a)))), args)...),))
    end
end

function _check_test_verified(rep, allow_skipped::Bool)
    has_bad = false
    for o in rep.obligations
        if o.status === :failed || o.status === :needs_precondition ||
           (!allow_skipped && o.status === :skipped &&
            (o.kind === :boundscheck || o.kind === :inbounds_call ||
             o.kind === :callee_requires || o.kind === :ensures || o.kind === :modifies))
            has_bad = true
            break
        end
    end
    if has_bad || !rep.rcjulia_ok
        error("`@test_verified` failed:\n" * sprint(show, rep))
    end
    return rep
end

# Built-in ground-truth `@axiom`s for low-level Base `Vector` growth primitives
# (replaces hard-coded `push!` rules in `Compiler.ContractsVerifier`):
# - `@modifies` on an `@axiom` promises BOTH that no unlisted caller-visible heap state is
#   mutated AND that no new memory sharing is introduced with any other array (neither copying
#   an existing array's `:ref` nor assigning the same fresh `Memory` to two modified targets).
# - `Base._growend_internal!` only reallocates fresh backing storage for `a` and does not change `length(a)`.
# - `Base._push!(::Vector{T}, ::T)` and `Base.push!(::Vector{Any}, x)` perform no user `convert`
#   and strictly grow `a` by 1 without mutating any other disjoint container.
@axiom Base._growend_internal!(a::Vector, delta::Int, len::Int) begin
    @modifies a
    @ensures length(a) == @old(length(a))
end

@axiom Base._push!(a::Vector{T}, item::T) where {T} begin
    @modifies a
    @ensures length(a) == @old(length(a)) + 1
    @ensures !isempty(a)
end

@axiom Base.push!(a::Vector{Any}, x) begin
    @modifies a
    @ensures length(a) == @old(length(a)) + 1
    @ensures !isempty(a)
end

macro test_verified(args...)
    if length(args) == 1
        allow_skipped = false
        ex = args[1]
    elseif length(args) == 2 && Meta.isexpr(args[1], :(=)) &&
           args[1].args[1] === :allow_skipped && args[1].args[2] isa Bool
        allow_skipped = args[1].args[2]::Bool
        ex = args[2]
    else
        throw(ArgumentError("usage: `@test_verified [allow_skipped=true] f(ArgType1, ...)`"))
    end
    f, argtypes = _parse_call_macro_expr(ex)
    quote
        $(_check_test_verified)($(verify)($(esc(f)), ($(map(esc, argtypes)...),)), $allow_skipped)
    end
end

end # module Contracts
