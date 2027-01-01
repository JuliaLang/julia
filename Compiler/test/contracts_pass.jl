# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
using InteractiveUtils: @activate

include("setup_Compiler.jl")

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using .Compiler.ContractsPass

const CHECK_BOUNDS_YES = Base.JLOptions().check_bounds == 1

# ============================================================================
# Plain Julia Test Functions + Out-of-Line `@contract` (ZERO `@inbounds`, ZERO wrapper macros!)
# ============================================================================

@noinline function safe_perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int})
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end
@contract safe_perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, x, perm)
end

# Defensive variant: checks `checkbounds(x, perm)` once in body; public entry folds loop bounds
# checks safely AND proved callers hand off to unchecked CodeInstance that elides the scan too!
function guarded_perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int})
    checkbounds(Bool, x, perm) || throw(BoundsError(x, perm))
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end
@contract guarded_perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, x, perm)
end

function unsafe_alias_int_gather!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int})
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end
@contract unsafe_alias_int_gather!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, x, perm)
end

function safe_noalias_int_gather!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int})
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end
@contract safe_noalias_int_gather!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, x, perm)
    @requires !Base.mightalias(y, perm)
end

# Unit-range loop without `@inbounds` and without any `@contract`
function unit_range_sum(x::Vector{Float64})
    s = 0.0
    for i in 1:length(x)
        s += x[i]
    end
    return s
end

# Plain idiomatic Julia functions with out-of-line `@contract`:
# - `@noinline` callees test dual-`CodeInstance` handoff when inlining declines;
# - small non-`@noinline` callees (`inline_checked_get`) test inline-first (zero call overhead!).
@noinline function checked_get(x::Vector{Float64}, i::Int)
    return x[i]
end
@contract checked_get(x::Vector{Float64}, i::Int) begin
    @requires 1 <= i <= length(x)
end

function inline_checked_get(x::Vector{Int}, i::Int)
    return x[i]
end
@contract inline_checked_get(x::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(x)
end

function proved_sum_inline_get(x::Vector{Int})
    s = 0
    for i in eachindex(x)
        s += inline_checked_get(x, i)
    end
    return s
end

@noinline function checked_inc(n::Int)
    n >= 1 || throw(ArgumentError("n must be >= 1"))
    return n + 1
end
@contract checked_inc(n::Int) begin
    @requires n >= 1
    @ensures r -> r >= 2
end

function proved_sum_via_checked_get(x::Vector{Float64})
    s = 0.0
    for i in eachindex(x)
        s += checked_get(x, i)
    end
    return s
end

function unproved_get_caller(x::Vector{Float64}, i::Int)
    return checked_get(x, i)
end

function proved_inc_caller(n::Int)
    if n >= 1
        return checked_inc(n)
    end
    return 0
end

function unproved_inc_caller(n::Int)
    return checked_inc(n)
end

function proved_gather_caller!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int})
    checkbounds(Bool, x, perm) || throw(BoundsError(x, perm))
    return safe_perm_gather!(y, x, perm)
end

# Soundness counterexamples (MUST NOT fold `@boundscheck`!)
function mutating_size_get!(x::Vector{Float64}, i::Int)
    Core.setfield!(x, :size, (0,))
    return x[i]
end
@contract mutating_size_get!(x::Vector{Float64}, i::Int) begin
    @requires 1 <= i <= length(x)
end

function mutating_size_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int})
    Core.setfield!(x, :size, (0,))
    return x[perm[1]]
end
@contract mutating_size_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, x, perm)
end

function cond_flag_and_checkbounds_scalar(x::Vector{Float64}, i::Int, flag::Bool)
    if flag && checkbounds(Bool, x, i)
    end
    return x[i]
end

function cond_flag_and_checkbounds_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}, flag::Bool)
    if flag && checkbounds(Bool, x, perm)
    end
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end

function disjunctive_req_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}, flag::Bool)
    for i in eachindex(y, perm)
        y[i] = x[perm[i]]
    end
    return y
end
@contract disjunctive_req_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}, flag::Bool) begin
    @requires flag || checkbounds(Bool, x, perm)
end

# Direct composition of Base `Vector` mutators (backed by built-in `@axiom`s in `base/contracts.jl`)
function raw_push_pop!(v::Vector{Int}, x::Int)
    push!(v, x)
    return pop!(v)
end
@contract raw_push_pop!(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function raw_push2_pop2!(v::Vector{Int}, x::Int, y::Int)
    push!(v, x)
    push!(v, y)
    a = pop!(v)
    b = pop!(v)
    return a + b
end
@contract raw_push2_pop2!(v::Vector{Int}, x::Int, y::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function raw_pushfirst_popfirst!(v::Vector{Int}, x::Int)
    pushfirst!(v, x)
    return popfirst!(v)
end
@contract raw_pushfirst_popfirst!(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function raw_empty!(v::Vector{Int})
    empty!(v)
    return nothing
end
@contract raw_empty!(v::Vector{Int}) begin
    @modifies v
    @ensures length(v) == 0
end

function raw_push1_pop2!(v::Vector{Int}, x::Int)
    push!(v, x)
    pop!(v)
    return pop!(v)
end

function raw_pop_push!(v::Vector{Int}, x::Int)
    r = pop!(v)
    push!(v, x)
    return r
end

function two_vecs_distinct(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    push!(v, x)
    push!(w, y)
    return pop!(v)
end
@contract two_vecs_distinct(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int) begin
    @requires v !== w
    @modifies v, w
    @ensures length(v) == @old(length(v))
    @ensures length(w) == @old(length(w)) + 1
end

function two_vecs_mightalias_only(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    push!(v, x)
    push!(w, y)
    return pop!(v)
end
@contract two_vecs_mightalias_only(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int) begin
    @requires !Base.mightalias(v, w)
end

function two_vecs_aliased(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    push!(v, x)
    push!(w, y)
    return pop!(v)
end

function inlined_two_vecs_push(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    push!(v, x)
    push!(w, y)
    return v[end]
end
@contract inlined_two_vecs_push(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int) begin
    @requires v !== w
    @ensures length(v) == @old(length(v)) + 1
    @ensures length(w) == @old(length(w)) + 1
end

# Empty `v` + `!Base.mightalias(v, p)` can still share backing Memory via `Base.wrap(Array, mem, 0)`:
# `push!(v, 10^9)` must invalidate `elem_bounds(p)` unless `!isempty(v)` is also proved!
function push_empty_may_alias_elem_oob(x::Vector{Float64}, v::Vector{Int}, p::Vector{Int})
    checkbounds(Bool, x, p) || return 0.0
    isempty(p) && return 0.0
    push!(v, 10^9)
    return x[p[1]]
end
@contract push_empty_may_alias_elem_oob(x::Vector{Float64}, v::Vector{Int}, p::Vector{Int}) begin
    @requires v !== p && x !== v && !Base.mightalias(v, p)
end

function push_nonempty_noalias_elem_ok(x::Vector{Float64}, v::Vector{Int}, p::Vector{Int})
    checkbounds(Bool, x, p) || return 0.0
    isempty(p) && return 0.0
    push!(v, 10^9)
    return x[p[1]]
end
@contract push_nonempty_noalias_elem_ok(x::Vector{Float64}, v::Vector{Int}, p::Vector{Int}) begin
    @requires v !== p && x !== v && !isempty(v) && !Base.mightalias(v, p)
end

function bogus_modifies!(v::Vector{Int}, w::Vector{Int}, x::Int)
    push!(w, x)
    return nothing
end
@contract bogus_modifies!(v::Vector{Int}, w::Vector{Int}, x::Int) begin
    @modifies v
end

# Claude soundness counterexample #1: inlined memoryrefset! with bogus `@modifies ()`
@noinline poison_elem!(p::Vector{Int}) = (p[1] = 10^9; nothing)
@contract poison_elem!(p::Vector{Int}) begin
    @modifies ()
end

# Claude soundness counterexample #3: two simultaneously modified targets can become aliased
@noinline function tie_two!(a::Vector{Int}, b::Vector{Int})
    r = memoryref(Memory{Int}(undef, 1))
    r[] = 1
    setfield!(a, :ref, r); setfield!(a, :size, (1,))
    setfield!(b, :ref, r); setfield!(b, :size, (1,))
    return nothing
end
@contract tie_two!(a::Vector{Int}, b::Vector{Int}) begin
    @modifies a, b
end

function after_tie_oob(x::Vector{Float64}, a::Vector{Int}, b::Vector{Int})
    tie_two!(a, b)
    checkbounds(Bool, x, b) || return 0.0
    isempty(a) && return 0.0
    isempty(b) && return 0.0
    a[1] = 10^9
    return x[b[1]]
end
@contract after_tie_oob(x::Vector{Float64}, a::Vector{Int}, b::Vector{Int}) begin
    @requires a !== b && !Base.mightalias(a, b)
end

# Claude follow-up soundness counterexample #1: direct `p.ref[]` on empty `p` must NOT inherit `elem_bounds`
function oob_raw_memref(x::Vector{Float64}, p::Vector{Int})
    checkbounds(Bool, x, p) || return 0.0
    return x[p.ref[]]
end

# Claude follow-up soundness counterexample #2: custom struct `.ref` field must NOT bypass `@modifies ()`
mutable struct SneakyHolder
    mem::Memory{Int}
    ref::MemoryRef{Int}
end
@noinline function sneaky_write!(w::Vector{Int})
    h = SneakyHolder(Memory{Int}(undef, 1), w.ref)
    h.ref[] = 10^9
    return h
end
@contract sneaky_write!(w::Vector{Int}) begin
    @modifies ()
end

# Claude soundness counterexample #4: `invoke` to less-specific method must not verify more-specific method
@noinline k_invoke!(p::AbstractVector{Int}) = (p[1] = 10^9; nothing)
@contract k_invoke!(p::AbstractVector{Int}) begin
    @modifies ()
end
@noinline k_invoke!(p::Vector{Int}) = nothing
@contract k_invoke!(p::Vector{Int}) begin
    @modifies ()
end
function invoke_abstract_k!(x::Vector{Float64}, p::Vector{Int})
    checkbounds(Bool, x, p) || return 0.0
    invoke(k_invoke!, Tuple{AbstractVector{Int}}, p)
    isempty(p) && return 0.0
    return x[p[1]]
end

# Claude soundness counterexample #5: irreducible CFG must not reset `h_size` to entry `0`
@noinline function irr_push!(v::Vector{Int}, n::Int)
    n < 0 && @goto test
    @label body
    push!(v, n)
    n -= 1
    @label test
    n > 0 && @goto body
    return nothing
end
@contract irr_push!(v::Vector{Int}, n::Int) begin
    @ensures length(v) <= @old(length(v)) + 1
end

# Claude architectural review regression fixtures (Bugs 1–8 & memoization)
# Bug 1: self-recursive contracted callee must refuse unchecked handoff (src/codegen.cpp self-invoke)
@noinline function rec_oob_walk(v::Vector{Int}, i::Int)
    s = v[i]
    return s + rec_oob_walk(v, i + 1)
end
@contract rec_oob_walk(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end
function call_rec_oob_walk(v::Vector{Int})
    isempty(v) && return 0
    return rec_oob_walk(v, 1)
end

# Bug 2: mutually recursive contracted callees must not StackOverflowError in ContractsPass
@noinline function mut_rec_a(v::Vector{Int}, i::Int)
    i == length(v) && return v[i]
    return v[i] + mut_rec_b(v, i + 1)
end
@noinline function mut_rec_b(v::Vector{Int}, i::Int)
    i == length(v) && return v[i]
    return v[i] + mut_rec_a(v, i + 1)
end
@contract mut_rec_a(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end
@contract mut_rec_b(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end
function call_mut_rec(v::Vector{Int})
    isempty(v) && return 0
    return mut_rec_a(v, 1)
end

# Bug 3: `@boundscheck` blocks with escaping value, early return, or `typeassert` must NEVER fold!
function bc_escaping_val(v::Vector{Int}, i::Int)
    flag = 0
    @boundscheck begin
        checkbounds(v, i)
        flag = 99
    end
    return (@inbounds v[i]) + flag
end
@contract bc_escaping_val(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end

function bc_early_return(v::Vector{Int}, i::Int)
    @boundscheck begin
        checkbounds(v, i)
        return -777
    end
    return @inbounds v[i]
end
@contract bc_early_return(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end

function bc_typeassert_throw(v::Vector{Int}, i::Int, x::Any)
    @boundscheck begin
        checkbounds(v, i)
        x::Int
    end
    return @inbounds v[i]
end
@contract bc_typeassert_throw(v::Vector{Int}, i::Int, x::Any) begin
    @requires 1 <= i <= length(v)
end

# Bug 4: updating an `@axiom` must invalidate callers via recorded edges
@noinline function ax_edge_callee(v::Vector{Int})
    return v[1]
end
@axiom ax_edge_callee(v::Vector{Int}) begin
    @requires !isempty(v)
end
function ax_edge_caller(v::Vector{Int})
    isempty(v) && return 0
    return ax_edge_callee(v)
end

# Bug 6: checkbounds computed BEFORE unknown-eltype write, branched AFTER (unseen eltype `Int`)
function write_unknown_vec_eltype!(u::Vector, x::Vector{Float64}, p::Vector{Int})
    (isempty(p) || isempty(u)) && return 0.0
    ok = checkbounds(Bool, x, p)
    Core.memoryrefset!(u.ref, 50, :not_atomic, false)
    ok || return 0.0
    return x[p[1]]
end

# Bug 7: stale `ok == false` computed BEFORE repair, while current state proves the same check
function stale_guard_after_write!(x::Vector{Float64}, p::Vector{Int})
    ok = checkbounds(Bool, x, p)
    p[1] = 1
    checkbounds(Bool, x, p) || return -1.0
    ok || throw(BoundsError(x, p))
    return x[p[1]]
end
@contract stale_guard_after_write!(x::Vector{Float64}, p::Vector{Int}) begin
    @requires !isempty(p)
end

# Bug 8: stale-ref write inside a loop after reallocation (old ref still shares memory with `p`)
function stale_ref_loop_write!(x::Vector{Float64}, v::Vector{Int}, p::Vector{Int})
    (isempty(v) || isempty(p)) && return 0.0
    r = v.ref
    push!(v, 1)
    (@noinline Base.mightalias(v, p)) && return -1.0
    (@noinline checkbounds(Bool, x, p)) || return 0.0
    j = 0
    while j < length(x)
        j += 1
        Core.memoryrefset!(r, 50, :not_atomic, false)
    end
    isempty(p) && return 0.0
    return x[p[1]]
end

# Re-audit A: `_VERIFY_MEMO` must distinguish concrete callable struct specializations
struct _MemoAct{T} end
@noinline function (g::_MemoAct{T})(v::Vector{Int}) where {T}
    push!(v, 1); pop!(v)
    T === Int || empty!(v)
    return nothing
end
@contract (g::_MemoAct{T})(v::Vector{Int}) where {T} begin
    @ensures length(v) == @old(length(v))
end
function memo_callable_both(v::Vector{Int})
    isempty(v) && return 0
    _MemoAct{Int}()(v)
    isempty(v) && return 0
    _MemoAct{String}()(v)
    return v[1]
end

# Re-audit B: `@atomic` `:invoke_modify` self-recursion must refuse unchecked handoff
mutable struct _AtomicSelfBox; @atomic v::Vector{Int}; end
const _ATOMIC_SELF_BOX = _AtomicSelfBox([1, 2, 3])
@noinline function atomic_self_rec(v::Vector{Int}, i::Int)
    s = v[i]
    i < 3 && (@atomic _ATOMIC_SELF_BOX.v atomic_self_rec (i + 3))
    return v
end
@contract atomic_self_rec(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
end
call_atomic_self_rec(v::Vector{Int}) = isempty(v) ? v : atomic_self_rec(v, 1)

# Re-audit C: growing-type polymorphic recursion must not loop infinitely during handoff
@noinline function poly_rec_walk(v::Vector{Int}, i::Int, x)
    s = v[i]
    i < length(v) || return s
    return s + poly_rec_walk(v, i + 1, (x,))
end
@contract poly_rec_walk(v::Vector{Int}, i::Int, x) begin
    @requires 1 <= i <= length(v)
end
call_poly_rec(v::Vector{Int}) = isempty(v) ? 0 : poly_rec_walk(v, 1, 0)

# Re-audit D: redefining a `const` referenced by `@requires`/`@ensures` must invalidate caller & unchecked CI
const _PRED_K_REQ = 4
@noinline pred_k_get(v::Vector{Int}) = v[4]
@contract pred_k_get(v::Vector{Int}) begin
    @requires length(v) > _PRED_K_REQ - 1
end
pred_k_callA(v::Vector{Int}) = length(v) >= 4 ? pred_k_get(v) : 0
pred_k_callB(v::Vector{Int}) = pred_k_get(v) + 0

const _PRED_K_ENS = 3
@noinline pred_k_ax(v::Vector{Int}) = (length(v) == 1 && empty!(v); nothing)
@axiom pred_k_ax(v::Vector{Int}) begin
    @modifies v
    @ensures length(v) > _PRED_K_ENS - 1
end
pred_k_use_ax(v::Vector{Int}) = (pred_k_ax(v); v[1])

# Claude Audit #3 regressions (bootstrap/old-world, cross-block phi, throwing @requires,
# interpreter isolation, callable-struct @requires offset, @ensures checkbounds, transitive
# invalidation B2/B3, self-referential axiom, interpolated module)
const _PHI_SINK = Ref(0)
@noinline phi_cross_bb_ax(x::Vector{Int}, i::Int, a::Bool) = (_PHI_SINK[] += 1; nothing)
@axiom phi_cross_bb_ax(x::Vector{Int}, i::Int, a::Bool) begin
    @ensures begin
        ok = a ? i == 7 : i == 9
        if length(x) < 5; ok; else; 1 <= i <= length(x); end
    end
end
phi_cross_bb_caller(x::Vector{Int}, i::Int, a::Bool) = (phi_cross_bb_ax(x, i, a); x[i])

@noinline throwing_req_validate(x::Vector{Int}, i::Int) =
    (Base.inferencebarrier(i <= length(x))::Bool || throw(ArgumentError("bad")); nothing)
@axiom throwing_req_validate(x::Vector{Int}, i::Int) begin
    @ensures i <= length(x)
end
@noinline throwing_req_callee(x::Vector{Int}, i::Int) = x[i] + 1
@contract throwing_req_callee(x::Vector{Int}, i::Int) begin
    @requires begin throwing_req_validate(x, i); i >= 1 end
end
throwing_req_caller(x::Vector{Int}, i::Int) = i >= 1 ? throwing_req_callee(x, i) : 0

struct _CallableReqOff end
@noinline (f::_CallableReqOff)(v::Vector{Int}, x::Vector{Int}, i::Int, j::Int) = x[j]
@contract (f::_CallableReqOff)(v::Vector{Int}, x::Vector{Int}, i::Int, j::Int) begin
    @requires 1 <= i <= length(v)
end

@noinline ens_checkbounds_ret(x::Vector{Float64}) = Int[1]
@axiom ens_checkbounds_ret(x::Vector{Float64}) begin
    @ensures p -> checkbounds(Bool, x, p)
end
ens_checkbounds_use(x::Vector{Float64}) = (p = ens_checkbounds_ret(x); isempty(p) ? 0.0 : x[p[1]])

_trans_inv_lo() = 1
_trans_inv_innerB(x::Vector{Int}) = length(x)
@axiom _trans_inv_innerB(x::Vector{Int}) begin
    @ensures r -> _trans_inv_lo() <= r <= length(x)
end
@noinline _trans_inv_midB(x::Vector{Int}) = _trans_inv_innerB(x)
@contract _trans_inv_midB(x::Vector{Int}) begin
    @ensures r -> 1 <= r <= length(x)
end
_trans_inv_callerB(x::Vector{Int}) = (i = _trans_inv_midB(x); x[i])

_trans_inv_innerC(x::Vector{Int}) = length(x)
@axiom _trans_inv_innerC(x::Vector{Int}) begin
    @ensures r -> 1 <= r <= length(x)
end
@noinline _trans_inv_midC(x::Vector{Int}) = _trans_inv_innerC(x)
@contract _trans_inv_midC(x::Vector{Int}) begin
    @ensures r -> 1 <= r <= length(x)
end
_trans_inv_callerC(x::Vector{Int}) = (i = _trans_inv_midC(x); x[i])

@noinline self_ref_ax_g(x::Int) = Base.inferencebarrier(x)::Int
@axiom self_ref_ax_g(x::Int) begin
    @ensures r -> r == self_ref_ax_g(x)
end
self_ref_ax_caller(x::Int) = self_ref_ax_g(x) + 1

interp_mod_fn(x::Vector{Int}) = length(x)
@eval @contract interp_mod_fn(x::Vector{Int}) begin
    @ensures r -> r == $(Base).length(x)
end

# Re-audit F: contradictory difference/interval bounds must not StackOverflowError
@noinline diff_cyc_guard(v::Vector{Int}, n::Int) =
    (n <= length(v) || throw(ArgumentError("n")); n < 1 && return 0; v[n])
@contract diff_cyc_guard(v::Vector{Int}, n::Int) begin
    @requires 1 <= n
    @requires n <= length(v)
end
function diff_interval_cycle(a::Vector{Int}, b::Vector{Int}, c::Vector{Int}, k::Int)
    s = 0
    if !(1 <= 2 <= length(c))
        s += diff_cyc_guard(a, k - 1)
    end
    if 1 <= 2 <= length(b)
        empty!(b)
    end
    return (s, k)
end

# Deep diamond call graph (depth 8, 2 calls per level -> 4^7 without memoization!)
@noinline memo_lvl0(v::Vector{Int}, x::Int) = (push!(v, x); pop!(v); nothing)
@contract memo_lvl0(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl1(v::Vector{Int}, x::Int) = (memo_lvl0(v, x); memo_lvl0(v, x); nothing)
@contract memo_lvl1(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl2(v::Vector{Int}, x::Int) = (memo_lvl1(v, x); memo_lvl1(v, x); nothing)
@contract memo_lvl2(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl3(v::Vector{Int}, x::Int) = (memo_lvl2(v, x); memo_lvl2(v, x); nothing)
@contract memo_lvl3(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl4(v::Vector{Int}, x::Int) = (memo_lvl3(v, x); memo_lvl3(v, x); nothing)
@contract memo_lvl4(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl5(v::Vector{Int}, x::Int) = (memo_lvl4(v, x); memo_lvl4(v, x); nothing)
@contract memo_lvl5(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl6(v::Vector{Int}, x::Int) = (memo_lvl5(v, x); memo_lvl5(v, x); nothing)
@contract memo_lvl6(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end
@noinline memo_lvl7(v::Vector{Int}, x::Int) = (memo_lvl6(v, x); memo_lvl6(v, x); nothing)
@contract memo_lvl7(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

# Differential oracle helper: require identical return value OR identical exception type
function _run_outcome(f, args...)
    try
        return (:ok, f(args...))
    catch e
        return (:err, typeof(e))
    end
end
function _run_ci_outcome(f, ci::Core.CodeInstance, args...)
    try
        return (:ok, invoke(f, ci, args...))
    catch e
        return (:err, typeof(e))
    end
end

# Helper: standard `NativeInterpreter` (isolated test cache owner so stdlib `Compiler`
# never collides with sysimage `Base.Compiler`'s `nothing` cache)
const _TEST_CACHE_OWNER = :_contracts_pass_test
const _TEST_CODEGEN = IdDict{Core.CodeInstance, Core.CodeInfo}()
_native_interp(; contracts_pass::Bool=true, codegen=_TEST_CODEGEN) = Compiler.NativeInterpreter(;
    inf_params = Compiler.InferenceParams(; cache_owner=_TEST_CACHE_OWNER),
    opt_params = Compiler.OptimizationParams(; contracts_pass=contracts_pass),
    codegen = codegen)

_code_ircode(f, tt; interp=_native_interp()) = only(Base.code_ircode(f, tt; interp=interp))
_infer_effects(f, tt; interp=_native_interp()) = Base.infer_effects(f, tt; interp=interp)
function _compile(f, tt; interp=_native_interp())
    mi = ContractsPass._specialize_unique(interp, f, tt)
    ci = Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
    ci isa Core.CodeInstance || error("compilation failed for `$(f)$(tt)`")
    src = ContractsPass._extract_ci_codeinfo(interp, ci)
    return (ci=ci, mi=mi, src=src, interp=interp)
end

struct _LLVMFDump
    tsm::Ptr{Cvoid}
    f::Ptr{Cvoid}
    pass_output::Cstring
end

function _llvm_ir_for(mi::Core.MethodInstance, src::Core.CodeInfo;
                      optimize::Bool=true, debuginfo::Symbol=:none)
    params = Base.CodegenParams(debug_info_kind=Cint(0), debug_info_level=Cint(0),
                                safepoint_on_entry=false, gcstack_arg=false)
    llvmf_dump = Ref{_LLVMFDump}()
    @ccall jl_get_llvmf_defn(llvmf_dump::Ptr{_LLVMFDump}, mi::Any, src::Any,
                             false::Bool, optimize::Bool, ""::Cstring,
                             params::Base.CodegenParams)::Cvoid
    llvmf_dump[].f == C_NULL && error("could not compile LLVM IR for $mi")
    return @ccall jl_dump_function_ir(llvmf_dump::Ptr{_LLVMFDump}, true::Bool,
                                      false::Bool, debuginfo::Ptr{UInt8})::Ref{String}
end

# Helper: collect all invoked `(method_name, owner)` pairs in an IRCode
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
# Test Suite
# ============================================================================

@testset "ContractsPass (check_bounds=$(Base.JLOptions().check_bounds))" begin

    @testset "1. Closure boxes hygiene across all 3 modules" begin
        @test isempty(Test.detect_closure_boxes(Base.Experimental.Contracts))
        @test isempty(Test.detect_closure_boxes(Compiler.ContractsVerifier))
        @test isempty(Test.detect_closure_boxes(ContractsPass))
    end

    @testset "2. Public safety vs unchecked-root @boundscheck folding on safe_perm_gather!" begin
        tt = (Vector{Float64}, Vector{Float64}, Vector{Int})

        # (a) Baseline NativeInterpreter with `contracts_pass=false` retains all 3 Expr(:boundscheck, true) and LLVM checks
        nat_ir, _ = _code_ircode(safe_perm_gather!, tt; interp=_native_interp(; contracts_pass=false))
        nat_counts = count_boundschecks(nat_ir)
        @test nat_counts.bc_true == 3
        @test nat_counts.bc_false == 0

        nat_compiled = _compile(safe_perm_gather!, tt; interp=_native_interp(; contracts_pass=false))
        nat_llvm = _llvm_ir_for(nat_compiled.mi, nat_compiled.src)
        @test occursin("boundserror", lowercase(nat_llvm))

        # (b) Default NativeInterpreter (`contracts_pass=true`) NEVER assumes unverified `@requires`!
        #     `y[i]` and `perm[i]` fold from `eachindex(y, perm)` (under auto), but `x[perm[i]]` MUST stay checked!
        pub_ir, _ = _code_ircode(safe_perm_gather!, tt)
        pub_counts = count_boundschecks(pub_ir)
        if CHECK_BOUNDS_YES
            @test pub_counts.bc_true == 3
            @test pub_counts.bc_false == 0
        else
            @test pub_counts.bc_true == 1
            @test pub_counts.bc_false == 2
        end
        pub_compiled = _compile(safe_perm_gather!, tt)
        @test pub_compiled.ci.owner === _TEST_CACHE_OWNER
        @test_throws BoundsError invoke(safe_perm_gather!, pub_compiled.ci, zeros(4), [1.0, 2.0], [1, 2, 1, 99])

        # (c) Guarded public entry (`checkbounds(Bool, x, perm) || throw(...)` in body):
        #     Folds ALL 3/3 loop bounds checks purely from its own runtime control flow!
        grd_ir, _ = _code_ircode(guarded_perm_gather!, tt)
        grd_counts = count_boundschecks(grd_ir)
        grd_unchk_ir, _ = code_ircode_unchecked(guarded_perm_gather!, tt; interp=_native_interp())
        if CHECK_BOUNDS_YES
            @test grd_counts.bc_true == 3
            @test grd_counts.bc_false == 0
        else
            @test grd_counts.bc_true == 0
            @test grd_counts.bc_false == 3
            # And its unchecked CodeInstance ALSO elides the redundant O(N) `checkbounds` scan!
            @test !any(t -> t[1] === :checkbounds, invoked_targets(grd_unchk_ir))
        end

        # (d) Proved-caller unchecked CodeInstance (`UncheckedContractCacheOwner(mi)`):
        #     Assumes `@requires checkbounds(Bool, x, perm)` -> folds ALL 3/3 and eliminates all LLVM `boundserror`s!
        unchk_ir, _ = code_ircode_unchecked(safe_perm_gather!, tt; interp=_native_interp())
        unchk_counts = count_boundschecks(unchk_ir)
        unchk_compiled = compile_unchecked(safe_perm_gather!, tt; interp=_native_interp())
        @test unchk_compiled.ci.owner isa UncheckedContractCacheOwner
        @test unchk_compiled.ci.owner.root === unchk_compiled.mi
        unchk_llvm = _llvm_ir_for(unchk_compiled.mi, unchk_compiled.src)

        if CHECK_BOUNDS_YES
            @test unchk_counts.bc_true == 3
            @test unchk_counts.bc_false == 0
            @test occursin("boundserror", lowercase(unchk_llvm))
        else
            @test unchk_counts.bc_true == 0
            @test unchk_counts.bc_false == 3
            @test !occursin("boundserror", lowercase(unchk_llvm))
        end

        # Native JIT execution of proved caller hands off to `UncheckedContractCacheOwner`
        (pcall_ir, _), pcall_stats = with_pass_stats() do
            _code_ircode(proved_gather_caller!, tt)
        end
        pcall_targets = invoked_targets(pcall_ir)
        @test any(t -> t[1] === :safe_perm_gather! && t[2] isa UncheckedContractCacheOwner, pcall_targets)
        @test pcall_stats.dual_entry_handoffs >= 1

        pcall_compiled = _compile(proved_gather_caller!, tt)
        y = zeros(Float64, 4)
        out = invoke(proved_gather_caller!, pcall_compiled.ci, y, [10.0, 20.0, 30.0, 40.0], [4, 2, 1, 3])
        @test out === y && y == [40.0, 20.0, 10.0, 30.0]
        @test_throws BoundsError invoke(proved_gather_caller!, pcall_compiled.ci, y, [10.0, 20.0], [1, 2, 1, 99])

        # Unit-range loop without `@inbounds` or `@contract`
        ur_ir, _ = _code_ircode(unit_range_sum, (Vector{Float64},))
        ur_counts = count_boundschecks(ur_ir)
        if CHECK_BOUNDS_YES
            @test ur_counts.bc_true == 1
            @test ur_counts.bc_false == 0
        else
            @test ur_counts.bc_true == 0
            @test ur_counts.bc_false == 1
        end
    end

    @testset "3. Same-type Vector{Int} gather aliasing vs !Base.mightalias" begin
        tt = (Vector{Int}, Vector{Int}, Vector{Int})

        # WITHOUT `!Base.mightalias(y, perm)`: x[perm[i]] MUST NOT fold even in unchecked CodeInstance!
        ir_alias, _ = code_ircode_unchecked(unsafe_alias_int_gather!, tt; interp=_native_interp())
        c_alias = count_boundschecks(ir_alias)
        comp_alias = compile_unchecked(unsafe_alias_int_gather!, tt; interp=_native_interp())
        llvm_alias = _llvm_ir_for(comp_alias.mi, comp_alias.src)

        if CHECK_BOUNDS_YES
            @test c_alias.bc_true == 3
            @test c_alias.bc_false == 0
        else
            @test c_alias.bc_true == 1
            @test c_alias.bc_false == 2
        end
        @test occursin("boundserror", lowercase(llvm_alias))

        # WITH `!Base.mightalias(y, perm)`: ALL 3/3 fold in unchecked CodeInstance!
        ir_noalias, _ = code_ircode_unchecked(safe_noalias_int_gather!, tt; interp=_native_interp())
        c_noalias = count_boundschecks(ir_noalias)
        comp_noalias = compile_unchecked(safe_noalias_int_gather!, tt; interp=_native_interp())
        llvm_noalias = _llvm_ir_for(comp_noalias.mi, comp_noalias.src)

        if CHECK_BOUNDS_YES
            @test c_noalias.bc_true == 3
            @test c_noalias.bc_false == 0
            @test occursin("boundserror", lowercase(llvm_noalias))
        else
            @test c_noalias.bc_true == 0
            @test c_noalias.bc_false == 3
            @test !occursin("boundserror", lowercase(llvm_noalias))
        end

        y = zeros(Int, 3)
        invoke(safe_noalias_int_gather!, comp_noalias.ci, y, [100, 200, 300], [3, 1, 2])
        @test y == [300, 100, 200]
    end

    @testset "4. Same-MethodInstance dual-CodeInstance handoff, guard pruning & :noub effects" begin
        @test has_contract_requires(which(checked_get, (Vector{Float64}, Int)))
        @test has_contract_requires(which(checked_inc, (Int,)))

        # 4a. Unchecked CodeInstances MUST have noub === ALWAYS_FALSE (NOT :noub, NOT foldable!)
        eff_unchk_inc = infer_effects_unchecked(checked_inc, (Int,); interp=_native_interp())
        @test eff_unchk_inc.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_noub(eff_unchk_inc)
        @test !Compiler.is_noub_if_noinbounds(eff_unchk_inc)
        @test !Compiler.is_foldable(eff_unchk_inc)

        eff_unchk_get = infer_effects_unchecked(checked_get, (Vector{Float64}, Int); interp=_native_interp())
        @test eff_unchk_get.noub === Compiler.ALWAYS_FALSE
        @test !Compiler.is_foldable(eff_unchk_get)

        # Unchecked `checked_inc` ALSO prunes the redundant `n >= 1 || throw(ArgumentError(...))` guard!
        ir_unchk_inc, _ = code_ircode_unchecked(checked_inc, (Int,); interp=_native_interp())
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_unchk_inc.stmts.stmt)

        # 4b. Proved caller rewrites `:invoke ci_pub` -> `:invoke ci_unchk` on the SAME MethodInstance!
        (ir_psum, _), stats_sum = with_pass_stats() do
            _code_ircode(proved_sum_via_checked_get, (Vector{Float64},))
        end
        tgts_psum = invoked_targets(ir_psum)
        @test any(t -> t[1] === :checked_get && t[2] isa UncheckedContractCacheOwner, tgts_psum)
        @test !any(t -> t[1] === :checked_get && t[2] === _TEST_CACHE_OWNER, tgts_psum)
        @test stats_sum.dual_entry_handoffs >= 1

        comp_psum = _compile(proved_sum_via_checked_get, (Vector{Float64},))
        @test invoke(proved_sum_via_checked_get, comp_psum.ci, [1.5, 2.5, 3.0]) == 7.0

        # Check `checked_get`'s unchecked CodeInstance folded its @boundscheck under auto (kept under yes)
        ir_uget, _ = code_ircode_unchecked(checked_get, (Vector{Float64}, Int); interp=_native_interp())
        c_uget = count_boundschecks(ir_uget)
        if CHECK_BOUNDS_YES
            @test c_uget.bc_true == 1
            @test c_uget.bc_false == 0
        else
            @test c_uget.bc_true == 0
            @test c_uget.bc_false == 1
        end

        # 4c. Proved caller of `checked_inc` hands off to unchecked CodeInstance AND retains public `:noub` + `:foldable`!
        eff_pub_inc = _infer_effects(checked_inc, (Int,))
        @test Compiler.is_noub(eff_pub_inc)

        ir_pinc, _ = _code_ircode(proved_inc_caller, (Int,))
        tgts_pinc = invoked_targets(ir_pinc)
        @test any(t -> t[1] === :checked_inc && t[2] isa UncheckedContractCacheOwner, tgts_pinc)

        eff_pinc = _infer_effects(proved_inc_caller, (Int,))
        @test Compiler.is_noub(eff_pinc)
        @test Compiler.is_foldable(eff_pinc)

        comp_pinc = _compile(proved_inc_caller, (Int,))
        @test invoke(proved_inc_caller, comp_pinc.ci, 10) == 11
        @test invoke(proved_inc_caller, comp_pinc.ci, 0) == 0

        # 4d. Unproved callers MUST stay on public cache owner and throw normal Julia errors!
        (ir_unp_get, _), stats_uget = with_pass_stats() do
            _code_ircode(unproved_get_caller, (Vector{Float64}, Int))
        end
        tgts_uget = invoked_targets(ir_unp_get)
        @test any(t -> t[1] === :checked_get && t[2] === _TEST_CACHE_OWNER, tgts_uget)
        @test !any(t -> t[2] isa UncheckedContractCacheOwner, tgts_uget)
        @test stats_uget.dual_entry_handoffs == 0

        comp_unp_get = _compile(unproved_get_caller, (Vector{Float64}, Int))
        @test invoke(unproved_get_caller, comp_unp_get.ci, [10.0, 20.0], 2) == 20.0
        @test_throws BoundsError invoke(unproved_get_caller, comp_unp_get.ci, [10.0, 20.0], 5)
        @test_throws BoundsError invoke(unproved_get_caller, comp_unp_get.ci, [10.0, 20.0], 0)

        ir_unp_inc, _ = _code_ircode(unproved_inc_caller, (Int,))
        @test any(t -> t[1] === :checked_inc && t[2] === _TEST_CACHE_OWNER, invoked_targets(ir_unp_inc))

        comp_unp_inc = _compile(unproved_inc_caller, (Int,))
        @test invoke(unproved_inc_caller, comp_unp_inc.ci, 5) == 6
        @test_throws ArgumentError invoke(unproved_inc_caller, comp_unp_inc.ci, 0)
    end

    @testset "5. Soundness traps: setfield!(:size), conditional checkbounds & disjunctions" begin
        # 5a. setfield!(x, :size, (0,)) invalidates h_size -> MUST NOT fold @boundscheck!
        ir_ms, _ = code_ircode_unchecked(mutating_size_get!, (Vector{Float64}, Int); interp=_native_interp())
        c_ms = count_boundschecks(ir_ms)
        @test c_ms.bc_true == 1
        @test c_ms.bc_false == 0
        comp_ms = compile_unchecked(mutating_size_get!, (Vector{Float64}, Int); interp=_native_interp())
        @test_throws BoundsError invoke(mutating_size_get!, comp_ms.ci, [1.0, 2.0], 1)

        # 5b. setfield!(x, :size, (0,)) invalidates elem_bounds for x[perm[1]] -> MUST NOT fold!
        ir_mg, _ = code_ircode_unchecked(mutating_size_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}); interp=_native_interp())
        c_mg = count_boundschecks(ir_mg)
        @test c_mg.bc_true == 2
        @test c_mg.bc_false == 0

        # 5c. Conditional `if flag && checkbounds(Bool, x, i); end; return x[i]` -> MUST NOT fold!
        ir_cs, _ = _code_ircode(cond_flag_and_checkbounds_scalar, (Vector{Float64}, Int, Bool))
        c_cs = count_boundschecks(ir_cs)
        @test c_cs.bc_true == 1
        @test c_cs.bc_false == 0

        # 5d. Conditional `if flag && checkbounds(Bool, x, perm); end` before gather -> x[perm[i]] MUST NOT fold!
        ir_cg, _ = _code_ircode(cond_flag_and_checkbounds_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}, Bool))
        c_cg = count_boundschecks(ir_cg)
        @test c_cg.bc_true >= 1

        # 5e. Disjunctive `@requires(flag || checkbounds(Bool, x, perm))` -> x[perm[i]] MUST NOT fold!
        ir_dg, _ = code_ircode_unchecked(disjunctive_req_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}, Bool); interp=_native_interp())
        c_dg = count_boundschecks(ir_dg)
        @test c_dg.bc_true >= 1
    end

    @testset "6. Built-in Base Vector axioms, @old postconditions & @modifies framing" begin
        @test !isdefined(Base.Experimental.Contracts, :disjoint)

        # 6a. Direct composition of raw Base mutators (`push!`, `pop!`, `pushfirst!`, `popfirst!`, `empty!`)
        @test_verified raw_push_pop!(Vector{Int}, Int)
        @test_verified raw_push2_pop2!(Vector{Int}, Int, Int)
        @test_verified raw_pushfirst_popfirst!(Vector{Int}, Int)
        @test_verified raw_empty!(Vector{Int})

        # Inline-first: small `Base.pop!` inlines into `raw_push_pop!` and folds its bounds check!
        ir_pop, _ = _code_ircode(raw_push_pop!, (Vector{Int}, Int))
        @test !any(((nm, _),) -> nm === :pop!, invoked_targets(ir_pop))
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_pop).bc_true == 0
        end

        # Negative soundness tests: push1_pop2 (2nd pop must fail) and pop_push (pop must fail)
        r_p1p2 = verify(raw_push1_pop2!, (Vector{Int}, Int))
        @test count(o -> o.kind === :callee_requires && o.status === :proved, r_p1p2.obligations) == 1
        @test count(o -> o.kind === :callee_requires && o.status !== :proved, r_p1p2.obligations) == 1

        r_pp = verify(raw_pop_push!, (Vector{Int}, Int))
        @test any(o -> o.kind === :callee_requires && o.status !== :proved, r_pp.obligations)

        # 6b. `@modifies` framing via standard Julia `v !== w` (length framing) and `!Base.mightalias`
        @test_verified two_vecs_distinct(Vector{Int}, Vector{Int}, Int, Int)
        # `!Base.mightalias(v, w)` alone is NOT resize-stable (`mightalias(Int[], Int[]) == false`), so framing must fail!
        @test any(o -> o.kind === :callee_requires && o.status !== :proved,
                  verify(two_vecs_mightalias_only, (Vector{Int}, Vector{Int}, Int, Int)).obligations)
        @test any(o -> o.kind === :callee_requires && o.status !== :proved,
                  verify(two_vecs_aliased, (Vector{Int}, Vector{Int}, Int, Int)).obligations)
        @test_verified inlined_two_vecs_push(Vector{Int}, Vector{Int}, Int, Int)
        @test any(o -> o.kind === :modifies && o.status === :failed,
                  verify(bogus_modifies!, (Vector{Int}, Vector{Int}, Int)).obligations)

        # Empty `v` + `!Base.mightalias(v, p)` must NOT preserve `elem_bounds(p)` across `push!(v, ...)`
        ir_wrap_oob, _ = code_ircode_unchecked(push_empty_may_alias_elem_oob, (Vector{Float64}, Vector{Int}, Vector{Int}); interp=_native_interp())
        @test count_boundschecks(ir_wrap_oob).bc_true >= 1
        # Non-empty `v` + `!Base.mightalias(v, p)` + `x !== v` proves `elem_bounds(p)` soundly!
        ir_wrap_ok, _ = code_ircode_unchecked(push_nonempty_noalias_elem_ok, (Vector{Float64}, Vector{Int}, Vector{Int}); interp=_native_interp())
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_wrap_ok).bc_true == 0
        end

        # 6c. Adversarial soundness regressions from Claude audits
        # Hole #1: inlined `memoryrefset!` with bogus `@modifies ()` must fail closed
        @test any(o -> o.kind === :modifies && o.status === :failed,
                  verify(poison_elem!, (Vector{Int},)).obligations)
        # Hole #3: modifying both `a` and `b` clears `non_aliasing` so `a[1] = ...` invalidates `elem_bounds(b)`
        ir_tie, _ = code_ircode_unchecked(after_tie_oob, (Vector{Float64}, Vector{Int}, Vector{Int}); interp=_native_interp())
        @test count_boundschecks(ir_tie).bc_true >= 1
        # Hole #4: `invoke` to `k_invoke!(::AbstractVector{Int})` must NOT verify `k_invoke!(::Vector{Int})`
        ir_inv, _ = _code_ircode(invoke_abstract_k!, (Vector{Float64}, Vector{Int}))
        @test count_boundschecks(ir_inv).bc_true >= 1
        # Hole #5: irreducible CFG must NOT reset `h_size` to `0` (`@old`)
        @test any(o -> o.kind === :ensures && o.status === :failed,
                  verify(irr_push!, (Vector{Int}, Int)).obligations)
        # Follow-up #1: `p.ref[]` without `1 <= 1 <= length(p)` must NOT inherit `elem_bounds` on empty `p`
        ir_rawref, _ = _code_ircode(oob_raw_memref, (Vector{Float64}, Vector{Int}))
        @test count_boundschecks(ir_rawref).bc_true >= 1
        # Follow-up #2: non-Array struct `.ref` field must NOT bypass `@modifies ()`
        @test any(o -> o.kind === :modifies && o.status === :failed,
                  verify(sneaky_write!, (Vector{Int},)).obligations)
        # Follow-up #4: `@modifies` must reject `Vararg` parameters at macro-expansion time
        @test_throws ContractDefinitionError Base.Experimental.Contracts._expand_contract_decl(
            @__MODULE__, LineNumberNode(1, :test),
            (:(vararg_mod_fn(xs::Vararg{Vector{Int}})), :(begin @modifies xs end)), true)
    end

    @testset "7. Soundness Regressions (Bugs 1–8), Inline-First, Memoization & Differential Oracle" begin
        # Inline-first: cheap contracted getter inlines into integer sum loop (zero call overhead, loop bc folded)
        ir_isum, _ = _code_ircode(proved_sum_inline_get, (Vector{Int},))
        @test !any(((nm, _),) -> nm === :inline_checked_get, invoked_targets(ir_isum))
        if !CHECK_BOUNDS_YES
            @test count_boundschecks(ir_isum).bc_false >= 1
        end
        comp_isum = _compile(proved_sum_inline_get, (Vector{Int},))
        @test invoke(proved_sum_inline_get, comp_isum.ci, [1, 2, 3, 4]) == 10

        # Bug 1: Self-recursive callee MUST refuse unchecked handoff and throw BoundsError (never OOB!)
        ir_rec, _ = _code_ircode(call_rec_oob_walk, (Vector{Int},))
        @test !any(((nm, ow),) -> nm === :rec_oob_walk && ow isa UncheckedContractCacheOwner, invoked_targets(ir_rec))
        comp_rec = _compile(call_rec_oob_walk, (Vector{Int},))
        @test_throws BoundsError invoke(call_rec_oob_walk, comp_rec.ci, [10, 20, 30])

        # Bug 2: Mutually recursive contracted functions MUST compile cleanly without StackOverflowError
        comp_mut = _compile(call_mut_rec, (Vector{Int},))
        @test invoke(call_mut_rec, comp_mut.ci, [1, 2, 3, 4]) == 10
        @test invoke(call_mut_rec, comp_mut.ci, Int[]) == 0

        # Bug 3: `@boundscheck` blocks with escaping values, early returns, or `typeassert` MUST NOT fold!
        ir_esc, _ = code_ircode_unchecked(bc_escaping_val, (Vector{Int}, Int); interp=_native_interp())
        @test count_boundschecks(ir_esc).bc_prop >= 1
        comp_esc = compile_unchecked(bc_escaping_val, (Vector{Int}, Int); interp=_native_interp())
        @test invoke(bc_escaping_val, comp_esc.ci, [10, 20], 1) == bc_escaping_val([10, 20], 1)

        ir_ret, _ = code_ircode_unchecked(bc_early_return, (Vector{Int}, Int); interp=_native_interp())
        @test count_boundschecks(ir_ret).bc_prop >= 1
        comp_ret = compile_unchecked(bc_early_return, (Vector{Int}, Int); interp=_native_interp())
        @test invoke(bc_early_return, comp_ret.ci, [10, 20], 1) == bc_early_return([10, 20], 1)

        ir_ta, _ = code_ircode_unchecked(bc_typeassert_throw, (Vector{Int}, Int, Any); interp=_native_interp())
        @test count_boundschecks(ir_ta).bc_prop >= 1
        comp_ta = compile_unchecked(bc_typeassert_throw, (Vector{Int}, Int, Any); interp=_native_interp())
        @test_throws TypeError invoke(bc_typeassert_throw, comp_ta.ci, [10, 20], 1, "not an int")

        # Bug 4: Contract/axiom lookup edges recorded on caller `CodeInstance` -> updating `@axiom` invalidates caller!
        comp_ax = _compile(ax_edge_caller, (Vector{Int},))
        @test invoke(ax_edge_caller, comp_ax.ci, [42, 99]) == 42
        @test comp_ax.ci.max_world == typemax(UInt)
        # Re-evaluating `@axiom ax_edge_callee` in the same file updates `_axiom_for` and invalidates `comp_ax.ci`!
        @eval @axiom ax_edge_callee(v::Vector{Int}) begin
            @requires length(v) >= 2
        end
        @test comp_ax.ci.max_world < Base.get_world_counter()

        # Bug 6: Unknown-eltype `::Vector` element write MUST invalidate `elem_bounds` on `p::Vector{Int}`
        ir_unk, _ = _code_ircode(write_unknown_vec_eltype!, (Vector, Vector{Float64}, Vector{Int}))
        @test count_boundschecks(ir_unk).bc_true >= 1

        # Bug 7: Stale `ok == false` guard MUST NOT be pruned even when current state proves `checkbounds`
        ir_sg, _ = code_ircode_unchecked(stale_guard_after_write!, (Vector{Float64}, Vector{Int}); interp=_native_interp())
        @test any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_sg.stmts.stmt)
        comp_sg = compile_unchecked(stale_guard_after_write!, (Vector{Float64}, Vector{Int}); interp=_native_interp())
        @test_throws BoundsError invoke(stale_guard_after_write!, comp_sg.ci, [1.0, 2.0], [99])

        # Bug 8: Stale-ref write inside a loop after reallocation MUST invalidate `elem_bounds` on `p::Vector{Int}`
        comp_srl = _compile(stale_ref_loop_write!, (Vector{Float64}, Vector{Int}, Vector{Int}))
        @test count_boundschecks(comp_srl.src).bc_true >= 1
        _mk_aliased() = (m = Memory{Int}(undef, 2); m .= 1; (Base.wrap(Array, m, (2,)), Base.wrap(Array, m, (2,))))
        @test_throws BoundsError invoke(stale_ref_loop_write!, comp_srl.ci, [1.0, 2.0], _mk_aliased()...)

        # Re-audit A: `_VERIFY_MEMO` must not collide `Act{Int}` with `Act{String}`
        comp_ma = _compile(memo_callable_both, (Vector{Int},))
        @test count_boundschecks(comp_ma.src).bc_true >= 1
        @test_throws BoundsError invoke(memo_callable_both, comp_ma.ci, [7, 8, 9])

        # Re-audit B: `@atomic` `:invoke_modify` self-recursion must refuse handoff and throw BoundsError
        comp_asr = _compile(call_atomic_self_rec, (Vector{Int},))
        @test !any(st -> Meta.isexpr(st, :invoke) && st.args[1] isa Core.CodeInstance &&
                         st.args[1].owner isa UncheckedContractCacheOwner, comp_asr.src.code)
        @test_throws BoundsError invoke(call_atomic_self_rec, comp_asr.ci, [1, 2, 3])

        # Re-audit C: growing-type polymorphic recursion must compile quickly and produce exact result
        t_poly = @elapsed begin
            comp_poly = _compile(call_poly_rec, (Vector{Int},))
            @test invoke(call_poly_rec, comp_poly.ci, [1, 2, 3]) == 6
        end
        @test t_poly < 5.0

        # Re-audit D: redefining `const` inside `@requires`/`@ensures` must invalidate caller & unchecked CI
        comp_pkA = _compile(pred_k_callA, (Vector{Int},))
        unchk_pk = only([st.args[1] for st in comp_pkA.src.code
                         if Meta.isexpr(st, :invoke) && st.args[1] isa Core.CodeInstance &&
                            st.args[1].owner isa UncheckedContractCacheOwner])
        @test comp_pkA.ci.max_world == typemax(UInt)
        @test unchk_pk.max_world == typemax(UInt)
        @eval const _PRED_K_REQ = 0
        @test comp_pkA.ci.max_world < Base.get_world_counter()
        @test unchk_pk.max_world < Base.get_world_counter()
        comp_pkB = Base.invokelatest(_compile, pred_k_callB, (Vector{Int},))
        @test !any(st -> Meta.isexpr(st, :invoke) && st.args[1] === unchk_pk, comp_pkB.src.code)
        @test_throws BoundsError Base.invokelatest(invoke, pred_k_callB, comp_pkB.ci, [1, 2, 3])

        comp_pke = _compile(pred_k_use_ax, (Vector{Int},))
        @test comp_pke.ci.max_world == typemax(UInt)
        @eval const _PRED_K_ENS = 0
        @test comp_pke.ci.max_world < Base.get_world_counter()
        comp_pke2 = Base.invokelatest(_compile, pred_k_use_ax, (Vector{Int},))
        @test comp_pke2.ci !== comp_pke.ci
        @test_throws BoundsError Base.invokelatest(invoke, pred_k_use_ax, comp_pke2.ci, [7])

        # Re-audit E: concurrent multi-threaded native compilation must not corrupt verifier caches
        mt_fns = Function[]
        for k in 1:24
            g = Symbol(:_mt_keeplen_, k)
            f = Symbol(:_mt_caller_, k)
            @eval @noinline $g(v::Vector{Int}, x::Int) = (push!(v, x); pop!(v); nothing)
            @eval @contract $g(v::Vector{Int}, x::Int) begin
                @modifies v
                @ensures length(v) == @old(length(v))
            end
            @eval $f(v::Vector{Int}) = (isempty(v) && return 0; $g(v, $k); return v[1])
            push!(mt_fns, getfield(@__MODULE__, f))
        end
        mt_ok = Threads.Atomic{Int}(0)
        Threads.@threads :dynamic for k in 1:length(mt_fns)
            mt_interp = _native_interp(; codegen=IdDict{Core.CodeInstance, Core.CodeInfo}())
            c = Base.invokelatest(_compile, mt_fns[k], (Vector{Int},); interp=mt_interp)
            Base.invokelatest(invoke, mt_fns[k], c.ci, [k]) == k && Threads.atomic_add!(mt_ok, 1)
        end
        @test mt_ok[] == length(mt_fns)

        # Re-audit F: contradictory difference/interval bounds must not StackOverflowError
        comp_cyc = _compile(diff_interval_cycle, (Vector{Int}, Vector{Int}, Vector{Int}, Int))
        @test invoke(diff_interval_cycle, comp_cyc.ci, [10, 20], [1, 2], [1], 2) == (10, 2)
        @test_throws ArgumentError invoke(diff_interval_cycle, comp_cyc.ci, [10], [1, 2], [1], 5)

        # Audit #3 regressions (all 10 Claude findings)
        # #2: `contract_of` in an older world predating `contracts.jl` must return `nothing`, not throw
        @test contract_of(which(Base.length, (Vector{Int},)); world=UInt(1)) === nothing

        # #3: Predicate returning a `PhiNode` defined in another block must NOT drop true paths
        comp_phi = _compile(phi_cross_bb_caller, (Vector{Int}, Int, Bool))
        @test count_boundschecks(comp_phi.src).bc_true >= 1
        @test_throws BoundsError invoke(phi_cross_bb_caller, comp_phi.ci, [1, 2], 7, true)

        # #4: Throwing contracted call inside `@requires` must NOT allow unchecked handoff
        comp_tr = _compile(throwing_req_caller, (Vector{Int}, Int))
        @test !any(st -> Meta.isexpr(st, :invoke) && st.args[1] isa Core.CodeInstance &&
                         st.args[1].owner isa UncheckedContractCacheOwner, comp_tr.src.code)
        @test_throws BoundsError invoke(throwing_req_caller, comp_tr.ci, [1, 2], 100_000)

        # #5: UncheckedContractCacheOwner isolates different parent cache owners
        interp_iso1 = Compiler.NativeInterpreter(;
            inf_params = Compiler.InferenceParams(; cache_owner=:_iso_owner_1),
            opt_params = Compiler.OptimizationParams(; contracts_pass=true))
        interp_iso2 = Compiler.NativeInterpreter(;
            inf_params = Compiler.InferenceParams(; cache_owner=:_iso_owner_2),
            opt_params = Compiler.OptimizationParams(; contracts_pass=true))
        c_iso1 = compile_unchecked(checked_inc, (Int,); interp=interp_iso1)
        c_iso2 = compile_unchecked(checked_inc, (Int,); interp=interp_iso2)
        @test c_iso1.ci.owner !== c_iso2.ci.owner
        @test c_iso1.ci.owner.parent_owner === :_iso_owner_1
        @test c_iso2.ci.owner.parent_owner === :_iso_owner_2

        # #6: Callable-struct `@requires 1 <= i <= length(v)` must NOT shift args onto `x[j]`
        ir_calloff, _ = code_ircode_unchecked(_CallableReqOff(), (Vector{Int}, Vector{Int}, Int, Int); interp=_native_interp())
        @test count_boundschecks(ir_calloff).bc_true >= 1

        # #7: `@ensures p -> checkbounds(Bool, x, p)` must not throw FieldError (`eb.desc`)
        comp_ecb = _compile(ens_checkbounds_use, (Vector{Float64},))
        @test invoke(ens_checkbounds_use, comp_ecb.ci, [42.0]) == 42.0

        # #8 (B2 & B3): Transitive invalidation through inlined callees' axioms & helper functions
        comp_tb = _compile(_trans_inv_callerB, (Vector{Int},))
        @test comp_tb.ci.max_world == typemax(UInt)
        @eval _trans_inv_lo() = 0
        @test comp_tb.ci.max_world < Base.get_world_counter()
        comp_tb2 = Base.invokelatest(_compile, _trans_inv_callerB, (Vector{Int},))
        @test_throws BoundsError Base.invokelatest(invoke, _trans_inv_callerB, comp_tb2.ci, Int[])

        comp_tc = _compile(_trans_inv_callerC, (Vector{Int},))
        @test comp_tc.ci.max_world == typemax(UInt)
        @eval @axiom _trans_inv_innerC(x::Vector{Int}) begin
            @ensures r -> 0 <= r <= length(x)
        end
        @test comp_tc.ci.max_world < Base.get_world_counter()
        comp_tc2 = Base.invokelatest(_compile, _trans_inv_callerC, (Vector{Int},))
        @test_throws BoundsError Base.invokelatest(invoke, _trans_inv_callerC, comp_tc2.ci, Int[])

        # #9: Self-referential `@axiom g(x) @ensures r -> r == g(x)` must not StackOverflowError or hang
        comp_sref = _compile(self_ref_ax_caller, (Int,))
        @test invoke(self_ref_ax_caller, comp_sref.ci, 3) == 4

        # #1 & #10: Interpolated `Module` in `@contract` clause must not error (`Base.copy_exprs`)
        @test_verified interp_mod_fn(Vector{Int})

        # Memoization: depth-8 diamond (`4^7 = 16,384` naive paths) verifies cleanly and fast (< 2s)
        t_memo = @elapsed begin
            @test_verified memo_lvl7(Vector{Int}, Int)
        end
        @test t_memo < 2.0

        # Permanent differential oracle: Plain Julia vs Native `ContractsPass`
        # MUST return the exact same value or throw the exact same exception type!
        diff_cases = Any[
            (safe_perm_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [2, 1])),
            (safe_perm_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [2, 99])),
            (guarded_perm_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [2, 1])),
            (guarded_perm_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [0, 1])),
            (proved_gather_caller!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [2, 1])),
            (proved_gather_caller!, (Vector{Float64}, Vector{Float64}, Vector{Int}), ([0.0, 0.0], [10.0, 20.0], [1, 5])),
            (proved_sum_via_checked_get, (Vector{Float64},), ([1.5, 2.5, 3.0],)),
            (proved_sum_via_checked_get, (Vector{Float64},), (Float64[],)),
            (proved_sum_inline_get, (Vector{Int},), ([1, 2, 3, 4],)),
            (unproved_get_caller, (Vector{Float64}, Int), ([10.0, 20.0], 2)),
            (unproved_get_caller, (Vector{Float64}, Int), ([10.0, 20.0], 5)),
            (proved_inc_caller, (Int,), (5,)),
            (proved_inc_caller, (Int,), (0,)),
            (unproved_inc_caller, (Int,), (5,)),
            (unproved_inc_caller, (Int,), (0,)),
            (call_rec_oob_walk, (Vector{Int},), ([1, 2, 3],)),
            (call_rec_oob_walk, (Vector{Int},), (Int[],)),
            (call_mut_rec, (Vector{Int},), ([1, 2, 3, 4],)),
            (bc_escaping_val, (Vector{Int}, Int), ([10, 20], 1)),
            (bc_escaping_val, (Vector{Int}, Int), ([10, 20], 5)),
            (bc_early_return, (Vector{Int}, Int), ([10, 20], 1)),
            (bc_early_return, (Vector{Int}, Int), ([10, 20], 5)),
            (bc_typeassert_throw, (Vector{Int}, Int, Any), ([10, 20], 1, 5)),
            (bc_typeassert_throw, (Vector{Int}, Int, Any), ([10, 20], 1, "bad")),
            (raw_push_pop!, (Vector{Int}, Int), ([1, 2], 9)),
        ]
        for (fn, tt, args) in diff_cases
            comp = _compile(fn, tt)
            a1 = deepcopy(args)
            a2 = deepcopy(args)
            @test _run_outcome(fn, a1...) == _run_ci_outcome(fn, comp.ci, a2...)
        end
    end

end
