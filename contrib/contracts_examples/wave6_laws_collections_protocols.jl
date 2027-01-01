# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 6B Formalization Suite: Multi-Function Relational & Protocol Laws across
# Base Collections, Equality/Hashing/Sorting, Iterators, Strings & IO
#
# Expresses all laws as plain named helper functions paired with out-of-line
# `@contract` / `@axiom` declarations using strictly:
#   `@contract`, `@axiom`, `@requires`, `@ensures`, `@modifies`, `@old`, `disjoint`
# (no `@law` macro).
#
# Covers:
#   1. Static Stage-1 modular verification (`verify(...)`) of container state-machine
#      length/safety/framing laws (`@old`, `@modifies`, `disjoint`) + `ContractsPass`
#      zero-`@inbounds` `@boundscheck` folding and dual-CodeInstance handoff.
#   2. Container state-machine, Dict/Set protocol & set algebra relational laws across
#      `Vector`, `BitVector`, `Set`, `BitSet`, `Dict`, `IdDict`, `WeakKeyDict`,
#      `ImmutableDict`, `NamedTuple`, `Tuple`, `AbstractRange`, `KeySet`.
#   3. Equality, ordering, hashing & sorting composition laws across mixed numeric,
#      string, container, range, and AST types.
#   4. Iterator, String (`String`/`SubString`/`GenericString`/`StringView`/`LazyString`/
#      `AnnotatedString`), and IO (`IOBuffer`/`PipeBuffer`/`SecretBuffer`/shell/repr)
#      homomorphism & roundtrip laws.
#   5. Live-verified Wave 6B regression probes for 10 newly discovered public-API bugs.
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_collections_protocols.jl

using Test
using Test: GenericString
using InteractiveUtils: @activate

include(joinpath(@__DIR__, "..", "..", "Compiler", "test", "setup_Compiler.jl"))

if !isdefined(Base.Experimental, :Contracts)
    Base.include(Base.Experimental, joinpath(@__DIR__, "..", "..", "base", "contracts.jl"))
end
using Base.Experimental.Contracts
using .Compiler.ContractsPass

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
# Part 1: Static Stage-1 Container State-Machine & Framing Laws
#         (`@axiom`, `@contract`, `@modifies`, `@old`, `Contracts.disjoint`)
# ============================================================================

# Primitive container transitions with modular `@old` + `@modifies` specifications
@noinline function vec_push!(v::Vector{Int}, x::Int)
    push!(v, x)
    return nothing
end
@contract vec_push!(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v)) + 1
    @ensures !isempty(v)
end

@noinline function vec_pop!(v::Vector{Int})
    return pop!(v)
end
@axiom vec_pop!(v::Vector{Int}) begin
    @requires !isempty(v)
    @modifies v
    @ensures length(v) == @old(length(v)) - 1
end

@noinline function vec_pushfirst!(v::Vector{Int}, x::Int)
    pushfirst!(v, x)
    return nothing
end
@axiom vec_pushfirst!(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v)) + 1
    @ensures !isempty(v)
end

@noinline function vec_popfirst!(v::Vector{Int})
    return popfirst!(v)
end
@axiom vec_popfirst!(v::Vector{Int}) begin
    @requires !isempty(v)
    @modifies v
    @ensures length(v) == @old(length(v)) - 1
end

@noinline function vec_insert!(v::Vector{Int}, i::Int, x::Int)
    insert!(v, i, x)
    return nothing
end
@axiom vec_insert!(v::Vector{Int}, i::Int, x::Int) begin
    @requires 1 <= i <= length(v) + 1
    @modifies v
    @ensures length(v) == @old(length(v)) + 1
    @ensures !isempty(v)
end

@noinline function vec_deleteat!(v::Vector{Int}, i::Int)
    deleteat!(v, i)
    return nothing
end
@axiom vec_deleteat!(v::Vector{Int}, i::Int) begin
    @requires 1 <= i <= length(v)
    @modifies v
    @ensures length(v) == @old(length(v)) - 1
end

@noinline function vec_empty!(v::Vector{Int})
    empty!(v)
    return nothing
end
@axiom vec_empty!(v::Vector{Int}) begin
    @modifies v
    @ensures length(v) == 0
    @ensures isempty(v)
end

@noinline function vec_resize!(v::Vector{Int}, n::Int)
    resize!(v, n)
    return nothing
end
@axiom vec_resize!(v::Vector{Int}, n::Int) begin
    @requires n >= 0
    @modifies v
    @ensures length(v) == n
end

# Plain named relational protocol laws with out-of-line `@contract`
function law_push_pop_length(v::Vector{Int}, x::Int)
    vec_push!(v, x)
    return vec_pop!(v)
end
@contract law_push_pop_length(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function law_push2_pop2_length(v::Vector{Int}, x::Int, y::Int)
    vec_push!(v, x)
    vec_push!(v, y)
    a = vec_pop!(v)
    b = vec_pop!(v)
    return a + b
end
@contract law_push2_pop2_length(v::Vector{Int}, x::Int, y::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function law_pushfirst_popfirst_length(v::Vector{Int}, x::Int)
    vec_pushfirst!(v, x)
    return vec_popfirst!(v)
end
@contract law_pushfirst_popfirst_length(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v))
end

function law_insert_deleteat_length(v::Vector{Int}, i::Int, x::Int)
    vec_insert!(v, i, x)
    vec_deleteat!(v, i)
    return nothing
end
@contract law_insert_deleteat_length(v::Vector{Int}, i::Int, x::Int) begin
    @requires 1 <= i <= length(v) + 1
    @modifies v
    @ensures length(v) == @old(length(v))
end

function law_push_then_empty(v::Vector{Int}, x::Int)
    vec_push!(v, x)
    vec_empty!(v)
    return nothing
end
@contract law_push_then_empty(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == 0
    @ensures isempty(v)
end

function law_resize_then_pop(v::Vector{Int}, n::Int)
    vec_resize!(v, n)
    return vec_pop!(v)
end
@contract law_resize_then_pop(v::Vector{Int}, n::Int) begin
    @requires n >= 1
    @modifies v
    @ensures length(v) == n - 1
end

function law_disjoint_stacks_framing(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    vec_push!(v, x)
    vec_push!(w, y)
    return vec_pop!(v)
end
@contract law_disjoint_stacks_framing(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int) begin
    @requires disjoint(v, w)
    @modifies v, w
    @ensures length(v) == @old(length(v))
    @ensures length(w) == @old(length(w)) + 1
end

function law_disjoint_deque_interleaved(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    vec_pushfirst!(v, x)
    vec_push!(w, y)
    a = vec_popfirst!(v)
    b = vec_pop!(w)
    return a + b
end
@contract law_disjoint_deque_interleaved(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int) begin
    @requires disjoint(v, w)
    @modifies v, w
    @ensures length(v) == @old(length(v))
    @ensures length(w) == @old(length(w))
end

# Negative soundness tests (MUST fail verification)
function law_unframed_aliased_pop(v::Vector{Int}, w::Vector{Int}, x::Int, y::Int)
    vec_push!(v, x)
    vec_push!(w, y)
    return vec_pop!(v)
end

function law_overpop_unsafe(v::Vector{Int}, x::Int)
    vec_push!(v, x)
    vec_pop!(v)
    return vec_pop!(v)
end

function law_bogus_modifies!(v::Vector{Int}, w::Vector{Int}, x::Int)
    vec_push!(w, x)
    return nothing
end
@contract law_bogus_modifies!(v::Vector{Int}, w::Vector{Int}, x::Int) begin
    @modifies v
end

# Zero-`@inbounds` ContractsPass kernels (permute-gather & issorted check)
function wave6_apply_perm!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int})
    for i in eachindex(dst, perm)
        dst[i] = src[perm[i]]
    end
    return dst
end
@contract wave6_apply_perm!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, src, perm)
end

function wave6_guarded_apply_perm!(dst::Vector{Float64}, src::Vector{Float64}, perm::Vector{Int})
    checkbounds(Bool, src, perm) || throw(BoundsError(src, perm))
    return wave6_apply_perm!(dst, src, perm)
end

function wave6_apply_perm_int!(dst::Vector{Int}, src::Vector{Int}, perm::Vector{Int})
    for i in eachindex(dst, perm)
        dst[i] = src[perm[i]]
    end
    return dst
end
@contract wave6_apply_perm_int!(dst::Vector{Int}, src::Vector{Int}, perm::Vector{Int}) begin
    @requires checkbounds(Bool, src, perm)
    @requires !Base.mightalias(dst, perm)
end

function wave6_check_sorted(v::Vector{Int})
    n = length(v)
    n <= 1 && return true
    prev = v[1]
    for i in 2:n
        cur = v[i]
        cur < prev && return false
        prev = cur
    end
    return true
end

# ============================================================================
# Part 2: Plain Named Relational Law Helpers + Out-of-Line `@contract`
#         (Collections, Set Algebra, Equality/Hashing/Sorting, Iterators, Strings, IO)
# ============================================================================

# --- 2A. Container State-Machine Laws ---
function law_lifo_roundtrip(v::AbstractVector, x)
    snap = copy(v)
    push!(v, x)
    got = pop!(v)
    return isequal(got, x) && isequal(v, snap)
end
@contract law_lifo_roundtrip(v::AbstractVector, x) begin
    @ensures r -> r === true
end

function law_fifo_roundtrip(v::AbstractVector, x)
    snap = copy(v)
    pushfirst!(v, x)
    got = popfirst!(v)
    return isequal(got, x) && isequal(v, snap)
end
@contract law_fifo_roundtrip(v::AbstractVector, x) begin
    @ensures r -> r === true
end

function law_insert_deleteat_inverse(v::AbstractVector, i::Int, x)
    snap = copy(v)
    insert!(v, i, x)
    val_at_i = v[i]
    deleteat!(v, i)
    return isequal(val_at_i, x) && isequal(v, snap)
end
@contract law_insert_deleteat_inverse(v::AbstractVector, i::Int, x) begin
    @requires 1 <= i <= length(v) + 1
    @ensures r -> r === true
end

function law_splice_equivalence(v::AbstractVector, r::UnitRange{Int}, repl::AbstractVector)
    orig = copy(v)
    removed = splice!(v, r, repl)
    expected = vcat(orig[1:first(r)-1], repl, orig[last(r)+1:end])
    return isequal(removed, orig[r]) && isequal(v, expected)
end
@contract law_splice_equivalence(v::AbstractVector, r::UnitRange{Int}, repl::AbstractVector) begin
    @requires 1 <= first(r) && last(r) <= length(v)
    @requires !Base.mightalias(v, repl)
    @ensures ok -> ok === true
end

function law_append_prepend_empty(v::AbstractVector, xs::AbstractVector)
    orig = copy(v)
    n0 = length(orig)
    m = length(xs)
    append!(v, xs)
    ok1 = (length(v) == n0 + m) && (v == vcat(orig, xs))
    resize!(v, n0)
    ok2 = (v == orig)
    prepend!(v, xs)
    ok3 = (length(v) == n0 + m) && (v == vcat(xs, orig))
    sizehint!(v, n0 + 2m)
    ok4 = (length(v) == n0 + m)
    empty!(v)
    ok5 = isempty(v) && (length(v) == 0)
    return ok1 && ok2 && ok3 && ok4 && ok5
end
@contract law_append_prepend_empty(v::AbstractVector, xs::AbstractVector) begin
    @requires !Base.mightalias(v, xs)
    @ensures ok -> ok === true
end

function law_dict_crud_protocol(d::AbstractDict, k, v1, v2)
    n0 = length(d)
    had = haskey(d, k)
    d[k] = v1
    ok1 = haskey(d, k) && isequal(d[k], v1) && isequal(get(d, k, nothing), v1)
    ok2 = isequal(get!(d, k, v2), v1) && isequal(d[k], v1)
    d[k] = v2
    ok3 = isequal(d[k], v2)
    popped = pop!(d, k)
    ok4 = isequal(popped, v2) && !haskey(d, k) && isequal(get(d, k, :sentinel), :sentinel)
    ok5 = isequal(get!(d, k, v1), v1) && haskey(d, k)
    delete!(d, k)
    ok6 = !haskey(d, k) && (length(d) == (had ? n0 - 1 : n0))
    return ok1 && ok2 && ok3 && ok4 && ok5 && ok6
end
@contract law_dict_crud_protocol(d::AbstractDict, k, v1, v2) begin
    @ensures ok -> ok === true
end

function law_dict_merge_consistency(d1::AbstractDict, d2::AbstractDict, f)
    m_nonmut = merge(d1, d2)
    m_mut = merge!(copy(d1), d2)
    ok1 = isequal(m_nonmut, m_mut)
    mw_nonmut = mergewith(f, d1, d2)
    mw_mut = mergewith!(f, copy(d1), d2)
    ok2 = isequal(mw_nonmut, mw_mut)
    ok3 = all(k -> haskey(m_nonmut, k), keys(d1)) && all(k -> haskey(m_nonmut, k), keys(d2))
    return ok1 && ok2 && ok3
end
@contract law_dict_merge_consistency(d1::AbstractDict, d2::AbstractDict, f) begin
    @ensures ok -> ok === true
end

function law_set_algebra_parity(a::AbstractSet, b)
    # Non-mutating vs mutating parity + algebraic identities
    ok_disj = (isdisjoint(a, b) == isdisjoint(b, a)) &&
              (isdisjoint(a, b) == isempty(intersect(a, b)))
    ok_eq = (issetequal(a, b) == issetequal(b, a)) &&
            (issetequal(a, b) == (issubset(a, b) && issubset(b, a)))
    ok_mut = true
    for (op, op!) in ((union, union!), (intersect, intersect!), (setdiff, setdiff!), (symdiff, symdiff!))
        r1 = op(a, b)
        r2 = op!(copy(a), b)
        ok_mut &= issetequal(r1, r2) && (length(r1) == length(r2))
    end
    # Symdiff == union(setdiff(a, b), setdiff(b, a))
    sd = symdiff(a, b)
    sd_def = union(setdiff(a, b), setdiff(b, a))
    ok_sym = issetequal(sd, sd_def)
    return ok_disj && ok_eq && ok_mut && ok_sym
end
@contract law_set_algebra_parity(a::AbstractSet, b) begin
    @ensures ok -> ok === true
end

# --- 2B. Equality, Ordering, Hashing & Sorting Laws ---
function law_hash_isequal_consistency(a, b)
    ie_ab = isequal(a, b)
    ie_ba = isequal(b, a)
    eq_ab = (a == b)
    eq_ba = (b == a)
    ok_sym = (ie_ab === ie_ba) && isequal(eq_ab, eq_ba)
    ok_hash = !ie_ab || (hash(a) == hash(b))
    return ok_sym && ok_hash
end
@contract law_hash_isequal_consistency(a, b) begin
    @ensures ok -> ok === true
end

function law_total_order_trichotomy(a, b)
    il_ab = isless(a, b)
    il_ba = isless(b, a)
    ie = isequal(a, b)
    c_ab = cmp(a, b)
    c_ba = cmp(b, a)
    ok_anti = !(il_ab && il_ba)
    ok_trich = (il_ab ? (!il_ba && !ie) : (il_ba ? !ie : ie))
    ok_cmp = (c_ab == -c_ba) && ((c_ab < 0) == il_ab) && ((c_ab > 0) == il_ba) && ((c_ab == 0) == ie)
    return ok_anti && ok_trich && ok_cmp
end
@contract law_total_order_trichotomy(a, b) begin
    @ensures ok -> ok === true
end

function law_sort_sortperm_composition(v::AbstractVector, rev::Bool)
    s = sort(v; rev)
    s_mut = sort!(copy(v); rev)
    p = sortperm(v; rev)
    ok1 = isequal(s, s_mut) && issorted(s; rev)
    ok2 = isperm(p) && (invperm(invperm(p)) == p)
    ok3 = isequal(v[p], s)
    vc = copy(v)
    permute!(vc, copy(p))
    ok4 = isequal(vc, s)
    invpermute!(vc, copy(p))
    ok5 = isequal(vc, v)
    return ok1 && ok2 && ok3 && ok4 && ok5
end
@contract law_sort_sortperm_composition(v::AbstractVector, rev::Bool) begin
    @ensures ok -> ok === true
end

function law_partialsort_searchsorted_reverse(v::AbstractVector, k, rev::Bool)
    s = sort(v; rev)
    ps = partialsort(v, k; rev)
    pp = partialsortperm(v, k; rev)
    ok_ps = isequal(ps, s[k]) && isequal(v[pp], s[k])
    ok_ss = true
    for x in unique(v)
        sf = searchsortedfirst(s, x; rev)
        sl = searchsortedlast(s, x; rev)
        sr = searchsorted(s, x; rev)
        ok_ss &= (sr == sf:sl) && (insorted(x, s; rev) == !isempty(sr))
    end
    ok_rev = isequal(reverse(reverse(v)), v) && isequal(reverse!(copy(v)), reverse(v))
    return ok_ps && ok_ss && ok_rev
end
@contract law_partialsort_searchsorted_reverse(v::AbstractVector, k, rev::Bool) begin
    @requires !isempty(v)
    @ensures ok -> ok === true
end

# --- 2C. Iterator, String & IO Homomorphism / Roundtrip Laws ---
function law_iterator_collect_homomorphism(itr)
    c = collect(itr)
    ok_empty = (isempty(itr) == isempty(c))
    sz = Base.IteratorSize(itr)
    ok_len = if sz isa Base.HasLength
        length(itr) == length(c)
    elseif sz isa Base.HasShape
        length(itr) == length(c) && size(itr) == size(c)
    else
        true
    end
    et = eltype(itr)
    ok_eltype = all(x -> x isa et, c)
    ok_ends = if !isempty(c)
        isequal(first(itr), first(c))
    else
        true
    end
    return ok_empty && ok_len && ok_eltype && ok_ends
end
@contract law_iterator_collect_homomorphism(itr) begin
    @ensures ok -> ok === true
end

function law_string_split_join_and_escape(s::AbstractString, delim)
    parts = split(s, delim; keepempty=true)
    ok_sj = (join(parts, delim) == s)
    ok_esc = (unescape_string(escape_string(s)) == s)
    ok_esc_ascii = (unescape_string(escape_string(s; ascii=true)) == s)
    ok_tc16 = (transcode(String, transcode(UInt16, String(s))) == String(s))
    ok_tc32 = (transcode(String, transcode(UInt32, String(s))) == String(s))
    return ok_sj && ok_esc && ok_esc_ascii && ok_tc16 && ok_tc32
end
@contract law_string_split_join_and_escape(s::AbstractString, delim) begin
    @ensures ok -> ok === true
end

function law_string_prefix_suffix_search(s::AbstractString, pat::AbstractString)
    sw = startswith(s, pat)
    cp = chopprefix(s, pat)
    ew = endswith(s, pat)
    cs = chopsuffix(s, pat)
    ok_pre = sw ? (pat * cp == s) : (cp == s)
    ok_suf = ew ? (cs * pat == s) : (cs == s)
    ff = findfirst(pat, s)
    fl = findlast(pat, s)
    fa = findall(pat, s)
    oc = occursin(pat, s)
    ok_find = (oc == (ff !== nothing)) &&
              ((ff === nothing) == (fl === nothing)) &&
              ((ff === nothing) == isempty(fa)) &&
              (isempty(fa) || ff == first(fa))
    return ok_pre && ok_suf && ok_find
end
@contract law_string_prefix_suffix_search(s::AbstractString, pat::AbstractString) begin
    @ensures ok -> ok === true
end

function law_string_representation_parity(s::String)
    sub = isempty(s) ? SubString("XY", 2, 1) :
          SubString("X" * s * "Y", 2, prevind("X" * s * "Y", ncodeunits("X" * s * "Y")))
    gs = GenericString(s)
    sv = StringView(Vector{UInt8}(s))
    ok = true
    for w in (sub, gs, sv)
        ok &= (w == s) && (s == w) && isequal(w, s) && (hash(w) == hash(s)) && (cmp(w, s) == 0)
        ok &= (strip(w) == strip(s)) && (lstrip(w) == lstrip(s)) && (rstrip(w) == rstrip(s))
        ok &= (chomp(w) == chomp(s)) && (chop(w) == chop(s)) && (reverse(w) == reverse(s))
        ok &= (uppercase(w) == uppercase(s)) && (lowercase(w) == lowercase(s))
        ok &= (split(w) == split(s)) && (replace(w, "a" => "Z") == replace(s, "a" => "Z"))
    end
    return ok
end
@contract law_string_representation_parity(s::String) begin
    @ensures ok -> ok === true
end

function law_iobuffer_state_machine(payload::String, append_mode::Bool)
    io = IOBuffer(; append=append_mode)
    n = write(io, payload)
    ok_w = (n == ncodeunits(payload))
    if !append_mode
        seekstart(io)
    end
    ok_init = (position(io) == 0) && (bytesavailable(io) == n) && (eof(io) == (n == 0))
    # mark / peek / read / reset / unmark roundtrip
    mark(io)
    ok_mk = ismarked(io)
    ok_peek = if n > 0
        p = peek(io)
        b = read(io, UInt8)
        (p == b) && (position(io) == 1) && (bytesavailable(io) == n - 1)
    else
        true
    end
    ok_reset = (reset(io) == 0) && (position(io) == 0) && !ismarked(io)
    mark(io)
    ok_unmark = unmark(io) && !ismarked(io)
    # copy preserves remaining bytes & position
    io2 = copy(io)
    ok_copy = (position(io2) == position(io)) && (bytesavailable(io2) == bytesavailable(io)) &&
              (read(io2) == Vector{UInt8}(payload))
    # seekend / skip / truncate / take!
    seekend(io)
    ok_end = eof(io) && (position(io) == n) && (bytesavailable(io) == 0)
    if n >= 2
        skip(io, -2)
        ok_skip = (position(io) == n - 2) && (bytesavailable(io) == 2)
    else
        ok_skip = true
    end
    half = div(n, 2)
    truncate(io, half)
    ok_trunc = (String(take!(io)) == String(Vector{UInt8}(payload)[1:half])) &&
               (position(io) == 0) && (bytesavailable(io) == 0) && eof(io)
    return ok_w && ok_init && ok_mk && ok_peek && ok_reset && ok_unmark &&
           ok_copy && ok_end && ok_skip && ok_trunc
end
@contract law_iobuffer_state_machine(payload::String, append_mode::Bool) begin
    @ensures ok -> ok === true
end

function law_shell_escape_roundtrip(args::Vector{String})
    s1 = Base.shell_escape(args...)
    s2 = Base.shell_escape_posixly(args...)
    return (Base.shell_split(s1) == args) && (Base.shell_split(s2) == args)
end
@contract law_shell_escape_roundtrip(args::Vector{String}) begin
    @ensures ok -> ok === true
end

# ============================================================================
# Test Suite Execution
# ============================================================================

@testset "Wave 6B: Multi-Function Relational & Protocol Laws" begin

    @testset "1. Static Stage-1 Modular Verification (`@old`, `@modifies`, `disjoint`) & ContractsPass" begin
        # 1a. Modular state-machine sequence laws proved statically
        for (fn, tt) in [
            (vec_push!,                      (Vector{Int}, Int)),
            (law_push_pop_length,            (Vector{Int}, Int)),
            (law_push2_pop2_length,          (Vector{Int}, Int, Int)),
            (law_pushfirst_popfirst_length,  (Vector{Int}, Int)),
            (law_insert_deleteat_length,     (Vector{Int}, Int, Int)),
            (law_push_then_empty,            (Vector{Int}, Int)),
            (law_resize_then_pop,            (Vector{Int}, Int)),
            (law_disjoint_stacks_framing,    (Vector{Int}, Vector{Int}, Int, Int)),
            (law_disjoint_deque_interleaved, (Vector{Int}, Vector{Int}, Int, Int)),
        ]
            rep = verify(fn, tt)
            @test !isempty(rep.obligations)
            @test all(o -> o.status === :proved, rep.obligations)
        end

        # 1b. Negative soundness checks: unframed aliasing, over-popping, bogus @modifies MUST fail
        r_unframed = verify(law_unframed_aliased_pop, (Vector{Int}, Vector{Int}, Int, Int))
        @test any(o -> o.kind === :callee_requires && o.status !== :proved, r_unframed.obligations)

        r_overpop = verify(law_overpop_unsafe, (Vector{Int}, Int))
        @test count(o -> o.kind === :callee_requires && o.status === :proved, r_overpop.obligations) == 1
        @test count(o -> o.kind === :callee_requires && o.status !== :proved, r_overpop.obligations) == 1

        r_bogus = verify(law_bogus_modifies!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :modifies && o.status === :failed, r_bogus.obligations)

        # 1c. ContractsPass zero-`@inbounds` `@boundscheck` folding & dual-CodeInstance handoff
        tt_f = (Vector{Float64}, Vector{Float64}, Vector{Int})
        ir_unchk, _ = code_ircode_unchecked(wave6_apply_perm!, tt_f)
        c_unchk = count_boundschecks(ir_unchk)
        if CHECK_BOUNDS_YES
            @test c_unchk.bc_true == 3 && c_unchk.bc_false == 0
        else
            @test c_unchk.bc_true == 0 && c_unchk.bc_false == 3
        end

        interp = ContractVerifyingInterpreter()
        ir_grd, _ = code_ircode_verified(wave6_guarded_apply_perm!, tt_f; interp)
        @test any(t -> t[1] === :wave6_apply_perm! && t[2] isa UncheckedContractCacheOwner,
                  invoked_targets(ir_grd))
        @test interp.stats.dual_entry_handoffs >= 1

        ir_int, _ = code_ircode_unchecked(wave6_apply_perm_int!, (Vector{Int}, Vector{Int}, Vector{Int}))
        c_int = count_boundschecks(ir_int)
        if CHECK_BOUNDS_YES
            @test c_int.bc_true == 3 && c_int.bc_false == 0
        else
            @test c_int.bc_true == 0 && c_int.bc_false == 3
        end

        ir_srt, _ = code_ircode_verified(wave6_check_sorted, (Vector{Int},);
                                         interp=ContractVerifyingInterpreter())
        c_srt = count_boundschecks(ir_srt)
        if CHECK_BOUNDS_YES
            @test c_srt.bc_true == 2 && c_srt.bc_false == 0
        else
            @test c_srt.bc_true == 0 && c_srt.bc_false == 2
        end
    end

    @testset "2. Container State-Machine, Dict/Set Protocol & Set Algebra Laws" begin
        for mk in (() -> Int[], () -> [1, 2, 3, 4], () -> BitVector(), () -> BitVector([true, false, true, false]))
            x = mk() isa BitVector ? true : 99
            @test law_lifo_roundtrip(mk(), x)
            @test law_fifo_roundtrip(mk(), x)
            v = mk()
            for i in (1, length(v) + 1, max(1, div(length(v), 2)))
                @test law_insert_deleteat_inverse(copy(v), i, x)
            end
            if length(v) >= 2
                repl = v isa BitVector ? BitVector([false, true, false]) : [10, 20, 30]
                @test law_splice_equivalence(copy(v), 1:2, repl)
                @test law_splice_equivalence(copy(v), 2:2, repl[1:0])
            end
            xs = v isa BitVector ? BitVector([true, false]) : [7, 8]
            @test law_append_prepend_empty(copy(v), xs)
        end

        # Dict / IdDict / WeakKeyDict CRUD & merge/mergewith consistency
        @test law_dict_crud_protocol(Dict(:a => 1, :b => 2), :c, 10, 20)
        @test law_dict_crud_protocol(Dict(:a => 1, :b => 2), :a, 10, 20)
        @test law_dict_crud_protocol(IdDict(:a => 1, :b => 2), :c, 10, 20)
        s_key = "k_new" * ""
        @test law_dict_crud_protocol(WeakKeyDict("k1" * "" => 1), s_key, 10, 20)
        @test law_dict_merge_consistency(Dict(:a => 1, :b => 2), Dict(:b => 3, :c => 4), +)
        @test law_dict_merge_consistency(WeakKeyDict("a" * "" => 1), WeakKeyDict("a" * "" => 2, "b" * "" => 3), +)
        # Note: `merge`/`mergewith` on `IdDict` violates `law_dict_merge_consistency` (see Bug 11 below)

        # Set algebra parity across well-behaved mixed container pairs
        for (a, b) in Any[
            (Set([1, 2, 3]), Set([2, 3, 4])),
            (Set([1, 2, 3]), BitSet([2, 3, 4])),
            (BitSet([1, 2, 3]), Set([2, 3, 4])),
            (BitSet([1, 2, 3]), BitSet([-5, 2, 100])),
            (BitSet([1, 2, 3]), 2:4),
            (BitSet([1, 2, 3]), 5:-1:2),
            (Set([1, 2, 3]), (2, 3, 4)),
            (Set([1, 2, 3]), [3, 4, 5, 3]),
            (Set([1, 2, 3]), keys(Dict(2 => :x, 3 => :y))),
            (Set(Any[NaN, 1]), Set(Any[NaN, 2])),
            (Set(Any[missing, 1]), Set(Any[missing, 2])),
        ]
            @test law_set_algebra_parity(a, b)
        end
    end

    @testset "3. Equality, Ordering, Hashing & Sorting Composition Laws" begin
        # Mixed-type isequal/hash consistency
        mixed_vals = Any[
            0, 0.0, -0.0, Float16(0.0), Float32(0.0), BigInt(0), BigFloat(0.0), 0//1, false,
            1, 1.0, Float16(1.0), BigInt(1), BigFloat(1.0), 1//1, true, Complex(1, 0), Complex(1.0, 0.0),
            NaN, NaN32, BigFloat(NaN), Inf, -Inf, 1//0, -1//0, missing, nothing, Some(1), Some(1.0),
            "abc", SubString("XabcY", 2, 4), GenericString("abc"), StringView(Vector{UInt8}("abc")), lazy"abc",
            (1, 2), (1.0, 2.0), (a=1, b=2), (a=1.0, b=2.0), 1 => 2, 1.0 => 2.0,
            [1, 2, 3], [1.0, 2.0, 3.0], 1:3, view([0, 1, 2, 3, 4], 2:4), BitVector([false, true]), [0, 1],
            Set([1, 2]), BitSet([1, 2]), Dict(1 => 2), Dict(1.0 => 2.0),
            r"abc", Regex("abc", ""), v"1.2.3", v"1.2.3+0", `echo hi`, :(x + 1),
        ]
        for i in eachindex(mixed_vals), j in i:lastindex(mixed_vals)
            a, b = mixed_vals[i], mixed_vals[j]
            # Skip known BitSet(-0.0) bug covered in Testset 5
            if (a isa BitSet && b isa AbstractSet) || (b isa BitSet && a isa AbstractSet)
                continue
            end
            @test law_hash_isequal_consistency(a, b)
        end

        # Total order trichotomy & cmp/isless agreement (same-type and clean cross-type pairs)
        for vals in Any[
            [-Inf, -1.0, -0.0, 0.0, 1.0, Inf, NaN],
            [BigFloat(-Inf), BigFloat(-1), BigFloat(-0.0), BigFloat(0.0), BigFloat(1), BigFloat(NaN)],
            [-1//0, -1//2, 0//1, 1//2, 1//0],
            ["", "a", "ab", "b", "α", "β"],
            [v"1.0.0-alpha", v"1.0.0", v"1.0.1", v"2.0.0"],
            [(1, 1), (1, 2), (2, 1)],
            [[1], [1, 2], [2]],
        ]
            for a in vals, b in vals
                @test law_total_order_trichotomy(a, b)
            end
        end

        # Sort / sortperm / permute! / invpermute! / partialsort / searchsorted / reverse laws
        for v in Any[
            [3, 1, 4, 1, 5, 9, 2, 6],
            [0.0, -0.0, NaN, -Inf, Inf, 1.0, -1.0, -0.0, 0.0, NaN],
            Union{Int,Missing}[3, missing, 1, 2, missing, 1],
            BitVector([true, false, true, false, true]),
            ["b", "a", "α", "c", "a"],
            Int8[127, -128, 0, -1, 1],
        ]
            for rev in (false, true)
                @test law_sort_sortperm_composition(v, rev)
                @test law_partialsort_searchsorted_reverse(v, 1, rev)
                @test law_partialsort_searchsorted_reverse(v, 1:min(3, length(v)), rev)
                @test law_partialsort_searchsorted_reverse(v, 1:2:length(v), rev)
            end
        end
    end

    @testset "4. Iterator, String & IO Homomorphism / Roundtrip Laws" begin
        # Iterator compositions
        for itr in Any[
            Iterators.take(1:5, 3),
            Iterators.drop(1:5, 2),
            Iterators.drop(Iterators.take(1:10, 6), 2),
            Iterators.take(Iterators.drop(1:10, 2), 4),
            Iterators.partition(1:7, 3),
            Iterators.partition("aαbβc", 2),
            Iterators.flatten((1:2, 1:0, 3:5)),
            Iterators.product(1:2, 3:4),
            Iterators.product(1:2, 1:0),
            zip(1:3, 4:6),
            enumerate("aαb"),
            Iterators.filter(isodd, 1:7),
            Iterators.map(x -> x^2, 1:4),
            Iterators.accumulate(+, 1:5),
            Iterators.accumulate(+, Int[]; init=0),
            Iterators.take(Iterators.cycle(1:3), 7),
            Iterators.repeated(42, 4),
            Iterators.rest(1:5, 3),
            pairs((a=1, b=2, c=3)),
            Iterators.reverse(1:5),
            Iterators.reverse(enumerate(1:4)),
            Iterators.reverse(zip(1:3, 4:6)),
            Iterators.reverse(Iterators.product(1:2, 3:4)),
            Iterators.reverse(Iterators.flatten((1:2, 3:4))),
        ]
            @test law_iterator_collect_homomorphism(itr)
        end
        # Iterators.peel & Stateful protocol
        f, rest_itr = Iterators.peel(1:5)
        @test f == 1 && collect(rest_itr) == [2, 3, 4, 5]
        st = Iterators.Stateful(1:4)
        @test !isempty(st) && peek(st) == 1 && popfirst!(st) == 1 && collect(st) == [2, 3, 4] && isempty(st)

        # String roundtrips, search laws, and representation parity
        for s in ["", "a", "  hello world  ", "a::b::c", "αβγδε", "foo\r\nbar\n", "a\x010\07b\"\\c"]
            @test law_string_split_join_and_escape(s, "::")
            @test law_string_split_join_and_escape(s, "")
            @test law_string_representation_parity(s)
        end
        for (s, pat) in [("", ""), ("abc", ""), ("abc", "a"), ("abc", "c"), ("αβαβ", "αβ"), ("αβαβ", "γ")]
            @test law_string_prefix_suffix_search(s, pat)
            @test law_string_prefix_suffix_search(SubString("Z"*s*"Z", 2, isempty(s) ? 1 : prevind("Z"*s*"Z", ncodeunits("Z"*s*"Z"))), pat)
            @test law_string_prefix_suffix_search(GenericString(s), pat)
            @test law_string_prefix_suffix_search(StringView(Vector{UInt8}(s)), pat)
        end

        # IOBuffer state machine, PipeBuffer, SecretBuffer, shell_escape/shell_split, repr/Meta.parse
        for payload in ["", "a", "hello world\nline2", "αβγδε"]
            @test law_iobuffer_state_machine(payload, false)
            @test law_iobuffer_state_machine(payload, true)
        end
        let pb = PipeBuffer()
            write(pb, "abcdef")
            mark(pb)
            b1 = read(pb, UInt8)
            reset(pb)
            @test read(pb, UInt8) == b1
            @test String(read(pb)) == "bcdef"
        end
        let sb = Base.SecretBuffer("secret")
            @test position(sb) == 0 && bytesavailable(sb) == 6 && !eof(sb)
            @test peek(sb, UInt8) == UInt8('s') && read(sb, UInt8) == UInt8('s')
            sb2 = copy(sb)
            @test read(sb2) == Vector{UInt8}("ecret")
            Base.shred!(sb2)
            Base.shred!(sb)
            @test eof(sb) && isempty(sb)
        end
        for args in [String[], [""], ["a", "b"], ["a b", "c'd", "e\"f", "g\\h"], ["\$HOME", "`id`", "a;b", "a\nb"]]
            @test law_shell_escape_roundtrip(args)
        end
        for x in Any[0.0, -0.0, Inf, NaN, 1//2, -1//0, v"1.2.3-rc.1+4", r"a\"b", (a=1, b=2), BitSet([1, 3])]
            @test isequal(eval(Meta.parse(repr(x))), x)
        end
    end

    @testset "5. Wave 6B Live-Verified Bug Probes (11 newly discovered non-duplicate bugs)" begin
        # Bug 1: splice!(v::Vector, i/r, v) discloses uninitialized heap memory / #undef / BoundsError
        let vs = ["a", "b", "c"]
            @test_throws UndefRefError splice!(vs, 1, vs)
            @test !isassigned(vs, 1)
        end
        let v = [1, 2, 3, 4]
            splice!(v, 2:3, view(v, 1:4))
            @test v == [1, 1, 1, 1, 1, 4] # expected [1, 1, 2, 3, 4, 4]
        end

        # Bug 2: BitSet missing in(::Any, ::BitSet) falls back to == instead of isequal
        @test (Set([-0.0]) == BitSet([0])) === true
        @test (BitSet([0]) == Set([-0.0])) === false
        @test isequal(Set([-0.0]), BitSet([0])) === true
        @test isequal(BitSet([0]), Set([-0.0])) === false
        @test hash(Set([-0.0])) != hash(BitSet([0]))
        @test isdisjoint(Set([-0.0]), BitSet([0])) === false
        @test isdisjoint(BitSet([0]), Set([-0.0])) === true
        @test ismissing(in(missing, BitSet([0, 1])))
        @test_throws TypeError intersect(BitSet([1, 2]), [1, missing])
        @test intersect!(BitSet([1, 2]), [1, missing]) == BitSet([1])

        # Bug 3: Empty offset AbstractArray (Slice/IdentityUnitRange/SubArray) violates hash & cmp vs isequal
        let a = Base.Slice(0:-1), b = Int[]
            @test a == b && b == a && isequal(a, b) && isequal(b, a)
            @test hash(a) != hash(b)
            @test !(b in Set([a]))
            @test cmp(a, b) == -1 && isless(a, b) === true
        end

        # Bug 4: AnnotatedString / SubString{AnnotatedString} missing isequal (NaN reflexivity, missing TypeError, cmp)
        let a1 = Base.AnnotatedString("abc", [(1:3, :k, NaN)]),
            a2 = Base.AnnotatedString("abc", [(1:3, :k, NaN)]),
            m  = Base.AnnotatedString("abc", [(1:3, :k, missing)]),
            x  = Base.AnnotatedString("abc", [(1:3, :face, :bold)]),
            y  = Base.AnnotatedString("abc", [(1:3, :face, :italic)])
            @test isequal(a1, a1) === false
            @test !(a2 in Set([a1]))
            @test_throws TypeError isequal(m, m)
            @test_throws TypeError isequal(SubString(m, 1, 3), SubString(m, 1, 3))
            @test cmp(x, y) == 0 && !isless(x, y) && !isless(y, x) && !isequal(x, y)
        end

        # Bug 5: SecretBuffer mark/unmark/reset/ismarked and peek(sb, T != UInt8) crash with FieldError
        let sb = Base.SecretBuffer("hello")
            @test_throws FieldError peek(sb, Char)
            @test_throws FieldError mark(sb)
            @test_throws FieldError ismarked(sb)
            @test_throws FieldError unmark(sb)
            @test_throws FieldError reset(sb)
            Base.shred!(sb)
        end

        # Bug 6: cmp on -0.0 with Rational / BigInt / BigFloat violates cmp(x,y) < 0 <==> isless(x,y)
        @test isless(-0.0, 0//1) === true && cmp(-0.0, 0//1) == 0
        @test isless(-0.0, BigInt(0)) === true && cmp(-0.0, BigInt(0)) == 0
        @test isless(-0.0, BigFloat(0.0)) === true && cmp(-0.0, BigFloat(0.0)) == 0
        @test isless(BigFloat(-0.0), 0) === true && cmp(BigFloat(-0.0), 0) == 0
        @test isless(BigFloat(-0.0), 0.0) === true && cmp(BigFloat(-0.0), 0.0) == 0

        # Bug 7: ImmutableDict (and PersistentDict) copy/filter crash, in(k=>missing) TypeError, Dict/merge shadowing
        let imd = Base.ImmutableDict(:a => 1),
            imd_dup = Base.ImmutableDict(:a => 1, :a => 2),
            pd = Base.PersistentDict(:a => 1)
            @test_throws MethodError copy(imd)
            @test_throws MethodError filter(Returns(true), imd)
            @test_throws MethodError copy(pd)
            @test_throws MethodError filter(Returns(true), pd)
            @test_throws TypeError ((:a => missing) in imd)
            @test imd_dup[:a] == 2 && Dict(imd_dup)[:a] == 1 && merge(imd_dup)[:a] == 1
        end

        # Bug 8: StringView one/oneunit/typemin crash on SubArray / CodeUnits{UInt8, SubString{String}}
        let sv1 = StringView(view(Vector{UInt8}("abc"), 1:3)),
            sv2 = StringView(codeunits(SubString("XabcY", 2, 4)))
            @test_throws MethodError one(sv1)
            @test_throws MethodError oneunit(sv1)
            @test_throws MethodError typemin(sv1)
            @test_throws MethodError one(sv2)
        end

        # Bug 9: LazyString missing reverse(::LazyString) despite LazyString <: AbstractString
        @test_throws MethodError reverse(lazy"abc")

        # Bug 10: isperm / invperm inconsistencies (Any[2,1] MethodError, Tuple missing return, Any32 threshold)
        @test isperm(Any[2, 1]) === true
        @test_throws MethodError invperm(Any[2, 1])
        @test ismissing(isperm((2, 1, missing)))
        @test_throws TypeError invperm((2, 1, missing))
        @test isperm((1.0, 2.0)) === true && invperm((1.0, 2.0)) === (1, 2)
        @test_throws ArgumentError isperm((1.0, ntuple(i -> i + 1, 32)...))

        # Bug 11: merge / mergewith on IdDict hardcodes Dict in _typeddict, collapsing !== keys & breaking merge! parity
        let a = [1], b = [1], d1 = IdDict(a => 10), d2 = IdDict(b => 20)
            m = merge(d1, d2)
            m! = merge!(copy(d1), d2)
            mw = mergewith(+, d1, d2)
            mw! = mergewith!(+, copy(d1), d2)
            @test m isa Dict && length(m) == 1 && length(m!) == 2
            @test mw isa Dict && length(mw) == 1 && mw[a] == 30 && length(mw!) == 2
            @test m != m! && mw != mw!
        end
    end

end
