# This file is a part of Julia. License is MIT: https://julialang.org/license

# Wave 6C Relational & Multi-Function Laws Formalization:
# Base Arrays, Views, Wrappers, Broadcast, Reductions & Ranges
#
# Expresses multi-function homomorphism, aliasing-safety, broadcast-fusion,
# reduction/scan, and range algebraic/relational laws as plain named Julia
# functions + out-of-line `@contract` / `@axiom` declarations, paired with
# Stage 1 static verification (`verify`, `@modifies`, `Contracts.disjoint`,
# `@old`, and `ContractsPass` dual-CodeInstance handoff + `@boundscheck` folding).
#
# Run with:
#   JULIA_DEPOT_PATH=/tmp/julia_depot ./usr/bin/julia --startup-file=no --project=Compiler \
#       contrib/contracts_examples/wave6_laws_arrays_views_ranges.jl

using Test
using Dates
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
# Part 1: Stage 1 Statically Verified Array / View / Slice / Range Protocols
# ============================================================================

# 1a. Checked vector/range indexing + proved-caller dual-CodeInstance handoff
function checked_vec_get(x::Vector{Float64}, i::Int)
    return x[i]
end
@contract checked_vec_get(x::Vector{Float64}, i::Int) begin
    @requires 1 <= i <= length(x)
end

function proved_vec_range_sum(x::Vector{Float64})
    s = 0.0
    for i in 1:length(x)
        s += checked_vec_get(x, i)
    end
    return s
end

function unproved_vec_get(x::Vector{Float64}, i::Int)
    return checked_vec_get(x, i)
end

# 1b. Guarded permutation gather with aliasing discipline (`!Base.mightalias`) + proved-caller handoff
function guarded_gather_f64!(dest::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int})
    for i in eachindex(dest, idx)
        dest[i] = src[idx[i]]
    end
    return dest
end
@contract guarded_gather_f64!(dest::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
end

function proved_gather_driver!(dest::Vector{Float64}, src::Vector{Float64}, idx::Vector{Int})
    checkbounds(Bool, src, idx) || throw(BoundsError(src, idx))
    return guarded_gather_f64!(dest, src, idx)
end

function guarded_gather_copy!(dest::Vector{Int}, src::Vector{Int}, idx::Vector{Int})
    for i in eachindex(dest, idx)
        dest[i] = src[idx[i]]
    end
    return dest
end
@contract guarded_gather_copy!(dest::Vector{Int}, src::Vector{Int}, idx::Vector{Int}) begin
    @requires checkbounds(Bool, src, idx)
    @requires !Base.mightalias(dest, idx)
end

# 1c. Modular buffer/stack protocol with `@modifies`, `@old`, and `Contracts.disjoint`
@noinline function buf_append_one!(v::Vector{Int}, x::Int)
    push!(v, x)
    return nothing
end
@contract buf_append_one!(v::Vector{Int}, x::Int) begin
    @modifies v
    @ensures length(v) == @old(length(v)) + 1
    @ensures !isempty(v)
end

@noinline function buf_take_one!(v::Vector{Int})
    return pop!(v)
end
@axiom buf_take_one!(v::Vector{Int}) begin
    @requires !isempty(v)
    @modifies v
    @ensures length(v) == @old(length(v)) - 1
end

# Multi-function protocol: transferring an element across two disjoint buffers preserves
# combined length invariants and discharges `!isempty` without runtime checks.
function disjoint_buffer_transfer!(dst::Vector{Int}, src::Vector{Int}, seed::Int)
    buf_append_one!(src, seed)
    buf_append_one!(dst, seed + 1)
    return buf_take_one!(src)
end
@contract disjoint_buffer_transfer!(dst::Vector{Int}, src::Vector{Int}, seed::Int) begin
    @requires disjoint(dst, src)
    @ensures length(src) == @old(length(src))
    @ensures length(dst) == @old(length(dst)) + 1
end

# Negative framing witness: without `disjoint(dst, src)`, modifying `dst` can invalidate `src`
function aliased_buffer_transfer!(dst::Vector{Int}, src::Vector{Int}, seed::Int)
    buf_append_one!(src, seed)
    buf_append_one!(dst, seed + 1)
    return buf_take_one!(src)
end

# Negative `@modifies` witness: mutating `w` while claiming `@modifies v` must fail closed
function wrong_modifies_slice!(v::Vector{Int}, w::Vector{Int}, x::Int)
    buf_append_one!(w, x)
    return nothing
end
@contract wrong_modifies_slice!(v::Vector{Int}, w::Vector{Int}, x::Int) begin
    @modifies v
end

# Range bounds helper with `@requires` + `@ensures` and dual-CodeInstance guard pruning
function checked_slice_len(lo::Int, hi::Int)
    lo >= 1 || throw(ArgumentError("lo must be >= 1"))
    hi >= lo || throw(ArgumentError("hi must be >= lo"))
    return hi - lo + 1
end
@contract checked_slice_len(lo::Int, hi::Int) begin
    @requires lo >= 1
    @requires hi >= lo
    @ensures r -> r >= 1
end

function proved_slice_len_caller(lo::Int, hi::Int)
    if lo >= 1 && hi >= lo
        return checked_slice_len(lo, hi)
    end
    return 0
end

# ============================================================================
# Part 2: Plain Named Law Functions + Out-of-Line `@contract` Declarations
# ============================================================================

# Law 2.1: Wrapper Homomorphism — `collect(op(W)) == op(collect(W))`
function law_wrapper_homomorphism(op, W::AbstractArray)
    lhs = op(W)
    rhs = op(collect(W))
    c_lhs = lhs isa AbstractArray ? collect(lhs) : lhs
    c_rhs = rhs isa AbstractArray ? collect(rhs) : rhs
    return isequal(c_lhs, c_rhs)
end
@contract law_wrapper_homomorphism(op, W::AbstractArray) begin
    @ensures r -> r isa Bool
end

# Law 2.2: Indexing Consistency — linear, Cartesian, collected, view & mask indexing agree
function law_indexing_consistency(A::AbstractArray)
    C = collect(A)
    CI = CartesianIndices(A)
    for i in 1:length(A)
        isequal(A[i], A[CI[i]]) || return false
        isequal(A[i], C[i]) || return false
    end
    if ndims(A) == 1 && !isempty(A)
        mask = BitVector([isodd(i) for i in 1:length(A)])
        isequal(collect(A[mask]), collect(C[mask])) || return false
        isequal(collect(view(A, mask)), collect(C[mask])) || return false
        isequal(collect(A[1:0]), collect(C[1:0])) || return false
        isequal(collect(view(A, 1:0)), collect(C[1:0])) || return false
    end
    return true
end
@contract law_indexing_consistency(A::AbstractArray) begin
    @ensures r -> r isa Bool
end

# Law 2.3: Aliasing Safety for `copyto!(v, w)` — overlapping wrappers equal `copyto!(v, copy(w))`
function law_aliasing_copyto_safe(make_pair)
    p1, v1, w1 = make_pair()
    ref_w = copy(w1)
    copyto!(v1, w1)
    p2, v2, _ = make_pair()
    copyto!(v2, ref_w)
    return isequal(v1, v2) && isequal(p1, p2)
end
@contract law_aliasing_copyto_safe(make_pair) begin
    @ensures r -> r isa Bool
end

# Law 2.4: Aliasing Safety for in-place `v .= f.(w)`
function law_aliasing_broadcast_safe(make_pair, f)
    p1, v1, w1 = make_pair()
    ref_w = copy(w1)
    v1 .= f.(w1)
    p2, v2, _ = make_pair()
    v2 .= f.(ref_w)
    return isequal(v1, v2) && isequal(p1, p2)
end
@contract law_aliasing_broadcast_safe(make_pair, f) begin
    @ensures r -> r isa Bool
end

# Law 3.1: Broadcast Fusion — `f.(g.(x)) == (f ∘ g).(x)`
function law_broadcast_fusion(f, g, x)
    lhs = f.(g.(x))
    rhs = (f ∘ g).(x)
    c_lhs = lhs isa AbstractArray ? collect(lhs) : lhs
    c_rhs = rhs isa AbstractArray ? collect(rhs) : rhs
    return isequal(c_lhs, c_rhs)
end
@contract law_broadcast_fusion(f, g, x) begin
    @ensures r -> r isa Bool
end

# Law 3.2: Broadcast Homomorphism — `collect(op.(A, B)) == op.(collect(A), collect(B))`
function law_broadcast_homomorphism(op, A, B)
    cA = A isa AbstractArray ? collect(A) : A
    cB = B isa AbstractArray ? collect(B) : B
    lhs = op.(A, B)
    rhs = op.(cA, cB)
    c_lhs = lhs isa AbstractArray ? collect(lhs) : lhs
    c_rhs = rhs isa AbstractArray ? collect(rhs) : rhs
    return isequal(c_lhs, c_rhs)
end
@contract law_broadcast_homomorphism(op, A, B) begin
    @ensures r -> r isa Bool
end

# Law 3.3: Reduction & Scan Relational Laws
function law_reduction_scan(A::AbstractArray)
    for d in 1:max(1, ndims(A))
        s1 = sum(identity, A; dims=d)
        s2 = mapreduce(identity, +, A; dims=d)
        isequal(s1, s2) || return false
        if !isempty(A) && d <= ndims(A)
            s3 = mapslices(s -> sum(identity, s), A; dims=d)
            isequal(s1, s3) || return false
        end
    end
    p = x -> !iszero(x)
    isequal(count(p, A), sum(p, A)) || return false
    if ndims(A) == 1 && !isempty(A)
        cs = cumsum(A)
        isequal(last(cs), sum(A)) || return false
        if length(A) >= 2
            isequal(diff(cs), A[2:end]) || return false
        end
    end
    return true
end
@contract law_reduction_scan(A::AbstractArray) begin
    @ensures r -> r isa Bool
end

# Law 4.1: Range Sub-Indexing — `collect(r[sub]) == collect(r)[sub]`
function law_range_subindex(r::AbstractRange, sub::AbstractRange)
    return isequal(collect(r[sub]), collect(r)[sub])
end
@contract law_range_subindex(r::AbstractRange, sub::AbstractRange) begin
    @requires checkbounds(Bool, r, sub)
    @ensures ok -> ok isa Bool
end

# Law 4.2: Range Relational Laws — `intersect`, `issubset`, `isdisjoint`, `==`, `hash`
function law_range_relational(r1::AbstractRange, r2::AbstractRange)
    c1, c2 = collect(r1), collect(r2)
    ((r1 == r2) == (c1 == c2)) || return false
    if r1 == r2
        (hash(r1) == hash(r2)) || return false
    end
    if r1 == c1
        (hash(r1) == hash(c1)) || return false
    end
    (issubset(r1, r2) == issubset(c1, c2)) || return false
    (isdisjoint(r1, r2) == isdisjoint(c1, c2)) || return false
    isequal(collect(intersect(r1, r2)), intersect(c1, c2)) || return false
    return true
end
@contract law_range_relational(r1::AbstractRange, r2::AbstractRange) begin
    @ensures r -> r isa Bool
end

# Law 4.3: Range Algebraic Laws — `sum`, `extrema`, `reverse(reverse(r)) == r`, scalar affine ops
function law_range_algebra(r::AbstractRange, c::Real)
    col = collect(r)
    (reverse(reverse(r)) == r) || return false
    isequal(collect(reverse(r)), reverse(col)) || return false
    if !isempty(r)
        isequal(extrema(r), extrema(col)) || return false
    end
    sr, sc = sum(r), sum(col)
    (sr isa AbstractFloat ? isapprox(sr, sc; rtol=1e-6) : isequal(sr, sc)) || return false
    for (lhs, rhs) in (
        (collect(r .+ c), col .+ c),
        (collect(c .* r), c .* col),
        (collect(-r), -col),
    )
        ok = eltype(lhs) <: AbstractFloat || eltype(rhs) <: AbstractFloat ?
            (length(lhs) == length(rhs) && all(p -> isapprox(p[1], p[2]; rtol=1e-6), zip(lhs, rhs))) :
            isequal(lhs, rhs)
        ok || return false
    end
    if !iszero(c)
        lhs, rhs = collect(r ./ c), col ./ c
        ok = eltype(lhs) <: AbstractFloat || eltype(rhs) <: AbstractFloat ?
            (length(lhs) == length(rhs) && all(p -> isapprox(p[1], p[2]; rtol=1e-6), zip(lhs, rhs))) :
            isequal(lhs, rhs)
        ok || return false
    end
    return true
end
@contract law_range_algebra(r::AbstractRange, c::Real) begin
    @ensures ok -> ok isa Bool
end

# ============================================================================
# Test Suite
# ============================================================================

@testset "Wave 6C: Arrays, Views, Wrappers, Broadcast & Ranges Laws" begin

    @testset "1. Stage 1 Static Verification & ContractsPass Dual-Entry Handoff" begin
        # 1a. Modular `@modifies` + `@old` + `Contracts.disjoint` framing
        r_app = verify(buf_append_one!, (Vector{Int}, Int))
        @test length(r_app.obligations) == 3
        @test all(o -> o.status === :proved, r_app.obligations)

        r_xfer = verify(disjoint_buffer_transfer!, (Vector{Int}, Vector{Int}, Int))
        @test all(o -> o.status === :proved, r_xfer.obligations)

        # Negative framing check: without `disjoint(dst, src)`, callee `@requires !isempty(src)` is NOT proved
        r_aliased = verify(aliased_buffer_transfer!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :callee_requires && o.status !== :proved, r_aliased.obligations)

        # Negative `@modifies` check: mutating `w` while claiming `@modifies v` fails closed
        r_wrong = verify(wrong_modifies_slice!, (Vector{Int}, Vector{Int}, Int))
        @test any(o -> o.kind === :modifies && o.status === :failed, r_wrong.obligations)

        # 1b. Dual-CodeInstance handoff & `@boundscheck` folding on `checked_vec_get`
        interp_sum = ContractVerifyingInterpreter()
        ir_sum, _ = code_ircode_verified(proved_vec_range_sum, (Vector{Float64},); interp=interp_sum)
        tgts_sum = invoked_targets(ir_sum)
        @test any(t -> t[1] === :checked_vec_get && t[2] isa UncheckedContractCacheOwner, tgts_sum)
        @test interp_sum.stats.dual_entry_handoffs >= 1

        comp_sum = compile_verified(proved_vec_range_sum, (Vector{Float64},); interp=ContractVerifyingInterpreter())
        @test invoke(proved_vec_range_sum, comp_sum.ci, [1.0, 2.5, 3.5]) == 7.0

        # Unproved caller stays on public `ContractsCacheOwner` and throws BoundsError on OOB
        interp_unp = ContractVerifyingInterpreter()
        ir_unp, _ = code_ircode_verified(unproved_vec_get, (Vector{Float64}, Int); interp=interp_unp)
        @test any(t -> t[1] === :checked_vec_get && t[2] === ContractsCacheOwner(), invoked_targets(ir_unp))
        comp_unp = compile_verified(unproved_vec_get, (Vector{Float64}, Int); interp=ContractVerifyingInterpreter())
        @test_throws BoundsError invoke(unproved_vec_get, comp_unp.ci, [1.0, 2.0], 5)

        # 1c. Same-type `Vector{Int}` gather with `!Base.mightalias(dest, idx)` folds all 3 bounds checks
        tt_g = (Vector{Int}, Vector{Int}, Vector{Int})
        ir_g, _ = code_ircode_unchecked(guarded_gather_copy!, tt_g)
        c_g = count_boundschecks(ir_g)
        if CHECK_BOUNDS_YES
            @test c_g.bc_true == 3
            @test c_g.bc_false == 0
        else
            @test c_g.bc_true == 0
            @test c_g.bc_false == 3
        end
        # Proved caller hands off to unchecked CodeInstance on `guarded_gather_f64!`
        tt_f = (Vector{Float64}, Vector{Float64}, Vector{Int})
        interp_drv = ContractVerifyingInterpreter()
        ir_drv, _ = code_ircode_verified(proved_gather_driver!, tt_f; interp=interp_drv)
        @test any(t -> t[1] === :guarded_gather_f64! && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_drv))
        comp_drv = compile_verified(proved_gather_driver!, tt_f; interp=ContractVerifyingInterpreter())
        out_g = zeros(Float64, 3)
        @test invoke(proved_gather_driver!, comp_drv.ci, out_g, [10.0, 20.0, 30.0], [3, 1, 2]) == [30.0, 10.0, 20.0]
        @test_throws BoundsError invoke(proved_gather_driver!, comp_drv.ci, out_g, [10.0, 20.0], [3, 1, 2])

        # 1d. Range guard pruning via dual-CodeInstance handoff on `checked_slice_len`
        ir_slen_u, _ = code_ircode_unchecked(checked_slice_len, (Int, Int))
        @test !any(s -> s isa Compiler.ReturnNode && !isdefined(s, :val), ir_slen_u.stmts.stmt)
        interp_sl = ContractVerifyingInterpreter()
        ir_sl, _ = code_ircode_verified(proved_slice_len_caller, (Int, Int); interp=interp_sl)
        @test any(t -> t[1] === :checked_slice_len && t[2] isa UncheckedContractCacheOwner, invoked_targets(ir_sl))
        comp_sl = compile_verified(proved_slice_len_caller, (Int, Int); interp=ContractVerifyingInterpreter())
        @test invoke(proved_slice_len_caller, comp_sl.ci, 2, 5) == 4
        @test invoke(proved_slice_len_caller, comp_sl.ci, 5, 2) == 0
    end

    @testset "2. Wrapper Homomorphism, Indexing Consistency & Aliasing Safety Laws" begin
        mat = reshape(collect(1:12), 3, 4)
        mat_u32 = reshape(UInt32.(1:12), 3, 4)
        mat_b = BitMatrix(reshape([isodd(i) || i % 3 == 0 for i in 1:12], 3, 4))
        mem = Memory{Int}(undef, 12); mem .= 1:12

        wrappers = [
            view(mat, 1:3, 2:4),
            view(reshape(collect(1:24), 4, 6), 4:-1:1, 1:2:6),
            reshape(view(mat, 1:2, 1:3), 3, 2),
            reinterpret(UInt16, mat_u32),
            reinterpret(reshape, UInt16, mat_u32),
            PermutedDimsArray(mat, (2, 1)),
            mat_b,
            view(mat_b, 1:2, 2:4),
            reshape(mem, 3, 4),
            mem,
            fill(42),
            trues(),
            view(mat, 1:0, 1:3),
        ]

        ops = [
            copy, deepcopy, vec, reverse,
            A -> ndims(A) == 2 ? rotl90(A) : copy(A),
            A -> ndims(A) == 2 ? rotr90(A) : copy(A),
            A -> ndims(A) == 2 ? rot180(A) : copy(A),
            A -> ndims(A) == 2 ? permutedims(A) : copy(A),
            A -> circshift(A, ntuple(_ -> 1, ndims(A))),
            A -> vcat(A, A),
            A -> hcat(A, A),
            A -> cat(A, A; dims=max(1, ndims(A))),
            A -> stack((A, A)),
            sum, prod,
            A -> any(!iszero, A),
            A -> all(!iszero, A),
            A -> count(!iszero, A),
            A -> ndims(A) == 0 ? nothing : findall(!iszero, A), # Bug 14 witness in testset 5
            A -> (isempty(A) && ndims(A) >= 2) ? nothing : findfirst(!iszero, A),   # Bug 13 witness in testset 5
            A -> (isempty(A) && ndims(A) >= 2) ? nothing : findlast(!iszero, A),    # Bug 13 witness in testset 5
            A -> isempty(A) ? nothing : maximum(A),
            A -> isempty(A) ? nothing : minimum(A),
            A -> isempty(A) ? nothing : extrema(A),
            A -> isempty(A) ? nothing : argmax(A),
            A -> isempty(A) ? nothing : argmin(A),
            A -> isempty(A) ? nothing : findmax(A),
            A -> isempty(A) ? nothing : findmin(A),
            A -> ndims(A) >= 1 ? cumsum(A; dims=1) : copy(A),
            A -> ndims(A) >= 1 ? cumprod(A; dims=1) : copy(A),
            A -> ndims(A) >= 1 ? accumulate(+, A; dims=1) : copy(A),
            A -> (ndims(A) >= 1 && size(A, 1) >= 1) ? diff(A; dims=1) : copy(A),
            A -> (ndims(A) >= 1 && !isempty(A)) ? mapslices(sum, A; dims=1) : copy(A),
            A -> ndims(A) >= 1 ? map(collect, eachslice(A; dims=1)) : copy(A),
            A -> ndims(A) == 2 ? repeat(A, 2, 1) : repeat(A, 2),
            A -> ndims(A) in (1, 2) ? kron(A, A) : copy(A),
        ]

        for W in wrappers
            @test law_indexing_consistency(W)
            for op in ops
                @test law_wrapper_homomorphism(op, W)
            end
        end

        # Aliasing safety across overlapping views, BitVectors, Reinterpret, PermutedDims, Reshaped, Memory, Base.wrap
        alias_makers = [
            () -> (p = collect(1:10); (p, view(p, 2:7), view(p, 1:6))),
            () -> (p = collect(1:10); (p, view(p, 1:6), view(p, 6:-1:1))),
            () -> (p = BitVector([true, false, true, true, false, false, true, false, true, true]); (p, view(p, 2:8), view(p, 1:7))),
            () -> (p = BitVector([true, false, true, true, false, false, true, false]); (p, p, view(p, 8:-1:1))),
            () -> (p = UInt32[1, 2, 3, 4, 5, 6]; r = reinterpret(UInt16, p); (p, view(r, 2:9), view(r, 1:8))),
            () -> (p = reshape(UInt32.(1:6), 2, 3); r = reinterpret(reshape, UInt16, p); (p, view(r, :, :, 2:3), view(r, :, :, 1:2))),
            () -> (p = reshape(collect(1:9), 3, 3); (p, p, PermutedDimsArray(p, (2, 1)))),
            () -> (p = reshape(collect(1:16), 4, 4); (p, reshape(view(p, 1:3, 2:4), 9), reshape(view(p, 2:4, 1:3), 9))),
            () -> (p = Memory{Int}(undef, 10); p .= 1:10; (p, view(p, 2:7), view(p, 1:6))),
            () -> (p = Memory{Int}(undef, 8); p .= 1:8; a = Base.wrap(Array, p, (8,)); (p, view(p, 2:7), view(a, 1:6))),
        ]
        for mk in alias_makers
            @test law_aliasing_copyto_safe(mk)
            @test law_aliasing_broadcast_safe(mk, identity)
            @test law_aliasing_broadcast_safe(mk, x -> x isa Bool ? !x : x + one(x))
        end
    end

    @testset "3. Broadcast Fusion, Homomorphism & Reduction/Scan Laws" begin
        for x in Any[
            1:5, 5:-2:1, range(0.0, 1.0, length=5), LinRange(0.0, 1.0, 5),
            BitVector([true, false, true, false]),
            view(collect(1:10), 2:2:10),
            PermutedDimsArray(reshape(1:6, 2, 3), (2, 1)),
            reinterpret(UInt16, UInt32[1, 2, 3]),
            Union{Int, Missing}[1, missing, 3],
        ]
            @test law_broadcast_fusion(abs, y -> y - 3, x)
            @test law_broadcast_fusion(!, iszero, x)
        end

        containers = Any[
            1:4, 1:2:7, range(1.0, 4.0, length=4), LinRange(1.0, 4.0, 4),
            BitVector([true, false, true, false]),
            view([10, 20, 30, 40, 50], 5:-1:2),
            reinterpret(UInt16, UInt32[1, 2]),
            Union{Int, Missing}[1, missing, 3, 4],
            fill(10), Ref(5), (1, 2, 3, 4),
        ]
        # Pair every container with representative broadcast partners (vector, range, BitVector, scalar/0-dim, Tuple)
        partners = Any[1:4, BitVector([true, false, true, false]), fill(10), Ref(5), (1, 2, 3, 4)]
        for A in containers, B in partners
            @test law_broadcast_homomorphism(+, A, B)
            @test law_broadcast_homomorphism(*, A, B)
            @test law_broadcast_homomorphism(isequal, A, B)
        end
        @test law_broadcast_homomorphism(isequal, BitVector([true, false]), Union{Bool, Nothing}[true, nothing])

        for A in Any[
            [1 2 3; 4 5 6],
            [10, 20, 30, 40],
            BitMatrix([true false true; false true false]),
            view([1 2 3 4; 5 6 7 8; 9 10 11 12], 1:2, 2:4),
            PermutedDimsArray([1 2 3; 4 5 6], (2, 1)),
            reinterpret(UInt16, UInt32[1 2; 3 4]),
            fill(7),
        ]
            @test law_reduction_scan(A)
        end
    end

    @testset "4. Range Algebraic & Relational Laws (Well-Behaved Domain)" begin
        for r in Any[1:10, 10:-2:2, range(0.0, 1.0, length=11), LinRange(0.0, 1.0, 11),
                     Base.OneTo(10), Int128(1):Int128(10), BigInt(1):BigInt(10), (1//3):(2//3):(13//3), 'a':'j']
            for sub in Any[1:3, 3:1, 1:2:5, 5:-2:1, Base.OneTo(3), Base.OneTo(0)]
                @test law_range_subindex(r, sub)
            end
        end
        for r1 in Any[1:5, 3:7, 1:2:9, 9:-2:1, Base.OneTo(5)],
            r2 in Any[1:5, 3:7, 1:2:9, 9:-2:1, Base.OneTo(5)]
            @test law_range_relational(r1, r2)
        end
        for r in Any[1:10, 10:-2:2, range(1.0, 5.0, length=5), LinRange(1.0, 5.0, 5),
                     Base.OneTo(8), (1//3):(2//3):(11//3), BigInt(1):BigInt(5)]
            @test law_range_algebra(r, 2)
            @test law_range_algebra(r, 0.5)
        end
    end

    @testset "5. Live-Verified Law Violations (New Wave 6C Bugs)" begin
        # Bug 1 (CRITICAL): checkindex(::Type{Bool}, ::AbstractUnitRange, ::Slice) unconditionally returns true,
        # bypassing bounds checks and enabling @inbounds OOB heap reads/writes via public API!
        let s = parentindices(view(zeros(Int, 5), :))[1], v = [10, 20]
            @test checkbounds(Bool, v, s) === true  # bug: should be false!
            @test (1:2)[s] == 1:5                   # bug: 3 elements past end of 1:2 even under --check-bounds=yes!
            if !CHECK_BOUNDS_YES
                w = view(v, s)
                @test length(w) == 5 && length(collect(w)) == 5 # OOB heap read!
                @test length([10 20; 30 40][s, 1]) == 5         # OOB read past matrix column!
            end
        end

        # Bug 2 (HIGH): StepRangeLen unsigned offset wraparound in unsafe_getindex corrupts descending unsigned range arithmetic
        let r = UInt64(10):-1:UInt64(2)
            @test first(r .+ 0.5) < -1e18                  # bug: -1.8446744e19 instead of 10.5!
            @test first(r ./ 1) < -1e18                    # bug: -1.8446744e19 instead of 10.0!
            @test_throws InexactError r ./ 2               # bug: should be 5.0:-0.5:1.0
            @test_throws InexactError 0.5 .* r             # bug: should be 5.0:-0.5:1.0
            @test_throws OverflowError r .+ 1//2           # bug: should be (21//2):-1:(5//2)
            @test_throws InexactError collect(1//2 .* r)   # bug: convert(UInt64, -1)
            @test first(StepRangeLen(5.0, 1.0, UInt(5), UInt(3))) > 1e18 # bug: 1.8446744e19 instead of 3.0!
        end

        # Bug 3 (HIGH): Sub-indexing Unsigned/narrow StepRange & UnitRange wraps step or throws spurious InexactError/OverflowError
        @test isempty((UInt64(1):UInt64(3):UInt64(20))[5:-2:1])                  # bug: should be UInt64[13, 7, 1]!
        @test_throws InexactError (Int8(-5):Int8(5))[UInt8(1):UInt8(3)]          # bug: should be Int8(-5):Int8(-3)
        @test_throws InexactError (UInt8(1):UInt8(2):UInt8(15))[Int8(3):Int8(-1):Int8(1)] # bug: should be UInt8[5, 3, 1]
        @test_throws OverflowError (Int8(-128):Int8(127))[Base.OneTo(0)]         # bug: empty sub-slice throws OverflowError!
        @test_throws OverflowError (UInt8(0):UInt8(5))[Base.OneTo(0)]            # bug: empty sub-slice throws OverflowError!
        @test_throws InexactError (false:true)[Base.OneTo(0)]                    # bug: empty sub-slice throws InexactError!

        # Bug 4 (HIGH): OrdinalRange + / - with Unsigned + Signed step wraps negative step to Unsigned
        let r1 = UInt8(1):UInt8(4), r2 = UInt8(7):-Int8(2):UInt8(1)
            @test collect(r1) + collect(r2) == UInt8[8, 7, 6, 5]
            @test_throws InexactError collect(r1 + r2)
        end
        let r = (UInt64(1):UInt64(4)) + (UInt64(7):-2:UInt64(1))
            @test collect(r) == UInt64[8, 7, 6, 5]
            @test step(r) === typemax(UInt64)              # bug: wrapped to 0xffffffffffffffff (> 0)!
            @test issorted(r) === true                     # bug: claims [8, 7, 6, 5] is sorted!
            @test (UInt64(7) in r) === false               # bug: r[2] == 7 yet 7 in r == false!
        end

        # Bug 5 (HIGH): intersect(::AbstractRange, ::AbstractVector) and intersect(::AbstractRange, ::AbstractRange) violate first-arg order
        @test intersect(1:5, [5, 3, 1]) == [5, 3, 1]                       # bug: should be [1, 3, 5]!
        @test intersect(1.0:5.0, 5.0:-1.0:3.0) == [5.0, 4.0, 3.0]          # bug: should be [3.0, 4.0, 5.0]!
        @test intersect(LinRange(1.0, 5.0, 5), 5:-2:1) == [5.0, 3.0, 1.0]  # bug: should be [1.0, 3.0, 5.0]!

        # Bug 6 (MEDIUM/HIGH): findfirst/findlast on non-integer StepRange{T,S} crash with MethodError(Base.maybe_unsigned, ...)
        @test_throws MethodError findfirst(==(1//3), (1//3):(2//3):(11//3))
        @test_throws MethodError findlast(==(1//3), (1//3):(2//3):(11//3))
        @test_throws MethodError findfirst(iszero, (-1//2):(1//2):(1//2))
        @test_throws MethodError findfirst(==(Date(2020, 1, 3)), Date(2020, 1, 1):Day(1):Date(2020, 1, 5))

        # Bug 7 (MEDIUM/HIGH): circshift on empty Memory{T}(undef, 0) crashes due to singleton aliasing
        @test_throws ArgumentError circshift(Memory{Int}(undef, 0), 1)
        @test_throws ArgumentError circshift(Memory{Float64}(undef, 0), 0)

        # Bug 8 (MEDIUM): mapslices crashes with BoundsError when an unreduced dimension has length 0
        @test_throws BoundsError mapslices(sum, zeros(Int, 3, 0); dims=1)
        @test_throws BoundsError mapslices(identity, zeros(Int, 0, 3); dims=2)

        # Bug 9 (MEDIUM): permutedims(::StridedArray, perm) crashes with DimensionMismatch on built-in offset SubArray
        let ov = view(reshape(collect(1:16), 4, 4), Base.IdentityUnitRange(2:3), Base.IdentityUnitRange(2:4))
            @test_throws DimensionMismatch permutedims(ov)
            @test_throws DimensionMismatch permutedims(ov, (2, 1))
        end

        # Bug 10 (MEDIUM): LinRange _lerp omits t == 0 endpoint guard, violating r[1] === first(r)
        let r1 = LinRange(-0.0, 1.0, 3), r2 = LinRange(1.0, Inf, 3)
            @test signbit(first(r1)) === true && signbit(r1[1]) === false  # first(r1) === -0.0, r1[1] === +0.0!
            @test first(r2) === 1.0 && isnan(r2[1])                        # first(r2) === 1.0, r2[1] === NaN!
        end

        # Bug 11 (MEDIUM): Unary range negation corrupts Int8/UInt8 ranges and loses -0.0 sign on StepRangeLen
        @test -(Int8(-128):Int8(127)) == (-128:-1:-383)                    # bug: neither -Int8.(r) nor -Int.(r)!
        @test -(UInt8(200):-Int8(50):UInt8(0)) == (56:50:256)              # bug: last element is 256!
        @test signbit(first(-(range(0.0, 1.0, length=5)))) === false       # bug: +0.0 instead of -0.0!

        # Bug 12 (MEDIUM): Asymmetric InexactError in Base.intersect(Vector{Int8}, Vector{UInt8})
        @test intersect(UInt8[1, 2], Int8[-5, 1]) == UInt8[0x01]
        @test_throws InexactError intersect(Int8[-5, 1], UInt8[1, 2])      # bug: crashes on -5 not in intersection!

        # Bug 13 (HIGH): findfirst/findlast crash with BoundsError on any 0xN (N >= 2) matrix/array
        @test_throws BoundsError findfirst(isodd, zeros(Int, 0, 3))
        @test_throws BoundsError findlast(isodd, zeros(Int, 0, 3))
        @test_throws BoundsError findfirst(!iszero, view(zeros(Int, 3, 3), 1:0, 1:3))
        @test_throws BoundsError findlast(!iszero, PermutedDimsArray(zeros(Int, 3, 0), (2, 1)))

        # Bug 14 (MEDIUM): findall(f, A) on 0-dim arrays returns Vector{Int} instead of keys(A) eltype CartesianIndex{0},
        # disagreeing with findall(A), findfirst(f, A), and findall(!iszero, trues())
        @test findall(isodd, fill(5)) == [1]                               # bug: eltype(keys(fill(5))) is CartesianIndex{0}!
        @test findfirst(isodd, fill(5)) === CartesianIndex()
        @test findall(!iszero, trues()) == [CartesianIndex()]
        @test findall(!iszero, fill(true)) == [1]                          # bug: disagrees with findall(!iszero, trues())!
    end
end
