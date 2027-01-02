# This file is a part of Julia. License is MIT: https://julialang.org/license

using Random

isdefined(Main, :OffsetArrays) || @eval Main include("testhelpers/OffsetArrays.jl")
using .Main.OffsetArrays

# main tests

# issue #35800
# tested very early since it can be state-dependent

function my_simple_count(pred, g::Vector{T}) where {T}
    n::T = zero(T)
    for x in g
        n += pred(x)
    end
    return n
end

@test @inferred(mapreduce(x->my_simple_count(!iszero,x), +, [rand(1)]; init = 0.)) == 1.0

function safe_mapslices(op, A, region)
    newregion = intersect(region, 1:ndims(A))
    return isempty(newregion) ? A : mapslices(op, A, dims = newregion)
end
safe_sum(A::Array{T}, region) where {T} = safe_mapslices(sum, A, region)
safe_prod(A::Array{T}, region) where {T} = safe_mapslices(prod, A, region)
safe_maximum(A::Array{T}, region) where {T} = safe_mapslices(maximum, A, region)
safe_minimum(A::Array{T}, region) where {T} = safe_mapslices(minimum, A, region)
safe_count(A::AbstractArray{T}, region) where {T} = safe_mapslices(count, A, region)
safe_sumabs(A::Array{T}, region) where {T} = safe_mapslices(sum, abs.(A), region)
safe_sumabs2(A::Array{T}, region) where {T} = safe_mapslices(sum, abs2.(A), region)
safe_maxabs(A::Array{T}, region) where {T} = safe_mapslices(maximum, abs.(A), region)
safe_minabs(A::Array{T}, region) where {T} = safe_mapslices(minimum, abs.(A), region)

@testset "test reductions over region: $region" for region in Any[
    1, 2, 3, 4, 5, (1, 2), (1, 3), (1, 4), (2, 3), (2, 4), (3, 4),
    (1, 2, 3), (1, 3, 4), (2, 3, 4), (1, 2, 3, 4)]
    Areduc = rand(3, 4, 5, 6)
    Breduc = rand(Bool, 3, 4, 5, 6)
    @assert axes(Areduc) == axes(Breduc)

    r = fill(NaN, map(length, Base.reduced_indices(axes(Areduc), region)))
    @test sum!(r, Areduc) ≈ safe_sum(Areduc, region)
    @test prod!(r, Areduc) ≈ safe_prod(Areduc, region)
    @test maximum!(r, Areduc) ≈ safe_maximum(Areduc, region)
    @test minimum!(r, Areduc) ≈ safe_minimum(Areduc, region)
    @test count!(r, Breduc) ≈ safe_count(Breduc, region)

    @test sum!(abs, r, Areduc) ≈ safe_sumabs(Areduc, region)
    @test sum!(abs2, r, Areduc) ≈ safe_sumabs2(Areduc, region)
    @test maximum!(abs, r, Areduc) ≈ safe_maxabs(Areduc, region)
    @test minimum!(abs, r, Areduc) ≈ safe_minabs(Areduc, region)
    @test count!(!, r, Breduc) ≈ safe_count(.!Breduc, region)

    # With init=false
    r2 = similar(r)
    fill!(r, 1)
    @test sum!(r, Areduc, init=false) ≈ safe_sum(Areduc, region) .+ 1
    fill!(r, 2.2)
    @test prod!(r, Areduc, init=false) ≈ safe_prod(Areduc, region)*2.2
    fill!(r, 1.8)
    @test maximum!(r, Areduc, init=false) ≈ fill!(r2, 1.8)
    fill!(r, -0.2)
    @test minimum!(r, Areduc, init=false) ≈ fill!(r2, -0.2)
    fill!(r, 1)
    @test count!(r, Breduc, init=false) ≈ safe_count(Breduc, region) .+ 1

    fill!(r, 8.1)
    @test sum!(abs, r, Areduc, init=false) ≈ safe_sumabs(Areduc, region) .+ 8.1
    fill!(r, 8.1)
    @test sum!(abs2, r, Areduc, init=false) ≈ safe_sumabs2(Areduc, region) .+ 8.1
    fill!(r, 1.5)
    @test maximum!(abs, r, Areduc, init=false) ≈ fill!(r2, 1.5)
    fill!(r, -1.5)
    @test minimum!(abs, r, Areduc, init=false) ≈ fill!(r2, -1.5)
    fill!(r, 1)
    @test count!(!, r, Breduc, init=false) ≈ safe_count(.!Breduc, region) .+ 1

    @test @inferred(sum(Areduc, dims=region)) ≈ safe_sum(Areduc, region)
    @test @inferred(prod(Areduc, dims=region)) ≈ safe_prod(Areduc, region)
    @test @inferred(maximum(Areduc, dims=region)) ≈ safe_maximum(Areduc, region)
    @test @inferred(minimum(Areduc, dims=region)) ≈ safe_minimum(Areduc, region)
    @test @inferred(count(Breduc, dims=region)) ≈ safe_count(Breduc, region)

    @test @inferred(sum(abs, Areduc, dims=region)) ≈ safe_sumabs(Areduc, region)
    @test @inferred(sum(abs2, Areduc, dims=region)) ≈ safe_sumabs2(Areduc, region)
    @test @inferred(maximum(abs, Areduc, dims=region)) ≈ safe_maxabs(Areduc, region)
    @test @inferred(minimum(abs, Areduc, dims=region)) ≈ safe_minabs(Areduc, region)
    @test @inferred(count(!, Breduc, dims=region)) ≈ safe_count(.!Breduc, region)

    @test isequal(
        @inferred(Array{UInt8,ndims(Breduc)}, count(Breduc, dims=region, init=0x00)),
        safe_count(Breduc, region),
    )
    @test isequal(
        @inferred(Array{Int16,ndims(Breduc)}, count(!, Breduc, dims=region, init=Int16(0))),
        safe_count(.!Breduc, region),
    )
end

# Combining dims and init
A = Array{Int}(undef, 0, 3)
@test_throws "reducing over an empty collection is not allowed" maximum(A; dims=1)
@test maximum(A; dims=1, init=-1) == reshape([-1,-1,-1], 1, 3)

@test maximum(zeros(0, 2); dims=1, init=-1) == fill(-1, 1, 2)
@test minimum(zeros(0, 2); dims=1, init=1) == ones(1, 2)
@test extrema(zeros(0, 2); dims=1, init=(1, -1)) == fill((1, -1), 1, 2)

@testset "values that do not have the type of `init`" begin
    half(x) = x / 2
    unstable(x) = x > 1 ? x / 2 : x
    first_something(x, y) = x === nothing ? y : x
    @testset for (f, op, init, vals) in [
                (identity, +, 0, [0.5, 0.25]),
                (identity, +, 0f0, [2.0^200, 1.0]),
                (identity, +, false, [1, 2]),
                (identity, +, 0, UInt[1, 2]),
                (identity, +, 0, [1im, 2]),
                (identity, +, 0, [1, missing]),
                (identity, +, 0, [missing]),
                (identity, +, 0, Union{Missing,Int}[1, 2]),
                (identity, +, 0, Any[1, 2]),
                (identity, +, 0, Any[1, 0.5]),
                (identity, Base.add_sum, Int8(0), Int8[100, 101]),
                (identity, Base.add_sum, 0x00, [true]),
                (identity, *, 1, [0.5, 2.0]),
                (identity, max, 0, [0.5, 0.25]),
                (identity, first_something, nothing, [1, 2]),
                (half, +, 0, [1, 2]),
                (unstable, +, 0, [1, 2]),
            ], m in (2, 20), dims in (1, 2, (1, 2))
        A = eltype(vals)[vals[mod1(i + j, length(vals))] for i in 1:m, j in 1:3]
        # reduce each slice on its own: the values have to be the same, and of the same type
        expected = [mapreduce(f, op, A[1 in dims ? (:) : i, 2 in dims ? (:) : j]; init)
                    for i in (1 in dims ? (1:1) : axes(A, 1)), j in (2 in dims ? (1:1) : axes(A, 2))]
        R = mapreduce(f, op, A; dims, init)
        @test isequal(R, expected) && typeof(R) === typeof(expected)
    end
    @test sum([0.5 0.25], dims=2, init=0) == [0.75;;]
    @test sum([1e40 1.0], dims=2, init=0f0) == [1e40;;]
    @test prod([0.5 0.25], dims=2, init=1) == [0.125;;]
    @test extrema([0.5 0.25], dims=2, init=(1, 0)) == [(0.25, 0.5);;]
    @test reduce(/, [1 2], dims=2, init=1) == [0.5;;]
    @test count(trues(300, 1), dims=1, init=0x00) == [300;;]
    @test isequal(sum(Any[1 2; 0.5 1; 1 missing], dims=2, init=0), [3; 1.5; missing;;])
    @test sum(view([0.5 0.25], 1:1, 1:2), dims=2, init=0) == [0.75;;]
    @test sum(PermutedDimsArray([0.5 0.25], (2, 1)), dims=1, init=0) == [0.75;;]
    @test sum(OffsetArray([0.5 0.25], 0, 1), dims=2, init=0) == OffsetArray([0.75;;], 0, 1)
    @test sum(Broadcast.instantiate(Broadcast.broadcasted(/, [1 2], 4)), dims=2, init=0) == [0.75;;]
    @test isequal(sum(fill(0.5), dims=1, init=0), fill(0.5))
    # the type of the result is that of `init` only if there are no values
    @test @inferred(Matrix{Int}, sum([0.5 0.25], dims=2, init=0)) isa Matrix{Float64}
    @test sum(zeros(0, 2), dims=1, init=0) isa Matrix{Int}
end

# Test reduction along first dimension; this is special-cased for
# size(A, 1) >= 16
Breduc = rand(64, 3)
r = fill(NaN, map(length, Base.reduced_indices(axes(Breduc), 1)))
@test sum!(r, Breduc) ≈ safe_sum(Breduc, 1)
@test sum!(abs, r, Breduc) ≈ safe_sumabs(Breduc, 1)
@test sum!(abs2, r, Breduc) ≈ safe_sumabs2(Breduc, 1)
@test sum(Breduc, dims=1) ≈ safe_sum(Breduc, 1)
@test sum(abs, Breduc, dims=1) ≈ safe_sumabs(Breduc, 1)
@test sum(abs2, Breduc, dims=1) ≈ safe_sumabs2(Breduc, 1)

fill!(r, 4.2)
@test sum!(r, Breduc, init=false) ≈ safe_sum(Breduc, 1) .+ 4.2
fill!(r, -6.3)
@test sum!(abs, r, Breduc, init=false) ≈ safe_sumabs(Breduc, 1) .- 6.3
fill!(r, -1.1)
@test sum!(abs2, r, Breduc, init=false) ≈ safe_sumabs2(Breduc, 1) .- 1.1

# issue #35199
function issue35199_test(sizes, dims)
    M = rand(Float64, sizes)
    ax = axes(M)
    n1 = @allocations Base.reduced_indices(ax, dims)
    return @test n1 == 0
end
for dims in (1, 2, (1,), (2,), (1,2))
    sizes = (64, 3)
    issue35199_test(sizes, dims)
end

# Small arrays with init=false
let A = reshape(1:15, 3, 5)
    R = fill(1, 3)
    @test sum!(R, A, init=false) == [36,41,46]
    R = fill(1, 1, 5)
    @test sum!(R, A, init=false) == [7 16 25 34 43]
end
let R = [2]
    A = reshape(1:6, 3, 2)
    @test prod!(R, A, init=false) == [1440]

    # min/max
    @test reduce(max, A, dims=1) == [3 6]
    @test reduce(min, A, dims=2) == reshape([1,2,3], 3, 1)
end

# Small integers
@test @inferred(sum(Int8[1], dims=1)) == [1]
@test @inferred(sum(UInt8[1], dims=1)) == [1]

# Complex types
@test typeof(@inferred(sum([1.0+1.0im], dims=1))) == Vector{ComplexF64}
@test typeof(@inferred(Base.sum(abs, [1.0+1.0im], dims=1))) == Vector{Float64}
@test typeof(@inferred(Base.sum(abs2, [1.0+1.0im], dims=1))) == Vector{Float64}
@test typeof(@inferred(prod([1.0+1.0im], dims=1))) == Vector{ComplexF64}
@test typeof(@inferred(Base.prod(abs, [1.0+1.0im], dims=1))) == Vector{Float64}
@test typeof(@inferred(Base.prod(abs2, [1.0+1.0im], dims=1))) == Vector{Float64}

@testset "heterogeneously typed arrays" begin
    for x in (sum(Union{Float32, Float64}[1.0], dims=1),
              prod(Union{Float32, Float64}[1.0], dims=1))
        @test x == [1.0]
        @test x isa Vector{Float64}
    end

    x = sum(Real[1.0], dims=1)
    @test x == [1.0]
    @test x isa Vector{Real}

    x = mapreduce(cos, +, Union{Int,Missing}[1, 2], dims=1)
    @test x == mapreduce(cos, +, [1, 2], dims=1)
    @test x isa Vector{Float64}
end

@testset "reduced values of different types" begin
    above0(y) = x -> x > 0 ? x : y
    above2(y) = x -> x > 2 ? y : x
    # reduce each slice on its own: with `dims`, the values have to be the same
    @testset for (f, vals) in Any[
                (above0(0), [-1.0, 2.5, 0.25]),
                (above2(1e300), Float32[1, 2, 3]),
                (above2(missing), [1.0, 2.0, 3.0]),
                (x -> x == 0 ? missing : x, [0.0, 0.5, 2.0]),
                (identity, Union{Int,Float64}[1, 0.5, 2]),
                (identity, Union{Missing,Bool}[true, false, missing]),
                (identity, Any[1, 0.5, missing]),
            ], op in (sum, minimum, extrema)
        for inds in ([1 1 2; 1 2 3], [3 3 2; 2 1 1]), n in (1, 10)
            A = repeat(vals[inds], inner=(n, 1))
            @test isequal(op(f, A; dims=1), [op(f, A[:, j]) for _ in 1:1, j in axes(A, 2)])
            @test isequal(op(f, A; dims=2), [op(f, A[i, :]) for i in axes(A, 1), _ in 1:1])
        end
    end

    # The element type is the one that the values promote to.
    A = [-1.5 2.5; -1.0 -3.0]
    for op in (sum, maximum)
        @test op(above0(0), A; dims=1)::Matrix{Float64} == [0 2.5]
        @test op(above0(0), A; dims=2)::Matrix{Float64} == [2.5; 0;;]
        @test op(above0(0), A; dims=(1, 2))::Matrix{Float64} == [2.5;;]
        @test op(above0(0), -abs.(A); dims=1)::Matrix{Int} == [0 0]
    end
    @test prod(above2(0.5), [1 2; 3 4]; dims=2)::Matrix{Float64} == [2; 0.25;;]
    @test extrema(above0(0), A; dims=1)::Matrix{Tuple{Float64,Float64}} == [(0, 0) (0, 2.5)]
    @test isequal(sum(Union{Missing,Int8}[1 missing]; dims=1)::Matrix{Union{Missing,Int}}, [1 missing])
    @test sum(Union{Missing,Int8}[1 2]; dims=1)::Matrix{Int} == [1 2]
    @test maximum(abs, [3+4im 1im]; dims=1)::Matrix{Float64} == [5 1]
    # If promotion would throw or round a value, the values keep their types.
    @test maximum(above2(-1), UInt[1 3; 2 3]; dims=1)::Matrix{Integer} == [2 -1]
    @test extrema(above2(-1), UInt[1 3; 2 3]; dims=1)::Matrix{Tuple{Integer,Integer}} == [(1, 2) (-1, -1)]
    @test maximum(Union{Int,Float32}[2^30+1 1; 1 0.5f0]; dims=2)::Matrix{Real} == [2^30+1; 1;;]

    # The initial value `true` is not a neutral element for integers.
    @test reduce(&, [3 6; 2 7]; dims=1)::Matrix{Int} == [2 6]
    @test reduce(|, [1 6; 2 7]; dims=1)::Matrix{Int} == [3 7]
    @test reduce(&, [true false; true true]; dims=1)::Matrix{Bool} == [true false]
end

@test reduce((a,b) -> a|b, [true false; false false], dims=1, init=false) == [true false]
let R = reduce((a,b) -> a+b, [1 2; 3 4], dims=2, init=0.0)
    @test eltype(R) == Float64
    @test R ≈ [3,7]
end
@test reduce((a,b) -> a+b, [1 2; 3 4], dims=1, init=0) == [4 6]

# inferred return types
@test typeof(@inferred(reduce(+, ones(3,3,3), dims=1, init=0.0))) == Array{Float64, 3}

@testset "slices of $n elements that accumulate in the type of `init`" for n in (16, 17, 2000)
    a = fill(Int8(100), n)
    unknown(x) = Base.inferencebarrier(x)
    for (f, op, v, init) in Any[
            (identity, +, a, 0),
            (identity, +, a, 0.0),
            (identity, +, a, big(0)),
            (identity, +, Vector{Any}(a), 0),
            (identity, +, Any[0.5; a[2:end]], 0.0),
            (identity, +, Vector{Union{Missing,Int8}}(a), 0),
            (identity, +, view(a, :), 0),
            (abs, +, a, 0),
            (unknown, +, a, 0),
            (identity, *, fill(Int32(2), n), 1),
            (identity, Base.mul_prod, fill(0xff, n), 1),
            (identity, +, fill(typemax(Int), n), 0.0),
            (identity, +, fill(1f38, n), 0.0),
            (identity, (m, s) -> m + length(s), fill("ab", n), 0)]
        expected = mapreduce(f, op, v; init)
        A = [v v]
        @test mapreduce(f, op, v; dims=1, init) == [expected]
        @test mapreduce(f, op, A; dims=1, init) == [expected expected]
        @test mapreduce(f, op, PermutedDimsArray(A, (2, 1)); dims=2, init) == [expected; expected;;]
        @test mapreduce(f, op, reshape(A, 1, n, 2); dims=(1, 2), init) == [expected;;; expected]
    end
    bc = Broadcast.instantiate(Broadcast.broadcasted(+, a, Int8(1)))
    @test reduce(+, bc; dims=1, init=0) == [101n]
    # in-place reductions start with the values in the output
    @test sum!([0.0], fill(1f38, n)) == [n * Float64(1f38)]
    @test sum!([0.0], fill(typemax(Int), n)) == [n * Float64(typemax(Int))]
    @test Base.reducedim!(+, [1], a) == [100n + 1]
end

@testset "pairwise summation of long slices" begin
    x = fill(0.1f0, 10^6)
    unknown(x) = Base.inferencebarrier(x)
    for T in (Float32, Union{Missing,Float32}, Real, Any), f in (identity, unknown)
        v = Vector{T}(x)
        @test sum(f, v; dims=1) ≈ [10^5]
        @test sum(f, v; dims=1, init=0f0) ≈ [10^5]
        @test sum!(f, [0f0], v) ≈ [10^5]
    end
end

@testset "empty cases" begin
    A = Matrix{Int}(undef, 0,1)
    @test sum(A) === 0
    @test prod(A) === 1
    @test_throws ["reducing over an empty",
                  "consider supplying `init`"] minimum(A)
    @test_throws "consider supplying `init`" maximum(A)

    @test isequal(sum(A, dims=1), zeros(Int, 1, 1))
    @test isequal(sum(A, dims=2), zeros(Int, 0, 1))
    @test isequal(sum(A, dims=(1, 2)), zeros(Int, 1, 1))
    @test isequal(sum(A, dims=3), zeros(Int, 0, 1))
    @test isequal(prod(A, dims=1), fill(1, 1, 1))
    @test isequal(prod(A, dims=2), fill(1, 0, 1))
    @test isequal(prod(A, dims=(1, 2)), fill(1, 1, 1))
    @test isequal(prod(A, dims=3), fill(1, 0, 1))

    for f in (minimum, maximum)
        @test_throws "reducing over an empty collection is not allowed" f(A, dims=1)
        @test isequal(f(A, dims=2), zeros(Int, 0, 1))
        @test_throws "reducing over an empty collection is not allowed" f(A, dims=(1, 2))
        @test isequal(f(A, dims=3), zeros(Int, 0, 1))
    end
    for f in (findmin, findmax)
        @test_throws ArgumentError f(A, dims=1)
        @test isequal(f(A, dims=2), (zeros(Int, 0, 1), zeros(Int, 0, 1)))
        @test_throws ArgumentError f(A, dims=(1, 2))
        @test isequal(f(A, dims=3), (zeros(Int, 0, 1), zeros(Int, 0, 1)))
        @test_throws ArgumentError f(abs2, A, dims=1)
        @test isequal(f(abs2, A, dims=2), (zeros(Int, 0, 1), zeros(Int, 0, 1)))
        @test_throws ArgumentError f(abs2, A, dims=(1, 2))
        @test isequal(f(abs2, A, dims=3), (zeros(Int, 0, 1), zeros(Int, 0, 1)))
    end

end

## findmin/findmax/minimum/maximum

A = [1.0 5.0 6.0;
     5.0 2.0 4.0]
for (tup, rval, rind) in [((1,), [1.0 2.0 4.0], [CartesianIndex(1,1) CartesianIndex(2,2) CartesianIndex(2,3)]),
                          ((2,), reshape([1.0,2.0], 2, 1), reshape([CartesianIndex(1,1),CartesianIndex(2,2)], 2, 1)),
                          ((1,2), fill(1.0,1,1),fill(CartesianIndex(1,1),1,1))]
    @test findmin(A, dims=tup) == (rval, rind)
    @test findmin!(similar(rval), similar(rind), A) == (rval, rind)
    @test isequal(minimum(A, dims=tup), rval)
    @test isequal(minimum!(similar(rval), A), rval)
    @test isequal(minimum!(copy(rval), A, init=false), rval)
end

for (tup, rval, rind) in [((1,), [5.0 5.0 6.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
                          ((2,), reshape([6.0,5.0], 2, 1), reshape([CartesianIndex(1,3),CartesianIndex(2,1)], 2, 1)),
                          ((1,2), fill(6.0,1,1),fill(CartesianIndex(1,3),1,1))]
    @test findmax(A, dims=tup) == (rval, rind)
    @test findmax!(similar(rval), similar(rind), A) == (rval, rind)
    @test isequal(maximum(A, dims=tup), rval)
    @test isequal(maximum!(similar(rval), A), rval)
    @test isequal(maximum!(copy(rval), A, init=false), rval)
end

@testset "findmin!/findmax! with init=false" begin
    # the old value and index stay unless there is a better value
    @test findmin!([1], [7], [3, 4], init=false) == ([1], [7])
    @test findmin!([3], [7], [4, 3], init=false) == ([3], [7])
    @test findmin!([5], [7], [4, 3], init=false) == ([3], [2])
    @test findmax!([5], [7], [3, 4], init=false) == ([5], [7])
    @test findmax!([4], [7], [4, 3], init=false) == ([4], [7])
    @test findmax!([1], [7], [3, 4], init=false) == ([4], [2])
    # also if the old index is 0
    @test findmin!([1], [0], [3, 4], init=false) == ([1], [0])
    @test findmax!([5], [0], [3, 4], init=false) == ([5], [0])
    # unordered values
    @test isequal(findmin!([NaN], [7], [3.0, 4.0], init=false), ([NaN], [7]))
    @test isequal(findmax!([3.0], [7], [4.0, NaN], init=false), ([NaN], [2]))
    @test isequal(findmin!([missing], [7], [3, NaN], init=false), ([missing], [7]))
    # nothing to reduce
    @test findmin!([1], [7], Int[], init=false) == ([1], [7])
    @test findmax!([1], [7], Int[], init=false) == ([1], [7])

    A = [1 5 6;
         5 2 4]
    I0 = CartesianIndex(7, 7)
    @test findmin!([3 1 4], [I0 I0 I0], A, init=false) ==
        ([1 1 4], [CartesianIndex(1, 1) I0 I0])
    @test findmin!([0; 3;;], [I0; I0;;], A, init=false) ==
        ([0; 2;;], [I0; CartesianIndex(2, 2);;])
    @test findmax!([3 7 6], [I0 I0 I0], A, init=false) ==
        ([5 7 6], [CartesianIndex(2, 1) I0 I0])
    @test findmax!([8; 4;;], [I0; I0;;], A, init=false) ==
        ([8; 5;;], [I0; CartesianIndex(2, 1);;])
end

@testset "findmin/findmax transformed arguments, numeric values" begin
    A = [1.0 -5.0 -6.0;
         -5.0 2.0 4.0]
    TA = [((1,), [1.0 2.0 4.0], [CartesianIndex(1,1) CartesianIndex(2,2) CartesianIndex(2,3)]),
          ((2,), reshape([1.0, 2.0], 2, 1), reshape([CartesianIndex(1,1), CartesianIndex(2,2)], 2, 1)),
          ((1,2), fill(1.0,1,1), fill(CartesianIndex(1,1),1,1))]
    TA2 = [((1,), [1.0 4.0 16.0], [CartesianIndex(1,1) CartesianIndex(2,2) CartesianIndex(2,3)]),
           ((2,), reshape([1.0, 4.0], 2, 1), reshape([CartesianIndex(1,1), CartesianIndex(2,2)], 2, 1)),
           ((1,2), fill(1.0,1,1), fill(CartesianIndex(1,1),1,1))]
    TAc = [((1,), [0.28366218546322625 -0.4161468365471424 -0.6536436208636119], [CartesianIndex(2,1) CartesianIndex(2,2) CartesianIndex(2,3)]),
           ((2,), reshape([0.28366218546322625, -0.6536436208636119], 2, 1), reshape([CartesianIndex(1,2), CartesianIndex(2,3)], 2, 1)),
           ((1,2), fill(-0.6536436208636119,1,1), fill(CartesianIndex(2,3),1,1))]
    for (f, At) in ((abs, TA), (abs2, TA2), (cos, TAc))
        A′ = map(f, A)
        for (tup, rval, rind) in At
            (rval′, rind′) = findmin(f, A, dims=tup)
            @test all(rval′ .≈ rval)
            @test rind′ == rind
            @test findmin(f, A, dims=tup) == (rval, rind)
            @test (rval′, rind′) == findmin(A′, dims=tup)
        end
    end

    TA = [((1,), [5.0 5.0 6.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
          ((2,), reshape([6.0,5.0], 2, 1), reshape([CartesianIndex(1,3), CartesianIndex(2,1)], 2, 1)),
          ((1,2), fill(6.0,1,1),fill(CartesianIndex(1,3),1,1))]
    TA2 = [((1,), [25.0 25.0 36.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
           ((2,), reshape([36.0, 25.0], 2, 1), reshape([CartesianIndex(1,3), CartesianIndex(2,1)], 2, 1)),
           ((1,2), fill(36.0,1,1), fill(CartesianIndex(1,3),1,1))]
    TAc = [((1,), [0.5403023058681398 0.28366218546322625 0.960170286650366], [CartesianIndex(1,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
           ((2,), reshape([0.960170286650366, 0.28366218546322625], 2, 1), reshape([CartesianIndex(1,3), CartesianIndex(2,1)], 2, 1)),
           ((1,2), fill(0.960170286650366,1,1), fill(CartesianIndex(1,3),1,1))]
    for (f, At) in ((abs, TA), (abs2, TA2), (cos, TAc))
        A′ = map(f, A)
        for (tup, rval, rind) in At
            (rval′, rind′) = findmax(f, A, dims=tup)
            @test all(rval′ .≈ rval)
            @test rind′ == rind
            @test findmax(f, A, dims=tup) == (rval, rind)
            @test (rval′, rind′) == findmax(A′, dims=tup)
        end
    end
end

# findmin/findmax function arguments: output type inference
@testset "findmin/findmax output type inference" begin
    A = ["1" "22"; "333" "4444"]
    for (tup, rval, rind) in [((1,), [1 2], [CartesianIndex(1, 1) CartesianIndex(1, 2)]),
                              ((2,), reshape([1, 3], 2, 1), reshape([CartesianIndex(1, 1), CartesianIndex(2, 1)], 2, 1)),
                              ((1,2), fill(1,1,1), fill(CartesianIndex(1,1),1,1))]
        rval′, rind′ = findmin(length, A, dims=tup)
        @test (rval, rind) == (rval′, rind′)
        @test typeof(rval′) == Matrix{Int}
    end
    for (tup, rval, rind) in [((1,), [3 4], [CartesianIndex(2, 1) CartesianIndex(2, 2)]),
                              ((2,), reshape([2, 4], 2, 1), reshape([CartesianIndex(1, 2), CartesianIndex(2, 2)], 2, 1)),
                              ((1,2), fill(4,1,1), fill(CartesianIndex(2,2),1,1))]
        rval′, rind′ = findmax(length, A, dims=tup)
        @test (rval, rind) == (rval′, rind′)
        @test typeof(rval) == Matrix{Int}
    end
    B = [1.5 1.0; 5.5 6.0]
    for (tup, rval, rind) in [((1,), [3//2 1//1], [CartesianIndex(1, 1) CartesianIndex(1, 2)]),
                              ((2,), reshape([1//1, 11//2], 2, 1), reshape([CartesianIndex(1, 2), CartesianIndex(2, 1)], 2, 1)),
                              ((1,2), fill(1//1,1,1), fill(CartesianIndex(1,2),1,1))]
        rval′, rind′ = findmin(Rational, B, dims=tup)
        @test (rval, rind) == (rval′, rind′)
        @test typeof(rval) == Matrix{Rational{Int}}
        rval′, rind′ = findmin(Rational ∘ abs ∘ complex, B, dims=tup)
        @test (rval, rind) == (rval′, rind′)
        @test typeof(rval) == Matrix{Rational{Int}}
    end
end

@testset "findmin/findmax if `f` returns values of different types" begin
    half(x) = x > 0 ? x / 2 : 0
    pos(x) = x < 0 ? 0 : x
    big_missing(x) = x > 3 ? missing : x
    @testset for (f, A, Tmin, Tmax) in Any[
            (half, [-1 2 0; 3 4 5], Float64, Float64),
            (half, [-1 -2; -3 -4], Int, Int),
            (pos, [1.5 -2.0; -1.0 3.0], Float64, Float64),
            (pos, [-1.5 -2.0; 1.0 3.5], Int, Float64),
            (big_missing, [1.0 3.0; 4.0 2.0], Union{Missing,Float64}, Union{Missing,Float64}),
            (big_missing, [1.0 3.0; 2.0 2.0], Float64, Float64),
            (x -> ismissing(x) ? x : cos(x), [missing 1; 2 3], Union{Missing,Float64}, Union{Missing,Float64}),
            (x -> x > 3 ? 1e300x : x, Float32[1 2; 4 5], Float32, Float64),
            # the values are too close to each other for a Float32
            (x -> x == 1 ? x : x == 2 ? 0.1 : 0.1000000005, Float32[1 2; 1 3], Float64, Float64),
            # promotion would throw or change the values
            (x -> x > 3 ? -1 : x, UInt[1 5; 3 2], Integer, UInt),
            (x -> x > 3 ? -1 : x, Rational{UInt}[1 5; 3 2], Real, Rational{UInt}),
            (x -> x > 3 ? 2^24 + x : Float32(x), [1 5; 3 2], Float32, Real),
            # no `f`, but the elements have different types
            (identity, Union{Int,Float64}[1 0.5; 2 3], Float64, Int),
            (identity, Union{Int,Float64}[1.0 2; 0.5 3], Float64, Float64),
            (abs, Real[1 -2; 2.5 3], Real, Real),
        ]
        B = Array{Any}(map(f, A)) # can hold all values as they are
        for (op, T) in ((findmin, Tmin), (findmax, Tmax)), dims in (1, 2)
            rval, rind = op(f, A; dims)
            @test isequal((rval, rind), op(B; dims))
            dims == 1 && @test typeof(rval) == Matrix{T}
        end
    end
    @test argmin(Union{Int,Float64}[1 0.5], dims=2) == [CartesianIndex(1, 2);;]
    @test findmax(half, [-1, 3, 2], dims=1) == ([1.5], [2])
    @test findmax(half, [-1 3; 2 1], dims=(1, 2)) == ([1.5;;], [CartesianIndex(1, 2);;])
    @test findmax(half, [-1 3], dims=3) == ([0 1.5], [CartesianIndex(1, 1) CartesianIndex(1, 2)])
    # the type of the result is still known if `f` always returns the same type
    for A in (rand(-5:5, 3, 3), rand(3, 3), Union{Missing,Float64}[1 missing; 2 3]), f in (identity, abs2, inv)
        @test typeof(@inferred(findmin(f, A, dims=1))[1]) == typeof(@inferred(findmax(f, A, dims=1))[1]) ==
            Matrix{Base.promote_op(f, eltype(A))}
    end
end


@testset "missing in findmin/findmax" begin
    B = [1.0 missing NaN;
         5.0 NaN missing]
    B′ = [1.0 missing -NaN;
          -5.0 NaN missing]
    for (tup, rval, rind) in [(1, [5.0 missing missing], [CartesianIndex(2, 1) CartesianIndex(1, 2) CartesianIndex(2, 3)]),
                              (2, [missing; missing],    [CartesianIndex(1, 2) CartesianIndex(2, 3)] |> permutedims)]
        (rval′, rind′) = findmax(B, dims=tup)
        @test all(rval′ .=== rval)
        @test all(rind′ .== rind)
        @test all(maximum(B, dims=tup) .=== rval)
        @test isequal(findmax(abs, B′, dims=tup), (rval′, rind′))
    end

    for (tup, rval, rind) in [(1, [1.0 missing missing], [CartesianIndex(1, 1) CartesianIndex(1, 2) CartesianIndex(2, 3)]),
                              (2, [missing; missing],    [CartesianIndex(1, 2) CartesianIndex(2, 3)] |> permutedims)]
        (rval′, rind′) = findmin(B, dims=tup)
        @test all(rval′ .=== rval)
        @test all(rind′ .== rind)
        @test all(minimum(B, dims=tup) .=== rval)
        @test isequal(findmin(abs, B′, dims=tup), (rval′, rind′))
    end
end

@testset "reducedim_init min/max unorderable handling" begin
    x = Any[1.0, NaN]
    y = [1, missing]
    for (v, rval1, rval2) in [(x, [NaN], x),
                              (y, [missing], y),
                              (Any[1. NaN; 1. 1.], Any[1. NaN], Any[NaN, 1.])]
        for f in (minimum, maximum)
            @test all(f(v, dims=1) .=== rval1)
            @test all(f(v, dims=2) .=== rval2)
        end
    end
end

#issue #23209

A = [1.0 3.0 6.0;
     NaN 2.0 4.0]
for (tup, rval, rind) in [((1,), [NaN 2.0 4.0], [CartesianIndex(2,1) CartesianIndex(2,2) CartesianIndex(2,3)]),
                          ((2,), reshape([1.0, NaN], 2, 1), reshape([CartesianIndex(1,1),CartesianIndex(2,1)], 2, 1)),
                          ((1,2), fill(NaN,1,1),fill(CartesianIndex(2,1),1,1))]
    @test isequal(findmin(A, dims=tup), (rval, rind))
    @test isequal(findmin(abs, A, dims=tup), (rval, rind))
    @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
    @test isequal(minimum(A, dims=tup), rval)
    @test isequal(minimum!(similar(rval), A), rval)
    @test isequal(minimum!(copy(rval), A, init=false), rval)
    @test isequal(Base.reducedim!(min, copy(rval), A), rval)
end

for (tup, rval, rind) in [((1,), [NaN 3.0 6.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
                          ((2,), reshape([6.0, NaN], 2, 1), reshape([CartesianIndex(1,3),CartesianIndex(2,1)], 2, 1)),
                          ((1,2), fill(NaN,1,1),fill(CartesianIndex(2,1),1,1))]
    @test isequal(findmax(A, dims=tup), (rval, rind))
    @test isequal(findmax(abs, A, dims=tup), (rval, rind))
    @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
    @test isequal(maximum(A, dims=tup), rval)
    @test isequal(maximum!(similar(rval), A), rval)
    @test isequal(maximum!(copy(rval), A, init=false), rval)
    @test isequal(Base.reducedim!(max, copy(rval), A), rval)
end

# issue #28320
@testset "reducedim issue with abstract complex arrays" begin
    let A = Complex[1.5 0.5]
        @test mapreduce(abs2, +, A, dims=2) == reshape([2.5], 1, 1)
        @test sum(abs2, A, dims=2) == reshape([2.5], 1, 1)
        @test prod(abs2, A, dims=2) == reshape([0.5625], 1, 1)
        @test maximum(abs2, A, dims=2) == reshape([2.25], 1, 1)
        @test minimum(abs2, A, dims=2) == reshape([0.25], 1, 1)
        @test findmin(abs2, A, dims=2) == (fill(0.25, 1, 1), fill(CartesianIndex(1, 2), 1, 1))
        @test findmax(abs2, A, dims=2) == (fill(2.25, 1, 1), fill(CartesianIndex(1, 1), 1, 1))
    end
end

@testset "NaN in findmin/findmax/minimum/maximum" begin
    A = [1.0 NaN 6.0;
         NaN 2.0 4.0]
    A′ = [-1.0 NaN -6.0;
          NaN -2.0 4.0]
    for (tup, rval, rind) in [((1,), [NaN NaN 4.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(2,3)]),
                              ((2,), reshape([NaN, NaN], 2, 1), reshape([CartesianIndex(1,2),CartesianIndex(2,1)], 2, 1)),
                              ((1,2), fill(NaN,1,1),fill(CartesianIndex(2,1),1,1))]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(abs, A′, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((1,), [NaN NaN 6.0], [CartesianIndex(2,1) CartesianIndex(1,2) CartesianIndex(1,3)]),
                              ((2,), reshape([NaN, NaN], 2, 1), reshape([CartesianIndex(1,2),CartesianIndex(2,1)], 2, 1)),
                              ((1,2), fill(NaN,1,1),fill(CartesianIndex(2,1),1,1))]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(abs, A′, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end
end

@testset "+/-Inf in findmin/findmax/minimum/maximum" begin
    A = [Inf -Inf Inf  -Inf;
         Inf  Inf -Inf -Inf]
    A′ = [1 0 1 0;
          1 1 0 0]
    for (tup, rval, rind) in [((1,), [Inf -Inf -Inf -Inf], [CartesianIndex(1,1) CartesianIndex(1,2) CartesianIndex(2,3) CartesianIndex(1,4)]),
                              ((2,), reshape([-Inf -Inf], 2, 1), reshape([CartesianIndex(1,2),CartesianIndex(2,3)], 2, 1)),
                              ((1,2), fill(-Inf,1,1),fill(CartesianIndex(1,2),1,1))]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(x -> x == 1 ? Inf : -Inf, A′, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((1,), [Inf Inf Inf -Inf], [CartesianIndex(1,1) CartesianIndex(2,2) CartesianIndex(1,3) CartesianIndex(1,4)]),
                              ((2,), reshape([Inf Inf], 2, 1), reshape([CartesianIndex(1,1),CartesianIndex(2,1)], 2, 1)),
                              ((1,2), fill(Inf,1,1),fill(CartesianIndex(1,1),1,1))]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(x -> x == 1 ? Inf : -Inf, A′, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end
end

@testset "BigInt in findmin/findmax/minimum/maximum" begin
    A = [BigInt(10)]
    A′ = [BigInt(1)]
    for (tup, rval, rind) in [((2,), [BigInt(10)], [1])]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(x -> 10^x, A′, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((2,), [BigInt(10)], [1])]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(x -> 10^x, A′, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end

    A = [BigInt(-10)]
    for (tup, rval, rind) in [((2,), [BigInt(-10)], [1])]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(x -> -(x + 20), A, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((2,), [BigInt(-10)], [1])]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(x -> -(x + 20), A, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end

    A = [BigInt(10) BigInt(-10)]
    A′ = [BigInt(1) BigInt(10)]
    for (tup, rval, rind) in [((2,), reshape([BigInt(-10)], 1, 1), reshape([CartesianIndex(1,2)], 1, 1))]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(x -> x == 1 ? 10^x : x - 20, A′, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((2,), reshape([BigInt(10)], 1, 1), reshape([CartesianIndex(1,1)], 1, 1))]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(x -> x == 1 ? 10^x : x - 20, A′, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end
end

@testset "String in findmin/findmax/minimum/maximum" begin
    A = ["a", "b"]
    for (tup, rval, rind) in [((1,), ["a"], [1])]
        @test isequal(findmin(A, dims=tup), (rval, rind))
        @test isequal(findmin(x -> (x^2)[1:1], A, dims=tup), (rval, rind))
        @test isequal(findmin!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(minimum(A, dims=tup), rval)
        @test isequal(minimum!(similar(rval), A), rval)
        @test isequal(minimum!(copy(rval), A, init=false), rval)
    end

    for (tup, rval, rind) in [((1,), ["b"], [2])]
        @test isequal(findmax(A, dims=tup), (rval, rind))
        @test isequal(findmax(x -> (x^2)[1:1], A, dims=tup), (rval, rind))
        @test isequal(findmax!(similar(rval), similar(rind), A), (rval, rind))
        @test isequal(maximum(A, dims=tup), rval)
        @test isequal(maximum!(similar(rval), A), rval)
        @test isequal(maximum!(copy(rval), A, init=false), rval)
    end
end

# issue #6672
@test sum(Real[1 2 3; 4 5.3 7.1], dims=2) == reshape([6, 16.4], 2, 1)
@test sum(Any[1 2;3 4], dims=1) == [4 6]
@test sum(Vector{Int}[[1,2],[4,3]], dims=1)[1] == [5,5]

@testset "Issue #10461. region=$region" for region in Any[-1, 0, (-1, 2), [0, 1], (1,-2,3), [0 1;
                                                     2 3], "hello"]
    Areduc = rand(3, 4, 5, 6)

    @test_throws ArgumentError sum(Areduc, dims=region)
    @test_throws ArgumentError prod(Areduc, dims=region)
    @test_throws ArgumentError maximum(Areduc, dims=region)
    @test_throws ArgumentError minimum(Areduc, dims=region)
    @test_throws ArgumentError sum(abs, Areduc, dims=region)
    @test_throws ArgumentError sum(abs2, Areduc, dims=region)
    @test_throws ArgumentError maximum(abs, Areduc, dims=region)
    @test_throws ArgumentError minimum(abs, Areduc, dims=region)
end

@testset "unsigned region beyond typemax(Int)" begin
    @test sum([1, 2], dims=UInt(typemax(Int)) + 1) == [1, 2]
    @test maximum([1, 2], dims=UInt(typemax(Int)) + 1) == [1, 2]
end

# issue #26488
@testset "don't map over initial values not provided" begin
    @test sum(x->x+1, [1], dims=1)[1] === sum(x->x+1, [1]) === 2
    @test prod(x->x+1, [1], dims=1)[1] === prod(x->x+1, [1]) === 2
    @test mapreduce(x->x+1, +, [1], dims=1)[1] === mapreduce(x->x+1, +, [1]) === 2
    @test mapreduce(x->x+1, *, [1], dims=1)[1] === mapreduce(x->x+1, *, [1]) === 2
    @test mapreduce(!, &, [false], dims=1)[1] === mapreduce(!, &, [false]) === true
    @test mapreduce(!, |, [true], dims=1)[1] === mapreduce(!, |, [true]) === false
    @test mapreduce(x->1/x, max, [1], dims=1)[1] === mapreduce(x->1/x, max, [1]) === 1.0
    @test mapreduce(x->-1/x, min, [1], dims=1)[1] === mapreduce(x->-1/x, min, [1]) === -1.0
end

# check type of result
@testset "type of sum(::Array{$T}" for T in [UInt8, Int8, Int32, Int64, BigInt]
    result = sum(T[1 2 3; 4 5 6; 7 8 9], dims=2)
    @test result == hcat([6, 15, 24])
    @test eltype(result) === (T <: Base.BitSignedSmall ? Int :
                              T <: Base.BitUnsignedSmall ? UInt :
                              T)
end

@testset "argmin/argmax" begin
    B = reshape(3^3:-1:1, (3, 3, 3))
    @test B[argmax(B, dims=[2, 3])] == @inferred(maximum(B, dims=[2, 3]))
    @test B[argmin(B, dims=[2, 3])] == @inferred(minimum(B, dims=[2, 3]))
end

@testset "careful with @inbounds" begin
    Base.@propagate_inbounds f(x) = x == 2 ? x[-10000] : x
    Base.@propagate_inbounds op(x,y) = x[-10000] + y[-10000]
    for (arr, dims) in (([1,1,2], 1), ([1 1 2], 2), ([ones(Int,256);2], 1))
        @test_throws BoundsError mapreduce(f, +, arr)
        @test_throws BoundsError mapreduce(f, +, arr; dims)
        @test_throws BoundsError mapreduce(f, +, arr; dims, init=0)
        @test_throws BoundsError mapreduce(identity, op, arr)
        try
            #=@test_throws BoundsError=# mapreduce(identity, op, arr; dims)
        catch ex
            @test_broken ex isa BoundsError
        end
        @test_throws BoundsError mapreduce(identity, op, arr; dims, init=0)

        @test_throws BoundsError findmin(f, arr)
        @test_throws BoundsError findmin(f, arr; dims)

        @test_throws BoundsError mapreduce(f, max, arr)
        @test_throws BoundsError mapreduce(f, max, arr; dims)
        @test_throws BoundsError mapreduce(f, max, arr; dims, init=0)
    end
end

@testset "in-place reductions with mismatched dimensionalities" begin
    B = reshape(1:24, 4, 3, 2)
    for R in (fill(0, 4), fill(0, 4, 1), fill(0, 4, 1, 1))
        @test @inferred(maximum!(R, B)) == reshape(21:24, size(R))
        @test @inferred(minimum!(R, B)) == reshape(1:4, size(R))
        @test @inferred(extrema!(fill((0,0), size(R)), B)) == reshape(tuple.(1:4, 21:24), size(R))
    end
    for R in (fill(0, 1, 3), fill(0, 1, 3, 1))
        @test @inferred(maximum!(R, B)) == reshape(16:4:24, size(R))
        @test @inferred(minimum!(R, B)) == reshape(1:4:9, size(R))
        @test @inferred(extrema!(fill((0,0), size(R)), B)) == reshape(tuple.(1:4:9, 16:4:24), size(R))
    end
    for (ini, f!) in zip((0,0,(0,0)), (maximum!, minimum!, extrema!))
        @test_throws DimensionMismatch f!(fill(ini, 4, 1, 1, 1), B)
        @test_throws DimensionMismatch f!(fill(ini, 1, 3, 1, 1), B)
        @test_throws DimensionMismatch f!(fill(ini, 1, 1, 2, 1), B)
    end
end

function unordered_test_for_extrema(a; dims_test = ((), 1, 2, (1,2), 3))
    for dims in dims_test
        vext = extrema(a; dims)
        vmin, vmax = minimum(a; dims), maximum(a; dims)
        @test isequal(extrema!(copy(vext), a), vext)
        @test all(x -> isequal(x[1], x[2:3]), zip(vext,vmin,vmax))
    end
end
@testset "0.0,-0.0 test for extrema with dims" begin
    @test extrema([-0.0;0.0], dims = 1)[1] === (-0.0,0.0)
    @test tuple(extrema([-0.0;0.0], dims = 2)...) === ((-0.0, -0.0), (0.0, 0.0))
end
@testset "NaN/missing test for extrema with dims #43599" begin
    for sz = (3, 10, 100)
        for T in (Int, Float64, BigFloat, BigInt)
            Aₘ = Matrix{Union{T, Missing}}(rand(-sz:sz, sz, sz))
            Aₘ[rand(1:sz*sz, sz)] .= missing
            unordered_test_for_extrema(Aₘ)
            if T <: AbstractFloat
                Aₙ = map(i -> ismissing(i) ? T(NaN) : i, Aₘ)
                unordered_test_for_extrema(Aₙ)
                p = rand(1:sz*sz, sz)
                Aₘ[p] .= NaN
                unordered_test_for_extrema(Aₘ)
            end
        end
    end
end

@testset "minimum/maximum over dims with missing (#35308)" begin
    for T in (Int, Float64, BigInt, BigFloat)
        x = Union{T, Missing}[1 missing; 2 missing]
        @test isequal(minimum(x, dims=1), reshape([1, missing], 1, :))
        @test isequal(maximum(x, dims=1), reshape([2, missing], 1, :))
        @test isequal(minimum(x, dims=2), reshape([missing, missing], :, 1))
        @test isequal(maximum(x, dims=2), reshape([missing, missing], :, 1))
    end
    x = [missing missing; missing missing]
    @test isequal(maximum(x, dims=1), [missing missing])
    @test isequal(minimum(x, dims=2), reshape([missing, missing], :, 1))
    @test isequal(extrema(x, dims=1), [(missing, missing) (missing, missing)])
end

@testset "minimum/maximum/extrema over dims with unordered values from `f`" begin
    # `f` gives `missing` only in some of the slices, and the eltype of `A` does not allow it
    f(x) = x < 3 ? missing : x
    for T in (Float64, BigInt, Any)
        A = T[1 3 5; 2 4 1]
        for dims in (1, 2, (1, 2), 3)
            B = map(f, A)
            for op in (minimum, maximum, extrema)
                @test isequal(op(f, A; dims), op(B; dims))
            end
            @test isequal(mapreduce(f, min, A; dims), minimum(B; dims))
            @test isequal(mapreduce(f, max, A; dims), maximum(B; dims))
        end
        S = Union{Missing, T}
        @test eltype(minimum(f, A; dims=1)) == S
        @test eltype(maximum(f, A; dims=1)) == S
        @test eltype(extrema(f, A; dims=1)) == Tuple{S, S}
    end
    # more than 16 elements in a contiguous slice
    A = reshape(1:60, 20, 3)
    g(x) = x == 21 ? missing : -x
    @test isequal(minimum(g, A; dims=1), [-20 missing -60])
    @test isequal(maximum(g, A; dims=1), [-1 missing -41])
    @test isequal(extrema(g, A; dims=1), [(-20, -1) (missing, missing) (-60, -41)])
    # `f` changes the type
    A = ["a" missing; "bb" "c"]
    @test isequal(minimum(x -> ismissing(x) ? x : length(x), A; dims=1), [1 missing])
    @test isequal(maximum(x -> ismissing(x) ? x : length(x), A; dims=1), [2 missing])
    @test isequal(extrema(x -> ismissing(x) ? x : length(x), A; dims=1), [(1, 2) (missing, missing)])
    # all values in the first slice are unordered, but not all of them are `missing`
    A = [1 2; 3 4]
    h(x) = x == 1 ? NaN : x == 2 ? missing : x
    for (f, A) in ((h, A), (identity, Any[NaN missing; 3 4]))
        @test isequal(minimum(f, A; dims=1), [NaN missing])
        @test isequal(maximum(f, A; dims=1), [NaN missing])
        @test isequal(extrema(f, A; dims=1), [(NaN, NaN) (missing, missing)])
    end
end

# issue #26709
@testset "dimensional reduce with custom non-bitstype types" begin
    struct Variable
        name::Symbol
    end
    struct AffExpr
        vars::Vector{Variable}
    end
    Base.zero(::Union{Variable, Type{Variable}, AffExpr}) = AffExpr(Variable[])
    Base.:+(v::Variable, w::Variable) = AffExpr([v, w])
    Base.:+(aff::AffExpr, v::Variable) = AffExpr([aff.vars; v])
    Base.:+(aff1::AffExpr, aff2::AffExpr) = AffExpr([aff1.vars; aff2.vars])
    Base.:(==)(a::Variable, b::Variable) = a.name == b.name
    Base.:(==)(a::AffExpr, b::AffExpr) = a.vars == b.vars

    @test sum([Variable(:x), Variable(:y)], dims=1) == [AffExpr([Variable(:x), Variable(:y)])]
end

# count
@testset "count: throw on non-bool types" begin
    @test_throws TypeError count([1], dims=1)
    @test_throws TypeError count!([1], [1])
end

@test @inferred(UInt16, count(false:true, dims=:, init=0x0000)) === 1
@test @inferred(count(isodd, reshape(1:9, 3, 3), dims=:, init=Int128(0))) === Int128(5)

@testset "reduced_index for BigInt (issue #39995)" begin
    for T in [Int8, Int16, Int32, Int64, Int128, BigInt]
        r = T(1):T(2)
        ax = axes(r, 1)
        axred = Base.reduced_index(ax)
        @test axred == Base.OneTo(1)
        @test typeof(axred) === typeof(ax)
        r_red = reduce(+, r, dims = 1)
        @test eltype(r_red) == T
        @test r_red == [3]
    end
end

@testset "type stability (issue #43461)" begin
    @test (@inferred maximum(Float64, reshape(1:4,2,:); dims = 2)) == reshape([3,4],2,1)
end

@testset "minimum/maximum/extrema over dims with missing if `f` changes the type" begin
    skip(f) = x -> ismissing(x) ? x : f(x)
    for (T, f, S) in ((Int8, x -> 1000x, Int),
                      (Int8, x -> Base.inferencebarrier(1000x), Int),
                      (Int, x -> x / 2, Float64),
                      (Float64, skip(x -> Int64(2)^60 + Int64(x)), Int64),
                      (Int, skip(x -> big(x)^30), BigInt))
        A = Union{Missing, T}[missing 5 3; 1 6 2]
        B = Union{Missing, S}[f(x) for x in A]
        for op in (minimum, maximum, extrema)
            for dims in (1, 2, 3)
                @test isequal(op(f, A; dims), op(B; dims))
            end
            @test eltype(op(f, A; dims=1)) == eltype(op(B; dims=1))
        end
    end
    # more than 16 elements in a contiguous slice
    A = Matrix{Union{Missing, Int8}}(reshape(1:60, 20, 3))
    A[1] = missing
    @test isequal(minimum(x -> 1000x, A; dims=1), [missing 21000 41000])
    @test isequal(maximum(x -> 1000x, A; dims=1), [missing 40000 60000])
    @test isequal(extrema(x -> 1000x, A; dims=1), [(missing, missing) (21000, 40000) (41000, 60000)])
    # `f` returns unordered values for elements that are ordered
    A = [missing 5 3; 1 6 2]
    for f in (skip(x -> x == 5 ? NaN : x / 4), skip(x -> x == 5 ? missing : isodd(x)))
        B = map(f, A)
        @test isequal(minimum(f, A; dims=1), minimum(B; dims=1))
        @test isequal(maximum(f, A; dims=1), maximum(B; dims=1))
        @test isequal(extrema(f, A; dims=1), extrema(B; dims=1))
    end
    # some values fit into the array type only after a conversion
    A = [missing -1.0; 2.5 2.5]
    @test isequal(maximum(skip(x -> x > 0 ? x : 0), A; dims=1), [missing 2.5])
    A = Union{Missing, Int, Float64}[missing 1; 2.5 0.5]
    @test isequal(minimum(A; dims=1), [missing 0.5])
end

@testset "Min/Max initialization test" begin
    A = Vector{Union{Missing,Int}}(1:4)
    A[2] = missing
    @test_broken @inferred(minimum(exp, A; dims = 1))[1] === missing
    @test_broken @inferred(maximum(exp, A; dims = 1))[1] === missing
    @test_broken @inferred(extrema(exp, A; dims = 1))[1] === (missing, missing)
end
