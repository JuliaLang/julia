# This file is a part of Julia. License is MIT: https://julialang.org/license

using Base.Checked: checked_length
using InteractiveUtils: code_llvm

isdefined(Main, :OffsetArrays) || @eval Main include("testhelpers/OffsetArrays.jl")
using .Main.OffsetArrays

@testset "range construction" begin
    @test_throws ArgumentError range(start=1, step=1, stop=2, length=10)
    @test_throws ArgumentError range(start=1, step=1, stop=10, length=11)

    r = 3.0:2:11
    @test r == range(start=first(r), step=step(r), stop=last(r)                  )
    @test r == range(start=first(r), step=step(r),               length=length(r))
    @test r == range(start=first(r),               stop=last(r), length=length(r))
    @test r == range(                step=step(r), stop=last(r), length=length(r))

    r = 4:9
    @test r === range(start=first(r), stop=last(r)                  )
    @test r === range(start=first(r),               length=length(r))
    @test r === range(                stop=last(r), length=length(r))
    @test r === range(first(r),       last(r)                       )
    # the next ones use ==, because it changes the eltype
    @test r ==  range(first(r),       last(r),      length(r)       )
    @test r ==  range(start=first(r), stop=last(r), length=length(r))
    @test r === range(                stop=last(r), length=length(r))

    r = 1:5
    o = Base.OneTo(5)
    let start=first(r), step=step(r), stop=last(r), length=length(r)
        @test o === range(;              stop        )
        @test o === range(;                    length)
        @test r === range(; start,       stop        )
        @test r === range(;              stop, length)
        # the next three lines uses ==, because it changes the eltype
        @test r ==  range(; start,       stop, length)
        @test r ==  range(; start, step,       length)
        @test r ==  range(; stop=Float64(stop))
    end

    for T = (Int8, UInt32, Float64, Char)
        @test typeof(range(start=T(5), length=3)) === typeof(range(stop=T(5), length=3))
        @test typeof(range(start=T(5), length=Int8(3))) === typeof(range(stop=T(5), length=Int8(3)))
    end
    let T = Rational{Int16}
        @test typeof(range(start=T(5), length=Int16(3))) === typeof(range(stop=T(5), length=Int16(3)))
    end


    @test first(10:3) === 10
    @test last(10:3) === 9
    @test step(10:3) === 1
    @test isempty(10:3)

    @test first(10:2:3) === 10
    @test last(10:2:3) === 9
    @test step(10:2:3) === 2
    @test isempty(10:2:3)

    @test first(10:0.2:3) === 10.0
    @test last(10:0.2:3) === 9.8
    @test step(10:0.2:3) === 0.2
    @test isempty(10:0.2:3)

    unitrangeerrstr = "promotion of types Char and Char failed to change any arguments"
    @test_throws unitrangeerrstr UnitRange('a', 'b')

    @test step(false:true) === true # PR 56405
    @test eltype((false:true) + (Int8(0):Int8(1))) === Int8
    @test eltype((false:true:true) + (Int8(0):Int8(1))) === Int8
end

using Dates, Random
isdefined(Main, :PhysQuantities) || @eval Main include("testhelpers/PhysQuantities.jl")
using .Main.PhysQuantities

# Compare precision in a manner sensitive to subnormals, which lose
# precision compared to widening.
function cmp_sn(w, hi, lo, slopbits=0)
    if !isfinite(hi)
        if abs(w) > floatmax(typeof(hi))
            return isinf(hi) && sign(w) == sign(hi)
        end
        if isnan(w) && isnan(hi)
            return true
        end
        return w == hi
    end
    if abs(w) < subnormalmin(typeof(hi))
        return (hi == zero(hi) || abs(w - widen(hi)) < abs(w)) && lo == zero(hi)
    end
    # Compare w == hi + lo unless `lo` issubnormal
    z = widen(hi) + widen(lo)
    if !issubnormal(lo) && lo != 0
        if slopbits == 0
            return z == w
        end
        wr, zr = roundshift(w, slopbits), roundshift(z, slopbits)
        return max(wr-1, zero(wr)) <= zr <= wr+1
    end
    # round w to the same number of bits as z
    zu = asbits(z)
    wu = asbits(w)
    lastbit = false
    while zu > 0 && !isodd(zu)
        lastbit = isodd(wu)
        zu = zu >> 1
        wu = wu >> 1
    end
    return wu <= zu <= wu + lastbit
end

asbits(x) = reinterpret(Base.uinttype(typeof(x)), x)

function roundshift(x, n)
    xu = asbits(x)
    lastbit = false
    for i = 1:n
        lastbit = isodd(xu)
        xu = xu >> 1
    end
    xu + lastbit
end

subnormalmin(::Type{T}) where T = reinterpret(T, Base.uinttype(T)(1))

function highprec_pair(x, y)
    slopbits = (Base.Math.significand_bits(typeof(widen(x))) + 1) -
        2*(Base.Math.significand_bits(typeof(x)) + 1)
    hi, lo = Base.add12(x, y)
    @test cmp_sn(widen(x) + widen(y), hi, lo)
    hi, lo = Base.mul12(x, y)
    @test cmp_sn(widen(x) * widen(y), hi, lo)
    y == 0 && return nothing
    hi, lo = Base.div12(x, y)
    @test cmp_sn(widen(x) / widen(y), hi, lo, slopbits)
    nothing
end
@testset "high precision" begin
    # Because ranges rely on high precision arithmetic, test those utilities first
    for (I, T) in ((Int16, Float16), (Int32, Float32), (Int64, Float64)), i = 1:10^3
        i = rand(I) >> 1  # test large values below
        hi, lo = Base.splitprec(T, i)
        @test widen(hi) + widen(lo) == i
        @test endswith(bitstring(hi), repeat('0', Base.Math.significand_bits(T) ÷ 2))
    end
    for (I, T) in ((Int16, Float16), (Int32, Float32), (Int64, Float64))
        x = T(typemax(I))
        Δi = ceil(I, eps(x))
        for i = typemax(I)-2Δi:typemax(I)-Δi
            hi, lo = Base.splitprec(T, i)
            @test widen(hi) + widen(lo) == i
            @test endswith(bitstring(hi), repeat('0', Base.Math.significand_bits(T) ÷ 2))
        end
        for i = typemin(I):typemin(I)+Δi
            hi, lo = Base.splitprec(T, i)
            @test widen(hi) + widen(lo) == i
            @test endswith(bitstring(hi), repeat('0', Base.Math.significand_bits(T) ÷ 2))
        end
    end

    # # This tests every possible pair of Float16s. It takes too long for
    # # ordinary use, which is why it's commented out.
    # function pair16()
    #     for yu in 0x0000:0xffff
    #         for xu in 0x0000:0xffff
    #             x, y = reinterpret(Float16, xu), reinterpret(Float16, yu)
    #             highprec_pair(x, y)
    #         end
    #     end
    # end

    for T in (Float16, Float32) # skip Float64 (bit representation of BigFloat is not available)
        for i = 1:10^5
            x, y = rand(T), rand(T)
            highprec_pair(x, y)
            highprec_pair(-x, y)
            highprec_pair(x, -y)
            highprec_pair(-x, -y)
        end
        # Make sure we test dynamic range too
        for i = 1:10^5
            x, y = rand(T), rand(T)
            x == 0 || y == 0 && continue
            x, y = log(x), log(y)
            highprec_pair(x, y)
        end
    end
end
asww(x) = widen(widen(x.hi)) + widen(widen(x.lo))
astuple(x) = (x.hi, x.lo)

function cmp_sn2(w, hi, lo, slopbits=0)
    if !isfinite(hi)
        if abs(w) > floatmax(typeof(hi))
            return isinf(hi) && sign(w) == sign(hi)
        end
        if isnan(w) && isnan(hi)
            return true
        end
        return w == hi
    end
    if abs(w) < subnormalmin(typeof(hi))
        return (hi == zero(hi) || abs(w - widen(hi)) < abs(w)) && lo == zero(hi)
    end
    z = widen(hi) + widen(lo)
    w == z && return true
    zu, wu = asbits(z), asbits(w)
    while zu > 0 && !isodd(zu)
        zu = zu >> 1
        wu = wu >> 1
    end
    zu = zu >> slopbits
    wu = wu >> slopbits
    return wu - 1 <= zu <= wu + 1
end
@testset "TwicePrecision" begin
    # TwicePrecision test. These routines lose accuracy if you form
    # intermediate subnormals; with Float16, this happens so frequently,
    # let's only test Float32.
    let T = Float32
        Tw = widen(T)
        slopbits = (Base.Math.significand_bits(Tw) + 1) -
            2*(Base.Math.significand_bits(T) + 1)
        for i = 1:10^5
            x = Base.TwicePrecision{T}(rand())
            y = Base.TwicePrecision{T}(rand())
            xw, yw = asww(x), asww(y)
            @test cmp_sn2(Tw(xw+yw), astuple(x+y)..., slopbits)
            @test cmp_sn2(Tw(xw-yw), astuple(x-y)..., slopbits)
            @test cmp_sn2(Tw(xw*yw), astuple(x*y)..., slopbits)
            @test cmp_sn2(Tw(xw/yw), astuple(x/y)..., slopbits+1) # see #59140 for justification for the `+1`
            y = rand(T)
            yw = widen(widen(y))
            @test cmp_sn2(Tw(xw+yw), astuple(x+y)..., slopbits)
            @test cmp_sn2(Tw(xw-yw), astuple(x-y)..., slopbits)
            @test cmp_sn2(Tw(xw*yw), astuple(x*y)..., slopbits)
            @test cmp_sn2(Tw(xw/yw), astuple(x/y)..., slopbits)
        end
    end
    @testset "high precision of varying types" begin
        x = Float32(π)
        y = Float64(Base.MathConstants.γ)
        @test Base.mul12(x, y)[1] ≈ Base.mul12(Float64(π), y)[1] rtol=1e-6
        @test Base.mul12(x, y)[2] ≈ Base.mul12(Float64(π), y)[2] atol=1e-15
        @test Base.div12(x, y)[1] ≈ Base.div12(Float64(π), y)[1] rtol=1e-6
        @test Base.div12(x, y)[2] ≈ Base.div12(Float64(π), y)[2] atol=1e-15
        xtp = Base.TwicePrecision{Float32}(π)
        ytp = Base.TwicePrecision{Float64}(Base.MathConstants.γ)
        @test Float32(xtp + ytp) ≈ Float32(Base.TwicePrecision{Float64}(π) + ytp)
    end

    x1 = Base.TwicePrecision{Float64}(1)
    x0 = Base.TwicePrecision{Float64}(0)
    @test eltype(x1) == Float64
    @test eltype(typeof(x1)) == Float64
    @test zero(typeof(x1)) === x0
    xinf = Base.TwicePrecision{Float64}(Inf)
    @test Float64(x1+x0)  == 1
    @test Float64(x1+0)   == 1
    @test Float64(x1+0.0) == 1
    @test Float64(x1*x0)  == 0
    @test Float64(x1*0)   == 0
    @test Float64(x1*0.0) == 0
    @test Float64(x1/x0)  == Inf
    @test Float64(x1/0)   == Inf
    @test Float64(xinf*x1) == Inf
    @test isnan(Float64(xinf*x0))
    @test isnan(Float64(xinf*0))
    @test isnan(Float64(xinf*0.0))
    @test isnan(Float64(x0/x0))
    @test isnan(Float64(x0/0))
    @test isnan(Float64(x0/0.0))

    x = Base.TwicePrecision(PhysQuantity{1}(4.0))
    @test x.hi*2 === PhysQuantity{1}(8.0)
    @test_throws ErrorException("Int is incommensurate with PhysQuantity") x*2   # not a MethodError for convert
    @test x.hi/2 === PhysQuantity{1}(2.0)
    @test_throws ErrorException("Int is incommensurate with PhysQuantity") x/2
    @test zero(typeof(x)) === Base.TwicePrecision(PhysQuantity{1}(0.0))

    function twiceprecision_roundtrip_is_not_lossy(
        ::Type{S},
        x::T,
    ) where {S<:Number, T<:Union{Number,Base.TwicePrecision}}
        tw = Base.TwicePrecision{S}(x)
        @test x == T(tw)
    end

    function twiceprecision_is_normalized(tw::Tw) where {Tw<:Base.TwicePrecision}
        (hi, lo) = (tw.hi, tw.lo)
        normalized = Tw(Base.canonicalize2(hi, lo)...)
        @test (abs(lo) ≤ abs(hi)) & (tw == normalized)
    end

    rand_twiceprecision(::Type{T}) where {T<:Number} = Base.TwicePrecision{T}(rand(widen(T)))

    # For this test the `BigFloat` mantissa needs to be just a bit
    # larger than the `Float64` mantissa
    setprecision(BigFloat, 70) do
        n = 10
        @testset "twiceprecision roundtrip is not lossy 1" for i ∈ 1:n
            twiceprecision_roundtrip_is_not_lossy(Float64, rand(BigFloat))
        end
        @testset "twiceprecision roundtrip is not lossy 2" for i ∈ 1:n
            twiceprecision_roundtrip_is_not_lossy(Float64, rand_twiceprecision(Float32))
        end
        @testset "twiceprecision normalization 1: Float64 to Float32" for i ∈ 1:n
            twiceprecision_is_normalized(Base.TwicePrecision{Float32}(rand_twiceprecision(Float64)))
        end
        @testset "twiceprecision normalization 2: Float32 to Float64" for i ∈ 1:n
            twiceprecision_is_normalized(Base.TwicePrecision{Float64}(rand_twiceprecision(Float32)))
        end
    end

    @testset "displaying a complex range (#52713)" begin
        r = 1.0*(1:5) .+ im
        @test startswith(repr(r), repr(first(r)))
        @test endswith(repr(r), repr(last(r)))
        @test occursin(repr(step(r)), repr(r))
    end
end
@testset "ranges" begin
    @test size(10:1:0) == (0,)
    @testset "colon" begin
        @inferred((:)(10, 1, 0))
        @inferred((:)(1, .2, 2))
        @inferred((:)(1., .2, 2.))
        @inferred((:)(2, -.2, 1))
        @inferred((:)(1, 0))
        @inferred((:)(0.0, -0.5))
    end

    @testset "indexing" begin
        L32 = @inferred(range(Int32(1), stop=Int32(4), length=4))
        L64 = @inferred(range(Int64(1), stop=Int64(4), length=4))
        @test @inferred(L32[1]) === 1.0 && @inferred(L64[1]) === 1.0
        @test L32[2] == 2 && L64[2] == 2
        @test L32[3] == 3 && L64[3] == 3
        @test L32[4] == 4 && L64[4] == 4
        @test @inferred(range(1.0, stop=2.0, length=2))[1] === 1.0
        @test @inferred(range(1.0f0, stop=2.0f0, length=2))[1] === 1.0f0
        @test @inferred(range(Float16(1.0), stop=Float16(2.0), length=2))[1] === Float16(1.0)

        let r = 5:-1:1
            @test r[1]==5
            @test r[2]==4
            @test r[3]==3
            @test r[4]==2
            @test r[5]==1
        end
        @test @inferred((0.1:0.1:0.3)[2]) === 0.2
        @test @inferred((0.1f0:0.1f0:0.3f0)[2]) === 0.2f0

        @test @inferred((1:5)[1:4]) === 1:4
        @test @inferred((1.0:5)[1:4]) === 1.0:4
        @test (2:6)[1:4] == 2:5
        @test (1:6)[2:5] === 2:5
        @test (1:6)[2:2:5] === 2:2:4
        @test (1:2:13)[2:6] === 3:2:11
        @test (1:2:13)[2:3:7] === 3:6:13

        @test isempty((1:4)[5:4])
        @test_throws BoundsError (1:10)[8:-1:-2]

        let r = typemax(Int)-5:typemax(Int)-1
            @test_throws BoundsError r[7]
        end
    end
    @testset "length" begin
        @test length(.1:.1:.3) == checked_length(.1:.1:.3) == 3
        @test length(1.1:1.1:3.3) == checked_length(1.1:1.1:3.3) == 3
        @test length(1.1:1.3:3) == checked_length(1.1:1.3:3) == 2
        @test length(1:1:1.8) == checked_length(1:1:1.8) == 1
        @test length(1:.2:2) == checked_length(1:.2:2) == 6
        @test length(1.:.2:2.) == checked_length(1.:.2:2.) == 6
        @test length(2:-.2:1) == checked_length(2:-.2:1) == 6
        @test length(2.:-.2:1.) == checked_length(2.:-.2:1.) == 6
        @test length(2:.2:1) == checked_length(2:.2:1) == 0
        @test length(2.:.2:1.) == 0

        @test length(1:0) == checked_length(1:0) == 0
        @test length(0.0:-0.5) == checked_length(0.0:-0.5) == 0
        @test length(1:2:0) == checked_length(1:2:0) == 0
        let r = Char(0):Char(0x001fffff)
            @test length(r) == 2097152
            @test_throws MethodError checked_length(r) == 2097152 # this would work if checked_sub is defined on Char
        end
        let r = typemax(UInt64)//one(UInt64):1:typemax(UInt64)//one(UInt64)
            @test length(r) == 1
            @test_throws MethodError checked_length(r) == 1 # this would work if checked_sub is defined on Rational
        end
    end
    @testset "keys/values" begin
        keytype_is_correct(r) = keytype(r) == eltype(keys(r))
        valtype_is_correct(r) = valtype(r) == eltype(values(r))
        @test keytype_is_correct(1:3)
        @test keytype_is_correct(1:.3:4)
        @test keytype_is_correct(.1:.1:.3)
        @test keytype_is_correct(Int8(1):Int8(5))
        @test keytype_is_correct(Int16(1):Int8(5))
        @test keytype_is_correct(Int16(1):Int8(3):Int8(5))
        @test keytype_is_correct(Int8(1):Int16(3):Int8(5))
        @test keytype_is_correct(Int8(1):Int8(3):Int16(5))
        @test keytype_is_correct(Int64(1):Int64(5))
        @test keytype_is_correct(Int64(1):Int64(5))
        @test keytype_is_correct(Int128(1):Int128(5))
        @test keytype_is_correct(Base.OneTo(4))
        @test keytype_is_correct(Base.OneTo(Int32(4)))

        @test valtype_is_correct(1:3)
        @test valtype_is_correct(1:.3:4)
        @test valtype_is_correct(.1:.1:.3)
        @test valtype_is_correct(Int8(1):Int8(5))
        @test valtype_is_correct(Int16(1):Int8(5))
        @test valtype_is_correct(Int16(1):Int8(3):Int8(5))
        @test valtype_is_correct(Int8(1):Int16(3):Int8(5))
        @test valtype_is_correct(Int8(1):Int8(3):Int16(5))
        @test valtype_is_correct(Int64(1):Int64(5))
        @test valtype_is_correct(Int64(1):Int64(5))
        @test valtype_is_correct(Int128(1):Int128(5))
        @test valtype_is_correct(Base.OneTo(4))
        @test valtype_is_correct(Base.OneTo(Int32(4)))
    end
    @testset "findall(::Base.Fix2{typeof(in)}, ::Array)" begin
        @test findall(in(3:20), [5.2, 3.3]) == findall(in(Vector(3:20)), [5.2, 3.3])

        let span = 5:20,
            r = -7:3:42
            @test findall(in(span), r) == 5:10
            r = 15:-2:-38
            @test findall(in(span), r) == 1:6
        end

        # issue #64453: overflow in endpoint difference for narrow/extreme/mixed integer ranges
        @test isempty(findall(in(Int8(50):Int8(100)), Int8(-100):Int8(-90)))
        @test findall(in(Int8(50):Int8(100)), Int8(-100):Int8(100)) == 151:201
        @test isempty(findall(in(UInt8(200):UInt8(255)), Int8(-128):Int8(127)))
        @test isempty(findall(in((typemax(Int64) - 10):typemax(Int64)), typemin(Int64):(typemin(Int64) + 10)))
        @test findall(in(Int32(0):Int32(10)), typemin(Int32):Int32(4):typemax(Int32)) == 536870913:1:536870915
        let u = UInt(typemax(Int)) + 1
            @test isempty(findall(in(u:(u + 5)), 1:typemax(Int)))
        end

        # ranges whose indices do not start at 1
        for r in Any[Base.IdentityUnitRange(2:5), Base.IdentityUnitRange(-3:0), Base.IdentityUnitRange(3:2),
                     Base.IdentityUnitRange(Int8(-128):Int8(127)), Base.Slice(-1:3),
                     OffsetArrays.IdOffsetRange(1:4, -3), OffsetArrays.IdOffsetRange(values=7:9, indices=-1:1)],
            span in Any[3:4, -10:10, 1:1, 4:100, -2:-1, 20:30, -30:-20, 5:4, Int8(0):Int8(3), Base.IdentityUnitRange(2:4)]
            inds = @inferred(findall(in(span), r))
            @test inds isa UnitRange{Int}
            @test inds == [i for i in keys(r) if r[i] in span]
        end

        let spans = Any[
                Int8(-128):Int8(-100), Int8(-50):Int8(50), Int8(50):Int8(127), Int8(10):Int8(5),
                UInt8(0):UInt8(50), UInt8(100):UInt8(255), UInt8(10):UInt8(5),
                Int16(-200):Int16(200), Int64(-50):Int64(50), UInt64(1):UInt64(50),
                big(-50):big(50), false:true, true:false,
            ],
            ranges = Any[
                Int8(-128):Int8(127), Int8(-100):Int8(-90), Int8(50):Int8(100), Int8(5):Int8(1),
                Int8(-128):Int8(3):Int8(127), Int8(127):Int8(-1):Int8(-128),
                Int8(127):Int8(-3):Int8(-128), Int8(100):Int8(-128):Int8(-100),
                StepRangeLen(Int8(-100), Int8(0), 3), StepRangeLen(Int8(0), Int8(0), 0),
                UInt8(0):UInt8(255), UInt8(10):UInt8(20), UInt8(20):UInt8(10),
                UInt8(0):UInt8(50):UInt8(255), UInt8(200):Int8(-2):UInt8(10),
                Int16(-200):Int16(25):Int16(200), Int64(-100):Int64(15):Int64(100),
                UInt64(10):UInt64(20), UInt64(10):Int8(3):UInt64(100),
                big(-100):big(15):big(100), big(100):big(-15):big(-100),
                false:true, true:false, StepRange(true, Int8(-1), false),
                # ranges of integers with a floating-point step
                LinRange{Int}(-100, 100, 9), LinRange{Int}(60, -60, 9), LinRange{BigInt}(-90, 90, 5),
                StepRangeLen{Int8,Float64,Float64}(-100.0, 50.0, 5),
            ]
            for r in ranges, span in spans
                @test findall(in(span), r) == findall(in(span), collect(r))
            end
        end
        @test findall(in(2:6), LinRange{Int}(1, 9, 5)) === 2:1:3
    end
    @testset "findfirst" begin
        @test findfirst(==(1), Base.IdentityUnitRange(-1:1)) == 1
        @test findfirst(isequal(3), Base.OneTo(10)) == 3
        @test findfirst(==(0), Base.OneTo(10)) === nothing
        @test findfirst(==(11), Base.OneTo(10)) === nothing
        @test @inferred((r -> Val(findfirst(iszero, r)))(Base.OneTo(10))) == Val(nothing)
        @test findfirst(isone, Base.OneTo(10)) === 1
        @test findfirst(isone, Base.OneTo(0)) === nothing
        @test findfirst(==(4), Int16(3):Int16(7)) === Int(2)
        @test findfirst(==(2), Int16(3):Int16(7)) === nothing
        @test findfirst(isequal(8), 3:7) === nothing
        @test findfirst(==(0), UnitRange(-0.5, 0.5)) === nothing
        @test findfirst(==(2), big(1):big(2)) === 2
        @test findfirst(isequal(7), 1:2:10) == 4
        @test findfirst(iszero, -5:5) == 6
        @test findfirst(iszero, 2:5) === nothing
        @test findfirst(iszero, 6:5) === nothing
        @test findfirst(isone, -5:5) == 7
        @test findfirst(isone, 2:5) === nothing
        @test findfirst(isone, 6:5) === nothing
        @test findfirst(==(7), 1:2:10) == 4
        @test findfirst(==(10), 1:2:10) === nothing
        @test findfirst(==(11), 1:2:10) === nothing
        @test findfirst(==(-7), 1:-1:-10) == 9
        @test findfirst(==(2),1:-1:2) === nothing
        @test findfirst(iszero, 5:-2:-5) === nothing
        @test findfirst(iszero, 6:-2:-6) == 4
        @test findfirst(==(Int128(2)), Int128(1):Int128(1):Int128(4)) === 2
        # ranges spanning more than half their element type
        for r in (Int8(-100):Int8(100), Int8(-100):Int8(3):Int8(100), Int8(100):Int8(-3):Int8(-100),
                  typemin(Int8):typemax(Int8), StepRange(Int8(-100), Int16(3), Int8(100)),
                  typemin(Int64):Int64(2)^62:typemax(Int64))
            v = collect(r)
            for x in unique([typemin(eltype(r)), typemax(eltype(r)), v..., (v .+ one(eltype(r)))...])
                @test findfirst(==(x), r) === findfirst(==(x), v)
            end
        end
        # indices that do not fit in `Int` throw rather than wrap
        @test_throws InexactError findfirst(==(Int128(typemax(Int)) + 1), Int128(0):Int128(typemax(Int)) + 2)
    end
    @testset "findlast" begin
        @test findlast(==(1), Base.IdentityUnitRange(-1:1)) == 1
        @test findlast(isequal(3), Base.OneTo(10)) == 3
        @test findlast(==(0), Base.OneTo(10)) === nothing
        @test findlast(==(11), Base.OneTo(10)) === nothing
        @test @inferred((() -> Val(findlast(iszero, Base.OneTo(10))))()) == Val(nothing)
        @test findlast(isone, Base.OneTo(10)) == 1
        @test findlast(isone, Base.OneTo(0)) === nothing
        @test findlast(==(4), Int16(3):Int16(7)) === Int(2)
        @test findlast(==(2), Int16(3):Int16(7)) === nothing
        @test findlast(isequal(8), 3:7) === nothing
        @test findlast(==(0), UnitRange(-0.5, 0.5)) === nothing
        @test findlast(==(2), big(1):big(2)) === 2
        @test findlast(isequal(7), 1:2:10) == 4
        @test findlast(iszero, -5:5) == 6
        @test findlast(iszero, 2:5) === nothing
        @test findlast(iszero, 6:5) === nothing
        @test findlast(==(7), 1:2:10) == 4
        @test findlast(==(10), 1:2:10) === nothing
        @test findlast(==(11), 1:2:10) === nothing
        @test findlast(==(-7), 1:-1:-10) == 9
        @test findlast(==(2),1:-1:2) === nothing
        @test findlast(iszero, 5:-2:-5) === nothing
        @test findlast(iszero, 6:-2:-6) == 4
        @test findlast(==(Int128(2)), Int128(1):Int128(1):Int128(4)) === 2
    end
    @testset "reverse" begin
        @test reverse(reverse(1:10)) == 1:10
        @test reverse(reverse(typemin(Int):typemax(Int))) == typemin(Int):typemax(Int)
        @test reverse(reverse(typemin(Int):2:typemax(Int))) == typemin(Int):2:typemax(Int)
    end
    @testset "reverse `[Step|Unit]Range{$T}`" for T in (Int8, UInt8, Int, UInt, Int128, UInt128)
        @test reverse(T(1):T(10)) == T(10):-1:T(1)
        @test reverse(typemin(T):typemax(T)) == typemax(T):-1:typemin(T)
        @test reverse(typemin(T):2:typemax(T)) == typemax(T)-T(1):-2:typemin(T)
        @test reverse(reverse(T(1):T(10))) == T(1):T(10)
        @test reverse(reverse(typemin(T):typemax(T))) == typemin(T):typemax(T)
        @test reverse(reverse(typemin(T):2:typemax(T))) == typemin(T):2:typemax(T)
        @test reverse(StepRangeLen(T(1), T(2), 3)) == T[5, 3, 1]
    end
    @testset "reverse with a step of typemin($T)" for T in (Int8, Int16, Int32, Int64, Int128)
        s = typemin(T)
        @test_throws OverflowError reverse(T(0):s:s)
        @test_throws OverflowError sort(T(0):s:s)
        # The negated step does not matter for less than two elements
        @test reverse(T(3):s:T(3)) === T(3):s:T(3)
        @test isempty(reverse(T(3):s:T(5)))
    end
    @test_throws OverflowError reverse(1000:Int8(-128):0)
    @testset "intersect" begin
        @test intersect(1:5, 2:3) === 2:3
        @test intersect(-3:5, 2:8) === 2:5
        @test intersect(-8:-3, -8:-3) === -8:-3
        @test intersect(1:5, 5:13) === 5:5
        @test isempty(intersect(-8:-3, -2:2))
        @test isempty(intersect(-3:7, 2:1))
        @test intersect(-8:-3, -2:2) === -2:-3
        @test intersect(-3:7, 2:1) === 2:1
        @testset "unsigned and signed unit ranges" begin
            @test intersect(UInt(1):UInt(10), -5:5) === UInt(1):UInt(5)
            # The type of the result can't represent the negative end
            @test intersect(UInt(3):UInt(10), -5:-1) === UInt(3):UInt(2)
            @test intersect(-5:-1, UInt(3):UInt(10)) === UInt(3):UInt(2)
            @test intersect(UInt(0):UInt(10), -5:-1) === UInt(1):UInt(0)
            @test intersect(UInt(0):UInt(10), 0:-1) === UInt(1):UInt(0)
            @test intersect(Base.OneTo(UInt(5)), Int8(-5):Int8(-1)) === UInt(1):UInt(0)
            # Here it can
            @test intersect(0x00:0x05, -5:-1) === 0:-1
            for U in (UInt8, UInt, UInt128), S in (Int8, Int, Int128)
                rs = (U(a):U(b) for a in (0, 1, 50, 127), b in (0, 1, 50, 127))
                ss = (S(a):S(b) for a in (-128, -1, 0, 1, 50), b in (-128, -1, 0, 1, 50))
                @test all(Iterators.product(rs, ss)) do (r, s)
                    i = intersect(r, s)
                    i isa UnitRange{promote_type(U, S)} && i == intersect(s, r) == filter(in(s), collect(r))
                end
            end
        end
        @test intersect(1:11, -2:3:15) === 1:3:10
        @test intersect(1:11, -2:2:15) === 2:2:10
        @test intersect(1:11, -2:1:15) === 1:1:11
        @test intersect(1:11, 15:-1:-2) === 1:1:11
        @test intersect(1:11, 15:-4:-2) === 3:4:11
        @test intersect(-20:-5, -10:3:-2) === -10:3:-7
        @test isempty(intersect(-5:5, -6:13:20))
        @test isempty(intersect(1:11, 15:4:-2))
        @test isempty(intersect(11:1, 15:-4:-2))
        @test intersect(-5:5, 1 .+ 0 .* (1:3)) == 1:1
        @test isempty(intersect(-5:5, 6 .+ 0 .* (1:3)))
        @test intersect(-15:4:7, -10:-2) === -7:4:-3
        @test intersect(13:-2:1, -2:8) === 7:-2:1
        @test isempty(intersect(13:2:1, -2:8))
        @test isempty(intersect(13:-2:1, 8:-2))
        @test intersect(5 .+ 0 .* (1:4), 2:8) == 5:5
        @test isempty(intersect(5 .+ 0 .* (1:4), -7:3))
        @test intersect(0:3:24, 0:4:24) === 0:12:24
        @test intersect(0:4:24, 0:3:24) === 0:12:24
        @test intersect(0:3:24, 24:-4:0) === 0:12:24
        @test intersect(24:-3:0, 0:4:24) === 24:-12:0
        @test intersect(24:-3:0, 24:-4:0) === 24:-12:0
        @test intersect(1:3:24, 0:4:24) === 4:12:16
        @test intersect(0:6:24, 0:4:24) === 0:12:24
        @test isempty(intersect(1:6:2400, 0:4:2400))
        @test intersect(-51:5:100, -33:7:125) === -26:35:79
        @test intersect(-51:5:100, -32:7:125) === -11:35:94
        @test intersect(0:6:24, 6 .+ 0 .* (0:4:24)) == 6:6:6
        @test intersect(12 .+ 0 .* (0:6:24), 0:4:24) == 12:12 # forms StepRangeLen(12, 0, 5)
        @test isempty(intersect(6 .+ 0 .* (0:6:24), 0:4:24))
        @test intersect(-10:3:24, -10:3:24) === -10:3:23
        @test isempty(intersect(-11:3:24, -10:3:24))
        @test intersect(-11:3:24, -10:3:24) === -11:3:-14
        @test intersect(typemin(Int):2:typemax(Int),1:10) === 2:2:10
        @test intersect(1:10, typemin(Int):2:typemax(Int)) === 2:2:10

        @test intersect(reverse(typemin(Int):2:typemax(Int)),typemin(Int):2:typemax(Int)) == reverse(typemin(Int):2:typemax(Int))
        @test intersect(typemin(Int):2:typemax(Int),reverse(typemin(Int):2:typemax(Int))) == typemin(Int):2:typemax(Int)

        @testset "StepRange with a step of typemin($T)" for T in (Int8, Int16, Int32, Int64, Int128)
            s = T(5):typemin(T):typemin(T)+T(5)
            for r in (1:10, T(1):T(10), 0x01:0x0a, 5:5)
                @test intersect(r, s) == intersect(s, r) == [5]
            end
            for r in (6:10, -10:4, T(1):T(4), UInt128(0):UInt128(4), 10:1)
                @test isempty(intersect(r, s))
                @test isempty(intersect(s, r))
            end
            @test isempty(intersect(1:10, T(5):typemin(T):T(6)))
            @test isempty(intersect(T(5):typemin(T):T(6), 1:10))
            # With two common elements, only the descending result can be represented
            r = typemin(T):typemax(T)
            @test intersect(s, r) === s
            @test_throws OverflowError intersect(r, s)
        end
        # More than two elements, as the step has a smaller type than the elements
        @test intersect(1000:Int8(-128):0, 500:800) === 744:Int8(-128):616
        @test intersect(500:700, 1000:Int8(-128):0) == [616]
        @test_throws OverflowError intersect(500:800, 1000:Int8(-128):0)

        @test intersect(UnitRange(1, 2), 3) === UnitRange(3, 2)
        @test intersect(UnitRange(1, 2), UnitRange(1, 5), UnitRange(3, 7), UnitRange(4, 6)) === UnitRange(4, 2)

        @test intersect(1:3, 2) === intersect(2, 1:3) === 2:2
        @test intersect(1.0:3.0, 2) == intersect(2, 1.0:3.0) == [2.0]

        @test intersect(1:typemax(Int), [1, 3]) == [1, 3]
        @test intersect([1, 3], 1:typemax(Int)) == [1, 3]

        @testset "Endpoint differences that overflow (#64123, #64131)" begin
            @test intersect(Int8(-100):Int8(100), Int8(-120):Int8(7):Int8(125)) === Int8(-99):Int8(7):Int8(97)
            @test intersect(UInt8(0):UInt8(255), Int8(-100):Int8(7):Int8(117)) === StepRange(0x05, Int8(7), 0x75)
            @test intersect(UInt(5):UInt(15), UInt(2):UInt(3):UInt(14)) === UInt(5):UInt(3):UInt(14)
            for r in (typemin(Int):3:typemax(Int), typemin(Int):1:typemax(Int))
                @test intersect(typemin(Int):typemax(Int), r) === r
            end
            # Steps that are not of the same type as the elements
            @test isempty(intersect(Int8(-95):Int8(-93), StepRange(Int8(-100), 0x0a, Int8(20))))
            @test intersect(Int8(-100):Int8(99), StepRange(Int8(-100), 200, Int8(100))) == [-100]
            @test intersect(2:7, StepRange(1, 2//1, 9)) == 3:2:7
            # A step of `typemin` cannot be negated, but is not needed for less than two elements
            step128(start, stop) = StepRange(Int8(start), typemin(Int8), Int8(stop))
            @test isempty(intersect(Int8(1):Int8(5), step128(100, -28)))
            @test_throws OverflowError intersect(Int8(-50):Int8(100), step128(100, -28))
            @test intersect(Int8(1):Int8(5), step128(3, 3)) == [3]
            @test isempty(intersect(Int8(1):Int8(5), step128(3, 5)))
            # Elements that both ranges have, for endpoints all over the range of the types
            for R in (Int8, UInt8), S in (Int8, UInt8)
                rs = (a:b for a in typemin(R):R(51):typemax(R), b in typemin(R):R(51):typemax(R))
                ss = (StepRange(a, step, b) for a in typemin(S):S(51):typemax(S), b in typemin(S):S(51):typemax(S),
                      step in Int8.((1, 7, 100, -9)))
                @test all(Iterators.product(rs, ss)) do (r, s)
                    common = filter(in(r), collect(s))
                    intersect(s, r) == common && intersect(r, s) == sort!(common)
                end
            end
        end

        @testset "Support StepRange with a non-numeric step" begin
            start = Date(1914, 7, 28)
            stop = Date(1918, 11, 11)

            @test intersect(start:Day(1):stop, start:Day(1):stop) == start:Day(1):stop
            @test intersect(start:Day(1):stop, start:Day(5):stop) == start:Day(5):stop
            @test intersect(start-Day(10):Day(1):stop-Day(10), start:Day(5):stop) ==
                start:Day(5):stop-Day(10)-mod(stop-start, Day(5))

            # `Time` wraps around at midnight (#47577)
            @test isempty(intersect(Time(0):Hour(2):Time(23), Time(1):Hour(2):Time(23)))
            @test isempty(intersect(Time(22):Hour(-2):Time(0), Time(1):Hour(2):Time(23)))
            @test intersect(Time(0):Minute(7):Time(23), Time(1):Minute(5):Time(23)) ===
                Time(1, 10):Minute(35):Time(22, 45)
            # A product of the steps and the difference of the starts does not fit in an Int64
            r = DateTime(2000):Millisecond(100_001):DateTime(2024)
            s = DateTime(2020):Millisecond(99_999):DateTime(2024)
            @test intersect(r, s) == filter(in(r), s)
            # Different types of steps
            @test intersect(Time(0):Hour(3):Time(23), Time(1):Minute(40):Time(23)) == [Time(3), Time(9), Time(15), Time(21)]
            # Steps without a common multiple, which an empty range does not need
            @test isempty(intersect(stop:Month(1):start, start:Day(1):stop))
            @test isempty(intersect(start:Day(1):stop, stop:Month(1):start))
        end

        @testset "StepRanges with values that overflow (#47577)" begin
            steprange(::Type{T}, start, step, stop) where {T} = StepRange{T,T}(start, step, stop)
            @test isempty(intersect(steprange(Int8, -56, 121, -56), steprange(Int8, 35, 62, 34)))
            @test intersect(steprange(Int8, 0, 20, 120), steprange(Int8, 40, 50, 90)) == [40]
            for T in (UInt8, UInt, UInt128)
                @test intersect(steprange(T, 0, 3, 9), steprange(T, 3, 3, 9)) === steprange(T, 3, 3, 9)
                @test intersect(steprange(T, 0, 3, 30), steprange(T, 5, 7, 26)) == [12]
                @test isempty(intersect(steprange(T, 0, 2, 8), steprange(T, 1, 2, 9)))
            end
            @test intersect(Int64(0):2:Int64(2)^60, Int64(2)^60-60:9:Int64(2)^60) === Int64(2)^60-60:18:Int64(2)^60-6
            # Steps that are coprime, and whose product overflows
            for (T, n) in ((Int64, 40), (UInt64, 40), (Int128, 100), (UInt128, 100))
                a, b = T(2)^n + T(1), T(2)^n - T(1)
                r = T(0):a:typemax(T)
                @test intersect(r, 5a-3b:b:typemax(T)-b) == [5a]
                T <: Signed && @test intersect(5a+3b:-b:T(1), r) == [5a]
                @test isempty(intersect(r, 5a-3b:b:5a-b))
            end

            # The step only has to fit if it is needed
            @test intersect(0:Int8(100):899, 0:Int8(90):899) == [0]
            @test_throws OverflowError intersect(0:Int8(100):900, 0:Int8(90):900)
            r = steprange(Int8, 5, -128, -123)
            @test intersect(r, steprange(Int8, -128, 1, 127)) === r
            @test_throws OverflowError intersect(steprange(Int8, -128, 1, 127), r)

            # Signed and unsigned ranges. An unsigned step can't give a descending result.
            u = UInt(0):UInt(1):UInt(10)
            @test intersect(10:-1:0, u) === intersect(u, 10:-1:0) === u
            @test intersect(-1:2:5, UInt(1):UInt(2):UInt(6)) === UInt(1):UInt(2):UInt(5)
            @test isempty(intersect(-1:2:5, UInt(2):UInt(2):UInt(6)))
            @test isempty(intersect(StepRange(-5, UInt(2), 5), StepRange(-4, UInt(2), 4)))

            # Compare with the common elements, for endpoints all over the range of the types
            function test_intersect(r, s)
                common = filter(in(collect(s)), collect(r))
                S = promote_type(typeof(step(r)), typeof(step(s)))
                S <: Unsigned && sort!(common)
                fits = length(common) < 2 || typemin(S) <= Int(common[2]) - Int(common[1]) <= typemax(S)
                try
                    return intersect(r, s) == common && fits
                catch e
                    return e isa OverflowError && !fits
                end
            end
            for R in (Int8, UInt8), S in (Int8, UInt8)
                ranges(T) = (steprange(T, start, step, stop)
                    for start in typemin(T):T(51):typemax(T), stop in typemin(T):T(51):typemax(T),
                        step in (T === Int8 ? (1, 7, 100, -9, -128) : (1, 7, 100, 128)))
                @test all(splat(test_intersect), Iterators.product(ranges(R), ranges(S)))
            end
        end

        @testset "Two AbstractRanges" begin
            struct DummyRange{T} <: AbstractRange{T}
                r
            end
            Base.iterate(dr::DummyRange) = iterate(dr.r)
            Base.iterate(dr::DummyRange, state) = iterate(dr.r, state)
            Base.length(dr::DummyRange) = length(dr.r)
            Base.in(x::Int, dr::DummyRange) = in(x, dr.r)
            Base.unique(dr::DummyRange) = unique(dr.r)
            r1 = DummyRange{Int}([1, 2, 3, 3, 4, 5])
            r2 = DummyRange{Int}([3, 3, 4, 5, 6])
            @test intersect(r1, r2) == [3, 4, 5]
            @test intersect(r2, r1) == [3, 4, 5]
        end
    end
    @testset "issubset" begin
        @test issubset(1:3, 1:typemax(Int)) #32461
        @test issubset(1:3, 1:3)
        @test issubset(1:3, 1:4)
        @test issubset(1:3, 0:3)
        @test issubset(1:3, 0:4)
        @test !issubset(1:5, 2:5)
        @test !issubset(1:5, 1:4)
        @test !issubset(1:5, 2:4)
        @test issubset(Base.OneTo(5), Base.OneTo(10))
        @test !issubset(Base.OneTo(10), Base.OneTo(5))
        @test issubset(1:3:10, 1:10)
        @test !issubset(1:10, 1:3:10)
        # with empty ranges
        @test issubset(2:1, 3:4) #35225
        @test issubset(2:1, 3:2)
        @test issubset(Base.OneTo(0), Base.OneTo(3))
        @test issubset(Base.OneTo(0), Base.OneTo(-3))
    end
    @testset "sort/sort!/partialsort" begin
        @test sort(UnitRange(1,2)) == UnitRange(1,2)
        @test sort!(UnitRange(1,2)) == UnitRange(1,2)
        @test sort(1:10, rev=true) == 10:-1:1
        @test sort(-3:3, by=abs) == [0,-1,1,-2,2,-3,3]
        @test partialsort(1:10, 4) == 4

        @testset "offset ranges" begin
            x = OffsetArrays.IdOffsetRange(values=4:13, indices=4:13)
            @test sort(x) === x === sort!(x)
            @test sortperm(x) == eachindex(x)
            @test issorted(x[sortperm(x)])
        end
    end
    @testset "in" begin
        @test 0 in UInt(0):100:typemax(UInt)
        @test last(UInt(0):100:typemax(UInt)) in UInt(0):100:typemax(UInt)
        @test -9223372036854775790 in -9223372036854775790:100:9223372036854775710
        @test -9223372036854775690 in -9223372036854775790:100:9223372036854775710
        @test -90 in -9223372036854775790:100:9223372036854775710
        @test 10 in -9223372036854775790:100:9223372036854775710
        @test 110 in -9223372036854775790:100:9223372036854775710
        @test 9223372036854775610 in -9223372036854775790:100:9223372036854775710
        @test 9223372036854775710 in -9223372036854775790:100:9223372036854775710


        @test !(3.5 in 1:5)
        @test (3 in 1:5)
        @test (3 in 5:-1:1)
        @test (3 in 3 .+ 0*(1:5))
        @test !(4 in 3 .+ 0*(1:5))
        @test 0. in (0. .* (1:10))
        @test !(0.1 in (0. .* (1:10)))

        let r = 0.0:0.01:1.0
            @test (r[30] in r)
        end
        let r = (-4*Int64(maxintfloat(Int === Int32 ? Float32 : Float64))):5
            @test (3 in r)
            @test (3.0 in r)
        end

        @test !(1 in 1:0)
        @test !(1.0 in 1.0:0.0)

        for r = (1:10, 1//1:10//1, 1:2:5, 1//2:1//2:5//2, 1.0:5.0, LinRange(1.5, 5.5, 9)),
            x = (NaN16, Inf32, -Inf64, 1//0, -1//0)
            @test !(x in r)
        end

        @test 1e40 ∉ 0:1.0 # Issue #45747
        @test 1e20 ∉ 0:1e-20:1e-20
        @test 1e20 ∉ 0:1e-20
        @test 1.0  ∉ 0:1e-20:1e-20
        @test 0.5  ∉ 0:1e-20:1e-20
        @test 1    ∉ 0:1e-20:1e-20

        @test_broken 17.0 ∈ 0:1e40 # Don't support really long ranges
    end
    @testset "in() works across types, including non-numeric types (#21728 and #45646)" begin
        @test 1//1 in 1:3
        @test 1//1 in 1.0:3.0
        @test !(5//1 in 1:3)
        @test !(5//1 in 1.0:3.0)
        @test Complex(1, 0) in 1:3
        @test Complex(1, 0) in 1.0:3.0
        @test Complex(1.0, 0.0) in 1:3
        @test Complex(1.0, 0.0) in 1.0:3.0
        @test !(Complex(1, 1) in 1:3)
        @test !(Complex(1, 1) in 1.0:3.0)
        @test !(Complex(1.0, 1.0) in 1:3)
        @test !(Complex(1.0, 1.0) in 1.0:3.0)
        @test !(π in 1:3)
        @test !(π in 1.0:3.0)
        @test !("a" in 1:3)
        @test !("a" in 1.0:3.0)
        @test !(1 in Date(2017, 01, 01):Dates.Day(1):Date(2017, 01, 05))
        @test !(Complex(1, 0) in Date(2017, 01, 01):Dates.Day(1):Date(2017, 01, 05))
        @test !(π in Date(2017, 01, 01):Dates.Day(1):Date(2017, 01, 05))
        @test !("a" in Date(2017, 01, 01):Dates.Day(1):Date(2017, 01, 05))

        # We use Ducks because of their propensity to stand in a row and because we know
        # that no additional methods (e.g. isfinite) are defined specifically for Ducks.
        struct Duck
            location::Int
        end
        Base.:+(x::Duck, y::Int) = Duck(x.location + y)
        Base.:-(x::Duck, y::Int) = Duck(x.location - y)
        Base.:-(x::Duck, y::Duck) = x.location - y.location
        Base.isless(x::Duck, y::Duck) = isless(x.location, y.location)

        @test Duck(3) ∈ Duck(1):2:Duck(5)
        @test Duck(3) ∈ Duck(5):-2:Duck(2)
        @test Duck(4) ∉ Duck(5):-2:Duck(1)
        @test Duck(4) ∈ Duck(1):Duck(5)
        @test Duck(0) ∉ Duck(1):Duck(5)
    end
    @testset "unique" begin
        struct MyStepRangeLen{T,R} <: AbstractRange{T}
           x :: R
        end
        MyStepRangeLen(s::StepRangeLen{T}) where {T} = MyStepRangeLen{T,typeof(s)}(s)
        Base.first(s::MyStepRangeLen) = first(s.x)
        Base.last(s::MyStepRangeLen) = last(s.x)
        Base.length(s::MyStepRangeLen) = length(s.x)
        Base.step(s::MyStepRangeLen) = step(s.x)
        sr = StepRangeLen(1,0,4)
        @test unique(MyStepRangeLen(sr)) == unique(sr)
    end
end
@testset "indexing range with empty range (#4309)" begin
    @test (@inferred (3:6)[5:4]) === 7:6
    @test_throws BoundsError (3:6)[5:5]
    @test_throws BoundsError (3:6)[5]
    @test (@inferred (0:2:10)[7:6]) === 12:2:11
    @test_throws BoundsError (0:2:10)[7:7]
    @test_throws OverflowError (typemin(Int):typemin(Int)+5)[1:0]
    @test_throws OverflowError (UInt8(0):UInt8(10))[1:0]
    @test_throws OverflowError (typemin(Int):typemin(Int)+5)[1:1:0]
    @test_throws OverflowError (UInt(0):UInt(1):UInt(10))[1:0]
    @test_throws OverflowError (typemax(Int):-1:typemax(Int)-5)[1:0]
    @test (Date(2000):Day(1):Date(2001))[1:0] === Date(2000):Day(1):Date(1999, 12, 31)

    for start in [true], stop in [true, false]
        @test (@inferred (start:stop)[1:0]) === true:false
    end
    @test (@inferred (true:false)[true:false]) == true:false

    @testset "issue #40760" begin
        empty_range = 1:0
        r = range(false, length = 0)
        @test r isa UnitRange && first(r) == 0 && last(r) == -1
        r = (true:true)[empty_range]
        @test r isa UnitRange && first(r) == true && last(r) == false
        @testset for r in Any[true:true, true:true:true, 1:2, 1:1:2]
            @test (@inferred r[1:0]) isa AbstractRange
            @test r[1:0] == empty_range
            @test (@inferred r[1:1:0]) isa AbstractRange
            @test r[1:1:0] == empty_range
        end
    end
end
@testset "indexing range with small or unsigned integers" begin
    # the type of the index does not matter, even if the offset would wrap around in it
    for r in Any[1:Int8(2):300, 300:Int8(-2):1, -100:Int16(700):100_000, -99:2:200, -99:0x02:200,
                 Int8(-100):Int8(2):Int8(127), 0xff:Int8(-2):0x01, -99:99, Int8(-100):Int8(100),
                 Int128(-99):2:Int128(200), Int128(-99):Int128(99), big(-99):Int8(2):big(200),
                 -199//2:199//2, '\0':Int8(2):'\uffff', Date(2000):Day(-2):Date(1999)]
        x = r[100]
        for I in (Int8, UInt8, Int16, UInt16, UInt32, UInt64, UInt128)
            @test (@inferred r[I(100)]) == x
            @test r[[I(1), I(100)]] == [first(r), x]
            @test_throws BoundsError r[I(0)]
        end
    end
    @test_throws BoundsError (-5:5)[0xc]
    @test_throws BoundsError (-5:5)[typemax(UInt64)]
    @test_throws BoundsError (-5:5)[UInt64(2)^63 + 1]
    @test_throws BoundsError (typemax(Int) - 5:Int8(2):typemax(Int) - 1)[Int8(4)]
    @test_throws BoundsError (UInt64(5):Int8(-2):UInt64(1))[Int8(4)]
    # offsets that do not fit in the types of the index and the step
    @test (Int64(0):Int32(2):Int64(2)^33)[Int32(2)^30 + Int32(10)] == Int64(2)^31 + 18
    @test (Int128(0):Int64(2):Int128(2)^70)[Int64(2)^62 + 1] == Int128(2)^63
    # offsets that do not fit in `Int64`
    i = UInt64(2)^63 + 5
    @test (typemin(Int64):Int64(1):typemax(Int64) - 1)[i] == 4
    @test (UInt64(0):UInt64(1):typemax(UInt64) - 1)[i] == i - 1
    @test (UInt64(0):typemax(UInt64) - 1)[i] == i - 1
    @test (Int128(0):Int128(2)^70)[i] == i - 1
    @test StepRange{UInt64,Int128}(0, 1, typemax(UInt64) - 1)[i] == i - 1

    # unit ranges indexed by ranges
    @test (Int8(120):Int8(127))[Int8(8):Int8(8)] === Int8(127):Int8(127)
    @test (Int8(120):Int8(127))[Int8(8):Int8(1):Int8(8)] === Int8(127):Int8(1):Int8(127)
    for T in (Int8, Int, Int128), I in (UInt8, UInt32, UInt64, UInt128)
        r = T(-5):T(5)
        @test (@inferred r[I(2):I(4)]) === T(-4):T(-2)
        @test (@inferred r[I(4):I(3)]) === T(-2):T(-3)
        for (s, x) in ((I(1):I(2):I(5), -5:2:-1), (I(5):-2:I(1), -1:-2:-5), (I(3):I(2):I(2), -3:2:-4))
            y = @inferred r[s]
            @test y isa StepRange{<:Signed,<:Signed} && y == x && first(y) == first(x)
            @test view(r, s) === y
        end
    end
    @test Base.OneTo(5)[UInt(1):UInt(2):UInt(5)] === 1:2:5
    @test (Int32(1):Int32(5))[0x1:0x2:0x5] === Int32(1):Int32(2):Int32(5)
    @test (Int8(-128):Int8(127))[0x01:0x80:0x81] == [-128, 0]
    @test (UInt(1):UInt(5))[UInt(1):UInt(2):UInt(5)] === UInt(1):UInt(2):UInt(5)
    @test (1:5)[UInt(3):typemax(UInt):UInt(3)] == 3:3
end

# indexing with negative ranges (#8351)
for a=AbstractRange[3:6, 0:2:10], b=AbstractRange[0:1, 2:-1:0]
    @test_throws BoundsError a[b]
end

# avoiding intermediate overflow (#5065)
@test length(1:4:typemax(Int)) == div(typemax(Int), 4) + 1
@test checked_length(1:4:typemax(Int)) == div(typemax(Int), 4) + 1 # computed exactly in modulo arithmetic

@testset "overflow in length" begin
    Tset = Int === Int64 ? (Int, UInt, Int128, UInt128) :
                           (Int, UInt, Int64, UInt64, Int128, UInt128)
    for T in Tset
        @test length(zero(T):typemax(T)) == typemin(T)
        @test length(typemin(T):typemax(T)) == T(0)
        @test length(zero(T):one(T):typemax(T)) == typemin(T)
        @test length(typemin(T):one(T):typemax(T)) == T(0)
        @test length(StepRange{T,BigInt}(zero(T), 1, typemax(T))) == typemin(T)
        @test length(StepRange{T,BigInt}(typemin(T), 1, typemax(T))) == T(0)
        @test_throws OverflowError checked_length(zero(T):typemax(T))
        @test_throws OverflowError checked_length(typemin(T):typemax(T))
        @test_throws OverflowError checked_length(zero(T):one(T):typemax(T))
        @test_throws OverflowError checked_length(typemin(T):one(T):typemax(T))
        @test length(one(T):typemax(T)) == checked_length(one(T):typemax(T)) == typemax(T)
        if T <: Signed
            @test length(-one(T):typemax(T)-one(T)) == typemin(T)
            @test length(-one(T):one(T):typemax(T)-one(T)) == typemin(T)
            @test length(-one(T):typemax(T)) == typemin(T) + T(1)
            @test length(zero(T):typemin(T):typemin(T)) == 2
            @test length(one(T):typemin(T):typemin(T)) == 2
            @test length(typemax(T):typemin(T):typemin(T)) == 2
            @test length(-one(T):typemin(T):typemin(T)) == 1
            @test length(zero(T):typemin(T):zero(T)) == 1
            @test length(zero(T):typemin(T):one(T)) == 0
            @test_throws OverflowError checked_length(-one(T):typemax(T)-one(T))
            @test_throws OverflowError checked_length(-one(T):one(T):typemax(T)-one(T))
            @test_throws InexactError checked_length(zero(T):typemin(T):typemin(T)) == 2 # this can be improved
            @test_throws InexactError checked_length(one(T):typemin(T):typemin(T)) == 2 # this can  be improved
            @test_throws InexactError checked_length(typemax(T):typemin(T):typemin(T)) == 2 # this can  be improved
        end
    end
end

# A number type with the overflow behavior of `UInt8`. Conversion to `Integer` returns an
# `Int32`, i.e., a type with different `typemin`/`typemax`. See  #41479
struct OverflowingReal <: Real
    val::UInt8
end
OverflowingReal(x::OverflowingReal) = x
Base.:<(x::OverflowingReal, y::OverflowingReal) = x.val < y.val
Base.:(==)(x::OverflowingReal, y::OverflowingReal) = x.val == y.val
Base.:<=(x::OverflowingReal, y::OverflowingReal) = x.val <= y.val
Base.:+(x::OverflowingReal, y::OverflowingReal) = OverflowingReal(x.val + y.val)
Base.:-(x::OverflowingReal, y::OverflowingReal) = OverflowingReal(x.val - y.val)
Base.round(x::OverflowingReal, ::RoundingMode) = x
Base.Integer(x::OverflowingReal) = Int32(x.val)
@test length(OverflowingReal(1):OverflowingReal(0)) == 0

@testset "loops involving typemin/typemax" begin
    n = 0
    s = 0
    # loops ending at typemax(Int)
    for i = (typemax(Int)-1):typemax(Int)
        s += 1
        @test s <= 2
    end
    @test s == 2

    s = 0
    for i = (typemax(Int)-2):(typemax(Int)-1)
        s += 1
        @test s <= 2
    end
    @test s == 2

    s = 0
    for i = typemin(Int):(typemin(Int)+1)
        s += 1
        @test s <= 2
    end
    @test s == 2

    # loops covering the full range of integers
    s = 0
    for i = typemin(UInt8):typemax(UInt8)
        s += 1
    end
    @test s == 256

    s = 0
    for i = typemin(UInt):typemax(UInt)
        i == 10 && break
        s += 1
    end
    @test s == 10

    s = 0
    for i = typemin(UInt8):one(UInt8):typemax(UInt8)
        s += 1
    end
    @test s == 256

    s = 0
    for i = typemin(UInt):1:typemax(UInt)
        i == 10 && break
        s += 1
    end
    @test s == 10

    # loops past typemax(Int)
    n = 0
    s = Int128(0)
    for i = typemax(UInt64)-2:typemax(UInt64)
        n += 1
        s += i
    end
    @test n == 3
    @test s == 3*Int128(typemax(UInt64)) - 3

    # loops over empty ranges
    s = 0
    for i = 0xff:0x00
        s += 1
    end
    @test s == 0

    s = 0
    for i = Int128(typemax(Int128)):Int128(typemin(Int128))
        s += 1
    end
    @test s == 0
end

@testset "sums of ranges" begin
    @test sum(1:100) == 5050
    @test sum(0:100) == 5050
    @test sum(-100:100) == 0
    @test sum(0:2:100) == 2550
    # the sum of a `StepRangeLen` of small integers may not fit in the element type
    @test @inferred(sum(range(0x00, length=0xff))) === UInt(32385)
    @test @inferred(sum(Int8(1) .* (Int8(1):Int8(100)))) === 5050
    @test sum(StepRangeLen{UInt8,UInt8,UInt8,UInt8}(0x64, 0x01, 0x0a)) === UInt(1045)
    @test_throws InexactError sum(range(0xff, length=0x02)) # the last element does not fit
end
@testset "overflowing sums (see #5798)" begin
    if Sys.WORD_SIZE == 64
        @test sum(Int128(1):10^18) == div(10^18 * (Int128(10^18)+1), 2)
        @test sum(Int128(1):10^18-1) == div(10^18 * (Int128(10^18)-1), 2)
    else
        @test sum(Int64(1):10^9) == div(10^9 * (Int64(10^9)+1), 2)
        @test sum(Int64(1):10^9-1) == div(10^9 * (Int64(10^9)-1), 2)
    end
end
@testset "Tricky sums of StepRangeLen #8272" begin
    @test sum(10000.:-0.0001:0) == 5.00000005e11
    @test sum(0:0.001:1) == 500.5
    @test sum(0:0.000001:1) == 500000.5
    @test sum(0:0.1:10) == 505.
end
@testset "sum(::StepRangeLen) with a start of another type than the elements or the length" begin
    for L in (Int, UInt, UInt128)
        for (a, st) in ((-5, 0.5), (-5, 0.5f0), (-5, big(0.5)), (-5, 0.5im), (-5, big(1)),
                        (-5, big(1)//2), (-5//2, 0.5), (Int8(-5), 0.5))
            r = StepRangeLen(a, st, L(3))
            @test (@inferred sum(r)) == 3a + 3st
            @test sum(r) isa eltype(r)
        end
        @test sum(range(-5; step=big(0.5), length=L(3))) == -13.5
        # the sum doesn't fit in the type of the start
        for a in (typemin(Int), typemax(Int)), st in (0.5, big(0.5), big(1)//2, 0.5im, big(1))
            @test sum(StepRangeLen(a, st, L(5))) ≈ 5big(a) + 10st
        end
    end
    # the sum of integers wraps around
    @test sum(StepRangeLen(typemax(Int), 0, 2)) === -2
    @test sum(StepRangeLen(typemax(UInt), UInt(0), UInt(2))) === typemax(UInt) - 1
end
@testset "sums of ranges with overflow in the start or step times the length" begin
    # The sum of integers wraps around, but an overflow on the way to it doesn't matter
    for T in (Int32, Int64, Int128), L in (Int, UInt)
        x = typemax(T) ÷ T(16)
        for r in (StepRangeLen(-10x, x, L(21)), StepRangeLen(-10x, x, L(20)), StepRangeLen(0, x, L(17)),
                  StepRangeLen(typemax(T), -one(T), L(100)), StepRangeLen(x, x, L(21), L(11)),
                  StepRangeLen(typemin(T), one(T), L(100)), StepRangeLen{T}(x, 1, L(100)),
                  StepRangeLen(x + 0im, x*im, L(10)), StepRangeLen(x, x*im, L(10)),
                  StepRangeLen(x + 0im, 1, L(100)))
            @test (@inferred sum(r)) === sum(collect(r))
        end
    end
    y = typemax(Int) ÷ 16
    @test (@inferred sum(y .* (-10:10))) === 0
    # rational numbers don't wrap around, but the sum fits here
    for a in (-10y//1, -10y), L in (Int, UInt)
        @test (@inferred sum(StepRangeLen(a, y//1, L(21)))) == 0
    end
    @test sum(StepRangeLen(UInt(5), -1//3, 3)) == 14
    @test sum(StepRangeLen(UInt(5), typemax(UInt) ÷ 9, UInt(100))) ===
        sum(collect(StepRangeLen(UInt(5), typemax(UInt) ÷ 9, UInt(100))))
    @test sum(StepRangeLen(typemax(Int64), Int128(1), 100)) === 100*Int128(typemax(Int64)) + 4950
    # the sum of small integers is an `Int` or a `UInt`
    for T in (Int8, UInt8, Int16, UInt16)
        r = StepRangeLen{T}(1, 1, 100)
        @test (@inferred sum(r)) === sum(collect(r)) == 5050
        @test sum(StepRangeLen{T}(1, 1, 0)) === sum(T[])
    end

    # other elements don't wrap around
    n = typemax(Int) ÷ 4
    for a in (0.5, big(0.5), 0.5im, big(0.5)*im, pi, big(1)//2, big(1)),
            st in (typemax(Int), typemin(Int), typemax(Int)*im), L in (Int, UInt)
        r = StepRangeLen(a, st, L(n))
        @test (@inferred sum(r)) ≈ n*big(a) + st*(big(n)*(n - 1) ÷ 2)
        @test sum(r) isa eltype(r)
    end
    @test sum(range(big(0.5); step=10^9, length=2*10^5)) == 19999900000000100000
    for a in (0.5f0, big(0.5), 0.5im), st in (UInt(2), typemax(UInt), Complex(typemax(UInt), UInt(1)))
        r = StepRangeLen(a, st, 3)
        @test (@inferred sum(r)) ≈ sum(collect(r)) ≈ 3a + 3big(st)
    end
    @test sum(StepRangeLen(Float16(0), Float16(0.01), 1000)) === Float16(499500 * Float64(Float16(0.01)))
    for T in (Int, UInt)
        @test sum(LinRange{Int}(-5, -1, T(5))) === -15.0
        @test sum(LinRange{Int}(typemax(Int), typemax(Int), T(100))) ≈ 100.0*typemax(Int)
    end
end
@testset "sum(::StepRangeLen) with a start that is less precise than the elements" begin
    for a in (pi, 0.1), st in (big(0.5), big(0.5)*im), n in (3, UInt(3))
        r = StepRangeLen(a, st, n)
        @test sum(r) ≈ sum(collect(r)) rtol=4eps(BigFloat)
    end
end
@testset "sum(::StepRangeLen) includes the low word of the step contribution" begin
    # the low part `s_lo` of the step sum used to be dropped, giving a 1-2 ULP error
    # (e.g. 43.65000000000001 instead of 43.65)
    @test sum(range(-3.5, 4.4, length=97)) == 43.65
    @test sum(range(-3.5, 4.4, length=97)) == Float64(sum(big, range(-3.5, 4.4, length=97)))
end
@testset "broadcasted operations with scalars" for T in (Int, UInt, Int128)
    @test broadcast(-, T(1):3, 2) === T(1)-2:1
    @test broadcast(-, T(1):3, 0.25) === range(T(1)-0.25, length=T(3)) == T(1)-0.25:3-0.25
    @test broadcast(+, T(1):3) === T(1):3
    @test broadcast(+, T(1):3, 2) === T(3):5
    @test broadcast(+, T(1):3, 0.25) === range(T(1)+0.25, length=T(3)) == T(1)+0.25:3+0.25
    @test broadcast(+, T(1):2:6, 1) === T(2):2:6
    @test broadcast(+, T(1):2:6, 0.3) === range(T(1)+0.3, step=2, length=T(3)) == T(1)+0.3:2:5+0.3
    @test broadcast(-, T(1):2:6, 1) === T(0):2:4
    @test broadcast(-, T(1):2:6, 0.3) === range(T(1)-0.3, step=2, length=T(3)) == T(1)-0.3:2:5-0.3
    is_unsigned = T <: Unsigned
    @test length(broadcast(-, T(1):3, 2)) === length(T(1)-2:T(3)-2) === (is_unsigned ? T(0) : T(3))
    @test broadcast(-, T(1):3) == -T(1):-1:-T(3)
    @test broadcast(-, 2, T(1):3) == T(1):-1:-T(1)
end
@testset "negating a step of typemin($T)" for T in (Int8, Int16, Int32, Int64, Int128)
    s = typemin(T)
    r = T(5):s:s+T(5)
    @test_throws OverflowError (-r)
    @test_throws OverflowError (.-r)
    @test_throws OverflowError (T(0) .- r)
    @test_throws OverflowError ((T(1)//T(2)) .- r)
    # The step of the result is a float
    @test 1.5 .- r == 1.5 .- Vector(r)
    @test π .- r ≈ π .- Vector(r) # not equal, since the range has more than the `Float64` value of `π`
    # The elements of the result wrap around, and differ by `typemin` again
    @test T(7) .- r == T(7) .- Vector(r)
    @test -(T(0):s:s) == .-(T(0):s:s) == T(0) .- (T(0):s:s) == [T(0), s]
    # Fewer than two elements don't need the negated step
    for start in (T(-1), T(0), T(5)), x in (T(0), T(7), s, typemax(T), 1.5)
        r1 = start:s:start
        @test -r1 == .-r1 == [-start]
        @test x .- r1 == [x - start]
        r0 = start:s:T(6)
        @test isempty(r0) && isempty(-r0) && isempty(.-r0) && isempty(x .- r0)
        @test typeof(-r0) === typeof(-r1) && typeof(x .- r0) === typeof(x .- r1)
    end
end
@testset "negating a step of typemin of a smaller type than the elements" begin
    r = 1000:Int8(-128):0
    @test_throws OverflowError (-r)
    @test_throws OverflowError (.-r)
    @test_throws OverflowError (7 .- r)
    @test 0.5 .- r == 0.5 .- Vector(r)
end
@testset "subtracting a range with an integer step from a float" begin
    # The negated step doesn't fit into the signed type
    @test 1.5 .- StepRange(0x00, 0x82, 0x82) == [1.5, -128.5]
    # A `BigInt` step makes the result a range of `BigFloat`s, as for `.+`
    r = StepRange(1, big(2), 5)
    @test eltype(1.5 .- r) === eltype(1.5 .+ r) === BigFloat
    @test 1.5 .- r == [0.5, -1.5, -3.5]
end
@testset "operations between ranges and arrays" for T in (Int, UInt, Int128)
    @test all(([T(1):5;] + (T(5):-1:1)) .=== T(6))
    @test all(((T(5):-1:1) + [T(1):5;]) .=== T(6))
    @test all(([T(1):5;] - (T(1):5)) .=== T(0))
    @test all(((T(1):5) - [T(1):5;]) .=== T(0))
end
@testset "issue #32442: Broadcasting over views with non-`Int` indices" begin
    a=rand(UInt32,20)
    c=rand(UInt64,5)
    @test reinterpret(UInt64,view(a,UInt64.(11:20))) .- c ==
          reinterpret(UInt64,view(a,(11:20))) .- c ==
          reinterpret(UInt64,view(a,(UInt64(11):UInt64(20)))) .- c ==
          copy(reinterpret(UInt64,view(a,(UInt64(11):UInt64(20))))) .- c

    @test view(a,(Int32(11):Int32(20))) .+ [1] == a[11:20] .+ 1
end
@testset "tricky floating-point ranges" begin
    for (start, step, stop, len) in ((1, 1, 3, 3), (0, 1, 3, 4),
                                    (3, -1, -1, 5), (1, -1, -3, 5),
                                    (0, 1, 10, 11), (0, 7, 21, 4),
                                    (0, 11, 33, 4), (1, 11, 34, 4),
                                    (0, 13, 39, 4), (1, 13, 40, 4),
                                    (11, 11, 33, 3), (3, 1, 11, 9),
                                    (0, 10, 55, 0), (0, -1, 5, 0), (0, 10, 5, 0),
                                    (0, 1, 5, 0), (0, -10, 5, 0), (0, -10, 0, 1),
                                    (0, -1, 1, 0), (0, 1, -1, 0), (0, -1, -10, 11))
        r = start/10:step/10:stop/10
        a = Vector(start:step:stop)./10
        ra = Vector(r)

        @test r == a
        @test isequal(r, a)

        @test r == ra
        @test isequal(r, ra)

        @test hash(r) == hash(a)
        @test hash(r) == hash(ra)

        if len > 0
            l = range(start/10, stop=stop/10, length=len)
            la = Vector(l)

            @test a == l
            @test r == l
            @test isequal(a, l)
            @test isequal(r, l)

            @test l == la
            @test isequal(l, la)

            @test hash(l) == hash(a)
            @test hash(l) == hash(la)
        end
    end

    @test 1.0:1/49:27.0 == range(1.0, stop=27.0, length=1275) == [49:1323;]./49
    @test isequal(1.0:1/49:27.0, range(1.0, stop=27.0, length=1275))
    @test isequal(1.0:1/49:27.0, Vector(49:1323)./49)
    @test hash(1.0:1/49:27.0) == hash(range(1.0, stop=27.0, length=1275)) == hash(Vector(49:1323)./49)

    @test [prevfloat(0.1):0.1:0.3;] == [prevfloat(0.1), 0.2, 0.3]
    @test [nextfloat(0.1):0.1:0.3;] == [nextfloat(0.1), 0.2]
    @test [prevfloat(0.0):0.1:0.3;] == [prevfloat(0.0), 0.1, 0.2]
    @test [nextfloat(0.0):0.1:0.3;] == [nextfloat(0.0), 0.1, 0.2]
    @test [0.1:0.1:prevfloat(0.3);] == [0.1, 0.2]
    @test [0.1:0.1:nextfloat(0.3);] == [0.1, 0.2, nextfloat(0.3)]
    @test [0.0:0.1:prevfloat(0.3);] == [0.0, 0.1, 0.2]
    @test [0.0:0.1:nextfloat(0.3);] == [0.0, 0.1, 0.2, nextfloat(0.3)]
    @test [0.1:prevfloat(0.1):0.3;] == [0.1, 0.2, 0.3]
    @test [0.1:nextfloat(0.1):0.3;] == [0.1, 0.2]
    @test [0.0:prevfloat(0.1):0.3;] == [0.0, prevfloat(0.1), prevfloat(0.2), 0.3]
    @test [0.0:nextfloat(0.1):0.3;] == [0.0, nextfloat(0.1), nextfloat(0.2)]
end

function loop_range_values(::Type{T}) where T
    for a = -5:25,
        s = [-5:-1; 1:25; ],
        d = 1:25,
        n = -1:15

        denom = convert(T, d)
        strt = convert(T, a)/denom
        Δ     = convert(T, s)/denom
        stop  = convert(T, (a + (n - 1) * s)) / denom
        vals  = T[a:s:(a + (n - 1) * s); ] ./ denom
        r = strt:Δ:stop
        @test [r;] == vals
        @test [range(strt, stop=stop, length=length(r));] == vals
        n = length(r)
        @test [r[1:n];] == [r;]
        @test [r[2:n];] == [r;][2:end]
        @test [r[1:3:n];] == [r;][1:3:n]
        @test [r[2:2:n];] == [r;][2:2:n]
        @test [r[n:-1:2];] == [r;][n:-1:2]
        @test [r[n:-2:1];] == [r;][n:-2:1]
    end
end

@testset "issue #7420 for type $T" for T = (Float32, Float64,) # BigFloat),
    loop_range_values(T)
end

@testset "issue #20373 (unliftable ranges with exact end points)" begin
    @test [3*0.05:0.05:0.2;]    == [range(3*0.05, stop=0.2, length=2);]   == [3*0.05,0.2]
    @test [0.2:-0.05:3*0.05;]   == [range(0.2, stop=3*0.05, length=2);]   == [0.2,3*0.05]
    @test [-3*0.05:-0.05:-0.2;] == [range(-3*0.05, stop=-0.2, length=2);] == [-3*0.05,-0.2]
    @test [-0.2:0.05:-3*0.05;]  == [range(-0.2, stop=-3*0.05, length=2);] == [-0.2,-3*0.05]
end

function range_fuzztests(::Type{T}, niter, nrange) where {T}
    for i = 1:niter, n in nrange
        strt, Δ = randn(T), randn(T)
        Δ == 0 && continue
        stop = strt + (n-1)*Δ
        # `n` is not necessarily unique s.t. `strt + (n-1)*Δ == stop`
        # so test that `length(strt:Δ:stop)` satisfies this identity
        # and is the closest value to `(stop-strt)/Δ` to do so
        lo = hi = n
        while strt + (lo-1)*Δ == stop; lo -= 1; end
        while strt + (hi-1)*Δ == stop; hi += 1; end
        m = clamp(round(Int, (stop-strt)/Δ) + 1, lo+1, hi-1)
        r = strt:Δ:stop
        @test m == length(r)
        @test strt == first(r)
        @test Δ == step(r)
        # potential floating point error:
        #   stop = strt + (n-1)*Δ
        #      *          error <= eps((n-1)*Δ)/2 <= abs((n-1)*Δ)/2 * eps(T)
        #      +          error <= eps(stop)/2    <= abs(stop)/2    * eps(T)
        #   last(r)
        #     rat(strt)   error <= eps(strt)/2    <= abs(strt)/2    * eps(T)
        #     rat(Δ)      error <= (n-1)*eps(Δ)/2 <= abs((n-1)*Δ)/2 * eps(T)
        #     T(...)      error <= eps(last(r))/2 <= abs(stop)/2    * eps(T)
        @test stop ≈ last(r) atol = (abs(strt)/2 + (n-1)*abs(Δ) + abs(stop)) * eps(T)
        l = range(strt, stop=stop, length=n)
        @test n == length(l)
        @test strt == first(l)
        @test stop == last(l)
    end
end
@testset "range fuzztests for $T" for T = (Float32, Float64,)
    range_fuzztests(T, 2^15, 1:5)
end

@testset "float ranges include a `stop` that the next element would hit" begin
    # `b - a` is 2.5, which rounds down to 2, but `a + 3` rounds to `b`
    for T in (Float16, Float32, Float64, BigFloat)
        b = T(2)^(precision(T) - 1)
        a = b - T(2.5)
        @test a + 3 == b
        @test a:b == T[a, a+1, a+2, b]
        @test -a:-1:-b == T[-a, -a-1, -a-2, -b]
    end
    # `a + n*s` is above `b` for `Float16` and `Float32`, but the elements are more precise
    @test length(-1.31f0:0.74f0:20.89f0) == 31
    @test last(-1.31f0:0.74f0:20.89f0) == 20.89f0
    @test length(-1.31f0:0.74f0:prevfloat(20.89f0)) == 30
    let a = Float16(-1.55), s = Float16(0.72), b = Float16(9.97) # computed with rationals
        @test length(a:s:b) == 17
        @test last(a:s:b) == b
    end
    @test all(length(a:s:Float32(widen(a) + n*widen(s))) == n + 1
              for a in Float32.((-9:9).*log(2)), s in Float32.([-9:-1; 1:9].*log(3)), n in 0:12)
    # issue #20373 for other types
    @test 3*big"0.05":big"0.05":4*big"0.05" == [3*big"0.05", 4*big"0.05"]
    @test all(length(a:s:a+n*s) == n + 1
              for a in big.(-9:9)./7, s in big.([-9:-1; 1:9])./10, n in 0:12)
    # `start + step == stop`, so there are 2 elements, although the next one would be `stop`
    @test Float16(1.4) + Float16(0.0008774) == Float16(1.401)
    @test length(Float16(1.4):Float16(0.0008774):Float16(1.401)) == 2
    # if more than one length fits, use the closest to `(stop - start)/step + 1` (#20532)
    @test length(1.3173739f0:-2.3759904f-8:1.3173739f0) == 1
    @test length(big(1.0):eps(big(1.0))/8:big(1.0)) == 1
end

@testset "Inexact errors on 32 bit architectures. #22613" begin
    @test first(range(log(0.2), stop=log(10.0), length=10)) == log(0.2)
    @test last(range(log(0.2), stop=log(10.0), length=10)) == log(10.0)
end

@testset "ranges with a step much smaller than the endpoints (#58138)" begin
    for x in (0.7071067811865475, 1.0, 2.0^53 - 1), a in (x, -x), len in (1450, 10^6)
        for (start, stop) in ((a, nextfloat(a)), (nextfloat(a), a))
            r = range(start, stop; length=len)
            @test length(r) == len
            @test first(r) == r[len÷4] == start
            @test last(r) == r[3len÷4] == stop
        end
    end
    # integers that are equal when converted to Float64
    @test range(Int64(10)^16, Int64(10)^16 + 1; length=5) == fill(1.0e16, 5)
end

@testset "float ranges with unsigned numbers (#57113)" begin
    for T in (Float32, Float64), L in (UInt32, UInt64, UInt128)
        for f in (n -> range(T(0.1), T(5); length=n), n -> range(-1, T(1); length=n),
                  n -> range(-T(pi), T(1); length=n), n -> range(T(1), -T(pi); length=n),
                  n -> range(T(-1); step=T(0.5), length=n), n -> range(; stop=1, step=T(0.5), length=n))
            r, u = f(101), f(L(101))
            v = collect(r)
            @test collect(u) == v
            @test (first(u), step(u), last(u)) === (first(r), step(r), last(r))
            @test sum(u) === sum(r)
            @test collect(reverse(u)) == reverse(v)
            @test collect(u .+ u) == collect(r .+ r)
            for (i, j) in ((1, 3), (40, 60), (99, 101)), I in (Int, L)
                @test collect(u[I(i):I(j)]) == collect(r[i:j])
                @test collect(u[I(i):I(2):I(j)]) == collect(r[i:2:j])
                @test collect(u[I(j):-1:I(i)]) == collect(r[j:-1:i])
            end
        end
    end
    # the length of a range of `UInt`s is a `UInt`, too (#64191)
    r = UInt(1):UInt(2):UInt(5)
    @test r .- 2.0 == [-1.0, 1.0, 3.0]
    @test 2.0 .- r == [1.0, -1.0, -3.0]
    @test -2.0 .* r == [-2.0, -6.0, -10.0]
    @test r ./ -2.0 == [-0.5, -1.5, -2.5]
    @test r .* (1//2) == [1//2, 3//2, 5//2]
    # differences of indices that only fit in an unsigned type
    @test last(range(0.0, 1.0; length=typemax(UInt))) == 1.0
    @test range(-1.0, 1.0; length=typemax(UInt))[[begin, end]] == [-1.0, 1.0]
    # unsigned endpoints
    @test range(UInt(1), UInt(5); length=5) == range(UInt(1), UInt(5); length=UInt(5)) == 1.0:5.0
    @test range(UInt(5), UInt(1); length=3) == 5.0:-2.0:1.0
end

@testset "ranges with very small endpoints for type $T" for T = (Float32, Float64)
    z = zero(T)
    u = eps(z)
    @test first(range(u, stop=u, length=0)) == u
    @test last(range(u, stop=u, length=0)) == u
    @test first(range(-u, stop=u, length=0)) == -u
    @test last(range(-u, stop=u, length=0)) == u
    @test [range(-u, stop=u, length=0);] == []
    @test [range(-u, stop=-u, length=1);] == [-u]
    @test [range(-u, stop=u, length=2);] == [-u,u]
    @test [range(-u, stop=u, length=3);] == [-u,0,u]
    @test first(range(-u, stop=-u, length=0)) == -u
    @test last(range(-u, stop=-u, length=0)) == -u
    @test first(range(u, stop=-u, length=0)) == u
    @test last(range(u, stop=-u, length=0)) == -u
    @test [range(u, stop=-u, length=0);] == []
    @test [range(u, stop=u, length=1);] == [u]
    @test [range(u, stop=-u, length=2);] == [u,-u]
    @test [range(u, stop=-u, length=3);] == [u,0,-u]
    v = range(-u, stop=u, length=12)
    @test length(v) == 12
    @test [-3u:u:3u;] == [range(-3u, stop=3u, length=7);] == [-3:3;].*u
    @test [3u:-u:-3u;] == [range(3u, stop=-3u, length=7);] == [3:-1:-3;].*u
end

@testset "ranges whose (stop-start)/step underflows for type $T" for T = (Float16, Float32, Float64)
    z = zero(T)
    u = eps(z)
    m = floatmax(T)
    for start in (z, -z, u, -u), step in (T(5), m)
        # `stop` is on the wrong side of `start`
        @test [start:step:prevfloat(start);] == []
        @test [start:-step:nextfloat(start);] == []
        @test [range(start; step, stop=prevfloat(start));] == []
        # `stop` is before the second element
        @test [start:step:nextfloat(start);] == [start]
        @test [start:-step:prevfloat(start);] == [start]
        # `stop` is equal to `start`
        @test [start:step:start;] == [start:-step:start;] == [start]
    end
    @test [z:m:-z;] == [z:-m:-z;] == [-z:m:z;] == [-z:-m:z;] == [z]
    @test isempty(z:T(Inf):-u)
end

@testset "range with very large endpoints for type $T" for T = (Float32, Float64)
    largeint = Int(min(maxintfloat(T), typemax(Int)))
    a = floatmax(T)
    for i = 1:5
        @test [range(a, stop=a, length=1);] == [a]
        @test [range(-a, stop=-a, length=1);] == [-a]
        b = floatmax(T)
        for j = 1:5
            @test [range(-a, stop=b, length=0);] == []
            @test [range(-a, stop=b, length=2);] == [-a,b]
            @test [range(-a, stop=b, length=3);] == [-a,(b-a)/2,b]
            @test [range(a, stop=-b, length=0);] == []
            @test [range(a, stop=-b, length=2);] == [a,-b]
            @test [range(a, stop=-b, length=3);] == [a,(a-b)/2,-b]
            for c = largeint-3:largeint
                s = range(-a, stop=b, length=c)
                @test first(s) == -a
                @test last(s) == b
                @test length(s) == c
                s = range(a, stop=-b, length=c)
                @test first(s) == a
                @test last(s) == -b
                @test length(s) == c
            end
            b = prevfloat(b)
        end
        a = prevfloat(a)
    end
    @test (1:2:3)[StepRangeLen{Bool}(true,-1,2)] == [1]
end

@testset "elements of ranges near floatmax for type $T" for T in (Float16, Float32, Float64)
    m = floatmax(T)
    for a in (m, prevfloat(m, 3), m*T(0.97)), b in (m, prevfloat(m, 2), m*T(0.89)), n in 3:12
        for (x, y) in ((-a, b), (a, -b))
            v = collect(range(x, y; length=n))
            @test first(v) == x
            @test last(v) == y
            @test maximum(abs, v - collect(LinRange(x, y, n))) <= 2eps(m)
        end
    end
    # the other end is the element closest to zero
    for y in (-m/4, T(0.3), T(-sqrt(2))), n in 3:12
        r = range(m, y; length=n)
        @test first(r) == m
        @test last(r) == y
    end
end

@testset "endpoints of ranges near floatmin for type $T" for T = (Float16, Float32)
    x = floatmin(T)
    for (a, b) in ((zero(T), x), (-x, x), (x/3, -x/7)), n in (3:12..., 1001)
        r = range(a, b; length=n)
        @test first(r) == a
        @test last(r) == b
    end
end

@testset "ranges whose length is not exact in their element type" begin
    for (a, b, n) in ((0.42228013f0, 0f0, 33555315), (sqrt(2f0), 0f0, 2^24 + 1),
                      (1f0, -sqrt(2f0), 2^27 + 5), (Float16(1e-4), Float16(0.25), 2^16))
        r = range(a, b; length=n)
        @test length(r) == n
        @test first(r) == a
        @test last(r) == b
    end
end

# issue #20380
let r = LinRange(1,4,4)
    @test isa(r[1:4], LinRange)
end

@testset "range with 1 or 0 elements (whose step length is NaN)" begin
    @test issorted(range(1, stop=1, length=0))
    @test issorted(range(1, stop=1, length=1))
end
@testset "sorting a range whose length overflows" begin
    r = typemax(Int):-1:typemin(Int)
    @test !issorted(r)
    @test sort(r) == typemin(Int):1:typemax(Int)
end
# near-equal ranges
@test 0.0:0.1:1.0 != 0.0f0:0.1f0:1.0f0

# comparing and hashing ranges
@testset "comparing and hashing ranges" begin
    Rs = AbstractRange[1:1, 1:1:1, 1:2, 1:1:2,
                       map(Int32,1:3:17), map(Int64,1:3:17), 1:0, 1:-1:0, 17:-3:0,
                       0.0:0.1:1.0, map(Float32,0.0:0.1:1.0),map(Float32,LinRange(0.0, 1.0, 11)),
                       1.0:eps():1.0 .+ 10eps(), 9007199254740990.:1.0:9007199254740994,
                       range(0, stop=1, length=20), map(Float32, range(0, stop=1, length=20)),
                       3:2, 5:-2:7, range(0.0, step=2.0, length=0), 3//2:3//2:0//1, LinRange(2,3,0),
                       Base.OneTo(1), 1:1, 1:-3:1, 1//1:1//3:1//1, range(1.0, step=2.5, length=1),
                       LinRange(1,1,1), LinRange(1,1,2), StepRangeLen(1, 0, 2), StepRangeLen(1, 0, 3)]
    for r in Rs
        local r
        ar = Vector(r)
        @test r == ar
        @test isequal(r,ar)
        @test hash(r) == hash(ar)
        for s in Rs
            as = Vector(s)
            @test isequal(r,s) == (hash(r)==hash(s))
            @test (r==s) == (ar==as)
        end
    end
end

# issue #50039
@testset "comparing ranges that differ only between their ends" begin
    for (r, s) in [(0:1/24:365-1/48-0.001, 0:1/24:365-1/48),
                   # Float64 is enough to compute the elements of Float32 ranges
                   (StepRangeLen{Float32}(0.0, 0.1, 1001), StepRangeLen{Float32}(0.0, 0.1*(1+1e-8), 1001)),
                   # the same step, but another reference
                   (StepRangeLen(0.0, 0.1, 11), StepRangeLen(0.5, 0.1, 11, 6)),
                   (StepRangeLen(0.0, 0.1, 11), StepRangeLen{Float64,Float64,Float64,Int128}(0.5, 0.1, 11, 6))]
        @test first(r) == first(s) && step(r) == step(s) && last(r) == last(s) && length(r) == length(s)
        @test collect(r) != collect(s)
        @test r != s
        @test s != r
        @test r == r == copy(r) == collect(r)
        @test s == s == copy(s) == collect(s)
    end
    # equal elements from another reference or step
    @test 0.0:0.5:5.0 == StepRangeLen(0.0, 0.5, 11) == StepRangeLen(2.5, 0.5, 11, 6)
    @test StepRangeLen(1e16, 0.1, 3) == StepRangeLen(1e16, 0.2, 3)
    @test StepRangeLen(2, 0, 3) == StepRangeLen(2, 0, 3, 2) != StepRangeLen(2, 0, 4)
    @test 1:2:5 == StepRangeLen(3, 2, 3, 2) == 1:2:5 != StepRangeLen(3, 2, 4, 2)
    # an integer range with a float step rounds, and an unsigned step can wrap around
    let r = Int64(2)^53-1:Int64(1):Int64(2)^53+2, s = StepRangeLen{Int64}(first(r), 1.0, 4)
        @test first(r) == first(s) && step(r) == step(s) && last(r) == last(s)
        @test collect(r) != collect(s)
        @test r != s
        @test s != r
    end
    @test UInt(5):-1:UInt(3) == UInt(1) .* (UInt(5):-1:UInt(3)) == UInt(5):-1:UInt(3)
    @test 0x00:0x02:0x06 != StepRangeLen(0x00, 0x02, 0) != 0x00:0x02:0x06
    # NaN is not equal to itself
    for r in (StepRangeLen(NaN, 1.0, 3), StepRangeLen(0.0, NaN, 3), StepRangeLen(0.0, Inf, 3, 2))
        @test any(isnan, r)
        @test r != r
        @test isequal(r, r)
    end
end

@testset "comparing UnitRanges and OneTo" begin
    @test 1:2:10 == 1:2:10 != 1:3:10 != 1:3:13 != 2:3:13 == 2:3:11 != 2:11
    @test 1:1:10 == 1:10 == 1:10 == Base.OneTo(10) == Base.OneTo(10)
    @test 1:10 != 2:10 != 2:11 != Base.OneTo(11)
    @test Base.OneTo(10) != Base.OneTo(11) != 1:10
    @test Base.OneTo(0) == 5:4
end
# issue #2959
@test 1.0:1.5 == 1.0:1.0:1.5 == 1.0:1.0
@test_broken 1.0:(.3-.1)/.1 == 1.0:2.0 # (this is just shy of 2.0)

@testset "length with typemin/typemax" begin
    let r = typemin(Int64):2:typemax(Int64)
        @test first(r) == typemin(Int64)
        @test last(r) == typemax(Int64) - 1
        @test length(r) == typemin(Int64)
        @test_throws OverflowError checked_length(r)
    end
    let r = typemax(Int64):-2:typemin(Int64)
        @test first(r) == typemax(Int64)
        @test last(r) == typemin(Int64) + 1
        @test length(r) == typemin(Int64)
        @test_throws OverflowError checked_length(r)
    end

    let r = typemin(Int64):3:typemax(Int64)
        @test length(r) == checked_length(r) == 6148914691236517206
    end
    let r = typemax(Int64):-3:typemin(Int64)
        @test length(r) == checked_length(r) == 6148914691236517206
    end

    for s in 3:100
        r = typemin(Int):s:typemax(Int)
        br = big(typemin(Int)):big(s):big(typemax(Int))
        @test length(r) == checked_length(r) == length(br)

        r = typemax(Int):-s:typemin(Int)
        br = big(typemax(Int)):big(-s):big(typemin(Int))
        @test length(r) == checked_length(r) == length(br)
    end

    @test length(UInt(1):UInt(1):UInt(0)) == checked_length(UInt(1):UInt(1):UInt(0)) == 0
    @test length(typemax(UInt):UInt(1):(typemax(UInt)-1)) == checked_length(typemax(UInt):UInt(1):(typemax(UInt)-1)) == 0
    @test length(typemax(UInt):UInt(2):(typemax(UInt)-1)) == checked_length(typemax(UInt):UInt(2):(typemax(UInt)-1)) == 0
    @test length((typemin(Int)+3):5:(typemin(Int)+1)) == checked_length((typemin(Int)+3):5:(typemin(Int)+1)) == 0
end

# issue #6364
@test length((1:64)*(pi/5)) == 64

# an irrational for which only the documented methods are defined
struct Tau65013 <: AbstractIrrational end
Base.Float64(::Tau65013) = 2 * Float64(pi)
Base.Float32(::Tau65013) = 2 * Float32(pi)
Base.BigFloat(::Tau65013) = 2 * BigFloat(pi)

@testset "irrationals in ranges (#65013)" begin
    TP = Base.TwicePrecision
    constants = (π, ℯ, MathConstants.γ, MathConstants.φ, MathConstants.catalan, Tau65013())

    @testset "TwicePrecision{$T}($x)" for x in constants, T in (Float16, Float32, Float64)
        tp = TP{T}(x)
        @test tp.hi === T(x)
        @test tp.lo === T(setprecision(() -> big(x) - T(x), 256))
        # the precision of `BigFloat` does not matter
        @test setprecision(() -> TP{T}(x), 20) === tp
    end
    let tp = TP{BigFloat}(π)
        @test tp.hi == big(π)
        @test setprecision(() -> abs(big(tp) - big(π)) < 1e-150, 600)
    end

    # check that every element is correctly rounded, where `f(k)` is the exact value of `r[k+1]`
    function test_exact(f, r, T=Float64)
        @test r isa (T === Float64 ? StepRangeLen{T,TP{T},TP{T}} : StepRangeLen{T,Float64,Float64})
        @test collect(r) == T[f(k) for k in 0:length(r)-1]
    end

    @testset "$x" for x in constants
        bx = big(x)
        ints = (0:1000, Base.OneTo(1000), -500:500, -501:3:600, 400:-7:-400, 0x05:0xff,
                0x05:0x03:0xff, Int8(-128):Int8(127), Int8(100):Int8(-3):Int8(-100))
        floats = (0.0:1000.0, -500.0:500.0, 400.0:-7.0:-400.0)
        for r in (ints..., floats...)
            a, s = big(first(r)), big(step(r))
            for y in (x * r, r * x, x .* r, r .* x)
                test_exact(k -> (a + k*s) * bx, y)
                @test count(iszero, y) == count(iszero, r)
            end
            for y in (r / x, r ./ x, x \ r, x .\ r)
                test_exact(k -> (a + k*s) / bx, y)
                @test count(iszero, y) == count(iszero, r)
            end
            test_exact(k -> a + k*s + bx, r .+ x)
            test_exact(k -> a + k*s + bx, x .+ r)
            test_exact(k -> a + k*s - bx, r .- x)
            test_exact(k -> bx - (a + k*s), x .- r)
        end
        for s in (0.5, -0.5, 0.1, -0.1, 1, -1)
            test_exact(k -> bx + k*big(s), range(x; step=s, length=1000))
            test_exact(k -> bx - (999-k)*big(s), range(; stop=x, step=s, length=1000))
        end
        for a in (0, 0.0, 1, -7.5, 1000)
            test_exact(k -> a + k*bx, range(a; step=x, length=1000))
            test_exact(k -> a - (999-k)*bx, range(; stop=a, step=x, length=1000))
        end
        test_exact(k -> bx + k, range(x; length=1000))
        test_exact(k -> bx - (999-k), range(; stop=x, length=1000))
        test_exact(k -> bx + k*bx, range(x; step=x, length=1000))
        for T in (Float16, Float32)
            test_exact(k -> bx - big(k)/2, range(x; step=T(-0.5), length=50), T)
            test_exact(k -> -50 + k*bx, range(T(-50); step=x, length=50), T)
            test_exact(k -> bx - (49-big(k))/2, range(; stop=x, step=T(0.5), length=50), T)
        end
        # the precision of the other argument is kept if it is higher
        for a in (1, big(1), 1.0, big(1.0)), r in (range(a; step=x, length=3), range(; stop=a+2bx, step=x, length=3))
            a isa Union{BigInt,BigFloat} && @test r[2] == 1 + bx
        end
    end

    @testset "integers of large magnitude" begin
        for T in (Int64, UInt64, Int128, UInt128), r in (typemax(T)-5:typemax(T), typemin(T):typemin(T)+T(5))
            test_exact(k -> (big(first(r)) + k) * big(π), π * r)
            test_exact(k -> (big(first(r)) + k) + big(π), π .+ r)
        end
        test_exact(k -> (big(1) + (k - 256)*big(2)^55) * big(π), π * (typemin(Int64)+1:Int64(2)^55:typemax(Int64)))
        test_exact(k -> typemax(Int64) + k*big(π), range(typemax(Int64); step=π, length=9))
        test_exact(k -> k*big(typemax(Int64)) + big(π), range(π; step=typemax(Int64), length=9))
    end

    @testset "unsigned lengths" begin
        @test length(UInt64(5):-1:UInt64(0)) isa UInt64
        @test collect(π * (UInt64(5):-1:UInt64(0))) ≈ π * [5:-1:0;]
        @test collect((UInt64(5):-1:UInt64(0)) .- π) ≈ [5:-1:0;] .- π
        @test collect(range(π; step=0.5, length=UInt64(5))) ≈ π .+ [0:0.5:2;]
        @test collect(range(; stop=π, length=UInt64(5))) ≈ π .- [4:-1:0;]
    end

    @testset "short ranges" begin
        for r in (5:4, 5:-1:6, 5.0:4.0)
            @test isempty(π * r) && isempty(r / π) && isempty(r .+ π)
        end
        @test π * (3:3) == [Float64(3big(π))]
        @test isempty(range(π; step=1.0, length=0)) && isempty(range(; stop=1, step=π, length=0))
        @test only(range(π; step=1.0, length=1)) === only(range(; stop=π, step=1.0, length=1)) === Float64(π)
        @test_throws ArgumentError range(π; step=1.0, length=-1)
    end

    @testset "inference" begin
        @test @inferred(TP{Float64}(π)) === @inferred(TP{Float64}(π))
        for x in (π, Tau65013()), r in (1:3, 1:2:5, 0x1:0x3, 1.0:3.0)
            @inferred(x * r)
            @inferred(r / x)
            @inferred(broadcast(-, r, x))
            @inferred(range(x; step=step(r), length=3))
            @inferred((r -> range(; stop=first(r), step=x, length=3))(r))
        end
    end
end

@testset "issue #6973" begin
    r1 = 1.0:0.1:2.0
    r2 = 1.0f0:0.2f0:3.0f0
    r3 = 1:2:21
    @test r1 + r1 == 2*r1
    @test r1 + r2 == 2.0:0.3:5.0
    @test (r1 + r2) - r2 == r1
    @test r1 + r3 == convert(StepRangeLen{Float64}, r3) + r1
    @test r3 + r3 == 2 * r3
end

@testset "issue #7114" begin
    let r = -0.004532318104333742:1.2597349521122731e-5:0.008065031416788989
        @test length(r[1:end-1]) == length(r) - 1
        @test isa(r[1:2:end],AbstractRange) && length(r[1:2:end]) == div(length(r)+1, 2)
        @test r[3:5][2] ≈ r[4]
        @test r[5:-2:1][2] ≈ r[3]
        @test_throws BoundsError r[0:10]
        @test_throws BoundsError r[1:10000]
    end

    let r = range(1/3, stop=5/7, length=6)
        @test length(r) == 6
        @test r[1] == 1/3
        @test abs(r[end] - 5/7) <= eps(5/7)
    end

    let r = range(0.25, stop=0.25, length=1)
        @test length(r) == 1
        @test_throws ArgumentError range(0.25, stop=0.5, length=1)
    end
end

# issue #7426
@test [typemax(Int):1:typemax(Int);] == [typemax(Int)]

#issue #7484
let r7484 = 0.1:0.1:1
    @test [reverse(r7484);] == reverse([r7484;])
end

@testset "issue #7387" begin
    for r in (0:1, 0.0:1.0)
        local r
        @test [r .+ im;] == [r;] .+ im
        @test [r .- im;] == [r;] .- im
        @test [r * im;] == [r;] * im
        @test [r / im;] == [r;] / im
    end
end
# Preservation of high precision upon addition
let r = (-0.1:0.1:0.3) + broadcast(+, -0.3:0.1:0.1, 1e-12)
    @test r[3] == 1e-12
end

@testset "issue #7709" begin
    @test length(map(identity, 0x01:0x05)) == 5
    @test length(map(identity, 0x0001:0x0005)) == 5
    @test length(map(identity, UInt64(1):UInt64(5))) == 5
    @test length(map(identity, UInt128(1):UInt128(5))) == 5
end
@testset "issue #8531, issue #29801" begin
    smallint = (Int === Int64 ?
                (Int8, UInt8, Int16, UInt16, Int32, UInt32) :
                (Int8, UInt8, Int16, UInt16))
    for T in smallint
        s = typemin(T):typemax(T)
        @test length(s) === checked_length(s) === 2^(8*sizeof(T))
        s = T(10):typemax(T):T(10)
        @test length(s) === checked_length(s) === 1
        s = T(10):typemax(T):T(0)
        @test length(s) === checked_length(s) === 0
        s = T(10):typemax(T):typemin(T)
        @test length(s) === checked_length(s) === 0
    end
end

# issue #8584
@test (0:1//2:2)[1:2:3] == 0:1//1:1

# issue #12278
@test length(1:UInt(0)) == checked_length(1:UInt(0)) == 0

@testset "zip" begin
    i = 0
    x = 1:2:8
    y = 2:2:8
    xy = 1:8
    for (thisx, thisy) in zip(x, y)
        @test thisx == xy[i+=1]
        @test thisy == xy[i+=1]
    end
end

@testset "issue #9962" begin
    @test eltype(0:1//3:10) <: Rational
    @test (0:1//3:10)[1] == 0
    @test (0:1//3:10)[2] == 1//3
end
@testset "converting ranges (issue #10965)" begin
    @test promote(0:1, UInt8(2):UInt8(5)) === (0:1, 2:5)
    @test convert(UnitRange{Int}, 0:5) === 0:5
    @test convert(UnitRange{Int128}, 0:5) === Int128(0):Int128(5)

    @test promote(0:1:1, UInt8(2):UInt8(1):UInt8(5)) === (0:1:1, 2:1:5)
    @test convert(StepRange{Int,Int}, 0:1:1) === 0:1:1
    @test convert(StepRange{Int128,Int128}, 0:1:1) === Int128(0):Int128(1):Int128(1)

    @test promote(0:1:1, 2:5) === (0:1:1, 2:1:5)
    @test convert(StepRange{Int128,Int128}, 0:5) === Int128(0):Int128(1):Int128(5)
    @test convert(StepRange, 0:5) === 0:1:5
    @test convert(StepRange{Int128,Int128}, 0.:5) === Int128(0):Int128(1):Int128(5)

    @test StepRange(1:1:4) === 1:1:4
    @test StepRange{Int32}(1:1:4) === StepRange{Int32,Int}(1,1,4)

    struct MyStepRange57718{T,S} <: OrdinalRange{T,S}
        r :: StepRange{T,S}
    end
    Base.first(mr::MyStepRange57718) = first(mr.r)
    Base.last(mr::MyStepRange57718) = last(mr.r)
    Base.step(mr::MyStepRange57718) = step(mr.r)
    Base.length(mr::MyStepRange57718) = length(mr.r)

    @test StepRange(MyStepRange57718(1:1:4)) === 1:1:4
    @test StepRange{Int32}(MyStepRange57718(1:1:4)) === StepRange{Int32,Int}(1,1,4)

    @test_throws ArgumentError StepRange(1.1,1,5.1)

    @test promote(0f0:inv(3f0):1f0, 0.:2.:5.) === (0:1/3:1, 0.:2.:5.)

    @test convert(StepRangeLen{Float64}, 0:1/3:1) === 0:1/3:1
    @test convert(StepRangeLen{Float64}, 0f0:inv(3f0):1f0) === 0:1/3:1

    @test promote(0:1/3:1, 0:5) === (0:1/3:1, 0.:1.:5.)
    @test convert(StepRangeLen{Float64}, 0:5) === 0.:1.:5.
    @test convert(StepRangeLen{Float64}, 0:1:5) === 0.:1.:5.
    @test convert(StepRangeLen, 0:5) == 0:5
    @test convert(StepRangeLen, 0:1:5) == 0:1:5

    @test convert(LinRange{Float64}, 0.0:0.1:0.3) === LinRange{Float64}(0.0, 0.3, 4)
    @test convert(LinRange, 0.0:0.1:0.3) === LinRange{Float64}(0.0, 0.3, 4)
    @test convert(LinRange, 0:3) === LinRange{Int}(0, 3, 4)

    @test promote('a':'z', 1:2) === ('a':'z', 1:1:2)
    @test eltype(['a':'z', 1:2]) == (StepRange{T,Int} where T)
end

@testset "Ranges with <:Integer eltype but non-integer step (issue #32419)" begin
    @test eltype(StepRange(1, 1//1, 2)) === Int
    @test_throws ArgumentError StepRange(1, 1//2, 2)
    @test eltype(StepRangeLen{Int}(1, 1//1, 2)) === Int
    @test_throws ArgumentError StepRangeLen{Int}(1, 1//2, 2)
    @test eltype(LinRange{Int}(1, 5, 3)) === Int
    @test_throws ArgumentError LinRange{Int}(1, 5, 4)
end

@testset "LinRange{<:Integer} with ends whose difference doesn't fit in their type" begin
    for r in (LinRange{UInt}(5, 1, 5), LinRange{UInt}(5, 2, 4), LinRange{UInt8}(200, 20, 4), LinRange{Int8}(-100, 100, 5),
              LinRange{Int8}(100, -100, UInt(5)), LinRange{Int}(typemin(Int), 0, 3), LinRange{UInt128}(4, 0, 2))
        v = big.(collect(r))
        @test diff(v) == fill(v[2] - v[1], length(r) - 1)
        @test (@inferred step(r)) === Float64(v[2] - v[1])
        @test (@inferred sum(r)) === Float64(sum(v))
        @test issorted(r) == issorted(v)
        @test sort(r) == sort(v)
        @test all(in(r), v)
    end
    @test_throws ArgumentError LinRange{UInt}(5, 1, 4)
end

@testset "long LinRange{Float16}" begin
    r = LinRange(Float16(0), Float16(1), 100001)
    @test (@inferred step(r)) === Float16(1.0e-5)
    @test (@inferred sum(r)) === Float16(50000.5)
    @test Float16(0.3) in r
    @test !(Float16(1.05e-5) in r)
    @test sum(LinRange(Float16(1), Float16(-1), 100001)) === Float16(0)
    @test sum(LinRange(Float16(0), Float16(1), 200000)) === Inf16
    @test sum(LinRange(Float16(1), Float16(2), 0)) === Float16(0)
    # the index of an element is more precise than a `Float16`, too
    r = LinRange(Float16(0), Float16(1), 5000)
    @test all(in(r), r)
    # the difference of the ends can overflow
    r = LinRange(Float16(-60000), Float16(60000), 3)
    @test step(r) === Float16(60000)
    @test sum(r) === Float16(0)
    @test Float16(0) in r
end

@testset "all elements of a range of $T are in it" for T in (Float16, Float32)
    # the step and the index of an element are more precise than a `T`
    for r in (range(T(0), T(1), 1000), range(T(-3), T(2), 777), 0.5 .+ T(0.25) .* (1:100))
        @test all(in(r), r)
        @test all(in(reverse(r)), r)
        @test all(in(r[10:90]), r[10:90])
        @test !(nextfloat(r[60]) in r)
        @test all(i -> searchsorted(r, r[i]) == i:i, eachindex(r))
        @test all(i -> searchsorted(reverse(r), reverse(r)[i]; rev=true) == i:i, eachindex(r))
    end
    n = T === Float16 ? 5000 : 10^8
    r = range(T(-1), T(1), n)
    @test all(i -> (@inferred in(r[i], r)), n ÷ 10 * 4 .+ (1:1000))
    @test !(T(1.5) in r)
    @test !(T(NaN) in r)
    # The step is about as small as the distance of the numbers. In the first range, 1 is the value
    # of an element that is not the closest one, and the ends of the second one are rounded.
    x = one(T)
    r = range(prevfloat(x, 8), nextfloat(x, 4), 10)
    @test x in r
    @test all(in(r), r)
    for L in (Int, UInt)
        r = range(prevfloat(x, 8), nextfloat(x), L(12))[2:11]
        @test all(in(r), r)
        @test all(x -> r[searchsortedfirst(r, x)] == r[searchsortedlast(r, x)] == x, r)
    end
    # a `T` can't represent the step
    x = floatmin(T)
    r = StepRangeLen{T}(Float64(x), Float64(eps(x))/3, 10)
    @test step(r) == 0
    @test all(in(r), r)
    @test !(x + Float64(eps(x))/2 in r)
    @test r[searchsortedfirst(r, nextfloat(x))] == nextfloat(x)
    # the step is much smaller than the rounding error of the elements
    r = StepRangeLen{T}(1 + 2.0^-30, 1e-30, 3)
    @test one(T) in r
    @test !(nextfloat(one(T)) in r)
end

@testset "LinRange ops" begin
    @test 2*LinRange(0,3,4) == LinRange(0,6,4)
    @test LinRange(0,3,4)*2 == LinRange(0,6,4)
    @test LinRange(0,3,4)/3 == LinRange(0,1,4)
    @test broadcast(-, 2, LinRange(0,3,4)) == LinRange(2,-1,4)
    @test broadcast(+, 2, LinRange(0,3,4)) == LinRange(2,5,4)
    @test -LinRange{Int}(0,3,4) === LinRange{Int}(0,-3,4)
    @test -LinRange{Float64}(0.,3.,4) === LinRange{Float64}(-0.,-3.,4)
    @test reverse(LinRange{Int}(0,3,4)) === LinRange{Int}(3,0,4)
    @test reverse(LinRange{Float64}(0.,3.,4)) === LinRange{Float64}(3.,0.,4)
end

# issue #11245
@test repr(range(1, stop=2, length=3)) == "1.0:0.5:2.0"

@testset "issue 10950" begin
    r = 1//2:3
    @test length(r) == 3
    @test checked_length(r) == 3
    i = 1
    for x in r
        @test x == i//2
        i += 2
    end
    @test i == 7
end

@testset "repr" begin
    # repr/show should display the range nicely
    # to test print_range in range.jl
    replrepr(x) = repr("text/plain", x; context=IOContext(stdout, :limit=>true, :displaysize=>(24, 80)))
    nb = Sys.WORD_SIZE
    @test replrepr(1:4) == "1:4"
    @test repr("text/plain", 1:4) == "1:4"
    @test repr("text/plain", range(1, stop=5, length=7)) == "1.0:0.6666666666666666:5.0"
    @test repr("text/plain", LinRange{Float64}(1,5,7)) == "7-element LinRange{Float64, Int$nb}:\n 1.0, 1.66667, 2.33333, 3.0, 3.66667, 4.33333, 5.0"
    @test repr(range(1, stop=5, length=7)) == "1.0:0.6666666666666666:5.0"
    @test repr(LinRange{Float64}(1,5,7)) == "LinRange{Float64}(1.0, 5.0, 7)"
    @test replrepr(0:100.) == "0.0:1.0:100.0"
    # next is to test a very large range, which should be fast because print_range
    # only examines spacing of the left and right edges of the range, sufficient
    # to cover the designated screen size.
    @test replrepr(range(0, stop=100, length=10000)) == "0.0:0.010001000100010001:100.0"
    @test replrepr(LinRange{Float64}(0,100, 10000)) == "10000-element LinRange{Float64, Int$nb}:\n 0.0, 0.010001, 0.020002, 0.030003, …, 99.96, 99.97, 99.98, 99.99, 100.0"

    @test sprint(show, UnitRange(1, 2)) == "1:2"
    @test sprint(show, StepRange(1, 2, 5)) == "1:2:5"

    @test sprint(show, LinRange{Float32}(1.5, 2.5, 10)) == "LinRange{Float32}(1.5, 2.5, 10)"
end

@testset "Issue 11049, and related" begin
    @test promote(range(0f0, stop=1f0, length=3), range(0., stop=5., length=2)) ===
        (range(0., stop=1., length=3), range(0., stop=5., length=2))
    @test convert(LinRange{Float64}, range(0., stop=1., length=3)) === LinRange(0., 1., 3)
    @test convert(LinRange{Float64}, range(0f0, stop=1f0, length=3)) === LinRange(0., 1., 3)

    @test promote(range(0., stop=1., length=3), 0:5) === (range(0., stop=1., length=3),
                                                 range(0., stop=5., length=6))
    @test convert(LinRange{Float64}, 0:5) === LinRange(0., 5., 6)
    @test convert(LinRange{Float64}, 0:1:5) === LinRange(0., 5., 6)
    @test convert(LinRange, 0:5) === LinRange{Int}(0, 5, 6)
    @test convert(LinRange, 0:1:5) === LinRange{Int}(0, 5, 6)

    function test_range_index(r, s)
        @test typeof(r[s]) == typeof(r)
        @test [r;][s] == [r[s];]
    end
    test_range_index(range(0.1, stop=0.3, length=3), 1:2)
    test_range_index(range(0.1, stop=0.3, length=3), 1:0)
    test_range_index(range(1.0, stop=1.0, length=1), 1:1)
    test_range_index(range(1.0, stop=1.0, length=1), 1:0)
    test_range_index(range(1.0, stop=2.0, length=0), 1:0)

    function test_range_identity(r::AbstractRange{T}, mr) where T
        @test -r == mr
        @test -Vector(r) == Vector(mr)
        @test isa(-r, typeof(r))

        @test broadcast(+, broadcast(+, 1, r), -1) == r
        @test 1 .+ Vector(r) == Vector(1 .+ r) == Vector(r .+ 1)
        @test isa(broadcast(+, broadcast(+, 1, r), -1), typeof(r))
        @test broadcast(-, broadcast(-, 1, r), 1) == mr
        @test 1 .- Vector(r) == Vector(1 .- r) == Vector(1 .+ mr)
        @test Vector(r) .- 1 == Vector(r .- 1) == -Vector(mr .+ 1)
        @test isa(broadcast(-, broadcast(-, 1, r), 1), typeof(r))

        @test 1 * r * 1 == r
        @test 2 * r * T(0.5) == r
        @test isa(1 * r * 1, typeof(r))
        @test r / 1 == r
        @test r / 2 * 2 == r
        @test r / T(0.5) * T(0.5) == r
        @test isa(r / 1, typeof(r))

        @test (2 * Vector(r) == Vector(r * 2) == Vector(2 * r) ==
               Vector(r * T(2.0)) == Vector(T(2.0) * r) ==
               Vector(r / T(0.5)) == -Vector(mr * T(2.0)))
    end

    test_range_identity(range(1.0, stop=27.0, length=10), range(-1.0, stop=-27.0, length=10))
    test_range_identity(range(1f0, stop=27f0, length=10), range(-1f0, stop=-27f0, length=10))

    test_range_identity(range(1.0, stop=27.0, length=0), range(-1.0, stop=-27.0, length=0))
    test_range_identity(range(1f0, stop=27f0, length=0), range(-1f0, stop=-27f0, length=0))

    test_range_identity(range(1.0, stop=1.0, length=1), range(-1.0, stop=-1.0, length=1))
    test_range_identity(range(1f0, stop=1f0, length=1), range(-1f0, stop=-1f0, length=1))

    @test reverse(range(1.0, stop=27.0, length=1275)) == range(27.0, stop=1.0, length=1275)
    @test [reverse(range(1.0, stop=27.0, length=1275));] ==
        reverse([range(1.0, stop=27.0, length=1275);])
end

@testset "PR 12200 and related" begin
    for _r in (1:2:100, 1:100, 1f0:2f0:100f0, 1.0:2.0:100.0, LinRange(1, 10, 10),
               range(1, stop=100, length=10), range(1f0, stop=100f0, length=10))
        float_r = float(_r)
        big_r = broadcast(big, _r)
        big_rdot = big.(_r)
        @test big_rdot == big_r
        @test typeof(big_r) == typeof(big_rdot)
        @test typeof(big_r).name === typeof(_r).name
        if eltype(_r) <: AbstractFloat
            @test isa(float_r, typeof(_r))
            @test eltype(big_r) === BigFloat
        else
            @test isa(float_r, AbstractRange)
            @test eltype(float_r) <: AbstractFloat
            @test eltype(big_r) === BigInt
        end
    end

    @test_throws DimensionMismatch range(1., stop=5., length=5) + range(1., stop=5., length=6)
    @test_throws DimensionMismatch range(1., stop=5., length=5) - range(1., stop=5., length=6)
    @test_throws DimensionMismatch range(1., stop=5., length=5) .* range(1., stop=5., length=6)
    @test_throws DimensionMismatch range(1., stop=5., length=5) ./ range(1., stop=5., length=6)

    @test_throws DimensionMismatch (1:5) + (1:6)
    @test_throws DimensionMismatch (1:5) - (1:6)
    @test_throws DimensionMismatch (1:5) .* (1:6)
    @test_throws DimensionMismatch (1:5) ./ (1:6)

    @test_throws DimensionMismatch (1.:5.) + (1.:6.)
    @test_throws DimensionMismatch (1.:5.) - (1.:6.)
    @test_throws DimensionMismatch (1.:5.) .* (1.:6.)
    @test_throws DimensionMismatch (1.:5.) ./ (1.:6.)

    function test_range_sum_diff(r1, r2, r_sum, r_diff)
        @test r1 + r2 == r_sum
        @test r2 + r1 == r_sum
        @test r1 - r2 == r_diff
        @test r2 - r1 == -r_diff

        @test Vector(r1) + Vector(r2) == Vector(r_sum)
        @test Vector(r2) + Vector(r1) == Vector(r_sum)
        @test Vector(r1) - Vector(r2) == Vector(r_diff)
        @test Vector(r2) - Vector(r1) == Vector(-r_diff)
    end

    test_range_sum_diff(1:5, 0:2:8, 1:3:13, 1:-1:-3)
    test_range_sum_diff(1.:5., 0.:2.:8., 1.:3.:13., 1.:-1.:-3.)
    test_range_sum_diff(range(1., stop=5., length=5), range(0., stop=-4., length=5),
                        range(1., stop=1., length=5), range(1., stop=9., length=5))

    test_range_sum_diff(1:5, 0.:2.:8., 1.:3.:13., 1.:-1.:-3.)
    test_range_sum_diff(1:5, range(0, stop=8, length=5),
                        range(1, stop=13, length=5), range(1, stop=-3, length=5))
    test_range_sum_diff(1.:5., range(0, stop=8, length=5),
                        range(1, stop=13, length=5), range(1, stop=-3, length=5))
end
# Issue #12388
let r = 0x02:0x05
    @test r[2:3] == 0x03:0x04
end

@testset "Issue #13738" begin
    for r in (big(1):big(2), UInt128(1):UInt128(2), 0x1:0x2)
        local r
        rr = r[r]
        @test typeof(rr) == typeof(r)
        @test r[r] == r
        # these calls to similar must not throw:
        @test size(similar(r, size(r))) == size(similar(r, length(r)))
    end
end

@testset "sign, conj, ~ (Issue #16067)" begin
    A = -1:1
    B = -1.0:1.0
    @test sign.(A) == [-1,0,1]
    @test sign.(B) == [-1,0,1]
    @test typeof(sign.(A)) === Vector{Int}
    @test typeof(sign.(B)) === Vector{Float64}

    @test conj(A) === A
    @test conj(B) === B

    @test .~A == [0,-1,-2]
    @test typeof(.~A) == Vector{Int}
end

@testset "conversion to Array" begin
    r = 1:3
    a = [1,2,3]
    @test convert(Array, r) == a
    @test convert(Array{Int}, r) == a
    @test convert(Array{Float64}, r) == a
    @test convert(Array{Int,1}, r) == a
    @test convert(Array{Float64,1}, r) == a
end

@testset "extrema" begin
    @test_throws ArgumentError minimum(1:2:-1)
    @test_throws ArgumentError argmin(Base.OneTo(-1))
    @test_throws ArgumentError maximum(Base.OneTo(-1))
    @test_throws ArgumentError argmax(1:-1)

    for (r, imin, imax) in [
            (Base.OneTo(5), 1, 5),
            (1:10, 1, 10),
            (10:-1:0, 11, 1),
            (range(10, stop=20, length=5), 1, 5),
            (range(10.3, step=-2, length=7), 7, 1),
           ]
        @test minimum(r) === minimum(r, init=typemax(eltype(r))) === r[imin]
        @test maximum(r) === maximum(r, init=typemin(eltype(r))) === r[imax]
        @test imin === argmin(r)
        @test imax === argmax(r)
        @test extrema(r) === (r[imin], r[imax])
    end

    r = 1f8-10:1f8
    rv = collect(r)
    @test argmin(r) == argmin(rv) == 1
    @test r[argmax(r)] == r[argmax(rv)] == 1f8
    @test argmax(r) == lastindex(r)
    @test argmax(rv) != lastindex(r)
end

@testset "OneTo" begin
    let r = Base.OneTo(-5)
        @test isempty(r)
        @test length(r) == checked_length(r) == 0
        @test size(r) == (0,)
        @test first(r) === 1
        @test last(r) === 0
    end
    let r = Base.OneTo(3)
        @test !isempty(r)
        @test length(r) == checked_length(r) == 3
        @test size(r) == (3,)
        @test step(r) == 1
        @test first(r) == 1
        @test first(r,2) === Base.OneTo(2)
        @test first(r,20) === r
        @test_throws ArgumentError first(r,-20)
        @test last(r) == 3
        @test minimum(r) == 1
        @test maximum(r) == 3
        @test argmin(r) == 1
        @test argmax(r) == 3
        @test r[2] == 2
        @test r[2:3] === 2:3
        @test_throws BoundsError r[4]
        @test_throws BoundsError r[0]
        @test broadcast(+, r, 1) === 2:4
        @test 2*r == 2:2:6
        @test r + r == 2:2:6
        k = 0
        for i in r
            @test i == (k += 1)
        end
        @test intersect(r, Base.OneTo(2)) == Base.OneTo(2)
        @test union(r, Base.OneTo(4)) == Base.OneTo(4)
        @test intersect(r, 0:5) == 1:3
        @test intersect(r, 2) === intersect(2, r) === 2:2
        @test findall(in(r), r) === findall(in(1:length(r)), r) ===
              findall(in(r), 1:length(r)) === 1:length(r)
        io = IOBuffer()
        show(io, r)
        str = String(take!(io))
        @test str == "Base.OneTo(3)"
    end
    let r = Base.OneTo(7)
        @test findall(in(2:(length(r) - 1)), r) === 2:(length(r) - 1)
        @test findall(in(r), 2:(length(r) - 1)) === 1:(length(r) - 2)
    end
    let r = Base.OneTo(Int8(4))
        @test first(r,4) === r
    end
    @test convert(Base.OneTo, 1:2) === Base.OneTo{Int}(2)
    @test_throws ArgumentError("first element must be 1, got 2") convert(Base.OneTo, 2:3)
    @test_throws ArgumentError("step must be 1, got 2") convert(Base.OneTo, 1:2:5)
    @test Base.OneTo(1:2) === Base.OneTo{Int}(2)
    @test Base.OneTo(1:1:2) === Base.OneTo{Int}(2)
    @test Base.OneTo{Int32}(1:2) === Base.OneTo{Int32}(2)
    @test Base.OneTo(Int32(1):Int32(2)) === Base.OneTo{Int32}(2)
    @test Base.OneTo{Int16}(3.0) === Base.OneTo{Int16}(3)
    @test_throws InexactError(:Int16, Int16, 3.2) Base.OneTo{Int16}(3.2)
end

@testset "range of other types" begin
    let r = range(0, stop=3//10, length=4)
        @test eltype(r) == Rational{Int}
        @test r[2] === 1//10
    end

    let a = 1.0,
        b = nextfloat(1.0),
        ba = BigFloat(a),
        bb = BigFloat(b),
        r = range(ba, stop=bb, length=3)
        @test eltype(r) == BigFloat
        @test r[1] == a && r[3] == b
        @test r[2] == (ba+bb)/2
    end

    let (a, b) = (rand(10), rand(10)),
        r = range(a, stop=b, length=5)
        @test r[1] == a && r[5] == b
        for i = 2:4
            x = a + ((i - 1) // 4) * (b - a)
            @test r[i] == x
        end
    end
end

# has `+` and `*`, but neither `-`, `isfinite` nor broadcasting
struct LinRangePoint
    x::Float64
end
LinRangePoint(p::LinRangePoint) = p
Base.:+(p::LinRangePoint, q::LinRangePoint) = LinRangePoint(p.x + q.x)
Base.:*(s::Real, p::LinRangePoint) = LinRangePoint(s * p.x)

@testset "LinRange of points, nested arrays and other elements" begin
    p, q, pq = LinRangePoint(1), LinRangePoint(2), LinRangePoint(1.5)
    @test @inferred(LinRange{LinRangePoint}(p, q, 3)[2]) === pq
    @test LinRange{Vector{LinRangePoint}}([p], [q], 3)[2] == [pq]

    # nested arrays
    @test @inferred(LinRange([[1.0]], [[2.0]], 3)[2]) == [[1.5]]
    @test LinRange([[[1.0], [2.0]]], [[[2.0], [4.0]]], 3)[2] == [[[1.5], [3.0]]]
    @test all(==([[0.1]]), LinRange([[0.1]], [[0.1]], 6))
    @test LinRange([[-floatmax()]], [[floatmax()]], 3)[2] == [[0.0]]

    # 0-dimensional arrays
    @test @inferred(LinRange(fill(1.0), fill(2.0), 3)[2]) == fill(1.5)
    @test LinRange(fill([1.0]), fill([2.0]), 3)[2] == fill([1.5])
    @test LinRange([fill(1.0)], [fill(2.0)], 3)[2] == [fill(1.5)]

    # arrays whose type is not kept by broadcasting
    a, b = 1.0:3.0, 3.0:5.0
    @test LinRange{typeof(a)}(a, b, 3)[2] === 2.0:4.0

    @test isequal(LinRange{Vector{Union{Missing,Float64}}}([1.0, missing], [2.0, missing], 3)[2], [1.5, missing])
    @test_throws DimensionMismatch LinRange{Vector{Float64}}([1.0, 2.0], [1.0], 3)[2]
end

@testset "issue #23178" begin
    r = range(Float16(0.1094), stop=Float16(0.9697), length=300)
    @test r[1] == Float16(0.1094)
    @test r[end] == Float16(0.9697)
end
@testset "Float16 ranges start at their start value" begin
    a, st, b = Float16(-0.31), Float16(0.18), Float16(2.932)
    @test first(a:st:b) === a
    @test first(range(a, step=st, length=10)) === a
    @test first(StepRangeLen{Float16}(a:st:b)) === a
    for i in -999:7:999, j in 1:13:300
        a, st = Float16(i / 100), Float16(j / 100)
        @test first(a:st:Float16(a + 5st)) === a
        @test first(range(a, step=st, length=5)) === a
    end
end
@testset "issue #62384: length of float ranges whose rationals have large products" begin
    # These products do not fit in an Int64
    @test [0x1p-24:0x1p16:0xff_ffffp-24;] == [0x1p-24]
    @test isempty(3e-7:1e5:1e-7)
    @test isempty(1e-7:-1e5:3e-7)
    # These do not fit in an Int32
    @test [0x1p-16:1.0:0x10001p-16;] == [0x1p-16, 0x10001p-16]
    @test [1025f0/2048:1024f0/1023:1025f0/2048;] == [1025f0/2048]
    @test isempty(0.003:3000.0:0.001)
    @test isempty(1e7:1e-6:0.0)
    r = 0.001:0.001:10000.001
    @test length(r) == 10^7 + 1
    @test all(i -> r[i] == i/1000, 1:997:length(r))
end

@testset "ranges between fractions with a large common denominator" begin
    for (a, b, n) in ((1//94911, 1//94985, 10^6), (-1//46301, 1//46309, 10^7),
                      (-45678//46301, -12345//46309, 10^7 + 3))
        r = range(Float64(a), Float64(b); length=n)
        @test first(r) === Float64(a)
        @test last(r) === Float64(b)
    end
    @test last(range(0.8964840931331621, 0.7493010292268887; length=44)) === 0.7493010292268887
    # the elements in between
    a, b, n = -1//46301, 1//46309, 10^7
    r = range(Float64(a), Float64(b); length=n)
    for i in 1:99_999:n
        @test r[i] === Float64(big(a) + (i - 1) * (big(b) - a) / (n - 1))
    end
    # the denominator is not a Float64
    d = Int64(2)^53 + 1
    x = Base.TwicePrecision{Float64}((1, d))
    @test big(x) ≈ 1 / big(d) rtol=big(2.0)^-100
end

# issue #20382
let r = @inferred((:)(big(1.0),big(2.0),big(5.0)))
    @test eltype(r) == BigFloat
end

@testset "issue #14420" begin
    for r in (range(0.10000000000000045, stop=1, length=50), 0.10000000000000045:(1-0.10000000000000045)/49:1)
        local r
        @test r[1] === 0.10000000000000045
        @test r[end] === 1.0
    end
end

# issue #64136
@testset "range hits both endpoints for type $T" for T in (Float16, Float32, Float64)
    # stop is much smaller than start
    for a in T[1, -pi, sqrt(2)], b in T[1e-10, -1e-20, 1e-30, -1e-300, 0], n in (3, 7, 20, 24, 50, 60)
        r = range(a, b; length=n)
        @test first(r) == a
        @test last(r) == b
    end
    # the element closest to zero is the last but one
    for n in (T === Float16 ? (50, 1000) : (10^6, 10^8)), x in T[0.7, 0.8, 0.9]
        r = range(one(T), -x/n; length=n)
        @test first(r) == one(T)
        @test last(r) == -x/n
    end
    # the length needs more than half of the bits of T
    for a in T[0.3956, -0.524, 1.234], b in T[0.551, -0.1436, 0.0123], n in (440, 3170, 9476)
        r = range(a, b; length=n)
        @test first(r) == a
        @test last(r) == b
    end
end

@testset "issue #20381" begin
    r = range(-big(1.0), stop=big(1.0), length=4)
    @test isa(@inferred(r[2]), BigFloat)
    @test r[2] ≈ big(-1.0)/3
end

@testset "elements of LinRange{BigFloat} are monotonic" begin
    a = big"0.9"
    b = nextfloat(a)
    @test issorted(collect(LinRange(a, b, 10)))
    @test issorted(collect(LinRange(b, a, 10)); rev=true)
    @test all(==(a), LinRange(a, a, 10))
    @test collect(LinRange(big"-90.0", big"180.0", 4)) == [-90, 0, 90, 180]

    # `b - a` overflows
    m = floatmax(BigFloat)
    r = collect(LinRange(-m, m, 10))
    @test issorted(r)
    @test all(isfinite, r)

    # the length and the ends need more bits than the elements have
    c = big"2.7"
    setprecision(BigFloat, 8) do
        r = collect(LinRange(a, c, 258))
        @test issorted(r)
        @test r[1] == BigFloat(a)
        @test r[end] == BigFloat(c)
    end
end

@testset "issue #20520" begin
    r = range(1.3173739f0, stop=1.3173739f0, length=3)
    @test length(r) == checked_length(r) == 3
    @test first(r) === 1.3173739f0
    @test last(r)  === 1.3173739f0
    @test r[2]     === 1.3173739f0
    r = range(1.0, stop=3+im, length=4)
    @test r[1] === 1.0+0.0im
    @test r[2] ≈ (5/3)+(1/3)im
    @test r[3] ≈ (7/3)+(2/3)im
    @test r[4] === 3.0+im
end

# ambiguity between (:) methods (#20988)
struct NotReal; val; end
Base.:+(x, y::NotReal) = x + y.val
Base.zero(y::NotReal) = zero(y.val)
Base.rem(x, y::NotReal) = rem(x, y.val)
Base.isless(x, y::NotReal) = isless(x, y.val)
@test (:)(1, NotReal(1), 5) isa StepRange{Int,NotReal}

isdefined(Main, :Furlongs) || @eval Main include("testhelpers/Furlongs.jl")
using .Main.Furlongs

@testset "dimensional correctness" begin
    @test_throws TypeError Furlong(2):Furlong(10)
    @test_throws TypeError range(Furlong(2), length=9)
    @test length(Vector(Furlong(2):Furlong(1):Furlong(10))) == 9
    @test length(range(Furlong(2), step=Furlong(1), length=9)) == checked_length(range(Furlong(2), step=Furlong(1), length=9)) == 9
    @test @inferred(length(StepRange(Furlong(2), Furlong(1), Furlong(1)))) == 0
    @test Vector(Furlong(2):Furlong(1):Furlong(10)) == Vector(range(Furlong(2), step=Furlong(1), length=9)) == Furlong.(2:10)
    @test Vector(Furlong(1.0):Furlong(0.5):Furlong(10.0)) ==
          Vector(Furlong(1):Furlong(0.5):Furlong(10)) == Furlong.(1:0.5:10)
end

@testset "sum arbitrary types" begin
    @test sum(Furlong(1):Furlong(0.5):Furlong(10)) == Furlong{1,Float64}(104.5)
    @test sum(StepRangeLen(Furlong(1), Furlong(0.5), 19)) == Furlong{1,Float64}(104.5)
    @test sum(0f0:0.001f0:1f0) == 500.5
    @test sum(0f0:0.000001f0:1f0) == 500000.5
    @test sum(0f0:0.1f0:10f0) == 505.
    @test sum(Float16(0):Float16(0.001):Float16(1)) ≈ 500.5
    @test sum(Float16(0):Float16(0.1):Float16(10)) == 505.
end

@testset "issue #22270" begin
    linsp = range(1.0, stop=2.0, length=10)
    @test typeof(linsp.ref) == Base.TwicePrecision{Float64}
    @test Float32(linsp.ref) === convert(Float32, linsp.ref)
    @test Float32(linsp.ref) ≈ linsp.ref.hi + linsp.ref.lo
end

@testset "issue #23300" begin
    x = -5:big(1.0):5
    @test map(Float64, x) === -5.0:1.0:5.0
    @test map(Float32, x) === -5.0f0:1.0f0:5.0f0
    @test map(Float16, x) === Float16(-5.0):Float16(1.0):Float16(5.0)
    @test map(BigFloat, x) === x
end

@testset "broadcasting returns ranges" begin
    x, r = 2, 1:5
    @test @inferred(x .+ r) === 3:7
    @test @inferred(r .+ x) === 3:7
    @test @inferred(r .- x) === -1:3
    @test @inferred(x .- r) === 1:-1:-3
    @test @inferred(x .* r) == 2:2:10
    @test @inferred(r .* x) == 2:2:10
    @test @inferred(r ./ x) === 0.5:0.5:2.5
    @test @inferred(x ./ r) == 2 ./ [r;] && isa(x ./ r, Vector{Float64})
    @test @inferred(r .\ x) == 2 ./ [r;] && isa(x ./ r, Vector{Float64})
    @test @inferred(x .\ r) === 0.5:0.5:2.5

    @test @inferred(2 .* (r .+ 1) .+ 2) == 6:2:14

    # issue #42291
    @test length((1:5) .- 1/7) == 5
    @test length((1:5) .+ -1/7) == 5
    @test length(-1/7 .+ (1:5)) == 5
end

@testset "scaling a float range keeps its precision (issue #47812)" begin
    r = range(0, 1, length=100)
    for x in (1, 1.0, 1f0, true, 1//1)
        for s in (@inferred(x .* r), @inferred(r .* x), @inferred(r ./ x), x * r, r * x, r / x)
            @test s isa typeof(r)
            @test collect(s) == collect(r)
        end
    end
    for x in (3, 7, -0.7, 1f-3)
        exact = [Float64(i * big(x) / 99) for i in 0:99]
        for s in (x .* r, r .* x, x * r, r * x)
            @test collect(s) == exact
        end
        exact = [Float64(i / (99 * big(x))) for i in 0:99]
        for s in (r ./ x, r / x)
            @test collect(s) == exact
        end
    end
    # a complex range with a real step
    @test collect(1 .* (r .+ im)) == collect(1 * (r .+ im)) == collect(r .+ im)

    # The step can be split only if it consists of hardware floats
    x = big(3)
    for (s, exact) in ((x .* r, i -> 3i//99), (x * r, i -> 3i//99), (r * x, i -> 3i//99),
                       (r ./ x, i -> i//297), (r / x, i -> i//297))
        @test s isa AbstractRange{BigFloat}
        @test Float64.(s) == Float64.(exact.(0:99))
    end
end

@testset "Bad range calls" begin
    @test_throws ArgumentError range(1)
    @test_throws ArgumentError range(nothing)
    @test_throws ArgumentError range(1, step=4)
    @test_throws ArgumentError range(; step=1, length=6)
    @test_throws ArgumentError range(; step=2, stop=7.5)
    @test_throws ArgumentError range(1.0, step=0.25, stop=2.0, length=5)
    @test_throws ArgumentError range(; stop=nothing)
    @test_throws ArgumentError range(; length=nothing)
    @test_throws TypeError range(; length=5.5)

    # issue #50492: the hint names arguments that are missing
    @test_throws "At least one of `length` or `stop` must be specified." range(1)
    @test_throws "At least one of `length` or `stop` must be specified." range(; step=2)
    @test_throws "At least one of `length` or `stop` must be specified." range(1, step=4)
    @test_throws "At least one of `start` or `stop` must be specified." range(; step=2.0, length=3)
    @test_throws "At least one of `start` or `length` must be specified." range(; step=2, stop=7.5)
    @test_throws "Try specifying only three arguments" range(1.0, step=0.25, stop=2.0, length=5)
end

@testset "issue #46245: error for floating-point step with unsuitable endpoints" begin
    err = ArgumentError("cannot construct range from start::Missing, step::Float64 and stop::Missing")
    @test_throws err missing:0.1:missing
    @test_throws err range(missing, missing; step=0.1)
    err = ArgumentError("cannot construct range from start::ComplexF64, step::Float32 and stop::ComplexF64")
    @test_throws err 1.0im:0.1f0:2.0im
end

@testset "issue #23300#issuecomment-371575548" begin
    for (start, stop) in ((-5, 5), (-5.0, 5), (-5, 5.0), (-5.0, 5.0))
        @test @inferred(range(big(start), stop=big(stop), length=11)) isa LinRange{BigFloat}
        @test Float64.(@inferred(range(big(start), stop=big(stop), length=11))) == range(start, stop=stop, length=11)
        @test Float64.(@inferred(map(exp, range(big(start), stop=big(stop), length=11)))) == map(exp, range(start, stop=stop, length=11))
    end
end

@testset "Issue #37276" begin
    # elements of complex numbers and arrays are as precise as those of a range of reals
    x, y = big"0.1", big"0.4"
    @test LinRange(complex(big"0.0"), complex(big"1.0", big"4.0"), 11)[2] == complex(x, y)
    @test LinRange([big"0.0", 0], [big"1.0", 4], 11)[2] == [x, y]
    @test LinRange([complex(big"0.0")], [complex(big"1.0", big"4.0")], 11)[2] == [complex(x, y)]
    @test LinRange(complex(0//1), complex(1//1, 4//1), 11)[2] === 1//10 + 2//5*im
    @test LinRange([0//1, 1//1], [1//1, 2//1], 11)[2] == [1//10, 11//10]
    @test LinRange([complex(0//1)], [complex(1//1, 4//1)], 11)[2] == [1//10 + 2//5*im]

    @test all(==(complex(x, y)), LinRange(complex(x, y), complex(x, y), 6))
    @test all(==([x, y]), LinRange([x, y], [x, y], 6))
end

@testset "Issue #64272" begin
    @test all(==(0.1), LinRange(0.1, 0.1, 6))
    @test issorted(collect(LinRange(0.9, nextfloat(0.9), 10)))
    @test collect(LinRange(-90:60:90)) == [-90, -30, 30, 90]

    m = floatmax()
    @test all(isfinite, LinRange(-m, m, 10))
    @test issorted(collect(LinRange(m, -m, 10)); rev=true)
    @test LinRange([1.0, -m], [3.0, m], 3)[2] == [2.0, 0.0]
    @test issorted(collect(LinRange(Float16(3.514), Float16(0.02235), 16190)); rev=true)
end

@testset "Issue #26532" begin
    x = range(3, stop=3, length=5)
    @test step(x) == 0.0
    @test x isa StepRangeLen{Float64,Base.TwicePrecision{Float64},Base.TwicePrecision{Float64}}
end

@testset "Issue #44292" begin
    let x = @inferred range(0, step=0.2, length=5)
        @test x isa StepRangeLen{Float64,Base.TwicePrecision{Float64},Base.TwicePrecision{Float64}}
        @test x == [0.0, 0.2, 0.4, 0.6, 0.8]
    end

    let x = @inferred range(0.0, step=2, length=5)
        @test x isa StepRangeLen{Float64,Base.TwicePrecision{Float64},Base.TwicePrecision{Float64}}
        @test x == [0.0, 2.0, 4.0, 6.0, 8.0]
        @test x === range(0.0, step=2.0, length=5)
        @test x === range(0.0f0, step=2e0, length=5)
        @test x === range(0e0, step=2.0f0, length=5)
    end

    # start::IEEEFloat and step::Complex
    let x = @inferred range(2.0, step=1im, length=3)
        @test typeof(x) === StepRangeLen{ComplexF64, Float64, Complex{Int}, Int}
        @test x == range(2, step=1im, length=3)  # compare with integer range
        @test x == 2.0 .+ [0im, 1im, 2im]
    end

    # start::Complex and step::IEEEFloat
    let x = @inferred range(2im, step=1.0, length=3)
        @test typeof(x) === StepRangeLen{ComplexF64, Complex{Int}, Float64, Int}
        @test x == range(2im, step=1, length=3)  # compare with integer range
    end

    # stop::IEEEFloat and step::Complex
    let x = @inferred range(stop=2.0, step=1im, length=3)
        @test typeof(x) === StepRangeLen{ComplexF64, ComplexF64, Complex{Int}, Int}
        @test x == range(stop=2, step=1im, length=3)  # compare with integer range
        @test x == 2.0 .- [2im, 1im, 0im]
    end

    # stop::Complex and step::IEEEFloat
    let x = @inferred range(stop=2im, step=1.0, length=3)
        @test typeof(x) === StepRangeLen{ComplexF64, ComplexF64, Float64, Int}
        @test x == range(stop=2im, step=1, length=3)  # compare with integer range
    end

    let x = @inferred range(stop=10, step=2.0, length=5)
        @test x isa StepRangeLen{Float64,Base.TwicePrecision{Float64},Base.TwicePrecision{Float64}}
        @test x === @inferred range(stop=10.0, step=2.0, length=5)
        @test x === @inferred range(stop=10f0, step=2.0, length=5)
        @test x === @inferred range(stop=10e0, step=2.0f0, length=5)
        @test x == [2, 4, 6, 8, 10]
    end

    let x = @inferred range(stop=10.0, step=2, length=4)
        @test x isa StepRangeLen{Float64,Base.TwicePrecision{Float64},Base.TwicePrecision{Float64}}
        @test x == [4.0, 6.0, 8.0, 10.0]
    end
end

@testset "Views of ranges" begin
    @test view(Base.OneTo(10), Base.OneTo(5)) === Base.OneTo(5)
    @test view(1:10, 1:5) === 1:5
    @test view(1:10, 1:2:5) === 1:2:5
    @test view(1:2:9, 1:5) === 1:2:9
    @test view(1:10, :) === 1:10
    @test view(1:2:9, :) === 1:2:9

    # Ensure we don't hit a fallback `view` if there's a better `getindex` implementation
    vmt = collect(methods(view, Tuple{AbstractRange, AbstractRange}))
    for m in methods(getindex, Tuple{AbstractRange, AbstractRange})
        tt = Base.tuple_type_tail(m.sig)
        tt == Tuple{AbstractArray,Vararg{Any,N}} where N && continue
        vm = findfirst(sig->tt <: Base.tuple_type_tail(sig.sig), vmt)
        @test vmt[vm].sig != Tuple{typeof(view),AbstractArray,Vararg{Any,N}} where N
    end
end

@testset "Issue #26608" begin
    @test_throws BoundsError (Int8(-100):Int8(100))[400]
    @test_throws BoundsError (-100:100)[typemax(UInt)]
    @test_throws BoundsError (false:true)[3]
end

module NonStandardIntegerRangeTest

using Test

using Base.Checked: checked_length
import Base.Checked: checked_add, checked_sub

struct Position <: Integer
    val::Int
end
Position(x::Position) = x # to resolve ambiguity with boot.jl:770

struct Displacement <: Integer
    val::Int
end
Displacement(x::Displacement) = x # to resolve ambiguity with boot.jl:770

Base.:-(x::Displacement) = Displacement(-x.val)
Base.:-(x::Position, y::Position) = Displacement(x.val - y.val)
Base.:-(x::Position, y::Displacement) = Position(x.val - y.val)
Base.:-(x::Displacement, y::Displacement) = Displacement(x.val - y.val)
Base.:+(x::Position, y::Displacement) = Position(x.val + y.val)
Base.:+(x::Displacement, y::Displacement) = Displacement(x.val + y.val)
Base.:(<=)(x::Position, y::Position) = x.val <= y.val
Base.:(<)(x::Position, y::Position) = x.val < y.val
Base.:(<)(x::Displacement, y::Displacement) = x.val < y.val

# for StepRange computation:
Base.Unsigned(x::Displacement) = Unsigned(x.val)
Base.rem(x::Displacement, y::Displacement) = Displacement(rem(x.val, y.val))
Base.div(x::Displacement, y::Displacement) = Displacement(div(x.val, y.val))

# required for collect (summing lengths); alternatively, should length return Int by default?
Base.promote_rule(::Type{Displacement}, ::Type{Int}) = Int
Base.convert(::Type{Int}, x::Displacement) = x.val
Base.Int(x::Displacement) = x.val

# Unsigned complement, for testing checked_length
struct UPosition <: Unsigned
    val::UInt
end
UPosition(x::UPosition) = x # to resolve ambiguity with boot.jl:770

struct UDisplacement <: Unsigned
    val::UInt
end
UDisplacement(x::UDisplacement) = x # to resolve ambiguity with boot.jl:770

Base.show(io::IO, x::Union{Position, UPosition, Displacement, UDisplacement}) =
    # should use show if we were to do this properly (instead of just a test-helper)
    print(io, typeof(x).name.name, "(", x.val, ")")

Base.:-(x::UPosition, y::UPosition) = UDisplacement(x.val - y.val)
Base.:-(x::UPosition, y::UDisplacement) = UPosition(x.val - y.val)
Base.:+(x::UPosition, y::UDisplacement) = UPosition(x.val + y.val)
Base.:+(x::UDisplacement, y::Displacement) = UDisplacement(x.val + y.val)
Base.:+(x::UDisplacement, y::UDisplacement) = UDisplacement(x.val + y.val)
Base.:-(x::UPosition, y::Displacement) = UPosition(x.val - y.val)
checked_sub(x::UPosition, y::UPosition) = UDisplacement(checked_sub(x.val, y.val))
checked_sub(x::UPosition, y::UDisplacement) = UPosition(checked_sub(x.val, y.val))
checked_sub(x::UDisplacement, y::UDisplacement) = UDisplacement(checked_sub(x.val, y.val))
checked_add(x::UPosition, y::UDisplacement) = UPosition(checked_add(x.val, y.val))
checked_add(x::UDisplacement, y::UDisplacement) = UDisplacement(checked_add(x.val, y.val))
Base.:+(x::UPosition, y::Displacement) = UPosition(x.val + y.val)
Base.:(<=)(x::UPosition, y::UPosition) = x.val <= y.val
Base.:(<)(x::UPosition, y::UPosition) = x.val < y.val
Base.:(<)(x::UDisplacement, y::UDisplacement) = x.val < y.val

# for StepRange computation:
Base.rem(x::UDisplacement, y::Displacement) = UDisplacement(rem(x.val, y.val))
Base.div(x::UDisplacement, y::Displacement) = UDisplacement(div(x.val, y.val))
Base.rem(x::UDisplacement, y::UDisplacement) = UDisplacement(rem(x.val, y.val))
Base.div(x::UDisplacement, y::UDisplacement) = UDisplacement(div(x.val, y.val))

#Base.promote_rule(::Type{UDisplacement}, ::Type{Int}) = Int
#Base.convert(::Type{Int}, x::UDisplacement) = Int(x.val)

@testset "Ranges with nonstandard Integers" begin
    for (start, stop) in [(2, 4), (3, 3), (3, -2)]
        r = Position(start) : Position(stop)
        @test length(r) === Displacement(stop >= start ? stop - start + 1 : 0)
        start >= 0 && stop >= 0 && @test UDisplacement(length(r).val) ===
              checked_length(UPosition(start) : UPosition(stop)) ===
              checked_length(UPosition(start) : Displacement(1) : UPosition(stop)) ===
              checked_length(UPosition(start) : UDisplacement(1) : UPosition(stop))
        @test collect(r) == Position.(start : stop)
    end

    @test length(UPosition(3):Displacement(7):UPosition(100)) === checked_length(UPosition(3):Displacement(7):UPosition(100)) === UDisplacement(14)
    @test length(UPosition(100):Displacement(7):UPosition(3)) === checked_length(UPosition(100):Displacement(7):UPosition(3)) === UDisplacement(0)
    @test length(UPosition(100):Displacement(-7):UPosition(3)) === checked_length(UPosition(100):Displacement(-7):UPosition(3)) === UDisplacement(14)
    @test length(UPosition(3):Displacement(-7):UPosition(100)) === checked_length(UPosition(3):Displacement(-7):UPosition(100)) === UDisplacement(0)
    @test_throws OverflowError checked_length(zero(UPosition):UPosition(typemax(UInt)))
    @test_throws OverflowError checked_length(zero(UPosition):Displacement(1):UPosition(typemax(UInt)))
    @test_throws OverflowError checked_length(UPosition(typemax(UInt)):Displacement(-1):zero(UPosition))

    for start in [3, 0, -2]
        @test collect(Base.OneTo(Position(start))) == Position.(Base.OneTo(start))
    end

    for step in [-3, -2, -1, 1, 2, 3]
        for start in [-1, 0, 2]
            for stop in [start, start - 1, start + 2 * step, start + 2 * step + 1]
                r1 = StepRange(Position(start), Displacement(step), Position(stop))
                @test collect(r1) == Position.(start : step : stop)

                r2 = Position(start) : Displacement(step) : Position(stop)
                @test r1 === r2
            end
        end
    end
end

end # module NonStandardIntegerRangeTest

@testset "Issue #26619" begin
    @test length(UInt(100) : -1 : 1) == checked_length(UInt(100) : -1 : 1) === UInt(100)
    @test collect(UInt(5) : -1 : 3) == [UInt(5), UInt(4), UInt(3)]

    let r = UInt(5) : -2 : 2
        @test r.start === UInt(5)
        @test r.step === -2
        @test r.stop === UInt(3)
        @test collect(r) == [UInt(5), UInt(3)]
    end

    for step in [-3, -2, -1, 1, 2, 3]
        for start in [0, 15]
            for stop in [0, 15]
                @test collect(UInt(start) : step : UInt(stop)) == start : step : stop
            end
        end
    end
end

@testset "constant-valued ranges (issues #10391 and #29052)" begin
    @testset "with $(nameof(typeof(r))) of $(eltype(r))" for r in ((1:4), (1:1:4), StepRangeLen(1,1,4), (1.0:4.0))
        @test @inferred(0 * r) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(0 .* r) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(r .* 0) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(r + (4:-1:1)) == [5.0, 5.0, 5.0, 5.0]
        @test @inferred(r .+ (4:-1:1)) == [5.0, 5.0, 5.0, 5.0]
        @test @inferred(r - r) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(r .- r) == [0.0, 0.0, 0.0, 0.0]

        @test @inferred(r .+ (4.0:-1:1)) == [5.0, 5.0, 5.0, 5.0]
        @test @inferred(0.0 * r) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(0.0 .* r) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(r / Inf) == [0.0, 0.0, 0.0, 0.0]
        @test @inferred(r ./ Inf) == [0.0, 0.0, 0.0, 0.0]

        @test eval(Meta.parse(repr(0 * r))) == [0.0, 0.0, 0.0, 0.0]

        # Not constant-valued, but related methods:
        @test @inferred(-1 * r) == [-1,-2,-3,-4]
        @test @inferred(r * -1) == [-1,-2,-3,-4]
        @test @inferred(r / -1) == [-1,-2,-3,-4]

        @test @inferred(-1.0 .* r) == [-1,-2,-3,-4]
        @test @inferred(r .* -1.0) == [-1,-2,-3,-4]
        @test @inferred(r ./ -1.0) == [-1,-2,-3,-4]

        @test @inferred(-1 * reverse(r)) == [-4,-3,-2,-1]
        @test @inferred(-1.0 .* reverse(r)) == [-4,-3,-2,-1]
        @test @inferred(reverse(r) ./ -1.0) == [-4,-3,-2,-1]
    end

    @test_broken @inferred(range(0, step=0, length=4)) == [0, 0, 0, 0]
    @test @inferred(range(0, stop=0, length=4)) == [0, 0, 0, 0]
    @test @inferred(range(0.0, step=0.0, length=4)) == [0.0, 0.0, 0.0, 0.0]
    @test @inferred(range(0.0, stop=0.0, length=4)) == [0.0, 0.0, 0.0, 0.0]
    @test @inferred(range(0, step=0.0, length=4)) == [0.0, 0.0, 0.0, 0.0]
    @test @inferred(range(0.0, step=0, length=4)) == [0.0, 0.0, 0.0, 0.0]
    @test @inferred(range(0, stop=0.0, length=4)) == [0.0, 0.0, 0.0, 0.0]
    @test @inferred(range(0.0, stop=0, length=4)) == [0.0, 0.0, 0.0, 0.0]

    z4 = 0.0 * (1:4)
    @test @inferred(z4 .+ (1:4)) == 1.0:1.0:4.0
    @test @inferred(z4 .+ z4) === z4
end

@testset "getindex" begin
    @test getindex((typemax(UInt64)//one(UInt64):typemax(UInt64)//one(UInt64)), 1) == typemax(UInt64)//one(UInt64)
end

@testset "indexing a range whose elements are farther apart than floatmax" begin
    r = range(-1e308, 1e308, length=3)
    @test @inferred(r[1:2:3]) == view(r, 1:2:3) == [-1e308, 1e308]
    @test r[3:-2:1] == [1e308, -1e308]
    r = range(-1e308, 1e308, length=2)
    @test r[2:2] == r[2:5:2] == r[false:true] == [1e308]
    @test only(r[Base.IdentityUnitRange(2:2)]) == 1e308
    @test r[2:-1:1] == [1e308, -1e308]

    # Here, the elements are closer to each other, but far from the smallest one
    for (start, stop) in ((-1.7e308, 1.3e308), (1.3e308, -1.6e308), (-floatmax(), 1e307)), n in 2:9
        r = range(start, stop, length=n)
        v = collect(r)
        @test all(isfinite, v)
        @test all(Iterators.product(1:n, 1:n, 1:n)) do (i, j, k)
            s = i:copysign(k, j-i):j
            all(isapprox.(r[s], v[s], rtol=eps()))
        end
    end
end

@testset "Issue #30006" begin
    @test Base.Slice(Base.OneTo(5))[Int32(1)] == Int32(1)
    @test Base.Slice(Base.OneTo(3))[Int8(2)] == Int8(2)
    @test Base.Slice(1:10)[Int32(2)] == Int32(2)
    @test Base.Slice(1:10)[Int8(2)] == Int8(2)
    @test Base.Slice(3:5)[Int8(3)] === 3
    @test Base.Slice(3:5)[UInt(4)] === 4
end

@testset "allocation of TwicePrecision call" begin
    let
        @test @allocated(0:286.493442:360) == 0
        @test @allocated(0:286:360) == 0
    end
end

@testset "range with start and stop" begin
    for starts in [-1, 0, 1, 10]
        for stops in [-2, 0, 2, 100]
            for lengths in [2, 10, 100]
                if stops >= starts
                    @test range(starts, stops, length=lengths) === range(starts, stop=stops, length=lengths)
                end
            end
            for steps in [0.01, 1, 2]
                @test range(starts, stops, step=steps) === range(starts, stop=stops, step=steps)
            end
        end
    end
end

@testset "elements that are wider than the step" begin
    # ten steps, the distance of `x` from both ends of `r`, do not fit in an `Int64`
    s = Int64(10)^18
    @testset "$T" for T in (Int128, UInt128, BigInt, Rational{BigInt})
        x, z = T(10)^19, T(0)
        r = z:s:2x
        @test r isa StepRange{T,Int64}
        @test (@inferred r[11]) == x
        @test (2x:-s:z)[11] == x
        @test r[[1, 11, 21]] == [z, x, 2x]
        @test r[11:12] == x:s:x+s
        @test r[1:2:21] == z:2s:2x
        @test r[11:-2:1] == x:-2s:z
        for r2 in (range(z; step=s, length=21), range(; stop=2x, step=s, length=21))
            @test eltype(r2) == T
            @test r2[11] == x
            @test r2 == r
            @test collect(r2) == collect(r)
        end
    end
    # the elements of a reversed range are before the one that it stores
    for T in (UInt128, BigInt, Rational{Int128}, Rational{UInt128}, Rational{BigInt}), L in (Int, UInt8, UInt32, UInt64, UInt128)
        r = StepRangeLen(T(5), 1, L(3))
        @test (@inferred reverse(r)[1]) == 7
        @test collect(reverse(r)) == [7, 6, 5]
        r = StepRangeLen(T(0), s, L(11))
        @test collect(reverse(r)) == reverse(collect(r))
    end
    # complex numbers
    for T in (Int128, BigInt, Rational{BigInt}), st in (s, s*im, Complex(s, -s)), L in (Int, UInt)
        r = StepRangeLen(Complex{T}(1), st, L(22), L(11))
        v = [1 + i*big(st) for i in -10:11]
        @test (@inferred r[1]) == v[1]
        @test collect(r) == v
        @test (@inferred r[1:2:21]) == v[1:2:21]
        @test (@inferred reverse(r)) == reverse(v)
        @test (@inferred broadcast(*, 20, r)) == 20 .* v
        @test (@inferred r - 20 .* r) == -19 .* v
        @test range(Complex{T}(0); step=st, length=L(12)) == v[11:22] .- 1
        @test range(; stop=Complex{T}(0), step=st, length=L(11)) == v[1:11] .- 1
    end
    @test StepRangeLen(big(1) + 0im, UInt(2), 3, 2) == [-1, 1, 3]
    # the empty range ends one step before its start
    for T in (Int8, Int64, Int128, BigInt), st in (Int8(2), Int8(-2), 0x02, Int64(2)), l in (0, 0x00, UInt64(0))
        @test isempty(range(T(0); step=st, length=l))
        @test isempty(range(; stop=T(0), step=st, length=l))
    end
end

@testset "elements below zero with an unsigned step" begin
    for T in (Int8, Int16, Int32, Int64, Int128, BigInt), S in (UInt8, UInt16, UInt32, UInt64, UInt128)
        r = StepRange(T(-5), S(2), T(5))
        v = T[-5, -3, -1, 1, 3, 5]
        @test (@inferred collect(r))::Vector{T} == v
        @test T[(@inferred r[i]) for i in 1:6] == v
        @test hash(r) == hash(v)
        r = StepRange(T(-5), S(2), T(-1))
        @test (@inferred sum(r)) == -9
        @test sum(r) isa Signed
        if T !== BigInt && sizeof(T) == sizeof(S)
            # a step that does not fit in the type of the elements
            r = StepRange(typemin(T), typemax(S), typemax(T))
            @test collect(r) == [typemin(T), typemax(T)]
            @test r[2] === typemax(T)
        end
    end
    @test collect(promote(-5:2:5, StepRange(1, UInt(1), 3))[1]) == -5:2:5
end

@testset "Reverse empty ranges" begin
    @test reverse(1:0) === 0:-1:1
    @test reverse(Base.OneTo(0)) === 0:-1:1
    # Almost `1.0:-1.0:2.0`, only different is the step which is
    # `Base.TwicePrecision(-1.0, 0.0)`
    @test reverse(1.0:0.0) === StepRangeLen(Base.TwicePrecision(1.0, 0.0),
                                            Base.TwicePrecision(-1.0, -0.0), 0)
    @test reverse(reverse(1.0:0.0)) === 1.0:0.0
end

@testset "empty StepRange{Bool}" begin
    for start in (false, true), stop in (false, true), step in (-2, -1, 1, 2, Int8(-1), true)
        r = @inferred StepRange(start, step, stop)
        ints = Int(start):Int(step):Int(stop)
        @test isempty(r) == isempty(ints)
        @test length(r) == length(ints)
        @test collect(r)::Vector{Bool} == collect(ints)
        @test StepRange{Bool,typeof(step)}(ints) === r
    end
    @test (3:2)[StepRange(false, -1, true)] == Int[]
    # only the start is a `Bool`
    for start in (false, true), stop in (-5, 5), step in (-1, 1)
        @test collect(StepRange{Integer,Int}(start, step, stop)) == Int(start):step:stop
    end
end

@testset "issue #64408: empty ranges with non-IEEEFloat types" begin
    for r in (BigFloat(1):BigFloat(-1), BigFloat(1):BigFloat(1):BigFloat(-1),
              BigFloat(-1):BigFloat(-1):BigFloat(1),
              range(BigFloat(1), BigFloat(-1); step=1),
              range(BigFloat(1); stop=BigFloat(-1), step=BigFloat(1)))
        @test isempty(r)
        @test length(r) == 0
        @test eltype(r) == BigFloat
        @test collect(r) == BigFloat[]
    end
    @test BigFloat(1):BigFloat(0) == BigFloat[]
    @test BigFloat(-1):BigFloat(1) == BigFloat[-1, 0, 1]
    @test BigFloat(1):BigFloat(-1):BigFloat(-1) == BigFloat[1, 0, -1]
    @test length(BigFloat(1):BigFloat(1)) == 1
end

@testset "Issue #30944 ranges with non-IEEEFloat types" begin
    # We want to test the creation of a range with BigFloat start or step
    @test range(big(1.0), length=10) == big(1.0):1:10
    @test range(1, step = big(1.0), length=10) == big(1.0):1:10
    @test range(1.0, step = big(1.0), length=10) == big(1.0):1:10
end

@testset "ranges from an irrational constant to itself" begin
    for (x, y) in ((π, ℯ), (ℯ, π))
        f = Float64(x)
        @test @inferred(x:x) === f:1.0:f
        @test @inferred(x:1:x) === f:1.0:f
        @test @inferred(x:-1:x) === f:-1.0:f
        @test @inferred(x:0x01:x) === f:1.0:f
        @test @inferred(x:1//2:x) === f:0.5:f
        @test @inferred(x:y:x) === f:Float64(y):f
        @test range(x, x) === range(x, x; step=1) === f:1.0:f
        @test collect(x:1:x) == [f]
        @test x:big(1):x == [big(x)]
        @test x:x:x == [x]
        @test_throws ArgumentError x:0:x
    end
end

@testset "mod with ranges" begin
    for n in -10:10
        @test mod(n, 0:4) == mod(n, 5)
        @test mod(n, 1:5) == mod1(n, 5)
        @test mod(n, 2:6) == 2 + mod(n-2, 5)
        @test mod(n, Base.OneTo(5)) == mod1(n, 5)
    end
    @test mod(Int32(3), 1:5) == 3
    @test mod(big(typemax(Int))+99, 0:4) == mod(big(typemax(Int))+99, 5)
    @test_throws MethodError mod(3.141, 1:5)
    @test_throws MethodError mod(3, UnitRange(1.0,5.0))
    @test_throws MethodError mod(3, 1:2:7)
    @test_throws DivideError mod(3, 1:0)
end

@testset "clamp with unitrange" begin
    for n in -10:10
        @test clamp(n, 0:4) == clamp(n, 0, 4)
        @test clamp(n, Base.OneTo(5)) == clamp(n, 1, 5)
    end
    @test clamp(Int32(3), 1:5) === Int(3)
    @test clamp(big(typemax(Int))+99, 0:4) == 4
    @test_throws MethodError clamp(3.141, 1:5)
    @test_throws MethodError clamp(3, UnitRange(1.0,5.0))
    @test_throws MethodError clamp(3, 1:2:7)
    @test clamp(3, 1:0) == clamp(3, 1, 0) == 0
    @test clamp(-3, 1:0) == clamp(-3, 1, 0) == 1
end

@testset "issue #33882" begin
    r = StepRangeLen('a',2,4)
    @test step(r) === 2
    @test collect(r) == ['a','c','e','g']
end

@testset "diff of ranges, #36116" begin
    for r in (0:2, 0:1:2, 0.0:1.0:2.0, LinRange(0,2,3))
        @test diff(r) == diff(collect(r)) == fill(1, 2)
        @test_throws ArgumentError diff(r, dims=2)
    end
    for r in (0:2:5, 0.1:0.1:2.0, LinRange(0,2,33))
        @test diff(r) == diff(collect(r)) == [r[i+1] - r[i] for i in 1:length(r)-1]
    end
end

@testset "Return type of indexing with ranges" begin
    for T = (Base.OneTo{Int}, UnitRange{Int}, StepRange{Int,Int}, StepRangeLen{Int}, LinRange{Int})
        @test eltype(T(1:5)) === eltype(T(1:5)[1:2])
    end
end

@testset "slices of ranges of floats with an integer step" begin
    # The new steps don't fit in the type of the old ones, but the elements are floats
    s = 1 << (8sizeof(Int) - 5)
    @testset "$(typeof(x)), $(repr(st))" for x in (0.5f0, 0.5, big(0.5), 0.5f0im, 0.5im),
                                              st in (s, -s, unsigned(s), s*im)
        r = StepRangeLen(x, st, 41)
        T = eltype(r)
        v = T[x + i*T(st) for i in 0:40]
        for sl in (1:20:41, 41:-20:1, Int8(1):Int8(20):Int8(41), UInt(1):UInt(20):UInt(41))
            @test @inferred(r[sl]) == view(r, sl) == v[sl]
            @test eltype(r[sl]) === T
        end
        @test r[1:3].step === st
    end

    @test StepRangeLen(0.5, Int16(200), 500)[Int16(1):Int16(200):Int16(401)] == [0.5, 40000.5, 80000.5]
    # `Float16` can't represent the new step
    @test StepRangeLen(Float16(-40000), 500, 201)[1:160:161] == Float16[-40000, 40000]

    # The step is negative, but the indices are unsigned
    @testset "$(typeof(sl))" for sl in (0x01:0x05, 0x01:0x02:0x05, UInt(1):UInt(2):UInt(5))
        r = StepRangeLen(98.5, Int8(-2), 5)
        @test r[sl] == collect(r)[sl]
    end

    # Ranges of integers
    @test StepRangeLen(1000, Int8(100), 5)[Int8(1):Int8(2):Int8(5)] == [1000, 1200, 1400]
    @test StepRangeLen(0x00, 0xc8, 2)[2:-1:1] == [200, 0]
end

@testset "Type-stable intersect (#32410)" begin
    for T = (StepRange{Int,Int}, StepRange{BigInt,Int}, StepRange{BigInt,BigInt})
        @test @inferred(intersect(T(1:2:5), 1:5)) == 1:2:5
        @test @inferred(intersect(1:5, T(1:2:5))) == 1:2:5
        @test @inferred(intersect(T(5:-2:1), 1:5)) == 5:-2:1
        @test @inferred(intersect(1:5, T(5:-2:1))) == 1:2:5
        @test isempty(@inferred(intersect(T(5:2:3), 1:5)))
        @test isempty(@inferred(intersect(1:5, T(5:2:3))))
    end
    @test @inferred(intersect(1:2:5, 1//1:1:5//1)) == 1:2:5
    @test @inferred(intersect(1//1:1:5//1, 1:2:5)) == 1:2:5
    @test @inferred(intersect(big(1):big(5), 3)) == 3:3
    @test @inferred(intersect(3, big(1):big(5))) == 3:3
end

@testset "negative steps with an unsigned length" begin
    for L in (UInt8, UInt32, UInt64, UInt128)
        for (x, st) in ((big(0.5), -1), (big(0.5), Int8(-1)), (big(0.5), -1//2), (big(0.5), big(-0.5)),
                        (pi, -1), (1.0im, -1), (1.0im, -1im), (1.0f0im, -1//2), (1.0im, -0.5im),
                        (big(0), -1), (big(1)//2, -1), (Int128(9), -1), (UInt128(9), -1), ('z', -1))
            for f in (n -> range(x; step=st, length=n), n -> range(; stop=x, step=st, length=n))
                r, u = f(5), f(L(5))
                @test length(u) == 5
                # with a signed length, `pi` has twice the precision
                same = x === pi ? isapprox : isequal
                @test same([first(u), last(u)], [first(r), last(r)])
                @test same((@inferred collect(u)), collect(r))
                @test same(collect(reverse(u)), reverse(collect(r)))
                x isa Char || @test same(sum(u), sum(r))
                @test isempty(f(L(0)))
            end
        end
        @test eltype(range(pi; step=-1, length=L(3))) == Float64
        @test eltype(range(1.0f0im; step=-1, length=L(3))) == ComplexF32
        # an irrational step makes the elements floats, although it is no float itself
        @test range(-1//2; step=pi, length=L(3)) == range(-1//2; step=pi, length=3)
        r = L(1):L(3)
        @test big(1.0) .- r == [0, -1, -2]
        @test 1.0im .- r == [-1 + 1im, -2 + 1im, -3 + 1im]
        # the first element is before the reference
        @test StepRangeLen(0.0, -1, L(3), 2) == [1, 0, -1]
        @test StepRangeLen(0.0, 1, L(3), 2) == [-1, 0, 1]
        @test StepRangeLen(0.0, 0.5, L(3), 2) == [-0.5, 0, 0.5]
        @test StepRangeLen(0, -1, L(3)) == [0, -1, -2]
        @test (@inferred StepRangeLen(0, -1, L(5))[2:3]) == [-1, -2]
        # unsigned indices must not make the step unsigned
        @test StepRangeLen(98, -2, 5)[L(1):L(2):L(5)] == [98, 94, 90]
        @test StepRangeLen(2, -2, 5)[L(2):L(4)] == [0, -2, -4]
    end
    # index differences that don't fit in an `Int`
    n = big(typemax(UInt)) - 1
    @test last(range(big(0.0); step=1, length=typemax(UInt))) == n
    @test last(range(big(0.0); step=-2, length=typemax(UInt))) == -2n
    @test first(range(; stop=big(0.0), step=-2, length=typemax(UInt))) == 2n
    # if the length makes the elements unsigned, they wrap around
    @test range(5; step=-1, length=UInt(3)) == UInt[5, 4, 3]
    @test range(; stop=0, step=1, length=UInt(3)) == UInt[typemax(UInt)-1, typemax(UInt), 0]
    @test range(; stop=0im, step=1, length=UInt(3)) == Complex{UInt}[typemax(UInt)-1, typemax(UInt), 0]
end

@testset "negative steps that wrapped around in an unsigned type" begin
    for L in (Int, UInt), T in (UInt, UInt128, Complex{UInt})
        s = L(1):L(3)
        # these store the last and the first element
        for r in ((T(2) .* s)[StepRange(L(3), -1, L(1))], T(2) .* (4 .- s))
            @test r == [6, 4, 2]
            @test real(r.step) === -real(T)(2)
            for x in (0.5, 0.5f0, big(0.5), big(1), big(1)//2, 0.5im)
                @test (@inferred broadcast(+, r, x)) == [6, 4, 2] .+ x
                @test (@inferred broadcast(+, x, r)) == x .+ [6, 4, 2]
                @test (@inferred broadcast(-, r, x)) == [6, 4, 2] .- x
                @test (@inferred broadcast(-, x, r)) == x .- [6, 4, 2]
                @test (@inferred broadcast(*, r, x)) == (@inferred broadcast(*, x, r)) == x .* [6, 4, 2]
                @test (@inferred broadcast(/, r, x)) == (@inferred broadcast(\, x, r)) == [6, 4, 2] ./ x
                @test sum(r .+ x) == 12 + 3x
            end
            # the step is still unsigned if the elements are
            @test (r .+ 1).step === r.step
            @test r .+ 1 == [7, 5, 3]
            @test 3 .* r == [18, 12, 6]
            @test 10 .- r == [4, 6, 8]
            @test (@inferred reverse(r)) == [2, 4, 6]
            @test .-r == .-T[6, 4, 2]
            # conversions
            @test (@inferred float(r)) == (@inferred broadcast(big, r)) == [6, 4, 2]
            for F in (T <: Complex ? (ComplexF64, Complex{BigInt}) : (Float32, Float64, BigFloat, BigInt))
                @test (@inferred StepRangeLen{F}(r)) == StepRangeLen{F,F,F,Int}(r) == [6, 4, 2]
            end
            for r2 in (StepRangeLen(0.5, 1, 3), StepRangeLen(big(1), 1, 3), 0.5:2.5)
                T <: Complex && r2 === 0.5:2.5 && continue # no complex `TwicePrecision`
                v = collect(r2)
                @test (@inferred r + r2) == (@inferred r2 + r) == [6, 4, 2] + v
                @test (@inferred r - r2) == [6, 4, 2] - v
                @test (@inferred r2 - r) == v - [6, 4, 2]
            end
        end
        @test 0.5 .+ (T(2) .* s) == [2.5, 4.5, 6.5]
        T <: Complex || @test (0.5:2.5) - (T(2) .* s) == [-1.5, -2.5, -3.5]
    end
    for r in ((UInt128(2) .* (0x1:0x3))[3:-1:1], UInt(2) .* (4 .- (1:3)))
        @test r + (UInt128(1):UInt128(3)) == (UInt128(1):UInt128(3)) + r == [7, 6, 5]
        @test r + (Int128(1):Int128(3)) == [7, 6, 5]
    end
    @test (Complex{UInt}(2, 1) .* (1:3))[3:-1:1] .+ 0.5 == [6.5 + 3im, 4.5 + 2im, 2.5 + 1im]
    # this step is positive
    @test typemax(UInt) .* (0:1) .+ 0.5 == [0.5, typemax(UInt) + 0.5]
    @test typemax(UInt) .* (0:1) .+ big(1) == [1, big(typemax(UInt)) + 1]
    @test big(2) .* (typemax(UInt) .* (0:1)) == [0, 2*big(typemax(UInt))]
    @test StepRangeLen{Float64,Float64,UInt,Int}(typemax(UInt) .* (0:1)).step === typemax(UInt)
    # and this one is negative
    r = (typemax(UInt) .* (0:1))[2:-1:1]
    @test r .+ big(1) == [big(typemax(UInt)) + 1, 1]
    @test big(2) .* r == [2*big(typemax(UInt)), 0]
    @test reverse(r) == [0, typemax(UInt)]
    # the signed step doesn't change the type of the elements, also not in ranges computed from them
    for L in (Int, UInt), T in (UInt, UInt128), (v, st) in ((2:2:6, 2), (6:-2:2, -2)), i in 1:3
        r = StepRangeLen(T(v[i]), st % T, L(3), L(i))
        @test r == v
        @test r + StepRangeLen(T(1)//T(2), T(1), 3) == v .+ (1:3) .- 1//2
        for (r2, v2) in ((r .+ 1//2, v .+ 1//2), (1//2 .* r, v .* 1//2), (r ./ (2//1), v .// 2))
            @test r2 isa AbstractRange{Rational{T}}
            @test r2 == v2
            @test sum(r2) == sum(v2)
            @test r2 + r2 isa AbstractRange{Rational{T}}
            @test r2 + r2 == 2 .* v2
            @test 2 .\ r2 isa AbstractRange{Rational{T}}
            @test 2 .\ r2 == v2 ./ 2
            @test 0.5f0 .\ r2 isa AbstractRange{Float32}
            @test 0.5f0 .\ r2 == 2 .* v2
            @test float(r2) isa AbstractRange{Float64}
            @test float(r2) == v2
        end
    end
    @test (UInt(1):UInt(2):UInt(5)) .+ 1//2 isa AbstractRange{Rational{UInt}}
end

@testset "negative steps that wrapped around, and integer types of packages" begin
    # like the types of SaferIntegers.jl, this can't be combined with an `Int128`
    struct SignedNumber <: Signed
        n::Int
    end
    Base.promote_rule(::Type{SignedNumber}, ::Type{<:Union{Int32,UInt32,Int64,UInt64}}) =
        SignedNumber
    # this has no signed type of its own
    struct IntegerNumber <: Integer
        n::Int
    end
    Base.promote_rule(::Type{IntegerNumber}, ::Type{<:Base.BitInteger}) = IntegerNumber
    for T in (SignedNumber, IntegerNumber)
        @eval begin
            (::Type{$T})(x::$T) = x
            Base.:-(x::$T) = $T(-x.n)
            Base.:(==)(x::$T, y::$T) = x.n == y.n
        end
        for f in (:+, :-, :*)
            @eval Base.$f(x::$T, y::$T) = $T($f(x.n, y.n))
        end
        for r in (UInt(2) .* (1:3), (UInt(2) .* (1:3))[3:-1:1])
            v = Int.(collect(r))
            for r2 in (T(5) .+ r, r .+ T(5), T(5) .- r, r .- T(5), T(5) .* r, r .* T(5), StepRangeLen{T}(r))
                @test eltype(r2) === T
            end
            @test collect(T(5) .+ r) == collect(r .+ T(5)) == T.(5 .+ v)
            @test collect(T(5) .- r) == T.(5 .- v)
            @test collect(r .- T(5)) == T.(v .- 5)
            @test collect(T(5) .* r) == collect(r .* T(5)) == T.(5 .* v)
            @test collect(StepRangeLen{T}(r)) == T.(v)
        end
    end
end

@testset "sorting and searching a range of $T whose negative step wrapped around" for T in (UInt, UInt128)
    for r in ((T(2) .* (1:3))[3:-1:1], T(3) .* (4:-1:0), StepRangeLen(T(9), -T(3), UInt(4), UInt(1)),
              StepRangeLen(T(7), -T(7), 2),
              # the step looks like a positive one if it is large
              StepRangeLen(typemax(T) - T(1), T(3), 2))
        v = collect(r)
        @test step(r) isa T
        @test !(@inferred issorted(r))
        @test sort(r) == sort(v)
        @test sortperm(r) == sortperm(v)
        @test (argmin(r), argmax(r)) == (argmin(v), argmax(v)) == (length(r), 1)
        for x in Any[0:10; 4.0; 4.5; 0x03; typemax(T) - T(1)]
            @test (@inferred in(x, r)) == (x in v)
            @test searchsorted(r, x; rev=true) == searchsorted(v, x; rev=true)
        end
        for span in (1:3, 0:6, 5:5, 20:30)
            @test findall(in(span), r) == findall(in(span), v)
        end
        for r2 in (T(0):T(2):T(8), T(1):T(3):T(10), T(3) .* (0:3), StepRangeLen(T(8), -T(3), 3), r)
            @test isdisjoint(r, r2) == isdisjoint(r2, r) == isdisjoint(v, collect(r2))
            @test sort(intersect(r, r2)) == sort(intersect(v, r2))
        end
    end
    # these steps are positive
    for r in (T(3) .* (0:4), StepRangeLen(T(1), typemax(T) - T(1), 2), StepRangeLen(T(7), T(0), 3))
        @test issorted(r)
        @test sort(r) === r
        @test all(in(r), collect(r))
        @test !(T(5) in r)
        @test searchsorted(r, T(5)) == searchsorted(collect(r), T(5))
    end
    @test argmin(T(3) .* (0:4)) == 1
    @test argmax(T(3) .* (0:4)) == 5
    # fewer than two elements
    for r in (StepRangeLen(T(7), -T(3), 0), StepRangeLen(T(7), -T(3), 1))
        @test issorted(r)
        @test (T(7) in r) == (length(r) == 1)
        @test !(T(4) in r)
    end
end
@testset "view with a range of indices whose negative step wrapped around" begin
    A = reshape(collect(1:60), 10, 6)
    for r in ((UInt(2) .* (1:3))[3:-1:1], StepRangeLen(UInt128(6), -UInt128(2), 3), StepRangeLen(UInt(6), -UInt(2), 1))
        v = collect(r)
        @test view(vec(A), r) == vec(A)[v]
        @test view(A, r, 2) == A[v, 2]
        @test view(A, 3, r) == A[3, v]
        @test view(A, r, r) == A[v, v]
        length(r) > 1 || continue
        @test strides(view(vec(A), r)) == (-2,)
        @test strides(view(A, r, r)) == (-2, -20)
        @test (@inferred view(vec(A), reshape(r, 1, 3))) == [6 4 2]
        @test strides(view(vec(A), reshape(r, 1, 3))) == (-2, -2)
    end
end

@testset "arithmetic on ranges whose reference has another type than the elements" begin
    hi = typemax(Int)
    for r in (range(UInt(7); step=big(0.5), length=3), range(hi; step=big(0.5), length=3), range(-hi - 1; step=big(-1)//2, length=3),
              range(UInt(7); step=big(1)//2, length=3), StepRangeLen(UInt(7), 0.5, 3), StepRangeLen{Float32}(UInt(7), 0.5, 3, 2),
              StepRangeLen(Int8(100), 1, 3), StepRangeLen(0x07, big(2), 3))
        v = collect(r)
        @test (@inferred -r) == (@inferred broadcast(-, r)) == .-v
        @test eltype(-r) === eltype(.-r) === eltype(v)
        @test (@inferred float(r)) == float(v)
        @test (@inferred r - r) == zero(v)
        for x in (1, -100, Int8(100), UInt(3), 0.5, big(1))
            @test (@inferred broadcast(+, r, x)) == (@inferred broadcast(+, x, r)) == v .+ x
            @test (@inferred broadcast(-, r, x)) == v .- x
            @test (@inferred broadcast(-, x, r)) == x .- v
            @test (@inferred broadcast(*, r, x)) == (@inferred broadcast(*, x, r)) == v .* x
            @test (@inferred broadcast(/, r, x)) == (@inferred broadcast(\, x, r)) ≈ v ./ x
            @test eltype(r .+ x) === eltype(v .+ x)
        end
    end
    # like the elements, the reference is a `Float64`
    for x in (1, -100, 0.5)
        @test StepRangeLen(hi, 0.5, 3) .+ x == collect(StepRangeLen(hi, 0.5, 3)) .+ x
        @test x .* StepRangeLen(hi, 0.5, 3) == x .* collect(StepRangeLen(hi, 0.5, 3))
    end
    # not rounded to a `Float64`
    r = range(1; step=big(0.5), length=3) ./ 3
    @test r[1] == big(1)/3
    @test r ≈ big.([2, 3, 4])/6 rtol=1e-70
    r = range(Int64(2)^60 + 1; step=big(0.5), length=3)
    @test float(r) == r
    r = range(pi; step=big(0.5), length=3)
    v = big(pi) .+ [0, 0.5, 1]
    @test (@inferred -r) == .-r == -v
    @test 1 .+ r ≈ v .+ 1 rtol=1e-70
    @test 1 .- r ≈ 1 .- v rtol=1e-70
    @test 3 .* r ≈ 3 .* v rtol=1e-70
    # complex numbers
    for r in (range(UInt(7); step=0.5im, length=3), range(hi; step=big(0.5)*im, length=3), StepRangeLen(Complex{UInt}(7, 1), 0.5, 3))
        v = collect(r)
        @test (@inferred -r) == .-r == -v
        @test 1 .- r == 1 .- v
        @test -10 .+ r == -10 .+ v
        @test -2 .* r == -2 .* v
    end
end

@testset "negating a range with a step of type $T" for T in (UInt8, UInt16, UInt32)
    big_step = T(9) << (8sizeof(T) - 4) # doesn't fit in the signed type
    for r in (T(2) .* (T(1):T(3)), StepRangeLen(T(1), big_step, 2), StepRangeLen(Complex{T}(2, 1), Complex{T}(2, 1), 3),
              StepRangeLen(Complex{T}(big_step, 5), Complex{T}(big_step, 3), UInt(2), UInt(2)), StepRangeLen(Complex{T}(4, 2), T(3), 3, 2))
        v = collect(r)
        for x in (0.5, 5, big(5), big(1)//2, 0.5im, 5 + 2im)
            @test (@inferred broadcast(-, x, r)) == x .- v
            @test eltype(x .- r) === eltype(x .- v)
        end
        @test (@inferred reverse(r)) == reverse(v)
        i = r.offset
        @test (@inferred -r)[i] === -v[i]
    end
    for r in (T(2) .* (T(1):T(3)), StepRangeLen(Complex{T}(2, 1), Complex{T}(2, 1), 3))
        v = collect(r)
        @test -r == (@inferred broadcast(-, r)) == -v
        @test eltype(-r) === eltype(.-r) === eltype(v)
        @test 0.5f0 .- r == 0.5f0 .- v
        @test T(9) .- r == T(9) .- v
        @test Complex{T}(9, 9) .- r == Complex{T}(9, 9) .- v
    end
end

@testset "eltype of range(::Integer; step::Rational, length) (#37295)" begin
    r = range(1, step=1//2, length=3)
    @test r == [1//1, 3//2, 2//1]
    @test eltype(r) === Rational{Int}
    @test typeof(step(r)) === Rational{Int}

    r = range(1//1, step=2, length=3)
    @test r == [1, 3, 5]
    @test eltype(r) === Rational{Int}
    @test typeof(step(r)) === Int

    r = range(Int16(1), step=Rational{Int8}(1,2), length=Int16(3))
    @test r == [1//1, 3//2, 2//1]
    @test eltype(r) === Rational{Int16}
    @test typeof(step(r)) === Rational{Int8}

    r = range(Rational{Int8}(1), step=Int16(2), length=Int8(3))
    @test r == [1, 3, 5]
    @test eltype(r) === Rational{Int16}
    @test typeof(step(r)) === Int16

    r = range('a', step=2, length=3)
    @test r == ['a', 'c', 'e']
    @test eltype(r) === Char
    @test typeof(step(r)) === Int

    r = range(typemax(Int)//1, step=1, length=0)
    @test isempty(r)
    @test eltype(r) === Rational{Int}
    @test typeof(step(r)) === Int

    r = range(typemin(Int), step=-1//1, length=0)
    @test isempty(r)
    @test eltype(r) === Rational{Int}
    @test typeof(step(r)) === Rational{Int}

    r = StepRangeLen(Int8(1), Int8(2), 3)
    @test r == Int8[1, 3, 5]
    @test eltype(r) === Int8
    @test typeof(step(r)) === Int8

    r = StepRangeLen(Int8(1), Int8(2), 3, 2)
    @test r == Int8[-1, 1, 3]
    @test eltype(r) === Int8
    @test typeof(step(r)) === Int8
end

@testset "dividing a range of rationals whose start or step is an integer" begin
    @testset "$(typeof(r))" for r in (0//1:1:3//1, 5//2:-2:0//1, 2 .* (0//1:1:3//1),
            range(1, step=1//2, length=3), StepRangeLen(1, -1//2, 5, 2),
            (typemax(Int)÷4)//1:1:(typemax(Int)÷4 + 2)//1, big(0)//1:1:big(3)//1,
            range(1//1 + 0im, step=1, length=4), range(1//1 + 0im, step=1 + 1im, length=4))
        v = collect(r)
        for x in (3, -7, 0x03, big(3), true, 2//3, 1 + 2im)
            @test (r ./ x)::AbstractRange == r / x == v ./ x
            @test (x .\ r)::AbstractRange == v ./ x
            @test eltype(r ./ x) === eltype(x .\ r) === eltype(v ./ x)
        end
        @test @inferred(r / 3) == v / 3
        @test r ./ 0.3 ≈ 0.3 .\ r ≈ v ./ 0.3
    end
    # The new step doesn't fit in the type of the old one
    @test (big(0)//1:1:big(3)//1) / typemax(Int) / typemax(Int) == (0:3) .// big(typemax(Int))^2
    # The quotients of integers are still floats
    @test (0:3) / 2 === 0.0:0.5:1.5
end

@testset "length(StepRange()) type stability" begin
    for SR in (StepRange{Int,Int128}, StepRange{Int8,Int128})
        r1, r2 = SR(1, 1, 1), SR(1, 1, 0)
        @test typeof(length(r1)) == typeof(checked_length(r1)) ==
              typeof(length(r2)) == typeof(checked_length(r2))
    end
    SR = StepRange{Union{Int64,Int128},Int}
    test_length(r, l) = length(r) === checked_length(r) === l
    @test test_length(SR(Int64(1), 1, Int128(1)), Int128(1))
    @test test_length(SR(Int64(1), 1, Int128(0)), Int128(0))
    @test test_length(SR(Int64(1), 1, Int64(1)), Int64(1))
    @test test_length(SR(Int64(1), 1, Int64(0)), Int64(0))
end

@testset "StepRange with an unsigned step, or one wider than the elements" begin
    ends = Int8[-128, -100, -1, 0, 1, 99, 100, 127]
    for step in (0x01, 0x64, 0xc8, 0xff, UInt(1), UInt(200), 300, -300, big(300), -300//1),
            start in ends, stop in ends
        r = StepRange(start, step, stop)
        s = Int(start):Int(step):Int(stop)
        @test r isa StepRange{Int8,typeof(step)}
        @test (first(r), last(r), length(r)) == (first(s), last(s), length(s))
    end
    for T in (Int, Int128)
        U = unsigned(T)
        @test last(StepRange(T(0), U(1), T(-5))) === T(-1)
        @test last(StepRange(typemin(T), typemax(U), typemax(T))) === typemax(T)
        @test last(StepRange(typemin(T), typemax(U), typemax(T) - T(1))) === typemin(T)
    end
    r = StepRange(0, UInt(1), -1)
    @test StepRange{Int,UInt}(0:1:-1) === r
    @test promote(0:1:-1, StepRange(1, UInt(1), 3)) === (r, StepRange(1, UInt(1), 3))
    # `start` and `stop` of different types
    for (start, step, stop) in ((Int8(-128), Int8(1), -1000), (0, UInt(1), Int8(-5)),
                                (-5, -1, UInt(3)), (0x00, 1, Int8(-5)), (1000, 1, Int8(-5)))
        @test isempty(StepRange{Integer,typeof(step)}(start, step, stop))
    end
end

@testset "LinRange eltype for element types that wrap integers" begin
    struct RealWrapper{T <: Real} <: Real
        x :: T
    end
    Base.promote_rule(::Type{S}, ::Type{RealWrapper{T}}) where {T,S<:Real} = RealWrapper{promote_type(S, T)}
    Base.:(-)(w::RealWrapper) = RealWrapper(-w.x)
    for f in [:(+), :(-), :(*), :(/)]
        @eval Base.$f(w::RealWrapper, y::RealWrapper) = RealWrapper($f(w.x, y.x))
    end
    for f in [:(<), :(==), :(<=)]
        @eval Base.$f(w::RealWrapper, y::RealWrapper) = $f(w.x, y.x)
    end
    for T in [:Float32, :Float64]
        @eval Base.$T(w::RealWrapper) = $T(w.x)
    end
    (::Type{RealWrapper{T}})(w::RealWrapper) where {T<:Real} = RealWrapper{T}(T(w.x))
    (::Type{T})(w::RealWrapper{T}) where {T<:Real} = T(w.x)
    Base.:(==)(w::RealWrapper, y::RealWrapper) = w.x == y.x
    Base.isfinite(w::RealWrapper) = isfinite(w.x)
    Base.signbit(w::RealWrapper) = signbit(w.x)

    x = RealWrapper(2)
    r1 = range(x, stop = 2x, length = 10)
    r2 = range(Int(x), stop = Int(2x), length = 10)
    for i in eachindex(r1, r2)
        @test r1[i] ≈ r2[i]
    end
    r3 = LinRange(x, 2x, 10)
    r4 = LinRange(x, 2x, 10)
    for i in eachindex(r3, r4)
        @test r3[i] ≈ r4[i]
    end
end

@testset "Bool indexing of ranges" begin
    @test_throws ArgumentError Base.OneTo(true)
    @test_throws ArgumentError Base.OneTo(true:true:true)

    @test_throws ArgumentError (1:2)[true]
    @test_throws ArgumentError (big(1):big(2))[true]
    @test_throws ArgumentError Base.OneTo(10)[true]
    @test_throws ArgumentError (1:2:5)[true]
    @test_throws ArgumentError LinRange(1,2,2)[true]
    @test_throws ArgumentError (1.0:2.0:5.0)[true]
    r = 3:2
    r2 = r[true:false]
    @test r2 == collect(r)[true:false]
    @test r.start == r2.start && r.stop == r2.stop
    @test_throws BoundsError r[true:true]
    @test_throws BoundsError r[false:true]
    r = 3:3
    r2 = r[true:true]
    @test r2 == collect(r)[true:true]
    @test r.start == r2.start && r.stop == r2.stop
    r2 = r[false:false]
    @test r2.start == 3 && r2.stop == 2
    @test_throws BoundsError r[true:false]
    @test_throws BoundsError r[false:true]
    r = 2:3
    r2 = r[false:true]
    @test r2 == collect(r)[false:true]
    @test r2.start == r2.stop == 3
    @test_throws BoundsError r[true:false]
    @test_throws BoundsError r[true:true]

    r = 2:1
    r2 = r[true:true:false]
    @test r2 == collect(r)[true:true:false]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 1
    @test_throws BoundsError r[false:true:false]

    r = 2:2
    r2 = r[false:true:false]
    @test r2 == collect(r)[false:true:false]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 1
    r2 = r[true:true:true]
    @test r2 == collect(r)[true:true:true]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[false:true:true]

    r = 1:2
    r2 = r[false:true:true]
    @test r2 == collect(r)[false:true:true]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 2
    s = StepRange(true, -1, false)
    @test r[s] == collect(r)[collect(s)] == [1]
    @test Base.IdentityUnitRange(r)[s] == [1]
    @test Base.Slice(r)[s] == [1]
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[true:true:true]

    r = 2:1:1
    r2 = r[true:true:false]
    @test r2 == collect(r)[true:true:false]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 1
    @test_throws BoundsError r[false:true:false]

    r = 2:1:2
    r2 = r[false:true:false]
    @test r2 == collect(r)[false:true:false]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 1
    r2 = r[true:true:true]
    @test r2 == collect(r)[true:true:true]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[false:true:true]

    r = 1:1:2
    r2 = r[false:true:true]
    @test r2 == collect(r)[false:true:true]
    @test r2 isa StepRange && r2.start == 2 && r2.step == 1 && r2.stop == 2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[true:true:true]

    r = 2.0:1.0:1.0
    r2 = r[true:true:false]
    @test r2 == collect(r)[true:true:false]
    @test r2 isa StepRangeLen && r2 == 2:1
    @test_throws BoundsError r[false:true:false]

    r = 2.0:1.0:2.0
    r2 = r[false:true:false]
    @test r2 == collect(r)[false:true:false]
    @test r2 isa StepRangeLen && r2 == 2:1
    r2 = r[true:true:true]
    @test r2 == collect(r)[true:true:true]
    @test r2 isa StepRangeLen && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[false:true:true]

    r = 1.0:1.0:2.0
    r2 = r[false:true:true]
    @test r2 == collect(r)[false:true:true]
    @test r2 isa StepRangeLen && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[true:true:true]

    r = StepRangeLen(2, 1, 0)
    r2 = r[true:true:false]
    @test r2 == collect(r)[true:true:false]
    @test r2 isa StepRangeLen && r2 == 2:1
    @test_throws BoundsError r[false:true:false]

    r = StepRangeLen(2, 1, 1)
    r2 = r[false:true:false]
    @test r2 == collect(r)[false:true:false]
    @test r2 isa StepRangeLen && r2 == 2:1
    r2 = r[true:true:true]
    @test r2 == collect(r)[true:true:true]
    @test r2 isa StepRangeLen && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[false:true:true]

    r = StepRangeLen(1, 1, 2)
    r2 = r[false:true:true]
    @test r2 == collect(r)[false:true:true]
    @test r2 isa StepRangeLen && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[true:true:true]

    r = LinRange(2, 1, 0)
    r2 = r[true:true:false]
    @test r2 == collect(r)[true:true:false]
    @test r2 isa LinRange && r2 == 2:1
    @test_throws BoundsError r[false:true:false]

    r = LinRange(2, 2, 1)
    r2 = r[false:true:false]
    @test r2 == collect(r)[false:true:false]
    @test r2 isa LinRange && r2 == 2:1
    r2 = r[true:true:true]
    @test r2 == collect(r)[true:true:true]
    @test r2 isa LinRange && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[false:true:true]

    r = LinRange(1, 2, 2)
    r2 = r[false:true:true]
    @test r2 == collect(r)[false:true:true]
    @test r2 isa LinRange && r2 == 2:2
    @test_throws BoundsError r[true:true:false]
    @test_throws BoundsError r[true:true:true]
end

@testset "Non-Int64 endpoints that are identical (#39798)" begin
    for T in DataType[Float16,Float32,Float64,Bool,Int8,Int16,Int32,Int64,Int128,UInt8,UInt16,UInt32,UInt64,UInt128],
        r in [ LinRange(1, 1, 10), StepRangeLen(7, 0, 5) ]
        if first(r) > typemax(T)
            continue
        end
        let start=T(first(r)), stop=T(last(r)), step=T(step(r)), length=length(r)
            @test range(  start, stop,       length) == r
            @test range(  start, stop;       length) == r
            @test range(  start; stop,       length) == r
            @test range(; start, stop,       length) == r
        end
    end
end
@testset "arithmetic on ranges of floats with an integer step" begin
    # The new steps don't fit in the type of the old ones, but the elements are floats
    i16 = Int16(2) .* (Int16(0):Int16(100):Int16(1000))
    @testset "$(typeof(r))" for r in (i16 .+ 0.5, i16 .+ 0.5f0, i16 .+ 0.5im, i16 .+ 0.5f0im,
            im .* i16 .+ 0.5, im .* i16 .+ 0.5f0,
            0.5 .+ 0x02 .* (0x01:0x03), StepRangeLen(0.5, UInt(2), UInt(3)),
            StepRangeLen(0.5, Int8(-128), 4, 2), StepRangeLen(0.5, true, 4),
            StepRangeLen(0.5, -(typemax(Int) >> 2), 4), range(big(0.5), step=typemax(Int) >> 2, length=4))
        @test r.step isa Union{Integer, Complex{<:Integer}}
        v = collect(r)
        for x in (Int16(200), 0xc8, 100, Int16(200)//Int16(1), Complex{Int16}(200, 0))
            @test @inferred(x .* r) == x * r == x .* v
            @test @inferred(r .* x) == r * x == v .* x
            @test eltype(x .* r) === eltype(r .* x) === eltype(x .* v)
        end
        x = Int16(1)//Int16(200)
        @test @inferred(r ./ x) == r / x == @inferred(x .\ r) == v ./ x
        @test eltype(r ./ x) === eltype(x .\ r) === eltype(v ./ x)
        @test @inferred(-r) == @inferred(.-r) == -v
        @test eltype(-r) === eltype(.-r) === eltype(v)
        @test @inferred(1 .- r) == 1 .- v
        @test @inferred(r + r) == v + v
        @test eltype(r + r) === eltype(v)
        @test @inferred(r - 2 .* r) == v - 2 .* v
        eltype(r) <: Base.IEEEFloat && @test (0.5:length(r)) - r == (0.5:length(r)) - v
    end

    # Float16 and Float32 can't represent these steps
    @test -StepRangeLen(0.5f0, 2^24 + 1, 4) == Float32[-0.5 - i*(2^24 + 1) for i in 0:3]
    @test .-StepRangeLen(Float16(-60000), 100000, 2) == Float16[60000, -40000]

    @test reverse(StepRangeLen(0.5, Int8(-128), 3)) == [-255.5, -127.5, 0.5]

    # An unsigned step that wrapped around becomes a negative one, but others are positive
    for r in ((UInt(2) .* (1:3))[3:-1:1] .+ 0.5, UInt(2) .* reverse(1 .* (1:3)) .+ 0.5)
        @test 10 .* r == [65, 45, 25]
        @test -r == [-6.5, -4.5, -2.5]
    end
    @test -StepRangeLen(0.5, typemax(UInt), 2) == [-0.5, -0.5 - typemax(UInt)]

    # The new step must be as precise as the elements
    r = 0.5 .+ 3 .* (0:3)
    @test 0.1f0 .* r ≈ 0.1f0 .* collect(r) rtol=4eps()
    r = range(big(0.5), step=1, length=4)
    @test r ./ 3 ≈ collect(r) ./ 3

    @test eltype(.-(0.5f0:3.5f0)) === eltype(2 .\ (0.5f0:3.5f0)) === Float32
end

@testset "PR 40320 fixes" begin
    # found by nanosoldier
    @test 0.2 * (-2:2) == -0.4:0.2:0.4  # from tests of AbstractFFTs, needs Base.TwicePrecision
    @test 0.2f0 * (-2:2) == Float32.(-0.4:0.2:0.4)  # likewise needs Float64
    @test 0.2 * (-2:1:2) == -0.4:0.2:0.4

    # https://github.com/JuliaLang/julia/issues/40846
    @test 0.1 .* (3:-1:1) ≈ [0.3, 0.2, 0.1]
    @test (10:-1:1) * 0.1 == 1:-0.1:0.1
    @test 0.2 * (-2:2:2) == [-0.4, 0, 0.4]
end

@testset "arithmetic on ranges with a step of a narrower type than the elements" begin
    # The new steps don't fit in the type of the old ones, but all new elements fit in theirs
    @testset "$(typeof(r))" for r in (0:Int8(100):300, 0:0xc8:600, 300:Int8(-128):0,
            0x0400:Int8(-100):0x0200, big(0):typemax(Int):4*big(typemax(Int)), 0//1:Int8(100):300//1,
            range(UInt(0), step=0xc8, length=4), StepRangeLen(300, Int8(-128), 4, 2),
            StepRangeLen(0 + 1im, Int8(100), 4), StepRangeLen(0 + 1im, Complex{Int8}(100, -100), 4))
        v = collect(r)
        for x in (Int8(3), 0x03, 3, Int8(3)//Int8(1), Complex{Int8}(3, 0))
            @test x .* r == x * r == x .* v
            @test r .* x == r * x == v .* x
            @test eltype(x .* r) === eltype(r .* x) === eltype(x .* v)
        end
        x = Int8(1)//Int8(3)
        @test r ./ x == r / x == x .\ r == v ./ x
        @test @inferred(r + r) == v + v
        @test @inferred(r - 2 .* r) == v - 2 .* v
        @test typeof(r + r) === typeof(@inferred(Int8(2) .* r))
        if r isa StepRangeLen
            @test -r == .-r == .-v
            @test 1 .- r == 1 .- v
        end
    end
    @test (0:Int8(100):300) - (300:Int8(-100):0) == -300:200:300

    # A step of type `Int` must not lead to a `Float64` in place of a `BigFloat`
    r = big(0):3:big(9)
    @test r ./ 7 ≈ collect(r) ./ 7
    @test 0.1 .* r ≈ 0.1 .* collect(r)

    # The second range must not be negated in its own type
    @test 0x0002 .* (0x0001:0x0003) - 0x02 .* (0x01:0x03) == [0, 0, 0]
    # An unsigned step that wrapped around is a negative one
    for r in ((UInt(2) .* (1:3))[3:-1:1], UInt(2) .* (4 .- (1:3))), x in (0.5, big(0.5), big(10), big(1)//2)
        r2 = StepRangeLen(x, 1, 3)
        @test r - r2 == [6, 4, 2] - collect(r2)
        @test r2 - r == collect(r2) - [6, 4, 2]
    end
    @test eltype(StepRangeLen(0.5f0, 1, 3) - StepRangeLen(1, 1, 3)) === Float32
    @test reverse(StepRangeLen(0, Int8(-128), 3)) == [-256, -128, 0]
end

@testset "IdentityUnitRange and Slice indexing" begin
    # issue #30740
    @testset "Indexing into $(nameof(IR))" for IR in (Base.IdentityUnitRange, Base.Slice)
        @testset for r in Any[-1:20, Base.OneTo(20), Int8(-1):Int8(20), Base.OneTo(UInt8(20))]
            ri = IR(r)
            @test_throws "invalid index" ri[true]
            @testset for s in Any[Base.OneTo(6), Base.OneTo{BigInt}(6), 3:6, big(3):big(6), Int16(3):Int16(6), 4:3,
                                  3:2:7, Int16(3):Int16(2):Int16(7), UInt8(7):Int8(-2):UInt8(3), UInt(3):UInt(2):UInt(7),
                                  big(3):2:big(7), 7:2:3]
                rs = @inferred ri[s]
                @test rs isa (s isa AbstractUnitRange ? AbstractUnitRange{Int} : StepRange{Int})
                @test rs == s
                @test axes(rs) == axes(s)
                eltype(s) === Int && @test rs === s
                s isa Base.OneTo && @test rs === Base.OneTo(6)
            end
            @test_throws BoundsError ri[Int16(3):Int16(21)]
            @test_throws BoundsError ri[Int16(3):Int16(2):Int16(21)]
        end
        @testset "Bool indices" begin
            for r in Any[1:1, Int8(1):Int8(1)]
                @test IR(r)[true:true] === (1:1)[true:true]
                @test IR(r)[false:false] === (1:1)[false:false]
                @test IR(r)[true:true:true] === (1:1)[true:true:true]
            end
            for r in Any[1:2, Base.OneTo(2), Base.OneTo(Int8(2))]
                @test IR(r)[false:true] === (1:2)[false:true]
                @test IR(r)[false:true:true] === (1:2)[false:true:true]
            end
            @test_throws BoundsError IR(1:2)[true:true]
            @test_throws BoundsError IR(1:2)[true:true:true]
        end
    end
    # issue #40013
    @testset "elements of $(nameof(IR)) are of its eltype" for IR in (Base.IdentityUnitRange, Base.Slice)
        @testset for r in Any[Int8(-100):Int8(100), big(-100):big(100), Base.OneTo(Int8(100)), Base.OneTo(UInt(100)),
                              UInt8(5):UInt8(4)]
            ri = IR(r)
            ref = Int(first(r)):Int(last(r))
            @test eltype(ri) === Int
            @test @inferred(first(ri)) === first(ref)
            @test @inferred(last(ri)) === last(ref)
            @test @inferred(length(ri)) === length(ref)
            @test all(splat(===), zip(ri, ref))
            @test sum(ri) === sum(ref)
            @test UnitRange(ri) === ref
            @test ri .+ Int8(1) === ref .+ 1
        end
    end
    @testset "Indexing with IdentityUnitRange" begin
        @testset "OneTo" begin
            @testset for endpt in Any[10, big(12), UInt(11)]
                r = Base.OneTo(endpt)
                inds = Base.IdentityUnitRange(3:5)
                rs = r[inds]
                @test rs == inds
                @test axes(rs) == axes(inds)
                @test_throws BoundsError r[Base.IdentityUnitRange(-1:100)]
            end
        end
        @testset "IdentityUnitRange" begin
            @testset for r in Any[Base.IdentityUnitRange(1:4), Base.IdentityUnitRange(Base.OneTo(4)), Base.Slice(1:4), Base.Slice(Base.OneTo(4))]
                @testset for s in Any[Base.IdentityUnitRange(3:3), Base.IdentityUnitRange(Base.OneTo(2)), Base.Slice(3:3), Base.Slice(Base.OneTo(2))]
                    rs = r[s]
                    @test rs == s
                    @test axes(rs) == axes(s)
                end
                @test_throws BoundsError r[Base.IdentityUnitRange(first(r):last(r) + 1)]
            end
        end
    end
end

@testset "non 1-based ranges indexing" begin
    struct ZeroBasedUnitRange{T,A<:AbstractUnitRange{T}} <: AbstractUnitRange{T}
        a :: A
        function ZeroBasedUnitRange(a::AbstractUnitRange{T}) where {T}
            @assert !Base.has_offset_axes(a)
            new{T, typeof(a)}(a)
        end
    end

    Base.parent(A::ZeroBasedUnitRange) = A.a
    Base.first(A::ZeroBasedUnitRange) = first(parent(A))
    Base.length(A::ZeroBasedUnitRange) = length(parent(A))
    Base.last(A::ZeroBasedUnitRange) = last(parent(A))
    Base.size(A::ZeroBasedUnitRange) = size(parent(A))
    Base.axes(A::ZeroBasedUnitRange) = map(x -> Base.IdentityUnitRange(0:x-1), size(parent(A)))
    Base.getindex(A::ZeroBasedUnitRange, i::Int) = parent(A)[i + 1]
    Base.getindex(A::ZeroBasedUnitRange, i::Integer) = parent(A)[i + 1]
    Base.firstindex(A::ZeroBasedUnitRange) = 0
    function Base.show(io::IO, A::ZeroBasedUnitRange)
        show(io, parent(A))
        print(io, " with indices $(axes(A,1))")
    end

    r = ZeroBasedUnitRange(5:8)
    @test r[0:2] == r[0]:r[2]
    @test r[0:1:2] == r[0]:1:r[2]
end

@test length(range(1, 100, length=big(100)^100)) == big(100)^100
@test length(range(big(1), big(100)^100, length=big(100)^100)) == big(100)^100
@test length(0 * (1:big(100)^100)) == big(100)^100

@testset "issue #41784" begin
    # tests `in` when step equals 0
    # test for Int
    x = 41784
    @test (x in StepRangeLen(x, 0, 0)) == false
    @test (x in StepRangeLen(x, 0, rand(1:100))) == true
    @test ((x - 1) in StepRangeLen(x, 0, rand(1:100))) == false
    @test ((x + 1) in StepRangeLen(x, 0, rand(1:100))) == false

    # test for Char
    x = 'z'
    @test (x in StepRangeLen(x, 0, 0)) == false
    @test (x in StepRangeLen(x, 0, rand(1:100))) == true
    @test ((x - 1) in StepRangeLen(x, 0, rand(1:100))) == false
    @test ((x + 1) in StepRangeLen(x, 0, rand(1:100))) == false
end

@testset "issue #42528" begin
    struct Fix42528 <: Unsigned
        val::UInt
    end
    Fix42528(a::Fix42528) = a
    Base.:(<)(a::Fix42528, b::Fix42528) = a.val < b.val
    Base.:(>=)(a::Fix42528, b::Fix42528) = a.val >= b.val
    Base.:(+)(a::Fix42528, b::Fix42528) = a.val+b.val
    Base.promote_rule(::Type{Fix42528}, ::Type{<:Unsigned}) = Fix42528
    Base.show(io::IO, ::MIME"text/plain", a::Fix42528) = print(io, "Fix42528(", a.val, ')')
    Base.show(io::IO, a::Fix42528) = print(io, "Fix42528(", a.val, ')')
    function Base.:(-)(a::Fix42528, b::Fix42528)
        a.val < b.val && throw(DomainError("Can't subtract, result outside of domain"))
        return a.val - b.val
    end
    Base.one(::Type{Fix42528}) = Fix42528(0x1)
    @test Fix42528(0x0):Fix42528(0x1) == [Fix42528(0x0), Fix42528(0x01)]
    @test iszero(length(Fix42528(0x1):Fix42528(0x0)))
    @test_throws DomainError Fix42528(0x0) - Fix42528(0x1)
end

let r = Ptr{Cvoid}(20):-UInt(2):Ptr{Cvoid}(10)
    @test isempty(r)
    @test length(r) == 0
    @test count(i -> true, r) == 0
    @test isempty(collect(r))
    @test first(r) === Ptr{Cvoid}(20)
    @test step(r) === -UInt(2)
    @test last(r) === Ptr{Cvoid}(10)
end

# test behavior of wrap-around and promotion of empty ranges (#35711)
@test length(range(0, length=UInt(0))) === UInt(0)
@test isempty(range(0, length=UInt(0)))
@test length(range(typemax(Int), length=UInt(0))) === UInt(0)
@test isempty(range(typemax(Int), length=UInt(0)))
@test length(range(0, length=UInt(0), step=UInt(2))) == UInt(0)
@test isempty(range(0, length=UInt(0), step=UInt(2)))
@test length(range(typemax(Int), length=UInt(0), step=UInt(2))) === UInt(0)
@test isempty(range(typemax(Int), length=UInt(0), step=UInt(2)))
@test length(range(typemax(Int), length=UInt(0), step=2)) === UInt(0)
@test isempty(range(typemax(Int), length=UInt(0), step=2))
@test length(range(typemax(Int), length=0, step=UInt(2))) === 0
@test isempty(range(typemax(Int), length=0, step=UInt(2)))

@testset "range with an unsigned length of zero" begin
    for L in (UInt8, UInt16, UInt32, UInt64, UInt128)
        # `L` can be narrower than the type of the start or stop, or not
        for T in (Int8, Int16, Int32, Int64, Int128, BigInt, UInt64, Float64, Rational{Int})
            r = @inferred range(T(5); length=L(0))
            @test isempty(r)
            @test length(r) == 0
            @test first(r) == 5
            @test typeof(r) === typeof(range(T(5); length=L(1)))
            r = @inferred range(; stop=T(5), length=L(0))
            @test isempty(r)
            @test length(r) == 0
            @test first(r) == 6
            @test typeof(r) === typeof(range(; stop=T(5), length=L(1)))
        end
        @test range(5; length=L(0)) == 5:4
        @test isempty(range('c'; length=L(0)))
        @test isempty(range(; stop='c', length=L(0)))
        # shorter by one than a range with one element
        @test range(5; length=L(1)) == range(; stop=5, length=L(1)) == 5:5
    end
    # the empty range is the same as with a signed length
    @test range(5; length=0x00) === range(5; length=0) === 5:4
    @test range(; stop=5, length=0x00) === range(; stop=5, length=0) === 6:5
end

@test length(range(1, length=typemax(Int128))) === typemax(Int128)

@testset "firstindex(::StepRange{<:Base.BitInteger})" begin
    test_firstindex(x) = firstindex(x) === first(Base.axes1(x))
    for T in Base.BitInteger_types, S in Base.BitInteger_types
        @test test_firstindex(StepRange{T,S}(1, 1, 1))
        @test test_firstindex(StepRange{T,S}(1, 1, 0))
    end
    @test test_firstindex(StepRange{Union{Int64,Int128},Int}(Int64(1), 1, Int128(1)))
    @test test_firstindex(StepRange{Union{Int64,Int128},Int}(Int64(1), 1, Int128(0)))
end

@testset "PR 49516" begin
    struct PR49516 <: Signed
        n::Int
    end
    PR49516(f::PR49516) = f
    Base.:*(x::Integer, f::PR49516) = PR49516(*(x, f.n))
    Base.:+(f1::PR49516, f2::PR49516) = PR49516(+(f1.n, f2.n))
    Base.show(io::IO, f::PR49516) = print(io, "PR49516(", f.n, ")")

    srl = StepRangeLen(PR49516(1), PR49516(2), 10)
    @test sprint(show, srl) == "PR49516(1):PR49516(2):PR49516(19)"
end

@testset "Inline StepRange Construction #49270" begin
    x = rand(Float32, 80)
    a = rand(round(Int, length(x) / 2):length(x), 10^6)

    function test(x, a)
        c = zero(Float32)

        @inbounds for j in a
            for i in 1:8:j
                c += x[i]
            end
        end

        return c
    end

    llvm_ir(f, args) = sprint((io, args...) -> code_llvm(io, args...; debuginfo=:none), f, Base.typesof(args...))

    ir = llvm_ir(test, (x, a))
    @test !occursin("steprange_last", ir)
    @test !occursin("_colon", ir)
    @test !occursin("StepRange", ir)
end

# DimensionMismatch and LazyString
function check_ranges(rx, ry)
    if length(rx) != length(ry)
        throw(DimensionMismatch(lazy"length of rx, $(length(rx)), does not equal length of ry, $(length(ry))"))
    end
    rx, ry
end
@test Core.Compiler.is_foldable(Base.infer_effects(check_ranges, (UnitRange{Int},UnitRange{Int})))
# TODO JET.@test_opt check_ranges(1:2, 3:4)

@testset "checkbounds overflow (#26623)" begin
    # the reported issue:
    @test_throws BoundsError (1:3:4)[typemax(Int)÷3*2+3]

    # a case that using mul_with_overflow & add_with_overflow might get wrong:
    @test (-10:2:typemax(Int))[typemax(Int)÷2+2] == typemax(Int)-9
end

@testset "collect with specialized vcat" begin
    # Specialized range concatenation must check its aggregate allocation length.
    overflow_dim = Int(typemax(UInt) ÷ 3 + 1)
    overflow_range = 1:overflow_dim
    @test_throws OverflowError vcat(overflow_range, overflow_range, overflow_range)

    struct OneToThree <: AbstractUnitRange{Int} end
    Base.size(r::OneToThree) = (3,)
    Base.first(r::OneToThree) = 1
    Base.length(r::OneToThree) = 3
    Base.last(r::OneToThree) = 3
    function Base.getindex(r::OneToThree, i::Int)
        checkbounds(r, i)
        i
    end
    Base.vcat(r::OneToThree) = r
    r = OneToThree()
    a = Array(r)
    @test a isa Vector{Int}
    @test a == r
    @test collect(r) isa Vector{Int}
    @test collect(r) == r
end

@testset "elements of a UnitRange of floats" begin
    function check_elements(r, n)
        elems = [first(r) + i for i in 0:n-1]
        @test length(r) == n
        @test [r[i] for i in 1:n] == elems
        # If iteration does not end, `collect` writes past the end of its array
        niter = count(Returns(true), Iterators.take(r, n + 1))
        @test niter == n
        niter == n || return
        @test collect(r) == vcat(r) == [x for x in r] == map(identity, r) == elems
    end
    # The last element is rounded: adding 1 repeatedly need not give it,
    # and its distance from the first one need not be an integer
    @testset for T in (Float16, Float32, Float64, BigFloat)
        for k in 0:9:1000, m in (1, 3, 8)
            start = T(k) / 100
            stop = start + m
            check_elements(UnitRange(start, stop), Int(floor(stop - start)) + 1)
        end
    end
    check_elements(UnitRange(0.07, 3.07), 4)
    check_elements(UnitRange(3.7, 9.7), 6)
    # Neighboring elements can be equal
    check_elements(UnitRange(1e16, 1e16 + 6), 7)
    check_elements(UnitRange(Float16(0), Float16(3000)), 3001)
    for r in (UnitRange(3.0, 1.0), UnitRange(NaN, 2.0), UnitRange(2.0, NaN), UnitRange(-Inf, Inf))
        @test isempty(r)
        check_elements(r, 0)
    end
    # A range without a length can still be iterated
    @test_throws InexactError length(UnitRange(0.5, Inf))
    @test collect(Iterators.takewhile(<(3), UnitRange(0.5, Inf))) == [0.5, 1.5, 2.5]
end

@testset "isassigned" begin
    for (r, val) in ((1:3, 3), (1:big(2)^65, big(2)^65))
        @test isassigned(r, lastindex(r))
        # test that the indexing actually succeeds
        @test r[end] == val
        @test_throws ArgumentError isassigned(r, true)
    end

end

@testset "trailing 1s when the index does not fit in an Int (#54786)" begin
    n = big(10)^20
    for (r, i) in ((1:n, n), (Base.OneTo(n), n), (n:-1:1, n), (1:big(2):n, n ÷ 2),
                   (range(1.0, 2.0, length=n), n),
                   (UInt128(1):UInt128(n), UInt128(n)),
                   (UInt64(1):typemax(UInt64), typemax(UInt64)))
        @test r[i, 1] == r[i, big(1), 0x1] == r[i] == last(r)
        @test r[[i], 1] == [last(r)]
        @test isassigned(r, i, 1)
        @test isassigned(r, i, big(1), 0x1)
        @test_throws BoundsError r[i, 2]
        @test_throws BoundsError r[1, i]
        @test_throws BoundsError r[big(i) + 1, 1]
        @test !isassigned(r, i, 2)
        @test !isassigned(r, 1, i)
        @test !isassigned(r, big(i) + 1, 1)
        @test_throws ArgumentError r[i, true]
        @test_throws ArgumentError isassigned(r, i, true)
    end
    @test_throws BoundsError (1:3)[n, 1]
    @test !isassigned(1:3, n, 1)
    # an index that fits in an Int is still converted to one
    @test (1:Int8(2):300)[Int8(100), 1] == 199
end

@testset "unsigned index #44895" begin
    x = range(-1,1,length=11)
    @test x[UInt(1)] == -1.0
    a = StepRangeLen(1,2,3,2)
    @test a[UInt(1)] == -1
end

@testset "indexing a float range with BigInts (#40014)" begin
    r = 0.1:0.1:1.0
    @testset "$s" for s in (5:2:5, 5:2:7, 7:-2:5, 1:3:10, 10:-3:1, 2:1:3, 5:2:3)
        q = @inferred r[big(first(s)):big(step(s)):big(last(s))]
        @test q == r[s] == collect(r)[s]
        @test typeof(q.ref) === typeof(q.step) === typeof(r.step)
        # ... but the step still has twice the precision of a `Float64`
        length(s) > 1 && @test big(q.step) ≈ step(s) * big(r.step) rtol=2.0^-100
    end
    @test (@inferred r[big(2):big(3)]) + r[2:3] == r[big(2):big(3)] * 2 == [0.4, 0.6]

    # more elements than an `Int` can count
    n = big(2)^70
    r = range(0.0, 1.0; length=n+1)
    @test r[1:n÷4:n+1] == 0:0.25:1
    @test r[n+1:-n÷2:1] == 1:-0.5:0
    @test (@inferred r[3:4]) == [2/n, 3/n]

    # the high part of the step is zero
    r = range(nextfloat(0.0), 1e-322; length=5)
    @test r[big(4):big(-2):big(1)] == r[4:-2:1] == collect(r)[4:-2:1]
end

@testset "StepRangeLen of CartesianIndex-es" begin
    CIstart = CartesianIndex(2,3)
    CIstep = CartesianIndex(1,1)
    r = StepRangeLen(CIstart, CIstep, 4)
    @test length(r) == 4
    @test first(r) == CIstart
    @test step(r) == CIstep
    @test last(r) == CartesianIndex(5,6)
    @test r[2] == CartesianIndex(3,4)

    @test repr(r) == "StepRangeLen($CIstart, $CIstep, 4)"

    r = StepRangeLen(CartesianIndex(), CartesianIndex(), 3)
    @test all(==(CartesianIndex()), r)
    @test length(r) == 3
    @test repr(r) == "StepRangeLen(CartesianIndex(), CartesianIndex(), 3)"

    errmsg = ("deliberately unsupported for CartesianIndex", "StepRangeLen")
    @test_throws errmsg range(CartesianIndex(1), step=CartesianIndex(1), length=3)
end

@testset "logrange" begin
    # basic idea
    @test logrange(2, 16, 4) ≈ [2, 4, 8, 16]
    @test logrange(1/8, 8.0, 7) ≈ [0.125, 0.25, 0.5, 1.0, 2.0, 4.0, 8.0]
    @test logrange(1000, 1, 4) ≈ [1000, 100, 10, 1]
    @test logrange(1, 10^9, 19)[1:2:end] ≈ 10 .^ (0:9)

    # endpoints
    @test logrange(0.1f0, 100, 33)[1] === 0.1f0
    @test logrange(0.789, 123_456, 135_790)[[begin, end]] == [0.789, 123_456]
    @test logrange(nextfloat(0f0), floatmax(Float32), typemax(Int))[end] === floatmax(Float32)
    @test logrange(nextfloat(Float16(0)), floatmax(Float16), 66_000)[end] === floatmax(Float16)
    @test first(logrange(pi, 2pi, 3000)) === logrange(pi, 2pi, 3000)[1] === Float64(pi)
    if Int == Int64
        @test logrange(0.1, 1000, 2^54)[end] === 1000.0
    end

    # empty, only, constant
    @test first(logrange(1, 2, 0)) === 1.0
    @test last(logrange(1, 2, 0)) === 2.0
    @test collect(logrange(1, 2, 0)) == Float64[]
    @test only(logrange(2pi, 2pi, 1)) === logrange(2pi, 2pi, 1)[1] === 2pi
    @test logrange(1, 1, 3) == fill(1.0, 3)

    # subnormal Float64
    x = logrange(1e-320, 1e-300, 21) .* 1e300
    @test x ≈ logrange(1e-20, 1, 21) rtol=1e-6

    # types
    @test eltype(logrange(1, 10, 3)) == Float64
    @test eltype(logrange(1, 10, Int32(3))) == Float64
    @test eltype(logrange(1, 10f0, 3)) == Float32
    @test eltype(logrange(1f0, 10, 3)) == Float32
    @test eltype(logrange(1, big(10), 3)) == BigFloat
    @test logrange(big"0.3", big(pi), 50)[1] == big"0.3"
    @test logrange(big"0.3", big(pi), 50)[end] == big(pi)

    # more constructors
    @test logrange(1,2,length=3) === Base.LogRange(1,2,3) == Base.LogRange{Float64}(1,2,3)
    @test logrange(1f0, 2f0, length=3) == Base.LogRange{Float32}(1,2,3)

    # errors
    @test_throws UndefKeywordError logrange(1, 10)  # no default length
    @test_throws ArgumentError logrange(1, 10, -1)  # negative length
    @test_throws ArgumentError logrange(1, 10, 1) # endpoints must not differ
    @test_throws DomainError logrange(1, -1, 3)   # needs complex numbers
    @test_throws DomainError logrange(-1, -2, 3)  # not supported, for now
    @test_throws MethodError logrange(1, 2+3im, length=4)  # not supported, for now
    @test_throws ArgumentError logrange(1, 10, 2)[true]  # bad index
    @test_throws BoundsError logrange(1, 10, 2)[3]
    @test_throws ArgumentError Base.LogRange{Int}(1,4,5)  # no integer ranges
    @test_throws MethodError Base.LogRange(1,4, length=5)  # type does not take keyword
    # (not sure if these should ideally be DomainError or ArgumentError)
    @test_throws DomainError logrange(1, Inf, 3)
    @test_throws DomainError logrange(0, 2, 3)
    @test_throws DomainError logrange(1, NaN, 3)
    @test_throws DomainError logrange(NaN, 2, 3)

    # printing
    @test repr(Base.LogRange(1,2,3)) == "LogRange{Float64}(1.0, 2.0, 3)"  # like 2-arg show
    @test repr("text/plain", Base.LogRange(1,2,3)) == "3-element Base.LogRange{Float64, Base.TwicePrecision{Float64}}:\n 1.0, 1.41421, 2.0"
    @test repr("text/plain", Base.LogRange(1,2,0)) == "LogRange{Float64}(1.0, 2.0, 0)"  # empty case
end

@testset "_log_twice64_unchecked" begin
    # it roughly works
    @test big(Base._log_twice64_unchecked(exp(1))) ≈ 1.0
    @test big(Base._log_twice64_unchecked(exp(123))) ≈ 123.0

    # it gets high accuracy
    @test abs(big(log(4.0)) - log(big(4.0))) < 1e-16
    @test abs(big(Base._log_twice64_unchecked(4.0)) - log(big(4.0))) < 1e-30

    # it handles subnormals
    @test abs(big(Base._log_twice64_unchecked(1e-310)) - log(big(1e-310))) < 1e-20

    # it accepts negative, NaN, etc without complaint:
    @test Base._log_twice64_unchecked(-0.0).lo isa Float64
    @test Base._log_twice64_unchecked(-1.23).lo isa Float64
    @test Base._log_twice64_unchecked(NaN).lo isa Float64
    @test Base._log_twice64_unchecked(Inf).lo isa Float64
end

@testset "OneTo promotion" begin
    struct MyUnitRange{T} <: AbstractUnitRange{T}
        range::UnitRange{T}
    end
    Base.first(r::MyUnitRange) = first(r.range)
    Base.last(r::MyUnitRange) = last(r.range)
    Base.size(r::MyUnitRange) = size(r.range)
    Base.length(r::MyUnitRange) = length(r.range)
    Base.getindex(r::MyUnitRange, i::Int) = getindex(r.range, i)
    @test promote(MyUnitRange(2:3), Base.OneTo(3)) == (2:3, 1:3)
    @test promote(MyUnitRange(UnitRange(3.0, 4.0)), Base.OneTo(3)) == (3.0:4.0, 1.0:3.0)
end

@testset "StepRangeLen indexing with implicit conversion (#61580) " begin
    # testing direct path where the result type of range arithmetic
    # will implicitly convert to element type.
    struct Num61580
        x::Float64
        global _mknum(x::Float64) = new(x)
    end
    Base.convert(::Type{Num61580}, x::Real) = _mknum(Float64(x))
    r1 = StepRangeLen{Num61580,Float64,Float64,Int64}(0.0, 1.0, 5, 1)
    @test r1[1] === convert(Num61580, 0.0)

    # a more concrete example where the result of range arithmetic
    # is already of the element type.
    r2 = range(Time(0), step = Hour(9), length = 3)
    @test r2[begin:end] == [Time(0), Time(9), Time(18)]  # can be indexed
end

@testset "ranges of floats that span more than the type of an integer step" begin
    s = 1 << (8sizeof(Int) - 4) # 20 of these steps don't fit in a `UInt`
    @testset "$(typeof(x)), $(repr(st))" for x in (0.5f0, 0.5, big(0.5), 0.5f0im, 0.5im, big(0.5)*im, pi),
                                          st in (s, -s, unsigned(s), s*im)
        r = StepRangeLen(x, st, 20)
        T = eltype(r)
        v = T[x + i*T(st) for i in 0:19]
        @test r.step === st
        @test isequal(@inferred(r[20]), v[20])
        @test collect(r) == v
        @test collect(reverse(r)) == reverse(v)
        @test all(r[3:20] .≈ v[3:20])
        @test r[20:-1:1] == v[20:-1:1]
        @test sum(r) ≈ sum(v)
        r = StepRangeLen(x, st, UInt(20))
        @test collect(r) == v
        @test collect(reverse(r)) == reverse(v)

        x isa Union{BigFloat, Complex} && !(st isa Complex) || continue
        r = range(x; step=st, length=20)
        @test eltype(r) === T
        @test collect(r) == v
        r = range(; stop=x, step=st, length=20)
        @test eltype(r) === T
        @test collect(r) == T[x - i*T(st) for i in 19:-1:0]
    end

    # an unsigned step
    @test StepRangeLen(0.5, 0x01, 3, 2) == [-0.5, 0.5, 1.5]
    @test StepRangeLen(0.5, UInt(1), 3, 2) == [-0.5, 0.5, 1.5]
    for x in (0.5, big(0.5), 0.5im), st in (typemax(UInt), Complex(typemax(UInt), UInt(1)))
        @test StepRangeLen(x, st, 4, 2) ≈ [x + i*big(st) for i in -1:2]
    end
    for S in (UInt8, UInt, UInt128), x in (Float16(0.5), 0.5f0, 0.5, big(0.5), 0.5im)
        @test StepRangeLen(x, S(2), 3)[3:-1:1] == [x + 4, x + 2, x]
    end
    # `Float16` can't represent the step
    @test StepRangeLen(Float16(0.5), 10^5, 2) == Float16[0.5, Inf]
    @test StepRangeLen(Float16(-60000), 10^5, 2) == Float16[-60000, 40000]
    # the elements are rounded only once
    for T in (Float16, Float32, ComplexF32), x in (1, 0.5, T(0.5), big(0.5))
        st = T === Float16 ? 1 : 2^20 + 1
        r = StepRangeLen{T}(x, st, 5000)
        v = T[Float64(real(x)) + i*Float64(st) for i in 0:4999]
        @test collect(r) == v
        @test r[4000:4000] == v[4000:4000]
        x isa Int || @test typeof(r[2:3]) === typeof(r)
    end
    # a slice still stores a reference that is as wide as the step
    @test StepRangeLen{Float32}(0.5f0, 0.1, 5)[2:3].ref === 0.5f0 + 0.1
end

@testset "StepRange(::StepRangeLen)" begin
    ind = StepRangeLen(2, -1, 2)
    @test StepRange(ind) == ind
    @test StepRange(ind) isa StepRange{eltype(ind), typeof(step(ind))}
    @test StepRange{Int8}(ind) == ind
    @test StepRange{Int8}(ind) isa StepRange{Int8}
    @test StepRange{Int8,Int8}(ind) == ind
    @test StepRange{Int8,Int8}(ind) isa StepRange{Int8,Int8}

    r = StepRangeLen(3, 0, 4)
    @test_throws "step cannot be zero" StepRange(r)

    r = StepRangeLen(Date(2020,1,1), Day(1), 4)
    @test StepRange(r) == r
    @test StepRange(r) isa StepRange{Date,Day}
end

@testset "cmp of integer ranges whose length overflows" begin
    lo, hi = typemin(Int), typemax(Int)
    # In lexicographic order
    ranges = AbstractRange[
        1:0,
        lo:lo,
        lo:0,
        lo:hi,
        lo:2:0,
        lo:2:hi,
        0:0,
        0:-1:lo,
        0:5,
        0:1:6,
        0:hi,
        0:2:4,
        0:2:hi,
        5:5,
        5:-1:lo,
        hi:hi,
        hi:-1:5,
        hi:-1:0,
        hi:-1:lo,
        Base.IdentityUnitRange(2:3),
        Base.IdentityUnitRange(2:hi),
    ]
    for (i, a) in pairs(ranges), (j, b) in pairs(ranges)
        @test cmp(a, b) == cmp(i, j)
    end
    @test sort([0:hi, 0:5]) == [0:5, 0:hi]
    @test cmp(UInt(0):typemax(UInt), UInt(0):UInt(5)) == 1
    @test cmp(Int128(0):typemax(Int128), 0:5) == 1
end

const EXAMPLE_RANGES = AbstractRange[
    1:10,
    1:5,
    1:0,
    1:1,
    3:2,
    3:0,
    10:-1:1,
    1:2:10,
    10:-2:1,
    LinRange(1.0, 10.0, 10),
    LinRange(10.0, 1.0, 10),
    1e10:1.99:(1e10 + 2),
    1e10:(1.99+eps()):(1e10 + 2),
    StepRangeLen(1, 2, 5),
    StepRangeLen(10, -2, 5),
    UInt8(1):UInt8(10),
    UInt8(10):-UInt8(1):UInt8(1),
    'a':'z',
    LinRange(0.3376448676263234, 1.509664528429199, 3),
    range(0.3376448676263234, step=0.5860098304014378, length=3),
    # Some of these share the first and the last element, but not those in between
    0:0.1:0.30000000000000004,
    range(0, 0.30000000000000004, length=4),
    0:0.1:0.5000000000000001,
    LinRange(0.0, 0.8, 5),
    LinRange(0.0, 1.0, 6),
    StepRange{Date,Period}(Date(2019, 1, 1), Month(1), Date(2019, 4, 1)),
    StepRange{Date,Period}(Date(2019, 1, 1), Day(30), Date(2019, 4, 1)),
    # `==` and `isequal` disagree about the first elements
    StepRangeLen(NaN, 1.0, 3),
    StepRangeLen(NaN, 1.0, 4),
    UnitRange(-0.0, 2.0),
    UnitRange(0.0, 2.0),
]

@testset "cmp(::AbstractRange, ::AbstractRange)" begin
    for a in EXAMPLE_RANGES, b in EXAMPLE_RANGES
        @test try cmp(a, b) catch e; e end == try cmp(collect(a), collect(b)) catch e; e end
    end

    # Too long to compare all elements
    n = Int64(10)^15
    @test cmp(1:n, 1:n) == 0
    @test cmp(1:n, 1:n+1) == -1
    @test cmp(n:-2:1, n:-2:3) == 1
    @test cmp(1:2:n, 1:3:n) == -1
end
