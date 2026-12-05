# This file is a part of Julia. License is MIT: https://julialang.org/license

using InteractiveUtils: code_llvm
# fast math

@testset "check fast present in LLVM" begin
    for T in (Float16, Float32, Float64, ComplexF32, ComplexF64)
        f(x) = @fastmath x + x + x
        llvm = sprint(code_llvm, f, (T,))
        @test occursin("fast", llvm)

        g(x) = @fastmath x * x * x
        llvm = sprint(code_llvm, g, (T,))
        @test occursin("fast", llvm)
    end

    for T in (Float16, Float32, Float64)
        f(x, y, z) = @fastmath min(x, y, z)
        llvm = sprint(code_llvm, f, (T,T,T))
        @test occursin("fast", llvm)

        g(x, y, z) = @fastmath max(x, y, z)
        llvm = sprint(code_llvm, g, (T,T,T))
        @test occursin("fast", llvm)
    end
end

@testset "check expansions" begin
    # `@fastmath` also marks the code as a region with all fast-math flags,
    # the rewrite itself is unchanged
    expanded(ex) = macroexpand(Main, :(@fastmath $ex)).args[2].args[1].args[2]
    for (ex, res) in ((:(1+2), :(Base.FastMath.add_fast(1,2))),
                      (:+, :(Base.FastMath.add_fast)),
                      (:(min(1)), :(Base.FastMath.min_fast(1))),
                      (:min, :(Base.FastMath.min_fast)),
                      (:(x.min), :(x.min)),
                      (:(sincos(x)), :(Base.FastMath.sincos_fast(x))))
        @test Base.FastMath.make_fastmath(ex) == res
        @test expanded(ex) == res
    end
    @test macroexpand(Main, :(@fastmath 1+2)).args[1] == Expr(:fastmath, UInt32(0x7f))
end
const one32 = one(Float32)
const eps32 = eps(Float32)
const eps32_2 = eps32/2
# Note: Cannot use local functions since these are not yet optimized
fm_ieee_32(x) = x + eps32_2 + eps32_2
fm_fast_32(x) = @fastmath x + eps32_2 + eps32_2
const one64 = one(Float64)
const eps64 = eps(Float64)
const eps64_2 = eps64/2
# Note: Cannot use local functions since these are not yet optimized
fm_ieee_64(x) = x + eps64_2 + eps64_2
fm_fast_64(x) = @fastmath x + eps64_2 + eps64_2
fm_ieee_64_upd(x) = (r=x; r+=eps64_2; r+=eps64_2)
fm_fast_64_upd(x) = @fastmath (r=x; r+=eps64_2; r+=eps64_2)
@testset "basic arithmetic" begin
    @test fm_ieee_32(one32) == one32
    @test (fm_fast_32(one32) == one32 ||
           fm_fast_32(one32) == one32 + eps32 > one32)
    @test fm_ieee_64(one64) == one64
    @test (fm_fast_64(one64) == one64 ||
           fm_fast_64(one64) == one64 + eps64 > one64)
    # check updating operators
    @test fm_ieee_64_upd(one64) == one64
    @test (fm_fast_64_upd(one64) == one64 ||
           fm_fast_64_upd(one64) == one64 + eps64 > one64)

    let epsf = 1.0f0/2^15, one_epsf = 1+epsf
        @test @fastmath(one_epsf * one_epsf - 1) ≈ Float32(65537/1073741824)
    end
    let eps = 1.0/2^30, one_eps = 1+eps
        @test @fastmath(one_eps * one_eps - 1) ≈ 2147483649/1152921504606846976
    end

    for T in (Float32, Float64, BigFloat)
        zero = convert(T, 0)
        one = convert(T, 1) + eps(T)
        two = convert(T, 2) + 1//10
        three = convert(T, 3) + 1//100

        @test @fastmath(+two) ≈ +two
        @test @fastmath(-two) ≈ -two
        @test @fastmath(zero+one+two) ≈ zero+one+two
        @test @fastmath(zero-one-two) ≈ zero-one-two
        @test @fastmath(one*two*three) ≈ one*two*three
        @test @fastmath(one/two/three) ≈ one/two/three
        @test @fastmath(rem(two,three)) ≈ rem(two,three)
        @test @fastmath(mod(two,three)) ≈ mod(two,three)
        @test @fastmath(cmp(two,two)) == cmp(two,two)
        @test @fastmath(cmp(two,three)) == cmp(two,three)
        @test @fastmath(cmp(three,two)) == cmp(three,two)

        for x in (zero, two, convert(T, Inf), convert(T, NaN))
            @test @fastmath(isfinite(x))
            @test !@fastmath(isinf(x))
            @test !@fastmath(isnan(x))
            @test !@fastmath(issubnormal(x))
        end
    end

    for T in (ComplexF32, ComplexF64, Complex{BigFloat})
        zero = convert(T,0)
        one = convert(T,1) + im*eps(real(convert(T,1)))
        two = convert(T,2) + im//10
        three = convert(T,3) + im//100

        @test @fastmath(+two) ≈ +two
        @test @fastmath(-two) ≈ -two
        @test @fastmath(zero+one+two) ≈ zero+one+two
        @test @fastmath(zero-one-two) ≈ zero-one-two
        @test @fastmath(one*two*three) ≈ one*two*three
        @test @fastmath(one/two/three) ≈ one/two/three
        @test @fastmath(three == two) == (three == two)
        @test @fastmath(three != two) == (three != two)
        @test isnan(@fastmath(one/zero))  # must not throw
        @test isnan(@fastmath(-one/zero)) # must not throw
        @test isnan(@fastmath(zero/zero)) # must not throw

        for x in (zero, two, convert(T, Inf), convert(T, NaN))
            @test @fastmath(isfinite(x))
            @test !@fastmath(isinf(x))
            @test !@fastmath(isnan(x))
            @test !@fastmath(issubnormal(x))
        end
    end
end

# math functions

@testset "real arithmetic" begin
    for T in (Float16, Float32, Float64, BigFloat)
        half = 1/convert(T,2)
        third = 1/convert(T,3)

        for f in (:+, :-, :abs, :abs2, :conj, :inv, :sign,
                  :acos, :asin, :asinh, :atan, :atanh, :cbrt, :cos, :cosh,
                  :exp10, :exp2, :exp, :log10, :log1p,
                  :log2, :log, :sin, :sinh, :sqrt, :tan, :tanh,
                  :min, :max)
            @eval begin
                @test @fastmath($f($half)) ≈ $f($half)
                @test @fastmath($f($third)) ≈ $f($third)
            end
        end
        if T != Float16
            for f in (:expm1,)
                @eval begin
                    @test @fastmath($f($half)) ≈ $f($half)
                    @test @fastmath($f($third)) ≈ $f($third)
                end
            end
        end
        for f in (:acosh,)
            @eval begin
                @test @fastmath($f(1+$half)) ≈ $f(1+$half)
                @test @fastmath($f(1+$third)) ≈ $f(1+$third)
            end
        end
        for f in (:sincos,)
            @eval begin
                @test all(@fastmath($f($half)) .≈ $f($half))
                @test all(@fastmath($f($third)) .≈ $f($third))
            end
        end
        for f in (:+, :-, :*, :/, :%, :(==), :!=, :<, :<=, :>, :>=, :^,
                  :atan, :hypot, :max, :min, :log)
            @eval begin
                @test @fastmath($f($half, $third)) ≈ $f($half, $third)
                @test @fastmath($f($third, $half)) ≈ $f($third, $half)
            end
        end

        # issue #64216
        @eval begin
            @test @fastmath(hypot($third)) ≈ hypot($third)
            @test @fastmath(hypot(-$third)) ≈ hypot(-$third)
            @test @fastmath(hypot($half, $third, 1+$half)) ≈ hypot($half, $third, 1+$half)
            @test @fastmath(hypot($half, $third, 1+$half, -$third)) ≈ hypot($half, $third, 1+$half, -$third)
        end

        # issue 31795
        for f in (:min, :max)
            @eval begin
                @test @fastmath($f($half, $third, 1+$half)) ≈ $f($half, $third, 1+$half)
            end
        end

        for f in (:minmax,)
            @eval begin
                @test @fastmath($f($half, $third)[1]) ≈ $f($half, $third)[1]
                @test @fastmath($f($half, $third)[2]) ≈ $f($half, $third)[2]
                @test @fastmath($f($third, $half)[1]) ≈ $f($third, $half)[1]
                @test @fastmath($f($third, $half)[2]) ≈ $f($third, $half)[2]
            end
        end
    end
end
@testset "complex arithmetic" begin
    for T in (ComplexF32, ComplexF64, Complex{BigFloat})
        half = (1+1im)/T(2)
        third = (1-1im)/T(3)

        # some of these functions promote their result to double
        # precision, but we want to check equality at precision T
        rtol = Base.rtoldefault(real(T))

        for f in (:+, :-, :abs, :abs2, :conj, :inv, :sign,
                  :acos, :acosh, :asin, :asinh, :atan, :atanh, :cis, :cos,
                  :cosh, :exp10, :exp2, :exp, :expm1, :log10, :log1p,
                  :log2, :log, :sin, :sinh, :sqrt, :tan, :tanh)
            @eval begin
                @test @fastmath($f($half)) ≈ $f($half) rtol=$rtol
                @test @fastmath($f($third)) ≈ $f($third) rtol=$rtol
            end
        end
        for f in (:+, :-, :*, :/, :(==), :!=, :^, :log)
            @eval begin
                @test @fastmath($f($half, $third)) ≈ $f($half, $third) rtol=$rtol
                @test @fastmath($f($third, $half)) ≈ $f($third, $half) rtol=$rtol
            end
        end
    end
end
@testset "mixed real/complex arithmetic" begin
    for T in (Float32, Float64, BigFloat)
        CT = Complex{T}
        half = 1/T(2)
        third = 1/T(3)
        chalf = (1+1im)/CT(2)
        cthird = (1-1im)/CT(3)

        for f in (:+, :-, :*, :/, :(==), :!=, :^, :log)
            @eval begin
                @test @fastmath($f($chalf, $third)) ≈ $f($chalf, $third)
                @test @fastmath($f($half, $cthird)) ≈ $f($half, $cthird)
                @test @fastmath($f($cthird, $half)) ≈ $f($cthird, $half)
                @test @fastmath($f($third, $chalf)) ≈ $f($third, $chalf)
            end
        end

        @test @fastmath(third^3) ≈ third^3
        @test @fastmath(chalf/third) ≈ chalf/third
        @test @fastmath(chalf^3) ≈ chalf^3
        @test @fastmath(cis(third)) ≈ cis(third)
    end
end

@testset "reductions" begin
    @test @fastmath(maximum([1,2,3])) == 3
    @test @fastmath(minimum([1,2,3])) == 1
    @test @fastmath(maximum(abs2, [1,2,3+0im])) == 9
    @test @fastmath(minimum(sqrt, [1,2,3])) == 1
    @test @fastmath(maximum(Float32[4 5 6; 7 8 9])) == 9.0f0
    @test @fastmath(minimum(Float32[4 5 6; 7 8 9])) == 4.0f0

    @test @fastmath(maximum(Float32[4 5 6; 7 8 9]; dims=1)) == Float32[7.0 8.0 9.0]
    @test @fastmath(minimum(Float32[4 5 6; 7 8 9]; dims=2)) == Float32[4.0; 7.0;;]
    @test @fastmath(maximum(abs, [4+im -5 6-im; -7 8 -9]; dims=1)) == [7.0 8.0 9.0]
    @test @fastmath(minimum(cbrt, [4 -5 6; -7 8 -9]; dims=2)) == cbrt.([-5; -9;;])

    x = randn(3,4,5)
    x1 = sum(x; dims=1)
    x23 = sum(x; dims=(2,3))
    @test @fastmath(maximum!(x1, x)) ≈ maximum(x; dims=1)
    @test x1 ≈ maximum(x; dims=1)
    @test @fastmath(minimum!(x23, x)) ≈ minimum(x; dims=(2,3))
    @test x23 ≈ minimum(x; dims=(2,3))
    @test @fastmath(maximum!(abs, x23, x .+ im)) ≈ maximum(abs, x .+ im; dims=(2,3))
    @test @fastmath(minimum!(abs2, x1, x .+ im)) ≈ minimum(abs2, x .+ im; dims=1)
end

@testset "issue #10544" begin
    a = fill(1.,2,2)
    b = fill(1.,2,2)
    @test @fastmath(a[1] += 2.0) ≈ (b[1] += 2.0)
    @test @fastmath(a[2] -= 2.0) ≈ (b[2] -= 2.0)
    @test @fastmath(a[1,1] *= 2.0) ≈ (b[1,1] *= 2.0)
    @test @fastmath(a[2,2] /= 2.0) ≈ (b[2,2] /= 2.0)
    @test @fastmath(a[1,2] ^= 2.0) ≈ (b[1,2] ^= 2.0)

    # test fallthrough for unsupported ops
    local c = 0
    @test @fastmath(c |= 1) == 1
end

@testset "issue #23218" begin
    a = zeros(1)
    b = [1.0]
    idx = (1,)
    @fastmath a[idx...] += b[idx...]
    @test a == b
end

@testset "literal powers" begin
    @test @fastmath(2^-2) == @fastmath(2.0^-2) == 0.25
    # Issue #53817
    # Note that exponent -2^63 fails testing because of issue #53881
    # Therefore we test with -(2^63-1). For Int == Int32 there is an analogue restriction.
    # See also PR #53860.
    if Int == Int64
        @test @fastmath(2^-9223372036854775807) === 0.0
        @test_throws DomainError @fastmath(2^-9223372036854775809)
        @test @fastmath(1^-9223372036854775807) isa Float64
        @test @fastmath(1^-9223372036854775809) isa Int
    elseif Int == Int32
        @test @fastmath(2^-2147483647) === 0.0
        @test_throws DomainError @fastmath(2^-2147483649)
        @test @fastmath(1^-2147483647) isa Float64
        @test @fastmath(1^-2147483649) isa Int
    end
    @test_throws MethodError @fastmath(^(2))
end
# issue #53857
@testset "fast_pow" begin
    n = Int64(2)^52
    @test @fastmath (1 + 1 / n) ^ n ≈ ℯ
    @test @fastmath (1 + 1 / n) ^ 4503599627370496 ≈ ℯ
end

# Test that x^2 is inlined to fmul for all float types (issue #60639)
@testset "pow_fast inlining for literal powers" begin
    for T in (Float16, Float32, Float64)
        f(x) = @fastmath x^2
        llvm = sprint(code_llvm, f, (T,))
        # Should be inlined to fmul, not call power_by_squaring
        @test occursin("fmul", llvm)
        @test !occursin("power_by_squaring", llvm)
    end
end

# Test correctness of pow_fast for Float32/Float16 with various exponents (issue #60639)
@testset "pow_fast correctness" begin
    for T in (Float16, Float32)
        x = T(2.5)
        # Exponents that fit in Int32
        @test (@fastmath x^2) ≈ x^2
        @test (@fastmath x^10) ≈ x^10
        @test (@fastmath x^(-3)) ≈ x^(-3)
        # Exponents that don't fit in Int32
        big_exp = Int64(2)^40
        @test (@fastmath x^big_exp) ≈ x^big_exp
    end
end

@testset "sincos fall-backs" begin
    struct FloatWrapper
        inner::Float64
    end
    Base.sin(outer::FloatWrapper) = sin(outer.inner)
    Base.cos(outer::FloatWrapper) = cos(outer.inner)
    for zilch in (FloatWrapper(0.0), 0, 0 + 0 * im)
        @test (@fastmath sincos(zilch)) == (0, 1)
    end
end

@testset "non-numeric fallbacks" begin
    @test (@fastmath :(:sin)) == :(:sin)
    @test (@fastmath "a" * "b") == "ab"
    @test (@fastmath "a" ^ 2) == "aa"
end


@testset "exp overflow and underflow" begin
    for T in (Float32,Float64)
        for func in (@fastmath exp2,exp,exp10)
            @test func(T(2000)) == T(Inf)
            @test func(T(-2000)) == T(0)
        end
    end
end

@testset "+= with indexing (#47241)" begin
    i = 0
    x = zeros(2)
    @fastmath x[i += 1] += 1
    @fastmath x[end] += 1
    @test x == [1, 1]
    @test i == 1
end

@testset "@fastmath-related crash (#49907)" begin
    x = @fastmath maximum(Float16[1,2,3]; init = Float16(0))
    @test x == Float16(3)
end

@testset "Test promotion of >=3 arg fastmath" begin
    # Bug caught in https://github.com/JuliaLang/julia/pull/54513#discussion_r1620553369
    x = @fastmath 1. + 1. + 1f0
    @test x == 3.0
end

# fastmath functions that are nothrow should be removable if unused
@testset "fastmath functions are removable if unused" begin
    for T in (Float32, Float64)
        for f in (Base.FastMath.exp_fast, Base.FastMath.exp2_fast, Base.FastMath.exp10_fast,
                  Base.FastMath.expm1_fast, Base.FastMath.abs_fast, Base.FastMath.atan_fast,
                  Base.FastMath.sinh_fast, Base.FastMath.cosh_fast, Base.FastMath.tanh_fast,
                  Base.FastMath.cbrt_fast, Base.FastMath.inv_fast, Base.FastMath.sqrt_fast)
            @test Core.Compiler.is_removable_if_unused(Base.infer_effects(f, (T,)))
        end
    end
end

# Fine-grained fast-math flags (`@fastmath flags expr`) as compiler metadata, inherited by
# methods marked with `Base.@inherit_fastmath`

fmf_llvm(f, types) = sprint(io -> code_llvm(io, f, types; debuginfo=:none, dump_module=false))

# Floating-point operations that inherit the flags of their caller
@inline Base.@inherit_fastmath fadd(x, y) = Core.Intrinsics.add_float(x, y)
@inline Base.@inherit_fastmath fmul(x, y) = Core.Intrinsics.mul_float(x, y)

const negz = Ref(-0.0)
const ca = 1.0 + 2.0^-30
const cz = Ref(-(1.0 + 2.0^-29))
fused = fma(ca, ca, cz[])
unfused = ca * ca + cz[]
@assert fused != unfused

@testset "method metadata" begin
    Base.@inherit_fastmath m1(x) = x
    m4(x) = x
    @test only(methods(m1)).fastmath == 0x1
    @test only(methods(m4)).fastmath == 0x0
    @test only(methods(Base.@inherit_fastmath x -> x)).fastmath == 0x1
    @test only(methods(Base.@inherit_fastmath (x, y) -> x)).fastmath == 0x1
    @test only(methods(Base.@inherit_fastmath function (x) x end)).fastmath == 0x1
    @test only(methods(x -> x)).fastmath == 0x0
    @test_throws LoadError @eval Base.@inherit_fastmath :apply m2(x) = x
end

@testset "IR flags (inlined)" begin
    f(x, y) = @fastmath :nsz fadd(x, y)
    @test occursin("fadd nsz double", fmf_llvm(f, (Float64, Float64)))
    g(x, y, z) = @fastmath (:contract, :nsz) fadd(fmul(x, y), z)
    @test occursin(r"fmul (contract nsz|nsz contract) double", fmf_llvm(g, (Float64, Float64, Float64)))
    h(x, y) = @fastmath x + y
    @test occursin("fadd fast double", fmf_llvm(h, (Float64, Float64)))
    h2(x, y) = @fastmath fadd(x, y)
    @test occursin("fadd fast double", fmf_llvm(h2, (Float64, Float64)))
    # operations directly in the region
    d(x, y) = @fastmath :nsz Core.Intrinsics.add_float(x, y)
    @test occursin("fadd nsz double", fmf_llvm(d, (Float64, Float64)))
    # methods that are not marked do not get the flags
    @inline unmarked(x, y) = fadd(x, y)
    u(x, y) = @fastmath :nsz unmarked(x, y)
    @test !occursin("nsz", fmf_llvm(u, (Float64, Float64)))
    # without flags nothing changes
    q(x, y) = fadd(x, y)
    @test occursin("fadd double", fmf_llvm(q, (Float64, Float64)))
end

@noinline Base.@inherit_fastmath addz(x) = fadd(x, 0.0)
@noinline addz_plain(x) = fadd(x, 0.0)
@noinline Base.@inherit_fastmath mad(x, y, z) = fadd(fmul(x, y), z)
@noinline Base.@inherit_fastmath recz(x, n) = n == 0 ? fadd(x, 0.0) : recz(x, n - 1)
@noinline Base.@inherit_fastmath calls_addz(x) = addz(x)
@noinline Base.@inherit_fastmath local_addz(x) = Core.Intrinsics.add_float(x, 0.0)
@noinline Base.@inherit_fastmath no_addz(x) = @fastmath :disable fadd(x, 0.0)
@noinline Base.@inherit_fastmath no_calls_addz(x) = @fastmath :disable addz(x)

@testset "non-inlined" begin
    c1(x) = @fastmath :nsz addz(x)
    @test signbit(c1(negz[]))
    @test !signbit(addz(negz[]))           # the native version is separate
    c1b(x) = @fastmath :contract addz(x)
    @test !signbit(c1b(negz[]))
    c2(x) = @fastmath :nsz addz_plain(x)   # not marked
    @test !signbit(c2(negz[]))
    c3(x, y, z) = @fastmath :contract mad(x, y, z)
    @test c3(ca, ca, cz[]) == fused
    @test mad(ca, ca, cz[]) == unfused
    # dynamic dispatch drops the flags
    c4(x) = @fastmath :nsz Base.inferencebarrier(addz)(x)
    @test !signbit(c4(negz[]))
    # recursion
    c5(x) = @fastmath :nsz recz(x, 3)
    @test signbit(c5(negz[]))
    @test !signbit(recz(negz[], 3))
    # the inherited flags apply to the method's own operations and are passed on
    c7(x) = @fastmath :nsz calls_addz(x)
    @test signbit(c7(negz[]))
    c9(x) = @fastmath :nsz local_addz(x)
    @test signbit(c9(negz[]))
    @test !signbit(local_addz(negz[]))
    # but not in `@fastmath :disable` regions
    c6(x) = @fastmath :nsz no_addz(x)
    @test !signbit(c6(negz[]))
    c8(x) = @fastmath :nsz no_calls_addz(x)
    @test !signbit(c8(negz[]))
    # plain @fastmath also passes (all) flags to marked methods
    c10(x) = @fastmath addz(x)
    @test signbit(c10(negz[]))
    # function definitions inside the region
    @fastmath :nsz c11(x) = addz(x)
    @test signbit(c11(negz[]))
    c12(xs) = @fastmath :nsz map(x -> addz(x), xs)
    @test signbit(c12([negz[]])[1])
    c13(xs) = @fastmath :nsz [addz(x) for x in xs]
    @test signbit(c13([negz[]])[1])
end

@testset "values" begin
    @test (@fastmath :nsz 1.0 + 2.0) === 3.0
    @test (@fastmath :nsz fadd(1.0, 2.0)) === 3.0
    let x = 1.0
        @fastmath :nsz x += 2.0
        @test x === 3.0
    end
    @test (@fastmath :nsz (1.0 + 2.0im) * (3.0 + 4.0im)) === (1.0 + 2.0im) * (3.0 + 4.0im)
    @test_throws DomainError (@fastmath :nsz sqrt(-1.0))
    @test_throws ArgumentError macroexpand(Main, :(@fastmath :bogus 1.0 + 2.0))
    fl = :nsz
    @test_throws ArgumentError macroexpand(Main, :(@fastmath fl 1.0 + 2.0))
end

# keyword/default arguments: the metadata must reach the method that does the work
@noinline Base.@inherit_fastmath kwaddz(x; y=ca, z=cz[]) = fadd(fmul(x, y), z)
@noinline Base.@inherit_fastmath defaddz(x, y=ca, z=cz[]) = fadd(fmul(x, y), z)
@testset "keyword and default arguments" begin
    @test all(m -> m.fastmath == 0x1, methods(defaddz))
    kwname = only(filter(n -> startswith(string(n), "#kwaddz#"), names(@__MODULE__; all=true)))
    kwbody = only(methods(getfield(@__MODULE__, kwname)))
    @test kwbody.fastmath == 0x1
    k1(x) = @fastmath :contract kwaddz(x)
    @test k1(ca) == fused
    @test kwaddz(ca) == unfused
    d1(x) = @fastmath :contract defaddz(x)
    @test d1(ca) == fused
    @test defaddz(ca) == unfused
end

# redefining a callee after a flagged caller ran must be seen by the caller
@noinline Base.@inherit_fastmath redef(x) = fadd(x, 0.0)
@noinline Base.@inherit_fastmath redef_unused(x) = (x, 1)
r1(x) = @fastmath :nsz redef(x)
r2(x) = @fastmath :nsz redef_unused(x)
@testset "redefinition" begin
    @test signbit(r1(negz[]))
    @test r2(1.0) === (1.0, 1)
    @eval @noinline Base.@inherit_fastmath redef(x) = fmul(x, 2.0)
    @eval @noinline Base.@inherit_fastmath redef_unused(x) = (x, 2)
    @test r1(1.5) === 3.0
    @test r2(1.0) === (1.0, 2)
    @eval @noinline redef(x) = fadd(x, 0.0) # no longer inherits
    @test !signbit(r1(negz[]))
end

# Code for inherited fast-math flags is a separate native CodeInstance
@noinline Base.@inherit_fastmath fpaddz(x) = fadd(x, 0.0)
@noinline Base.@inherit_fastmath fpmad(x, y, z) = fadd(fmul(x, y), z)
let # flagged version first, then the native one
    fl(x) = @fastmath :nsz fpaddz(x)
    @test signbit(fl(negz[]))
    @test !signbit(fpaddz(negz[]))
    @test !signbit(Base.inferencebarrier(fpaddz)(negz[]))
    @test signbit(fl(negz[]))
    mi = only(Base.method_instances(fpaddz, (Float64,), Base.get_world_counter()))
    cis = Core.CodeInstance[]
    ci = mi.cache
    while true
        push!(cis, ci)
        isdefined(ci, :next) || break
        ci = ci.next
    end
    @test all(ci -> ci.owner === nothing, cis)
    @test any(ci -> ci.fpflags == 0x08, cis)
    @test any(ci -> ci.fpflags == 0x00, cis)
    @test !occursin("nsz", fmf_llvm(fpaddz, (Float64,)))
end
let # native version first, then the flagged one
    @test fpmad(ca, ca, cz[]) == unfused
    @test Base.inferencebarrier(fpmad)(ca, ca, cz[]) == unfused
    fl(x, y, z) = @fastmath :contract fpmad(x, y, z)
    @test fl(ca, ca, cz[]) == fused
    @test fpmad(ca, ca, cz[]) == unfused
    @test Base.inferencebarrier(fpmad)(ca, ca, cz[]) == unfused
    @test !occursin("contract", fmf_llvm(fpmad, (Float64, Float64, Float64)))
end

# Flagged code for an interpreter with its own cache owner (uses separate reservation tables)
@noinline Base.@inherit_fastmath fpaddz_owned(x) = fadd(x, 0.0)
fpaddz_owned_caller(x) = @fastmath :nsz fpaddz_owned(x)
let interp = Base.Compiler.NativeInterpreter(; # created after the definitions above, for its world
        inf_params=Base.Compiler.InferenceParams(; cache_owner=:fastmath_test_owner))
    src, rt = only(Base.code_typed_by_type(Tuple{typeof(fpaddz_owned_caller), Float64}; interp))
    @test rt === Float64
    mi = only(Base.method_instances(fpaddz_owned, (Float64,), Base.get_world_counter()))
    ci = mi.cache
    owned = Tuple{Any,UInt8}[]
    while true
        push!(owned, (ci.owner, ci.fpflags))
        isdefined(ci, :next) || break
        ci = ci.next
    end
    @test (:fastmath_test_owner, 0x08) in owned
end

# Querying the fast-math flags of the current code
@noinline Base.@inherit_fastmath fmq_flags() = Base.FastMath.@fastmath_flags()
@noinline Base.@inherit_fastmath fmq_nan_to_zero(x) =
    Base.FastMath.@fastmath_allows(:nnan) ? x : (isnan(x) ? zero(x) : x)
fmq_flags_nsz() = @fastmath :nsz fmq_flags()
fmq_flags_both() = @fastmath (:nsz, :contract) fmq_flags()
fmq_nnan(x) = @fastmath :nnan fmq_nan_to_zero(x)
fmq_nsz(x) = @fastmath :nsz fmq_nan_to_zero(x)
@testset "flag queries" begin
    @test fmq_flags() === UInt32(0)
    @test fmq_flags_nsz() === UInt32(0x08)
    @test fmq_flags_both() === UInt32(0x28)
    @test Base.inferencebarrier(fmq_flags)() === UInt32(0)
    @test (@fastmath :nsz Base.FastMath.@fastmath_flags()) isa UInt32
    @test fmq_nan_to_zero(NaN) === 0.0
    @test fmq_nsz(NaN) === 0.0
    # the non-inlined version for nnan has no NaN check (returning its argument unchanged)
    @test isnan(fmq_nnan(NaN))
    @test fmq_nan_to_zero(NaN) === 0.0
    @test_throws ArgumentError macroexpand(Main, :(Base.FastMath.@fastmath_allows(:bogus)))
end

# A flagged version is only replaced by the plain one when it certainly does not depend on the flags
@inline Base.@inherit_fastmath fmq_inl() = Base.FastMath.@fastmath_flags()
@noinline Base.@inherit_fastmath fmq_outer(x) = fmq_inl() == 0x08 ? x : -x
fmq_outer_nsz(x) = @fastmath :nsz fmq_outer(x)
@noinline plain_query() = Base.FastMath.@fastmath_flags()
@noinline plain_query_local() = @fastmath :nnan Base.FastMath.@fastmath_flags()
plain_query_nsz() = @fastmath :nsz plain_query()
plain_query_local_nsz() = @fastmath :nsz plain_query_local()
@testset "flag queries through callees" begin
    @test fmq_outer_nsz(1.0) === 1.0 # the query is in an inlined callee
    @test fmq_outer(1.0) === -1.0
    # methods that don't opt in never see their caller's flags, only their own regions
    @test plain_query_nsz() === UInt32(0)
    @test plain_query_local_nsz() === UInt32(0x02)
end

# `@fastmath :disable` regions and nesting
nfm1(x) = @fastmath :nsz @fastmath :disable fadd(x, 0.0)
nfm2(x) = @fastmath :disable @fastmath :nsz fadd(x, 0.0)
nfm3(x) = @fastmath :nsz @fastmath () fadd(x, 0.0)
nfm4(x, y, z) = @fastmath :nsz @fastmath :contract (fadd(fmul(x, y), z), fadd(x, 0.0))
nfm5(x) = @fastmath @fastmath :disable x + 0.0
nfm6(x) = @fastmath :disable fadd(x, 0.0)
nfm7() = @fastmath :nsz @fastmath :disable Base.FastMath.@fastmath_flags()
@testset "disabling fast-math regions" begin
    @test !signbit(nfm1(negz[]))
    @test signbit(nfm2(negz[]))            # regions inside add their flags again
    @test signbit(nfm3(negz[]))            # an empty list adds nothing
    r = nfm4(ca, ca, cz[])                 # nested regions combine their flags
    @test r[1] == fused && signbit(nfm4(negz[], 1.0, 0.0)[2])
    @test !signbit(nfm5(negz[]))           # plain `@fastmath` does not rewrite inside it
    @test !occursin("fast", fmf_llvm(nfm5, (Float64,)))
    @test !signbit(nfm6(negz[]))
    @test nfm7() === UInt32(0)
    @test_throws ArgumentError macroexpand(Main, :(@fastmath (:disable, :nsz) x + y))
    @test_throws ArgumentError macroexpand(Main, :(@fastmath (:disable,) x + y))
    @test_throws ArgumentError macroexpand(Main, :(Base.FastMath.@fastmath_allows(:disable)))
end

# Control flow into, out of and within regions. The flags belong to the statements in the region,
# however control gets to them. `cf_code(reg)` defines the test functions with `@fastmath reg`
# regions. Each records whether the operation at some point had `nsz` (`signbit` of `-0.0 + 0.0`).
# For `:disable` the functions inherit `nsz` from their caller, so the results are inverted.
function cf_code(reg)
    quote
        @inline Base.@inherit_fastmath fadd(x, y) = Core.Intrinsics.add_float(x, y)
        @inline Base.@inherit_fastmath nsz(x) = signbit(fadd(x, 0.0))
        Base.@inherit_fastmath function cf_return(x, c)
            @fastmath $reg begin
                c && return nsz(x)
            end
            return nsz(x)
        end
        Base.@inherit_fastmath cf_tail(x) = @fastmath $reg return nsz(x)
        Base.@inherit_fastmath function cf_for(x)
            r = Bool[]
            for i in 1:4
                @fastmath $reg begin
                    i == 2 && continue
                    push!(r, nsz(x))
                    i == 3 && break
                end
                push!(r, nsz(x))
            end
            push!(r, nsz(x))
            return r
        end
        Base.@inherit_fastmath function cf_while(x)
            r = Bool[]
            i = 0
            @fastmath $reg while true
                i += 1
                i == 2 && continue
                push!(r, nsz(x))
                for j in 1:3 # nested loop
                    j == 2 && break
                    push!(r, nsz(x))
                end
                i == 3 && break
            end
            push!(r, nsz(x))
            return r
        end
        Base.@inherit_fastmath function cf_goto(x, c)
            r = Bool[]
            c && @goto inside
            @fastmath $reg begin
                push!(r, nsz(x))
                @label inside
                push!(r, nsz(x))
                c || @goto outside
                push!(r, nsz(x))
            end
            @label outside
            push!(r, nsz(x))
            return r
        end
        Base.@inherit_fastmath function cf_try(x, c)
            r = Bool[]
            try
                @fastmath $reg begin
                    push!(r, nsz(x))
                    c && error()
                    push!(r, nsz(x))
                end
            catch
                push!(r, nsz(x))
            finally
                push!(r, nsz(x))
            end
            @fastmath $reg try
                c && error()
                push!(r, nsz(x))
            catch
                push!(r, nsz(x))
            end
            push!(r, nsz(x))
            return r
        end
        Base.@inherit_fastmath function cf_finally(x, r)
            try
                @fastmath $reg return nsz(x)
            finally
                push!(r, nsz(x))
            end
        end
        Base.@inherit_fastmath function cf_closure(x)
            # `return` in a closure defined in the region returns from the closure
            f = @fastmath $reg () -> (x > 1 && return nsz(x); nsz(x))
            return (f(), nsz(x))
        end
        Base.@inherit_fastmath cf_value(x, c) = (c ? (@fastmath $reg nsz(x)) : nsz(x), nsz(x))
        Base.@inherit_fastmath function cf_lambda(x)
            # anonymous functions that inherit the flags of their call, with and without
            # captured variables
            f = Base.@inherit_fastmath y -> nsz(y)
            g = Base.@inherit_fastmath () -> nsz(x)
            h = Base.@inherit_fastmath (y::Float64) -> begin
                z = y
                return nsz(z)
            end
            return ((@fastmath $reg f(x)), f(x), (@fastmath $reg g()), g(),
                    (@fastmath $reg h(x)), h(x))
        end
    end
end
# Calls `f` with `nsz` (not with splatting, which isn't specialized on the number of arguments)
struct CFFlagged{F}
    f::F
end
(c::CFFlagged)(x) = @fastmath :nsz c.f(x)
(c::CFFlagged)(x, y) = @fastmath :nsz c.f(x, y)
@testset "control flow and regions ($lowering, $reg)" for
        (lowering, lowerer) in (("JuliaLowering", Base.JuliaLowering.core_lowering_hook),
                                ("flisp", Base.fl_lower)),
        reg in (:nsz, :disable)
    m = Module()
    old = Core._lower
    try
        Core._setlowerer!(lowerer)
        Core.eval(m, cf_code(QuoteNode(reg)))
    finally
        Core._setlowerer!(old)
    end
    # the test functions with `nsz` from the caller for `:disable`, and the results to expect
    # inside (`I`) and outside (`O`) of the region
    f(name) = (fn = Base.invokelatest(getglobal, m, name); reg === :disable ? CFFlagged(fn) : fn)
    I, O = reg === :nsz ? (true, false) : (false, true)
    run(name, args...) = Base.invokelatest(f(name), args...)
    @test run(:cf_return, -0.0, true) === I
    @test run(:cf_return, -0.0, false) === O
    @test run(:cf_tail, -0.0) === I
    @test run(:cf_for, -0.0) == [I, O, I, O]
    @test run(:cf_while, -0.0) == [I, I, I, I, O]
    @test run(:cf_goto, -0.0, true) == [I, I, O]
    @test run(:cf_goto, -0.0, false) == [I, I, O]
    @test run(:cf_try, -0.0, true) == [I, O, O, I, O]
    @test run(:cf_try, -0.0, false) == [I, I, O, I, O]
    r = Bool[]
    @test run(:cf_finally, -0.0, r) === I
    @test r == [O]
    @test run(:cf_closure, -0.0) == (I, O)
    @test run(:cf_value, -0.0, true) == (I, O)
    @test run(:cf_value, -0.0, false) == (O, O)
    @test run(:cf_lambda, -0.0) == (I, O, I, O, I, O)
end

# Plain `@fastmath` blocks keep working as ordinary blocks
function cf_plain_goto(c)
    c && @goto inside
    @fastmath begin
        y = 1
        @label inside
        z = 2
    end
    return z
end
function cf_plain_vars(x)
    @fastmath begin
        a = x + 1
    end
    @fastmath :nsz for i in 1:2
        b = i
    end
    @fastmath :nsz c = a + 1
    return (a, c)
end
@testset "plain blocks" begin
    @test cf_plain_goto(true) == 2
    @test cf_plain_goto(false) == 2
    @test cf_plain_vars(1.0) == (2.0, 3.0)
end

# The floating-point methods of Base that inherit the fast-math flags
@noinline Base.@inherit_fastmath base_addz(x) = x + 0.0
@noinline Base.@inherit_fastmath base_mad(x, y, z) = x * y + z
@testset "Base methods" begin
    @test which(+, (Float64, Float64)).fastmath == 0x1
    @test which(+, (Int, Int)).fastmath == 0x0
    f(x, y) = @fastmath :nsz x + y
    @test occursin("fadd nsz double", fmf_llvm(f, (Float64, Float64)))
    g(x, y, z) = @fastmath (:contract, :nsz) x * y + z
    @test occursin(r"fmul (contract nsz|nsz contract) double", fmf_llvm(g, (Float64, Float64, Float64)))
    m(x, y, z) = @fastmath (:contract, :nsz) muladd(x, y, z)
    s = fmf_llvm(m, (ComplexF64, ComplexF64, ComplexF64))
    @test occursin(r"fmul (contract nsz|nsz contract)", s)
    @test !occursin("fast", s) && !occursin("nnan", s)
    # mixed types go through the promotion methods
    p(x) = @fastmath :nsz x + 1
    @test occursin("fadd nsz double", fmf_llvm(p, (Float64,)))
    c1(x) = @fastmath :nsz base_addz(x)
    @test signbit(c1(negz[]))
    @test !signbit(base_addz(negz[]))
    c2(x, y, z) = @fastmath :contract base_mad(x, y, z)
    @test c2(ca, ca, cz[]) == fused
    @test base_mad(ca, ca, cz[]) == unfused
    @test (@fastmath :nsz (1.0 + 2.0im) * (3.0 + 4.0im)) === (1.0 + 2.0im) * (3.0 + 4.0im)
end

# `isnan`, `isinf` and `isfinite` use the flags to assume that there are no NaNs or infinities
Base.@inherit_fastmath fm_preds(x) = (isnan(x), isinf(x), isfinite(x))
@inline unmarked_isnan(x) = isnan(x)
fm_plain_isnan(x) = @fastmath isnan(x)
fm_nnan_isnan(x) = @fastmath :nnan isnan(x)
fm_nnan_unmarked_isnan(x) = @fastmath :nnan unmarked_isnan(x)
@testset "floating-point predicates" begin
    nnan(x) = @fastmath :nnan fm_preds(x)
    ninf(x) = @fastmath :ninf fm_preds(x)
    both(x) = @fastmath (:nnan, :ninf) fm_preds(x)
    for T in (Float16, Float32, Float64)
        for x in (T(1.5), T(-0.0), T(Inf), T(-Inf), T(NaN))
            @test fm_preds(x) === (isnan(x), isinf(x), isfinite(x))
            @test both(x) === (false, false, true)
            isnan(x) || @test nnan(x) === fm_preds(x)
            isinf(x) || @test ninf(x) === fm_preds(x)
        end
        # The answers for the excluded values are not specified, but a NaN is never infinite
        @test !nnan(T(NaN))[1] && !ninf(T(Inf))[2] && !nnan(T(NaN))[2]
        for z in (complex(T(1.5), T(2)), complex(T(NaN), T(1)), complex(T(1), T(Inf)))
            @test fm_preds(z) === (isnan(z), isinf(z), isfinite(z))
            @test both(z) === (false, false, true)
        end
    end
    # plain `@fastmath` (`isnan_fast`) agrees
    @test !fm_plain_isnan(NaN)
    @test !fm_nnan_isnan(NaN)
    @test fm_nnan_unmarked_isnan(NaN)  # methods that don't opt in check as usual
    @test !occursin("fcmp", fmf_llvm(both, (Float64,)))
    # without flags nothing changes
    for pred in (isnan, isinf, isfinite)
        @test Base.Compiler.is_foldable_nothrow(Base.infer_effects(pred, (Float64,)))
    end
end

# The math functions use the flags that exclude NaNs and infinities to skip their checks for
# these, but they still throw for arguments outside of their domain
Base.@inherit_fastmath fm_checks() = Base.@_fastmath_checks()
fm_checks_all() = @fastmath :fast fm_checks()
fm_checks_nsz() = @fastmath :nsz fm_checks()
# The number of statements of the version of `f` for `flags`
fm_ntyped(f, tt, flags) = length(only(Base.code_typed(f, tt; interp=Base.Compiler.NativeInterpreter(;
    inf_params=Base.Compiler.InferenceParams(; fastmath_flags=UInt32(flags))))).first.code)
@testset "math functions" begin
    @test fm_checks_all() === Val(0x00000006)
    @test fm_checks_nsz() === Val(0x00000000)
    for (f, bad, good) in ((sqrt, -2.0, (0.0, 0.25, 2.0, 1e300)),
                           (log, -2.0, (1e-300, 0.25, 1.0, 2.0, 1e300)),
                           (log2, -2.0, (1e-300, 0.25, 1.0, 3.0, 1e300)),
                           (log10, -2.0, (1e-300, 0.25, 1.0, 3.0, 1e300)),
                           (log1p, -2.0, (-0.5, 1e-20, 0.25, 1.0, 1e300)),
                           (acosh, 0.5, (1.0, 1.5, 3.0, 1e10, 1e300)),
                           (atanh, 2.0, (-1.0, -0.7, 0.1, 0.6, 1.0)))
        nnan(x) = @fastmath :nnan f(x)
        ninf(x) = @fastmath :ninf f(x)
        fast(x) = @fastmath :fast f(x)
        for T in (Float16, Float32, Float64)
            @test_throws DomainError nnan(T(bad))
            @test_throws DomainError fast(T(bad))
            for x in good
                x = T(x)
                isfinite(f(x)) || continue
                @test nnan(x) === f(x)
                @test fast(x) === f(x)      # the flags don't change the computation
            end
            @test isnan(ninf(T(NaN)))         # only `nnan` skips the NaN checks
        end
        if isinteger(bad) # the conversion methods pass the flags on
            @test_throws DomainError nnan(Int(bad))
        end
    end
    for T in (Float16, Float32, Float64)
        pw(x, y) = @fastmath :nnan x^y
        fpw(x, y) = @fastmath :fast x^y
        @test_throws DomainError pw(T(-2), T(0.5))
        @test_throws DomainError fpw(T(-2), T(0.5))
        for (x, y) in ((2.0, 0.5), (-2.0, 3.0), (1.5, 2.5), (3.0, -2.5))
            x, y = T(x), T(y)
            @test pw(x, y) === x^y
            @test fpw(x, y) === x^y
        end
    end
    # The versions for the flags drop the checks
    for T in (Float32, Float64)
        for flags in (0x06, 0x04, 0x7f)
            @test fm_ntyped(log, (T,), flags) < fm_ntyped(log, (T,), 0)
            @test fm_ntyped(log1p, (T,), flags) < fm_ntyped(log1p, (T,), 0)
        end
        @test fm_ntyped(acosh, (T,), 0x02) < fm_ntyped(acosh, (T,), 0)
        @test fm_ntyped(^, (T, T), 0x06) < fm_ntyped(^, (T, T), 0)
    end
    # plain `@fastmath` rewrites `log` to `log_fast`, whose fallback doesn't pass the flags on,
    # but calls that it does not rewrite (e.g. qualified names) get all flags
    plain_log(x) = @fastmath log(x)
    @test_throws DomainError plain_log(-1.0)
    plain_qualified_log(x) = @fastmath Base.log(x)
    @test_throws DomainError plain_qualified_log(-1.0)
    @test plain_qualified_log(2.0) === log(2.0)
end
