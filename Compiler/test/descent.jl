# This file is a part of Julia. License is MIT: https://julialang.org/license

# Which checks of loop tokens are shown never to throw, and deleted (Compiler/src/ssair/descent.jl)

using Test
using Base: @decreasing
using Random: Xoshiro

include("setup_Compiler.jl")
include("irutils.jl")

using .Compiler: SumOrder, LinearSum, sum_add, sum_shift, is_refuted, compare_sums, IS_SMALLER, IS_ORDERED, NOT_KNOWN

const FuelError = Core.FuelError
descents(f, T) = (ir = only(Base.code_ircode(f, T))[1]; count(iscall((ir, Core.check_descent)), ir.stmts.stmt))

# All checks are gone, and nothing says that there were any
function is_clean(@nospecialize(f), @nospecialize(T); nothrow=true)
    effects = Base.infer_effects(f, T)
    exct = Base.infer_exception_type(f, T)
    return descents(f, T) == 0 && Compiler.is_terminates(effects) &&
        (nothrow ? Compiler.is_nothrow(effects) && exct === Union{} : exct === Any || !(FuelError <: exct))
end
# The check stays, and for these arguments it is needed
function is_needed(@nospecialize(f), args...)
    T = Base.typesof(args...)
    effects = Base.infer_effects(f, T)
    descents(f, T) > 0 && !Compiler.is_nothrow(effects) && Compiler.is_terminates(effects) || return false
    return try
        Base.inferencebarrier(f)(args...)
        false
    catch e
        e isa FuelError || rethrow()
        true
    end
end

const INTS = Base.BitInteger_types

@testset "while" begin
    for T in INTS
        @test is_clean((i, n) -> (@decreasing n - i while i < n; i += one(i); end; i), Tuple{T,T})
        @test is_clean((i, n) -> (@decreasing n - i while i != n; i += one(i); end; i), Tuple{T,T})
        @test is_clean(i -> (n = typemax(i) - one(i); @decreasing n - i while i <= n; i += one(i); end; i), Tuple{T})
        @test is_clean(n -> (@decreasing n while n > zero(n); n -= one(n); end; n), Tuple{T})
        @test is_clean(n -> (@decreasing n while n != zero(n); n -= one(n); end; n), Tuple{T})
        @test is_clean(n -> (@decreasing n while n != zero(n); n >>>= 1; end; n), Tuple{T})
        @test is_clean(n -> (@decreasing n while n > zero(n); n = n ÷ oftype(n, 10); end; n), Tuple{T})
        @test is_clean(n -> (@decreasing n while n != zero(n); n &= n - one(n); end; n), Tuple{T})
        @test is_clean((a, b) -> (@decreasing b while b > zero(b); a, b = b, a % b; end; a), Tuple{T,T}; nothrow=false)
        @test is_clean(Tuple{T,T}) do a, b
            @decreasing (a, b) while a > zero(a)
                if b > zero(b)
                    b -= one(b)
                else
                    a -= one(a)
                    b = oftype(b, 7)
                end
            end
            return a
        end
        @test is_clean(Tuple{T,T,Bool}) do lo, hi, c # bisection
            @decreasing hi - lo while lo < hi
                mid = lo + ((hi - lo) >>> 1)
                c = !c
                if c
                    lo = mid + one(lo)
                else
                    hi = mid
                end
            end
            return lo
        end
        # a literal, for which narrow numbers are extended
        @test is_clean(n -> (@decreasing n while n > 0; n >>= 1; end; n), Tuple{T})
        @test is_clean(n -> (@decreasing n while n > 0; n -= one(n); end; n), Tuple{T})
        @test is_clean((n, k) -> (@decreasing n - k while k < 100 && k < n; k += one(k); end; n), Tuple{T,T})
        T <: Signed && @test is_needed(n -> (@decreasing n while n > -5; n -= one(n); end; n), T(3))
        # without a state
        @test is_clean((i, n) -> (@decreasing while i < n; i += one(i); end; i), Tuple{T,T})
        @test is_clean(i -> (@decreasing while i > 0; i -= one(i); end; i), Tuple{T})
        # these go around, or do not go down
        a, z, o = T(0), typemax(T), T(1)
        @test is_needed((i, n) -> (@decreasing n - i while i <= n; i += one(i); end; i), z - T(2), z)
        @test is_needed((i, n) -> (@decreasing n - i while i < n; i += oftype(i, 2); end; i), z - T(3), z)
        @test is_needed(n -> (@decreasing n while n != zero(n); n -= oftype(n, 2); end; n), T(5))
        @test is_needed((n, k) -> (@decreasing n while n > zero(n); n -= k; end; n), T(5), T(0))
        T <: Signed && @test is_needed(n -> (@decreasing n while n != zero(n); n >>= 1; end; n), T(-1))
        T <: Signed && @test is_needed((a, b) -> (@decreasing b while b != zero(b); a, b = b, a % b; end; a), T(-3), T(7))
    end
    @test is_clean(n -> (i = 0; @decreasing n - i while i <= n; i += 1; end; i), Tuple{Int32})
    @test is_needed((i, n) -> (@decreasing n - i while i <= n; i += Int32(1); end; i), typemax(Int32) - Int32(1), 2^40)
    # one way through the loop does nothing
    @test is_needed((n, m) -> (@decreasing n while n > 0; m == 3 ? (n -= 1) : (m = 3); end; n), 5, 4)
    # the bound moves
    @test is_needed(n -> (i = 0; @decreasing (n - i, i) while i < n; i += 1; n += 1; end; i), 5)
    # by 2, and 2 divides it, but not on all ways
    @test is_needed(Int8(4), Int8(1)) do a, b
        j = Int8(0)
        @decreasing (a, j) while a > Int8(0)
            if j != Int8(0) && b == Int8(1)
                j -= Int8(2)
            else
                a -= Int8(1)
                j = a
            end
        end
        return a
    end
    # a state that there is in some rounds only: `flag` stays the same, or does not
    @test descents((flag, n) -> (@decreasing (flag ? n : nothing) while n > 0; n = flag ? n - 1 : n >> 1; end; n), Tuple{Bool,Int}) == 0
    changes(flag, n) = (@decreasing (flag ? n : nothing) while n != 0; n = flag ? n - 1 : 5; flag = !flag; end; n)
    @test descents(changes, Tuple{Bool,Int}) == 1
    @test_throws FuelError(5, 5) changes(true, 5)
    @test is_needed((flag, n, m) -> (@decreasing (flag ? n : m) while n > 0; n -= 1; m -= 1; flag = !flag; end; n), true, 5, 9)
    # two loops over one variable
    @test is_clean(Tuple{Int,Memory{Bool}}; nothrow=false) do n, v
        i = 1
        @decreasing n - i while i < n
            @decreasing n - i while i < n
                v[i] && break
                i += 1
            end
            i < n || break
            i += 1
        end
        return i
    end
    # the state is in an object, and the same number in a variable
    @test is_clean(a -> (k = a; s = (a, 0); @decreasing s[1] while k != 0; k -= 1; s = (k, 0); end; s), Tuple{Int})
    # these look like that, but the numbers are not the same
    @test is_needed((a, b) -> (l = b; s = (a, l); @decreasing s[1] while l != 0; l -= 1; s = (s[1], l); end; s), 3, 5)
    @test is_needed(z -> (k = z[2]; s = (z[1], 0); @decreasing s[1] while k != 0; k -= 1; s = (k, 0); end; s), (3, 10))
    @test is_needed((n, m, k) -> (i = 0; @decreasing n * m - i while i < n * k; i += 1; end; i), 1, 2, 5)
    @test is_needed(3, 100, 4) do a, b, n
        s = (a, 0)
        k, l, j = a, b, n
        @decreasing (s[1], j) while k != 0 && j != 0
            if isodd(j)
                k -= 1
                s = (k, 0)
                j += 1
            else
                k = l # `s[1]` stays
                l += 2
                j -= 1
            end
        end
        return s
    end
    # right, but not recognized
    @test descents((i, v) -> (@decreasing length(v) - i while i < length(v); push!(v, 1); i += 1; end; i), Tuple{Int,Vector{Int}}) == 1
end

@testset "try" begin
    @noinline fails(i) = i == 7 && error()
    f3(i, n) = (@decreasing n - i while i < n; try; fails(i); catch; end; i += 1; end; i)
    f4(i, n) = (@decreasing n - i while i < n; try; fails(i); i += 1; catch; end; end; i)
    @test is_clean(f3, Tuple{Int,Int}) && f3(5, 9) == 9
    @test is_needed(f4, 5, 9)
end

# The arithmetic alone: what is claimed about random facts, against all values of the atoms
@testset "arithmetic" begin
    value(s::LinearSum, x) = (r = s.constant; for (atom, coef) in s.terms; r += coef * x[atom]; end; r & s.mask)
    function random_sum(rng, natoms, mask)
        s = LinearSum(rand(rng, UInt128(0):mask), mask)
        for _ in 1:rand(rng, 0:2)
            s = sum_add(s, LinearSum(rand(rng, 1:natoms), mask), rand(rng, (UInt128(1), mask, UInt128(2), rand(rng, UInt128(0):mask))))
        end
        return LinearSum(s.terms, rand(rng, (s.constant, UInt128(0), UInt128(1), mask)), mask)
    end
    ir = only(Base.code_ircode(() -> 1, ()))[1]
    domtree = Compiler.construct_domtree(ir)
    rng = Xoshiro(1)
    nrefuted = nsmaller = nwrong = 0
    for _ in 1:3000
        mask = (UInt128(1) << rand(rng, 3:4)) - UInt128(1)
        natoms = rand(rng, 1:2)
        facts = SumOrder[SumOrder(random_sum(rng, natoms, mask), random_sum(rng, natoms, mask)) for _ in 1:rand(rng, 1:4)]
        b = random_sum(rng, natoms, mask)
        a = rand(rng, Bool) ? sum_shift(b, mask - rand(rng, UInt128(0):UInt128(3))) : random_sum(rng, natoms, mask)
        refuted = is_refuted(Vector{SumOrder}[facts])
        A = Compiler.Descent(ir, domtree)
        append!(A.facts, facts)
        for i in 1:natoms
            push!(A.atoms, Compiler.DescentAtom(:unknown, Any[], i))
        end
        order = compare_sums(A, a, b)
        for x in Iterators.product(ntuple(_ -> UInt128(0):mask, natoms)...)
            all(f -> value(f.low, x) <= value(f.high, x), facts) || continue
            refuted && (nwrong += 1)
            order == IS_SMALLER && value(a, x) >= value(b, x) && (nwrong += 1)
            order == IS_ORDERED && value(a, x) > value(b, x) && (nwrong += 1)
        end
        nrefuted += refuted
        nsmaller += !refuted && order == IS_SMALLER
    end
    @test nwrong == 0
    @test nrefuted > 300 && nsmaller > 100
end
