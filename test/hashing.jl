# This file is a part of Julia. License is MIT: https://julialang.org/license

using Random, LinearAlgebra
isdefined(Main, :OffsetArrays) || @eval Main include("testhelpers/OffsetArrays.jl")
using .Main.OffsetArrays

types = Any[
    Bool,
    Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Float32, Float64,
    Rational{Int8}, Rational{UInt8}, Rational{Int16}, Rational{UInt16},
    Rational{Int32}, Rational{UInt32}, Rational{Int64}, Rational{UInt64},
    BigFloat, BigInt, Rational{BigInt}
]
vals = vcat(
    typemin(Int64),
    -Int64(maxintfloat(Float64)) .+ Int64[-4:1;],
    typemin(Int32),
    -Integer(maxintfloat(Float32)) .+ (-4:1),
    -2:2,
    Integer(maxintfloat(Float32)) .+ (-1:4),
    typemax(Int32),
    Int64(maxintfloat(Float64)) .+ Int64[-1:4;],
    typemax(Int64),
)

function coerce(T::Type, x)
    if T<:Rational
        convert(T, coerce(typeof(numerator(zero(T))), x))
    elseif !(T<:Integer)
        convert(T, x)
    else
        x % T
    end
end

for T = types[2:end], x = vals
    a = coerce(T, x)
    @test hash(a, zero(UInt)) == invoke(hash, Tuple{Real, UInt}, a, zero(UInt))
    @test hash(a, one(UInt)) == invoke(hash, Tuple{Real, UInt}, a, one(UInt))
    @test hash(a) == hash(complex(a))
end

let collides = 0
    for T = types, S = types, x = vals
        a = coerce(T, x)
        b = coerce(S, x)
        eq = hash(a) == hash(b)
        #println("$(typeof(a)) $a")
        #println("$(typeof(b)) $b")
        if isequal(a, b)
            @test eq
        else
            collides += eq
        end
    end
    @test collides <= 516
end
@test hash(0.0) != hash(-0.0)
@test hash(NaN16, zero(UInt)) == hash(NaN32, zero(UInt))

# issue #8619
@test hash(nextfloat(2.0^63)) == hash(UInt64(nextfloat(2.0^63)))
@test hash(prevfloat(2.0^64)) == hash(UInt64(prevfloat(2.0^64)))

# issue #48744
@test hash(typemin(Int)//1) === hash(big(typemin(Int)//1))

# issue #9264
@test hash(1//6,zero(UInt)) == invoke(hash, Tuple{Real, UInt}, 1//6, zero(UInt))
@test hash(1//6) == hash(big(1)//big(6))
@test hash(1//6) == hash(0x01//0x06)

# hashing collections (e.g. issue #6870)
vals = Any[
    [1,2,3,4], [1 3;2 4], Any[1,2,3,4], [1,3,2,4],
    [1.0, 2.0, 3.0, 4.0], BigInt[1, 2, 3, 4],
    [1,0], [true,false], BitArray([true,false]),
    # Irrationals
    Any[1, pi], [1, pi], [pi, pi], Any[pi, pi],
    # Overflow with Int8
    Any[Int8(127), Int8(-128), -383], 127:-255:-383,
    # Loss of precision with Float64
    Any[-Int64(2)^53-1, 0.0, Int64(2)^53+1], [-Int64(2)^53-1, 0, Int64(2)^53+1],
        (-Int64(2)^53-1):Int64(2)^53+1:(Int64(2)^53+1),
    # Some combinations of elements support -, others do not
    [1, 2, "a"], [1, "a", 2], [1, 2, "a", 2], [1, 'a', 2],
    Set([1,2,3,4]),
    Set([1:10;]),                # these lead to different key orders
    Set([7,9,4,10,2,3,5,8,6,1]), #
    Dict(42 => 101, 77 => 93), Dict{Any,Any}(42 => 101, 77 => 93),
    (1,2,3,4), (1.0,2.0,3.0,4.0), (1,3,2,4),
    ("a","b"), (SubString("a",1,1), SubString("b",1,1)),
    join('c':'s'), SubString(join('a':'z'), 3, 19),
    # issue #6900
    Dict(x => x for x in 1:10),
    Dict(7=>7,9=>9,4=>4,10=>10,2=>2,3=>3,8=>8,5=>5,6=>6,1=>1),
    [], [1], [2], [1, 1], [1, 2], [1, 3], [2, 2], [1, 2, 2], [1, 3, 3],
    zeros(2, 2), Matrix(1.0I, 2, 2), fill(1., 2, 2),
    [-0. 0; -0. 0.],
    # issue #16364
    1:4, 1:1:4, 1:-1:0, 1.0:4.0, 1.0:1.0:4.0, range(1, stop=4, length=4),
    # issue #35597, when `LinearIndices` does not begin at 1
    Base.IdentityUnitRange(2:4),
    OffsetArray(1:4, -2),
    OffsetArray([1 3; 2 4], -2, 2),
    OffsetArray(1:4, 0),
    OffsetArray([1 3; 2 4], 0, 0),
    # issue #63659
    Base.IdentityUnitRange(2:20),
    OffsetArray(1:20, typemax(Int) - 20),
    'a':'e', ['a', 'b', 'c', 'd', 'e'],
    # check that hash is still consistent with heterogeneous arrays for which - is defined
    # for some pairs and not others
    ["a", "b", 1, 2], ["a", 1, 2], ["a", "b", 2, 2], ["a", "a", 1, 2], ["a", "b", 2, 3]
]

for (i, a) in enumerate(vals), b in vals[i:end]
    @test isequal(a,b) == (hash(a)==hash(b))
end

for a in vals
    a isa AbstractArray || continue
    aa  = copyto!(Array{eltype(a)}(undef, size(a)), a)
    aaa = copyto!(Array{Any}(undef, size(a)), a)
    if keys(a) == keys(aa)
        @test hash(a) == hash(aa) == hash(aaa)
    else
        @test hash(a) == hash(OffsetArray(aa, (first.(axes(a)).-1)...)) == hash(OffsetArray(aaa, (first.(axes(a)).-1)...))
    end
end

vals = Any[
    Int[], Float64[],
    [0], [1], [2],
    # test vectors starting with ranges
    [1, 2], [1, 2, 3], [1, 2, 3, 4], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5, 6],
    [2, 1], [3, 2, 1], [4, 3, 2, 1], [5, 4, 3, 2, 1], [5, 4, 3, 2, 1, 0, -1],
    # test vectors starting with ranges which trigger overflow with Int8
    [124, 125, 126, 127], [124, 125, 126, 127, -128], [-128, 127, -128],
    # test vectors including ranges
    [2, 1, 2, 3], [2, 3, 2, 1], [2, 1, 2, 3, 2], [2, 3, 2, 1, 2],
    # test various sparsity patterns
    [0, 0], [0, 0, 0], [0, 1], [1, 0],
    [0, 0, 1], [0, 1, 0], [1, 0, 0], [0, 1, 2],
    [0 0; 0 0], [1 0; 0 0], [0 1; 0 0], [0 0; 1 0], [0 0; 0 1],
    [5 1; 0 0], [1 1; 0 1], [0 2; 3 0], [0 2; 4 6], [4 0; 0 1],
    [0 0 0; 0 0 0], [1 0 0; 0 0 1], [0 0 2; 3 0 0], [0 0 7; 6 1 2],
    [4 0 0; 3 0 1], [0 2 4; 6 0 0],
]

for a in vals
    b = Array(a)
    @test hash(convert(Array{Any}, a)) == hash(b)
    @test hash(convert(Array{supertype(eltype(a))}, a)) == hash(b)
    @test hash(convert(Array{Float64}, a)) == hash(b)
    if !any(x -> isequal(x, -0.0), a)
        @test hash(convert(Array{Int}, a)) == hash(b)
        if all(x -> typemin(Int8) <= x <= typemax(Int8), a)
            @test hash(convert(Array{Int8}, a)) == hash(b)
        end
    end
end

# Test that overflow does not give inconsistent hashes with heterogeneous arrays
@test hash(Any[Int8(1), Int8(2), 255]) == hash([1, 2, 255])
@test hash(Any[Int8(127), Int8(-128), 129, 130]) ==
    hash([127, -128, 129, 130]) != hash([127,  128, 129, 130])

vals = Any[
    0.0:0.1:0.3, 0.3:-0.1:0.0,
    0:-1:1, 0.0:-1.0:1.0, 0.0:1.1:10.0, -4:10,
    'a':'e', 'b':'a',
    range(1, stop=1, length=1), range(0.3, stop=1.0, length=3),  range(1, stop=1.1, length=20)
]

for a in vals
    @test hash(Array(a)) == hash(a)
end

@test hash(SubString("--hello--",3,7)) == hash("hello")
@testset "hashing aligned String data" begin
    # hash(::String) relies on String data being aligned to sizeof(Int), also in the sysimage
    for s in (Base.libllvm_version_string, String(rand(UInt8, 100_000)),
              String(take!(IOBuffer(rand(UInt8, 100)))))
        @test UInt(pointer(s)) % sizeof(Int) == 0
    end
    for n in 0:200
        s = String(rand(UInt8, n))
        @test UInt(pointer(s)) % sizeof(Int) == 0
        # a SubString at an odd offset is hashed with unaligned loads
        @test hash(s) == hash(SubString("-" * s, 2))
    end
end
@test hash(:(X.x)) == hash(:(X.x))
@test hash(:(X.x)) != hash(:(X.y))

@test hash([1,2]) == hash(view([1,2,3,4],1:2))

let a = QuoteNode(1), b = QuoteNode(1.0)
    @test hash(a) == hash(b)
    @test a != b
end
let a = QuoteNode(:(1 + 2)), b = QuoteNode(:(1 + 2))
    @test hash(a) == hash(b)
    @test a == b
end


let a = Expr(:block, Core.SlotNumber(1)),
    b = Expr(:block, Core.SlotNumber(1)),
    c = Expr(:block, Core.SlotNumber(3))
    @test a == b && hash(a) == hash(b)
    @test a != c && hash(a) != hash(c)
    @test b != c && hash(b) != hash(c)
end

@test hash(Dict(),hash(Set())) != hash(Set(),hash(Dict()))

# issue 15659
for prec in [3, 11, 15, 16, 31, 32, 33, 63, 64, 65, 254, 255, 256, 257, 258, 1023, 1024, 1025],
    v in Any[-0.0, 0, 1, -1, 1//10, 2//10, 3//10, 1//2, pi]
    setprecision(prec) do
        x = convert(BigFloat, v)
        @test precision(x) == prec
        num, pow, den = Base.decompose(x)
        y = num*big(2.0)^pow/den
        @test precision(y) == prec
        @test isequal(x, y)
    end
end

# issue #20744
@test hash(:c, hash(:b, hash(:a))) != hash(:a, hash(:b, hash(:c)))

@testset "one-argument hash agrees with the two-argument method: $(repr(x))" for x in (:a, Symbol(""), "a", 1, [1], Int)
    @test hash(x) === hash(x, Base.HASH_SEED)
    # `WeakRef` only forwards the two-argument method to its value
    @test isequal(WeakRef(x), x)
    @test hash(WeakRef(x)) === hash(x)
    @test haskey(Dict(x => 1), WeakRef(x))
    @test haskey(Dict(WeakRef(x) => 1), x)
end

# issue #5849, objectid of types
@test Vector === (Array{T,1} where T)
@test (Pair{A,B} where A where B) !== (Pair{A,B} where B where A)
let vals_expr = :(Any[Vector, (Array{T,1} where T), 1, 2, Union{Int, String}, Union{String, Int},
                      (Union{String, T} where T), Ref{Ref{T} where T}, (Ref{Ref{T}} where T),
                      (Vector{T} where T<:Real), (Vector{T} where T<:Integer),
                      (Vector{T} where T>:Integer),
                      (Pair{A,B} where A where B), (Pair{A,B} where B where A)])
    vals_a = eval(vals_expr)
    vals_b = eval(vals_expr)
    for (i, a) in enumerate(vals_a), (j, b) in enumerate(vals_b)
        @test i != j || (a === b)
        @test (a === b) == (objectid(a) == objectid(b))
    end
end
let a = TypeVar(:T), b = TypeVar(:T)
    @test UnionAll(a, UnionAll(b, Pair{a,b})) !== UnionAll(b, UnionAll(a, Pair{a,b}))
    @test UnionAll(a, Pair{a,b}) !== UnionAll(b, Pair{b,b})
end

# `===` depends on where the variables are bound, and not on which `TypeVar`s the types share
let T = TypeVar(:T), U = TypeVar(:T), V = TypeVar(:T)
    f(::Type{S}) where {S} = S{Int, String}
    @test f(UnionAll(T, UnionAll(U, Pair{T, U}))) === Pair{Int, String}
    @test f(UnionAll(U, UnionAll(T, Pair{T, U}))) === Pair{String, Int}
    # the variable that is free in one type is bound in the other one
    @test UnionAll(T, Pair{T, U}) !== UnionAll(U, Pair{T, U})
    @test UnionAll(T, Pair{T, U}) === UnionAll(V, Pair{V, U}) !== UnionAll(V, Pair{V, T})

    shared(T, U) = Any[Pair{T, U}, Union{Ref{T}, Pair{T, U}}, Type{Tuple{Int, Vararg{T, U}}},
                       Vector{S} where S<:Pair{T, U}]
    nested(T, U) = Any[
        Any[UnionAll(T, UnionAll(U, S)) for S in shared(T, U)];
        Any[UnionAll(U, UnionAll(T, S)) for S in shared(T, U)];
        UnionAll(T, Tuple{T, UnionAll(U, Pair{T, U})});
        UnionAll(T, Tuple{T, UnionAll(T, Pair{T, T})})] # the inner `T` shadows the outer one
    vals_a = nested(T, U)
    for vals_b in (vals_a, nested(U, T), nested(V, TypeVar(:T)), nested(T, V))
        for (i, a) in enumerate(vals_a), (j, b) in enumerate(vals_b)
            @test (a === b) == (b === a) == (i == j)
            @test (a === b) == (objectid(a) == objectid(b))
        end
    end
end

# issue #26038
let p1 = Ptr{Int8}(1), p2 = Ptr{Int32}(1), p3 = Ptr{Int8}(2)
    @test p1 == p2
    @test !isequal(p1, p2)
    @test p1 != p3
    @test hash(p1) != hash(p2)
    @test hash(p1) != hash(p3)
    @test hash(p1) == hash(Ptr{Int8}(1))

    @test p1 < p3
    @test !(p1 < p2)
    @test isless(p1, p3)
    @test_throws MethodError isless(p1, p2)
end

# PR #40083
@test hash(1:1000) == hash(collect(1:1000))

@testset "test the other core data hashing functions" begin
    @testset "hash_64_32" begin
        vals = vcat(
            typemin(UInt64) .+ UInt64[1:4;],
            typemax(UInt64) .- UInt64[4:-1:0;]
        )

        for a in vals, b in vals
            ha = Base.hash_64_32(a)
            hb = Base.hash_64_32(b)
            @test isequal(a, b) == (ha == hb)
        end
    end

    @testset "hash_32_32" begin
        vals = vcat(
            typemin(UInt32) .+ UInt32[1:4;],
            typemax(UInt32) .- UInt32[4:-1:0;]
        )

        for a in vals, b in vals
            ha = Base.hash_32_32(a)
            hb = Base.hash_32_32(b)
            @test isequal(a, b) == (ha == hb)
        end
    end
end

if Sys.WORD_SIZE >= 64
    @testset "very large string" begin
        N = 2^31+1
        s = String('\0'^N);
        objectid(s)
    end
end

# Issue #49620
let t1 = Tuple{AbstractVector,AbstractVector{<:Integer},UnitRange{<:Integer}},
    t2 = Tuple{AbstractVector,AbstractVector{<:Integer},UnitRange{<:Integer}}
    @test hash(t1) == hash(t2)
    @test length(Set{Type}([t1, t2])) == 1
end

struct AUnionParam{T<:Union{Nothing,Float32,Float64}} end
@test AUnionParam.body.hash == 0
@test Base._jl_type_hash(Type{AUnionParam}) != 0
@test Base._jl_type_hash(Type{AUnionParam{<:Union{Float32,Float64}}}) == 0
@test Type{AUnionParam{<:Union{Nothing,Float32,Float64}}} === Type{AUnionParam}
@test Base._jl_type_hash(Type{AUnionParam.body}) == 0
@test Base._jl_type_hash(Type{Base.Broadcast.Broadcasted}) != 0
# equal types with a lower bound
@test hash(Tuple{Type{>:S}} where S) == hash(Tuple{Type})
@test hash(Type{Type{>:Any}}) == hash(Type{Type{Any}})


@testset "issue 50628" begin
    # test hashing of rationals that equal floats are equal to the float hash
    @test hash(5//2) == hash(big(5)//2) == hash(2.5)
    # test hashing of rational that are integers hash to the integer
    @test hash(Int64(5)^25) == hash(big(5)^25) == hash(Int64(5)^25//1) == hash(big(5)^25//1)
    # test integer/rational that don't fit in Float64 don't hash as Float64
    @test hash(Int64(5)^25) != hash(5.0^25)
    @test hash((Int64(5)//2)^25) == hash(big(5//2)^25)
    # test integer/rational that don't fit in Float64 don't hash as Float64
    @test hash((Int64(5)//2)^25) != hash(2.5^25)
    # test hashing of rational with odd denominator
    @test hash(5//3) == hash(big(5)//3)
end

@testset "`Pair`" begin
    @test (@inferred hash(0 => 1)) === (@inferred hash(false => true))
    @test hash(0 => 1, UInt(0)) != hash(0 => 1, UInt(1))
    let (x, y, z) = (1, 3, 7)
        h = UInt(9)
        @test hash(x => (y => z), h) != hash((x => y) => z, h)
        @test hash(x => ((y => z) => 9), h) != hash(((x => y) => z) => 9, h)
    end
end

@testset "seeds of nested containers don't cancel" begin
    nest(f, x, n) = n == 0 ? x : f(nest(f, x, n - 1))
    for f in (tuple, x -> (a = x,), QuoteNode, fill), x in (1.5, (1, 2)), h in (UInt(0), Base.HASH_SEED)
        @test allunique([hash(nest(f, x, n), h) for n in 0:4])
    end
end

@testset "concrete eval type hash" begin
    @test Core.Compiler.is_foldable_nothrow(Base.infer_effects(hash, Tuple{Type{Int}, UInt}))

    f(h...) = hash(Char, h...);
    src = only(code_typed(f, Tuple{UInt}))[1]
    @test count(stmt -> Meta.isexpr(stmt, :foreigncall), src.code) == 0
end

@testset "hash_bytes consistency" begin
    # Test that hash_bytes(::Array), hash_bytes(Generator(identity, Array)), and hash_bytes(pointer(Array)) return the same values

    for n in 0:1000
        b = rand(UInt8, n)
        a = Base.Generator(identity, b)

        # Test hash_bytes(::Array) vs hash_bytes(pointer(Array))
        hash_array = Base.hash_bytes(b, UInt64(Base.HASH_SEED), Base.HASH_SECRET)
        hash_pointer = Base.hash_bytes(pointer(b), length(b), UInt64(Base.HASH_SEED), Base.HASH_SECRET)
        @test hash_array isa UInt64
        @test hash_array === hash_pointer

        # Test hash_bytes(Generator(identity, Array)) vs hash_bytes(pointer(Array))
        hash_generator = Base.hash_bytes(a, UInt64(Base.HASH_SEED), Base.HASH_SECRET)
        @test hash_generator === hash_pointer
    end
end

@testset "PartialStruct hash consistent with ==" begin
    ps(t, f) = Core.PartialStruct(t, Any[f...])
    @test hash(ps(Tuple{Int,Float64}, (Int, Float64))) ==
          hash(ps(Tuple{Int,Float64}, (Int, Float64)))
    @test hash(ps(Tuple{Int,Float64}, (Int, Float64))) !=
          hash(ps(Tuple{Int,Float64}, (Int, Int)))
end

# hash(::Real) via decompose: a Real that decomposes to an arbitrary num*2^pow/den, covering
# typemin, unsigned, and BigInt numerators, negative denominators, an explicit exponent, and the
# Int64, UInt64, and Float64 boundaries, all of which must hash like the equal built-in value
struct DecomposedReal <: Real
    num::Integer
    pow::Integer
    den::Integer
end
Base.decompose(x::DecomposedReal) = (x.num, x.pow, x.den)
@testset "hash(::Real) via decompose" begin
    D = DecomposedReal
    tm = typemin(Int64)
    tp = typemax(Int64)
    n = big(2)^60 + 1
    for h in (zero(UInt), Base.HASH_SEED, typemax(UInt))
        # typemin operands and the Int64 and UInt64 boundaries
        @test hash(D(tm, 0, 1), h) == hash(tm, h)
        @test hash(D(tm, 0, -1), h) == hash(big(2)^63, h)
        @test hash(D(tm + 1, 0, -1), h) == hash(big(2)^63 - 1, h)
        @test hash(D(tm, 1, -1), h) == hash(big(2)^64, h)
        @test hash(D(1, 0, tm), h) == hash(-2.0^-63, h)
        @test hash(D(tm, 0, tm), h) == hash(1, h)
        @test hash(D(3, 61, -1), h) == hash(-(Int64(3) << 61), h)
        @test hash(D(UInt64(3), 62, 1), h) == hash(UInt64(3) << 62, h)
        @test hash(D(UInt64(3), 62, -1), h) == hash(-(big(3) << 62), h)
        @test hash(D(-(Int128(2)^63 + 1), 0, -1), h) == hash(UInt64(1) << 63 + UInt64(1), h)
        @test hash(D(-(Int128(2)^63 + 1), 0, 1), h) == hash(-(big(2)^63 + 1), h)
        # negative denominators
        @test hash(D(5, 0, -1), h) == hash(-5, h)
        @test hash(D(1, -1, -1), h) == hash(-0.5, h)
        @test hash(D(3, -2000, -1), h) == hash(-3 // big(2)^2000, h)
        @test hash(D(3, 0, -5), h) == hash(-3 // 5, h)
        # unsigned and Bool numerators
        @test hash(D(true, -1, -1), h) == hash(-0.5, h)
        @test hash(D(true, 2003, 1), h) == hash(big(2)^2003, h)
        @test hash(D(true, 0, 7), h) == hash(1 // 7, h)
        @test hash(D(1, 0, true), h) == hash(1, h)
        @test hash(D(UInt64(5), 3, -1), h) == hash(-40, h)
        @test hash(D(UInt64(1), -1, -1), h) == hash(-0.5, h)
        @test hash(D(UInt64(3), 0, -5), h) == hash(-3 // 5, h)
        @test hash(D(UInt64(1) << 63, 0, -1), h) == hash(tm, h)
        @test hash(D(typemax(UInt64), 0, -1), h) == hash(-(big(2)^64 - 1), h)
        # the power may be split between trailing zeros and the explicit exponent
        @test hash(D(12, 5, 7), h) == hash(384 // 7, h)
        @test hash(D(12, 5, 7), h) == hash(D(384, 0, 7), h)
        @test hash(D(n, 2003, 1), h) == hash(n << 2003, h)
        @test hash(D(n << 8, 1995, 1), h) == hash(n << 2003, h)
        # a machine integer numerator must not overflow when shifted into position
        @test hash(D(Int64(2)^60 + 1, 100, 1), h) == hash(big(2)^160 + big(2)^100, h)
        # a wide numerator must not be rounded to Float64 when only den has trailing zeros
        @test hash(D(Int64(2)^60 - 1, 0, Int64(2)^10), h) == hash(D(Int64(2)^60 - 1, -10, 1), h)
        @test hash(D(Int64(2)^60 - 1, 0, Int64(2)^10), h) == hash(big(Int64(2)^60 - 1) // 1024, h)
        @test hash(D(Int64(2)^53 - 1, 0, Int64(2)^10), h) == hash((Int64(2)^53 - 1) / 1024, h)
        # Float64 exponent boundaries
        @test hash(D(1, 1023, 1), h) == hash(2.0^1023, h)
        @test hash(D(1, 1024, 1), h) == hash(big(2)^1024, h)
        @test hash(D(1, -1074, 1), h) == hash(2.0^-1074, h)
        @test hash(D(1, -1075, 1), h) == hash(1 // big(2)^1075, h)
        # pow near typemax/typemin must not overflow when combined with the trailing zeros of num and
        # den or when compared against the Int64 and Float64 bounds
        @test hash(D(1, tp, 4), h) == hash(D(4, tp - 4, 1), h)
        @test hash(D(big(2)^100, tp - 50, 1), h) == hash(D(1, big(tp) + 50, 1), h)
        @test hash(D(4, tp, 1), h) == hash(D(1, big(tp) + 2, 1), h)
        @test hash(D(1, tm, 2), h) == hash(D(1, big(tm) - 1, 1), h)
        # pow of other integer types
        @test hash(D(1, true, 1), h) == hash(2, h)
        @test hash(D(1, Int8(3), 1), h) == hash(8, h)
        @test hash(D(1, UInt8(3), 1), h) == hash(8, h)
        @test hash(D(1, Int128(2)^64 + 3, 1), h) == hash(D(1, big(2)^64 + 3, 1), h)
        @test hash(D(1, typemax(UInt64), 1), h) == hash(D(1, big(2)^64 - 1, 1), h)
        # BigInt operands
        @test hash(D(big(-3), 0, big(-1)), h) == hash(3, h)
        @test hash(D(big(3), -1, big(-1)), h) == hash(-1.5, h)
        @test hash(D(big(3), 0, big(-7)), h) == hash(-3 // 7, h)
        @test hash(D(big(-40), 0, big(7)), h) == hash(-40 // 7, h)
        @test hash(D(big(3), 5, big(7)), h) == hash(96 // 7, h)
        @test hash(D(typemax(Int128), 5, Int128(7)), h) == hash((32*(big(2)^127-1)) // 7, h)
    end
    # a BigInt numerator must not be mutated by hashing
    let x = D(big(3), 5, big(7))
        @test hash(x) == hash(x)
        @test x.num == 3
    end
    # BigFloat carries its sign in the denominator of its decomposition
    @test hash(BigFloat(-0.5)) == hash(-1 // 2)
    @test hash(BigFloat(-3) * BigFloat(2)^-2000) == hash(-3 // big(2)^2000)
    @test hash(BigFloat(3) * BigFloat(2)^2003) == hash(big(3) << 2003)
    @test hash(BigFloat(typemin(Int64))) == hash(typemin(Int64))
end

@testset "allocations for arrays with abstract element types" begin
    f(v) = hash(v, UInt(0))
    # each dynamic call of `hash` allocates its result, but should not allocate its second argument
    for v in (Any[string(i) for i in 1:1000],
              Real[isodd(i) ? i : Float64(i) for i in 1:1000],
              Any[i for i in 1:40, j in 1:25],
              Any[1, "a", 2.0, 'b', 3, "c", 4.0])
        f(v)
        @test (@allocations f(v)) < 1.5 * length(v)
    end
    # these calls are static, but their results are not inferred: don't allocate the second argument
    v = [Some{Any}(i) for i in 1:8]
    f(v)
    @test (@allocations f(v)) < 2.5 * length(v)
end

@testset "type hashes of package images do not depend on the build" begin
    mktempdir() do dir
        write(joinpath(dir, "TypeNameHashProbe.jl"), "module TypeNameHashProbe\nstruct T end\nend\n")
        code = """
            using TypeNameHashProbe
            T = TypeNameHashProbe.T
            cachepath = Base.pkgorigins[Base.PkgId(TypeNameHashProbe)].cachepath
            print(cachepath !== nothing && startswith(cachepath, first(DEPOT_PATH)), " ",
                  (objectid(Base.typename(T)), objectid(T), hash(T), hash(Tuple{T})))
            """
        # Precompile and load in two empty depots, so each image is generated independently.
        function probe()
            depot = mktempdir(dir)
            cmd = `$(Base.julia_cmd()) --startup-file=no --compiled-modules=yes -e $code`
            sep = Sys.iswindows() ? ";" : ":"
            env = ("JULIA_LOAD_PATH" => dir * sep * "@stdlib",
                   "JULIA_DEPOT_PATH" => depot * sep)
            return read(addenv(cmd, env...), String)
        end
        a = probe()
        @test startswith(a, "true ")
        @test a == probe()
    end
end

# Adding an `Int(::Integer)` method does not invalidate hashing an array of unknown dimensions.
# In a new process, so that the methods of the test suite do not interfere.
let script = """
    f(x) = hash(x[]::Array, UInt(0))
    f(Ref{Any}([1 2]))
    ci = Base.method_instance(f, (Base.RefValue{Any},)).cache
    struct MyInt <: Integer end
    Base.Int(::MyInt) = 1
    print(ci.max_world == typemax(UInt))
    """
    @test read(`$(Base.julia_cmd()) --startup-file=no -e $script`, String) == "true"
end
