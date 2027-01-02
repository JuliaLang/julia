# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, LinearAlgebra

# For curmod_*
include("testenv.jl")

isdefined(Main, :MSANHelpers) || @eval Main include("testhelpers/MSANHelpers.jl")
using .Main.MSANHelpers

replstr(x, kv::Pair...) = sprint((io,x) -> show(IOContext(io, :limit => true, :displaysize => (24, 80), kv...), MIME("text/plain"), x), x)
showstr(x, kv::Pair...) = sprint((io,x) -> show(IOContext(io, :limit => true, :displaysize => (24, 80), kv...), x), x)

const IRShow = Base.Compiler.IRShow

@testset "IOContext" begin
    io = IOBuffer()
    ioc = IOContext(io)
    @test ioc.io == io
    @test ioc.dict == Base.ImmutableDict{Symbol, Any}()
    ioc = IOContext(io, :x => 1)
    @test ioc.io == io
    @test ioc.dict == Base.ImmutableDict{Symbol, Any}(:x, 1)
    ioc = IOContext(io, :x => 1, :y => 2)
    @test ioc.io == io
    @test ioc.dict == Base.ImmutableDict(Base.ImmutableDict{Symbol, Any}(:x, 1),
                                         :y => 2)
    @test Base.ImmutableDict((key => ioc[key] for key in keys(ioc))...) == ioc.dict
    # a tuple of pairs is the same as the pairs themselves
    @test IOContext(io, (:x => 1, :y => 2)) === IOContext(io, :x => 1, :y => 2)
    @test IOContext(ioc, (:x => 3,)) === IOContext(ioc, :x => 3)
    @test IOContext(ioc, ()) === ioc
    @test keys(IOBuffer()) isa Base.KeySet
    @test length(keys(IOBuffer())) == 0
end

@test replstr(Array{Any}(undef, 2)) == "2-element Vector{Any}:\n #undef\n #undef"
@test replstr(Array{Any}(undef, 2,2)) == "2×2 Matrix{Any}:\n #undef  #undef\n #undef  #undef"
@test replstr(Array{Any}(undef, 2,2,2)) == "2×2×2 Array{Any, 3}:\n[:, :, 1] =\n #undef  #undef\n #undef  #undef\n\n[:, :, 2] =\n #undef  #undef\n #undef  #undef"
@test replstr([1f10]) == "1-element Vector{Float32}:\n 1.0f10"

# alignment of elided strings
lens = length.(eachline(IOBuffer(replstr([" "^100 10;10 10]))))
@test lens[2] == lens[3]
# alignment of multiline items in arrays
lens = length.(eachline(IOBuffer(replstr([[Array{Pair,0}(undef)] 10;10 10]))))
@test lens[2] == lens[3]

# alignment of items with different 2-arg and `text/plain` show methods (#53480)
module AlignTextPlain
    struct Item; n::Int; end
    Base.show(io::IO, x::Item) = print(io, "Item(", x.n, ")")
    Base.show(io::IO, ::MIME"text/plain", x::Item) = print(io, "no. ", lpad(x.n, 3, '0'))

    struct Num <: Real; x::Float64; end
    Base.show(io::IO, x::Num) = print(io, "Num(", x.x, ")")
    Base.show(io::IO, ::MIME"text/plain", x::Num) = print(io, x.x)

    struct Colored; end
    Base.show(io::IO, x::Colored) = print(io, "Colored()")
    Base.show(io::IO, ::MIME"text/plain", x::Colored) = printstyled(io, "red"; color=:red)

    struct Link; end
    Base.show(io::IO, x::Link) = print(io, "Link()")
    Base.show(io::IO, ::MIME"text/plain", x::Link) =
        print(io, get(io, :color, false) ? "\e]8;;https://julialang.org\e\\link\e]8;;\e\\" : "link")

    mutable struct Multiline; count::Int; end
    Base.show(io::IO, x::Multiline) = print(io, "Multiline()")
    Base.show(io::IO, ::MIME"text/plain", x::Multiline) = (x.count += 1; print(io, "two\nlines"))

    mutable struct Growing; count::Int; end
    Base.show(io::IO, x::Growing) = print(io, "Growing()")
    Base.show(io::IO, ::MIME"text/plain", x::Growing) = print(io, "x"^(x.count += 1))

    struct Wrapper; x::Any; end
    Base.show(io::IO, x::Wrapper) = (print(io, "("); show(io, x.x); print(io, ")"))
    Base.alignment(io::IO, x::Wrapper) = Base.alignment(io, x.x) .+ (2, 0)
end
@testset "alignment of matrix elements with a text/plain show method" begin
    (; Item, Num, Colored, Link, Multiline, Growing, Wrapper) = AlignTextPlain
    @test replstr(Any[Item(22) 4.0 403.52; Item(6) 3.0 403.24; Item(916) 3.0 403.27]) == """
        3×3 Matrix{Any}:
         no. 022  4.0  403.52
         no. 006  3.0  403.24
         no. 916  3.0  403.27"""
    # numbers are aligned at the decimal point
    @test replstr(Any[Num(1.5) 1; 10.25 2; Num(100.125) 3]) == """
        3×2 Matrix{Any}:
           1.5    1
          10.25   2
         100.125  3"""
    # escape sequences have no width
    @test replstr([Colored() 1; 2 3], :color => true) ==
        "2×2 Matrix{Any}:\n  \e[31mred\e[39m  1\n 2     3"
    @test replstr([Link() 1; 2 3], :color => true) ==
        "2×2 Matrix{Any}:\n  \e]8;;https://julialang.org\e\\link\e]8;;\e\\  1\n 2      3"
    # the number of columns that fit depends on the text that is printed
    @test split(replstr(fill(Item(123456), 2, 6)), '\n')[2] == " " * join(fill("no. 123456", 6), "  ")
    # 2-arg show is used for the parts of a pair, so strings aren't elided there
    str = "x"^100
    @test replstr([str => 1, "y" => 2]) == """
        2-element Vector{Pair{String, $Int}}:
         "$str" => 1
         $(" "^99)"y" => 2"""

    # `text/plain` output with several lines isn't printed, and generated only once
    x = Multiline(0)
    @test replstr([x 1; 2 3]) ==
        "2×2 Matrix{Any}:\n  Multiline()  1\n 2             3"
    @test x.count == 1
    # no error if the output changes while the matrix is printed
    @test contains(replstr([Growing(0) 1]), "\n x")
    # methods of `alignment` in packages rely on 2-arg show of the wrapped value
    @test replstr([Wrapper(Item(1)) 1; Wrapper(Item(100)) 2; 10 3]) == """
        3×2 Matrix{Any}:
         (Item(1))    1
         (Item(100))  2
         10           3"""
    # other callers of `alignment` measure 2-arg show
    @test Base.alignment(IOBuffer(), Item(22)) == (0, 8)
end

struct T5589
    names::Vector{String}
end
@test replstr(T5589(Vector{String}(undef, 100))) == "$(curmod_prefix)T5589([#undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef  …  #undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef, #undef])"

@test replstr(Meta.parse("mutable struct X end")) == ":(mutable struct X\n      #= none:1 =#\n  end)"
@test replstr(Meta.parse("struct X end")) == ":(struct X\n      #= none:1 =#\n  end)"
let s = "ccall(:f, Int, (Ptr{Cvoid},), &x)"
    @test replstr(Meta.parse(s)) == ":($s)"
end

# recursive array printing
# issue #10353
let a = Any[]
    push!(a,a)
    show(IOBuffer(), a)
    push!(a,a)
    show(IOBuffer(), a)
end

# expression printing

macro test_repr(x)
    # this is a macro instead of function so we can avoid getting useful backtraces :)
    return :(test_repr($(esc(x))))
end
macro weak_test_repr(x)
    # this is a macro instead of function so we can avoid getting useful backtraces :)
    return :(test_repr($(esc(x)), true))
end
function test_repr(x::String, remove_linenums::Bool = false)
    # Note: We can't just compare x1 and x2 because interpolated
    # strings get converted to string Exprs by the first show().
    # This could produce a few false positives, but until string
    # interpolation works we don't really have a choice.
    #
    # Rectification: comparing x1 and x2 seems to be working
    x1 = Meta.parse(x)
    x2 = eval(Meta.parse(repr(x1)))
    x3 = eval(Meta.parse(repr(x2)))
    if !remove_linenums
        if ! (x1 == x2 == x3)
            error(string(
                "\nrepr test (Rule 2) failed:",
                "\noriginal: ", x,
                "\n\npreparsed: ", x1, "\n", sprint(dump, x1),
                "\n\nparsed: ", x2, "\n", sprint(dump, x2),
                "\n\nreparsed: ", x3, "\n", sprint(dump, x3),
                "\n\n"))
        end
        @test x1 == x2 == x3
    end

    x4 = Base.remove_linenums!(Meta.parse(x))
    x5 = Base.remove_linenums!(eval(Meta.parse(repr(x4))))
    x6 = Base.remove_linenums!(eval(Meta.parse(repr(x5))))
    if ! (x4 == x5 == x6)
        error(string(
            "\nrepr test (Rule 2) without line numbers failed:",
            "\noriginal: ", x,
            "\n\npreparsed: ", x4, "\n", sprint(dump, x4),
            "\n\nparsed: ", x5, "\n", sprint(dump, x5),
            "\n\nreparsed: ", x6, "\n", sprint(dump, x6),
            "\n\n"))
    end
    @test x4 == x5 == x6

    @test Base.remove_linenums!(x1) ==
          Base.remove_linenums!(x2) ==
          Base.remove_linenums!(x3) ==
          x4 == x5 == x6

    if isa(x1, Expr) && remove_linenums
        if Base.remove_linenums!(Meta.parse(string(x1))) != x1
            error(string(
                "\nstring test (Rule 1) failed:",
                "\noriginal: ", x,
                "\n\npreparsed: ", x1, "\n", sprint(dump, x4),
                "\n\nstring(preparsed): ", string(x1),
                "\n\nBase.remove_linenums!(Meta.parse(string(preparsed))): ",
                Base.remove_linenums!(Meta.parse(string(x1))), "\n",
                sprint(dump, Base.remove_linenums!(Meta.parse(string(x1)))),
                "\n\n"))
        end
        @test Base.remove_linenums!(Meta.parse(string(x1))) == x1
    elseif isa(x1, Expr)
        if Meta.parse(string(x1)) != x1
            error(string(
                "\nstring test (Rule 1) failed:",
                "\noriginal: ", x,
                "\n\npreparsed: ", x1, "\n", sprint(dump, x4),
                "\n\nstring(preparsed): ", string(x1),
                "\n\nMeta.parse(string(preparsed)): ",
                Meta.parse(string(x1)), "\n",
                sprint(dump, Meta.parse(string(x1))),
                "\n\n"))
        end
        @test Meta.parse(string(x1)) == x1
    end
end

# primitive types
@test_repr "x"
@test_repr "123"
@test_repr "\"123\""
@test_repr ":()"
@test_repr ":(x, y)"

# basic expressions
@test_repr "x + y"
@test_repr "2e"
@test_repr "2*e1"
@test_repr "2*E1"
@test_repr "2*f1"
@test_repr "0x00*a"
@test_repr "!x"
@test_repr "f(1, 2, 3)"
@test_repr "x = ~y"
@test_repr ":(:x, :y)"
@test_repr ":(:(:(x)))"
@test_repr "-\"\""
@test_repr "-(<=)"
@test_repr "-(1)"
@test_repr "-(-1)"
@test_repr "+(1)"
@test_repr "-(1.5)"
@test_repr "\$x"
@test_repr "\$(\"x\")"

# order of operations
@test_repr "x + y * z"
@test_repr "x * y + z"
@test_repr "x * (y + z)"
@test_repr "!x^y"
@test_repr "!x^(y+z)"
@test_repr "!(x^y+z)"
@test_repr "x^-y"
@test_repr "x^-(y+z)"
@test_repr "x^-f(y+z)"
@test_repr "+(w-x)^-f(y+z)"
@test_repr "w = ((x = y) = z)" # parens aren't necessary, but not wrong
@test_repr "w = ((x, y) = z)" # parens aren't necessary, but not wrong
@test_repr "a & b && c"
@test_repr "a & (b && c)"
@test_repr "a .& b .&& c"
@test_repr "a .&& (b .|| c)"
@test_repr "(a => b) in c"
@test_repr "a => b in c"
@test_repr "*(a..., b)"
@test_repr "+(a, b, c...)"
@test_repr "f((x...)...)"

# precedence tie resolution
@test_repr "(a * b) * (c * d)"
@test_repr "(a / b) / (c / d / e)"
@test_repr "(a == b == c) != (c == d < e)"

# Exponentiation (>= operator_precedence(:^)) and unary operators
@test_repr "(-1)^a"
@test_repr "(-2.1)^-1"
@test_repr "(-0.0)^2"
@test_repr "(-x)^a"
@test_repr "(-a)^-1"
@test_repr "(!x)↑!a"
@test_repr "(!x).a"
@test_repr "(!x)::a"
@test_repr ".-x"
@test_repr "f(.+x, .~y)"
@test_repr "(.-x)^a"
@test_repr ".-(-1)"

# invalid UTF-8 strings
@test_repr "\"\\ud800\""
@test_repr "\"\\udfff\""
@test_repr "\"\\xc0\\xb0\""
@test_repr "\"\\xe0\\xb0\\xb0\""
@test_repr "\"\\xf0\\xb0\\xb0\\xb0\""

# import statements
@test_repr "using A"
@test_repr "using A, B.C, D"
@test_repr "using A: b"
@test_repr "using A: a, x, y.z"
@test_repr "using A.B.C: a, x, y.z"
@test_repr "using ..A: a, x, y.z"
@test_repr "import A"
@test_repr "import A, B.C, D"
@test_repr "import A: b"
@test_repr "import A: a, x, y.z"
@test_repr "import A.B.C: a, x, y.z"
@test_repr "import ..A: a, x, y.z"
@test_repr "import A.B, C.D"
@test_repr "import A as B"
@test_repr "import A.x as y"
@test_repr "import A: x as y"
@test_repr "import A.B: x, y as z"
@test_repr "import A.B: x, y as z, a.b as c, xx"

# keyword args (issue #34023 and #32775)
@test_repr "f(a, b=c)"
@test_repr "f(a, b! = c)"
@test_repr "T{x=1}"
@test_repr "[a=1]"
@test_repr "a[x=1]"
@test_repr "f(; a=1)"
@test_repr "f(b=2; a=1)"
@test_repr "@f(1, y=3)"
@test_repr "n + (x=1)"
@test_repr "(;x=1)"
@test_repr "(x,;x=1)"
@test_repr "(a=1,;x=1)"
@test_repr "(a=1,b=2;x=1,y,:z=>2)"
@test repr(:((a,;b))) == ":((a,; b))"
@test repr(:((a=1,;x=2))) == ":((a = 1,; x = 2))"
@test repr(:((a=1,3;x=2))) == ":((a = 1, 3; x = 2))"
@test repr(:(g(a,; b))) == ":(g(a; b))"
@test repr(:(;)) == ":((;))"
@test repr(:(-(;x))) == ":((-)(; x))"
@test repr(:(+(1, 2;x))) == ":((+)(1, 2; x))"
@test repr(:((+)(b; a = 1))) == ":((+)(b; a = 1))"
@test_repr "(!)(b; a = 1)"
@test_repr "(+)(a = 1)"
@test_repr "(<:)(; a = 1)"
@test_repr "(>:)(b, c; a = 1)"
@test_repr "(&)(b, c; a = 1)"
@test_repr "==(1, 2, atol = 0.1)"

# calls of operators that are not calls without the parentheses
for op in ("<:", ">:", "&", "\$"), args in ("", "a", "a...", "a..., b", "a, b, c", "(a, b)")
    local s = "($op)($args)"
    local ex = Meta.parse(s)
    @test ex.head === :call
    @test string(ex) == s
end
@test string(:(Val{(<:)(a...)})) == "Val{(<:)(a...)}"
@test string(Expr(:call, GlobalRef(Core, :<:), :(a...))) == "(<:)(a...)"
@test_repr "Val{<:(a...)}"
@test_repr "-(a, b, c)"
@test repr(:(1:2...)) == ":(1:2...)"

@test repr(:(1 := 2)) == ":(1 := 2)"
@test repr(:(1 ≔ 2)) == ":(1 ≔ 2)"
@test repr(:(1 ⩴ 2)) == ":(1 ⩴ 2)"
@test repr(:(1 ≕ 2)) == ":(1 ≕ 2)"

@test repr(:(∓ 1)) == ":(∓1)"
@test repr(:(± 1)) == ":(±1)"

for ex in [Expr(:call, :f, Expr(:(=), :x, 1)),
           Expr(:ref, :f, Expr(:(=), :x, 1)),
           Expr(:vect, 1, 2, Expr(:kw, :x, 1)),
           Expr(:kw, :a, :b),
           Expr(:curly, :T, Expr(:kw, :x, 1)),
           Expr(:call, :+, :n, Expr(:kw, :x, 1)),
           :((a=1,; $(Expr(:(=), :x, 2)))),
           :(($(Expr(:(=), :a, 1)),; x = 2)),
           Expr(:tuple, Expr(:parameters)),
           Expr(:call, :*, 0, :x01),
           Expr(:call, :*, 0, :b01),
           Expr(:call, :*, 0, :o01)]
    @test eval(Meta.parse(repr(ex))) == ex
end

@test repr(Expr(:using, :Foo)) == ":(\$(Expr(:using, :Foo)))"
@test repr(Expr(:using, Expr(:(.), ))) == ":(\$(Expr(:using, :(\$(Expr(:.))))))"
@test repr(Expr(:import, :Foo)) == ":(\$(Expr(:import, :Foo)))"
@test repr(Expr(:import, Expr(:(.), ))) == ":(\$(Expr(:import, :(\$(Expr(:.))))))"

@test repr(Expr(:using, Expr(:(.), :A))) == ":(using A)"
@test repr(Expr(:using, Expr(:(.), :A),
                        Expr(:(.), :B))) == ":(using A, B)"
@test repr(Expr(:using, Expr(:(.), :A),
                        Expr(:(.), :B, :C),
                        Expr(:(.), :D))) == ":(using A, B.C, D)"
@test repr(Expr(:using, Expr(:(.), :A, :B),
                        Expr(:(.), :C, :D))) == ":(using A.B, C.D)"
@test repr(Expr(:import, Expr(:(.), :A))) == ":(import A)"
@test repr(Expr(:import, Expr(:(.), :A),
                         Expr(:(.), :B))) == ":(import A, B)"
@test repr(Expr(:import, Expr(:(.), :A),
                         Expr(:(.), :B, :(C)),
                         Expr(:(.), :D))) == ":(import A, B.C, D)"
@test repr(Expr(:import, Expr(:(.), :A, :B),
                         Expr(:(.), :C, :D))) == ":(import A.B, C.D)"

# https://github.com/JuliaLang/julia/issues/49168
@test repr(:(using A: (..))) == ":(using A: (..))"
@test repr(:(using A: (..) as twodots)) == ":(using A: (..) as twodots)"

# range syntax
@test_repr "1:2"
@test_repr "3:4:5"
@test_repr "a : :b"
@test_repr "a : b : :c"
@test_repr "x : :end"
@test_repr "a : (:b).c"
@test_repr "x : :(x + 1)"
@test_repr "a : :b + 1"
@test_repr "a : :b'ᵀ"
@test string(Meta.parse("a : :b")) == "a : :b"
@test string(Meta.parse("a:(:b)[1]")) == "a:(:b)[1]"
struct RangeEndpointShowCounter
    calls::Ref{Int}
end
Base.show(io::IO, x::RangeEndpointShowCounter) = (x.calls[] += 1; print(io, 1))
let calls = Ref(0)
    ex = RangeEndpointShowCounter(calls)
    for _ in 1:12
        ex = Expr(:call, :(:), 0, ex)
    end
    string(ex)
    @test calls[] == 1
end
let ex4 = Expr(:call, :(:), 1, 2, 3, 4),
    ex1 = Expr(:call, :(:), 1)
    @test eval(Meta.parse(repr(ex4))) == ex4
    @test eval(Meta.parse(repr(ex1))) == ex1
end

# Complex

# Meta.parse(repr(:(...))) returns a double-quoted block, so we need to eval twice to unquote it
@test iszero(eval(eval(Meta.parse(repr(:($(1 + 2im) - $(1 + 2im)))))))


# control structures (shamelessly stolen from base/bitarray.jl)
@weak_test_repr """mutable struct BitArray{N} <: AbstractArray{Bool, N}
    # line meta
    chunks::Vector{UInt64}
    # line meta
    len::Int
    # line meta
    dims::NTuple{N,Int}
    # line meta
    function BitArray(undef, dims::Int...)
        # line meta
        if length(dims) != N
            # line meta
            error(\"number of dimensions must be \$N (got \$(length(dims)))\")
        end
        # line meta
        n = 1
        # line meta
        for d in dims
            # line meta
            if d < 0
                # line meta
                error(\"dimension size must be non-negative (got \$d)\")
            end
            # line meta
            n *= d
        end
        # line meta
        nc = num_bit_chunks(n)
        # line meta
        chunks = Vector{UInt64}(undef, nc)
        # line meta
        if nc > 0
            # line meta
            chunks[end] = UInt64(0)
        end
        # line meta
        b = new(chunks, n)
        # line meta
        if N != 1
            # line meta
            b.dims = dims
        end
        # line meta
        return b
    end
end"""

@weak_test_repr """function copy_chunks(dest::Vector{UInt64}, pos_d::Integer, src::Vector{UInt64}, pos_s::Integer, numbits::Integer)
    # line meta
    if numbits == 0
        # line meta
        return
    end
    # line meta
    if dest === src && pos_d > pos_s
        # line meta
        return copy_chunks_rtol(dest, pos_d, pos_s, numbits)
    end
    # line meta
    kd0, ld0 = get_chunks_id(pos_d)
    # line meta
    kd1, ld1 = get_chunks_id(pos_d + numbits - 1)
    # line meta
    ks0, ls0 = get_chunks_id(pos_s)
    # line meta
    ks1, ls1 = get_chunks_id(pos_s + numbits - 1)
    # line meta
    delta_kd = kd1 - kd0
    # line meta
    delta_ks = ks1 - ks0
    # line meta
    u = _msk64
    # line meta
    if delta_kd == 0
        # line meta
        msk_d0 = ~(u << ld0) | (u << ld1 << 1)
    else
        # line meta
        msk_d0 = ~(u << ld0)
        # line meta
        msk_d1 = (u << ld1 << 1)
    end
    # line meta
    if delta_ks == 0
        # line meta
        msk_s0 = (u << ls0) & ~(u << ls1 << 1)
    else
        # line meta
        msk_s0 = (u << ls0)
    end
    # line meta
    chunk_s0 = glue_src_bitchunks(src, ks0, ks1, msk_s0, ls0)
    # line meta
    dest[kd0] = (dest[kd0] & msk_d0) | ((chunk_s0 << ld0) & ~msk_d0)
    # line meta
    if delta_kd == 0
        # line meta
        return
    end
    # line meta
    for i = 1 : kd1 - kd0 - 1
        # line meta
        chunk_s1 = glue_src_bitchunks(src, ks0 + i, ks1, msk_s0, ls0)
        # line meta
        chunk_s = (chunk_s0 >>> (63 - ld0) >>> 1) | (chunk_s1 << ld0)
        # line meta
        dest[kd0 + i] = chunk_s
        # line meta
        chunk_s0 = chunk_s1
    end
    # line meta
    if ks1 >= ks0 + delta_kd
        # line meta
        chunk_s1 = glue_src_bitchunks(src, ks0 + delta_kd, ks1, msk_s0, ls0)
    else
        # line meta
        chunk_s1 = UInt64(0)
    end
    # line meta
    chunk_s = (chunk_s0 >>> (63 - ld0) >>> 1) | (chunk_s1 << ld0)
    # line meta
    dest[kd1] = (dest[kd1] & msk_d1) | (chunk_s & ~msk_d1)
    # line meta
    return
end"""

@weak_test_repr """if a
# line meta
b
end
"""

@weak_test_repr """if a
# line meta
b
elseif c
# line meta
d
end
"""

@weak_test_repr """if a
# line meta
b
elseif c
# line meta
d
else
# line meta
e
end
"""

@weak_test_repr """if a
# line meta
b
elseif c
# line meta
d
elseif e
# line meta
f
end
"""

# issue #56198: a condition that is a block or a quote
@weak_test_repr """if begin
# line meta
a = 1
# line meta
a < b
end
# line meta
c
else
# line meta
d
end
"""

@weak_test_repr """if a
# line meta
b
elseif begin
# line meta
c
# line meta
d
end
# line meta
e
end
"""

@weak_test_repr "while (a; b); c; end"
@weak_test_repr "if begin end; a; end"
@weak_test_repr "if :(a + b); c; end"
@weak_test_repr "while :(a + b); c; end"
# the parser wraps the condition of `elseif` in a block, but a macro may put its own block there
@test string(Expr(:if, :a, :b, Expr(:elseif, Expr(:block, :c, :d), :e))) == """
    if a
        b
    elseif begin
            c
            d
        end
        e
    end"""
@test string(Base.remove_linenums!(:(if a; b; elseif c; d; end))) == """
    if a
        b
    elseif c
        d
    end"""

@weak_test_repr """f(x, y) do z, w
# line meta
a
# line meta
b
end
"""

@weak_test_repr """f(x, y) do z
# line meta
a
# line meta
b
end
"""

# issue #7188
@test sprint(show, :foo) == ":foo"
@test sprint(show, Symbol("foo bar")) == "Symbol(\"foo bar\")"
@test sprint(show, Symbol("foo \"bar")) == "Symbol(\"foo \\\"bar\")"
@test sprint(show, :+) == ":+"
@test sprint(show, :end) == ":end"
@test sprint(show, :(=>)) == ":(=>)"

# make sure :var"'" prints correctly
@test sprint(show, Symbol("'")) == "Symbol(\"'\")"
@test_repr "var\"'\" = 5"

# isidentifier
@test Meta.isidentifier("x")
@test Meta.isidentifier("x1")
@test !Meta.isidentifier("x.1")
@test !Meta.isidentifier("1x")
@test Meta.isidentifier(Symbol("x"))
@test Meta.isidentifier(Symbol("x1"))
@test !Meta.isidentifier(Symbol("x.1"))
@test !Meta.isidentifier(Symbol("1x"))
@test !Meta.isidentifier("\x80")
@test !Meta.isidentifier("a\xffb")
@test !Meta.isoperator("'\x80")
@test sprint(show, Symbol("\x80")) == "Symbol(\"\\x80\")"

# issue #52641: A symbol's identifier spelling must survive parsing unchanged.
@testset "Identifier normalization" begin
    for (spelling, normalized) in (("e\u0301", "\u00e9"), ("\u00b5", "\u03bc"))
        sym = Symbol(spelling)
        @test Meta.isidentifier(spelling)
        @test !Meta.isidentifier(sym)
        @test Meta.isidentifier(Symbol(normalized))
        @test Meta.parse(spelling) === Symbol(normalized)
        @test repr(sym) == "Symbol($(repr(spelling)))"
        # `var"..."` keeps the spelling
        ex = Expr(:call, :f, sym)
        @test eval(Meta.parse(repr(ex))) == ex
        nt = NamedTuple{(sym,)}((1,))
        @test eval(Meta.parse(repr(nt))) === nt
    end
end

# issue #60429: The same for an operator's spelling.
@testset "Operator normalization" begin
    for (spelling, normalized) in (("\u2212", "-"), ("\u00b7", "\u22c5"), ("\u0387", "\u22c5"),
                                   (".\u2212", ".-"), ("\u2212=", "-="), ("\u2212\u2081", "-\u2081"),
                                   ("<\u0338", "\u226e"), ("+\u0340", "+\u0300"))
        sym = Symbol(spelling)
        @test Meta.isoperator(sym)
        @test repr(sym) == "Symbol($(repr(spelling)))"
        @test eval(Meta.parse(repr(sym))) === sym
        sym = Symbol(normalized)
        @test repr(sym) == ":$normalized"
        @test eval(Meta.parse(repr(sym))) === sym
    end
end

# issue #32408: Printing of names which are invalid identifiers
# Invalid identifiers which need `var` quoting:
@test sprint(show, Expr(:call, :foo, Symbol("##")))   == ":(foo(var\"##\"))"
@test sprint(show, Expr(:call, :foo, Symbol("a-b")))  == ":(foo(var\"a-b\"))"
@test sprint(show, :(export var"#"))    == ":(export var\"#\")"
@test sprint(show, :(import A: var"#")) == ":(import A: var\"#\")"
@test sprint(show, :(macro var"#" end)) == ":(macro var\"#\" end)"
@test sprint(show, :"x$(var"#")y") == ":(\"x\$(var\"#\")y\")"
# Macro-like names outside macro calls
@test sprint(show, Expr(:call, :foo, Symbol("@bar"))) == ":(foo(var\"@bar\"))"
@test sprint(show, :(export @foo)) == ":(export @foo)"
@test sprint(show, :(import A.B: c.@d)) == ":(import A.B: c.@d)"
@test sprint(show, :(using A.@foo)) == ":(using A.@foo)"
# Hidden macro names
@test sprint(show, Expr(:macrocall, Symbol("@#"), nothing, :a)) == ":(@var\"#\" a)"

# Test that public expressions are rendered nicely
# though they are hard to create with quotes because public is not a context dependant keyword
@test sprint(show, Expr(:public, Symbol("@foo"))) == ":(public @foo)"
@test sprint(show, Expr(:public, :f,:o,:o)) == ":(public f, o, o)"
s = sprint(show, :(module A; public x; end))
@test match(r"^:\(module A\n  #= .* =#\n  #= .* =#\n  public x\n  end\)$", s) !== nothing

# PR #38418
module M1 var"#foo#"() = 2 end
@test occursin("M1.var\"#foo#\"", sprint(show, M1.var"#foo#", context = :module=>@__MODULE__))

# PR #43932
module var"#43932#" end
@test endswith(sprint(show, var"#43932#"), ".var\"#43932#\"")

# issue #12477
@test sprint(show,  Union{Int64, Int32, Int16, Int8, Float64}) == "Union{Float64, Int16, Int32, Int64, Int8}"

# Function and array reference precedence
@test_repr "([2] + 3)[1]"
@test_repr "foo.bar[1]"
@test_repr "foo.bar()"
@test_repr "(foo + bar)()"

# issue #7921
@test replace(sprint(show, Expr(:function, :(==(a, b)), Expr(:block,:(return a == b)))),
              r"\s+" => " ") == ":(function ==(a, b) return a == b end)"

# unicode operator printing
@test sprint(show, :(1 ⊕ (2 ⊗ 3))) == ":(1 ⊕ 2 ⊗ 3)"
@test sprint(show, :((1 ⊕ 2) ⊗ 3)) == ":((1 ⊕ 2) ⊗ 3)"

# issue #8155
@test_repr "foo(x,y; z=bar)"
@test_repr "foo(x,y,z=bar)"

@test_repr "Int[i for i=1:10]"
@test_repr "Int[(i, j) for (i, j) in zip(1:10,1:0)]"

# `outer` in a loop or generator
@test repr(Expr(:for, :($(Expr(:outer, :i)) = 1:3), Expr(:block, :x))) == ":(for outer i = 1:3\n      x\n  end)"
@test repr(:([x for outer i in 1:3])) == ":([x for outer i = 1:3])"
@weak_test_repr "for outer i in a, j in b, outer k in c; x; end"
@weak_test_repr "for outer (i, j) in a; x; end"
@weak_test_repr "for outer (+) in a; x; end"
@weak_test_repr "for outer in a, outer outer in b; x; end"
@test_repr "(x for outer i in a, outer j in b)"
@test_repr "[x for outer i in a if c for j in b, outer k in c]"
# it is not syntax anywhere else
@test repr(:($(Expr(:outer, :i)) = 1:3)) == ":(\$(Expr(:outer, :i)) = 1:3)"

@test_repr "[1 2 3; 4 5 6; 7 8 9]'"

@weak_test_repr "baremodule X
# line meta
# line meta
import ...B.c
# line meta
import D
# line meta
import B.C.D.E.F.g
end"
@weak_test_repr "baremodule Y
# line meta
# line meta
export A, B, C
# line meta
export D, E, F
end"

# issue #19840
@test_repr "Array{Int}(undef, 0)"
@test_repr "Array{Int}(undef, 0,0)"
@test_repr "Array{Int}(undef, 0,0,0)"
@test_repr "Array{Int}(undef, 0,1)"
@test_repr "Array{Int}(undef, 0,0,1)"

# issue #8994
@test_repr "get! => 2"
@test_repr "(<) : 2"
@test_repr "(<) :: T"
@test_repr "S{(<) <: T}"
@test_repr "+ + +"

# issue #9474
for s in ("(1::Int64 == 1::Int64)::Bool", "(1:2:3) + 4", "x = 1:2:3")
    local s
    @test sprint(show, Meta.parse(s)) == ":("*s*")"
end

# parametric type instantiation printing
struct TParametricPrint{a}; end
@test sprint(show, :(TParametricPrint{false}())) == ":(TParametricPrint{false}())"

# issue #9797
let q1 = Meta.parse(repr(:("$(a)b"))),
    q2 = Meta.parse(repr(:("$ab")))
    @test isa(q1, Expr)
    @test q1.args[1].head === :string
    @test q1.args[1].args == [:a, "b"]

    @test isa(q2, Expr)
    @test q2.args[1].head === :string
    @test q2.args[1].args == [:ab,]
end

x8d003 = 2
let a = Expr(:quote,Expr(:$,:x8d003))
    @test eval(Meta.parse(repr(a))) == a
    @test eval(eval(Meta.parse(repr(a)))) == 2
end

# issue #11413
@test string(:(*{1, 2})) == "*{1, 2}"
@test string(:(*{1, x})) == "*{1, x}"
@test string(:(-{x}))   == "-{x}"

# issue #11393
@test_repr "@m(x, y) + z"
@test_repr "(@m(x, y), z)"
@test_repr "[@m(x, y), z]"
@test_repr "A[@m(x, y), z]"
@test_repr "T{@m(x, y), z}"
@test_repr "@m x @n(y) z"
@test_repr "f(@m(x, y); z=@n(a))"
@test_repr "@m(x, y).z"
@test_repr "::@m(x, y) + z"
@test_repr "[@m(x) y z]"
@test_repr "[@m(x) y; z]"
test_repr("let @m(x), y=z; end", true)

@test repr(:(@m x y))    == ":(#= $(@__FILE__):$(@__LINE__) =# @m x y)"
@test string(:(@m x y))  ==   "#= $(@__FILE__):$(@__LINE__) =# @m x y"
@test string(:(@m x y;)) == "begin\n    #= $(@__FILE__):$(@__LINE__) =#\n    #= $(@__FILE__):$(@__LINE__) =# @m x y\nend"

# issue #11436
@test_repr "1 => 2 => 3"
@test_repr "1 => (2 => 3)"
@test_repr "(1 => 2) => 3"

for s in ("::(-1)", "::(!a)", "::(a + b)", "&(-1)", "\$(-1)",
          "::(-0.0)", "&(-0.0)", "\$(-0.0)", "::(x::T)",
          "-(-1)", "-(-0.0)", "(-1)'", "(-0.0)'")
    @test string(Meta.parse(s)) == s
end

# pr 12008
@test_repr "primitive type A B end"
@test_repr "primitive type B 100 end"
@test repr(:(primitive type A B end)) == ":(primitive type A B end)"
@test repr(:(primitive type B 100 end)) == ":(primitive type B 100 end)"

# `where` syntax
@test_repr "A where T<:B"
@test_repr "A where T<:(Array{T} where T<:Real)"
@test_repr "Array{T} where {S<:Real, T<:Array{S}}"
@test_repr "x::Array{T} where T"
@test_repr "(a::b) where T"
@test_repr "a::b where T"
@test_repr "X where (T=1)"
@test_repr "X where T = 1"
@test_repr "Array{<:Real}"
@test_repr "Array{>:Real}"

# issues #41954 and #49494: parentheses around the operands of `->` and `where`
for s in ("(b + c) -> q", "(-b) -> q", "(b^c) -> q", "(b && c) -> q", "(a -> b) -> c",
          "((x, y) where T) -> x", "((x::T) where {T<:Integer}) -> x",
          "((x, ::Type{T}) where {T}) -> T", "((::Type{T}) where {T}) -> T",
          "(::T) where T", "(<:T) where S", "(<:T) -> x",
          "a where (b && c)", "a where (b || c)", "a where (b --> c)", "a where (b => c)",
          "a where (b where c)")
    test_repr(s, true)
end
@test string(Expr(:->, :(b + c), :q)) == "(b + c)->q"
@test string(Expr(:->, :((x::T) where T), :x)) == "((x::T) where T)->x"
@test string(Expr(:->, :(x::T), :(x + 1))) == "x::T->x + 1"
@test string(Expr(:->, Expr(:(::), :T), :x)) == "::T->x"
@test string(:(a where (b && c))) == "a where (b && c)"
@test string(:(a where b <: c <: d)) == "a where b <: c <: d"

@test repr(Base.typename(Array)) == "typename(Array)"

let oldout = stdout, olderr = stderr
    local rdout, wrout, rderr, wrerr, out, err, rd, wr, io
    try
        # pr 16917
        rdout, wrout = redirect_stdout()
        @test wrout === stdout
        out = @async read(rdout, String)
        rderr, wrerr = redirect_stderr()
        @test wrerr === stderr
        err = @async read(rderr, String)
        @test dump(Int64) === nothing
        if !Sys.iswindows()
            close(wrout)
            close(wrerr)
        end

        for io in (Core.stdout, Core.stderr)
            Core.println(io, "TESTA")
            println(io, "TESTB")
            print(io, 'Α', 1)
            Core.print(io, 'Β', 2)
            Core.show(io, "A")
            println(io)
        end
        Core.println("A")
        Core.print("1", 2, 3.0)
        Core.show("C")
        Core.println()
        redirect_stdout(oldout)
        redirect_stderr(olderr)
        close(wrout)
        close(wrerr)
        @test fetch(out) == "primitive type Int64 <: Signed\nTESTA\nTESTB\nΑ1Β2\"A\"\nA\n123.0000000000000000\"C\"\n"
        @test fetch(err) == "TESTA\nTESTB\nΑ1Β2\"A\"\n"
    finally
        redirect_stdout(oldout)
        redirect_stderr(olderr)
    end
end

let filename = tempname()
    ret = open(filename, "w") do f
        redirect_stdout(f) do
            println("hello")
            [1,3]
        end
    end
    @test ret == [1,3]
    @test chomp(read(filename, String)) == "hello"
    ret = open(filename, "w") do f
        redirect_stderr(f) do
            println(stderr, "WARNING: hello")
            [2]
        end
    end
    @test ret == [2]

    # stdin is unavailable on the workers. Run test on master.
    @test occursin("WARNING: hello", read(filename, String))
    ret = Core.eval(Main, quote
        remotecall_fetch(1, $filename) do fname
            open(fname) do f
                redirect_stdin(f) do
                    readline()
                end
            end
        end
    end)

    @test occursin("WARNING: hello", ret)
    rm(filename)
end

# issue #13127
function f13127()
    buf = IOBuffer()
    f() = 1
    show(buf, f)
    String(take!(buf))
end
@test startswith(f13127(), "$(@__MODULE__).var\"#f")

@test startswith(sprint(show, typeof(x->x), context = :module=>@__MODULE__), "var\"")

# PR 53719
module M53719
    f = x -> x + 1
    function foo(x)
        function bar(y)
            function baz(z)
                return x + y + z
            end
            return baz
        end
        return bar
    end
    function foo2(x)
        function bar2(y)
            return z -> x + y + z
        end
        return bar2
    end
    lambda1 = (x)->begin
        function foo(y)
            return x + y
        end
        return foo
    end
    lambda2 = (x)->begin
        y -> x + y
    end
end

@testset "PR 53719 function names" begin
    # M53719.f should be printed as var"#[0-9]+"
    @test occursin(r"var\"#[0-9]+", sprint(show, M53719.f, context = :module=>M53719))
    # M53719.foo(1) should be printed as var"#bar"
    @test occursin(r"var\"#bar", sprint(show, M53719.foo(1), context = :module=>M53719))
    # M53719.foo(1)(2) should be printed as var"#baz"
    @test occursin(r"var\"#baz", sprint(show, M53719.foo(1)(2), context = :module=>M53719))
    # M53719.foo2(1) should be printed as var"#bar2"
    @test occursin(r"var\"#bar2", sprint(show, M53719.foo2(1), context = :module=>M53719))
    # M53719.foo2(1)(2) should be printed as var"#foo2##[0-9]+"
    @test occursin(r"var\"#foo2##[0-9]+", sprint(show, M53719.foo2(1)(2), context = :module=>M53719))
    # M53719.lambda1(1) should be printed as var"#foo"
    @test occursin(r"var\"#foo", sprint(show, M53719.lambda1(1), context = :module=>M53719))
    # M53719.lambda2(1) should be printed as var"#[0-9]+"
    @test occursin(r"var\"#[0-9]+", sprint(show, M53719.lambda2(1), context = :module=>M53719))
end

@testset "PR 53719 function types" begin
    # typeof(M53719.f) should be printed as var"#[0-9]+#[0-9]+"
    @test occursin(r"var\"#[0-9]+#[0-9]+", sprint(show, typeof(M53719.f), context = :module=>M53719))
    #typeof(M53719.foo(1)) should be printed as var"#bar#foo##[0-9]+"
    @test occursin(r"var\"#bar#foo##[0-9]+", sprint(show, typeof(M53719.foo(1)), context = :module=>M53719))
    #typeof(M53719.foo(1)(2)) should be printed as var"#baz#foo##[0-9]+"
    @test occursin(r"var\"#baz#foo##[0-9]+", sprint(show, typeof(M53719.foo(1)(2)), context = :module=>M53719))
    #typeof(M53719.foo2(1)) should be printed as var"#bar2#foo2##[0-9]+"
    @test occursin(r"var\"#bar2#foo2##[0-9]+", sprint(show, typeof(M53719.foo2(1)), context = :module=>M53719))
    #typeof(M53719.foo2(1)(2)) should be printed as var"#foo2##[0-9]+#foo2##[0-9]+"
    @test occursin(r"var\"#foo2##[0-9]+#foo2##[0-9]+", sprint(show, typeof(M53719.foo2(1)(2)), context = :module=>M53719))
    #typeof(M53719.lambda1(1)) should be printed as var"#foo#[0-9]+"
    @test occursin(r"var\"#foo#[0-9]+", sprint(show, typeof(M53719.lambda1(1)), context = :module=>M53719))
    #typeof(M53719.lambda2(1)) should be printed as var"#[0-9]+#[0-9]+"
    @test occursin(r"var\"#[0-9]+#[0-9]+", sprint(show, typeof(M53719.lambda2(1)), context = :module=>M53719))
end

#test methodshow.jl functions
@test Base.inbase(Base)
@test !Base.inbase(LinearAlgebra)
@test !Base.inbase(Core)

let repr = sprint(show, "text/plain", methods(Base.inbase))
    @test occursin("inbase(m::Module)", repr)
end
let repr = sprint(show, "text/html", methods(Base.inbase))
    @test occursin("inbase(m::<b>Module</b>)", repr)
end

f5971(x, y...; z=1, w...) = nothing
let repr = sprint(show, "text/plain", methods(f5971))
    @test occursin("f5971(x, y...; z, w...)", repr)
end
let repr = sprint(show, "text/html", methods(f5971))
    @test occursin("f5971(x, y...; <i>z, w...</i>)", repr)
end
f16580(x, y...; z=1, w=y+x, q...) = nothing
let repr = sprint(show, "text/html", methods(f16580))
    @test occursin("f16580(x, y...; <i>z, w, q...</i>)", repr)
end

# Just check it doesn't error
f46594(::Vararg{T, 2}) where T = 1
let repr = sprint(show, "text/html", first(methods(f46594)))
    @test occursin("f46594(::Vararg{T, 2}) where T", replace(repr, r"</?[A-Za-z]>"=>""))
end

function triangular_methodshow(x::T1, y::T2) where {T2<:Integer, T1<:T2}
end
let repr = sprint(show, "text/plain", methods(triangular_methodshow))
    @test occursin("where {T2<:Integer, T1<:T2}", repr)
end

struct S45879{P} end
let ms = methods(S45879)
    @test ms isa Base.MethodList
    @test length(ms) == 0
    @test sprint(show, Base.MethodList(Method[], typeof(S45879).name)) isa String
end

function f49475(a=12.0; b) end
let ms = methods(f49475)
    @test length(ms) == 2
    repr1 = sprint(show, "text/plain", ms[1])
    repr2 = sprint(show, "text/plain", ms[2])
    @test occursin("f49475(; ...)", repr1) || occursin("f49475(; ...)", repr2)
end

if isempty(Base.GIT_VERSION_INFO.commit)
    @test occursin("https://github.com/JuliaLang/julia/tree/v$VERSION/base/special/trig.jl#L", Base.url(which(sin, (Float64,))))
else
    @test occursin("https://github.com/JuliaLang/julia/tree/$(Base.GIT_VERSION_INFO.commit)/base/special/trig.jl#L", Base.url(which(sin, (Float64,))))
end

@testset "method show: method url return type inference" begin
    @test isconcretetype(Base.infer_return_type(Base.url))
end

module MethodShowMod
f(x::Int) = 1
f(x::Float64) = 2
f(x::String) = 3
g() = 1
struct Callable end
(::Callable)(x::Int) = 1
(::Callable)(x::Float64) = 2
(::Callable)(x::String) = 3
const h = Callable()
struct Red end
Base.show(io::IO, ::Red) = printstyled(io, "Red()", color=:red)
red(::T) where {T<:Val{Red()}} = 1
Core.eval(@__MODULE__,
          Expr(:function, Expr(:call, :nofile), Expr(:block, LineNumberNode(1, :none), nothing)))
Core.eval(@__MODULE__, Expr(:function, Expr(:call, :noline), Expr(:block, nothing)))
end

@testset "method show: show_method_table with a maximum" begin
    table(f, max) = split(sprint(Base.show_method_table, methods(f), max), '\n')
    lines = table(MethodShowMod.f, 1)
    @test length(lines) == 4
    @test startswith(lines[1], "# 3 methods for generic function \"f\" from ")
    @test startswith(lines[2], " [1] f(")
    @test startswith(lines[3], "     @ ")
    @test lines[4] == "... 2 methods not shown (use methods(f) to see them all)"
    # a single hidden method is shown like the others
    @test table(MethodShowMod.f, 2) == table(MethodShowMod.f, -1)
    @test length(table(MethodShowMod.f, 0)) == 2
    lines = table(MethodShowMod.h, 1)
    @test startswith(lines[1], "# 3 methods for callable object")
    @test lines[end] == "... 2 methods not shown"
    @test startswith(sprint(Base.show_method_table, methods(MethodShowMod.f), -1, false), "\n [1] f(")
end

@testset "method show: no colors in HTML" begin
    for f in (MethodShowMod.f, MethodShowMod.red)
        ms = methods(f)
        @test occursin("\e[", repr("text/plain", ms, context = :color => true))
        for x in (ms, first(ms), collect(ms))
            @test repr("text/html", x, context = :color => true) == repr("text/html", x)
        end
    end
end

@testset "method show: vectors of methods" begin
    ms = collect(methods(MethodShowMod.f))
    lines = split(repr("text/plain", ms), '\n')
    @test length(lines) == 3
    for (i, m) in enumerate(ms)
        @test lines[i] == "[$i] " * sprint(show, m)
    end
    @test repr("text/plain", Method[]) == "0-element Vector{Method}"
    @test repr("text/html", Method[]) == "0-element Vector{Method}"
    @test repr("text/html", ms) == "3-element Vector{Method}:<ul>" *
                                   join("<li> " * repr("text/html", m) for m in ms) * "</ul>"
    @test repr("text/html", only(methods(Core.tuple))) == "tuple(...) in Core"
    m = only(methods(MethodShowMod.nofile))
    @test Base.url(m) == ""
    @test repr("text/html", m) == "nofile() in $(MethodShowMod) at none:1"
    @test repr("text/html", only(methods(MethodShowMod.noline))) == "noline() in $(MethodShowMod)"
    @test repr(Core.methodtable) ==
          "Core.methodtable is a Core.MethodTable with $(length(Core.methodtable)) methods."
end

module var"Escape<&>"
f(x::Type{T}, var"a<b"::Vector{<:T}; var"c&d"=1) where {T<:Number} = 1
struct S{X} end
(var"s&"::S{X})() where {X<:Integer} = 1
S{X}(x) where {X<:Integer} = 1
a & b = 1
struct MethodVector{X} <: AbstractVector{Method} end
Base.size(::MethodVector) = (0,)
Core.eval(@__MODULE__, Expr(:function, Expr(:call, :location),
                            Expr(:block, LineNumberNode(1, Symbol("/nonexistent/\"<&>.jl")), nothing)))
end

@testset "method show: escaping in HTML (#5239)" begin
    M = var"Escape<&>"
    name = "$(@__MODULE__).var\"Escape&lt;&amp;&gt;\""
    html(x) = repr("text/html", x)
    for (ms, header, signature) in (
            (methods(M.f), "generic function <b>f</b> from $name",
             "f(x::<b>Type{T}</b>, var\"a&lt;b\"::<b>Vector{&lt;:T}</b>; <i>var\"c&amp;d\"</i>)<i> where T&lt;:Number</i>"),
            (methods(M.S{Int}()), "callable object",
             "(var\"s&amp;\"::<b>$name.S{X}</b>)()<i> where X&lt;:Integer</i>"),
            (methods(M.S{Int}, (Int,)), "type constructor", "$name.S{X}(x)<i> where X&lt;:Integer</i>"),
            (methods(M.:&), "generic function <b>&amp;</b> from $name", "&amp;(a, b)"))
        @test startswith(html(ms), "# 1 method for $header:<ul><li> $signature in $name at ")
        @test startswith(html(only(ms)), "$signature in $name at ")
    end
    @test html(methods(<:)) ==
          "# 1 method for builtin function <b>&lt;:</b> from Core:<ul><li> &lt;:(...) in Core</li> </ul>"
    @test html(M.MethodVector{:<}()) == "0-element $name.MethodVector{:&lt;}"
    @test html(only(methods(M.location))) == "location() in $name at " *
          "<a href=\"file:///nonexistent/&quot;&lt;&amp;&gt;.jl\" target=\"_blank\">/nonexistent/\"&lt;&amp;&gt;.jl:1</a>"
end

@testset "method show: url" begin
    for (path, line) in ((:none, 1), (:string, 1), (Symbol(@__FILE__), 0), (Symbol("In[12]"), 1))
        mod = Module()
        Core.eval(mod, Expr(:function, Expr(:call, :k), Expr(:block, LineNumberNode(line, path), nothing)))
        @test Base.url(only(methods(@invokelatest mod.k))) == ""
    end
end

@testset "method show: url for the parts of Julia outside of base/" begin
    commit = Base.GIT_VERSION_INFO.commit
    julia = "https://github.com/JuliaLang/julia/tree/" * (isempty(commit) ? "v$VERSION" : commit)
    for (m, path) in (which(Symbol, (Symbol,)) => "base/boot.jl",
                      first(methods(Base.Compiler.typeinf_ext)) => "Compiler/src/typeinfer.jl",
                      first(methods(Base.Compiler.construct_ssa!)) => "Compiler/src/ssair/slot2ssa.jl",
                      first(methods(Base.JuliaSyntax.parsestmt)) => "JuliaSyntax/src/julia/parser_api.jl",
                      first(methods(Base.JuliaLowering.lower)) => "JuliaLowering/src/eval.jl",
                      which(detect_ambiguities, (Module,)) => "stdlib/Test/src/Test.jl")
        @test Base.url(m) == "$julia/$path#L$(m.line)"
        @test occursin("<a href=\"$julia/$path#L$(m.line)\"", repr("text/html", m))
    end
    # standard libraries with a repository of their own
    m = which(det, (Matrix{Float64},))
    prefix = r"^https://github\.com/KenoAIStaging/LinearAlgebra\.jl/tree/[0-9a-f]{40}/src/"
    @test occursin(prefix, Base.url(m))
    @test endswith(Base.url(m), "/$(basename(string(m.file)))#L$(m.line)")
    for (name, repo, commit) in Base.EXTERNAL_STDLIBS
        @test isdir(joinpath(Sys.STDLIB, name))
        @test occursin(r"^https://[^ ]+(?<!\.git)$", repo)
        @test occursin(r"^[0-9a-f]{40}$", commit)
    end
    # code from elsewhere that is evaluated into these modules is not in base/
    @test allequal(Base.url(only(methods(f))) for f in (() -> 0, @eval(Base, () -> 0), @eval(Core, () -> 0)))
end

import LibGit2
@testset "method show: url for a file in a git repository" begin
    mktempdir() do dir
        dir = realpath(dir)
        repodir = joinpath(dir, "repö")
        file = joinpath(repodir, "src", "UrlTest.jl")
        mkpath(dirname(file))
        write(file, "module UrlTest\n\nf() = 1\nend\n")
        commit = LibGit2.with(LibGit2.init(repodir)) do repo
            LibGit2.with(LibGit2.GitConfig(repo)) do cfg
                LibGit2.set!(cfg, "remote.origin.url", "https://github.com/JuliaLang/Example.jl.git")
            end
            LibGit2.add!(repo, "src/UrlTest.jl")
            sig = LibGit2.Signature("Test", "test@example.com")
            string(LibGit2.commit(repo, "msg"; author=sig, committer=sig))
        end
        expected = "https://github.com/JuliaLang/Example.jl/tree/$commit/src/UrlTest.jl#L3"
        mod = Base.include(Module(), file)
        @test Base.url(only(methods(@invokelatest mod.f))) == expected
        if !Sys.iswindows()
            # the repository is found through a symlink whose path has a different length
            symlink(repodir, joinpath(dir, "symlinked"))
            mod = Base.include(Module(), joinpath(dir, "symlinked", "src", "UrlTest.jl"))
            @test Base.url(only(methods(@invokelatest mod.f))) == expected
        end
        # the temporary directory may be inside a git checkout, so use a repository with no remote
        file = joinpath(dir, "nonremote", "UrlTest.jl")
        mkpath(dirname(file))
        write(file, "module UrlTest\nf() = 1\nend\n")
        close(LibGit2.init(dirname(file)))
        mod = Base.include(Module(), file)
        @test Base.url(only(methods(@invokelatest mod.f))) == "file://" * replace(file, '\\' => '/')
    end
end

@testset "method show: Compiler, JuliaSyntax and JuliaLowering" begin
    # Their recorded paths lead to the data directory of the build tree (#52656)
    share = joinpath(abspath(Sys.BINDIR, Base.DATAROOTDIR, "julia"), "")
    for (f, dir) in ((Base.Compiler.typeinf_type, joinpath("Compiler", "src")),
                     (Base.Compiler.construct_ssa!, joinpath("Compiler", "src", "ssair")),
                     (Base.JuliaSyntax.show_diagnostics, joinpath("JuliaSyntax", "src")),
                     (Base.JuliaLowering.eval_import, joinpath("JuliaLowering", "src")))
        m = first(methods(f))
        file = Base.fixup_stdlib_path(string(m.file))
        @test startswith(file, joinpath(share, dir, ""))
        @test isfile(file)
        @test first(functionloc(m)) == file
        frame = StackTraces.StackFrame(m.name, m.file, Int(m.line))
        @test occursin(contractuser(file), sprint(Base.show_backtrace, [frame]))
    end
    # paths of other code stay as they are
    for file in ("array.jl", joinpath("..", "julia", "JuliaSyntax", "src", "utils.jl"), "REPL[1]", "")
        @test Base.fixup_stdlib_path(file) == file
    end
end

@testset "method show: functionloc" begin
    m = which(MethodShowMod.g, ())
    @test functionloc(MethodShowMod.g) == functionloc(m) == (@__FILE__, m.line)
    mi = Base.specialize_method(m, Tuple{typeof(MethodShowMod.g)}, Core.svec())
    @test functionloc(mi) == functionloc(m)
    @test_throws "function has multiple methods" functionloc(MethodShowMod.f)
    @test_throws "object is not callable" functionloc(1)
    @test_throws "function has no definitions" functionloc(Core.eval(Module(), :(function nodefs end)))
    @test_throws "could not determine location" functionloc(MethodShowMod.noline)
end

@testset "method show: files of Base in another directory" begin
    # The recorded paths are relative to the directory of Base, not to the current one (#31961)
    ms = Method[which(+, (Int, Int)), which(Core.eval, (Module, Any)), which(sin, (Float64,)),
                only(methods(Base.Compiler.ssa_inlining_pass!))]
    mktempdir() do dir
        cwd = mkpath(joinpath(dir, "a", "base"))
        for m in ms
            isabspath(string(m.file)) && continue
            file = joinpath(cwd, string(m.file))
            mkpath(dirname(file))
            write(file, "not in Base")
        end
        cd(cwd) do
            for m in ms
                file, _ = functionloc(m)
                @test isabspath(file) && basename(file) == basename(string(m.file))
                @test isfile(file) && read(file, String) != "not in Base"
            end
            @test isabspath(chopprefix(Base.fileurl("boot.jl", Core), "file://"))
            infos = Tuple{String,Int}[]
            show(IOContext(IOBuffer(), :last_shown_line_infos => infos), "text/plain", ms)
            @test infos == functionloc.(ms)
            show(IOContext(IOBuffer(), :last_shown_line_infos => infos), "text/plain", methods(Base.inbase))
            @test infos == functionloc.(methods(Base.inbase))

            # other modules can have a file with such a name
            mod = Module()
            include_string(mod, "f() = 1", "boot.jl")
            @test functionloc(@invokelatest mod.f) == ("boot.jl", 1)
        end
    end
end

# Method location correction (Revise integration)
dummyloc(m::Method) = :nofile, Int32(123456789)
Base.methodloc_callback[] = dummyloc
let repr = sprint(show, "text/plain", methods(Base.inbase))
    @test occursin("nofile:123456789", repr)
end
let repr = sprint(show, "text/html", methods(Base.inbase))
    @test occursin("nofile:123456789", repr)
end
Base.methodloc_callback[] = nothing

@testset "matrix printing" begin
    # print_matrix should be able to handle small and large objects easily, test by
    # calling show. This also indirectly tests print_matrix_row, which
    # is used repeatedly by print_matrix.
    # This fits on screen:
    @test replstr(Matrix(1.0I, 10, 10)) == "10×10 Matrix{Float64}:\n 1.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0\n 0.0  1.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0\n 0.0  0.0  1.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0\n 0.0  0.0  0.0  1.0  0.0  0.0  0.0  0.0  0.0  0.0\n 0.0  0.0  0.0  0.0  1.0  0.0  0.0  0.0  0.0  0.0\n 0.0  0.0  0.0  0.0  0.0  1.0  0.0  0.0  0.0  0.0\n 0.0  0.0  0.0  0.0  0.0  0.0  1.0  0.0  0.0  0.0\n 0.0  0.0  0.0  0.0  0.0  0.0  0.0  1.0  0.0  0.0\n 0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  1.0  0.0\n 0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  1.0"
    # an array too long vertically to fit on screen, and too long horizontally:
    @test replstr(Vector(1.:100.)) == "100-element Vector{Float64}:\n   1.0\n   2.0\n   3.0\n   4.0\n   5.0\n   6.0\n   7.0\n   8.0\n   9.0\n  10.0\n   ⋮\n  92.0\n  93.0\n  94.0\n  95.0\n  96.0\n  97.0\n  98.0\n  99.0\n 100.0"
    @test occursin(r"1×100 adjoint\(::Vector{Float64}\) with eltype Float64:\n 1.0  2.0  3.0  4.0  5.0  6.0  7.0  …  95.0  96.0  97.0  98.0  99.0  100.0", replstr(Vector(1.:100.)'))
    # too big in both directions to fit on screen:
    @test replstr((1.:100.)*(1:100)') == "100×100 Matrix{Float64}:\n   1.0    2.0    3.0    4.0    5.0    6.0  …    97.0    98.0    99.0    100.0\n   2.0    4.0    6.0    8.0   10.0   12.0      194.0   196.0   198.0    200.0\n   3.0    6.0    9.0   12.0   15.0   18.0      291.0   294.0   297.0    300.0\n   4.0    8.0   12.0   16.0   20.0   24.0      388.0   392.0   396.0    400.0\n   5.0   10.0   15.0   20.0   25.0   30.0      485.0   490.0   495.0    500.0\n   6.0   12.0   18.0   24.0   30.0   36.0  …   582.0   588.0   594.0    600.0\n   7.0   14.0   21.0   28.0   35.0   42.0      679.0   686.0   693.0    700.0\n   8.0   16.0   24.0   32.0   40.0   48.0      776.0   784.0   792.0    800.0\n   9.0   18.0   27.0   36.0   45.0   54.0      873.0   882.0   891.0    900.0\n  10.0   20.0   30.0   40.0   50.0   60.0      970.0   980.0   990.0   1000.0\n   ⋮                                  ⋮    ⋱                          \n  92.0  184.0  276.0  368.0  460.0  552.0     8924.0  9016.0  9108.0   9200.0\n  93.0  186.0  279.0  372.0  465.0  558.0     9021.0  9114.0  9207.0   9300.0\n  94.0  188.0  282.0  376.0  470.0  564.0     9118.0  9212.0  9306.0   9400.0\n  95.0  190.0  285.0  380.0  475.0  570.0     9215.0  9310.0  9405.0   9500.0\n  96.0  192.0  288.0  384.0  480.0  576.0  …  9312.0  9408.0  9504.0   9600.0\n  97.0  194.0  291.0  388.0  485.0  582.0     9409.0  9506.0  9603.0   9700.0\n  98.0  196.0  294.0  392.0  490.0  588.0     9506.0  9604.0  9702.0   9800.0\n  99.0  198.0  297.0  396.0  495.0  594.0     9603.0  9702.0  9801.0   9900.0\n 100.0  200.0  300.0  400.0  500.0  600.0     9700.0  9800.0  9900.0  10000.0"

    # test that no spurious visual lines are added when one element spans multiple lines
    v = fill!(Array{Any}(undef, 9), 0)
    v[1] = "look I'm wide! --- " ^ 9
    r = replstr(v)
    @test startswith(r, "9-element Vector{Any}:\n  \"look I'm wide! ---")
    @test endswith(r, "look I'm wide! --- \"\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n 0")

    # test vertical/diagonal ellipsis
    v = fill!(Array{Any}(undef, 50), 0)
    v[1] = "look I'm wide! --- " ^ 9
    r = replstr(v)
    @test startswith(r, "50-element Vector{Any}:\n  \"look I'm wide! ---")
    @test endswith(r, "look I'm wide! --- \"\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n ⋮\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n 0\n 0")

    r = replstr([fill(0, 50) v])
    @test startswith(r, "50×2 Matrix{Any}:\n 0  …   \"look I'm wide! ---")
    @test endswith(r, "look I'm wide! --- \"\n 0     0\n 0     0\n 0     0\n 0     0\n 0  …  0\n 0     0\n 0     0\n 0     0\n 0     0\n ⋮  ⋱  \n 0     0\n 0     0\n 0     0\n 0     0\n 0  …  0\n 0     0\n 0     0\n 0     0\n 0     0")

    # issue #34659
    @test replstr(Int32[]) == "Int32[]"
    @test replstr([Int32[]]) == "1-element Vector{Vector{Int32}}:\n []"
    @test replstr(permutedims([Int32[],Int32[]])) == "1×2 Matrix{Vector{Int32}}:\n []  []"
    @test replstr(permutedims([Dict(),Dict()])) == "1×2 Matrix{Dict{Any, Any}}:\n Dict()  Dict()"
    @test replstr(permutedims([undef,undef])) == "1×2 Matrix{UndefInitializer}:\n UndefInitializer()  UndefInitializer()"
    @test replstr([zeros(3,0),zeros(2,0)]) == "2-element Vector{Matrix{Float64}}:\n 3×0 Matrix{Float64}\n 2×0 Matrix{Float64}"
end

# string show with elision
@testset "string show with elision" begin
    @testset "elision logic" begin
        strs = ["A", "∀", "∀A", "A∀", "😃", "x̂"]
        for limit = 0:100, len = 0:100, str in strs
            str = str^len
            str = str[1:nextind(str, 0, len)]
            out = sprint() do io
                show(io, MIME"text/plain"(), str; limit)
            end
            lower = textwidth("\"\" ⋯ $(ncodeunits(str)) bytes ⋯ \"\"")
            limit = max(limit, lower)
            if textwidth(str) + 2 ≤ limit && !contains(out, '⋯')
                @test eval(Meta.parse(out)) == str
            else
                @test limit-2 <= textwidth(out) <= limit
                re = r"(\"[^\"]*\") ⋯ (\d+) bytes ⋯ (\"[^\"]*\")"
                m = match(re, out)
                head = eval(Meta.parse(m.captures[1]))
                tail = eval(Meta.parse(m.captures[3]))
                skip = parse(Int, m.captures[2])
                @test startswith(str, head)
                @test endswith(str, tail)
                @test ncodeunits(str) ==
                    ncodeunits(head) + skip + ncodeunits(tail)
            end
        end
    end

    @testset "escaped characters" begin
        for chunk in ("\0", "\"", "\\", "\$", "\xff", "\x01\n", "\0" * "7", "\u0085a", "\U0001FFFEF")
            str = chunk^1000
            out = sprint(io -> show(io, MIME"text/plain"(), str; limit=80))
            @test occursin(r" ⋯ \d+ bytes ⋯ ", out) && textwidth(out) <= 80
            @test sprint(io -> show(io, MIME"text/plain"(), chunk; limit=80)) == repr(chunk)
        end
        @test textwidth(sprint(io -> show(io, MIME"text/plain"(), "\""^82; limit=20))) <= 20
        str = "\x01"^15
        out = sprint(io -> show(io, MIME"text/plain"(), str; limit=25))
        @test occursin(r" ⋯ \d+ bytes ⋯ ", out) && textwidth(out) <= 25
    end

    @testset "default elision limit" begin
        r = replstr("x"^1000)
        @test length(r) == 7*80-1
        @test r == repr("x"^270) * " ⋯ 460 bytes ⋯ " * repr("x"^270)
        r = replstr(["x"^1000])
        @test length(r) < 120
        @test r == "1-element Vector{String}:\n " * repr("x"^30) * " ⋯ 940 bytes ⋯ " * repr("x"^30)
    end
end

# Issue 14121
@test_repr "(A'x)'"
@test_repr "(-1)'"
@test_repr "(-1.5)'ᵀ"
@test_repr "-(-1)"
@test_repr "-(-0.0)"


# issue #14481
@test_repr "in(1,2,3)"
@test_repr "<(1,2,3)"
@test_repr "+(1,2,3)"
@test_repr "-(1,2,3)"
@test_repr "*(1,2,3)"


# issue #15309
let ex,
    l1 = Expr(:line, 42),
    l2 = Expr(:line, 42, :myfile),
    l2n = LineNumberNode(42)
    @test string(l2n) == "#= line 42 =#"
    @test string(l2)  == "#= myfile:42 =#"
    @test string(l1)  == string(l2n)
    ex = Expr(:block, l1, :x, l2, :y, l2n, :z)
    @test replace(string(ex)," " => "") == replace("""
    begin
        #= line 42 =#
        x
        #= myfile:42 =#
        y
        #= line 42 =#
        z
    end""", " " => "")
end
# Test the printing of whatever form of line number representation
# that is used in the arguments to a macro looks the same as for
# regular quoting
macro strquote(ex)
    return QuoteNode(string(ex))
end
let str_ex2a = @strquote(begin x end), str_ex2b = string(quote x end)
    @test str_ex2a == str_ex2b
end


# test structured zero matrix printing for select structured types
let A = reshape(1:16, 4, 4)
    @test occursin(r"4×4 (LinearAlgebra\.)?Diagonal{Int(32|64), Vector{Int(32|64)}}:\n 1  ⋅   ⋅   ⋅\n ⋅  6   ⋅   ⋅\n ⋅  ⋅  11   ⋅\n ⋅  ⋅   ⋅  16", replstr(Diagonal(A)))
    @test occursin(r"4×4 (LinearAlgebra\.)?Bidiagonal{Int(32|64), Vector{Int(32|64)}}:\n 1  5   ⋅   ⋅\n ⋅  6  10   ⋅\n ⋅  ⋅  11  15\n ⋅  ⋅   ⋅  16", replstr(Bidiagonal(A, :U)))
    @test occursin(r"4×4 (LinearAlgebra\.)?Bidiagonal{Int(32|64), Vector{Int(32|64)}}:\n 1  ⋅   ⋅   ⋅\n 2  6   ⋅   ⋅\n ⋅  7  11   ⋅\n ⋅  ⋅  12  16", replstr(Bidiagonal(A, :L)))
    @test occursin(r"4×4 (LinearAlgebra\.)?SymTridiagonal{Int(32|64), Vector{Int(32|64)}}:\n 2   7   ⋅   ⋅\n 7  12  17   ⋅\n ⋅  17  22  27\n ⋅   ⋅  27  32", replstr(SymTridiagonal(A + A')))
    @test occursin(r"4×4 (LinearAlgebra\.)?Tridiagonal{Int(32|64), Vector{Int(32|64)}}:\n 1  5   ⋅   ⋅\n 2  6  10   ⋅\n ⋅  7  11  15\n ⋅  ⋅  12  16", replstr(Tridiagonal(diag(A, -1), diag(A), diag(A, +1))))
    @test occursin(r"4×4 (LinearAlgebra\.)?UpperTriangular{Int(32|64), Matrix{Int(32|64)}}:\n 1  5   9  13\n ⋅  6  10  14\n ⋅  ⋅  11  15\n ⋅  ⋅   ⋅  16", replstr(UpperTriangular(copy(A))))
    @test occursin(r"4×4 (LinearAlgebra\.)?LowerTriangular{Int(32|64), Matrix{Int(32|64)}}:\n 1  ⋅   ⋅   ⋅\n 2  6   ⋅   ⋅\n 3  7  11   ⋅\n 4  8  12  16", replstr(LowerTriangular(copy(A))))
end

# Vararg methods in method tables
function test_mt(f, str)
    mt = methods(f)
    @test length(mt) == 1
    defs = first(mt)
    io = IOBuffer()
    show(io, defs)
    strio = String(take!(io))
    strio = split(strio, " at")[1]
    @test strio[1:length(str)] == str
end
show_f1(x...) = [x...]
show_f2(x::Vararg{Any}) = [x...]
show_f3(x::Vararg) = [x...]
show_f4(x::Vararg{Any,3}) = [x...]
show_f5(A::AbstractArray{T, N}, indices::Vararg{Int,N}) where {T, N} = [indices...]
test_mt(show_f1, "show_f1(x...)")
test_mt(show_f2, "show_f2(x...)")
test_mt(show_f3, "show_f3(x...)")
test_mt(show_f4, "show_f4(x::Vararg{Any, 3})")
test_mt(show_f5, "show_f5(A::AbstractArray{T, N}, indices::Vararg{$Int, N})")

# Issue #15525, printing of vcat
@test sprint(show, :([a;])) == ":([a;])"
@test sprint(show, :([a; b])) == ":([a; b])"
@test_repr "[a;]"
@test_repr "[a; b]"

# other brackets and braces
@test_repr "[a]"
@test_repr "[a,b]"
@test_repr "[a;b;c]"
@test_repr "[a b]"
@test_repr "[a b;]"
@test_repr "[a b c]"
@test_repr "[a b; c d]"
@test_repr "{a}"
@test_repr "{a,b}"
@test_repr "{a;b;c}"
@test_repr "{a b}"
@test_repr "{a b;}"
@test_repr "{a b c}"
@test_repr "{a b; c d}"

# typed vcat and hcat
@test_repr "T[a]"
@test_repr "T[a,b]"
@test_repr "T[a;b;c]"
@test_repr "T[a b]"
@test_repr "T[a b;]"
@test_repr "T[a b c]"
@test_repr "T[a b; c d]"
@test_repr repr(Expr(:quote, Expr(:typed_vcat, Expr(:$, :a), 1)))
@test_repr repr(Expr(:quote, Expr(:typed_hcat, Expr(:$, :a), 1)))
@test_repr "Expr(:quote, Expr(:typed_vcat, Expr(:\$, :a), 1))"
@test_repr "Expr(:quote, Expr(:typed_hcat, Expr(:\$, :a), 1))"
@test_repr repr(Expr(:quote, Expr(:typed_vcat, Expr(:$, :a), 1)))
@test_repr repr(Expr(:quote, Expr(:typed_hcat, Expr(:$, :a), 1)))
@test_repr "(a + b)[1 2]"
@test_repr "(-a)[1;]"
@test_repr "(a + b)[1;; 2]"
@test string(Meta.parse("(a + b)[1 2]")) == "(a + b)[1 2]"
@test_repr "(a + b)[x for x = xs]"
@test_repr "(-a)[x for x = xs]"
@test_repr "T[x for x = xs]"

# Printing of :(function f end)
@test sprint(show, :(function f end)) == ":(function f end)"
@test_repr "function g end"

# Printing of :(function (x...) end)
@test startswith(replstr(Meta.parse("function (x...) end")), ":(function (x...,)")

# Printing of (x...) -> x
@test startswith(replstr(Meta.parse("(x...) -> x")), ":((x...,)->")

# Printing of macro definitions
@test sprint(show, :(macro m end)) == ":(macro m end)"
@test_repr "macro m end"
@test sprint(show, Expr(:macro, Expr(:call, :m, :ex), Expr(:block, :m))) ==
      ":(macro m(ex)\n      m\n  end)"
@weak_test_repr """macro identity(ex)
    # line meta
    esc(ex)
end"""
@weak_test_repr """macro m(a,b)
    # line meta
    quote
        # line meta
        \$a + \$b
    end
end"""

# fallback printing + nested quotes and unquotes
@weak_test_repr repr(Expr(:block, LineNumberNode(0, :none),
                     Expr(:exotic_head, Expr(:$, :x))))
@test_repr repr(Expr(:exotic_head, Expr(:call, :+, 1, Expr(:quote, Expr(:$, Expr(:$, :y))))))
@test_repr repr(Expr(:quote, Expr(:$, Expr(:exotic_head, Expr(:call, :+, 1, Expr(:$, :y))))))
@test_repr repr(Expr(:$, Expr(:exotic_head, Expr(:call, :+, 1, Expr(:$, :y)))))
@test_repr "Expr(:block, LineNumberNode(0, :none), Expr(:exotic_head, Expr(:\$, :x)))"
@test_repr "Expr(:exotic_head, Expr(:call, :+, 1, \$y))"
@test_repr "Expr(:exotic_head, Expr(:call, :+, 1, \$\$y))"
@test_repr ":(Expr(:exotic_head, Expr(:call, :+, 1, \$y)))"
@test_repr ":(:(Expr(:exotic_head, Expr(:call, :+, 1, \$\$y))))"
@test repr(Expr(:exotic_head, Expr(:call, :+, 1, :(Expr(:$, :y))))) ==
    ":(\$(Expr(:exotic_head, :(1 + Expr(:\$, :y)))))"
@test repr(Expr(:block, Expr(:(=), :y, 2),
                        Expr(:quote, Expr(:exotic_head,
                                          Expr(:call, :+, 1, Expr(:$, :y)))))) ==
"""
quote
    y = 2
    \$(Expr(:quote, :(\$(Expr(:exotic_head, :(1 + \$(Expr(:\$, :y))))))))
end"""
@test repr(eval(Expr(:block, Expr(:(=), :y, 2),
                        Expr(:quote, Expr(:exotic_head,
                                          Expr(:call, :+, 1, Expr(:$, :y))))))) ==
    ":(\$(Expr(:exotic_head, :(1 + 2))))"

# nested quotes and blocks
@test_repr "Expr(:quote, Expr(:block, :a, :b))"
@weak_test_repr repr(Expr(:quote, Expr(:block, LineNumberNode(0, :none), :a, LineNumberNode(0, :none), :b)))
@test_broken repr(Expr(:quote, Expr(:block, :a, :b))) ==
":(quote
      a
      b
  end)"
@test_repr "Expr(:quote, Expr(:block, :a))"
@weak_test_repr repr(Expr(:quote, Expr(:block, LineNumberNode(0, :none), :a)))
@test_broken repr(Expr(:quote, Expr(:block, :a))) ==
":(quote
      a
  end)"
@test_repr "Expr(:quote, Expr(:block, :(a + b)))"
@weak_test_repr repr(Expr(:quote, Expr(:block, LineNumberNode(0, :none), :(a + b))))
@test_broken repr(Expr(:quote, Expr(:block, :(a + b)))) ==
":(quote
      a + b
  end)"

# QuoteNode + quotes and unquotes
@test_repr "QuoteNode(\$x)"
@test_repr "QuoteNode(\$\$x)"
@test_repr ":(QuoteNode(\$x))"
@test_repr ":(:(QuoteNode(\$\$x)))"
@test repr(QuoteNode(Expr(:$, :x))) == ":(\$(QuoteNode(:(\$(Expr(:\$, :x))))))"
@test repr(QuoteNode(Expr(:quote, Expr(:$, :x)))) == ":(\$(QuoteNode(:(\$(Expr(:quote, :(\$(Expr(:\$, :x)))))))))"
@test repr(Expr(:quote, QuoteNode(Expr(:$, :x)))) == ":(\$(Expr(:quote, :(\$(QuoteNode(:(\$(Expr(:\$, :x)))))))))"
@test repr(Expr(:quote, Expr(:quote, Expr(:foo)))) == ":(\$(Expr(:quote, :(\$(Expr(:quote, :(\$(Expr(:foo)))))))))"

# LineNumberNode as a value in an expression (#57876)
for line in (LineNumberNode(1, :file), LineNumberNode(2, Symbol("REPL[1]")), LineNumberNode(3)),
    ex in (QuoteNode(line), Expr(:quote, line), Expr(:inert, line), Expr(:foo, line, 1))

    for ex in (ex, Expr(:call, :f, ex), QuoteNode(ex), Expr(:quote, ex))
        @test eval(Meta.parse(repr(ex))) == ex
    end
end
@test repr(QuoteNode(LineNumberNode(1, :file))) == ":(\$(QuoteNode(LineNumberNode(1, :file))))"
@test repr(Expr(:quote, LineNumberNode(1, :file))) == ":(\$(Expr(:quote, LineNumberNode(1, :file))))"
@test string(Expr(:call, :f, QuoteNode(LineNumberNode(1, :file)))) == "f(\$(QuoteNode(LineNumberNode(1, :file))))"

# unquoting
@test_repr "\$y"
@test_repr "\$\$y"
@weak_test_repr """
begin
    # line meta
    \$y
end"""
@weak_test_repr """
begin
    # line meta
    \$\$y
end"""
@test_repr ":(\$\$y)"
@test_repr repr(Expr(:$, :y))

# with reference to https://github.com/JuliaLang/julia/commit/9ef17207d5f99c7a0019cbbe0e58f77e7c4c1d21
y856739 = 2
x856739 = :y856739
z856739 = [:a, :b]
@test_repr repr(:(:(f($$x856739))))
@test_broken repr(:(:(f($$x856739)))) == ":(:(f(\$y856739)))"
@test repr(eval(:(:(f($$x856739))))) == ":(f(2))"
@test_repr repr(:(:(f($x856739))))
@test_broken repr(:(:(f($x856739)))) == ":(:(f(\$x856739)))"
@test repr(eval(:(:(f($x856739))))) == ":(f(y856739))"
@test_repr repr(:(:(f($(($z856739)...)))))
@test_broken repr(:(:(f($(($z856739)...))))) == ":(:(f(\$([:a, :b]...))))"
@test repr(eval(:(:(f($(($z856739)...)))))) == ":(f(a, b))"

# string interpolation, if this is what the comment in test_repr function
# definition talk about
@test repr(Expr(:string, "foo", :x, "bar")) == ":(\"foo\$(x)bar\")"
@test Meta.parse(string(Expr(:string, "foo", :x, "bar"))) == Expr(:string, "foo", :x, "bar")
@test repr(Meta.parse("\"foo\$(x)bar\"")) == ":(\"foo\$(x)bar\")"
@test_repr "\"foo\$(x)bar\""

# Printing of macrocall expressions with qualified macroname argument
@test sprint(show, Expr(:macrocall,
                   GlobalRef(Base, Symbol("@m")),
                   LineNumberNode(0, :none), :a, :b)) ==
    ":(#= none:0 =# Base.@m a b)"
@test sprint(show, Expr(:macrocall,
                   Expr(:(.), :Base, Expr(:quote, Symbol("@m"))),
                   LineNumberNode(0, :none), :a, :b)) ==
    ":(#= none:0 =# Base.@m a b)"
@test sprint(show, Expr(:macrocall,
                   Expr(:(.), Base, Expr(:quote, Symbol("@m"))),
                   LineNumberNode(0, :none), :a, :b)) ==
    ":(#= none:0 =# (Base).@m a b)"
@test sprint(show, Expr(:macrocall,
                   Expr(:(.), :Base, QuoteNode(Symbol("@m"))),
                   LineNumberNode(0, :none), :a, :b)) ==
    ":(#= none:0 =# Base.@m a b)"
@test sprint(show, Expr(:macrocall,
                   Expr(:(.), Base, QuoteNode(Symbol("@m"))),
                   LineNumberNode(0, :none), :a, :b)) ==
    ":(#= none:0 =# (Base).@m a b)"

# issue #34080
@test endswith(repr(:(a.b.@c x y)), "a.b.@c x y)")
@test endswith(repr(:((1+2).@x a)), "(1 + 2).@x a)")
@test repr(Expr(:(.),
                Expr(:(.), :Base, QuoteNode(Symbol("Enums"))),
                QuoteNode(Symbol("@enum")))) == ":(Base.Enums.var\"@enum\")"

# Printing of special macro syntaxes
# `a b c`
@test sprint(show, Expr(:macrocall,
                   GlobalRef(Core, Symbol("@cmd")),
                   LineNumberNode(0, :none), "a b c")) == ":(`a b c`)"
@test sprint(show, Expr(:macrocall,
                        Expr(:(.), :Core, Expr(:quote, Symbol("@cmd"))),
                        LineNumberNode(0, :none), "a b c")) == ":(#= none:0 =# Core.@cmd \"a b c\")"
@test sprint(show, Expr(:macrocall,
                        Expr(:(.), Core, Expr(:quote, Symbol("@cmd"))),
                        LineNumberNode(0, :none), "a b c")) == ":(#= none:0 =# (Core).@cmd \"a b c\")"
@test sprint(show, Expr(:macrocall,
                        Expr(:(.), :Core, QuoteNode(Symbol("@cmd"))),
                        LineNumberNode(0, :none), "a b c")) == ":(#= none:0 =# Core.@cmd \"a b c\")"
@test sprint(show, Expr(:macrocall,
                        Expr(:(.), Core, QuoteNode(Symbol("@cmd"))),
                        LineNumberNode(0, :none), "a b c")) == ":(#= none:0 =# (Core).@cmd \"a b c\")"
@test_repr "`a b c`"
@test sprint(show, Meta.parse("`a b c`")) == ":(`a b c`)"
@test_repr "`echo \\`x\\` \\\\\\``"
# a"b" and a"b"c
@test_repr "a\"b\""
@test_repr "a\"b\"c"
@test_repr "aa\"b\""
@test_repr "a\"b\"cc"
@test sprint(show, Meta.parse("a\"b\"")) == ":(a\"b\")"
@test sprint(show, Meta.parse("a\"b\"c")) == ":(a\"b\"c)"
@test sprint(show, Meta.parse("aa\"b\"")) == ":(aa\"b\")"
@test sprint(show, Meta.parse("a\"b\"cc")) == ":(a\"b\"cc)"
@test sprint(show, Meta.parse("a\"\"\"issue \"35305\" \"\"\"")) == ":(a\"issue \\\"35305\\\" \")"
@test sprint(show, Meta.parse("a\"\$\"")) == ":(a\"\$\")"
@test sprint(show, Meta.parse("a\"\\b\"")) == ":(a\"\\b\")"
# 11111111111111111111, 0xfffffffffffffffff, 1111...many digits...
@test sprint(show, Meta.parse("11111111111111111111")) == ":(11111111111111111111)"
# @test_repr "Base.@int128_str \"11111111111111111111\""
@test sprint(show, Meta.parse("Base.@int128_str \"11111111111111111111\"")) ==
    ":(#= none:1 =# Base.@int128_str \"11111111111111111111\")"
@test sprint(show, Meta.parse("11111111111111111111")) == ":(11111111111111111111)"
@test sprint(show, Meta.parse("0xfffffffffffffffff")) == ":(0xfffffffffffffffff)"
@test sprint(show, Meta.parse("11111111111111111111111111111111111111111111111111111111111111")) ==
":(11111111111111111111111111111111111111111111111111111111111111)"

# Issue #15765 printing of continue and break
@test sprint(show, :(continue)) == ":(continue)"
@test sprint(show, :(break)) == ":(break)"
@test_repr "continue"
@test_repr "break"

let x = [], y = [], z = Base.ImmutableDict(x => y)
    push!(x, y)
    push!(y, x)
    push!(y, z)
    @test replstr(x) == "1-element Vector{Any}:\n Any[Any[#= circular reference @-2 =#], Base.ImmutableDict{Vector{Any}, Vector{Any}}([#= circular reference @-3 =#] => [#= circular reference @-2 =#])]"
    @test replstr(x, :color => true) == "1-element Vector{Any}:\n Any[Any[\e[33m#= circular reference @-2 =#\e[39m], Base.ImmutableDict{Vector{Any}, Vector{Any}}([\e[33m#= circular reference @-3 =#\e[39m] => [\e[33m#= circular reference @-2 =#\e[39m])]"
    @test repr(z) == "Base.ImmutableDict{Vector{Any}, Vector{Any}}([Any[Any[#= circular reference @-2 =#], Base.ImmutableDict{Vector{Any}, Vector{Any}}(#= circular reference @-3 =#)]] => [Any[Any[#= circular reference @-2 =#]], Base.ImmutableDict{Vector{Any}, Vector{Any}}(#= circular reference @-2 =#)])"
    @test sprint(dump, x) == """
        Array{Any}((1,))
          1: Array{Any}((2,))
            1: Array{Any}((1,))#= circular reference @-2 =#
            2: Base.ImmutableDict{Vector{Any}, Vector{Any}}
              parent: Base.ImmutableDict{Vector{Any}, Vector{Any}}
                parent: #undef
                key: #undef
                value: #undef
              key: Array{Any}((1,))#= circular reference @-3 =#
              value: Array{Any}((2,))#= circular reference @-2 =#
        """
    dz = sprint(dump, z)
    @test 10 < countlines(IOBuffer(dz)) < 40
    @test sum(Returns(1), eachmatch(r"circular reference", dz)) == 4
end

# issue #37522: a callable struct that contains itself
struct Callable37522 <: Function
    x::Any
end
let d = Dict{Any, Any}(), v = [], T = "$(curmod_prefix)Callable37522"
    d[2] = Callable37522(d)
    @test repr(d[2]) == "$T(Dict{Any, Any}(2 => $T(#= circular reference @-2 =#)))"
    push!(v, sin ∘ Callable37522(v))
    @test repr(v[1].inner) == "$T(Any[sin ∘ $T(#= circular reference @-2 =#)])"
end

# PR 16221
# Printing of upper and lower bound of a TypeVar
@test string(TypeVar(:V, Signed, Real)) == "Signed<:V<:Real"
# Printing of primary type in type parameter place should not show the type
# parameter names.
@test string(Array) == "Array"
@test string(Tuple{Array}) == "Tuple{Array}"

# PR #16651
@test !occursin("\u2026", repr(fill(1.,10,10)))
@test occursin("\u2026", sprint((io, x) -> show(IOContext(io, :limit => true), x), fill(1.,30,30)))

let io = IOBuffer()
    ioc = IOContext(io, :limit => true)
    @test sprint(show, ioc) == "IOContext($(sprint(show, ioc.io)))"
end

@testset "PR 17117: print_array" begin
    s = IOBuffer(Vector{UInt8}(), read=true, write=true)
    Base.print_array(s, [1, 2, 3])
    @test String(take!(s)) == " 1\n 2\n 3"
    close(s)
    s2 = IOBuffer(Vector{UInt8}(), read=true, write=true)
    z = zeros(0,0,0,0,0,0,0,0)
    Base.print_array(s2, z)
    @test String(take!(s2)) == ""
    close(s2)
end

module M30442
    struct T end
end
@testset "Dump types" begin
    let repr = sprint(dump, :(x = 1))
        @test repr == "Expr\n  head: Symbol =\n  args: Array{Any}((2,))\n    1: Symbol x\n    2: $Int 1\n"
    end
    let repr = sprint(dump, Pair{String,Int64})
        @test repr == "struct Pair{String, Int64} <: Any\n  first::String\n  second::Int64\n"
    end
    let repr = sprint(dump, Tuple)
        @test repr == "Tuple <: Any\n"
    end
    let repr = sprint(dump, Int64)
        @test repr == "primitive type Int64 <: Signed\n"
    end
    let repr = sprint(dump, Any)
        @test repr == "abstract type Any\n"
    end
    let repr = sprint(dump, Integer)
        @test occursin("abstract type Integer <: Real", repr)
        @test !occursin("Any", repr)
    end
    let repr = sprint(dump, Union{Integer, Float32})
        @test repr == "Union{Integer, Float32}\n" || repr == "Union{Float32, Integer}\n"
    end

    let repr = sprint(show, Union{String, M30442.T})
        @test repr == "Union{$(curmod_prefix)M30442.T, String}" ||
              repr == "Union{String, $(curmod_prefix)M30442.T}"
    end
    let repr = sprint(dump, Ptr{UInt8}(UInt(1)))
        @test repr == "Ptr{UInt8}($(Base.repr(UInt(1))))\n"
    end
    let repr = sprint(show, UInt(42); context=(:hexunsigned => false))
        @test repr == "$(UInt)(42)"
    end
    let repr = sprint(show, UInt16[1, 2]; context=(:hexunsigned => false))
        @test repr == "UInt16[1, 2]"
    end
    let repr = sprint(dump, Core.svec())
        @test repr == "empty SimpleVector\n"
    end
    let repr = sprint(dump, sin)
        @test repr == "sin (function of type typeof(sin))\n"
    end
    let repr = sprint(dump, Test)
        @test repr == "Module Test\n"
    end
    let repr = sprint(dump, nothing)
        @test repr == "Nothing nothing\n"
    end
    let a = Vector{Any}(undef, 10000)
        a[2] = "elemA"
        a[4] = "elemB"
        a[11] = "elemC"
        repr = sprint(dump, a; context=(:limit => true), sizehint=0)
        @test repr == "Array{Any}((10000,))\n  1: #undef\n  2: String \"elemA\"\n  3: #undef\n  4: String \"elemB\"\n  5: #undef\n  ...\n  9996: #undef\n  9997: #undef\n  9998: #undef\n  9999: #undef\n  10000: #undef\n"
    end
    @test occursin("NamedTuple", sprint(dump, NamedTuple))

    # issue 36495, dumping a partial NamedTupled shouldn't error
    @test occursin("NamedTuple", sprint(dump, NamedTuple{(:foo,:bar)}))
end
# issue #17338
@test repr(Core.svec(1, 2)) == "svec(1, 2)"

# showing generator and comprehension expressions
@test repr(:(x for x in y for z in w)) == ":((x for x = y for z = w))"
@test repr(:(x for x in y if aa for z in w if bb)) == ":((x for x = y if aa for z = w if bb))"
@test repr(:([x for x = y])) == ":([x for x = y])"
@test repr(:([x for x = y if z])) == ":([x for x = y if z])"
@test repr(:(z for z = 1:5, y = 1:5)) == ":((z for z = 1:5, y = 1:5))"
@test_repr "(x for i in a, b in c)"
@test_repr "(x for a in b, c in d for e in f)"
# several iterators in one `for` that has a filter (issue #19381)
@test repr(:(x for a in b, c in d if e)) == ":((x for a = b, c = d if e))"
@test repr(:([x for a in b, c in d if e])) == ":([x for a = b, c = d if e])"
@test repr(:(T[x for a in b if c for d in e, f in g, h in i if j])) ==
    ":(T[x for a = b if c for d = e, f = g, h = i if j])"
@test_repr "(x for a in b, c in d if e for f in g, h in (y for y in i, z in j if k) if l)"

for op in (:(.=), :(.+=), :(.&=))
    @test repr(Meta.parse("x $op y")) == ":(x $op y)"
end

# the iterator of a generator or loop needs parentheses, unless it binds tighter than a comparison
@testset "($itr) as an iterator" for itr in (
        "a = b", "a => b", "a -> b", "a --> b", "a → b", "a || b", "a && b", "a .&& b",
        "a < b", "a .== b", "a < b <= c", "a in b", "a isa T", "a <: b")
    for s in ("(x for i in ($itr))", "[x for i in ($itr) if c]", "T[x for i in a, j in ($itr)]",
              "(x for i in ($itr) for j in ($itr) if c)",
              "for i in ($itr); x; end", "for i in ($itr), j in ($itr); x; end")
        test_repr(s, true)
    end
end
@test string(:(x for i in (a || b) if c || d)) == "(x for i = (a || b) if c || d)"
@test string(:([x for i in a |> f, j in 1:n + 1, k in !b])) == "[x for i = a |> f, j = 1:n + 1, k = !b]"
@test string(Expr(:let, :(i = (a || b)), Expr(:block))) == "let i = a || b\nend"

# pretty-printing of compact broadcast expressions (#17289)
@test repr(:(f.(X, Y))) == ":(f.(X, Y))"
@test repr(:(f.(X))) == ":(f.(X))"
@test repr(:(f.())) == ":(f.())"
# broadcasted operators (#26517)
@test_repr ":(y .= (+).(x, (*).(3, sin.(x))))"
@test repr(:(y .= (+).(x, (*).(3, (sin).(x))))) == ":(y .= (+).(x, (*).(3, sin.(x))))"

# pretty-printing of other `.` exprs
test_repr("a.b")
test_repr("a.in")
test_repr(":a.b")
test_repr("a.:+")
test_repr("(+).a")
test_repr("(+).:-")
test_repr("(!).:~")
test_repr("a.:(begin
        #= none:3 =#
    end)", true)
test_repr("a.:(=)")
test_repr("a.:(:)")
test_repr("(:).a")
# `a.$b` has a QuoteNode as its field, `a.:($b)` a :quote (#37651)
for field in ("\$b", ":(\$b)", "\$(b + c)", "\$(\$b)", ":(\$\$b)", ":(b + \$c)", ":(:(\$b))",
              ":(b.\$c)", ":(b.:(\$c))", "\$b.\$c", "\$b(1)", "\$b[1]"),
    str in ("a.$field", ":(a.$field)", "f(a.$field)")

    ex = Meta.parse(str)
    @test string(ex) == str
    @test eval(Meta.parse(repr(ex))) == ex
end
for x in (Expr(:$, :b), Expr(:$, Expr(:foo)), :(b + c), Expr(:foo), Expr(:quote, Expr(:foo)),
          QuoteNode(:b), QuoteNode(:(b + c)), QuoteNode(Expr(:$, :b)))
    for q in (QuoteNode(x), Expr(:quote, x)),
        ex in (Expr(:., :a, q), Expr(:., :a, Expr(:quote, Expr(:., :b, q))))

        @test eval(Meta.parse(repr(ex))) == ex
    end
end
@test repr(Meta.parse("a.\$b")) == ":(a.\$(:(\$(Expr(:\$, :b)))))"
@test repr(Meta.parse("a.:(\$b)")) == ":(a.:(\$b))"
@test repr(Meta.parse("a.:(b + c)")) == ":(a.:(b + c))"
@test eval(eval(Meta.parse(repr(:`ls x y`)))) == `ls x y`
@test repr(Expr(:., :a, :b, :c)) == ":(\$(Expr(:., :a, :b, :c)))"
@test repr(Expr(:., :a, :b)) == ":(\$(Expr(:., :a, :b)))"
@test repr(Expr(:., :a)) == ":(\$(Expr(:., :a)))"
@test repr(Expr(:.)) == ":(\$(Expr(:.)))"
@test repr(GlobalRef(Main, :a)) == ":(Main.a)"
@test repr(GlobalRef(Main, :in)) == ":(Main.in)"
@test repr(GlobalRef(Main, :+)) == ":(Main.:+)"
@test repr(GlobalRef(Main, :(:))) == ":(Main.:(:))"

# Operators that need parentheses after a `:`
for op in ("==", "===", "=>", "==₁", "===₁", "=>₁", "==′′", "..")
    opsym = Symbol(op)
    @test repr(opsym) == ":($op)"
    @test eval(Meta.parse(repr(opsym))) === opsym
    @test_repr "a.:($op)"
    @test_repr "a.:($op).(x)"
    @test_repr "f(:($op))"
    @test repr(GlobalRef(Main, opsym)) == ":(Main.:($op))"
    @test repr(Expr(:., GlobalRef(Main, opsym), Expr(:tuple, :x))) == ":(Main.:($op).(x))"
end
for op in ("!=₁", "<=₁", ".==", ".==₁", "-->₁", "≡")
    @test repr(Symbol(op)) == ":$op"
    @test_repr "a.:$op.(x)"
end

# Test compact printing of homogeneous tuples
@test repr(NTuple{7,Int64}) == "NTuple{7, Int64}"
@test repr(Tuple{Float64, Float64, Float64, Float64}) == "NTuple{4, Float64}"
@test repr(Tuple{Float32, Float32, Float32}) == "Tuple{Float32, Float32, Float32}"
@test repr(Tuple{String, Int64, Int64, Int64}) == "Tuple{String, Int64, Int64, Int64}"
@test repr(Tuple{String, Int64, Int64, Int64, Int64}) == "Tuple{String, Vararg{Int64, 4}}"
@test repr(NTuple) == "NTuple{N, T} where {N, T}"
@test repr(Tuple{NTuple{N}, Vararg{NTuple{N}, 4}} where N) == "NTuple{5, NTuple{N, T} where T} where N"
@test repr(Tuple{Float64, NTuple{N}, Vararg{NTuple{N}, 4}} where N) == "Tuple{Float64, Vararg{NTuple{N, T} where T, 5}} where N"
@test repr(Tuple{String, Vararg}) == "Tuple{String, Vararg}"
@test repr(Tuple{String, Vararg{Any}}) == "Tuple{String, Vararg}"
@test repr(Tuple{String, Vararg{Any, N}} where N) == "Tuple{String, Vararg{Any, N}} where N"
@test repr(Vararg{Any}) == "Vararg{Any}"

# Test printing of NamedTuples using the macro syntax
@test repr(@NamedTuple{kw::Int64}) == "@NamedTuple{kw::Int64}"
@test repr(@NamedTuple{kw::Union{Float64, Int64}, kw2::Int64}) == "@NamedTuple{kw::Union{Float64, Int64}, kw2::Int64}"
@test repr(@NamedTuple{kw::@NamedTuple{kw2::Int64}}) == "@NamedTuple{kw::@NamedTuple{kw2::Int64}}"
@test repr(@NamedTuple{kw::NTuple{7, Int64}}) == "@NamedTuple{kw::NTuple{7, Int64}}"
@test repr(@NamedTuple{a::Float64, b}) == "@NamedTuple{a::Float64, b}"
@test repr(@NamedTuple{var"#"::Int64}) == "@NamedTuple{var\"#\"::Int64}"
@test repr(@NamedTuple{var"+"::Int64, var"end"::Int64, in::Int64}) == "@NamedTuple{var\"+\"::Int64, var\"end\"::Int64, in::Int64}"
# issue #60252. some abstract namedtuples cannot use this format
@test repr(NamedTuple{(:a, :b), NTuple{N, Int64}} where N) == "NamedTuple{(:a, :b), NTuple{N, Int64}} where N"

# Test general printing of `Base.Pairs` (it should not use the `@Kwargs` macro syntax)
@test repr(@Kwargs{init::Int}) == "Base.Pairs{Symbol, $Int, Nothing, @NamedTuple{init::$Int}}"

@testset "issue #42931" begin
    @test repr(NTuple{4, :A}) == "Tuple{:A, :A, :A, :A}"
    @test repr(NTuple{3, :A}) == "Tuple{:A, :A, :A}"
    @test repr(NTuple{2, :A}) == "Tuple{:A, :A}"
    @test repr(NTuple{1, :A}) == "Tuple{:A}"
    @test repr(NTuple{0, :A}) == "Tuple{}"

    @test repr(Tuple{:A, :A, :A, :B}) == "Tuple{:A, :A, :A, :B}"
    @test repr(Tuple{:A, :A, :A, :A}) == "Tuple{:A, :A, :A, :A}"
    @test repr(Tuple{:A, :A, :A}) == "Tuple{:A, :A, :A}"
    @test repr(Tuple{:A}) == "Tuple{:A}"
    @test repr(Tuple{}) == "Tuple{}"

    @test repr(Tuple{Vararg{N, 10}} where N) == "NTuple{10, N} where N"
    @test repr(Tuple{Vararg{10, N}} where N) == "Tuple{Vararg{10, N}} where N"
end

# Test that REPL/mime display of invalid UTF-8 data doesn't throw an exception:
@test isa(repr("text/plain", String(UInt8[0x00:0xff;])), String)

# don't use julia-specific `f` in Float32 printing (PR #18053)
@test sprint(print, 1f-7) == "1.0e-7"
@test string(1f-7) == "1.0e-7"

let d = TextDisplay(IOBuffer())
    @test_throws MethodError display(d, "text/foobar", [3 1 4])
    try
        display(d, "text/foobar", [3 1 4])
    catch e
        @test e.f == show
    end
end

struct RecordingDisplay <: AbstractDisplay
    log::Vector{Any}
end
RecordingDisplay() = RecordingDisplay(Any[])
Base.display(d::RecordingDisplay, x::Int) = (push!(d.log, x); :plain)
Base.display(d::RecordingDisplay, ::MIME"text/foo", x) = (push!(d.log, x); :foo)
# `display(::AmbiguousDisplay, ::AmbiguouslyDisplayed)` is ambiguous, also with a MIME type.
abstract type AbstractAmbiguousDisplay <: AbstractDisplay end
struct AmbiguousDisplay <: AbstractAmbiguousDisplay end
struct AmbiguouslyDisplayed end
Base.display(::AmbiguousDisplay, x) = nothing
Base.display(::AmbiguousDisplay, ::MIME, x) = nothing
Base.display(::AbstractAmbiguousDisplay, ::AmbiguouslyDisplayed) = nothing
Base.display(::AbstractAmbiguousDisplay, ::MIME, ::AmbiguouslyDisplayed) = nothing
# Fails the way a display does when it can't handle a value, so lower displays get a turn.
struct RejectingDisplay <: AbstractDisplay end
Base.display(::RejectingDisplay, x) = show(devnull, MIME("image/x-none"), x)
Base.display(::RejectingDisplay, m::MIME, x) = throw(MethodError(display, (m, x)))
struct BrokenDisplay <: AbstractDisplay end
Base.display(::BrokenDisplay, x) = error("broken display")
Base.display(::BrokenDisplay, ::MIME, x) = error("broken display")
# Types whose `show` methods end in a MethodError
abstract type AbstractAmbiguousShow end
struct AmbiguousShow <: AbstractAmbiguousShow end
Base.show(::IO, ::AmbiguousShow) = nothing
Base.show(::IOBuffer, ::AbstractAmbiguousShow) = nothing
struct BrokenShow end
Base.show(io::IO, ::BrokenShow) = (print(io, "partial "); show(io, MIME("image/x-none"), 1))
struct ForwardingShow end
Base.show(io::IO, ::ForwardingShow) = print(io, "text")
Base.show(io::IO, m::MIME"image/x-none", ::ForwardingShow) = show(io, m, 1)

# Which display in the stack handles each way of displaying and redisplaying a value
@testset "display stack" begin
    saved = copy(Base.Multimedia.displays)
    empty!(Base.Multimedia.displays)
    try
        @test !displayable("text/foo")
        @test_throws MethodError display(1)
        @test_throws MethodError redisplay(1)

        lower, upper = RecordingDisplay(), RecordingDisplay()
        pushdisplay(lower)
        pushdisplay(upper)
        @test displayable("text/foo") && displayable(MIME("text/foo"))
        @test displayable(upper, "text/foo") && !displayable(upper, "text/bar")
        @test !displayable("text/bar")

        forms = (display => :plain, redisplay => :plain,
                 ((x -> f("text/foo", x)) => :foo for f in (display, redisplay))...,
                 ((x -> f(MIME("text/foo"), x)) => :foo for f in (display, redisplay))...)
        for (f, result) in forms
            empty!(upper.log)
            @test f(1) === result
            @test upper.log == [1]
            @test isempty(lower.log)
        end
        @test redisplay(lower, 2) === :plain
        @test redisplay(lower, "text/foo", 3) === :foo
        @test redisplay(lower, MIME("text/foo"), 4) === :foo
        @test lower.log == [2, 3, 4]

        # No display in the stack takes the value or the MIME type.
        for f in (display, redisplay)
            @test_throws MethodError f(1.5)
            @test_throws MethodError f("text/bar", 1)
            @test_throws MethodError f(MIME("text/bar"), 1)
        end

        # If the call of `display` is ambiguous, lower displays get a turn, and the error says so.
        pushdisplay(AmbiguousDisplay())
        let x = AmbiguouslyDisplayed()
            for f in (display, redisplay)
                @test_throws ["display(::", "AmbiguousDisplay, ::", "AmbiguouslyDisplayed) is ambiguous"] f(x)
                for mime in ("text/bar", MIME("text/bar"))
                    @test_throws ["display(::", "AmbiguousDisplay, ::MIME{Symbol(\"text/bar\")}, ::",
                                  "AmbiguouslyDisplayed) is ambiguous"] f(mime, x)
                end
                @test f("text/foo", x) === f(MIME("text/foo"), x) === :foo
            end
        end
        @test popdisplay() === AmbiguousDisplay()

        # A display that can't handle the value passes it down, other errors are not hidden.
        pushdisplay(RejectingDisplay())
        for (f, result) in forms
            empty!(upper.log)
            @test f(1) === result
            @test upper.log == [1]
        end
        popdisplay()
        pushdisplay(BrokenDisplay())
        for f in (display, redisplay)
            @test_throws "broken display" f(1)
            @test_throws "broken display" f("text/foo", 1)
        end
        @test popdisplay() === BrokenDisplay()

        # The topmost copy is the one removed, and displays not in the stack are an error.
        pushdisplay(lower)
        @test popdisplay(lower) === lower
        @test Base.Multimedia.displays == [lower, upper]
        @test_throws KeyError popdisplay(RecordingDisplay())
        @test popdisplay(lower) === lower
        @test Base.Multimedia.displays == [upper]

        # A MethodError from inside `show` is reported as it is, and no other display is tried (#18221).
        empty!(Base.Multimedia.displays)
        lower, upper = TextDisplay(IOBuffer()), TextDisplay(IOBuffer())
        pushdisplay(lower)
        pushdisplay(upper)
        for f in (display, redisplay)
            @test_throws ["show(::IOBuffer, ::", "AmbiguousShow) is ambiguous"] f(AmbiguousShow())
            @test_throws "no method matching show(::IOBuffer, ::MIME" f(BrokenShow())
            @test takestring!(upper.io) == "partial "
            @test isempty(takestring!(lower.io))
        end

        # A value that can't be shown as the display's MIME type is passed down, also if it has a
        # method that forwards to one without. The last display's error is the one reported.
        @test popdisplay() === upper
        pushdisplay(RejectingDisplay())
        for f in (display, redisplay)
            f(1.5)
            f(ForwardingShow())
            @test takestring!(lower.io) == "1.5\ntext\n"
        end
        popdisplay(lower)
        for f in (display, redisplay)
            @test_throws "no method matching show(" f(1.5)
        end
    finally
        empty!(Base.Multimedia.displays)
        append!(Base.Multimedia.displays, saved)
    end

    # A file stream holds output back until flushed, so this shows the flush reaches it.
    mktemp() do path, io
        d = TextDisplay(io)
        display(d, 1)
        flush(d)
        @test read(path, String) == "1\n"
        close(d)
        @test !isopen(io)
    end
end

struct BinaryShow end
Base.show(io::IO, ::MIME"image/png", ::BinaryShow) = write(io, 0x01, 0x02)
@testset "binary and text MIME types" begin
    @test istextmime("text/anything")
    @test istextmime("image/svg+xml")
    @test istextmime(MIME("application/json"))
    @test !istextmime("image/png")
    @test repr("image/png", BinaryShow()) == [0x01, 0x02]
    bytes = [0x03]
    @test repr("image/png", bytes) === bytes
    @test repr("application/json", "{}") == "{}"
end

struct TypeWith4Params{a,b,c,d}
end
@test endswith(string(TypeWith4Params{Int8,Int8,Int8,Int8}), "TypeWith4Params{Int8, Int8, Int8, Int8}")

# issues #20332 and #20781
struct T20332{T}
end

(::T20332{T})(x) where T = 0

let m = which(T20332{Int}(), (Int,)),
    mi = Core.Compiler.specialize_method(m, Tuple{T20332{T}, Int} where T, Core.svec())
    # test that this doesn't throw an error
    @test occursin("MethodInstance for", repr(mi))
    # issue #41928
    str = sprint(mi; context=:color=>true) do io, mi
        printstyled(io, mi; color=:light_cyan)
    end
    @test !occursin("\U1b[0m", str)
end

@test sprint(show, Main) == "Main"

@test sprint(Base.show_supertypes, Int64) == "Int64 <: Signed <: Integer <: Real <: Number <: Any"
@test sprint(Base.show_supertypes, Vector{String}) == "Vector{String} <: DenseVector{String} <: AbstractVector{String} <: Any"

# static_show

function static_shown(x; func_sig::Bool=false)
    p = Pipe()
    Base.link_pipe!(p, reader_supports_async=true, writer_supports_async=true)
    if func_sig
        ccall(:jl_static_show_func_sig, Csize_t, (Ptr{Cvoid}, Any), p.in, x)
    else
        ccall(:jl_static_show, Csize_t, (Ptr{Cvoid}, Any), p.in, x)
    end
    @async close(p.in)
    return read(p.out, String)
end

# Test for PR 17803
@test static_shown(Int128(-1)) == "Int128(0xffffffffffffffffffffffffffffffff)"

# Ignore unused high bits when statically showing odd-bit primitives.
primitive type StaticShowUInt63 63 end
let m = Memory{StaticShowUInt63}(undef, 1)
    GC.@preserve m unsafe_store!(Ptr{UInt64}(pointer(m)), typemax(UInt64))
    shown = static_shown(m)
    @test occursin("StaticShowUInt63(0x7fffffffffffffff)", shown)
    @test !occursin("StaticShowUInt63(0xffffffffffffffff)", shown)
end
# ... and padding bytes: sizeof is 4 for these, with 1 resp. 2 bytes of padding
primitive type StaticShowUInt24 24 end
primitive type StaticShowUInt17 17 end
let m = Memory{StaticShowUInt24}(undef, 1), m17 = Memory{StaticShowUInt17}(undef, 1)
    GC.@preserve m unsafe_store!(Ptr{UInt32}(pointer(m)), typemax(UInt32))
    @test occursin("StaticShowUInt24(0xffffff)", static_shown(m))
    GC.@preserve m17 unsafe_store!(Ptr{UInt32}(pointer(m17)), typemax(UInt32))
    @test occursin("StaticShowUInt17(0x01ffff)", static_shown(m17))
end

# `Type{Union{}}` is stored inline as `typeof(Union{})`
struct StaticShowBottom
    a::Type{Union{}}
    b::Union{Type{Union{}},Int16}
end
@test endswith(static_shown(StaticShowBottom(Union{}, Union{})), "StaticShowBottom(a=Union{}, b=Union{})")
@test endswith(static_shown(StaticShowBottom(Union{}, Int16(1))), "StaticShowBottom(a=Union{}, b=Int16(1))")
@test static_shown((Union{}, 1)) == "(Union{}, 1)"
@test endswith(static_shown(Memory{Type{Union{}}}(undef, 2)), "[Union{}, Union{}]")
@test endswith(static_shown(Memory{Type{Union{}}}(undef, 3)), "[Union{}, ...]")
@test endswith(static_shown(fill!(Memory{Union{Type{Union{}},Nothing}}(undef, 3), Union{})), "[Union{}, Union{}, Union{}]")
@test endswith(static_shown(fill!(Memory{Union{Type{Union{}},Int16}}(undef, 1), Union{})), "[Union{}]")

# PR #22160
@test static_shown(:aa) == ":aa"
# (a name that is not an identifier is shown as `var"..."`, operators too)
@test static_shown(:+) == ":var\"+\""
@test static_shown(://) == ":var\"//\""
@test static_shown(://=) == ":var\"//=\""
@test static_shown(Symbol("")) == ":var\"\""
@test static_shown(Symbol("a/b")) == ":var\"a/b\""
@test static_shown(Symbol("a-b")) == ":var\"a-b\""
@test static_shown(UnionAll) == "UnionAll"
@test static_shown(QuoteNode(:x)) == ":(:x)"
@test static_shown(:!) == ":var\"!\""
@test static_shown("\"") == "\"\\\"\""
@test static_shown("\$") == "\"\\\$\""
@test static_shown("\\") == "\"\\\\\""
@test static_shown("a\x80b") == "\"a\\x80b\""
@test static_shown("a\x80\$\\b") == "\"a\\x80\\\$\\\\b\""
@test static_shown(GlobalRef(Main, :var"a#b")) == "Main.var\"a#b\""
@test static_shown(GlobalRef(Main, :+)) == "Main.var\"+\""
@test static_shown((a = 3, ! = 4, var"a b" = 5)) == "(a=3, var\"!\"=4, var\"a b\"=5)"

# PR #38049
@test static_shown(sum) == "Base.sum"
@test static_shown(+) == "Base.var\"+\""
@test static_shown(typeof(+)) == "typeof(Base.var\"+\")"

struct var"#X#" end
var"#f#"() = 2
struct var"%X%" end  # Invalid name without '#'

# (Just to make this test more sustainable,) we don't necessarily need to test the exact
# output format, just ensure that it prints at least the parts we expect:
@test occursin(".var\"#X#\"", static_shown(var"#X#"))  # Leading `.` tests it printed a module name.
@test occursin(r"Set{var\"[^\"]+\"} where var\"[^\"]+\"", static_shown(Set{<:Any}))

# `_` can't be used as a value, so a type variable with this name is shown with a number
@testset "static_show() of a type variable named $name" for name in ("_", "__")
    a, b, c = TypeVar(Symbol(name)), TypeVar(Symbol(name)), TypeVar(Symbol(name), Integer)
    d = TypeVar(Symbol(name), Ref{a})
    @testset for (ty, str) in (
            UnionAll(a, Pair{a, a}) => "Pair{_1, _1} where _1",
            UnionAll(c, Ref{c}) => "Ref{_1} where _1<:Integer",
            UnionAll(a, UnionAll(b, Pair{b, a})) => "Pair{_2, _1} where _2 where _1",
            UnionAll(a, UnionAll(d, Pair{a, d})) => "Pair{_1, _2} where _2<:Ref{_1} where _1",
            # side by side, and the same variable twice
            UnionAll(a, Pair{UnionAll(b, Pair{a, b}), UnionAll(c, Pair{a, c})}) =>
                "Pair{Pair{_1, _2} where _2, Pair{_1, _2} where _2<:Integer} where _1",
            UnionAll(a, Pair{a, UnionAll(a, Pair{a, a})}) =>
                "Pair{_1, Pair{_1, _1} where _1} where _1",
        )
        str = replace(str, "_" => name)
        @test static_shown(ty) == str
        @test ty == eval(Meta.parse(str))
    end
    @test static_shown(UnionAll(a, UnionAll(d, Tuple{typeof(sin), a, d})); func_sig=true) ==
        replace("sin(_1, _2) where {_1, _2<:Ref{_1}}", "_" => name)
end

# Test that static_shown is returning valid, correct julia expressions
@testset "static_show() prints valid julia" begin
    @testset for v in (
            var"#X#",
            var"#X#"(),
            var"%X%",
            var"%X%"(),
            Vector,
            Vector{<:Any},
            Vector{var"#X#"},
            +,
            typeof(+),
            var"#f#",
            typeof(var"#f#"),

            # Integers should round-trip (#52677)
            1, UInt(1),
            Int8(1),  Int16(1),  Int32(1),  Int64(1),
            UInt8(1), UInt16(1), UInt32(1), UInt64(1),

            # Float round-trip
            Float16(1),                  Float32(1),                  Float64(1),
            Float16(1.5),                Float32(1.5),                Float64(1.5),
            Float16(0.4893243538921085), Float32(0.4893243538921085), Float64(0.4893243538921085),
            # Examples that require the full 5, 9, and 17 digits of precision
            Float16(0.00010014),         Float32(1.00000075f-36),     Float64(-1.561051336605761e-182),
            floatmax(Float16),           floatmax(Float32),           floatmax(Float64),
            floatmin(Float16),           floatmin(Float32),           floatmin(Float64),
            Float16(0.0),                0.0f0,                       0.0,
            Float16(-0.0),               -0.0f0,                      -0.0,
            Inf16,                       Inf32,                       Inf,
            -Inf16,                      -Inf32,                      -Inf,
            nextfloat(Float16(0)),       nextfloat(Float32(0)),       nextfloat(Float64(0)),
            NaN16,                       NaN32,                       NaN,
            Float16(1e3),                1f7,                         1e16,
            Float16(-1e3),               -1f7,                        -1e16,
            Float16(1e4),                1f8,                         1e17,
            Float16(-1e4),               -1f8,                        -1e17,

            # Pointers should round-trip
            Ptr{Cvoid}(0), Ptr{Cvoid}(typemax(UInt)), Ptr{Any}(0), Ptr{Any}(typemax(UInt)),

            # :var"" escaping rules differ from strings (#58484)
            :foo,
            :var"bar baz",
            :var"a $b",         # No escaping for $ in raw string
            :var"a\b",          # No escaping for backslashes in middle
            :var"a\\",          # Backslashes must be escaped at the end
            :var"a\\\\",
            :var"a\"b",
            :var"a\"",
            :var"\\\"",
            :+, :var"+-", ://, :!,
            :(=), :(:), :(::),  # Requires quoting
            Symbol("a\nb"),

            Val(Float16(1.0)), Val(1f0),      Val(1.0),
            Val(:abc),         Val(:(=)),     Val(:var"a\b"),
            Val(:+),           (a = 3, ! = 4),

            Val(1),       Val(Int8(1)),  Val(Int16(1)),  Val(Int32(1)),  Val(Int64(1)),  Val(Int128(1)),
            Val(UInt(1)), Val(UInt8(1)), Val(UInt16(1)), Val(UInt32(1)), Val(UInt64(1)), Val(UInt128(1)),

            # BROKEN
            # Symbol("a\xffb"),
            # User-defined primitive types
            # Non-canonical NaNs
            # BFloat16
        )
        @test v === eval(Meta.parse(static_shown(v)))
    end
end

# Nested type variables with the same name must not be mixed up (#58588)
@testset "static_show() of type variables with the same name" begin
    A, B, T1 = TypeVar(:T), TypeVar(:T), TypeVar(:T1)
    ref(var::TypeVar, body) = Ref{UnionAll(var, body)}
    @testset for (ty, str) in (
            UnionAll(A, ref(B, Pair{B, Ref{A}})) => "Ref{Pair{T1, Ref{T}} where T1} where T",
            # the name with a number can be in use, too
            UnionAll(T1, ref(A, ref(B, Pair{Pair{T1, A}, B}))) =>
                "Ref{Ref{Pair{Pair{T1, T}, T2} where T2} where T} where T1",
            UnionAll(A, ref(B, ref(T1, Pair{Pair{A, B}, T1}))) =>
                "Ref{Ref{Pair{Pair{T, T1}, T11} where T11} where T1} where T",
            let D = TypeVar(Symbol("#s")), E = TypeVar(Symbol("#s"))
                UnionAll(D, ref(E, Pair{D, E}))
            end => "Ref{Pair{var\"#s\", var\"#s1\"} where var\"#s1\"} where var\"#s\"",
            # in the bounds of another variable
            let D = TypeVar(:T, Ref{A}, Any)
                UnionAll(A, ref(D, Pair{A, D}))
            end => "Ref{Pair{T, T1} where Ref{T}<:T1<:Any} where T",
            let D = TypeVar(:D, ref(B, Pair{A, B}))
                UnionAll(A, ref(D, Ref{D}))
            end => "Ref{Ref{D} where D<:Ref{Pair{T, T1} where T1}} where T",
            # no renaming if the outer variable is not used inside
            UnionAll(A, Pair{A, UnionAll(B, Ref{B})}) => "Pair{T, Ref{T} where T} where T",
            # the same variable twice
            let D = TypeVar(:T, Integer)
                UnionAll(D, Pair{D, UnionAll(D, Ref{D})})
            end => "Pair{T, Ref{T} where T<:Integer} where T<:Integer",
        )
        @test static_shown(ty) == str
        @test ty == eval(Meta.parse(str))
    end

    f58588(::(Ref{Pair{T, Z} where T} where Z){Ref{T}}) where {T} = nothing
    @test endswith(static_shown(only(methods(f58588))), "(Ref{Pair{T1, Ref{T}} where T1}) where {T}")
    let D = TypeVar(:T, Ref{A}), sig = UnionAll(A, UnionAll(D, Tuple{typeof(sin), A, D}))
        @test static_shown(sig; func_sig=true) == "sin(T, T1) where {T, T1<:Ref{T}}"
    end
end

# Test that static show prints something reasonable for `<:Function` types
@test static_shown(:) == "Base.Colon()"

# Test basic CodeInstance, MethodInstance printing in jl_static_show
f_test_static_show_mi_ci() = nothing
let
    f = f_test_static_show_mi_ci
    m = first(methods(f, Tuple{}))
    mi = Base.specialize_method(m, Tuple{typeof(f)}, Core.svec())
    Base.return_types(f, Tuple{}) # populate .cache
    @test mi.cache isa Core.CodeInstance
    ci = mi.cache

    mi_s = static_shown(mi)
    ci_s = static_shown(ci)
    @test occursin("MethodInstance", mi_s)
    @test occursin("CodeInstance", ci_s)
    @test occursin("f_test_static_show_mi_ci", mi_s)
    @test occursin("f_test_static_show_mi_ci", ci_s)
end

# Test that static show prints only the name of the function in a method signature if that is
# the name of a global function, and its type otherwise (#52811)
static_show_global(x) = 1
static_show_closure() = (inner(x) = 1)
struct StaticShowCallable end
(::StaticShowCallable)(x) = 1
StaticShowCallable(x) = StaticShowCallable()
struct StaticShowParametric{T} end
(::StaticShowParametric{T})(x::T) where {T} = 1
(::StaticShowParametric)(x, y) = 1
StaticShowParametric{T}(x::T) where {T} = StaticShowParametric{T}()
abstract type StaticShowFunction <: Function end
struct StaticShowFunction1 <: StaticShowFunction end
struct StaticShowFunction2 <: StaticShowFunction end
(::StaticShowFunction)(x) = 1
(::Union{StaticShowFunction1,StaticShowFunction2})(x, y) = 1
(::Type{T})(x) where {T<:StaticShowFunction} = T()
let anon = () -> nothing, inner = static_show_closure()
    C, P, P1, F, F12 = map(static_shown, (StaticShowCallable, StaticShowParametric, StaticShowParametric{Int},
        StaticShowFunction, Union{StaticShowFunction1,StaticShowFunction2}))
    PT = static_shown(Base.unwrap_unionall(StaticShowParametric))
    for (f, types, sig) in (
            (static_show_global, (Int,), "static_show_global(Any)"),
            (anon, (), "(::$(static_shown(typeof(anon))))()"),
            (inner, (Int,), "(::$(static_shown(typeof(inner))))(Any)"),
            (StaticShowCallable(), (Int,), "(::$C)(Any)"),
            (StaticShowCallable, (Int,), "(::Type{$C})(Any)"),
            (StaticShowParametric{Int}(), (Int,), "(::$PT)(T) where {T}"),
            (StaticShowParametric{Int}(), (Int, Int), "(::$P)(Any, Any)"),
            (StaticShowParametric{Int}, (Int,), "(::Type{$PT})(T) where {T}"),
            (StaticShowFunction1(), (Int,), "(::$F)(Any)"),
            (StaticShowFunction1(), (Int, Int), "(::$F12)(Any, Any)"),
            (StaticShowFunction1, (Int,), "(::Type{T})(Any) where {T<:$F}"),
        )
        @test static_shown(which(f, types)) == sig
    end
    mi = Base.method_instance(StaticShowParametric{Int}(), (Int,))
    @test static_shown(mi) == "MethodInstance (::$P1)($Int) from (::$PT)(T) where {T}"
end

# Test @show
let fname = tempname()
    try
        open(fname, "w") do fout
            redirect_stdout(fout) do
                @show zeros(2, 2)
            end
        end
        @test read(fname, String) == "zeros(2, 2) = [0.0 0.0; 0.0 0.0]\n"
    finally
        rm(fname, force=true)
    end
end

module ModFWithParams
struct f_with_params{t} <: Function end
(::f_with_params)(x) = 2x
end

let io = IOBuffer()
    show(io, MIME"text/html"(), methods(ModFWithParams.f_with_params{Int}()))
    @test occursin("ModFWithParams.f_with_params", String(take!(io)))
end

@testset "printing of Val's" begin
    @test sprint(show, Val(Float64))  == "Val{Float64}()"  # Val of a type
    @test sprint(show, Val(:Float64)) == "Val{:Float64}()" # Val of a symbol
    @test sprint(show, Val(true))     == "Val{true}()"     # Val of a value
end

# Two types that differ only in the type of an integer parameter must not look the same (#57189)
@testset "printing of integers in type parameters" begin
    @testset for I in (Int8, Int16, Int32, Int64, Int128)
        seven = I === Int ? "7" : "$I(7)"
        @testset for (T, str) in (
                Val{I(7)}                       => "Val{$seven}",
                Val{(I(7),)}                    => "Val{($seven,)}",
                Val{((I(7), :a), 0x07)}         => "Val{(($seven, :a), 0x07)}",
                Val{(a = I(7),)}                => "Val{(a = $seven,)}",
                Val{(a = (I(7),), var"b c" = 1.5)} => "Val{(a = ($seven,), var\"b c\" = 1.5)}",
                Tuple{I(7), I(7)}               => "Tuple{$seven, $seven}",
                Tuple{Int, Vararg{I(7)}}        => "Tuple{$Int, Vararg{$seven}}",
                NamedTuple{(:a,), Tuple{I(7)}}  => "@NamedTuple{a::$seven}",
                Type{I(7)}                      => "Type{$seven}",
                Array{Int8, I(7)}               => "Array{Int8, $seven}",
                AbstractArray{<:Any, I(7)}      => "AbstractArray{<:Any, $seven}",
                Vector{Val{I(7)}}               => "Vector{Val{$seven}}")
            @test eval(Meta.parse(str)) === T
            @test repr(T) == str
        end
        for x in (typemin(I), typemax(I))
            @test eval(Meta.parse(repr(Val{x}))) === Val{x}
        end
    end
    @test repr(Val{()}) == "Val{()}"
    @test repr(Val{(;)}) == "Val{NamedTuple()}"
    # outside of types, integers are still shown without their type
    @test repr((Int16(7), (a = Int16(7),))) == "(7, (a = 7,))"
end

@testset "printing of Pair's" begin
    for (p, s) in (Pair(1.0,2.0)                          => "1.0 => 2.0",
                   Pair(Pair(1,2), Pair(3,4))             => "(1 => 2) => (3 => 4)",
                   Pair{Integer,Int64}(1, 2)              => "Pair{Integer, Int64}(1, 2)",
                   (Pair{Integer,Int64}(1, 2) => 3)       => "Pair{Integer, Int64}(1, 2) => 3",
                   ((1+2im) => (3+4im))                   => "1 + 2im => 3 + 4im",
                   (1 => 2 => Pair{Real,Int64}(3, 4))     => "1 => (2 => Pair{Real, Int64}(3, 4))")
        local s
        @test sprint(show, p) == s
    end
    # - when the context has :compact=>false, print pair's member non-compactly
    # - if one member is printed as "Pair{...}(...)", no need to put parens around
    s = IOBuffer()
    show(IOContext(s, :compact => false), (1=>2) => Pair{Any,Any}(3,4))
    @test String(take!(s)) == "(1 => 2) => Pair{Any, Any}(3, 4)"

    # issue #28327
    d = Dict(Pair{Integer,Integer}(1,2)=>Pair{Integer,Integer}(1,2))
    @test showstr(d) == "Dict{Pair{Integer, Integer}, Pair{Integer, Integer}}((1 => 2) => (1 => 2))" # correct parenthesis

    # issue #29536
    d = Dict((+)=>1)
    @test showstr(d) == "Dict((+) => 1)"

    d = Dict("+"=>1)
    @test showstr(d) == "Dict(\"+\" => 1)"

    struct Foo
        a::Int
    end
    struct Bar
        a::Int
    end
    d = Dict([Bar(1), Bar(2)] => [Foo(1), Foo(2)])
    @test showstr(d) == "Dict{Vector{$(curmod_prefix)Bar}, Vector{$(curmod_prefix)Foo}}([$(curmod_prefix)Bar(1), $(curmod_prefix)Bar(2)] => [$(curmod_prefix)Foo(1), $(curmod_prefix)Foo(2)])"
    @test sprint(show, MIME("text/plain"), d) == """
        Dict{Vector{$(curmod_prefix)Bar}, Vector{$(curmod_prefix)Foo}} with 1 entry:
          [Bar(1), Bar(2)] => [Foo(1), Foo(2)]"""
end

@testset "alignment for pairs" begin  # (#22899)
    @test replstr([1=>22,33=>4]) == "2-element Vector{Pair{$Int, $Int}}:\n  1 => 22\n 33 => 4"
    # first field may have "=>" in its representation
    @test replstr(Pair[(1=>2)=>3, 4=>5]) ==
        "2-element Vector{Pair}:\n (1 => 2) => 3\n        4 => 5"
    @test replstr(Any[Dict(1=>2)=> (3=>4), 1=>2]) ==
        "2-element Vector{Any}:\n Dict(1 => 2) => (3 => 4)\n            1 => 2"
    # left-alignment when not using the "=>" symbol
    @test replstr(Any[Pair{Integer,Int64}(1, 2), Pair{Integer,Int64}(33, 4)]) ==
        "2-element Vector{Any}:\n Pair{Integer, Int64}(1, 2)\n Pair{Integer, Int64}(33, 4)"
    # no alignment for a first field that takes several lines (#50396)
    @test replstr([Expr(:block, :a) => 1, Expr(:block, :a, :b) => 2]) ==
        "2-element Vector{Pair{Expr, $Int}}:\n quote\n    a\nend => 1\n quote\n    a\n    b\nend => 2"
    @test replstr(Any[Expr(:block, :a, :b) => 1, 2 => 3, 44 => 5]) ==
        "3-element Vector{Any}:\n     quote\n    a\n    b\nend => 1\n  2 => 3\n 44 => 5"
    @test replstr(Any[1 => Expr(:block, :a), 22 => 3]) ==
        "2-element Vector{Any}:\n  1 => quote\n    a\nend\n 22 => 3"
    # strings are not elided in a pair
    @test replstr(["a"^200 => 1, "b" => 2]) ==
        "2-element Vector{Pair{String, $Int}}:\n \"$("a"^200)\" => 1\n $(" "^199)\"b\" => 2"
end

@testset "alignment for complex arrays" begin # (#34763)
    @test replstr([ 1e-7 + 2.0e-11im, 2.0e-5 + 4e0im]) == "2-element Vector{ComplexF64}:\n 1.0e-7 + 2.0e-11im\n 2.0e-5 + 4.0im"
    @test replstr([ 1f-7 + 2.0f-11im, 2.0f-5 + 4f0im]) == "2-element Vector{ComplexF32}:\n 1.0f-7 + 2.0f-11im\n 2.0f-5 + 4.0f0im"
end

@testset "display arrays non-compactly when size(⋅, 2) == 1" begin
    # 0-dim
    @test replstr(zeros(Complex{Int})) == "0-dimensional Array{Complex{$Int}, 0}:\n0 + 0im"
    A = Array{Pair,0}(undef); A[] = 1=>2
    @test replstr(A) == "0-dimensional Array{Pair, 0}:\n1 => 2"
    # 1-dim
    @test replstr(zeros(Complex{Int}, 2)) ==
        "2-element Vector{Complex{$Int}}:\n 0 + 0im\n 0 + 0im"
    @test replstr([1=>2, 3=>4]) == "2-element Vector{Pair{$Int, $Int}}:\n 1 => 2\n 3 => 4"
    # 2-dim
    @test replstr(zeros(Complex{Int}, 2, 1)) ==
        "2×1 Matrix{Complex{$Int}}:\n 0 + 0im\n 0 + 0im"
    @test replstr(zeros(Complex{Int}, 1, 2)) ==
        "1×2 Matrix{Complex{$Int}}:\n 0+0im  0+0im"
    @test replstr([1=>2 3=>4]) == "1×2 Matrix{Pair{$Int, $Int}}:\n 1=>2  3=>4"
    @test replstr([1=>2 for x in 1:2, y in 1:1]) ==
        "2×1 Matrix{Pair{$Int, $Int}}:\n 1 => 2\n 1 => 2"
    # 3-dim
    @test replstr(zeros(Complex{Int}, 1, 1, 1)) ==
        "1×1×1 Array{Complex{$Int}, 3}:\n[:, :, 1] =\n 0 + 0im"
    @test replstr(zeros(Complex{Int}, 1, 2, 1)) ==
        "1×2×1 Array{Complex{$Int}, 3}:\n[:, :, 1] =\n 0+0im  0+0im"
end

@testset "arrays printing follows the :compact property when specified" begin
    x = 3.141592653589793
    @test showstr(x) == "3.141592653589793"
    @test showstr([x, x], :compact => true) == "[3.14159, 3.14159]"
    @test showstr([x, x]) == showstr([x, x], :compact => false) == "[3.141592653589793, 3.141592653589793]"
    @test showstr([x x; x x], :compact => true) ==
        "[3.14159 3.14159; 3.14159 3.14159]"
    @test showstr([x x; x x]) == showstr([x x; x x], :compact => false) ==
        "[3.141592653589793 3.141592653589793; 3.141592653589793 3.141592653589793]"
    @test replstr([x, x], :compact => false) ==
        "2-element Array{Float64, 1}:\n 3.141592653589793\n 3.141592653589793"
    @test replstr([x, x]) == "2-element Vector{Float64}:\n 3.141592653589793\n 3.141592653589793"
    @test replstr([x, x], :compact => true) == "2-element Vector{Float64}:\n 3.14159\n 3.14159"
    @test replstr([x x; x x]) == replstr([x x; x x], :compact => true) ==
        "2×2 Matrix{Float64}:\n 3.14159  3.14159\n 3.14159  3.14159"
    @test showstr([x x; x x], :compact => false) ==
        "[3.141592653589793 3.141592653589793; 3.141592653589793 3.141592653589793]"
end

@testset "`displaysize` return type inference" begin
    @test Tuple{Int, Int} === Base.infer_return_type(displaysize, Tuple{})
    @test Tuple{Int, Int} === Base.infer_return_type(displaysize, Tuple{IO})
    @test Tuple{Int, Int} === Base.infer_return_type(displaysize, Tuple{IOContext})
    @test Tuple{Int, Int} === Base.infer_return_type(displaysize, Tuple{Base.TTY})
end

@testset "Array printing with limited rows" begin
    arrstr = let buf = IOBuffer()
        function (A, rows)
            show(IOContext(buf, :displaysize => (rows, 80), :limit => true), "text/plain", A)
            String(take!(buf))
        end
    end
    A = Int64[1]
    @test arrstr(A, 4) == "1-element Vector{Int64}: [1]"
    @test arrstr(A, 5) == "1-element Vector{Int64}:\n 1"
    push!(A, 2)
    @test arrstr(A, 5) == "2-element Vector{Int64}: [1, 2]"
    @test arrstr(A, 6) == "2-element Vector{Int64}:\n 1\n 2"
    push!(A, 3)
    @test arrstr(A, 6) == "3-element Vector{Int64}:\n 1\n ⋮"
    # the summary already names the type, so the single-line form should
    # not repeat it as an array literal prefix (on any platform)
    @test arrstr(Int8[1, 2], 4) == "2-element Vector{Int8}: [1, 2]"

    @test arrstr(zeros(4, 3), 4)  == "4×3 Matrix{Float64}: [0.0 0.0 0.0; 0.0 0.0 0.0; 0.0 0.0 0.0; 0.0 0.0 0.0]"
    @test arrstr(zeros(4, 30), 4) == "4×30 Matrix{Float64}: [0.0 0.0 … 0.0 0.0; 0.0 0.0 … 0.0 0.0; 0.0 0.0 … 0.0 0.0;…"
    @test arrstr(zeros(4, 3), 5)  == "4×3 Matrix{Float64}: [0.0 0.0 0.0; 0.0 0.0 0.0; 0.0 0.0 0.0; 0.0 0.0 0.0]"
    @test arrstr(zeros(4, 30), 5) == "4×30 Matrix{Float64}: [0.0 0.0 … 0.0 0.0; 0.0 0.0 … 0.0 0.0; 0.0 0.0 … 0.0 0.0;…"
    @test arrstr(zeros(1, 30), 5) == "1×30 Matrix{Float64}:\n" *
        " 0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  …  0.0  0.0  0.0  0.0  0.0  0.0  0.0"
    @test arrstr(zeros(4, 3), 6)  == "4×3 Matrix{Float64}:\n 0.0  0.0  0.0\n ⋮         "
    @test arrstr(zeros(4, 30), 6) ==
              string("4×30 Matrix{Float64}:\n",
                     " 0.0  0.0  0.0  0.0  0.0  0.0  0.0  0.0  …  0.0  0.0  0.0  0.0  0.0  0.0  0.0\n",
                     " ⋮                        ⋮              ⋱            ⋮                   ")

    @testset "extremely large arrays" begin
        struct MyBigFill{T,N} <: AbstractArray{T,N}
            val :: T
            axes :: NTuple{N,Base.OneTo{BigInt}}
        end
        MyBigFill(val, sz::Tuple{}) = MyBigFill{typeof(val),0}(val, sz)
        MyBigFill(val, sz::NTuple{N,BigInt}) where {N} = MyBigFill(val, map(Base.OneTo, sz))
        MyBigFill(val, sz::Tuple{Vararg{Integer}}) = MyBigFill(val, map(BigInt, sz))
        Base.size(M::MyBigFill) = map(length, M.axes)
        Base.axes(M::MyBigFill) = M.axes
        function Base.getindex(M::MyBigFill{<:Any,N}, ind::Vararg{Integer,N}) where {N}
            checkbounds(M, ind...)
            M.val
        end
        function Base.isassigned(M::MyBigFill{<:Any,N}, ind::Vararg{BigInt,N}) where {N}
            checkbounds(M, ind...)
            true
        end
        M = MyBigFill(4, (big(2)^65, 3))
        @test arrstr(M, 3) == "36893488147419103232×3 $MyBigFill{$Int, 2}: [4 4 4; 4 4 4; … ; 4 4 4; 4 4 4]"
        @test arrstr(M, 8) == "36893488147419103232×3 $MyBigFill{$Int, 2}:\n 4  4  4\n 4  4  4\n ⋮     \n 4  4  4"
    end
end

module UnexportedOperators
function + end
function == end
function ==₁ end
(..)(a, b) = nothing
struct ⊕ end
struct ⊞{T} end
struct ==₂ end
end

@testset "Parseable printing of types" begin
    @test repr(typeof(print)) == "typeof(print)"
    @test repr(typeof(Base.show_default)) == "typeof(Base.show_default)"
    @test repr(typeof(UnexportedOperators.:+)) == "typeof($(curmod_prefix)UnexportedOperators.:+)"
    @test repr(typeof(UnexportedOperators.:(==))) == "typeof($(curmod_prefix)UnexportedOperators.:(==))"
    @test repr(typeof(UnexportedOperators.:(==₁))) == "typeof($(curmod_prefix)UnexportedOperators.:(==₁))"
    @test repr(UnexportedOperators.:⊕) == "$(curmod_prefix)UnexportedOperators.:⊕"
    @test repr(UnexportedOperators.:⊞{Bool}()) == "$(curmod_prefix)UnexportedOperators.:⊞{Bool}()"
    let T = UnexportedOperators.:(==₂)
        # after `T` is replaced, it prints as `@world(UnexportedOperators.:(==₂), 1:2)`
        @eval UnexportedOperators struct ==₂; x::Int; end
        @test startswith(repr(T), "@world($(curmod_prefix)UnexportedOperators.:(==₂), ")
        @test eval(Meta.parse(repr(T))) === T
    end
    anonfn = x->2x
    modname = string(@__MODULE__)
    anonfn_type_repr = "$modname.var\"$(typeof(anonfn).name.name)\""
    @test repr(typeof(anonfn)) == anonfn_type_repr
    @test repr(anonfn) == anonfn_type_repr * "()"
    @test repr("text/plain", anonfn) == "$(typeof(anonfn).name.singletonname) (generic function with 1 method)"
    mkclosure = x->y->x+y
    clo = mkclosure(10)
    @test repr("text/plain", clo) == "$(typeof(clo).name.singletonname) (generic function with 1 method)"
    @test repr(UnionAll) == "UnionAll"
end

@testset "Parseable printing of operator functions" begin
    # from a module where they are not visible
    for (f, str) in (UnexportedOperators.:+     => ":+",
                     UnexportedOperators.:(==)  => ":(==)",
                     UnexportedOperators.:(==₁) => ":(==₁)",
                     UnexportedOperators.:(..)  => ":(..)")
        str = "$(curmod_prefix)UnexportedOperators.$str"
        @test repr(f) == str
        @test repr(f => 1) == "($str) => 1"
        @test eval(Meta.parse(str)) === f
        @test isequal(eval(Meta.parse(repr(Any[1 f 2]))), Any[1 f 2])
    end

    # `in` and `isa` are infix operators, too
    for (x, str) in ((in => 1)   => "(in) => 1",
                     (isa => in) => "(isa) => (in)",
                     (in ∘ sin)  => "(in) ∘ sin",
                     (sin ∘ isa) => "sin ∘ (isa)",
                     (!in)       => "!(in)")
        @test repr(x) == str
        @test eval(Meta.parse(str)) === x
        @test repr(Any[2 x]) == "Any[2 $str]"
        @test isequal(eval(Meta.parse("Any[2 $str]")), Any[2 x])
    end
    @test repr(in) == "in"
end

let x = TypeVar(:_), y = TypeVar(:_)
    @test repr(UnionAll(x, UnionAll(y, Pair{x,y}))) == "Pair"
    @test repr(UnionAll(y, UnionAll(x, Pair{x,y}))) == "Pair{_2, _1} where {_1, _2}"
    @test repr(UnionAll(x, UnionAll(y, Pair{UnionAll(x,Ref{x}),y}))) == "Pair{Ref}"
    @test repr(UnionAll(y, UnionAll(x, Pair{UnionAll(y,Ref{x}),y}))) == "Pair{Ref{_2}, _1} where {_1, _2}"
end

let x, y, x
    x = TypeVar(:a)
    y = TypeVar(:a)
    z = TypeVar(:a)
    @test repr(UnionAll(z, UnionAll(x, UnionAll(y, Tuple{x,y,z})))) == "Tuple{a1, a2, a} where {a, a1, a2}"
    @test repr(UnionAll(z, UnionAll(x, UnionAll(y, Tuple{z,y,x})))) == "Tuple{a, a2, a1} where {a, a1, a2}"
end

# a name is not repeated in a `where` clause, even if the outer variable occurs only in a bound (#50246)
let x = TypeVar(:a), y = TypeVar(:b, Ref{x}), z = TypeVar(:a), w = TypeVar(:b, Ref{z})
    T = UnionAll(x, UnionAll(y, UnionAll(z, UnionAll(w, Tuple{y,w}))))
    @test repr(T) == "Tuple{b, b1} where {a, b<:Ref{a}, a1, b1<:Ref{a1}}"
    @test sprint((io, T) -> Base.show_tuple_as_call(io, :f, T; hasfirst=false), T) ==
        "(::b, ::b1) where {a, b<:Ref{a}, a1, b1<:Ref{a1}}"
end

let x = TypeVar(:_, Number), y = TypeVar(:_, Number)
    @test repr(UnionAll(x, UnionAll(y, Pair{x,y}))) == "Pair{_1, _2} where {_1<:Number, _2<:Number}"
    @test repr(UnionAll(y, UnionAll(x, Pair{x,y}))) == "Pair{_2, _1} where {_1<:Number, _2<:Number}"
    @test repr(UnionAll(x, UnionAll(y, Pair{UnionAll(x,Ref{x}),y}))) == "Pair{Ref{_1} where _1<:Number, _1} where _1<:Number"
    @test repr(UnionAll(y, UnionAll(x, Pair{UnionAll(y,Ref{x}),y}))) == "Pair{Ref{_2}, _1} where {_1<:Number, _2<:Number}"
end


is_juliarepr(x) = eval(Meta.parse(repr(x))) == x

# The variable of a `where` is renamed if another one with the same name is used inside of it
@testset "typevars with clashing names" begin
    T, T′, T1 = TypeVar(:T), TypeVar(:T), TypeVar(:T1)
    T″, S = TypeVar(:T, Ref{T}), TypeVar(:S, Ref{T′})
    for (ty, str) in Pair{Any,String}[
            UnionAll(T′, Ref{Pair{T,T′}}) => "Ref{Pair{T, T1}} where T1",
            UnionAll(T′, Ref{Tuple{T,T1,T′}}) => "Ref{Tuple{T, T1, T2}} where T2",
            # type aliases
            UnionAll(T′, Vector{Pair{T,T′}}) => "Vector{Pair{T, T1}} where T1",
            UnionAll(T′, Vector{Tuple{T,T1,T′}}) => "Vector{Tuple{T, T1, T2}} where T2",
            UnionAll(T′, UnionAll(S, Vector{Tuple{T,S}})) =>
                "Vector{Tuple{T, S}} where {T1, S<:Ref{T1}}",
            UnionAll(T″, Vector{Tuple{T″,T″}}) => "Vector{Tuple{T1, T1}} where T1<:Ref{T}",
            Union{Nothing, UnionAll(T′, Vector{Pair{T,T′}})} =>
                "Union{Nothing, Vector{Pair{T, T1}} where T1}",
            Union{Nothing, UnionAll(T′, StridedVector{Pair{T,T′}})} =>
                "Union{Nothing, StridedVector{Pair{T, T1}} where T1}",
        ]
        @test repr(ty) == str
        # the other variable can also belong to an outer `where`
        @test repr(UnionAll(T1, UnionAll(T, Pair{Pair{T,T1},ty}))) ==
            "Pair{Pair{T, T1}, $str} where {T1, T}"
        @test is_juliarepr(UnionAll(T1, UnionAll(T, ty)))
    end
    @test repr(UnionAll(T, UnionAll(T′, Vector{Pair{T,T′}}))) ==
        "Vector{Pair{T, T1}} where {T, T1}"
    @test repr(UnionAll(T, Union{Vector{Int}, Vector{T}})) == "Union{Vector{$Int}, Vector{T}} where T"
    let x = TypeVar(:_)
        @test repr(UnionAll(x, Vector{Pair{x,x}})) == "Vector{Pair{_1, _1}} where _1"
    end
    PairVector{S} = Vector{Pair{S,T}} where {T}
    f(x::PairVector{T}, y::T) where {T} = 1
    @test occursin("(x::Vector{Pair{T, T1}} where T1, y::T) where T", repr(only(methods(f))))
end

@testset "unionall types" begin
    X = TypeVar(gensym())
    Y = TypeVar(gensym(), Ref, Ref)
    x, y, z = TypeVar(:a), TypeVar(:a), TypeVar(:a)
    struct TestTVUpper{A<:Integer} end

    # named typevars
    @test is_juliarepr(Ref{A} where A)
    @test is_juliarepr(Ref{A} where A>:Ref)
    @test is_juliarepr(Ref{A} where A<:Ref)
    @test is_juliarepr(Ref{A} where Ref<:A<:Ref)
    @test is_juliarepr(TestTVUpper{<:Real})
    @test is_juliarepr(TestTVUpper{<:Integer})
    @test is_juliarepr(TestTVUpper{<:Signed})

    # typearg order
    @test is_juliarepr(UnionAll(X, Pair{X,<:Any}))
    @test is_juliarepr(UnionAll(X, Pair{<:Any,X}))

    # duplicates
    @test is_juliarepr(UnionAll(X, Pair{X,X}))

    # nesting
    @test is_juliarepr(UnionAll(X, Ref{Ref{X}}))
    @test is_juliarepr(Union{T, Int} where T)
    @test is_juliarepr(Pair{A, <:A} where A)

    # renumbered typevars with same names
    @test is_juliarepr(UnionAll(z, UnionAll(x, UnionAll(y, Tuple{x,y,z}))))

    # shortened typevar printing
    @test repr(Ref{<:Any}) == "Ref"
    @test repr(Pair{1, <:Any}) == "Pair{1}"
    @test repr(Ref{<:Number}) == "Ref{<:Number}"
    @test repr(Pair{1, <:Number}) == "Pair{1, <:Number}"
    @test repr(Ref{<:Ref}) == "Ref{<:Ref}"
    @test repr(Ref{>:Ref}) == "Ref{>:Ref}"
    @test repr(Pair{<:Any, 1}) == "Pair{<:Any, 1}"
    yname = sprint(Base.show_unquoted, Y.name)
    @test repr(UnionAll(Y, Ref{Y})) == "Ref{$yname} where Ref<:$yname<:Ref"
    @test endswith(repr(TestTVUpper{<:Real}), "TestTVUpper{<:Real}")
    @test endswith(repr(TestTVUpper), "TestTVUpper")
    @test endswith(repr(TestTVUpper{<:Signed}), "TestTVUpper{<:Signed}")

    # also for `Type`, whether or not the bound is from Base
    tname = repr(TestTVUpper)
    @test repr(Type{<:Number}) == "Type{<:Number}"
    @test repr(Type{<:TestTVUpper}) == "Type{<:$tname}"
    @test repr(Type{>:TestTVUpper}) == "Type{>:$tname}"
    @test repr(Type{<:TestTVUpper{<:Signed}}) == "Type{<:$tname{<:Signed}}"
    @test repr(Type{<:TestTVUpper{T}} where T<:Signed) == "Type{<:$tname{T}} where T<:Signed"
    @test repr(Type{T} where T<:TestTVUpper) == "Type{T} where T<:$tname"
    @test repr(Pair{Type{T}, T} where T<:TestTVUpper) == "Pair{Type{T}, T} where T<:$tname"
    @test repr(Vector{Type{<:TestTVUpper}}) == "Vector{Type{<:$tname}}"
    @test is_juliarepr(Type{<:TestTVUpper})
    @test repr("text/plain", Type{<:Number}) == "Type{<:Number} (alias for TypeEq{<:Number})"
    # `TypeEq` alone would be the kind
    @test repr("text/plain", Type) == "Type (alias for TypeEq{T} where T)"

    # exception for tuples
    @test is_juliarepr(Tuple)
    @test is_juliarepr(Tuple{})
    @test is_juliarepr(Tuple{<:Any})
end

@testset "showarg" begin
    io = IOBuffer()

    A = reshape(Vector(Int16(1):Int16(2*3*5)), 2, 3, 5)
    @test summary(A) == "2×3×5 Array{Int16, 3}"

    v = view(A, :, 3, 2:5)
    @test summary(v) == "2×4 view(::Array{Int16, 3}, :, 3, 2:5) with eltype Int16"
    @test Base.showarg(io, v, false) === nothing
    @test String(take!(io)) == "view(::Array{Int16, 3}, :, 3, 2:5)"

    r = reshape(v, 4, 2)
    @test summary(r) == "4×2 reshape(view(::Array{Int16, 3}, :, 3, 2:5), 4, 2) with eltype Int16"
    @test Base.showarg(io, r, false) === nothing
    @test String(take!(io)) == "reshape(view(::Array{Int16, 3}, :, 3, 2:5), 4, 2)"

    p = PermutedDimsArray(r, (2, 1))
    @test summary(p) == "2×4 PermutedDimsArray(reshape(view(::Array{Int16, 3}, :, 3, 2:5), 4, 2), (2, 1)) with eltype Int16"
    @test Base.showarg(io, p, false) === nothing
    @test String(take!(io)) == "PermutedDimsArray(reshape(view(::Array{Int16, 3}, :, 3, 2:5), 4, 2), (2, 1))"

    p = reinterpret(reshape, Tuple{Float32,Float32}, [1.0f0 3.0f0; 2.0f0 4.0f0])
    @test summary(p) == "2-element reinterpret(reshape, Tuple{Float32, Float32}, ::Matrix{Float32}) with eltype Tuple{Float32, Float32}"
    @test Base.showarg(io, p, false) === nothing
    @test String(take!(io)) == "reinterpret(reshape, Tuple{Float32, Float32}, ::Matrix{Float32})"

    r = Base.IdentityUnitRange(2:2)
    B = @view ones(2)[r]
    Base.showarg(io, B, false)
    @test String(take!(io)) == "view(::Vector{Float64}, $(repr(r)))"

    Base.showarg(io, reshape(UnitRange{Int64}(1,1)), false)
    @test String(take!(io)) == "reshape(::UnitRange{Int64})"
end

@testset "Methods" begin
    m = which(sin, (Float64,))
    io = IOBuffer()
    show(io, "text/html", m)
    s = String(take!(io))
    @test occursin(" in Base.Math ", s)
end

module AlsoExportsPair
Pair = 0
export Pair
end

module TestShowType
    export TypeA
    struct TypeA end
    using ..AlsoExportsPair
end

@testset "module prefix when printing type" begin
    @test sprint(show, TestShowType.TypeA) == "$(@__MODULE__).TestShowType.TypeA"

    b = IOBuffer()
    show(IOContext(b, :module => @__MODULE__), TestShowType.TypeA)
    @test String(take!(b)) == "$(@__MODULE__).TestShowType.TypeA"

    b = IOBuffer()
    show(IOContext(b, :module => TestShowType), TestShowType.TypeA)
    @test String(take!(b)) == "TypeA"

    using .TestShowType

    @test sprint(show, TypeA) == "$(@__MODULE__).TestShowType.TypeA"

    b = IOBuffer()
    show(IOContext(b, :module => @__MODULE__), TypeA)
    @test String(take!(b)) == "TypeA"
end

# `U` is only used for printing if it is exported
module MWhereEltype
export A, B, U
struct A{S} end
struct B{S, T} end
const U{S, T} = Union{B{S, T}, A{T}}
end

@testset "typeinfo" begin
    @test replstr([[Int16(1)]]) == "1-element Vector{Vector{Int16}}:\n [1]"
    @test showstr([[Int16(1)]]) == "Vector{Int16}[[1]]"
    @test showstr(Set([[Int16(1)]])) == "Set(Vector{Int16}[[1]])"
    @test showstr([Float16(1)]) == "Float16[1.0]"
    @test showstr([[Float16(1)]]) == "Vector{Float16}[[1.0]]"
    @test replstr(Real[Float16(1)]) == "1-element Vector{Real}:\n Float16(1.0)"
    @test replstr(Array{Real}[Real[1]]) == "1-element Vector{Array{Real}}:\n [1]"
    # printing tuples (Issue #25042)
    @test replstr(fill((Int64(1), zeros(Float16, 3)), 1)) ==
                 "1-element Vector{Tuple{Int64, Vector{Float16}}}:\n (1, [0.0, 0.0, 0.0])"
    @testset "nested Any eltype" begin
        x = Any[Any[Any[1]]]
        # The element of x (i.e. x[1]) has an eltype which can't be deduced
        # from eltype(x), so this must also be printed
        @test replstr(x) == "1-element Vector{Any}:\n Any[Any[1]]"
    end
    # Issue #25038
    A = [0.0, 1.0]
    @test replstr(view(A, [1], :)) == "1×1 view(::Matrix{Float64}, [1], :) with eltype Float64:\n 0.0"

    # issue #27680
    @test showstr(Set([(1.0, 1.0), (2.0, 2.0), (3.0, 3.0)])) == (sizeof(Int) == 8 ?
              "Set([(1.0, 1.0), (3.0, 3.0), (2.0, 2.0)])" :
              "Set([(1.0, 1.0), (2.0, 2.0), (3.0, 3.0)])")

    # issue #27747
    let t = (x = Integer[1, 2],)
        v = [t, t]
        @test showstr(v) == "@NamedTuple{x::Vector{Integer}}[(x = [1, 2],), (x = [1, 2],)]"
        @test replstr(v) == "2-element Vector{@NamedTuple{x::Vector{Integer}}}:\n (x = [1, 2],)\n (x = [1, 2],)"
    end

    # issue #25857
    @test repr([(1,),(1,2),(1,2,3)]) == "Tuple{$Int, Vararg{$Int}}[(1,), (1, 2), (1, 2, 3)]"

    # issues #25466 & #26256
    @test replstr([:A => [1]]) == "1-element Vector{Pair{Symbol, Vector{$Int}}}:\n :A => [1]"

    # issue #26881
    @test showstr([keys(Dict('a' => 'b'))]) == "Base.KeySet{Char, Dict{Char, Char}}[['a']]"
    @test showstr([values(Dict('a' => 'b'))]) == "Base.ValueIterator{Dict{Char, Char}}[['b']]"
    @test replstr([keys(Dict('a' => 'b'))]) == "1-element Vector{Base.KeySet{Char, Dict{Char, Char}}}:\n ['a']"

    @test showstr(Pair{Integer,Integer}(1, 2), :typeinfo => Pair{Integer,Integer}) == "1 => 2"
    @test showstr([Pair{Integer,Integer}(1, 2)]) == "Pair{Integer, Integer}[1 => 2]"
    @test showstr([(a=1,)]) == "[(a = 1,)]"
    @test showstr(Dict{Integer,Integer}(1 => 2)) == "Dict{Integer, Integer}(1 => 2)"
    @test showstr(Dict(true=>false)) == "Dict{Bool, Bool}(1 => 0)"
    @test showstr(Dict((1 => 2) => (3 => 4))) == "Dict((1 => 2) => (3 => 4))"

    # issue #54126, the summary of `pairs(::NamedTuple)` does not show the value type
    let kw = pairs((a = true, b = false))
        str = "pairs(::NamedTuple) with 2 entries:\n  :a => true\n  :b => false"
        @test replstr(kw) == str
        @test sprint(show, MIME("text/plain"), kw) == str
    end
    @test replstr(pairs((; x = Float32[1, 2]))) ==
        "pairs(::NamedTuple) with 1 entry:\n  :x => Float32[1.0, 2.0]"
    # these summaries do show it
    @test replstr(pairs((true, false))) ==
        "pairs(::Tuple{Bool, Bool}) with 2 entries:\n  1 => 1\n  2 => 0"
    @test replstr(Dict(:a => true)) == "Dict{Symbol, Bool} with 1 entry:\n  :a => 1"

    # issue #27979 (displaying arrays of pairs containing arrays as first member)
    @test replstr([[1.0]=>1.0]) == "1-element Vector{Pair{Vector{Float64}, Float64}}:\n [1.0] => 1.0"

    # issue #28159
    @test replstr([(a=1, b=2), (a=3,c=4)]) == "2-element Vector{NamedTuple{names, Tuple{$Int, $Int}} where names}:\n (a = 1, b = 2)\n (a = 3, c = 4)"

    @test replstr(Vector[Any[1]]) == "1-element Vector{Vector}:\n Any[1]"
    @test replstr(AbstractDict{Integer,Integer}[Dict{Integer,Integer}(1=>2)]) ==
        "1-element Vector{AbstractDict{Integer, Integer}}:\n Dict(1 => 2)"

    # issue #34343
    @test showstr([[1], Int[]]) == "[[1], $Int[]]"
    @test showstr([Dict(1=>1), Dict{Int,Int}()]) == "[Dict(1 => 1), Dict{$Int, $Int}()]"

    # issue #42719, NamedTuple with @var_str
    @test replstr((; var"a b"=1)) == """(var"a b" = 1,)"""
    @test replstr((; var"#var#"=1)) == """(var"#var#" = 1,)"""
    @test replstr((; var"a"=1, b=2)) == "(a = 1, b = 2)"
    @test replstr((; a=1, b=2)) == "(a = 1, b = 2)"

    # issue #60428, NamedTuple with operators as field names
    @testset "operator $name" for name in (:+, :(==), :&, :$, :(:), :.., Symbol(".+"))
        nt = NamedTuple{(name, :in, :end)}((1, 2, 3))
        @test showstr(nt) == """(var"$name" = 1, in = 2, var"end" = 3)"""
        @test eval(Meta.parse(repr(nt))) === nt
        @test eval(Meta.parse(repr(typeof(nt)))) === typeof(nt)
    end

    # issue 48828, typeinfo missing for arrays with >2 dimensions
    @test showstr(Float16[1.0 3.0; 2.0 4.0;;; 5.0 7.0; 6.0 8.0]) ==
                 "Float16[1.0 3.0; 2.0 4.0;;; 5.0 7.0; 6.0 8.0]"

    # issue #43616, an eltype that is printed with `where` needs parentheses
    @testset "eltype with `where`" begin
        M = MWhereEltype
        T = M.A{S} where S<:Integer
        a, b = M.A{Int8}(), M.A{Int16}()
        for (x, str) in Any[
                (T[], "(A{S} where S<:Integer)[]"),
                (T[a, b], "(A{S} where S<:Integer)[A{Int8}(), A{Int16}()]"),
                (T[a b; b a], "(A{S} where S<:Integer)[A{Int8}() A{Int16}(); A{Int16}() A{Int8}()]"),
                (T[a;;; b], "(A{S} where S<:Integer)[A{Int8}();;; A{Int16}()]"),
                (Set(T[a]), "Set((A{S} where S<:Integer)[A{Int8}()])"),
                (Any[T[a]], "Any[(A{S} where S<:Integer)[A{Int8}()]]"),
                ([(a=1, b=2), (a=3, c=4)],
                    "(NamedTuple{names, Tuple{$Int, $Int}} where names)[(a = 1, b = 2), (a = 3, c = 4)]"),
                # a `Union` that is printed as an alias
                (Union{M.B{S, Int} where S, M.A{Int}}[], "(U{S, $Int} where S)[]"),
                # no parentheses without `where`, or if it is inside of braces
                (M.B{Int}[M.B{Int, Int}()], "B{$Int}[B{$Int, $Int}()]"),
                (Vector{T}[[a]], "Vector{A{S} where S<:Integer}[[A{Int8}()]]"),
                (Union{Nothing, T}[a], "Union{Nothing, A{S} where S<:Integer}[A{Int8}()]")]
            @test repr(x; context=:module=>M) == str
            y = Core.eval(M, Meta.parse(str))
            @test typeof(y) == typeof(x) && y == x
        end
    end
end

@testset "#14684: `display` should print associative types in full" begin
    d = Dict(1 => 2, 3 => 45)
    td = TextDisplay(PipeBuffer())

    display(td, d)
    result = read(td.io, String)
    @test occursin(summary(d), result)

    # Is every pair in the string?
    for el in d
        @test occursin(string(el), result)
    end
end

@testset "#43766: `display` trailing newline" begin
    td = TextDisplay(PipeBuffer())
    display(td, 1)
    @test read(td.io, String) == "1\n"
    show(td.io, 1)
    @test read(td.io, String) == "1"
end

function _methodsstr(@nospecialize f)
    buf = IOBuffer()
    show(buf, methods(f))
    return String(take!(buf))
end

@testset "show function methods" begin
    @test occursin("methods for generic function \"sin\" from Base:\n", _methodsstr(sin))
end
@testset "show macro methods" begin
    @test startswith(_methodsstr(getfield(Base,Symbol("@show"))), "# 1 method for macro \"@show\" from Base:\n")
end
@testset "show constructor methods" begin
    @test occursin(" methods for type constructor:\n", _methodsstr(Vector))
end
@testset "show builtin methods" begin
    @test startswith(_methodsstr(typeof), "# 1 method for builtin function \"typeof\" from Core:\n")
end
@testset "show callable object methods" begin
    @test occursin("methods for callable object:\n", _methodsstr(:))
end
@testset "#20111 show for function" begin
    K20111(x) = y -> x
    @test startswith(_methodsstr(K20111(1)), "# 1 method for anonymous function")
end
@testset "show non-callable object" begin
    @test "# 0 methods for callable object" == _methodsstr(1.0f0)
end

@generated f22798(x::Integer, y) = :x
@testset "#22798" begin
    buf = IOBuffer()
    show(buf, methods(f22798))
    @test occursin("f22798(x::Integer, y)", String(take!(buf)))
end

@testset "Intrinsic printing" begin
    @test sprint(show, Core.Intrinsics.cglobal) == "Core.Intrinsics.cglobal"
    @test repr(Core.Intrinsics.cglobal) == "Core.Intrinsics.cglobal"
    let io = IOBuffer()
        show(io, MIME"text/plain"(), Core.Intrinsics.cglobal)
        str = String(take!(io))
        @test occursin("cglobal", str)
        @test occursin("(intrinsic function", str)
    end
    @test string(Core.Intrinsics.add_int) == "add_int"
end

@testset "repr(mime, x)" begin
    @test repr("text/plain", UInt8[1 2;3 4]) == "2×2 Matrix{UInt8}:\n 0x01  0x02\n 0x03  0x04"
    @test repr("text/html", "raw html data") == "raw html data"
    @test repr("text/plain", "string") == "\"string\""
    @test repr("image/png", UInt8[2,3,4,7]) == UInt8[2,3,4,7]
    @test repr("text/plain", 3.141592653589793) == "3.141592653589793"
    @test repr("text/plain", 3.141592653589793, context=:compact=>true) == "3.14159"
    @test repr("text/plain", (3.141592653589793, 0x0f), context=(:compact=>true, :hexunsigned=>false)) ==
        "(3.14159, UInt8(15))"
    @test repr("text/plain", context=:compact=>true) == "\"text/plain\""
    @test repr(MIME("text/plain"), context=:compact=>true) == "MIME type text/plain"
end

@testset "#26799 BigInt summary" begin
    @test Base.dims2string(tuple(BigInt(10))) == "10-element"
    @test Base.inds2string(tuple(BigInt(10))) == "10"
    @test summary(BigInt(1):BigInt(10)) == "10-element UnitRange{BigInt}"
    @test summary(Base.OneTo(BigInt(10))) == "10-element Base.OneTo{BigInt}"
end

@testset "Tuple summary" begin
    @test summary((1,2,3)) == "Tuple{$Int, $Int, $Int}"
    @test summary((:a, "b", 'c')) == "Tuple{Symbol, String, Char}"
end

# Tests for code_typed linetable annotations
function compute_annotations(f, types)
    src = code_typed(f, types, debuginfo=:source)[1][1]
    ir = Core.Compiler.inflate_ir(src)
    la, lb, ll = IRShow.compute_ir_line_annotations(ir)
    max_loc_method = maximum(length(s) for s in la)
    return join((strip(string(a, " "^(max_loc_method-length(a)), b)) for (a, b) in zip(la, lb)), '\n')
end

@noinline leaffunc() = print()

@inline g_line() = leaffunc()

# Test that separate instances of the same function do not get merged
@inline function f_line()
   g_line()
   g_line()
   g_line()
   nothing
end
h_line() = f_line()
@test startswith(compute_annotations(h_line, Tuple{}), """
    │╻╷ f_line
    ││╻  g_line
    ││╻  g_line""")

# Tests for printing Core.Compiler internal objects
@test repr(Core.Compiler.SSAValue(23)) == ":(%23)"
@test repr(Core.Compiler.SSAValue(-2)) == ":(%-2)"
@test repr(Core.Compiler.ReturnNode(23)) == ":(return 23)"
@test repr(Core.Compiler.ReturnNode()) == ":(unreachable)"
@test repr(Core.Compiler.GotoIfNot(true, 4)) == ":(goto %4 if not true)"
@test repr(Core.Compiler.PhiNode(Int32[2, 3], Any[1, Core.SlotNumber(3)])) == ":(φ (%2 => 1, %3 => _3))"
@test repr(Core.Compiler.UpsilonNode(Core.SlotNumber(3))) == ":(ϒ (_3))"
@test repr(Core.Compiler.PhiCNode(Any[1, Core.SlotNumber(3)])) == ":(φᶜ (1, _3))"
@test sprint(Base.show_unquoted, Core.Compiler.Argument(23)) == "_23"
@test sprint(Base.show_unquoted, Core.Compiler.Argument(-2)) == "_-2"

# A quoted IR node is a value, so what is printed for it has to give the same node
for x in (GlobalRef(Base, :sin), GlobalRef(Main, :+), GlobalRef(Base.Threads, :(==)),
          GlobalRef(Core, Symbol("@doc")), GlobalRef(Main, Symbol("a b")),
          Core.SSAValue(1), Core.SlotNumber(2), Core.GotoNode(3), Core.GotoIfNot(Core.SSAValue(1), 3),
          Core.ReturnNode(), Core.ReturnNode(GlobalRef(Base, :sin)), Core.UpsilonNode(:a))
    for quoted in (QuoteNode(x), Expr(:quote, x), Expr(:inert, x)),
        ex in (quoted, Expr(:call, :f, quoted), QuoteNode(quoted), Expr(:quote, quoted))

        @test eval(Meta.parse(repr(ex))) == ex
    end
end
@test repr(QuoteNode(GlobalRef(Base, :sin))) == ":(\$(QuoteNode(GlobalRef(Base, :sin))))"
@test repr(Expr(:quote, GlobalRef(Base, :sin))) == ":(\$(Expr(:quote, GlobalRef(Base, :sin))))"
@test string(QuoteNode(GlobalRef(Base, :sin))) == "\$(QuoteNode(GlobalRef(Base, :sin)))"
@test sprint(show, QuoteNode(Core.SlotNumber(2)); context=:SOURCE_SLOTNAMES=>["#self#", "x"]) ==
    ":(\$(QuoteNode($(Core.SlotNumber)(2))))"
@test eval(eval(Meta.parse(repr(@macroexpand @invokelatest sin(0.0))))) === 0.0
# but as an operand it is code
@test repr(Expr(:foo, GlobalRef(Base, :sin), Core.SSAValue(1), Core.SlotNumber(2))) ==
    ":(\$(Expr(:foo, :(Base.sin), :(%1), :(_2))))"

eval(Meta.parse("""function my_fun28173(x)
    y = if x == 1
            "HI"
        elseif x == 2
            r = 1
            s = try
                r = 2
                Base.inferencebarrier(false) && error()
                "BYE"
            catch
                r = 3
                "CAUGHT!"
            end
            "\$r\$s"
        else
            "three"
        end
    return y
end""", filename="a"^80))
let src = code_typed(my_fun28173, (Int,), debuginfo=:source)[1][1]
    @test_throws "must be one of the following" sprint(IRShow.show_ir, src; context = :debuginfo => :_)
    @test !contains(sprint(IRShow.show_ir, src; context = :debuginfo => :source_inline), "a"^80)
    ir = Core.Compiler.inflate_ir(src)
    src.debuginfo = Core.DebugInfo(src.debuginfo.def) # IRCode printing defaults to incomplete line info printing, so turn it off completely for CodeInfo too
    let source_slotnames = String["my_fun28173", "x"],
        repr_ir = split(repr(ir, context = :SOURCE_SLOTNAMES=>source_slotnames), '\n'),
        repr_ir = "CodeInfo(\n" * join((l[4:end] for l in repr_ir), "\n") * ")" # remove line numbers
        @test repr(src) == repr_ir
    end
    lines1 = split(repr(ir), '\n')
    @test all(isspace, pop!(lines1))
    Core.Compiler.insert_node!(ir, 1, Core.Compiler.NewInstruction(QuoteNode(1), Val{1}), false)
    Core.Compiler.insert_node!(ir, 1, Core.Compiler.NewInstruction(QuoteNode(2), Val{2}), true)
    Core.Compiler.insert_node!(ir, length(ir.stmts.stmt), Core.Compiler.NewInstruction(QuoteNode(3), Val{3}), false)
    Core.Compiler.insert_node!(ir, length(ir.stmts.stmt), Core.Compiler.NewInstruction(QuoteNode(4), Val{4}), true)
    lines2 = split(repr(ir), '\n')
    @test all(isspace, pop!(lines2))
    @test popfirst!(lines2) == "2  1 ──       $(QuoteNode(1))"
    let line1 = popfirst!(lines1)
        line2 = popfirst!(lines2)
        @test startswith(line1, "2  1 ── ")
        @test startswith(line2, "   │    ")
        @test line2[12:end] == line2[12:end]
    end
    @test popfirst!(lines2) == "   │          $(QuoteNode(2))"
    @test pop!(lines2) == "   └───       \$(QuoteNode(4))"
    @test pop!(lines1) == "18 └───       return %21"
    @test pop!(lines2) == "   │          return %21"
    @test pop!(lines2) == "18 │          \$(QuoteNode(3))"
    @test lines1 == lines2

    # debuginfo = :source
    output = sprint(Base.IRShow.show_ir, ir, Base.IRShow.default_config(ir; debuginfo=:source))
    @test count(contains(r"@ a{80}:\d+ within `my_fun28173"), split(output, '\n')) == 10
    @test output == sprint(show, ir; context = :debuginfo => :source)
    @test output != sprint(show, ir)
    @test_throws "must be one of the following" sprint(show, ir; context = :debuginfo => :_)

    # Test that a bad :invoke doesn't cause an error during printing
    Core.Compiler.insert_node!(ir, 1, Core.Compiler.NewInstruction(Expr(:invoke, nothing, sin), Any), false)
    @test contains(string(ir), "Expr(:invoke, nothing")
end

# Verify that extra instructions at the end of the IR
# don't throw errors in the printing, but instead print
# with as unnamed "!" BB.
let src = code_typed(gcd, (Int, Int), debuginfo=:source)[1][1]
    ir = Core.Compiler.inflate_ir(src)
    push!(ir.stmts.stmt, Core.Compiler.ReturnNode())
    lines = split(sprint(show, ir), '\n')
    @test all(isspace, pop!(lines))
    @test pop!(lines) == "   !!! ──       unreachable::#UNDEF"
end

# Calls are labeled as `dynamic`, `builtin` or `intrinsic` only in optimized code (#59687)
module IRShowLabels
    any_global::Any = sin
    call_const(x) = sin(x)
    call_arg(f, x) = f(x)
    call_sparam(::Val{T}) where {T} = T(1)
    call_global() = any_global(1.0) # looks the same before and after optimization
end
@testset "call labels in CodeInfo" begin
    has_labels(src; kwargs...) = occursin(r"\b(dynamic|builtin|intrinsic) ", sprint(io -> show(io, src; kwargs...)))
    @test !has_labels(Meta.lower(Main, :(sin(1.0))).args[1])
    for (f, types) in ((IRShowLabels.call_const, (Any,)), (IRShowLabels.call_arg, (Any, Any)),
                       (IRShowLabels.call_sparam, (Val,)), (IRShowLabels.call_global, ()))
        @test !has_labels(only(code_lowered(f, types)))
        for debuginfo in (:source, :none)
            unopt = only(code_typed(f, types; optimize=false, debuginfo))[1]
            @test !has_labels(unopt)
            @test !has_labels(unopt; debuginfo=:none)
            @test !contains(sprint(IRShow.show_ir, unopt), "dynamic ")
            opt = only(code_typed(f, types; optimize=true, debuginfo))[1]
            @test has_labels(opt)
            @test has_labels(opt; debuginfo=:none)
            @test contains(sprint(IRShow.show_ir, opt), "dynamic ")
        end
    end
end

@testset "printing and interpolating nothing" begin
    @test sprint(print, nothing) == "nothing"
    @test string(nothing) == "nothing"
    @test repr(nothing) == "nothing"
    @test string(1, "", nothing) == "1nothing"
    @test let x = nothing; "x = $x" end == "x = nothing"
    @test let x = nothing; "x = $(repr(x))" end == "x = nothing"

    # issue #27352 : No interpolating nothing into commands
    @test_throws ArgumentError `/bin/foo $nothing`
    @test_throws ArgumentError `$nothing`
    @test_throws ArgumentError let x = nothing; `/bin/foo $x` end
end

struct X28004
    value::Any
end

function Base.show(io::IO, x::X28004)
    print(io, "X(")
    show(io, x.value)
    print(io, ")")
end

@testset """printing "Any" is not skipped with nested arrays""" begin
    @test replstr(Union{X28004,Vector}[X28004(Any[X28004(1)])], :compact => true) ==
        "1-element Vector{Union{X28004, Vector}}:\n X(Any[X(1)])"
end

# Issue 25589 - Underlines in cmd printing
replstrcolor(x) = sprint((io, x) -> show(IOContext(io, :limit => true, :color => true),
                                         MIME("text/plain"), x), x)
@test occursin("\e[", replstrcolor(`curl abc`))

# issue #30303
@test repr(Symbol("a\$")) == "Symbol(\"a\\\$\")"

@test string(sin) == "sin"
@test string(:) == "Colon()"
@test string(Iterators.flatten) == "flatten"
@test Symbol(Iterators.flatten) === :flatten
@test startswith(string(x->x), "#")

# printing of bools and bool arrays
@testset "Bool" begin
    @test repr(true) == "true"
    @test repr(Number[true, false]) == "Number[true, false]"
    @test repr([true, false]) == "Bool[1, 0]" == repr(BitVector([true, false]))
    @test_repr "Bool[1, 0]"
end

@testset "Unions with Bool (#39590)" begin
    @test repr([missing, false]) == "Union{Missing, Bool}[missing, 0]"
    @test_repr "Union{Bool, Nothing}[1, 0, nothing]"
end

# issue #26847
@test_repr "Union{Missing, Float32}[1.0]"

# intersection of #45396 and #48822
@test_repr "Union{Missing, Rational{Int64}}[missing, 1//2, 2]"

# Don't go too far with #48822
@test_repr "Union{String, Bool}[true]"

# issue #30505
@test repr(Union{Tuple{Char}, Tuple{Char, Char}}[('a','b')]) == "Union{Tuple{Char}, Tuple{Char, Char}}[('a', 'b')]"

# issue #30927
Z = Array{Float64}(undef,0,0)
@test eval(Meta.parse(repr(Z))) == Z

@testset "show undef" begin
    # issue  #33204 - Parseable `repr` for `undef`
    @test eval(Meta.parse(repr(undef))) == undef == UndefInitializer()
    @test showstr(undef) == "UndefInitializer()"
    @test occursin(repr(undef), replstr(undef))
    @test occursin("initializer with undefined values", replstr(undef))

    vec_undefined = Vector(undef, 2)
    vec_initialisers = fill(undef, 2)
    @test showstr(vec_undefined) == "Any[#undef, #undef]"
    @test showstr(vec_initialisers) == "[$undef, $undef]"
    @test replstr(vec_undefined) == "2-element Vector{Any}:\n #undef\n #undef"
    @test replstr(vec_initialisers) == "2-element Vector{UndefInitializer}:\n UndefInitializer(): array initializer with undefined values\n UndefInitializer(): array initializer with undefined values"
end

# issue #31065, do not print parentheses for nested dot expressions
@test sprint(Base.show_unquoted, :(foo.x.x)) == "foo.x.x"

@testset "show_delim_array" begin
    sdastr(f, n) =  # sda: Show Delim Array
        sprint((io, x) -> Base.show_delim_array(io, x, "[", ",", "]", false, f, n), Iterators.take(1:f+n, f+n))
    @test sdastr(1, 0) == "[1]"
    @test sdastr(1, 1) == "[1]"
    @test sdastr(1, 2) == "[1, 2]"
    @test sdastr(2, 2) == "[2, 3]"
    @test sdastr(3, 3) == "[3, 4, 5]"
end

@testset "show Set" begin
    s = Set{Int}(1:22)
    str = showstr(s)
    @test startswith(str, "Set([")
    @test endswith(str, "])")
    @test occursin("  …  ", str)

    str = replstr(s)
    @test startswith(str, "Set{$Int} with 22 elements:\n")
    @test endswith(str, "\n  ⋮ ")
    @test count(==('\n'), str) == 20

    @test replstr(Set(['a'^100])) == "Set{String} with 1 element:\n  \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa…"
end

@testset "Simple printing of StridedArray" begin
    @test startswith(sprint(show, StridedArray), "StridedArray")
    @test startswith(sprint(show, StridedVecOrMat), "StridedVecOrMat")
    @test startswith(sprint(show, StridedVector), "Strided")
    @test startswith(sprint(show, StridedMatrix), "Strided")
    @test occursin("StridedArray", sprint(show, SubArray{T, N, A} where {T,N,A<:StridedArray}))
    @test !occursin("Strided", sprint(show, Union{DenseArray, SubArray}))
    @test !occursin("Strided", sprint(show, Union{DenseArray, Base.ReinterpretArray, Base.ReshapedArray, SubArray}))
end

@testset "0-dimensional Array. Issue #31481" begin
    for x in (zeros(Int32), collect('b'), fill(nothing), BitArray(0))
        @test eval(Meta.parse(repr(x))) == x
    end
    @test showstr(zeros(Int32)) == "fill(0)"
    @test showstr(collect('b')) == "fill('b')"
    @test showstr(fill(nothing)) == "fill(nothing)"
    @test showstr(BitArray(0)) == "BitArray(0)"

    @test replstr(zeros(Int32)) == "0-dimensional Array{Int32, 0}:\n0"
    @test replstr(collect('b')) == "0-dimensional Array{Char, 0}:\n'b'"
    @test replstr(fill(nothing)) == "0-dimensional Array{Nothing, 0}:\nnothing"
    @test replstr(BitArray(0)) == "0-dimensional BitArray{0}:\n0"

    # UndefInitializer
    @test showstr(fill(undef)) == "fill($undef)"
    @test replstr(fill(undef)) == "0-dimensional Array{UndefInitializer, 0}:\n$undef"

    # `#undef` values
    @test showstr(Array{String, 0}(undef)) == "Array{String, 0}($undef)"
    @test replstr(Array{String, 0}(undef)) == "0-dimensional Array{String, 0}:\n$(Base.undef_ref_str)"

    # "undef" with isbits type
    @test startswith(showstr(msan_unpoison(Array{Int32, 0}(undef))), "fill(")
    @test startswith(replstr(msan_unpoison(Array{Int32, 0}(undef))), "0-dimensional Array{Int32, 0}:\n")
end

# issue #31402, Print Symbol("true") as Symbol("true") instead of :true
@test sprint(show, Symbol(true)) == "Symbol(\"true\")"
@test sprint(show, Symbol("true")) == "Symbol(\"true\")"
@test sprint(show, Symbol(false)) == "Symbol(\"false\")"
@test sprint(show, Symbol("false")) == "Symbol(\"false\")"

# begin/end indices
@weak_test_repr "a[begin, end, (begin; end)]"
@test_broken repr(Base.remove_linenums!(:(a[begin, end, (begin; end)]))) == ":(a[begin, end, (begin;\n          end)])"
@weak_test_repr "a[begin, end, let x=1; (x+1;); end]"
@test_broken repr(Base.remove_linenums!(:(a[begin, end, let x=1; (x+1;); end]))) ==
        ":(a[begin, end, let x = 1\n          begin\n              x + 1\n          end\n      end])"
@weak_test_repr "a[(bla;)]"
@weak_test_repr "a[(;;)]"
@weak_test_repr "a[x -> f(x)]"

@testset "Base.Iterators" begin
    @test sprint(show, enumerate("test")) == "enumerate(\"test\")"
    @test sprint(show, enumerate(1:5)) == "enumerate(1:5)"
    @test sprint(show, enumerate([1,2,3])) == "enumerate([1, 2, 3])"
    @test sprint(show, enumerate((1,1.0,'a'))) == "enumerate((1, 1.0, 'a'))"
    @test sprint(show, zip()) == "zip()"
    @test sprint(show, zip([1,2,3])) == "zip([1, 2, 3])"
    @test sprint(show, zip(1:3, ('a','b','c'))) == "zip(1:3, ('a', 'b', 'c'))"
    @test sprint(show, zip(1:3, ('a','b','c'), "abc")) == "zip(1:3, ('a', 'b', 'c'), \"abc\")"
end

@testset "skipmissing" begin
    @test sprint(show, skipmissing("test")) == "skipmissing(\"test\")"
    @test sprint(show, skipmissing(1:5)) == "skipmissing(1:5)"
    @test sprint(show, skipmissing([1,2,missing])) == "skipmissing(Union{Missing, $Int}[1, 2, missing])"
    @test sprint(show, skipmissing((missing,1.0,'a'))) == "skipmissing((missing, 1.0, 'a'))"
end

@testset "unicode in method table" begin
    αsym = gensym(:α)
    ℓsym = gensym(:ℓ)
    eval(:(foo($αsym) = $αsym))
    eval(:(bar($ℓsym) = $ℓsym))
    @test contains(string(methods(foo)), "foo(α)")
    @test contains(string(methods(bar)), "bar(ℓ)")
end

module M37012
export AValue, B2, SimpleU
struct AnInteger{S<:Integer} end
struct AStruct{N} end
const AValue{S} = Union{AStruct{S}, AnInteger{S}}
struct BStruct{T,S} end
const B2{S,T} = BStruct{T,S}
const SimpleU = Union{AnInteger, AStruct, BStruct}
end
@test Base.make_typealias(M37012.AStruct{1}) === nothing
@test isempty(Base.make_typealiases(M37012.AStruct{1})[1])
@test string(M37012.AStruct{1}) == "$(curmod_prefix)M37012.AStruct{1}"
@test string(Union{Nothing, Number, Vector}) == "Union{Nothing, Number, Vector}"
@test string(Union{Nothing, Number, Vector{<:Integer}}) == "Union{Nothing, Number, Vector{<:Integer}}"
@test string(Union{Nothing, AbstractVecOrMat}) == "Union{Nothing, AbstractVecOrMat}"
@test string(Union{Nothing, AbstractVecOrMat{<:Integer}}) == "Union{Nothing, AbstractVecOrMat{<:Integer}}"
@test string(M37012.BStruct{T, T} where T) == "$(curmod_prefix)M37012.B2{T, T} where T"
@test string(M37012.BStruct{T, S} where {T<:Unsigned, S<:Signed}) == "$(curmod_prefix)M37012.B2{S, T} where {T<:Unsigned, S<:Signed}"
@test string(M37012.BStruct{T, S} where {T<:Signed, S<:T}) == "$(curmod_prefix)M37012.B2{S, T} where {T<:Signed, S<:T}"
@test string(Union{M37012.SimpleU, Nothing}) == "Union{Nothing, $(curmod_prefix)M37012.SimpleU}"
@test string(Union{M37012.SimpleU, Nothing, T} where T) == "Union{Nothing, $(curmod_prefix)M37012.SimpleU, T} where T"
@test string(Union{AbstractVector{T}, T} where T) == "Union{AbstractVector{T}, T} where T"
@test string(Union{AbstractVector, T} where T) == "Union{AbstractVector, T} where T"
@test string(Union{Array, Memory}) == "Union{Array, Memory}"

# Discard strictly broader aliases, preserving other ambiguities (issue #41034).
module M41034
export Dog, Cat, Giraffe, Pair, CatPair, Kitten, Kitty, FloatPair, IntPair
export IntegerAnimal, NothingPair, TuplePair, Cats, One, Ints
struct A{T} end
const Dog = A{String}
const Cat = A{Int}
const Giraffe = A{<:Number}
const IntegerAnimal = A{<:Integer}
struct B{T,S,U} end
const Pair{T,S} = B{T,S,Nothing}
const CatPair{S} = B{Int,S,Nothing}
const NothingPair{T} = B{T,Nothing,Nothing}
const TuplePair{T,S} = B{Tuple{T,S},Nothing,Nothing}
struct C{T} end
const Kitten = C{Int}
const Kitty = C{Int}
const Cats = C{<:Number}
struct D{T,S} end
const FloatPair{S} = D{Float64,S}
const IntPair{T} = D{T,Int}
struct Indexed{T,N} end
const One{T} = Indexed{T,1}
const Ints{N} = Indexed{Int,N}
end

@testset "Overlapping type aliases" begin
    prefix = "$(curmod_prefix)M41034."
    @test string(M41034.Cat) == "$(prefix)Cat"
    @test replstr(M41034.Cat) == "Cat (alias for $(prefix)A{$Int})"
    @test string(M41034.Dog) == "$(prefix)Dog"
    @test string(M41034.Giraffe) == "$(prefix)Giraffe"
    @test string(M41034.Giraffe{Float64}) == "$(prefix)Giraffe{Float64}"
    @test string(M41034.A{Int8}) == "$(prefix)IntegerAnimal{Int8}"
    @test string(M41034.CatPair) == "$(prefix)CatPair"
    @test string(M41034.CatPair{String}) == "$(prefix)CatPair{String}"
    @test string(M41034.Pair{Float64,String}) == "$(prefix)Pair{Float64, String}"
    @test string(M41034.NothingPair{String}) == "$(prefix)NothingPair{String}"
    @test string(M41034.NothingPair{Tuple{Int,Float64}}) == "$(prefix)TuplePair{$Int, Float64}"
    @test Base.make_typealias(M41034.B{Int,Nothing,Nothing}) === nothing
    @test Base.make_typealias(M41034.Kitten) === nothing
    @test string(M41034.Kitten) == "$(prefix)C{$Int}"
    @test Base.make_typealias(M41034.D{Float64,Int}) === nothing
    @test string(M41034.D{Float64,Int}) == "$(prefix)D{Float64, $Int}"
    @test Base.make_typealias(M41034.Indexed{Int,1}) === nothing
    @test string(M41034.Indexed{Int,1}) == "$(prefix)Indexed{$Int, 1}"
end

# JuMP-style aliases fix backend and hook types before fixing the numeric type.
module M41034JuMP
export Model, GenericModel, VariableRef, GenericVariableRef
abstract type AbstractBackend end
struct Backend <: AbstractBackend end
struct ConcreteModel{T<:Real,B<:AbstractBackend,H} end
const GenericModel{T<:Real} = ConcreteModel{T,AbstractBackend,Any}
const Model = GenericModel{Float64}
struct VariableRefImpl{T,M<:ConcreteModel{T}} end
const GenericVariableRef{T<:Real} = VariableRefImpl{T,GenericModel{T}}
const VariableRef = GenericVariableRef{Float64}
end

@testset "Nested model and variable aliases" begin
    prefix = "$(curmod_prefix)M41034JuMP."
    @test string(M41034JuMP.Model) == "$(prefix)Model"
    @test string(M41034JuMP.GenericModel) == "$(prefix)GenericModel"
    @test string(M41034JuMP.GenericModel{BigFloat}) == "$(prefix)GenericModel{BigFloat}"
    @test string(M41034JuMP.VariableRef) == "$(prefix)VariableRef"
    @test string(M41034JuMP.GenericVariableRef) == "$(prefix)GenericVariableRef"
    @test string(M41034JuMP.GenericVariableRef{BigFloat}) == "$(prefix)GenericVariableRef{BigFloat}"
    @test Base.make_typealias(M41034JuMP.ConcreteModel{Float64,M41034JuMP.Backend,Nothing}) === nothing
end

# Alias printing should recover the source binder for bounded alias parameters.
module MBoundedAlias
export A, B, U
struct A{T<:Integer} end
struct B{T<:Integer} end
const U{T<:Integer} = Union{A{T}, B{T}}
end
let S = TypeVar(:S, Union{}, Integer)
    @test string(UnionAll(S, Union{MBoundedAlias.A{S}, MBoundedAlias.B{S}})) == "$(curmod_prefix)MBoundedAlias.U"
end

# Alias printing should also recover the binders for an alias with several
# bounded parameters, including when an inner binder is bounded by an outer one
# and the printed type carries the matching typevars as free variables.
module MBoundedAlias2
export A, B, U
struct A{T<:Integer, S<:T} end
struct B{T<:Integer, S<:T} end
const U{T<:Integer, S<:T} = Union{A{T,S}, B{T,S}}
end
let T = TypeVar(:T, Union{}, Integer), S = TypeVar(:S, Union{}, T)
    @test string(Union{MBoundedAlias2.A{T,S}, MBoundedAlias2.B{T,S}}) ==
        "$(curmod_prefix)MBoundedAlias2.U{T, S} where {T<:Integer, S<:T}"
end

# An alias isn't used if the type leaves a parameter open (`T` of `TupleA`), or if it can't be
# applied to the parameters (`NestedA{Union{}, 0}`)
module MUnusedAliasParam
export A, TupleA, NestedA
struct A{S, D} end
const TupleA{T, N, D} = A{NTuple{N, T}, D}
const NestedA{T, N} = A{NTuple{N, Tuple{T}}, Vector{T}}
end
let T = MUnusedAliasParam.A{Tuple{}, Vector{Union{}}},
    str = "$(curmod_prefix)MUnusedAliasParam.A{Tuple{}, Vector{Union{}}}"
    @test string(T) == str
    @test string(Union{Nothing, T}) == "Union{Nothing, $str}"
end

for T in (Union{Int, Vector{Vector{C}} where C}, Union{Int, Vector{Vector{C}} where C<:Real},
          Union{Nothing, Matrix{Int}, Vector{Vector{C}} where C},
          Union{Nothing, Vector{Vector{C}} where C<:D} where D)
    @test eval(Meta.parse(repr(T))) == T
end
@test string(Union{Int64, Vector{Vector{C}} where C}) == "Union{Int64, Vector{Vector{C}} where C}"

# Looking for an alias must not take exponential time to match the typevars of two types
@testset "aliases with a typevar in several unions" begin
    E{T} = NTuple{2,NTuple{2,Union{Nothing,T}}}
    str = "Tuple{Tuple{Union{Nothing, T}, Union{Nothing, T}}, Tuple{Union{Nothing, T}, Union{Nothing, T}}}"
    for (name, A) in ("Vector" => Vector, "AbstractMatrix" => AbstractMatrix,
                      "VecOrMat" => VecOrMat, "StridedVector" => StridedVector)
        @test string(A{E{T}} where T) == "$name{$str} where T"
        @test startswith(repr("text/plain", A{E{T}} where T), "$name{$str} where T (alias for ")
        x = Union{Nothing, A{E{T}}} where T
        @test string(x) == repr("text/plain", x) == "Union{Nothing, $name{$str}} where T"
        # only creating this type takes too long for `VecOrMat` in a build with assertions
        A === VecOrMat && continue
        @test string(Union{Nothing, A{E{T}} where T}) == "Union{Nothing, $name{$str} where T}"
    end
    @test string(Vector{Tuple{Vararg{Tuple{Vararg{Union{Nothing,T}}}}}} where T) ==
        "Vector{Tuple{Vararg{Tuple{Vararg{Union{Nothing, T}}}}}} where T"
    f(::Vector{E{T}} where T) = 1
    @test occursin("(::Vector{$str} where T)", repr(only(methods(f))))
end
let T = TypeVar(:T), V = TypeVar(:V, Core.TypeApp(Ref, Int))
    # `T` is free in one member of the union, and has a `where` in the other
    @test string(UnionAll(T, Union{Matrix{T}, UnionAll(T, Vector{T})})) == "Union{Matrix{T}, Vector} where T"
    # the bound of a typevar is a deferred type application
    @test startswith(string(Vector{V}), "Vector{V}")
    @test startswith(string(Union{Nothing, Set{V}, Vector{Int}}), "Union{Nothing, Set{V<:")
end

@test sprint(show, :(./)) == ":((./))"
@test sprint(show, :((.|).(.&, b))) == ":((.|).((.&), b))"

@test sprint(show, :(a'ᵀ)) == ":(a'ᵀ)"
@test sprint(show, :((+)')) == ":((+)')"
for s in (Symbol("'"), Symbol("'⁻¹"))
    @test Base.isoperator(s)
    @test !Base.isunaryoperator(s)
    @test !Base.isbinaryoperator(s)
    @test Base.ispostfixoperator(s)
end

# A quoted operator must not lex together with what is shown after it (#42508)
@test repr(:(:(.)')) == ":((:.)')"
@test repr(:((:.).x)) == ":((:.).x)"
@test repr(:((:.)...)) == ":((:.)...)"
@test repr(:((:<)::T)) == ":(:< :: T)"
@test repr(:((:<):1)) == ":(:< : 1)"
@test repr(:(1 + :< : 2 : 3)) == ":(1 + :< : 2 : 3)"
@test string(Expr(:(::), GlobalRef(Base, :<), :T)) == "Base.:< :: T"
@test string(Expr(:->, QuoteNode(:-), 1)) == ":- -> 1"
@testset "quoted operator $op before another token" for op in
        (:., :.., :..., :<, :>, :.<, :.>, :+, :-, :.+, :+₁, :&&, :$, :(=), :(:), :(::), :(==))
    q = QuoteNode(op)
    for x in (q, Expr(:., :a, q), Expr(:call, :+, 1, q), Expr(:call, :-, q), Expr(:(::), :x, q), Expr(:&, q)),
        ex in (Expr(Symbol("'"), x), Expr(:call, Symbol("'ᵀ"), x), Expr(:., x, QuoteNode(:b)),
               Expr(:(::), x, :T), Expr(:call, :(:), x, 1), Expr(:call, :(:), 1, x, :b),
               Expr(:call, :f, Expr(:..., x)))
        @test Meta.parse(string(ex)) == ex
    end
end

@testset "method printing with non-standard identifiers ($mime)" for mime in (
    MIME("text/plain"), MIME("text/html"),
)
    _show(io, x) = show(io, MIME(mime), x)

    @eval var","(x) = x
    @test occursin("var\",\"(x)", sprint(_show, methods(var",")))

    @eval f1(var"a.b") = 3
    @test occursin("f1(var\"a.b\")", sprint(_show, methods(f1)))

    @test sprint(_show, Method[]) == "0-element Vector{Method}"

    italic(s) = mime == MIME("text/html") ? "<i>$s</i>" : s

    @eval f2(; var"123") = 5
    @test occursin("f2(; $(italic("var\"123\"")))", sprint(_show, methods(f2)))

    @eval f3(; var"%!"...) = 7
    @test occursin("f3(; $(italic("var\"%!\"...")))", sprint(_show, methods(f3)))

    @eval f4(; var"...") = 9
    @test_broken occursin("f4(; $(italic("var\"...\"")))", sprint(_show, methods(f4)))
end

@testset "printing of syntactic operators" begin
    @test sprint(show, :(var"::" + var"$")) == ":(var\"::\" + (\$))"
    @test sprint(show, :(!var"...")) == ":(!var\"...\")"
    @test sprint(show, :(var"'ᵀ" - 1)) == ":(var\"'ᵀ\" - 1)"
    @test sprint(show, :(::)) == ":(::)"
    @test sprint(show, :?) == ":?"
    @test sprint(show, :(var"?" + var"::" + var"'")) == ":(var\"?\" + var\"::\" + var\"'\")"
end

@testset "printing of function types" begin
    s = sprint(show, MIME("text/plain"), typeof(sin))
    @test s == "typeof(sin) (singleton type of function sin, subtype of Function)"
    s = sprint(show, MIME("text/plain"), ModFWithParams.f_with_params)
    @test endswith(s, "ModFWithParams.f_with_params")
    s = sprint(show, MIME("text/plain"), ModFWithParams.f_with_params{2})
    @test endswith(s, "ModFWithParams.f_with_params{2}")
    s = sprint(show, MIME("text/plain"), UnionAll)
    @test s == "UnionAll"
    s = sprint(show, MIME("text/plain"), Function)
    @test s == "Function"
end

@testset "printing inline n-dimensional arrays and one-column matrices" begin
    @test replstr([Int[1 2 3 ;;; 4 5 6]]) == "1-element Vector{Array{$Int, 3}}:\n [1 2 3;;; 4 5 6]"
    @test replstr([Int[1 2 3 ;;; 4 5 6;;;;]]) == "1-element Vector{Array{$Int, 4}}:\n [1 2 3;;; 4 5 6;;;;]"
    @test replstr([fill(1, (20,20,20))]) == "1-element Vector{Array{$Int, 3}}:\n [1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1;;; 1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1;;; 1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1;;; … ;;; 1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1;;; 1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1;;; 1 1 … 1 1; 1 1 … 1 1; … ; 1 1 … 1 1; 1 1 … 1 1]"
    @test replstr([fill(1, 5, 1)]) == "1-element Vector{Matrix{$Int}}:\n [1; 1; … ; 1; 1;;]"
    @test replstr([fill(1, 5, 2)]) == "1-element Vector{Matrix{$Int}}:\n [1 1; 1 1; … ; 1 1; 1 1]"
    @test replstr([[1;]]) == "1-element Vector{Vector{$Int}}:\n [1]"
    @test replstr([[1;;]]) == "1-element Vector{Matrix{$Int}}:\n [1;;]"
    @test replstr([[1;;;]]) == "1-element Vector{Array{$Int, 3}}:\n [1;;;]"
end

struct CallableIn39091 <: Function
    a::Any
end

@testset "operators in the rows of a matrix (#39091)" begin
    for (A, str) in (Any[1 (+) 1 1]                  => "Any[1 (+) 1 1]",
                     Any[(!) (+)]                    => "Any[(!) (+)]",
                     Any[1 (/); 2 (*)]               => "Any[1 (/); 2 (*)]",
                     Any[1 (in) 1;;; (isa) sin (<:)] => "Any[1 (in) 1;;; (isa) sin (<:)]",
                     Any[(+) => 1 !(+) :+]           => "Any[(+) => 1 !(+) :+]",
                     # no spaces, no parentheses
                     Any[+; -;;]                     => "Any[+; -;;]",
                     Any[+, -]                       => "Any[+, -]")
        @test repr(A) == str
        @test isequal(eval(Meta.parse(str)), A)
    end
    @test repr([(+) (+)]) == "[(+) (+)]"
    @test replstr(Any[1 (+) 1]) == "1×3 Matrix{Any}:\n 1  +  1"

    # a function object that contains the matrix
    A = Any[1 2]
    A[1] = CallableIn39091(A)
    @test repr(A) == "Any[$CallableIn39091(#= circular reference @-2 =#) 2]"
end

@testset "ncat and nrow" begin
    @test_repr "[1;;]"
    @test_repr "[1;;;]"
    @test_repr "[1;; 2]"
    @test_repr "[1;;; 2]"
    @test_repr "[1;;; 2 3;;; 4]"
    @test_repr "[1;;; 2;;;; 3;;; 4]"

    @test_repr "T[1;;]"
    @test_repr "T[1;;;]"
    @test_repr "T[1;; 2]"
    @test_repr "T[1;;; 2]"
    @test_repr "T[1;;; 2 3;;; 4]"
    @test_repr "T[1;;; 2;;;; 3;;; 4]"
end

@testset "Cmd" begin
    @test sprint(show, `true`) == "`true`"
    @test sprint(show, setenv(`true`, "A" => "B")) == """setenv(`true`,["A=B"])"""
    @test sprint(show, setcpuaffinity(`true`, [1, 2])) == "setcpuaffinity(`true`, [1, 2])"
    @test sprint(show, setenv(setcpuaffinity(`true`, [1, 2]), "A" => "B")) ==
          """setenv(setcpuaffinity(`true`, [1, 2]),["A=B"])"""
end

# Test that alignment takes into account unicode and computes alignment without
# color/formatting.

struct ColoredLetter; end
Base.show(io::IO, ces::ColoredLetter) = Base.printstyled(io, 'A'; color=:red)

struct ⛵; end
Base.show(io::IO, ces::⛵) = Base.print(io, '⛵')

@test Base.alignment(stdout, ⛵()) == (0, 2)
@test Base.alignment(IOContext(IOBuffer(), :color=>true), ColoredLetter()) == (0, 1)
@test Base.alignment(IOContext(IOBuffer(), :color=>false), ColoredLetter()) == (0, 1)

@test Base.alignment(stdout, Inf) == (3, 0)
@test Base.alignment(stdout, -Inf) == (4, 0)
@test Base.alignment(stdout, Inf32) == (5, 0)
@test Base.alignment(stdout, 1.5f0) == (1, 4)
@test Base.alignment(stdout, 1.5f10) == (1, 5)
@test Base.alignment(stdout, 1.0e-7 - 2.0e-7im) == (8, 9)
@test Base.alignment(stdout, -12//5) == (4, 2)
@test Base.alignment(stdout, π) == (1, 0)

struct MultilineIrrational <: AbstractIrrational
    repr::String
end
Base.show(io::IO, val::MultilineIrrational) = print(io, val.repr)
@test Base.alignment(stdout, MultilineIrrational("τ=6.28\n")) == (1, 5)
@test Base.alignment(stdout, MultilineIrrational("τ=6\n.28")) == (7, 0)

# spacing around dots in Diagonal, etc:
redminusthree = sprint((io, x) -> printstyled(io, x, color=:red), "-3", context=stdout)
@test Base.replace_with_centered_mark(redminusthree) == Base.replace_with_centered_mark("-3")

# `show` implementations for `Method`
let buf = IOBuffer()

    # single line printing by default
    show(buf, only(methods(sin, (Float64,))))
    @test !occursin('\n', String(take!(buf)))

    # two-line printing for rich display
    show(buf, MIME("text/plain"), only(methods(sin, (Float64,))))
    @test occursin('\n', String(take!(buf)))
end

@testset "basic `show_ir` functionality tests" begin
    mktemp() do f, io
        redirect_stdout(io) do
            let io = IOBuffer()
                for i = 1:length(Base.Compiler.ALL_PASS_NAMES)
                    # make sure we don't error on printing IRs at any optimization level
                    ir = only(Base.code_ircode(sin, (Float64,); optimize_until=i))[1]
                    @test try; show(io, ir); true; catch; false; end
                    compact = Core.Compiler.IncrementalCompact(ir)
                    @test try; show(io, compact); true; catch; false; end
                end
            end
        end
        close(io)
        @test isempty(read(f, String)) # make sure we don't unnecessarily lean anything into `stdout`
    end
end

@testset "issue #52772: drop uninformative `::Any` on unused SSA values" begin
    @noinline f_52772() = (println(); true)
    caller_52772(x) = (f_52772(); return x + 1)
    src = code_typed(caller_52772, (Int,))[1][1]
    output = sprint(io -> show(io, src))
    @test !occursin("::Any", output)
    @test occursin("f_52772", output)
end

@testset "IRCode: fix coloring of invalid SSA values" begin
    # get some ir
    function foo(i)
        j = i+42
        j == 1 ? 1 : 2
    end
    ir = only(Base.code_ircode(foo, (Int,)))[1]

    # replace an instruction
    add_stmt = ir.stmts[1]
    inst = Core.Compiler.NewInstruction(Expr(:call, add_stmt[:stmt].args[1], add_stmt[:stmt].args[2], 999), Int)
    node = Core.Compiler.insert_node!(ir, 1, inst)
    Core.Compiler.setindex!(add_stmt, node, :stmt)

    # the new node should be colored green (as it's uncompacted IR),
    # and its uses shouldn't be colored at all (since they're just plain valid references)
    str = sprint(; context=:color=>true) do io
        show(io, ir)
    end
    @test contains(str, "\e[32m%6 =")
    @test contains(str, "%1 = %6")

    # if we insert an invalid node, it should be colored appropriately
    Core.Compiler.setindex!(add_stmt, Core.Compiler.SSAValue(node.id+1), :stmt)
    str = sprint(; context=:color=>true) do io
        show(io, ir)
    end
    @test contains(str, "%1 = \e[31m%7")
end

@testset "issue #46947: IncrementalCompact double display of just-compacted nodes" begin
    # get some IR
    foo(i) = i == 1 ? 1 : 2
    ir = only(Base.code_ircode(foo, (Int,)))[1]

    instructions = length(ir.stmts)
    lines_shown(obj) = length(findall('\n', sprint(io->show(io, obj))))
    @test lines_shown(ir) == instructions

    # insert a couple of instructions, the last one first
    let inst = Core.Compiler.NewInstruction(Expr(:identity, 1), Nothing)
        Core.Compiler.insert_node!(ir, 4, inst)
    end
    let inst = Core.Compiler.NewInstruction(Expr(:identity, 2), Nothing)
        Core.Compiler.insert_node!(ir, 2, inst)
    end
    let inst = Core.Compiler.NewInstruction(Expr(:identity, 3), Nothing)
        Core.Compiler.insert_node!(ir, 2, inst)
    end
    instructions += 3
    @test lines_shown(ir) == instructions

    # compact the IR, ensuring we always show the same number of lines
    # (the instructions + a separator line)
    compact = Core.Compiler.IncrementalCompact(ir)
    @test lines_shown(compact) == instructions + 1
    state = Core.Compiler.iterate(compact)
    while state !== nothing
        @test lines_shown(compact) == instructions + 1
        state = Core.Compiler.iterate(compact, state[2])
    end
    @test lines_shown(compact) == instructions + 1

    ir = Core.Compiler.complete(compact)
    @test lines_shown(compact) == instructions + 1

    # a φ-node goes first, and what replaces it keeps that place
    ir = only(Base.code_ircode(foo, (Int,)))[1]
    Core.Compiler.insert_node!(ir, 1, Core.Compiler.NewInstruction(Expr(:identity, 4), Nothing))
    phi = Core.Compiler.insert_node!(ir, 1, Core.Compiler.NewInstruction(Core.PhiNode(), Nothing))
    compact = Core.Compiler.IncrementalCompact(ir)
    compact[Core.Compiler.OldSSAValue(phi.id)][:stmt] = Expr(:identity, 5)
    Core.Compiler.iterate(compact)
    @test count(":identity, 4", sprint(show, compact)) == 1
end

@testset "#46424: IncrementalCompact displays wrong basic-block boundaries" begin
    # get some cfg
    function foo(i)
        j = i+42
        j == 1 ? 1 : 2
    end
    ir = only(Base.code_ircode(foo, (Int,)))[1]

    # at every point we should be able to observe these three basic blocks
    function verify_display(ir)
        str = sprint(io->show(io, ir))
        @test contains(str, "1 ─ %1 = ")
        @test contains(str, r"2 ─ \s+ return 1")
        @test contains(str, r"3 ─ \s+ return 2")
    end
    verify_display(ir)

    # insert some instructions
    for i in 1:3
        inst = Core.Compiler.NewInstruction(Expr(:call, :identity, i), Int)
        Core.Compiler.insert_node!(ir, 2, inst)
    end

    # compact
    compact = Core.Compiler.IncrementalCompact(ir)
    verify_display(compact)

    # Compact the first instruction
    state = Core.Compiler.iterate(compact)

    # Insert some instructions here
    for i in 1:2
        inst = Core.Compiler.NewInstruction(Expr(:call, :identity, i), Int, Int32(1))
        Core.Compiler.insert_node_here!(compact, inst)
        verify_display(compact)
    end

    while state !== nothing
        state = Core.Compiler.iterate(compact, state[2])
        verify_display(compact)
    end

    # complete
    ir = Core.Compiler.complete(compact)
    verify_display(ir)
end

@testset "IncrementalCompact: display after the last statement was compacted" begin
    # `inflate_ir` makes a CFG whose index has the end of the last block
    foo(i) = i + 42
    get_ir() = Core.Compiler.inflate_ir(only(code_typed(foo, (Int,)))[1])

    # the compact for inlining still has blocks of the outer one after its own
    bar(i) = i == 1 ? 1 : 2
    outer = Core.Compiler.IncrementalCompact(only(Base.code_ircode(bar, (Int,)))[1])
    Core.Compiler.iterate(outer)
    compact = Core.Compiler.IncrementalCompact(outer, get_ir(), outer.result_idx)
    while Core.Compiler.iterate(compact) !== nothing
        @test contains(sprint(show, compact), "return")
    end
    @test contains(sprint(show, compact), r"└── +return %\d+\n─+\n *$")

    # the last block does not end before the node that is still to be attached to it
    ir = get_ir()
    inst = Core.Compiler.NewInstruction(Expr(:call, :identity, 1), Int)
    Core.Compiler.insert_node!(ir, length(ir.stmts), inst, #=attach_after=#true)
    compact = Core.Compiler.IncrementalCompact(ir)
    while compact.idx <= length(ir.stmts)
        Core.Compiler.iterate(compact)
    end
    @test contains(sprint(show, compact), r"│ +return %\d+\n─+\n *└── .*identity\(1\)")
end

@testset "IRCode: CFG display" begin
    # get a cfg
    function foo(i)
        j = i+42
        j == 1 ? 1 : 2
    end
    ir = only(Base.code_ircode(foo, (Int,)))[1]
    cfg = ir.cfg

    str = sprint(io->show(io, cfg))
    @test contains(str, r"CFG with \d+ blocks")
    @test contains(str, r"bb 1 \(stmt.+\) → bb.*")
end

@testset "IncrementalCompact: only used statements are displayed with a number" begin
    new_node(args...) = Core.Compiler.NewInstruction(Expr(:call, :identity, args...), Int)

    # make some IR where statements 1 and 2 are used by the next one
    ir = only(Base.code_ircode(() -> nothing, ()))[1]
    ssa1 = Core.Compiler.insert_node!(ir, 1, new_node(1))
    ssa2 = Core.Compiler.insert_node!(ir, 1, new_node(2, ssa1))
    Core.Compiler.insert_node!(ir, 1, new_node(3, ssa2))
    ir = Core.Compiler.compact!(ir)
    # add nodes that are not used, so that the numbers change
    Core.Compiler.insert_node!(ir, 1, new_node(4))
    Core.Compiler.insert_node!(ir, 1, new_node(5))

    function numbered(compact)
        lines = split(sprint(show, compact), '\n')
        return [i for i in 1:5 if contains(only(filter(contains("identity($i"), lines)), r"%\d+ += ")]
    end
    compact = Core.Compiler.IncrementalCompact(ir)
    @test numbered(compact) == [1, 2]
    while Core.Compiler.iterate(compact) !== nothing
        @test numbered(compact) == [1, 2]
        if compact.idx == 4
            # use a compacted statement in a node that is not compacted yet
            node = new_node(6, Core.SSAValue(compact.result_idx - 1))
            Core.Compiler.insert_node!(compact, Core.Compiler.OldSSAValue(compact.idx), node)
            break
        end
    end
    @test numbered(compact) == [1, 2, 3]
    while Core.Compiler.iterate(compact) !== nothing
        @test numbered(compact) == [1, 2, 3]
    end

    # a compacted φ node refers to statements that are not compacted yet as `OldSSAValue`s
    function foo(n)
        i = 0
        while i < n
            i += 1
        end
        return i
    end
    compact = Core.Compiler.IncrementalCompact(only(Base.code_ircode(foo, (Int,)))[1])
    seen = false
    while Core.Compiler.iterate(compact) !== nothing
        str = sprint(show, compact)
        for m in eachmatch(r"OldSSAValue\((\d+)\)", str)
            seen = true
            @test contains(str, Regex("%$(m[1]) += "))
        end
    end
    @test seen

    # nothing gets the number of a statement in a dead block, which a φ node still refers to
    ir = only(Base.code_ircode((c, x) -> 2 * (c ? x + 1 : x - 1), (Bool, Int)))[1]
    (; blocks) = ir.cfg
    ir.stmts.stmt[last(blocks[1].stmts)] = Core.GotoNode(3)
    filter!(!=(2), blocks[1].succs)
    empty!(blocks[2].preds)
    for _ in blocks[2].stmts
        Core.Compiler.insert_node!(ir, first(blocks[3].stmts), new_node(4))
    end
    compact = Core.Compiler.IncrementalCompact(ir, true)
    while Core.Compiler.iterate(compact) !== nothing
        @test !contains(sprint(show, compact), r"%\d+ += .*identity\(4\)")
    end
end

@testset "IncrementalCompact: correctly display attach-after nodes" begin
    # set some IR
    function foo(i)
        j = i+42
        return j
    end
    ir = only(Base.code_ircode(foo, (Int,)))[1]

    # insert a bunch of nodes, inserting both before and after instruction 1
    inst = Core.Compiler.NewInstruction(Expr(:call, :identity, 1), Int)
    Core.Compiler.insert_node!(ir, 1, inst)
    inst = Core.Compiler.NewInstruction(Expr(:call, :identity, 2), Int)
    Core.Compiler.insert_node!(ir, 1, inst)
    inst = Core.Compiler.NewInstruction(Expr(:call, :identity, 3), Int)
    Core.Compiler.insert_node!(ir, 1, inst, true)
    inst = Core.Compiler.NewInstruction(Expr(:call, :identity, 4), Int)
    Core.Compiler.insert_node!(ir, 1, inst, true)

    # at every point we should be able to observe these instructions (in order)
    function verify_display(ir)
        str = sprint(io->show(io, ir))
        lines = split(str, '\n')
        patterns = ["identity(1)",
                    "identity(2)",
                    "add_int",
                    "identity(3)",
                    "identity(4)",
                    "return"]
        line_idx = 1
        pattern_idx = 1
        while pattern_idx <= length(patterns) && line_idx <= length(lines)
            # we test pattern-per-pattern, in order,
            # so that we skip e.g. the compaction boundary
            if contains(lines[line_idx], patterns[pattern_idx])
                pattern_idx += 1
            end
            line_idx += 1
        end
        @test pattern_idx > length(patterns)
    end
    verify_display(ir)

    compact = Core.Compiler.IncrementalCompact(ir)
    verify_display(compact)

    state = Core.Compiler.iterate(compact)
    while state !== nothing
        verify_display(compact)
        state = Core.Compiler.iterate(compact, state[2])
    end

    ir = Core.Compiler.complete(compact)
    verify_display(ir)
end

@testset "issue #47288, #50149: IncrementalCompact display of nodes that are yet to be inserted" begin
    new_node(x) = Core.Compiler.NewInstruction(Expr(:call, :identity, x), Int)

    # get some IR, with a block (the third one) that falls through to the next
    foo(c, i) = (c ? i + 1 : i - 1) * 2
    ir = only(Base.code_ircode(foo, (Bool, Int)))[1]
    @test length(ir.cfg.blocks) == 4
    fallthrough = last(ir.cfg.blocks[3].stmts)
    ret = length(ir.stmts)

    # insert nodes in the IR, not in the order of their positions
    Core.Compiler.insert_node!(ir, ret, new_node(3))
    Core.Compiler.insert_node!(ir, 2, new_node(1))

    # compact the first instruction, then insert pending nodes, one of which is returned
    compact = Core.Compiler.IncrementalCompact(ir)
    state = Core.Compiler.iterate(compact)
    node = Core.Compiler.insert_node!(compact, Core.SSAValue(ret), new_node(4))
    Core.Compiler.insert_node!(compact, Core.SSAValue(ret), new_node(5))
    Core.Compiler.insert_node!(compact, Core.SSAValue(fallthrough), new_node(2), #=attach_after=#true)
    compact.ir.stmts[ret][:stmt] = Core.ReturnNode(Core.SSAValue(node.id))

    # the pending node should be shown with the number that refers to it (without coloring the use)
    str = sprint(show, compact; context=:color=>true)
    @test contains(str, "\e[32m%$(node.id) =")
    @test contains(str, "return %$(node.id)")

    # at every point we should be able to observe each node once, and in order
    markers(ir) = [m.match for m in eachmatch(r"identity\(\d\)", sprint(show, ir))]
    while state !== nothing
        @test markers(compact) == ["identity($i)" for i in 1:5]
        if compact.idx == fallthrough + 1 && length(compact.pending_perm) == 3
            # the third block does not end before the node that is attached to it
            @test contains(sprint(show, compact), r"└── .*identity\(2\).*\n.*4 ┄ .*φ")
        end
        state = Core.Compiler.iterate(compact, state[2])
    end
    @test markers(compact) == ["identity($i)" for i in 1:5]
    @test markers(Core.Compiler.complete(compact)) == ["identity($i)" for i in 1:5]

    # what is only used by uncompacted or pending nodes should be shown with its number
    bar(i) = (i + 42) * 2
    ir = only(Base.code_ircode(bar, (Int,)))[1]
    Core.Compiler.insert_node!(ir, 1, new_node(1))
    compact = Core.Compiler.IncrementalCompact(ir)
    Core.Compiler.iterate(compact)
    Core.Compiler.iterate(compact)
    @test contains(sprint(show, compact), r"─ +dynamic identity\(1\).*\n.* %2 = .*add_int")
    node = Core.Compiler.insert_node!(compact, Core.SSAValue(3), new_node(Core.SSAValue(2)))
    Core.Compiler.insert_node!(compact, Core.SSAValue(3), new_node(node))
    @test contains(sprint(show, compact), Regex("%$(node.id) = .*identity\\(%2\\)"))
end

let buf = IOBuffer()
    Base.show_tuple_as_call(buf, Symbol(""), Tuple{Function,Any})
    @test String(take!(buf)) == "(::Function)(::Any)"
end

module Issue49382
    abstract type Type49382 end
end
using .Issue49382
(::Type{Issue49382.Type49382})() = 1
@test sprint(show, methods(Issue49382.Type49382)) isa String

# Showing of bad SlotNumber in Expr(:toplevel)
let lowered = Meta.lower(Main, :(let y = 1; end))
    ci = lowered.args[1]
    @assert isa(ci, Core.CodeInfo)
    @test !isempty(ci.slotnames)
    ci.code[1] = Expr(:toplevel, Expr(:block, :($(Core.SlotNumber(1)) = 1)))
    # Check that this gets printed as `_1 = 1` not `y = 1`
    @test contains(sprint(show, ci), "_1 = 1")
end

# Pointers should be reprable
@test is_juliarepr(pointer([1]))
@test is_juliarepr(Ptr{Vector{Complex{Float16}}}(UInt(0xdeadbeef)))

# Toplevel MethodInstance with undef :uninferred
let topmi = ccall(:jl_new_method_instance_uninit, Ref{Core.MethodInstance}, ());
    topmi.specTypes = Tuple{}
    topmi.def = Main
    @test contains(repr(topmi), "Toplevel MethodInstance")
end

@testset "show(<do-block expr>) no trailing whitespace" begin
    do_expr1 = :(foo() do; bar(); end)
    @test !contains(sprint(show, do_expr1), " \n")
end

struct NoLengthDict{K,V} <: AbstractDict{K,V}
    dict::Dict{K,V}
    NoLengthDict{K,V}() where {K,V} = new(Dict{K,V}())
end
Base.iterate(d::NoLengthDict, s...) = iterate(d.dict, s...)
Base.IteratorSize(::Type{<:NoLengthDict}) = Base.SizeUnknown()
Base.eltype(::Type{NoLengthDict{K,V}}) where {K,V} = Pair{K,V}
Base.setindex!(d::NoLengthDict, v, k) = d.dict[k] = v

# Issue 55931
@testset "show AbstractDict with unknown length" begin
    x = NoLengthDict{Int,Int}()
    x[1] = 2
    str = sprint(io->show(io, MIME("text/plain"), x))
    @test contains(str, "NoLengthDict")
    @test contains(str, "1 => 2")
end

# Issue 56936
@testset "code printing of var\"keyword\" identifiers" begin
    @test_repr """:(var"do" = 1)"""
    @weak_test_repr """:(let var"let" = 1; var"let"; end)"""
end

# Issue 57076
@testset "show raw string given var\"str\"" begin
    # In show_sym, only backslashes and quotes should be escaped when printing var"this".
    @test_repr """:(var"\$" = 1)"""
    @test_repr """:(var"\\"" = 1)""" # var name is one quote character
    @test_repr """:(var"~!@#\$%^&*[]_+?" = 1)"""
    @test_repr """:(var"\a\b\t\n\v\f\r\e" = 1)"""
    @test_repr """:(var"\x01\u03c0\U03c0" = 1)"""
end

# test `print_signature_only::Bool` argument of `Base.show_method`
f_show_method(x::T) where T<:Integer = :integer
let m = only(methods(f_show_method))
    let io = IOBuffer()
        Base.show_method(io, m; print_signature_only=true)
        @test "f_show_method(x::T) where T<:Integer" == String(take!(io))
    end
    let s = sprint(show, m; context=:print_method_signature_only=>true)
        @test "f_show_method(x::T) where T<:Integer" == s
    end
end

@testset "issue #54028: Unstable SSA highlighting in code_warntype" begin
    using InteractiveUtils

    function foo_ssa_test(x)
        y = x[1]
        sin(y+1)
    end

    render_code_warntype(f, tt; color::Bool) = sprint(io -> begin
        ioc = IOContext(io, :color => color)
        code_warntype(ioc, f, tt)
    end)

    has_colored_ssa_lhs(str, color) =
        occursin(Regex("(\\e\\[$(color)m\\e\\[1m|\\e\\[1m\\e\\[$(color)m)%\\d+(\\e\\[22m\\e\\[39m|\\e\\[39m\\e\\[22m)\\s*="), str)

    has_colored_ssa_rhs(str, color) =
        occursin(Regex("(\\e\\[$(color)m\\e\\[1m|\\e\\[1m\\e\\[$(color)m)%\\d+(\\e\\[22m\\e\\[39m|\\e\\[39m\\e\\[22m)(?!\\s*=)"), str)

    @testset "strong SSA highlighted for Vector{Any}" begin
        str = render_code_warntype(foo_ssa_test, (Vector{Any},); color=true)
        @test has_colored_ssa_lhs(str, "91")
        @test has_colored_ssa_rhs(str, "91")
    end

    @testset "strong SSA highlighted for Vector{Real}" begin
        str = render_code_warntype(foo_ssa_test, (Vector{Real},); color=true)
        @test has_colored_ssa_lhs(str, "91")
        @test has_colored_ssa_rhs(str, "91")
    end

    @testset "mild SSA highlighted for Vector{Union{Int, Float64}}" begin
        str = render_code_warntype(foo_ssa_test, (Vector{Union{Int, Float64}},); color=true)
        @test has_colored_ssa_lhs(str, "33") || has_colored_ssa_lhs(str, "93")
        @test has_colored_ssa_rhs(str, "33") || has_colored_ssa_rhs(str, "93")
    end

    @testset "no SSA highlighting with color=false" begin
        str = render_code_warntype(foo_ssa_test, (Vector{Any},); color=false)
        @test !contains(str, "\e[91m")
        @test !contains(str, "\e[33m")
        @test !contains(str, "\e[93m")
    end

    @testset "no SSA highlighting with InteractiveUtils.highlighting[:warntype]=false" begin
        InteractiveUtils.highlighting[:warntype] = false
        str = render_code_warntype(foo_ssa_test, (Vector{Any},); color=true)
        @test !contains(str, "\e[91m")
        @test !contains(str, "\e[33m")
        @test !contains(str, "\e[93m")
        InteractiveUtils.highlighting[:warntype] = true
    end

    @testset "stable input has no unstable highlighting" begin
        str = render_code_warntype(foo_ssa_test, (Vector{Float64},); color=true)
        @test !contains(str, "\e[91m")
        @test !contains(str, "\e[33m")
        @test !contains(str, "\e[93m")
    end
end

# issue #62897: `show` of `Type{v}` with a non-type parameter must not be memory-unsafe
@testset "show Type{v} with value parameter" begin
    @test repr(Type{setindex!}) == "Type{setindex!}"
    @test repr(Type{1}) == "Type{1}"
    @test repr(Type{:sym}) == "Type{:sym}"
    @test repr(Type{(1, 2)}) == "Type{(1, 2)}"
    @test sprint(show, Type{1}; context=:compact => false) == "TypeEq{1}"
    @test repr("text/plain", Type{setindex!}) == "Type{setindex!}"
    @test repr("text/plain", Type{1}) == "Type{1}"
end

@testset "text/plain show falling back to show" begin
    @test repr("text/plain", Returns(1)) == repr(Returns(1)) == "Returns{$Int}(1)"
    @test repr("text/plain", splat(+)) == repr(splat(+)) == "splat(+)"
    @test repr("text/plain", Union{}) == "Union{}"
    @test repr("text/plain", 1:0) == "1:0 (empty range)"
    @test repr("text/plain", 1:0; context=:compact => true) == "1:0"
    oc = Base.Experimental.@opaque (x::Int) -> x
    @test repr("text/plain", oc) == repr(oc) == "(::$Int)->◌::$Int"
    @test sprint(show, MIME"text/plain"(), keys(Dict(1 => 2))) ==
          "KeySet for a Dict{$Int, $Int} with 1 entry. Keys:\n  1"
    @test sprint(show, MIME"text/plain"(), Set([1])) == "Set{$Int} with 1 element:\n  1"
end

@testset "show failed Task" begin
    t = Task(() -> error("show failed Task"))
    schedule(t)
    @test_throws TaskFailedException wait(t)
    str = repr("text/plain", t)
    @test startswith(str, repr(t) * "\nshow failed Task\nStacktrace:\n")
    @test repr(t) == "Task (failed) @0x" * string(UInt(pointer_from_objref(t)), base=16, pad=Sys.WORD_SIZE>>2)
end

@testset "show CancellationTokenSource" begin
    for (request, str) in ((Base.CANCEL_REQUEST_SAFE, "cancelled"),
                           (Base.CANCEL_REQUEST_ABANDON_EXTERNAL, "cancelled, abandon external"),
                           (Base.CANCEL_REQUEST_ABANDON_ALL, "cancelled, abandon all"))
        src = Base.CancellationTokenSource()
        @test repr(src) == "CancellationTokenSource(active)"
        Base.cancel!(src, request)
        @test repr(src) == "CancellationTokenSource($str)"
    end
end

@testset "IO without context" begin
    io = IOBuffer()
    @test !haskey(io, :compact)
    @test !((:compact => true) in io)
    @test_throws KeyError(:compact) io[:compact]
    @test get(io, :compact, 1) == 1
end

@testset "operator_associativity" begin
    for s in (:(=), :+=, :^, :→, :(=>), :<|, :||, :&&, :?, :!, :¬, :√)
        @test Base.operator_associativity(s) === :right
    end
    for s in (:+, :++, :*, :<, :(==), :<:, :>:, :sin, :foo)
        @test Base.operator_associativity(s) === :none
    end
    for s in (:-, :/, :|>, :⊗, :.+, ://)
        @test Base.operator_associativity(s) === :left
    end
end

@testset "dump SimpleVector" begin
    @test sprint(dump, Core.svec()) == "empty SimpleVector\n"
    @test sprint(dump, Core.svec(1, "a")) == "SimpleVector\n  1: $Int 1\n  2: String \"a\"\n"
    @test sprint(dump, Core.svec(1, Core.svec(2)); context=:limit => false) ==
          "SimpleVector\n  1: $Int 1\n  2: SimpleVector\n    1: $Int 2\n"
    @test sprint(io -> dump(io, Core.svec(1, Core.svec(2)); maxdepth=1)) ==
          "SimpleVector\n  1: $Int 1\n  2: SimpleVector\n"
    @test sprint(dump, [1, 2]) == "Array{$Int}((2,)) [1, 2]\n"
end

@testset "demangle_function_name" begin
    @test Base.demangle_function_name("f#kw") == "f"
    @test Base.demangle_function_name("f#3#4") == "f"
    @test Base.demangle_function_name("#f#1") == "#f#1"
    @test Base.demangle_function_name("f") == "f"
    @test Base.demangle_function_name(Symbol("g#2")) === :g
    @test sprint((io, n, t) -> Base.show_tuple_as_call(io, n, t; demangle=true), Symbol("h#1"), Tuple) == "h(...)"
    @test sprint(Base.show_tuple_as_call, Symbol("h#1"), Tuple) == "h#1(...)"
end

@testset "show unusual Expr forms" begin
    @test sprint(show, Expr(:gotoifnot, :x, 3)) == ":(unless x goto %3)"
    @test sprint(show, Expr(:null)) == ":(nothing)"
    @test sprint(show, Expr(:meta, :push_loc, :file, :f)) == ":(# meta: location file f)"
    @test sprint(show, Expr(:meta, :pop_loc)) == ":(# meta: pop location)"
    @test sprint(show, Expr(:meta, :pop_loc, 2)) == ":(# meta: pop locations (2))"
    @test sprint(show, Expr(:while, :c, :x)) == ":(while c\n      x\n  end)"
    @test sprint(show, Expr(:try, Expr(:block, :a), :e, Expr(:block, :b), false, Expr(:block, :c))) ==
          ":(try\n      a\n  catch e\n      b\n  else\n      c\n  end)"
    @test sprint(print, Expr(:quote, :a, :b)) == "quote\n    a\n    b\nend"
    @test sprint(show, Expr(:macrocall, Expr(:., :A, QuoteNode(1)), nothing)) == ":(A.1)"
    @test sprint(show, Expr(:macrocall, 1, nothing)) == ":(1)"
    @test sprint(Base.show_unquoted, Core.SSAValue(5), 0, 0; context=(:maxssaid => 2, :color => true)) ==
          "\e[31m%5\e[39m"
end

# These were printed as text that parses to another expression, or not at all
@testset "expressions that did not parse back" begin
    @testset "quoted expression as a branch or body" begin
        ex = :(true ? :(f(x)) : :(g(x)))
        @test string(ex) == "if true\n    :(f(x))\nelse\n    :(g(x))\nend"
        @test eval(Meta.parse(string(ex))) == :(f(x))
        @test eval(eval(Meta.parse(repr(ex)))) == :(f(x))
        @test string(Expr(:if, :c, Expr(:quote, Expr(:block, :a, :b)))) ==
            "if c\n    quote\n        a\n        b\n    end\nend"
    end

    @testset "`:` followed by whitespace" begin
        @test string(:(c ? 1 : (:))) == "if c\n    1\nelse\n    (:)\nend"
        for s in ("begin; (:); a; end", "begin; return (:); a; end", "f() do; (:); end",
                  "[(:) for i in x]", "((:) for i in x for j in y)", "a[(b; (:))]")
            test_repr(s, true)
        end
        @test string(:(f(:, x[:]))) == "f(:, x[:])"
    end

    @testset "$item in a row or macro call" for item in (
            "::T", "<:T", ">:T", "::T = 1", ".-x", ".-x * b", "+", "==", ":", "*()",
            "!=()", "-->(b, c, d)", "in", "in(b, c, d)", "isa => 1", "where")
        for s in ("[a ($item)]", "[($item) a]", "[a ($item) b; c d e]", "T[a ($item)]",
                  "@m a ($item)", "@m ($item) a")
            test_repr(s, true)
        end
    end
    @test string(:([a -b !c :d inner (::T)])) == "[a -b !c :d inner (::T)]"
    @test string(Meta.parse("[a \$b &c]")) == "[a \$b &c]"
    @test endswith(string(:(@m ::S (::T) -x (+))), "@m ::S (::T) -x (+)")

    # `begin` is an index there
    @testset "block in `T[...]`" begin
        for s in ("T[(() -> f(x)) for x in y]", "T[(a; b) c]", "T[(a; b); c]", "T[(a; b);; c]")
            test_repr(s, true)
        end
    end

    @testset "$cond as a condition" for cond in ("a = b", "a += b", "a .= b", "a := b", "a ~ b", "a => b")
        for s in ("(x for i in A if ($cond))", "if ($cond); x; end", "while ($cond); x; end",
                  "if a; x; elseif ($cond); y; else; z; end")
            test_repr(s, true)
        end
    end
    @test string(:(x for i in A if a == b || c)) == "(x for i = A if a == b || c)"

    @testset "line numbers between the bindings of `$head`" for head in (:let, :for)
        l = LineNumberNode(1, :none)
        str = "$head #= none:1 =# x = 1, #= none:1 =# #= none:1 =# y = 2 #= none:1 =#\n    x\nend"
        @test string(Expr(head, Expr(:block, l, :(x = 1), l, l, :(y = 2), l), Expr(:block, :x))) == str
        @test Base.remove_linenums!(Meta.parse(str)) ==
            Expr(head, Expr(:block, :(x = 1), :(y = 2)), Expr(:block, :x))
    end
end

@testset "showarg" begin
    @test sprint(Base.showarg, Int, true) == "Type{$Int}"
    @test sprint(Base.showarg, Int, false) == "::Type{$Int}"
    @test sprint(Base.showarg, Union{}[], false) == "::Vector{Union{}}"
    @test summary(Union{}[]) == "0-element Vector{Union{}}"
    @test summary(reinterpret(Int32, [1.0])) == "2-element reinterpret(Int32, ::Vector{Float64})"
    d = Dict(1 => 2)
    @test summary(Iterators.Pairs(d, keys(d))) ==
          "Iterators.Pairs(::Dict{$Int, $Int}, ::$(typeof(keys(d)))) with 1 entry"
end

@testset "bitstring of BitArray" begin
    # Bits are shown in index order, a space after each byte, and ": " between 64-bit chunks.
    function bitstring_ref(B)
        chunks = map(Iterators.partition(B, 64)) do c
            join(join(b ? '1' : '0' for b in byte) * (length(byte) == 8 ? " " : "")
                 for byte in Iterators.partition(c, 8))
        end
        return join(chunks, ": ")
    end
    for B in (falses(0), trues(3), falses(8), BitVector(isodd.(1:70)), BitMatrix(iseven.(reshape(1:130, 10, 13))))
        @test bitstring(B) == bitstring_ref(B)
    end
    @test bitstring(BitVector(isodd.(1:10))) == "10101010 10"
    @test sprint(Base.print_bit_chunk, UInt64(5), 3) == "101"
end

module ShowBindings
export c
const c = 1
global g::Int = 2
global d
x = 3
using Base: sin
import Base: cos
import Base.Iterators
import LinearAlgebra
Core.declare_const(@__MODULE__, :uc)
module A1
export amb, gv
amb = 1
gv = 2
end
module A2
export amb
amb = 2
end
using .A1, .A2
end

@testset "show Binding and BindingPartition" begin
    M = ShowBindings
    binding(s) = convert(Core.Binding, GlobalRef(M, s))
    partition(s) = Base.lookup_binding_partition(Base.get_world_counter(), binding(s))
    for (s, desc) in ((:c, "[exported] - constant binding"),
                      (:g, "- global variable with type $Int"),
                      (:d, "- weak global binding declared using `global` (implicit type Any)"),
                      (:x, "- global variable with type Any"),
                      (:sin, "- explicit `using` from Base.sin"),
                      (:cos, "- explicit `import` from Base.cos"),
                      (:Iterators, "- explicit `import` from Base.Iterators"),
                      (:LinearAlgebra, "- constant binding (declared with `import`)"),
                      (:uc, "- undefined const binding"),
                      (:amb, "- ambiguous binding - guard entry"),
                      (:gv, "- implicit `using` resolved to global $(M.A1).gv"),
                      (:tan, "- implicit `using` resolved to constant"),
                      (:not_a_binding, "- undefined binding - guard entry"))
        p = partition(s)
        world = "$(Int(p.min_world)):∞ $desc"
        @test repr("text/plain", p) == "BindingPartition for $M.$s\n   $world"
        @test repr(p) == "BindingPartition(for $M.$s: $world)"
        @test startswith(repr("text/plain", binding(s)), "Binding $M.$s\n   $world")
    end
    # older partitions are listed after the current one, with a finite max world
    lines = split(repr("text/plain", binding(:g)), '\n')
    @test length(lines) >= 3
    @test all(l -> occursin(r"^   \d+:\d+ - ", l), lines[3:end])
    @test repr("text/plain", binding(:never_looked_up)) == "Binding $M.never_looked_up - No partitions"
end

@testset "show EvalInto and IncludeInto" begin
    @test repr(Core.EvalInto(Main)) == "Main.eval"
    @test repr(Base.IncludeInto(Main)) == "Main.include"
    @test repr(Core.EvalInto(ShowBindings)) == "$ShowBindings.eval"
    # Base defines its own include function, so the short form does not apply
    @test repr(Base.IncludeInto(Base)) == "Base.IncludeInto(Base)"
    @test repr(Core.EvalInto(Base)) == "Core.EvalInto(Base)"
    # a module may define neither eval nor include
    @test repr(Core.EvalInto(Base.Iterators)) == "Core.EvalInto(Base.Iterators)"
    @test repr(Base.IncludeInto(Base.Iterators)) == "Base.IncludeInto(Base.Iterators)"
end
