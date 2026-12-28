# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, Random, Serialization, Base64
using Base.ScopedValues: with

@test isempty(Test.detect_closure_boxes(Serialization))

# Check that serializer hasn't gone out-of-frame
@test Serialization.sertag(Symbol) == 1
@test Serialization.sertag(()) == 68
@test Serialization.sertag(false) == 76

function create_serialization_stream(f::Function)
    s = IOBuffer()
    f(s)
    close(s)
end

# Tags
create_serialization_stream() do s
    Serialization.writetag(s, Serialization.sertag(Bool))
    @test take!(s)[end] == UInt8(Serialization.sertag(Bool))
end

create_serialization_stream() do s
    Serialization.write_as_tag(s, Serialization.sertag(Bool))
    @test take!(s)[end] == UInt8(Serialization.sertag(Bool))
end

create_serialization_stream() do s
    Serialization.write_as_tag(s, Serialization.sertag(Symbol))
    data = take!(s)
    @test data[end-1] == 0x00
    @test data[end] == UInt8(Serialization.sertag(Symbol))
end

# SubString

create_serialization_stream() do s
    ss = Any[SubString("12345", 2, 4),
             SubString(GenericString("12345"), 2, 4),
             SubString(s"12345", 2, 4),
             SubString(GenericString(s"12345"), 2, 4),]
    for x in ss
        serialize(s, x)
    end
    seek(s, 0)
    for x in ss
        y = deserialize(s)
        @test x == y
        @test typeof(x) == typeof(y)
    end
end

# Boolean & Empty & Nothing
create_serialization_stream() do s
    serialize(s, true)
    serialize(s, ())
    serialize(s, nothing)
    seek(s, 0)
    @test deserialize(s) === true
    @test deserialize(s) === ()
    @test deserialize(s) === nothing
end

# Ptr
create_serialization_stream() do s
    serialize(s, C_NULL)
    seekstart(s)
    @test deserialize(s) === C_NULL
end

# Integer
create_serialization_stream() do s
    serialize(s, 0x1)
    serialize(s, 32)
    serialize(s, 33)
    seek(s,0)
    @test deserialize(s) === 0x01
    @test deserialize(s) === 32
    @test deserialize(s) === 33
end

# Tuple
create_serialization_stream() do s
    tpl = (0x1,'a')
    serialize(s, tpl)

    len = 257
    lt = ntuple(_->0x1, len)
    serialize(s, lt)

    serialize(s, Tuple{})

    seek(s, 0)
    @test deserialize(s) === tpl
    @test deserialize(s) === lt
    @test deserialize(s) === Tuple{}
end

# Dict
create_serialization_stream() do s
    dct = Dict("A"=>1, "B"=>2)
    serialize(s, dct)
    seek(s, 0)
    @test deserialize(s) == dct
end

# Symbol
create_serialization_stream() do s
    gensym(len) = Symbol(repeat("A", len))

    smbl = gensym(1)
    serialize(s, smbl)

    smbl2 = gensym(10)
    serialize(s, smbl2)

    smbl3 = gensym(257)
    serialize(s, smbl3)

    seek(s, 0)
    @test deserialize(s) === smbl
    @test deserialize(s) === smbl2
    @test deserialize(s) === smbl3
end

# Module
create_serialization_stream() do s # user-defined module
    mod = b"SomeModule"
    modstring = String(mod)
    eval(Meta.parse("module $(modstring); end"))
    modtype = eval(Meta.parse("$(modstring)"))
    serialize(s, modtype)
    seek(s, 0)
    @test invokelatest(deserialize, s) === modtype
end

# DataType
create_serialization_stream() do s # standard types
    typ1 = UInt8
    serialize(s, typ1)
    typ2 = Bool
    serialize(s, typ2)

    seek(s, 0)
    @test deserialize(s) == typ1
    @test deserialize(s) == typ2
end

create_serialization_stream() do s # user-defined type
    usertype = "SerializeSomeType"
    eval(Meta.parse("abstract type $(usertype) end"))
    utype = eval(Meta.parse("$(usertype)"))
    serialize(s, utype)
    seek(s, 0)
    @test invokelatest(deserialize, s) === utype
end

create_serialization_stream() do s # user-defined type
    usertype = "SerializeSomeType1"
    eval(Meta.parse("mutable struct $(usertype); end"))
    utype = eval(Meta.parse("$(usertype)"))
    serialize(s, utype)
    seek(s, 0)
    @test invokelatest(deserialize, s) === utype
end

create_serialization_stream() do s # user-defined type
    usertype = "SerializeSomeType2"
    eval(Meta.parse("abstract type $(usertype){T} end"))
    utype = eval(Meta.parse("$(usertype)"))
    serialize(s, utype)
    seek(s, 0)
    @test invokelatest(deserialize, s) == utype
end

create_serialization_stream() do s # immutable struct with 1 field
    usertype = "SerializeSomeType3"
    eval(Meta.parse("struct $(usertype){T}; a::T; end"))
    utype = eval(Meta.parse("$(usertype)"))
    serialize(s, utype)
    seek(s, 0)
    @test invokelatest(deserialize, s) == utype
end

create_serialization_stream() do s # immutable struct with 2 fields
    usertype = "SerializeSomeType4"
    eval(Meta.parse("struct $(usertype){T}; a::T; b::T; end"))
    utval = eval(Meta.parse("$(usertype)(1,2)"))
    serialize(s, utval)
    seek(s, 0)
    @test invokelatest(deserialize, s) === utval
end

create_serialization_stream() do s # immutable struct with 3 fields
    usertype = "SerializeSomeType5"
    eval(Meta.parse("struct $(usertype){T}; a::T; b::T; c::T; end"))
    utval = eval(Meta.parse("$(usertype)(1,2,3)"))
    serialize(s, utval)
    seek(s, 0)
    @test invokelatest(deserialize, s) === utval
end

create_serialization_stream() do s # immutable struct with 4 fields
    usertype = "SerializeSomeType6"
    eval(Meta.parse("struct $(usertype){T}; a::T; b::T; c::T; d::T; end"))
    utval = eval(Meta.parse("$(usertype)(1,2,3,4)"))
    serialize(s, utval)
    seek(s, 0)
    @test invokelatest(deserialize, s) === utval
end

create_serialization_stream() do s # union types
    serialize(s, Union{Int,Float64})
    serialize(s, Union{Int,Missing})
    serialize(s, Union{Int,Float64,String})
    serialize(s, [Union{Int,Float64}, Union{String,Symbol}, Union{Int,Missing}])
    seek(s, 0)
    @test deserialize(s) === Union{Int,Float64}
    @test deserialize(s) === Union{Int,Missing}
    @test deserialize(s) === Union{Int,Float64,String}
    @test deserialize(s) == Type[Union{Int,Float64}, Union{String,Symbol}, Union{Int,Missing}]
end

# Expression
create_serialization_stream() do s
    expr = Meta.parse("a = 1")
    serialize(s, expr)

    expr2 = Meta.parse(repeat("a = 1;", 300))
    serialize(s, expr2)

    seek(s, 0)
    @test deserialize(s) == expr
    @test deserialize(s) == expr2
end

# Array
mutable struct TA1
    v::UInt8
end
create_serialization_stream() do s # small 1d array
    arr1 = fill(0x01, 10)    # small 1d array
    serialize(s, arr1)
    arr2 = fill(0x01, 3, 3)  # small 2d array
    serialize(s, arr2)
    arr3 = fill(0x0001, 50)  # large 1d array
    serialize(s, arr3)
    arr4 = reshape([true, false, false, false, true, false, false, false, true], 3, 3)
    serialize(s, arr4)       # boolean array

    arr5 = Vector{TA1}(undef, 3)
    arr5[2] = TA1(0x01)
    serialize(s, arr5)

    seek(s, 0)
    @test deserialize(s) == arr1
    @test deserialize(s) == arr2
    @test deserialize(s) == arr3
    @test deserialize(s) == arr4

    result = deserialize(s)
    @test !isassigned(result,1)
    @test !isassigned(result,3)
    @test result[2].v == arr5[2].v
end

# SubArray
create_serialization_stream() do s # slices
    slc1 = view(UInt8[1,1,1,1], 2:3)
    serialize(s, slc1)
    slc2 = view(repeat(UInt8[1,2,3,4], 1, 4), 1, 2:4)
    serialize(s, slc2)

    seek(s, 0)
    @test deserialize(s) == slc1
    @test deserialize(s) == slc2
end

# Objects that have a SubArray as a type in a type-parameter list
module ArrayWrappers

struct ArrayWrapper{T,N,A<:AbstractArray} <: AbstractArray{T,N}
    data::A
end
ArrayWrapper(data::AbstractArray{T,N}) where {T,N} = ArrayWrapper{T,N,typeof(data)}(data)
Base.size(A::ArrayWrapper) = size(A.data)
Base.size(A::ArrayWrapper, d) = size(A.data, d)
Base.getindex(A::ArrayWrapper, i::Real...) = getindex(A.data, i...)

end

let A = rand(3,4)
    for B in (view(A, :, 2:4), view(A, 2, 1:3))
        C = ArrayWrappers.ArrayWrapper(B)
        io = IOBuffer()
        serialize(io, C)
        seek(io, 0)
        Cd = deserialize(io)
        @test size(Cd) == size(C)
        @test Cd == B
    end
end

# Function
module DefinitelyNotMain
    serialize_test_function() = 1
    serialize_test_function2 = ()->1
end
serialize_test_function = DefinitelyNotMain.serialize_test_function
serialize_test_function2 = DefinitelyNotMain.serialize_test_function2
create_serialization_stream() do s # Base generic function
    serialize(s, sin)
    serialize(s, typeof)
    serialize(s, serialize_test_function)
    serialize(s, serialize_test_function2)

    seek(s, 0)
    @test deserialize(s) === sin
    @test deserialize(s) === typeof
    f1 = deserialize(s)
    f2 = deserialize(s)
    @test first(methods(f1)).module === DefinitelyNotMain
    @test first(methods(f2)).module === DefinitelyNotMain
    @test f1() === 1
    @test f2() === 1
end

# Anonymous Functions
# This needs to be run on `Main` since the serializer treats it differently.
@eval Main begin
    using Serialization
    $create_serialization_stream() do s
        local g() = :magic_token_anon_fun_test
        local gkw(; kw=:thekw) = kw
        serialize(s, g)
        serialize(s, g)
        serialize(s, gkw)

        seekstart(s)
        ds = Serializer(s)
        local g2 = deserialize(ds)
        $Test.@test g2 !== g
        $Test.@test Base.invokelatest(g2) === :magic_token_anon_fun_test
        $Test.@test Base.invokelatest(g2) === :magic_token_anon_fun_test
        deserialize(ds) === g2

        local gkw2 = deserialize(s)
        $Test.@test gkw2 !== gkw
        $Test.@test Base.invokelatest(gkw2) === :thekw
        $Test.@test Base.invokelatest(gkw2, kw="kwtest") === "kwtest"

        # issue #21793
        y = x -> (() -> x)
        seekstart(s)
        serialize(s, y)
        seekstart(s)
        y2 = deserialize(s)
        $Test.@test Base.invokelatest() do
            x2 = y2(2)
            x2()
        end === 2
    end
end

# issue #61063: an inner function is sent whole, also if a global of the same name holds it
@eval Main begin
    gen_inner61063(x) = (inner61063(; y=1) = (x, y); inner61063)
    inner61063 = gen_inner61063(2)
    global61063() = 3
    redefined61063() = 4
    old61063 = redefined61063
    const redefined61063 = 5
end
create_serialization_stream() do s
    serialize(s, Main.inner61063)
    serialize(s, typeof(Main.inner61063))
    serialize(s, Main.global61063)
    serialize(s, Main.old61063)

    seekstart(s)
    f = deserialize(s)
    @test parentmodule(typeof(f)) === Serialization.__deserialized_types__
    @test invokelatest(f) === (2, 1)
    @test invokelatest(f; y=3) === (2, 3)
    @test parentmodule(deserialize(s)) === Serialization.__deserialized_types__
    # a global function is sent by name, as long as the name refers to it
    @test deserialize(s) === Main.global61063
    f = deserialize(s)
    @test f !== Main.old61063
    @test invokelatest(f) === 4
end

# Task
# Runnable tasks drop CodeInstance hints but preserve explicit invoke targets.
serialization_task_result() = 42
create_serialization_stream() do s
    t = Task(serialization_task_result)
    serialize(s, t)
    seek(s, 0)
    r = deserialize(s)
    @test fetch(schedule(r)) === 42
    @test fetch(schedule(t)) === 42
end

serialization_task_invoke() = 43
serialization_task_invoke(x...) = x
function serialization_task_with_invoke(@nospecialize(f), @nospecialize(invoked))
    t = Core._task(f, 0, invoked)
    t.donenotify = Base.ThreadSynchronizer()
    return t
end
for invoked in (Tuple{Vararg}, which(serialization_task_invoke, (Vararg,)))
    create_serialization_stream() do s
        t = serialization_task_with_invoke(serialization_task_invoke, invoked)
        serialize(s, t)
        seek(s, 0)
        r = deserialize(s)
        @test fetch(schedule(r)) === ()
        @test fetch(schedule(t)) === ()
    end
end

create_serialization_stream() do s # user-defined type array
    f = () -> begin task_local_storage(:v, 2); return 1+1 end
    t = Task(f)
    Base.wait(schedule(t))
    serialize(s, t)
    seek(s, 0)
    r = deserialize(s)
    @test r.storage[:v] == 2
    @test r.state === :done
    @test r.exception === nothing
end

struct MyErrorTypeTest <: Exception end
create_serialization_stream() do s # user-defined type array
    t = Task(()->throw(MyErrorTypeTest()))
    @test_throws TaskFailedException(t) Base.wait(schedule(t))
    @test isa(t.exception, MyErrorTypeTest)
    serialize(s, t)
    seek(s, 0)
    r = deserialize(s)
    @test r.state === :failed
end

# corner case: undefined inside immutable struct
struct MyNullable{T}
    hasvalue::Bool
    value::T

    MyNullable{T}() where {T} = new(false)
end
create_serialization_stream() do s
    serialize(s, MyNullable{Any}())
    seekstart(s)
    n = deserialize(s)
    @test isa(n, MyNullable)
    @test !isdefined(n, :value)
end

# cycles
module CycleFoo
    echo(x)=x
    afunc = (x)->x
end
echo(x) = x
create_serialization_stream() do s
    A = Any[1,2,3,abs,abs,CycleFoo.afunc,CycleFoo.afunc,echo,echo,CycleFoo.echo,CycleFoo.echo,4,5]
    A[3] = A
    serialize(s, A)
    seekstart(s)
    b = deserialize(s)
    @test b[3] === b
    @test b[1] == 1
    @test b[4] === abs
    @test b[5] === b[4]
    @test b[5](-1) == 1

    @test b[6] === b[7]
    @test b[6]("Hello") == "Hello"

    @test b[8] === b[9]
    @test b[8]("World") == "World"

    @test b[10] === b[11]
    @test b[10]("foobar") == "foobar"

    @test b[end] == 5
    @test length(b) == length(A)
    @test isa(b,Vector{Any})
end

# shared references
create_serialization_stream() do s
    A = [1,2]
    B = [A,A]
    serialize(s, B)
    seekstart(s)
    C = deserialize(s)
    @test C == B
    @test C[1] === C[2]
end

mutable struct MSingle end
create_serialization_stream() do s
    x = MSingle()
    A = [x, x, MSingle()]
    serialize(s, A)
    seekstart(s)
    C = deserialize(s)
    @test A[1] === x === A[2] !== A[3]
    @test x !== C[1] === C[2] !== C[3]
end

# Regex
create_serialization_stream() do s
    r1 = r"a?b.*"
    serialize(s, r1)
    seekstart(s)
    r2 = deserialize(s)
    @test r1 == r2
end

# issue #13452
module Test13452
using Test, Serialization

module Shell
export foo
foo(_) = error("Instances must implement foo")
end

module Instance1
using ..Shell
Shell.foo(::Int) = "This is an Int"
end

using .Shell, .Instance1
io = IOBuffer()
serialize(io, foo)
str = String(take!(io))
@test !occursin("Instance1", str)
@test occursin("Shell", str)

end  # module Test13452

# issue #15163
mutable struct B15163{T}
    x::Array{T}
end
let b = IOBuffer()
    serialize(b,B15163([1]))
    seekstart(b)
    c = deserialize(b)
    @test isa(c,B15163) && c.x == [1]
end
# related issue #20066
let b = IOBuffer()
    serialize(b, Dict{Vector, Vector}())
    seekstart(b)
    c = deserialize(b)
    @test isa(c, Dict{Vector, Vector})
end

# issue #15849
let b = IOBuffer()
    vt = Tuple[(1,)]
    serialize(b, vt)
    seekstart(b)
    @test deserialize(b) == vt
end

# issue #1770
let a = ['T', 'e', 's', 't'],
    f = IOBuffer()

    # issue #1770
    serialize(f, a)
    seek(f, 0)
    @test deserialize(f) == a
    f = IOBuffer()
    serialize(f, a)
    seek(f, 0)
    @test deserialize(f) == a

    # issue #4414
    seek(f,0)
    serialize(f, :β)
    seek(f,0)
    @test deserialize(f) === :β
end

# issue #20324
struct T20324{T}
    x::T
end
let x = T20324[T20324(1) for _ = 1:2]
    b = IOBuffer()
    serialize(b, x)
    seekstart(b)
    y = deserialize(b)
    @test isa(y,Vector{T20324})
    @test y == x
end

@testset "serializer header" begin
    io = IOBuffer()
    serialize(io, ())
    seekstart(io)
    b = read(io)
    @test b[1] == Serialization.HEADER_TAG
    @test b[2:3] == b"JL"
    @test b[4] == Serialization.ser_version
    @test (b[5] & 0x3) == (ENDIAN_BOM == 0x01020304)
    @test ((b[5] & 0xc)>>2) == (sizeof(Int) == 8)
    @test (b[5] & 0xf0) == 0
    @test all(b[6:8] .== 0)

    # Detection of incompatible binary serializations
    function corrupt_header(bytes, offset, val)
        corrupted = copy(bytes)
        corrupted[offset] = val
        IOBuffer(corrupted)
    end
    @test_throws(
        ErrorException("""Cannot read stream serialized with a newer version of Julia.
                          Got data version 255 > current version $(Serialization.ser_version)"""),
        deserialize(corrupt_header(b, 4, 0xff)))
    @test_throws(ErrorException("Unknown word size flag in header"),
                 deserialize(corrupt_header(b, 5, 2<<2)))
    @test_throws(ErrorException("Unknown endianness flag in header"),
                 deserialize(corrupt_header(b, 5, 2)))
    other_endianness = bswap(ENDIAN_BOM)
    @test_throws(ErrorException("Serialized byte order mismatch ($(repr(other_endianness)))"),
                 deserialize(corrupt_header(b, 5, UInt8(ENDIAN_BOM != 0x01020304))))
end

# issue #26979
let io = IOBuffer()
    function gen_f(::T) where T
        return x -> T(x)
    end
    f = gen_f(1f0)
    serialize(io, f)
    seekstart(io)
    f2 = deserialize(io)
    @test invokelatest(f2, 1) === 1f0
end

# using a filename; #30151
let f = tempname(), x = [rand(2,2), :x, "hello"]
    serialize(f, x)
    @test deserialize(f) == x
    rm(f)
end

let f_data
    # a serialized function from v1.0/v1.1
    if Int === Int64
        f_data = "N0pMBwQAAAA0MxMAAAAAAAAAAAEFIyM1IzYiAAAAABBYH04BBE1haW6bRCIAAAAAIgAAAABNTEy+AQIjNRUAI+AjAQAAAAAAAAAfTgEETWFpbkQBAiM1AQdSRVBMWzNdvxBTH04BBE1haW6bRAMAAAAzLAAARkYiAAAAAE7BTBsVRuIWA1YkH04BBE1haW5EAQEq4SXhFgNWJB9OAQRNYWluRJ0o4CXiFgFVKOEVAAbiAQAAAAEAAAABAAAATuIVRuA0EAEMTGluZUluZm9Ob2RlH04BBE1haW6bRB9OAQRNYWluRAECIzUBB1JFUExbM13g3xXfFeIAAAAVRuKifX5MTExMTuIp"
    else
        f_data = "N0pMBwAAAAA0MxMAAAAAAAAAAAEFIyM1IzYiAAAAABBYH04BBE1haW6bRCIAAAAAIgAAAABNTEy+AQIjNRUAI78jAQAAAAAAAAAfTgEETWFpbkQBAiM1AQdSRVBMWzJdvxBTH04BBE1haW6bRAMAAAAzLAAARkYiAAAAAE7BTBsVRsEWA1YkH04BBE1haW5EAQEqwCXAFgNWJB9OAQRNYWluRJ0ovyXBFgFVKMAVAAbBAQAAAAEAAAABAAAATsEVRr80EAEMTGluZUluZm9Ob2RlH04BBE1haW6bRB9OAQRNYWluRAECIzUBB1JFUExbMl2/vhW+FcEAAAAVRsGifX5MTExMTsEp"
    end
    f = deserialize(IOBuffer(base64decode(f_data)))
    @test invokelatest(f, 10,3) == 23
    # that it refers to `Main` is not in the old format, but has to be known if a package image contains it
    @test Base.has_image_globalref(only(methods(f)))
end

# issue #33466, IdDict
let d = IdDict([1] => 2, [3] => 4), io = IOBuffer()
    serialize(io, d)
    seekstart(io)
    ds = deserialize(io)
    @test Dict(d) == Dict(ds)
    @test all([k in keys(ds) for k in keys(ds)])
end

# issue #35030, shared references to Strings
let s = join(rand('a':'z', 1024)), io = IOBuffer()
    serialize(io, (s, s))
    seekstart(io)
    s2 = deserialize(io)
    @test Base.summarysize(s2) < 2*sizeof(s)
end

# issue #56815: the body of an anonymous function with keyword arguments is a global function,
# if the anonymous function is created at top level. `@eval` does that here.
@testset "anonymous functions with keyword arguments" begin
    roundtrip(x) = deserialize(IOBuffer(sprint(serialize, x)))
    f = @eval Main ((x, y::T=1; p=x, kw...) where {T}) -> (x, y, p, T, values(kw))
    outer = @eval Main (; p=2) -> ((; q=p) -> (p, q))
    body = Base.bodyfunction(which(outer, ()))
    @test parentmodule(body) === Main
    fs = roundtrip((f, outer, body))
    for (f2, outer2, body2) in (fs, roundtrip(fs))
        @test f2 !== f && outer2 !== outer && body2 !== body
        @test invokelatest(f2, 3) === (3, 1, 3, Int, (;))
        @test invokelatest(f2, 3, 'a'; q=4, p=5) === (3, 'a', 5, Char, (; q=4))
        @test invokelatest(invokelatest(outer2)) === (2, 2)
        @test invokelatest(invokelatest(outer2; p=3); q=4) === (3, 4)
        @test invokelatest(invokelatest(body2, 5, outer2)) === (5, 5)
    end
    # A new process does not have a function with the name of the body
    code = "using Serialization; f, outer = deserialize(stdin); print((f(3; p=5, q=4), outer()(q=4)))"
    cmd = `$(Base.julia_cmd()) --startup-file=no -e $code`
    @test read(pipeline(IOBuffer(sprint(serialize, (f, outer))), cmd), String) ==
        string(((3, 1, 5, Int, (; q=4)), (2, 4)))

    # The body of a global function is sent by name, as the function itself, until its name is redefined
    named = @eval Main named56815(; p=2) = p
    body = Base.bodyfunction(which(named, ()))
    @test roundtrip((named, body)) === (named, body)
    @test Base.uncompressed_ast(roundtrip(which(named, ()))).code == Base.uncompressed_ast(which(named, ())).code
    @eval Main const named56815 = nothing
    named2 = roundtrip(named)
    @test named2 !== named
    @test invokelatest(named2) === 2
    @test invokelatest(named2; p=3) === 3
end

# issue #39895
@eval Main begin
    using Serialization
    let g = gensym(:g)
        closure = eval(:(f -> $g(x) = f(x)))
        inc(x) = x + 1
        b = IOBuffer()
        serialize(b, closure(inc))
        seekstart(b)
        f = deserialize(b)
        # this should not crash
        $Test.@test_broken f(1) == 2
    end
end

# issue #53536: types with the same name in several streams
@testset "names of deserialized types" begin
    # The name of a type in the first stream is one that `gensym` returns later in this session
    gensym_count() = parse(Int, chopprefix(String(gensym()), "##"))
    n = gensym_count() + 1000
    T = Symbol("##", n)
    # like `x -> (y -> (x, y, "stream 1"))`, but with this name for the type of the inner function
    f = Core.eval(Main, quote
        struct $T <: Function
            x
        end
        (g::$T)(y) = (g.x, y, "stream 1")
        x -> $(Expr(:new, T, :x))
    end)
    stream1 = sprint(serialize, f)
    stream2 = replace(stream1, "stream 1" => "stream 2") # as if written in another session
    f1 = deserialize(IOBuffer(stream1))
    while gensym_count() < n - 2 end
    f2s = [deserialize(IOBuffer(stream2)) for _ in 1:3]
    @test invokelatest(invokelatest(f1, 1), 2) == (1, 2, "stream 1")
    for f2 in f2s
        @test invokelatest(invokelatest(f2, 1), 2) == (1, 2, "stream 2")
    end

    # Two streams that are read at the same time
    f = Core.eval(Main, :(x -> (y -> (x, y, "stream 1"))))
    stream1 = sprint(serialize, f)
    stream2 = replace(stream1, "stream 1" => "stream 2")
    io1, io2 = Base.BufferStream(), Base.BufferStream()
    t1 = @async deserialize(io1)
    t2 = @async deserialize(io2)
    for (b1, b2) in zip(codeunits(stream1), codeunits(stream2))
        write(io1, b1)
        write(io2, b2)
        yield()
    end
    f1, f2 = fetch(t1), fetch(t2)
    @test invokelatest(invokelatest(f1, 1), 2) == (1, 2, "stream 1")
    @test invokelatest(invokelatest(f2, 1), 2) == (1, 2, "stream 2")
end

let c1 = Threads.Condition()
    c2 = Threads.Condition(c1.lock)
    lock(c2)
    t = @task nothing
    Base.schedule_on_notify!(c1, t)
    c3, c4 = deserialize(IOBuffer(sprint(serialize, [c1, c2])))::Vector{Threads.Condition}
    @test c3.lock === c4.lock
    @test islocked(c1)
    @test !islocked(c3)
    @test !isempty(c1.waitq)
    @test isempty(c2.waitq)
    @test isempty(c3.waitq)
    @test isempty(c4.waitq)
    notify(c1)
    unlock(c2)
    wait(t)
end

@testset "LazyString" begin
    l1 = lazy"a $1 b $2"
    l2 = deserialize(IOBuffer(sprint(serialize, l1)))
    @test l2.str === l1.str
    @test l2 == l1
    @test l2.parts === ()
end

@testset "Core.IntrinsicFunction" begin
    create_serialization_stream() do s
        serialize(s, Core.Intrinsics.add_int)
        serialize(s, Core.Intrinsics.xor_int)
        serialize(s, Core.Intrinsics.sub_float)
        seekstart(s)
        @test deserialize(s) === Core.Intrinsics.add_int
        @test deserialize(s) === Core.Intrinsics.xor_int
        @test deserialize(s) === Core.Intrinsics.sub_float
    end
end

@testset "Docstrings" begin
    undoc = Docs.undocumented_names(Serialization)
    @test_broken isempty(undoc)
    @test undoc == [:AbstractSerializer, :Serializer]
end

# test method definitions from v1.11
if Int === Int64
    let f_data = "N0pMGgQAAAAWAQEFdGh1bmsbFUbnFgEBBXRodW5rGxVG4DoWAQEGbWV0aG9kAQtmMTExX3RvXzExMhUABuABAAAA4BUAB+AAAAAAThVG4DQQAQxMaW5lSW5mb05vZGUfTptEH04BBE1haW5EAQ90b3AtbGV2ZWwgc2NvcGUBBG5vbmW+vhUAAd8V305GTk4JAQAAAAAAAAAJ//////////9MTExMAwADAAUAAAX//xYBAQZtZXRob2QsBwAWAlYkH06bRAEGVHlwZW9mLAcAFgNWJB9Om0QBBHN2ZWMo4iQfTptETxYBViQfTptEAQRzdmVjFgRWJB9Om0QBBHN2ZWMo4yjkGhfgAQRub25lFgMBBm1ldGhvZCwHACjlGxVG5AEBXhYDViQfTptElyQfTp5EAQNWYWzhFgFWKOEWBFYkH06eRAELbGl0ZXJhbF9wb3co4CXhKOI6KOMVAAbkAQAAAAEAAAABAAAAAQAAAAAAAADkFQAH5AAAAAAAAAAAAAAAAAAAAAAAAAAAThVG4DQsCwAfTgEETWFpbkQBBG5vbmUBBG5vbmW/vhUAAeGifRXhAAhORk5OCQEAAAAAAAAACf//////////TExMTAMAAwAFAAAF//86ThUABucBAAAAAQAAAAEAAAABAAAAAQAAAAEAAAABAAAAAAAAAOcVAAfnAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABOFUbgNCwLAB9OAQRNYWluRCwNAAEEbm9uZb6+FQAB3xXfTkZOTgkBAAAAAAAAAAn//////////0xMTEwDAAMABQAABf//"
        @eval Main function f111_to_112 end
        ex = with(Serialization.current_module => Main) do
            deserialize(IOBuffer(base64decode(f_data)))
        end
        # v1.11 lowering returns the creation of the generic function from a nested thunk,
        # whose rewrite into a `Core.define_method` call must not stay in the `return`
        function returns_expr(src::Core.CodeInfo)
            for stmt in src.code
                isa(stmt, Core.ReturnNode) && isdefined(stmt, :val) && isa(stmt.val, Expr) &&
                    return true
                Meta.isexpr(stmt, :thunk) && (@__FUNCTION__)(stmt.args[1]::Core.CodeInfo) &&
                    return true
            end
            return false
        end
        @test !returns_expr(ex.args[1]::Core.CodeInfo)
        @test Core.eval(Main, (ex.args[1]::Core.CodeInfo).code[1]) ===
            @invokelatest getglobal(Main, :f111_to_112)
        Core.eval(Main, ex)
        @test @invokelatest(Main.f111_to_112(16)) == 256
    end
end

@testset "MemoryRef" begin
    old_m = Memory{Int}(undef, 10)
    for i in 1:10
        old_m[i] = i^2
    end
    # Test roundtrip at every offset
    for idx in 1:10
        old_x = memoryref(old_m, idx)
        @test old_x[] == idx^2
        old_d = Dict(:x => old_x)

        old_str = sprint(serialize, old_d)
        new_d = deserialize(IOBuffer(old_str))

        @test new_d[:x] isa MemoryRef
        @test new_d[:x][] == idx^2
    end
end

@testset "Memory" begin
    old_m = Memory{Int}(undef, 10)
    for i in 1:10
        old_m[i] = i^3
    end
    @test old_m[5] == 125
    old_d = Dict(:m => old_m)

    old_str = sprint(serialize, old_d)
    new_d = deserialize(IOBuffer(old_str))

    @test new_d[:m] isa Memory
    @test new_d[:m][5] == 125
end

@testset "CancellationTokenSource" begin
    using Base: cancel!, CancellationToken, CancellationTokenSource
    # a diamond: identity sharing of parents must survive the round-trip
    root = CancellationTokenSource()
    left = CancellationTokenSource(CancellationToken(root))
    right = CancellationTokenSource(CancellationToken(root))
    child = CancellationTokenSource(CancellationToken(left), CancellationToken(right))
    buf = IOBuffer()
    serialize(buf, (root, left, right, child))
    seekstart(buf)
    r2, l2, rt2, c2 = deserialize(buf)
    @test r2 isa CancellationTokenSource && c2.nparents == 2
    @test Base._cancel_parent(c2, 1) === l2 && Base._cancel_parent(c2, 2) === rt2
    @test Base._cancel_parent(l2, 1) === r2 && Base._cancel_parent(rt2, 1) === r2
    @test !Base.iscancelled(c2)
    # the deserialized graph is relinked: cancelling its root reaches the leaf
    cancel!(r2)
    @test Base.iscancelled(c2) && Base.iscancelled(l2) && Base.iscancelled(rt2)
    # ...without affecting the original graph
    @test !Base.iscancelled(root) && !Base.iscancelled(child)

    # cancellation state round-trips
    src = CancellationTokenSource()
    cancel!(src, Base.CANCEL_REQUEST_ABANDON_EXTERNAL)
    buf = IOBuffer()
    serialize(buf, src)
    seekstart(buf)
    s2 = deserialize(buf)
    @test Base.cancel_severity(s2) === Base.CANCEL_REQUEST_ABANDON_EXTERNAL

    # the copy is independent: cancelling the original after serialization
    # does not affect the deserialized graph
    p = CancellationTokenSource()
    c = CancellationTokenSource(CancellationToken(p))
    buf = IOBuffer()
    serialize(buf, (p, c))
    seekstart(buf)
    cancel!(p) # does not affect the serialized bytes
    p3, c3 = deserialize(buf)
    @test !Base.iscancelled(p3)
    @test !Base.iscancelled(c3) # p3 was not cancelled at relink time

    # deserializing under an already-cancelled parent is born cancelled:
    # a stream may legally record a cancelled parent with an uncancelled
    # child (e.g. the serializer raced an in-flight cancel! walk); the
    # child inherits the state when it relinks under the parent
    p = CancellationTokenSource()
    c = CancellationTokenSource(CancellationToken(p))
    Base._raise_state!(p, 0x01) # cancel p without walking to c
    @test !Base.iscancelled(c)
    buf = IOBuffer()
    serialize(buf, c) # parents serialize first, with their state
    seekstart(buf)
    c4 = deserialize(buf)
    @test Base.iscancelled(Base._cancel_parent(c4, 1))
    @test Base.iscancelled(c4)

    # a corrupt stream cannot inject an out-of-range severity
    src = CancellationTokenSource()
    buf = IOBuffer()
    serialize(buf, src)
    data = take!(buf)
    data[end] = 0xbf # state byte: invalid severity 0xbf
    @test_throws ArgumentError deserialize(IOBuffer(data))
end

@testset "WaitEntryN" begin
    # variable-sized runtime object: it must be reconstructed through the
    # runtime allocator (the generic path would allocate only the fixed
    # datatype size, and the GC would then scan a nonexistent slot tail)
    w = Base.WaitEntryN(current_task(), 4)
    buf = IOBuffer()
    serialize(buf, w)
    seekstart(buf)
    w2 = deserialize(buf)
    @test w2 isa Core.WaitEntryN
    @test Base._nslots(w2) == 4
    # transient wait state does not round-trip: no task, fresh free slots
    @test (@atomic :monotonic w2.task) === nothing
    @test all(i -> Base._slot_owner(w2, i) === nothing, 1:4)
    GC.gc(true)
    # identity sharing within one stream
    buf = IOBuffer()
    serialize(buf, (w, w))
    seekstart(buf)
    a, b = deserialize(buf)
    @test a === b && Base._nslots(a) == 4
    GC.gc(true)
end

function serialize_roundtrip(x)
    buf = IOBuffer()
    serialize(buf, x)
    seekstart(buf)
    return deserialize(buf)
end

@testset "numeric scalars" begin
    for x in (Int8(-5), 0xab, Int16(-300), 0xabcd, Int32(-7), Int32(typemax(Int32)), 0xabcdef01,
              -7, typemin(Int32) - 1, typemax(Int), 0xabcdef0123456789,
              typemin(Int128), typemax(UInt128), Float16(1.5), 1.25f0, -2.5, 'λ')
        @test serialize_roundtrip(x) === x
    end
    @test isequal(serialize_roundtrip(NaN32), NaN32)
end

@testset "back references past 65535 objects" begin
    # objects past this count are referenced with a 32-bit offset
    v = Any[Ref(i) for i in 1:70_000]
    push!(v, v[end], v[1])
    w = serialize_roundtrip(v)
    @test length(w) == length(v)
    @test w[end-1] === w[end-2]
    @test w[end] === w[1]
    @test w[end-1][] == 70_000
end

@testset "Memory contents" begin
    m = Memory{Any}(undef, 5)
    m[1] = "a string longer than seven bytes"
    m[2] = m[1]
    m[4] = m
    m[5] = 1.5
    m2 = serialize_roundtrip(m)
    @test m2 isa Memory{Any} && length(m2) == 5
    @test m2[1] == m[1]
    @test m2[2] === m2[1]
    @test !isassigned(m2, 3)
    @test m2[4] === m2
    @test m2[5] === 1.5

    ms = Memory{String}(undef, 3)
    ms[1] = "x"; ms[3] = "z"
    ms2 = serialize_roundtrip(ms)
    @test ms2 isa Memory{String}
    @test ms2[1] == "x" && !isassigned(ms2, 2) && ms2[3] == "z"

    @test serialize_roundtrip(Memory{Int}(undef, 0)) isa Memory{Int}
    @test isempty(serialize_roundtrip(Memory{Int}(undef, 0)))
    @test serialize_roundtrip(Memory{Any}(undef, 0)) isa Memory{Any}
    @test isempty(serialize_roundtrip(Memory{Any}(undef, 0)))

    # booleans are run-length encoded, with runs capped at 127
    bits = vcat(fill(true, 300), fill(false, 2), [true, false, true])
    mb = Memory{Bool}(undef, length(bits))
    copyto!(mb, bits)
    mb2 = serialize_roundtrip(mb)
    @test mb2 isa Memory{Bool}
    @test collect(mb2) == bits
    @test isempty(serialize_roundtrip(Memory{Bool}(undef, 0)))
end

struct PtrBits
    tag::UInt8
    ptr::Ptr{Cvoid}
    rest::Tuple{Int16, @NamedTuple{str::Cstring, n::Int}}
end

@testset "raw pointers in arrays of isbits types" begin
    p = Ptr{Cvoid}(16) # never dereferenced
    for (x, y) in Any[
            p => C_NULL,
            Ptr{Int}(p) => Ptr{Int}(C_NULL),
            Cstring(p) => Cstring(C_NULL),
            Cwstring(p) => Cwstring(C_NULL),
            (p, 1, p) => (C_NULL, 1, C_NULL),
            PtrBits(1, p, (2, (str=Cstring(p), n=3))) => PtrBits(1, C_NULL, (2, (str=Cstring(C_NULL), n=3)))]
        T = typeof(x)
        for a in Any[[x, y, x], [x y; y x; x x], fill(x), Memory{T}([x, y, x])]
            b = serialize_roundtrip(a)
            @test typeof(b) === typeof(a) && size(b) == size(a)
            @test all(z -> z === y, b)
            @test a[1] === x # the original is not changed
        end
        @test serialize_roundtrip(view([x, x, x], 2:3))[:] == [y, y]
        @test serialize_roundtrip(T[]) == T[]
    end

    # other arrays are written without a copy
    @test Serialization.has_pointers(PtrBits)
    @test !Serialization.has_pointers(Tuple{UInt, Complex{Float64}, Char, Nothing})
end

@testset "Tuple types" begin
    @test serialize_roundtrip(Tuple) === Tuple
    for T in (Tuple{Int8,Int16,Int32,Rational{Int}}, Tuple{Int8,Int16,Int32,Int64,Rational{Int}},
              Tuple{Rational{Int8},Vararg{Rational{Int16}}})
        @test serialize_roundtrip(T) === T
    end
end

@testset "UnionAll that binds the type variables of a wrapper in another order" begin
    A, B = Pair.var, Pair.body.var
    inner = UnionAll(A, Pair{A,B}) # `B` is free
    swapped = UnionAll(B, inner)   # `B` is the first parameter
    @test swapped{Int} == Pair{<:Any,Int}
    for T in (swapped, UnionAll(B, Vector{inner}))
        @test serialize_roundtrip(T) === T
    end
    # a free variable is read back as a new one, but the same one in the whole stream
    for (B2, inner2) in (serialize_roundtrip((B, inner)), reverse(serialize_roundtrip((inner, B))))
        @test UnionAll(B2, inner2) === swapped
    end
end

@testset "UnionAll with free type variables" begin
    # the body of a type wrapper, with its outer variable left free
    @test serialize_roundtrip(Dict.body) === Dict.body
    @test serialize_roundtrip(Dict) === Dict
end

# issue #65362
struct Wrapper65362{T}
    x::T
end
struct Recursive65362{T}
    x::T
    next::Union{Nothing, Recursive65362{T}}
end
struct Bounded65362{S, T<:AbstractVector{S}}
    x::T
end

@testset "UnionAll that binds the type variables of a wrapper" begin
    body = Base.unwrap_unionall(Wrapper65362)
    rewrap(T) = UnionAll(Wrapper65362.var, T)
    sig = only(methods(Wrapper65362{Int})).sig # the default constructor
    types = Any[
        Wrapper65362, # the others must not refer back to the body of this one
        sig,
        only(methods(Recursive65362)).sig,
        rewrap(Vector{body}),
        rewrap(Tuple{Wrapper65362.var, Vararg{body}}),
        rewrap(Union{Vector{Int}, Vector{body}}),
        rewrap(Tuple{S, S} where S<:body),
        Base.rewrap_unionall(Ref{Base.unwrap_unionall(Bounded65362)}, Bounded65362),
        UnionAll(Bounded65362.var, Ref{Bounded65362.body}),
        rewrap(Tuple{Wrapper65362, body}), # binds the variable twice
    ]
    for back in (map(serialize_roundtrip, types), serialize_roundtrip(types))
        @test !any(Base.has_free_typevars, back)
        @test all(splat(==), zip(back, types))
        @test Tuple{Type{Wrapper65362{Int}}, Int} <: back[2]
    end
    # The signature of the outer constructor binds the same variable, but contains only the wrapper,
    # not its body. So it is written as it is, and a repeated one can refer back to it.
    outer = only(methods(Wrapper65362)).sig
    @test outer.var === Wrapper65362.var
    s = Serializer(IOBuffer())
    serialize(s, outer)
    @test Serialization._getcycle(s, outer.body) != -1
end

@testset "serialization errors" begin
    @test_throws ErrorException("cannot serialize a running Task") serialize(IOBuffer(), current_task())
    buf = IOBuffer()
    serialize(buf, 1)
    b = take!(buf)
    b[2] = UInt8('X')
    @test_throws ErrorException("Unsupported serialization format (got header magic bytes 88 76)") deserialize(IOBuffer(b))
    @test_throws "cannot serialize MethodCache objects" serialize(IOBuffer(), Core.methodtable.cache)
    oc = Base.Experimental.@opaque (x::Int) -> 2x # issue #62180
    @test_throws "cannot serialize OpaqueClosure objects" serialize(IOBuffer(), oc)
    @test_throws "cannot serialize OpaqueClosure objects" serialize(IOBuffer(), [(1, oc)])
    @test serialize_roundtrip(typeof(oc)) === typeof(oc)
    @test_throws "GenericMemory{:atomic} currently cannot be serialized" serialize(IOBuffer(), AtomicMemory{Int}(undef, 1))
end

@testset "old :method expressions" begin
    # without a module context the expression is returned unchanged
    e = Expr(:method, :f_old_method)
    @test serialize_roundtrip(e) == e
    with(Serialization.current_module => Main) do
        @test serialize_roundtrip(Expr(:method, GlobalRef(Base, :f_old_method))) ==
            Expr(:call, GlobalRef(Core, :define_method), Base, QuoteNode(:f_old_method))
        @test serialize_roundtrip(Expr(:method, GlobalRef(Base, :f_old_method), :sig, :code)) ==
            Expr(:call, GlobalRef(Core, :define_method), Base, QuoteNode(:f_old_method), :sig, :code)
        @test serialize_roundtrip(Expr(:method, false, :sig, :code)) ==
            Expr(:call, GlobalRef(Core, :define_method), Main, false, :sig, :code)
    end
end

@testset "missing" begin
    @test serialize_roundtrip(missing) === missing
    v = Union{Missing,Int}[1, missing, 3]
    @test isequal(serialize_roundtrip(v), v)
    @test serialize_roundtrip(Some(missing)) === Some(missing)
end

@testset "numbers given to objects on several threads" begin
    # each thread has a serializer of its own, but all of them take numbers from the same table
    script = """
        using Serialization
        objects = [Ref(0) for _ in 1:10_000, _ in 1:Threads.nthreads()]
        numbers = zeros(UInt64, size(objects))
        Threads.@threads :static for i in axes(objects, 2)
            s = Serializer(IOBuffer())
            for j in axes(objects, 1)
                numbers[j, i] = Serialization.object_number(s, objects[j, i])
            end
        end
        print(length(numbers) - length(unique(numbers)))
        """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --threads=4 -e $script`) == "0"
end

module SerializeMethodFields
@generated sergen(x) = :(x + 1)
serrec(x) = x
allow_recursion(_...) = true
Base.Experimental.@MethodTable SerMT
Base.Experimental.@overlay SerMT sin(x::Float64) = 1.0
end

@testset "Method fields" begin
    m = which(SerializeMethodFields.sergen, (Int,))
    m2 = serialize_roundtrip(m)
    @test m2.sig == m.sig && m2.module === SerializeMethodFields
    @test m2.generator isa typeof(m.generator)
    @test m2.generator.gen === m.generator.gen
    @test m2.generator.argnames === m.generator.argnames
    @test m2.generator.spnames === m.generator.spnames

    m = which(SerializeMethodFields.serrec, (Int,))
    m.recursion_relation = SerializeMethodFields.allow_recursion
    m2 = serialize_roundtrip(m)
    @test m2.recursion_relation === SerializeMethodFields.allow_recursion

    om = only(Base.MethodList(SerializeMethodFields.SerMT).ms)
    @test_throws ErrorException("cannot serialize Method objects with external method tables") serialize(IOBuffer(), om)
end

@testset "MethodInstance, MethodTable and PhiNode" begin
    m = which(SerializeMethodFields.serrec, (Int,))
    mi = Base.specialize_method(m, Tuple{typeof(SerializeMethodFields.serrec), Int}, Core.svec())
    mi2 = serialize_roundtrip(mi)
    @test mi2 isa Core.MethodInstance
    @test mi2.specTypes == mi.specTypes
    @test mi2.def.sig == m.sig
    @test serialize_roundtrip(Core.methodtable) === Core.methodtable
    phi = Core.PhiNode(Int32[1, 2], Any[3, 4])
    phi2 = serialize_roundtrip(phi)
    @test phi2.edges == phi.edges && phi2.values == phi.values
end

@testset "types that occur in the methods of their parameters" begin
    # Anonymous functions from `Main` are sent with their methods. The signature of the method
    # of `f` is `Tuple{typeof(f)}`, and that of the method of `g` is `Tuple{typeof(g),Int}`.
    f = @eval Main () -> 42
    g = @eval Main (x::Int) -> x + 1
    f2 = serialize_roundtrip([(f,)])[1][1]
    @test f2 !== f
    @test invokelatest(f2) === 42
    @test invokelatest(serialize_roundtrip((x = f,)).x) === 42
    g2, y = serialize_roundtrip([(g, 1)])[1]
    @test invokelatest(g2, y) === 2
    T = serialize_roundtrip(Tuple{typeof(f)})
    @test only(methods(T.parameters[1].instance)).sig === T
    a, b = serialize_roundtrip(([(f,)], [(f,)]))
    @test a[1] === b[1]

    m = only(methods(f))
    mi = serialize_roundtrip(Base.specialize_method(m, m.sig, Core.svec()))
    @test mi.specTypes === mi.def.sig

    # each function has a method that takes the other one
    p = @eval Main () -> 1
    q = @eval Main () -> 2
    @eval Main (::$(typeof(p)))(::$(typeof(q))) = 3
    @eval Main (::$(typeof(q)))(::$(typeof(p))) = 4
    p2, q2 = serialize_roundtrip([(p, q)])[1]
    @test invokelatest(p2) === 1
    @test invokelatest(q2) === 2
    @test invokelatest(p2, q2) === 3
    @test invokelatest(q2, p2) === 4
end

@testset "finished Tasks" begin
    t = Task(() -> error("task failed"))
    schedule(t)
    @test_throws TaskFailedException wait(t)
    t2 = serialize_roundtrip(t)
    @test istaskfailed(t2)
    @test t2.result.ex == ErrorException("task failed")
end

@testset "reset_state" begin
    s = Serializer(IOBuffer())
    serialize(s, [1, 2])
    @test s.counter > 0
    @test Serialization.reset_state(s) === s
    @test s.counter == 0
    @test isempty(s.backref_table)
end

# Knows the objects of several streams, like the serializers of Distributed
mutable struct SharingSerializer{I<:IO} <: AbstractSerializer
    io::I
    counter::Int
    table::IdDict{Any,Any}
    pending_refs::Vector{Int}
    known_object_data::Dict{UInt64,Any}
end
SharingSerializer(io::IO, known) = SharingSerializer(io, 0, IdDict{Any,Any}(), Int[], known)
Serialization.lookup_object_number(s::SharingSerializer, n::UInt64) = get(s.known_object_data, n, nothing)
function Serialization.remember_object(s::SharingSerializer, @nospecialize(o), n::UInt64)
    s.known_object_data[n] = o
    nothing
end

@testset "a function that arrives in several streams" begin
    f = @eval Main x -> (y -> x + y)
    io = IOBuffer()
    serialize(SharingSerializer(io, Dict{UInt64,Any}()), f)
    data = take!(io)
    for n in 0:5:length(data)-1
        # the rest of the first stream arrives only after the second one was read
        known = Dict{UInt64,Any}()
        io = Base.BufferStream()
        write(io, data[1:n])
        t = @async deserialize(SharingSerializer(io, known))
        yield()
        f2 = deserialize(SharingSerializer(IOBuffer(data), known))
        @test nameof(f2) === nameof(f)
        @test invokelatest(invokelatest(f2, 1), 2) === 3
        write(io, data[n+1:end])
        @test fetch(t) === f2

        # the first stream ends early
        known = Dict{UInt64,Any}()
        @test_throws EOFError deserialize(SharingSerializer(IOBuffer(data[1:n]), known))
        f2 = deserialize(SharingSerializer(IOBuffer(data), known))
        @test nameof(f2) === nameof(f)
        @test invokelatest(invokelatest(f2, 1), 2) === 3
    end
end
