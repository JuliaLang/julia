# This file is a part of Julia. License is MIT: https://julialang.org/license

import Base.copy, Base.==
using Random
using InteractiveUtils: code_llvm

import Libdl

# for cfunction_closure
include("testenv.jl")
# for cfunction error
isdefined(Main, :MacroCalls) || @eval Main include("testhelpers/MacroCalls.jl")
using Main.MacroCalls
isdefined(Main, :MSANHelpers) || @eval Main include("testhelpers/MSANHelpers.jl")
using Main.MSANHelpers

const libccalltest = "libccalltest"

const verbose = false
ccall((:set_verbose, libccalltest), Cvoid, (Int32,), verbose)

@eval function cvarargs()
    strp = Ref{Ptr{Cchar}}(0)
    fmt = "%3.1f"
    len = ccall(:asprintf, Cint, (Ptr{Ptr{Cchar}}, Cstring, Cfloat...), strp, fmt, 0.1)
    str = unsafe_string(strp[], len)
    Libc.free(strp[])
    return str
end
@test cvarargs() == "0.1"


# test multiple-type vararg handling (there's no syntax for this currently)
@eval function foreign_varargs()
    strp = Ref{Ptr{Cchar}}(0)
    fmt = "hi+%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f\n"
    len = $(Expr(:foreigncall, :(:asprintf), Cint,
        Core.svec(Ptr{Ptr{Cchar}}, Cstring,
            UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8, UInt8,
            Cfloat, Cfloat, Cfloat, Cfloat, Cfloat, Cfloat, Cfloat, Cfloat, Cfloat),
            2, :(:cdecl),
            :(Base.unsafe_convert(Ptr{Ptr{Cchar}}, strp)), :(Base.unsafe_convert(Cstring, fmt)),
            0x1, 0x2, 0x3, 0x4, 0x5, 0x6, 0x7, 0x8, 0x9, 0xa, 0xb, 0xc, 0xd, 0xe, 0xf,
            Cfloat(1.1), Cfloat(2.2), Cfloat(3.3), Cfloat(4.4), Cfloat(5.5), Cfloat(6.6), Cfloat(7.7), Cfloat(8.8), Cfloat(9.9),
            :strp, :fmt))
    str = unsafe_string(strp[], len)
    Libc.free(strp[])
    return str
end
@test foreign_varargs() == "hi+1-2-3-4-5-6-7-8-9-10-11-12-13-14-15-1.1-2.2-3.3-4.4-5.5-6.6-7.7-8.8-9.9\n"


# Test for proper argument register truncation
ccall_test_func(x) = ccall((:testUcharX, libccalltest), Int32, (UInt8,), x % UInt8)
@test ccall_test_func(3) == 1
@test ccall_test_func(259) == 1


# Test for proper round-trip of Ref{T} type
function gen_ccall_echo(x, T, U, ret=nothing)
    # Construct a noninline function to do all the work, this is necessary
    # to make sure object x is still valid (rooted as argument)
    # when loading the pointer.
    # This works as long as we still keep the argument
    # rooted but might fail if we are smarter about eliminating dead root.

    # `eval` in global scope to make sure the function is not a closure
    func_ex = :(ccall((:test_echo_p, libccalltest), $T, ($U,), x))
    # It is not allowed to allocate after the ccall returns
    # and before calling `ret`.
    if ret !== nothing
        func_ex = :($ret($func_ex))
    end
    @gensym func_name
    @eval @noinline $func_name(x) = $func_ex
    :($func_name($(esc(x))))
end

macro ccall_echo_func(x, T, U)
    gen_ccall_echo(x, T, U)
end
macro ccall_echo_load(x, T, U)
    gen_ccall_echo(x, T, U, :unsafe_load)
end
macro ccall_echo_objref(x, T, U)
    gen_ccall_echo(x, :(Ptr{$T}), U, :unsafe_pointer_to_objref)
end

mutable struct IntLike
    x::Int
end
@test @ccall_echo_load(132, Ptr{Int}, Ref{Int}) === 132
@test @ccall_echo_load(Ref(921), Ptr{Int}, Ref{Int}) === 921
@test @ccall_echo_load(IntLike(993), Ptr{Int}, Ref{IntLike}) === 993
@test @ccall_echo_load(IntLike(881), Ptr{IntLike}, Ref{IntLike}).x === 881
@test @ccall_echo_func(532, Int, Int) === 532
if Sys.WORD_SIZE == 64
    # this test is valid only for x86_64 and win64
    @test @ccall_echo_func(164, IntLike, Int).x === 164
end
@test @ccall_echo_func(IntLike(828), Int, IntLike) === 828
@test @ccall_echo_func(913, Any, Any) === 913
@test @ccall_echo_objref(553, Ptr{Any}, Any) === 553
@test @ccall_echo_func(124, Ref{Int}, Any) === 124
@test @ccall_echo_load(422, Ptr{Any}, Ref{Any}) === 422
@test @ccall_echo_load([383], Ptr{Int}, Ref{Int}) === 383
@test @ccall_echo_load(Ref([144,172],2), Ptr{Int}, Ref{Int}) === 172
# @test @ccall_echo_load(Ref([8],1,1), Ptr{Int}, Ref{Int}) === 8


## Tests for passing and returning structs

let a, ci_ary, x
    a = 20 + 51im

    x = ccall((:ctest, libccalltest), Complex{Int}, (Complex{Int},), a)

    @test x == a + 1 - 2im

    ci_ary = [a] # Make sure the array is alive during unsafe_load
    x = unsafe_load(ccall((:cptest, libccalltest), Ptr{Complex{Int}},
                          (Ptr{Complex{Int}},), ci_ary))

    @test x == a + 1 - 2im
    @test a == 20 + 51im

    x = ccall((:cptest_static, libccalltest), Ptr{Complex{Int}}, (Ref{Complex{Int}},), a)
    @test unsafe_load(x) == a
    Libc.free(convert(Ptr{Cvoid}, x))
end

let a, b, x
    a = 2.84 + 5.2im

    x = ccall((:cgtest, libccalltest), ComplexF64, (ComplexF64,), a)

    @test x == a + 1 - 2im

    b = [a] # Make sure the array is alive during unsafe_load
    x = unsafe_load(ccall((:cgptest, libccalltest), Ptr{ComplexF64}, (Ptr{ComplexF64},), b))

    @test x == a + 1 - 2im
    @test a == 2.84 + 5.2im
end

let a, b, x
    a = 3.34f0 + 53.2f0im

    x = ccall((:cftest, libccalltest), ComplexF32, (ComplexF32,), a)

    @test x == a + 1 - 2im

    b = [a] # Make sure the array is alive during unsafe_load
    x = unsafe_load(ccall((:cfptest, libccalltest), Ptr{ComplexF32}, (Ptr{ComplexF32},), b))

    @test x == a + 1 - 2im
    @test a == 3.34f0 + 53.2f0im
end


## Tests for native Julia data types

let a
    a = 2.84 + 5.2im

    @test_throws MethodError ccall((:cptest, libccalltest), Ptr{Complex{Int}}, (Ptr{Complex{Int}},), a)
end


## Tests for various sized data types (ByVal)

mutable struct Struct1
    x::Float32
    y::Float64
end
struct Struct1I
    x::Float32
    y::Float64
end
copy(a::Struct1) = Struct1(a.x, a.y)
copy(a::Struct1I) = a

function test_struct1(::Type{Struct}) where {Struct}
    a = Struct(352.39422f23, 19.287577)
    b = Float32(123.456)

    a2 = copy(a)
    if Struct === Struct1
        x = ccall((:test_1, libccalltest), Struct1, (Struct1, Float32), a2, b)
    else
        x = ccall((:test_1, libccalltest), Struct1I, (Struct1I, Float32), a2, b)
    end

    @test a2.x == a.x && a2.y == a.y
    @test !(a2 === x)

    @test x.x ≈ a.x + 1*b
    @test x.y ≈ a.y - 2*b
end
test_struct1(Struct1)
test_struct1(Struct1I)

# the zero-size `Type{Union{}}` field leaves the C layout of `struct1`
struct Struct1TypeofBottom
    x::Float32
    z::Type{Union{}}
    y::Float64
end
let a = Struct1TypeofBottom(1.5f0, Union{}, 2.5)
    x = ccall((:test_1, libccalltest), Struct1TypeofBottom, (Struct1TypeofBottom, Float32), a, 0.25f0)
    @test (x.x, x.y) === (1.75f0, 2.0)
end

# zero-size fields leave `struct15` a homogeneous floating-point aggregate
struct Struct15ZeroSize
    z::Type{Union{}}
    x::Float64
    n::Nothing
    y::Float64
end
let a = Struct15ZeroSize(Union{}, 1.5, nothing, 2.5)
    x = ccall((:test_15, libccalltest), Struct15ZeroSize, (Struct15ZeroSize, Float64), a, 0.25)
    @test (x.x, x.y) === (1.75, 2.0)
end

# a struct of `VecElement`s that is not a tuple is no LLVM vector, so `struct19`
# holds twelve floats, too many for a homogeneous aggregate
struct FourVecElements
    a::VecElement{Float32}
    b::VecElement{Float32}
    c::VecElement{Float32}
    d::VecElement{Float32}
end
struct Struct19ZeroSize
    z::Type{Union{}}
    x::FourVecElements
    y::FourVecElements
    w::FourVecElements
end
let x = ccall((:test_12, libccalltest), FourVecElements, (FourVecElements, Float32),
              FourVecElements(1, 2, 3, 4), 0.25f0)
    @test x === FourVecElements(1.25, 1.5, 3.75, 3)
end
let fourvec(v...) = FourVecElements(map(VecElement, Float32.(v))...),
    a = Struct19ZeroSize(Union{}, fourvec(1, 2, 3, 4), fourvec(5, 6, 7, 8), fourvec(9, 10, 11, 12)),
    floats(s) = Float32[getfield(getfield(s, f), i).value for f in (:x, :y, :w) for i in 1:4]
    x = ccall((:test_19, libccalltest), Struct19ZeroSize, (Struct19ZeroSize, Float32), a, 0.25f0)
    @test floats(x) == floats(a) .+ 0.25f0 .* [1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3]
end

let a, b, x
    a = Struct1(352.39422f23, 19.287577)
    b = Float32(123.456)
    a2 = copy(a)

    x = ccall((:test_1long_a, libccalltest), Struct1, (Int, Int, Int, Struct1, Float32), 2, 3, 4, a2, b)
    @test a2.x == a.x && a2.y == a.y
    @test !(a2 === x)
    @test x.x ≈ a.x + b + 9
    @test x.y ≈ a.y - 2*b

    x = ccall((:test_1long_b, libccalltest), Struct1, (Int, Float64, Int, Struct1, Float32), 2, 3, 4, a2, b)
    @test a2.x == a.x && a2.y == a.y
    @test !(a2 === x)
    @test x.x ≈ a.x + b + 9
    @test x.y ≈ a.y - 2*b

    x = ccall((:test_1long_c, libccalltest), Struct1, (Int, Float64, Int, Int, Struct1, Float32), 2, 3, 4, 5, a2, b)
    @test a2.x == a.x && a2.y == a.y
    @test !(a2 === x)
    @test x.x ≈ a.x + b + 14
    @test x.y ≈ a.y - 2*b
end

let a, b, x, y
    a = Complex{Int32}(Int32(10),Int32(31))
    b = Int32(42)

    x = ccall((:test_2a, libccalltest), Complex{Int32}, (Complex{Int32}, Int32), a, b)
    y = ccall((:test_2b, libccalltest), Complex{Int32}, (Complex{Int32},Int32), a, b)

    @test a == Complex{Int32}(Int32(10),Int32(31))

    @test x == y
    @test x == a + b*1 - b*2im
end

let a, b, x, y, z
    a = Complex{Int64}(Int64(20),Int64(51))
    b = Int64(42)

    x = ccall((:test_3a, libccalltest), Complex{Int64}, (Complex{Int64}, Int64), a, b)
    y = ccall((:test_3b, libccalltest), Complex{Int64}, (Complex{Int64}, Int64), a, b)
    z = ccall((:test_128, libccalltest), Complex{Int64}, (Complex{Int64}, Int64), a, b)

    @test a == Complex{Int64}(Int64(20),Int64(51))

    @test x == y
    @test x == a + b*1 - b*2im

    @test z == a + 1*b
end

mutable struct Struct4
    x::Int32
    y::Int32
    z::Int32
end
struct Struct4I
    x::Int32
    y::Int32
    z::Int32
end

function test_struct4(::Type{Struct}) where {Struct}
    a = Struct(-512275808,882558299,-2133022131)
    b = Int32(42)

    if Struct === Struct4
        x = ccall((:test_4, libccalltest), Struct4, (Struct4, Int32), a, b)
    else
        x = ccall((:test_4, libccalltest), Struct4I, (Struct4I, Int32), a, b)
    end

    @test x.x == a.x+b*1
    @test x.y == a.y-b*2
    @test x.z == a.z+b*3
end
test_struct4(Struct4)
test_struct4(Struct4I)

mutable struct Struct5
    x::Int32
    y::Int32
    z::Int32
    a::Int32
end
struct Struct5I
    x::Int32
    y::Int32
    z::Int32
    a::Int32
end

function test_struct5(::Type{Struct}) where {Struct}
    a = Struct(1771319039, 406394736, -1269509787, -745020976)
    b = Int32(42)

    if Struct === Struct5
        x = ccall((:test_5, libccalltest), Struct5, (Struct5, Int32), a, b)
    else
        x = ccall((:test_5, libccalltest), Struct5I, (Struct5I, Int32), a, b)
    end

    @test x.x == a.x+b*1
    @test x.y == a.y-b*2
    @test x.z == a.z+b*3
    @test x.a == a.a-b*4
end
test_struct5(Struct5)
test_struct5(Struct5I)

mutable struct Struct6
    x::Int64
    y::Int64
    z::Int64
end
struct Struct6I
    x::Int64
    y::Int64
    z::Int64
end

function test_struct6(::Type{Struct}) where {Struct}
    a = Struct(-654017936452753226, -5573248801240918230, -983717165097205098)
    b = Int64(42)

    if Struct === Struct6
        x = ccall((:test_6, libccalltest), Struct6, (Struct6, Int64), a, b)
    else
        x = ccall((:test_6, libccalltest), Struct6I, (Struct6I, Int64), a, b)
    end

    @test x.x == a.x+b*1
    @test x.y == a.y-b*2
    @test x.z == a.z+b*3
end
test_struct6(Struct6)
test_struct6(Struct6I)

mutable struct Struct7
    x::Int64
    y::Cchar
end
struct Struct7I
    x::Int64
    y::Cchar
end

function test_struct7(::Type{Struct}) where {Struct}
    a = Struct(-384082741977533896, 'h')
    b = Int8(42)

    if Struct === Struct7
        x = ccall((:test_7, libccalltest), Struct7, (Struct7, Int8), a, b)
    else
        x = ccall((:test_7, libccalltest), Struct7I, (Struct7I, Int8), a, b)
    end

    @test x.x == a.x+Int(b)*1
    @test x.y == a.y-Int(b)*2
end
test_struct7(Struct7)
test_struct7(Struct7I)

mutable struct Struct8
    x::Int32
    y::Cchar
end
struct Struct8I
    x::Int32
    y::Cchar
end

function test_struct8(::Type{Struct}) where {Struct}
    a = Struct(-384082896, 'h')
    b = Int8(42)

    if Struct === Struct8
        r8 = ccall((:test_8, libccalltest), Struct8, (Struct8, Int8), a, b)
    else
        r8 = ccall((:test_8, libccalltest), Struct8I, (Struct8I, Int8), a, b)
    end

    @test r8.x == a.x+b*1
    @test r8.y == a.y-b*2
end
test_struct8(Struct8)
test_struct8(Struct8I)

mutable struct Struct9
    x::Int32
    y::Int16
end
struct Struct9I
    x::Int32
    y::Int16
end

function test_struct9(::Type{Struct}) where {Struct}
    a = Struct(-394092996, -3840)
    b = Int16(42)

    if Struct === Struct9
        x = ccall((:test_9, libccalltest), Struct9, (Struct9, Int16), a, b)
    else
        x = ccall((:test_9, libccalltest), Struct9I, (Struct9I, Int16), a, b)
    end

    @test x.x == a.x+b*1
    @test x.y == a.y-b*2
end
test_struct9(Struct9)
test_struct9(Struct9I)

mutable struct Struct10
    x::Cchar
    y::Cchar
    z::Cchar
    a::Cchar
end
struct Struct10I
    x::Cchar
    y::Cchar
    z::Cchar
    a::Cchar
end

function test_struct10(::Type{Struct}) where {Struct}
    a = Struct('0', '1', '2', '3')
    b = Int8(2)

    if Struct === Struct10
        x = ccall((:test_10, libccalltest), Struct10, (Struct10, Int8), a, b)
    else
        x = ccall((:test_10, libccalltest), Struct10I, (Struct10I, Int8), a, b)
    end

    @test x.x == a.x+b*1
    @test x.y == a.y-b*2
    @test x.z == a.z+b*3
    @test x.a == a.a-b*4
end
test_struct10(Struct10)
test_struct10(Struct10I)

mutable struct Struct11
    x::ComplexF32
end
struct Struct11I
    x::ComplexF32
end

function test_struct11(::Type{Struct}) where {Struct}
    a = Struct(0.8877077f0 + 0.4591081f0im)
    b = Float32(42)

    if Struct === Struct11
        x = ccall((:test_11, libccalltest), Struct11, (Struct11, Float32), a, b)
    else
        x = ccall((:test_11, libccalltest), Struct11I, (Struct11I, Float32), a, b)
    end

    @test x.x ≈ a.x + b*1 - b*2im
end
test_struct11(Struct11)
test_struct11(Struct11I)

mutable struct Struct12
    x::ComplexF32
    y::ComplexF32
end
struct Struct12I
    x::ComplexF32
    y::ComplexF32
end

function test_struct12(::Type{Struct}) where {Struct}
    a = Struct(0.8877077f5 + 0.4591081f2im, 0.0004842868f0 - 6982.3265f3im)
    b = Float32(42)

    if Struct === Struct12
        x = ccall((:test_12, libccalltest), Struct12, (Struct12, Float32), a, b)
    else
        x = ccall((:test_12, libccalltest), Struct12I, (Struct12I, Float32), a, b)
    end

    @test x.x ≈ a.x + b*1 - b*2im
    @test x.y ≈ a.y + b*3 - b*4im
end
test_struct12(Struct12)
test_struct12(Struct12I)

mutable struct Struct13
    x::ComplexF64
end
struct Struct13I
    x::ComplexF64
end

function test_struct13(::Type{Struct}) where {Struct}
    a = Struct(42968.97560380495 - 803.0576845153616im)
    b = Float64(42)

    if Struct === Struct13
        x = ccall((:test_13, libccalltest), Struct13, (Struct13, Float64), a, b)
    else
        x = ccall((:test_13, libccalltest), Struct13I, (Struct13I, Float64), a, b)
    end

    @test x.x ≈ a.x + b*1 - b*2im
end
test_struct13(Struct13)
test_struct13(Struct13I)

mutable struct Struct14
    x::Float32
    y::Float32
end
struct Struct14I
    x::Float32
    y::Float32
end

function test_struct14(::Type{Struct}) where {Struct}
    a = Struct(0.024138331f0, 0.89759064f32)
    b = Float32(42)

    if Struct === Struct14
        x = ccall((:test_14, libccalltest), Struct14, (Struct14, Float32), a, b)
    else
        x = ccall((:test_14, libccalltest), Struct14I, (Struct14I, Float32), a, b)
    end

    @test x.x ≈ a.x + b*1
    @test x.y ≈ a.y - b*2
end
test_struct14(Struct14)
test_struct14(Struct14I)

mutable struct Struct15
    x::Float64
    y::Float64
end
struct Struct15I
    x::Float64
    y::Float64
end

function test_struct15(::Type{Struct}) where {Struct}
    a = Struct(4.180997967273657, -0.404218594294923)
    b = Float64(42)

    if Struct === Struct15
        x = ccall((:test_15, libccalltest), Struct15, (Struct15, Float64), a, b)
    else
        x = ccall((:test_15, libccalltest), Struct15I, (Struct15I, Float64), a, b)
    end

    @test x.x ≈ a.x + b*1
    @test x.y ≈ a.y - b*2
end
test_struct15(Struct15)
test_struct15(Struct15I)

mutable struct Struct16
    x::Float32
    y::Float32
    z::Float32
    a::Float64
    b::Float64
    c::Float64
end
struct Struct16I
    x::Float32
    y::Float32
    z::Float32
    a::Float64
    b::Float64
    c::Float64
end

function test_struct16(::Type{Struct}, quoteplz = false) where {Struct}
    a = Struct(0.1604656f0, 0.6297606f0, 0.83588994f0,
               0.6460273620993535, 0.9472692581106656, 0.47328535437352093)
    b = Float32(42)

    if Struct === Struct16
        x = ccall((:test_16, libccalltest), Struct16, (Struct16, Float32), a, b)
    else
        if quoteplz
          x = eval(:(ccall((:test_16, libccalltest), Struct16I, (Struct16I, Float32), $(QuoteNode(a)), Float32(42))))
        else
          x = ccall((:test_16, libccalltest), Struct16I, (Struct16I, Float32), a, b)
        end
    end

    @test x.x ≈ a.x + b*1
    @test x.y ≈ a.y - b*2
    @test x.z ≈ a.z + b*3
    @test x.a ≈ a.a - b*4
    @test x.b ≈ a.b + b*5
    @test x.c ≈ a.c - b*6
end

test_struct16(Struct16, false)
test_struct16(Struct16I, false)
test_struct16(Struct16I, true)

mutable struct Struct17
    a::Int8
    b::Int16
end
struct Struct17I
    a::Int8
    b::Int16
end

function test_struct17(::Type{Struct}) where {Struct}
    a = Struct(2, 10)
    b = Int8(2)

    if Struct === Struct17
        x = ccall((:test_17, libccalltest), Struct17, (Struct17, Int8), a, b)
    else
        x = ccall((:test_17, libccalltest), Struct17I, (Struct17I, Int8), a, b)
    end

    @test x.a == a.a + b * 1
    @test x.b == a.b - b * 2
end
test_struct17(Struct17)
test_struct17(Struct17I)

mutable struct Struct18
    a::Int8
    b::Int8
    c::Int8
end
struct Struct18I
    a::Int8
    b::Int8
    c::Int8
end

function test_struct18(::Type{Struct}) where {Struct}
    a = Struct(2, 10, -3)
    b = Int8(2)

    if Struct === Struct18
        x = ccall((:test_18, libccalltest), Struct18, (Struct18, Int8), a, b)
    else
        x = ccall((:test_18, libccalltest), Struct18I, (Struct18I, Int8), a, b)
    end

    @test x.a == a.a + b * 1
    @test x.b == a.b - b * 2
    @test x.c == a.c + b * 3
end
test_struct18(Struct18)
test_struct18(Struct18I)

let a, b, x
    a = Int128(0x7f00123456789abc)<<64 + typemax(UInt64)
    b = Int64(1)

    x = ccall((:test_128, libccalltest), Int128, (Int128, Int64), a, b)

    @test x == a + b*1
    @test a == Int128(0x7f00123456789abc)<<64 + typemax(UInt64)
end

mutable struct Struct_Big
    x::Int
    y::Int
    z::Int8
end
struct Struct_BigI
    x::Int
    y::Int
    z::Int8
end
copy(a::Struct_Big) = Struct_Big(a.x, a.y, a.z)
copy(a::Struct_BigI) = a

function test_struct_big(::Type{Struct}) where {Struct}
    a = Struct(424,-5,Int8('Z'))
    a2 = copy(a)

    if Struct == Struct_Big
        x = ccall((:test_big, libccalltest), Struct_Big, (Struct_Big,), a2)
    else
        x = ccall((:test_big, libccalltest), Struct_BigI, (Struct_BigI,), a2)
    end

    @test a2.x == a.x && a2.y == a.y && a2.z == a.z
    @test x.x == a.x + 1
    @test x.y == a.y - 2
    @test x.z == a.z - Int('A')
end
test_struct_big(Struct_Big)
test_struct_big(Struct_BigI)

# the type of the result is only computed at run time
struct Struct_BigT{T}
    x::Int
    y::Int
    z::Int8
end
@noinline test_big_unknown(a, ::Type{T}) where {T} =
    ccall((:test_big, libccalltest), Struct_BigT{T}, (Struct_BigI,), a)
@test test_big_unknown(Struct_BigI(424, -5, Int8('Z')), Type{Type{Int}}) ===
    Struct_BigT{Type{Type{Int}}}(425, -7, 'Z' - 'A')

# the same for a vector that needs more alignment than an object has; `pad` moves the stack slot
struct Struct_SimdT{T}
    v::NTuple{8,VecElement{Float32}}
    n::Int
end
struct_simd() = Struct_SimdT{Int}(ntuple(i -> VecElement(Float32(i)), 8), 9)
@noinline struct_simd_unknown(fptr, ::Type{T}, pad...) where {T} = ccall(fptr, Struct_SimdT{T}, ())
let fptr = @cfunction(struct_simd, Struct_SimdT{Int}, ()), T = Type{Type{Int}}
    @test all(0:3) do n
        struct_simd_unknown(fptr, T, ntuple(identity, n)...) === Struct_SimdT{T}(struct_simd().v, 9)
    end
end

# C code can rely on the alignment of the type for the memory of the result, which can be more than
# the one of an object. On x86-64, the address of this memory is the first argument.
mutable struct Struct_SimdM
    v::NTuple{8,VecElement{Float32}}
    n::Int
end
simd_misalign(p::Ptr{Int}) = (unsafe_store!(p, UInt(p) % 32, 5); nothing) # sets the field `n`
if Sys.ARCH === :x86_64
    for T in (Struct_SimdT{Int}, Struct_SimdM)
        f = @eval @noinline (fptr, pad...) -> ccall(fptr, $T, ()).n
        fptr = @cfunction(simd_misalign, Cvoid, (Ptr{Int},))
        @test all(n -> Base.invokelatest(f, fptr, ntuple(identity, n)...) == 0, 0:3)
    end
end

let a, a2, x
    a = Struct_Big(424,-5,Int8('Z'))
    a2 = copy(a)
    x = ccall((:test_big_long, libccalltest), Struct_Big, (Int, Int, Int, Struct_Big,), 2, 3, 4, a2)
    @test a2.x == a.x && a2.y == a.y && a2.z == a.z
    @test x.x == a.x + 10
    @test x.y == a.y - 2
    @test x.z == a.z - Int('A')
end

const Struct_huge1a = NTuple{8, Int64}
const Struct_huge1b = NTuple{9, Int64}
const Struct_huge2a = NTuple{8, Cdouble}
const Struct_huge2b = NTuple{9, Cdouble}
mutable struct Struct_huge3a
    cf::NTuple{3, Complex{Cfloat}}
    f7::Cfloat
    f8::Cfloat
end
mutable struct Struct_huge3b
    cf::NTuple{7, Complex{Cfloat}}
    r8a::Cfloat
    r8b::Cfloat
end
mutable struct Struct_huge3c
    cf::NTuple{7, Complex{Cfloat}}
    r8a::Cfloat
    r8b::Cfloat
    r9::Cfloat
end
mutable struct Struct_huge4a
    r12::Complex{Cdouble}
    r34::Complex{Cdouble}
    r5::Complex{Cfloat}
    r67::Complex{Cdouble}
    r8::Cdouble
end
mutable struct Struct_huge4b
    r12::Complex{Cdouble}
    r34::Complex{Cdouble}
    r5::Complex{Cfloat}
    r67::Complex{Cdouble}
    r89::Complex{Cdouble}
end
const Struct_huge5a = NTuple{8, Complex{Cint}}
const Struct_huge5b = NTuple{9, Complex{Cint}}

function verify_huge(init, a, b)
    @test typeof(init) === typeof(a) === typeof(b)
    verbose && @show (a, b)
    # make sure a was unmodified
    for i = 1:nfields(a)
        @test getfield(init, i) === getfield(a, i)
    end
    # make sure b was modified as expected
    a1, b1 = getfield(a, 1), getfield(b, 1)
    while isa(a1, Tuple)
        @test a1[2:end] === b1[2:end]
        a1 = a1[1]
        b1 = b1[1]
    end
    if isa(a1, VecElement)
        a1 = a1.value
        b1 = b1.value
    end
    @test oftype(a1, a1 * 39) === b1
    for i = 2:nfields(a)
        @test getfield(a, i) === getfield(b, i)
    end
end
macro test_huge(i, b, init)
    f = QuoteNode(Symbol("test_huge", i, b))
    ty = Symbol("Struct_huge", i, b)
    return quote
        let a = $ty($(esc(init))...), f
            f(b) = ccall(($f, libccalltest), $ty, (Cchar, $ty, Cchar), '0' + $i, a, $b[1])
            #code_llvm(f, typeof((a,)))
            verify_huge($ty($(esc(init))...), a, f(a))
        end
    end
end
@test_huge 1 'a' ((1, 2, 3, 4, 5, 6, 7, 8),)
@test_huge 1 'b' ((1, 2, 3, 4, 5, 6, 7, 8, 9),)
@test_huge 2 'a' ((1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0),)
@test_huge 2 'b' ((1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0),)
@test_huge 3 'a' ((1.0 + 2.0im, 3.0 + 4.0im, 5.0 + 6.0im), 7.0, 8.0)
@test_huge 3 'b' ((1.0 + 2.0im, 3.0 + 4.0im, 5.0 + 6.0im, 7.0 + 8.0im, 9.0 + 10.0im, 11.0 + 12.0im, 13.0 + 14.0im), 7.0, 8.0)
@test_huge 3 'c' ((1.0 + 2.0im, 3.0 + 4.0im, 5.0 + 6.0im, 7.0 + 8.0im, 9.0 + 10.0im, 11.0 + 12.0im, 13.0 + 14.0im), 7.0, 8.0, 9.0)
@test_huge 4 'a' (1.0 + 2.0im, 3.0 + 4.0im, 5.0f0 + 6.0f0im, 7.0 + 8.0im, 9.0)
@test_huge 4 'b' (1.0 + 2.0im, 3.0 + 4.0im, 5.0f0 + 6.0f0im, 7.0 + 8.0im, 9.0 + 10.0im)
@test_huge 5 'a' ((1 + 2im, 3 + 4im, 5 + 6im, 7 + 8im, 9 + 10im, 11 + 12im, 13 + 14im, 15 + 16im),)
@test_huge 5 'b' ((1 + 2im, 3 + 4im, 5 + 6im, 7 + 8im, 9 + 10im, 11 + 12im, 13 + 14im, 15 + 16im, 17 + 17im),)

## cfunction roundtrip

verbose && Libc.flush_cstdio()

if cfunction_closure
verbose && println("Testing cfunction closures: ")

# helper Type for testing that constructors work
# with cfunction and that object identity is preserved
mutable struct IdentityTestKV{K, V}
    (T::Type{<:IdentityTestKV})(S) = (@test T === S; T)
end

@noinline function testclosure(f, a::T, permanent::Bool=false, tt::Type{S}=Any) where {T, S}
    @nospecialize(f, a, tt)
    # generic API 1
    cf = @cfunction $f Ref{T} (Ref{T},)
    GC.gc()
    @test cf.ptr != C_NULL
    @test cf.f === f
    @test (cf._1 == C_NULL) == permanent
    @test (cf._2 == C_NULL) == permanent
    @assert cf === Base.cconvert(Ptr{Cvoid}, cf)
    GC.@preserve cf begin
        fptr = Base.unsafe_convert(Ptr{Cvoid}, cf)
        b = ccall(fptr, Ref{T}, (Ref{T},), a)
    end
    # generic API 2
    cf2 = @cfunction $f Any (Ref{S},)
    GC.gc()
    @test cf2.ptr != C_NULL
    @test cf2.f === f
    @test (cf2._1 == C_NULL) == permanent
    @test (cf2._2 == C_NULL) == permanent
    @assert cf2 === Base.cconvert(Ptr{Cvoid}, cf2)
    GC.@preserve cf2 begin
        fptr = Base.unsafe_convert(Ptr{Cvoid}, cf2)
        b = ccall(fptr, Any, (Ref{S},), a)
    end
    return b
end

# We can't (currently) execute some of these signatures (without compile-all),
# but we can at least look at some of the generated code
function check_code_trampoline(f, t, n::Int)
    @nospecialize(f, t)
    @test Base.return_types(f, t) == Any[Any]
    llvm = sprint(code_llvm, f, t)
    @test count(Returns(true), eachmatch(r"@jl_get_cfunction_trampoline\(", llvm)) == n
end
check_code_trampoline(testclosure, (Any, Any, Bool, Type), 2)
check_code_trampoline(testclosure, (Any, Int, Bool, Type{Int}), 2)
check_code_trampoline(testclosure, (Any, String, Bool, Type{String}), 2)
check_code_trampoline(testclosure, (typeof(identity), Any, Bool, Type), 2)
check_code_trampoline(testclosure, (typeof(identity), Int, Bool, Core.TypeEgal{Int}), 0)
check_code_trampoline(testclosure, (typeof(identity), String, Bool, Core.TypeEgal{String}), 0)

function g(i)
    x = -332210 + i
    y = "foo"
    a(z) = x
    b(z) = y
    c(z) = (y = z)
    IdentityTestVK{V, K} = IdentityTestKV{K, V}
    @test IdentityTestVK !== IdentityTestKV
    @test IdentityTestVK == IdentityTestKV
    for _ = 1:5
        @test testclosure(a, 23) == -332210 + i
        @test testclosure(b, "bar") == "foo"
        @test testclosure(c, "bar") == "bar"
        @test testclosure(b, "foo") == "bar"
        @test testclosure(c, "foo") == "foo"
        @test testclosure(identity, IdentityTestKV, true) === IdentityTestKV
        @test testclosure(identity, IdentityTestVK, true) === IdentityTestVK
        @test testclosure(IdentityTestKV, IdentityTestKV, true) === IdentityTestKV
        @test testclosure(IdentityTestVK, IdentityTestVK, false) === IdentityTestVK
    end
end
g(1)
g(2)
g(3)

# closure cfunction types that use static parameters at run time (#27813)
function cfunction_sparam_env(::Union{Nothing,Ref{S}}, x::T, y::U) where {S,T,U}
    cf = @cfunction identity Ref{U} (Ref{U},)
    GC.@preserve cf ccall(Base.unsafe_convert(Ptr{Cvoid}, cf), Ref{U}, (Ref{U},), y)
end
@test cfunction_sparam_env(nothing, 1, Int32(7)) === Int32(7)
@test cfunction_sparam_env(nothing, 1, "s") === "s"
cfunction_undef_sparam_env(::Union{Nothing,Ref{S}}) where {S} = @cfunction(identity, Ptr{Cvoid}, (Ptr{S},))
@test_throws UndefVarError(:S, :static_parameter) cfunction_undef_sparam_env(nothing)
cfunction_sparam_env_ret(::Union{Nothing,Ref{S}}, ::Type{T}) where {S,T} = @cfunction(identity, Vector{T}, (Any,))
@test ccall(cfunction_sparam_env_ret(nothing, Int), Any, (Any,), [1]) == [1]
@test_throws TypeError ccall(cfunction_sparam_env_ret(nothing, Int), Any, (Any,), 1)

# closure cfunction which never returns and has no parameter attributes of its own
let cfun_noreturn_int(@nospecialize f) = @cfunction($f, Union{}, (Int,)),
    cfun_noreturn_u8(@nospecialize f) = @cfunction($f, Union{}, (UInt8,)),
    y = 7
    f = x -> error("got $x $y")
    cf = cfun_noreturn_int(f)
    @test_throws ErrorException("got 3 7") GC.@preserve cf ccall(Base.unsafe_convert(Ptr{Cvoid}, cf), Union{}, (Int,), 3)
    cf = cfun_noreturn_u8(f)
    @test_throws ErrorException("got 3 7") GC.@preserve cf ccall(Base.unsafe_convert(Ptr{Cvoid}, cf), Union{}, (UInt8,), 3)
end

verbose && println("Testing cfunction roundtrip: ")

cf64 = 2.84+5.2im
cf32 = 3.34f0+53.2f0im
ci32 = Complex{Int32}(Int32(10), Int32(31))
ci64 = Complex{Int64}(Int64(20), Int64(51))
s1 = Struct1(352.39422f23, 19.287577)
==(a::Struct1, b::Struct1) = (a.x == b.x && a.y == b.y)

for (t, v) in ((Complex{Int32}, :ci32), (Complex{Int64}, :ci64),
              (ComplexF32, :cf32), (ComplexF64, :cf64), (Struct1, :s1))
    fname = Symbol("foo", v)
    fname1 = Symbol("foo1", v)
    a = copy(@eval $v)
    verbose && println(t)
    verbose && println("A: ", a)
    @eval begin
        global function $fname1(s::$t)
            verbose && println("B: ", s)
            @test s == $v
            @test s === $a
            global c = s
            return s
        end
        global function $fname1(s)
            @assert false
        end
        global function $fname(s::$t)
            verbose && println("B: ", s)
            @test s == $v
            if ismutable(s)
                @test !(s === $a)
            end
            global c = s
            return s
        end
        global function $fname(s)
            @assert false
        end
    end
    @eval let a = $a, b
        b = testclosure($fname1, a, true)
        verbose && println("C: ", b)
        @test b == $v
        @test b === a
        @test b === c
        let cf = @cfunction($fname1, Ref{$t}, (Ref{$t},))
            b = ccall(cf, Ref{$t}, (Ref{$t},), a)
            verbose && println("C: ", b)
            @test b == $v
            @test b === a
            @test b === c
        end
        let cf = @cfunction($fname, $t, ($t,))
            b = ccall(cf, $t, ($t,), a)
            verbose && println("C: ",b)
            @test b == $v
            if ismutable($v)
                @test !(b === c)
                @test !(b === a)
            end
        end
        let cf = @cfunction($fname1, $t, (Ref{$t},))
            b = ccall(cf, $t, (Ref{$t},), a)
            verbose && println("C: ",b)
            @test b == $v
            if ismutable($v)
                @test !(b === c)
                @test !(b === a)
            end
        end
        let cf = @cfunction($fname, Ref{$t}, ($t,))
            b = ccall(cf, Ref{$t}, ($t,), a)
            verbose && println("C: ",b)
            @test b == $v
            @test b === c
            if ismutable($v)
                @test !(b === a)
            end
        end
        let cf = @cfunction($fname, Any, (Ref{$t},))
            b = ccall(cf, Any, (Ref{$t},), $v)
            verbose && println("C: ",b)
            @test b == $v
            @test b === c
            if ismutable($v)
                @test !(b === a)
            end
        end
        let cf = @cfunction($fname, Any, (Ref{Any},))
            b = ccall(cf, Any, (Ref{Any},), $v)
            @test b == $v
            @test b === c
            if ismutable($v)
                @test !(b === a)
            end
        end
        a isa Complex && let cf = @cfunction($fname, Ref{Complex}, (Ref{Any},))
            b = ccall(cf, Ref{Complex}, (Ref{Any},), $v)
            @test b == $v
            @test b === c
            if ismutable($v)
                @test !(b === a)
            end
        end
        let cf = @cfunction($fname, Ref{AbstractString}, (Ref{Any},))
            @test_throws TypeError ccall(cf, Any, (Ref{Any},), $v)
        end
        let cf = @cfunction($fname, Ref{Ptr}, (Ref{Any},))
            @test_throws TypeError ccall(cf, Any, (Ref{Any},), $v)
        end
        let cf = @cfunction($fname, Ref{Complex{UInt32}}, (Ref{Any},))
            @test_throws TypeError ccall(cf, Any, (Ref{Any},), $v)
        end
        if a isa Complex
            local mkcb(::Type{T}) where {T} = @cfunction($fname, Ref{Complex{T}}, (Ref{Any},))
            @test ccall(mkcb(typeof(a.re)), Any, (Ref{Any},), $v) === $v
            @test_throws TypeError ccall(mkcb(UInt32), Any, (Ref{Any},), $v)
        end
    end
end


#issue 40164
@testset "llvm parameter attributes on cfunction closures" begin
    struct Struct40164
        x::Cdouble
        y::Cdouble
        z::Cdouble
    end

    function test_40164()
        ret = Struct40164[]
        f = x::Struct40164 -> (push!(ret, x); nothing)
        f_c = @cfunction($f, Cvoid, (Struct40164,))
        ccall(f_c.ptr, Ptr{Cvoid}, (Struct40164,), Struct40164(0, 1, 2))
        ret
    end

    @test test_40164() == [Struct40164(0, 1, 2)]
end

# like other cfunctions, closures run in the latest world, not in that of the caller
# (which a thread that Julia did not start does not have)
@testset "world age of cfunction closures" begin
    f = @eval cfun_world_age(x) = 1
    function call_after_def(f)
        cf = @cfunction($f, Int, (Int,))
        @eval cfun_world_age(x::Int) = 2
        world = Base.tls_world_age()
        r = GC.@preserve cf ccall(cf.ptr, Int, (Int,), 0)
        return r, Base.tls_world_age() == world
    end
    @test call_after_def(f) == (2, true)
end

else

@test_broken "cfunction: no support for closures on this platform" === nothing

end

# issue 13031
foo13031(x) = Cint(1)
foo13031p = @cfunction(foo13031, Cint, (Ref{Tuple{}},))
ccall(foo13031p, Cint, (Ref{Tuple{}},), ())

foo13031(x,y,z) = z
foo13031p = @cfunction(foo13031, Cint, (Ref{Tuple{}}, Ref{Tuple{}}, Cint))
ccall(foo13031p, Cint, (Ref{Tuple{}},Ref{Tuple{}},Cint), (), (), 8)

# issue 26078

unstable26078(x) = x > 0 ? x : "foo"
handle26078 = @cfunction(unstable26078, Int32, (Int32,))
@test ccall(handle26078, Int32, (Int32,), 1) == 1

# issue #58942: when the return value is checked, the function is no longer on the stack,
# so the error has to name it
badret58942(@nospecialize(x)) = Core.compilerbarrier(:type, 1.5)
unionret58942(x) = x === 1 ? "one" : 1.5
struct BadRet58942
    BadRet58942(x) = badret58942(x)
end
struct CallableBadRet58942 end
(::CallableBadRet58942)(x) = badret58942(x)
@test_throws(TypeError(:cfunction, "unstable26078", Int32, "foo"),
             ccall(handle26078, Int32, (Int32,), 0))
@test_throws(TypeError(:cfunction, "unionret58942", String, 1.5),
             ccall(@cfunction(unionret58942, Ref{String}, (Any,)), Any, (Any,), 0))
@test_throws(TypeError(:cfunction, "badret58942", Int32, 1.5),
             ccall(@cfunction(badret58942, Int32, (Int32,)), Int32, (Int32,), 0))
@test_throws(TypeError(:cfunction, "badret58942", String, 1.5),
             ccall(@cfunction(badret58942, Ref{String}, (Any,)), Any, (Any,), 0))
@test_throws(TypeError(:cfunction, "BadRet58942", Int32, 1.5),
             ccall(@cfunction(BadRet58942, Int32, (Int32,)), Int32, (Int32,), 0))
@test_throws(TypeError(:cfunction, "CallableBadRet58942", Int32, 1.5),
             ccall(@cfunction(CallableBadRet58942(), Int32, (Int32,)), Int32, (Int32,), 0))
@test_throws("in cfunction, in badret58942, expected Bool, got a value of type Float64",
             ccall(@cfunction(badret58942, Bool, (Int32,)), Bool, (Int32,), 0))
if cfunction_closure
    let mk(@nospecialize(f)) = @cfunction($f, Int32, (Int32,)), cf = mk(badret58942)
        GC.@preserve cf begin
            @test_throws(TypeError(:cfunction, "badret58942", Int32, 1.5),
                         ccall(Base.unsafe_convert(Ptr{Cvoid}, cf), Int32, (Int32,), 0))
        end
    end
end

# issue #39804
let f = @cfunction(Base.last, String, (Tuple{Int,String},))
    # String inside a struct is a pointer even though String.size == 0
    @test ccall(f, Ref{String}, (Tuple{Int,String},), (1, "a string?")) === "a string?"
end

# return type that depends on a static parameter
cfun_getindex(x) = x[]
@noinline cfun_ret_ref(::Type{T}) where {T} = @cfunction(cfun_getindex, Ref{T}, (Any,))
@noinline cfun_ret_array(::Type{T}) where {T} = @cfunction(cfun_getindex, Vector{T}, (Any,))
@noinline cfun_ret_ptr(::Type{T}) where {T} = @cfunction(cfun_getindex, Ptr{T}, (Any,))
@testset "cfunction return type with a static parameter" begin
    call_any(p, x) = ccall(p, Any, (Any,), Ref{Any}(x))
    call_ptr(p, x) = ccall(p, Ptr{Cvoid}, (Any,), Ref{Any}(x))
    @test call_any(cfun_ret_ref(Float64), 1.5) === 1.5
    @test_throws TypeError call_any(cfun_ret_ref(Int), 1.5)
    @test_throws TypeError call_any(cfun_ret_ref(String), 1.5)
    @test call_any(cfun_ret_ref(Union{Int,String}), "a") === "a"
    @test_throws TypeError call_any(cfun_ret_ref(Union{Int,String}), 1.5)
    @test call_any(cfun_ret_array(Int), [1]) == [1]
    @test_throws TypeError call_any(cfun_ret_array(Int), [1.5])
    @test call_ptr(cfun_ret_ptr(Int), Ptr{Int}(8)) === Ptr{Cvoid}(8)
    @test_throws TypeError call_ptr(cfun_ret_ptr(Int), Ptr{Cvoid}(8))
end

# issue 17219
function ccall_reassigned_ptr(ptr::Ptr{Cvoid})
    ptr = Libdl.dlsym(Libdl.dlopen(libccalltest), "test_echo_p")
    ccall(ptr, Any, (Any,), "foo")
end
@test ccall_reassigned_ptr(C_NULL) == "foo"

# @threadcall functionality
threadcall_test_func(x) =
    @threadcall((:testUcharX, libccalltest), Int32, (UInt8,), x % UInt8)

@test threadcall_test_func(3) == 1
@test threadcall_test_func(259) == 1

# issue 17819
# NOTE: can't use cfunction or reuse ccalltest Struct methods, as those call into the runtime
@test @threadcall((:threadcall_args, libccalltest), Cint, (Cint, Cint), 1, 2) == 3

let n=3
    tids = Culong[]
    @sync for i in 1:10^n
        @async push!(tids, @threadcall(:uv_thread_self, Culong, ()))
    end

    # The work should not be done on the master thread
    t0 = ccall(:uv_thread_self, Culong, ())
    @test length(tids) == 10^n
    for t in tids
        @test t != t0
    end
end

@test ccall(:jl_getpagesize, Clong, ()) == @threadcall(:jl_getpagesize, Clong, ())

# make sure our malloc/realloc/free adapters are thread-safe and repeatable
for i = 1:8
    ptr = @threadcall(:jl_malloc, Ptr{Cint}, (Csize_t,), sizeof(Cint))
    @test ptr != C_NULL
    unsafe_store!(ptr, 3)
    @test unsafe_load(ptr) == 3
    ptr = @threadcall(:jl_realloc, Ptr{Cint}, (Ptr{Cint}, Csize_t,), ptr, 2 * sizeof(Cint))
    @test ptr != C_NULL
    unsafe_store!(ptr, 4, 2)
    @test unsafe_load(ptr, 1) == 3
    @test unsafe_load(ptr, 2) == 4
    @threadcall(:jl_free, Cvoid, (Ptr{Cint},), ptr)
end

# Pointer finalizer (issue #15408)
let A = [1]
    ccall((:set_c_int, libccalltest), Cvoid, (Cint,), 1)
    @test ccall((:get_c_int, libccalltest), Cint, ()) == 1
    finalizer(cglobal((:finalizer_cptr, libccalltest), Cvoid), A)
    finalize(A)
    @test ccall((:get_c_int, libccalltest), Cint, ()) == -1
end

# Pointer finalizer at exit (PR #19911)
let result = read(`$(Base.julia_cmd()) --startup-file=no -e "A = Ref{Cint}(42); finalizer(cglobal((:c_exit_finalizer, \"$libccalltest\"), Cvoid), A)"`, String)
    @test result == "c_exit_finalizer: 42, 0"
end

# SIMD Registers

const VecReg{N,T} = NTuple{N,VecElement{T}}
const V2xF32 = VecReg{2,Float32}
const V4xF32 = VecReg{4,Float32}
const V2xF64 = VecReg{2,Float64}
const V2xI32 = VecReg{2,Int32}
const V4xI32 = VecReg{4,Int32}

struct Struct_AA64_1
    v1::Int32
    v2::Int128
end
struct Struct_AA64_2
    v1::Float16
    v2::Float64
end

# This is a homogeneous short vector aggregate
struct Struct_AA64_3
    v1::VecReg{8,Int8}
    v2::VecReg{2,Float32}
end
# This is NOT a homogeneous short vector aggregate
struct Struct_AA64_4
    v2::VecReg{2,Float32}
    v1::VecReg{8,Int16}
end

mutable struct Struct_huge1_ppc64
    m::Int64
    v::V4xF32
end

mutable struct Struct_huge2_ppc64
    v1::V4xF32
    v2::V2xI32
end

mutable struct Struct_huge3_ppc64
    v1::V4xF32
    f::NTuple{4,Float32}
end

mutable struct Struct_huge4_ppc64
    v1::V2xF32
    v2::V2xF64
end

mutable struct Struct_huge5_ppc64
    v1::NTuple{9,V4xF32}
end

mutable struct Struct_huge6_ppc64
    v1::NTuple{8,V4xF32}
    v2::V4xF32
end

mutable struct Struct_huge7_ppc64
    v1::VecReg{3,Int32}
    v2::VecReg{3,Int32}
end

mutable struct Struct_huge1_ppc64_hva
    v1::NTuple{8,V4xF32}
end

mutable struct Struct_huge2_ppc64_hva
    v1::NTuple{2,NTuple{2,V4xF32}}
end

mutable struct Struct_huge3_ppc64_hva
    vf1::V4xF32
    vf2::Tuple{NTuple{2,V4xF32}}
end

mutable struct Struct_huge4_ppc64_hva
    v1::V4xI32
    v2::V4xF32
end

mutable struct Struct_huge5_ppc64_hva
    v1::V4xI32
    v2::V2xF64
end

# On x86-64, this argument is passed in memory that is aligned to 64 bytes
struct Struct_Simd2
    a::VecReg{16,Float32}
    b::VecReg{16,Float32}
end
if Sys.ARCH === :x86_64
    let v = ntuple(i -> VecElement(Float32(i)), 16)
        f(fptr, x) = ccall(fptr, Float32, (Struct_Simd2,), x)
        fptr = @cfunction(x -> x.b[16].value, Float32, (Struct_Simd2,))
        @test f(fptr, Struct_Simd2(v, v)) === 16f0
    end
end

# SIMD tuples use vector registers in both directions, including the i686
# register-to-stack transition after three vector arguments.
if Sys.ARCH === :x86_64 || Sys.ARCH === :i686
    function test_sse(a1::V4xF32, a2::V4xF32, a3::V4xF32, a4::V4xF32)
        ccall((:test_m128, libccalltest), V4xF32, (V4xF32, V4xF32, V4xF32, V4xF32), a1, a2, a3, a4)
    end

    function test_sse(a1::V4xI32, a2::V4xI32, a3::V4xI32, a4::V4xI32)
        ccall((:test_m128i, libccalltest), V4xI32, (V4xI32, V4xI32, V4xI32, V4xI32), a1, a2, a3, a4)
    end

    foo_ams(a1, a2, a3, a4) = VecReg(ntuple(i -> VecElement(a1[i].value + a2[i].value * (a3[i].value - a4[i].value)), 4))

    for s in [Float32, Int32]
        T = NTuple{4, VecElement{s}}
        callback = s === Float32 ? :test_m128_cb : :test_m128i_cb
        @eval function rt_sse(a1::$T, a2::$T, a3::$T, a4::$T)
            return ccall(
                ($(QuoteNode(callback)), libccalltest),
                $T, (Ptr{Cvoid}, $T, $T, $T, $T),
                @cfunction(foo_ams, $T, ($T, $T, $T, $T)), a1, a2, a3, a4)
        end

        a1 = VecReg(ntuple(i -> VecElement(s(1i)), 4))
        a2 = VecReg(ntuple(i -> VecElement(s(2i)), 4))
        a3 = VecReg(ntuple(i -> VecElement(s(3i)), 4))
        a4 = VecReg(ntuple(i -> VecElement(s(4i)), 4))
        r = VecReg(ntuple(i -> VecElement(s(1i + 2i * (3i - 4i))), 4))
        @test test_sse(a1, a2, a3, a4) == r

        # cfunction round-trip
        @test rt_sse(a1, a2, a3, a4) == r
    end

elseif Sys.ARCH === :aarch64
    for v1 in 1:99:1000, v2 in -100:-1999:-20000
        @test ccall((:test_aa64_i128_1, libccalltest), Int128,
                    (Int64, Int128), v1, v2) == v1 * 2 - v2
    end
    for v1 in 1:4, v2 in -4:-1, v3_1 in 3:5, v3_2 in 7:9
        res = ccall((:test_aa64_i128_2, libccalltest), Struct_AA64_1,
                    (Int64, Int128, Struct_AA64_1),
                    v1, v2, Struct_AA64_1(v3_1, v3_2))
        expected = Struct_AA64_1(v1 ÷ 2 + 1 - v3_1, v2 * 2 - 1 - v3_2)
        @test res === expected
    end
    for v1 in 1:4, v2 in -4:-1, v3 in 3:5, v4 in -(1:3)
        res = ccall((:test_aa64_fp16_1, libccalltest), Float16,
                    (Cint, Float32, Float64, Float16),
                    v1, v2, v3, v4)
        expected = Float16(v1 + v2 * 2 + v3 * 3 + v4 * 4)
        @test res === expected

        res = ccall((:test_aa64_fp16_2, libccalltest), Struct_AA64_2,
                    (Cint, Float32, Float64, Float16),
                    v1, v2, v3, v4)
        expected = Struct_AA64_2(v4 / 2 + 1, v1 * 2 + v2 * 4 - v3)
        @test res === expected
    end
    for v1_1 in 1:4, v1_2 in -2:2, v2 in -4:-1, v3_1 in 3:5, v3_2 in 6:8
        res = ccall((:test_aa64_vec_1, libccalltest),
                    VecReg{2,Int64},
                    (VecReg{2,Int32}, Float32, VecReg{2,Int32}),
                    (VecElement(Int32(v1_1)), VecElement(Int32(v1_2))),
                    v2, (VecElement(Int32(v3_1)), VecElement(Int32(v3_2))))
        expected = (VecElement(v1_1 * v2 + v3_1), VecElement(v1_2 * v2 + v3_2))
        @test res === expected
    end
    for v1_11 in 1:4, v1_12 in -2:2, v1_21 in 1:4, v1_22 in -2:2,
        v2_11 in 1:4, v2_12 in -2:2, v2_21 in 1:4, v2_22 in -2:2
        v1 = Struct_AA64_3((VecElement(Int8(v1_11)), VecElement(Int8(v1_12)),
                            VecElement(Int8(0)), VecElement(Int8(0)),
                            VecElement(Int8(0)), VecElement(Int8(0)),
                            VecElement(Int8(0)), VecElement(Int8(0))),
                           (VecElement(Float32(v1_21)),
                            VecElement(Float32(v1_22))))
        v2 = Struct_AA64_4((VecElement(Float32(v2_21)),
                            VecElement(Float32(v2_22))),
                           (VecElement(Int16(v2_11)), VecElement(Int16(v2_12)),
                            VecElement(Int16(0)), VecElement(Int16(0)),
                            VecElement(Int16(0)), VecElement(Int16(0)),
                            VecElement(Int16(0)), VecElement(Int16(0))))
        res = ccall((:test_aa64_vec_2, libccalltest),
                    Struct_AA64_3, (Struct_AA64_3, Struct_AA64_4), v1, v2)
        expected = Struct_AA64_3((VecElement(Int8(v1_11 + v2_11)),
                                  VecElement(Int8(v1_12 + v2_12)),
                                  VecElement(Int8(0)), VecElement(Int8(0)),
                                  VecElement(Int8(0)), VecElement(Int8(0)),
                                  VecElement(Int8(0)), VecElement(Int8(0))),
                                 (VecElement(Float32(v1_21 - v2_21)),
                                  VecElement(Float32(v1_22 - v2_22))))
        @test res === expected
    end

elseif Sys.ARCH === :powerpc64le || Sys.ARCH === :ppc64le
@test_huge 1 "_ppc64" (1, (2.0, 3.0, 4.0, 5.0),)
@test_huge 2 "_ppc64" ((1.0, 2.0, 3.0, 4.0), (11, 12))
@test_huge 3 "_ppc64" ((1, 2, 3, 4), (11.0, 12.0, 13.0, 14.0))
@test_huge 4 "_ppc64" ((1, 2), (11.0, 12.0))
@test_huge 5 "_ppc64" ((((1.0, 2.0, 3.0, 4.0),
                         (5.0, 6.0, 7.0, 8.0),
                         (11.0, 12.0, 13.0, 14.0),
                         (15.0, 16.0, 17.0, 18.0),
                         (21.0, 22.0, 23.0, 24.0),
                         (25.0, 26.0, 27.0, 28.0),
                         (31.0, 32.0, 33.0, 34.0),
                         (35.0, 36.0, 37.0, 38.0),
                         (41.0, 42.0, 43.0, 44.0)),))
@test_huge 6 "_ppc64" ((((1.0, 2.0, 3.0, 4.0),
                         (5.0, 6.0, 7.0, 8.0),
                         (11.0, 12.0, 13.0, 14.0),
                         (15.0, 16.0, 17.0, 18.0),
                         (21.0, 22.0, 23.0, 24.0),
                         (25.0, 26.0, 27.0, 28.0),
                         (31.0, 32.0, 33.0, 34.0),
                         (35.0, 36.0, 37.0, 38.0)),
                        (41.0, 42.0, 43.0, 44.0)))
@test_huge 1 "_ppc64_hva" ((((1.0, 2.0, 3.0, 4.0),
                             (5.0, 6.0, 7.0, 8.0),
                             (11.0, 12.0, 13.0, 14.0),
                             (15.0, 16.0, 17.0, 18.0),
                             (21.0, 22.0, 23.0, 24.0),
                             (25.0, 26.0, 27.0, 28.0),
                             (31.0, 32.0, 33.0, 34.0),
                             (35.0, 36.0, 37.0, 38.0)),))
@test_huge 2 "_ppc64_hva" (((((1.0, 2.0, 3.0, 4.0),
                              (5.0, 6.0, 7.0, 8.0)),
                             ((11.0, 12.0, 13.0, 14.0),
                              (15.0, 16.0, 17.0, 18.0))),))
@test_huge 3 "_ppc64_hva" (((1.0, 2.0, 3.0, 4.0),
                            (((11.0, 12.0, 13.0, 14.0),
                              (15.0, 16.0, 17.0, 18.0)),)))
@test_huge 4 "_ppc64_hva" (((1, 2, 3, 4),
                            (11.0, 12.0, 13.0, 14.0)))
@test_huge 5 "_ppc64_hva" (((1, 2, 3, 4),
                            (11.0, 12.0)))

@test 18451 == ccall((:test_ppc64_vec1long, libccalltest), Int64,
    (Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, Struct_huge1_ppc64),
    1, 2, 3, 4, 5, 6, 7, 8, 9, Struct_huge1_ppc64(18000, (100, 101, 102, 103)))

@test 941 == ccall((:test_ppc64_vec1long_vec, libccalltest), Int64,
    (Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, Int64, V4xF32),
    11, 12, 13, 14, 15, 16, 17, 18, 19, (200, 201, 202, 203))

@test V4xF32((614232, 614218, 614204, 614190)) ==
     ccall((:test_ppc64_vec2, libccalltest), V4xF32,
    (Int64, V4xF32, V4xF32, V4xF32, V4xF32,
     V4xF32, V4xF32, V4xF32, V4xF32, V4xF32,
     V4xF32, V4xF32, V4xF32, V4xF32, V4xF32),
    600000, (4, 3, 2, 1), (5, 4, 3, 2), (6, 5, 4, 3), (7, 6, 5, 4),
    (14, 13, 12, 11), (15, 14, 13, 12), (16, 15, 14, 13), (17, 16, 15, 14), (18, 17, 16, 15),
    (1024, 1023, 1022, 1021), (1025, 1024, 1023, 1022), (1026, 1025, 1024, 1023), (1027, 1026, 1025, 1024), (10028, 10027, 10026, 10025))

elseif Sys.ARCH !== :i686 && Sys.ARCH !== :arm # TODO
@warn "ccall: no VecReg tests run for this platform"

end

# The x86-64 psABI passes a struct with nothing but a vector like the vector.
struct StructVec{V}; v::V; end
reverse_vec(x) = StructVec(reverse(x.v))
if Sys.ARCH === :x86_64 && !Sys.iswindows()
    let x = ntuple(i -> VecElement(Float32(i)), 8)
        f = @cfunction(reverse_vec, StructVec{VecReg{8,Float32}}, (StructVec{VecReg{8,Float32}},))
        @test ccall(f, VecReg{8,Float32}, (VecReg{8,Float32},), x) === reverse(x)
    end
    # On Linux, C passes larger vectors of 128-bit integers in memory, like other large structs.
    for T in (VecReg{2,Int128}, StructVec{VecReg{2,Int128}})
        f = @eval x -> ccall(:abc, Cvoid, ($T,), x)
        @test contains(sprint(code_llvm, f, (T,)), "byval") == Sys.islinux()
    end
end

# The wider C prototype exposes RISC-V's XLEN extension. Keep these calls out of
# line so constant materialization cannot hide incorrect lowering.
@noinline reg_probe32(x::UInt32) = ccall((:test_reg_32, libccalltest), Int64, (UInt32,), x)
@noinline reg_probe32(x::Char) = ccall((:test_reg_32, libccalltest), Int64, (Char,), x)
@noinline function reg_probe32_va(x::UInt32)
    ccall((:test_reg_32_va, libccalltest), Int64, (Cint, UInt32...), Cint(0), x)
end
@noinline cfun_ret_u32(x::Int64) = 0xdeadbeef % UInt32
if Sys.ARCH === :riscv64
    @test reg_probe32(0x80000000) === Int64(-2147483648)
    @test reg_probe32(0xdeadbeef) === Int64(reinterpret(Int32, 0xdeadbeef))
    @test reg_probe32(0x7fffffff) === Int64(2147483647)
    @test reg_probe32('\U10000') === Int64(reinterpret(Int32, reinterpret(UInt32, '\U10000')))
    @test reg_probe32_va(0x80000000) === Int64(-2147483648)
    @test ccall(@cfunction(cfun_ret_u32, UInt32, (Int64,)), Int64, (Int64,), 0) ===
          Int64(reinterpret(Int32, 0xdeadbeef))
end

# Exercise caller and callee classification at affected register boundaries.
# Trailing sentinels also check register accounting.
struct ABI_S_f; x::Float32; end
struct ABI_S_d; x::Float64; end
struct ABI_N_d; s::ABI_S_d; end
struct ABI_T1d; v::NTuple{1,Float64}; end
struct ABI_S_ff; a::Float32; b::Float32; end
struct ABI_S_fd; a::Float32; b::Float64; end
struct ABI_T2f; v::NTuple{2,Float32}; end
struct ABI_S_fi; a::Float32; b::Int32; end
struct ABI_S_if; a::Int32; b::Float32; end
struct ABI_S_di; a::Float64; b::Int64; end
struct ABI_M_fi; s::ABI_S_f; i::Int32; end
struct ABI_S_l; x::Int64; end
struct ABI_S_ve; x::VecElement{Int64}; end
struct ABI_M_dl; d::Float64; s::ABI_S_l; end
struct ABI_S_fp; a::Float32; b::Ptr{Cvoid}; end
struct ABI_S_dV1; d::Float64; v::VecReg{1,Float64}; end
struct ABI_S_dV2i; d::Float64; v::V2xI32; end
struct ABI_S_V1f; v::VecReg{1,Float32}; end
struct ABI_S_V2d; v::V2xF64; end
struct ABI_A16; x::Int128; end
struct ABI_S_h; x::Float16; end
struct ABI_S_hh; a::Float16; b::Float16; end
struct ABI_S_hd; a::Float16; b::Float64; end
struct ABI_S_hi; a::Float16; b::Int32; end
struct ABI_S_bf; x::Core.BFloat16; end
struct ABI_S_bfbf; a::Core.BFloat16; b::Core.BFloat16; end
struct ABI_S_bfd; a::Core.BFloat16; b::Float64; end
struct ABI_S_bfi; a::Core.BFloat16; b::Int32; end
struct ABI_SU; x::Float64; y::Union{Int32,Float32}; end
struct ABI_SA; x::Float64; y::Any; end
# Must match `abi_probe_t`.
struct ABIProbe
    i::NTuple{8,Int64}
    d::NTuple{8,Float64}
    s1::Int64
    s2::Float64
    buf::NTuple{32,UInt8}
end
if Sys.ARCH === :riscv64 || (Sys.ARCH === :x86_64 && Sys.islinux()) || Sys.ARCH === :aarch64
    abi_probe_ptr() = cglobal((:abi_probe, libccalltest), ABIProbe)
    abi_probe() = unsafe_load(abi_probe_ptr())
    abi_buf_ptr(::Type{T}) where {T} = Ptr{T}(abi_probe_ptr() + fieldoffset(ABIProbe, 5))
    abi_val(::Type{T}, s) where {T<:Base.BitInteger} = hash(s) % T
    abi_val(::Type{T}, s) where {T<:Union{Int128,UInt128}} =
        (T(hash(s) % UInt64) << 64) | T(hash(s + 1) % UInt64)
    abi_val(::Type{T}, s) where {T<:Union{Float16,Float32,Float64}} = T(s) + T(0.25) - T(50)
    abi_val(::Type{Core.BFloat16}, s) = Core.Intrinsics.bitcast(Core.BFloat16, UInt16(0x4000 + s))
    abi_val(::Type{Ptr{Cvoid}}, s) = Ptr{Cvoid}(hash(s) % UInt)
    function abi_val(::Type{T}, s) where {T}
        vals = ntuple(i -> abi_val(fieldtype(T, i), 7s + i), fieldcount(T))
        return T <: Tuple ? convert(T, vals) : T(vals...)
    end

    # Julia type, C suffix, named positions, variadic type, variadic GPR counts.
    abi_types = Any[
        (Float32, :Float32, ((0, 0), (0, 8)), nothing, ()),
        (Float64, :Float64, ((0, 0), (0, 8)), nothing, ()),
        (Ptr{Cvoid}, :Ptr, ((0, 0),), nothing, ()),
        (ABI_S_f, :S_f, ((0, 0), (0, 8)), ABI_S_f, (0,)),
        (ABI_S_d, :S_d, ((0, 0),), nothing, ()),
        (ABI_N_d, :N_d, ((0, 0),), nothing, ()),
        (ABI_T1d, :T1d, ((0, 0),), nothing, ()),
        (ABI_S_ff, :S_ff, ((0, 0), (0, 7), (0, 8)), ABI_S_ff, (0,)),
        (ABI_S_fd, :S_fd, ((0, 0), (0, 7), (0, 8)), nothing, ()),
        (ABI_T2f, :T2f, ((0, 0),), nothing, ()),
        (ABI_S_fi, :S_fi, ((0, 0), (7, 7), (8, 7), (7, 8)), ABI_S_fi, (0,)),
        (ABI_S_if, :S_if, ((0, 0),), nothing, ()),
        (ABI_S_di, :S_di, ((0, 0),), nothing, ()),
        (ABI_M_fi, :M_fi, ((0, 0),), nothing, ()),
        # A non-tuple VecElement wrapper is a scalar aggregate, not a vector.
        (ABI_S_ve, :S_l, ((0, 0),), nothing, ()),
        (ABI_M_dl, :M_dl, ((0, 0),), nothing, ()),
        (ABI_S_fp, :S_fp, ((0, 0),), nothing, ()),
        (V2xF64, :V2d, ((0, 0),), nothing, ()),
        (V2xF32, :V2f, ((0, 0),), nothing, ()),
        (V2xI32, :V2i, ((0, 0),), nothing, ()),
        # A one-element 8-byte vector is an AArch64 short vector.
        (VecReg{1,Int64}, :V1l, ((0, 0),), nothing, ()),
        (ABI_S_dV2i, :S_dV2i, ((0, 0),), nothing, ()),
        # GCC and Clang disagree on one-element floating-point vectors.
        (VecReg{1,Float64}, :V1d, ((0, 0),), nothing, ()),
        (VecReg{1,Float32}, :V1f, ((0, 0),), nothing, ()),
        (ABI_S_dV1, :S_dV1, ((0, 0),), nothing, ()),
        # Sub-8-byte vectors are not AArch64 short vectors.
        (ABI_S_V1f, :S_V1f, ((0, 0),), nothing, ()),
        # A struct with only one vector is passed like the vector.
        (ABI_S_V2d, :S_V2d, ((0, 0),), nothing, ()),
        (VecReg{1,Int128}, :V1q, ((0, 0),), nothing, ()),
        # Exercise register exhaustion and aligned variadic pairs.
        (Int128, :Int128, ((0, 0), (5, 0), (7, 0), (8, 0)), Int128, (0, 4, 5, 7)),
        (ABI_A16, :A16, ((0, 0), (5, 0), (7, 0), (8, 0)), ABI_A16, (0, 4, 5, 7)),
    ]
    if unsafe_load(cglobal((:abi_probe_float16, libccalltest), Cint)) != 0
        # Reuse the bit-copying `_Float16` probes for `BFloat16`.
        push!(abi_types,
              (Float16, :Float16, ((0, 0), (0, 8)), Float16, (0,)),
              (ABI_S_h, :S_h, ((0, 0),), nothing, ()),
              (ABI_S_hh, :S_hh, ((0, 0), (0, 7), (0, 8)), nothing, ()),
              (ABI_S_hd, :S_hd, ((0, 0), (0, 7), (0, 8)), nothing, ()),
              (ABI_S_hi, :S_hi, ((0, 0), (7, 7), (8, 7), (7, 8)), nothing, ()),
              (Core.BFloat16, :Float16, ((0, 0), (0, 8)), Core.BFloat16, (0,)),
              (ABI_S_bf, :S_h, ((0, 0),), nothing, ()),
              (ABI_S_bfbf, :S_hh, ((0, 0), (0, 7), (0, 8)), nothing, ()),
              (ABI_S_bfd, :S_hd, ((0, 0), (0, 7), (0, 8)), nothing, ()),
              (ABI_S_bfi, :S_hi, ((0, 0), (7, 7), (8, 7), (7, 8)), nothing, ()))
    end

    const abi_cb_got = Ref{Any}(nothing)
    const abi_cb_ret = Ref{Any}(nothing)
    abi_clang = unsafe_load(cglobal((:abi_probe_clang, libccalltest), Cint)) != 0
    # Compiler-specific vector conventions that Julia cannot match simultaneously.
    abi_skip = Any[]
    if Sys.ARCH === :x86_64 && abi_clang
        # Julia follows GCC for these vectors.
        push!(abi_skip, VecReg{1,Float64}, VecReg{1,Float32}, ABI_S_V1f)
    elseif Sys.ARCH === :aarch64
        # Bare sub-8-byte vectors differ; test the shared wrapper ABI instead.
        push!(abi_skip, VecReg{1,Float32})
        # Clang returns this vector in integer registers.
        abi_clang && push!(abi_skip, VecReg{1,Int128})
    end
    for (T, cname, positions, vaT, va_leads) in abi_types, (g, f) in positions
        leadtypes = (fill(Int64, g)..., fill(Float64, f)...)
        leads = (Int64[abi_val(Int64, 100 + k) for k in 0:g-1]..., Float64[abi_val(Float64, 200 + k) for k in 0:f-1]...)
        cleads = (Int64[1000 + k for k in 0:g-1]..., Float64[0.5 + k for k in 0:f-1]...)
        leadparams = [:($(Symbol(:l, k))::$(leadtypes[k])) for k in 1:g+f]
        leadsyms = [Symbol(:l, k) for k in 1:g+f]
        local x, s1, s2 = abi_val(T, 1), abi_val(Int64, 2), abi_val(Float64, 3)
        T in abi_skip && continue
        suffix = "$(cname)_$(g)_$(f)"
        probe_arg = Symbol("abi_probe_arg_", suffix)
        probe_ret = Symbol("abi_probe_ret_", suffix)
        cbarg = Symbol("abi_probe_cbarg_", suffix)
        cbret = Symbol("abi_probe_cbret_", suffix)

        # Julia caller: argument.
        @eval @noinline $probe_arg(x::$T, s1::Int64, s2::Float64) =
            ccall(($(QuoteNode(Symbol("test_abi_arg_", suffix))), libccalltest), Cvoid,
                  ($(leadtypes...), $T, Int64, Float64), $(leads...), x, s1, s2)
        @eval $probe_arg($x, $s1, $s2)
        got = abi_probe()
        @test unsafe_load(abi_buf_ptr(T)) === x
        @test (got.s1, got.s2) === (s1, s2)
        @test got.i[1:g] == leads[1:g] && got.d[1:f] == leads[g+1:end]

        # Julia caller: return.
        unsafe_store!(abi_buf_ptr(T), x)
        @eval @noinline $probe_ret(s1::Int64) =
            ccall(($(QuoteNode(Symbol("test_abi_ret_", suffix))), libccalltest), $T,
                  ($(leadtypes...), Int64), $(leads...), s1)
        @test (@eval $probe_ret($s1)) === x
        got = abi_probe()
        @test got.s1 === s1
        @test got.i[1:g] == leads[1:g] && got.d[1:f] == leads[g+1:end]

        # Julia callee: argument.
        unsafe_store!(abi_buf_ptr(T), x)
        @eval $cbarg($(leadparams...), x::$T, s1::Int64, s2::Float64) =
            (abi_cb_got[] = (($(leadsyms...),), x, s1, s2); nothing)
        @eval ccall(($(QuoteNode(Symbol("test_abi_cbarg_", suffix))), libccalltest), Cvoid, (Ptr{Cvoid},),
                    @cfunction($cbarg, Cvoid, ($(leadtypes...), $T, Int64, Float64)))
        @test abi_cb_got[] === (cleads, x, Int64(-77), 3.25)

        # Julia callee: return.
        abi_cb_ret[] = x
        @eval $cbret($(leadparams...), s1::Int64) = (abi_cb_got[] = (($(leadsyms...),), s1); abi_cb_ret[]::$T)
        @eval ccall(($(QuoteNode(Symbol("test_abi_cbret_", suffix))), libccalltest), Cvoid, (Ptr{Cvoid},),
                    @cfunction($cbret, $T, ($(leadtypes...), Int64)))
        @test unsafe_load(abi_buf_ptr(T)) === x
        @test abi_cb_got[] === (cleads, Int64(-77))
    end

    # Inline unions and boxed fields are not flattened.
    let su = ABI_SU(abi_val(Float64, 7), Int32(-123456)), sa = ABI_SA(abi_val(Float64, 8), abi_cb_got)
        @test ccall((:test_abi_union, libccalltest), Float64, (ABI_SU,), su) === su.x
        @test unsafe_load(abi_buf_ptr(Float64)) === su.x
        @test ccall((:test_abi_boxed, libccalltest), Float64, (ABI_SA,), sa) === sa.x
        @test abi_probe().s1 === Int64(pointer_from_objref(sa.y))
    end

    # Exercise variadic classification and aligned register pairs.
    # Old GCC miscompiles `va_arg(ap, __int128)` from the register save area.
    abi_va_i128_regs = unsafe_load(cglobal((:abi_probe_va_i128_regs, libccalltest), Cint)) != 0
    for (T, cname, positions, vaT, va_leads) in abi_types, g in va_leads
        vaT === nothing && continue
        vaT <: Union{Int128,ABI_A16} && g == 0 && !abi_va_i128_regs && continue
        leads = Int64[abi_val(Int64, 100 + k) for k in 0:g-1]
        local x, s1, s2 = abi_val(T, 4), abi_val(Int64, 5), abi_val(Float64, 6)
        probe_va = Symbol("abi_probe_va_", cname, "_", g)
        @eval @noinline $probe_va(x::$T, s1::Int64, s2::Float64) =
            @ccall libccalltest.$(Symbol("test_abi_va_", cname, "_", g))(0::Cint; $([:($l::Int64) for l in leads]...),
                                                                         x::$T, s1::Int64, s2::Float64)::Cvoid
        @eval $probe_va($x, $s1, $s2)
        got = abi_probe()
        @test unsafe_load(abi_buf_ptr(vaT)) === (vaT === T ? x : vaT(x))
        @test (got.s1, got.s2) === (s1, s2)
        @test collect(got.i[1:g]) == leads
    end
end

# Special calling convention for `Array`
function f17204(a)
    b = similar(a)
    for i in eachindex(a)
        b[i] = a[i] + 10
    end
    return b
end
@test ccall(@cfunction(f17204, Vector{Any}, (Vector{Any},)),
            Vector{Any}, (Vector{Any},), Any[1:10;]) == Any[11:20;]

# This used to trigger incorrect ccall callee inlining.
# Not sure if there's a more reliable way to test this.
# Do not put these in a function.
@noinline g17413() = rand()
@inline f17413() = (g17413(); g17413())
ccall((:test_echo_p, libccalltest), Ptr{Cvoid}, (Any,), f17413())
for i in 1:3
    ccall((:test_echo_p, libccalltest), Ptr{Cvoid}, (Any,), f17413())
end

let r = Ref{Any}(10)
    @GC.preserve r begin
        pa = Base.unsafe_convert(Ptr{Any}, r) # pointer to value
        pv = Base.unsafe_convert(Ptr{Cvoid}, r) # pointer to data
        @test Ptr{Cvoid}(pa) != pv
        @test unsafe_load(pa) === 10
        @test unsafe_load(Ptr{Ptr{Cvoid}}(pa)) === pv
        @test unsafe_load(Ptr{Int}(pv)) === 10
    end
end

let r = Ref{Any}("123456789")
    @GC.preserve r begin
        pa = Base.unsafe_convert(Ptr{Any}, r) # pointer to value
        pv = Base.unsafe_convert(Ptr{Cvoid}, r) # pointer to data
        @test Ptr{Cvoid}(pa) != pv
        @test unsafe_load(pa) === r[]
        @test unsafe_load(Ptr{Ptr{Cvoid}}(pa)) === pv
        @test unsafe_load(Ptr{Int}(pv)) === length(r[])
    end
end

# the data of an NTuple{N,Any} is an array of references only if no element is stored inline
let cf = @cfunction(identity, Any, (Ref{Any},)),
    call(args, n) = ccall(:jl_call, Any, (Any, Ptr{Any}, UInt32), tuple, args, n),
    refs = ("a", :b, big(1))

    for r in (Ref{NTuple{3,Any}}(refs), Ref(NTuple{3,Any}[refs], 1))
        @test call(r, 3) === refs
        @test ccall(cf, Any, (Ref{Any},), r) === "a"
    end
    for t in (("a", 2), ("a", nothing), ("a", Some("b")), (1, 2)),
        r in (Ref{NTuple{2,Any}}(t), Ref(NTuple{2,Any}[t], 1))
        @test_throws ArgumentError ccall(cf, Any, (Ref{Any},), r)
        @test_throws ArgumentError call(r, 2)
    end
    @test_throws UndefRefError call(Ref{NTuple{2,Any}}(), 2)
    # an Array, MemoryRef or Ptr of such tuples points to references to the tuples
    for a in (NTuple{2,Any}[(1, 2)], memoryref(Memory{NTuple{2,Any}}(undef, 1)))
        a[] = (1, 2)
        @test call(a, 1) === ((1, 2),)
        GC.@preserve a @test call(Base.unsafe_convert(Ptr{NTuple{2,Any}}, Base.cconvert(Ptr{Any}, a)), 1) === ((1, 2),)
    end

    # an empty array of references as Ptr{Any}, but a single value as Ref{Any}
    for r in (Ref(()), Ref([()], 1), memoryref(Memory{Tuple{}}(undef, 1)))
        @test call(r, 0) === ()
        @test ccall(cf, Any, (Ref{Any},), r) === r
    end
end


struct SpillPint
    a::Ptr{Cint}
    b::Ptr{Cint}
end
Base.cconvert(::Type{SpillPint}, v::NTuple{2,Cint}) =
    Base.cconvert(Ref{NTuple{2,Cint}}, v)
function Base.unsafe_convert(::Type{SpillPint}, vr)
    ptr = Base.unsafe_convert(Ref{NTuple{2,Cint}}, vr)
    return SpillPint(ptr, ptr + 4)
end

macro test_spill_n(n::Int, intargs, floatargs)
    fname_int = Symbol(:test_spill_int, n)
    fname_float = Symbol(:test_spill_float, n)
    quote
        local ints = $(esc(intargs))
        local floats = $(esc(intargs))
        @test ccall(($(QuoteNode(fname_int)), libccalltest), Cint,
                    ($((:(Ref{Cint}) for j in 1:n)...), SpillPint),
                    $((:(ints[$j]) for j in 1:n)...),
                    (ints[$n + 1], ints[$n + 2])) == sum(ints[1:($n + 2)])
        @test ccall(($(QuoteNode(fname_float)), libccalltest), Float32,
                    ($((:Float32 for j in 1:n)...), NTuple{2,Float32}),
                    $((:(floats[$j]) for j in 1:n)...),
                    (floats[$n + 1], floats[$n + 2])) == sum(floats[1:($n + 2)])
    end
end

for i in 1:100
    local intargs = rand(1:10000, 14)
    local int32args = Int32.(intargs)
    local intsum = sum(intargs)
    local floatargs = rand(14)
    local float32args = Float32.(floatargs)
    local float32sum = sum(float32args)
    local float64sum = sum(floatargs)
    @test ccall((:test_long_args_intp, libccalltest), Cint,
                (Ref{Cint}, Ref{Cint}, Ref{Cint}, Ref{Cint},
                 Ref{Cint}, Ref{Cint}, Ref{Cint}, Ref{Cint},
                 Ref{Cint}, Ref{Cint}, Ref{Cint}, Ref{Cint},
                 Ref{Cint}, Ref{Cint}),
                intargs[1], intargs[2], intargs[3], intargs[4],
                intargs[5], intargs[6], intargs[7], intargs[8],
                intargs[9], intargs[10], intargs[11], intargs[12],
                intargs[13], intargs[14]) == intsum
    @test ccall((:test_long_args_int, libccalltest), Cint,
                (Cint, Cint, Cint, Cint, Cint, Cint, Cint, Cint,
                 Cint, Cint, Cint, Cint, Cint, Cint),
                intargs[1], intargs[2], intargs[3], intargs[4],
                intargs[5], intargs[6], intargs[7], intargs[8],
                intargs[9], intargs[10], intargs[11], intargs[12],
                intargs[13], intargs[14]) == intsum
    @test ccall((:test_long_args_float, libccalltest), Float32,
                (Float32, Float32, Float32, Float32, Float32, Float32,
                 Float32, Float32, Float32, Float32, Float32, Float32,
                 Float32, Float32),
                floatargs[1], floatargs[2], floatargs[3], floatargs[4],
                floatargs[5], floatargs[6], floatargs[7], floatargs[8],
                floatargs[9], floatargs[10], floatargs[11], floatargs[12],
                floatargs[13], floatargs[14]) ≈ float32sum
    @test ccall((:test_long_args_double, libccalltest), Float64,
                (Float64, Float64, Float64, Float64, Float64, Float64,
                 Float64, Float64, Float64, Float64, Float64, Float64,
                 Float64, Float64),
                floatargs[1], floatargs[2], floatargs[3], floatargs[4],
                floatargs[5], floatargs[6], floatargs[7], floatargs[8],
                floatargs[9], floatargs[10], floatargs[11], floatargs[12],
                floatargs[13], floatargs[14]) ≈ float64sum

    @test_spill_n 1 int32args float32args
    @test_spill_n 2 int32args float32args
    @test_spill_n 3 int32args float32args
    @test_spill_n 4 int32args float32args
    @test_spill_n 5 int32args float32args
    @test_spill_n 6 int32args float32args
    @test_spill_n 7 int32args float32args
    @test_spill_n 8 int32args float32args
    @test_spill_n 9 int32args float32args
    @test_spill_n 10 int32args float32args
end

# issue #20835
# JuliaLowering rejects this early
@test_throws("local variable",
             eval(:(f20835(x) = ccall(:fn, Cvoid, (Ptr{typeof(x)},), x))))
@test_throws("local variable",
             eval(:(f20835(x) = ccall(:fn, Something_not_defined_20835, (Ptr{typeof(x)},), x))))
@test !isdefined(@__MODULE__, :f20835)

@test_throws(ErrorException("ccall method definition: argument 1 type doesn't correspond to a C type"),
             @eval f21104(::Type{T}) where {T} = ccall(:fn, Cvoid, (Some{T},), Some(0)))
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval f21104(::Type{T}) where {T} = ccall(:fn, Some{T}, ()))
@test isempty(methods(f21104))
@test_throws(ErrorException("ccall method definition: argument 1 type doesn't correspond to a C type"),
             @eval if false; ccall(:fn, Cvoid, (Some.body,), Some(0)); end)
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval if false; ccall(:fn, Some.body, ()); end)
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval if false; ccall(:fn, Tuple, ()); end)
## TODO: lowering is broken on this (throws "syntax: ssavalue with no def")
#@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
#             @eval if false; ccall(:fn, Tuple{Val{T}} where T, ()); end)
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval if false; ccall(:fn, Tuple{Val}, ()); end)
@test_throws(TypeError, @eval if false; ccall(:fn, Some.var, ()); end)
@test_throws(TypeError, @eval if false; ccall(:fn, Cvoid, (Some.var,), Some(0)); end)
@test_throws(ErrorException("ccall method definition: Vararg not allowed for argument list"),
             @eval ccall(:fn, Int, (Vararg{Int},), 1))
@test_throws(ErrorException("ccall method definition: argument 1 type doesn't correspond to a C type"),
             @eval ccall(:fn, Int, (Integer,), 1))
@test_throws(ErrorException("ccall method definition: argument 1 type doesn't correspond to a C type"),
             @eval ccall(:fn, Int, (Ptr,), C_NULL))
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval ccall(:fn, Integer, (Integer,), 1))
@test_throws(ErrorException("ccall method definition: return type doesn't correspond to a C type"),
             @eval ccall(:fn, Ptr, ()))
# This is hard to test: @test_throws(ErrorException("ccall argument 1 type doesn't correspond to a C type"),
#                                    @eval ccall(:fn, Int, (Union{},), 1))
@test_throws(ErrorException("ccall argument 1 type doesn't correspond to a C type"),
             @eval ccall(:fn, Int, (Nothing,), nothing))
@test_throws(ErrorException("ccall return type struct fields cannot contain a reference"),
             @eval ccall(:fn, typeof(Ref("")), ()))
# also if a field is only a reference (to nothing) for some parameters, since its type is `Union{}`
struct RetBounded{T<:Integer}
    x::Int
end
struct RetField{T}
    x::RetBounded{T}
end
struct RetNested{T}
    x::RetField{T}
end
ret_nested(::Type{T}) where {T} = ccall(:uv_os_getpid, RetNested{T}, ())
@test_throws ErrorException("ccall return type struct fields cannot contain a reference") ret_nested(String)
# the code for this call doesn't know `T`, so it checks after the call
@test_throws ErrorException("ccall: return type struct fields cannot contain a reference") ret_nested(Type{Type{Int}})

fn45187() = nothing

@test_throws(TypeError, @eval ccall(nothing, Cvoid, ()))
@test_throws(TypeError, @eval ccall(49142, Cvoid, ()))
@test_throws(TypeError, @eval ccall((:fn, fn45187), Cvoid, ()))

@noinline ccall_bottom_ir(ir) = ccall(Core.Intrinsics.llvmcall(ir, Ptr{Cvoid}, Tuple{}), Cvoid, ())
@noinline cglobal_bottom_ir(ir) = cglobal(Core.Intrinsics.llvmcall(ir, Ptr{Cvoid}, Tuple{}))
let err = ErrorException("error statically evaluating llvm IR argument")
    @test_throws err ccall_bottom_ir("ret ptr null")
    @test_throws err cglobal_bottom_ir("ret ptr null")
end

# test for malformed syntax errors
lowers_to_error(lwr, msg) = Meta.isexpr(lwr, :error)
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (), x))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B,), x, y))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B,), x, y, z))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B,), x, y))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B,), x, y, z))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B, C), x, y, z))), "more arguments than types for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B,),))), "more types than arguments for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B, C), ))), "more types than arguments for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B..., C...), ))), "more types than arguments for ccall")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B...,), x))), "C ABI prohibits vararg without one required argument")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (A, B..., C...), a, x))), "only the trailing ccall argument type should have \"...\"")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (A, B..., C...), a, x, y, z))), "only the trailing ccall argument type should have \"...\"")
@test lowers_to_error(Meta.lower(@__MODULE__, :(ccall(:fn, A, (B, C...), ))), "more types than arguments for ccall")

# test for ccall first argument tuple validation errors
@test_throws "ccall function name cannot be empty tuple" eval(:(f() = ccall((), A, (), )))
@test_throws "ccall function name tuple can have at most 2 elements" eval(:(f() = ccall((:a, :b, :c), A, (), )))
@test_throws "ccall function name tuple can have at most 2 elements" eval(:(f() = ccall((:a, :b, :c, :d), A, (), )))
@test_throws TypeError eval(:(f() = ccall((1 + 2,), A, (), )))
@test_throws TypeError eval(:(f() = ccall((:a, 1 + 2), A, (), )))
@test_throws TypeError eval(:(ccall_lazy_lib_name(x) = ccall((:testUcharX, compute_lib_name()), Int32, (UInt8,), x % UInt8)))

# cfunction on non-function singleton
struct CallableSingleton
end
(::CallableSingleton)(x, y) = x + y
@test ccall(@cfunction(CallableSingleton(), Int, (Int, Int)),
            Int, (Int, Int), 1, 2) === 3

# Most ABIs let a C caller leave the high bits of a small integer argument
# unspecified, so a cfunction must not assume that they were extended.
cfun_small_ints(x::UInt8, y::Int16) = Int(x) * 100_000 + Int(y)
cfun_small_ints_ptr() = @cfunction(cfun_small_ints, Int, (UInt8, Int16))
if Sys.ARCH in (:x86_64, :i686, :aarch64) && !Sys.isapple()
    @test ccall(cfun_small_ints_ptr(), Int, (UInt32, UInt32), 0x00018034, 0x00018001) ===
          cfun_small_ints(0x34, 0x8001 % Int16)
    let ir = sprint(io -> code_llvm(io, cfun_small_ints_ptr, (); dump_module=true, debuginfo=:none))
        wrapper = match(r"^define [^\n]*@jlcapi_cfun_small_ints_[^\n]*"m, ir).match
        @test !contains(wrapper, r"zeroext|signext")
    end
end
# Where the ABI makes the callee extend a small integer result, so must a cfunction.
cfun_ret_i8(x::Int32) = x % Int8
cfun_ret_u16(x::Int32) = x % UInt16
if Sys.isapple() || Sys.ARCH in (:riscv64, :powerpc64le)
    @test ccall(@cfunction(cfun_ret_i8, Int8, (Int32,)), Int32, (Int32,), 0x00012381) === Int32(-127)
    @test ccall(@cfunction(cfun_ret_u16, UInt16, (Int32,)), Int32, (Int32,), 0x00018001) === Int32(0x8001)
end

# 19805
mutable struct callinfos_19805{FUNC_FT<:Function}
    f :: FUNC_FT
end

evalf_callback_19805(ci::callinfos_19805{FUNC_FT}) where {FUNC_FT} = ci.f(0.5)::Float64

@test_throws(ErrorException("cfunction method definition: argument 1 type doesn't correspond to a C type"),
             @eval evalf_callback_c_19805(ci::callinfos_19805{FUNC_FT}) where {FUNC_FT} =
                 @cfunction(evalf_callback_19805, Float64, (callinfos_19805{FUNC_FT},)))
@test isempty(methods(evalf_callback_c_19805))
@test_throws(ErrorException("cfunction method definition: Vararg not allowed for argument list"),
             @eval if false; @cfunction(+, Int, (Vararg{Int},)); end)
@test_throws("local variable",
             @eval () -> @cfunction(+, Int, (Ref{T}, Ref{T})) where T)
@test_throws("local variable",
             @eval () -> @cfunction(+, Ref{T}, (Int, Int)) where T)
@test_throws(ErrorException("cfunction argument 2 type doesn't correspond to a C type"),
             @eval @cfunction(+, Int, (Int, Nothing)))
@test_throws(ErrorException("cfunction argument 2 type doesn't correspond to a C type"),
             @eval @cfunction(+, Int, (Int, Union{})))
@test_throws(ErrorException("cfunction return type Ref{Any} is invalid. Use Any or Ptr{Any} instead."),
             @eval @cfunction(+, Ref{Any}, (Int, Int)))
@test_throws(ErrorException("cfunction method definition: argument 1 type doesn't correspond to a C type"),
             @eval @cfunction(+, Int, (Integer, Integer)))
@test_throws(ErrorException("cfunction method definition: argument 1 type doesn't correspond to a C type"),
             @eval @cfunction(+, Int, (Ptr,)))
@test_throws(ErrorException("cfunction method definition: return type doesn't correspond to a C type"),
             @eval @cfunction(+, Integer, (Int, Int)))
@test_throws(ErrorException("cfunction method definition: return type doesn't correspond to a C type"),
             @eval @cfunction(+, Ptr, (Int, Int)))
@test_throws(ErrorException("cfunction return type struct fields cannot contain a reference"),
             @eval @cfunction(+, typeof(Ref("")), ()))

# test Ref{abstract_type} calling parameter passes a heap box
abstract type Abstract22734 end
struct Bits22734 <: Abstract22734
    x::Int
    y::Float64
end
function cb22734(ptr::Ptr{Cvoid})
    GC.gc()
    obj = unsafe_pointer_to_objref(ptr)::Bits22734
    obj.x + obj.y
end
ptr22734 = @cfunction(cb22734, Float64, (Ptr{Cvoid},))
function caller22734(ptr)
    obj = Bits22734(12, 20)
    ccall(ptr, Float64, (Ref{Abstract22734},), obj)
end
@test caller22734(ptr22734) === 32.0

# issue #46786 -- non-isbitstypes passed "by-value"
struct NonBits46786
    x::Union{Int16,NTuple{3,UInt8}}
end
let ptr = @cfunction(identity, NonBits46786, (NonBits46786,))
    obj1 = NonBits46786((0x01,0x02,0x03))
    obj2 = ccall(ptr, NonBits46786, (NonBits46786,), obj1)
    @test obj1 === obj2
end
let ptr = @cfunction(identity, Base.RefValue{NonBits46786}, (Base.RefValue{NonBits46786},))
    obj1 = Base.RefValue(NonBits46786((0x01,0x02,0x03)))
    obj2 = ccall(ptr, Base.RefValue{NonBits46786}, (Base.RefValue{NonBits46786},), obj1)
    @test obj1 !== obj2
    @test obj1.x === obj2.x
end

mutable struct MutNonBits46786
    x::Union{Int16,NTuple{3,UInt8}}
end
let ptr = @cfunction(identity, MutNonBits46786, (MutNonBits46786,))
    obj1 = MutNonBits46786((0x01,0x02,0x03))
    obj2 = ccall(ptr, MutNonBits46786, (MutNonBits46786,), obj1)
    @test obj1 !== obj2
    @test obj1.x === obj2.x
end

# 26297#issuecomment-371165725
#   test that the first argument to cglobal is recognized as a tuple literal even through
#   macro expansion
macro cglobal26297(sym)
    :(cglobal(($(esc(sym)), libccalltest), Cint))
end
cglobal26297() = @cglobal26297(:global_var)
@test cglobal26297() != C_NULL

# issue #26607
noop_func_26607 = () -> nothing
function callthis_26607(args)
    @cfunction(noop_func_26607, Cvoid, ())
    return nothing
end
@test callthis_26607(Int64(0)) === nothing
@test callthis_26607(Int32(0)) === nothing

# issue #27178 (cfunction special case in inlining)
mutable struct CallThisFunc27178{FCN_TYPE}
    fcn::FCN_TYPE
end

callback27178(cb::CTF) where CTF<:CallThisFunc27178 = nothing
@inline make_cfunc27178(cbi::CI) where CI = @cfunction(callback27178, Cvoid, (Ref{CI},))
get_c_func(fcn::FCN_TYPE) where {FCN_TYPE<:Function} = return make_cfunc27178(CallThisFunc27178(fcn))
@test isa(get_c_func(sin), Ptr)

# issue #27215
function once_removed()
    function mycompare(a, b)::Cint
        return (a < b) ? -1 : ((a > b) ? +1 : 0)
    end
    mycompare_c = @cfunction($mycompare, Cint, (Ref{Cdouble}, Ref{Cdouble}))
end
@test isa(once_removed(), Base.CFunction)

# issue #27478
function ccall27478()
    module_lib = Libdl.dlopen("libjulia")
    ccall(Libdl.dlsym(module_lib, "getpid"), Cint, ())
end
@test code_typed(ccall27478, ()) isa Array

# issue #27477
@eval module Pkg27477
const libccalltest = $libccalltest
end

module Test27477
using ..Pkg27477
test27477() = ccall((:ctest, Pkg27477.libccalltest), Complex{Int}, (Complex{Int},), 1 + 2im)
end

@test Test27477.test27477() == 2 + 0im

# issue #31073
let
    a = ['0']
    arr = Vector{Char}(undef, 2)
    ptr = pointer(arr)
    elsz = sizeof(Char)
    na = length(a)
    nba = na * elsz
    ptr = eval(:(ccall(:memcpy, Ptr{Cvoid}, (Ptr{Cvoid}, Ptr{Cvoid}, UInt), $(arr), $(a), $(nba))))
    @test isa(ptr, Ptr{Cvoid})
    @test arr[1] == '0'
end

# issue #38751
let
    function f38751!(dest::Vector{UInt8}, src::Vector{UInt8}, n::UInt)
        d, s = pointer(dest), pointer(src)
        GC.@preserve dest src ccall(:memcpy, Cvoid, (Ptr{UInt8}, Ptr{UInt8}, Csize_t), d, s, n)
        return dest
    end
    dest = zeros(UInt8, 8)
    @test f38751!(dest, collect(0x1:0x8), UInt(8)) == 0x1:0x8
    llvm = sprint(code_llvm, f38751!, (Vector{UInt8}, Vector{UInt8}, UInt))
    @test !occursin("call void inttoptr", llvm)
end

# issue #34061
let o_file = tempname(), err = Base.PipeEndpoint()
    run(pipeline(Cmd(`$(Base.julia_cmd()) --color=no --output-o=$o_file -e '
        Base.reinit_stdio();
        f() = ccall((:dne, :does_not_exist), Cvoid, ());
        f()'`; ignorestatus=true), stderr=err), wait=false)
    output = read(err, String)
    @test occursin("""ERROR: could not load library "does_not_exist"
    """, output)
    @test !isfile(o_file)
end

# pass NTuple{N,T} as Ptr{T}/Ref{T}
let
    dest = Ref((0,0,0))

    src  = Ref((1,2,3))
    ccall(:memcpy, Ptr{Cvoid}, (Ptr{Int}, Ptr{Int}, Csize_t), dest, src, 3*sizeof(Int))
    @test dest[] == (1,2,3)

    src  = Ref((4,5,6))
    ccall(:memcpy, Ptr{Cvoid}, (Ref{Int}, Ref{Int}, Csize_t), dest, src, 3*sizeof(Int))
    @test dest[] == (4,5,6)

    src  = (7,8,9)
    ccall(:memcpy, Ptr{Cvoid}, (Ref{Int}, Ref{Int}, Csize_t), dest, src, 3*sizeof(Int))
    @test dest[] == (7,8,9)
end

# a tuple passed as Ref{Any} is a single value, not an array of its elements
let cf = @cfunction(identity, Any, (Ref{Any},))
    @test ccall(cf, Any, (Ref{Any},), ("a", 2)) === ("a", 2)
    @test ccall(cf, Any, (Ref{Any},), (1, 2)) === (1, 2)
    for t in Any[("a", "b"), (:a, (1, 2)), (1,), ()]
        @test ccall(cf, Any, (Ref{Any},), t) === t
    end
end

# issue #61320: the size argument of memcpy/memset/memmove may be declared with a
# signed integer type; this should be reinterpreted as Csize_t rather than
# treated as an ABI violation (which previously compiled to a trap)
let
    A = Vector{Int64}(undef, 4)
    B = Int64[1, 2, 3, 4]
    ccall(:memcpy, Cvoid, (Ptr{UInt8}, Ptr{UInt8}, Int), A, B, sizeof(Int64) * 4)
    @test A == B

    ccall(:memmove, Cvoid, (Ptr{UInt8}, Ptr{UInt8}, Int), A, B, sizeof(Int64) * 4)
    @test A == B

    C = Vector{UInt8}(undef, 8)
    ccall(:memset, Ptr{Cvoid}, (Ptr{UInt8}, Cint, Int), C, 0xab % Cint, length(C))
    @test all(==(0xab), C)
end

# a ccall that is compiled to an LLVM intrinsic keeps its arguments alive like any other
module IntrinsicCCallRoots
using Test

function copy_new()
    a = [1.0, 2.0]
    b = zeros(2)
    ccall(:memcpy, Ptr{Cvoid}, (Ptr{Cvoid}, Ptr{Cvoid}, Csize_t), b, a, 16)
    return b
end
function move_new()
    a = [1.0, 2.0]
    b = zeros(2)
    ccall(:memmove, Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}, Csize_t), b, a, 16)
    return b
end
function llvmcall_copy_new()
    a = [1.0, 2.0]
    b = zeros(2)
    ccall("llvm.memcpy.p0.p0.i64", llvmcall, Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}, Int64, Bool), b, a, 8, false)
    return b
end

# `NewObject()` is converted to an object that only the ccall refers to, and there is a
# collection between its conversion to a pointer and the call
const latest = Ref(0)
const freed = Ref(false)
const freed_before_call = Ref(false)
struct NewObject end
mutable struct Converted
    const id::Int
    Converted() = finalizer(x -> x.id == latest[] && (freed[] = true), new(latest[] += 1))
end
Base.cconvert(::Type{Ptr{Cvoid}}, ::NewObject) = Converted()
@inline function Base.unsafe_convert(::Type{Ptr{Cvoid}}, x::Converted)
    p = pointer_from_objref(x)
    freed[] = false
    GC.gc()
    freed_before_call[] = freed[]
    return p
end
copy_object(b) = ccall(:memcpy, Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}, Csize_t), b, NewObject(), 0)
move_object(b) = ccall(:memmove, Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}, Csize_t), b, NewObject(), 0)
set_object(b) = ccall(:memset, Cvoid, (Ptr{Cvoid}, Cint, Csize_t), NewObject(), 0, 0)
object_from_pointer(b) = (ccall(:jl_value_ptr, Any, (Ptr{Cvoid},), NewObject()); nothing)

@testset "arguments of a ccall that becomes an intrinsic" begin
    @test copy_new() == [1.0, 2.0]
    @test move_new() == [1.0, 2.0]
    @test llvmcall_copy_new() == [1.0, 0.0]
    @testset "$f" for f in (copy_object, move_object, set_object, object_from_pointer)
        f([0])
        @test !freed_before_call[]
    end
end
end

# @ccall macro
using Base: ccall_macro_parse, ccall_macro_lower
@testset "test basic ccall_macro_parse functionality" begin
    callexpr = :(
        libc.printf("%s = %d\n"::Cstring ; name::Cstring, value::Cint)::Cvoid
    )
    @test ccall_macro_parse(callexpr) == (
        :((:printf, libc)),               # function
        :Cvoid,                           # returntype
        Any[:Cstring, :Cstring, :Cint],   # argument types
        Any["%s = %d\n", :name, :value],  # argument symbols
        false,                            # is gc_safe
        nothing,                          # cancellation handler
        1                                 # number of required arguments (for varargs)
    )

    # leading options: gc_safe and cancel_handler, in either order
    optexpr = ccall_macro_parse((:(gc_safe = true), :(cancel_handler = (h, s)),
                                 :( foo(x::Cint)::Cvoid )))
    @test optexpr == (:((:foo,)), :Cvoid, Any[:Cint], Any[:x], true, (:h, :s), 0)
    optexpr = ccall_macro_parse((:(cancel_handler = (h, s)), :(gc_safe = true),
                                 :( foo(x::Cint)::Cvoid )))
    @test optexpr == (:((:foo,)), :Cvoid, Any[:Cint], Any[:x], true, (:h, :s), 0)

    # the cancel_handler lowering: a plain foreigncall with (fn, state)
    # prepended - the annotation implies no cancellation point of its own
    callx = ccall_macro_lower(:ccall, ccall_macro_parse((:(cancel_handler = (h, s)),
        :( foo(x::Cint)::Cvoid )))...)
    @test Meta.isexpr(callx, :call)
    @test callx.args[1] === :ccall
    cconv = callx.args[3]
    @test cconv.head === :cconv && cconv.args[1] == (:ccall, UInt16(0), false, true)
    typetup = callx.args[5]
    @test typetup.args[1] == :(Ptr{Cvoid}) && typetup.args[2] == :(Ptr{Cvoid}) && typetup.args[3] == Expr(:escape, :Cint)
    @test callx.args[6] == Expr(:escape, :h) && callx.args[7] == Expr(:escape, :s)
    @test callx.args[8] == Expr(:escape, :x)
end

@testset "ensure the base-case of @ccall works, including library name and pointer interpolation" begin
    ccallmacro = ccall_macro_lower(:ccall, ccall_macro_parse( :( libstring.func(
        str::Cstring,
        num1::Cint,
        num2::Cint
    )::Cstring))...)
    ccallfunction = :(ccall($(Expr(:escape, :((:func, libstring)))), $(Expr(:cconv, (:ccall, UInt16(0), false), 0)), $(Expr(:escape, :Cstring)), ($(Expr(:escape, :Cstring)), $(Expr(:escape, :Cint)), $(Expr(:escape, :Cint))), $(Expr(:escape, :str)), $(Expr(:escape, :num1)), $(Expr(:escape, :num2))))
    @test ccallmacro == ccallfunction

    local fptr = :x
    @test_throws TypeError @ccall $fptr()::Cvoid
end

@testset "check error paths" begin
    # missing return type
    @test_throws ArgumentError("@ccall needs a function signature with a return type") ccall_macro_parse(:( foo(4.0::Cdouble )))
    # not a function call
    @test_throws ArgumentError("@ccall has to take a function call") ccall_macro_parse(:( foo::Type ))
    # missing type annotations on arguments
    @test_throws ArgumentError("args in @ccall need type annotations. 'x' doesn't have one.") ccall_macro_parse(:( foo(x)::Cint ))
    # missing type annotations on varargs arguments
    @test_throws ArgumentError("args in @ccall need type annotations. 'y' doesn't have one.") ccall_macro_parse(:( foo(x::Cint ; y)::Cint ))
    # no required args on varargs call
    @test_throws ArgumentError("C ABI prohibits vararg without one required argument") ccall_macro_parse(:( foo(; x::Cint)::Cint ))
    # not a function pointer
    @test_throws TypeError @ccall $PROGRAM_FILE("foo"::Cstring)::Cvoid
    # malformed cancel_handler option
    @test_throws ArgumentError("cancel_handler must be a `(handler, state)` tuple") ccall_macro_parse((:(cancel_handler = h), :( foo(x::Cint)::Cvoid )))
end

@testset "check error path for @cfunction" begin
    @test_throws ArgumentError("@cfunction argument types must be a literal tuple") @macrocall(@cfunction(identity, Cstring, Cstring))
end

# call some c functions
@testset "run @ccall with C standard library functions" begin
    @test @ccall(sqrt(4.0::Cdouble)::Cdouble) == 2.0

    str = "hello"
    buf = Ptr{UInt8}(Libc.malloc((length(str) + 1) * sizeof(Cchar)))
    @ccall strcpy(buf::Cstring, str::Cstring)::Cstring
    @test unsafe_string(buf) == str
    Libc.free(buf)

    # test pointer interpolation
    str_identity = @cfunction(identity, Cstring, (Cstring,))
    foo = @ccall $str_identity("foo"::Cstring)::Cstring
    @test unsafe_string(foo) == "foo"
    # test interpolation of an expression that returns a pointer.
    foo = @ccall $(@cfunction(identity, Cstring, (Cstring,)))("foo"::Cstring)::Cstring
    @test unsafe_string(foo) == "foo"

    # test of a vararg foreigncall using @ccall
    strp = Ref{Ptr{Cchar}}(0)
    fmt = "hi+%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%hhd-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f-%.1f\n"

    len = @ccall asprintf(
        strp::Ptr{Ptr{Cchar}},
        fmt::Cstring,
        ; # begin varargs
        0x1::UInt8, 0x2::UInt8, 0x3::UInt8, 0x4::UInt8, 0x5::UInt8, 0x6::UInt8, 0x7::UInt8, 0x8::UInt8, 0x9::UInt8, 0xa::UInt8, 0xb::UInt8, 0xc::UInt8, 0xd::UInt8, 0xe::UInt8, 0xf::UInt8,
        1.1::Cfloat, 2.2::Cfloat, 3.3::Cfloat, 4.4::Cfloat, 5.5::Cfloat, 6.6::Cfloat, 7.7::Cfloat, 8.8::Cfloat, 9.9::Cfloat,
    )::Cint
    str = unsafe_string(strp[], len)
    @ccall free(strp[]::Cstring)::Cvoid
    @test str == "hi+1-2-3-4-5-6-7-8-9-10-11-12-13-14-15-1.1-2.2-3.3-4.4-5.5-6.6-7.7-8.8-9.9\n"
end


@testset "Cwstring" begin
    buffer = Array{Cwchar_t}(undef, 100)
    len = @static if Sys.iswindows()
            @ccall swprintf_s(buffer::Ptr{Cwchar_t}, length(buffer)::Csize_t, "α+%ls=%hhd"::Cwstring; "β"::Cwstring, 0xf::UInt8)::Cint
        else
            @ccall swprintf(buffer::Ptr{Cwchar_t}, length(buffer)::Csize_t, "α+%ls=%hhd"::Cwstring; "β"::Cwstring, 0xf::UInt8)::Cint
        end
    Libc.systemerror("swprintf", len < 0)
    str = GC.@preserve buffer unsafe_string(pointer(buffer), len)
    @test str == "α+β=15"
    str = GC.@preserve buffer unsafe_string(Cwstring(pointer(buffer)))
    @test str == "α+β=15"
    cw = Cwstring(Ptr{Cwchar_t}(C_NULL))
    @test Ptr{Cvoid}(cw) === Ptr{Cvoid}(C_NULL)
    @test convert(Ptr{Cvoid}, cw) === Ptr{Cvoid}(C_NULL)
    @test_throws "must be NUL terminated" Base.cconvert(Cwstring, Cwchar_t[])
end

# issue #36458
ccall_with_undefined_lib() = ccall((:time, xx_nOt_DeFiNeD_xx), Cint, (Ptr{Cvoid},), C_NULL)
@test_throws UndefVarError(:xx_nOt_DeFiNeD_xx, @__MODULE__) ccall_with_undefined_lib()

@testset "transcode for UInt8 and UInt16" begin
    a   = [UInt8(1), UInt8(2), UInt8(3)]
    a16 = transcode(UInt16, a)
    a8  = transcode(UInt8, a16)
    @test a8 == a
    b   = [UInt16(1), UInt16(2), UInt16(3)]
    b8  = transcode(UInt8, b)
    b16 = transcode(UInt16, b8)
    @test b16 == b
end

@testset "transcode String to String" begin
    a = "Julia strings and things"
    @test transcode(String, a) === a
end

# issue 33413
@testset "cglobal lowering" begin
    # crash in cglobal33413_ptrinline[_notype]() specifically requires the library pointer be
    # retrieved inside the function; using global pointer variable doesn't trigger the crash
    function cglobal33413_ptrvar()
        libh = Libdl.dlopen(libccalltest)
        sym = Libdl.dlsym(libh, :global_var)
        return cglobal(sym, Cint)
    end
    function cglobal33413_ptrvar_notype()
        libh = Libdl.dlopen(libccalltest)
        sym = Libdl.dlsym(libh, :global_var)
        return cglobal(sym)
    end
    function cglobal33413_ptrinline()
        libh = Libdl.dlopen(libccalltest)
        return cglobal(Libdl.dlsym(libh, :global_var), Cint)
    end
    function cglobal33413_ptrinline_notype()
        libh = Libdl.dlopen(libccalltest)
        return cglobal(Libdl.dlsym(libh, :global_var))
    end
    function cglobal33413_tupleliteral()
        return cglobal((:global_var, libccalltest), Cint)
    end
    function cglobal33413_tupleliteral_notype()
        return cglobal((:global_var, libccalltest))
    end
    function cglobal33413_literal()
        return cglobal(:sin, Cint)
    end
    function cglobal33413_literal_notype()
        return cglobal(:sin)
    end
    function cglobal49142_nothing()
        return cglobal(nothing)
    end
    function cglobal45187fn()
        return cglobal((:fn, fn45187))
    end
    @test unsafe_load(cglobal33413_ptrvar()) == 1
    @test unsafe_load(cglobal33413_ptrinline()) == 1
    @test unsafe_load(cglobal33413_tupleliteral()) == 1
    @test unsafe_load(convert(Ptr{Cint}, cglobal33413_ptrvar_notype())) == 1
    @test unsafe_load(convert(Ptr{Cint}, cglobal33413_ptrinline_notype())) == 1
    @test unsafe_load(convert(Ptr{Cint}, cglobal33413_tupleliteral_notype())) == 1
    @test cglobal33413_literal() != C_NULL
    @test cglobal33413_literal_notype() != C_NULL
    @test_throws(TypeError, cglobal49142_nothing())
    @test_throws(TypeError, cglobal45187fn())
    @test_throws(TypeError, @eval cglobal(nothing))
    @test_throws(TypeError, @eval cglobal((:fn, fn45187)))

    # method-definition-time validation of literal name tuples (#59165 follow-up)
    @test_throws ErrorException @eval cglobal((:a, :b, :c))
    @test_throws ErrorException @eval cglobal(())
    @test_throws TypeError @eval cglobal((1,))

    # Runtime-resolved type argument: cglobal(name, T) lowers to bitcast(Ptr{T}, foreignglobal(name)),
    # so T may be any runtime expression (including one that depends on local variables).
    function cglobal_runtime_type(T)
        return cglobal((:global_var, libccalltest), T)
    end
    @test cglobal_runtime_type(Cint) isa Ptr{Cint}
    @test unsafe_load(cglobal_runtime_type(Cint)) == 1
end

module CGlobalLib
import ..libccalltest
const lib = libccalltest
end

@testset "cglobal interpreter matches compiler" begin
    # The `cglobal(...)` calls written directly in `@test` run at top-level, i.e. through
    # the interpreter; wrapping the same call in a function and calling it forces codegen.
    # The two must agree on both pointer value and result type (`===` checks both).
    compiled_tuple()    = cglobal((:global_var, libccalltest))
    compiled_tuple_T()  = cglobal((:global_var, libccalltest), Cint)
    compiled_sym()      = cglobal(:sin)
    compiled_sym_T()    = cglobal(:sin, Cint)
    compiled_str()      = cglobal("sin")
    compiled_str_T()    = cglobal("sin", Cint)
    compiled_ptr(p)     = cglobal(p)
    compiled_ptr_T(p)   = cglobal(p, Cfloat)
    compiled_dot()      = cglobal((:global_var, CGlobalLib.lib))
    compiled_dot_T()    = cglobal((:global_var, CGlobalLib.lib), Cint)

    typed_ptr = convert(Ptr{Cint}, cglobal((:global_var, libccalltest)))

    @test cglobal((:global_var, libccalltest))        === compiled_tuple()
    @test cglobal((:global_var, libccalltest), Cint)  === compiled_tuple_T()
    @test cglobal(:sin)                               === compiled_sym()
    @test cglobal(:sin, Cint)                         === compiled_sym_T()
    @test cglobal("sin")                              === compiled_str()
    @test cglobal("sin", Cint)                        === compiled_str_T()
    @test cglobal(typed_ptr)                          === compiled_ptr(typed_ptr)
    @test cglobal(typed_ptr, Cfloat)                  === compiled_ptr_T(typed_ptr)
    @test cglobal((:global_var, CGlobalLib.lib))      === compiled_dot()
    @test cglobal((:global_var, CGlobalLib.lib), Cint) === compiled_dot_T()

    # the no-type form always normalizes its result to Ptr{Cvoid}, even from a typed pointer
    @test cglobal((:global_var, libccalltest)) isa Ptr{Cvoid}
    @test cglobal(:sin)                        isa Ptr{Cvoid}
    @test cglobal("sin")                       isa Ptr{Cvoid}
    @test cglobal(typed_ptr)                   isa Ptr{Cvoid}

    # Erroring forms: the pointer-vs-name choice is now syntactic, not value-based.
    compiled_ptr_arg(x) = cglobal(x)
    name_sym = :sin
    name_str = "sin"
    name_tup = (:global_var, libccalltest)
    @test_throws TypeError cglobal(name_sym)           # interpreter
    @test_throws TypeError compiled_ptr_arg(name_sym)  # compiler
    @test_throws TypeError cglobal(name_str)           # interpreter
    @test_throws TypeError compiled_ptr_arg(name_str)  # compiler
    @test_throws TypeError cglobal(name_tup)           # interpreter
    @test_throws TypeError compiled_ptr_arg(name_tup)  # compiler
end

# The IDs of `ccall` and `cglobal` survive compression, specialization and inlining without changing the target or convention.
function foreign_metadata(code)
    metadata = Any[]
    for stmt in code
        Meta.isexpr(stmt, :(=)) && (stmt = stmt.args[2])
        if Meta.isexpr(stmt, :foreigncall)
            push!(metadata, stmt.args[5].value)
        elseif Meta.isexpr(stmt, :foreignglobal)
            push!(metadata, stmt.args[2].value)
        end
    end
    return metadata
end
foreign_ids(code) = [(meta[1], meta[2]) for meta in foreign_metadata(code)]
typed_foreign_ids(@nospecialize(f), @nospecialize(types)) = foreign_ids(only(code_typed(f, types))[1].code)
@inline two_foreign_calls() = (ccall(:jl_object_id, UInt, (Any,), 1), cglobal((:global_var, libccalltest)))
calls_two_foreign_calls() = two_foreign_calls()
spec_foreign_call(x) = ccall(:jl_object_id, UInt, (Any,), x)
pointer_foreign_calls(p) = (ccall(p, Cvoid, ()), cglobal(p))
@generated generated_foreign_call(x) = :(ccall(:jl_object_id, UInt, (Any,), x))
llvm_foreign_call(x) = ccall("llvm.sqrt.f64", llvmcall, Float64, (Float64,), x)
for T in (Int8, Int16) # both methods are defined from the same lowered `CodeInfo`
    global loop_foreign_calls(::T) = (ccall(:jl_object_id, UInt, (Any,), 1), cglobal(:jl_n_threads))
end
@testset "foreign call IDs" begin
    m = only(methods(two_foreign_calls))
    @test foreign_ids(Base.uncompressed_ir(m).code) == [(m, 1), (m, 2)]
    @test typed_foreign_ids(calls_two_foreign_calls, ()) == [(m, 1), (m, 2)]
    m = only(methods(spec_foreign_call))
    @test typed_foreign_ids(spec_foreign_call, (Int,)) == typed_foreign_ids(spec_foreign_call, (Float64,)) == [(m, 1)]
    m = only(methods(pointer_foreign_calls))
    @test foreign_ids(only(code_lowered(pointer_foreign_calls)).code) == [(m, 1), (m, 2)]
    @test generated_foreign_call(1) == objectid(1)
    ((owner, k),) = foreign_ids(only(code_lowered(generated_foreign_call, (Int,))).code)
    @test owner isa Core.MethodInstance && owner.def === only(methods(generated_foreign_call))
    @test k == 1
    @test only(foreign_metadata(only(code_lowered(llvm_foreign_call)).code))[3] === :llvmcall
    @test llvm_foreign_call(4.0) === 2.0
    @test all(m -> foreign_ids(Base.uncompressed_ir(m).code) == [(m, 1), (m, 2)], methods(loop_foreign_calls))
end

for (T, f) in ((Signed, identity), (Unsigned, ~)) # both methods are defined from the same lowered `CodeInfo`
    global loop_cfunction_callee = f
    global loop_cfunction(x::S) where {S<:T} =
        ccall(@cfunction(loop_cfunction_callee, Ref{S}, (Ref{S},)), Ref{S}, (Ref{S},), x)
    global loop_cfunction_opaque(x::T) =
        (Base.Experimental.@opaque y -> ccall(@cfunction(loop_cfunction_callee, Int, (Int,)), Int, (Int,), y))(x)
end
@testset "cfunction in methods with the same lowered code" begin
    @test (loop_cfunction(1), loop_cfunction(0x01)) === (1, ~0x01)
    @test (loop_cfunction_opaque(1), loop_cfunction_opaque(0x01)) === (1, ~1)
end

# Explicit IDs from copied IR are preserved and validated at method definition.
id_ccall_expr(meta) = Expr(:foreigncall, Expr(:tuple, QuoteNode(:jl_object_id)), UInt, Core.svec(Any), 0, QuoteNode(meta), 1)
id_cglobal_expr(id) = Expr(:foreignglobal, Expr(:tuple, QuoteNode(:jl_n_threads)), QuoteNode(id))
@testset "explicit foreign call IDs" begin
    m = only(methods(two_foreign_calls))
    @eval id_ccall() = $(id_ccall_expr(Core.svec(m, 1, :ccall)))
    @eval id_cglobal() = $(id_cglobal_expr(Core.svec(m, 2)))
    @test foreign_ids(only(code_lowered(id_ccall)).code) == [(m, 1)]
    @test foreign_ids(only(code_lowered(id_cglobal)).code) == [(m, 2)]
    @test id_ccall() == objectid(1)
    @test id_cglobal() === cglobal(:jl_n_threads)
    @test @eval($(id_cglobal_expr(Core.svec(m, 2)))) === cglobal(:jl_n_threads)
    @test_throws TypeError @eval bad_id_ccall() = $(id_ccall_expr(Core.svec(nothing, 1, :ccall)))
    @test_throws TypeError @eval bad_cc() = $(id_ccall_expr(Core.svec(m, 1, false)))
    @test_throws ErrorException @eval short_cc() = $(id_ccall_expr(Core.svec(m, 1)))
    @test_throws TypeError @eval $(id_cglobal_expr(Core.svec(m, 1.0)))
    @test_throws ErrorException @eval $(id_cglobal_expr(Core.svec(m, 1, 2)))
end

@testset "ccall_effects" begin
    ctest_total(x) = Base.@assume_effects :total @ccall libccalltest.ctest(x::Complex{Int})::Complex{Int}
    ctest_total_const() = Val{ctest_total(1 + 2im)}()
    Core.Compiler.return_type(ctest_total_const, Tuple{}) == Val{2 + 0im}
end

const libfrobozz = ""

function somefunction_not_found()
    ccall((:somefunction, libfrobozz), Cvoid, ())
end

function somefunction_not_found_libc()
    ccall(:test,Int,())
end

@testset "library not found" begin
    if Sys.islinux()
        @test_throws "could not load symbol \"somefunction\"" somefunction_not_found()
    else
        @test_throws "could not load library \"\"" somefunction_not_found()
    end
    @test_throws "could not load symbol \"test\"" somefunction_not_found_libc()
end

# issue #52025
@test Base.unsafe_convert(Ptr{Ptr{Cchar}}, Base.cconvert(Ptr{Ptr{Cchar}}, map(pointer, ["ab"]))) isa Ptr{Ptr{Cchar}}
#issue #54725
for A in (reinterpret(UInt, [0]), reshape([0, 0], 1, 2))
    @test pointer(A) == Base.unsafe_convert(Ptr{Cvoid}, A) == Base.unsafe_convert(Ptr{Int}, A)
end
# Cglobal with non-static symbols errors, just like ccall
function cglobal_non_static1()
    sym = (:global_var, libccalltest)
    cglobal(sym)
end
global the_sym = (:global_var, libccalltest)
cglobal_non_static2() = cglobal(the_sym)

@test_throws TypeError cglobal_non_static1()
@test_throws TypeError cglobal_non_static2()

# a ccall pointer argument whose unsafe_convert returns a small union must
# extract and convert the Ptr and typecheck the other options
struct UnionConvertPtr; flag::Cint; end
Base.unsafe_convert(::Type{Ptr{Cvoid}}, w::UnionConvertPtr) = w.flag == 1 ? C_NULL : (w.flag == 2 ? Ptr{Cint}(1) : (:x,))
union_convert_ptr(w) = ccall(:jl_value_ptr, Ptr{Cvoid}, (Ptr{Cvoid},), w)
@test union_convert_ptr(UnionConvertPtr(1)) == C_NULL
@test union_convert_ptr(UnionConvertPtr(2)) == Ptr{Cvoid}(1)
@test_throws TypeError union_convert_ptr(UnionConvertPtr(3))

# functions that codegen has special code for get their arguments as they are declared
module InlinedCCallArguments
using Test

mutable struct TwoFields
    a::Ptr{Int}
    b::Int
end
copy_object(d, s) = ccall(:memcpy, Ptr{Cvoid}, (Any, Any, Csize_t), d, s, sizeof(TwoFields))
move_object(d, s) = ccall(:memmove, Ptr{Cvoid}, (Any, Any, Csize_t), d, s, sizeof(TwoFields))
clear_object(d) = ccall(:memset, Ptr{Cvoid}, (Any, Cint, Csize_t), d, 0, sizeof(TwoFields))

@testset "`Any` passes the object" begin
    x = [1, 2]
    y = [3, 4]
    GC.@preserve x y begin
        for f in (copy_object, move_object)
            d = TwoFields(pointer(x), 5)
            @test f(d, TwoFields(pointer(y), 6)) == pointer_from_objref(d)
            @test (d.a, d.b) == (pointer(y), 6)
        end
        d = TwoFields(pointer(x), 5)
        @test clear_object(d) == pointer_from_objref(d)
        @test (d.a, d.b) == (C_NULL, 0)
    end
    @test x == [1, 2]
end

# `unsafe_convert` returns something else than the declared type
struct Unconverted
    x::Any
end
const DeclaredTypes = Union{Ptr{UInt8}, Cint, Csize_t}
Base.cconvert(::Type{<:DeclaredTypes}, u::Unconverted) = u
Base.unsafe_convert(::Type{<:DeclaredTypes}, u::Unconverted) = u.x
copy_bytes(d, s, n) = ccall(:memcpy, Ptr{Cvoid}, (Ptr{UInt8}, Ptr{UInt8}, Csize_t), d, s, n)
move_bytes(d, s, n) = ccall(:memmove, Ptr{Cvoid}, (Ptr{UInt8}, Ptr{UInt8}, Csize_t), d, s, n)
set_bytes(d, c, n) = ccall(:memset, Ptr{Cvoid}, (Ptr{UInt8}, Cint, Csize_t), d, c, n)
value_ptr(p) = ccall(:jl_value_ptr, Ptr{Cvoid}, (Ptr{UInt8},), p)

@testset "values are checked against the declared type" begin
    x = UInt8[1, 2]
    y = UInt8[3, 4]
    GC.@preserve x y begin
        px, py = Ptr{Int8}(pointer(x)), Ptr{Int8}(pointer(y))
        for f in (copy_bytes, move_bytes)
            @test_throws TypeError f(Unconverted(px), y, 2)
            @test_throws TypeError f(x, Unconverted(py), 2)
            @test_throws TypeError f(x, y, Unconverted(2))
            @test x == [1, 2]
            @test f(Unconverted(pointer(x)), Unconverted(pointer(y)), Unconverted(Csize_t(1))) == px
            @test x == [3, 2]
            x[1] = 1
        end
        @test_throws TypeError set_bytes(Unconverted(px), 0, 2)
        @test_throws TypeError set_bytes(x, Unconverted(0x00000000), 2)
        @test_throws TypeError set_bytes(x, 0, Unconverted(2))
        @test x == [1, 2]
        @test set_bytes(Unconverted(pointer(x)), Unconverted(Cint(7)), Unconverted(Csize_t(1))) == px
        @test x == [7, 2]
        @test_throws TypeError value_ptr(Unconverted(px))
        @test value_ptr(Unconverted(pointer(x))) == px
    end
end

string_ptr(p) = ccall(:jl_string_ptr, Ptr{UInt8}, (Ptr{Cvoid},), p)
symbol_name(p) = ccall(:jl_symbol_name, Ptr{UInt8}, (Ptr{Cvoid},), p)
object_id(p) = ccall(:jl_object_id, UInt, (Ptr{Cvoid},), p)

@testset "a pointer passes the object that it points to" begin
    s = "string"
    r = Ref(1)
    GC.@preserve s r begin
        @test string_ptr(pointer_from_objref(s)) == pointer(s)
        @test object_id(pointer_from_objref(r)) == objectid(r)
    end
    p = ccall(:jl_value_ptr, Ptr{Cvoid}, (Any,), :symbol)
    @test symbol_name(p) == Base.unsafe_convert(Ptr{UInt8}, :symbol)
end

set_bytes_uint8(d, c, n) = ccall(:memset, Ptr{Cvoid}, (Ptr{UInt8}, UInt8, Csize_t), d, c, n)

@testset "an integer of another size" begin
    x = [0x01, 0x02]
    @test set_bytes_uint8(x, 0xff, 1) == pointer(x)
    @test x == [0xff, 0x02]
end
end

# #64383: returning a field-less mutable struct allocates a new instance
mutable struct EmptyMutableReturn end
empty_mutable_return() = ccall(:jl_flush_cstdio, EmptyMutableReturn, ())
@test empty_mutable_return() isa EmptyMutableReturn
@test empty_mutable_return() !== empty_mutable_return()

# returning field-less structs whose type parameter is only known at run time
struct EmptyReturnT{T} end
mutable struct EmptyMutableReturnT{T} end
@noinline empty_returns(::Type{T}) where {T} =
    (ccall(:jl_flush_cstdio, EmptyReturnT{T}, ()), ccall(:jl_flush_cstdio, EmptyMutableReturnT{T}, ()))
let T = Type{Type{Int}}, (x, y) = empty_returns(T)
    @test x === EmptyReturnT{T}()
    @test y isa EmptyMutableReturnT{T}
    @test y !== empty_returns(T)[2]
end

@generated function generated_world_counter()
    return :($(Base.get_world_counter()))
end
function world_counter()
    return Base.get_world_counter()
end
let llvm = sprint(code_llvm, world_counter, ())
    # check that we got a reasonable value for the world age
    @test (world_counter() != 0) && (world_counter() != -1)
    # no call to the runtime should be left over
    @test !occursin("call i64", llvm)
    # the world age should be -1 in generated functions (or other pure contexts)
    @test (generated_world_counter() == reinterpret(UInt, -1))
end

function gc_safe_ccall()
    # jl_rand is marked as JL_NOTSAFEPOINT
    Base.@assume_effects :nothrow @ccall gc_safe=true jl_rand()::UInt64
end

let llvm = sprint(code_llvm, gc_safe_ccall, ())
    cc = only(foreign_metadata(only(code_lowered(gc_safe_ccall)).code))[3]
    @test cc isa Tuple{Symbol, UInt16, Bool} && cc[3]
    # check that the call works
    @test gc_safe_ccall() isa UInt64
    # check for the gc_safe store
    @test occursin("store atomic i8 2", llvm)
    @test Base.infer_effects(gc_safe_ccall, Tuple{}).nothrow == true
end

# Non-concrete immutable values with inline roots must use the boxed jl_object_id ccall path.
abstract type ObjectIdAbstract62001 end
struct ObjectIdBox62001{T} <: ObjectIdAbstract62001
    x::Vector{Any}
end
const ObjectIdSomeBox62001 = ObjectIdBox62001{T} where {T}
object_id_abstract_box62001(x::ObjectIdSomeBox62001) = ccall(:jl_object_id, UInt, (Any,), x)
@test object_id_abstract_box62001(ObjectIdBox62001{Int}(Any[1])) isa UInt

@testset "jl_dlfind and dlsym" begin
    # Test that jl_dlfind finds things in the expected places.
    @test ccall(:jl_dlfind, Int, (Cstring,), "doesnotexist") == 0       # not found (RTLD_DEFAULT)
    @static if !Sys.iswindows()
        @test ccall(:jl_dlfind, Int, (Cstring,), "main") == 1               # JL_EXE_LIBNAME
    end
    @test ccall(:jl_dlfind, Int, (Cstring,), "jl_gc_safepoint") == 2    # JL_LIBJULIA_DL_LIBNAME
    @test ccall(:jl_dlfind, Int, (Cstring,), "ijl_gc_small_alloc") == 3 # JL_LIBJULIA_INTERNAL_DL_LIBNAME
    # Either 0 or msvcrt.dll on Windows, but MSAN's runtime defines it in the executable
    @test (ccall(:jl_dlfind, Int, (Cstring,), "malloc") ∈ (1, 2, 3)) == msan_enabled()
    let hdl = Libdl.dlopen(libccalltest, Libdl.RTLD_GLOBAL)
        try
            @static if Sys.iswindows()
                @test_throws ErrorException ccall(:get_c_int, Cint, ())
            else
                @test ccall(:get_c_int, Cint, ()) isa Cint
            end
        finally
            Libdl.dlclose(hdl)
        end
    end
end

# issue #51293: Ensure we can load libraries even when a directory with the same name exists
@testset "dlload with directory collision" begin
    mktempdir() do dir
        # Create a subdirectory with the same name as our test library
        libdir = joinpath(dir, "libccalltest")
        mkdir(libdir)

        # Try to load libccalltest from within this directory
        cd(dir) do
            # This should successfully load the library from DL_LOAD_PATH, not fail due to the directory
            hdl = Libdl.dlopen(libccalltest)
            @test hdl != C_NULL
            Libdl.dlclose(hdl)
        end
    end
end

module Test57749
using Test, Zstd_jll
const prefix = "Zstd version: "
const sym = :ZSTD_versionString
get_zstd_version() = prefix * unsafe_string(ccall((sym, libzstd), Cstring, ()))
@test startswith(get_zstd_version(), "Zstd")
end

# PLT thunks keep a frame pointer: on Windows, the unwind info shared by JIT code assumes one
let f() = ccall((:foo, "libnonexistent"), Cvoid, ())
    ir = sprint(io -> code_llvm(io, f, (); raw=true, dump_module=true))
    m = match(r"define [^\n]*@jlplt_foo_\d+\([^\n]*#(\d+)", ir)
    @test m !== nothing
    @test occursin(Regex("attributes #$(m[1]) = [^\n]*\"frame-pointer\"=\"all\""), ir)
end

# Methods which were deleted or replaced are not exported anymore when generating an image
module CCallableStale
using Test
Base.@ccallable "ccallable_stale_name" f()::Cint = Cint(1)
const replaced = only(methods(f))
f() = Cint(2)
Base.@ccallable "ccallable_stale_name" g()::Cint = Cint(3)
Base.@ccallable "ccallable_deleted_name" h()::Cint = Cint(4)
const deleted = only(methods(h))
Base.delete_method(deleted)
@test isdefined(replaced, :ccallable) && isdefined(deleted, :ccallable)
const worklist = Any[]
Base.Compiler.enqueue_specializations!(false, Any[replaced, only(methods(f)), only(methods(g)), deleted], worklist)
@test filter(x -> x isa Core.SimpleVector, worklist) == Any[only(methods(g)).ccallable]
# Two methods cannot be exported with the same name
Base.@ccallable "ccallable_stale_name" k()::Cint = Cint(5)
@test_throws Base.Compiler.CCallableConflict Base.Compiler.enqueue_specializations!(
    false, Any[only(methods(g)), only(methods(k))], Any[])
@test try
    Base.Compiler.enqueue_specializations!(false, Any[only(methods(g)), only(methods(k))], Any[])
catch exc
    occursin("the C symbol \"ccallable_stale_name\" is defined by both", exc.msg)
end
# ... including when one of the names is the default one
Base.@ccallable "ccallable_default_name" l()::Cint = Cint(6)
Base.@ccallable ccallable_default_name()::Cint = Cint(7)
@test_throws Base.Compiler.CCallableConflict Base.Compiler.enqueue_specializations!(
    false, Any[only(methods(l)), only(methods(ccallable_default_name))], Any[])
end

struct LargeVarargResult
    a::Float64
    b::Int64
    pad::NTuple{6,Int64}
end
vararg_sret() = @ccall libccalltest.test_va_sret(1.5::Cdouble; 2::Cint)::LargeVarargResult
@testset "variadic ccall with an indirect result" begin
    r = vararg_sret()
    @test (r.a, r.b) == (1.5, 2)
    # these C ABIs return a 64-byte aggregate through a hidden result pointer
    if Sys.ARCH in (:x86_64, :i686, :aarch64, :armv7l, :riscv64, :powerpc64le)
        ir = sprint(io -> code_llvm(io, vararg_sret, (); raw=true, optimize=false))
        @test occursin(r"call void \(ptr, double, \.\.\.\)", ir)
    end
end
