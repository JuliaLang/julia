# This file is a part of Julia. License is MIT: https://julialang.org/license

using Random, LinearAlgebra

# For curmod_*
include("testenv.jl")

# re-register only the error hints that are being tested here,
# but only if they aren't already registered (they are in the sysimage)
function _register_if_missing(@nospecialize(handler), @nospecialize(exct::Type))
    list = get(Base.Experimental._hint_handlers, Core.typename(exct), nothing)
    if list === nothing || !any(((_, h),) -> h === handler, list)
        Base.Experimental.register_error_hint(handler, exct)
    end
end
_register_if_missing(Base.noncallable_number_hint_handler, MethodError)
_register_if_missing(Base.string_concatenation_hint_handler, MethodError)
_register_if_missing(Base.string_replace_hint_handler, MethodError)
_register_if_missing(Base.methods_on_iterable, MethodError)
_register_if_missing(Base.nonsetable_type_hint_handler, MethodError)
_register_if_missing(Base.transpose_adjoint_hint_handler, MethodError)
_register_if_missing(Base.fielderror_listfields_hint_handler, FieldError)
_register_if_missing(Base.fielderror_dict_hint_handler, FieldError)
_register_if_missing(Base.apply_type_unionall_hint_handler, TypeError)
_register_if_missing(Base.issubtype_typevar_hint_handler, TypeError)
@testset "SystemError" begin
    err = try; systemerror("reason", Cint(0)); false; catch ex; ex; end::SystemError
    errs = sprint(Base.showerror, err)
    @test startswith(errs, "SystemError: reason: ")

    err = try; systemerror("reason", Cint(0), extrainfo="addend"); false; catch ex; ex; end::SystemError
    errs = sprint(Base.showerror, err)
    @test startswith(errs, "SystemError (with addend): reason: ")

    err = try
            Libc.errno(0xc0ffee)
            systemerror("reason", true)
            false
        catch ex
            ex
        end::SystemError
    errs = sprint(Base.showerror, err)
    @test startswith(errs, "SystemError: reason: ")

    err = try; Base.windowserror("reason", UInt32(0)); false; catch ex; ex; end::SystemError
    errs = sprint(Base.showerror, err)
    @test startswith(errs, Sys.iswindows() ? "SystemError: reason: " :
        "SystemError (with Base.WindowsErrorInfo(0x00000000, nothing)): reason: ")

    err = try; Base.windowserror("reason", UInt32(0); extrainfo="addend"); false; catch ex; ex; end::SystemError
    errs = sprint(Base.showerror, err)
    @test startswith(errs, Sys.iswindows() ? "SystemError (with addend): reason: " :
        "SystemError (with Base.WindowsErrorInfo(0x00000000, \"addend\")): reason: ")

    @static if Sys.iswindows()
        err = try
                ccall(:SetLastError, stdcall, Cvoid, (UInt32,), 0x00000000)
                Base.windowserror("reason", true)
                false
            catch ex
                ex
            end::SystemError
        errs = sprint(Base.showerror, err)
        @test startswith(errs, "SystemError: reason: ")
    end
end

file = @__FILE__
sep = Base.Filesystem.path_separator
modul = @__MODULE__
Base.stacktrace_contract_userdir() && (file = Base.contractuser(file))
fname = basename(file)
dname = dirname(file)
cmod = "\n   @ $modul"
cfile = " $file:"
c1line = @__LINE__() + 1
method_c1(x::Float64, s::AbstractString...) = true

buf = IOBuffer()
Base.show_method_candidates(buf, Base.MethodError(method_c1,(1, 1, "")))
@test occursin("\n\nClosest candidates are:\n  method_c1(!Matched::Float64, !Matched::AbstractString...)$cmod$cfile$c1line\n", String(take!(buf)))
@test length(methods(method_c1)) <= 3 # because of '...' in candidate printing
Base.show_method_candidates(IOContext(buf, :color => true), Base.MethodError(method_c1,(1, 1, "")))

mod_col = Base.text_colors[Base.STACKTRACE_FIXEDCOLORS[modul]]
@test occursin("\n\n\e[0mClosest candidates are:\n\e[0m  method_c1(\e[91m::Float64\e[39m\e[90m, \e[39m\e[91m::AbstractString...\e[39m)\n\e[0m\e[90m   @\e[39m $mod_col$modul\e[39m \e[90m$dname$sep\e[39m\e[90m\e[4m$fname:$c1line\e[24m\e[39m\n", String(take!(buf)))
Base.show_method_candidates(buf, Base.MethodError(method_c1,(1, "", "")))
@test occursin("\n\nClosest candidates are:\n  method_c1(!Matched::Float64, ::AbstractString...)$cmod$cfile$c1line\n", String(take!(buf)))

# should match
Base.show_method_candidates(buf, Base.MethodError(method_c1,(1., "", "")))
@test occursin("\n\nClosest candidates are:\n  method_c1(::Float64, ::AbstractString...)$cmod$cfile$c1line\n", String(take!(buf)))

# Have no matches, but still print up to 3
Base.show_method_candidates(buf, Base.MethodError(method_c1,(1, 1, 1)))
@test occursin("\n\nClosest candidates are:\n  method_c1(!Matched::Float64, !Matched::AbstractString...)$cmod$cfile$c1line\n", String(take!(buf)))

function nomethodsfunc end
Base.show_method_candidates(buf, Base.MethodError(nomethodsfunc,(1, 1, 1)))
@test isempty(String(take!(buf)))

# matches the implicit constructor -> convert method
Base.show_method_candidates(buf, Base.MethodError(Tuple{}, (1, 1, 1)))
let mc = String(take!(buf))
    @test occursin("\nClosest candidates are:\n  (::Type{T})", mc)
    @test !occursin(cfile, mc)
end

c2line = @__LINE__
method_c2(x::Int32, args...) = true
method_c2(x::Int32, y::Float64, args...) = true
method_c2(x::Int32, y::Float64) = true
method_c2(x::Int32, y::Int32, z::Int32) = true
method_c2(x::T, y::T, z::T) where {T<:Real} = true

let s
    Base.show_method_candidates(buf, Base.MethodError(method_c2, (1., 1., 2)))
    s = String(take!(buf))
    @test occursin("\n\nClosest candidates are:\n  ", s)
    @test occursin("\n  method_c2(!Matched::Int32, ::Float64, ::Any...)$cmod$cfile$(c2line+2)\n  ", s)
    @test occursin("\n  method_c2(::T, ::T, !Matched::T) where T<:Real$cmod$cfile$(c2line+5)\n  ", s)
    @test occursin("\n  method_c2(!Matched::Int32, ::Any...)$cmod$cfile$(c2line+1)\n  ", s)
    @test occursin("\n  ...\n", s)
end

c3line = @__LINE__() + 1
method_c3(x::Float64, y::Float64) = true
Base.show_method_candidates(buf, Base.MethodError(method_c3,(1.,)))
@test occursin( "\n\nClosest candidates are:\n  method_c3(::Float64, !Matched::Float64)$cmod$cfile$c3line\n", String(take!(buf)))

# Test for the method error in issue #8651
c4line = @__LINE__
method_c4() = true
method_c4(x::AbstractString) = false
Base.show_method_candidates(buf, MethodError(method_c4,("",)))
@test occursin("\n\nClosest candidates are:\n  method_c4(::AbstractString)$cmod$cfile$(c4line+2)\n  method_c4()$cmod$cfile$(c4line+1)\n", String(take!(buf)))

c5line = @__LINE__() + 1
method_c5(::Type{Float64}) = true
Base.show_method_candidates(buf, MethodError(method_c5,(Float64,)))
@test occursin("\nClosest candidates are:\n  method_c5(::Type{Float64})$cmod$cfile$c5line", String(take!(buf)))

Base.show_method_candidates(buf, MethodError(method_c5,(Int32,)))
@test occursin("\nClosest candidates are:\n  method_c5(::Type{!Matched{Float64}})$cmod$cfile$c5line", String(take!(buf)))

module Issue41061
    struct InnerT{T,N} end
    export AliasT
    const AliasT{T} = InnerT{T,3}
    f_nested(x::Vector{Vector{Float64}}) = 1
    f_nt(x::@NamedTuple{a::Int64, b::String}) = 1
    f_nt_mismatched(x::@NamedTuple{a::Int64}) = 1
    f_nt_operator(x::@NamedTuple{var"+"::Int64}) = 1
    f_alias(x::AliasT{Int64}) = 1
    f_pair_str(x::Pair{Int64,Float64}, y::String) = 1
    struct ThreeParam{A,B,C} end
    f_three(::ThreeParam{Tuple{Float64}}) = 1
    f_tup_tv(x::Tuple{Int64, T, Float64}) where T<:Real = 1
    f_two_int(a::Int64, b::Int64) = 1
end
@testset "type diff highlighting (#41061)" begin
    buf41061 = IOBuffer()
    # Nested type mismatches highlight only the innermost differing subtree
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_nested, ([Int64[1,2,3]],)))
    @test occursin("::Vector{Vector{!Matched{Float64}}}", String(take!(buf41061)))
    # Color: gray inner match, red inner mismatch, gray inter-arg comma into a wholly-matched arg
    let io = IOContext(buf41061, :color => true)
        Base.show_method_candidates(io, MethodError(Issue41061.f_pair_str,
            (Pair{Int64,Int64}(1, 2), "A")))
        s = String(take!(buf41061))
        @test occursin("\e[90mInt64\e[39m\e[90m, \e[39m\e[91mFloat64\e[39m", s)
        @test occursin("\e[90m, \e[39m\e[90m::String\e[39m", s)
    end
    # NamedTuple with matching field names diffs per-field
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_nt, ((a=1.0, b=:x),)))
    @test occursin("::@NamedTuple{a::!Matched{Int64}, b::!Matched{String}}", String(take!(buf41061)))
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_nt_operator, ((var"+"=1.0,),)))
    @test occursin("::@NamedTuple{var\"+\"::!Matched{Int64}}", String(take!(buf41061)))
    # NamedTuples with mismatched field names fall back to whole-arg highlight
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_nt_mismatched, ((b=Int64(1),),)))
    @test occursin("!Matched::@NamedTuple{a::Int64}", String(take!(buf41061)))
    # Aliases in modules not visible from the IO context get qualified
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_alias, (Issue41061.InnerT{Float64,3}(),)))
    @test occursin("Issue41061.AliasT{!Matched{Int64}}", String(take!(buf41061)))
    # Entire signature wrong: leaf bail wraps the entire `::Type` in error_color
    let io = IOContext(buf41061, :color => true)
        called = Issue41061.ThreeParam{Tuple{Char}, Dict{Int64,Int64}, Dict{Int64,Int64}}()
        Base.show_method_candidates(io, MethodError(Issue41061.f_three, (called,)))
        s = String(take!(buf41061))
        @test occursin("\e[91m::", s)
        @test occursin("ThreeParam{Tuple{Float64}}\e[39m", s)
    end
    # mismatched concrete element and TypeVar element each highlighted independently
    Base.show_method_candidates(buf41061, MethodError(Issue41061.f_tup_tv, ((1.0, "x", 2.0),)))
    @test occursin("::Tuple{!Matched{Int64}, !Matched{T}, Float64}) where T<:Real", String(take!(buf41061)))
    # Trailing missing-arg comma renders gray, matching the main-loop separator
    let io = IOContext(buf41061, :color => true)
        Base.show_method_candidates(io, MethodError(Issue41061.f_two_int, (Int64(1),)))
        s = String(take!(buf41061))
        @test occursin("\e[90m::Int64\e[39m\e[90m, \e[39m\e[91m::Int64\e[39m", s)
    end
end

module CandidatesTypeVars
    f_eltype(x::Vector{T}, y::T, z::T) where {T} = 1
    # the intersection of these signatures with copies of themselves takes exponential time
    f_unions(x::Vector{NTuple{2,NTuple{2,Union{Nothing,T}}}}, y::T, z::Vector{T}) where {T} = 1
    f_lengths(x::Vector{NTuple{N,NTuple{M,Union{Nothing,T}}}}, y::T, z::Vector{T}) where {N,M,T} = 1
end
@testset "arguments after a mismatch in a signature with type variables" begin
    candidates(f, args...) = sprint(Base.show_method_candidates, MethodError(f, args))
    f_eltype = CandidatesTypeVars.f_eltype
    @test occursin("f_eltype(!Matched::Vector{T}, ::T, ::T) where T\n", candidates(f_eltype, 1, 2, "a"))
    @test occursin("f_eltype(::Vector{T}, ::T, !Matched::T) where T\n", candidates(f_eltype, [1], 2, "a"))
    @test occursin("f_eltype(::Vector{T}, !Matched::T, ::T) where T\n", candidates(f_eltype, [1], "a", 2))
    f_unions = CandidatesTypeVars.f_unions
    x = "f_unions(!Matched::Vector{Tuple{Tuple{Union{Nothing, T}, Union{Nothing, T}}, Tuple{Union{Nothing, T}, Union{Nothing, T}}}}, "
    @test occursin(x * "::T, ::Vector{T}) where T\n", candidates(f_unions, 1, 2, [2]))
    @test occursin(x * "::T, ::Vector{!Matched{T}}) where T\n", candidates(f_unions, 1, 2, ["a"]))
    f_lengths = CandidatesTypeVars.f_lengths
    x = "f_lengths(!Matched::Vector{NTuple{N, NTuple{M, Union{Nothing, T}}}}, "
    @test occursin(x * "::T, ::Vector{T}) where {N, M, T}\n", candidates(f_lengths, 1, 2, [2]))
end

mutable struct Test_type end
test_type = Test_type()
for f in [getindex, setindex!]
    Base.show_method_candidates(buf, MethodError(f,(test_type, 1,1)))
    @test String(take!(buf)) == ""
end

PR16155line = @__LINE__() + 1
mutable struct PR16155
    a::Int64
    b
end
PR16155line2 = @__LINE__() + 1
(::Type{T})(arg::Any) where {T<:PR16155} = "replace call-to-convert method from sysimg"

Base.show_method_candidates(buf, MethodError(PR16155,(1.0, 2.0, Int64(3))))
@test occursin("\nClosest candidates are:\n  $(curmod_prefix)PR16155(::Any, ::Any)$cmod$cfile$PR16155line\n  $(curmod_prefix)PR16155(!Matched::Int64, ::Any)$cmod$cfile$PR16155line\n  (::Type{T})(::Any) where T<:$(curmod_prefix)PR16155$cmod$cfile$PR16155line2", String(take!(buf)))

Base.show_method_candidates(buf, MethodError(PR16155,(Int64(3), 2.0, Int64(3))))
@test occursin("\nClosest candidates are:\n  $(curmod_prefix)PR16155(::Int64, ::Any)$cmod$cfile$PR16155line\n  $(curmod_prefix)PR16155(::Any, ::Any)$cmod$cfile$PR16155line\n  (::Type{T})(::Any) where T<:$(curmod_prefix)PR16155$cmod$cfile$PR16155line2", String(take!(buf)))

Base.show_method_candidates(buf, MethodError(Complex{T} where T<:Integer, (1.2,)))
@test startswith(String(take!(buf)), "\n\nClosest candidates are:\n  (::Type{T})(::T) where T<:Number")

c6line = @__LINE__
method_c6(; x=1) = x
method_c6(a; y=1) = y
m_error = try method_c6(y=1) catch e; e; end
showerror(buf, m_error)
error_out = String(take!(buf))
m_error = try method_c6(1, x=1) catch e; e; end
showerror(buf, m_error)
error_out1 = String(take!(buf))

c6mline = @__LINE__
module TestKWError
method_c6_in_module(; x=1) = x
method_c6_in_module(a; y=1) = y
end
m_error = try TestKWError.method_c6_in_module(y=1) catch e; e; end
showerror(buf, m_error)
error_out2 = String(take!(buf))
m_error = try TestKWError.method_c6_in_module(1, x=1) catch e; e; end
showerror(buf, m_error)
error_out3 = String(take!(buf))

@test occursin("method_c6(; x) got unsupported keyword argument \"y\"$cmod$cfile$(c6line + 1)", error_out)
@test occursin("method_c6(!Matched::Any; y)$cmod$cfile$(c6line + 2)", error_out)
@test occursin("method_c6(::Any; y) got unsupported keyword argument \"x\"$cmod$cfile$(c6line + 2)", error_out1)
c6mmod = "\n   @ $(Base.parentmodule_before_main(TestKWError))"
@test occursin("method_c6_in_module(; x) got unsupported keyword argument \"y\"$c6mmod$cfile$(c6mline + 2)", error_out2)
@test occursin("method_c6_in_module(!Matched::Any; y)$c6mmod$cfile$(c6mline + 3)", error_out2)
@test occursin("method_c6_in_module(::Any; y) got unsupported keyword argument \"x\"$c6mmod$cfile$(c6mline + 3)", error_out3)

c7line = @__LINE__() + 1
method_c7(a, b; kargs...) = a
Base.show_method_candidates(buf, MethodError(method_c7, (1, 1)), pairs((x = 1, y = 2)))
@test occursin("\nClosest candidates are:\n  method_c7(::Any, ::Any; kargs...)$cmod$cfile$c7line", String(take!(buf)))
c8line = @__LINE__() + 1
method_c8(a, b; y=1, w=1) = a
Base.show_method_candidates(buf, MethodError(method_c8, (1, 1)), pairs((x = 1, y = 2, z = 1, w = 1)))
@test occursin("\nClosest candidates are:\n  method_c8(::Any, ::Any; y, w) got unsupported keyword arguments \"x\", \"z\"$cmod$cfile$c8line", String(take!(buf)))

let no_kwsorter_match, e
    no_kwsorter_match() = 0
    no_kwsorter_match(a;y=1) = y
    e = try no_kwsorter_match(y=1) catch ex; ex; end
    @test occursin(Regex("no method matching.+\\(; y::$(Int)\\)"), sprint(showerror, e))
end

ac15639line = @__LINE__
addConstraint_15639(c::Int32) = c
addConstraint_15639(c::Int64; uncset=nothing) = addConstraint_15639(Int32(c), uncset=uncset)

Base.show_method_candidates(buf, MethodError(addConstraint_15639, (Int32(1),)), pairs((uncset = nothing,)))
@test occursin("\nClosest candidates are:\n  addConstraint_15639(::Int32) got unsupported keyword argument \"uncset\"$cmod$cfile$(ac15639line + 1)\n  addConstraint_15639(!Matched::Int64; uncset)$cmod$cfile$(ac15639line + 2)", String(take!(buf)))

# Busted Vararg method definitions
bad_vararg_decl(x::Int, y::Vararg) = 1   # don't do this, instead use (x::Int, y...)
Base.show_method_candidates(buf, try bad_vararg_decl("hello", 3) catch e e end)
@test occursin("bad_vararg_decl(!Matched::$Int, ::Any...)", String(take!(buf)))

macro except_str(expr, err_type)
    source_info = __source__
    errmsg = "expected failure, but no exception thrown for $expr"
    return quote
        let err = nothing
            try
                $(esc(expr))
            catch err
            end
            err === nothing && error($errmsg)
            @testset let expr=$(repr(expr))
                $(Expr(:macrocall, Symbol("@test"), source_info, :(typeof(err) === $(esc(err_type)))))
            end
            buf = IOBuffer()
            showerror(buf, err)
            String(take!(buf))
        end
    end
end

macro except_strbt(expr, err_type)
    source_info = __source__
    errmsg = "expected failure, but no exception thrown for $expr"
    return quote
        let err = nothing
            try
                $(esc(expr))
            catch err
            end
            err === nothing && error($errmsg)
            @testset let expr=$(repr(expr))
                $(Expr(:macrocall, Symbol("@test"), source_info, :(typeof(err) === $(esc(err_type)))))
            end
            buf = IOBuffer()
            showerror(buf, err, catch_backtrace())
            String(take!(buf))
        end
    end
end

macro except_stackframe(expr, err_type)
    source_info = __source__
    errmsg = "expected failure, but no exception thrown for $expr"
    return quote
       let err = nothing
           local st
           try
               $(esc(expr))
           catch err
               st = stacktrace(catch_backtrace())
           end
           err === nothing && error($errmsg)
           @testset let expr=$(repr(expr))
               $(Expr(:macrocall, Symbol("@test"), source_info, :(typeof(err) === $(esc(err_type)))))
           end
           replace(sprint(show, st[1]), r"(:\d+):\d+$" => s"\1")
       end
    end
end

# Pull Request 11007
abstract type InvokeType11007 end
abstract type MethodType11007 <: InvokeType11007 end
mutable struct InstanceType11007 <: MethodType11007
end
let
    f11007(::MethodType11007) = nothing
    err_str = @except_str(invoke(f11007, Tuple{InvokeType11007},
                                 InstanceType11007()), MethodError)
    @test !occursin("::$(curmod_prefix)InstanceType11007", err_str)
    @test occursin("::$(curmod_prefix)InvokeType11007", err_str)
end

module __tmp_replutil

using Test
import ..@except_str
global +
+() = nothing
err_str = @except_str 1 + 2 MethodError
@test occursin("import Base.:+", err_str)

err_str = @except_str Float64[](1) MethodError
@test !occursin("import Base.Array", err_str)

global Array
Array() = 1
err_str = @except_str Array([1]) MethodError
@test occursin("import Base.Array", err_str)

end

let
    g11007(::AbstractVector) = nothing
    err_str = @except_str g11007([[1] [1]]) MethodError
    @test occursin("row vector", err_str)
    @test occursin("column vector", err_str)
end

struct TypeWithIntParam{T<:Integer, Vector{T}<:A<:AbstractArray{T}} end
struct Bounded  # not an AbstractArray
    bound::Int
end
Base.getindex(b::Bounded, i) = checkindex(Bool, 1:b.bound, i) || throw(BoundsError(b, i))
Base.summary(io::IO, b::Bounded) = print(io, "$(b.bound)-size Bounded")
let undefvar
    err_str = @except_strbt sqrt(-1) DomainError
    @test occursin("Try sqrt(Complex(x)).", err_str)
    err_str = @except_strbt 2^(1-2) DomainError
    @test occursin("Cannot raise an integer x to a negative power -1", err_str)
    err_str = @except_strbt (-1)^0.25 DomainError
    @test occursin("Exponentiation yielding a complex result requires a complex argument", err_str)
    A = zeros(10, 10)
    A[2,1] = 1
    A[1,2] = -1
    err_str = @except_strbt eigmax(A) DomainError
    @test occursin("DomainError with [0.0 -1.0 …", err_str)

    err_str = @except_str (1, 2, 3)[4] BoundsError
    @test err_str == "BoundsError: attempt to access Tuple{$Int, $Int, $Int} at index [4]"

    err_str = @except_str [5, 4, 3][-2, 1] BoundsError
    @test err_str == "BoundsError: attempt to access 3-element Vector{$Int} at index [-2, 1]"
    err_str = @except_str [5, 4, 3][1:5] BoundsError
    @test err_str == "BoundsError: attempt to access 3-element Vector{$Int} at index [1:5]"
    err_str = @except_str [5, 4, 3][trues(6,7)] BoundsError
    @test err_str == "BoundsError: attempt to access 3-element Vector{$Int} at index [6×7 BitMatrix]"

    err_str = @except_str Bounded(2)[3] BoundsError
    @test err_str == "BoundsError: attempt to access 2-size Bounded at index [3]"

    err_str = @except_str 0::Bool TypeError
    @test err_str == "TypeError: non-boolean ($Int) used in boolean context"
    kwbool(; flag::Bool) = flag
    err_str = @except_str kwbool(flag=0) TypeError
    @test err_str == "TypeError: in keyword argument flag, expected Bool, got a value of type $Int"
    err_str = @except_str 0::AbstractFloat TypeError
    @test err_str == "TypeError: in typeassert, expected AbstractFloat, got a value of type $Int"
    err_str = @except_str 0::7 TypeError
    @test err_str == "TypeError: in typeassert, expected Type, got a value of type $Int"
    err_str = @except_str "" <: AbstractString TypeError
    @test err_str == "TypeError: in <:, expected Type, got a value of type String"
    err_str = @except_str AbstractString <: "" TypeError
    @test err_str == "TypeError: in <:, expected Type, got a value of type String"
    # issue #39786
    invalid_param_str(T) = "TypeError: values of type $T are not valid as type parameters. " *
        "Valid type parameters are types, isbits values, symbols, modules, " *
        "and tuples of isbits values, symbols, or modules"
    err_str = @except_str Type{""} TypeError
    @test err_str == invalid_param_str("String")
    err_str = @except_str Ref{big(1)} TypeError
    @test err_str == invalid_param_str("BigInt")
    err_str = @except_str Val(big(1.0)) TypeError
    @test err_str == invalid_param_str("BigFloat")
    err_str = @except_str Val{(Int,)} TypeError
    @test err_str == invalid_param_str("Tuple{DataType}")
    err_str = @except_str TypeWithIntParam{Any} TypeError
    @test err_str == "TypeError: in TypeWithIntParam, in T, expected T<:Integer, got Type{Any}"
    err_str = @except_str TypeWithIntParam{Int64,Vector{Float64}} TypeError
    @test err_str == "TypeError: in TypeWithIntParam, in A, expected Vector{Int64}<:A<:(AbstractArray{Int64}), got Type{Vector{Float64}}"
    err_str = @except_str TypeWithIntParam{Int64}{Vector{Float64}} TypeError
    @test err_str == "TypeError: in TypeWithIntParam, in A, expected Vector{Int64}<:A<:(AbstractArray{Int64}), got Type{Vector{Float64}}"
    err_str = @except_str Type{Vararg} TypeError
    @test err_str == "TypeError: in Type, in parameter, expected Type, got Vararg"
    err_str = @except_str Ref{Vararg} TypeError
    @test err_str == "TypeError: in Type, in parameter, expected Type, got Vararg"

    err_str = @except_str mod(1,0) DivideError
    @test err_str == "DivideError: integer division error"
    err_str = @except_str Vector{Any}(undef, 1)[1] UndefRefError
    @test err_str == "UndefRefError: access to undefined reference"
    err_str = @except_str undefvar UndefVarError
    @test startswith(err_str, "UndefVarError: `undefvar` not defined in local scope")
    err_str = @except_str read(IOBuffer(), UInt8) EOFError
    @test err_str == "EOFError: read end of file"
    err_str = @except_str Dict()[:doesnotexist] KeyError
    @test err_str == "KeyError: key :doesnotexist not found"
    err_str = @except_str throw(InterruptException()) InterruptException
    @test err_str == "InterruptException:"
    err_str = @except_str throw(ArgumentError("not an error")) ArgumentError
    @test err_str == "ArgumentError: not an error"
    err_str = @except_str @assert(false) AssertionError
    @test err_str == "AssertionError: false"
end


# issue 11845
let buf = IOBuffer()
    showerror(buf, MethodError(convert, (3, 1.0)))
    showerror(buf, MethodError(convert, (Int, 1.0)))
    showerror(buf, MethodError(convert, Tuple{Type, Float64}))
    showerror(buf, MethodError(convert, Tuple{DataType, Float64}))
end

# Issue #14884
primitive type EightBitType 8 end
primitive type EightBitTypeT{T} 8 end
struct FunctionLike <: Function; end
let err_str,
    i = reinterpret(EightBitType, 0x54),
    j = reinterpret(EightBitTypeT{Int32}, 0x54)

    err_str = @except_str Bool() MethodError
    @test occursin("MethodError: no method matching Bool()", err_str)
    err_str = @except_str :a() MethodError
    @test occursin("MethodError: objects of type Symbol are not callable", err_str)
    err_str = @except_str missing(1) MethodError
    @test occursin("MethodError: objects of type Missing are not callable", err_str)
    err_str = @except_str EightBitType() MethodError
    @test occursin("MethodError: no method matching $(curmod_prefix)EightBitType()", err_str)
    err_str = @except_str i() MethodError
    @test occursin("MethodError: objects of type $(curmod_prefix)EightBitType are not callable", err_str)
    err_str = @except_str EightBitTypeT() MethodError
    @test occursin("MethodError: no method matching $(curmod_prefix)EightBitTypeT()", err_str)
    err_str = @except_str EightBitTypeT{Int32}() MethodError
    @test occursin("MethodError: no method matching $(curmod_prefix)EightBitTypeT{Int32}()", err_str)
    err_str = @except_str j() MethodError
    @test occursin("MethodError: objects of type $(curmod_prefix)EightBitTypeT{Int32} are not callable", err_str)
    err_str = @except_str FunctionLike()() MethodError
    @test occursin("MethodError: no method matching (::$(curmod_prefix)FunctionLike)()", err_str)
    err_str = @except_str [1,2](1) MethodError
    @test occursin("MethodError: objects of type Vector{$Int} are not callable.\n"*
        "In case you did not try calling it explicitly, check if a Vector{$Int}"*
        " has been passed as an argument to a method that expects a callable instead.\n"*
        "In case you're trying to index into the array, use square brackets [] instead of parentheses ().", err_str)
    # Issue 14940
    err_str = @except_str randn(1)() MethodError
    @test occursin("MethodError: objects of type Vector{Float64} are not callable", err_str)
end
@test repr("text/plain", FunctionLike()) == "(::$(curmod_prefix)FunctionLike) (generic function with 0 methods)"
@test occursin(r"^@doc \(macro with \d+ method[s]?\)$", repr("text/plain", getfield(Base, Symbol("@doc"))))

# Issue 16490: a keyword argument with the wrong type that is not found before the method body is called
module KwMismatch16490
    default(a, b; c::Float64 = a * b) = c
    later(x...; a = 1, b::Union{Nothing,Int} = "", kws...) = b
    struct Constructed
        Constructed(; x::AbstractString = nothing) = new()
    end
    struct Callable{T} end
    (::Callable{T})(x = 1; a::T = "") where {T} = a
    sparam_kw(; a::Vector{T}) where {T} = a
    sparam_pos(x::T; a::T = 1) where {T} = a
    sparam_both(; a::Vector{T} = [1], b::Vector{T} = [1.0]) where {T} = b
    sparam_bound(; a::T = 1, b::Vector{T} = [1.0]) where {T} = b
    typeval(; T::Type{<:Integer} = Float64) = T
    body(; a::Int) = no_such_method(a)
    no_such_method() = 1
end
@testset "keyword argument type mismatch in the method body's signature" begin
    M = KwMismatch16490
    msg(name, call, expected, got) =
        "MethodError: in keyword argument $name of $call, expected $expected, got $got\n" *
        "If the call did not pass `$name`, its default value has the wrong type."
    of_type(T) = "a value of type $T"

    err_str = @except_str M.default(5, 10) MethodError
    @test err_str == msg("c", "default(::$Int, ::$Int)", Float64, of_type(Int))
    # the caller's value is checked first
    err_str = @except_str M.default(5, 10, c=3) TypeError
    @test err_str == "TypeError: in keyword argument c, expected Float64, got a value of type $Int"
    err_str = @except_str M.later(1, 'a'; z=1) MethodError
    @test err_str == msg("b", "later(::$Int, ::Char)", Union{Nothing,Int}, of_type(String))
    err_str = @except_str M.Constructed() MethodError
    @test err_str == msg("x", "$M.Constructed()", AbstractString, of_type(Nothing))
    err_str = @except_str M.Callable{Int}()() MethodError
    @test err_str == msg("a", "(::$M.Callable{$Int})(::$Int)", Int, of_type(String))

    # static parameters
    err_str = @except_str M.sparam_kw(a=1) MethodError
    @test err_str == msg("a", "sparam_kw()", Vector, of_type(Int))
    err_str = @except_str M.sparam_pos(2.0) MethodError
    @test err_str == msg("a", "sparam_pos(::Float64)", Float64, of_type(Int))
    err_str = @except_str M.sparam_both() MethodError
    @test err_str == msg("b", "sparam_both()", Vector{Int}, of_type(Vector{Float64}))
    err_str = @except_str M.sparam_bound() MethodError
    @test err_str == msg("b", "sparam_bound()", "Vector consistent with the other arguments", of_type(Vector{Float64}))

    err_str = @except_str M.typeval() MethodError
    @test err_str == msg("T", "typeval()", Type{<:Integer}, "Type{Float64}")

    # other errors are not affected
    err_str = @except_str M.body(a=1) MethodError
    @test startswith(err_str, "MethodError: no method matching no_such_method(::$Int)\n")
end

# Issue 34636
let err_str
    err_str = @except_str 1 + rand(5) MethodError
    @test occursin("MethodError: no method matching +(::$Int, ::Vector{Float64})", err_str)
    @test occursin("For element-wise addition, use broadcasting with dot syntax: scalar .+ array", err_str)
    err_str = @except_str rand(5) - 1//3 MethodError
    @test occursin("MethodError: no method matching -(::Vector{Float64}, ::Rational{$Int})", err_str)
    @test occursin("For element-wise subtraction, use broadcasting with dot syntax: array .- scalar", err_str)
end

struct NoTransposeType39938 x::Int end
struct NoAdjointType39938 x::Int end

let err_str
    v = [NoTransposeType39938(1)]
    err_str = @except_str transpose(v)[1,1] MethodError
    @test occursin("MethodError: no method matching transpose(", err_str)
    @test occursin("transpose is a linear-algebra operation that applies recursively to elements.", err_str)
    @test occursin("To permute dimensions of an array, use permutedims.", err_str)
    v2 = [NoAdjointType39938(1)]
    err_str = @except_str adjoint(v2)[1,1] MethodError
    @test occursin("MethodError: no method matching adjoint(", err_str)
    @test occursin("adjoint is a linear-algebra operation that applies recursively to elements.", err_str)
    @test occursin("To permute dimensions of an array, use permutedims.", err_str)
end

import Core: String
method_defs_lineno = @__LINE__() + 1
String() = throw(ErrorException("1"))
(::String)() = throw(ErrorException("2"))
EightBitType() = throw(ErrorException("3"))
(::EightBitType)() = throw(ErrorException("4"))
EightBitTypeT() = throw(ErrorException("5"))
EightBitTypeT{T}() where {T} = throw(ErrorException("6"))
(::EightBitTypeT)() = throw(ErrorException("7"))
(::FunctionLike)() = throw(ErrorException("8"))

struct StructWithUnionAllMethodDefs{T}
end
(::Type{StructWithUnionAllMethodDefs{T} where T<:Integer})(x) = x

let err_str,
    i = reinterpret(EightBitType, 0x54),
    j = reinterpret(EightBitTypeT{Int32}, 0x54),
    sp = Base.source_path()
    sn = basename(sp)
    Base.stacktrace_contract_userdir() && (sp = Base.contractuser(sp))

    @test sprint(show, which(String, Tuple{})) ==
        "String() @ $curmod_str $sp:$(method_defs_lineno + 0)"
    @test sprint(show, which("a", Tuple{})) ==
        "(::String)() @ $curmod_str $sp:$(method_defs_lineno + 1)"
    @test sprint(show, which(EightBitType, Tuple{})) ==
        "$(curmod_prefix)EightBitType() @ $curmod_str $sp:$(method_defs_lineno + 2)"
    @test sprint(show, which(reinterpret(EightBitType, 0x54), Tuple{})) ==
        "(::$(curmod_prefix)EightBitType)() @ $curmod_str $sp:$(method_defs_lineno + 3)"
    @test sprint(show, which(EightBitTypeT, Tuple{})) ==
        "$(curmod_prefix)EightBitTypeT() @ $curmod_str $sp:$(method_defs_lineno + 4)"
    @test sprint(show, which(EightBitTypeT{Int32}, Tuple{})) ==
        "$(curmod_prefix)EightBitTypeT{T}() where T @ $curmod_str $sp:$(method_defs_lineno + 5)"
    @test sprint(show, which(reinterpret(EightBitTypeT{Int32}, 0x54), Tuple{})) ==
        "(::$(curmod_prefix)EightBitTypeT)() @ $curmod_str $sp:$(method_defs_lineno + 6)"
    @test startswith(sprint(show, which(Complex{Int}, Tuple{Int})),
                     "Complex{T}(")
    @test startswith(sprint(show, which(getfield(Base, Symbol("@doc")), Tuple{LineNumberNode, Module, Vararg{Any}})),
                     "var\"@doc\"(__source__::LineNumberNode, __module__::Module, x...) @ Core boot.jl:")
    @test startswith(sprint(show, which(FunctionLike(), Tuple{})),
                     "(::$(curmod_prefix)FunctionLike)() @ $curmod_str $sp:$(method_defs_lineno + 7)")
    @test startswith(sprint(show, which(StructWithUnionAllMethodDefs{<:Integer}, (Any,))),
                     "($(curmod_prefix)StructWithUnionAllMethodDefs{T} where T<:Integer)(x)")
    @test repr("text/plain", FunctionLike()) == "(::$(curmod_prefix)FunctionLike) (generic function with 1 method)"
    @test repr("text/plain", Core.getfield) == "getfield (built-in function)"

    err_str = @except_stackframe String() ErrorException
    @test err_str == "String() at $sn:$(method_defs_lineno + 0)"
    err_str = @except_stackframe "a"() ErrorException
    @test err_str == "(::String)() at $sn:$(method_defs_lineno + 1)"
    err_str = @except_stackframe EightBitType() ErrorException
    @test err_str == "$(curmod_prefix)EightBitType() at $sn:$(method_defs_lineno + 2)"
    err_str = @except_stackframe i() ErrorException
    @test err_str == "(::$(curmod_prefix)EightBitType)() at $sn:$(method_defs_lineno + 3)"
    err_str = @except_stackframe EightBitTypeT() ErrorException
    @test err_str == "$(curmod_prefix)EightBitTypeT() at $sn:$(method_defs_lineno + 4)"
    err_str = @except_stackframe EightBitTypeT{Int32}() ErrorException
    @test err_str == "$(curmod_prefix)EightBitTypeT{Int32}() at $sn:$(method_defs_lineno + 5)"
    err_str = @except_stackframe j() ErrorException
    @test err_str == "(::$(curmod_prefix)EightBitTypeT{Int32})() at $sn:$(method_defs_lineno + 6)"
    err_str = @except_stackframe FunctionLike()() ErrorException
    @test err_str == "(::$(curmod_prefix)FunctionLike)() at $sn:$(method_defs_lineno + 7)"
end

# In the signature of a default constructor, the `where` is around the type of the called object
struct WithDefaultConstructors{T<:Real,S<:AbstractVector{T}}
    x::S
end
struct WithUnionAllInSignature{T} end
(::Type{WithUnionAllInSignature{T}} where T)(x::Vector{T}) where T = x
let T = WithDefaultConstructors{Int,Vector{Int}},
    name = "$(curmod_prefix)WithDefaultConstructors{T, S}",
    wheres = " where {T<:Real, S<:AbstractVector{T}}"

    m = which(T, (Any,))
    @test m.sig isa DataType
    @test startswith(sprint(show, m), "$name(x)$wheres @ ")
    @test startswith(repr("text/html", m), "$name(x)<i> where {T")
    @test sprint(Base.show_tuple_as_call, m.name, m.sig) == "$name(::Any)$wheres"
    err_str = @except_str T() MethodError
    @test occursin("Closest candidates are:\n  $name(!Matched::Any)$wheres\n", err_str)

    # here the two `T` are different variables, so both `where`s are needed
    U = WithUnionAllInSignature{Int}
    name = "$(curmod_prefix)WithUnionAllInSignature{T}"
    @test startswith(sprint(show, which(U, (Vector{Int},))), "(::Type{$name} where T)(x::Vector{T}) where T @ ")
    err_str = @except_str U(1) MethodError
    @test occursin("\n  (::Type{$name} where T)(!Matched::Vector{T}) where T\n", err_str)
end

# Issue #20108
let err, buf = IOBuffer()
    try Array() catch err end
    Base.show_method_candidates(buf,err)
    @test isa(err, MethodError)
    @test occursin("Closest candidates are:", String(take!(buf)))
end

# @macroexpand tests
macro seven_dollar(ex)
    # simonbyrne example 18240
    isa(ex,Expr) && ex.head == :$ ? 7 : esc(ex)
end

let
    @test (@macroexpand @macroexpand x) == macroexpand(@__MODULE__, :(@macroexpand x))
    @test (@macroexpand  :(1+$y) ) == macroexpand(@__MODULE__, :( :(1+ $y) ))
    @test (@macroexpand @fastmath 1+2    ) == :(Base.FastMath.add_fast(1,2))
    @test (@macroexpand @fastmath +      ) == :(Base.FastMath.add_fast)
    @test (@macroexpand @fastmath min(1) ) == :(Base.FastMath.min_fast(1))
    let err = try; @macroexpand @doc "" f() = @x; catch ex; ex; end
        @test err == UndefVarError(Symbol("@x"), @__MODULE__)
    end
    @test (@macroexpand @seven_dollar $bar) == 7
    x = 2
    @test (@macroexpand @seven_dollar 1+$x) == :(1 + $(Expr(:$, :x)))
end

macro nest1(code)
    code
end

macro nest2(code)
    :(@nest1 $code)
end

macro nest2b(code)
    :(@nest1($code); @nest1($code))
end

@testset "@macroexpand1" begin
    M = @__MODULE__
    _macroexpand1(ex) = macroexpand(M, ex, recursive=false)
    ex = :(@nest1 42)
    @test _macroexpand1(ex) == macroexpand(M,ex)
    ex = :(@nest2 42)
    @test _macroexpand1(ex) != macroexpand(M,ex)
    @test _macroexpand1(_macroexpand1(ex)) == macroexpand(M,ex)
    ex = :(@nest2b 42)
    @test _macroexpand1(ex) != macroexpand(M,ex)
    @test _macroexpand1(_macroexpand1(ex)) == macroexpand(M, ex)
    @test (@macroexpand1 @nest2b 42) == _macroexpand1(:(@nest2b 42))
end

module TwoargMacroExpand
macro modulecontext(); return __module__; end
end
@test (@__MODULE__) == @macroexpand TwoargMacroExpand.@modulecontext
@test TwoargMacroExpand == @macroexpand TwoargMacroExpand @modulecontext
@test (@__MODULE__) == @macroexpand1 TwoargMacroExpand.@modulecontext
@test TwoargMacroExpand == @macroexpand1 TwoargMacroExpand @modulecontext

foo_9965(x::Float64; w=false) = x
foo_9965(x::Int) = 2x

@testset "closest candidates kwarg #9965" begin
    ex = try
        foo_9965(1, w=true)
    catch e
        e
    end
    @test typeof(ex) == MethodError
    io = IOBuffer()
    Base.show_method_candidates(io, ex, pairs((w = true,)))
    @test occursin("got unsupported keyword argument \"w\"", String(take!(io)))
end

@testset "MethodError with long types (#50803)" begin
    a = view(reinterpret(reshape, UInt8, PermutedDimsArray(rand(5, 7), (2, 1))), 2:3, 2:4, 1:4) # a mildly-complex type
    function f50803 end
    ex50803 = try
        f50803(a, a, a, a, a, a)
    catch e
        e
    end::MethodError
    tlf = Ref(false)
    str = sprint(Base.showerror, ex50803; context=(:displaysize=>(1000, 120), :stacktrace_types_limited=>tlf))
    @test tlf[]
    @test occursin("::SubArray{UInt8, 3, Base.ReinterpretArray{…}, Tuple{…}, false}", str)
    tlf[] = false
    str = sprint(Base.showerror, ex50803; context=(:displaysize=>(1000, 10000), :stacktrace_types_limited=>tlf))
    @test !tlf[]
    str = sprint(Base.showerror, ex50803; context=(:displaysize=>(1000, 120)))
    @test !occursin("SubArray{UInt8, 3, Base.ReinterpretArray{…}", str)
end

struct Foo52113{A,B} end
bar52113(::Foo52113{Tuple{Int}}) = 1
const Real52113 = Union{Bool,Int8,Int16,Int32,Int64,UInt8,UInt16,UInt32,UInt64,Float16,Float32,Float64}
baz52113(::Foo52113{<:Tuple{Vararg{Union{Char,Int}}}}, ::Any) = 1
baz52113(::Foo52113, ::Tuple{Real52113,Vararg{Real52113}}) = 2

@testset "MethodError with types longer than a line (#52113)" begin
    function limited_error(columns, f, args...)
        ex = try
            f(args...)
        catch e
            e
        end::MethodError
        tlf = Ref(false)
        str = sprint(Base.showerror, ex; context=(:displaysize=>(50, columns), :stacktrace_types_limited=>tlf))
        return str, tlf[]
    end
    x = Foo52113{Tuple{repeat([Char, Int], 15)...},Float64}()
    fixargs = "(::$Foo52113{<:$(Tuple{Vararg{Union{Char,Int}}})}, ::$(Tuple{Real52113,Vararg{Real52113}}))"
    # more than 120, but less than 500 characters
    for columns in (40, 80, 120)
        str, limited = limited_error(columns, bar52113, x)
        @test startswith(str, "MethodError: no method matching bar52113(::$(typeof(x)))\n")
        @test !limited
        str, limited = limited_error(columns, baz52113, x, (1, 2))
        @test startswith(str, "MethodError: baz52113(::$(typeof(x)), ::$(Tuple{Int,Int})) is ambiguous.\n")
        @test contains(split(str, "Possible fix, define\n")[2], fixargs)
        @test !limited
    end
    # more than 500 characters, or 5 lines of 100, but less than 5 lines of 250
    str, limited = limited_error(100, bar52113, x, x, x, x)
    @test startswith(str, "MethodError: no method matching bar52113($(join(fill("::$Foo52113{Tuple{…}, Float64}", 4), ", ")))\n")
    @test limited
    str, limited = limited_error(250, bar52113, x, x, x, x)
    @test startswith(str, "MethodError: no method matching bar52113($(join(fill("::$(typeof(x))", 4), ", ")))\n")
    @test !limited
end

# Issue #20556
import REPL
module EnclosingModule
    abstract type AbstractTypeNoConstructors end
end
let
    method_error = MethodError(EnclosingModule.AbstractTypeNoConstructors, (), Base.get_world_counter())

    # Test that it shows a special message when no constructors have been defined by the user.
    @test startswith(sprint(showerror, method_error),
        """MethodError: no constructors have been defined for $(EnclosingModule.AbstractTypeNoConstructors)
           The type `$(EnclosingModule.AbstractTypeNoConstructors)` exists, but no method is defined for this combination of argument types when trying to construct it.""")

    # Does it go back to previous behaviour when there *is* at least
    # one constructor defined?
    EnclosingModule.AbstractTypeNoConstructors(x, y) = x + y
    @test startswith(sprint(showerror, method_error),
        "MethodError: no method matching $(EnclosingModule.AbstractTypeNoConstructors)()")

    # Test that the 'default' sysimg.jl method is not displayed.
    @test !occursin("where T at sysimg.jl", sprint(showerror, method_error))

    # Test that tab-completion will not show the 'default' sysimg.jl method.
    completions = REPL.REPLCompletions.complete_methods(:(EnclosingModule.AbstractTypeNoConstructors()), @__MODULE__)
    @test !isempty(completions)
    for method_string in completions
        @test !startswith(REPL.REPLCompletions.completion_text(method_string), "(::Type{T})(arg) where T in Base at sysimg.jl")
    end
end

@testset "show for MethodError with world age issue" begin
    global f21006

    f21006() = nothing
    # Normal method error should not warn about world age.
    ex1 = try
        f21006(())
    catch e
        e
    end::MethodError
    str = sprint(Base.showerror, ex1)
    @test startswith(str, "MethodError: no method matching f21006(::Tuple{})")
    @test !occursin("The applicable method may be too new", str)

    # If newer applicable methods are available, world age should be mentioned.
    f21006(x) = x
    @test f21006(()) === ()
    str = sprint(Base.showerror, ex1)
    @test startswith(str, "MethodError: no method matching f21006(::Tuple{})")
    @test occursin("The applicable method may be too new: running in world age $(ex1.world)", str)

    # This method error should be thrown in a world new enough for `f21006(())`.
    # Also makes sure it's printed correctly.
    ex2 = try
        f21006((), ())
    catch e
        e
    end::MethodError
    str = sprint(Base.showerror, ex2)
    @test startswith(str, "MethodError: no method matching f21006(::Tuple{}, ::Tuple{})")
    @test !occursin("The applicable method may be too new", str)

    # If the method is available in the exception world or if the exception world is invalid,
    # don't warn about world age
    for ex3 in (MethodError(ex1.f, ex1.args, ex2.world),
                MethodError(ex1.f, ex1.args, typemax(UInt)))
        str = sprint(Base.showerror, ex3)
        @test startswith(str, "MethodError: no method matching f21006(::Tuple{})")
        @test !occursin("The applicable method may be too new", str)
    end

    str = sprint(Base.showerror, MethodError(+, (1.0, 2.0)))
    @test startswith(str, "MethodError: no method matching +(::Float64, ::Float64)")
    @test occursin("This error has been manually thrown, explicitly", str)

    str = sprint(Base.showerror, MethodError(+, (1.0, 2.0), Base.get_world_counter()))
    @test startswith(str, "MethodError: no method matching +(::Float64, ::Float64)")
    @test occursin("This error has been manually thrown, explicitly", str)

    str = sprint(Base.showerror, MethodError(Core.kwcall, ((; a=3.0), +, 1.0, 2.0)))
    @test startswith(str, "MethodError: no method matching +(::Float64, ::Float64; a::Float64)")
    @test occursin("This error has been manually thrown, explicitly", str)

    str = sprint(Base.showerror, MethodError(Core.kwcall, ((; a=3.0), +, 1.0, 2.0), Base.get_world_counter()))
    @test startswith(str, "MethodError: no method matching +(::Float64, ::Float64; a::Float64)")
    @test occursin("This method does not support all of the given keyword arguments", str)

    @test_throws "MethodError: no method matching kwcall()" Core.kwcall()
end

# Issue #50200
using Base.Experimental: @opaque
@testset "show for MethodError with world age issue (kwarg)" begin
    test_no_error(f) = @test f() === nothing
    function test_worldage_error(f)
        ex = try; f(); error("Should not have been reached") catch ex; ex; end
        strex = sprint(Base.showerror, ex)
        @test occursin("The applicable method may be too new", strex)
        @test !occursin("!Matched::", sprint(Base.showerror, strex))
    end

    global callback50200

    # First the no-kwargs version
    callback50200 = (args...)->nothing
    f = @opaque ()->callback50200()
    test_no_error(f)
    callback50200 = (args...)->nothing
    test_worldage_error(f)

    callback50200 = (args...; kwargs...)->nothing
    f = @opaque ()->callback50200(;a=1)
    test_no_error(f)
    callback50200 = (args...; kwargs...)->nothing
    test_worldage_error(f)
end

# suggest candidate methods on typename wrapper when parameterized call has no methods
struct ParametricOuterBareInner{T}
    x::T
    ParametricOuterBareInner(x) = ParametricOuterBareInner{typeof(x)}(x)
end
let err_str
    err_str = @except_str ParametricOuterBareInner{String}("abc") MethodError
    @test occursin(
        "Hint: constructors are defined for `$(curmod_prefix)ParametricOuterBareInner`, " *
            "but not for `$(curmod_prefix)ParametricOuterBareInner{String}`",
        err_str,
    )
    @test occursin("ParametricOuterBareInner(::Any)", err_str)
end

# also when only some or none of the parameters are given (#33539)
struct AllParametersInferred{T,S}
    a::S
    b::T
end
struct SomeParametersInferred{T,S} # `S` cannot be inferred, so only the inner constructor exists
    a::T
end
abstract type AbstractWithoutConstructors{T,S} end
struct SubtypeWithConstructors{T,S} <: AbstractWithoutConstructors{T,S}
    a::T
end
let err_str
    err_str = @except_str AllParametersInferred{Int}(1) MethodError
    @test occursin(
        "Hint: constructors are defined for `$(curmod_prefix)AllParametersInferred`, " *
            "but not for `$(curmod_prefix)AllParametersInferred{$Int}`:",
        err_str,
    )
    @test occursin("AllParametersInferred(::S, !Matched::T) where {T, S}", err_str)
    @test occursin(r"AllParametersInferred\{T, S\}.*\(::Any, !Matched::Any\)", err_str)

    # there are methods for the type itself, so show only those
    err_str = @except_str AllParametersInferred(1) MethodError
    @test occursin("Closest candidates are:\n  $(curmod_prefix)AllParametersInferred(::S, !Matched::T) where {T, S}", err_str)
    @test !occursin("AllParametersInferred{T, S}", err_str)

    err_str = @except_str SomeParametersInferred{Int}(1) MethodError
    @test occursin(
        "Hint: constructors are defined for `$(curmod_prefix)SomeParametersInferred`, " *
            "but not for `$(curmod_prefix)SomeParametersInferred{$Int}`:",
        err_str,
    )
    @test occursin(r"SomeParametersInferred\{T, S\}.*\(::Any\)", err_str)

    err_str = @except_str SomeParametersInferred(1) MethodError
    @test occursin(r"Closest candidates are:\n.*SomeParametersInferred\{T, S\}.*\(::Any\)", err_str)

    # constructors of subtypes are not candidates
    err_str = @except_str AbstractWithoutConstructors{Int}(1) MethodError
    @test !occursin("SubtypeWithConstructors", err_str)
end

# Custom hints
struct HasNoOne end
function recommend_oneunit(io, ex, arg_types, kwargs)
    if ex.f === Base.one && length(arg_types) == 1 && arg_types[1] === HasNoOne
        if isempty(kwargs)
            print(io, "\nHasNoOne does not support `one`; did you mean `oneunit`?")
        else
            print(io, "\n`one` doesn't take keyword arguments, that would be silly")
        end
    end
end
@test Base.Experimental.register_error_hint(recommend_oneunit, MethodError) === nothing
let err_str
    err_str = @except_str one(HasNoOne()) MethodError
    @test occursin(r"MethodError: no method matching one\(::.*HasNoOne\)", err_str)
    @test occursin("HasNoOne does not support `one`; did you mean `oneunit`?", err_str)
    err_str = @except_str one(HasNoOne(); value=2) MethodError
    @test occursin(Regex("MethodError: no method matching one\\(::.*HasNoOne; value::$(Int)\\)"), err_str)
    @test occursin("`one` doesn't take keyword arguments, that would be silly", err_str)
end
pop!(Base.Experimental._hint_handlers[Core.typename(MethodError)])  # order is undefined, don't copy this

function busted_hint(io, exc, notarg)  # wrong number of args
    print(io, "\nI don't have a hint for you, sorry")
end
@test Base.Experimental.register_error_hint(busted_hint, DomainError) === nothing
try
    sqrt(-2)
catch ex
    io = IOBuffer()
    @test_logs (:error, "Hint-handler busted_hint for DomainError in $(@__MODULE__) caused an error") showerror(io, ex)
end
pop!(Base.Experimental._hint_handlers[Core.typename(DomainError)])  # order is undefined, don't copy this

# a throwing hint handler is reported once, rather than re-run when the logged
# exception stack (which contains the hinted exception) is shown
struct HintRecursionException <: Exception end
Base.showerror(io::IO, ex::HintRecursionException) = Base.Experimental.show_error_hints(io, ex)
Base.Experimental.register_error_hint((io, exc) -> error("busted"), HintRecursionException)
try
    throw(HintRecursionException())
catch ex
    logbuf = IOBuffer()
    Base.CoreLogging.with_logger(Base.CoreLogging.ConsoleLogger(logbuf)) do
        showerror(IOBuffer(), ex)
    end
    @test count("caused an error", String(take!(logbuf))) == 1
end
pop!(Base.Experimental._hint_handlers[Core.typename(HintRecursionException)])

struct ANumber <: Number end
let err_str = @except_str ANumber()(3 + 4) MethodError
    @test occursin("objects of type $(curmod_prefix)ANumber are not callable", err_str)
    @test count(==("Maybe you forgot to use an operator such as *, ^, %, / etc. ?"), split(err_str, '\n')) == 1
    # issue 40478
    err_str = @except_str ANumber()(3 + 4) MethodError
    @test count(==("Maybe you forgot to use an operator such as *, ^, %, / etc. ?"), split(err_str, '\n')) == 1
end

let a = [1 2; 3 4];
    err_str = @except_str (a[1][2] = 5) MethodError
    @test occursin("\nAre you trying to index into an array? For multi-dimensional arrays, separate the indices with commas: ", err_str)
    @test occursin("a[1, 2]", err_str)
    @test occursin("rather than a[1][2]", err_str)
end

let d = Dict
    err_str = @except_str (d[1] = 5) MethodError
    @test occursin("\nYou attempted to index the type Dict, rather than an instance of the type. Make sure you create the type using its constructor: ", err_str)
    @test occursin("d = Dict([...])", err_str)
    @test occursin(" rather than d = Dict", err_str)
end

let s = Some("foo")
    err_str = @except_str (s[] = "bar") MethodError
    @test !occursin("You attempted to index the type String", err_str)
end

# Execute backtrace once before checking formatting, see #38858
backtrace()

# issue #28442
bt28442 = let
    f28442(c) = g28442(c + 1)
    g28442(c) = c > 10000 ? (return backtrace()) : f28442(c+1)
    f28442(1)
end
@testset "Long stacktrace printing" begin
    bt = bt28442
    io = IOBuffer()
    Base.show_backtrace(io, bt)
    output = split(String(take!(io)), '\n')
    length(output) >= 8 || println(output) # for better errors when this fails
    @test lstrip(output[3])[1] == '┌'
    @test lstrip(lstrip(output[3])[4:end])[1:3] == "[1]"
    @test occursin("g28442", output[3])
    @test lstrip(output[5])[1] == '├'
    @test lstrip(lstrip(output[5])[4:end])[1:3] == "[2]"
    @test occursin("f28442", output[5])
    @test occursin("repeated 5001 times", output[7])
    @test lstrip(output[8])[1:7] == "[10003]"
end

bt28442a = let
    f28442a(n) = n ≤ 0 ? (return backtrace()) : g28442a(n - 1)
    g28442a(n) = 80 > n > 20 ? h28442a(n - 1) : f28442a(n - 1)
    h28442a(n) = n % 10 == 0 ? g28442a(n - 1) : h28442a(n - 1)
    f28442a(100)
end
@testset "Long stacktrace printing - nested repeated single frame" begin
    bt = bt28442a
    io = IOBuffer()
    Base.show_backtrace(io, bt)
    output = split(String(take!(io)), '\n')
    length(output) >= 21 || println(output) # for better errors when this fails
    @test startswith(lstrip(output[3]), "┌ ")
    @test lstrip(lstrip(output[3])[4:end])[1:3] == "[1]"
    @test occursin("f28442a", output[3])
    @test startswith(lstrip(output[5]), "├ ")
    @test lstrip(lstrip(output[5])[4:end])[1:3] == "[2]"
    @test occursin("g28442a", output[5])

    @test startswith(lstrip(output[8]), "┌┌ ")
    @test occursin("h28442a", output[8])
    @test startswith(lstrip(output[11]), "├ ")
    @test occursin("g28442a", output[11])

    @test startswith(lstrip(output[14]), "┌ ")
    @test occursin("f28442a", output[14])
    @test startswith(lstrip(output[16]), "├ ")
    @test occursin("g28442a", output[16])

    @test occursin("f28442a", output[19])

    @test occursin("repeated 10 times", output[7])
    @test lstrip(lstrip(output[8])[7:end])[1:4] == "[21]"
    @test occursin("repeated 9 times", output[10])
    @test lstrip(lstrip(output[11])[4:end])[1:4] == "[30]"
    @test occursin("repeated 6 times", output[13])
    @test lstrip(lstrip(output[14])[4:end])[1:4] == "[81]"
    @test lstrip(lstrip(output[16])[4:end])[1:4] == "[82]"
    @test lstrip(output[19])[1:5] == "[101]"
    @test lstrip(output[21])[1:5] == "[102]"
end

bt28442b = let
    f28442b(n) = n ≤ 0 ? (return backtrace()) : g28442b(n - 1)
    g28442b(n) = 80 > n > 60 || 40 > n > 20 ? h28442b(n - 1) : f28442b(n - 1)
    h28442b(n) = g28442b(n - 1)
    f28442b(100)
end
@testset "Long stacktrace printing - nested cycles" begin
    bt = bt28442b
    io = IOBuffer()
    Base.show_backtrace(io, bt)
    output = split(String(take!(io)), '\n')
    length(output) >= 21 || println(output) # for better errors when this fails
    @test startswith(lstrip(output[3]), "┌┌ ")
    @test lstrip(lstrip(output[3])[7:end])[1:3] == "[1]"
    @test occursin("f28442b", output[3])
    @test startswith(lstrip(output[5]), "├├ ")
    @test lstrip(lstrip(output[5])[7:end])[1:3] == "[2]"
    @test occursin("g28442b", output[5])

    @test occursin("repeated 10 times", output[7])

    @test startswith(lstrip(output[8]), "├┌ ")
    @test occursin("h28442b", output[8])
    @test lstrip(lstrip(output[8])[7:end])[1:4] == "[21]"
    @test startswith(lstrip(output[10]), "├├ ")
    @test occursin("g28442b", output[10])
    @test lstrip(lstrip(output[10])[7:end])[1:4] == "[22]"
    @test occursin("repeated 10 times", output[12])

    # The outer cycle closes here, having stood for two turns of the two above
    @test occursin("repeated 2 times", output[13])

    @test startswith(lstrip(output[14]), "┌ ")
    @test occursin("f28442b", output[14])
    @test lstrip(lstrip(output[14])[4:end])[1:4] == "[81]"
    @test startswith(lstrip(output[16]), "├ ")
    @test occursin("g28442b", output[16])
    @test lstrip(lstrip(output[16])[4:end])[1:4] == "[82]"
    @test occursin("repeated 10 times", output[18])

    @test occursin("f28442b", output[19])
    @test lstrip(output[19])[1:5] == "[101]"
    @test lstrip(output[21])[1:5] == "[102]"
end

bt59999 = let
    f59999(c) = g59999(c + 1)
    g59999(c) = h59999(c + 1)
    h59999(c) = c > 10000 ? (return backtrace()) : f59999(c + 1)
    f59999(1)
end
@testset "Long stacktrace printing - cycle longer than two frames" begin
    bt = bt59999
    io = IOBuffer()
    Base.show_backtrace(io, bt)
    output = split(String(take!(io)), '\n')
    length(output) >= 9 || println(output) # for better errors when this fails

    # The bracket opens on the first frame of the repeating unit, not part way round it
    @test lstrip(output[3])[1] == '┌'
    @test lstrip(lstrip(output[3])[4:end])[1:3] == "[1]"
    @test occursin("h59999", output[3])
    @test lstrip(output[5])[1] == '├'
    @test occursin("g59999", output[5])
    @test lstrip(output[7])[1] == '├'
    @test occursin("f59999", output[7])
    @test occursin(r"repeated \d+ times", output[9])
end

@testset "Long stacktrace printing - cycle ending near the end of the trace" begin
    #= Built by hand so the number of frames after the cycle is exact: thirteen turns of a
    four-frame unit, then one frame. The bracket has to be closed within the trace. =#
    frame59999(name) = Base.StackTraces.StackFrame(Symbol(name), Symbol("demo.jl"), 1)
    trace = Any[[(frame59999("u$u"), 1) for _ ∈ 1:13 for u ∈ 1:4]...,
                (frame59999("tail"), 1)]
    @test length(trace) > Base.BIG_STACKTRACE_SIZE

    io = IOBuffer()
    Base.show_backtrace(io, trace)
    output = split(String(take!(io)), '\n')

    @test lstrip(output[3])[1] == '┌'
    @test lstrip(lstrip(output[3])[4:end])[1:3] == "[1]"
    @test occursin("u1", output[3])
    # The cycle is closed, and what follows it is numbered past all of its repetitions
    @test any(l -> occursin("repeated 13 times", l), output)
    @test any(l -> occursin("[53] tail", l), output)
end


@testset "Line number correction" begin
    getbt() = backtrace()
    bt = getbt()
    Base.update_stackframes_callback[] = function(list)
        modify((sf, n)) = sf.func === :getbt ? (StackTraces.StackFrame(sf.func, sf.file, sf.line+2, sf.linfo, sf.from_c, sf.inlined, sf.pointer), n) : (sf, n)
        map!(modify, list, list)
    end
    io = IOBuffer()
    Base.show_backtrace(io, bt)
    outputc = split(String(take!(io)), '\n')
    Base.update_stackframes_callback[] = identity
    Base.show_backtrace(io, bt)
    output0 = split(String(take!(io)), '\n')
    function getline(output)
        idx = findfirst(str->occursin("getbt", str), output)
        # (the location may end in a column: `file:line:col`)
        return parse(Int, match(r":(\d+)(?::\d+)?$", output[idx+1]).captures[1])
    end
    @test getline(outputc) == getline(output0) + 2
end

@testset "Location of stack frames of Base in another directory" begin
    # Ctrl-Q in the REPL opens the files that are listed in `last_shown_line_infos` (#25757)
    # The code of `@lock` calls `lock` itself, so that call is located in Base. An expression that
    # is given to the macro is located in the file with the macro call.
    code = """
        struct FailingLock end
        Base.lock(::FailingLock) = error()
        @lock FailingLock() nothing
        """
    frames = try
        include_string(Module(), code, "error.jl")
    catch
        stacktrace(catch_backtrace())[1:4]
    end
    @test [frame.func for frame in frames] == [:error, :lock, Symbol("macro expansion"), Symbol("top-level scope")]
    mktempdir() do dir
        cd(dir) do
            foreach(touch, ("error.jl", "lock.jl"))
            infos = Tuple{String,Int}[]
            Base.show_backtrace(IOContext(IOBuffer(), :last_shown_line_infos => infos), frames)
            files = first.(infos)
            @test basename.(files) == ["error.jl", "error.jl", "lock.jl", "error.jl"]
            @test all(file -> isabspath(file) && isfile(file), files[[1, 3]])
            # these frames are not from Base, although Base has a file with that name
            @test files[2] == files[4] == "error.jl"

            output = withenv("JULIA_STACKTRACE_EXPAND_BASEPATHS" => "true") do
                sprint(Base.show_backtrace, frames)
            end
            @test occursin(joinpath("base", "error.jl"), output)
        end
    end
end


# issue #30633
@test_throws ArgumentError("invalid index: \"foo\" of type String") [1]["foo"]
@test_throws ArgumentError("invalid index: nothing of type Nothing") [1][nothing]

# issue #53618, pr #55165
@testset "FieldErrorHints" begin
    struct FieldFoo
        a::Float32
        b::Int
    end
    Base.propertynames(foo::FieldFoo) = (:a, :x, :y)

    s = FieldFoo(1, 2)

    test = @test_throws FieldError s.c

    ex = test.value::FieldError

    # Check error message first
    errorMsg = sprint(Base.showerror, ex)
    @test occursin("FieldError: type", errorMsg)
    @test occursin("FieldFoo has no field `c`", errorMsg)
    @test occursin("available fields: `a`, `b`", errorMsg)
    @test occursin("Available properties: `x`, `y`", errorMsg)

    d = Dict(s => 1)

    for fld in fieldnames(Dict)
        ex = try
            getfield(d, fld)
        catch e
            print(e)
        end
        @test !(ex isa Type) || ex <: FieldError
    end
    test = @test_throws FieldError d.c

    ex = test.value::FieldError

    errorMsg = sprint(Base.showerror, ex)
    @test occursin("FieldError: type Dict has no field `c`", errorMsg)
    # Check hint message
    hintExpected = "Did you mean to access dict values using key: `:c` ? Consider using indexing syntax dict[:c]\n"
    @test occursin(hintExpected, errorMsg)

    # abstract types have no fields to list, and the hint handler must not throw
    ex = (@test_throws FieldError fieldtype(Integer, :a)).value::FieldError
    errorMsg = @test_logs sprint(Base.showerror, ex)
    @test errorMsg == "FieldError: type Integer has no field `a`"
end

module FieldErrorTest
struct Point end
p = Point()
end

@testset "FieldError with changing fields" begin
    # https://discourse.julialang.org/t/better-error-message-for-modified-structs-in-julia-1-12/129265
    err_str1 = @except_str FieldErrorTest.p.x FieldError
    @test occursin("FieldErrorTest.Point", err_str1)
    @eval FieldErrorTest struct Point{T}
        x::T
        y::T
    end
    err_str2 = @except_str FieldErrorTest.p.x FieldError
    @test occursin("@world", err_str2)
    @test occursin("FieldErrorTest.Point", err_str2)
end

# UndefVar error hints
module A53000
    export f
    f() = 0.0
end

module C_outer_53000
    import ..A53000: f
    public f

    module C_inner_53000
    import ..C_outer_53000: f
    export f
    end
end

module D_53000
    public f
    f() = 1.0
end

# `g` is a constant with more than one source here (#60102)
module E_53000
    module Def
        export g
        g() = 0.0
    end
    module Alias
        import ..Def
        export g
        const g = Def.g
    end
    using .Def, .Alias
    export g
end

C_inner_53000 = "I'm a decoy with the same name as C_inner_53000!"

Base.Experimental.register_error_hint(Base.UndefVarError_hint, UndefVarError)

@testset "undefvar error hints" begin
    old_modules_order = Base.loaded_modules_order
    append!(Base.loaded_modules_order, [A53000, C_outer_53000, C_outer_53000.C_inner_53000, D_53000])
    test = @test_throws UndefVarError f
    ex = test.value::UndefVarError
    errormsg = sprint(Base.showerror, ex)
    mod = @__MODULE__
    @test occursin("Hint: a global variable of this name also exists in $mod.A53000.", errormsg)
    @test occursin("Hint: a global variable of this name also exists in $mod.D_53000.", errormsg)
    @test occursin("- Also declared public in $mod.C_outer_53000", errormsg)
    @test occursin("- Also exported by $mod.C_outer_53000.C_inner_53000 (loaded but not imported in Main).", errormsg)
    @test sprint(Base._UndefVarError_warnfor, [E_53000], :g) == "\nHint: a global variable of this name also exists in $mod.E_53000."
    copy!(Base.loaded_modules_order, old_modules_order)
end
@testset " test the functionality of `UndefVarError_hint` against import clashes" begin
    @eval module X
        module A
        export x
        x = 1
        end # A

        module B
        export x
        x = 2
        end # B

        using .A, .B

    end # X

    expected_message = string("\nHint: It looks like two or more modules export different ",
                              "bindings with this name, resulting in ambiguity. Try explicitly ",
                              "importing it from a particular module, or qualifying the name ",
                              "with the module it should come from.")
    @test_throws expected_message X.x
end

redirect_stdio(stderr=devnull) do
    @eval module ImportedUndef
        using Base: imported_undefined_binding_60227
    end
end
@test_throws "Suggestion: this global was imported from `Base.imported_undefined_binding_60227` but not assigned a value." Core.eval(ImportedUndef, :imported_undefined_binding_60227)

# Names that are exported under a new name do not exist in the module that defines them
module RenamedExportHint
    module Impl
        export slow
        fast() = 1
        slow() = 2
        global variable = 3
    end
    module Tools
        using ..Impl: fast as quick, fast as slow, variable as setting
        export quick, slow, setting
    end
    module Umbrella
        using ..Tools
        export quick, setting
    end
    module OtherTools
        using ..Impl: slow as quick
        public quick
    end
end

@testset "UndefVarError hint for names that are exported under a new name" begin
    (; Impl, Tools, Umbrella, OtherTools) = RenamedExportHint
    hints(modules, var) = Set(split(sprint(Base._UndefVarError_warnfor, modules, var), "\nHint: ")[2:end])
    exists_in(modules...) = Set("a global variable of this name also exists in $m." for m in modules)
    # `Impl.quick` and `Impl.setting` do not exist
    for var in (:quick, :setting)
        @test hints([Tools], var) == exists_in(Tools)
        @test hints([Umbrella], var) == exists_in(Umbrella)
        @test hints([Tools, Umbrella], var) == exists_in(Tools, Umbrella)
    end
    # `Impl.slow` exists, but is another function than `Tools.slow`
    @test hints([Tools], :slow) == exists_in(Tools)
    @test hints([Impl, Tools], :slow) == exists_in(Impl, Tools)
    # `Tools.quick` and `OtherTools.quick` are different functions from the same module
    @test hints([Tools, OtherTools], :quick) == exists_in(Tools, OtherTools)
end

# Module for UndefVarError world age testing
module TestWorldAgeUndef end

@testset "UndefVarError world age hint" begin
    ex = try
        TestWorldAgeUndef.newvar
    catch e
        e
    end
    @test ex isa UndefVarError

    Core.eval(TestWorldAgeUndef, :(newvar = 42))

    err_str = sprint(Base.showerror, ex)
    @test occursin("The binding may be too new: running in world age", err_str)
    @test occursin("while current world is", err_str)
end

# test showing MethodError with type argument
struct NoMethodsDefinedHere; end
let buf = IOBuffer()
    Base.show_method_candidates(buf, Base.MethodError(sin, Tuple{NoMethodsDefinedHere}))
    @test length(take!(buf)) !== 0
end

# pr #32814
let t1 = @async(error(1)),
    t2 = @async(wait(t1))
    local e
    try
        wait(t2)
    catch e_
        e = e_
    end
    buf = IOBuffer()
    showerror(buf, e)
    s = String(take!(buf))
    @test length(findall("Stacktrace:", s)) == 2
    @test occursin("[1] error(s::Int", s)
end

module TestMethodShadow
    struct Foo; x; end
    +(a::Foo, b::Foo) = Foo(a.x + b.x)
    ==(a::Foo, b::Foo) = Foo(a.x == b.x)
    div(a::Foo, b::Foo) = Foo(div(a.x, b.x))
end
for (func,str) in ((TestMethodShadow.:+,":+"), (TestMethodShadow.:(==),":(==)"), (TestMethodShadow.:div,"div"))
    ex = try
        foo = TestMethodShadow.Foo(3)
        func(foo,foo)
    catch e
       e
    end::MethodError
    @test occursin("You may have intended to import Base.$str", sprint(Base.showerror, ex))
end

# Test hint for functions in modules of argument types (issue #58682)
module TestModuleHint
    struct Bar end
    length(x::Bar) = 42
end
let ex = try
        # Call Base.length on TestModuleHint.Bar - should suggest importing TestModuleHint.length
        length(TestModuleHint.Bar())
    catch e
        e
    end::MethodError
    @test occursin("may have intended to extend", sprint(Base.showerror, ex))
end

module TestShadowedTypeHintA
    struct Foo end
    f(::Foo) = 1
    g(::Foo, ::Int) = 1
    diag(::Foo, x::T, y::T) where T = 1
end
module TestShadowedTypeHintB
    struct Foo end
end
module TestShadowRedefA
    module Sub
        struct X end
    end
    f(::Sub.X) = 1
    module Sub
        struct X end
    end
end
module TestShadowRedefB
    struct Y; x; end
    g(::Y) = 1
    struct Y end
end
module TestShadowRedefC
    module Sub
        struct X end
    end
    const x = Sub.X()
    module Sub
        struct X end
    end
    f(::Sub.X) = 1
end
module TestShadowRedefD
    struct Z end
    const z1 = Z()
    const world1 = Base.get_world_counter()
    struct Z; a; end
    g2(::Z) = 1
    struct Z; a; b; end
    g3(::Z) = 1
end
# a module that its name doesn't refer to, though nothing was redefined
const TestShadowUnbound = Module(:TestShadowSandbox)
Core.eval(TestShadowUnbound, :(struct Foo end))
Core.eval(TestShadowUnbound, :(f(::Foo) = 1))
@testset "shadowed-type hint #41084" begin
    ex = try TestShadowedTypeHintA.f(TestShadowedTypeHintB.Foo()) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("You may have intended `", s)
    @test occursin("TestShadowedTypeHintA.Foo", s)
    @test occursin("TestShadowedTypeHintB.Foo", s)

    ex = try sin("a") catch e; e end
    @test !occursin("You may have intended", sprint(Base.showerror, ex))

    ex = try TestShadowedTypeHintA.g(TestShadowedTypeHintB.Foo(), "not an int") catch e; e end
    @test !occursin("You may have intended", sprint(Base.showerror, ex))

    ex = try TestShadowedTypeHintA.diag(TestShadowedTypeHintB.Foo(), 1, "x") catch e; e end
    @test !occursin("You may have intended", sprint(Base.showerror, ex))

    ex = try TestShadowRedefA.f(TestShadowRedefA.Sub.X()) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("appears to have been redefined, and methods refer to the older definition.", s)
    @test !occursin("rather than", s)

    ex = try TestShadowRedefB.g(TestShadowRedefB.Y()) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("appears to have been redefined, and methods refer to the older definition.", s)
    @test !occursin("rather than", s)

    # the argument has the older type
    ex = try TestShadowRedefC.f(TestShadowRedefC.x) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("Sub.X` appears to have been redefined, and an argument is an instance of the older definition.", s)
    @test !occursin("methods refer to", s)

    ex = try TestShadowRedefD.g3(TestShadowRedefD.z1) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("Z` appears to have been redefined, and an argument is an instance of the older definition.", s)
    # also if the error is shown in a world where that type was current
    s = Base.invoke_in_world(TestShadowRedefD.world1, sprint, Base.showerror, ex)
    @test occursin("an argument is an instance of the older definition.", s)

    # neither type is current
    ex = try TestShadowRedefD.g2(TestShadowRedefD.z1) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("Z` appears to have been redefined, and methods and an argument refer to different definitions.", s)

    # nothing was redefined
    ex = try TestShadowUnbound.f(TestShadowedTypeHintB.Foo()) catch e; e end
    s = sprint(Base.showerror, ex)
    @test occursin("You may have intended `Main.TestShadowSandbox.Foo` rather than", s)
    @test !occursin("redefined", s)
end

# Test that implementation detail of include() is hidden from the user by default
let bt = try
        @noinline include("testhelpers/include_error.jl")
    catch
        catch_backtrace()
    end
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin(" include(", bt_str)
    @test !occursin(" _include(", bt_str)
end

# Test that the code loading machinery is collapsed to the frame that entered it
@testset "loading frames" begin
    frame(func, file, line=1) = Base.StackTraces.StackFrame(Symbol(func), Symbol(file), line)
    process(funcfiles) = Base.process_backtrace(Base.StackFrame[frame(f, fi) for (f, fi) in funcfiles])
    funcs(trace) = [String(f.func) for (f, n) in trace]

    # `using Foo` where the package cannot be found
    @test funcs(process([("macro expansion", "loading.jl"), ("macro expansion", "lock.jl"),
                         ("__require", "loading.jl"), ("require", "loading.jl"),
                         ("eval_import_path", "module.jl"), ("_eval_using", "module.jl"),
                         ("top-level scope", "none")])) == ["require", "top-level scope"]

    # the same with the frames of a real error
    for ex in (:(using NotAPackage52988), :(import NotAPackage52988: a))
        bt = try
            Core.eval(Main, ex)
        catch
            catch_backtrace()
        end
        @test funcs(Base.process_backtrace(stacktrace(bt)))[1:2] == ["require", "top-level scope"]
    end

    # user code that errors while the package is being loaded must be kept
    @test funcs(process([("inner", "BadPkg.jl"), ("top-level scope", "BadPkg.jl"),
                         ("include", "Base.jl"), ("__require_prelocked", "loading.jl"),
                         ("_require_prelocked", "loading.jl"), ("require", "loading.jl"),
                         ("_eval_using", "module.jl"), ("top-level scope", "none")])) ==
          ["inner", "top-level scope", "require", "top-level scope"]

    # precompilation worker processes have no `require` frame, and the long
    # `include_package_for_output` signature is not what we want to show
    @test funcs(process([("inner", "BadPkg.jl"), ("top-level scope", "BadPkg.jl"),
                         ("include", "Base.jl"), ("include_package_for_output", "loading.jl"),
                         ("top-level scope", "stdin")])) ==
          ["inner", "top-level scope", "include", "top-level scope"]

    # runs without a loading entry point are left alone
    @test funcs(process([("f", "user.jl"), ("invoke_in_world", "essentials.jl"),
                         ("g", "user.jl")])) == ["f", "invoke_in_world", "g"]
    @test funcs(process([("f", "user.jl"), ("include", "Base.jl"),
                         ("top-level scope", "script.jl")])) ==
          ["f", "include", "top-level scope"]

    # opt out
    withenv("JULIA_STACKTRACE_FULL_LOADING" => "true") do
        @test length(process([("macro expansion", "loading.jl"), ("__require", "loading.jl"),
                              ("require", "loading.jl"), ("top-level scope", "none")])) == 4
    end
end

# Test backtrace printing
module B
    module C
        @noinline f(x; y=2.0) = error()
    end
    module D
        import ..C: f
        g() = f(2.0; y=3.0)
    end
end

@testset "backtrace" begin
    bt = try
        B.D.g()
    catch
        catch_backtrace()
    end
    bt_str = sprint(Base.show_backtrace, bt)
    m = @__MODULE__
    @test contains(bt_str, "f(x::Float64; y::Float64)")
    @test contains(bt_str, "@ $m.B.C")
    @test contains(bt_str, "@ $m.B.D")
end
# 1d/2d error shouldn't appear in unsupported keywords arg #36325
let err = nothing
    try
        identity([1 1]; bad_kwards = :julia)
    catch err
        err_str = sprint(showerror, err)
        @test !occursin("2d", err_str)
    end
end

# expands inline, without the `do`-block forms of `mktemp`/`redirect_stderr`: a
# StackOverflowError is only reliably catchable from the interpreted top-level
# `@testset` body, not from within a compiled closure
macro capture_stack_overflow(ex)
    return quote
        local path, warning_output = mktemp()
        local prev_stderr = stderr
        redirect_stderr(warning_output)
        local bt = try
            $(esc(ex))
        catch
            catch_backtrace()
        finally
            redirect_stderr(prev_stderr)
            close(warning_output)
        end
        local warning = read(path, String)
        rm(path)
        bt, warning
    end
end

# issue #37587
# TODO: enable on more platforms
if (Sys.isapple() || Sys.islinux()) && Sys.ARCH === :x86_64
    single_repeater() = single_repeater()
    pair_repeater_a() = pair_repeater_b()
    pair_repeater_b() = pair_repeater_a()

    @testset "repeated stack frames" begin
        let (bt, warning) = @capture_stack_overflow(single_repeater())
            @test occursin("Warning: detected a stack overflow", warning)
            bt_str = sprint(Base.show_backtrace, bt)
            @test occursin(r"repeated \d+ times", bt_str)
        end

        let (bt, warning) = @capture_stack_overflow(pair_repeater_a())
            @test occursin("Warning: detected a stack overflow", warning)
            bt_str = sprint(Base.show_backtrace, bt)
            @test occursin(r"repeated \d+ times", bt_str)
        end
    end
end

@testset "ScheduledAfterSyncException" begin
    t = :DummyTask
    msg = sprint(showerror, Base.ScheduledAfterSyncException(Any[t]))
    @test occursin(":DummyTask is registered after the end of a `@sync` block", msg)
    msg = sprint(showerror, Base.ScheduledAfterSyncException(Any[t, t]))
    @test occursin(
        ":DummyTask and one more Symbol are registered after the end of a `@sync` block",
        msg,
    )
    msg = sprint(showerror, Base.ScheduledAfterSyncException(Any[t, t, t]))
    @test occursin(
        ":DummyTask and 2 more objects are registered after the end of a `@sync` block",
        msg,
    )
end

@testset "error message hints relative modules #40959" begin
    m = Module()
    expr = :(module Foo
        module Bar
        end

        using Bar
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test contains(err_str, "maybe you meant `import/using .Bar`")
    end

    m = Module()
    expr = :(module Foo
        Bar = 3

        using Bar
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test !contains(err_str, "maybe you meant `import/using .Bar`")
    end

    m = Module()
    expr = :(module Foo
        using Bar
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test !contains(err_str, "maybe you meant `import/using .Bar`")
    end

    m = Module()
    expr = :(module Foo
        module Bar end
        module Buzz
            using Bar
        end
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test contains(err_str, "maybe you meant `import/using ..Bar`")
    end

    m = Module()
    expr = :(module Foo
        Bar = 3
        module Buzz
            using Bar
        end
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test !contains(err_str, "maybe you meant `import/using ..Bar`")
    end

    m = Module()
    expr = :(module Foo
        module Bar end
        module Buzz
            module Bar end
            using Bar
        end
    end)
    try
        Base.eval(m, expr)
    catch err
        err_str = sprint(showerror, err)
        @test contains(err_str, "maybe you meant `import/using .Bar`")
    end
end

for (expr, errmsg) in
    [
        (:(struct Foo <: 0x01 end),       "supertype must be a type, got a value of type `UInt8`"),
        (:(struct Foo <: Float64 end), "can only subtype abstract types"),
        (:(struct Foo <: Dict end), "can only subtype abstract types"),
        (:(struct Foo <: Foo end),     "a type cannot subtype itself"),
        (:(struct Foo <: Tuple{Float64} end), "cannot subtype a tuple type"),
        (:(struct Foo <: (Tuple{T} where T) end), "cannot subtype a tuple type"),
        (:(struct Foo <: NamedTuple{(:a,), Tuple{Int64}} end), "cannot subtype a named tuple type"),
        (:(struct Foo <: NamedTuple end), "cannot subtype a named tuple type"),
        (:(struct Foo <: Type{Float64} end), "cannot add subtypes to Type"),
        (:(struct Foo <: Type{Float64} end), "cannot add subtypes to Type"),
        (:(struct Foo <: typeof(Core.apply_type) end), "cannot add subtypes to Core.Builtin"),
        (:(struct Foo <: AbstractArray end), "supertype `AbstractArray{T, N}` has unbound type parameters"),
        (:(struct Foo{T} <: AbstractArray{T} end), "supertype `AbstractArray{T, N}` has unbound type parameters"),
        (:(struct Foo <: (AbstractArray{T, N} where T <: Integer where N) end), "supertype `AbstractArray{T<:Integer, N}` has unbound type parameters"),
        (:(struct Foo <: Union{Int, Float64} end), "cannot subtype a Union type"),
    ]
    err = try @eval $expr
    catch e
        e
    end
    @test contains(sprint(showerror, err), errmsg)
end

let err_str
    err_str = @except_str "a" + "b" MethodError
    @test occursin("String concatenation is performed with *", err_str)
end

# https://github.com/JuliaLang/julia/issues/57613
let err_str
    err_str = @except_str replace!("abc", "a" => "1") MethodError
    @test occursin("`String`s cannot be modified with `replace!`", err_str)
    err_str = @except_str replace!(uppercase, "abc") MethodError
    @test occursin("`String`s cannot be modified with `replace!`", err_str)
    err_str = @except_str replace!((1, 2), 1 => 0) MethodError
    @test !occursin("cannot be modified with `replace!`", err_str)
end

# https://github.com/JuliaLang/julia/issues/55745
let err_str
    err_str = @except_str +() MethodError
    @test !occursin("String concatenation is performed with *", err_str)
end

struct MissingLength; end
struct MissingSize; end
Base.IteratorSize(::Type{MissingSize}) = Base.HasShape{2}()
Base.iterate(::MissingLength) = nothing
Base.iterate(::MissingSize) = nothing

let err_str
    expected = "Finding the minimum of an iterable is performed with `minimum`."
    err_str = @except_str min([1,2,3]) MethodError
    @test occursin(expected, err_str)
    err_str = @except_str min((i for i in 1:3)) MethodError
    @test occursin(expected, err_str)
    expected = "Finding the maximum of an iterable is performed with `maximum`."
    err_str = @except_str max([1,2,3]) MethodError
    @test occursin(expected, err_str)

    expected = "You may need to implement the `length` method or define `IteratorSize` for this type to be `SizeUnknown`."
    err_str = @except_str length(MissingLength()) MethodError
    @test occursin(expected, err_str)
    err_str = @except_str collect(MissingLength()) MethodError
    @test occursin(expected, err_str)
    expected = "You may need to implement the `length` and `size` methods for `IteratorSize` `HasShape`."
    err_str = @except_str size(MissingSize()) MethodError
    @test occursin(expected, err_str)
    err_str = @except_str collect(MissingSize()) MethodError
    @test occursin(expected, err_str)
end

@testset "unused argument names" begin
    g(::Int) = backtrace()
    bt = g(1)
    @test !contains(sprint(Base.show_backtrace, bt), "#unused#")
end

# issue #49002
let buf = IOBuffer()
    Base.show_method_candidates(buf, Base.MethodError(typeof, (17,)), pairs((foo = :bar,)))
    @test isempty(take!(buf))
    Base.show_method_candidates(buf, Base.MethodError(isa, ()), pairs((a = 5,)))
    @test isempty(take!(buf))
end

f_internal_wrap(g, a; kw...) = error();
@inline f_internal_wrap(a; kw...) = f_internal_wrap(identity, a; kw...);
let bt
    @test try
        f_internal_wrap(1)
        false
    catch
        bt = catch_backtrace()
        true
    end
    @test !occursin("#f_internal_wrap#", sprint(Base.show_backtrace, bt))
end

g_collapse_pos(x, y=1.0, z=2.0) = error()
let bt
    @test try
        g_collapse_pos(1.0)
        false
    catch
        bt = catch_backtrace()
        true
    end
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin("g_collapse_pos(x::Float64, y::Float64, z::Float64)", bt_str)
    @test !occursin("g_collapse_pos(x::Float64)", bt_str)
end

g_collapse_kw(x; y=2.0) = error()
let bt
    @test try
        g_collapse_kw(1.0)
        false
    catch
        bt = catch_backtrace()
        true
    end
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin("g_collapse_kw(x::Float64; y::Float64)", bt_str)
    @test !occursin("g_collapse_kw(x::Float64)", bt_str)
end

g_collapse_pos_kw(x, y=1.0; z=2.0) = error()
let bt
    @test try
        g_collapse_pos_kw(1.0)
        false
    catch
        bt = catch_backtrace()
        true
    end
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin("g_collapse_pos_kw(x::Float64, y::Float64; z::Float64)", bt_str)
    @test !occursin("g_collapse_pos_kw(x::Float64, y::Float64)", bt_str)
    @test !occursin("g_collapse_pos_kw(x::Float64)", bt_str)
end

simplify_kwargs_type(pos; kws...) = (pos, sum(kws))
let bt
    res = try
        simplify_kwargs_type(0; kw1=1.0, kw2="2.0")
        false
    catch
        bt = catch_backtrace()
        true
    end
    @test res
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin("simplify_kwargs_type(pos::$Int; kws::@Kwargs{kw1::Float64, kw2::String})", bt_str)
end

# the internal `Core.kwcall` sorter frame is hidden in favor of the demangled keyword method
@noinline kwsorter_outer(; s = 4) = kwsorter_inner(s)
@noinline kwsorter_inner(s) = error()
@testset "kwcall frames" begin
    # the trace also runs through the keyword calls of whatever invoked this test, so
    # identify only the sorter frame belonging to `kwsorter_outer`
    function iskwsorterframe(frame, @nospecialize(f))
        code = frame.linfo isa Core.CodeInstance ? frame.linfo.def : frame.linfo
        if code isa Core.MethodInstance
            def = code.def
            return def isa Method && def.name !== :kwcall &&
                   def.sig <: Tuple{typeof(Core.kwcall),NamedTuple,typeof(f),Vararg}
        end
        return frame.func === :kwcall
    end
    bt = try
        kwsorter_outer(s = 3)
        nothing
    catch
        catch_backtrace()
    end
    @test bt !== nothing
    st = stacktrace(bt)
    # the raw trace contains the keyword sorter frame ...
    @test count(frame -> iskwsorterframe(frame, kwsorter_outer), st) == 1
    # ... which `process_backtrace` drops
    @test !any(((frame, _),) -> iskwsorterframe(frame, kwsorter_outer), Base.process_backtrace(st))
    # leaving the demangled keyword method as the only frame for `kwsorter_outer`
    bt_str = sprint(Base.show_backtrace, bt)
    @test occursin("kwsorter_outer(; s::$Int)", bt_str)
    @test !occursin("kwcall", bt_str)
    @test count(l -> occursin(r"\] kwsorter_outer\(", l), split(bt_str, '\n')) == 1

    # Depending on the debug info available, the sorter frame carries a `MethodInstance`, a
    # `CodeInstance`, or no code at all, so check every spelling rather than just the one
    # this platform happens to produce.
    ikwframe = findfirst(frame -> iskwsorterframe(frame, kwsorter_outer), st)
    kwframe, bodyframe = st[ikwframe], st[ikwframe-1]
    mi = kwframe.linfo isa Core.CodeInstance ? kwframe.linfo.def : kwframe.linfo
    @test mi isa Core.MethodInstance
    userframe = Base.StackTraces.StackFrame(:f, Symbol("user.jl"), 1)
    kept(frames...) = [f.func for (f, _) in Base.process_backtrace(Base.StackFrame[frames..., userframe])]
    @testset "linfo::$(nameof(typeof(linfo)))" for linfo in Any[mi, mi.cache]
        # recognized by its signature, whichever way the code is attached
        frame = Base.StackTraces.StackFrame(kwframe.func, kwframe.file, kwframe.line,
                                            linfo, false, false, 0)
        @test kept(bodyframe, frame) == [bodyframe.func, :f]
    end
    # with no code attached at all, the frame is recognized by name instead
    @test kept(Base.StackTraces.StackFrame(:kwcall, Symbol("none"), 1)) == [:f]
end

# If the keyword sorter throws, or a default value that it evaluates, then its frame is the
# only one for the called function. It is shown as a call of that function (#48670, #53963).
kwsorter_default(; a = kwsorter_inner(1), b::Int = 2) = a
kwsorter_undef(x::T; a, b = 1) where {T} = a
kwsorter_optional(x,
                  y = 1;
                  a = kwsorter_inner(1),
                  b = 2) = error()
kwsorter_nested(; a = kwsorter_outer(s = 3), b = 2) = a
Base.@kwdef struct KwsorterKwdef
    a::Int = kwsorter_inner(1)
    b::Int = 2
end
(::KwsorterKwdef)(; a = kwsorter_inner(1), b = 2) = a
@testset "kwcall frames without a frame for the body" begin
    function frames_of(f)
        bt = try
            f()
            return nothing
        catch
            catch_backtrace()
        end
        str = sprint(Base.show_backtrace, bt)
        @test !occursin("kwcall", str)
        return [m[1] for m in eachmatch(r"\] (.*kwsorter.*)"i, str)]
    end
    inner = "kwsorter_inner(s::$Int)"
    @test frames_of(() -> kwsorter_default(b = 1)) == [inner, "kwsorter_default(; b::$Int)"]
    @test frames_of(() -> kwsorter_default(a = 1, b = "")) == # TypeError
        ["kwsorter_default(; a::$Int, b::String)"]
    @test frames_of(() -> kwsorter_undef('x'; b = 1)) == ["kwsorter_undef(x::Char; b::$Int)"]
    # `invokelatest` has a `kwcall` method, but no frame of its own without keywords
    @test frames_of(() -> invokelatest(kwsorter_default; b = 1)) ==
        [inner, "kwsorter_default(; b::$Int)"]
    # there is one sorter for each number of positional arguments
    @test frames_of(() -> kwsorter_optional('x'; b = 1)) ==
        [inner, "kwsorter_optional(x::Char, y::$Int; b::$Int)"]
    @test frames_of(() -> kwsorter_optional('x'; a = 1)) ==
        ["kwsorter_optional(x::Char, y::$Int; a::$Int, b::$Int)"]
    # the body that ran is that of another function
    @test frames_of(() -> kwsorter_nested(b = 1)) ==
        [inner, "kwsorter_outer(; s::$Int)", "kwsorter_nested(; b::$Int)"]
    # with "macro expansion" frames
    @test frames_of(() -> KwsorterKwdef(b = 1)) == [inner, "$KwsorterKwdef(; b::$Int)"]
    @test frames_of(() -> KwsorterKwdef(a = 1, b = "")) ==
        ["$KwsorterKwdef(a::$Int, b::String)", "$KwsorterKwdef(; a::$Int, b::String)"]
    @test frames_of(() -> KwsorterKwdef(1, 2)(b = 1)) == [inner, "(::$KwsorterKwdef)(; b::$Int)"]
    # no method accepts the keywords, so none was called
    @test !any(startswith("kwsorter"), frames_of(() -> kwsorter_default(a = 1, c = 1)))
    # without the types of a call, the names of the keywords are not known
    m = which(Core.kwcall, Tuple{@NamedTuple{b::Int}, typeof(kwsorter_undef), Char})
    frame = Base.StackTraces.StackFrame(m.name, m.file, m.line, m, false, false, 0)
    @test sprint(Base.StackTraces.show_spec_linfo, frame; context = :backtrace => true) ==
        "kwsorter_undef(x::T; kws...) where T"
end

# Test Base.print_with_compare in convert MethodErrors
struct TypeCompareError{A,B} <: Exception end
let e = @test_throws MethodError convert(TypeCompareError{Float64,1}, TypeCompareError{Float64,2}())
    str = sprint(Base.showerror, e.value)
    @test  occursin("TypeCompareError{Float64,2}", str)
    @test  occursin("TypeCompareError{Float64,1}", str)
    @test !occursin("TypeCompareError{Float64{},2}", str) # No {...} for types without params
end
# The two types are on lines of their own only if they are similar enough to compare
let convert_error(T, x) = sprint(showerror, @test_throws(MethodError, convert(T, x)).value),
    one_line = r"^MethodError: Cannot `convert` an object of type \S.* to an object of type \S",
    own_lines = r"^MethodError: Cannot `convert` an object of type \n  \S.* to an object of type \n  \S"
    @test occursin(one_line, convert_error(Int, "a"))
    @test occursin(one_line, convert_error(Int, Int))
    @test occursin(one_line, convert_error(Int, Vector))
    @test occursin(one_line, convert_error(Int, Union{Int,String}))
    @test occursin(one_line, convert_error(Vector{Int}, Vector{Int}))
    @test occursin(one_line, convert_error(Type{Int}, 1))
    @test occursin(own_lines, convert_error(Type{Int}, Float64))
    @test occursin(own_lines, convert_error(TypeCompareError{Float64,1}, TypeCompareError{Float64,2}()))
    @test occursin(own_lines, convert_error(Union{Int,String}, 1.0im))
end

# Types that differ only in the type of an integer parameter must not look the same (#57189)
f57189(::Array{Int8,Int16(2)}, ::Val{(Int16(7),)}) = 1
let e = @test_throws MethodError f57189(zeros(Int8, 1, 1), Val((7,)))
    str = sprint(Base.showerror, e.value)
    @test occursin("no method matching f57189(::Matrix{Int8}, ::Val{(7,)})", str)
    @test occursin("f57189(!Matched::Array{Int8, Int16(2)}, ::Val{!Matched{(Int16(7),)}})", str)
end
let e = @test_throws MethodError convert(TypeCompareError{:a,Int16(1)}, TypeCompareError{:a,1}())
    str = sprint(Base.showerror, e.value)
    @test occursin("TypeCompareError{:a,1}", str)
    @test occursin("TypeCompareError{:a,Int16(1)}", str)
end

@testset "InexactError for Inf16 should print '16' (#51087)" begin
    @test sprint(showerror, InexactError(:UInt128, UInt128, Inf16)) == "InexactError: UInt128(Inf16)"

    for IntType in [Int8, Int16, Int32, Int64, Int128, UInt8, UInt16, UInt32, UInt64, UInt128]
        IntStr = string(IntType)
        for InfVal in Any[Inf, Inf16, Inf32, Inf64]
            InfStr = repr(InfVal)
            e = @test_throws InexactError IntType(InfVal)
            str = sprint(Base.showerror, e.value)
            @test occursin("InexactError: $IntStr($InfStr)", str)
        end
    end
end

# error message hint from PR #22647
@test_throws "Many shells" cd("~")
@test occursin("Many shells", sprint(showerror, Base.IOError("~", Base.UV_ENOENT)))
# the same for a `SystemError` (#54068)
@test_throws "Many shells" open("~")
@test_throws "Many shells" read(joinpath("~", "nofile"))
@test !occursin("Many shells", sprint(showerror, SystemError("~", Libc.EACCES)))
@test !occursin("Many shells", sprint(showerror, SystemError("nofile", Libc.ENOENT)))
@test_throws "Many shells" cd(joinpath("~", "nofile"))
@test_throws "Many shells" cd(abspath("~", "nofile"))
@test_throws "Many shells" run(Cmd([joinpath("~", "nofile")]))
# but not for a `~` elsewhere in a path, which `expanduser` leaves alone
for name in ("RUNNER~1", "file.txt~", "a ~ b", joinpath("nodir", "~lock"))
    err = @test_throws Base.IOError cd(name)
    @test err.value.code == Base.UV_ENOENT
    @test !occursin("Many shells", sprint(showerror, err.value))
end
let err = @test_throws Base.IOError run(`nosuchprogram 'HEAD~1'`)
    @test !occursin("Many shells", sprint(showerror, err.value))
end

# issue #47559"
@test_throws("MethodError: no method matching invoke Returns(::Any, ::Val{N}) where N",
             invoke(Returns, Tuple{Any,Val{N}} where N, 1, Val(1)))

# `invoke` with a `Vararg` in the signature
f36932(xs::Int...) = 1
for (types, sig) in ((Tuple, "...)"),
                     (Tuple{Vararg{Real}}, "::Vararg{Real})"),
                     (Tuple{Int, Vararg{String}}, "::$Int, ::Vararg{String})"),
                     (Tuple{Int, Vararg{T}} where T, "::$Int, ::Vararg{T}) where T"))
    @test_throws "MethodError: no method matching invoke f36932($sig\n" invoke(f36932, types, 1)
    # without an error from the code that shows the candidates
    @test_logs (@test_throws "\nClosest candidates are:\n  f36932(" invoke(f36932, types, 1))
end
@test_logs (@test_throws "MethodError: no method matching invoke +(::Vararg{String})\n" invoke(+, Tuple{Vararg{String}}))

f33793(x::Float32, y::Float32) = 1
@test_throws "\nClosest candidates are:\n  f33793(!Matched::Float32, !Matched::Float32)\n" f33793(Float64(0.0), Float64(0.0))

# https://github.com/JuliaLang/julia/issues/56325
let err_str
    f56325 = x->x+1
    err_str = @except_str f56325(1,2) MethodError
    @test occursin("The anonymous function", err_str)
end

# Macro calls and signatures are shown without the arguments that macro expansion adds (issue #26676)
module Issue26676
    using Base: MacroContext, Syntax
    macro old(x) end
    macro va(x::Symbol, ys::Symbol...) end
    macro var"a b"() end
    # methods of both kinds, and one that macro expansion cannot call
    var"@new"(__context__::MacroContext, x::Syntax) = x
    macro new() end
    var"@new"(x::String) = x
end
let M = Issue26676, line = LineNumberNode(1),
    syntax = Base.Syntax(:value, nothing, 1, line, Base.SyntaxContext(M, (1, 14)))
    @test_throws(["MethodError: no method matching @old()\n", "\n  @old(!Matched::Any)\n"],
                 macroexpand(M, :(@old)))
    @test_throws(["MethodError: no method matching @old(::$Int, ::Symbol)\n", "\n  @old(::Any)\n"],
                 macroexpand(M, :(@old 1 x)))
    @test_throws(["MethodError: no method matching @va(::Symbol, ::Symbol, ::$Int)\n",
                  "\n  @va(::Symbol, !Matched::Symbol...)\n"],
                 macroexpand(M, :(@va x y 1)))
    @test_throws(["MethodError: no method matching @var\"a b\"(::Symbol)\n", "\n  @var\"a b\"()\n"],
                 macroexpand(M, :(@var"a b" x)))
    @test_throws(["MethodError: no method matching @new(::Base.Syntax, ::Base.Syntax)\n",
                  "\n  @new(::Base.Syntax)\n", "\n  @new()\n", "\n  var\"@new\"(!Matched::String)\n"],
                 M.var"@new"(Base.MacroContext(syntax), syntax, syntax))
    # macro expansion that passes the location and module does not look for the other kind
    @test_throws(["MethodError: no method matching @new(::$Int)\n", "\n  @new()\n",
                  "\n  var\"@new\"(!Matched::Base.MacroContext, !Matched::Base.Syntax)\n"],
                 M.var"@new"(line, M, 1))
    # other calls show all arguments
    @test_throws(["MethodError: no method matching var\"@old\"(::$Int)\n",
                  "\n  var\"@old\"(!Matched::LineNumberNode, !Matched::Module, !Matched::Any)\n"],
                 M.var"@old"(1))
    @test_throws(["MethodError: no method matching invoke var\"@old\"(::LineNumberNode, ::Module)\n",
                  "\n  var\"@old\"(::LineNumberNode, ::Module, !Matched::Any)\n"],
                 invoke(M.var"@old", Tuple{LineNumberNode, Module}, line, M))
end

# Test that error hints catch abstract exception supertypes (issue #58367)

module Hinterland

abstract type AbstractHintableException <: Exception end
struct ConcreteHintableException <: AbstractHintableException end
gonnathrow() = throw(ConcreteHintableException())

function Base.showerror(io::IO, exc::ConcreteHintableException)
    print(io, "This is my exception")
    Base.Experimental.show_error_hints(io, exc)
end

function __init__()
    Base.Experimental.register_error_hint(ConcreteHintableException) do io, exc
        print(io, "\nThis hint caught my concrete exception type")
    end
    Base.Experimental.register_error_hint(AbstractHintableException) do io, exc
        print(io, "\nThis other hint caught my abstract exception supertype")
    end
end

end

@testset "Hints for abstract exception supertypes" begin
    exc = try
        Hinterland.gonnathrow()
    catch e
        e
    end
    exc_print = sprint(Base.showerror, exc)
    @test occursin("This hint caught my concrete exception type", exc_print)
    @test occursin("This other hint caught my abstract exception supertype", exc_print)
end

@testset "MemoryRef BoundsError summary" begin
    mem = Memory{Int}(undef, 10)
    ref = memoryref(mem, 9)
    err_str = @except_str memoryref(ref, 3) BoundsError
    @test occursin("MemoryRef", err_str)
    @test occursin("2-element", err_str)
    @test occursin(" at index [3]", err_str)

    ref2 = memoryref(mem, 10)
    err_str2 = @except_str memoryref(ref2, 2) BoundsError
    @test occursin("MemoryRef", err_str2)
    @test occursin("1-element", err_str2)

    memA = AtomicMemory{Int}(undef, 4)
    refA = memoryref(memA, 4)
    err_strA = @except_str memoryref(refA, 2) BoundsError
    @test occursin("AtomicMemoryRef", err_strA)
    @test occursin("1-element", err_strA)
end

# issue #4507
@testset "apply_type TypeError hint for non-parameterizable types" begin
    for expr in (:(Int{1}), :(Int{}), :(BitVector{1}), :(BitVector{}))
        @test_throws TypeError eval(expr)
    end
    @test occursin("Hint: `Int64` takes no type parameters", sprint(showerror, try Int64{1} catch e; e end))
    @test occursin("Hint: `Int64` takes no type parameters", sprint(showerror, try Int64{} catch e; e end))
    @test occursin("Hint: `BitVector` takes no type parameters", sprint(showerror, try BitVector{1} catch e; e end))
    @test !occursin("Hint:", sprint(showerror, try Core.apply_type(5, 2) catch e; e end))
    @test !occursin("Hint:", sprint(showerror, try Union{Int64,Float64}{Int64} catch e; e end))
    @test !occursin("Hint:", sprint(showerror, try typeassert(Int64, UnionAll) catch e; e end))
    @test_throws ErrorException("too many parameters for type `Array`: expected 2, got 4") Array{1,2,3,4}
    @test_throws ErrorException("too many parameters for type `BitArray`: expected 1, got 2") BitArray{1,2}
end

# issue #53060
@testset "TypeError hint for `<:` with a type variable" begin
    err_str(ex) = try Core.eval(Module(), ex); "" catch e; sprint(showerror, e) end
    hint(T) = "Hint: `$T` is a type variable. To constrain it, write the bound where it is introduced"
    for ex in (:(abstract type Foo{T} <: AbstractVector{T<:Integer} end),
               :(struct Foo{T} <: AbstractVector{T<:Integer} end),
               :(struct Foo{T}; x::Vector{T<:Integer}; end),
               :(abstract type Foo{T} <: AbstractVector{Integer<:T<:Real} end),
               :(abstract type Foo{T} <: AbstractVector{T>:Integer} end),
               :(Vector{T<:Integer} where T),
               :(f(::Vector{T<:Integer}) where {T} = 1))
        @test startswith(err_str(ex), "TypeError: in <:, expected Type, got a value of type TypeVar\n" * hint(:T))
    end
    @test occursin(hint(:N), err_str(:(abstract type Foo{T,N} <: AbstractArray{T,N<:Integer} end)))
    # the syntax that the hint suggests
    @test isempty(err_str(:(abstract type Foo{T<:Integer} <: AbstractVector{T} end)))
    @test isempty(err_str(:(Vector{T} where T<:Integer)))
    # other uses of `<:` with something that is not a type, and other functions
    @test !occursin("Hint:", err_str(:(1 <: Integer)))
    @test !occursin("Hint:", err_str(:(typeassert($(TypeVar(:T)), Type))))
end

@testset "showerror_nostdio prints the message literally" begin
    code = """Base.showerror_nostdio(ErrorException("boom"), "100%% full")"""
    err = IOBuffer()
    run(pipeline(`$(Base.julia_cmd()) --startup-file=no -e $code`; stderr=err))
    @test occursin("100%% full:", String(take!(err)))
end
