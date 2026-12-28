# This file is a part of Julia. License is MIT: https://julialang.org/license

# Tests for /base/stacktraces.jl

using Serialization, Base.StackTraces

let
    @noinline child() = stacktrace()
    @noinline parent() = child()
    @noinline grandparent() = parent()
    line_numbers = @__LINE__() .- [3, 2, 1]
    stack = grandparent()

    # Basic tests.
    @assert length(stack) >= 3 "Compiler has unexpectedly inlined functions"

    @test [:child, :parent, :grandparent] == [f.func for f in stack[1:3]]
    for (line, frame) in zip(line_numbers, stack[1:3])
        @test [Symbol(@__FILE__), line] == [frame.file, frame.line]
    end
    @test [false, false, false] == [f.from_c for f in stack[1:3]]

    # Test remove_frames!
    stack = StackTraces.remove_frames!(grandparent(), :parent)
    @test stack[1] == StackFrame(:grandparent, @__FILE__, line_numbers[3])

    stack = StackTraces.remove_frames!(grandparent(), [:child, :something_nonexistent])
    @test stack[1:2] == [
        StackFrame(:parent, @__FILE__, line_numbers[2]),
        StackFrame(:grandparent, @__FILE__, line_numbers[3])
    ]

    b = PipeBuffer()
    frame = stack[1]
    serialize(b, frame)
    frame2 = deserialize(b)
    @test frame !== frame2
    @test frame == frame2
    @test frame.linfo !== nothing
    @test frame2.linfo === nothing
end

# Test from_c
let (default, with_c, without_c) = (stacktrace(), stacktrace(true), stacktrace(false))
    @test default == without_c
    @test length(with_c) > length(without_c)
    @test !isempty(filter(frame -> frame.from_c, with_c))
    @test isempty(filter(frame -> frame.from_c, without_c))
end

@test StackTraces.lookup(C_NULL) == [StackTraces.UNKNOWN] == StackTraces.lookup(C_NULL + 1) == StackTraces.lookup(C_NULL - 1)

let ct = current_task()
    # After a task switch, there should be nothing in catch_backtrace
    yieldto(@task yieldto(ct))
    @test catch_backtrace() == StackFrame[]

    @noinline bad_function() = throw(UndefVarError(:nonexistent))
    @noinline function try_stacktrace()
        try
            bad_function()
        catch
            return stacktrace()
        end
    end
    @noinline function try_catch()
        try
            bad_function()
        catch
            return stacktrace(catch_backtrace())
        end
    end
    line_numbers = @__LINE__() .- [15, 10, 5]

    # Test try...catch with stacktrace
    @test try_stacktrace()[1] == StackFrame(:try_stacktrace, @__FILE__, line_numbers[2])

    # Test try...catch with catch_backtrace
    @test try_catch()[1:2] == [
        StackFrame(:bad_function, @__FILE__, line_numbers[1]),
        StackFrame(:try_catch, @__FILE__, line_numbers[3])
    ]
end

module inlined_test
using Test
@inline g(x) = (x == 3 && throw("a"); x)
@inline h(x) = (x == 3 && g(x); x)
f(x) = (y = h(x); y)
trace = (try; f(3); catch; stacktrace(catch_backtrace()); end)[1:3]
can_inline = Bool(Base.JLOptions().can_inline)
for (frame, func, inlined) in zip(trace, [g,h,f], (can_inline, can_inline, false))
    @test frame.func === typeof(func).name.singletonname
    @test frame.linfo.def.module === which(func, (Any,)).module
    @test frame.linfo.def === which(func, (Any,))
    @test frame.linfo.specTypes === Tuple{typeof(func), Int}
    @test frame.file === Symbol(@__FILE__)
    @test !frame.from_c
    @test frame.inlined === inlined
end
end

let src = Meta.lower(Main, quote let x = 1 end end).args[1]::Core.CodeInfo
    li = ccall(:jl_method_instance_for_thunk, Ref{Core.MethodInstance}, (Any, Any), src, @__MODULE__)
    sf = StackFrame(:a, :b, 3, li, false, false, 0)
    repr = string(sf)
    @test repr == "Toplevel MethodInstance thunk at b:3"
end
let li = only(methods(fieldtype)).unspecialized,
    sf = StackFrame(:a, :b, 3, li, false, false, 0),
    repr = string(sf)
    @test repr == "fieldtype(::Vararg{Any}) at b:3"
end

let ctestptr = cglobal((:ctest, "libccalltest")),
    ctest = StackTraces.lookup(ctestptr)

    @test length(ctest) == 1
    @test ctest[1].func === :ctest
    @test ctest[1].linfo === nothing
    @test ctest[1].from_c
    @test ctest[1].pointer === UInt64(ctestptr)
end

# issue #19655
let st = stacktrace(empty!(backtrace()))
    # not in a `catch`, so should return an empty StackTrace
    @test isempty(st)
    @test isa(st, StackTrace)
end

module StackTracesTestMod
    unfiltered_stacktrace() = stacktrace()
    filtered_stacktrace() = StackTraces.remove_frames!(stacktrace(), StackTracesTestMod)
end

# Test that `remove_frames!` can correctly remove frames from within the module
trace = StackTracesTestMod.unfiltered_stacktrace()
@test occursin("unfiltered_stacktrace", string(trace))

trace = StackTracesTestMod.filtered_stacktrace()
@test !occursin("filtered_stacktrace", string(trace))

let bt, topline = @__LINE__
try
    let x = 1
        y = 2x
        z = 2z-1
    end
catch
    bt = stacktrace(catch_backtrace())
end
@test bt[1].line == topline+4
end

# Accidental incorrect phi block computation in interpreter
global global_false_bool = false
let bt, topline = @__LINE__
    try
        let
            global read_write_global_bt_test, global_false_bool
            if global_false_bool
            end
            (read_write_global_bt_test, (read_write_global_bt_test=2;))
        end
    catch
        bt = stacktrace(catch_backtrace())
    end
    @test bt[1].line == topline+6
end

# issue #28990
let bt
try
    eval(Expr(:toplevel, LineNumberNode(42, :foo), :(error("blah"))))
catch
    bt = stacktrace(catch_backtrace())
end
@test bt[2].line == 42
@test bt[2].file === :foo
end

@noinline f33065(x; b=1.0, a="") = error()
@noinline f33065(x, y; b=1.0, a="", c...) = error()
let bt
    try
        f33065(0.0f0)
    catch
        bt = stacktrace(catch_backtrace())
    end
    @test any(s->startswith(string(s), "f33065(x::Float32; b::Float64, a::String)"), bt)
    try
        f33065(0.0f0, b=:x)
    catch
        bt = stacktrace(catch_backtrace())
    end
    @test any(s->startswith(string(s), "f33065(x::Float32; b::Symbol, a::String)"), bt)
    try
        f33065(0.0f0, 0.0f0, z=0)
    catch
        bt = stacktrace(catch_backtrace())
    end
    @test any(s->startswith(string(s), "f33065(x::Float32, y::Float32; b::Float64, a::String, c::"), bt)
end

struct F49231{a,b,c,d,e,f,g} end
(::F49231)(a,b,c) = error("oops")

@testset "type_depth_limit" begin
    tdl = Base.type_depth_limit

    str = repr(typeof(view([1, 2, 3], 1:2)))
    @test tdl(str, 0, maxdepth = 1) == "SubArray{…}"
    @test tdl(str, 0, maxdepth = 2) == "SubArray{$Int, 1, Vector{…}, Tuple{…}, true}"
    @test tdl(str, 0, maxdepth = 3) == "SubArray{$Int, 1, Vector{$Int}, Tuple{UnitRange{…}}, true}"
    @test tdl(str, 0, maxdepth = 4) == "SubArray{$Int, 1, Vector{$Int}, Tuple{UnitRange{$Int}}, true}"
    @test tdl(str, 3) == "SubArray{…}"
    @test tdl(str, 44) == "SubArray{…}"
    @test tdl(str, 45) == "SubArray{$Int, 1, Vector{…}, Tuple{…}, true}"
    @test tdl(str, 59) == "SubArray{$Int, 1, Vector{…}, Tuple{…}, true}"
    @test tdl(str, 60) == "SubArray{$Int, 1, Vector{$Int}, Tuple{UnitRange{…}}, true}"
    @test tdl(str, 100) == "SubArray{$Int, 1, Vector{$Int}, Tuple{UnitRange{$Int}}, true}"

    str = repr(Vector{V} where V<:AbstractVector{T} where T<:Real)
    @test tdl(str, 0, maxdepth = 1) == "Vector{…} where {…}"
    @test tdl(str, 0, maxdepth = 2) == "Vector{V} where {T<:Real, V<:AbstractVector{…}}"
    @test tdl(str, 0, maxdepth = 3) == "Vector{V} where {T<:Real, V<:AbstractVector{T}}"
    @test tdl(str, 20) == "Vector{…} where {…}"
    @test tdl(str, 46) == "Vector{…} where {…}"
    @test tdl(str, 47) == "Vector{V} where {T<:Real, V<:AbstractVector{T}}"

    str = "F49231{Vector,Val{('}','}')},Vector{Vector{Vector{Vector}}},Tuple{Int,Int,Int,Int,Int,Int,Int},Int,Int,Int}"
    @test tdl(str, 105) == "F49231{Vector,Val{('}','}')},Vector{Vector{Vector{…}}},Tuple{Int,Int,Int,Int,Int,Int,Int},Int,Int,Int}"
    @test tdl(str, 85) == "F49231{Vector,Val{…},Vector{…},Tuple{…},Int,Int,Int}"

    # a brace inside quotes, also after an escaped quote, does not count as nesting
    str = "F{Val{\"\\\"}\"},Int}"
    @test tdl(str, 0, maxdepth = 1) == "F{…}"
    @test tdl(str, 0, maxdepth = 2) == "F{Val{…},Int}"
    str = "F{Val{'\\''},Val{'}'}}"
    @test tdl(str, 0, maxdepth = 1) == "F{…}"
    @test tdl(str, 0, maxdepth = 2) == "F{Val{…},Val{…}}"

    # Stacktrace
    a = UInt8(81):UInt8(160)
    b = view(a, 1:64)
    c = reshape(b, (8, 8))
    d = reinterpret(reshape, Float64, c)
    sqrteach(a) = [sqrt(x) for x in a]
    st = try
        sqrteach(d)
    catch e
        stacktrace(catch_backtrace())
    end
    str = sprint(Base.show_backtrace, st, context = (:limit=>true, :stacktrace_types_limited => Ref(false), :color=>true, :displaysize=>(50,105)))
    @test contains(str, "\e[0m\e[1mcollect_to!\e[22m\e[0m\e[1m(\e[22m\e[90mdest\e[39m::\e[0mVector\e[90m{…}\e[39m, \e[90mitr\e[39m::\e[0mBase.Generator\e[90m{…}\e[39m, \e[90moffs\e[39m::\e[0m$Int, \e[90mst\e[39m::\e[0m$Int\e[0m\e[1m)\e[22m\n")

    st = try
        F49231{Vector,Val{'}'},Vector{Vector{Vector{Vector}}},Tuple{Int,Int,Int,Int,Int,Int,Int},Int,Int,Int}()(1,2,3)
    catch e
        stacktrace(catch_backtrace())
    end
    str = sprint(Base.show_backtrace, st, context = (:limit=>true, :stacktrace_types_limited => Ref(false), :color=>true, :displaysize=>(50,132)))
    @test contains(str, "[2] \e[0m\e[1m(::$F49231{Vector, Val{…}, Vector{…}, NTuple{…}, $Int, $Int, $Int})\e[22m\e[0m\e[1m(\e[22m\e[90ma\e[39m::\e[0m$Int, \e[90mb\e[39m::\e[0m$Int, \e[90mc\e[39m::\e[0m$Int\e[0m\e[1m)\e[22m\n")
end

# 33457: generator/comprehension lambda should, at the very least, not surface a
# nonsense frame
let st = nothing
    try
        [undef_var for _ in 1:10]
    catch _
        st = stacktrace(catch_backtrace())
    end
    @testset for frame in st
        @test frame.line > 0
        @test frame.file != :none
    end
end

let st = nothing
    try
        collect(undef_var for _ in 1:10)
    catch _
        st = stacktrace(catch_backtrace())
    end
    @testset for frame in st
        @test frame.line > 0
        @test frame.file != :none
    end
end

@testset "Base.StackTraces docstrings" begin
    @test isempty(Docs.undocumented_names(StackTraces))
end

@testset "Dispatch backtraces" begin
    # Check that it's possible to capture a backtrace upon entrance to inference
    # This test ensures that SnoopCompile will continue working
    # See in particular SnoopCompile/SnoopCompileCore/src/snoop_inference.jl
    # and the "diagnostics" devdoc.
    @noinline callee(x::Int) = sin(x)
    caller(x) = invokelatest(callee, x)

    @test sin(0) == 0  # force compilation of sin(::Int)
    dispatch_backtraces = []
    ccall(:jl_set_inference_entrance_backtraces, Cvoid, (Any,), dispatch_backtraces)
    caller(3)
    ccall(:jl_set_inference_entrance_backtraces, Cvoid, (Any,), nothing)
    ln = @__LINE__() - 2
    fl = Symbol(@__FILE__())
    @test length(dispatch_backtraces) == 4  # 2 ci-backtrace pairs, stored as 4 separate elements
    mcallee, mcaller = only(methods(callee)), only(methods(caller))
    # Extract pairs from the flattened array format: ci at odd indices, backtrace at even indices
    pairs = [(dispatch_backtraces[i], dispatch_backtraces[i+1]) for i in 1:2:length(dispatch_backtraces)]
    @test any(pairs) do (ci, trace)
        # trace is a SimpleVector from jl_backtrace_from_here, need to reformat before stacktrace
        bt = Base._reformat_bt(trace[1], trace[2])
        ci.def.def === mcallee && any(stacktrace(bt)) do sf
            sf.file == fl && sf.line == ln
        end
    end
    @test any(pairs) do (ci, trace)
        # trace is a SimpleVector from jl_backtrace_from_here, need to reformat before stacktrace
        bt = Base._reformat_bt(trace[1], trace[2])
        ci.def.def === mcaller && any(stacktrace(bt)) do sf
            sf.file == fl && sf.line == ln
        end
    end
end

global f_parent1_line::Int, f_inner1_line::Int, f_innermost1_line::Int
function f_parent1(a)
    x = a
    return begin
        @inline f_inner1(x)
    end
end; f_parent1_line = (@__LINE__) - 2
function f_inner1(a)
    x = a
    return @inline f_innermost1(x)
end; f_inner1_line = (@__LINE__) - 1
f_innermost1(x) = x > 0 ? @noinline(sin(x)) : error("x is negative")
f_innermost1_line = (@__LINE__) - 1
let st = try
        f_parent1(-1)
    catch err
        stacktrace(catch_backtrace())
    end
    @test any(st) do sf
        sf.func === :f_parent1 && sf.line == f_parent1_line && sf.linfo isa Core.MethodInstance
    end
    @test any(st) do sf
        sf.func === :f_inner1 && sf.line == f_inner1_line && sf.linfo isa Core.MethodInstance && sf.inlined
    end
    @test any(st) do sf
        sf.func === :f_innermost1 && sf.line == f_innermost1_line && sf.linfo isa Core.MethodInstance && sf.inlined
    end
end

# LLVM merges the two calls of `f_merged_check` in these functions into one.
const f_merged_check_fails = Ref(true)
@noinline f_merged_check(a) = f_merged_check_fails[] ? error("stop") : nothing
@inline f_merged_middle(a) = (f_merged_check(a); nothing)
f_merged_middle_line = (@__LINE__) - 1
@inline function f_merged_inner1(b, x, d, a)
    if b
        d[x] = 1
        f_merged_check(a)
    elseif x < 5
        d[x] = 2
        f_merged_check(a)
    end
    return nothing
end; f_merged_inner1_lines = (@__LINE__) .- (6, 3)
@inline function f_merged_inner2(b, x, d, a)
    if b
        d[x] = 1
        f_merged_middle(a)
    elseif x < 5
        d[x] = 2
        f_merged_middle(a)
    end
    return nothing
end; f_merged_inner2_lines = (@__LINE__) .- (6, 3)
@inline f_merged_inner3(b, x, d, a) =
    b ? (d[x] = 1; f_merged_middle(a)) : (d[x] = 2; f_merged_middle(a))
f_merged_inner3_line = (@__LINE__) - 1
function f_merged_outer1(b, x, d)
    a = Any[x]
    f_merged_inner1(b, x, d, a)
    return a
end; f_merged_outer1_line = (@__LINE__) - 2
function f_merged_outer2(b, x, d)
    a = Any[x]
    f_merged_inner2(b, x, d, a)
    return a
end; f_merged_outer2_line = (@__LINE__) - 2
function f_merged_outer3(b, x, d)
    a = Any[x]
    f_merged_inner3(b, x, d, a)
    return a
end; f_merged_outer3_line = (@__LINE__) - 2
# The same function inlined twice, with different calls: LLVM merges those of each line.
@noinline f_merged_pass(a) = f_merged_check_fails[] || error("stop")
@inline function f_merged_inner4(b, x, d, a, pass)
    if b
        d[x] = 1
        pass ? f_merged_pass(a) : f_merged_check(a)
    elseif x < 5
        d[x] = 2
        pass ? f_merged_pass(a) : f_merged_check(a)
    end
    return nothing
end; f_merged_inner4_lines = (@__LINE__) .- (6, 3)
function f_merged_outer4(b, x, d)
    a = Any[x]
    f_merged_inner4(b, x, d, a, true)
    f_merged_inner4(b, x, d, a, false)
    return a
end; f_merged_outer4_line = (@__LINE__) - 2
@testset "inlined frames of merged calls" begin
    # assert builds have inline scopes in their debug info, so turn them off to test what
    # release builds do
    T = Base.CodegenParams
    inline_scopes = Ptr{Cint}(cglobal(:jl_default_cgparams, T)) +
        fieldoffset(T, Base.fieldindex(T, :debug_info_inline_scopes))
    old = unsafe_load(inline_scopes)
    unsafe_store!(inline_scopes, 0)
    try
        # the line is 0 if the merged calls are on different lines
        for (f, frames) in (
                (f_merged_outer1, [:f_merged_inner1 => (0, f_merged_inner1_lines...),
                                   :f_merged_outer1 => f_merged_outer1_line]),
                (f_merged_outer2, [:f_merged_middle => f_merged_middle_line,
                                   :f_merged_inner2 => (0, f_merged_inner2_lines...),
                                   :f_merged_outer2 => f_merged_outer2_line]),
                (f_merged_outer3, [:f_merged_middle => f_merged_middle_line,
                                   :f_merged_inner3 => f_merged_inner3_line,
                                   :f_merged_outer3 => f_merged_outer3_line]),
                (f_merged_outer4, [:f_merged_inner4 => (0, f_merged_inner4_lines...),
                                   :f_merged_outer4 => f_merged_outer4_line]))
            st = try
                Base.inferencebarrier(f)(true, 1, Dict{Any,Any}())
            catch
                stacktrace(catch_backtrace())
            end
            i = findfirst(sf -> sf.func === :f_merged_check, st)
            st = st[i+1:i+length(frames)]
            @test [sf.func for sf in st] == first.(frames)
            for (sf, (_, lines)) in zip(st, frames)
                @test sf.line in lines
            end
            @test all(sf -> sf.inlined, st[1:end-1]) && !st[end].inlined
        end
    finally
        unsafe_store!(inline_scopes, old)
    end
end

global f_parent2_line::Int, f_inner2_line::Int, f_innermost2_line::Int
function f_parent2(a)
    x = identity(a)
    return begin
        @inline f_inner2(x)
    end
end; f_parent2_line = (@__LINE__) - 2
function f_inner2(a)
    x = identity(a)
    return @inline f_innermost2(x)
end; f_inner2_line = (@__LINE__) - 1
f_innermost2(x) = x > 0 ? @noinline(sin(x)) : error("x is negative")
f_innermost2_line = (@__LINE__) - 1
let st = try
        f_parent2(-1)
    catch err
        stacktrace(catch_backtrace())
    end
    @test any(st) do sf
        sf.func === :f_parent2 && sf.line == f_parent2_line && sf.linfo isa Core.MethodInstance
    end
    @test any(st) do sf
        sf.func === :f_inner2 && sf.line == f_inner2_line && sf.linfo isa Core.MethodInstance && sf.inlined
    end
    @test any(st) do sf
        sf.func === :f_innermost2 && sf.line == f_innermost2_line && sf.linfo isa Core.MethodInstance && sf.inlined
    end
end

# When `f_inner5` is inferred first, `f_parent5` is inferred as a part of its cycle, before
# `f_inner5` can be inlined into it. To compile `f_parent5`, it is inferred again and
# `f_inner5` is inlined, so that code has other statements than the cached CodeInstance.
f_inner5(n) = n <= 0 ? (n == -9 && error("inlined"); 0) : f_parent5(n - 1)
f_inner5_line = (@__LINE__) - 1
@noinline function f_parent5(n)
    x = f_inner5(n - 1) + f_inner5(n - 2) + f_inner5(n - 3)
    n == 0 && error("stop")
    n == -1 && error("stop")
    n == -2 && error("stop")
    n == -3 && error("stop")
    return x
end; f_parent5_line = (@__LINE__) - 6
@test Base.infer_return_type(f_inner5, (Int,)) === Int
@testset "code inferred again to compile it: f_parent5($n)" for (n, offset) in
        (0 => 1, -1 => 2, -2 => 3, -3 => 4, -6 => 0)
    st = try f_parent5(n) catch; stacktrace(catch_backtrace()) end
    i = findfirst(sf -> sf.func === :f_parent5, st)::Int
    @test st[i].line == f_parent5_line + offset
    @test st[i].linfo.def === only(methods(f_parent5))
    if n == -6
        @test st[i-1].func === :f_inner5 && st[i-1].inlined
        @test st[i-1].line == f_inner5_line
        @test st[i-1].linfo.def === only(methods(f_inner5))
    else
        @test st[i-1].func === :error
    end
end

@inline f_inner3(x) = x > 0 ? x : error("neg: $x")
function f_parent3(a, b, c, d)
    s = 0
    @noinline begin   # keep `+` as invokes so codelocs has `to=0` entries
        s += a; s += b; s += c; s += d
    end
    return f_inner3(s)
end
let st = try f_parent3(1, 2, 3, -10) catch; stacktrace(catch_backtrace()) end
    sf = only(filter(sf -> sf.func === :f_inner3 && sf.inlined, st))
    @test sf.linfo isa Core.MethodInstance
    @test sf.linfo.def === which(f_inner3, (Int,))
end

# Code that runs without inference, such as that of a macro, has the frame of its method (#36338)
macro uninferred_macro(ex)
    error("in the macro body")
end
module UninferredFrames
Base.Experimental.@compiler_options infer=false
f(x) = error("in f")
f_kw(x; y=1) = error("in f_kw")
f_expansion(x) = @timed error("in the expansion")
end
let caller_of_error = function (f, args...; kws...)
        st = try Base.invokelatest(f, args...; kws...) catch; stacktrace(catch_backtrace()) end
        return st[(findfirst(sf -> sf.func === :error, st) + 1):end]
    end
    @testset "$name" for (name, m, st) in [
            ("macro", only(methods(var"@uninferred_macro")),
             caller_of_error(macroexpand, @__MODULE__, :(@uninferred_macro 1))),
            ("infer=false", only(methods(UninferredFrames.f)),
             caller_of_error(UninferredFrames.f, 1))]
        @test st[1].func === m.name
        @test st[1].linfo isa Core.MethodInstance
        @test st[1].linfo.def === m
        @test parentmodule(st[1]) === m.module
        @test !st[1].inlined
    end
    st = caller_of_error(UninferredFrames.f_kw, 1; y=2)
    @test startswith(sprint(show, st[1]), "f_kw(x::Any; y::Any) at stacktraces.jl:")
    @test st[2].func === :f_kw
    # Code from the expansion of a macro has no method, and a frame of its own
    st = caller_of_error(UninferredFrames.f_expansion, 1)
    @test st[1].func === Symbol("macro expansion")
    @test st[1].linfo === nothing
    @test st[1].inlined
    @test st[2].func === :f_expansion
    @test !st[2].inlined
end

# LLVM merges the two calls of `f_check` into one that has no line. The frame must not show
# the line of the code before it instead.
const f_check_fails = Ref(true)
@noinline f_check(a) = f_check_fails[] ? error("stop") : nothing
function f_merged_calls(b, x, d)
    a = Any[x]
    if b
        d[x] = 1
        f_check(a)
    elseif x < 5
        d[x] = 2
        f_check(a)
    end
    return a
end; f_merged_calls_line = (@__LINE__) - 6
let st = try
        Base.inferencebarrier(f_merged_calls)(true, 1, Dict{Any,Any}())
    catch
        stacktrace(catch_backtrace())
    end
    sf = only(filter(sf -> sf.func === :f_merged_calls, st))
    @test sf.line in (0, f_merged_calls_line)
end

# The generated inner method has no source location of its own.
macro wrap_in_closure(f)
    body = f.args[2]
    inner = Expr(:function, :(inner()), Expr(:block, Expr(:meta, :inline), body))
    esc(Expr(:function, f.args[1], Expr(:block, __source__, inner, :inner)))
end
@wrap_in_closure function f_wrapped4()
    error("boom")
end
f_wrapped4_line = (@__LINE__) - 2
let st = try f_wrapped4()() catch; stacktrace(catch_backtrace()) end
    i = findfirst(sf -> sf.line == f_wrapped4_line, st)
    @test st[i].file === Symbol(@__FILE__)
    sf = st[findnext(sf -> sf.linfo isa Core.MethodInstance, st, i)]
    @test sf.linfo.def === only(methods(f_wrapped4()))
end

# Compiled code that knows the type of an interpreted opaque closure calls it through a wrapper,
# whose CodeInstance has no `debuginfo`. This closure is interpreted: the code compiled for it
# returns `Int`, and Julia does not compile it again for the declared return type `Real`.
interpreted_oc = Base.Experimental.@opaque Tuple{Int}->Real x -> x == 1 ? error("boom") : x
@noinline call_interpreted_oc(oc) = oc(1)
let bt = try call_interpreted_oc(interpreted_oc) catch; catch_backtrace() end
    @test any(sf -> sf.linfo isa Core.CodeInstance && !isdefined(sf.linfo, :debuginfo), stacktrace(bt, true))
    st = stacktrace(bt)
    @test st[1].func === :error
    @test any(sf -> sf.func === :call_interpreted_oc, st)
end

@testset "first lookups in a library from several threads" begin
    script = """
        ips = unique(backtrace())
        go = Threads.Atomic{Bool}(false)
        tasks = [Threads.@spawn begin
                     while !go[]
                     end
                     StackTraces.lookup(ip)
                 end for ip in ips]
        go[] = true
        first = fetch.(tasks)
        print(count(i -> first[i] != StackTraces.lookup(ips[i]), eachindex(ips)))
        """
    @test read(`$(Base.julia_cmd()) --startup-file=no -t4 -e $script`, String) == "0"
end
