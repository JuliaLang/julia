# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
Run calls of RCJulia mode (`Core._rcjulia_call`) under each of its engines and compare the
outcomes: the value, the exception with its fields, or the operation that trapped.

The engine is chosen with the C function `int jl_rc_set_compile(int on)`, which returns the
previous setting: 0 interprets everything, anything else (the default is 1) compiles a method when it is
first called. A Julia without this function
only has the interpreter, and then this compares the interpreter with itself.
"""
module RCJuliaEngines

using Test

export Outcome, returns, throws, trap, outcome, same_outcome, same_value, describe,
       check, engines, engine_report, with_engine, compiled_calls, compiler_errors, has_switch, native_outcome,
       has_loops

"whether this Julia can choose the engine"
const has_switch = try cglobal(:jl_rc_set_compile); true catch; false end
"whether this Julia counts the calls that ran compiled code of the mode"
const has_counter = try cglobal(:jl_rc_compiled_calls); true catch; false end
loop_probe(n) = (while n > 0; n -= 1; end; n)
"whether loops can run in the mode, by whatever means: whether one that counts down does"
const has_loops = try Core._rcjulia_call(Base.get_world_counter(), loop_probe, 2) === 0 catch; false end

set_compile(mode::Integer) = has_switch ? ccall(:jl_rc_set_compile, Cint, (Cint,), mode) : Cint(0)
compiled_calls() = has_counter ? ccall(:jl_rc_compiled_calls, UInt64, ()) : UInt64(0)
"""
how many methods the compiler failed on. These are interpreted, so without looking at this a test would compare the
interpreter with itself.
"""
compiler_errors() = has_counter ? ccall(:jl_rc_compiler_errors, UInt64, ()) : UInt64(0)

"The engines to compare, the reference first."
engines() = has_switch ? [:interpret => 0, :compile => 1] : [:interpret => 0]

engine_report() = has_switch ?
    "interpreter (0), compiled (1)" *
        (has_counter ? "" : "; jl_rc_compiled_calls is missing, so it is NOT known whether anything ran compiled") :
    "ONLY THE INTERPRETER: this Julia has no jl_rc_set_compile"

function with_engine(f, mode::Integer)
    last = set_compile(mode)
    try
        return f()
    finally
        set_compile(last)
    end
end

struct Outcome
    kind::Symbol # :returns, :throws or :trap
    value::Any   # the value, the exception, or the operation that trapped
end
returns(@nospecialize x) = Outcome(:returns, x)
"`throws(T)` only expects an exception of type `T`; the engines must agree on its fields anyway"
throws(@nospecialize x) = Outcome(:throws, x)
trap(op::Symbol) = Outcome(:trap, op)

# `===`, except that mutable objects that the call made are compared by their contents, and that it is
# not specified which NaN an operation gives (like `:consistent`, the mode does not promise that)
function same_value(@nospecialize(a), @nospecialize(b), depth::Int=0)
    a === b && return true
    typeof(a) === typeof(b) || return false
    a isa Union{Float16,Float32,Float64,Core.BFloat16} && return is_nan(a) && is_nan(b)
    (depth > 50 || a isa Union{Module,Type,Symbol,String,Ptr,Task}) && return false
    if a isa Union{Array,Memory}
        axes(a) == axes(b) || return false
        return all(i -> isassigned(a, i) == isassigned(b, i) &&
                        (!isassigned(a, i) || same_value(a[i], b[i], depth + 1)), eachindex(a))
    end
    n = nfields(a)
    n == 0 && return false
    for i in 1:n
        isdefined(a, i) == isdefined(b, i) || return false
        isdefined(a, i) || continue
        same_value(getfield(a, i), getfield(b, i), depth + 1) || return false
    end
    return true
end
is_nan(x::Base.IEEEFloat) = isnan(x)
is_nan(x::Core.BFloat16) = reinterpret(UInt16, x) & 0x7fff > 0x7f80
same_outcome(a::Outcome, b::Outcome) = a.kind === b.kind && same_value(a.value, b.value)

"whether outcome `a` is what the test expects"
matches(a::Outcome, expected::Outcome) =
    a.kind === :throws && expected.kind === :throws && expected.value isa Type ?
        typeof(a.value) <: expected.value : same_outcome(a, expected)

function describe(o::Outcome)
    s = try
        repr(o.value; context = :limit => true)
    catch
        string("a ", typeof(o.value), " that cannot be printed")
    end
    return string(o.kind, " ", first(s, 300), o.kind === :returns ? string(" :: ", first(string(typeof(o.value)), 100)) : "")
end

@noinline function outcome_in(world::UInt, @nospecialize(f), @nospecialize(args...))
    try
        return Outcome(:returns, Core._rcjulia_call(world, f, args...))
    catch e
        e isa InterruptException && rethrow()
        return e isa CapabilityError ? Outcome(:trap, e.op) : Outcome(:throws, e)
    end
end
"the outcome of `f(args...)` under the mode, with the engine that is set, in the newest world"
outcome(@nospecialize(f), @nospecialize(args...)) = outcome_in(Base.get_world_counter(), f, args...)

"the outcome of `f(args...)` as ordinary Julia"
@noinline function native_outcome(@nospecialize(f), @nospecialize(args...))
    try
        return Outcome(:returns, Base.invokelatest(f, args...))
    catch e
        e isa InterruptException && rethrow()
        return Outcome(:throws, e)
    end
end

"""
    check(expected, f, args...; world, label)

Test that `f(args...)` has the outcome `expected` under each engine, twice each (the second call
may find compiled code), and afterwards again under the interpreter: that something was compiled
must not matter to it either.
"""
function check(expected::Outcome, @nospecialize(f), @nospecialize(args...);
               world::UInt = Base.get_world_counter(), label::String = "")
    reference = with_engine(() -> outcome_in(world, f, args...), 0)
    runs = Any[:interpret => reference]
    if has_switch
        for (engine, mode) in engines(), _ in 1:2
            push!(runs, engine => with_engine(() -> outcome_in(world, f, args...), mode))
        end
    end
    for (i, (engine, got)) in enumerate(runs)
        ok = matches(got, expected) && same_outcome(got, reference)
        if !ok && isempty(label)
            label = try first(string(f, args), 200) catch; string(f, "(…)") end # deep values
        end
        # so that a failure shows what was run and both outcomes
        @test (ok ? "ok" : "$label [$engine, run $i]: $(describe(got))") ==
              (ok ? "ok" : "$label [$engine, run $i]: $(describe(i == 1 ? expected : reference)), expected $(describe(expected))")
    end
    return reference
end

end # module
