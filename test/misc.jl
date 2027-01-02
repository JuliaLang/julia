# This file is a part of Julia. License is MIT: https://julialang.org/license

isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
include("testhelpers/withlocales.jl")

# Tests that do not really go anywhere else

# Modify when (intentionally) changing the number of boxes in Base methods
@test length(Test.detect_closure_boxes(Base)) == 0

# test @assert macro
@test_throws AssertionError (@assert 1 == 2)
@test_throws AssertionError (@assert false)
@test_throws AssertionError (@assert false "this is a test")
@test_throws AssertionError (@assert false "this is a test" "another test")
@test_throws AssertionError (@assert false :a)
let
    try
        @assert 1 == 2
        error("unexpected")
    catch ex
        @test isa(ex, AssertionError)
        @test occursin("1 == 2", ex.msg)
    end
end
# test @assert message
let
    try
        @assert 1 == 2 "this is a test"
        error("unexpected")
    catch ex
        @test isa(ex, AssertionError)
        @test ex.msg == "this is a test"
    end
end
# @assert only uses the first message string
let
    try
        @assert 1 == 2 "this is a test" "this is another test"
        error("unexpected")
    catch ex
        @test isa(ex, AssertionError)
        @test ex.msg == "this is a test"
    end
end
# @assert calls string() on second argument
let
    try
        @assert 1 == 2 :random_object
        error("unexpected")
    catch ex
        @test isa(ex, AssertionError)
        @test !occursin("1 == 2", ex.msg)
        @test occursin("random_object", ex.msg)
    end
end
# if the second argument is an expression, call it to generate the error message
let deepthought(x, y) = 42
    try
        @assert 1 == 2 string("the answer to the ultimate question: ",
                              deepthought(6, 9))
        error("unexpected")
    catch ex
        @test isa(ex, AssertionError)
        @test ex.msg == "the answer to the ultimate question: 42"
    end
end

let # test the process title functions, issue #9957
    oldtitle = Sys.get_process_title()
    Sys.set_process_title("julia0x1")
    @test Sys.get_process_title() == "julia0x1"
    Sys.set_process_title(oldtitle)
    @test Sys.get_process_title() == oldtitle
end

# test GC.enable/disable
@test GC.enable(true)
@test GC.enable(false)
@test GC.enable(false) == false
@test GC.enable(true) == false
@test GC.enable(true)

# PR #10984
let
    redir_err = "redirect_stderr(stdout)"
    exename = Base.julia_cmd()
    script = """
        $redir_err
        module A; f() = 1; end; A.f() = 1
        A.f() = 1
        outer() = (g() = 1; g() = 2; g)
        """
    warning_str = read(`$exename --warn-overwrite=yes --startup-file=no -e $script`, String)
    @test warning_str == """
        WARNING: Method definition f() in module A at none:2 overwritten in module Main on the same line (check for duplicate calls to `include`).
        WARNING: Method definition f() in module Main at none:2 overwritten at none:3.
        WARNING: Method definition g() in module Main at none:4 overwritten on the same line.
        """
    warning_str = read(`$exename --startup-file=no -e $script`, String)
    @test warning_str == """
        WARNING: Method definition g() in module Main at none:4 overwritten on the same line.
        """
end

# Debugging tool: return the current state of the enable_finalizers counter.
get_finalizers_inhibited() = ccall(:jl_gc_get_finalizers_inhibited, Int32, (Ptr{Cvoid},), C_NULL)

# lock / unlock
let l = ReentrantLock()
    @test lock(l) === nothing
    @test islocked(l)
    success = Ref(false)
    @test trylock(l) do
        @test lock(l) do
            success[] = true
            return :foo
        end === :foo
        return :bar
    end === :bar
    @test success[]
    t = @async begin
        @test trylock(l) do
            error("unreachable")
        end === false
    end
    @test get_finalizers_inhibited() == 1
    Base.wait(t)
    @test get_finalizers_inhibited() == 1
    @test unlock(l) === nothing
    @test get_finalizers_inhibited() == 0
    @test_throws ErrorException unlock(l)
end

let l = ReentrantLock()
    lock(l)
    l.reentrancy_cnt = typemax(UInt32) - 1
    @test trylock(l)
    @test l.reentrancy_cnt == typemax(UInt32)
    @test_throws ErrorException("lock count overflow") lock(l)
    @test_throws ErrorException("lock count overflow") trylock(l)
    @test l.reentrancy_cnt == typemax(UInt32)
    @test islocked(l) && l.locked_by === current_task()
    @test !fetch(@async trylock(l))
    l.reentrancy_cnt = 0x0000_0001
    @test unlock(l) === nothing
    @test !islocked(l)
end

# Lockable{T, L<:AbstractLock}
using Base: Lockable
let
    @test Base.isexported(Base, :Lockable)
    lockable = Lockable(Dict("foo" => "hello"), ReentrantLock())
    # note field access is non-public
    @test lockable.value["foo"] == "hello"
    @test @lock(lockable, lockable[]["foo"]) == "hello"
    lock(lockable) do d
        @test d["foo"] == "hello"
    end
    lock(lockable) do d
        d["foo"] = "goodbye"
    end
    @test lockable.value["foo"] == "goodbye"
    @lock lockable begin
        @test lockable[]["foo"] == "goodbye"
    end
    l = trylock(lockable)
    try
        @test l
    finally
        unlock(lockable)
    end
    # Test 1-arg constructor
    lockable2 = Lockable(Dict("foo" => "hello"))
    @test lockable2.lock isa ReentrantLock
    @test @lock(lockable2, lockable2[]["foo"]) == "hello"
end

@testset "`show` for ReentrantLock" begin
    l = ReentrantLock()
    @test repr(l) == "ReentrantLock()"
    @test repr("text/plain", l) == "ReentrantLock() (unlocked)"
    @lock l begin
        @test startswith(repr("text/plain", l), "ReentrantLock() (locked by current Task (")
    end
    @test repr("text/plain", l) == "ReentrantLock() (unlocked)"
end

for l in (Threads.SpinLock(), ReentrantLock())
    @test get_finalizers_inhibited() == 0
    @test lock(get_finalizers_inhibited, l) == 1
    @test get_finalizers_inhibited() == 0
    try
        GC.enable_finalizers(false)
        GC.enable_finalizers(false)
        @test get_finalizers_inhibited() == 2
        GC.enable_finalizers(true)
        @test get_finalizers_inhibited() == 1
    finally
        @test get_finalizers_inhibited() == 1
        GC.enable_finalizers(false)
        @test get_finalizers_inhibited() == 2
    end
    @test get_finalizers_inhibited() == 2
    GC.enable_finalizers(true)
    @test get_finalizers_inhibited() == 1
    GC.enable_finalizers(true)
    @test get_finalizers_inhibited() == 0
    if Base.isdebugbuild()
        # Note this warning only exists in debug builds
        @test_warn "WARNING: GC finalizers already enabled on this thread." GC.enable_finalizers(true)
    end

    @test lock(l) === nothing
    @test try unlock(l) finally end === nothing
end

@testset "Semaphore" begin
    sem_size = 2
    n = 100
    s = Base.Semaphore(sem_size)

    # explicit acquire-release form
    clock = Threads.Atomic{Int}(1)
    occupied = Threads.Atomic{Int}(0)
    history = fill!(Vector{Int}(undef, 2n), -1)
    @sync for _ in 1:n
        @async begin
            Base.acquire(s)
            history[Threads.atomic_add!(clock, 1)] = Threads.atomic_add!(occupied, 1) + 1
            sleep(rand(0:0.01:0.1))
            history[Threads.atomic_add!(clock, 1)] = Threads.atomic_sub!(occupied, 1) - 1
            Base.release(s)
        end
    end
    @test all(<=(sem_size), history)
    @test all(>=(0), history)
    @test history[end] == 0

    # do-block syntax
    clock = Threads.Atomic{Int}(1)
    occupied = Threads.Atomic{Int}(0)
    history = fill!(Vector{Int}(undef, 2n), -1)
    @sync for _ in 1:n
        @async begin
            @test Base.acquire(s) do
                history[Threads.atomic_add!(clock, 1)] = Threads.atomic_add!(occupied, 1) + 1
                sleep(rand(0:0.01:0.1))
                history[Threads.atomic_add!(clock, 1)] = Threads.atomic_sub!(occupied, 1) - 1
                return :resultvalue
            end === :resultvalue
        end
    end
    @test all(<=(sem_size), history)
    @test all(>=(0), history)
    @test history[end] == 0

    # macro form
    clock = Threads.Atomic{Int}(1)
    occupied = Threads.Atomic{Int}(0)
    history = fill!(Vector{Int}(undef, 2n), -1)
    @sync for _ in 1:n
        @async begin
            @test Base.@acquire s begin
                history[Threads.atomic_add!(clock, 1)] = Threads.atomic_add!(occupied, 1) + 1
                sleep(rand(0:0.01:0.1))
                history[Threads.atomic_add!(clock, 1)] = Threads.atomic_sub!(occupied, 1) - 1
                return :resultvalue
            end === :resultvalue
        end
    end
    @test all(<=(sem_size), history)
    @test all(>=(0), history)
    @test history[end] == 0
end

# task switching

@noinline function f6597(c)
    t = @async nothing
    finalizer(t -> c[] += 1, t)
    Base.wait(t)
    @test c[] == 0
    Base.wait(t)
    nothing
end
let c = Ref(0),
    t2 = @async (wait(); c[] += 99)
    @test c[] == 0
    f6597(c)
    GC.gc() # this should run the finalizer for t
    @test c[] == 1
    yield()
    @test c[] == 1
    yield(t2)
    @test c[] == 100
end

@test_throws ConcurrencyViolationError("deadlock detected: cannot wait on current task") wait(current_task())

@test_throws ConcurrencyViolationError("Cannot yield to currently running task!") yield(current_task())

# issue #41347
let t = @async 1
    wait(t)
    @test_throws ConcurrencyViolationError yield(t)
end

let t = @async error(42)
    Base._wait(t)
    @test_throws ErrorException("42") yieldto(t)
end

# test that @sync is lexical (PR #27164)

const x27164 = Ref(0)
const c27164 = Base.Event()
do_something_async_27164() = @async(begin wait(c27164); x27164[] = 2; end)

let t = nothing
    @sync begin
        @async (sleep(0.1); x27164[] = 1)
        t = do_something_async_27164()
    end
    @test x27164[] == 1
    notify(c27164)
    fetch(t)
    @test x27164[] == 2
end

# timing macros

# test that they don't introduce global vars
global v11801, t11801, names_before_timing
names_before_timing = names(@__MODULE__, all = true)

let t = @elapsed 1+1
    @test isa(t, Real) && t >= 0
end

let
    stats = @timed sin(1)
    @test stats.value == sin(1)
    @test isa(stats.time, Real) && stats.time >= 0
    @test isa(stats.compile_time, Real) && stats.compile_time >= 0
    @test isa(stats.recompile_time, Real) && stats.recompile_time >= 0
    @test stats.compile_time <= stats.time

    # The return type of gcstats was changed in Julia 1.4 (# 34147)
    # Test that the 1.0 API still works
    val, t, bytes, gctime, gcstats = stats
    @test val === stats.value
    @test t === stats.time
    @test bytes === stats.bytes
    @test gctime === stats.gctime
    @test gcstats === stats.gcstats
end

# problem after #11801 - at global scope
t11801 = @elapsed 1+1
@test isa(t11801,Real) && t11801 >= 0
v11801, t11801 = @timed sin(1)
@test v11801 == sin(1)
@test isa(t11801,Real) && t11801 >= 0

@test names(@__MODULE__, all = true) == names_before_timing

redirect_stdout(devnull) do # suppress time prints

# Accepted @time argument formats
@test @time true
@test @time "message" true
@test @time 1 true
let msg = "message"
    @test @time msg true
end
let foo() = "message"
    @test @time foo() true
end
let foo() = 1
    @test @time foo() true
end

# Accepted @timev argument formats
@test @timev true
@test @timev "message" true
@test @timev 1 true
let msg = "message"
    @test @timev msg true
end
let foo() = "message"
    @test @timev foo() true
end
let foo() = 1
    @test @timev foo() true
end

# this is internal, but used for easy testing
@test sprint(Base.time_print, 1e9) == "  1.000000 seconds"
@test sprint(io -> Base.time_print(io, 1.23456e9; digits=3)) == "     1.235 seconds"
@test sprint(Base.time_print, 1e9, 111, 0, 222) == "  1.000000 seconds (222 allocations: 111 bytes)"
@test sprint(Base.time_print, 1e9, 111, 0.5e9, 222) == "  1.000000 seconds (222 allocations: 111 bytes, 50.00% gc time)"
@test sprint(Base.time_print, 1e9, 111, 0, 222, 333) == "  1.000000 seconds (222 allocations: 111 bytes, 333 lock conflicts)"
@test sprint(Base.time_print, 1e9, 0, 0, 0, 333) == "  1.000000 seconds (333 lock conflicts)"
@test sprint(Base.time_print, 1e9, 111, 0, 222, 333, 0.25e9) == "  1.000000 seconds (222 allocations: 111 bytes, 333 lock conflicts, 25.00% compilation time)"
@test sprint(Base.time_print, 1e9, 111, 0.5e9, 222, 333, 0.25e9, 0.175e9) == "  1.000000 seconds (222 allocations: 111 bytes, 50.00% gc time, 333 lock conflicts, 25.00% compilation time: 70% of which was recompilation)"
@test sprint(Base.time_print, 1e9, 1024, 0, 1000) == "  1.000000 seconds (1.00 k allocations: 1.000 KiB)"
@test sprint(Base.time_print, 1e9, -111, 0, -222) == "  1.000000 seconds (-222 allocations: -111 bytes)"

# @showtime
@test @showtime true
let foo() = true
    @test @showtime foo()
end
let foo() = false
    @test (@showtime foo()) == false
end

# PR #39133, ensure that @time evaluates in the same scope
function time_macro_scope()
    try # try/throw/catch bypasses printing
        @time (time_macro_local_var = 1; throw("expected"))
        return time_macro_local_var
    catch ex
        ex === "expected" || rethrow()
    end
end
@test time_macro_scope() == 1

function timev_macro_scope()
    try # try/throw/catch bypasses printing
        @timev (time_macro_local_var = 1; throw("expected"))
        return time_macro_local_var
    catch ex
        ex === "expected" || rethrow()
    end
end
@test timev_macro_scope() == 1

function lock_conflicts_macro_scope()
    @lock_conflicts (lock_conflicts_macro_local_var = 1)
    return lock_conflicts_macro_local_var
end
@test lock_conflicts_macro_scope() == 1

before_comp, before_recomp = Base.cumulative_compile_time_ns() # no need to turn timing on, @time will do that

# exercise concurrent calls to `@time` for reentrant compilation time measurement.
@sync begin
    t1 = @async @time begin
        sleep(2)
        @eval module M ; f(x,y) = x+y ; end
        @eval M.f(2,3)
    end
    t2 = @async begin
        sleep(1)
        @time 2 + 2
    end
end

after_comp, after_recomp = Base.cumulative_compile_time_ns() # no need to turn timing off, @time will do that
@test after_comp >= before_comp;
@test after_recomp >= before_recomp;
@test after_recomp - before_recomp <= after_comp - before_comp;

# should be approximately 60,000,000 ns, we definitely shouldn't exceed 100x that value
# failing this probably means an uninitialized variable somewhere
@test after_comp - before_comp < 6_000_000_000;

end # redirect_stdout

# issue #48024, avoid overcounting timers
begin
    double(x::Real) = 2x;
    calldouble(container) = double(container[1]);
    calldouble2(container) = calldouble(container);

    Base.Experimental.@force_compile;
    local elapsed = Base.time_ns();
    Base.cumulative_compile_timing(true);
    local compiles = Base.cumulative_compile_time_ns();
    @eval calldouble([1.0]);
    Base.cumulative_compile_timing(false);
    compiles = Base.cumulative_compile_time_ns() .- compiles;
    elapsed = Base.time_ns() - elapsed;

    # compile time should be at most total time
    @test compiles[1] <= elapsed
    # recompile time should be at most compile time
    @test compiles[2] <= compiles[1]

    elapsed = Base.time_ns();
    Base.cumulative_compile_timing(true);
    compiles = Base.cumulative_compile_time_ns();
    @eval calldouble(1.0);
    Base.cumulative_compile_timing(false);
    compiles = Base.cumulative_compile_time_ns() .- compiles;
    elapsed = Base.time_ns() - elapsed;

    # compile time should be at most total time
    @test compiles[1] <= elapsed
    # recompile time should be at most compile time
    @test compiles[2] <= compiles[1]
end

macro capture_stdout(ex)
    quote
        mktemp() do fname, f
            redirect_stdout(f) do
                $(esc(ex))
            end
            seekstart(f)
            read(f, String)
        end
    end
end

# issue #48024, but with the time macro itself
begin
    double(x::Real) = 2x;
    calldouble(container) = double(container[1]);
    calldouble2(container) = calldouble(container);

    local first = @capture_stdout @time @eval calldouble([1.0])
    local second = @capture_stdout @time @eval calldouble2(1.0)

    # these functions were not recompiled
    local matches = collect(eachmatch(r"(\d+(?:\.\d+)?)% compilation", first))
    @test length(matches) == 1
    @test parse(Float64, matches[1][1]) > 0.0
    @test parse(Float64, matches[1][1]) <= 100.0

    matches = collect(eachmatch(r"(\d+(?:\.\d+)?)% compilation", second))
    @test length(matches) == 1
    @test parse(Float64, matches[1][1]) > 0.0
    @test parse(Float64, matches[1][1]) <= 100.0
end

# compilation reports in @time, @timev
let f = gensym("f"), callf = gensym("callf"), call2f = gensym("call2f")
    @eval begin
        $f(::Real) = 1
        $callf(container) = $f(container[1])
        $call2f(container) = $callf(container)
        c64 = [1.0]
        c32 = [1.0f0]
        cabs = AbstractFloat[1.0]

        out = @capture_stdout @time $call2f(c64)
        @test occursin("% compilation time", out)
        out = @capture_stdout @time $call2f(c64)
        @test occursin("% compilation time", out) == false

        out = @capture_stdout @time $call2f(c32)
        @test occursin("% compilation time", out)
        out = @capture_stdout @time $call2f(c32)
        @test occursin("% compilation time", out) == false

        out = @capture_stdout @time $call2f(cabs)
        @test occursin("% compilation time", out)
        out = @capture_stdout @time $call2f(cabs)
        @test occursin("% compilation time", out) == false

        $f(::Float64) = 2
        out = @capture_stdout @time $call2f(c64)
        @test occursin("% compilation time:", out)
        @test occursin("% of which was recompilation", out)
    end
end
let f = gensym("f"), callf = gensym("callf"), call2f = gensym("call2f")
    @eval begin
        $f(::Real) = 1
        $callf(container) = $f(container[1])
        $call2f(container) = $callf(container)
        c64 = [1.0]
        c32 = [1.0f0]
        cabs = AbstractFloat[1.0]

        out = @capture_stdout @timev $call2f(c64)
        @test occursin("% compilation time", out)
        @test occursin(r"^elapsed time \(ns\): +\d+$"m, out)
        out = @capture_stdout @timev $call2f(c64)
        @test occursin("% compilation time", out) == false

        out = @capture_stdout @timev $call2f(c32)
        @test occursin("% compilation time", out)
        out = @capture_stdout @timev $call2f(c32)
        @test occursin("% compilation time", out) == false

        out = @capture_stdout @timev $call2f(cabs)
        @test occursin("% compilation time", out)
        out = @capture_stdout @timev $call2f(cabs)
        @test occursin("% compilation time", out) == false

        $f(::Float64) = 2
        out = @capture_stdout @timev $call2f(c64)
        @test occursin("% compilation time:", out)
        @test occursin("% of which was recompilation", out)
    end
end

# the description is evaluated before the timed expression
let i = 0
    @test startswith(@capture_stdout(@time "i=$i" (i += 1)), "i=0: ")
    @test startswith(@capture_stdout(@timev "i=$i" (i += 1)), "i=1: ")
end

# interactive utilities

struct ambigconvert; end # inject a problematic `convert` method to ensure it still works
Base.convert(::Any, v::ambigconvert) = v

import Base.summarysize
@test summarysize(Core) > Base.summarysize(Core.Intrinsics) > Core.sizeof(Core)
@test summarysize(Base) > 100_000 * sizeof(Ptr)

let R = Ref{Any}(nothing), depth = 10^6
    for i = 1:depth
        R = Ref{Any}(R)
    end
    R = Core.svec(R, R)
    @test summarysize(R) == (depth + 4) * sizeof(Ptr)
end

# issue #25367 - summarysize with reshaped arrays
let A = zeros(1000), B = reshape(A, (1,1000))
    @test summarysize((A,B)) < 2 * sizeof(A)

    # check that object header is accounted for
    @test summarysize(A) > sizeof(A)
end

# issue #32881
mutable struct S32881; end
let s = "abc"
    @test summarysize([s,s]) < summarysize(["abc","xyz"])
end
@test summarysize(Vector{Union{Nothing,Missing}}(undef, 16)) < summarysize(Vector{Union{Nothing,Missing}}(undef, 32))
@test summarysize(Vector{Nothing}(undef, 16)) == summarysize(Vector{Nothing}(undef, 32))
@test summarysize(S32881()) == sizeof(Int)
# issue #64767
@test summarysize(Type{Int8}) == sizeof(Int)

# issue #33675
let vec = vcat(missing, ones(100000))
    @test length(unique(summarysize(vec) for i = 1:20)) == 1
end

# issue #40773
let s = Set(1:100)
    @test summarysize([s]) > summarysize(s)
end

# issue #44780
@test summarysize(BigInt(2)^1000) > summarysize(BigInt(2))

# issue #53061
mutable struct S53061
    x::Union{Float64, Tuple{Float64, Float64}}
    y::Union{Float64, Tuple{Float64, Float64}}
end
let s = S53061[S53061(rand(), (rand(),rand())) for _ in 1:10^4]
    @test allequal(summarysize(s) for i in 1:10)
end
struct Z53061
    x::S53061
    y::Int64
end
let z = Z53061[Z53061(S53061(rand(), (rand(),rand())), 0) for _ in 1:10^4]
    @test allequal(summarysize(z) for i in 1:10)
    # broken on i868 linux. issue #54895
    @test abs(summarysize(z) - 640000)/640000 <= 0.01 broken = Sys.WORD_SIZE == 32 && Sys.islinux()
end

# issue #57506
let len = 100, m1 = Memory{UInt8}(1:len), m2 = Memory{Union{Nothing,UInt8}}(1:len)
    @test summarysize(m2) == summarysize(m1) + len
end
# boxed elements with unassigned slots, in plain and atomic memory
let r = Ref(1), m = Memory{Any}(undef, 4), a = AtomicMemory{Any}(undef, 4)
    m[2] = r
    @atomic a[2] = r
    @test summarysize(m) == summarysize(Memory{Any}(undef, 4)) + summarysize(r)
    @test summarysize(a) == summarysize(m)
    # boxed atomic union elements, and inline elements behind a lock
    u = AtomicMemory{Union{Int,Nothing}}(undef, 2)
    @atomic u[1] = 1000
    @test summarysize(u) == summarysize(AtomicMemory{Union{Int,Nothing}}(undef, 2)) + sizeof(Int)
    l = AtomicMemory{Tuple{String,Int,Int}}(undef, 2)
    @atomic l[2] = ("abcd", 1, 2)
    @test summarysize(l) == summarysize(AtomicMemory{Tuple{String,Int,Int}}(undef, 2)) + summarysize("abcd")
end

## test conversion from UTF-8 to UTF-16 (for Windows APIs)

# empty arrays
@test transcode(UInt16, UInt8[]) == UInt16[]
@test transcode(UInt8, UInt16[]) == UInt8[]

# UTF-8-like sequences
V8 = [
    # 1-byte (ASCII)
    ([0x00],[0x0000])
    ([0x0a],[0x000a])
    ([0x7f],[0x007f])
    # 2-byte
    ([0xc0,0x80],[0x0000]) # overlong encoding
    ([0xc1,0xbf],[0x007f]) # overlong encoding
    ([0xc2,0x80],[0x0080])
    ([0xc3,0xbf],[0x00ff])
    ([0xc4,0x80],[0x0100])
    ([0xc4,0xa3],[0x0123])
    ([0xdf,0xbf],[0x07ff])
    # 3-byte
    ([0xe0,0x80,0x80],[0x0000]) # overlong encoding
    ([0xe0,0x81,0xbf],[0x007f]) # overlong encoding
    ([0xe0,0x82,0x80],[0x0080]) # overlong encoding
    ([0xe0,0x9f,0xbf],[0x07ff]) # overlong encoding
    ([0xe0,0xa0,0x80],[0x0800])
    ([0xe0,0xa2,0x9a],[0x089a])
    ([0xe1,0x88,0xb4],[0x1234])
    ([0xea,0xaf,0x8d],[0xabcd])
    ([0xed,0x9f,0xbf],[0xd7ff])
    ([0xed,0xa0,0x80],[0xd800]) # invalid code point – high surrogate
    ([0xed,0xaf,0xbf],[0xdbff]) # invalid code point – high surrogate
    ([0xed,0xb0,0x80],[0xdc00]) # invalid code point – low surrogate
    ([0xed,0xbf,0xbf],[0xdfff]) # invalid code point – low surrogate
    ([0xee,0x80,0x80],[0xe000])
    ([0xef,0xbf,0xbf],[0xffff])
    # 4-byte
    ([0xf0,0x80,0x80,0x80],[0x0000]) # overlong encoding
    ([0xf0,0x80,0x81,0xbf],[0x007f]) # overlong encoding
    ([0xf0,0x80,0x82,0x80],[0x0080]) # overlong encoding
    ([0xf0,0x80,0x9f,0xbf],[0x07ff]) # overlong encoding
    ([0xf0,0x80,0xa0,0x80],[0x0800]) # overlong encoding
    ([0xf0,0x8f,0xbf,0xbf],[0xffff]) # overlong encoding
    ([0xf0,0x90,0x80,0x80],[0xd800,0xdc00]) # U+10000
    ([0xf0,0x90,0x8d,0x88],[0xd800,0xdf48]) # U+10348
    ([0xf0,0x90,0x90,0xb7],[0xd801,0xdc37]) # U+10437
    ([0xf0,0xa4,0xad,0xa2],[0xd852,0xdf62]) # U+24b62
    ([0xf2,0xab,0xb3,0x9e],[0xda6f,0xdcde]) # U+abcde
    ([0xf3,0xbf,0xbf,0xbf],[0xdbbf,0xdfff]) # U+fffff
    ([0xf4,0x80,0x80,0x80],[0xdbc0,0xdc00]) # U+100000
    ([0xf4,0x8a,0xaf,0x8d],[0xdbea,0xdfcd]) # U+10abcd
    ([0xf4,0x8f,0xbf,0xbf],[0xdbff,0xdfff]) # U+10ffff
]

# non UTF-8-like sequences
X8 = Vector{UInt8}[
    # invalid 1-byte sequences
    [0x80], # 1 leading ones
    [0xbf],
    [0xc0], # 2 leading ones
    [0xdf],
    [0xe0], # 3 leading ones
    [0xef],
    [0xf0], # 4 leading ones
    [0xf7],
    [0xf8], # 5 leading ones
    [0xfb],
    [0xfc], # 6 leading ones
    [0xfd],
    [0xfe], # 7 leading ones
    [0xff], # 8 leading ones
    # other invalid sequences
    [0xf4,0x90,0xbf,0xbf],
    [0xf4,0x91,0x80,0x80],
    [0xf7,0x80,0x80,0x80],
    [0xf7,0xbf,0xbf,0xbf],
    [0xf8,0x80,0x80,0x80],
    [0xf8,0xbf,0xbf,0xbf],
    [0xff,0x80,0x80,0x80],
    [0xff,0xbf,0xbf,0xbf],
]

for s in [map(first,V8); X8],
    i = 1:length(s)-1,
    j = i+1:length(s)-(i==1)
    ss = s[i:j]
    ss in X8 || push!(X8, ss)
end
sort!(X8, lt=isless)
sort!(X8, by=length)

I8 = [(s,map(UInt16,s)) for s in X8]

for (X,Y,Z) in ((V8,V8,V8), (I8,V8,I8), (V8,I8,V8), (V8,V8,I8), (I8,V8,V8))
    for (a8, a16) in X
        @test transcode(UInt16, a8) == a16
        for (b8, b16) in Y
            ab8 = [a8; b8]
            ab16 = [a16; b16]
            @test transcode(UInt16, ab8) == ab16
            for (c8, c16) in Z
                abc8 = [ab8; c8]
                abc16 = [ab16; c16]
                @test transcode(UInt16, abc8) == abc16
            end
        end
    end
end

# UTF-16-like sequences
V16 = [
    # 1-unit UTF-16, 1-byte UTF-8 (ASCII)
    ([0x0000],[0x00])
    ([0x000a],[0x0a])
    ([0x007f],[0x7f])
    # 1-unit UTF-16, 2-byte UTF-8
    ([0x0080],[0xc2,0x80])
    ([0x00ff],[0xc3,0xbf])
    ([0x0100],[0xc4,0x80])
    ([0x0123],[0xc4,0xa3])
    ([0x07ff],[0xdf,0xbf])
    # 1-unit UTF-16, 3-byte UTF-8
    ([0x0800],[0xe0,0xa0,0x80])
    ([0x089a],[0xe0,0xa2,0x9a])
    ([0x1234],[0xe1,0x88,0xb4])
    ([0xabcd],[0xea,0xaf,0x8d])
    ([0xd7ff],[0xed,0x9f,0xbf])
    ([0xe000],[0xee,0x80,0x80])
    ([0xffff],[0xef,0xbf,0xbf])
    # 2-unit UTF-16, 4-byte UTF-8
    ([0xd800,0xdc00],[0xf0,0x90,0x80,0x80]) # U+10000
    ([0xd800,0xdf48],[0xf0,0x90,0x8d,0x88]) # U+10348
    ([0xd801,0xdc37],[0xf0,0x90,0x90,0xb7]) # U+10437
    ([0xd852,0xdf62],[0xf0,0xa4,0xad,0xa2]) # U+24b62
    ([0xda6f,0xdcde],[0xf2,0xab,0xb3,0x9e]) # U+abcde
    ([0xdbbf,0xdfff],[0xf3,0xbf,0xbf,0xbf]) # U+fffff
    ([0xdbc0,0xdc00],[0xf4,0x80,0x80,0x80]) # U+100000
    ([0xdbea,0xdfcd],[0xf4,0x8a,0xaf,0x8d]) # U+10abcd
    ([0xdbff,0xdfff],[0xf4,0x8f,0xbf,0xbf]) # U+10ffff
]

I16 = [
    ([0xd800],[0xed,0xa0,0x80]) # high surrogate
    ([0xdbff],[0xed,0xaf,0xbf]) # high surrogate
    ([0xdc00],[0xed,0xb0,0x80]) # low surrogate
    ([0xdfff],[0xed,0xbf,0xbf]) # low surrogate
]

for (X,Y,Z) in ((V16,V16,V16), (I16,V16,I16), (V16,I16,V16), (V16,V16,I16), (I16,V16,V16))
    for (a16, a8) in X
        @test transcode(UInt8, a16) == a8
        @test transcode(UInt16, a8) == a16
        for (b16, b8) in Y
            ab16 = [a16; b16]
            ab8 = [a8; b8]
            @test transcode(UInt8, ab16) == ab8
            @test transcode(UInt16, ab8) == ab16
            for (c16, c8) in Z
                abc16 = [ab16; c16]
                abc8 = [ab8; c8]
                @test transcode(UInt8, abc16) == abc8
                @test transcode(UInt16, abc8) == abc16
            end
        end
    end
end

let s = "abcα🐨\0x\0"
    for T in (UInt8, UInt16, UInt32, Int32)
        @test transcode(T, s) == transcode(T, codeunits(s))
        @test transcode(String, transcode(T, s)) == s
    end
end

let X = UInt8[0x30,0x31,0x32]
    for T in (UInt8, UInt16, UInt32, Int32)
        @test transcode(UInt8,transcode(T, X)) == X
        @test transcode(UInt8,transcode(T, 0x30:0x32)) == X
    end
end

let optstring = repr("text/plain", Base.JLOptions())
    @test startswith(optstring, "JLOptions(\n")
    @test !occursin("Ptr{UInt8}", optstring)
    @test endswith(optstring, "\n)")
    @test occursin(" = \"", optstring)
end
let optstring = repr(Base.JLOptions())
    @test startswith(optstring, "JLOptions(")
    @test endswith(optstring, ")")
    @test !occursin("\n", optstring)
    @test !occursin("Ptr{UInt8}", optstring)
    @test occursin(" = \"", optstring)
end

# Base.securezero! functions (#17579)
import Base: securezero!, unsafe_securezero!
let a = [1,2,3]
    @test securezero!(a) === a == [0,0,0]
    a[:] = 1:3
    @test unsafe_securezero!(pointer(a), length(a)) == pointer(a)
    @test a == [0,0,0]
    a[:] = 1:3
    @test unsafe_securezero!(Ptr{Cvoid}(pointer(a)), sizeof(a)) == Ptr{Cvoid}(pointer(a))
    @test a == [0,0,0]
end

# PR #28038 (prompt/getpass stream args)
@test_throws MethodError Base.getpass(IOBuffer(), stdout, "pass")
let buf = IOBuffer()
    @test Base.prompt(IOBuffer("foo\nbar\n"), buf, "baz") == "foo"
    @test String(take!(buf)) == "baz: "
    @test Base.prompt(IOBuffer("\n"), buf, "baz", default="foobar") == "foobar"
    @test String(take!(buf)) == "baz [foobar]: "
    @test Base.prompt(IOBuffer("blah\n"), buf, "baz", default="foobar") == "blah"
end

# these tests are not in a test block so that they will compile separately
@static if Sys.iswindows()
    SetLastError(code) = ccall(:SetLastError, stdcall, Cvoid, (UInt32,), code)
else
    SetLastError(_) = nothing
end
@test Libc.errno(0xc0ffee) === nothing
@test SetLastError(0xc0def00d) === nothing
let finalized = false
    function closefunc(_)
        Libc.errno(0)
        SetLastError(0)
        finalized = true
    end
    @eval (finalizer($closefunc, zeros()); nothing)
    GC.gc(); GC.gc(); GC.gc(); GC.gc()
    @test finalized
end
@static if Sys.iswindows()
    @test ccall(:GetLastError, stdcall, UInt32, ()) == 0xc0def00d
    @test Libc.GetLastError() == 0xc0def00d
end
@test Libc.errno() == 0xc0ffee

# Test that we can VirtualProtect jitted code to writable
@noinline function WeVirtualProtectThisToRWX(x, y)
    return x + y
end
@static if Sys.iswindows()
    let addr = @cfunction(WeVirtualProtectThisToRWX, UInt64, (UInt64, UInt64))
        addr = addr - (UInt64(addr) % 4096)
        PAGE_EXECUTE_READWRITE = 0x40
        oldPerm = Ref{UInt32}()
        err18083 = ccall(:VirtualProtect, stdcall, Cint,
            (Ptr{Cvoid}, Csize_t, UInt32, Ptr{UInt32}),
            addr, 4096, PAGE_EXECUTE_READWRITE, oldPerm)
        err18083 == 0 && Base.windowserror(:VirtualProtect)
    end
end

let buf = IOBuffer()
    printstyled(IOContext(buf, :color=>true), "foo", color=:red)
    @test startswith(String(take!(buf)), Base.text_colors[:red])
end

# Test that `printstyled` accepts non-string values, just as `print` does
let buf_color = IOBuffer()
    args = (3.2, "foo", :testsym)
    printstyled(IOContext(buf_color, :color=>true), args..., color=:red)
    buf_plain = IOBuffer()
    print(buf_plain, args...)
    expected_str = string(Base.text_colors[:red],
                          String(take!(buf_plain)),
                          Base.text_colors[:default])
    @test expected_str == String(take!(buf_color))
end

# Test that `printstyled` on multiline input prints the ANSI codes
# on each line
let buf_color = IOBuffer()
    str = "Two\nlines"
    printstyled(IOContext(buf_color, :color=>true), str; bold=true, color=:red)
    @test String(take!(buf_color)) == "\e[31m\e[1mTwo\e[22m\e[39m\n\e[31m\e[1mlines\e[22m\e[39m"
end

if stdout isa Base.TTY
    @test haskey(stdout, :color) == true
    @test haskey(stdout, :bar) == false
    @test (:color=>Base.have_color) in stdout
    @test (:color=>!Base.have_color) ∉ stdout
    @test stdout[:color] == get(stdout, :color, nothing) == Base.have_color
    @test get(stdout, :bar, nothing) === nothing
    @test_throws KeyError stdout[:bar]
end

@testset "`displaysize` on closed TTY #34620" begin
    Main.FakePTYs.with_fake_pty() do rawfd, _
        tty = open(rawfd)::Base.TTY
        @test displaysize(tty) isa Tuple{Integer,Integer}
        close(tty)
        @test_throws Base.IOError displaysize(tty)
    end
end

let
    global c_18711 = 0
    buf = IOContext(IOBuffer(), :hascontext => true)
    Base.with_output_color(:red, buf) do buf
        global c_18711
        get(buf, :hascontext, false) && (c_18711 += 1)
    end
    @test c_18711 == 1
end

let buf = IOBuffer()
    buf_color = IOContext(buf, :color => true)
    printstyled(buf_color, "foo", color=:red)
    # Check that we get back to normal text color in the end
    @test String(take!(buf)) == "\e[31mfoo\e[39m"

    # Check that boldness is turned off
    printstyled(buf_color, "foo"; bold=true, color=:red)
    @test String(take!(buf)) == "\e[31m\e[1mfoo\e[22m\e[39m"

    # Check that italic is turned off
    printstyled(buf_color, "foo"; italic=true, color=:red)
    @test String(take!(buf)) == "\e[31m\e[3mfoo\e[23m\e[39m"

    # Check that underline is turned off
    printstyled(buf_color, "foo"; color = :red, underline = true)
    @test String(take!(buf)) == "\e[31m\e[4mfoo\e[24m\e[39m"

    # Check that blink is turned off
    printstyled(buf_color, "foo"; color = :red, blink = true)
    @test String(take!(buf)) == "\e[31m\e[5mfoo\e[25m\e[39m"

    # Check that reverse is turned off
    printstyled(buf_color, "foo"; color = :red, reverse = true)
    @test String(take!(buf)) == "\e[31m\e[7mfoo\e[27m\e[39m"

    # Check that hidden is turned off
    printstyled(buf_color, "foo"; color = :red, hidden = true)
    @test String(take!(buf)) == "\e[31m\e[8mfoo\e[28m\e[39m"

    # Check that all options can be turned on simultaneously
    printstyled(buf_color, "foo"; color = :red, bold = true, italic = true, underline = true, blink = true, reverse = true, hidden = true)
    @test String(take!(buf)) == "\e[31m\e[1m\e[3m\e[4m\e[5m\e[7m\e[8mfoo\e[28m\e[27m\e[25m\e[24m\e[22m\e[23m\e[39m"
end

abstract type DA_19281{T, N} <: AbstractArray{T, N} end
Base.convert(::Type{Array{S, N}}, ::DA_19281{T, N}) where {S,T,N} = error()
x_19281 = [(), (1,)]
mutable struct Foo_19281
    f::Vector{Tuple}
    Foo_19281() = new(x_19281)
end

@testset "test this does not segfault #19281" begin
    @test Foo_19281().f[1] == ()
    @test Foo_19281().f[2] == (1,)
end

let
    x_notdefined = Ref{String}()
    @test !isassigned(x_notdefined)

    x_defined = Ref{String}("Test")
    @test isassigned(x_defined)
end

mutable struct Demo_20254
    arr::Array{String}
end

# these cause stack overflows and are a little flaky on CI, ref #20256
if Base.get_bool_env("JULIA_TESTFULL", false)
    function Demo_20254(arr::AbstractArray=Any[])
        Demo_20254(string.(arr))
    end

    _get_19433(x::NTuple{1}) = (something(x[1]),)
    _get_19433(xs::Vararg) = (something(xs[1]), _get_19433(xs[2:end])...)

    f_19433(f_19433, xs...) = f_19433(_get_19433(xs)...)

    @testset "test this does not crash, issue #19433 and #20254" begin
        @test_throws StackOverflowError Demo_20254()
        @test_throws StackOverflowError f_19433(+, 1, 2)
    end
end

# Test issue #19774 invokelatest fix.

# we define this in a module to allow rewriting
# rather than needing an extra eval.
module Issue19774
f(x) = 1
end

# First test the world issue condition.
let foo() = begin
        @eval Issue19774.f(x::Int) = 2
        return Issue19774.f(0)
    end
    @test foo() == 1    # We should be using the original function.
end

# Now check that invokelatest fixes that issue.
let foo() = begin
        @eval Issue19774.f(x::Int) = 3
        return Base.invokelatest(Issue19774.f, 0)
    end
    @test foo() == 3
end

# Check that the kwargs conditions also works
module Kwargs19774
f(x, y; z=0) = x * y + z
end

@test Kwargs19774.f(2, 3; z=1) == 7

let foo() = begin
        @eval Kwargs19774.f(x::Int, y::Int; z=3) = z
        return Base.invokelatest(Kwargs19774.f, 2, 3; z=1)
    end
    @test foo() == 1
end

module atinvokelatest
f(x) = 1
g(x, y; z=0) = x * y + z
mutable struct X; x; end
Base.getproperty(::X, ::Any) = error("overload me")
Base.setproperty!(::X, ::Any, ::Any) = error("overload me")
struct Xs
    xs::Vector{Any}
end
Base.getindex(::Xs, ::Any) = error("overload me")
Base.setindex!(::Xs, ::Any, ::Any) = error("overload me")
end

let call_test() = begin
        @eval atinvokelatest.f(x::Int) = 3
        return @invokelatest atinvokelatest.f(0)
    end
    @test call_test() == 3

    call_with_kws_test() = begin
        @eval atinvokelatest.g(x::Int, y::Int; z=3) = z
        return @invokelatest atinvokelatest.g(2, 3; z=1)
    end
    @test call_with_kws_test() == 1

    getproperty_test() = begin
        @eval Base.getproperty(x::atinvokelatest.X, f::Symbol) = getfield(x, f)
        x = atinvokelatest.X(nothing)
        return @invokelatest x.x
    end
    @test isnothing(getproperty_test())

    setproperty!_test() = begin
        @eval Base.setproperty!(x::atinvokelatest.X, f::Symbol, @nospecialize(v)) = setfield!(x, f, v)
        x = atinvokelatest.X(nothing)
        @invokelatest x.x = 1
        return x
    end
    x = setproperty!_test()
    @test getfield(x, :x) == 1

    getindex_test() = begin
        @eval Base.getindex(xs::atinvokelatest.Xs, idx::Int) = xs.xs[idx]
        xs = atinvokelatest.Xs(Any[nothing])
        return @invokelatest xs[1]
    end
    @test isnothing(getindex_test())

    setindex!_test() = begin
        @eval function Base.setindex!(xs::atinvokelatest.Xs, @nospecialize(v), idx::Int)
            xs.xs[idx] = v
        end
        xs = atinvokelatest.Xs(Any[nothing])
        @invokelatest xs[1] = 1
        return xs
    end
    xs = setindex!_test()
    @test xs.xs[1] == 1

    @testset "@invokelatest assignment syntax" begin
        A = zeros(Int, 2, 2)
        M = Any[0 0; 0 0]
        b = atinvokelatest.X(nothing)
        r = Ref(0)
        @invokelatest A[1, 2] = 99
        @test A == [0 99; 0 0]
        I = (2,)
        @invokelatest A[2, I...] = 5
        @test A == [0 99; 0 5]
        @invokelatest M[1] = (99, 2)
        @test M == [(99, 2) 0; 0 0]
        @test @invokelatest(Dict((1,) => :ok)[(1,)]) === :ok
        @invokelatest b.x = (1, 2)
        @test getfield(b, :x) == (1, 2)
        @invokelatest r[] = 42
        @test r[] == 42
    end
end

abstract type InvokeX end
Base.getproperty(::InvokeX, ::Symbol) = error("overload InvokeX")
Base.setproperty!(::InvokeX, ::Symbol, @nospecialize(v::Any)) = error("overload InvokeX")
mutable struct InvokeX2 <: InvokeX; x; end
Base.getproperty(x::InvokeX2, f::Symbol) = getfield(x, f)
Base.setproperty!(x::InvokeX2, f::Symbol, @nospecialize(v::Any)) = setfield!(x, f, v)

abstract type InvokeXs end
Base.getindex(::InvokeXs, ::Int) = error("overload InvokeXs")
Base.setindex!(::InvokeXs, @nospecialize(v::Any), ::Int) = error("overload InvokeXs")
struct InvokeXs2 <: InvokeXs
    xs::Vector{Any}
end
Base.getindex(xs::InvokeXs2, idx::Int) = xs.xs[idx]
Base.setindex!(xs::InvokeXs2, @nospecialize(v::Any), idx::Int) = xs.xs[idx] = v

@testset "@invoke macro" begin
    # test against `invoke` doc example
    let f(x::Real) = x^2
        f(x::Integer) = 1 + @invoke f(x::Real)
        @test f(2) == 5
    end

    let f1(::Integer) = Integer
        f1(::Real) = Real;
        f2(x::Real) = _f2(x)
        _f2(::Integer) = Integer
        _f2(_) = Real
        @test f1(1) === Integer
        @test f2(1) === Integer
        @test @invoke(f1(1::Real)) === Real
        @test @invoke(f2(1::Real)) === Integer
    end

    # when argument's type annotation is omitted, it should be specified as `Core.Typeof(x)`
    let f(_) = Any
        f(x::Integer) = Integer
        @test f(1) === Integer
        @test @invoke(f(1::Any)) === Any
        @test @invoke(f(1)) === Integer

        😎(x, y) = 1
        😎(x, ::Type{Int}) = 2
        # Without `Core.Typeof`, the first method would be called
        @test @invoke(😎(1, Int)) == 2
    end

    # handle keyword arguments correctly
    let f(a; kw1 = nothing, kw2 = nothing) = a + max(kw1, kw2)
        f(::Integer; kwargs...) = error("don't call me")

        @test_throws Exception f(1; kw1 = 1, kw2 = 2)
        @test 3 == @invoke f(1::Any; kw1 = 1, kw2 = 2)
    end

    # splatted arguments get the types of their elements
    let f(x, ys...; kw = 0) = (ys, kw)
        f(::Integer, ys...; kw = 0) = error("don't call me")
        @test @invoke(f(1::Any, ()...)) === ((), 0)
        @test @invoke(f(1::Any, (2, 3)...)) === ((2, 3), 0)
        @test @invoke(f(1::Any, [2, 3]...; kw = 1)) === ((2, 3), 1)
    end

    # additional syntax test
    let x = InvokeX2(nothing)
        @test_throws "overload InvokeX" @invoke (x::InvokeX).x
        @test isnothing(@invoke x.x)
        @test_throws "overload InvokeX" @invoke (x::InvokeX).x = 42
        @invoke x.x = 42
        @test 42 == x.x

        xs = InvokeXs2(Any[nothing])
        @test_throws "overload InvokeXs" @invoke (xs::InvokeXs)[1]
        @test isnothing(@invoke xs[1])
        @test_throws "overload InvokeXs" @invoke (xs::InvokeXs)[1] = 42
        @invoke xs[1] = 42
        @test 42 == xs.xs[1]
    end

    let A = zeros(Int, 2, 2), M = Any[0 0; 0 0], x = InvokeX2(nothing), r = Ref(0)
        @invoke (A::Matrix{Int})[1::Int, 2::Int] = 77::Int
        @test A == [0 77; 0 0]
        @invoke A[2, 1] = 55
        @test A == [0 77; 55 0]
        @invoke M[1] = (99, 2)
        @test M == [(99, 2) 0; 0 0]
        @test @invoke(Dict((1,) => :ok)[(1,)]) === :ok
        @invoke x.x = (1, 2)
        @test x.x == (1, 2)
        @invoke r[] = 42
        @test r[] == 42
    end
end

# Endian tests
# For now, we only support little endian.
# Add an `Sys.ARCH` test for big endian when/if we add support for that.
# Do **NOT** use `ENDIAN_BOM` to figure out the endianness
# since that's exactly what we want to test.
@test ENDIAN_BOM == 0x04030201
@test ntoh(0x1) == 0x1
@test hton(0x1) == 0x1
@test ltoh(0x1) == 0x1
@test htol(0x1) == 0x1
@test ntoh(0x102) == 0x201
@test hton(0x102) == 0x201
@test ltoh(0x102) == 0x102
@test htol(0x102) == 0x102
@test ntoh(0x1020304) == 0x4030201
@test hton(0x1020304) == 0x4030201
@test ltoh(0x1020304) == 0x1020304
@test htol(0x1020304) == 0x1020304
@test ntoh(0x102030405060708) == 0x807060504030201
@test hton(0x102030405060708) == 0x807060504030201
@test ltoh(0x102030405060708) == 0x102030405060708
@test htol(0x102030405060708) == 0x102030405060708

@testset "inline bug #18735" begin
    @noinline f(n) = n ? error() : Int
    g() = Union{f(true)}
    @test_throws ErrorException g()
end

include("testenv.jl")


let flags = Cmd(filter(a->!occursin("depwarn", a), collect(test_exeflags)))
    local cmd = `$test_exename $flags --depwarn=yes deprecation_exec.jl`
    run(cmd, devnull)
end

# PR #23664, make sure names don't get added to the default `Main` workspace
@test readlines(`$(Base.julia_cmd()) --startup-file=no -e 'foreach(println, names(Main))'`) == ["Base","Core","Main"]

# issue #26310
@test_warn "undeclared at import time" Core.eval(@__MODULE__, :(import .notdefined_26310__))
@test_warn "undeclared at import time" Core.eval(Main,        :(import ........notdefined_26310__))
@test_nowarn Core.eval(Main, :(import .Main))
@test_nowarn Core.eval(Main, :(import ....Main))

# issue #27239
using Base.BinaryPlatforms: HostPlatform, libc
@testset "strftime tests issue #27239" begin
    # change to non-Unicode Korean to test that it is properly transcoded into valid UTF-8
    korloc = ["ko_KR.EUC-KR", "ko_KR.CP949", "ko_KR.949", "Korean_Korea.949"]
    at_least_one_locale_found = false
    withlocales(korloc) do locale
        at_least_one_locale_found = true
        # Test both the default format and a custom formatting string
        for s in (Libc.strftime(0.0), Libc.strftime("%a %A %b %B %p %Z", 0))
            # Ensure that we always get valid UTF-8 back
            @test isvalid(s)

            # On `musl` it is impossible for `setlocale` to fail, it just falls back to
            # the default system locale, which on our buildbots is en_US.UTF-8.  We'll
            # assert that what we get does _not_ start with `Thu`, as that's what all
            # en_US.UTF-8 encodings would start with.
            # X-ref: https://musl.openwall.narkive.com/kO1vpTWJ/setlocale-behavior-with-missing-locales
            @test !startswith(s, "Thu") broken=(libc(HostPlatform()) == "musl")
        end
    end
    if !at_least_one_locale_found
        @warn "skipping stftime tests: no locale found for testing"
    end
end


using Base: @kwdef

@kwdef struct Test27970Typed
    a::Int
    b::String = "hi"
end

@kwdef struct Test27970Untyped
    a
end

@kwdef struct Test27970Empty end

@testset "No default values in @kwdef" begin
    @test Test27970Typed(a=1) == Test27970Typed(1, "hi")
    # Implicit type conversion (no assertion on kwarg)
    @test Test27970Typed(a=0x03) == Test27970Typed(3, "hi")
    @test_throws UndefKeywordError Test27970Typed()

    @test Test27970Untyped(a=1) == Test27970Untyped(1)
    @test_throws UndefKeywordError Test27970Untyped()

    # Just checking that this doesn't stack overflow on construction
    @test Test27970Empty() == Test27970Empty()
end

abstract type AbstractTest29307 end
@kwdef struct Test29307{T<:Integer} <: AbstractTest29307
    a::T=2
end

@testset "subtyped @kwdef" begin
    @test Test29307() == Test29307{Int}(2)
    @test Test29307(a=0x03) == Test29307{UInt8}(0x03)
    @test Test29307{UInt32}() == Test29307{UInt32}(2)
    @test Test29307{UInt32}(a=0x03) == Test29307{UInt32}(0x03)
end

@kwdef struct TestInnerConstructor
    a = 1
    TestInnerConstructor(a::Int) = (@assert a>0; new(a))
    function TestInnerConstructor(a::String)
        @assert length(a) > 0
        new(a)
    end
end

@testset "@kwdef inner constructor" begin
    @test TestInnerConstructor() == TestInnerConstructor(1)
    @test TestInnerConstructor(a=2) == TestInnerConstructor(2)
    @test_throws AssertionError TestInnerConstructor(a=0)
    @test TestInnerConstructor(a="2") == TestInnerConstructor("2")
    @test_throws AssertionError TestInnerConstructor(a="")
end

const outsidevar = 7
@kwdef struct TestOutsideVar
    a::Int=outsidevar
end
@test TestOutsideVar() == TestOutsideVar(7)

@kwdef mutable struct Test_kwdef_const_atomic
    a
    b::Int
    c::Int = 1
    const d
    const e::Int
    const f = 1
    const g::Int = 1
    @atomic h::Int
end

@testset "const and @atomic fields in @kwdef" begin
    x = Test_kwdef_const_atomic(a = 1, b = 1, d = 1, e = 1, h = 1)
    for f in fieldnames(Test_kwdef_const_atomic)
        @test getfield(x, f) == 1
    end
    @testset "const fields" begin
        @test_throws ErrorException x.d = 2
        @test_throws ErrorException x.e = 2
        @test_throws MethodError x.e = "2"
        @test_throws ErrorException x.f = 2
        @test_throws ErrorException x.g = 2
    end
    @testset "atomic fields" begin
        @test_throws ConcurrencyViolationError x.h = 1
        @atomic x.h = 1
        @test @atomic(x.h) == 1
        @atomic x.h = 2
        @test @atomic(x.h) == 2
    end
end

@kwdef struct Test_kwdef_lineinfo
    a::String
end
@testset "@kwdef constructor line info" begin
    for method in methods(Test_kwdef_lineinfo)
        @test method.file === Symbol(@__FILE__)
        @test ((@__LINE__)-6) ≤ method.line ≤ ((@__LINE__)-5)
    end
end
@kwdef struct Test_kwdef_lineinfo_sparam{S<:AbstractString}
    a::S
end
@testset "@kwdef constructor line info with static parameter" begin
    for method in methods(Test_kwdef_lineinfo_sparam)
        @test method.file === Symbol(@__FILE__)
        @test ((@__LINE__)-6) ≤ method.line ≤ ((@__LINE__)-5)
    end
end

module KwdefWithEsc
    const Int1 = Int
    const val1 = 42
    macro define_struct()
        quote
            @kwdef struct $(esc(:Struct))
                a
                b = val1
                c::Int1
                d::Int1 = val1

                $(esc(quote
                    e
                    f = val2
                    g::Bool1
                    h::Bool1 = val2
                end))

                $(esc(:(i = val2)))
                $(esc(:(j::Bool1)))
                $(esc(:(k::Bool1 = val2)))

                l::$(esc(:Bool1))
                m::$(esc(:Bool1)) = $(esc(:val2))

                n = $(esc(:val2))
                o::Int1 = $(esc(:val2))

                $(esc(:p))
                $(esc(:q)) = val1
                $(esc(:s))::Int1
                $(esc(:t))::Int1 = val1
            end
        end
    end
end

module KwdefWithEsc_TestModule
    using ..KwdefWithEsc
    const Bool1 = Bool
    const val2 = true
    KwdefWithEsc.@define_struct()
end
@test isdefined(KwdefWithEsc_TestModule, :Struct)
@test fieldnames(KwdefWithEsc_TestModule.Struct) ==
    (:a, :b, :c, :d, :e, :f, :g, :h, :i, :j, :k, :l, :m, :n, :o, :p, :q, :s, :t)
@test fieldtypes(KwdefWithEsc_TestModule.Struct) ==
    (Any, Any, Int, Int, Any, Any, Bool, Bool, Any, Bool, Bool, Bool, Bool, Any,
     Int, Any, Any, Int, Int)
@test KwdefWithEsc_TestModule.Struct(
    ; a='a',c=0,e='e',g=true,j=true,l=true,p='p',s=0) isa KwdefWithEsc_TestModule.Struct

@testset "exports of modules" begin
    @testset "$mod" for (_, mod) in Base.loaded_modules
        mod === Main && continue # Main exports everything
        @testset "$v" for v in names(mod)
            isdefined(mod, v) || @error "missing $v in $mod"
            @test isdefined(mod, v)
        end
    end
end

@testset "ordering UUIDs" begin
    a = Base.UUID("dbd321ed-e87e-4f33-9511-65b7d01cdd55")
    b = Base.UUID("2832b20a-2ad5-46e9-abb1-2d20c8c31dd3")
    @test isless(b, a)
    @test sort([a, b]) == [b, a]
end

@testset "UUID display" begin
    a = Base.UUID("dbd321ed-e87e-4f33-9511-65b7d01cdd55")
    @test repr(a) == "$(Base.UUID)(\"dbd321ed-e87e-4f33-9511-65b7d01cdd55\")"
end

@testset "Libc.rand" begin
    low, high = extrema(Libc.rand(Float64) for i=1:10^4)
    # these fail with probability 2^(-10^4) ≈ 5e-3011
    @test 0 ≤ low < 0.5
    @test 0.5 < high < 1
end

# Pointer 0-arg constructor
@test Ptr{Cvoid}() == C_NULL

@testset "Pointer to unsigned/signed integer" begin
    # assuming UInt and Ptr have the same size
    @assert sizeof(UInt) == sizeof(Ptr{Nothing})
    uint = UInt(0x12345678)
    sint = signed(uint)
    ptr = reinterpret(Ptr{Nothing}, uint)
    @test unsigned(ptr) === uint
    @test signed(ptr) === sint
end

# Finalizer with immutable should throw
@test_throws ErrorException finalizer(x->nothing, 1)
@test_throws ErrorException finalizer(C_NULL, 1)

# FIXME: Issue #57103 Test is specific to Stock GC
@static if Base.USING_STOCK_GC
@testset "GC utilities" begin
    GC.gc()
    GC.gc(true); GC.gc(false)

    GC.safepoint()

    mktemp() do tmppath, _
        open(tmppath, "w") do tmpio
            redirect_stderr(tmpio) do
                GC.enable_logging(true)
                @test GC.logging_enabled()
                GC.gc()
                GC.enable_logging(false)
                @test !GC.logging_enabled()
            end
        end
        @test occursin("GC: pause", read(tmppath, String))
    end
end
end

@testset "fieldtypes Module" begin
    @test fieldtypes(Module) === ()
end


@testset "issue #28188" begin
    @test `$(@__FILE__)` == let file = @__FILE__; `$file` end
end

# Test that read fault on a prot-none region does not incorrectly give
# ReadOnlyMemoryError, but rather crashes the program
const MAP_ANONYMOUS_PRIVATE = Sys.isbsd() ? 0x1002 : 0x22
let script = """
        let ptr = Ptr{Cint}(ccall(:jl_mmap, Ptr{Cvoid},
                                  (Ptr{Cvoid}, Csize_t, Cint, Cint, Cint, Int),
                                  C_NULL, 16*1024, 0, $MAP_ANONYMOUS_PRIVATE, -1, 0))
            try
                unsafe_load(ptr)
            catch e
                println(e)
            end
        end
    """
    cmd = if Sys.isunix()
        # Set the maximum core dump size to 0 to keep this expected crash from
        # producing a (and potentially overwriting an existing) core dump file
        `sh -c "ulimit -c 0; $(Base.shell_escape(Base.julia_cmd())) -e $(Base.shell_escape(script))"`
    else
        `$(Base.julia_cmd()) -e $script`
    end
    p = run(ignorestatus(cmd), devnull, stdout, devnull)
    if p.termsignal == 0
        Sys.isunix() ? @test(p.exitcode ∈ (128+7, 128+10, 128+11)) : @test(p.exitcode != 0) # expect SIGBUS (7 on BSDs or 10 on Linux) or SIGSEGV (11)
    else
        @test(p.termsignal ∈ (7, 10, 11))
    end
end

# issue #41656
run(`$(Base.julia_cmd()) -e 'isempty(x) = true'`)

function treshape59278(X::AbstractArray, n, m)
    Y = reshape(X, n, m)
    Y .= 1.0
    return X
end

# a function that allocates iff no constprop
@inline maybealloc59278(n, _) = ntuple(i->rand(), n)

# allocates once per iteration; the result escapes so it cannot be optimized away
const alloc_sink_fastpath = Ref{Any}(nothing)
@noinline function allocs_inlined_fastpath(n)
    for i in 1:n
        alloc_sink_fastpath[] = Ref{Int}(i)
    end
    nothing
end

@testset "Base/timing.jl" begin
    @test Base.jit_total_bytes() >= 0

    # sanity check `@allocations` returns what we expect in some very simple cases.
    @test (() -> @allocations "a")() == 0
    "a" * Base.inferencebarrier("b")
    @test (() -> @allocations "a" * Base.inferencebarrier("b"))() == 1
    # test that you can grab the value from @allocated
    @allocated _x = 1+2
    @test _x === 3

    # test `@allocated` works for dotted operations
    @test (@allocated 1 .+ 1) == 0

    n, m = 10, 20
    X = rand(n, m)
    treshape59278(X, n, m)
    # test that @allocated and @allocations are consistent about whether anything was
    # allocated in a case where the compiler can sometimes remove an allocation
    # https://github.com/JuliaLang/julia/issues/58634#issuecomment-2940840651
    @test ((@allocated treshape59278(X, n, m))==0) == ((@allocations treshape59278(X, n, m))==0)
    # TODO: would be nice to have but not yet reliable
    #@test ((@allocated begin treshape59278(X, n, m) end)==0) == ((@allocations begin treshape59278(X, n, m) end)==0)

    # test that `@allocations` counts the expected number of allocations (even on fastpaths)
    @test (@allocations allocs_inlined_fastpath(1000)) >= 1000

    # test that all wrapped allocations are counted and constprop is not done
    @test (@allocated @noinline maybealloc59278(10, [])) > (@allocated maybealloc59278(10, 0)) > 0
    # but if you wrap it in another function it can be constprop'd
    @test (@allocated (()->maybealloc59278(10, []))()) == 0

    _lock_conflicts, _nthreads = eval(Meta.parse(read(`$(Base.julia_cmd()) -tauto -E '
        _lock_conflicts = @lock_conflicts begin
            l = ReentrantLock()
            Threads.@threads for i in 1:Threads.nthreads()
                 lock(l) do
                    sleep(1)
                end
            end
        end
        _lock_conflicts,Threads.nthreads()
    '`, String)))
    @test _lock_conflicts > 0 skip=(_nthreads < 2) # can only test if the worker can multithread

    # Test the output of `format_bytes()`
    inputs = [(factor * (Int64(1000)^e),binary) for binary in (false,true), factor in (1,2), e in 0:6][:]
    expected_output = ["1 byte", "1 byte", "2 bytes", "2 bytes", "1.000 kB", "1000 bytes", "2.000 kB", "1.953 KiB",
                        "1.000 MB", "976.562 KiB", "2.000 MB", "1.907 MiB", "1.000 GB", "953.674 MiB",
                        "2.000 GB", "1.863 GiB", "1.000 TB", "931.323 GiB", "2.000 TB", "1.819 TiB",
                        "1.000 PB", "909.495 TiB", "2.000 PB", "1.776 PiB", "1000.000 PB", "888.178 PiB",
                        "2000.000 PB", "1776.357 PiB"]
    for ((n, binary), expected) in zip(inputs, expected_output)
        @test Base.format_bytes(n; binary) == expected
    end
    @test Base.format_bytes(1023) == "1023 bytes"
    @test Base.format_bytes(1024^2) == "1.000 MiB"
    @test Base.format_bytes(-1) == "-1 bytes"
    @test Base.format_bytes(-2048) == "-2.000 KiB"
    @test Base.format_bytes(0.5) == "0.500 bytes"
end

@testset "in_finalizer" begin
    @test !GC.in_finalizer()

    in_fin = Ref{Any}()
    wait(@async begin
        r = Ref(1)
        finalizer(r) do _
            in_fin[] = GC.in_finalizer()
        end
        nothing
    end)
    GC.gc(true); yield()
    @test in_fin[]
end

@testset "Base docstrings" begin
    undoc = Docs.undocumented_names(Base)
    @test_broken isempty(undoc)
    @test isempty(setdiff(undoc, [:BufferStream, :CanonicalIndexError, :CapturedException, :Filesystem, :IOServer, :InvalidStateException, :Order, :PipeEndpoint, :ScopedValues, :Sort, :TTY, :AtomicMemoryRef, :Exception, :GenericMemoryRef, :GlobalRef, :IO, :AnyType, :LineNumberNode, :MemoryRef, :Method, :SegmentationFault, :TypeEq, :TypeVar, :arrayref, :arrayset, :arraysize, :const_arrayref]))
end

exported_names(m) = filter(s -> Base.isexported(m, s), names(m))
@testset "Base re-exports Core" begin
    @test issubset(exported_names(Core), exported_names(Base))
end

@testset "Base.Libc docstrings" begin
    @test isempty(Docs.undocumented_names(Libc))
end

@testset "Silenced missed transformations" begin
    # Ensure the WarnMissedTransformationsPass is not on by default
    src = """
        @noinline iteration(i) = (@show(i); return nothing)
        @eval function loop_unroll_full_fail(N)
            for i in 1:N
              iteration(i)
              \$(Expr(:loopinfo, (Symbol("llvm.loop.unroll.full"), 1)))
          end
       end
       loop_unroll_full_fail(3)
    """
    out_err = mktemp() do _, f
        run(`$(Base.julia_cmd()) -e "$src"`, devnull, devnull, f)
        seekstart(f)
        read(f, String)
    end
    @test !occursin("loop not unrolled", out_err)
end

let errs = IOBuffer()
    run(`$(Base.julia_cmd()) -e '
        using Test
        @test !isempty(Core.methodtable.backedges)
        Base.Experimental.disable_new_worlds()
        @test_throws "disable_new_worlds" @eval f() = 1
        @test isempty(Core.methodtable.backedges)
        @test_throws "disable_new_worlds" Base.delete_method(which(+, (Int, Int)))
        @test 1+1 == 2
        using Dates
        '`, devnull, stdout, errs)
    @test occursin("disable_new_worlds", String(take!(errs)))
end

# every library the runtime loads from this installation must be declared
@testset "Base.Linking.runtime_libraries" begin
    libs = Base.Linking.runtime_libraries()
    @test !isempty(libs)
    @test allunique(libs)
    @test all(isabspath, libs)
    @test all(isfile, libs)
    root = normpath(Sys.BINDIR, "..")
    @test all(p -> startswith(p, root), libs)
    for name in ("libjulia", "libjulia-internal")
        name = Base.isdebugbuild() ? name * "-debug" : name
        @test any(p -> first(Base.BinaryPlatforms.parse_dl_name_version(basename(p))) == name, libs)
    end
    nocodegen = Base.Linking.runtime_libraries(; optional_components=())
    @test issubset(nocodegen, libs)
    @test !any(p -> startswith(basename(p), "libLLVM") || startswith(basename(p), "libjulia-codegen"), nocodegen)
    # unknown components are rejected
    @test_throws ArgumentError Base.Linking.runtime_libraries(; optional_components=(:codgen,))

    # `library_files` matches whole names, not prefixes
    internal = "libjulia-internal" * (Base.isdebugbuild() ? "-debug" : "")
    @test !isempty(Base.Linking.library_files(internal))
    @test issubset(Base.Linking.library_files(internal), libs)
    @test Base.Linking.library_files("libthis-is-not-shipped-anywhere") == String[]
    @test allunique(Base.Linking.library_files(["libjulia", "libjulia"]))
    for name in ("libz", "libgmp", "libjulia")
        files = basename.(Base.Linking.library_files(name))
        @test all(f -> Base.BinaryPlatforms.parse_dl_name_version(f)[1] == name, files)
    end

    # a missing required library is an error
    listings = Base.Linking.library_listings()
    @test_throws "installation is incomplete" Base.Linking.resolve_libraries(["libnope"], String[], listings)

    # a fresh process, so libraries other tests loaded (e.g. `libccalltest`) don't count
    script = """
        declared = Set(basename.(Base.Linking.runtime_libraries()))
        root = normpath(Sys.BINDIR, "..")
        image = normpath(Base.unsafe_string(Base.JLOptions().image_file))
        for lib in Base.Libc.Libdl.dllist()
            occursin(string('.', Base.Libc.Libdl.dlext), basename(lib)) || continue
            path = normpath(lib)
            startswith(path, root) || continue # provided by the system, not ours to ship
            path == image && continue # the system image is not a runtime library
            basename(path) in declared || println(path)
        end
    """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == ""
end

@testset "`@constprop`, `@assume_effects` handling of an unknown setting" begin
    for x ∈ ("constprop", "assume_effects")
        try
            eval(Meta.parse("Base.@$x :unknown f() = 3"))
            error("unexpectedly reached")
        catch e
            e::LoadError
            @test e.error isa ArgumentError
        end
    end
end

# Interrupt (SIGINT/Ctrl-C) delivery: an interrupt must reach user code, not be
# swallowed by (or crash) the internal scheduler task (issue #58689).
if Sys.islinux()
    const SYS_rrcall_check_presence = 1008
    running_under_rr() = 0 == ccall(:syscall, Int,
        (Int, Int, Int, Int, Int, Int, Int),
        SYS_rrcall_check_presence, 0, 0, 0, 0, 0, 0)
else
    running_under_rr() = false
end
# rr emulates signal delivery and does not interrupt blocking syscalls the way a
# real SIGINT does, so these tests do not pass under it (the sleeping subprocess
# never observes the InterruptException).
if !Sys.iswindows() && !running_under_rr()
    # "Internal Task ERROR" is uppercased by `emphasize` when color is off
    has_internal_err(s) = occursin(r"internal task error"i, s)
    expect_output(output, pat; timeout=60) =
        timedwait(() -> occursin(pat, output[]), timeout) === :ok
    # The bare executable, not julia_cmd(): these tests probe SIGINT delivery,
    # not the flag matrix, and the suite's `--check-bounds=yes` would make the
    # child recompile the code paths whose timing they depend on.
    interrupt_test_exe() = joinpath(Sys.BINDIR, Base.julia_exename())
    function spawn_interrupt_test_repl()
        exe = interrupt_test_exe()
        cmd = addenv(`$exe -q -i --startup-file=no`, Dict("TERM" => "dumb"))
        pts, ptm = Main.FakePTYs.open_fake_pty()
        p = run(cmd, pts, pts, pts; wait=false)
        Base.close_stdio(pts)
        output = Ref("")
        @async try
            while !eof(ptm)
                output[] *= String(readavailable(ptm))
            end
        catch
        end
        return p, ptm, output
    end
    function cleanup_interrupt_test_repl(p, ptm)
        process_running(p) && kill(p, Base.SIGKILL)
        close(ptm)
        wait(p)
    end

    @testset "SIGINT at idle REPL prompt" begin
        p, ptm, output = spawn_interrupt_test_repl()
        try
            @test expect_output(output, "julia>")
            write(ptm, "println(\"READY_\", 1+1)\n")
            @test expect_output(output, "READY_2")
            sleep(2) # best-effort: let the thread park; the checks below do not depend on it
            kill(p, 2) # SIGINT
            # SIGINT aborts any in-flight input line, so retry with distinct markers
            alive = false
            # generous horizon: this asserts the session SURVIVES the press,
            # not its latency - a cold session (first spawns after a build,
            # slow CI hosts) can lag the first responses behind compilation
            for attempt in 1:4
                write(ptm, "println(\"CHECK$(attempt)_\", 1+1)\n")
                if expect_output(output, "CHECK$(attempt)_2"; timeout=30)
                    alive = true
                    break
                end
            end
            if !alive && process_running(p)
                # collect diagnostics into the CI log: SIGQUIT makes the
                # session dump all task backtraces onto the pty
                kill(p, 3)
                sleep(10)
                println(stderr, "idle-SIGINT session unresponsive; transcript tail:\n",
                        last(output[], 16000))
            end
            @test alive
            @test process_running(p)
            @test !has_internal_err(output[])
        catch
            sleep(1) # let the exit status arrive
            println(stderr, "idle-SIGINT session failed: ", p, "; transcript tail:\n",
                    last(output[], 16000))
            rethrow()
        finally
            cleanup_interrupt_test_repl(p, ptm)
        end
    end

    @testset "SIGINT during REPL evaluation of a sleep loop" begin
        p, ptm, output = spawn_interrupt_test_repl()
        try
            @test expect_output(output, "julia>")
            # compile the error-display path up front; on a loaded machine doing it
            # lazily can delay the InterruptException output past the timeout below
            write(ptm, "error(\"warmup_display\")\n")
            # the pty echoes the input line (which also contains "warmup_display"),
            # so wait for the error display to finish and the prompt to return
            @test expect_output(output, r"ERROR.*warmup_display.*julia>"s)
            # the marker is split so the pty echo of the input line does not match it
            write(ptm, "println(\"LOOP\", \"START\"); while true; sleep(0.05); end\n")
            @test expect_output(output, "LOOPSTART")
            # ^C is delivered as a cancellation request (InterruptException is
            # what packages may still rethrow it as); a single SIGINT can be
            # missed on a loaded machine, so resend until it surfaces
            interrupted = false
            for _ in 1:5
                kill(p, 2) # SIGINT
                if expect_output(output, r"InterruptException|CancellationRequest"; timeout=10)
                    interrupted = true
                    break
                end
            end
            @test interrupted
            @test !has_internal_err(output[])
            @test process_running(p)
            write(ptm, "println(\"CHECK_\", 1+1)\n")
            @test expect_output(output, "CHECK_2"; timeout=30)
        finally
            cleanup_interrupt_test_repl(p, ptm)
        end
    end

    @testset "SIGINT to a non-interactive process blocked in sleep" begin
        # Synchronize on a readiness marker printed from user code (proving the
        # runtime is up and the SIGINT handler is armed) rather than a racy fixed
        # sleep. See the "SIGINFO/SIGUSR1 profile triggering" test in
        # stdlib/Profile for the same pattern.
        script = """
            println(stderr, "READY")
            sleep(600)
            """
        iob = Base.BufferStream() # unbounded buffer, so we can read after exit
        p = run(`$(interrupt_test_exe()) --startup-file=no -e $script`, devnull, devnull, iob; wait=false)
        reader = @async try # monitor task to set EOF on iob after p exits
            wait(p)
        finally
            closewrite(iob)
        end
        try
            @test readline(iob) == "READY"
            # A press can be missed (even 1.11 needed a 2nd SIGINT here), so
            # resend until the interrupt visibly arrives: the child starts
            # reporting it on stderr, or exits. Stop pressing then - a repeat
            # press would only cancel the report in progress - and allow the
            # report and exit a generous amount of time on a loaded machine.
            arrived() = bytesavailable(iob) > 0 || process_exited(p)
            for _ in 1:5
                kill(p, 2) # SIGINT
                timedwait(arrived, 10) === :ok && break
            end
            @test arrived()
            @test timedwait(() -> process_exited(p), 120) === :ok
            process_running(p) && kill(p, Base.SIGKILL) # so the reader below terminates
            wait(reader) # wait for iob to reach EOF
            err = read(iob, String)
            # ^C is delivered as a cancellation request (InterruptException is
            # what packages may still rethrow it as). If an early press was only
            # slow to show, a later one may still cancel the report itself - the
            # fallback note is an acceptable outcome.
            @test occursin(r"InterruptException|CancellationRequest|displaying the error report failed", err)
            @test !has_internal_err(err)
        finally
            process_running(p) && kill(p, Base.SIGKILL)
            wait(p)
        end
    end
end

# Base.Experimental.Contracts: out-of-line `@contract`/`@axiom`, static verifier, soundness regressions, and Base @inbounds auditing
@testset "Base.Experimental.Contracts" begin
    @test isempty(Test.detect_closure_boxes(Base.Experimental.Contracts))
    @test isempty(Test.detect_closure_boxes(Base.Experimental.Contracts._verifier_module()))
    @test !isdefined(Base.Experimental.Contracts, :invoke_verified)
    @test !isdefined(Base.Experimental.Contracts, Symbol("@spec"))
    @test !isdefined(Base.Experimental.Contracts, Symbol("@snapshot"))
    @test !isdefined(Base.Experimental.Contracts, Symbol("@assume"))
    @test !isdefined(Base.Experimental.Contracts, Symbol("@contract_level"))
    @test !isdefined(Base.Experimental.Contracts, :PreconditionError)
    @test !isdefined(Base.Experimental.Contracts, :PostconditionError)
    @test !isdefined(Base.Experimental.Contracts, :disjoint)
    @test !isdefined(Base.Experimental.Contracts, :check_contract_cycles)

    m_test = Module(:_ContractsUnitTestMod)
    Core.eval(m_test, :(using Test, Base.Experimental.Contracts))
    Core.eval(m_test, quote
        # Plain Julia definitions + out-of-line `@contract`
        clamped_add(x::Int, y::Int) = x + max(y, 0)
        @contract clamped_add(x::Int, y::Int) begin
            @requires x >= 0
            @ensures r -> r >= x
        end

        function push_unique!(v::Vector{Int}, x::Int)
            x in v || push!(v, x)
            return v
        end
        @contract push_unique!(v::Vector{Int}, x::Int) begin
            @ensures length(v) <= @old(length(v)) + 1
            @ensures x in v
        end

        my_divrem(a::Int, b::Int) = (div(a, b), rem(a, b))
        @contract my_divrem(a::Int, b::Int) begin
            @requires b != 0
            @ensures ((q, r),) -> q * b + r == a
        end

        # Bare multi-arg `(q, r) -> ...` is rejected with standard Julia destructuring hint
        bare_err = try
            Core.eval(@__MODULE__, quote
                _bad_bare_tuple(a::Int, b::Int) = (a, b)
                @contract _bad_bare_tuple(a::Int, b::Int) begin
                    @ensures (q, r) -> q + r == a
                end
            end)
            nothing
        catch e
            e
        end
        @test bare_err isa LoadError && bare_err.error isa ContractDefinitionError
        @test occursin("((q, r),) ->", bare_err.error.msg)

        # Clean `ClauseMeta.expr_str` (no LineNumberNode / `begin ... end` clutter, `@old(...)` preserved intact)
        @test contract_of(which(clamped_add, (Int, Int))).ensures[1].expr_str == "r -> r >= x"
        @test contract_of(which(my_divrem, (Int, Int))).ensures[1].expr_str == "((q, r),) -> q * b + r == a"
        @test contract_of(which(push_unique!, (Vector{Int}, Int))).ensures[1].expr_str == "length(v) <= @old(length(v)) + 1"

        # Predicate functions are stored directly on `ClauseMeta` (no symbol lookup)
        @test contract_of(which(clamped_add, (Int, Int))).ensures[1].pred_fn isa Function

        # Tail-call forwarder must not inherit callee contract
        tail_callee(x::Int) = x + 1
        @contract tail_callee(x::Int) @requires(x > 0)
        tail_caller(x::Int) = tail_callee(x)
        @test contract_of(which(tail_caller, (Int,))) === nothing

        # Inherited contracts & `inherit=false` opt-out
        abs_iface(x::Real) = abs(x)
        @contract abs_iface(x::Real) begin
            @ensures r -> r >= 0
        end
        abs_iface(x::Int) = x
        abs_iface(x::Int32) = x
        @contract inherit=false "signed passthrough" abs_iface(x::Int32) begin
            @ensures r -> r == x
        end
        inh_int = inherited_contracts(which(abs_iface, (Int,)))
        @test length(inh_int) == 1 && inh_int[1].first === which(abs_iface, (Real,))
        meta_i32 = contract_of(which(abs_iface, (Int32,)))
        @test meta_i32 !== nothing && !meta_i32.inherit && meta_i32.inherit_reason == "signed passthrough"
        @test !meta_i32.is_axiom

        # Callable struct with `where T`
        struct _ScaledAdder{T}
            offset::T
        end
        (s::_ScaledAdder{T})(x::T) where {T<:Integer} = x + s.offset
        @contract (s::_ScaledAdder{T})(x::T) where {T<:Integer} begin
            @requires x >= zero(T) && s.offset >= zero(T)
            @ensures r -> r >= s.offset
        end
        @test contract_of(which(_ScaledAdder(10), (Int,))).has_self_param
        @test _ScaledAdder(10)(5) == 15

        # Own-only `@axiom` (dies on method redefinition)
        raw_abs(x::Int) = x < 0 ? -x : x
        @axiom raw_abs(x::Int) begin
            @requires x > typemin(Int)
            @ensures r -> r >= 0
        end
        ax_meta = contract_of(which(raw_abs, (Int,)))
        @test ax_meta !== nothing && ax_meta.is_axiom
        Core.eval(@__MODULE__, :(raw_abs(x::Int) = abs(x)))
        @test contract_of(which(raw_abs, (Int,))) === nothing

        # `@contract` survives method redefinition and re-verifies against the new body!
        redef_clamp(x::Int, lo::Int, hi::Int) = x < lo ? lo : (x > hi ? hi : x)
        @contract redef_clamp(x::Int, lo::Int, hi::Int) begin
            @requires lo <= hi
            @ensures r -> lo <= r <= hi
        end
        @test_verified redef_clamp(Int, Int, Int)
        Core.eval(@__MODULE__, :(redef_clamp(x::Int, lo::Int, hi::Int) = x))
        @test contract_of(which(redef_clamp, (Int, Int, Int))) !== nothing
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(redef_clamp, (Int, Int, Int)).obligations)

        # Exact-signature, kwarg, Revise same-file redefinition, and cross-module duplicate guards
        plain_real(x::Real) = x
        @test_throws ContractDefinitionError Core.eval(@__MODULE__, quote
            @contract plain_real(x::Int) begin
                @requires x >= 0
            end
        end)
        @test_throws LoadError Core.eval(@__MODULE__, quote
            @contract plain_real(x::Real; k::Int=1) begin
                @requires x >= 0
            end
        end)
        # Same `(mod, file)` redefinition succeeds for Revise even when line shifts
        @test Core.eval(@__MODULE__, quote
            @contract clamped_add(x::Int, y::Int) begin
                @requires x >= 0
                @ensures r -> r >= x
            end
        end) === which(clamped_add, (Int, Int))
        # Conflicting `@axiom` on an already `@contract`-ed method is rejected
        @test_throws ContractDefinitionError Core.eval(@__MODULE__, quote
            @axiom clamped_add(x::Int, y::Int) begin
                @requires x >= 0
            end
        end)

        # Motivating verified kernels (plain Julia functions + out-of-line `@contract`)
        function perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int})
            for i in eachindex(y, perm)
                @inbounds y[i] = x[perm[i]]
            end
            return y
        end
        @contract perm_gather!(y::Vector{Float64}, x::Vector{Float64}, perm::Vector{Int}) begin
            @requires checkbounds(Bool, x, perm)
            @ensures length(y) == @old(length(y))
        end

        function perm_gather_int_alias!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int})
            for i in eachindex(y, perm)
                @inbounds y[i] = x[perm[i]]
            end
            return y
        end
        @contract perm_gather_int_alias!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int}) begin
            @requires checkbounds(Bool, x, perm)
        end

        function perm_gather_int_noalias!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int})
            for i in eachindex(y, perm)
                @inbounds y[i] = x[perm[i]]
            end
            return y
        end
        @contract perm_gather_int_noalias!(y::Vector{Int}, x::Vector{Int}, perm::Vector{Int}) begin
            @requires checkbounds(Bool, x, perm) && !Base.mightalias(y, perm)
        end

        function slice_sum(A::Vector{Float64}, ifirst::Int, ilast::Int)
            s = @inbounds A[ifirst]
            for i in ifirst:ilast
                s += @inbounds A[i]
            end
            return s
        end
        @contract slice_sum(A::Vector{Float64}, ifirst::Int, ilast::Int) begin
            @requires 1 <= ifirst && ifirst <= ilast && ilast <= length(A)
        end

        function csc_col_dot(nzval::Vector{Float64}, rowval::Vector{Int}, x::Vector{Float64}, c1::Int, c2::Int)
            acc = 0.0
            for k in c1:c2
                @inbounds acc += nzval[k] * x[rowval[k]]
            end
            return acc
        end
        @contract csc_col_dot(nzval::Vector{Float64}, rowval::Vector{Int}, x::Vector{Float64}, c1::Int, c2::Int) begin
            @requires checkbounds(Bool, x, rowval) && 1 <= c1 && c2 <= length(rowval) && length(rowval) <= length(nzval)
        end

        function clamped_get(v::Vector{Float64}, i::Int)
            j = i < 1 ? 1 : (i > length(v) ? length(v) : i)
            return @inbounds v[j]
        end
        @contract clamped_get(v::Vector{Float64}, i::Int) begin
            @requires 1 <= length(v)
        end

        rep_pg = @test_verified perm_gather!(Vector{Float64}, Vector{Float64}, Vector{Int})
        @test contract_of(which(perm_gather!, (Vector{Float64}, Vector{Float64}, Vector{Int}))).ensures[1].expr_str == "length(y) == @old(length(y))"
        @test any(o -> o.kind === :ensures && o.status === :proved, rep_pg.obligations)
        @test_verified perm_gather_int_noalias!(Vector{Int}, Vector{Int}, Vector{Int})
        @test_verified slice_sum(Vector{Float64}, Int, Int)
        @test_verified csc_col_dot(Vector{Float64}, Vector{Int}, Vector{Float64}, Int, Int)
        @test csc_col_dot([2.0, 3.0], [1, 2], [10.0, 20.0], 1, 2) == 80.0
        @test csc_col_dot([2.0, 3.0], [1, 2], [10.0, 20.0], 3, 2) == 0.0
        @test_verified clamped_get(Vector{Float64}, Int)

        # Static `@old(length(y))` MUST fail when `y` is resized via `push!`
        bad_old_len_push!(y::Vector{Float64}) = (push!(y, 1.0); y)
        @contract bad_old_len_push!(y::Vector{Float64}) begin
            @ensures length(y) == @old(length(y))
        end
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(bad_old_len_push!, (Vector{Float64},)).obligations)

        # Bottom-up modular verification (no inlining!)
        m_clamp(x::Int, lo::Int, hi::Int) = x < lo ? lo : (x > hi ? hi : x)
        @contract m_clamp(x::Int, lo::Int, hi::Int) begin
            @requires lo <= hi
            @ensures r -> lo <= r <= hi
        end
        m_broken_clamp(x::Int, lo::Int, hi::Int) = x
        @contract m_broken_clamp(x::Int, lo::Int, hi::Int) begin
            @requires lo <= hi
            @ensures r -> lo <= r <= hi
        end
        @noinline function m_bin(x::Int, lo::Int, hi::Int, nbins::Int)
            c = x < lo ? lo : (x > hi ? hi : x)
            idx = div((c - lo) * nbins, hi - lo + 1) + 1
            return idx < 1 ? 1 : (idx > nbins ? nbins : idx)
        end
        @contract m_bin(x::Int, lo::Int, hi::Int, nbins::Int) begin
            @requires lo < hi && nbins >= 1
            @ensures b -> 1 <= b <= nbins
        end
        function m_hist!(counts::Vector{Int}, data::Vector{Int}, lo::Int, hi::Int)
            for x in data
                b = m_bin(x, lo, hi, length(counts))
                @inbounds counts[b] += 1
            end
            return counts
        end
        @contract m_hist!(counts::Vector{Int}, data::Vector{Int}, lo::Int, hi::Int) begin
            @requires lo < hi && !isempty(counts)
        end
        m_bad_caller(x::Int, lo::Int, hi::Int, nbins::Int) = m_bin(x, lo, hi, nbins)

        @test_verified m_clamp(Int, Int, Int)
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(m_broken_clamp, (Int, Int, Int)).obligations)
        @test_verified m_bin(Int, Int, Int, Int)
        @test_verified m_hist!(Vector{Int}, Vector{Int}, Int, Int)
        @test any(o -> o.kind === :callee_requires && o.status === :failed, verify(m_bad_caller, (Int, Int, Int, Int)).obligations)

        # Fail-closed `@test_verified`: rejects skipped `:ensures` unless `allow_skipped=true`
        my_isqrt(n::Int) = isqrt(n)
        @contract my_isqrt(n::Int) begin
            @requires n >= 0
            @ensures r -> r * r <= n && (r + 1) * (r + 1) > n
        end
        rep_isqrt = verify(my_isqrt, (Int,))
        @test any(o -> o.kind === :ensures && o.status === :skipped, rep_isqrt.obligations)
        @test_throws ErrorException @test_verified my_isqrt(Int)
        @test_verified allow_skipped=true my_isqrt(Int)

        # `check_rcjulia` rejects `:invoke` non-termination even alongside `checkbounds(Bool, ...)`
        @noinline function s_nonterm_invoked(x::Vector{Float64})
            i = 1
            while i > 0
                i += 1
            end
            return i == 0
        end
        s_rcjulia_invoke_bypass(x::Vector{Float64}, perm::Vector{Int}) = length(x)
        @contract s_rcjulia_invoke_bypass(x::Vector{Float64}, perm::Vector{Int}) begin
            @requires checkbounds(Bool, x, perm) && s_nonterm_invoked(x)
        end
        rep_rc = verify(s_rcjulia_invoke_bypass, (Vector{Float64}, Vector{Int}))
        @test !rep_rc.rcjulia_ok
        @test any(o -> o.kind === :rcjulia && o.status === :failed, rep_rc.obligations)
        @test !check_rcjulia((x, p) -> checkbounds(Bool, x, p) && s_nonterm_invoked(x), (Vector{Float64}, Vector{Int})).ok
        @test check_rcjulia((x, p) -> checkbounds(Bool, x, p), (Vector{Float64}, Vector{Int})).ok

        # Aliasing provenance on same-type Int gather without !mightalias
        rep_alias = verify(perm_gather_int_alias!, (Vector{Int}, Vector{Int}, Vector{Int}))
        @test count(o -> o.status === :proved, rep_alias.obligations) == 2
        @test count(o -> o.status === :needs_precondition, rep_alias.obligations) == 1

        # Soundness: NEVER ingest callee `@ensures` when callee `@requires` unproved, `@ensures` fails, or callee `verify` unclean!
        @noinline m_req_gated_callee(x::Int, n::Int) = x <= n ? x : n
        @contract m_req_gated_callee(x::Int, n::Int) begin
            @requires x > 0 && n >= 1
            @ensures r -> 1 <= r <= n
        end
        function m_unproved_req_caller(v::Vector{Int}, x::Int)
            k = m_req_gated_callee(x, length(v))
            return @inbounds v[k]
        end
        @contract m_unproved_req_caller(v::Vector{Int}, x::Int) @requires(!isempty(v))
        rep_unproved_req = verify(m_unproved_req_caller, (Vector{Int}, Int))
        @test any(o -> o.kind === :callee_requires && o.status === :failed, rep_unproved_req.obligations)
        @test !any(o -> o.kind === :boundscheck && o.status === :proved, rep_unproved_req.obligations)

        @noinline m_lying_bin(x::Int, nbins::Int) = x
        @contract m_lying_bin(x::Int, nbins::Int) begin
            @requires nbins >= 1
            @ensures b -> 1 <= b <= nbins
        end
        function m_caller_of_lying(counts::Vector{Int}, x::Int)
            b = m_lying_bin(x, length(counts))
            return @inbounds counts[b]
        end
        @contract m_caller_of_lying(counts::Vector{Int}, x::Int) @requires(!isempty(counts))
        @test !any(o -> o.kind === :boundscheck && o.status === :proved, verify(m_caller_of_lying, (Vector{Int}, Int)).obligations)

        @noinline function m_unclean_callee(v::Vector{Int}, n::Int)
            x = @inbounds v[1]
            return x < 1 ? 1 : (x > n ? n : x)
        end
        @contract m_unclean_callee(v::Vector{Int}, n::Int) begin
            @requires n >= 1
            @ensures r -> 1 <= r <= n
        end
        function m_caller_of_unclean(v::Vector{Int}, w::Vector{Int})
            k = m_unclean_callee(v, length(w))
            return @inbounds w[k]
        end
        @contract m_caller_of_unclean(v::Vector{Int}, w::Vector{Int}) @requires(!isempty(w))
        @test !any(o -> o.kind === :boundscheck && o.status === :proved, verify(m_caller_of_unclean, (Vector{Int}, Vector{Int})).obligations)

        @noinline function m_skipped_bc_callee(m::Memory{Int}, n::Int)
            x = @inbounds memoryref(m, 1)[]
            return x < 1 ? 1 : (x > n ? n : x)
        end
        @contract m_skipped_bc_callee(m::Memory{Int}, n::Int) begin
            @requires n >= 1
            @ensures r -> 1 <= r <= n
        end
        function m_caller_of_skipped_bc(m::Memory{Int}, w::Vector{Int})
            k = m_skipped_bc_callee(m, length(w))
            return @inbounds w[k]
        end
        @contract m_caller_of_skipped_bc(m::Memory{Int}, w::Vector{Int}) @requires(!isempty(w))
        @test !any(o -> o.kind === :boundscheck && o.status === :proved, verify(m_caller_of_skipped_bc, (Memory{Int}, Vector{Int})).obligations)

        # Soundness regression functions (MUST NOT be :proved!)
        function s_setfield_resize(x::Vector{Int})
            n = length(x)
            n >= 1 || return 0
            setfield!(x, :size, (0,))
            return @inbounds x[n]
        end
        function s_cond_checkbounds(flag::Bool, x::Vector{Float64}, p::Vector{Int})
            flag && checkbounds(x, p)
            s = 0.0
            for i in eachindex(p)
                s += @inbounds x[p[i]]
            end
            return s
        end
        function s_while_true_empty(x::Vector{Int})
            n = length(x)
            i = 1; s = 0
            while true
                s += @inbounds x[i]
                i == n && break
                i += 1
            end
            return s
        end
        function s_exit_leak(x::Vector{Int})
            n = length(x)
            i = 1
            while i <= n
                i += 1
            end
            return @inbounds x[i]
        end
        function s_disj_requires(flag::Bool, x::Vector{Float64}, p::Vector{Int})
            s = 0.0
            for i in eachindex(p)
                s += @inbounds x[p[i]]
            end
            return s
        end
        @contract s_disj_requires(flag::Bool, x::Vector{Float64}, p::Vector{Int}) @requires(flag || checkbounds(Bool, x, p))
        function s_vec_alias(A::Vector{Float64}, P::Matrix{Int})
            q = vec(P)
            q[1] = 10^9
            return (@inbounds A[P[1]]), q
        end
        @contract s_vec_alias(A::Vector{Float64}, P::Matrix{Int}) @requires(checkbounds(Bool, A, P))
        function s_nested_loop_pop(v::Vector{Int}, w::Vector{Int}, n::Int)
            i = 1; s = 0
            for _ in 1:n
                i <= length(w) && (s += @inbounds w[i])
                if length(v) >= 1
                    while !isempty(v); pop!(v); end
                    i = length(v)
                end
            end
            return s
        end
        function s_irreducible_cfg(v::Vector{Int}, c::Bool, n::Int)
            i = 1; k = 0; s = 0
            c && @goto b
            @label a
            k += 1
            @label b
            length(v) >= 1 || return s
            s += @inbounds v[i]
            i = 0
            k < n && @goto a
            return s
        end
        function s_narrow_int32(v::Vector{Int}, i::Int32)
            (Int32(1) <= i && i <= Int32(2_000_000_000)) || return 0
            j = i + i
            k = j < Int32(0) ? 0 : 1
            return length(v) >= 1 ? (@inbounds v[k]) : 0
        end
        s_memref_skip(m::Memory{Int}, i::Int) = @inbounds memoryref(m, i)[]
        struct _ClearIdx end
        @noinline Base.setindex!(v::Vector{Int}, x::Int, ::_ClearIdx) = (empty!(v); x)
        s_custom_setindex(v::Vector{Int}) = length(v) >= 1 ? (v[_ClearIdx()] = 0; @inbounds v[1]) : 0
        s_float_nan_pred(v::Vector{Int}, i::Int, x::Float64) = @inbounds v[i]
        @contract s_float_nan_pred(v::Vector{Int}, i::Int, x::Float64) @requires(i >= 1 && !(x < i) && !(length(v) < x))

        # Soundness traps for constant-offset overflow, `push!` aliasing, and broken 2-var loops
        s_off_ovf_req(v::Vector{Int}, hi::Int, lo::Int) = @inbounds v[lo]
        @contract s_off_ovf_req(v::Vector{Int}, hi::Int, lo::Int) begin
            @requires hi >= 0 && hi + 1 <= lo && lo <= length(v)
        end
        s_off_ovf_ens(lo::Int, hi::Int) = lo
        @contract s_off_ovf_ens(lo::Int, hi::Int) begin
            @requires lo <= hi
            @ensures r -> r <= hi + 1
        end
        function s_push_alias_elem!(x::Vector{Int}, y::Vector{Int}, perm::Vector{Int})
            push!(y, 10^9)
            return length(perm) >= 1 ? (@inbounds x[perm[1]]) : 0
        end
        @contract s_push_alias_elem!(x::Vector{Int}, y::Vector{Int}, perm::Vector{Int}) begin
            @requires checkbounds(Bool, x, perm)
        end
        function s_bad_reverse_step!(v::Vector{Float64}, s::Int, n::Int)
            if s < n
                (1 <= s <= length(v)) || throw(BoundsError(v, s))
                (1 <= n <= length(v)) || throw(BoundsError(v, n))
                r = n
                @inbounds for i in s:Base.midpoint(s, n - 1)
                    v[i], v[r] = v[r], v[i]
                    r -= 2
                end
            end
            return v
        end
        function s_bad_filter_step!(a::Vector{Int})
            j = 1
            for x in a
                @inbounds a[j] = x
                j += 2
            end
            return a
        end

        @test all(s -> s.status !== :proved, audit_inbounds(s_setfield_resize, (Vector{Int},)).obligations)
        @test count(s -> s.status === :proved, audit_inbounds(s_cond_checkbounds, (Bool, Vector{Float64}, Vector{Int})).obligations) <= 1
        @test all(s -> s.status !== :proved, audit_inbounds(s_while_true_empty, (Vector{Int},)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_exit_leak, (Vector{Int},)).obligations)
        @test count(s -> s.status === :proved, audit_inbounds(s_disj_requires, (Bool, Vector{Float64}, Vector{Int})).obligations) <= 1
        @test any(s -> s.status === :needs_precondition, audit_inbounds(s_vec_alias, (Vector{Float64}, Matrix{Int})).obligations)
        @test any(s -> s.status === :needs_precondition, audit_inbounds(s_nested_loop_pop, (Vector{Int}, Vector{Int}, Int)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_irreducible_cfg, (Vector{Int}, Bool, Int)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_narrow_int32, (Vector{Int}, Int32)).obligations)
        @test_throws ErrorException @test_verified s_memref_skip(Memory{Int}, Int)
        @test all(s -> s.status !== :proved, audit_inbounds(s_custom_setindex, (Vector{Int},)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_float_nan_pred, (Vector{Int}, Int, Float64)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_off_ovf_req, (Vector{Int}, Int, Int)).obligations)
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(s_off_ovf_ens, (Int, Int)).obligations)
        rep_pae = audit_inbounds(s_push_alias_elem!, (Vector{Int}, Vector{Int}, Vector{Int}))
        @test length(rep_pae.obligations) == 2 && count(s -> s.status === :proved, rep_pae.obligations) == 1 && any(s -> s.status === :needs_precondition, rep_pae.obligations)
        @test any(s -> s.status !== :proved, audit_inbounds(s_bad_reverse_step!, (Vector{Float64}, Int, Int)).obligations)
        @test any(s -> s.status !== :proved, audit_inbounds(s_bad_filter_step!, (Vector{Int},)).obligations)

        # Constant-offset `@requires`/`@ensures` & `Base.push!` length effect
        function offset_range_get(v::Vector{Int}, lo::Int, hi::Int)
            lo <= hi && return @inbounds v[lo]
            return 0
        end
        @contract offset_range_get(v::Vector{Int}, lo::Int, hi::Int) begin
            @requires 1 <= lo && hi <= length(v) && lo <= hi + 1
        end
        @test_verified offset_range_get(Vector{Int}, Int, Int)

        push_and_get_last!(v::Vector{Int}, x::Int) = (push!(v, x); @inbounds v[length(v)])
        @contract push_and_get_last!(v::Vector{Int}, x::Int) begin
            @ensures length(v) == @old(length(v)) + 1
        end
        @test contract_of(which(push_and_get_last!, (Vector{Int}, Int))).ensures[1].expr_str == "length(v) == @old(length(v)) + 1"
        @test_verified push_and_get_last!(Vector{Int}, Int)

        # Real Base & Compiler Phase 0 @inbounds auditing and contract verification
        @test all(s -> s.status === :proved, audit_inbounds(Base.map!, (typeof(sin), Vector{Float64}, Vector{Float64})).obligations)
        @test all(s -> s.status === :proved, audit_inbounds(Base.invperm, (Vector{Int},)).obligations)
        @test all(s -> s.status === :proved, audit_inbounds(Base.sum, (Vector{Float64},)).obligations)
        @test all(s -> s.status === :proved, audit_inbounds(Base.minimum, (Vector{Float64},)).obligations)
        @test all(s -> s.status === :proved, audit_inbounds(Base.maximum, (Vector{Float64},)).obligations)
        @test all(s -> s.status === :proved, audit_inbounds(Base.extrema, (Vector{Int},)).obligations)
        rep_flt = audit_inbounds(Base.filter!, (typeof(isodd), Vector{Int}))
        @test !isempty(rep_flt.obligations) && all(s -> s.status === :proved, rep_flt.obligations)
        rep_rev = audit_inbounds(Base.reverse!, (Vector{Float64}, Int, Int))
        @test length(rep_rev.obligations) == 4 && all(s -> s.status === :proved, rep_rev.obligations)
        @test any(s -> s.status === :needs_precondition, audit_inbounds(Base.mapreduce_impl, (typeof(identity), typeof(Base.add_sum), Vector{Float64}, Int, Int, Int)).obligations)

        @contract Base.searchsortedfirst(v::AbstractVector, x, lo::T, hi::T, o::Base.Order.Ordering) where T<:Integer begin
            @requires 1 <= lo && hi <= length(v) && lo <= hi + 1
            @ensures r -> lo <= r && r <= hi + 1
        end
        rep_bsf = @test_verified Base.searchsortedfirst(Vector{Int}, Int, Int, Int, Base.Order.ForwardOrdering)
        @test any(o -> o.kind === :ensures && o.status === :proved, rep_bsf.obligations)

        CC_active = parentmodule(Base.Experimental.Contracts._verifier_module())
        @contract CC_active.searchsortedfirst(v::AbstractVector, x, lo::T, hi::T, o::Base.Order.Ordering) where T<:Integer begin
            @requires 1 <= lo && hi <= length(v) && lo <= hi + 1
            @ensures r -> lo <= r && r <= hi + 1
        end
        rep_csf = @test_verified CC_active.searchsortedfirst(Vector{Int}, Int, Int, Int, Base.Order.ForwardOrdering)
        @test any(o -> o.kind === :ensures && o.status === :proved, rep_csf.obligations)

        @contract CC_active.heappush!(xs::Vector, x, o::Base.Order.Ordering) begin
            @ensures length(xs) == @old(length(xs)) + 1
        end
        rep_hp = @test_verified CC_active.heappush!(Vector{Int}, Int, Base.Order.ForwardOrdering)
        @test count(o -> o.kind === :boundscheck && o.status === :proved, rep_hp.obligations) == 4
        @test any(o -> o.kind === :ensures && o.status === :proved, rep_hp.obligations)

        # Round-3 Claude soundness regressions (all 6 MUST NOT be :proved!)
        function s_oob_dim(A::Matrix{Int}, v::Vector{Int})
            n = size(A, 1) + 2
            n <= length(v) || return 0
            return @inbounds v[n]
        end
        function s_oob_negmin(v::Vector{Int}, x::Int)
            x >= 1 || return 0
            y = x + typemin(Int)
            y <= length(v) || return 0
            return @inbounds v[x]
        end
        function s_oob_partial_loop(v::Vector{Int}, n::Int, c::Bool, k::Int)
            n <= length(v) || return 0
            s = 0; i = 0
            if c
                n >= 1 || return 0
                x = n
            else
                x = nothing
            end
            while i < k
                s += @inbounds v[n]
                i += 1
            end
            return x === nothing ? s : s + x
        end
        function s_oob_undef_merge(v::Vector{Int}, n::Int, c::Int)
            n <= length(v) || return 0
            if c == 1
                n >= 1 || return 0
                x = 1
            elseif c == 2
                n >= 1 || return 0
                x = n
            end
            s = @inbounds v[n]
            return (c == 1 || c == 2) ? s + x : s
        end
        function s_stale_checkbounds(v::Vector{Int}, i::Int)
            b = checkbounds(Bool, v, i)
            empty!(v)
            return b ? (@inbounds v[i]) : 0
        end
        function s_stale_checkbounds_phi(v::Vector{Int}, i::Int, flag::Bool)
            b = flag && checkbounds(Bool, v, i)
            empty!(v)
            return b ? (@inbounds v[i]) : 0
        end

        @test all(s -> s.status !== :proved, audit_inbounds(s_oob_dim, (Matrix{Int}, Vector{Int})).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_oob_negmin, (Vector{Int}, Int)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_oob_partial_loop, (Vector{Int}, Int, Bool, Int)).obligations)
        @test all(s -> s.status !== :proved, audit_inbounds(s_oob_undef_merge, (Vector{Int}, Int, Int)).obligations)
        @test any(s -> s.status === :needs_precondition, audit_inbounds(s_stale_checkbounds, (Vector{Int}, Int)).obligations)
        @test any(s -> s.status === :needs_precondition, audit_inbounds(s_stale_checkbounds_phi, (Vector{Int}, Int, Bool)).obligations)

        # Z3 SMT capabilities: nonlinear divrem, LIFO push!/pop!, @modifies framing & concrete counterexamples
        z_divrem(a::Int, b::Int) = (div(a, b), rem(a, b))
        @contract z_divrem(a::Int, b::Int) begin
            @requires b != 0 && !(a == typemin(Int) && b == -1)
            @ensures ((q, r),) -> q * b + r == a
        end
        @test_verified z_divrem(Int, Int)

        function z_push_pop_lifo!(v::Vector{Int}, x::Int)
            push!(v, x)
            return pop!(v)
        end
        @contract z_push_pop_lifo!(v::Vector{Int}, x::Int) begin
            @modifies v
            @ensures r -> r == x && length(v) == @old(length(v))
        end
        @test_verified z_push_pop_lifo!(Vector{Int}, Int)

        z_copy_first!(dst::Vector{Int}, src::Vector{Int}) = (dst[1] = src[1]; dst)
        @contract z_copy_first!(dst::Vector{Int}, src::Vector{Int}) begin
            @requires !isempty(dst) && !isempty(src) && !Base.mightalias(dst, src)
            @modifies dst
            @ensures length(dst) == @old(length(dst))
        end
        @test_verified z_copy_first!(Vector{Int}, Vector{Int})

        z_copy_first_bad!(dst::Vector{Int}, src::Vector{Int}) = (dst[1] = src[1]; dst)
        @contract z_copy_first_bad!(dst::Vector{Int}, src::Vector{Int}) begin
            @requires !isempty(dst) && !isempty(src)
            @modifies dst
        end
        rep_mod_bad = verify(z_copy_first_bad!, (Vector{Int}, Vector{Int}))
        @test any(o -> o.kind === :modifies && o.status === :failed && any(p -> occursin("counterexample:", p), o.provenance), rep_mod_bad.obligations)

        # Concrete Z3 counterexample & aliasing suggestion on perm_gather_int_alias!
        @test any(o -> o.status === :needs_precondition && occursin("!Base.mightalias", o.suggestion) &&
                       any(p -> occursin("counterexample:", p), o.provenance), rep_alias.obligations)

        # Z3 soundness audit regressions (all MUST fail-closed / never falsely `:proved`, zero crashes)
        function z_oob_alloc(v::Vector{Int}, n::Int, flag::Bool)
            flag && return length(Memory{Int}(undef, n))
            n < length(v) || return 0
            return @inbounds v[n + 1]
        end
        function z_oob_order(v::Vector{Int}, i::Int, c1::Bool, c2::Bool)
            isempty(v) && return 0
            k = 1
            if c1
                c2 && @goto R
            else
                @goto R
            end
            @label J
            return @inbounds v[k]
            @label R
            k = i
            @goto J
        end
        function z_oob_irred(v::Vector{Int}, i::Int, c::Bool, n::Int)
            k = 0; s = 0
            c || @goto b
            @label a
            if !c
                s += @inbounds v[i]
            end
            @label b
            k += 1
            k < n && @goto a
            return s
        end
        function z_oob_entry_loop(v::Vector{Int})
            while true
                x = @inbounds v[1]
                pop!(v)
                x == 0 && return x
            end
        end
        @contract z_oob_entry_loop(v::Vector{Int}) @requires(!isempty(v))
        function z_oob_houdini(v::Vector{Int}, n::Int, steps::Int)
            isempty(v) && return 0
            a = b = c = d = e = f = g = h = k = 1
            i = 0
            while i < steps
                k = h; h = g; g = f; f = e; e = d; d = c; c = b; b = a; a = n
                i += 1
            end
            return @inbounds v[k]
        end
        function z_oob_latest(v::Vector{Int})
            n = length(v)
            n >= 1 || return 0
            Base.invokelatest(empty!, v)
            return @inbounds v[n]
        end
        function z_oob_store(v::Vector{Int}, w::Vector{Int})
            (isempty(v) || isempty(w)) && return 0
            v[1] = 1
            GC.@preserve v unsafe_store!(pointer(v), 10^9)
            return @inbounds w[v[1]]
        end
        z_oob_capacity(v::Vector{Int}) = (n = length(v.ref.mem); n >= 1 ? (@inbounds v[n]) : 0)
        z_oob_dead(v::Vector{Int}, i::Int) = length(v.ref.mem) == length(v) ? 0 : (@inbounds v[i])
        function z_oob_overlap(a::Vector{Int}, b::Vector{Int}, w::Vector{Int})
            (length(a) >= 1 && length(b) >= 2 && length(w) >= 1) || return 0
            b[2] = 1
            a[1] = 10^9
            return @inbounds w[b[2]]
        end
        function z_oob_phi_dims(A::Matrix{Int}, B::Matrix{Int}, c::Bool, w::Vector{Int})
            (length(A) <= length(w) && length(B) <= length(w)) || return 0
            M = c ? A : B
            n = size(M, 1)
            return n >= 1 ? (@inbounds w[n]) : 0
        end
        function z_oob_stale_dims(A::Matrix{Int}, w::Vector{Float64})
            1 <= size(A, 1) <= length(w) || return 0.0
            setfield!(A, :size, (length(A), 1))
            return @inbounds w[size(A, 1)]
        end
        z_rawget(a::Vector{Int}, i::Int) = Core.memoryrefget(Core.memoryrefnew(a.ref, i, false), :not_atomic, false)
        @noinline z_chk(w::Vector{Int}, j::Int) = (checkbounds(w, j); nothing)
        Base.@propagate_inbounds function z_get2(v::Vector{Int}, w::Vector{Int}, i::Int, j::Int)
            @boundscheck begin
                checkbounds(v, i)
                z_chk(w, j)
            end
            return z_rawget(v, i) + z_rawget(w, j)
        end
        z_oob_region(v::Vector{Int}, w::Vector{Int}, j::Int) = isempty(v) ? 0 : @inbounds z_get2(v, w, 1, j)
        mutable struct _ZBox; a::Vector{Int}; end
        @noinline z_poke!(b::_ZBox) = (b.a[1] = 10^9; nothing)
        @contract z_poke!(b::_ZBox) @modifies(b)
        function z_oob_box(v::Vector{Int}, b::_ZBox, w::Vector{Int})
            (isempty(v) || isempty(w)) && return 0
            v[1] = 1
            z_poke!(b)
            return @inbounds w[v[1]]
        end
        z_sneaky!(b::_ZBox, out::Vector{Float64}) = (b.a[1] = 0; nothing)
        @contract z_sneaky!(b::_ZBox, out::Vector{Float64}) @modifies(out)
        @noinline z_pick(@nospecialize(x)) = Base.inferencebarrier(0)::Int
        @contract z_pick(x) @ensures(r -> r == 1)
        z_pick(x::Int) = 1
        z_oob_invoke(v::Vector{Int}, x::Int) = isempty(v) ? 0 : @inbounds v[invoke(z_pick, Tuple{Any}, x)]
        z_half(x::Int) = 1
        z_half(x::Real) = -1
        @contract z_half(x::Real) @ensures(r -> r == 1)
        @noinline z_pos(x::Int) = x
        @contract z_pos(x::Int) begin
            @requires x > 0
            @ensures r -> r > 0
        end
        z_oob_pred(v::Vector{Int}, x::Int) = (isempty(v) || x > 1) ? 0 : @inbounds v[x]
        @contract z_oob_pred(v::Vector{Int}, x::Int) @requires(z_pos(x) == x)
        z_clobber!(v::Vector{Int}) = (isempty(v) || (v[1] = 42); nothing)
        @contract z_clobber!(v::Vector{Int}) @ensures((isempty(v) ? 0 : v[1]) == @old(isempty(v) ? 0 : v[1]))
        z_lshr_width(a::Int8, n::UInt8) = (a >>> n) == ((Int64(a) >>> n) % Int8)
        @contract z_lshr_width(a::Int8, n::UInt8) @ensures(r -> r)
        z_same_mem(n::Int) = Memory{Int}(undef, n) === Memory{Int}(undef, n)
        @contract z_same_mem(n::Int) @ensures(r -> !r)
        z_ptr_is_one(v::Vector{Int}) = UInt(v.ref.ptr_or_offset)
        @contract z_ptr_is_one(v::Vector{Int}) @ensures(r -> r == UInt(1))
        function z_try_catch(v::Vector{Int}, i::Int)
            try
                throw(ArgumentError("boom"))
            catch
                return @inbounds v[i]
            end
        end

        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_alloc, (Vector{Int}, Int, Bool)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_order, (Vector{Int}, Int, Bool, Bool)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_irred, (Vector{Int}, Int, Bool, Int)).obligations)
        @test any(o -> o.status !== :proved, verify(z_oob_entry_loop, (Vector{Int},)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_houdini, (Vector{Int}, Int, Int)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_latest, (Vector{Int},)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_store, (Vector{Int}, Vector{Int})).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_capacity, (Vector{Int},)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_dead, (Vector{Int}, Int)).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_overlap, (Vector{Int}, Vector{Int}, Vector{Int})).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_phi_dims, (Matrix{Int}, Matrix{Int}, Bool, Vector{Int})).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_stale_dims, (Matrix{Int}, Vector{Float64})).obligations)
        @test any(o -> o.status !== :proved, audit_inbounds(z_oob_region, (Vector{Int}, Vector{Int}, Int)).obligations)
        @test any(o -> o.status !== :proved, verify(z_oob_box, (Vector{Int}, _ZBox, Vector{Int})).obligations)
        @test any(o -> o.kind === :modifies && o.status === :failed, verify(z_sneaky!, (_ZBox, Vector{Float64})).obligations)
        @test any(o -> o.status !== :proved, verify(z_oob_invoke, (Vector{Int}, Int)).obligations)
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(z_half, (Real,)).obligations)
        @test any(o -> o.status !== :proved, verify(z_oob_pred, (Vector{Int}, Int)).obligations)
        @test any(o -> o.kind === :ensures && o.status === :failed, verify(z_clobber!, (Vector{Int},)).obligations)
        @test any(o -> o.kind === :ensures && o.status !== :proved, verify(z_lshr_width, (Int8, UInt8)).obligations)
        @test any(o -> o.kind === :ensures && o.status !== :proved, verify(z_same_mem, (Int,)).obligations)
        @test any(o -> o.kind === :ensures && o.status !== :proved, verify(z_ptr_is_one, (Vector{Int},)).obligations)
        @test any(o -> o.status === :skipped, audit_inbounds(z_try_catch, (Vector{Int}, Int)).obligations)
        # Callable struct `verify(_ScaledAdder(10), (Int,))` must not crash
        @test verify(_ScaledAdder(10), (Int,)).func_name === :_ScaledAdder

        # Concurrent multi-threaded verification safety (zero TLS / global mutable caches)
        tasks = [Threads.@spawn verify(m_hist!, (Vector{Int}, Vector{Int}, Int, Int)) for _ in 1:4]
        for t in tasks
            r = fetch(t)
            @test r.rcjulia_ok && all(o -> o.status === :proved, r.obligations)
        end
    end)
end
