# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
using Base.Threads
using Base.Threads: SpinLock, threadpoolsize
using LinearAlgebra: peakflops

# for cfunction_closure
include("testenv.jl")

function killjob(d)
    Core.print(Core.stderr, d)
    if Sys.islinux()
        SIGINFO = 10
    elseif Sys.isbsd()
        SIGINFO = 29
    end
    if @isdefined(SIGINFO)
        ccall(:uv_kill, Cint, (Cint, Cint), getpid(), SIGINFO)
        sleep(5) # Allow time for profile to collect and print before killing
    end
    ccall(:uv_kill, Cint, (Cint, Cint), getpid(), Base.SIGTERM)
    nothing
end

# set up a watchdog alarm for 20 minutes
# so that we can attempt to get a "friendly" backtrace if something gets stuck
# (expected test duration is about 18-180 seconds)
threads_watchdog_timer = Timer(t -> killjob("KILLING BY THREAD TEST WATCHDOG\n"), 1200)

module ConcurrencyUtilities
    function new_task_nonsticky(f)
        t = Task(f)
        t.sticky = false
        t
    end

    """
        run_concurrently(worker, n)::Nothing

    Run `n` tasks of `worker` concurrently. Return when all workers are done.
    """
    function run_concurrently(worker, n)
        tasks = map(new_task_nonsticky ∘ Returns(worker), Base.OneTo(n))
        foreach(schedule, tasks)
        foreach(fetch, tasks)
    end

    """
        run_concurrently_in_new_task(worker, n)::Task

    Return a task that:
    * is not started yet
    * when started, runs `n` tasks of `worker` concurrently
    * returns when all workers are done
    """
    function run_concurrently_in_new_task(worker, n)
        function f(t)
            run_concurrently(t...)
        end
        new_task_nonsticky(f ∘ Returns((worker, n)))
    end
end

module AbstractIrrationalExamples
    for n ∈ 0:9
        name_aa = Symbol(:aa, n)
        name_ab = Symbol(:ab, n)
        name_ba = Symbol(:ba, n)
        name_bb = Symbol(:bb, n)
        @eval begin
            Base.@irrational $name_aa exp(BigFloat(2)^$n)
            Base.@irrational $name_ab exp(BigFloat(2)^-$n)
            Base.@irrational $name_ba exp(-(BigFloat(2)^$n))
            Base.@irrational $name_bb exp(-(BigFloat(2)^-$n))
        end
    end
    const examples = (
        aa0, aa1, aa2, aa3, aa4, aa5, aa6, aa7, aa8, aa9,
        ab0, ab1, ab2, ab3, ab4, ab5, ab6, ab7, ab8, ab9,
        ba0, ba1, ba2, ba3, ba4, ba5, ba6, ba7, ba8, ba9,
        bb0, bb1, bb2, bb3, bb4, bb5, bb6, bb7, bb8, bb9,
    )
end

macro big_expr(n, x)
    x = esc(x)
    for _ in 1:n
        x = :($x + 1 - 1)
    end
    x
end

# threads.jl runs this file inside a `@testset` that wraps the `include`, so that every
# top-level expression here is its own thunk. Wrapping the file body in one `@testset`
# instead lowers it into a single thunk of some 28k statements, which the runtime infers
# and compiles as one function before the first test runs: about 25 s on a fast x86-64
# machine, and around ten minutes on a RISC-V board.

@test Threads.threadid() == 1
@test threadpool() in (:interactive, :default) # thread 1 could be in the interactive pool
@test 1 <= threadpoolsize(:default) <= Threads.maxthreadid()

# basic lock check: `t1` blocks in `lock` on a spin lock held by the root
# task, which parks meanwhile. A spinning task never yields, so it must not
# run on the thread the root task is bound to - pin it to another thread of
# the default pool.
function spawn_pinned(f, tid)
    t = Task(f)
    t.sticky = true
    ccall(:jl_set_task_tid, Cint, (Any, Cint), t, tid - 1) == 1 || error("failed to pin task to thread $tid")
    return schedule(t)
end
other_default_tid() = first(tid for tid in Threads.threadpooltids(:default) if tid != Threads.threadid())
if threadpoolsize(:default) > 1
    let lk = SpinLock()
        c1 = Base.Event()
        @test trylock(lk)
        @test !trylock(lk)
        t2 = Threads.@spawn trylock(lk)
        @test !fetch(t2)
        @test istaskdone(t2)
        t1 = spawn_pinned(() -> (notify(c1); lock(lk); unlock(lk); trylock(lk)), other_default_tid())
        wait(c1)
        @test !istaskdone(t1)
        unlock(lk)
        @test fetch(t1)
        @test istaskdone(t1)
    end
end

if threadpoolsize() > 1
    let lk = Base.Threads.PaddedSpinLock()
        c1 = Base.Event()
        @test trylock(lk)
        @test !trylock(lk)
        t2 = Threads.@spawn trylock(lk)
        @test !fetch(t2)
        @test istaskdone(t2)
        t1 = spawn_pinned(() -> (notify(c1); lock(lk); unlock(lk); trylock(lk)), other_default_tid())
        wait(c1)
        @test !istaskdone(t1)
        unlock(lk)
        @test fetch(t1)
        @test istaskdone(t1)
    end
end

# threading constructs

@testset "@threads and @spawn threadpools" begin
    @threads for i in 1:1
        @test threadpool() == :default
    end
    @test fetch(Threads.@spawn threadpool()) == :default
    @test fetch(Threads.@spawn :default threadpool()) == :default
    if threadpoolsize(:interactive) > 0
        @test fetch(Threads.@spawn :interactive threadpool()) == :interactive
    end
end

let a = zeros(Int, 2 * threadpoolsize(:default))
    @threads for i = 1:length(a)
        @sync begin
            @async begin
                @async (Libc.systemsleep(0.1); a[i] += 1)
                yield()
                a[i] += 1
            end
            @async begin
                yield()
                @async (Libc.systemsleep(0.1); a[i] += 1)
                a[i] += 1
            end
        end
    end
    @test all(isequal(4), a)
end

# parallel loop with parallel atomic addition
function threaded_loop(a, r, x)
    counter = Threads.Atomic{Int}(min(threadpoolsize(:default), length(r)))
    @threads for i in r
        # synchronize the start given that each partition is started sequentially,
        # meaning that without the wait, if the loop is too fast the iteration can happen in order
        if counter[] != 0
            Threads.atomic_sub!(counter, 1)
            spins = 0
            while counter[] != 0
                GC.safepoint()
                ccall(:jl_cpu_pause, Cvoid, ())
                spins += 1
                if spins > 500_000_000  # about 10 seconds
                    @warn "Failed wait for all workers. Unfinished rogue tasks occupying worker threads?"
                    break
                end
            end
        end
        j = i - firstindex(r) + 1
        a[j] = 1 + atomic_add!(x, 1)
    end
end

function test_threaded_loop_and_atomic_add()
    for r in [1:10000, collect(1:10000), Base.IdentityUnitRange(-500:500), (1,2,3,4,5,6,7,8,9,10)]
        n = length(r)
        x = Atomic()
        a = zeros(Int, n)
        threaded_loop(a,r,x)
        found = zeros(Bool,n)
        for i=1:length(a)
            found[a[i]] = true
        end
        @test x[] == n
        # Next test checks that all loop iterations ran,
        # and were unique (via pigeon-hole principle).
        @test !(false in found)
    end
end

test_threaded_loop_and_atomic_add()

# Helper for test_threaded_atomic_minmax that verifies sequential consistency.
function check_minmax_consistency(old::Array{T,1}, m::T, start::T, o::Base.Ordering) where T
    for v in old
        if v != start
            # Check that atomic op that installed v reported consistent old value.
            @test Base.lt(o, old[v-m+1], v)
        end
    end
end

function test_threaded_atomic_minmax(m::T,n::T) where T
    mid = m + (n-m)>>1
    x = Atomic{T}(mid)
    y = Atomic{T}(mid)
    oldx = Vector{T}(undef, n-m+1)
    oldy = Vector{T}(undef, n-m+1)
    @threads for i = m:n
        oldx[i-m+1] = atomic_min!(x, T(i))
        oldy[i-m+1] = atomic_max!(y, T(i))
    end
    @test x[] == m
    @test y[] == n
    check_minmax_consistency(oldy,m,mid,Base.Forward)
    check_minmax_consistency(oldx,m,mid,Base.Reverse)
end

# The ranges below verify that the correct signed/unsigned comparison is used.
test_threaded_atomic_minmax(Int16(-5000),Int16(5000))
test_threaded_atomic_minmax(UInt16(27000),UInt16(37000))

function threaded_add_locked(::Type{LockT}, x, n) where LockT
    critical = LockT()
    @threads for i = 1:n
        @test lock(critical) === nothing
        @test islocked(critical)
        x = x + 1
        @test unlock(critical) === nothing
    end
    @test !islocked(critical)
    nentered = 0
    nfailed = Atomic()
    @threads for i = 1:n
        if trylock(critical)
            @test islocked(critical)
            nentered += 1
            @test unlock(critical) === nothing
        else
            atomic_add!(nfailed, 1)
        end
    end
    @test 0 < nentered <= n
    @test nentered + nfailed[] == n
    @test !islocked(critical)
    return x
end

@test threaded_add_locked(SpinLock, 0, 10000) == 10000
@test threaded_add_locked(ReentrantLock, 0, 10000) == 10000

# Check if the recursive lock can be locked and unlocked correctly.
let critical = ReentrantLock()
    @test !islocked(critical)
    @test_throws ErrorException("unlock count must match lock count") unlock(critical)
    @test lock(critical) === nothing
    @test islocked(critical)
    @test lock(critical) === nothing
    @test trylock(critical) == true
    @test islocked(critical)
    @test unlock(critical) === nothing
    @test islocked(critical)
    @test unlock(critical) === nothing
    @test islocked(critical)
    @test unlock(critical) === nothing
    @test !islocked(critical)
    @test_throws ErrorException("unlock count must match lock count") unlock(critical)
    @test trylock(critical) == true
    @test islocked(critical)
    @test unlock(critical) === nothing
    @test !islocked(critical)
    @test_throws ErrorException("unlock count must match lock count") unlock(critical)
    @test !islocked(critical)
end

# Make sure doing a GC while holding a lock doesn't cause dead lock
# PR 14190. (This is only meaningful for threading)
function threaded_gc_locked(::Type{LockT}) where LockT
    critical = LockT()
    @threads for i = 1:20
        @test lock(critical) === nothing
        @test islocked(critical)
        GC.gc(false)
        @test unlock(critical) === nothing
    end
    @test !islocked(critical)
end

threaded_gc_locked(SpinLock)
threaded_gc_locked(ReentrantLock)

# The total of allocated bytes must never go down, also while another thread allocates with the GC
# disabled
@noinline alloc_ref() = Ref(1)
function gc_bytes_decreases(n)
    started = Atomic{Bool}(false)
    t = spawn_pinned(other_default_tid()) do
        GC.enable(false)
        started[] = true
        for _ in 1:n
            Base.donotdelete(alloc_ref())
            GC.gc(false) # an allocation does the same once the heap has reached its target size
        end
        GC.enable(true)
    end
    while !started[]
        yield()
    end
    decreases = 0
    last, now = Ref{Int64}(0), Ref{Int64}(0)
    while !istaskdone(t)
        Base.gc_bytes(now)
        decreases += now[] < last[]
        last[] = now[]
        GC.safepoint()
    end
    wait(t)
    return decreases
end
if threadpoolsize(:default) > 1
    @test gc_bytes_decreases(5_000_000) == 0
end

# Issue 33159
# Make sure that a Threads.Condition can't be used without being locked, on any thread.
@testset "Threads.Conditions must be locked" begin
    c = Threads.Condition()
    @test_throws Exception notify(c)
    @test_throws Exception wait(c)

    # If it's locked, but on the wrong thread, it should still throw an exception
    lock(c)
    @test_throws Exception fetch(@async notify(c))
    @test_throws Exception fetch(@async notify(c, all=false))
    @test_throws Exception fetch(@async wait(c))
    unlock(c)
end

# Issue 14726
# Make sure that eval'ing in a different module doesn't mess up other threads
orig_curmodule14726 = @__MODULE__
main_var14726 = 1
module M14726
module_var14726 = 1
end

@threads for i in 1:100
    for j in 1:100
        @eval M14726 module_var14726 = $j
    end
end
@test @isdefined(orig_curmodule14726)
@test @isdefined(main_var14726)
@test @__MODULE__() == orig_curmodule14726

@threads for i in 1:100
    # Make sure current module is not null.
    # The @test might not be particularly meaningful currently since the
    # thread infrastructures swallows the error. (Same below)
    @test @__MODULE__() == orig_curmodule14726
end

module M14726_2
using Test
using Base.Threads
@threads for i in 1:100
    # Make sure current module is the same as the one on the thread that
    # pushes the work onto the threads.
    # The @test might not be particularly meaningful currently since the
    # thread infrastructures swallows the error. (See also above)
    @test @__MODULE__() == M14726_2
end
end

function test_atomic_bools()
    x = Atomic{Bool}(false)
    # Arithmetic functions such as true+true returns Int
    @test_throws TypeError atomic_add!(x, true)
    @test_throws TypeError atomic_sub!(x, true)
    # All the rest are supported:
    for v in [true, false]
        @test x[] == atomic_xchg!(x, v)
        @test v == atomic_cas!(x, v, !v)
    end
    x = Atomic{Bool}(false)
    @test false == atomic_max!(x, true); @test x[] == true
    x = Atomic{Bool}(true)
    @test true == atomic_and!(x, false); @test x[] == false
end

test_atomic_bools()

# Test atomic memory ordering with load/store
mutable struct CommBuf
    var1::Atomic{Int}
    var2::Atomic{Int}
    correct_write::Bool
    correct_read::Bool
    CommBuf() = new(Atomic{Int}(0), Atomic{Int}(0), false, false)
end
function test_atomic_write(commbuf::CommBuf, n::Int)
    for i in 1:n
        # The atomic stores guarantee that var1 >= var2
        @atomic commbuf.var1[] = i
        @atomic commbuf.var2[] = i
    end
    commbuf.correct_write = true
end
function test_atomic_read(commbuf::CommBuf, n::Int)
    correct = true
    while true
        # load var2 before var1
        var2 = commbuf.var2[]
        var1 = commbuf.var1[]
        correct &= var1 >= var2
        var1 == n && break
        # Temporary solution before we have gc transition support in codegen.
        ccall(:jl_gc_safepoint, Cvoid, ())
    end
    commbuf.correct_read = correct
end
function test_atomic()
    commbuf = CommBuf()
    count = 1_000_000
    @threads for i in 1:2
        if i==1
            test_atomic_write(commbuf, count)
        else
            test_atomic_read(commbuf, count)
        end
    end
    @test commbuf.correct_write == true
    @test commbuf.correct_read == true
end
test_atomic()

# Test ordering with fences using Peterson's algorithm
# Example adapted from <https://en.wikipedia.org/wiki/Peterson%27s_algorithm>
mutable struct Peterson
    # State for Peterson's algorithm
    flag::Vector{Atomic{Int}}
    turn::Atomic{Int}
    # Collision detection
    critical::Vector{Atomic{Int}}
    correct::Vector{Bool}
    Peterson() =
        new([Atomic{Int}(0), Atomic{Int}(0)],
            Atomic{Int}(0),
            [Atomic{Int}(0), Atomic{Int}(0)],
            [false, false])
end
# Busy-wait step that periodically yields the OS thread, so that with fewer cores than
# threads the spinner does not starve the thread it is waiting for.
function spin_wait(spins::Int)
    # Temporary solution before we have gc transition support in codegen.
    ccall(:jl_gc_safepoint, Cvoid, ())
    spins += 1
    if spins >= 1000
        Libc.systemsleep(0)
        spins = 0
    end
    return spins
end

function test_fence(p::Peterson, id::Int, n::Int)
    @assert id == mod1(id,2)
    correct = true
    otherid = mod1(id+1,2)
    for i in 1:n
        @atomic p.flag[id][] = 1
        @atomic p.turn[] = otherid
        atomic_fence()
        spins = 0
        while p.flag[otherid][] != 0 && p.turn[] == otherid
            spins = spin_wait(spins)
        end
        # critical section
        @atomic p.critical[id][] = 1
        correct &= p.critical[otherid][] == 0
        @atomic p.critical[id][] = 0
        # end of critical section
        @atomic p.flag[id][] = 0
    end
    p.correct[id] = correct
end
function test_fence()
    commbuf = Peterson()
    count = 1_000_000
    @threads for i in 1:2
        test_fence(commbuf, i, count)
    end
    @test commbuf.correct[1] == true
    @test commbuf.correct[2] == true
end
test_fence()

# Test asymmetric thread fences
struct AsymmetricFenceTestData
    n::Int
    x::AtomicMemory{Int}
    y::AtomicMemory{Int}
    read_x::AtomicMemory{Int}
    read_y::AtomicMemory{Int}
end
function test_asymmetric_fence(data::AsymmetricFenceTestData, cond1, cond2, threadid, it)
    if (threadid % 2) == 0
        @atomic :monotonic data.x[it] = 1
        Threads.atomic_fence_heavy()
        @atomic :monotonic data.read_y[it] = @atomic :monotonic data.y[it]
        wait(cond1)
        notify(cond2)
    else
        @atomic :monotonic data.y[it] = 1
        Threads.atomic_fence_light()
        @atomic :monotonic data.read_x[it] = @atomic :monotonic data.x[it]
        notify(cond1)
        wait(cond2)
    end
end
function test_asymmetric_fence(data::AsymmetricFenceTestData, cond1, cond2, threadid)
    for i = 1:data.n
        test_asymmetric_fence(data, cond1, cond2, threadid, i)
    end
end
function test_asymmetric_fence()
    asymmetric_test_count = 200_000
    cond1 = Threads.Event(true)
    cond2 = Threads.Event(true)
    data = AsymmetricFenceTestData(asymmetric_test_count,
                                   AtomicMemory{Int}(undef, asymmetric_test_count),
                                   AtomicMemory{Int}(undef, asymmetric_test_count),
                                   AtomicMemory{Int}(undef, asymmetric_test_count),
                                   AtomicMemory{Int}(undef, asymmetric_test_count))
    for i = 1:asymmetric_test_count
        @atomic :monotonic data.x[i] = 0
        @atomic :monotonic data.y[i] = 0
        @atomic :monotonic data.read_x[i] = typemax(Int)
        @atomic :monotonic data.read_y[i] = typemax(Int)
    end
    t1 = @Threads.spawn test_asymmetric_fence(data, cond1, cond2, 1)
    t2 = @Threads.spawn test_asymmetric_fence(data, cond1, cond2, 2)
    wait(t1); wait(t2)
    @test !any((data.read_x .== 0) .& (data.read_y .== 0))
end
test_asymmetric_fence()

# Test load / store with various types
let atomictypes = (Int8, Int16, Int32, Int64, Int128,
                   UInt8, UInt16, UInt32, UInt64, UInt128,
                   Float16, Float32, Float64)
    for T in atomictypes
        var = Atomic{T}()
        @atomic var[] = 42
        @test var[] === T(42)
        old = atomic_xchg!(var, T(13))
        @test old === T(42)
        @test var[] === T(13)
        old = atomic_cas!(var, T(13), T(14))   # this will succeed
        @test old === T(13)
        @test var[] === T(14)
        old = atomic_cas!(var, T(13), T(15))   # this will fail
        @test old === T(14)
        @test var[] === T(14)
    end
end

# Test atomic_cas! and atomic_xchg!
function test_atomic_cas!(var::Atomic{T}, range::StepRange{Int,Int}) where T
    for i in range
        spins = 0
        while true
            old = atomic_cas!(var, T(i-1), T(i))
            old == T(i-1) && break
            spins = spin_wait(spins)
        end
    end
end
for T in (Int32, Int64, Float32, Float64)
    var = Atomic{T}()
    nloops = 1000
    di = threadpoolsize(:default)
    @threads for i in 1:di
        test_atomic_cas!(var, i:di:nloops)
    end
    @test var[] === T(nloops)
end

function test_atomic_xchg!(var::Atomic{T}, i::Int, accum::Atomic{Int}) where T
    old = atomic_xchg!(var, T(i))
    atomic_add!(accum, Int(old))
end
for T in (Int32, Int64, Float32, Float64)
    accum = Atomic{Int}()
    var = Atomic{T}()
    nloops = 1000
    @threads for i in 1:nloops
        test_atomic_xchg!(var, i, accum)
    end
    @test accum[] + Int(var[]) === sum(0:nloops)
end

function test_atomic_float(varadd::Atomic{T}, varmax::Atomic{T}, varmin::Atomic{T}, i::Int) where T
    atomic_add!(varadd, T(i))
    atomic_max!(varmax, T(i))
    atomic_min!(varmin, T(i))
end
for T in (Int32, Int64, Float16, Float32, Float64)
    varadd = Atomic{T}()
    varmax = Atomic{T}()
    varmin = Atomic{T}()
    nloops = 1000
    @threads for i in 1:nloops
        test_atomic_float(varadd, varmax, varmin, i)
    end
    @test varadd[] === T(sum(1:nloops))
    @test varmax[] === T(maximum(1:nloops))
    @test varmin[] === T(0)
    @test atomic_add!(Atomic{T}(1), T(2)) == 1
    @test atomic_sub!(Atomic{T}(2), T(3)) == 2
    @test atomic_min!(Atomic{T}(4), T(3)) == 4
    @test atomic_max!(Atomic{T}(5), T(6)) == 5
end

using Dates
for period in (0.06, Dates.Millisecond(60))
    let async = Base.AsyncCondition(), t
        c = Condition()
        task = schedule(Task(function()
            notify(c)
            wait(c)
            t = Timer(period)
            wait(t)
            ccall(:uv_async_send, Cvoid, (Ptr{Cvoid},), async)
            ccall(:uv_async_send, Cvoid, (Ptr{Cvoid},), async)
            wait(c)
            sleep(period)
            ccall(:uv_async_send, Cvoid, (Ptr{Cvoid},), async)
            ccall(:uv_async_send, Cvoid, (Ptr{Cvoid},), async)
        end))
        wait(c)
        notify(c)
        delay1 = @elapsed wait(async)
        notify(c)
        delay2 = @elapsed wait(async)
        @test istaskdone(task)
        @test delay1 > 0.05
        @test delay2 > 0.05
        @test isopen(async)
        @test !isopen(t)
        close(t)
        close(async)
        @test_throws EOFError wait(async)
        @test !isopen(async)
        @test wait(t) === nothing
        @test_throws EOFError wait(async)
    end
end

function test_thread_cfunction()
    # ensure a runtime call to `get_trampoline` will be created
    fs = [ Core.Box() for i in 1:1000 ]
    @noinline cf(f) = @cfunction $f Float64 ()
    cfs = Vector{Base.CFunction}(undef, length(fs))
    cf1 = cf(fs[1])
    @threads for i in 1:1000
        cfs[i] = cf(fs[i])
    end
    @test cfs[1] == cf1
    @test cfs[2] == cf(fs[2])
    @test length(unique(cfs)) == 1000
    ok = zeros(Int, threadpoolsize(:default))
    @threads :static for i in 1:10000
        i = mod1(i, 1000)
        fi = fs[i]
        cfi = cf(fi)
        GC.@preserve cfi begin
            ok[threadid() - threadpoolsize(:interactive)] += (cfi === cfs[i])
        end
    end
    @test sum(ok) == 10000
end
if cfunction_closure
    test_thread_cfunction()
end

# Thread safety of `jl_load_and_lookup`.
function test_load_and_lookup_18020(n)
    @threads for i in 1:n
        try
            ccall(:jl_load_and_lookup,
                  Ptr{Cvoid}, (Cstring, Cstring, Ref{Ptr{Cvoid}}),
                  "$i", :f, C_NULL)
        catch ex
            ex isa ErrorException || rethrow()
            startswith(ex.msg, "could not load library") || rethrow()
        end
    end
end
test_load_and_lookup_18020(10000)

# Nested threaded loops
# This may not be efficient/fully supported but should work without crashing.....
function test_nested_loops()
    a = zeros(Int, 100, 100)
    @threads for i in 1:100
        @threads for j in 1:100
            a[j, i] = i + j
        end
    end
    for i in 1:100
        for j in 1:100
            @test a[j, i] == i + j
        end
    end
end
test_nested_loops()

function test_thread_too_few_iters()
    x = Atomic()
    a = zeros(Int, threadpoolsize(:default)+2)
    threaded_loop(a, 1:threadpoolsize(:default)-1, x)
    found = zeros(Bool, threadpoolsize(:default)+2)
    for i=1:threadpoolsize(:default)-1
        found[a[i]] = true
    end
    @test x[] == threadpoolsize(:default)-1
    # Next test checks that all loop iterations ran,
    # and were unique (via pigeon-hole principle).
    @test !(false in found[1:threadpoolsize(:default)-1])
    @test !(true in found[threadpoolsize(:default):end])
end
test_thread_too_few_iters()

@testset "IntrusiveLinkedList" begin
    @test eltype(Base.IntrusiveLinkedList{Integer}) == Integer
    @test eltype(Base.LinkedList{Integer}) == Integer
    @test eltype(Base.IntrusiveLinkedList{<:Integer}) == Any
    @test eltype(Base.LinkedList{<:Integer}) == Any
    @test eltype(Base.IntrusiveLinkedList{<:Base.LinkedListItem{Integer}}) == Any

    t = Base.LinkedList{Integer}()
    @test eltype(t) == Integer
    @test isempty(t)
    @test length(t) == 0
    @test isempty(collect(t)::Vector{Integer})
    @test pushfirst!(t, 2) === t
    @test !isempty(t)
    @test length(t) == 1
    @test pushfirst!(t, 1) === t
    @test !isempty(t)
    @test length(t) == 2
    @test collect(t) == [1, 2]
    @test pop!(t) == 2
    @test !isempty(t)
    @test length(t) == 1
    @test collect(t) == [1]
    @test pop!(t) == 1
    @test isempty(t)
    @test length(t) == 0
    @test collect(t) == []

    @test push!(t, 1) === t
    @test !isempty(t)
    @test length(t) == 1
    @test push!(t, 2) === t
    @test !isempty(t)
    @test length(t) == 2
    @test collect(t) == [1, 2]
    @test popfirst!(t) == 1
    @test popfirst!(t) == 2
    @test isempty(collect(t)::Vector{Integer})

    @test push!(t, 5) === t
    @test push!(t, 6) === t
    @test push!(t, 7) === t
    @test length(t) === 3
    @test Base.list_deletefirst!(t, 1) === t
    @test length(t) === 3
    @test Base.list_deletefirst!(t, 6) === t
    @test length(t) === 2
    @test collect(t) == [5, 7]
    @test Base.list_deletefirst!(t, 6) === t
    @test length(t) === 2
    @test Base.list_deletefirst!(t, 7) === t
    @test length(t) === 1
    @test collect(t) == [5]
    @test Base.list_deletefirst!(t, 5) === t
    @test length(t) === 0
    @test collect(t) == []
    @test isempty(t)

    t2 = Base.LinkedList{Integer}()
    @test push!(t, 5) === t
    @test push!(t, 6) === t
    @test push!(t, 7) === t
    @test push!(t2, 2) === t2
    @test push!(t2, 3) === t2
    @test push!(t2, 4) === t2
    @test Base.list_append!!(t, t2) === t
    @test isempty(t2)
    @test isempty(collect(t2)::Vector{Integer})
    @test collect(t) == [5, 6, 7, 2, 3, 4]
    @test Base.list_append!!(t, t2) === t
    @test collect(t) == [5, 6, 7, 2, 3, 4]
    @test Base.list_append!!(t2, t) === t2
    @test isempty(t)
    @test collect(t2) == [5, 6, 7, 2, 3, 4]
    @test push!(t, 1) === t
    @test collect(t) == [1]
    @test Base.list_append!!(t2, t) === t2
    @test isempty(t)
    @test collect(t2) == [5, 6, 7, 2, 3, 4, 1]
end

let t = Timer(identity, 0.025, interval=0.025)
    out = stdout
    rd, wr = redirect_stdout()
    @async while isopen(rd)
        readline(rd)
    end
    try
        for i in 1:10000
            Threads.@threads for j in 1:1000
            end
            @show i
        end
    finally
        redirect_stdout(out)
        close(t)
    end
end

# shared workqueue

function pfib(n::Int)
    if n <= 1
        return n
    end
    t = Threads.@spawn pfib(n-2)
    return pfib(n-1) + fetch(t)::Int
end
@test pfib(20) == 6765


# scheduling wake/sleep test (#32511)
let t = Timer(t -> killjob("KILLING BY QUICK KILL WATCHDOG\n"), 600) # this test should take about 1-10 seconds
    for _ = 1:10^5
        @threads for idx in 1:1024; #=nothing=# end
    end
    close(t) # stop the fast watchdog
end

# issue #32575
let ch = Channel{Char}(0), t
    t = Task(()->for v in "hello" put!(ch, v) end)
    t.sticky = false
    bind(ch, t)
    schedule(t)
    @test String(collect(ch)) == "hello"
end

# errors inside @threads :static
function _atthreads_with_error(a, err)
    Threads.@threads :static for i in eachindex(a)
        if err
            error("failed")
        end
        a[i] = Threads.threadid()
    end
    a
end
@test_throws CompositeException _atthreads_with_error(zeros(threadpoolsize(:default)), true)
let a = zeros(threadpoolsize(:default))
    _atthreads_with_error(a, false)
    @test a == [threadpoolsize(:interactive) .+ (1:threadpoolsize(:default));]
end

# static schedule
function _atthreads_static_schedule(n)
    ids = zeros(Int, n)
    Threads.@threads :static for i = 1:n
        ids[i] = Threads.threadid()
    end
    return ids
end
@test _atthreads_static_schedule(threadpoolsize(:default)) == threadpoolsize(:interactive) .+ (1:threadpoolsize(:default))
@test _atthreads_static_schedule(1) == [threadpoolsize(:interactive) + 1;]
@test_throws(
    "`@threads :static` cannot be used concurrently or nested",
    @threads(for i = 1:1; _atthreads_static_schedule(threadpoolsize(:default)); end),
)

# dynamic schedule
function _atthreads_dynamic_schedule(n)
    inc = Threads.Atomic{Int}(0)
    flags = zeros(Int, n)
    Threads.@threads :dynamic for i = 1:n
        Threads.atomic_add!(inc, 1)
        flags[i] = 1
    end
    return inc[], flags
end
@test _atthreads_dynamic_schedule(threadpoolsize(:default)) == (threadpoolsize(:default), ones(threadpoolsize(:default)))
@test _atthreads_dynamic_schedule(1) == (1, ones(1))
@test _atthreads_dynamic_schedule(10) == (10, ones(10))
@test _atthreads_dynamic_schedule(threadpoolsize(:default) * 2) == (threadpoolsize(:default) * 2, ones(threadpoolsize(:default) * 2))

# nested dynamic schedule
function _atthreads_dynamic_dynamic_schedule()
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :dynamic for _ = 1:threadpoolsize(:default)
        Threads.@threads :dynamic for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return inc[]
end
@test _atthreads_dynamic_dynamic_schedule() == threadpoolsize(:default) * threadpoolsize(:default)

function _atthreads_static_dynamic_schedule()
    ids = zeros(Int, threadpoolsize(:default))
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :static for i = 1:threadpoolsize(:default)
        ids[i] = Threads.threadid()
        Threads.@threads :dynamic for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return ids, inc[]
end
@test _atthreads_static_dynamic_schedule() == (threadpoolsize(:interactive) .+ (1:threadpoolsize(:default)), threadpoolsize(:default) * threadpoolsize(:default))

# errors inside @threads :dynamic
function _atthreads_dynamic_with_error(a)
    Threads.@threads :dynamic for i in eachindex(a)
        error("user error in the loop body")
    end
    a
end
@test_throws "user error in the loop body" _atthreads_dynamic_with_error(zeros(threadpoolsize(:default)))

# collections without indexing: the error comes from the loop itself, not from its tasks (#45517)
function _atthreads_count(itr)
    inc = Threads.Atomic{Int}(0)
    Threads.@threads for _ in itr
        Threads.atomic_add!(inc, 1)
    end
    return inc[]
end
function _atthreads_static_count(itr)
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :static for _ in itr
        Threads.atomic_add!(inc, 1)
    end
    return inc[]
end
@testset "`@threads` over $(typeof(itr))" for itr in Any[
        Set(1:3), Dict(1 => 2), zip(1:3, 4:6), (x for x in 1:3), (x for x in 1:3 if isodd(x)),
        eachline(IOBuffer("a\nb")), Iterators.countfrom(1)]
    for f in (_atthreads_count, _atthreads_static_count)
        @test_throws ArgumentError f(itr)
        @test_throws ["`$(typeof(itr))`", "`Threads.@threads :greedy`", "`collect`"] f(itr)
    end
end
# types that are not arrays, but can be indexed
struct IndexableNonArray45517 end
Base.length(::IndexableNonArray45517) = 3
Base.firstindex(::IndexableNonArray45517) = 5
Base.getindex(::IndexableNonArray45517, i::Int) = 5 <= i <= 7 ? i : error("out of bounds")
@testset "`@threads` over $(typeof(itr))" for itr in Any[
        (1, 2, 3), (a=1, b=2, c=3), "abc", Core.svec(1, 2, 3), IndexableNonArray45517()]
    @test _atthreads_count(itr) == _atthreads_static_count(itr) == 3
end
# nothing is indexed if there are no iterations
@test _atthreads_count(Set{Int}()) == _atthreads_static_count(Set{Int}()) == 0
@test _atthreads_count(zip(1:0, 1:0)) == _atthreads_static_count(zip(1:0, 1:0)) == 0

####
# :greedy
###

function _atthreads_greedy_schedule(n)
    inc = Threads.Atomic{Int}(0)
    flags = zeros(Int, n)
    Threads.@threads :greedy for i = 1:n
        Threads.atomic_add!(inc, 1)
        flags[i] = 1
    end
    return inc[], flags
end
@test _atthreads_greedy_schedule(threadpoolsize(:default)) == (threadpoolsize(:default), ones(threadpoolsize(:default)))
@test _atthreads_greedy_schedule(1) == (1, ones(1))
@test _atthreads_greedy_schedule(10) == (10, ones(10))
@test _atthreads_greedy_schedule(threadpoolsize(:default) * 2) == (threadpoolsize(:default) * 2, ones(threadpoolsize(:default) * 2))

# the iterator expression is evaluated once
function _atthreads_greedy_iterator_evals()
    nevals = Ref(0)
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :greedy for _ in (nevals[] += 1; 1:10)
        Threads.atomic_add!(inc, 1)
    end
    return nevals[], inc[]
end
@test _atthreads_greedy_iterator_evals() == (1, 10)

# nested greedy schedule
function _atthreads_greedy_greedy_schedule()
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :greedy for _ = 1:threadpoolsize(:default)
        Threads.@threads :greedy for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return inc[]
end
@test _atthreads_greedy_greedy_schedule() == threadpoolsize(:default) * threadpoolsize(:default)

function _atthreads_greedy_dynamic_schedule()
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :greedy for _ = 1:threadpoolsize(:default)
        Threads.@threads :dynamic for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return inc[]
end
@test _atthreads_greedy_dynamic_schedule() == threadpoolsize(:default) * threadpoolsize(:default)

function _atthreads_dynamic_greedy_schedule()
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :dynamic for _ = 1:threadpoolsize(:default)
        Threads.@threads :greedy for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return inc[]
end
@test _atthreads_dynamic_greedy_schedule() == threadpoolsize(:default) * threadpoolsize(:default)

function _atthreads_static_greedy_schedule()
    ids = zeros(Int, threadpoolsize(:default))
    inc = Threads.Atomic{Int}(0)
    Threads.@threads :static for i = 1:threadpoolsize(:default)
        ids[i] = Threads.threadid()
        Threads.@threads :greedy for _ = 1:threadpoolsize(:default)
            Threads.atomic_add!(inc, 1)
        end
    end
    return ids, inc[]
end
@test _atthreads_static_greedy_schedule() == (threadpoolsize(:interactive) .+ (1:threadpoolsize(:default)), threadpoolsize(:default) * threadpoolsize(:default))

# errors inside @threads :greedy
function _atthreads_greedy_with_error(a)
    Threads.@threads :greedy for i in eachindex(a)
        error("user error in the loop body")
    end
    a
end
@test_throws "user error in the loop body" _atthreads_greedy_with_error(zeros(threadpoolsize(:default)))

####
# multi-argument loop
####

try
    @macroexpand @threads(for i = 1:10, j = 1:10; end)
catch ex
    @test ex isa ArgumentError
end

@testset "@spawn interpolation" begin
    # Issue #30896: evaluating arguments immediately
    begin
        outs = zeros(5)
        # Use interpolation to fill outs with the values of `i`
        @sync begin
            local i = 1
            while i <= 5
                Threads.@spawn setindex!(outs, $i, $i)
                i += 1
            end
        end
        @test outs == 1:5
    end

    # Test macro parsing for interpolating into Args
    @test fetch(Threads.@spawn 2+$2) == 4
    @test fetch(Threads.@spawn Int($(2.0))) == 2
    a = 2
    @test fetch(Threads.@spawn *($a,$a)) == a^2
    # Test macro parsing for interpolating into kwargs
    @test fetch(Threads.@spawn sort($([3 2; 1 0]), dims=2)) == [2 3; 0 1]
    @test fetch(Threads.@spawn sort([3 $2; 1 $0]; dims=$2)) == [2 3; 0 1]

    # Test macro parsing supports multiple levels of interpolation
    @testset "spawn macro multiple levels of interpolation" begin
        # Use `ch` to synchronize within the tests to run after the local variables are
        # updated, showcasing the problem and the solution.
        ch = Channel()   # (This synchronization fixes test failure reported in #34141.)

        @test fetch(Threads.@spawn "$($a)") == "$a"
        let a = 1
            # Interpolate the current value of `a` vs the value of `a` in the closure
            t = Threads.@spawn (take!(ch); :(+($$a, $a, a)))
            a = 2  # update `a` after spawning, before `t` runs
            put!(ch, nothing)  # now run t
            @test fetch(t) == Expr(:call, :+, 1, 2, :a)
        end

        # Test the difference between different levels of interpolation
        # Without interpolation, each spawned task sees the last value of `i` (6);
        # with interpolation, each spawned task has the value of `i` at time of `@spawn`.
        let
            oneinterp  = Vector{Any}(undef, 5)
            twointerps = Vector{Any}(undef, 5)
            @sync begin
               local i = 1
               while i <= 5
                   Threads.@spawn (take!(ch); setindex!(oneinterp, :($i), $i))
                   Threads.@spawn (take!(ch); setindex!(twointerps, :($($i)), $i))
                   i += 1
               end
               for _ in 1:10; put!(ch, nothing); end # Now run all the tasks.
            end
            # The first definition _didn't_ interpolate i
            @test oneinterp == fill(6, 5)
            # The second definition _did_ interpolate i
            @test twointerps == 1:5
        end
    end
end

@testset "@async interpolation" begin
    # Args
    @test fetch(@async 2+$2) == 4
    @test fetch(@async Int($(2.0))) == 2
    a = 2
    @test fetch(@async *($a,$a)) == a^2
    # kwargs
    @test fetch(@async sort($([3 2; 1 0]), dims=2)) == [2 3; 0 1]
    @test fetch(@async sort([3 $2; 1 $0]; dims=$2)) == [2 3; 0 1]

    # Supports multiple levels of interpolation
    @test fetch(@async :($a)) == a
    @test fetch(@async :($($a))) == a
    @test fetch(@async "$($a)") == "$a"
end

# Issue #34138
@testset "spawn interpolation: macrocalls" begin
    x = [reshape(1:4, 2, 2);]
    @test fetch(Threads.@spawn @. $exp(x)) == @. $exp(x)
    x = 2
    @test @eval(fetch(@async 2+$x)) == 4
end

# issue #34666
fib34666(x) =
    @sync begin
        function f(x)
            x in (0, 1) && return x
            a = Threads.@spawn f(x - 2)
            b = Threads.@spawn f(x - 1)
            return fetch(a) + fetch(b)
        end
        f(x)
    end
@test fib34666(25) == 75025

# issue #41324
@testset "Co-schedule" begin
    parent = Threads.@spawn begin
        child = @async begin end
        @test current_task().sticky == true
        @test Threads.threadid() == Threads.threadid(child)
        wait(child)
    end
    wait(parent)
    @test parent.sticky == true
end

function jitter_channel(f, k, delay, ntasks, schedule)
    x = Channel(ch -> foreach(i -> put!(ch, i), 1:k), 1)
    y = Channel(k) do ch
        g = i -> begin
            iseven(i) && sleep(delay)
            put!(ch, f(i))
        end
        Threads.foreach(g, x; schedule=schedule, ntasks=ntasks)
    end
    return y
end

@testset "Threads.foreach(f, ::Channel)" begin
    k = 50
    delay = 0.01
    expected = sin.(1:k)
    ordered_fair = collect(jitter_channel(sin, k, delay, 1, Threads.FairSchedule()))
    ordered_static = collect(jitter_channel(sin, k, delay, 1, Threads.StaticSchedule()))
    @test expected == ordered_fair
    @test expected == ordered_static

    unordered_fair = collect(jitter_channel(sin, k, delay, 10, Threads.FairSchedule()))
    unordered_static = collect(jitter_channel(sin, k, delay, 10, Threads.StaticSchedule()))
    @test Set(expected) == Set(unordered_fair)
    @test Set(expected) == Set(unordered_static)

    ys = Channel() do ys
        inner = Channel(xs -> foreach(i -> put!(xs, i), 1:3))
        Threads.foreach(x -> put!(ys, x), inner)
    end
    @test sort!(collect(ys)) == 1:3
end

# reproducible multi-threaded rand()

using Random

function reproducible_rand(r, i)
    if i == 0
        return UInt64(0)
    end
    r1 = rand(r, UInt64)*hash(i)
    t1 = Threads.@spawn reproducible_rand(r, i-1)
    t2 = Threads.@spawn reproducible_rand(r, i-1)
    r2 = rand(r, UInt64)
    return r1 + r2 + fetch(t1) + fetch(t2)
end

@testset "Task-local random" begin
    r = Random.TaskLocalRNG()
    Random.seed!(r, 23)
    val = reproducible_rand(r, 10)
    for i = 1:4
        Random.seed!(r, 23)
        @test reproducible_rand(r, 10) == val
    end
end

# @spawn racing with sync_end

hidden_spawn(f) = Threads.@spawn f()

function sync_end_race()
    y = Ref(:notset)
    local t
    @sync begin
        for _ in 1:6  # tweaked to maximize `nerror` below
            Threads.@spawn nothing
        end
        t = hidden_spawn() do
            Threads.@spawn y[] = :completed
        end
    end
    try
        wait(t)
    catch
        return :notscheduled
    end
    return y[]
end

function check_sync_end_race()
    @sync begin
        done = Threads.Atomic{Bool}(false)
        try
            # `Threads.@spawn` must fail to be scheduled or complete its execution:
            ncompleted = 0
            nnotscheduled = 0
            nerror = 0
            for i in 1:1000
                y = try
                    yield()
                    sync_end_race()
                catch err
                    if err isa CompositeException
                        if err.exceptions[1] isa Base.ScheduledAfterSyncException
                            nerror += 1
                            continue
                        end
                    end
                    rethrow()
                end
                y in (:completed, :notscheduled) || return (; i, y)
                ncompleted += y === :completed
                nnotscheduled += y === :notscheduled
            end
            # Useful for tuning the test:
            @debug "`check_sync_end_race` done" threadpoolsize(:default) ncompleted nnotscheduled nerror
        finally
            @atomic done[] = true
        end
    end
    return nothing
end

@testset "Racy `@spawn`" begin
    @test check_sync_end_race() === nothing
end

# If a task is interrupted just after it was woken, or while it runs, this must not end its next
# wait too, which has nothing to do with it.
if threadpoolsize(:default) > 1
    @testset "interrupting a task from a pool with several threads" begin
        heaps = Base.Partr.heaps[Threads._sym_to_tpid(:default) + 1]
        queued(t) = sum(heaps) do heap
            @lock heap.lock count(i -> heap.tasks[i] === t, 1:heap.ntasks)
        end
        # Let only this thread run `t`. If the current task is sticky, `t` then stays in the
        # multiqueue until the current task waits.
        pin(t) = @test ccall(:jl_set_task_tid, Cint, (Any, Cint), t, Threads.threadid() - 1) == 1
        function pinned_task(f)
            t = Task(f)
            t.sticky = false
            pin(t)
            return t
        end
        err = ErrorException("interrupt")
        interrupt(t) = schedule(t, err; error=true)
        # Return the exception from `f()`, and whether the next wait lasted until somebody had
        # notified `c`. Don't test the value that `wait` returns: it can get lost if a leftover
        # wakeup resumes the task while `notify` wakes it.
        function interrupted_then_wait(f, c, notified)
            e = try; f(); catch e; e; end
            return (e, @lock c (wait(c); notified[]))
        end
        function wake_and_fetch(t, c, notified)
            @test timedwait(() -> queued(t) == 0, 60) == :ok
            @test timedwait(() -> istaskdone(t) || @lock(c, notified[] = notify(c) == 1), 60) == :ok
            return fetch(t)
        end

        wait(Threads.@spawn :default begin
            current_task().sticky = true

            @testset "just woken, $name" for (name, f) in (
                    "schedule" => interrupt,
                    "throwto" => t -> yield(@task Base.throwto(t, err)))
                c, notified = Threads.Condition(), Ref(false)
                t = pinned_task(() -> interrupted_then_wait(() -> @lock(c, wait(c)), c, notified))
                yield(t) # returns when `t` waits, which also unpins it
                pin(t)
                @test @lock(c, notify(c)) == 1
                @test queued(t) == 1
                f(t)
                @test queued(t) <= 1
                @test wake_and_fetch(t, c, notified) == (err, true)
            end

            @testset "running" begin
                c, notified = Threads.Condition(), Ref(false)
                started, interrupted = Threads.Atomic{Bool}(false), Threads.Atomic{Bool}(false)
                t = Threads.@spawn begin
                    started[] = true
                    while !interrupted[]
                        GC.safepoint()
                    end
                    interrupted_then_wait(yield, c, notified)
                end
                while !started[]
                    yield()
                end
                interrupt(t)
                interrupted[] = true
                @test wake_and_fetch(t, c, notified) == (err, true)
            end

            # This also tests that the heaps stay in order when a task is removed from the middle.
            @testset "not started" begin
                tasks = [pinned_task(() -> i) for i in 1:500]
                for (i, t) in enumerate(tasks)
                    t.priority = (37i % 101) % UInt16
                    schedule(t)
                end
                foreach(interrupt, tasks[1:2:end])
                @test unique(map(queued, tasks)) == [1]
                for heap in heaps
                    @lock heap.lock begin
                        prio = [heap.tasks[i].priority for i in 1:heap.ntasks]
                        @test all(i -> prio[(i - 2) ÷ 8 + 1] <= prio[i], 2:length(prio))
                        @test heap.priority == minimum(prio; init=typemax(UInt16))
                    end
                end
                foreach(t -> wait(t; throw=false), tasks)
                @test all(i -> tasks[i].result === (isodd(i) ? err : i), 1:500)
            end
        end)
    end
end

@testset "no lost wakeups under bursty spawn (#61820, #50425)" begin
    # A multiqueue insert wakes one thread in the pool; bursts of tasks spawned
    # across an idle pool must all still run to completion (regression smoke test
    # that wake-one does not drop wakeups).
    for pool in (:default, :interactive)
        nt = Threads.threadpoolsize(pool)
        n = 50 * nt
        done = Threads.Atomic{Int}(0)
        for _ in 1:n
            Threads.@spawn pool Threads.atomic_add!(done, 1)
        end
        @test timedwait(() -> done[] == n, 60.0) === :ok
    end
    # nested spawns must also complete
    let n = 20 * Threads.threadpoolsize(:default)
        done = Threads.Atomic{Int}(0)
        for _ in 1:n
            Threads.@spawn begin
                a = Threads.@spawn Threads.atomic_add!(done, 1)
                b = Threads.@spawn Threads.atomic_add!(done, 1)
                fetch(a); fetch(b)
            end
        end
        @test timedwait(() -> done[] == 2n, 60.0) === :ok
    end
end

# A `yield` that fails must not leave the task in the multiqueue. Else the task is resumed
# later, in the middle of a wait that has nothing to do with it (#64406).
if threadpoolsize(:default) > 1
    @testset "failed yield" begin
        # Return the error of `f()`, called in a new task, and whether this leaves the task queued.
        error_and_queued(f) = fetch(Threads.@spawn :default begin
            ct = current_task()
            err = f()
            queued = any(Base.Partr.heaps[Threads._sym_to_tpid(:default) + 1]) do heap
                @lock heap.lock any(i -> heap.tasks[i] === ct, 1:heap.ntasks)
            end
            (err, queued)
        end)
        error_of(f) = try; f(); nothing; catch e; e; end
        function error_in_finalizer(f)
            ct = current_task()
            err = Ref{Any}()
            # try again if the finalizer runs on another thread
            run(x) = (current_task() === ct ? (err[] = error_of(f)) : finalizer(run, x); nothing)
            @noinline register() = (finalizer(run, Ref(0)); nothing)
            register()
            while !isassigned(err)
                GC.gc()
            end
            return err[]
        end

        in_finalizer = ErrorException("task switch not allowed from inside gc finalizer")
        let l = ReentrantLock()
            @lock l @test error_and_queued() do
                # `yield()` switches to this task rather than to the current one
                spawn_pinned(() -> nothing, Threads.threadid())
                error_in_finalizer(() -> lock(l)) # contended, so it calls `yield()`
            end == (in_finalizer, false)
        end
        let t = Task(() -> nothing)
            @test error_and_queued(() -> error_in_finalizer(() -> yield(t))) == (in_finalizer, false)
            @test !istaskstarted(t)
        end
        @test error_and_queued() do
            t = Task(() -> nothing)
            ccall(:jl_set_task_tid, Cint, (Any, Cint), t, other_default_tid() - 1)
            error_of(() -> yield(t))
        end == (ErrorException("cannot switch to task running on another thread"), false)
    end
end

@testset "deleting from a multiqueue heap" begin
    heap = Base.Partr.taskheap()
    tasks = [Task(() -> nothing) for _ in 1:100]
    for (i, t) in enumerate(tasks)
        t.priority = (37i % 101) % UInt16
        heap.tasks[i] = t
        @atomic heap.ntasks = i % Int32
        Base.Partr.multiq_sift_up(heap, i % Int32)
    end
    for t in tasks
        n = heap.ntasks
        idx = findfirst(i -> heap.tasks[i] === t, 1:n)
        Base.Partr.multiq_deleteat!(heap, idx % Int32)
        rest = heap.tasks[1:n-1]
        @test heap.ntasks == n - 1
        @test !isassigned(heap.tasks, n)
        @test t ∉ rest
        @test all(i -> rest[(i - 2) ÷ 8 + 1].priority <= rest[i].priority, 2:n-1)
        @test heap.priority == (n == 1 ? typemax(UInt16) : minimum(t -> t.priority, rest))
    end
end

# issue #41546, thread-safe package loading
@testset "package loading" begin
    ntasks = max(threadpoolsize(:default), 4)
    ch = Channel{Bool}(ntasks)
    barrier = Base.Event()
    old_act_proj = Base.ACTIVE_PROJECT[]
    try
        pushfirst!(LOAD_PATH, "@")
        Base.ACTIVE_PROJECT[] = joinpath(@__DIR__, "TestPkg")
        @sync begin
            for _ in 1:ntasks
                Threads.@spawn begin
                    put!(ch, true)
                    wait(barrier)
                    @eval using TestPkg
                end
            end
            for _ in 1:ntasks
                take!(ch)
            end
            close(ch)
            notify(barrier)
        end
        @test Base.root_module(@__MODULE__, :TestPkg) isa Module
    finally
        Base.ACTIVE_PROJECT[] = old_act_proj
        popfirst!(LOAD_PATH)
    end
end

# issue #49746, thread safety in `atexit(f)`
@testset "atexit thread safety" begin
    f = () -> nothing
    n = 100_000
    before_len = length(Base.atexit_hooks)
    @sync begin
        for _ in 1:n
            Threads.@spawn begin
                atexit(f)
            end
        end
    end
    @test length(Base.atexit_hooks) == before_len + n
    @test all(hook -> hook === f, Base.atexit_hooks[1 : n])

    # cleanup
    Base.@lock Base._atexit_hooks_lock begin
        deleteat!(Base.atexit_hooks, 1:n)
    end
end

# Thread safety of threadcall
function threadcall_threads()
    Threads.@threads for i = 1:8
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
end
@testset "threadcall + threads" begin
    threadcall_threads() #Shouldn't crash!
end

@testset "Wait multiple tasks" begin
    convert_tasks(t, x) = x
    convert_tasks(::Set{Task}, x::Vector{Task}) = Set{Task}(x)
    convert_tasks(::Tuple{Task}, x::Vector{Task}) = tuple(x...)

    function create_tasks()
        tasks = Task[]
        event = Threads.Event()
        push!(tasks,
              Threads.@spawn begin
                  sleep(0.01)
              end)
        push!(tasks,
              Threads.@spawn begin
                  sleep(0.02)
              end)
        push!(tasks,
              Threads.@spawn begin
                  wait(event)
              end)
        return tasks, event
    end

    function teardown(tasks, event)
        notify(event)
        waitall(resize!(tasks, 3), throw=true)
    end

    for tasks_type in (Vector{Task}, Set{Task}, Tuple{Task})
        @testset "waitany" begin
            @testset "throw=false" begin
                tasks, event = create_tasks()
                wait(tasks[1])
                wait(tasks[2])
                done,  pending = waitany(convert_tasks(tasks_type, tasks); throw=false)
                @test length(done) == 2
                @test tasks[1] ∈ done
                @test tasks[2] ∈ done
                @test length(pending) == 1
                @test tasks[3] ∈ pending
                teardown(tasks, event)
            end

            @testset "throw=true" begin
                tasks, event = create_tasks()
                push!(tasks, Threads.@spawn error("Error"))
                wait(tasks[end]; throw=false)

                @test_throws CompositeException begin
                    waitany(convert_tasks(tasks_type, tasks); throw=true)
                end

                teardown(tasks, event)
            end
        end

        @testset "waitall" begin
            @testset "All tasks succeed" begin
                tasks, event = create_tasks()

                wait(tasks[1])
                wait(tasks[2])
                waiter = Threads.@spawn waitall(convert_tasks(tasks_type, tasks))
                @test !istaskdone(waiter)

                notify(event)
                done, pending = fetch(waiter)
                @test length(done) == 3
                @test tasks[1] ∈ done
                @test tasks[2] ∈ done
                @test tasks[3] ∈ done
                @test length(pending) == 0
            end

            @testset "failfast=true, throw=false" begin
                tasks, event = create_tasks()
                push!(tasks, Threads.@spawn error("Error"))

                wait(tasks[1])
                wait(tasks[2])
                waiter = Threads.@spawn waitall(convert_tasks(tasks_type, tasks); failfast=true, throw=false)

                done, pending = fetch(waiter)
                @test length(done) == 3
                @test tasks[1] ∈ done
                @test tasks[2] ∈ done
                @test tasks[4] ∈ done
                @test length(pending) == 1
                @test tasks[3] ∈ pending

                teardown(tasks, event)
            end

            @testset "failfast=false, throw=true" begin
                tasks, event = create_tasks()
                push!(tasks, Threads.@spawn error("Error"))

                notify(event)

                @test_throws CompositeException begin
                    waitall(convert_tasks(tasks_type, tasks); failfast=false, throw=true)
                end

                @test all(istaskdone.(tasks))

                teardown(tasks, event)
            end

            @testset "failfast=true, throw=true" begin
                tasks, event = create_tasks()
                push!(tasks, Threads.@spawn error("Error"))

                @test_throws CompositeException begin
                    waitall(convert_tasks(tasks_type, tasks); failfast=true, throw=true)
                end

                @test !istaskdone(tasks[3])

                teardown(tasks, event)

                @test_throws CompositeException begin
                    waitall(Threads.@spawn(div(1, i)) for i = 0:1)
                end

                tasks = [Threads.@spawn(div(1, i)) for i = 0:1]
                wait(tasks[1]; throw=false)
                wait(tasks[2]; throw=false)
                @test_throws CompositeException waitall(tasks)
            end
        end
    end

    # Tasks completing on other threads while the waiter registers with them
    # or runs its bookkeeping between two wakes: the multi-wait used to keep
    # a partially registered entry across wakes and deadlock within a few
    # iterations of this loop.
    if threadpoolsize() > 1
        @testset "concurrent completions" begin
            for _ in 1:20_000
                tasks = [Threads.@spawn nothing for _ in 1:3]
                done, pending = waitall(tasks)
                @test length(done) == 3 && isempty(pending)
            end
            for _ in 1:2_000
                event = Threads.Event()
                tasks = [Threads.@spawn(wait(event)), Threads.@spawn(nothing), Threads.@spawn(wait(event))]
                done, pending = waitany(tasks)
                @test tasks[2] in done
                notify(event)
                done, pending = waitall(tasks)
                @test length(done) == 3 && isempty(pending)
            end
        end
    end
end

@testset "Base.Experimental.task_metrics" begin
    t = Task(() -> nothing)
    @test_throws "const field" t.metrics_enabled = true
    is_task_metrics_enabled() = fetch(Threads.@spawn current_task().metrics_enabled)
    @test !is_task_metrics_enabled()
    try
        @testset "once" begin
            Base.Experimental.task_metrics(true)
            @test is_task_metrics_enabled()
            Base.Experimental.task_metrics(false)
            @test !is_task_metrics_enabled()
        end
        @testset "multiple" begin
            Base.Experimental.task_metrics(true)  # 1
            Base.Experimental.task_metrics(true)  # 2
            Base.Experimental.task_metrics(true)  # 3
            @test is_task_metrics_enabled()
            Base.Experimental.task_metrics(false) # 2
            @test is_task_metrics_enabled()
            Base.Experimental.task_metrics(false) # 1
            @test is_task_metrics_enabled()
            @sync for i in 1:5                    # 0 (not negative)
                Threads.@spawn Base.Experimental.task_metrics(false)
            end
            @test !is_task_metrics_enabled()
            Base.Experimental.task_metrics(true)  # 1
            @test is_task_metrics_enabled()
        end
    finally
        while is_task_metrics_enabled()
            Base.Experimental.task_metrics(false)
        end
    end
end

@testset "race on `BigFloat` precision when constructing `Rational` from `AbstractIrrational`" begin
    function test_racy_rational_from_irrational(::Type{Rational{I}}, c::AbstractIrrational) where {I}
        function construct()
            Rational{I}(c)
        end
        function is_racy_rational_from_irrational()
            # `local` is needed to avoid sharing (and racily clobbering) the
            # outer function's `task`/`ok` while it is fetching them
            local task, ok
            worker_count = 10 * Threads.nthreads()
            task = ConcurrencyUtilities.run_concurrently_in_new_task(construct, worker_count)
            schedule(task)
            ok = true
            while !istaskdone(task)
                for _ ∈ 1:1000000
                    ok &= precision(BigFloat) === prec
                end
                GC.safepoint()
                yield()
            end
            fetch(task)
            ok
        end
        prec = precision(BigFloat)
        task = ConcurrencyUtilities.new_task_nonsticky(is_racy_rational_from_irrational)
        schedule(task)
        ok = fetch(task)::Bool
        setprecision(BigFloat, prec)
        ok
    end
    @testset "c: $c" for c ∈ AbstractIrrationalExamples.examples
        Q = Rational{Int128}
        # metatest: `test_racy_rational_from_irrational` needs the constructor
        # to not be constant folded away, otherwise it's not testing anything.
        @test !Core.Compiler.is_foldable(Base.infer_effects(Q, Tuple{typeof(c)}))
        # test for race
        @test test_racy_rational_from_irrational(Q, c)
    end
end

@testset "full `BigFloat` exponent range on every thread" begin
    emax = Base.MPFR.get_emax_max()
    zs = [big(1.0) for _ in 1:threadpoolsize(:default)]
    xs = similar(zs)
    Threads.@threads :static for i in eachindex(zs)
        # first without making a `BigFloat` on this thread
        @ccall Base.MPFR.libmpfr.mpfr_mul_2si(zs[i]::Ref{BigFloat}, zs[i]::Ref{BigFloat}, (emax - 1)::Clong, 0::Cint)::Cint
        xs[i] = ldexp(big(1.0), emax - 1)
    end
    @test all(isfinite, zs)
    @test all(isfinite, xs)
end

@testset "task time counters" begin
    @testset "enabled" begin
        try
            Base.Experimental.task_metrics(true)
            start_time = time_ns()
            t = Threads.@spawn peakflops(1024)
            wait(t)
            end_time = time_ns()
            wall_time_delta = end_time - start_time
            @test t.metrics_enabled
            @test Base.Experimental.task_running_time_ns(t) > 0
            @test Base.Experimental.task_wall_time_ns(t) > 0
            @test Base.Experimental.task_wall_time_ns(t) >= Base.Experimental.task_running_time_ns(t)
            @test wall_time_delta > Base.Experimental.task_wall_time_ns(t)
        finally
            Base.Experimental.task_metrics(false)
        end
    end
    @testset "disabled" begin
        t = Threads.@spawn peakflops(1024)
        wait(t)
        @test !t.metrics_enabled
        @test isnothing(Base.Experimental.task_running_time_ns(t))
        @test isnothing(Base.Experimental.task_wall_time_ns(t))
    end
    @testset "task not run" begin
        t1 = Task(() -> nothing)
        @test !t1.metrics_enabled
        @test isnothing(Base.Experimental.task_running_time_ns(t1))
        @test isnothing(Base.Experimental.task_wall_time_ns(t1))
        try
            Base.Experimental.task_metrics(true)
            t2 = Task(() -> nothing)
            @test t2.metrics_enabled
            @test Base.Experimental.task_running_time_ns(t2) == 0
            @test Base.Experimental.task_wall_time_ns(t2) == 0
        finally
            Base.Experimental.task_metrics(false)
        end
    end
    @testset "task failure" begin
        try
            Base.Experimental.task_metrics(true)
            t = Threads.@spawn error("this task failed")
            @test_throws "this task failed" wait(t)
            @test Base.Experimental.task_running_time_ns(t) > 0
            @test Base.Experimental.task_wall_time_ns(t) > 0
            @test Base.Experimental.task_wall_time_ns(t) >= Base.Experimental.task_running_time_ns(t)
        finally
            Base.Experimental.task_metrics(false)
        end
    end
    @testset "direct yield(t)" begin
        try
            Base.Experimental.task_metrics(true)
            start = time_ns()
            t_outer = Threads.@spawn begin
                t_inner = Task(() -> peakflops(1024))
                t_inner.sticky = false
                # directly yield to `t_inner` rather calling `schedule(t_inner)`
                yield(t_inner)
                wait(t_inner)
                @test Base.Experimental.task_running_time_ns(t_inner) > 0
                @test Base.Experimental.task_wall_time_ns(t_inner) > 0
                @test Base.Experimental.task_wall_time_ns(t_inner) >= Base.Experimental.task_running_time_ns(t_inner)
            end
            wait(t_outer)
            delta = time_ns() - start
            @test Base.Experimental.task_running_time_ns(t_outer) > 0
            @test Base.Experimental.task_wall_time_ns(t_outer) > 0
            @test Base.Experimental.task_wall_time_ns(t_outer) >= Base.Experimental.task_running_time_ns(t_outer)
            @test Base.Experimental.task_wall_time_ns(t_outer) < delta
        finally
            Base.Experimental.task_metrics(false)
        end
    end
    @testset "bad schedule" begin
        try
            Base.Experimental.task_metrics(true)
            t1 = Task((x) -> 1)
            schedule(t1) # MethodError
            yield()
            @assert istaskfailed(t1)
            @test Base.Experimental.task_running_time_ns(t1) > 0
            @test Base.Experimental.task_wall_time_ns(t1) > 0
            foo(a, b) = a + b
            t2 = Task(() -> (peakflops(1024); foo(wait())))
            schedule(t2)
            yield()
            @assert istaskstarted(t1) && !istaskdone(t2)
            schedule(t2, 1)
            yield()
            @assert istaskfailed(t2)
            @test Base.Experimental.task_running_time_ns(t2) > 0
            @test Base.Experimental.task_wall_time_ns(t2) > 0
        finally
            Base.Experimental.task_metrics(false)
        end
    end
    @testset "continuously update until task done" begin
        try
            Base.Experimental.task_metrics(true)
            last_running_time = Ref(typemax(Int))
            last_wall_time = Ref(typemax(Int))
            t = Threads.@spawn begin
                running_time = Base.Experimental.task_running_time_ns()
                wall_time = Base.Experimental.task_wall_time_ns()
                for _ in 1:5
                    x = time_ns()
                    while time_ns() < x + 100
                    end
                    new_running_time = Base.Experimental.task_running_time_ns()
                    new_wall_time = Base.Experimental.task_wall_time_ns()
                    @test new_running_time > running_time
                    @test new_wall_time > wall_time
                    running_time = new_running_time
                    wall_time = new_wall_time
                end
                last_running_time[] = running_time
                last_wall_time[] = wall_time
            end
            wait(t)
            final_running_time = Base.Experimental.task_running_time_ns(t)
            final_wall_time = Base.Experimental.task_wall_time_ns(t)
            @test last_running_time[] < final_running_time
            @test last_wall_time[] < final_wall_time
            # ensure many more tasks are run to make sure the counters are
            # not being updated after a task is done e.g. only when a new task is found
            @sync for _ in 1:Threads.nthreads()
                Threads.@spawn rand()
            end
            @test final_running_time == Base.Experimental.task_running_time_ns(t)
            @test final_wall_time == Base.Experimental.task_wall_time_ns(t)
        finally
            Base.Experimental.task_metrics(false)
        end
    end
end

@testset "task time counters: lots of spawns" begin
    using Dates
    try
        Base.Experimental.task_metrics(true)
        # create more tasks than we have threads.
        # - all tasks must have: cpu time <= wall time
        # - some tasks must have: cpu time < wall time
        # - summing across all tasks we must have: total cpu time <= available cpu time
        n_tasks = 2 * Threads.nthreads(:default)
        cpu_times = Vector{UInt64}(undef, n_tasks)
        wall_times = Vector{UInt64}(undef, n_tasks)
        start_time = time_ns()
        @sync begin
            for i in 1:n_tasks
                start_time_i = time_ns()
                task_i = Threads.@spawn peakflops(1024)
                Threads.@spawn begin
                    wait(task_i)
                    end_time_i = time_ns()
                    wall_time_delta_i = end_time_i - start_time_i
                    cpu_times[$i] = cpu_time_i = Base.Experimental.task_running_time_ns(task_i)
                    wall_times[$i] = wall_time_i = Base.Experimental.task_wall_time_ns(task_i)
                    # task should have recorded some cpu-time and some wall-time
                    @test cpu_time_i > 0
                    @test wall_time_i > 0
                    # task cpu-time cannot be greater than its wall-time
                    @test wall_time_i >= cpu_time_i
                    # task wall-time must be less than our manually measured wall-time
                    # between calling `@spawn` and returning from `wait`.
                    @test wall_time_delta_i > wall_time_i
                end
            end
        end
        end_time = time_ns()
        wall_time_delta = (end_time - start_time)
        available_cpu_time = wall_time_delta * Threads.nthreads(:default)
        summed_cpu_time = sum(cpu_times)
        # total CPU time from all tasks can't exceed what was actually available.
        @test available_cpu_time > summed_cpu_time
        # some tasks must have cpu-time less than their wall-time, because we had more tasks
        # than threads.
        summed_wall_time = sum(wall_times)
        @test summed_wall_time > summed_cpu_time
    finally
        Base.Experimental.task_metrics(false)
    end
end

# Wrap the include in the testset rather than the file body (see above).
@testset "@threads comprehensions" include("threads_comprehensions.jl")

# This test is designed to trigger the performance regression from #60241:
#   Thread 1                           Thread 2
#   --------                           --------
#   call f()
#     infer f(), g()
#     emit LLVM IR f()
#       set f() invoke
#     emit LLVM IR g() (slow!)         call f()
#       ...                              materialize f()
#       ...                                emit trampoline for g()
#                                        run f()
#                                          tojlinvoke trampoline for g()
#     call f()
#       f() already materialized
#
# We can tell the trampoline was generated if calling f() with a large integer
# allocates (the trampoline will box the integer).

@testset "Race invoke trampolines" begin
    for i=1:10
        @eval begin
            @noinline function g(x)
                x = @big_expr(2500, x)
                if x > 0
                    f(x-1)
                else
                    0
                end
            end

            @noinline function f(x)
                if x > 0
                    g(x-1)
                else
                    0
                end
            end

            t = Threads.@spawn f(10)
            f(10)
            wait(t)
        end

        @test @eval @allocations(f(10000)) == 0
    end
end

# TODO: @big_expr was originally 4000 (more-or-less flisp's limit), but JL runs
# out of stack space sooner
@test_broken false

# Forcible task abandonment (unsafe_abandon!): the victim must be running
# on a thread of its own while the driver keeps executing.
if threadpoolsize() >= 2
    # Not run: a committed abandonment discards the victim's thread context at
    # an arbitrary instruction, and the runtime cannot detect every state in
    # which that corrupts it. On macOS the redirect can also be lost after the
    # request committed, which hangs `unsafe_abandon!` (#63985). Nothing in Base
    # calls `unsafe_abandon!` yet.
    false && @testset "task abandonment wakes waiters" begin
        # Synchronize on observable state, never on timing: the spin counter
        # proves the victim is executing its loop on a thread.
        spins = Threads.Atomic{Int}(0)
        victim = Threads.@spawn begin
            x = Ref(1.0)
            while true
                x[] = x[] * 1.0000001 + 0.1
                Threads.atomic_add!(spins, 1)
                # Safepoint needed. Otherwise it causes GC hang.
                GC.safepoint()
            end
        end
        watcher = @async wait(victim)
        c0 = spins[]
        while spins[] <= c0 + 10
            yield()
        end
        rescue() = (t = Task(() -> (while true; wait(); end)); t.sticky = false; t)
        # A refusal is transient (the victim may momentarily be inside the
        # allocator or a runtime lock); retry until the abandonment commits.
        while !Base.unsafe_abandon!(victim, rescue())
            yield()
        end
        # unsafe_abandon! returns after the verdict settles: the states are
        # already final.
        @test istaskdone(victim)
        @test victim.state === :abandoned
        @test istaskfailed(victim)
        # the staged abandonment outcome, not a value leaked mid-request
        @test victim.result isa Base.CancellationRequest
        # the watcher must be woken (abandoned tasks skip the regular
        # completion path)
        @test_throws TaskFailedException fetch(watcher)
    end

    false && @testset "unsafe_abandon! validates at delivery and can refuse" begin
        # A victim cycling a ReentrantLock (which inhibits finalizers while
        # held) must never be abandoned mid-hold: the delivery-point
        # validation refuses instead of corrupting runtime bookkeeping.
        # Abandon spam either gets a clean refusal or commits during an
        # unlocked window; on refusal the victim must be left untouched -
        # still running, and with its eventual completion value intact.
        lk = ReentrantLock()
        stop = Threads.Atomic{Bool}(false)
        cycles = Threads.Atomic{Int}(0)
        victim = Threads.@spawn begin
            while !stop[]
                lock(lk)
                try
                    x = 0
                    for i in 1:2000
                        x += i
                    end
                    Threads.atomic_add!(cycles, 1)
                finally
                    unlock(lk)
                end
            end
            :completed
        end
        c0 = cycles[]
        while cycles[] <= c0
            yield()
        end
        committed = false
        while !committed
            rescue = Task(() -> (while true; wait(); end))
            rescue.sticky = false
            committed = Base.unsafe_abandon!(victim, rescue)
            if !committed
                # refusal must leave the victim untouched and running
                @test !istaskdone(victim)
                yield()
            end
        end
        @test committed
        @test victim.state === :abandoned
        # runtime must be healthy afterwards (finalizers not leaked-inhibited)
        GC.gc(false)
    end

    # Linux-only: blocks the abandon signal by number (SIGUSR2 == 12) and uses
    # Linux's SIG_BLOCK/SIG_UNBLOCK values.
    Sys.islinux() && @testset "an undelivered abandonment withdraws cleanly" begin
        # Block the abandon signal in the victim so delivery cannot happen,
        # and exercise the request/poll/withdraw primitives directly: the
        # withdrawal must return every published effect, leaving the victim
        # untouched - including its eventual completion value.
        started = Threads.Atomic{Bool}(false)
        release = Threads.Atomic{Bool}(false)
        victim = Threads.@spawn begin
            # block SIGUSR2 on this thread
            sset = zeros(UInt8, 128)
            ccall(:sigemptyset, Cint, (Ptr{UInt8},), sset)
            ccall(:sigaddset, Cint, (Ptr{UInt8}, Cint), sset, 12) # SIGUSR2
            ccall(:pthread_sigmask, Cint, (Cint, Ptr{UInt8}, Ptr{Cvoid}), 0 #= SIG_BLOCK =#, sset, C_NULL)
            started[] = true
            # spin in compute so the task stays current on its thread
            while !release[]
                ccall(:jl_cpu_pause, Cvoid, ())
            end
            ccall(:pthread_sigmask, Cint, (Cint, Ptr{UInt8}, Ptr{Cvoid}), 1 #= SIG_UNBLOCK =#, sset, C_NULL)
            :survived
        end
        while !started[]
            yield()
        end
        rescue = Task(() -> (while true; wait(); end))
        rescue.sticky = false
        tid = ccall(:jl_abandon_task_request, Cint, (Any, Any, Any, Ptr{Cvoid}),
                    victim, rescue, Base.CancellationRequest(0x4), C_NULL)
        @test tid >= 0
        # undeliverable: the request stays pending
        @test ccall(:jl_abandon_task_poll, Cint, (Int16,), tid % Int16) == 0
        @test ccall(:jl_abandon_task_withdraw, Cint, (Int16,), tid % Int16) == 1
        @test !istaskdone(victim)         # not falsely marked :abandoned
        release[] = true                  # victim completes normally afterwards
        @test fetch(victim) === :survived
        # the withdrawal returned the rescue task's affinity claim
        @test Threads.threadid(rescue) == 0
    end
end

# A reset must not mix the values of two rounds: the task would find the token of the next one.
@inline function round_work(x) # returns `x`
    y = x % UInt | 1
    for _ in 1:10^5
        y ⊻= y << 13; y ⊻= y >> 7; y ⊻= y << 17
    end
    return x + (y == 0)
end
function cancelled_rounds(tokens, stop)
    v = (0, 0, 0, 0, 0) # with these, `token` is in a spill slot
    for token in tokens
        while true
            v = round_work.(v)
            (v[1] < 3 || stop[]) && break
        end
        Base.@cancel_check token
        allequal(v) || return v
        v = v .+ 1
    end
    return :finished
end
if threadpoolsize() >= 2
    let sources = [Base.CancellationTokenSource() for _ in 1:5], stop = Threads.Atomic{Bool}(false)
        t = Threads.@spawn cancelled_rounds(Base.CancellationToken.(sources), stop)
        while !istaskdone(t) && t.bound_cancel_token !== sources[3]
            GC.safepoint()
        end
        Base.cancel!(sources[3]) # the fourth round goes on until `stop[]`
        sleep(0.1)
        stop[] = true
        @test_throws Base.CancellationRequest try fetch(t) catch e; throw(e.task.result) end
    end
end

# Issue #65027: test for inference waiting on a reservation whose owner is compiling.
if threadpoolsize() >= 2
    let m = Module()
        @eval m begin
            const in_generator = Threads.Atomic{Bool}(false)
            const compiling = Threads.Atomic{Bool}(false)
            helper(::Type{T}) where {T} = sizeof(T) + 1
            @generated function gen(x::T) where {T}
                in_generator[] = true
                t = time()
                while !compiling[] && time() - t < 10
                    GC.safepoint()
                end
                # Allow time for the other task to wait for f's reservation.
                t = time()
                while time() - t < 0.5
                    GC.safepoint()
                end
                n = helper(T)
                return :(x * $n)
            end
            f(x) = gen(x) + 1
        end
        t = Threads.@spawn begin
            while !m.in_generator[]
                yield()
            end
            m.compiling[] = true
            Base.invokelatest(m.f, 2)
        end
        @test Core.Compiler.return_type(m.f, Tuple{Int}) === Int
        @test fetch(t) == 2 * (sizeof(Int) + 1) + 1
    end
end

# GC must be able to stop a loop whose only safepoint is in a callee compiled after an
# atomic modify. This relies on callees being compiled in reverse order of their calls.
mutable struct AtomicModifyInBatch
    @atomic x::Int
end
@noinline spin_callee_in_batch(started) = (started[] = true; nothing)
@noinline atomic_modify_in_batch(c) = @atomic c.x += 1
function spin_then_atomic_modify(c, started, stop)
    while !stop[]
        spin_callee_in_batch(started)
    end
    atomic_modify_in_batch(c)
end
if threadpoolsize(:default) > 1
    let c = AtomicModifyInBatch(0), started = Threads.Atomic{Bool}(false), stop = Threads.Atomic{Bool}(false)
        t = spawn_pinned(() -> spin_then_atomic_modify(c, started, stop), other_default_tid())
        while !started[]
            yield()
        end
        GC.gc() # the callee's entry safepoint is the only one in the loop
        stop[] = true
        wait(t)
        @test (@atomic c.x) == 1
    end
end

# A lookup without the lock must see every method while another thread's insertion converts
# the function's method list into a typemap level (more than MAX_METHLIST_COUNT = 6 entries).
struct RelinkRaceArg{N} end
function relink_race_misses(m::Module, rounds::Int)
    sigs = Vector{Any}(undef, rounds)
    worlds = zeros(UInt, rounds)
    cur = Threads.Atomic{Int}(0)
    stop = Threads.Atomic{Bool}(false)
    misses = Threads.Atomic{Int}(0)
    reader = spawn_pinned(other_default_tid()) do
        while !stop[]
            GC.safepoint()
            r = cur[]
            r == 0 && continue
            ms = Base._methods_by_ftype(sigs[r], -1, worlds[r])
            (ms isa Vector && !isempty(ms)) || Threads.atomic_add!(misses, 1)
        end
    end
    for r in 1:rounds
        f = Symbol(:relink_race_, r)
        # looked up by the reader, and the last entry of the list once the others are added
        Core.eval(m, :($f(::NamedTuple, ::Symbol) = 0))
        for i in 1:6
            Core.eval(m, :($f(::NamedTuple, ::$RelinkRaceArg{$i}) = $i))
        end
        sigs[r] = Tuple{typeof(Base.invokelatest(getglobal, m, f)), NamedTuple{(:a,),Tuple{Int}}, Symbol}
        worlds[r] = Base.get_world_counter()
        cur[] = r
        # the 8th method converts the list
        Core.eval(m, :($f(::NamedTuple, ::$RelinkRaceArg{7}) = 7))
    end
    stop[] = true
    wait(reader)
    return misses[]
end
if threadpoolsize(:default) > 1
    @test relink_race_misses(Module(), 5000) == 0
end

# A reset must not abandon the runtime while it compiles a function that is called behind a point.
# The process would hang, since the runtime does not release its locks.
@noinline compiled_when_called(x::Int, ::Val{N}) where {N} = (for i in 1:N; x = 3x ⊻ i; end; x)
function call_behind_point(v, call)
    Base.@cancel_check
    return call ? compiled_when_called(1, v) : 0
end
if threadpoolsize() >= 2
    let t = Threads.@spawn foreach(n -> call_behind_point(Val(n), true), 1:10)
        while !istaskdone(t)
            GC.safepoint()
            tid = @ccall jl_get_task_tid(t::Any)::Int16
            tid >= 0 && @ccall jl_send_preempt_signal(tid::Int16)::Cvoid
        end
        wait(t)
    end
end

# Threads that create opaque closures with the same signature share a wrapper, and must wait for the
# thread that compiles it
@testset "concurrent opaque closure construction" begin
    @noinline call_oc(oc, x, y) = oc(x, x, y)
    for k in 1:10
        name = gensym(:OCArg)
        @eval mutable struct $name; x::Int; end
        T = @eval $name # a new type, so that the wrapper is not compiled yet
        ir = first(only(Base.code_ircode((a, b, c) -> c, (T, T, T))))
        ir.argtypes[1] = Tuple{}
        ocs = Vector{Any}(undef, 4 * nthreads())
        started = Atomic{Int}(0)
        @threads :static for t in 1:nthreads()
            atomic_add!(started, 1)
            while started[] < nthreads()
                GC.safepoint()
            end
            for i in t:nthreads():length(ocs)
                ocs[i] = Core.OpaqueClosure(ir)
            end
        end
        @test all(ocs) do oc
            y = invokelatest(T, k)
            invokelatest(call_oc, oc, y, y) === y
        end
    end
end

# A thread that calls the GC while it is disabled stops for a collection that started before.
# Returns `nothing` if the collection didn't start before.
function gc_disabled_during_collection(delay)
    # a `ccall` by name can have a safepoint, since it looks the function up
    gc_collect, gc_enable, gc_is_enabled, gc_num =
        cglobal.((:jl_gc_collect, :jl_gc_enable, :jl_gc_is_globally_enabled, :jl_gc_num))
    ready, waited, disabled, done, stuck = Atomic{Int}(0), (Atomic{Bool}(false) for _ in 1:4)...
    @threads :static for i in 1:3
        atomic_add!(ready, 1)
        while ready[] < 3
            GC.safepoint()
        end
        i == 1 || atomic_add!(ready, 1) # no safepoint after this
        t = time_ns()
        if i == 1 # starts a collection, which waits for the other two threads
            while ready[] < 5
                GC.safepoint() # another collection can have stopped them before
            end
            ccall(gc_collect, Cvoid, (Cint,), 2)
        elseif i == 2 # disables the GC, which waits for the end of a collection that has started
            while time_ns() - t < delay; end
            before = ccall(gc_num, Base.GC_Num, ()).total_time_to_safepoint
            ccall(gc_enable, Cint, (Cint,), 0)
            waited[] = ccall(gc_num, Base.GC_Num, ()).total_time_to_safepoint != before
            ccall(gc_enable, Cint, (Cint,), 1)
            done[] = true
        else # only stops if it calls the GC while that is disabled
            while !done[] && time_ns() - t < (disabled[] ? 10_000_000_000 : 1_000_000_000)
                if ccall(gc_is_enabled, Cint, ()) == 0
                    disabled[] = true
                    ccall(gc_collect, Cvoid, (Cint,), 2)
                end
            end
            stuck[] = disabled[] && !done[]
        end
    end
    return stuck[] ? false : waited[] && disabled[] ? true : nothing
end
if threadpoolsize(:default) >= 3 && Base.USING_STOCK_GC
    tries = (gc_disabled_during_collection(ms * 1_000_000) for ms in 1:100)
    @test first(Iterators.filter(!isnothing, tries))
end

# disarm the watchdog, so that it does not kill whatever this process runs next (keep this last)
close(threads_watchdog_timer)

# Allocations on one thread must not be missing from the total while another one enables and
# disables the GC (#64042)
@noinline alloc100() = Memory{UInt8}(undef, 100)
function gc_count_misses(seconds)
    stop = Atomic{Bool}(false)
    started = Atomic{Bool}(false)
    toggler = @spawn begin
        total = Ref{Int64}(0)
        started[] = true
        while !stop[]
            GC.enable(false)
            Base.gc_bytes(total) # shares the counters' cache lines, which makes a race likelier
            GC.enable(true)
        end
    end
    while !started[]
        yield()
    end
    misses = 0
    before, after = Ref{Int64}(0), Ref{Int64}(0)
    deadline = time_ns() + seconds * 1e9
    while time_ns() < deadline
        for _ in 1:1000
            Base.gc_bytes(before)
            Base.donotdelete(alloc100())
            # only defers the count while the GC is disabled
            iszero(@ccall jl_gc_is_globally_enabled()::Cint) && GC.gc(false)
            Base.gc_bytes(after)
            misses += after[] - before[] < 100
        end
    end
    stop[] = true
    wait(toggler)
    return misses
end
if threadpoolsize(:default) > 1
    @test gc_count_misses(1) == 0
end

# Defining a method invalidates the callers of its callers, while other threads finish the
# inference of more of them. The code of `caller` has many edges after the one to `middle`, so
# that recording its backedges takes a while.
threadpoolsize(:default) > 1 && @testset "defining methods while other threads infer their callers" begin
    m = Module()
    @eval m begin
        base(x) = x
        @noinline middle(x) = base(x)
        callee(::Val) = nothing
        const more_edges = [Base.method_instance(callee, (Val{i},)) for i in 1:1000]
        function generator(world::UInt, source::Method, _...)
            stub = Core.GeneratedFunctionStub(identity, Core.svec(:caller, :x, :i), Core.svec())
            src = stub(world, source, :(return middle(x)))
            src.edges = Any[Base.method_instance(middle, (Int,); world); more_edges]
            return src
        end
        caller(x, i::Val) = $(Expr(:block, Expr(:meta, :generated, :generator), Expr(:meta, :generated_only)))
    end
    caller = invokelatest(getglobal, m, :caller)
    ncalls = Atomic{Int}(0)
    done = Atomic{Bool}(false)
    @sync begin
        for t in 2:threadpoolsize(:default)
            Threads.@spawn begin
                i = t
                while !done[]
                    invokelatest(caller, 0, Val(mod1(i += 7, 100)))
                    atomic_add!(ncalls, 1)
                    yield()
                end
            end
        end
        for n in 1:200
            @eval m base(x::Int) = x + $n
            # let the other threads infer `caller` for some of the `i` again
            seen = ncalls[]
            while ncalls[] < seen + 10
                yield()
            end
        end
        done[] = true
    end
    @test all(i -> invokelatest(caller, 0, Val(i)) == 200, 1:100)
end

# A method that is defined while a generator runs may be missing in its result, so the generated
# code must not be used in a world that has this method
threadpoolsize(:default) > 1 && @testset "defining a method while a generator runs, $options" for options in
        ("infer=true", "infer=false", "compile=min")
    m = Module()
    include_string(m, "Base.Experimental.@compiler_options $options")
    looked = Atomic{Bool}(false)
    defined = Atomic{Bool}(false)
    @eval m begin
        target(::Int) = 1
        function generator(world::UInt, source::Method, _...)
            sig = Tuple{typeof(target), Any}
            min_world, max_world = Ref{UInt}(1), Ref{UInt}(typemax(UInt))
            n = length(Base._methods_by_ftype(sig, nothing, -1, world, false, min_world, max_world, Ref{Int32}(0)))
            $looked[] = true
            while !$defined[]
                GC.safepoint()
            end
            src = Core.GeneratedFunctionStub(identity, Core.svec(:self), Core.svec())(world, source, :(return $n))
            src.edges = Core.svec(sig, Core.methodtable)
            src.min_world = min_world[]
            src.max_world = max_world[]
            return src
        end
        nmethods() = $(Expr(:block, Expr(:meta, :generated, :generator), Expr(:meta, :generated_only)))
    end
    nmethods = invokelatest(getglobal, m, :nmethods)
    caller = @eval Module() caller() = $nmethods()
    world = Base.get_world_counter()
    definition = spawn_pinned(other_default_tid()) do
        while !looked[]
            GC.safepoint()
        end
        @eval m target(::String) = 2
        defined[] = true
    end
    @test Base.invoke_in_world(world, nmethods) == 1
    wait(definition)
    @test Base.invoke_in_world(world, caller) == 1
    @test invokelatest(nmethods) == invokelatest(caller) == 2
    @eval m target(::Symbol) = 3
    @test invokelatest(nmethods) == invokelatest(caller) == 3
end
