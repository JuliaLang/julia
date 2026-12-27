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
Timer(t -> killjob("KILLING BY THREAD TEST WATCHDOG\n"), 1200)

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
@eval Main module M14726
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

@eval Main module M14726_2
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

# Exercise an external poller alongside libuv, including its wake and teardown paths.
module NetpollTest
    const Nfds = Sys.islinux() ? Culong : Cuint
    const POLLIN = Int16(0x0001)
    const F_GETFL = Cint(3)
    const F_SETFL = Cint(4)
    const O_NONBLOCK = Cint(Sys.islinux() ? 0o4000 : 0x0004)

    struct PollFD
        fd::Cint
        events::Int16
        revents::Int16
    end

    mutable struct FdWakeCtx
        fd::Int32
        @atomic sig::UInt32
    end

    function set_nonblock(fd::Cint)
        flags = @ccall fcntl(fd::Cint, F_GETFL::Cint)::Cint
        flags >= 0 || error("fcntl F_GETFL failed")
        @ccall(fcntl(fd::Cint, F_SETFL::Cint; (flags | O_NONBLOCK)::Cint)::Cint) == 0 || error("fcntl F_SETFL failed")
    end

    function make_pipe()
        fds = Vector{Cint}(undef, 2)
        @ccall(pipe(fds::Ptr{Cint})::Cint) == 0 || error("pipe failed")
        set_nonblock(fds[1])
        set_nonblock(fds[2])
        return (fds[1], fds[2])
    end

    function drain_fd(fd::Cint, buf::Vector{UInt8})
        total = 0
        while true
            n = @ccall read(fd::Cint, buf::Ptr{UInt8}, length(buf)::Csize_t)::Cssize_t
            n > 0 ? (total += Int(n)) : break
        end
        return total
    end

    const WAKE_R = Ref{Cint}(-1)
    const WAKE_CTX = Ref{FdWakeCtx}(FdWakeCtx(-1, UInt32(0)))
    const DATA_R = Ref{Cint}(-1)
    const WAITER = Ref{Union{Nothing, Task}}(nothing)
    const WAITER_LOCK = Threads.SpinLock()
    const SELF_UNREGISTER = Threads.Atomic{Int}(0)
    const UV_SIGNAL = Ref{Union{Nothing,Base.AsyncCondition}}(nothing)
    const UV_EVENTS = Threads.Atomic{Int}(0)
    const POLL_CALLS = Threads.Atomic{Int}(0)
    const IN_BLOCKING_POLL = Threads.Atomic{Int}(0)
    const DATA_EVENTS = Threads.Atomic{Int}(0)
    const WAKE_EVENTS = Threads.Atomic{Int}(0)
    const DRAIN_BUF = Vector{UInt8}(undef, 64)
    const POLLFDS = Vector{PollFD}(undef, 3)

    const TIMER_TASK = Ref{Union{Task,Nothing}}(nothing)
    const POOL_TASK_RAN = Threads.Atomic{Bool}(false)
    const DECLINED = Threads.Atomic{Int}(0)
    const BLOCKED = Threads.Atomic{Int}(0)
    function decline_cb(timeout_ms::Cint, ::Cint, ::Ptr{Cvoid})::Cint
        Threads.atomic_add!(timeout_ms == 0 ? DECLINED : BLOCKED, 1)
        return -1
    end

    function poll_cb(timeout_ms::Cint, backend_fd::Cint, ::Ptr{Cvoid})::Cint
        if Threads.atomic_add!(POLL_CALLS, 1) == 0
            SELF_UNREGISTER[] = @ccall jl_unregister_netpoll()::Cint
        end
        wr = WAKE_R[]
        dr = DATA_R[]
        @inbounds POLLFDS[1] = PollFD(wr, POLLIN, Int16(0))
        @inbounds POLLFDS[2] = PollFD(dr, POLLIN, Int16(0))
        POLLFDS[3] = PollFD(backend_fd, POLLIN, Int16(0))
        blocking = timeout_ms != 0
        timer_task = TIMER_TASK[]
        if blocking && timer_task !== nothing && (timeout_ms < 0 || timeout_ms > 10)
            timeout_ms = Cint(10)
        end
        # Make libuv ready only once the worker is about to poll its descriptor.
        signal = UV_SIGNAL[]
        if blocking && backend_fd >= 0 && signal !== nothing && UV_EVENTS[] == 0
            @ccall uv_async_send(signal::Ptr{Cvoid})::Cint
        end
        blocking && Threads.atomic_add!(IN_BLOCKING_POLL, 1)
        n = @ccall gc_safe=true poll(POLLFDS::Ptr{PollFD}, 3::Nfds, timeout_ms::Cint)::Cint
        blocking && Threads.atomic_sub!(IN_BLOCKING_POLL, 1)
        if n == 0 && blocking && timer_task !== nothing
            TIMER_TASK[] = nothing
            schedule(timer_task)
            Threads.@spawn (POOL_TASK_RAN[] = true)
            return 2
        end
        n <= 0 && return Cint(0)
        if POLLFDS[3].revents & POLLIN != 0
            Threads.atomic_add!(UV_EVENTS, 1)
        end
        woken = Cint(0)
        if (@inbounds POLLFDS[1].revents & POLLIN) != 0
            # Drain wake pipe BEFORE clearing `sig` so a concurrent wake cannot be
            # drained while leaving `sig == 1` with an empty pipe.
            drain_fd(wr, DRAIN_BUF)
            @atomic :release WAKE_CTX[].sig = UInt32(0)
            Threads.atomic_add!(WAKE_EVENTS, 1)
        end
        if (@inbounds POLLFDS[2].revents & POLLIN) != 0
            bytes = drain_fd(dr, DRAIN_BUF)
            if bytes > 0
                Threads.atomic_add!(DATA_EVENTS, bytes)
                lock(WAITER_LOCK)
                t = WAITER[]
                WAITER[] = nothing
                unlock(WAITER_LOCK)
                if t !== nothing
                    schedule(t)
                    woken += Cint(1)
                end
            end
        end
        return woken
    end

    function register(poll, wake, ctx)
        return @ccall jl_register_netpoll(poll::Ptr{Cvoid}, wake::Ptr{Cvoid},
                                          C_NULL::Ptr{Cvoid}, ctx::Ptr{Cvoid})::Cint
    end
    unregister() = @ccall jl_unregister_netpoll()::Cint
end

@static if Sys.isunix()
@testset "pluggable scheduler netpoll" begin
    wake_r, wake_w = NetpollTest.make_pipe()
    data_r, data_w = NetpollTest.make_pipe()
    try
        NetpollTest.WAKE_R[] = wake_r
        NetpollTest.DATA_R[] = data_r
        ctx = NetpollTest.FdWakeCtx(wake_w, UInt32(0))
        NetpollTest.WAKE_CTX[] = ctx
        NetpollTest.POLL_CALLS[] = 0
        NetpollTest.DATA_EVENTS[] = 0
        NetpollTest.WAKE_EVENTS[] = 0
        poll_cb = @cfunction(NetpollTest.poll_cb, Cint, (Cint, Cint, Ptr{Cvoid}))
        wake = cglobal(:jl_netpoll_wake_pipe)
        @test NetpollTest.register(C_NULL, wake, C_NULL) == -1
        @test NetpollTest.register(poll_cb, C_NULL, C_NULL) == -1
        @test NetpollTest.unregister() == 0

        GC.@preserve ctx begin
            ptr = pointer_from_objref(ctx)
            if Threads.threadpoolsize(:default) == 1 && Threads.threadpoolsize(:interactive) == 0
                decline = @cfunction(NetpollTest.decline_cb, Cint, (Cint, Cint, Ptr{Cvoid}))
                @test NetpollTest.register(decline, wake, ptr) == 0
                try
                    # A ready pipe can be serviced by process_events() before the worker goes idle.
                    @test timedwait(() -> NetpollTest.DECLINED[] > 0, 10) == :ok
                    @test NetpollTest.BLOCKED[] == 0
                finally
                    @test NetpollTest.unregister() == 0
                end
            end
            # When a poller timer makes both jobs ready, its sticky task runs
            # first on the polling thread. A sibling must wake for the pool task.
            timer_task = if Threads.threadpoolsize(:default) == 2 && Threads.threadpoolsize(:interactive) == 0
                @task begin
                    deadline = time_ns() + 10_000_000_000
                    while !NetpollTest.POOL_TASK_RAN[] && time_ns() < deadline
                        GC.safepoint()
                    end
                    NetpollTest.POOL_TASK_RAN[]
                end
            end
            NetpollTest.TIMER_TASK[] = timer_task
            @test NetpollTest.register(poll_cb, wake, ptr) == 0
            try
                if timer_task !== nothing
                    @test fetch(timer_task)
                end
                @test NetpollTest.register(poll_cb, wake, ptr) == -1
                for iter in 1:20
                    ready = Channel{Nothing}(1)
                    waiter = @async begin
                        lock(NetpollTest.WAITER_LOCK)
                        NetpollTest.WAITER[] = current_task()
                        unlock(NetpollTest.WAITER_LOCK)
                        put!(ready, nothing)
                        wait()
                        NetpollTest.DATA_EVENTS[]
                    end
                    take!(ready)
                    b = Ref(UInt8(iter))
                    @test @ccall(write(data_w::Cint, b::Ptr{UInt8}, 1::Csize_t)::Cssize_t) == 1
                    @test fetch(waiter) == iter
                end
                @test NetpollTest.POLL_CALLS[] > 0
                @test NetpollTest.SELF_UNREGISTER[] == -1
                @test NetpollTest.DATA_EVENTS[] == 20

                # The external poll must continue servicing libuv timers and pipes.
                fired = Base.Event()
                timer = Timer(_ -> notify(fired), 0.01)
                wait(fired)
                @test !isopen(timer)
                @test chomp(read(`$(Base.julia_cmd()) --startup-file=no -e "println(42)"`, String)) == "42"

                if Threads.threadpoolsize(:default) == 1 && Threads.threadpoolsize(:interactive) == 0
                    received = Ref(false)
                    signal = Base.AsyncCondition(_ -> (received[] = true))
                    NetpollTest.UV_EVENTS[] = 0
                    NetpollTest.UV_SIGNAL[] = signal
                    try
                        @test timedwait(() -> received[] && NetpollTest.UV_EVENTS[] > 0, 10) == :ok
                    finally
                        NetpollTest.UV_SIGNAL[] = nothing
                        close(signal)
                    end
                end
                if Threads.threadpoolsize(:default) == 2 && Threads.threadpoolsize(:interactive) == 0
                    # Only the second worker can run the timer while the I/O thread is busy.
                    timer_fired = Threads.Atomic{Bool}(false)
                    completed = Ref(false)
                    Threads.@threads :static for tid in 1:2
                        if tid == 1
                            limit = time_ns() + 10_000_000_000
                            while !timer_fired[] && time_ns() < limit
                                GC.safepoint()
                            end
                            completed[] = timer_fired[]
                        else
                            wait(Timer(0.01))
                            timer_fired[] = true
                        end
                    end
                    @test completed[]
                end
                if Threads.threadpoolsize(:default) > 1
                    # Keep this task runnable so only a sibling can block.
                    deadline = time_ns() + 10_000_000_000
                    observed = false
                    while time_ns() < deadline
                        if NetpollTest.IN_BLOCKING_POLL[] > 0
                            observed = true
                            break
                        end
                        GC.safepoint()
                    end
                    @test observed
                    GC.gc(true)
                    futs = [Threads.@spawn sum(1:1000) for _ in 1:8]
                    @test sum(fetch, futs) == 8 * 500500
                end
            finally
                @test NetpollTest.unregister() == 0
            end
            @test NetpollTest.unregister() == 0
            for _ in 1:50
                @test NetpollTest.register(poll_cb, wake, ptr) == 0
                @test NetpollTest.unregister() == 0
            end
        end
    finally
        for fd in (wake_r, wake_w, data_r, data_w)
            @ccall close(fd::Cint)::Cint
        end
    end

    if Sys.islinux()
        efd = @ccall eventfd(0::Cuint, 0o4000::Cint)::Cint # EFD_NONBLOCK
        @test efd >= 0
        efd_ctx = NetpollTest.FdWakeCtx(efd, UInt32(0))
        GC.@preserve efd_ctx begin
            p = pointer_from_objref(efd_ctx)
            @ccall jl_netpoll_wake_eventfd(p::Ptr{Cvoid})::Cvoid
            @ccall jl_netpoll_wake_eventfd(p::Ptr{Cvoid})::Cvoid # coalesced
            @test (@atomic :acquire efd_ctx.sig) == 1
            val = Ref{UInt64}(0)
            @test @ccall(read(efd::Cint, val::Ptr{UInt64}, 8::Csize_t)::Cssize_t) == 8
            @test val[] == 1
        end
        @ccall close(efd::Cint)::Cint
    end
end
end
