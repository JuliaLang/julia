# This file is a part of Julia. License is MIT: https://julialang.org/license

module Partr

using ..Threads: SpinLock

# a task minheap
mutable struct taskheap
    const lock::SpinLock
    const tasks::Vector{Task}
    @atomic ntasks::Int32
    @atomic priority::UInt16
    taskheap() = new(SpinLock(), Vector{Task}(undef, 256), zero(Int32), typemax(UInt16))
end


# multiqueue minheap state
const heap_d = UInt32(8)
const heaps = [Vector{taskheap}(undef, 0), Vector{taskheap}(undef, 0)]
const heaps_lock = [SpinLock(), SpinLock()]


"""
    cong(max::UInt32)

Return a random UInt32 in the range `1:max` except if max is 0, in that case return 0.
"""
cong(max::UInt32) = iszero(max) ? UInt32(0) : rand_ptls(max) + UInt32(1) #TODO: make sure users don't use 0 and remove this check

get_ptls_rng() = ccall(:jl_get_ptls_rng, UInt64, ())

set_ptls_rng(seed::UInt64) = ccall(:jl_set_ptls_rng, Cvoid, (UInt64,), seed)

"""
    rand_ptls(max::UInt32)

Return a random UInt32 in the range `0:max-1` using the thread-local RNG
state. Max must be greater than 0.
"""
Base.@assume_effects :removable :inaccessiblememonly :notaskstate function rand_ptls(max::UInt32)
    rngseed = get_ptls_rng()
    val, seed = rand_uniform_max_int32(max, rngseed)
    set_ptls_rng(seed)
    return val % UInt32
end

# This implementation is based on OpenSSL's implementation of rand_uniform
# https://github.com/openssl/openssl/blob/1d2cbd9b5a126189d5e9bc78a3bdb9709427d02b/crypto/rand/rand_uniform.c#L13-L99
# Comments are vendored from their implementation as well.
# For the original developer check the PR to swift https://github.com/apple/swift/pull/39143.

# Essentially it boils down to incrementally generating a fixed point
# number on the interval [0, 1) and multiplying this number by the upper
# range limit.  Once it is certain what the fractional part contributes to
# the integral part of the product, the algorithm has produced a definitive
# result.
"""
    rand_uniform_max_int32(max::UInt32, seed::UInt64)

Return a random UInt32 in the range `0:max-1` using the given seed.
Max must be greater than 0.
"""
Base.@assume_effects :total function rand_uniform_max_int32(max::UInt32, seed::UInt64)
    if max == UInt32(1)
        return UInt32(0), seed
    end
    # We are generating a fixed point number on the interval [0, 1).
    # Multiplying this by the range gives us a number on [0, upper).
    # The high word of the multiplication result represents the integral part
    # This is not completely unbiased as it's missing the fractional part of the original implementation but it's good enough for our purposes
    seed = UInt64(69069) *% seed +% UInt64(362437)
    prod = (UInt64(max)) * (seed % UInt32) # 64 bit product
    i = prod >> 32 % UInt32 # integral part
    return i % UInt32, seed
end



function multiq_sift_up(heap::taskheap, idx::Int32)
    while idx > Int32(1)
        parent = (idx - Int32(2)) ÷ heap_d + Int32(1)
        if heap.tasks[idx].priority < heap.tasks[parent].priority
            t = heap.tasks[parent]
            heap.tasks[parent] = heap.tasks[idx]
            heap.tasks[idx] = t
            idx = parent
        else
            break
        end
    end
end


function multiq_sift_down(heap::taskheap, idx::Int32)
    if idx <= heap.ntasks
        for child = (heap_d * idx - heap_d + 2):(heap_d * idx + 1)
            child = Int(child)
            child > length(heap.tasks) && break
            if isassigned(heap.tasks, child) &&
                    heap.tasks[child].priority < heap.tasks[idx].priority
                t = heap.tasks[idx]
                heap.tasks[idx] = heap.tasks[child]
                heap.tasks[child] = t
                multiq_sift_down(heap, Int32(child))
            end
        end
    end
end

# The four heap functions take the heap vector (with its lock, or its size function) so that the
# R heaps below share their bodies; stock's and the R side's are thin callers, so each still
# compiles to code of its own.
@inline function _multiq_size(heaps::Vector{Vector{taskheap}}, heaps_lock::Vector{SpinLock}, tpid::Int8)
    nt = UInt32(Threads._nthreads_in_pool(tpid))
    if nt == 0
        # A pool with no threads can still receive tasks (e.g. during
        # sysimage bootstrap); size the heaps so insertion can park them
        # instead of indexing an empty heap vector.
        nt = UInt32(1)
    end
    tp = tpid + 1
    tpheaps = heaps[tp]
    heap_c = UInt32(2)
    heap_p = UInt32(length(tpheaps))

    if heap_c * nt <= heap_p
        return heap_p
    end

    @lock heaps_lock[tp] begin
        # Re-read under the lock; growing from a stale copy would replace the
        # current heaps and orphan tasks concurrently inserted into them (#62144).
        tpheaps = heaps[tp]
        heap_p = UInt32(length(tpheaps))
        nt = UInt32(Threads._nthreads_in_pool(tpid))
        if nt == 0
            nt = UInt32(1)
        end
        if heap_c * nt <= heap_p
            return heap_p
        end

        heap_p += heap_c * nt
        newheaps = Vector{taskheap}(undef, heap_p)
        copyto!(newheaps, tpheaps)
        for i = (1 + length(tpheaps)):heap_p
            newheaps[i] = taskheap()
        end
        heaps[tp] = newheaps
    end

    return heap_p
end
multiq_size(tpid::Int8) = _multiq_size(heaps, heaps_lock, tpid)

@inline function _multiq_insert(heaps::Vector{Vector{taskheap}}, heap_size::F, task::Task,
                                priority::UInt16) where {F}
    tpid = ccall(:jl_get_task_threadpoolid, Int8, (Any,), task)
    @assert tpid > -1 "invalid tpid"
    heap_p = heap_size(tpid)
    tp = tpid + 1

    task.priority = priority

    rn = cong(heap_p)
    tpheaps = heaps[tp]
    while !trylock(tpheaps[rn].lock)
        rn = cong(heap_p)
    end

    heap = tpheaps[rn]
    if heap.ntasks >= length(heap.tasks)
        resize!(heap.tasks, length(heap.tasks) * 2)
    end

    ntasks = heap.ntasks + Int32(1)
    @atomic :monotonic heap.ntasks = ntasks
    heap.tasks[ntasks] = task
    multiq_sift_up(heap, ntasks)
    priority = heap.priority
    if task.priority < priority
        @atomic :monotonic heap.priority = task.priority
    end
    unlock(heap.lock)

    return true
end
stock_multiq_insert(task::Task, priority::UInt16) = _multiq_insert(heaps, multiq_size, task, priority)

yield_os_thread() = @static Sys.iswindows() ? ccall(:SwitchToThread, stdcall, Cint, ()) : ccall(:sched_yield, Cint, ())

@inline function _multiq_deletemin(heaps::Vector{Vector{taskheap}})
    local rn1::UInt32
    local heap, task

    tid = Threads.threadid()
    tp = ccall(:jl_threadpoolid, Int8, (Int16,), tid-1) + 1
    if tp == 0 # Foreign thread
        return nothing
    end
    tpheaps = heaps[tp]

    while true
        GC.safepoint()
        heap_p = UInt32(length(tpheaps))
        for i = UInt32(0):heap_p
            if i == heap_p
                return nothing
            end
            rn1 = cong(heap_p)
            rn2 = cong(heap_p)
            prio1 = tpheaps[rn1].priority
            prio2 = tpheaps[rn2].priority
            if prio1 > prio2
                prio1 = prio2
                rn1 = rn2
            elseif prio1 == prio2 && prio1 == typemax(UInt16)
                continue
            end
            if trylock(tpheaps[rn1].lock)
                if prio1 == tpheaps[rn1].priority
                    break
                end
                unlock(tpheaps[rn1].lock)
            end
        end

        @assert @isdefined(rn1) "Assertion to tell the compiler about the definedness of this variable"

        heap = tpheaps[rn1]
        task = heap.tasks[1]
        if ccall(:jl_set_task_tid, Cint, (Any, Cint), task, tid-1) == 0
            # This task is sticky to a different thread, so we can't run it.
            # Wake that thread so it can come pick up its own work, then keep
            # looking for something we are allowed to run.
            task_tid = ccall(:jl_get_task_tid, Int16, (Any,), task)
            unlock(heap.lock)
            if task_tid != Int16(-1)
                ccall(:jl_wakeup_thread, Cint, (Int16,), task_tid)
            end
            # Keep polling (the owner may release the task without waking
            # anyone), but give up the CPU in case that thread needs it.
            yield_os_thread()
            continue
        end
        break
    end
    ntasks = heap.ntasks
    @atomic :monotonic heap.ntasks = ntasks - Int32(1)
    heap.tasks[1] = heap.tasks[ntasks]
    Base.unsetindex!(heap.tasks, Int(ntasks))
    prio1 = typemax(UInt16)
    if ntasks > 1
        multiq_sift_down(heap, Int32(1))
        prio1 = heap.tasks[1].priority
    end
    @atomic :monotonic heap.priority = prio1
    unlock(heap.lock)

    return task
end
stock_multiq_deletemin() = _multiq_deletemin(heaps)

@inline function _multiq_check_empty(heaps::Vector{Vector{taskheap}})
    tid = Threads.threadid()
    tp = ccall(:jl_threadpoolid, Int8, (Int16,), tid-1) + 1
    if tp == 0 # Foreign thread
        return true
    end
    for i = UInt32(1):length(heaps[tp])
        if heaps[tp][i].ntasks != 0
            return false
        end
    end
    return true
end
stock_multiq_check_empty() = _multiq_check_empty(heaps)

# The R heaps: a second set of stock heaps, for request work in flight (see below), through stock's
# four bodies above. Empty and unsized until a task of class R is inserted.
const r_heaps = [Vector{taskheap}(undef, 0), Vector{taskheap}(undef, 0)]
const r_heaps_lock = [SpinLock(), SpinLock()]
r_multiq_size(tpid::Int8) = _multiq_size(r_heaps, r_heaps_lock, tpid)
r_multiq_insert(task::Task, priority::UInt16) = _multiq_insert(r_heaps, r_multiq_size, task, priority)
r_multiq_deletemin() = _multiq_deletemin(r_heaps)
r_multiq_check_empty() = _multiq_check_empty(r_heaps)

# ---------------------------------------------------------------------------------------------
# Opt-in arrival order for marked tasks (experimental).
#
# `Threads.@spawn fair=true expr` marks a task as a root (`Task.sched_class = C_F`). With nothing
# marked in the process the three entry points below are stock's after one load of the pool flag
# (`fl.on`, set once at the first marked insert and never cleared) and, on insert, of the task's
# class byte. Once something is marked, the `:default` pool has three structures:
#
# - the rings: one FIFO ring beside each stock heap (2 per thread), each under its own lock, an
#   insert into a random ring stamped with the clock inside the lock, a pop that samples 2 rings
#   and takes the older head. They hold roots that have never run (class F).
# - the R heaps: a second set of stock heaps, for request work in flight (class R): a root once it
#   has started, and every task first made runnable by an F or R task (a descendant).
# - stock's heaps, for everything else (L).
#
# A pop that finds both the request side (R heaps, then rings) and L with work splits the
# thread's time: the interval since a thread's previous pop is credited to the side of the task
# that ran in it when that pop found both sides with work (the clock is read only for such an
# interval: at the pop that opens it and at the one that closes it), with
# weight w (in thousandths; one half unless `set_fair_weight!` changes it) for the request side,
# capped at 10 ms an interval, and the request side goes first while its balance is negative.
#
# A class is decided at a task's first enqueue; a wake-up never moves a task between L and the
# request side. `Threads.@spawn fair=false` opts a task out (C_STOCK): its first enqueue takes
# stock's path and clears the class, so neither it nor what it spawns is a descendant. Only
# `:default` tasks are classed: `Threads._spawn_set_fair` writes a class only on one, and a classed
# task that reaches the multiqueue in another pool takes stock's path with its class cleared.

# The classes, in `Task.sched_class` (an atomic UInt8 in the task's first cache line).
const C_NONE = 0x00   # stock (L), or not classified yet
const C_F = 0x01      # a marked root that has not run: the rings
const C_R = 0x02      # request work in flight: the R heaps
const C_STOCK = 0x03  # opted out (`fair=false`): stock's path at the first enqueue, then C_NONE

const f_tpid = Int8(1)   # `:default` (`Threads._sym_to_tpid(:default)`)

@inline sched_class(t::Task) = @atomic :monotonic t.sched_class
@inline function set_sched_class!(t::Task, c::UInt8)
    @atomic :monotonic t.sched_class = c
    return nothing
end

# The clock: the monotonic clock, in ns, on every platform. Only ever differenced on one thread
# pop to pop, and compared between two ring heads.
@inline s_stamp() = time_ns()
const DEFAULT_CAP = 10_000_000   # 10 ms in ns

const _PAD8 = (0, 0, 0, 0, 0, 0, 0, 0)
const _PAD12 = (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
const _PAD15 = (0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)

# The parameters, on lines of their own: the cap is 10 ms, the weight one half until
# `set_fair_weight!` changes it. Int64 on every platform, as the account they feed.
mutable struct fparams
    pad0::NTuple{8,Int}
    @atomic cap::Int64   # the interval cap, 10 ms in ns; the balance is kept within 500 caps
    @atomic w::Int64     # the request side's weight, in thousandths (1 to 999)
    pad1::NTuple{12,Int}
end
const fp = fparams(_PAD8, DEFAULT_CAP, 500, _PAD12)

# The pool flag, on a line nobody writes after it is set.
mutable struct fflag
    pad0::NTuple{8,Int}
    @atomic on::Bool
    pad1::NTuple{15,Int}
end
const fl = fflag(_PAD8, false, _PAD15)

"""
    Base.Partr.set_fair_weight!(w::Real)

Set the share of a thread's time given to marked work (tasks spawned with
`Threads.@spawn fair=true` and the tasks they make runnable) while both marked and unmarked
`:default` tasks are waiting. `w` must be in (0, 1); it is kept in thousandths, so it must also
round to one of 0.001 to 0.999. One half by default. It may be called at any time: each thread
reads the weight at its next credited interval.

This is an internal, experimental parameter.
"""
function set_fair_weight!(w::Real)
    wt = 0 < w < 1 ? round(Int64, 1000 * w) : Int64(0)
    0 < wt < 1000 || throw(ArgumentError(LazyString(
        "the fair weight must be in (0, 1) and round to 0.001 to 0.999, not ", w)))
    @atomic :monotonic fp.w = wt
    return nothing
end

# A ring: power-of-two capacity, oldest at `head`, under its own spin lock. `n` and `hstamp` (the
# head's stamp, `typemax(UInt64)` when the ring is empty) are atomic, written under the lock and
# read without it by the pops' samples and by `multiq_check_empty`. `seqs` holds each entry's
# stamp, `next` the last stamp given, so stamps rise strictly within a ring.
mutable struct fqueue
    const lock::SpinLock
    tasks::Vector{Task}
    seqs::Vector{UInt64}
    head::Int
    @atomic n::Int32
    @atomic hstamp::UInt64
    next::UInt64
    pad::NTuple{12,Int}
    fqueue() = new(SpinLock(), Vector{Task}(undef, 256), Vector{UInt64}(undef, 256), 1, zero(Int32),
                   typemax(UInt64), zero(UInt64), _PAD12)
end

# The rings of each pool (only `:default`'s are ever sized), grown as `multiq_size` grows the
# heaps: 2 per thread of the task's pool, under the pool's lock, never shrunk, the old rings kept.
const rings = [Vector{fqueue}(undef, 0), Vector{fqueue}(undef, 0)]
const rings_lock = [SpinLock(), SpinLock()]

function rings_size(tpid::Int8)
    nt = UInt32(Threads._nthreads_in_pool(tpid))
    if nt == 0
        nt = UInt32(1)
    end
    tp = tpid + 1
    tprings = rings[tp]
    ring_c = UInt32(2)
    ring_p = UInt32(length(tprings))
    if ring_c * nt <= ring_p
        return ring_p
    end
    @lock rings_lock[tp] begin
        tprings = rings[tp]
        ring_p = UInt32(length(tprings))
        nt = UInt32(Threads._nthreads_in_pool(tpid))
        if nt == 0
            nt = UInt32(1)
        end
        if ring_c * nt <= ring_p
            return ring_p
        end
        ring_p += ring_c * nt
        newrings = Vector{fqueue}(undef, ring_p)
        copyto!(newrings, tprings)
        for i = (1 + length(tprings)):ring_p
            newrings[i] = fqueue()
        end
        rings[tp] = newrings
    end
    return ring_p
end

# The per-thread accounts, each padded to lines of its own, touched only by their own thread's pops
# made with the flag set. Sized to `maxthreadid()` by the first marked insert, before the flag is
# set; a pop by a thread past the end (none: only pool threads get here, and they exist at
# start-up) grows them.
mutable struct sstate
    bal::Int64      # request-side time minus L time, in ns weighted in thousandths, within 500 caps
    stamp::UInt64   # the clock at this thread's previous pop, if that pop read it (see `k`)
    last::Int       # the side of the task that pop returned: 0 none, 1 request, 2 L
    k::Int          # 1 when that pop found both sides with work
    wake::Vector{UInt64}   # the ring pop's owners to wake, one bit a thread id (see `f_pop!`)
    pad::NTuple{12,Int}
    sstate() = new(0, zero(UInt64), 0, 0, zeros(UInt64, wake_words()), _PAD12)
end
# Words of a wake mask covering every thread id the process has.
wake_words() = cld(Int(Threads.maxthreadid()), 64)
const sstates = [Vector{sstate}(undef, 0)]
const sstates_lock = SpinLock()

function sstates_size(n::Int)
    length(sstates[1]) >= n && return nothing
    @lock sstates_lock begin
        a = sstates[1]
        if length(a) < n
            b = Vector{sstate}(undef, n)
            copyto!(b, a)
            for i = (length(a) + 1):n
                b[i] = sstate()
            end
            sstates[1] = b
        end
    end
    return nothing
end

@inline function acct(tid::Int)
    a = sstates[1]
    tid <= length(a) && return @inbounds a[tid]
    sstates_size(max(tid, Int(Threads.maxthreadid())))
    return sstates[1][tid]
end

@inline f_idx(q::fqueue, k::Int) = ((q.head - 1 + k - 1) & (length(q.tasks) - 1)) + 1

function f_grow!(q::fqueue)
    cap = length(q.tasks)
    n = Int(q.n)
    tasks = Vector{Task}(undef, 2 * cap)
    seqs = Vector{UInt64}(undef, 2 * cap)
    for k in 1:n
        i = f_idx(q, k)
        tasks[k] = q.tasks[i]
        seqs[k] = q.seqs[i]
    end
    q.tasks = tasks
    q.seqs = seqs
    q.head = 1
    @atomic :monotonic q.hstamp = n == 0 ? typemax(UInt64) : seqs[1]
    return nothing
end

# At the tail, under the lock: the stamp is read inside the lock and kept above the ring's last.
@inline function f_push_stamped!(q::fqueue, task::Task)
    n = Int(q.n)
    n == length(q.tasks) && f_grow!(q)
    i = f_idx(q, n + 1)
    q.tasks[i] = task
    st = s_stamp()
    st > q.next || (st = q.next + UInt64(1))
    q.seqs[i] = st
    q.next = st
    n == 0 && (@atomic :monotonic q.hstamp = st)
    @atomic :monotonic q.n = Int32(n + 1)
    return nothing
end

# Remove entry k (1 = the head), under the lock: the k - 1 entries ahead of it move one step
# toward the tail, so the others keep their order. The freed slot is unset, so no ring keeps a
# task alive.
@inline function f_remove!(q::fqueue, k::Int)
    for j in k:-1:2
        q.tasks[f_idx(q, j)] = q.tasks[f_idx(q, j - 1)]
        q.seqs[f_idx(q, j)] = q.seqs[f_idx(q, j - 1)]
    end
    Base.unsetindex!(q.tasks, q.head)
    q.head = (q.head & (length(q.tasks) - 1)) + 1
    n = q.n - Int32(1)
    @atomic :monotonic q.hstamp = n == 0 ? typemax(UInt64) : q.seqs[q.head]
    @atomic :monotonic q.n = n
    return nothing
end

# The stamp of a ring's head, read without the lock from its atomic field (a hint, as stock reads
# a heap's `priority`); `typemax(UInt64)` when the ring is empty.
@inline ring_head(q::fqueue) = @atomic :monotonic q.hstamp

# The index of the ring with the older head of 2 sampled, 0 when both looked empty.
@inline function ring_pick(rs::Vector{fqueue})
    nr = UInt32(length(rs))
    best, bst = 0, typemax(UInt64)
    for _ in 1:2
        i = Int(cong(nr))
        i == 0 && continue
        st = ring_head(rs[i])
        if st < bst
            best, bst = i, st
        end
    end
    return best
end

@inline function ring_any(rs::Vector{fqueue})
    for q in rs
        (@atomic :monotonic q.n) == 0 || return true
    end
    return false
end

# The ring pop, with the sticky-retry protocol: a task re-enqueued by `notify` before its own
# thread switched out of it keeps that thread's tid until the switch, and `jl_set_task_tid` fails
# for every other thread. So scan from the head over at most as many entries as the pool has
# threads, take the first one this thread may run, wake the owner of each one passed over and
# leave those in place. `nothing` when every scanned entry is pinned elsewhere, after yielding the
# OS thread as stock's pop does.
function f_pop!(q::fqueue, tid::Int, nt::Int, acc::sstate)
    # Owners to wake go into this thread's own mask, under the lock; they are woken after it, and
    # an owner past the mask (a thread added since it was sized) wakes every thread past it.
    wake = acc.wake
    nw = length(wake)
    lo, hi = nw + 1, 0
    past = false
    lock(q.lock)
    n = Int(q.n)
    lim = min(n, nt)
    k = 0
    local task::Task
    for j in 1:lim
        t = q.tasks[f_idx(q, j)]
        if ccall(:jl_set_task_tid, Cint, (Any, Cint), t, tid - 1) != 0
            k = j
            task = t
            break
        end
        owner = Int(ccall(:jl_get_task_tid, Int16, (Any,), t))
        if owner >= 0
            w = (owner >> 6) + 1
            if w <= nw
                @inbounds wake[w] |= UInt64(1) << (owner & 63)
                lo = min(lo, w)
                hi = max(hi, w)
            else
                past = true
            end
        end
    end
    if k > 0
        f_remove!(q, k)
    end
    unlock(q.lock)
    for w in lo:hi
        m = @inbounds wake[w]
        @inbounds wake[w] = UInt64(0)
        while m != 0
            ccall(:jl_wakeup_thread, Cint, (Int16,), Int16(((w - 1) << 6) + trailing_zeros(m)))
            m &= m - UInt64(1)
        end
    end
    past && wake_past(nw << 6)
    if k == 0
        if n > 0
            # Every scanned entry is pinned elsewhere: as stock's pop does for such a task, give up
            # the CPU in case its owner needs it. The caller keeps polling.
            yield_os_thread()
        end
        return nothing
    end
    return task
end

@noinline function wake_past(t0::Int)
    for t in t0:(Int(Threads.maxthreadid()) - 1)
        ccall(:jl_wakeup_thread, Cint, (Int16,), Int16(t))
    end
    return nothing
end

# Up to four samples, each followed by the ring pop on the ring it picked; then one pass over
# every ring from a random one, so a task alone in a ring no sample hit is still reached.
function ring_pop!(rs::Vector{fqueue}, tid::Int, nt::Int, acc::sstate)
    length(acc.wake) < wake_words() && (acc.wake = zeros(UInt64, wake_words()))   # threads were added
    for _ in 1:4
        i = ring_pick(rs)
        i == 0 && continue
        task = f_pop!(rs[i], tid, nt, acc)
        task === nothing || return task
    end
    nr = length(rs)
    nr == 0 && return nothing
    i0 = Int(cong(UInt32(nr)))
    for j in 0:nr-1
        q = rs[(i0 - 1 + j) % nr + 1]
        (@atomic :monotonic q.n) == 0 && continue
        task = f_pop!(q, tid, nt, acc)
        task === nothing || return task
    end
    return nothing
end

# The request side's pop: the R heaps when `rr` says they have work, then the rings when `rf` does.
@inline function g_req_pop(rs::Vector{fqueue}, rr::Bool, rf::Bool, tid::Int, nt::Int, acc::sstate)
    if rr
        t = r_multiq_deletemin()
        if t !== nothing
            return t
        end
    end
    rf && return ring_pop!(rs, tid, nt, acc)
    return nothing
end

# A task with no class, at its first enqueue, made runnable by a task of class F or R, in the
# pool: a descendant, R from here on. Reached only with the flag set. A task that still holds
# C_STOCK (one that never reached the multiqueue: a pool of one thread) makes nobody a descendant.
@inline function fair_descendant(task::Task)
    pc = sched_class(current_task())
    if ccall(:jl_is_task_started, Cint, (Any,), task) == 0 &&
            (pc == C_F || pc == C_R) &&
            ccall(:jl_get_task_threadpoolid, Int8, (Any,), task) == f_tpid
        set_sched_class!(task, C_R)
        return true
    end
    return false
end

# Inlined into `enq_work`: with nothing marked, stock's insert is one call deep, and this wrapper
# adds no frame, safepoint or call of its own.
@inline function multiq_insert(task::Task, priority::UInt16)
    c = sched_class(task)
    if c == C_NONE && !(@atomic :monotonic fl.on)
        return stock_multiq_insert(task, priority)
    end
    return fair_insert_entry(task, priority, c)
end

# The rest of the insert, out of line: a task with no class while the flag is set (a descendant, or
# stock's), and every classed task.
@noinline function fair_insert_entry(task::Task, priority::UInt16, c::UInt8)
    if c == C_NONE
        if !fair_descendant(task)
            return stock_multiq_insert(task, priority)
        end
        c = C_R
    end
    return fair_insert(task, priority, c)
end

@noinline function fair_insert(task::Task, priority::UInt16, c::UInt8)
    if c == C_STOCK
        # Opted out (`fair=false`): stock's path, with the class cleared, so that the task's own
        # children are stock's unless marked. It never reaches the rings or the R heaps.
        set_sched_class!(task, C_NONE)
        return stock_multiq_insert(task, priority)
    end
    started = ccall(:jl_is_task_started, Cint, (Any,), task) != 0
    if c == C_F && started
        c = C_R   # a root that has started is request work from here on
        set_sched_class!(task, C_R)
    end
    if ccall(:jl_get_task_threadpoolid, Int8, (Any,), task) != f_tpid
        # Only `:default` tasks are classed: stock's path, with the class cleared.
        set_sched_class!(task, C_NONE)
        return stock_multiq_insert(task, priority)
    end
    if c == C_R
        r_multiq_insert(task, priority)
        return true
    end
    # A root that has not run: a ring. The rings and the accounts are sized before the flag is set.
    ring_p = rings_size(f_tpid)
    if !(@atomic :monotonic fl.on)
        sstates_size(Int(Threads.maxthreadid()))
        @atomic :release fl.on = true
    end
    q = rings[f_tpid + 1][cong(ring_p)]
    lock(q.lock)
    f_push_stamped!(q, task)
    unlock(q.lock)
    return true
end

function multiq_deletemin()
    if !(@atomic :acquire fl.on)
        task = stock_multiq_deletemin()
        return task
    end
    return fair_deletemin()
end

@noinline function fair_deletemin()
    tid = Int(Threads.threadid())
    tpid = ccall(:jl_threadpoolid, Int8, (Int16,), tid - 1)
    if tpid != f_tpid   # another pool, or a foreign thread (which stock gives nothing)
        task = stock_multiq_deletemin()
        return task
    end
    local task::Union{Nothing,Task}
    s = acct(tid)
    nt = Int(Threads._nthreads_in_pool(tpid))
    rs = rings[f_tpid + 1]
    lw = !stock_multiq_check_empty()
    rr = !r_multiq_check_empty()
    rf = ring_any(rs)
    # The interval since this thread's previous pop is the run of the task that pop returned
    # (`s.last`'s side), credited only when that pop found both sides with work. The clock is read
    # only when its value is used: to close that interval, or to open one at this pop.
    both = lw && (rr || rf)
    if s.k != 0 || both
        now = s_stamp()
        if s.last != 0 && s.k != 0
            # The interval is clamped to the cap in UInt64 before it is converted, so the
            # conversion cannot throw (an interval past 2^31 ns where `Int` is 32 bits).
            du = now > s.stamp ? now - s.stamp : zero(UInt64)
            cap = @atomic :monotonic fp.cap
            if du > cap % UInt64
                du = cap % UInt64
            end
            d = du % Int64
            w = @atomic :monotonic fp.w
            b = s.last == 1 ? s.bal + d * (1000 - w) : s.bal - d * w
            # The bound, 500 caps: two caps of time weighted by 250 thousandths.
            bmax = 500 * cap
            if b > bmax
                b = bmax
            elseif b < -bmax
                b = -bmax
            end
            s.bal = b
        end
        s.stamp = now
    end
    s.k = both ? 1 : 0
    side = 0
    if lw && (rr || rf)
        rfirst = s.bal < 0
        if rfirst
            task = g_req_pop(rs, rr, rf, tid, nt, s)
            side = 1
            if task === nothing
                task = stock_multiq_deletemin()
                side = 2
            end
        else
            task = stock_multiq_deletemin()
            side = 2
            if task === nothing
                task = g_req_pop(rs, true, true, tid, nt, s)
                side = 1
            end
        end
    elseif rr || rf
        task = g_req_pop(rs, rr, rf, tid, nt, s)
        side = 1
        if task === nothing
            task = stock_multiq_deletemin()
            side = 2
        end
    elseif lw
        task = stock_multiq_deletemin()
        side = 2
    else
        task = nothing
    end
    s.last = task === nothing ? 0 : side
    return task
end

function multiq_check_empty()
    stock_multiq_check_empty() || return false
    (@atomic :acquire fl.on) || return true
    ccall(:jl_threadpoolid, Int8, (Int16,), Threads.threadid() - 1) == f_tpid || return true
    for q in rings[f_tpid + 1]
        (@atomic :monotonic q.n) == 0 || return false
    end
    return r_multiq_check_empty()
end

end
