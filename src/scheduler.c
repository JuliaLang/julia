// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <assert.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <strings.h>

#include "julia.h"
#include "julia_internal.h"
#include "threading.h"
#ifndef _OS_WINDOWS_
#include <unistd.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif


// thread sleep state

// default to DEFAULT_THREAD_SLEEP_THRESHOLD; set via $JULIA_THREAD_SLEEP_THRESHOLD
uint64_t sleep_threshold;

// thread should not be sleeping--it might need to do work.
static const int16_t not_sleeping = 0;

// it is acceptable for the thread to be sleeping.
static const int16_t sleeping = 1;

// this thread is dead.
static const int16_t sleeping_like_the_dead JL_UNUSED = 2;

// a running count of how many threads are currently not_sleeping
// plus a running count of the number of in-flight wake-ups
// n.b. this may temporarily exceed jl_n_threads
_Atomic(int) n_threads_running = 0;

// invariant: No thread is ever asleep unless sleep_check_state is sleeping (or we have a wakeup signal pending).
// invariant: Any particular thread is not asleep unless that thread's sleep_check_state is sleeping.
// invariant: The transition of a thread state to sleeping must be followed by a check that there wasn't work pending for it.
// information: Observing thread not-sleeping is sufficient to ensure the target thread will subsequently inspect its local queue.
// information: Observing thread is-sleeping says it may be necessary to notify it at least once to wakeup. It may already be awake however for a variety of reasons.
// information: These observations require sequentially-consistent fences to be inserted between each of those operational phases.
// [^store_buffering_1]: These fences are used to avoid the cycle 2b -> 1a -> 1b -> 2a -> 2b where
// * Dequeuer:
//   * 1: `jl_atomic_store_relaxed(&ptls->sleep_check_state, sleeping)`
// * Enqueuer:
//   * 2: `jl_atomic_load_relaxed(&ptls->sleep_check_state)` in `jl_wakeup_thread` returns `not_sleeping`
// i.e., the dequeuer misses the enqueue and enqueuer misses the sleep state transition.
// [^store_buffering_2]: and also
// * Enqueuer:
//   * 1a: `jl_atomic_store_relaxed(jl_uv_n_waiters, 1)` in `JL_UV_LOCK`
//   * 1b: "cheap read" of `handle->pending` in `uv_async_send` (via `JL_UV_LOCK`) loads `0`
// * Dequeuer:
//   * 2a: store `2` to `handle->pending` in `uv_async_send` (via `JL_UV_LOCK` in `jl_task_get_next`)
//   * 2b: `jl_atomic_load_relaxed(jl_uv_n_waiters)` in `jl_task_get_next` returns `0`
// i.e., the dequeuer misses the `n_waiters` is set and enqueuer misses the `uv_stop` flag (in `signal_async`) transition to cleared

JULIA_DEBUG_SLEEPWAKE(
uint64_t wakeup_enter;
uint64_t wakeup_leave;
uint64_t io_wakeup_enter;
uint64_t io_wakeup_leave;
);

JL_DLLEXPORT int jl_set_task_tid(jl_task_t *task, int16_t tid) JL_NOTSAFEPOINT
{
    // Try to acquire the lock on this task.
    int16_t was = jl_atomic_load_relaxed(&task->tid);
    if (was == tid)
        return 1;
    if (was == -1)
        return jl_atomic_cmpswap(&task->tid, &was, tid) || was == tid;
    return 0;
}

JL_DLLEXPORT int jl_set_task_threadpoolid(jl_task_t *task, int8_t tpid) JL_NOTSAFEPOINT
{
    if (tpid < -1 || tpid >= jl_n_threadpools)
        return 0;
    task->threadpoolid = tpid;
    return 1;
}

// initialize the threading infrastructure
// (called only by the main thread)
void jl_init_threadinginfra(void)
{
    /* initialize the synchronization trees pool */
    sleep_threshold = DEFAULT_THREAD_SLEEP_THRESHOLD;
    char *cp = getenv(THREAD_SLEEP_THRESHOLD_NAME);
    if (cp) {
        if (!strncasecmp(cp, "infinite", 8))
            sleep_threshold = UINT64_MAX;
        else
            sleep_threshold = (uint64_t)strtol(cp, NULL, 10);
    }
}

// thread function: used by all mutator threads except the main thread
void jl_threadfun(void *arg)
{
    jl_threadarg_t *targ = (jl_threadarg_t*)arg;

    // initialize this thread (set tid, create heap, set up root task)
    jl_ptls_t ptls = jl_init_threadtls(targ->tid);
    void *stack_lo, *stack_hi;
    jl_init_stack_limits(0, &stack_lo, &stack_hi);
    // warning: this changes `jl_current_task`, so be careful not to call that from this function
    jl_task_t *ct = jl_init_root_task(ptls, stack_lo, stack_hi);
    JL_GC_PROMISE_ROOTED(ct);

    // wait for all threads
#ifdef __clang_safetyanalysis__
    jl_gc_safe_enter(ptls);
#else
    jl_gc_state_set(ptls, JL_GC_STATE_SAFE, JL_GC_STATE_UNSAFE);
#endif
    uv_barrier_wait(targ->barrier);

    // free the thread argument here
    free(targ);

    (void)jl_gc_unsafe_enter(ptls);
    jl_finish_task(ct); // noreturn
}



void jl_init_thread_scheduler(jl_ptls_t ptls)
{
    uv_mutex_init(&ptls->sleep_lock);
    uv_cond_init(&ptls->wake_signal);
    // record that there is now another thread that may be used to schedule work
    // we will decrement this again in scheduler_delete_thread, only slightly
    // in advance of pthread_join (which hopefully itself also had been
    // adopted by now and is included in n_threads_running too)
    (void)jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
    // n.b. this is the only point in the code where we ignore the invariants on the ordering of n_threads_running
    // since we are being initialized from foreign code, we could not necessarily have expected or predicted that to happen
}

JL_DLLEXPORT int jl_running_under_rr(int recheck)
{
#ifdef _OS_LINUX_
#define RR_CALL_BASE 1000
#define SYS_rrcall_check_presence (RR_CALL_BASE + 8)
    static _Atomic(int) is_running_under_rr = 0;
    int rr = jl_atomic_load_relaxed(&is_running_under_rr);
    if (rr == 0 || recheck) {
        int ret = syscall(SYS_rrcall_check_presence, 0, 0, 0, 0, 0, 0);
        if (ret == -1)
            // Should always be ENOSYS, but who knows what people do for
            // unknown syscalls with their seccomp filters, so just say
            // that we don't have rr.
            rr = 2;
        else
            rr = 1;
        jl_atomic_store_relaxed(&is_running_under_rr, rr);
    }
    return rr == 1;
#else
    return 0;
#endif
}


//  sleep_check_after_threshold() -- if sleep_threshold ns have passed, return 1
static int sleep_check_after_threshold(uint64_t *start_cycles) JL_NOTSAFEPOINT
{
    JULIA_DEBUG_SLEEPWAKE( return 1 ); // hammer on the sleep/wake logic much harder
    /**
     * This wait loop is a bit of a worst case for rr - it needs timer access,
     * which are slow and it busy loops in user space, which prevents the
     * scheduling logic from switching to other threads. Just don't bother
     * trying to wait here
     */
    if (jl_running_under_rr(0))
        return 1;
    if (!(*start_cycles)) {
        *start_cycles = jl_hrtime();
        return 0;
    }
    uint64_t elapsed_cycles = jl_hrtime() - (*start_cycles);
    if (elapsed_cycles >= sleep_threshold) {
        *start_cycles = 0;
        return 1;
    }
    return 0;
}

void surprise_wakeup(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    // equivalent to wake_thread, without the assert on wasrunning
    int8_t state = jl_atomic_load_relaxed(&ptls->sleep_check_state);
    if (state == sleeping) {
        if (jl_atomic_cmpswap_relaxed(&ptls->sleep_check_state, &state, not_sleeping)) {
            // this notification will never be consumed, so we may have now
            // introduced some inaccuracy into the count, but that is
            // unavoidable with any asynchronous interruption
            jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
        }
    }
}


static int set_not_sleeping(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    if (jl_atomic_load_relaxed(&ptls->sleep_check_state) != not_sleeping) {
        if (jl_atomic_exchange_relaxed(&ptls->sleep_check_state, not_sleeping) != not_sleeping) {
            return 1;
        }
    }
    int wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, -1); // consume in-flight wakeup
    assert(wasrunning > 1); (void)wasrunning;
    return 0;
}

static int wake_thread(int16_t tid) JL_NOTSAFEPOINT
{
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];

    if (jl_atomic_load_relaxed(&ptls2->sleep_check_state) != not_sleeping) {
        int8_t state = sleeping;
        if (jl_atomic_cmpswap_relaxed(&ptls2->sleep_check_state, &state, not_sleeping)) {
            int wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, 1); // increment in-flight wakeup count
            assert(wasrunning); (void)wasrunning;
            JL_PROBE_RT_SLEEP_CHECK_WAKE(ptls2, state);
            uv_mutex_lock(&ptls2->sleep_lock);
            uv_cond_signal(&ptls2->wake_signal);
            uv_mutex_unlock(&ptls2->sleep_lock);
            return 1;
        }
    }
    return 0;
}


static void wake_libuv(void) JL_NOTSAFEPOINT
{
    JULIA_DEBUG_SLEEPWAKE( io_wakeup_enter = cycleclock() );
    jl_wake_libuv();
    JULIA_DEBUG_SLEEPWAKE( io_wakeup_leave = cycleclock() );
}

// Only the control thread changes registrations. Publish both callbacks
// together and reject attempts to reuse a context while it is draining.
enum { NP_IDLE, NP_PUBLISHING, NP_ACTIVE, NP_DRAINING };
static _Atomic(int) netpoll_state = NP_IDLE;
static _Atomic(int) netpoll_suspended = 0;
// The poll callback cannot switch tasks. Identify the worker by its thread
// state so that waking it never depends on a task pointer kept across a GC.
static _Atomic(jl_ptls_t) netpoll_owner = NULL;
static _Atomic(int32_t) netpoll_wake_inflight = 0;
static _Atomic(jl_netpoll_wake_fn_t) netpoll_wake_fn = NULL;
static jl_netpoll_poll_fn_t netpoll_poll_fn;
static void *netpoll_poll_ctx;
static void *netpoll_wake_ctx;

#ifndef _OS_WINDOWS_
static void wake_fd(jl_netpoll_fd_wake_t *w, const void *one, size_t size) JL_NOTSAFEPOINT
{
    uint32_t expected = 0;
    if (!w || w->fd < 0 || !jl_atomic_cmpswap(&w->sig, &expected, 1))
        return;
    int saved_errno = errno;
    ssize_t r;
    do {
        r = write(w->fd, one, size);
    } while (r < 0 && errno == EINTR);
    // A full nonblocking pipe or eventfd already holds a wakeup.
    if (r < 0 && errno != EAGAIN && errno != EWOULDBLOCK)
        jl_atomic_store_release(&w->sig, 0);
    errno = saved_errno;
}
#endif

JL_DLLEXPORT void jl_netpoll_wake_eventfd(void *ctx) JL_NOTSAFEPOINT
{
#ifdef _OS_LINUX_
    const uint64_t one = 1;
    wake_fd((jl_netpoll_fd_wake_t *)ctx, &one, sizeof(one));
#else
    (void)ctx;
#endif
}

JL_DLLEXPORT void jl_netpoll_wake_pipe(void *ctx) JL_NOTSAFEPOINT
{
#ifndef _OS_WINDOWS_
    const uint8_t one = 1;
    wake_fd((jl_netpoll_fd_wake_t *)ctx, &one, sizeof(one));
#else
    (void)ctx;
#endif
}

static void wake_netpoll(void) JL_NOTSAFEPOINT
{
    // Either the wake is counted before unregister drains, or the load
    // observes a disabled (or newly published) callback. Keep both seq_cst.
    jl_atomic_fetch_add(&netpoll_wake_inflight, 1);
    jl_netpoll_wake_fn_t wfn = jl_atomic_load(&netpoll_wake_fn);
    if (wfn)
        wfn(netpoll_wake_ctx);
    jl_atomic_fetch_add(&netpoll_wake_inflight, -1);
}

JL_DLLEXPORT int jl_register_netpoll(jl_netpoll_poll_fn_t poll_fn, jl_netpoll_wake_fn_t wake_fn,
                                     void *poll_ctx, void *wake_ctx) JL_NOTSAFEPOINT
{
    int expected = NP_IDLE;
    if (!poll_fn || !wake_fn || !jl_atomic_cmpswap(&netpoll_state, &expected, NP_PUBLISHING))
        return -1;
    netpoll_poll_fn = poll_fn;
    netpoll_poll_ctx = poll_ctx;
    netpoll_wake_ctx = wake_ctx;
    jl_atomic_store(&netpoll_wake_fn, wake_fn);
    jl_atomic_store(&netpoll_state, NP_ACTIVE);
    // A worker already parked before registration has no other reason to
    // check the new event source while the caller continues doing work.
    jl_wakeup_thread(-1);
    return 0;
}

JL_DLLEXPORT int jl_unregister_netpoll(void) JL_CANSAFEPOINT
{
    jl_ptls_t ptls = jl_current_task->ptls;
    if (jl_atomic_load(&netpoll_owner) == ptls)
        return -1;
    int expected = NP_ACTIVE;
    if (!jl_atomic_cmpswap(&netpoll_state, &expected, NP_DRAINING))
        return expected == NP_IDLE ? 0 : -1;
    // After the state change, a new owner cannot enter the old callback.
    // A wake is sticky even if the owner has not entered the kernel yet.
    int8_t gc_state = jl_gc_safe_enter(ptls);
    if (jl_atomic_load(&netpoll_owner) != NULL) {
        wake_netpoll();
        while (jl_atomic_load(&netpoll_owner) != NULL)
            jl_cpu_pause();
    }
    jl_atomic_store(&netpoll_wake_fn, NULL);
    while (jl_atomic_load(&netpoll_wake_inflight) != 0)
        jl_cpu_pause();
    netpoll_poll_fn = NULL;
    netpoll_poll_ctx = NULL;
    netpoll_wake_ctx = NULL;
    jl_atomic_store(&netpoll_state, NP_IDLE);
    jl_gc_safe_leave(ptls, gc_state);
    return 0;
}

// Called after a successful sleep-state transition. Pair the fence with
// may_sleep after an event-loop owner publishes itself.
static void wake_event_loops(int16_t tid, int notify_uv) JL_NOTSAFEPOINT
{
    jl_fence();
    jl_ptls_t other = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    if (notify_uv) {
        jl_task_t *task = jl_atomic_load_relaxed(&other->current_task);
        if (task && jl_atomic_load_relaxed(&jl_uv_mutex.owner) == task)
            wake_libuv();
    }
    if (jl_atomic_load_relaxed(&netpoll_owner) == other)
        wake_netpoll();
}

// Returns 1 if a sleeping thread was transitioned to running (i.e. the wake
// added a running thread), 0 if the target was already awake or is the caller.
static int wakeup_thread(jl_task_t *ct, int16_t tid) JL_NOTSAFEPOINT { // Pass in ptls when we have it already available to save a lookup
    int woke = 0;
    int16_t self = jl_atomic_load_relaxed(&ct->tid);
    if (tid != self)
        jl_fence(); // [^store_buffering_1]
    jl_task_t *uvlock = jl_atomic_load_relaxed(&jl_uv_mutex.owner);
    JULIA_DEBUG_SLEEPWAKE( wakeup_enter = cycleclock() );
    if (tid == self || tid == -1) {
        // we're already awake, but make sure we'll exit uv_run
        // and that n_threads_running is updated if this is now considered in-flight
        jl_ptls_t ptls = ct->ptls;
        if (jl_atomic_load_relaxed(&ptls->sleep_check_state) != not_sleeping) {
            if (jl_atomic_exchange_relaxed(&ptls->sleep_check_state, not_sleeping) != not_sleeping) {
                int wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
                assert(wasrunning); (void)wasrunning;
                JL_PROBE_RT_SLEEP_CHECK_WAKEUP(ptls);
            }
        }
        if (uvlock == ct)
            uv_stop(jl_global_event_loop());
    }
    else {
        // something added to the sticky-queue: notify that thread
        if (wake_thread(tid)) {
            woke = 1;
            wake_event_loops(tid, uvlock != ct);
        }
    }
    if (tid == -1) {
        // Legacy broadcast wake; prefer jl_wakeup_threadpool.
        int anysleep = 0;
        int nthreads = jl_atomic_load_acquire(&jl_n_threads);
        for (tid = 0; tid < nthreads; tid++) {
            if (tid != self)
                anysleep |= wake_thread(tid);
        }
        woke = anysleep;
        // check if we need to notify uv_run or netpoll too
        if (anysleep) {
            jl_fence();
            if (uvlock != ct && jl_atomic_load_relaxed(&jl_uv_mutex.owner) != NULL)
                wake_libuv();
            if (jl_atomic_load_relaxed(&netpoll_owner) != NULL)
                wake_netpoll();
        }
    }
    JULIA_DEBUG_SLEEPWAKE( wakeup_leave = cycleclock() );
    return woke;
}

/* ensure thread tid is awake if necessary; returns 1 if a sleeping thread was
   woken (a running thread was added), 0 otherwise */
JL_DLLEXPORT int jl_wakeup_thread(int16_t tid)
{
    jl_task_t *ct = jl_current_task;
    return wakeup_thread(ct, tid);
}

// Like jl_wakeup_thread, but callable from non-Julia threads (e.g. the signal
// listener), which have no task context.
JL_DLLEXPORT void jl_wakeup_thread_from_foreign(int16_t tid) JL_NOTSAFEPOINT
{
    if (tid < 0)
        return;
    jl_fence(); // [^store_buffering_1]
    if (wake_thread(tid))
        wake_event_loops(tid, 1);
}

// Called by a thread that is leaving work in the event loop while nobody runs it.
// It may stay busy for a long time and never reach the check it makes before it
// sleeps, so wake the event loop thread now.
void jl_wake_io_loop_thread(void) JL_NOTSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    int16_t tid = jl_atomic_load_relaxed(&io_loop_tid);
    if (tid != jl_atomic_load_relaxed(&ct->tid)) {
        jl_fence(); // [^store_buffering_1]
        wake_thread(tid);
    }
    // A worker in a threaded region may be waiting on libuv's behalf.
    // A new timer can race the interval between dropping the I/O lock and
    // publishing the poll owner, so leave a wake even in that interval.
    if (__unlikely(jl_atomic_load_relaxed(&netpoll_state) == NP_ACTIVE))
        wake_netpoll();
}

// Round-robin start hint for jl_wakeup_threadpool, sharded across cache-line-padded
// stripes so concurrent producers don't contend on a single counter.
#define POOL_WAKE_HINT_STRIPES 64
typedef struct {
    _Atomic(uint32_t) v;
    char pad[64 - sizeof(_Atomic(uint32_t))];
} pool_wake_hint_t;
static pool_wake_hint_t pool_wake_hints[POOL_WAKE_HINT_STRIPES];

// Wake at most one sleeping thread in threadpool `tpid`, replacing the
// O(jl_n_threads) broadcast of jl_wakeup_thread(-1) (#61820, #50425). Scan each
// candidate's sleep_check_state under a fence ([^store_buffering_1]); do not
// short-circuit on n_threads_running, which can be stale and is not pool-local.
// See devdocs/scheduler-wakeup.
JL_DLLEXPORT void jl_wakeup_threadpool(int8_t tpid)
{
    if (tpid < 0 || tpid >= jl_n_threadpools) {
        wakeup_thread(jl_current_task, -1);
        return;
    }
    jl_task_t *ct = jl_current_task;
    int16_t self = jl_atomic_load_relaxed(&ct->tid);
    jl_fence(); // [^store_buffering_1]
    jl_task_t *uvlock = jl_atomic_load_relaxed(&jl_uv_mutex.owner);
    JULIA_DEBUG_SLEEPWAKE( wakeup_enter = cycleclock() );

    // ensure self exits any partial sleep transition
    jl_ptls_t ptls = ct->ptls;
    if (jl_atomic_load_relaxed(&ptls->sleep_check_state) != not_sleeping) {
        if (jl_atomic_exchange_relaxed(&ptls->sleep_check_state, not_sleeping) != not_sleeping) {
            int wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
            assert(wasrunning); (void)wasrunning;
            JL_PROBE_RT_SLEEP_CHECK_WAKEUP(ptls);
        }
    }
    if (uvlock == ct)
        uv_stop(jl_global_event_loop());

    // [lo, lo+n) tid range of the target pool
    int16_t lo = 0;
    for (int8_t i = 0; i < tpid; i++)
        lo += (int16_t)jl_n_threads_per_pool[i];
    int16_t n = (int16_t)jl_n_threads_per_pool[tpid];

    int woke = 0;
    if (n > 0) {
        uint32_t stripe = ((uint32_t)self) & (POOL_WAKE_HINT_STRIPES - 1);
        uint32_t start = jl_atomic_fetch_add_relaxed(&pool_wake_hints[stripe].v, 1);
        for (int16_t k = 0; k < n; k++) {
            int16_t tid = lo + (int16_t)((start + (uint32_t)k) % (uint32_t)n);
            if (tid == self)
                continue;
            if (wake_thread(tid)) {
                woke = 1;
                wake_event_loops(tid, uvlock != ct);
                break;
            }
        }
    }
    (void)woke;
    JULIA_DEBUG_SLEEPWAKE( wakeup_leave = cycleclock() );
}

// get the next runnable task
static jl_task_t *get_next_task(jl_value_t *trypoptask, jl_value_t *q) JL_CANSAFEPOINT
{
    jl_gc_safepoint();
    jl_task_t *task = (jl_task_t*)jl_apply_generic(trypoptask, &q, 1);
    if (jl_is_task(task)) {
        int self = jl_atomic_load_relaxed(&jl_current_task->tid);
        jl_set_task_tid(task, self);
        return task;
    }
    return NULL;
}

static int check_empty(jl_value_t *checkempty) JL_CANSAFEPOINT
{
    return jl_apply_generic(checkempty, NULL, 0) == jl_true;
}

jl_task_t *wait_empty JL_GLOBALLY_ROOTED;

// Wait until no other task is running. Only the first thread can wait for that.
void jl_task_wait_empty(void)
{
    jl_task_t *ct = jl_current_task;
    if (jl_base_module) {
        if (jl_atomic_load_relaxed(&ct->tid) != 0)
            jl_error("waiting for the other tasks needs to run on the first thread");
        jl_wait_empty_begin();
        size_t lastage = ct->world_age;
        int finalizers_inhibited = ct->ptls->finalizers_inhibited;
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
        jl_value_t *f = jl_get_global_value(jl_base_module, jl_symbol("wait"), ct->world_age);
        // A blocked external poller counts as a running thread. Stop polling
        // while draining the scheduler; only the first thread owns wait_empty.
        jl_atomic_store(&netpoll_suspended, 1);
        if (jl_atomic_load(&netpoll_owner) != NULL)
            wake_netpoll();
        wait_empty = ct;
        if (f) {
            JL_GC_PUSH1(&f);
            jl_apply_generic(f, NULL, 0);
            JL_GC_POP();
        }
        // we are back from jl_task_get_next now
        ct->world_age = lastage;
        wait_empty = NULL;
        // TODO: move this lock acquire to before the wait_empty return and the
        // unlock to the caller, so that we ensure new work (from uv_unref
        // objects) didn't unexpectedly get scheduled and start running behind
        // our back during the function return
        JL_UV_LOCK();
        jl_wait_empty_end();
        jl_atomic_store(&netpoll_suspended, 0);
        JL_UV_UNLOCK();
        // finalizers are inhibited when this task is woken up (see jl_task_get_next)
        ct->ptls->finalizers_inhibited = finalizers_inhibited;
    }
}

static int may_sleep(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    // sleep_check_state is only transitioned from not_sleeping to sleeping
    // by the thread itself. As a result, if this returns false, it will
    // continue returning false. If it returns true, we know the total
    // modification order of the fences.
    jl_fence(); // [^store_buffering_1] [^store_buffering_2]
    return jl_atomic_load_relaxed(&ptls->sleep_check_state) == sleeping;
}


static int netpoll_available(void) JL_NOTSAFEPOINT
{
    return jl_atomic_load_relaxed(&netpoll_state) == NP_ACTIVE &&
           !jl_atomic_load_relaxed(&netpoll_suspended) &&
           jl_atomic_load_relaxed(&netpoll_owner) == NULL;
}

// Return -1 to use the ordinary sleep path, or the callback's result.
// Both calls run under JL_TRY so an exception cannot strand ownership.
static int run_netpoll(jl_ptls_t ptls, int timeout, int backend_fd) JL_CANSAFEPOINT
{
    jl_ptls_t expected = NULL;
    if (!jl_atomic_cmpswap(&netpoll_owner, &expected, ptls))
        return -1;
    int ready = -1;
    // Recheck after claiming ownership. A concurrent unregister or shutdown
    // must see us as owner or prevent us from entering the callback.
    if (jl_atomic_load(&netpoll_state) == NP_ACTIVE &&
        !jl_atomic_load(&netpoll_suspended) && (!timeout || may_sleep(ptls))) {
        ready = netpoll_poll_fn(timeout, backend_fd, netpoll_poll_ctx);
    }
    jl_atomic_store(&netpoll_owner, NULL);
    return ready;
}

// The I/O thread can hand off the external poll to a sleeping sibling.
// Inside a threaded region the I/O thread may be busy running user code,
// so any worker may need to service both event loops.
static int wait_netpoll(jl_task_t *ct, jl_value_t *checkempty) JL_CANSAFEPOINT
{
    jl_ptls_t ptls = ct->ptls;
    int timeout = -1;
    int backend_fd = -1;
    int io_thread = ptls->tid == jl_atomic_load_relaxed(&io_loop_tid);
    if (io_thread || jl_atomic_load_relaxed(&_threadedregion)) {
        if (!jl_mutex_trylock_nogc(&jl_uv_mutex))
            return io_thread ? -1 : run_netpoll(ptls, -1, -1);
        uv_loop_t *loop = jl_global_event_loop();
        int alive = uv_loop_alive(loop);
        if (!alive)
            jl_uv_loop_unwatched = 1;
        jl_mutex_unlock_nogc(&jl_uv_mutex);
        if (alive) {
            if (io_thread) {
                int nthreads = jl_atomic_load_acquire(&jl_n_threads);
                for (int16_t t = 0; t < nthreads; t++) {
                    if (t != ptls->tid && wakeup_thread(ct, t))
                        return -1;
                }
            }
            if (jl_atomic_load_relaxed(&jl_uv_n_waiters) || !jl_mutex_trylock(&jl_uv_mutex))
                return -1;
            // The threaded region could have ended before we took the lock.
            if (!jl_atomic_load_relaxed(&_threadedregion) &&
                ptls->tid != jl_atomic_load_relaxed(&io_loop_tid)) {
                JL_UV_UNLOCK();
                return -1;
            }
            loop->stop_flag = 0;
            jl_uv_loop_unwatched = 0;
            (void)uv_run(loop, UV_RUN_NOWAIT);
            alive = uv_loop_alive(loop);
            if (alive) {
                timeout = uv_backend_timeout(loop);
#ifndef _OS_WINDOWS_
                backend_fd = uv_backend_fd(loop);
#endif
                // A backend without a pollable descriptor (e.g. IOCP)
                // still needs periodic servicing when no sibling is free.
                if (backend_fd < 0 && (timeout < 0 || timeout > 10))
                    timeout = 10;
            }
            // Adding a handle or shortening a timer while we are outside
            // libuv must wake us so we can recompute the deadline.
            jl_uv_loop_unwatched = 1;
            JL_UV_UNLOCK();
            jl_gc_safepoint();
            if (!timeout || !may_sleep(ptls) || !check_empty(checkempty))
                return 0;
        }
    }
    return run_netpoll(ptls, timeout, backend_fd);
}


// Run a pending ^C dispatch pass inline on this (idle, ordinary-task-
// context) thread: the pass only wakes waiters and walks Julia state, so
// any scheduling thread can perform it, and the event loop stays out of
// the delivery path - a worker must not run the shared loop outside
// threaded regions, and the loop-owning thread may be stuck in a foreign
// call, which is exactly when ^C must still deliver. Base arbitrates
// concurrent passes (see `Base.maybe_dispatch_sigint`); errors are caught
// on the Julia side.
static void jl_dispatch_sigint_inline(void) JL_CANSAFEPOINT
{
    static _Atomic(jl_value_t *) dispatch_f = NULL;
    jl_value_t *f = jl_atomic_load_relaxed(&dispatch_f);
    if (f == NULL) {
        if (jl_base_module == NULL)
            return;
        f = jl_get_global(jl_base_module, jl_symbol("maybe_dispatch_sigint"));
        if (f == NULL)
            return;
        jl_atomic_store_relaxed(&dispatch_f, f);
    }
    jl_apply(&f, 1);
}

JL_DLLEXPORT jl_task_t *jl_task_get_next(jl_value_t *trypoptask, jl_value_t *q, jl_value_t *checkempty) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    uint64_t start_cycles = 0;

    while (1) {
        if (jl_atomic_load_relaxed(&jl_sigint_dispatch_pending))
            jl_dispatch_sigint_inline();
        jl_task_t *task = get_next_task(trypoptask, q);
        if (task)
            return task;

        // quick, race-y check to see if there seems to be any stuff in there
        jl_cpu_pause();
        if (!check_empty(checkempty)) {
            start_cycles = 0;
            continue;
        }

        jl_cpu_pause();
#ifdef _OS_WINDOWS_
        // Windows parks idle cores and queues a thread we wake on a core that
        // is still running rather than unparking one, so several of our threads
        // can share a core. Linux puts a woken thread on an idle core instead.
        // Let a thread queued on this core run while we have no work; this
        // returns immediately if there is none.
        SwitchToThread();
#endif
        jl_ptls_t ptls = ct->ptls;
        // Skip the spin threshold while the external poller is unclaimed.
        int want_netpoll = __unlikely(netpoll_available());
        if (want_netpoll || sleep_check_after_threshold(&start_cycles) || (ptls->tid == jl_atomic_load_relaxed(&io_loop_tid) && (!jl_atomic_load_relaxed(&_threadedregion) || wait_empty))) {
            // acquire sleep-check lock
            assert(jl_atomic_load_relaxed(&ptls->sleep_check_state) == not_sleeping);
            jl_atomic_store_relaxed(&ptls->sleep_check_state, sleeping);
            jl_fence(); // [^store_buffering_1]
            JL_PROBE_RT_SLEEP_CHECK_SLEEP(ptls);
            if (!check_empty(checkempty)) { // uses relaxed loads
                if (set_not_sleeping(ptls)) {
                    JL_PROBE_RT_SLEEP_CHECK_TASKQ_WAKE(ptls);
                }
                continue;
            }
            volatile int isrunning = 1;
            JL_TRY {
                task = get_next_task(trypoptask, q); // note: this should not yield
                if (ptls != ct->ptls) {
                    // sigh, a yield was detected, so let's go ahead and handle it anyway by starting over
                    ptls = ct->ptls;
                    if (set_not_sleeping(ptls)) {
                        JL_PROBE_RT_SLEEP_CHECK_TASK_WAKE(ptls);
                    }
                    continue; // jump to JL_CATCH
                }
                if (task) {
                    if (set_not_sleeping(ptls)) {
                        JL_PROBE_RT_SLEEP_CHECK_TASK_WAKE(ptls);
                    }
                    continue; // jump to JL_CATCH
                }

                if (__unlikely(netpoll_available())) {
                    // A negative result declines the whole wait. In particular,
                    // don't call a second time with an indefinite timeout.
                    int ready = run_netpoll(ptls, 0, -1);
                    if (ready == 0 && may_sleep(ptls))
                        ready = wait_netpoll(ct, checkempty);
                    jl_gc_safepoint();
                    if (ready >= 0 || !may_sleep(ptls)) {
                        if (set_not_sleeping(ptls)) {
                            JL_PROBE_RT_SLEEP_CHECK_UV_WAKE(ptls);
                        }
                        start_cycles = 0;
                        continue; // jump to JL_CATCH
                    }
                }

                // IO is always permitted, but outside a threaded region, only
                // thread 0 will process messages.
                // Inside a threaded region, any thread can listen for IO messages,
                // and one thread should win this race and watch the event loop,
                // but we bias away from idle threads getting parked here.
                //
                // The reason this works is somewhat convoluted, and closely tied to [^store_buffering_1]:
                //  - After decrementing _threadedregion, the thread is required to
                //    call jl_wakeup_thread(0), that will kick out any thread who is
                //    already there, and then eventually thread 0 will get here.
                //  - Inside a _threadedregion, there must exist at least one
                //    thread that has a happens-before relationship on the libuv lock
                //    before reaching this decision point in the code who will see
                //    the lock as unlocked and thus must win this race here.
                int uvlock = 0;
                if (jl_atomic_load_relaxed(&_threadedregion)) {
                    uvlock = jl_mutex_trylock(&jl_uv_mutex);
                }
                else if (ptls->tid == jl_atomic_load_relaxed(&io_loop_tid)) {
                    uvlock = 1;
                    JL_UV_LOCK();
                }
                else {
                    // Since we might have started some IO work, we might need
                    // to ensure tid = 0 will go watch that new event source.
                    // If trylock would have succeeded, that may have been our
                    // responsibility, so need to make sure thread 0 will take care
                    // of us.
                    if (jl_atomic_load_relaxed(&jl_uv_mutex.owner) == NULL) // aka trylock
                        jl_wakeup_thread(jl_atomic_load_relaxed(&io_loop_tid));
                }
                if (uvlock) {
                    int enter_eventloop = may_sleep(ptls);
                    int active = 0;
                    if (jl_atomic_load_relaxed(&jl_uv_n_waiters) != 0)
                        // if we won the race against someone who actually needs
                        // the lock to do real work, we need to let them have it instead
                        enter_eventloop = 0;
                    if (enter_eventloop) {
                        uv_loop_t *loop = jl_global_event_loop();
                        loop->stop_flag = 0;
                        jl_uv_loop_unwatched = 0;
                        JULIA_DEBUG_SLEEPWAKE( ptls->uv_run_enter = cycleclock() );
                        active = uv_run(loop, UV_RUN_ONCE);
                        JULIA_DEBUG_SLEEPWAKE( ptls->uv_run_leave = cycleclock() );
                        jl_gc_safepoint();
                    }
                    JL_UV_UNLOCK();
                    if (!active) {
                        // The unlock can run a finalizer that takes the iolock. Another
                        // thread can see the finalizer holding or waiting for the lock
                        // and park, leaving us to service the loop. Check after
                        // finalizers return, even if we skipped `uv_run` for a waiter.
                        active = 1;
                        if (jl_mutex_trylock_nogc(&jl_uv_mutex)) {
                            active = uv_loop_alive(jl_global_event_loop());
                            // whoever leaves work in the loop from now on wakes the event loop thread
                            jl_uv_loop_unwatched = !active;
                            jl_mutex_unlock_nogc(&jl_uv_mutex);
                        }
                    }
                    // optimization: check again first if we may have work to do.
                    // Otherwise we got a spurious wakeup since some other thread
                    // that just wanted to steal libuv from us. We will just go
                    // right back to sleep on the individual wake signal to let
                    // them take it from us without conflict.
                    if (active || !may_sleep(ptls)) {
                        if (set_not_sleeping(ptls)) {
                            JL_PROBE_RT_SLEEP_CHECK_UV_WAKE(ptls);
                        }
                        start_cycles = 0;
                        continue; // jump to JL_CATCH
                    }
                    if (!enter_eventloop && !jl_atomic_load_relaxed(&_threadedregion) && ptls->tid == jl_atomic_load_relaxed(&io_loop_tid)) {
                        // thread 0 is the only thread permitted to run the event loop
                        // so it needs to stay alive, just spin-looping if necessary
                        if (set_not_sleeping(ptls)) {
                            JL_PROBE_RT_SLEEP_CHECK_UV_WAKE(ptls);
                        }
                        start_cycles = 0;
                        continue; // jump to JL_CATCH
                    }
                }

                // any thread which wants us running again will have to observe
                // sleep_check_state==sleeping and increment n_threads_running for us
                int wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, -1);
                assert(wasrunning);
                isrunning = 0;
                if (wasrunning == 1) {
                    // This was the last running thread, and there is no thread with !may_sleep
                    // so make sure io_loop_tid is notified to check wait_empty
                    // TODO: this also might be a good time to check again that
                    // libuv's queue is truly empty, instead of during delete_thread
                    int16_t tid2 = 0;
                    if (ptls->tid != tid2) {
                        jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid2];
                        uv_mutex_lock(&ptls2->sleep_lock);
                        uv_cond_signal(&ptls2->wake_signal);
                        uv_mutex_unlock(&ptls2->sleep_lock);
                    }
                }

                // the other threads will just wait for an individual wake signal to resume
                JULIA_DEBUG_SLEEPWAKE( ptls->sleep_enter = cycleclock() );
                int8_t gc_state = jl_gc_safe_enter(ptls);
                jl_atomic_store_relaxed(&ptls->sleep_parked, 1);
                jl_safepoint_take_sleep_lock(ptls); // This puts the thread in GC_SAFE and takes the sleep lock
                while (may_sleep(ptls)) {
                    if (ptls->tid == 0) {
                        if (jl_atomic_load_relaxed(&jl_exit_thread0_pending)) {
                            // woken by jl_exit_thread0_wake, which leaves the accounting to us
                            jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
                            set_not_sleeping(ptls);
                            break;
                        }
                        task = wait_empty;
                        if (task && jl_atomic_load_relaxed(&n_threads_running) == 0) {
                            wasrunning = jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
                            assert(!wasrunning);
                            wasrunning = !set_not_sleeping(ptls);
                            assert(!wasrunning);
                            JL_PROBE_RT_SLEEP_CHECK_TASK_WAKE(ptls);
                            if (!ptls->finalizers_inhibited)
                                ptls->finalizers_inhibited++; // until the end of jl_task_wait_empty
                            break;
                        }
                        task = NULL;
                    }
                    // else should we warn the user of certain deadlock here if tid == 0 && n_threads_running == 0?
                    uv_cond_wait(&ptls->wake_signal, &ptls->sleep_lock);
                }
                assert(jl_atomic_load_relaxed(&ptls->sleep_check_state) == not_sleeping);
                assert(jl_atomic_load_relaxed(&n_threads_running));
                start_cycles = 0;
                uv_mutex_unlock(&ptls->sleep_lock);
                jl_atomic_store_relaxed(&ptls->sleep_parked, 0);
                JULIA_DEBUG_SLEEPWAKE( ptls->sleep_leave = cycleclock() );
                jl_gc_notify_task_resume(ct);
                jl_gc_safe_leave(ptls, gc_state); // contains jl_gc_safepoint
#ifndef _OS_WINDOWS_
                // a fatal signal found this thread parked (see jl_exit_thread0_wake)
                if (ptls->tid == 0 && jl_atomic_load_relaxed(&jl_exit_thread0_pending))
                    jl_exit_thread0_pending_cb();
#endif
                if (task) {
                    assert(task == wait_empty);
                    wait_empty = NULL;
                    continue;
                }
            }
            JL_CATCH {
                if (jl_atomic_load_relaxed(&netpoll_owner) == ptls)
                    jl_atomic_store(&netpoll_owner, NULL);
                // probably SIGINT, but possibly a user mistake in trypoptask
                if (!isrunning)
                    jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
                set_not_sleeping(ptls);
                jl_rethrow();
            }
            if (task)
                return task;
        }
        else {
            // maybe check the kernel for new messages too
            jl_process_events();
        }
    }
}

void scheduler_delete_thread(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    int notsleeping = jl_atomic_exchange_relaxed(&ptls->sleep_check_state, sleeping_like_the_dead) == not_sleeping;
    jl_fence();
    if (notsleeping) {
        if (jl_atomic_load_relaxed(&n_threads_running) == 1) {
            jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[jl_atomic_load_relaxed(&io_loop_tid)];
            // This was the last running thread, and there is no thread with !may_sleep
            // so make sure tid 0 is notified to check wait_empty
            uv_mutex_lock(&ptls2->sleep_lock);
            uv_cond_signal(&ptls2->wake_signal);
            uv_mutex_unlock(&ptls2->sleep_lock);
        }
    }
    else {
        jl_atomic_fetch_add_relaxed(&n_threads_running, 1);
    }
    wakeup_thread(jl_atomic_load_relaxed(&ptls->current_task), 0); // force thread 0 to see that we do not have the IO lock (and am dead)
    jl_atomic_fetch_add_relaxed(&n_threads_running, -1);
}

#ifdef __cplusplus
}
#endif
