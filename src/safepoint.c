// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "julia.h"
#include "julia_internal.h"
#include "threading.h"
#include <errno.h>
#ifndef _OS_WINDOWS_
#include <sys/mman.h>
#if defined(_OS_DARWIN_) && !defined(MAP_ANONYMOUS)
#define MAP_ANONYMOUS MAP_ANON
#endif
#endif
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

_Atomic(uint32_t) jl_gc_running = 0;
char *jl_safepoint_pages = NULL;
// The number of safepoints enabled on the three pages.
// The first page was the legacy SIGINT force-throw page; nothing arms it
// anymore (SIGINT is delivered through the cancellation system), but it is
// kept in the layout so the GC pages' addresses and the tls safepoint
// pointer arithmetic stay unchanged.
// The second page, is the GC page for the master thread, this is where
// the `safepoint` tls pointer points to for the master thread.
// The third page is the GC page for the other threads. The thread's
// `safepoint` tls pointer points the beginning of this page + `sizeof(size_t)`
// so that both safepoint load and pending signal load falls in this page.
// The initialization of the `safepoint` pointer is done `ti_initthread`
// in `threading.c`.
// The fourth page is the count of suspended threads
uint16_t jl_safepoint_enable_cnt[4] = {0, 0, 0, 0};

// This lock should be acquired before enabling/disabling the safepoint
// or accessing one of the following variables:
//
// * jl_gc_running
// * jl_safepoint_enable_cnt
//
// Additionally accessing `jl_gc_running` should use acquire/release
// load/store so that threads waiting for the GC doesn't have to also
// fight on the safepoint lock...
uv_mutex_t safepoint_lock;
uv_cond_t safepoint_cond_begin;
uv_cond_t safepoint_cond_end;

// A GC-safe thread keeps running after `jl_safepoint_suspend_all_threads`, so at exit it could
// use LLVM or codegen state while `exit()` runs the C++ static destructors that free it. Such
// threads mark these regions (`ptls->exit_unsafe`), and `jl_exit_wait_threads` waits for every
// other thread to leave them or to park at a safepoint inside them. A thread that enters a
// region after that parks for good.
static _Atomic(int) exit_started = 0;
static _Atomic(jl_ptls_t) exit_thread = NULL; // exempt, e.g. for C `atexit` handlers
static uv_mutex_t exit_park_lock;
static uv_cond_t exit_park_cond; // never signaled

static int exit_unsafe_allowed(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    // orders the store to exit_unsafe before the load (pairs with jl_exit_wait_threads)
    atomic_thread_fence(memory_order_seq_cst);
    return !jl_atomic_load_relaxed(&exit_started) || jl_atomic_load_relaxed(&exit_thread) == ptls;
}

static void JL_NORETURN exit_park(void) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&exit_park_lock);
    while (1)
        uv_cond_wait(&exit_park_cond, &exit_park_lock);
}

static void jl_safepoint_enable(int idx) JL_NOTSAFEPOINT
{
    // safepoint_lock should be held
    assert(0 <= idx && idx <= 3);
    if (jl_safepoint_enable_cnt[idx]++ != 0) {
        // We expect this to be enabled at most twice
        // one for the GC, one for SIGINT.
        // Update this if this is not the case anymore in the future.
        assert(jl_safepoint_enable_cnt[idx] <= (idx == 3 ? INT16_MAX : 2));
        return;
    }
    // Now that we are requested to mprotect the page and it wasn't already.
    char *pageaddr = jl_safepoint_pages + jl_page_size * idx;
#ifdef _OS_WINDOWS_
    DWORD old_prot;
    VirtualProtect(pageaddr, jl_page_size, PAGE_NOACCESS, &old_prot);
#else
    int r = mprotect(pageaddr, jl_page_size, PROT_NONE);
    (void)r; //if (r) perror("mprotect");
#endif
}

static void jl_safepoint_disable(int idx) JL_NOTSAFEPOINT
{
    // safepoint_lock should be held
    assert(0 <= idx && idx <= 3);
    if (--jl_safepoint_enable_cnt[idx] != 0) {
        assert(jl_safepoint_enable_cnt[idx] > 0);
        return;
    }
    // Now that we are requested to un-mprotect the page and no one else
    // want it to be kept protected.
    char *pageaddr = jl_safepoint_pages + jl_page_size * idx;
#ifdef _OS_WINDOWS_
    DWORD old_prot;
    VirtualProtect(pageaddr, jl_page_size, PAGE_READONLY, &old_prot);
#else
    int r = mprotect(pageaddr, jl_page_size, PROT_READ);
    (void)r; //if (r) perror("mprotect");
#endif
}

void jl_safepoint_init(void)
{
    uv_mutex_init(&safepoint_lock);
    uv_cond_init(&safepoint_cond_begin);
    uv_cond_init(&safepoint_cond_end);
    uv_mutex_init(&exit_park_lock);
    uv_cond_init(&exit_park_cond);
    // jl_page_size isn't available yet.
    size_t pgsz = jl_getpagesize();
#ifdef _OS_WINDOWS_
    char *addr = (char*)VirtualAlloc(NULL, pgsz * 4, MEM_COMMIT, PAGE_READONLY);
#else
    char *addr = (char*)mmap(0, pgsz * 4, PROT_READ,
                             MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (addr == MAP_FAILED)
        addr = NULL;
#endif
    if (addr == NULL) {
        ios_printf(ios_safe_stderr, "could not allocate GC synchronization page\n");
        jl_gc_debug_fprint_critical_error(ios_safe_stderr);
        abort();
    }
//    // If we able to skip past the faulting safepoint instruction conditionally,
//    // then we can make this safepoint page unconditional. But otherwise we
//    // only enable this page when required, though it gives us less
//    // fine-grained control over individual resume.
//    char *pageaddr = addr + pgsz * 3;
//#ifdef _OS_WINDOWS_
//    DWORD old_prot;
//    VirtualProtect(pageaddr, pgsz, PAGE_NOACCESS, &old_prot);
//#else
//    int r = mprotect(pageaddr, pgsz, PROT_NONE);
//    (void)r; //if (r) perror("mprotect");
//#endif
    // The signal page is for the gc safepoint.
    // The page before it is the legacy (never armed) SIGINT page.
    jl_safepoint_pages = addr;
}

extern void jl_gc_wait_for_the_world(jl_ptls_t* gc_all_tls_states, int gc_n_threads) JL_CANSAFEPOINT
{
    JL_TIMING(GC, GC_Stop);
#ifdef USE_TRACY
    TracyCZoneCtx ctx = JL_TIMING_DEFAULT_BLOCK->tracy_ctx;
    TracyCZoneColor(ctx, 0x696969);
#endif
    assert(gc_n_threads);
    int is_mutator = jl_get_pgcstack() != NULL;
    if (gc_n_threads > 1 || !is_mutator)
        jl_wake_libuv();
    for (int i = 0; i < gc_n_threads; i++) {
        jl_ptls_t ptls2 = gc_all_tls_states[i];
        if (ptls2 != NULL) {
            // This acquire load pairs with the release stores
            // in the signal handler of safepoint so we are sure that
            // all the stores on those threads are visible.
            // We're currently also using atomic store release in mutator threads
            // (in jl_gc_state_set), but we may want to use signals to flush the
            // memory operations on those threads lazily instead.
            while (!jl_atomic_load_relaxed(&ptls2->gc_state) || !jl_atomic_load_acquire(&ptls2->gc_state)) {
                // Use system mutexes rather than spin locking to minimize wasted CPU time
                // while we wait for other threads reach a safepoint.
                // This is particularly important when run under rr.
                if (jl_options.timeout_for_safepoint_straggler_s == -1) { // timeout was not specified: no need to dump the backtrace
                    uv_mutex_lock(&safepoint_lock);
                    if (!jl_atomic_load_relaxed(&ptls2->gc_state)) {
                        uv_cond_wait(&safepoint_cond_begin, &safepoint_lock);
                    }
                    uv_mutex_unlock(&safepoint_lock);
                }
                else {
                    const int64_t timeout = jl_options.timeout_for_safepoint_straggler_s * 1000000000LL; // convert to nanoseconds
                    int ret = 0;
                    uv_mutex_lock(&safepoint_lock);
                    if (!jl_atomic_load_relaxed(&ptls2->gc_state)) {
                        ret = uv_cond_timedwait(&safepoint_cond_begin, &safepoint_lock, timeout);
                    }
                    uv_mutex_unlock(&safepoint_lock);
                    // If we woke up because of a timeout, print the backtrace of the straggler
                    if (ret == UV_ETIMEDOUT) {
                        jl_safe_printf("===== Thread %d failed to reach safepoint after %d seconds, printing backtrace below =====\n", ptls2->tid + 1, jl_options.timeout_for_safepoint_straggler_s);
                        if (jl_get_pgcstack() == NULL) {
                            // Not a Julia thread (e.g. an MMTk GC worker) -- no ptls/bt_data to
                            // record a backtrace into, so just report that instead.
                            jl_safe_printf("(backtrace unavailable: the thread waiting for this safepoint is not a Julia thread)\n");
                        }
                        else {
                            // Try to record the backtrace of the straggler using `jl_try_record_thread_backtrace`
                            jl_ptls_t ptls = jl_current_task->ptls;
                            size_t bt_size = jl_try_record_thread_backtrace(ptls2, ptls->bt_data, JL_MAX_BT_SIZE);
                            // Print the backtrace of the straggler
                            for (size_t i = 0; i < bt_size; i += jl_bt_entry_size(ptls->bt_data + i)) {
                                jl_fprint_bt_entry_codeloc(ios_safe_stderr, ptls->bt_data + i);
                            }
                        }
                    }
                }
            }
        }
    }
}

int jl_safepoint_start_gc(jl_task_t *ct)
{
    // The thread should have just set this before entry
    assert(jl_atomic_load_relaxed(&ct->ptls->gc_state) == JL_GC_STATE_WAITING);
    uv_mutex_lock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_begin);
    // make sure we are permitted to run GC now (we might be required to stop instead)
    while (jl_atomic_load_relaxed(&ct->ptls->suspend_count)) {
        uv_mutex_unlock(&safepoint_lock);
        jl_safepoint_wait_thread_resume(ct);
        uv_mutex_lock(&safepoint_lock);
    }
    // In case multiple threads enter the GC at the same time, only allow
    // one of them to actually run the collection. We can't just let the
    // master thread do the GC since it might be running unmanaged code
    // and can take arbitrarily long time before hitting a safe point.
    uint32_t running = 0;
    if (!jl_atomic_cmpswap(&jl_gc_running, &running, 1)) {
        uv_mutex_unlock(&safepoint_lock);
        jl_safepoint_wait_gc(ct);
        return 0;
    }
    // Foreign thread adoption disables the GC and waits for it to finish, however, that may
    // introduce a race between it and this thread checking if the GC is enabled and only
    // then setting jl_gc_running. To avoid that, check again now that we won that race.
    if (!jl_gc_is_globally_enabled()) {
        jl_atomic_store_release(&jl_gc_running, 0);
        uv_mutex_unlock(&safepoint_lock);
        return 0;
    }
    jl_safepoint_enable(1);
    jl_safepoint_enable(2);
    uv_mutex_unlock(&safepoint_lock);
    return 1;
}

// Arm the GC safepoint on behalf of a GC worker thread -- one that is not itself a registered
// Julia mutator (no `ptls`/`jl_current_task` of its own) and is never among the threads a pause
// stops. Used by third-party GC backends (e.g. MMTk). Only one GC thread should call this per pause.
//
// This is `jl_safepoint_start_gc` without the parts that only make sense for a mutator calling
// on its own behalf: there is no `ct`/`suspend_count` to check, and no need to retry-or-defer on
// `jl_gc_running`, since the caller is already guaranteed unique.
void jl_safepoint_start_gc_from_gc_thread(void) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&safepoint_lock);
    uint32_t running = 0;
    int won = jl_atomic_cmpswap(&jl_gc_running, &running, 1);
    if (!won) {
        // Must never happen: the caller guarantees exactly one worker thread calls this per pause.
        jl_safe_printf("jl_safepoint_start_gc_from_gc_thread must have no concurrent caller\n");
        abort();
    }
    jl_safepoint_enable(1);
    jl_safepoint_enable(2);
    uv_mutex_unlock(&safepoint_lock);
}

void jl_safepoint_end_gc(void)
{
    assert(jl_atomic_load_relaxed(&jl_gc_running));
    uv_mutex_lock(&safepoint_lock);
    // Need to reset the page protection before resetting the flag since
    // the thread will trigger a segfault immediately after returning from
    // the signal handler.
    jl_safepoint_disable(2);
    jl_safepoint_disable(1);
    jl_atomic_store_release(&jl_gc_running, 0);
    uv_mutex_unlock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_end);
}

// `jl_gc_safe_enter` for a thread that is no longer a mutator with a valid current task
void jl_gc_safe_enter_from_nonmutator(jl_ptls_t ptls) JL_NO_SAFEPOINT_ANALYSIS
{
    // instead of loading from the safepoint page (whose trap handler requires
    // a valid current task), perform the collector handshake directly
    jl_atomic_store_release(&ptls->gc_state, JL_GC_STATE_SAFE);
    uv_mutex_lock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_begin);
    uv_mutex_unlock(&safepoint_lock);
    jl_safepoint_wait_gc(NULL);
}

void jl_set_gc_and_wait(jl_task_t *ct)
{
    int last_errno = errno;
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif
    // reading own gc state doesn't need atomic ops since no one else
    // should store to it.
    int8_t state = jl_atomic_load_relaxed(&ct->ptls->gc_state);
    jl_atomic_store_release(&ct->ptls->gc_state, JL_GC_STATE_WAITING);
    uv_mutex_lock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_begin);
    uv_mutex_unlock(&safepoint_lock);
    jl_safepoint_wait_gc(ct);
    jl_gc_notify_task_resume(ct);
    jl_atomic_store_release(&ct->ptls->gc_state, state);
    jl_safepoint_wait_thread_resume(ct); // block in thread-suspend now if requested, after clearing the gc_state
#ifdef _OS_WINDOWS_
    SetLastError(last_error);
#endif
    errno = last_errno;
}

// Exclude garbage collection for a brief critical section on a thread that
// does not participate in stop-the-world (the SIGINT listener thread, a
// Windows console-ctrl handler thread). Holding `safepoint_lock` blocks
// `jl_safepoint_start_gc`; a collection already in flight is waited out on
// `safepoint_cond_end` (broadcast by `jl_safepoint_end_gc`), which releases
// the lock while waiting so the collection can finish. Between `begin` and
// `end` no collection can run - the regime the weak cancellation-source
// child lists are designed for (the collector splices them only with the
// world stopped). Keep such sections short and free of other locks.
void jl_safepoint_exclude_gc_begin(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER
{
    uv_mutex_lock(&safepoint_lock);
    while (jl_atomic_load_acquire(&jl_gc_running))
        uv_cond_wait(&safepoint_cond_end, &safepoint_lock);
}

void jl_safepoint_exclude_gc_end(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE
{
    uv_mutex_unlock(&safepoint_lock);
}

// this is the core of jl_set_gc_and_wait
void jl_safepoint_wait_gc(jl_task_t *ct) JL_NOTSAFEPOINT
{
    if (ct) {
        JL_TIMING_SUSPEND_TASK(GC_SAFEPOINT, ct);
        // The thread should have set this already
        assert(jl_atomic_load_relaxed(&ct->ptls->gc_state) != JL_GC_STATE_UNSAFE);
    }
    // Use normal volatile load in the loop for speed until GC finishes.
    // Then use an acquire load to make sure the GC result is visible on this thread.
    while (jl_atomic_load_relaxed(&jl_gc_running) || jl_atomic_load_acquire(&jl_gc_running)) {
        // Use system mutexes rather than spin locking to minimize wasted CPU
        // time on the idle cores while we wait for the GC to finish.
        // This is particularly important when run under rr.
        uv_mutex_lock(&safepoint_lock);
        if (jl_atomic_load_relaxed(&jl_gc_running))
            uv_cond_wait(&safepoint_cond_end, &safepoint_lock);
        uv_mutex_unlock(&safepoint_lock);
    }
    if (ct != NULL)
        jl_gc_notify_task_resume(ct);
}

// equivalent to jl_set_gc_and_wait, but waiting on resume-thread lock instead
void jl_safepoint_wait_thread_resume(jl_task_t *ct)
{
    // n.b. we do not permit a fast-path here that skips the lock acquire since
    // we otherwise have no synchronization point to ensure that this thread
    // will observe the change to the safepoint, even though the other thread
    // might have already observed our gc_state.
    // if (!jl_atomic_load_relaxed(&ct->ptls->suspend_count)) return;
    int8_t state = jl_atomic_load_relaxed(&ct->ptls->gc_state);
    jl_atomic_store_release(&ct->ptls->gc_state, JL_GC_STATE_WAITING);
    uv_mutex_lock(&ct->ptls->sleep_lock);
    if (jl_atomic_load_relaxed(&ct->ptls->suspend_count)) {
        // defer this broadcast until we determine whether uv_cond_wait is really going to be needed
        uv_mutex_unlock(&ct->ptls->sleep_lock);
        uv_mutex_lock(&safepoint_lock);
        uv_cond_broadcast(&safepoint_cond_begin);
        uv_mutex_unlock(&safepoint_lock);
        uv_mutex_lock(&ct->ptls->sleep_lock);
        while (jl_atomic_load_relaxed(&ct->ptls->suspend_count))
            uv_cond_wait(&ct->ptls->wake_signal, &ct->ptls->sleep_lock);
    }
    // must exit gc while still holding the sleep_lock, so we know other
    // threads in jl_safepoint_suspend_thread will observe this thread in the
    // correct GC state, and not still stuck in JL_GC_STATE_WAITING
    jl_atomic_store_release(&ct->ptls->gc_state, state);
    uv_mutex_unlock(&ct->ptls->sleep_lock);
    jl_gc_notify_task_resume(ct);
}
// This takes the sleep lock and puts the thread in GC_SAFE
void jl_safepoint_take_sleep_lock(jl_ptls_t ptls)
{
    uv_mutex_lock(&ptls->sleep_lock);
    if (jl_atomic_load_relaxed(&ptls->suspend_count)) {
        // This dance with the locks is because we are not allowed to hold both these locks at the same time
        // This avoids a situation where  jl_safepoint_suspend_thread loads our GC state and sees GC_UNSAFE
        // But we are in the process of becoming GC_SAFE, and also trigger the old safepoint, this causes us
        // to go sleep in scheduler and the suspender thread to go to sleep in safepoint_cond_begin meaning we hang
        // To avoid this we do the broadcast below to force it to observe the new gc_state
        uv_mutex_unlock(&ptls->sleep_lock);
        uv_mutex_lock(&safepoint_lock);
        uv_cond_broadcast(&safepoint_cond_begin);
        uv_mutex_unlock(&safepoint_lock);
        uv_mutex_lock(&ptls->sleep_lock);
    }
}

// n.b. suspended threads may still run in the GC or GC safe regions
// but shouldn't be observable, depending on which enum the user picks (only 1 and 2 are typically recommended here)
// waitstate = 0 : do not wait for suspend to finish
// waitstate = 1 : wait for gc_state != 0 (JL_GC_STATE_WAITING or JL_GC_STATE_SAFE)
// waitstate = 2 : wait for gc_state != 0 (JL_GC_STATE_WAITING or JL_GC_STATE_SAFE) and that GC is not running on that thread
// waitstate = 3 : wait for full suspend (gc_state == JL_GC_STATE_WAITING) -- this may never happen if thread is sleeping currently
// if another thread comes along and calls jl_safepoint_resume, we also return early
// return new suspend count on success, 0 on failure
int jl_safepoint_suspend_thread(int tid, int waitstate)
{
    if (0 > tid || tid >= jl_atomic_load_acquire(&jl_n_threads))
        return 0;
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    jl_task_t *ct2 = ptls2 ? jl_atomic_load_relaxed(&ptls2->current_task) : NULL;
    if (ct2 == NULL) {
        // this thread is not alive yet or already dead
        return 0;
    }
    uv_mutex_lock(&safepoint_lock);
    uv_mutex_lock(&ptls2->sleep_lock);
    int16_t suspend_count = jl_atomic_load_relaxed(&ptls2->suspend_count) + 1;
    jl_atomic_store_relaxed(&ptls2->suspend_count, suspend_count);
    if (suspend_count == 1) { // first to suspend
        jl_safepoint_enable(3);
        jl_atomic_store_relaxed(&ptls2->safepoint, (size_t*)(jl_safepoint_pages + jl_page_size * 3 + sizeof(void*)));
        if (jl_atomic_load(&_threadedregion) != 0 || tid == jl_atomic_load_relaxed(&io_loop_tid))
            jl_wake_libuv(); // our integration with libuv right now doesn't handle except by waking it
    }
    uv_mutex_unlock(&ptls2->sleep_lock);
    if (waitstate) {
        // wait for suspend (or another thread to call resume)
        if (waitstate >= 2) {
            // We currently cannot distinguish if a thread is helping run GC or
            // not, so assume it is running GC and wait for GC to finish first.
            // It will be unable to reenter helping with GC because we have
            // changed its safepoint page.
            uv_mutex_unlock(&safepoint_lock);
            jl_set_gc_and_wait(jl_current_task);
            uv_mutex_lock(&safepoint_lock);
        }
        while (jl_atomic_load_acquire(&ptls2->suspend_count) != 0) {
            int8_t state2 = jl_atomic_load_acquire(&ptls2->gc_state);
            if (waitstate <= 2 && state2 != JL_GC_STATE_UNSAFE)
                break;
            if (waitstate == 3 && state2 == JL_GC_STATE_WAITING)
                break;
            uv_cond_wait(&safepoint_cond_begin, &safepoint_lock);
        }
    }
    uv_mutex_unlock(&safepoint_lock);
    return suspend_count;
}

// return old suspend count on success, 0 on failure
// n.b. threads often do not resume until after all suspended threads have been resumed!
int jl_safepoint_resume_thread(int tid) JL_NOTSAFEPOINT
{
    if (0 > tid || tid >= jl_atomic_load_acquire(&jl_n_threads))
        return 0;
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    jl_task_t *ct2 = ptls2 ? jl_atomic_load_relaxed(&ptls2->current_task) : NULL;
    if (ct2 == NULL) {
        // this thread is not alive yet or already dead
        return 0;
    }
    uv_mutex_lock(&safepoint_lock);
    if (jl_atomic_load_relaxed(&exit_started)) {
        // jl_exit_wait_threads relies on threads suspended at exit staying suspended
        uv_mutex_unlock(&safepoint_lock);
        return 0;
    }
    uv_mutex_lock(&ptls2->sleep_lock);
    int16_t suspend_count = jl_atomic_load_relaxed(&ptls2->suspend_count);
    if (suspend_count == 1) { // last to unsuspend
        if (tid == 0)
            jl_atomic_store_relaxed(&ptls2->safepoint, (size_t*)(jl_safepoint_pages + jl_page_size));
        else
            jl_atomic_store_relaxed(&ptls2->safepoint, (size_t*)(jl_safepoint_pages + jl_page_size * 2 + sizeof(void*)));
        uv_cond_signal(&ptls2->wake_signal);
        uv_cond_broadcast(&safepoint_cond_begin);
    }
    if (suspend_count != 0) {
        jl_atomic_store_relaxed(&ptls2->suspend_count, suspend_count - 1);
        if (suspend_count == 1)
            jl_safepoint_disable(3);
    }
    uv_mutex_unlock(&ptls2->sleep_lock);
    uv_mutex_unlock(&safepoint_lock);
    return suspend_count;
}

// Enter a region that uses state exit() destroys, while GC-safe. Returns the previous state, for
// jl_exit_unsafe_leave, or -1 if exit has started: then release any locks and call
// jl_exit_unsafe_park.
JL_DLLEXPORT int8_t jl_exit_unsafe_enter(jl_ptls_t ptls) JL_NOTSAFEPOINT
{
    int8_t old = jl_atomic_load_relaxed(&ptls->exit_unsafe);
    jl_atomic_store_relaxed(&ptls->exit_unsafe, 1);
    if (old || exit_unsafe_allowed(ptls))
        return old;
    jl_atomic_store_relaxed(&ptls->exit_unsafe, 0);
    return -1;
}

JL_DLLEXPORT void jl_exit_unsafe_leave(jl_ptls_t ptls, int8_t old) JL_NOTSAFEPOINT
{
    assert(old == 0 || old == 1);
    jl_atomic_store_release(&ptls->exit_unsafe, old);
}

// Holds no lock and stays GC-safe, so the other threads (and an embedder that keeps running
// after `jl_atexit_hook`) are unaffected.
JL_DLLEXPORT void JL_NORETURN jl_exit_unsafe_park(void) JL_NOTSAFEPOINT
{
    exit_park();
}

int jl_exit_wait_started(void) JL_NOTSAFEPOINT
{
    return jl_atomic_load_relaxed(&exit_started);
}

// Called at exit, after suspending the other threads. Returns 0 if a thread was still in an
// exit-unsafe region after `timeout_ns`, e.g. compiling a large module, or blocked on a lock
// that a parked thread holds.
int jl_exit_wait_threads(jl_ptls_t self, uint64_t timeout_ns) JL_NOTSAFEPOINT
{
    jl_atomic_store_relaxed(&exit_thread, self);
    jl_atomic_store_relaxed(&exit_started, 1);
    atomic_thread_fence(memory_order_seq_cst); // pairs with exit_unsafe_allowed
    uint64_t start = jl_hrtime();
    while (1) {
        // Under safepoint_lock, so that no collection frees a replaced jl_all_tls_states and
        // jl_safepoint_resume_thread has either finished or seen exit_started. Not blocking, to
        // keep the bound: a collection may wait for a thread that never reaches a safepoint.
        int busy = 1;
        if (uv_mutex_trylock(&safepoint_lock) == 0) {
            if (!jl_atomic_load_acquire(&jl_gc_running)) {
                busy = 0;
                int n = jl_atomic_load_acquire(&jl_n_threads);
                jl_ptls_t *allstates = jl_atomic_load_relaxed(&jl_all_tls_states);
                for (int i = 0; i < n && !busy; i++) {
                    jl_ptls_t ptls2 = allstates[i];
                    if (ptls2 == NULL || ptls2 == self || !jl_atomic_load_acquire(&ptls2->exit_unsafe))
                        continue;
                    // parked at a safepoint in the region, for good: no resume after exit_started
                    busy = !(jl_atomic_load_relaxed(&ptls2->suspend_count) &&
                             jl_atomic_load_acquire(&ptls2->gc_state) == JL_GC_STATE_WAITING);
                }
            }
            uv_mutex_unlock(&safepoint_lock);
        }
        if (!busy)
            return 1;
        if (jl_hrtime() - start >= timeout_ns)
            return 0;
        uv_sleep(1);
    }
}

#ifdef __cplusplus
}
#endif
