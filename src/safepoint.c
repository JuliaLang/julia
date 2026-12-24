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

char *jl_safepoint_pages = NULL;
// The three safepoint pages.
// The first page was the legacy SIGINT force-throw page; nothing arms it
// anymore (SIGINT is delivered through the cancellation system), but it is
// kept in the layout so the GC pages' addresses and the tls safepoint
// pointer arithmetic stay unchanged. The owner of a mutator pause polls it.
// The second page, is the GC page for the master thread, this is where
// the `safepoint` tls pointer points to for the master thread.
// The third page is the GC page for the other threads. The thread's
// `safepoint` tls pointer points the beginning of this page + `sizeof(size_t)`
// so that both safepoint load and pending signal load falls in this page.
// The initialization of the `safepoint` pointer is done `ti_initthread`
// in `threading.c`.
// Individual suspensions use a private page per thread (`suspend_page`).

// Serialize all stop requests, page protection changes and wakeups.
static uv_mutex_t safepoint_lock;
static uv_cond_t safepoint_cond_begin;
static uv_cond_t safepoint_cond_end;
static int pause_active;

// Unlike the GC, the owner of a mutator pause may allocate and take
// runtime locks, both of which poll.
static jl_ptls_t pause_owner;

// Protected by safepoint_lock. An ordinary individual stop on any
// marked thread can keep the entire group from releasing its locks.
static int pending_unlocks;
static int pause_conflict;

// A lock-aware stop that finds its target holding runtime locks is deferred
// until the last unlock. Both an individual stop and the mutator pause can
// be deferred at once. Writers hold safepoint_lock. Last unlock and unwind
// only test for nonzero.
enum { DEFER_PAUSE = 1, DEFER_THREAD = 2 };

static void set_deferred(jl_ptls_t t, int mask, int enable) JL_NOTSAFEPOINT
{
    uint8_t old = jl_atomic_load_relaxed(&t->deferred_stops);
    jl_atomic_store_relaxed(&t->deferred_stops, enable ? old | mask : old & ~mask);
}

static int deferred(jl_ptls_t t, int mask) JL_NOTSAFEPOINT
{
    return jl_atomic_load_relaxed(&t->deferred_stops) & mask;
}

// An individual lock-aware stop lets the target run until its last unlock.
static int must_wait(jl_ptls_t t) JL_NOTSAFEPOINT
{
    return t->suspend_count && !(t->suspend_lock_aware && t->locks.len);
}

// Make polls that read these pages fault (trap) or pass.
static void set_poll_trap(char *addr, size_t bytes, int trap) JL_NOTSAFEPOINT
{
#ifdef _OS_WINDOWS_
    DWORD old_prot;
    if (!VirtualProtect(addr, bytes, trap ? PAGE_NOACCESS : PAGE_READONLY, &old_prot))
        abort();
#else
    if (mprotect(addr, bytes, trap ? PROT_NONE : PROT_READ))
        abort();
#endif
}

// Trap every mutator's GC poll: the shared pages behind each thread's poll
// address, used by collections and mutator pauses alike.
static void set_gc_poll_trap(int trap) JL_NOTSAFEPOINT
{
    set_poll_trap(jl_safepoint_pages + jl_page_size, 2 * jl_page_size, trap);
}

// Point t's polls at the page for its current stop state.
static void update_safepoint(jl_ptls_t t) JL_NOTSAFEPOINT
{
    char *private_page = jl_atomic_load_relaxed(&t->suspend_page);
    int stop = t->suspend_count && !deferred(t, DEFER_THREAD);
    assert(!stop || private_page);
    size_t *page;
    if (t == pause_owner)
        page = (size_t*)jl_safepoint_pages + 1; // both polls on the page that never traps
    else if (stop)
        page = (size_t*)private_page + 1;
    else if (t->tid == 0)
        page = (size_t*)(jl_safepoint_pages + jl_page_size);
    else
        page = (size_t*)(jl_safepoint_pages + jl_page_size * 2) + 1;
    jl_atomic_store_relaxed(&t->safepoint, page);
}

// A fault retries its original load even after we change the TLS pointer.
// Give each target a private page so one thread can retry without
// releasing any of its peers. Keep it for the lifetime of the TLS record.
static int ensure_suspend_page(jl_ptls_t t) JL_NOTSAFEPOINT
{
    if (jl_atomic_load_relaxed(&t->suspend_page))
        return 1;
#ifdef _OS_WINDOWS_
    char *addr = (char*)VirtualAlloc(NULL, jl_page_size, MEM_COMMIT, PAGE_READONLY);
    if (!addr)
        return 0;
#else
    char *addr = (char*)mmap(NULL, jl_page_size, PROT_READ, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (addr == MAP_FAILED)
        return 0;
#endif
    jl_atomic_store_release(&t->suspend_page, addr);
    return 1;
}

void jl_safepoint_init(void)
{
    uv_mutex_init(&safepoint_lock);
    uv_cond_init(&safepoint_cond_begin);
    uv_cond_init(&safepoint_cond_end);
    // jl_page_size isn't available yet.
    size_t pgsz = jl_getpagesize();
#ifdef _OS_WINDOWS_
    char *addr = (char*)VirtualAlloc(NULL, pgsz * 3, MEM_COMMIT, PAGE_READONLY);
#else
    char *addr = (char*)mmap(0, pgsz * 3, PROT_READ,
                             MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (addr == MAP_FAILED)
        addr = NULL;
#endif
    if (addr == NULL) {
        ios_printf(ios_safe_stderr, "could not allocate GC synchronization page\n");
        jl_gc_debug_fprint_critical_error(ios_safe_stderr);
        abort();
    }
    // The signal page is for the gc safepoint.
    // The page before it is the legacy (never armed) SIGINT page.
    jl_safepoint_pages = addr;
}

// Deadlines are in jl_hrtime() units, 0 for none.
static int is_past(uint64_t deadline) JL_NOTSAFEPOINT
{
    return deadline && jl_hrtime() >= deadline;
}

// Called with safepoint_lock held. May return early.
static void wait_for_progress(uint64_t deadline) JL_NOTSAFEPOINT
{
    if (!deadline) {
        uv_cond_wait(&safepoint_cond_begin, &safepoint_lock);
        return;
    }
    uint64_t now = jl_hrtime();
    if (now < deadline)
        uv_cond_timedwait(&safepoint_cond_begin, &safepoint_lock, deadline - now);
}

// Sleep until a mutator makes progress, the deadline passes, or it is time to
// report a straggler. Returns UV_ETIMEDOUT only for the last of these.
static int wait_for_safepoint(jl_ptls_t t, uint64_t deadline) JL_NOTSAFEPOINT
{
    int ret = 0;
    uv_mutex_lock(&safepoint_lock);
    if (jl_atomic_load_relaxed(&t->gc_state) == JL_GC_STATE_UNSAFE) {
        int timeout = jl_options.timeout_for_safepoint_straggler_s;
        uint64_t report = timeout == -1 ? 0 : jl_hrtime() + timeout * 1000000000LL;
        if (report && (!deadline || report < deadline))
            ret = uv_cond_timedwait(&safepoint_cond_begin, &safepoint_lock, timeout * 1000000000LL);
        else
            wait_for_progress(deadline);
    }
    uv_mutex_unlock(&safepoint_lock);
    return ret;
}

// Returns 0 if the deadline passed first.
static int wait_for_the_world(jl_ptls_t *gc_all_tls_states, int gc_n_threads, jl_ptls_t skip, int wake_uv, uint64_t deadline) JL_CANSAFEPOINT
{
    JL_TIMING(GC, GC_Stop);
#ifdef USE_TRACY
    TracyCZoneCtx ctx = JL_TIMING_DEFAULT_BLOCK->tracy_ctx;
    TracyCZoneColor(ctx, 0x696969);
#endif
    assert(gc_n_threads);
    int is_mutator = jl_get_pgcstack() != NULL;
    if (wake_uv && (gc_n_threads > 1 || !is_mutator))
        jl_wake_libuv();
    for (int i = 0; i < gc_n_threads; i++) {
        jl_ptls_t ptls2 = gc_all_tls_states[i];
        if (ptls2 != NULL && ptls2 != skip) {
            // This acquire load pairs with the release stores
            // in the signal handler of safepoint so we are sure that
            // all the stores on those threads are visible.
            // We're currently also using atomic store release in mutator threads
            // (in jl_gc_state_set), but we may want to use signals to flush the
            // memory operations on those threads lazily instead.
            while (!jl_atomic_load_relaxed(&ptls2->gc_state) || !jl_atomic_load_acquire(&ptls2->gc_state)) {
                if (is_past(deadline))
                    return 0;
                if (wait_for_safepoint(ptls2, deadline) == UV_ETIMEDOUT) {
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
    return 1;
}

extern void jl_gc_wait_for_the_world(jl_ptls_t *threads, int n) JL_CANSAFEPOINT
{
    wait_for_the_world(threads, n, NULL, 1, 0);
}

// Called with safepoint_lock held and gc_state == WAITING. On return
// either publish reentry under the lock or poll after restoring UNSAFE.
static void wait_for_resume(jl_ptls_t t) JL_NOTSAFEPOINT
{
    assert(jl_atomic_load_relaxed(&t->gc_state) == JL_GC_STATE_WAITING);
    if (!t->locks.len && jl_atomic_load_relaxed(&t->deferred_stops)) {
        if (deferred(t, DEFER_PAUSE)) {
            assert(pending_unlocks > 0);
            pending_unlocks--;
        }
        jl_atomic_store_relaxed(&t->deferred_stops, 0);
    }
    uv_cond_broadcast(&safepoint_cond_begin);
    // A stop can arrive while we are waiting for another one. Test both
    // requests together, including after every wakeup. Only the pause
    // owner can grant a lock holder permission to retry a shared poll.
    while ((pause_active && !deferred(t, DEFER_PAUSE)) || must_wait(t))
        uv_cond_wait(&safepoint_cond_end, &safepoint_lock);
    if (t->suspend_count) {
        assert(t->suspend_lock_aware && t->locks.len);
        set_deferred(t, DEFER_THREAD, 1);
    }
    // Anyone can arm a private page, but only its target disarms it, here.
    // A remote resume cannot tell whether the target already loaded the
    // private address for a GC state transition and is about to read it
    // during a collection.
    char *private_page = jl_atomic_load_relaxed(&t->suspend_page);
    if (private_page && jl_atomic_load_relaxed(&t->safepoint) == (size_t*)private_page + 1) {
        update_safepoint(t);
        assert(jl_atomic_load_relaxed(&t->safepoint) != (size_t*)private_page + 1);
        set_poll_trap(private_page, jl_page_size, 0);
    }
}

static void start_pause(jl_ptls_t owner) JL_NOTSAFEPOINT
{
    assert(!pause_active);
    pause_active = 1;
    pause_owner = owner;
    if (owner)
        update_safepoint(owner);
    set_gc_poll_trap(1);
}

int jl_safepoint_start_gc(jl_task_t *ct)
{
    uv_mutex_lock(&safepoint_lock);
    int concurrent = pause_active;
    wait_for_resume(ct->ptls);
    // A concurrent collection satisfies this request. Foreign thread
    // adoption can also disable GC before we acquire safepoint_lock.
    int collect = !concurrent && !pause_active && jl_gc_is_globally_enabled();
    if (collect)
        start_pause(NULL);
    uv_mutex_unlock(&safepoint_lock);
    return collect;
}

// Third-party GC workers (e.g. MMTk) have no mutator state to wait in. The
// backend must ensure that only one worker requests the pause.
void jl_safepoint_start_gc_from_gc_thread(void) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&safepoint_lock);
    if (pause_active) {
        // Must never happen: the caller guarantees exactly one worker thread calls this per pause.
        jl_safe_printf("jl_safepoint_start_gc_from_gc_thread must have no concurrent caller\n");
        abort();
    }
    start_pause(NULL);
    uv_mutex_unlock(&safepoint_lock);
}

static void end_pause(jl_ptls_t owner) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&safepoint_lock);
    assert(pause_active);
    // Need to reset the page protection before resetting the flag since
    // the thread will trigger a segfault immediately after returning from
    // the signal handler.
    set_gc_poll_trap(0);
    assert(owner == pause_owner);
    if (owner) {
        pause_owner = NULL;
        update_safepoint(owner);
    }
    pause_active = 0;
    uv_cond_broadcast(&safepoint_cond_begin); // individual waitstates 2 and 3
    uv_mutex_unlock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_end);
}

void jl_safepoint_end_gc(void)
{
    end_pause(NULL);
}

static int try_start_mutator_pause(jl_ptls_t self) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&safepoint_lock);
    assert(pause_owner != self);
    if (pause_active || must_wait(self) ||
        jl_atomic_load_acquire(&jl_adopting_threads)) {
        uv_mutex_unlock(&safepoint_lock);
        return 0;
    }
    start_pause(self);
    uv_mutex_unlock(&safepoint_lock);
    return 1;
}

// Only the pause owner accesses this.
static int pause_gc_enabled;

enum unlock_result {
    NO_LOCKS_HELD,  // every mutator is stopped outside runtime locks
    LOCKS_RELEASED, // lock holders ran to their last unlock: handshake again
    UNLOCK_BLOCKED, // an ordinary individual stop holds a lock holder, or the deadline passed
};

static enum unlock_result wait_for_unlocks(jl_ptls_t *threads, int n, uint64_t deadline) JL_NOTSAFEPOINT
{
    uv_mutex_lock(&safepoint_lock);
    assert(!pending_unlocks && !pause_conflict);
    for (int i = 0; i < n; i++) {
        jl_ptls_t t = threads[i];
        if (t && t->locks.len) {
            set_deferred(t, DEFER_PAUSE, 1);
            pending_unlocks++;
            if (must_wait(t))
                pause_conflict = 1;
        }
    }
    if (!pending_unlocks) {
        uv_mutex_unlock(&safepoint_lock);
        return NO_LOCKS_HELD;
    }
    if (!pause_conflict) {
        set_gc_poll_trap(0);
        uv_cond_broadcast(&safepoint_cond_end);
        while (pending_unlocks && !pause_conflict) {
            wait_for_progress(deadline);
            if (pending_unlocks && is_past(deadline))
                pause_conflict = 1;
        }
        set_gc_poll_trap(1);
    }
    if (pause_conflict) {
        for (int i = 0; i < n; i++)
            if (threads[i])
                set_deferred(threads[i], DEFER_PAUSE, 0);
        pending_unlocks = pause_conflict = 0;
        uv_mutex_unlock(&safepoint_lock);
        return UNLOCK_BLOCKED;
    }
    uv_mutex_unlock(&safepoint_lock);
    return LOCKS_RELEASED;
}

// Use a GC handshake to inspect stable lock stacks. Keep ownership of the
// rendezvous throughout, including while the pages are readable for threads
// releasing locks. Only marked waiters may leave the rendezvous.
// A GC-safe thread can reenter while stops are deferred, so always
// handshake again.
int jl_safepoint_suspend_all_threads(jl_task_t *ct, int flags, uint64_t timeout)
{
    if (flags & ~JL_SUSPEND_LOCK_AWARE)
        return 0;
    int lock_aware = flags != 0;
    jl_ptls_t self = ct->ptls;
    assert(!lock_aware || !self->locks.len);
    assert(jl_atomic_load_relaxed(&self->gc_state) == JL_GC_STATE_UNSAFE);
    // The owner may allocate, but must not collect or run finalizers.
    int gc_enabled = jl_gc_enable(0);
    self->finalizers_inhibited++;
    int wake_uv = !jl_mutex_held(&jl_uv_mutex);
    while (!try_start_mutator_pause(self))
        jl_set_gc_and_wait(ct);
    pause_gc_enabled = gc_enabled;
    uint64_t deadline = timeout ? jl_hrtime() + timeout : 0;
    // Don't let a thread with a deferred stop block in uv_run holding jl_uv_mutex.
    jl_atomic_fetch_add_relaxed(&jl_uv_n_waiters, 1);
    jl_fence();
    int n = jl_atomic_load_acquire(&jl_n_threads);
    jl_ptls_t *threads = jl_atomic_load_relaxed(&jl_all_tls_states);
    int stopped;
    enum unlock_result unlocks;
    do {
        stopped = wait_for_the_world(threads, n, self, wake_uv, deadline);
        unlocks = stopped && lock_aware ? wait_for_unlocks(threads, n, deadline) : NO_LOCKS_HELD;
        if (unlocks == LOCKS_RELEASED)
            jl_fence();
    } while (unlocks == LOCKS_RELEASED);
    jl_atomic_fetch_add_relaxed(&jl_uv_n_waiters, -1);
    if (!stopped || unlocks == UNLOCK_BLOCKED) {
        jl_safepoint_resume_all_threads(ct);
        return 0;
    }
    return 1;
}

void jl_safepoint_resume_all_threads(jl_task_t *ct)
{
    jl_ptls_t self = ct->ptls;
    int gc_enabled = pause_gc_enabled;
    end_pause(self);
    self->finalizers_inhibited--;
    jl_gc_safepoint_(self); // honor any pending individual suspension
    if (gc_enabled)
        jl_gc_enable(1);
}

// `jl_gc_safe_enter` for a thread that is no longer a mutator with a valid current task
void jl_gc_safe_enter_from_nonmutator(jl_ptls_t ptls) JL_NO_SAFEPOINT_ANALYSIS
{
    // instead of loading from the safepoint page (whose trap handler requires
    // a valid current task), perform the collector handshake directly
    jl_atomic_store_release(&ptls->gc_state, JL_GC_STATE_SAFE);
    uv_mutex_lock(&safepoint_lock);
    uv_cond_broadcast(&safepoint_cond_begin);
    while (pause_active)
        uv_cond_wait(&safepoint_cond_end, &safepoint_lock);
    uv_mutex_unlock(&safepoint_lock);
}

// Don't poll between publishing WAITING and restoring the original state:
// from a signal handler the poll would fault again.
static void wait_at_safepoint(jl_ptls_t t) JL_NOTSAFEPOINT
{
    int8_t state = jl_atomic_load_relaxed(&t->gc_state);
    jl_atomic_store_release(&t->gc_state, JL_GC_STATE_WAITING);
    uv_mutex_lock(&safepoint_lock);
    wait_for_resume(t);
    // Publish reentry under the same lock used to start either stop.
    // The fault retries its original address, which may no longer be our poll.
    jl_atomic_store_release(&t->gc_state, state);
    uv_mutex_unlock(&safepoint_lock);
}

void jl_set_gc_and_wait(jl_task_t *ct)
{
    int last_errno = errno;
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif
    {
        JL_TIMING_SUSPEND_TASK(GC_SAFEPOINT, ct);
        wait_at_safepoint(ct->ptls);
        jl_gc_notify_task_resume(ct);
    }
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
    while (pause_active)
        uv_cond_wait(&safepoint_cond_end, &safepoint_lock);
}

void jl_safepoint_exclude_gc_end(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE
{
    uv_mutex_unlock(&safepoint_lock);
}

// An unregistered thread has no poll address and cannot be individually suspended.
void jl_safepoint_wait_gc(void) JL_NOTSAFEPOINT
{
    jl_safepoint_exclude_gc_begin();
    jl_safepoint_exclude_gc_end();
}

static void wait_for_suspend(jl_ptls_t t, uint32_t generation, int waitstate) JL_NOTSAFEPOINT
{
    // A caller waiting for a mutator must itself permit GC. Publish the new
    // poll address before accepting a passive GC-safe acknowledgment. The
    // heavy barrier pairs with the compiler fence on GC state transitions.
    // A thread going to sleep either publishes SAFE before we check or
    // polls the protected page before sleeping. No sleep_lock is needed.
    // Some platforms interrupt other threads here, so drop safepoint_lock first.
    jl_membarrier();
    uv_mutex_lock(&safepoint_lock);
    while (t->suspend_generation == generation && t->suspend_count) {
        int8_t gc = jl_atomic_load_acquire(&t->gc_state);
        // jl_delete_thread clears current_task before publishing SAFE and
        // waking us. A deleted thread will never poll again to enter WAITING.
        if (gc != JL_GC_STATE_UNSAFE &&
            (waitstate < 3 || gc == JL_GC_STATE_WAITING || !jl_atomic_load_relaxed(&t->current_task)) &&
            (waitstate == 1 || !pause_active) &&
            (!t->suspend_lock_aware || (!deferred(t, DEFER_THREAD) && !t->locks.len)))
            break;
        uv_cond_wait(&safepoint_cond_begin, &safepoint_lock);
    }
    uv_mutex_unlock(&safepoint_lock);
}

// n.b. suspended threads may still run in the GC or GC safe regions
// but shouldn't be observable, depending on which enum the user picks (only 1 and 2 are typically recommended here)
// waitstate = 0 : do not wait for suspend to finish
// waitstate = 1 : wait for gc_state != 0 (JL_GC_STATE_WAITING or JL_GC_STATE_SAFE)
// waitstate = 2 : wait for gc_state != 0 (JL_GC_STATE_WAITING or JL_GC_STATE_SAFE) and that GC is not running on that thread
// waitstate = 3 : wait until the thread is waiting or deleted. A sleeping thread may never poll.
// if another thread comes along and calls jl_safepoint_resume, we also return early
// return new suspend count on success, 0 on failure
int jl_safepoint_suspend_thread(int tid, int waitstate)
{
    if (0 > tid || tid >= jl_atomic_load_acquire(&jl_n_threads) || (waitstate & ~7))
        return 0;
    int aware = (waitstate & JL_SUSPEND_LOCK_AWARE) != 0;
    waitstate &= 3;
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    jl_task_t *ct2 = ptls2 ? jl_atomic_load_relaxed(&ptls2->current_task) : NULL;
    if (ct2 == NULL) {
        // this thread is not alive yet or already dead
        return 0;
    }
    jl_task_t *ct = jl_get_current_task();
    if (waitstate && ct && (ct->ptls == ptls2 || (aware && ct->ptls->locks.len)))
        return 0;
    uv_mutex_lock(&safepoint_lock);
    if (ptls2->suspend_count == INT16_MAX ||
        (ptls2->suspend_count && ptls2->suspend_lock_aware != aware) ||
        !ensure_suspend_page(ptls2)) {
        uv_mutex_unlock(&safepoint_lock);
        return 0;
    }
    int suspend_count = ++ptls2->suspend_count;
    if (suspend_count == 1) { // first to suspend
        ptls2->suspend_lock_aware = aware;
        ptls2->suspend_generation++;
        set_poll_trap(jl_atomic_load_relaxed(&ptls2->suspend_page), jl_page_size, 1);
        update_safepoint(ptls2);
        if (!aware && deferred(ptls2, DEFER_PAUSE)) {
            pause_conflict = 1;
            uv_cond_broadcast(&safepoint_cond_begin);
        }
        if (jl_atomic_load(&_threadedregion) != 0 || tid == jl_atomic_load_relaxed(&io_loop_tid))
            jl_wake_libuv(); // our integration with libuv right now doesn't handle except by waking it
    }
    uint32_t generation = ptls2->suspend_generation;
    uv_mutex_unlock(&safepoint_lock);
    if (waitstate) {
        // wait for suspend (or another thread to call resume)
        if (ct) {
            int8_t state = jl_gc_safe_enter(ct->ptls);
            wait_for_suspend(ptls2, generation, waitstate);
            jl_gc_safe_leave(ct->ptls, state);
        }
        else {
            wait_for_suspend(ptls2, generation, waitstate);
        }
    }
    return suspend_count;
}

// return old suspend count on success, 0 on failure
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
    int suspend_count = ptls2->suspend_count;
    if (suspend_count != 0)
        ptls2->suspend_count--;
    if (suspend_count == 1) { // last to unsuspend
        set_deferred(ptls2, DEFER_THREAD, 0);
        // Leave any private poll armed until the target checks for GC.
        uv_cond_broadcast(&safepoint_cond_begin);
        uv_cond_broadcast(&safepoint_cond_end);
    }
    uv_mutex_unlock(&safepoint_lock);
    return suspend_count;
}


#ifdef __cplusplus
}
#endif
