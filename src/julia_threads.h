// This file is a part of Julia. License is MIT: https://julialang.org/license

// Meant to be included in <julia.h>
#ifndef JL_THREADS_H
#define JL_THREADS_H

#ifndef WITH_THIRD_PARTY_HEAP
#include "gc-tls-stock.h"
#else
// Pick the appropriate third-party implementation
#ifdef WITH_THIRD_PARTY_HEAP
#if WITH_THIRD_PARTY_HEAP == 1 // MMTk
#include "gc-tls-mmtk.h"
#endif
#endif
#endif
#include "gc-tls-common.h"
#include "julia_atomics.h"
#include <stdalign.h>
#ifndef _OS_WINDOWS_
#include <pthread.h>
#endif
// threading ------------------------------------------------------------------

#ifdef __cplusplus
extern "C" {
#endif


JL_DLLEXPORT int16_t jl_threadid(void);
JL_DLLEXPORT int8_t jl_threadpoolid(int16_t tid) JL_NOTSAFEPOINT;
JL_DLLEXPORT uint64_t jl_get_ptls_rng(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_set_ptls_rng(uint64_t new_seed) JL_NOTSAFEPOINT;

// JULIA_ENABLE_THREADING may be controlled by altering JULIA_THREADS in Make.user

// When running into scheduler issues, this may help provide information on the
// sequence of events that led to the issue. Normally, it is empty.
//#define JULIA_DEBUG_SLEEPWAKE(x) x
#define JULIA_DEBUG_SLEEPWAKE(x)

//  Options for task switching algorithm (in order of preference):
// JL_TASK_SWITCH_ASM -- mostly setjmp
// JL_TASK_SWITCH_ASM && JL_TASK_SWITCH_LIBUNWIND -- libunwind-based
// JL_TASK_SWITCH_LIBUNWIND -- libunwind-based
// JL_TASK_SWITCH_WINDOWS -- implementation for Windows

#ifdef _OS_WINDOWS_
#define JL_TASK_SWITCH_WINDOWS
typedef win32_ucontext_t jl_stack_context_t;
typedef jl_stack_context_t _jl_ucontext_t;

#else

#if defined(_OS_OPENBSD_)
#define JL_TASK_SWITCH_LIBUNWIND
#endif

typedef struct {
    jl_jmp_buf uc_mcontext;
} jl_stack_context_t;

#if !defined(JL_TASK_SWITCH_ASM) && \
    !defined(JL_TASK_SWITCH_LIBUNWIND)
#if (defined(_CPU_X86_64_) || defined(_CPU_X86_) || defined(_CPU_AARCH64_) ||  \
     defined(_CPU_ARM_) || defined(_CPU_PPC64_) || defined(_CPU_RISCV64_))
#define JL_TASK_SWITCH_ASM
#endif
#if 0
// very slow, but more debugging
//#elif defined(_OS_DARWIN_)
//#define JL_TASK_SWITCH_LIBUNWIND
//#elif defined(_OS_LINUX_)
//#define JL_TASK_SWITCH_LIBUNWIND
#elif !defined(JL_TASK_SWITCH_ASM)
#define JL_TASK_SWITCH_LIBUNWIND // optimistically?
#endif
#endif

#if defined(JL_TASK_SWITCH_LIBUNWIND)
#pragma GCC visibility push(default)
#define UNW_LOCAL_ONLY
#include <libunwind.h>
typedef unw_context_t _jl_ucontext_t;
#pragma GCC visibility pop
#elif defined(JL_TASK_SWITCH_ASM)
typedef jl_stack_context_t _jl_ucontext_t;
#endif

#endif

typedef struct {
    union {
        _jl_ucontext_t *ctx;
        jl_stack_context_t *copy_ctx;
    };
    void *stkbuf; // malloc'd memory (either copybuf or stack)
    size_t bufsz; // actual sizeof stkbuf
    unsigned int copy_stack:31; // sizeof stack for copybuf
    unsigned int started:1;
#if defined(_COMPILER_TSAN_ENABLED_)
    void *tsan_state;
#endif
#if defined(_COMPILER_ASAN_ENABLED_)
    void *asan_fake_stack;
#endif
} jl_ucontext_t;

// The context published while a task is inside an asynchronously
// interruptible region (`jl_task_t.reset_ctx`): established by a compiled
// cancellation point (see llvm-cancellation-lowering.cpp), `mctx` holds a
// setjmp context and `sp` identifies the establishing frame (nonzero for
// this reset flavor; the discriminator leaves room for other context
// flavors to be published through the same mechanism). The runtime may
// deliver a pending cancellation to a running task by abandoning the
// interrupted register state and longjmping to the reset point, whose
// re-executed check observes the cancellation and throws (see the SIGUSR2
// request-5 delivery in signals-unix.c and the suspend-based delivery in
// signals-win.c).
//
// `gcstack` and `eh` record the task's GC-frame chain head and innermost
// exception handler at establishment. The interrupt may land inside a
// reset-safe *callee* that has pushed frames of its own onto either chain;
// those frames die with the abandoned stack region, so delivery restores
// both saved values before the longjmp (the same pair an exceptional unwind
// restores through `jl_eh_restore_state`).
//
// Delivery is gated on the cancellation of the task's bound token source
// (`jl_task_t.bound_cancel_token`), which is coherent with the published
// region by construction: exception handlers save and restore the (region,
// token) pair together, and finalizers only run with the region unpublished.
typedef struct _jl_reset_ctx_t {
    uintptr_t sp;
    struct _jl_gcframe_t *gcstack;
    struct _jl_handler_t *eh;
    jl_jmp_buf mctx;
} jl_reset_ctx_t;

// A foreign-call cancellation handler and state argument, published in
// `jl_task_t.cancel_handler_ctx` for exactly the duration of a foreign call
// annotated `@ccall cancel_handler=(fn, state) ...`. Delivery is signal-handler
// like.
typedef struct _jl_cancel_handler_ctx_t {
    void (*fn)(void *state, uint8_t sev);
    void *state;
} jl_cancel_handler_ctx_t;

// The handler and its arguments, stashed across a cancellation-handler
// delivery on the suspend-based platforms (Windows and mach): the sender
// records them here for the trampoline the hijacked thread is redirected
// to.
typedef struct {
    void (*fn)(void *state, uint8_t sev);
    void *state;
    uint8_t sev;
} jl_cancel_handler_save_t;

// handle to reference an OS thread
#ifdef _OS_WINDOWS_
typedef HANDLE jl_thread_t;
#else
typedef pthread_t jl_thread_t;
#endif

struct JL_GC_TRACKED_TYPE _jl_task_t;

// Recursive spin lock
typedef struct {
    _Atomic(struct _jl_task_t*) owner;
    uint32_t count;
} jl_mutex_t;

struct _jl_bt_element_t;

// This includes all the thread local states we care about for a thread.
// Changes to TLS field types must be reflected in codegen.
#define JL_MAX_BT_SIZE 80000
typedef struct _jl_tls_states_t {
    int16_t tid;
    int8_t threadpoolid;
    uint64_t rngseed;
    _Atomic(volatile size_t *) safepoint; // may be changed to the suspend page by any thread
    // polled by every thread in jl_wakeup_threadpool, so keep it on its own cache line
    alignas(JL_CACHE_BYTE_ALIGNMENT) _Atomic(int8_t) sleep_check_state; // read/write from foreign threads
    // Whether it is safe to execute GC at the same time.
#define JL_GC_STATE_UNSAFE 0
    // gc_state = 0 means the thread is running Julia code and is not
    //              safe to run concurrently to the GC
#define JL_GC_STATE_WAITING 1
    // gc_state = 1 means the thread is doing GC or is waiting for the GC to
    //              finish.
#define JL_GC_STATE_SAFE 2
    // gc_state = 2 means the thread is running unmanaged code that can be
    //              executed at the same time with the GC.
#define JL_GC_PARALLEL_COLLECTOR_THREAD 3
    // gc_state = 3 means the thread is a parallel collector thread (i.e. never runs Julia code)
#define JL_GC_CONCURRENT_COLLECTOR_THREAD 4
    // gc_state = 4 means the thread is a concurrent collector thread (background sweeper thread that never runs Julia code)
    alignas(JL_CACHE_BYTE_ALIGNMENT) _Atomic(int8_t) gc_state; // read from foreign threads
    // execution of certain impure
    // statements is prohibited from certain
    // callbacks (such as generated functions)
    // as it may make compilation undecidable
    int16_t in_pure_callback;
    int16_t in_finalizer;
    int16_t disable_gc;
    // Counter to disable finalizer **on the current thread**
    int finalizers_inhibited;
    jl_gc_tls_states_t gc_tls; // this is very large, and the offset of the first member is baked into codegen
    jl_gc_tls_states_common_t gc_tls_common; // common tls for both GCs
    small_arraylist_t lazily_freed_mtarraylist_buffers;
    volatile sig_atomic_t defer_signal;
    _Atomic(struct _jl_task_t*) current_task;
    struct _jl_task_t *next_task;
    struct _jl_task_t *previous_task;
    struct _jl_task_t *root_task;
    // Task-abandonment handshake (see jl_abandon_task in task.c). One
    // requester at a time owns the slot; delivery validates the victim's
    // state at the point the thread is actually stopped and commits or
    // refuses; a timed-out requester withdraws by CAS, arbitrating against
    // a late delivery. `abandon_victim` and `abandon_to` are GC roots
    // (thread scan) while the slot is active.
#define JL_ABANDON_IDLE     0 // slot free
#define JL_ABANDON_SETUP    1 // requester is writing the request
#define JL_ABANDON_PENDING  2 // request published, delivery may take it
#define JL_ABANDON_TAKEN    3 // delivery is validating
#define JL_ABANDON_DONE     4 // committed; the callback is consuming the slot
#define JL_ABANDON_REFUSED  5 // victim not abandonable; requester settles
#define JL_ABANDON_FINISHED 6 // callback consumed the slot; requester settles
    _Atomic(uint8_t) abandon_state;
    struct _jl_task_t *abandon_victim;
    // Target task for task abandonment
    struct _jl_task_t *abandon_to;
    // Result value staged for the abandoned task (GC root while the slot is
    // active): written into the victim's `result` by the delivery callback
    // (raw - this slot carries the reference until the requester's
    // write-barrier settle) - never into a still-running task.
    struct _jl_value_t *abandon_result;
    // Requester's wakeup handle (may be NULL for polling requesters), staged
    // with the request and pinged by the delivery paths when the request
    // settles. uv_async_send is async-signal-safe, and its latched
    // trigger is consumed by exactly one waiter - the slot's single
    // requester. The handle's lifetime is the requester's problem: it
    // outlives the request (the slot state machine brackets every ping).
    uv_async_t *abandon_notify;
    // Set while this thread is inside ctx_switch with the outgoing context
    // only partially saved; abandonment delivery refuses such a thread.
    volatile sig_atomic_t in_task_switch;
    struct _jl_timing_block_t *timing_stack;
    // This is the location of our copy_stack
    void *JL_NONNULL stackbase;
    size_t stacksize;
    // Temp storage for exception thrown in signal handler. Not rooted.
    struct _jl_value_t *sig_exception;
    // Temporary backtrace buffer. Scanned for gc roots when bt_size > 0.
    struct _jl_bt_element_t *bt_data; // JL_MAX_BT_SIZE + 1 elements long
    size_t bt_size;    // Size for backtrace in transit in bt_data
    // Temporary backtrace buffer used only for allocations profiler.
    struct _jl_bt_element_t *profiling_bt_buffer;
    // Atomically set by the sender, reset by the handler.
    volatile _Atomic(sig_atomic_t) signal_request; // TODO: no actual reason for this to be _Atomic
    // Fire-and-forget delivery requests, as a bitmask so that concurrent
    // senders (and the suspend handshake occupying `signal_request`) can
    // never coalesce a request away: the handler consumes and services
    // every set bit on each delivery, so a single signal suffices.
#define JL_SIGNAL_REQ_CANCEL  0x01
#define JL_SIGNAL_REQ_PREEMPT 0x02
#define JL_SIGNAL_REQ_ABANDON 0x04
    _Atomic(uint8_t) signal_request_flags;
    // (vestigial: this let the old sigint force-throw be raised
    // asynchronously during synchronous IO; nothing reads it anymore)
    volatile sig_atomic_t io_wait;
#ifdef _OS_WINDOWS_
    int needs_resetstkoflw;
#else
    void *signal_stack;
    size_t signal_stack_size;
#endif
#if defined(_OS_LINUX_) || defined(_OS_FREEBSD_) || defined(_OS_OPENBSD_)
    // Saved context from jl_call_in_ctx for stack unwinding
    uintptr_t signal_ctx_pc;
    uintptr_t signal_ctx_sp;
    void (*signal_ctx_fptr)(void);
    uintptr_t signal_ctx_arg;
#endif
    jl_cancel_handler_save_t cancel_handler_save;
    sig_atomic_t cancel_handler_armed;
    jl_thread_t system_id;
    _Atomic(int16_t) suspend_count;
    arraylist_t finalizers;
    // Saved exception for previous *external* API call or NULL if cleared.
    // Access via jl_exception_occurred().
    struct _jl_value_t *previous_exception;
    jl_jmp_buf *volatile safe_restore;

    // currently-held locks, to be released when an exception is thrown
    small_arraylist_t locks;
    size_t engine_nqueued;

    JULIA_DEBUG_SLEEPWAKE(
        uint64_t uv_run_enter;
        uint64_t uv_run_leave;
        uint64_t sleep_enter;
        uint64_t sleep_leave;
    )

    // some hidden state (usually just because we don't have the type's size declaration)
#ifdef JL_LIBRARY_EXPORTS
    uv_mutex_t sleep_lock;
    uv_cond_t wake_signal;
    // nonzero while jl_task_get_next takes, waits on or holds sleep_lock
    _Atomic(int8_t) sleep_parked;
#endif
} jl_tls_states_t;

#define JL_RNG_SIZE 5 // xoshiro 4 + splitmix 1

typedef struct _jl_timing_block_t jl_timing_block_t;
typedef struct _jl_timing_event_t jl_timing_event_t;
typedef struct JL_GC_TRACKED_TYPE _jl_excstack_t jl_excstack_t;

typedef struct _jl_handler_t jl_handler_t;

// Cancellation token source: a node in the level-triggered cancellation
// DAG (`Core.CancellationTokenSource`). Cancelling a node cancels all of
// its descendants; the state is monotonic and never de-escalates.
//
// The object is variable-sized: the fixed fields below are followed by
// `nparents` parent links (`jl_cancel_parent_link_t`). Together with the
// per-node `child_head` field these links arrange the sources in a DAG,
// with each node's children kept on intrusive singly-linked sibling lists:
// node C is a child of P iff C has a link entry whose `parent` is P, and
// that entry's `next` points to P's next child (the one attached before C).
// Iterating P's children therefore starts at `P->child_head` and, at each
// node, scans that node's link entries for the one belonging to P - a
// linear scan, but child iteration only happens on the (slow) cancellation
// path.
//
// GC treatment (the layout is special-cased in the collectors): the
// `parent` half of each link is a strong reference - a child keeps its
// parents alive, so that cancellation of a still-reachable ancestor always
// reaches all its descendants - and is const after construction, so lock-free
// ancestor walks are safe. The child-list links (`child_head` and the
// `next`/`pprev` fields of each link) are *weak*, with unlink-on-death
// semantics rather than WeakRef's clear-on-death: a child stays linked for
// exactly as long as it is reachable, and when it is collected the GC
// unlinks it from each parent's sibling list before the world restarts.
//
// Concurrency: the lists are lock-free. Mutators only ever *prepend* (at
// construction, via CAS on `child_head`); removal happens only inside the
// collector with the world stopped. `pprev` is written by the constructor
// (its own entry, and the fix-up of the previous head's entry immediately
// after the publishing CAS, with no intervening safepoint - so the
// collector never observes a half-updated list) and read only by the
// collector; cancellation walks follow `next` alone. The seq_cst ordering
// dance between attaching (publish link, then read the parent's state) and
// cancelling (write the state, then walk the links) is what makes
// attachment level-triggered; see jl_new_cancel_source and `cancel!`.
typedef struct JL_GC_TRACKED_TYPE _jl_cancel_source_t jl_cancel_source_t;

typedef struct {
    // Strong, const after construction.
    jl_cancel_source_t *parent;
    // Weak (unlinked by the GC): next sibling under `parent`;
    // `jl_nothing`-terminated. Union{Nothing, CancellationTokenSource}.
    _Atomic(jl_value_t*) next;
    // Weak back-pointer: the slot through which this node is reachable on
    // `parent`'s child list. Collector- and constructor-private.
    _Atomic(jl_value_t*) *pprev;
} jl_cancel_parent_link_t;

struct JL_GC_TRACKED_TYPE _jl_cancel_source_t {
    JL_DATA_TYPE
    // Weak (spliced by the GC): most recently attached live child;
    // `jl_nothing`-terminated. Union{Nothing, CancellationTokenSource}.
    _Atomic(jl_value_t*) child_head;
    // Parked waiters: a lock-free intrusive singly-linked LIFO of wait
    // entries (any kind, linked through their source slot), where the
    // cancellation walk finds tasks blocked under this source. Strong
    // references (the GC's special-cased marking traces the head).
    // Registration CAS-pushes here; entries are never unlinked on the wake
    // path (they stay registered across parks and are collected by walks) -
    // interior links are rewritten only under `walk_lock`. See the
    // registration protocol in base/cancellation.jl.
    _Atomic(jl_value_t*) waiters_head;   // Union{Nothing, Base.WaitEntry}
    // Serializes walks (cancellation delivery, pruning, owner-side
    // unregistration) against each other; never taken on park/wake paths.
    // A sleeping lock (Union{Nothing, Base.ReentrantLock}, strong),
    // installed lazily by the first walker.
    _Atomic(jl_value_t*) walk_lock;
    // 0x00 = uncancelled; otherwise the (nonzero) severity at which the
    // source is cancelled (0x1 SAFE, 0x3 ABANDON_EXTERNAL, 0x4 ABANDON_ALL).
    // Monotonic (CAS-max).
    _Atomic(uint8_t) state;
    // Number of parent links following the fixed fields. Const.
    uint16_t nparents;
    // Dead registrations on the waiter list (retired entries and entries of
    // completed tasks), counted at retirement/task teardown; crossing the
    // threshold triggers a pruning walk. Approximate (relaxed); walks reset
    // it.
    _Atomic(uint32_t) dead_count;
    // Approximate length of the waiter list: incremented per registration
    // push, resynced to the surviving count by each walk. The pruning
    // threshold scales with it (a fixed threshold makes a mass fan-out's
    // prune walks quadratic in the number of parked waiters).
    _Atomic(uint32_t) reg_count;
    // jl_cancel_parent_link_t links[nparents];  (see jl_cancel_source_links)
};

// The fixed-field layout above must be kept in sync with the registration
// in jltypes.c; the trailing links are invisible to the field system.
static inline jl_cancel_parent_link_t *jl_cancel_source_links(jl_cancel_source_t *src) JL_NOTSAFEPOINT
{
    // The struct size is already pointer-aligned on all supported platforms.
    return (jl_cancel_parent_link_t*)((char*)src + sizeof(jl_cancel_source_t));
}

// A wait registration slot: `owner` is the waitable this slot registers on
// (a condition/waitee, a cancellation source, ...) and doubles as the
// membership witness (`jl_nothing` = free); `next` is the intrusive link of
// the owner's waiter list (links point at whole entries - a traversal finds
// its slot in each entry by scanning for its own identity); `aux` carries
// per-registration payload (e.g. the minimum delivery severity of a
// cancellation-source slot). Both object slots are strong references.
// `owner` is atomic, accessed relaxed: scans read every slot's owner from
// threads that do not hold that slot's protecting lock, tolerating stale
// values (any ordering an owner read needs is supplied by the surrounding
// protocol). `next` and `aux` stay plain under their owner's discipline
// (the waitee's lock, the source's registration protocol/walk lock, or the
// owning task) - see base/cancellation.jl.
typedef struct {
    _Atomic(jl_value_t*) owner;
    jl_value_t *next;
    uint64_t aux;
} jl_wait_slot_t;

// The variable-sized "many" wait-entry kind (Core.WaitEntryN): `nslots`
// slots follow the fixed fields. The 1- and 2-slot kinds are ordinary Julia
// structs (Base.WaitEntry1/WaitEntry2) with the same slot semantics; this
// kind serves wait-any over arbitrarily many waitables (waitany/waitall).
// Only the fixed fields are exposed to the Julia field system; slots are
// reached through the jl_wait_entry_slot_* accessors. Like the slot
// `owner`s, `task` is atomic, accessed relaxed: walkers read (and scrub) it
// without holding any of the entry owner's locks, tolerating staleness (a
// wake claim is validated by the task's `waiting_on` CAS, never by the
// `task` read alone). `next` and `aux` stay plain under their owner's
// discipline.
typedef struct JL_GC_TRACKED_TYPE {
    JL_DATA_TYPE
    _Atomic(jl_value_t*) task;   // Union{Nothing, Task}; nothing marks a retired entry
    uint32_t nslots;    // const
    // uint32_t padding
    // jl_wait_slot_t slots[nslots];  (see jl_wait_entry_slots)
} jl_wait_entry_t;

static inline jl_wait_slot_t *jl_wait_entry_slots(jl_wait_entry_t *w) JL_NOTSAFEPOINT
{
    return (jl_wait_slot_t*)((char*)w + sizeof(jl_wait_entry_t));
}

// The link entry connecting `child` to `parent` (which must be one of its
// parents).
static inline jl_cancel_parent_link_t *jl_cancel_source_link(jl_cancel_source_t *child,
                                                             jl_cancel_source_t *parent) JL_NOTSAFEPOINT
{
    jl_cancel_parent_link_t *links = jl_cancel_source_links(child);
    for (size_t i = 0; i < child->nparents; i++) {
        if (links[i].parent == parent)
            return &links[i];
    }
    return NULL;
}


typedef struct JL_GC_TRACKED_TYPE _jl_task_t {
    JL_DATA_TYPE
    jl_value_t *next; // invasive linked list for scheduler
    jl_value_t *queue; // invasive linked list for scheduler
    jl_value_t *tls;
    jl_value_t *donenotify;
    jl_value_t *result;
    jl_value_t *scope;
    jl_value_t *start;
    _Atomic(uint8_t) _state;
    uint8_t sticky; // record whether this Task can be migrated to a new thread
    uint16_t priority;
    _Atomic(uint8_t) _isexception; // set if `result` is an exception to throw or that we exited with
    // Level-triggered cooperative-yield request, honored (and cleared) at
    // the task's next cancellation point; a preempt shootdown sets it and
    // kicks the task out of any published reset region.
    _Atomic(uint8_t) preempt_request;
    // When nonzero, `bound_cancel_token` holds the cached resolution of the
    // scoped-default CANCEL_TOKEN lookup for the task's current `scope` (the
    // token's source, or `nothing` for "no governing token"), placed there by
    // the slow path of `Base.default_cancel_token`. Owner-task private (no
    // concurrent reader consults it). Cleared wherever a new scope is
    // installed (codegen/interpreter `:enter` with scope, codegen's inline
    // leave restore) and by a cancellation point that publishes a different
    // source; saved and restored alongside `bound_cancel_token` by exception
    // handlers and the finalizer bracket.
    uint8_t bound_cancel_default;
    uint8_t pad0[1];
    // === 64 bytes (cache line)
    uint64_t rngState[JL_RNG_SIZE];
    // flag indicating whether or not to record timing metrics for this task
    uint8_t metrics_enabled;
    uint8_t pad1[3];
    // timestamp this task first entered the run queue
    _Atomic(uint64_t) first_enqueued_at;
    // timestamp this task was most recently scheduled to run
    _Atomic(uint64_t) last_started_running_at;
    // time this task has spent running; updated when it yields or finishes.
    _Atomic(uint64_t) running_time_ns;
    // === 64 bytes (cache line)
    // timestamp this task finished (i.e. entered state DONE or FAILED).
    _Atomic(uint64_t) finished_at;

    // This task's current registration on a wait queue (a `Base.WaitEntry`),
    // or `nothing`. Doubles as the wake-claim word: whoever atomically clears
    // it (notify via CAS against the specific entry, an interrupter via swap)
    // owns waking the task. See the wake-claim protocol in base/cancellation.jl.
    _Atomic(jl_value_t*) waiting_on;
    // The wait entries cached for reuse across this task's parks (or
    // `nothing`), so the common park does not allocate. Owned by this task.
    // Plain (shielded) and cancellable parks arm *distinct* entries: the
    // cancellation walk's expected-entry claim CAS is its only sound
    // eligibility gate, so an entry registered on a source must never be
    // armed for a wait that is not cancellable under it (see the wake-claim
    // protocol in base/cancellation.jl).
    // The `Base.WaitEntry1` for plain parks - never registered on a source.
    jl_value_t *cached_wait_entry;
    // The `Base.WaitEntry2` for cancellable parks. Its cancellation-source
    // slot is sticky - the entry stays on the source's waiter list across
    // parks, so only the first cancellable park under a source pays a
    // registration.
    jl_value_t *cached_cancel_entry;
    jl_value_t *invoked; // Method/CodeInstance/tuple Type for optimized task invocation
    // The cancellation token source last published by a cancellation point on
    // this task ("the token governing the compute currently running here").
    // `nothing`, or a `Core.CancellationTokenSource`. Read by cancellers
    // scanning for running computations governed by a cancelled subtree; may
    // be stale between cancellation points (benign: level-triggered recovery
    // at the next check). When `bound_cancel_default` is set, the value is
    // the cached scoped-default resolution for the task's current scope
    // (still a governing source, so the scanning semantics are unchanged).
    _Atomic(jl_value_t *) bound_cancel_token;

// hidden state:

    // id of owning thread - does not need to be defined until the task runs
    _Atomic(int16_t) tid;
    // threadpool id
    int8_t threadpoolid;
    // Reentrancy bits
    // Bit 0: 1 if we are currently running inference/codegen
    // Bit 1-2: 0-3 counter of how many times we've reentered inference
    // Bit 3: 1 if we are writing the image and inference is illegal
    uint8_t reentrant_timing;
    // 2 bytes of padding on 32-bit, 6 bytes on 64-bit
    // uint16_t padding2_32;
    // uint48_t padding2_64;
    // saved gc stack top for context switches
    jl_gcframe_t *gcstack;
    size_t world_age;
    // saved floating-point control state
    uint64_t fpctrl;
    // quick lookup for current ptls
    jl_ptls_t ptls; // == jl_all_tls_states[tid]
#ifdef USE_TRACY
    const char *name;
#endif
    // saved exception stack
    jl_excstack_t *excstack;
    // current exception handler
    jl_handler_t *eh;
    // saved thread state
    jl_ucontext_t ctx; // pointer into stkbuf, if suspended
    // The published reset (sp != 0) context of the current compiled
    // cancellation region, NULL outside such regions. Only ever consumed
    // for the thread's *current* task.
    _Atomic(jl_reset_ctx_t *) reset_ctx;
    // The published handler context of the current foreign call carrying a
    // cancellation handler (`@ccall cancel_handler=(fn, state)`), NULL
    // outside such calls. May be active *at the same time* as a reset
    // region, and takes delivery priority while published: the handler's
    // span (e.g. a protected allocator) is exactly where a longjmp must not
    // land, and the handler can defer the cancellation and chain into the
    // reset on region exit. Like reset_ctx, only ever consumed for the
    // thread's *current* task.
    _Atomic(jl_cancel_handler_ctx_t *) cancel_handler_ctx;
} jl_task_t;

JL_DLLEXPORT void *jl_get_ptls_states(void);

// Update codegen version in `ccall.cpp` after changing either `pause` or `wake`
#ifdef __MIC__
#  define jl_cpu_pause() _mm_delay_64(100)
#  define jl_cpu_suspend() _mm_delay_64(100)
#  define jl_cpu_wake() ((void)0)
#  define JL_CPU_WAKE_NOOP 1
#elif defined(_CPU_X86_64_) || defined(_CPU_X86_)  /* !__MIC__ */
#  define jl_cpu_pause() _mm_pause()
#  define jl_cpu_suspend() _mm_pause()
#  define jl_cpu_wake() ((void)0)
#  define JL_CPU_WAKE_NOOP 1
#elif defined(_CPU_AARCH64_) || (defined(_CPU_ARM_) && __ARM_ARCH >= 7)
#  define jl_cpu_pause() __asm__ volatile ("isb" ::: "memory")
#  define jl_cpu_suspend() __asm__ volatile ("wfe" ::: "memory")
#  define jl_cpu_wake() __asm__ volatile ("sev" ::: "memory")
#  define JL_CPU_WAKE_NOOP 0
#elif defined(_CPU_RISCV64_)
// Zihintpause `pause`, spelled as the FENCE encoding it reserves (pred=W, succ=none)
// so that it assembles without the extension in -march and executes as a harmless
// fence on cores that do not implement the hint. RISC-V has no wfe/sev analogue
// without Zawrs, so suspend and wake stay no-ops.
#  define jl_cpu_pause() __asm__ volatile (".insn i 0x0F, 0, x0, x0, 0x010" ::: "memory")
#  define jl_cpu_suspend() ((void)0)
#  define jl_cpu_wake() ((void)0)
#  define JL_CPU_WAKE_NOOP 1
#else
#  define jl_cpu_pause() ((void)0)
#  define jl_cpu_suspend() ((void)0)
#  define jl_cpu_wake() ((void)0)
#  define JL_CPU_WAKE_NOOP 1
#endif

JL_DLLEXPORT void (jl_cpu_pause)(void);
JL_DLLEXPORT void (jl_cpu_suspend)(void);
JL_DLLEXPORT void (jl_cpu_wake)(void);

#ifdef __clang_gcanalyzer__
// Note that the sigint safepoint can also trigger GC, albeit less likely
void jl_gc_safepoint_(jl_ptls_t tls);
void jl_sigint_safepoint(jl_ptls_t tls);
#else
// gc safepoint and gc states
// This triggers a SegFault when we are in GC
// Assign it to a variable to make sure the compiler emit the load
// and to avoid Clang warning for -Wunused-volatile-lvalue
#define jl_gc_safepoint_(ptls) do {                                            \
        jl_signal_fence();                                                     \
        size_t safepoint_load = jl_atomic_load_relaxed(&ptls->safepoint)[0];   \
        jl_signal_fence();                                                     \
        (void)safepoint_load;                                                  \
    } while (0)
#define jl_sigint_safepoint(ptls) do {                                         \
        jl_signal_fence();                                                     \
        size_t safepoint_load = jl_atomic_load_relaxed(&ptls->safepoint)[-1];  \
        jl_signal_fence();                                                     \
        (void)safepoint_load;                                                  \
    } while (0)
#endif
STATIC_INLINE int8_t jl_gc_state_set(jl_ptls_t ptls, int8_t state,
                                     int8_t old_state)
{
    assert(old_state != JL_GC_PARALLEL_COLLECTOR_THREAD);
    assert(old_state != JL_GC_CONCURRENT_COLLECTOR_THREAD);
    jl_atomic_store_release(&ptls->gc_state, state);
    if (state == JL_GC_STATE_UNSAFE || old_state == JL_GC_STATE_UNSAFE)
        jl_gc_safepoint_(ptls);
    return old_state;
}
STATIC_INLINE int8_t jl_gc_state_save_and_set(jl_ptls_t ptls,
                                              int8_t state)
{
    return jl_gc_state_set(ptls, state, jl_atomic_load_relaxed(&ptls->gc_state));
}

// these might not be a safepoint (if they are no-op safe=>safe transitions), but we have to assume it could be (statically)
// however mark a delineated region in which safepoints would be permissible: a
// gc-unsafe region is entered (jl_gc_unsafe_enter / jl_gc_safe_leave) and left
// (jl_gc_unsafe_leave / jl_gc_safe_enter) as the thread toggles gc-unsafe state.
#if defined(__clang_gcanalyzer__) || defined(__clang_safetyanalysis__)
int8_t jl_gc_unsafe_enter(jl_ptls_t ptls) JL_CANSAFEPOINT_ENTER;
void jl_gc_unsafe_leave(jl_ptls_t ptls, int8_t state) JL_CANSAFEPOINT_LEAVE;
int8_t jl_gc_safe_enter(jl_ptls_t ptls) JL_CANSAFEPOINT_LEAVE;
void jl_gc_safe_leave(jl_ptls_t ptls, int8_t state) JL_CANSAFEPOINT_ENTER;
#else
#define jl_gc_unsafe_enter(ptls) jl_gc_state_save_and_set(ptls, JL_GC_STATE_UNSAFE)
#define jl_gc_unsafe_leave(ptls, state) ((void)jl_gc_state_set(ptls, (state), JL_GC_STATE_UNSAFE))
#define jl_gc_safe_enter(ptls) jl_gc_state_save_and_set(ptls, JL_GC_STATE_SAFE)
#define jl_gc_safe_leave(ptls, state) ((void)jl_gc_state_set(ptls, (state), JL_GC_STATE_SAFE))
#endif

JL_DLLEXPORT void jl_gc_enable_finalizers(struct _jl_task_t *ct, int on) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_gc_disable_finalizers_internal(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_gc_enable_finalizers_internal(void) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_gc_run_pending_finalizers(struct _jl_task_t *ct) JL_CANSAFEPOINT;
extern JL_DLLEXPORT _Atomic(int) jl_gc_have_pending_finalizers;
JL_DLLEXPORT int8_t jl_gc_is_in_finalizer(void) JL_NOTSAFEPOINT;

JL_DLLEXPORT int jl_wakeup_thread(int16_t tid) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_wakeup_threadpool(int8_t tpid) JL_NOTSAFEPOINT;

// Experimental process-wide external poller. Register and unregister from a Julia
// thread. Serialize control operations and keep both callbacks and contexts
// alive (rooted if managed) until unregister succeeds. Return 0 on success,
// -1 for invalid callbacks, a busy registration, or self-unregistration.
// Unregister waits for callbacks to return. Do not hold locks they need.
// Unregistering an idle poller succeeds. No callbacks may yield or switch tasks.
// `poll_fn(timeout_ms, backend_fd, poll_ctx)` runs on an idle Julia worker thread (JL_CANSAFEPOINT):
//   - timeout_ms == 0: return > 0 for scheduled tasks, 0 to allow a blocking poll,
//     or < 0 to use the ordinary scheduler wait without a second call.
//   - timeout_ms <  0: block until an I/O event, internal timer, or `wake_fn` fires; return >= 0 or < 0 to fall back.
//   - timeout_ms >  0: block for at most `timeout_ms` milliseconds.
// If backend_fd >= 0, also return when it becomes readable. This borrowed
// descriptor belongs to libuv. Never read, modify, close or retain it.
// `poll_fn` must return promptly once ready tasks are scheduled (not loop indefinitely),
// and any blocking wait inside `poll_fn` must enter a GC-safe region (e.g. `@ccall gc_safe=true`
// or `jl_gc_safe_enter`/`jl_gc_safe_leave`).
// A wake must interrupt a pending wait or the next wait if it races entry.
// wake_fn must be nonblocking, allocation-free native code safe to call from
// foreign threads without reaching a safepoint.
typedef int (*jl_netpoll_poll_fn_t)(int timeout_ms, int backend_fd, void *poll_ctx) JL_CANSAFEPOINT;
typedef void (*jl_netpoll_wake_fn_t)(void *wake_ctx) JL_NOTSAFEPOINT;

// Nonblocking write descriptor for a Linux eventfd or POSIX pipe. These
// helpers do nothing on unsupported platforms. Initialize sig to zero.
// `wake` coalesces writes with `sig` (0 -> 1). The poller must drain `fd` before
// resetting `sig` to 0 (release), so a concurrent wake cannot be drained while leaving `sig == 1`.
typedef struct {
    int32_t fd;
    _Atomic(uint32_t) sig;
} jl_netpoll_fd_wake_t;

JL_DLLEXPORT int jl_register_netpoll(jl_netpoll_poll_fn_t poll_fn, jl_netpoll_wake_fn_t wake_fn,
                                     void *poll_ctx, void *wake_ctx) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_unregister_netpoll(void) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_netpoll_wake_eventfd(void *ctx) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_netpoll_wake_pipe(void *ctx) JL_NOTSAFEPOINT;

JL_DLLEXPORT int jl_getaffinity(int16_t tid, char *mask, int cpumasksize);
JL_DLLEXPORT int jl_setaffinity(int16_t tid, char *mask, int cpumasksize);

#ifdef __cplusplus
}
#endif

#endif
