// This file is a part of Julia. License is MIT: https://julialang.org/license
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <inttypes.h>
#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"
#include "processor.h"

#ifndef _OS_WINDOWS_
#include <sys/resource.h>
#endif

#ifdef _COMPILER_TSAN_ENABLED_
#include <sanitizer/tsan_interface.h>
#endif

#ifdef USE_ITTAPI
#include "ittapi/ittnotify.h"
#endif

// Ref https://www.uclibc.org/docs/tls.pdf
// For variant 1 JL_ELF_TLS_INIT_SIZE is the size of the thread control block (TCB)
// For variant 2 JL_ELF_TLS_INIT_SIZE is 0
#if defined(_OS_LINUX_) || defined(_OS_FREEBSD_)
#  if defined(_CPU_X86_64_) || defined(_CPU_X86_)
#    define JL_ELF_TLS_VARIANT 2
#    define JL_ELF_TLS_INIT_SIZE 0
#  elif defined(_CPU_RISCV64_)
// The thread pointer points just past the TCB, at the first static TLS block.
#    define JL_ELF_TLS_VARIANT 1
#    define JL_ELF_TLS_INIT_SIZE 0
#  elif defined(_CPU_AARCH64_)
#    define JL_ELF_TLS_VARIANT 1
#    define JL_ELF_TLS_INIT_SIZE 16
#  elif defined(__ARM_ARCH) && __ARM_ARCH >= 7
#    define JL_ELF_TLS_VARIANT 1
#    define JL_ELF_TLS_INIT_SIZE 8
#  endif
#endif

#ifdef JL_ELF_TLS_VARIANT
#  include <link.h>
#endif

// `ElfW` was added to FreeBSD in 12.3 but we still support 12.2
#if defined(_OS_FREEBSD_) && !defined(ElfW)
#  define ElfW(x) __ElfN(x)
#endif

#ifdef __cplusplus
extern "C" {
#endif

#include "threading.h"

JL_DLLEXPORT _Atomic(uint8_t) jl_measure_compile_time_enabled = 0;
JL_DLLEXPORT _Atomic(uint64_t) jl_cumulative_compile_time = 0;
JL_DLLEXPORT _Atomic(uint64_t) jl_cumulative_recompile_time = 0;

JL_DLLEXPORT _Atomic(uint8_t) jl_task_metrics_enabled = 0;

JL_DLLEXPORT void *jl_get_ptls_states(void)
{
    // mostly deprecated: use current_task instead
    return jl_current_task->ptls;
}

static void jl_delete_thread(void*) JL_CANSAFEPOINT_ENTER_LEAVE;

#if !defined(_OS_WINDOWS_)
static pthread_key_t jl_task_exit_key;
static pthread_key_t jl_safe_restore_key;

static __attribute__((constructor)) void _jl_init_safe_restore(void)
{
    pthread_key_create(&jl_safe_restore_key, NULL);
    pthread_key_create(&jl_task_exit_key, jl_delete_thread); // NOLINT[julia-first-decl-annotations]
}

JL_DLLEXPORT jl_jmp_buf *jl_get_safe_restore(void)
{
    jl_task_t *ct = jl_get_current_task();
    if (ct != NULL && ct->ptls)
        return ct->ptls->safe_restore; // on macOS, another thread clears this after a fault (`jl_throw_in_state`)
    return (jl_jmp_buf*)pthread_getspecific(jl_safe_restore_key);
}

JL_DLLEXPORT void jl_set_safe_restore(jl_jmp_buf *sr)
{
    jl_task_t *ct = jl_get_current_task();
    if (ct != NULL && ct->ptls)
        ct->ptls->safe_restore = sr;
    else
        pthread_setspecific(jl_safe_restore_key, (void*)sr);
}
#endif


#ifdef JL_TLS_LOAD_ASM
// `jl_tls_load` kept in order with the stores around it, for checking an
// offset at startup
static void *jl_tls_load_ordered(intptr_t offset) JL_NOTSAFEPOINT
{
    void *p;
    __asm__ volatile(JL_TLS_LOAD_ASM : "=&r"(p) : "r"(offset) : "memory");
    return p;
}
#endif

// The tls_states buffer:
//
// On platforms that do not use ELF (i.e. where `__thread` is emulated with
// lower level API) (Windows, macOS), we use the platform runtime API to create
// TLS variable directly.
// This is functionally equivalent to using `__thread` but can be
// more efficient since we can have better control over the creation and
// initialization of the TLS buffer.
//
// On ELF platforms we use a `__thread` variable
// as the fallback in the shared object. For better efficiency, we also
// create a `__thread` variable in the main executable using a static TLS
// model.
#if defined(_OS_WINDOWS_)
// Apparently windows doesn't have a static TLS model (or one that can be
// reliably used from a shared library) either..... Use `TLSAlloc` instead.

static DWORD jl_pgcstack_key;
static DWORD jl_safe_restore_key;

// Put this here for now. We can move this out later if we find more use for it.
BOOLEAN WINAPI DllMain(IN HINSTANCE hDllHandle, IN DWORD nReason,
                       IN LPVOID Reserved)
{
    jl_task_t *ct;
    switch (nReason) {
    case DLL_PROCESS_ATTACH:
        jl_pgcstack_key = TlsAlloc();
        assert(jl_pgcstack_key != TLS_OUT_OF_INDEXES);
        jl_safe_restore_key = TlsAlloc();
        assert(jl_safe_restore_key != TLS_OUT_OF_INDEXES);
        break;
    case DLL_PROCESS_DETACH:
        TlsFree(jl_pgcstack_key);
        TlsFree(jl_safe_restore_key);
        break;
    case DLL_THREAD_ATTACH:
        // will call jl_adopt_thread lazily on-demand
        break;
    case DLL_THREAD_DETACH:
        ct = jl_get_current_task();
        if (ct != NULL)
            jl_delete_thread((void*)ct->ptls);
        break;
    }
    return 1; // success
}

#if defined(_CPU_X86_64_)
#define SAVE_ERRNO \
    DWORD *plast_error = (DWORD*)(__readgsqword(0x30) + 0x68); \
    DWORD last_error = *plast_error
#define LOAD_ERRNO \
    *plast_error = last_error
#elif defined(_CPU_X86_)
#define SAVE_ERRNO \
    DWORD *plast_error = (DWORD*)(__readfsdword(0x18) + 0x34); \
    DWORD last_error = *plast_error
#define LOAD_ERRNO \
    *plast_error = last_error
#else
#define SAVE_ERRNO \
    DWORD last_error = GetLastError()
#define LOAD_ERRNO \
    SetLastError(last_error)
#endif

JL_DLLEXPORT jl_jmp_buf *jl_get_safe_restore(void)
{
    SAVE_ERRNO;
    jl_jmp_buf *sr = (jl_jmp_buf*)TlsGetValue(jl_safe_restore_key);
    LOAD_ERRNO;
    return sr;
}

JL_DLLEXPORT void jl_set_safe_restore(jl_jmp_buf *sr)
{
    SAVE_ERRNO;
    jl_task_t *ct = jl_get_current_task();
    if (ct != NULL && ct->ptls)
        ct->ptls->safe_restore = sr;
    TlsSetValue(jl_safe_restore_key, (void*)sr);
    LOAD_ERRNO;
}

JL_CONST_FUNC jl_gcframe_t **jl_get_pgcstack(void) JL_NOTSAFEPOINT
{
    SAVE_ERRNO;
    jl_gcframe_t **pgcstack = (jl_gcframe_t**)TlsGetValue(jl_pgcstack_key);
    LOAD_ERRNO;
    return pgcstack;
}

void jl_set_pgcstack(jl_gcframe_t **pgcstack) JL_NOTSAFEPOINT
{
    // n.b.: this smashes GetLastError
    TlsSetValue(jl_pgcstack_key, (void*)pgcstack);
}

void jl_pgcstack_getkey(jl_get_pgcstack_func_t *f, DWORD *k)
{
    // for codegen
    *f = jl_get_pgcstack;
    *k = jl_pgcstack_key;
}

JL_DLLEXPORT void jl_pgcstack_setkey(jl_get_pgcstack_func_t *f, DWORD k)
{
    jl_safe_printf("ERROR: Attempt to change TLS address.\n");
}

#elif defined(_OS_DARWIN_)
// A `__thread` variable costs a call to `_tlv_get_addr` on every access, in
// the executable as much as here. A pthread key's slot is one load from the
// thread register instead.
static pthread_key_t jl_pgcstack_key;

static __attribute__((constructor)) void jl_init_pgcstack_key(void)
{
    if (pthread_key_create(&jl_pgcstack_key, NULL) != 0)
        abort();
}

JL_DLLEXPORT jl_gcframe_t **jl_get_pgcstack(void) JL_NOTSAFEPOINT
{
    return (jl_gcframe_t**)pthread_getspecific(jl_pgcstack_key);
}

void jl_set_pgcstack(jl_gcframe_t **pgcstack) JL_NOTSAFEPOINT
{
    pthread_setspecific(jl_pgcstack_key, (void*)pgcstack);
}

void jl_pgcstack_getkey(jl_get_pgcstack_func_t *f, jl_pgcstack_key_t *k)
{
    // for codegen; sysimage code passes `k`, which `jl_get_pgcstack` ignores
    *f = jl_get_pgcstack;
    *k = jl_pgcstack_key;
}

// `pthread_getspecific(key)` loads slot `key` of an array at the thread
// register. Publish that slot's offset only if an inline read of it sees what
// `pthread_setspecific` stored, so that a macOS which keeps keys elsewhere
// falls back to the call.
static void jl_check_tls(void) JL_NOTSAFEPOINT
{
#ifdef JL_TLS_LOAD_ASM
    static char probe;
    intptr_t offset = (intptr_t)(jl_pgcstack_key * sizeof(void*));
    void *saved = pthread_getspecific(jl_pgcstack_key);
    pthread_setspecific(jl_pgcstack_key, &probe);
    void *seen = jl_tls_load_ordered(offset);
    pthread_setspecific(jl_pgcstack_key, saved);
    if (seen == &probe)
        jl_tls_offset = offset;
#endif
}

#else
// We use the faster static version in the main executable to replace
// the slower version in the shared object. The code in different libraries
// or executables, however, have to agree on which version to use.
// The general solution is to add one more indirection in the C entry point.
//
// When `ifunc` is available, we can use it to trick the linker to use the
// real address (`jl_get_pgcstack_static`) directly as the symbol address.
//
// However, since the detection of the static version in `ifunc`
// is not guaranteed to be reliable, we still need to fallback to the wrapper
// version as the symbol address if we didn't find the static version in `ifunc`.

// fallback provided for embedding
static jl_pgcstack_key_t jl_pgcstack_key;
static __thread jl_gcframe_t **pgcstack_;
static jl_gcframe_t **jl_get_pgcstack_fallback(void) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED
{
    return pgcstack_;
}
static jl_gcframe_t ***jl_pgcstack_addr_fallback(void) JL_NOTSAFEPOINT
{
    return &pgcstack_;
}
void jl_set_pgcstack(jl_gcframe_t **pgcstack) JL_NOTSAFEPOINT
{
    *jl_pgcstack_key() = pgcstack;
}

static jl_gcframe_t **jl_get_pgcstack_init(void) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED;
static jl_get_pgcstack_func_t jl_get_pgcstack_cb = jl_get_pgcstack_init;
static jl_gcframe_t **jl_get_pgcstack_init(void)
{
    // This 2-step initialization is used to detect calling
    // `jl_pgcstack_getkey` after the address of the TLS variables
    // are used. Since the address of TLS variables should be constant,
    // changing the getter address can result in weird crashes.

    // This is clearly not thread-safe but should be fine since we
    // make sure the tls states callback is finalized before adding
    // multiple threads
    jl_get_pgcstack_cb = jl_get_pgcstack_fallback;
    jl_pgcstack_key = &jl_pgcstack_addr_fallback;
    return jl_get_pgcstack_cb();
}

JL_DLLEXPORT void jl_pgcstack_setkey(jl_get_pgcstack_func_t f, jl_pgcstack_key_t k)
{
    if (f == jl_get_pgcstack_cb || !f)
        return;
    // only allow setting this once
    if (jl_get_pgcstack_cb != jl_get_pgcstack_init) {
        jl_safe_printf("ERROR: Attempt to change TLS address.\n");
        exit(1);
    }
    jl_get_pgcstack_cb = f;
    jl_pgcstack_key = k;
}

JL_DLLEXPORT jl_gcframe_t **jl_get_pgcstack(void)
{
    return jl_get_pgcstack_cb();
}

void jl_pgcstack_getkey(jl_get_pgcstack_func_t *f, jl_pgcstack_key_t *k)
{
    if (jl_get_pgcstack_cb == jl_get_pgcstack_init)
        jl_get_pgcstack_init();
    // for codegen
    *f = jl_get_pgcstack_cb;
    *k = jl_pgcstack_key;
}
#endif

static uv_mutex_t tls_lock; // controls write-access to these variables:
_Atomic(jl_ptls_t*) jl_all_tls_states JL_GLOBALLY_ROOTED;
int jl_all_tls_states_size;

// Parking lot for jl_mutex_t: keeps the blocking state out of jl_mutex_t so it
// can stay a movable, zero-initializable struct ({owner, count}) embedded in
// sysimage objects. A waiter that loses the CAS parks on the bucket its lock
// hashes to; the owner broadcasts that bucket on release. Sharding bounds the
// wakeup fan-out.
#define JL_MUTEX_NPARK 256
static struct {
    uv_mutex_t mtx;
    uv_cond_t cond;
} jl_mutex_park[JL_MUTEX_NPARK];

static inline uint32_t jl_mutex_park_idx(jl_mutex_t *lock) JL_NOTSAFEPOINT
{
    // Invertible xorshift (low bits dropped for alignment). Permutation-like on
    // purpose: the set of locks parked at once is small and often consecutively
    // allocated, so mapping neighbors to distinct buckets keeps collisions low.
    uintptr_t h = (uintptr_t)lock >> 4;
    h ^= h >> 7;
    h ^= h >> 13;
    return (uint32_t)(h & (JL_MUTEX_NPARK - 1));
}

// The low bit of lock->owner flags that a task may be parked on this lock: a
// ThunderLock. Release clears the bit and broadcasts the bucket, and the woken
// waiters re-contend. Tasks are >=16-byte aligned so the bit is free; release
// swaps owner and reads the flag in one atomic step.
#define JL_MUTEX_PARKED ((uintptr_t)1)
#define jl_mutex_owner(w)     ((jl_task_t*)((uintptr_t)(w) & ~JL_MUTEX_PARKED))
#define jl_mutex_parked(w)    ((uintptr_t)(w) & JL_MUTEX_PARKED)
#define jl_mutex_with_park(t) ((jl_task_t*)((uintptr_t)(t) | JL_MUTEX_PARKED))

// return calling thread's ID
JL_DLLEXPORT int16_t jl_threadid(void)
{
    return jl_atomic_load_relaxed(&jl_current_task->tid);
}

JL_DLLEXPORT int8_t jl_threadpoolid(int16_t tid) JL_NOTSAFEPOINT
{
    int nthreads = jl_atomic_load_acquire(&jl_n_threads);
    if (tid < 0 || tid >= nthreads)
        jl_error("invalid tid");
    int n = 0;
    for (int i = 0; i < jl_n_threadpools; i++) {
        n += jl_n_threads_per_pool[i];
        if (tid < n)
            return (int8_t)i;
    }
    return -1; // everything else uses threadpool -1 (does not belong to any threadpool)
}

// get thread local rng
JL_DLLEXPORT uint64_t jl_get_ptls_rng(void) JL_NOTSAFEPOINT
{
    return jl_current_task->ptls->rngseed;
}

// set thread local rng
JL_DLLEXPORT void jl_set_ptls_rng(uint64_t new_seed) JL_NOTSAFEPOINT
{
    jl_current_task->ptls->rngseed = new_seed;
}

jl_ptls_t jl_init_threadtls(int16_t tid)
{
#ifndef _OS_WINDOWS_
    if (pthread_getspecific(jl_task_exit_key))
        abort();
#endif
    if (jl_get_pgcstack() != NULL) {
        fprintf(stderr, "fatal: jl_init_threadtls called on a thread that already belongs to the runtime\n");
        abort();
    }
    jl_ptls_t ptls;
#if defined(_OS_WINDOWS_)
    ptls = (jl_ptls_t)_aligned_malloc(sizeof(jl_tls_states_t), alignof(jl_tls_states_t));
    if (ptls == NULL)
        abort();
#else
    if (posix_memalign((void**)&ptls, alignof(jl_tls_states_t), sizeof(jl_tls_states_t)))
        abort();
#endif
    memset(ptls, 0, sizeof(jl_tls_states_t));

#ifndef _OS_WINDOWS_
    pthread_setspecific(jl_task_exit_key, (void*)ptls);
#endif
    ptls->system_id = uv_thread_self();
    ptls->rngseed = jl_rand();
    if (tid == 0) {
        ptls->disable_gc = 1;
#ifdef _OS_WINDOWS_
        hMainThread = ptls->system_id;
#endif
    }
#ifdef __clang_safetyanalysis__
    jl_gc_unsafe_enter(ptls);
#else
    jl_atomic_store_relaxed(&ptls->gc_state, JL_GC_STATE_UNSAFE); // GC unsafe
#endif
    // Conditionally initialize the safepoint address. See comment in
    // `safepoint.c`
    if (tid == 0) {
        jl_atomic_store_relaxed(&ptls->safepoint, (size_t*)(jl_safepoint_pages + jl_page_size));
    }
    else {
        jl_atomic_store_relaxed(&ptls->safepoint, (size_t*)(jl_safepoint_pages + jl_page_size * 2 +
                                sizeof(size_t)));
    }
    jl_bt_element_t *bt_data = (jl_bt_element_t*)
        malloc_s(sizeof(jl_bt_element_t) * (JL_MAX_BT_SIZE + 1));
    memset(bt_data, 0, sizeof(jl_bt_element_t) * (JL_MAX_BT_SIZE + 1));
    ptls->bt_data = bt_data;
    small_arraylist_new(&ptls->locks, 0);
    jl_init_thread_heap(ptls);
    jl_init_thread_scheduler(ptls);

    uv_mutex_lock(&tls_lock);
    if (tid == -1)
        tid = jl_atomic_load_relaxed(&jl_n_threads);
    ptls->tid = tid;
    jl_ptls_t *allstates = jl_atomic_load_relaxed(&jl_all_tls_states);
    if (jl_all_tls_states_size <= tid) {
        int i, newsize = jl_all_tls_states_size + tid + 2;
        jl_ptls_t *newpptls = (jl_ptls_t*)calloc(newsize, sizeof(jl_ptls_t));
        for (i = 0; i < jl_all_tls_states_size; i++) {
            newpptls[i] = allstates[i];
        }
        jl_atomic_store_release(&jl_all_tls_states, newpptls);
        jl_all_tls_states_size = newsize;
        jl_gc_add_quiescent(ptls, (void**)allstates, free);
        allstates = newpptls;
    }
    allstates[tid] = ptls;
    if (jl_atomic_load_relaxed(&jl_n_threads) < tid + 1)
        jl_atomic_store_release(&jl_n_threads, tid + 1);
    jl_fence();
    uv_mutex_unlock(&tls_lock);

    jl_unw_ensure_tls();

    return ptls;
}

static _Atomic(jl_value_t*) init_task_lock_func JL_GLOBALLY_ROOTED = NULL;

static void jl_init_task_lock(jl_task_t *ct) JL_CANSAFEPOINT
{
    size_t last_age = ct->world_age;
    ct->world_age = jl_get_world_counter();
    jl_value_t *done = jl_atomic_load_relaxed(&init_task_lock_func);
    if (done == NULL) {
        done = (jl_value_t*)jl_get_global_value(jl_base_module, jl_symbol("init_task_lock"), ct->world_age);
        if (done != NULL)
            jl_atomic_store_release(&init_task_lock_func, done);
    }
    if (done != NULL) {
        jl_value_t *args[2] = {done, (jl_value_t*)ct};
        JL_TRY {
            jl_apply(args, 2);
        }
        JL_CATCH {
            jl_no_exc_handler(jl_current_exception(ct), ct);
        }
    }
    ct->world_age = last_age;
}

JL_DLLEXPORT jl_gcframe_t **jl_adopt_thread(void)
{
    // `jl_init_threadtls` puts us in a GC unsafe region, so ensure GC isn't running.
    // we can't use a normal safepoint because we don't have signal handlers yet.
    jl_gc_enable_from_nonmutator(0);
    // this check is coupled with the one in `jl_safepoint_wait_gc`, where we observe if a
    // foreign thread has asked to disable the GC, guaranteeing the order of events.

    // initialize this thread (assign tid, create heap, set up root task)
    jl_ptls_t ptls = jl_init_threadtls(-1);
    void *stack_lo, *stack_hi;
    jl_init_stack_limits(0, &stack_lo, &stack_hi);

    // warning: this changes `jl_current_task`, so be careful not to call that from this function
    jl_task_t *ct = jl_init_root_task(ptls, stack_lo, stack_hi); // assumes the GC is disabled
    JL_GC_PROMISE_ROOTED(ct);
    uv_random(NULL, NULL, &ct->rngState, sizeof(ct->rngState), 0, NULL);
    jl_gc_enable_from_nonmutator(1);
    jl_init_task_lock(ct);
    return &ct->gcstack;
}

static int is_unloaded_image(void *image) JL_NOTSAFEPOINT
{
    jl_image_pointers_t *pointers;
    if (!jl_dlsym(image, "jl_image_pointers", (void **)&pointers, 0, 0))
        return 0;
    // Loading an image stores the runtime's pgcstack getter into the
    // image's `jl_pgcstack_func_slot`; until then the slot holds the image's
    // built-in default getter.
    jl_get_pgcstack_func_t getter;
    jl_pgcstack_key_t key;
    jl_pgcstack_getkey(&getter, &key);
    return *(jl_get_pgcstack_func_t*)pointers->ptls->pgcstack_func_slot != getter;
}

JL_DLLEXPORT jl_gcframe_t **jl_autoinit_and_adopt_thread(void) JL_CANSAFEPOINT_ENTER
{
    void *retaddr = __builtin_extract_return_addr(__builtin_return_address(0));
    if (!jl_is_initialized()) {
        void *handle = jl_find_dynamic_library_by_addr(retaddr, 0, 0);
        if (handle == NULL) {
            fprintf(stderr, "error: runtime auto-initialization failed due to bad sysimage lookup\n"
                            "       (this should not happen, please file a bug report)\n");
            exit(1);
        }
        // normally done by the libjulia loader, but there is none when the
        // runtime is linked statically into the image
        jl_init_options();
        jl_init_with_image_handle(handle);
        return &jl_get_current_task()->gcstack;
    }

    // NULL for JIT-compiled cfunctions, which are not in any library
    void *handle = jl_find_dynamic_library_by_addr(retaddr, 0, 1);
    if (jl_get_pgcstack() != NULL || (handle != NULL && is_unloaded_image(handle))) {
        const char *caller = jl_pathname_for_symbol(retaddr);
        const char *loaded = jl_options.image_file;
        fprintf(stderr, "error: a Julia runtime is already initialized in this process with image\n"
                        "           %s\n"
                        "       so the image\n"
                        "           %s\n"
                        "       cannot also be initialized. Loading two Julia images into one process\n"
                        "       requires each to use its own private copy of libjulia.\n",
                        loaded ? loaded : "<unknown>", caller ? caller : "<unknown>");
        abort();
    }

    return jl_adopt_thread();
}

void jl_safepoint_suspend_all_threads(jl_task_t *ct)
{
    // TODO: prevent jl_n_threads changing or jl_safepoint_resume_thread calls on another thread
    //uv_mutex_lock(&tls_lock);
    //disallow_resume = ct->tid;
    //uv_mutex_unlock(&tls_lock);
    for (int16_t tid = 0; tid < jl_atomic_load_relaxed(&jl_n_threads); tid++) {
        if (tid != jl_atomic_load_relaxed(&ct->tid))
            jl_safepoint_suspend_thread(tid, 1);
    };
}

void jl_safepoint_resume_all_threads(jl_task_t *ct)
{
    //uv_mutex_lock(&tls_lock);
    //if (disallow_resume != ct->tid) return;
    //uv_mutex_unlock(&tls_lock);
    for (int16_t tid = 0; tid < jl_atomic_load_relaxed(&jl_n_threads); tid++) {
        if (tid != jl_atomic_load_relaxed(&ct->tid))
            jl_safepoint_resume_thread(tid);
    };
}

static void jl_delete_thread(void *value)
{
#ifndef _OS_WINDOWS_
    pthread_setspecific(jl_task_exit_key, NULL);
#endif
    jl_ptls_t ptls = (jl_ptls_t)value;
    // safepoint until GC exit, in case GC was running concurrently while in
    // prior unsafe-region (before we let it release the stack memory)
    (void)jl_gc_unsafe_enter(ptls);
    scheduler_delete_thread(ptls);
    // need to clear pgcstack and eh, but we can clear everything now too
    jl_task_t *ct = jl_atomic_load_relaxed(&ptls->current_task);
    jl_task_frame_noreturn(ct);
    if (jl_set_task_tid(ptls->root_task, ptls->tid)) {
        // the system will probably free this stack memory soon
        // so prevent any other thread from accessing it later
        if (ct != ptls->root_task)
            jl_task_frame_noreturn(ptls->root_task);
    }
    else {
        // Uh oh. The user cleared the sticky bit so it started running
        // elsewhere, then called pthread_exit on this thread from another
        // Task, which will free the stack memory of that root task soon. This
        // is not recoverable. Though we could just hang here, a fatal message
        // is likely better.
        jl_safe_printf("fatal: thread exited from wrong Task.\n");
        abort();
    }
    ptls->previous_exception = NULL;
    // allow the page root_task is on to be freed
    ptls->root_task = NULL;
    // try to free some state we do not need anymore
#ifndef _OS_WINDOWS_
    void *signal_stack = ptls->signal_stack;
    size_t signal_stack_size = ptls->signal_stack_size;
    if (signal_stack != NULL) {
        stack_t ss;
        if (sigaltstack(NULL, &ss))
            jl_errorf("fatal error: sigaltstack: %s", strerror(errno));
        if (ss.ss_sp == signal_stack) {
            ss.ss_flags = SS_DISABLE;
            if (sigaltstack(&ss, NULL) != 0) {
                jl_errorf("warning: sigaltstack: %s (will leak this memory)", strerror(errno));
                signal_stack = NULL;
            }
        }
        if (signal_stack != NULL) {
            if (signal_stack_size)
                _jl_free_stack(ptls ,signal_stack, signal_stack_size);
            else
                free(signal_stack);
        }
        ptls->signal_stack = NULL;
    }
#endif
    // Acquire the profile write lock, to ensure we are not racing with the `kill`
    // call in the profile code which will also try to look at this thread.
    // We have no control over when the user calls pthread_join, so we must do
    // this here by blocking. This also synchronizes our read of `current_task`
    // (which is the flag we currently use to check the liveness state of a thread).
#ifdef _OS_WINDOWS_
    int havelock = jl_lock_profile_wr();
    assert(havelock); (void)havelock;
#elif defined(JL_DISABLE_LIBUNWIND)
    // nothing
#elif defined(__APPLE__)
    int havelock = jl_lock_profile_wr();
    assert(havelock); (void)havelock;
#else
    pthread_mutex_lock(&in_signal_lock);
#endif
    jl_atomic_store_relaxed(&ptls->current_task, NULL); // indicate dead
    // finally, release all of the locks we had grabbed
#ifdef _OS_WINDOWS_
    if (havelock) jl_unlock_profile_wr();
#elif defined(JL_DISABLE_LIBUNWIND)
    // nothing
#elif defined(__APPLE__)
    if (havelock) jl_unlock_profile_wr();
#else
    pthread_mutex_unlock(&in_signal_lock);
#endif
    free(ptls->bt_data);
    small_arraylist_free(&ptls->locks);
    // Nothing can reach this thread's task now that `current_task` is
    // cleared, so drop the GC state and park. The park is obligatory: this
    // ptls remains in `jl_all_tls_states` forever, so the thread must be
    // left GC-safe or every future stop-the-world would wait on it.
    jl_free_thread_gc_state(ptls);
    jl_gc_safe_enter_from_nonmutator(ptls);
}

//// debugging hack: if we are exiting too fast for error message printing on threads,
//// enabling this will stall that first thread just before exiting, to give
//// the other threads time to fail and emit their failure message
//__attribute__((destructor)) static void _waitthreaddeath(void) { sleep(1); }

jl_mutex_t typecache_lock;

#ifdef JL_ELF_TLS_VARIANT
JL_DLLEXPORT const int jl_tls_elf_support = 1;
// Optimize TLS access in codegen if the TLS buffer is using a IE or LE model.
// To detect such case, we find the size of the TLS segment in the main
// executable and the thread pointer (TP) and then see if the TLS pointer on the
// current thread is in the right range.
// This can in principle be extended to the case where the TLS buffer is
// in the shared library but is part of the static buffer but that seems harder
// to detect.
#  if JL_ELF_TLS_VARIANT == 1
// In Variant 1, the static TLS buffer comes after a fixed size TCB.
// The alignment needs to be applied to the original size.
static inline size_t jl_add_tls_size(size_t orig_size, size_t size, size_t align)
{
    return LLT_ALIGN(orig_size, align) + size;
}
static inline ssize_t jl_check_tls_bound(void *tp, jl_gcframe_t ***k0, size_t tls_size) JL_NOTSAFEPOINT
{
    ssize_t offset = (char*)k0 - (char*)tp;
    if (offset < JL_ELF_TLS_INIT_SIZE ||
        (size_t)offset + sizeof(*k0) > tls_size)
        return -1;
    return offset;
}
#  elif JL_ELF_TLS_VARIANT == 2
// In Variant 2, the static TLS buffer comes before an unknown size TCB.
// The alignment needs to be applied to the new size.
static inline size_t jl_add_tls_size(size_t orig_size, size_t size, size_t align)
{
    return LLT_ALIGN(orig_size + size, align);
}
static inline ssize_t jl_check_tls_bound(void *tp, jl_gcframe_t ***k0, size_t tls_size) JL_NOTSAFEPOINT
{
    ssize_t offset = (char*)tp - (char*)k0;
    if (offset < sizeof(*k0) || offset > tls_size)
        return -1;
    return -offset;
}
#  else
#    error "Unknown static TLS variant"
#  endif

// Find the size of the TLS segment in the main executable
typedef struct {
    size_t total_size;
} check_tls_cb_t;

static int check_tls_cb(struct dl_phdr_info *info, size_t size, void *_data)
{
    check_tls_cb_t *data = (check_tls_cb_t*)_data;
    const ElfW(Phdr) *phdr = info->dlpi_phdr;
    unsigned phnum = info->dlpi_phnum;
    size_t total_size = JL_ELF_TLS_INIT_SIZE;

    for (unsigned i = 0; i < phnum; i++) {
        const ElfW(Phdr) *seg = &phdr[i];
        if (seg->p_type != PT_TLS)
            continue;
        // There should be only one TLS segment
        // Variant II
        total_size = jl_add_tls_size(total_size, seg->p_memsz, seg->p_align);
    }
    data->total_size = total_size;
    // only run once (on the main executable)
    return 1;
}

static void jl_check_tls(void) JL_NOTSAFEPOINT
{
    jl_get_pgcstack_func_t f;
    jl_pgcstack_key_t k;
    jl_pgcstack_getkey(&f, &k);
    jl_gcframe_t ***k0 = k();
    if (k0 == NULL)
        return;
    check_tls_cb_t data = {0};
    dl_iterate_phdr(check_tls_cb, &data);
    if (data.total_size == 0)
        return;
    void *tp; // Thread pointer
#if defined(_CPU_X86_64_)
    asm("movq %%fs:0, %0" : "=r"(tp));
#elif defined(_CPU_X86_)
    asm("movl %%gs:0, %0" : "=r"(tp));
#elif defined(_CPU_AARCH64_)
    asm("mrs %0, tpidr_el0" : "=r"(tp));
#elif defined(__ARM_ARCH) && __ARM_ARCH >= 7
    asm("mrc p15, 0, %0, c13, c0, 3" : "=r"(tp));
#elif defined(_CPU_RISCV64_)
    asm("mv %0, tp" : "=r"(tp));
#else
#  error "Cannot emit thread pointer for this architecture."
#endif
    ssize_t offset = jl_check_tls_bound(tp, k0, data.total_size);
    if (offset == -1)
        return;
#ifdef JL_TLS_LOAD_ASM
    // the inline read must find the slot `k0` points to
    jl_gcframe_t **saved = *k0;
    *k0 = (jl_gcframe_t**)&saved;
    void *seen = jl_tls_load_ordered(offset);
    *k0 = saved;
    if (seen != (void*)&saved)
        return;
#endif
    jl_tls_offset = offset;
}
#else
// !JL_ELF_TLS_VARIANT
JL_DLLEXPORT const int jl_tls_elf_support = 0;
#endif

extern int jl_n_markthreads;
extern int jl_n_sweepthreads;
extern int gc_first_tid;

// interface to Julia; sets up to make the runtime thread-safe
void jl_init_threading(void)
{
    char *cp;

    uv_mutex_init(&tls_lock);
    for (int i = 0; i < JL_MUTEX_NPARK; i++) {
        uv_mutex_init(&jl_mutex_park[i].mtx);
        uv_cond_init(&jl_mutex_park[i].cond);
    }
#if defined(JL_ELF_TLS_VARIANT) || defined(_OS_DARWIN_)
    jl_check_tls();
#endif

    // Determine how many threads and pools are requested. This may have been
    // specified on the command line (and so are in `jl_options`) or by the
    // environment variable. Set the globals `jl_n_threadpools`, `jl_n_threads`
    // and `jl_n_threads_per_pool`.
    jl_n_threadpools = 2;
    int16_t nthreads = JULIA_NUM_THREADS;
    // The GC stops other threads with a fault that our signal handler catches, so without
    // the handler there can be only one thread.
    int single_threaded = jl_options.handle_signals == JL_OPTIONS_HANDLE_SIGNALS_OFF;
    // if generating output default to 0 interactive threads, otherwise default to 1
    int16_t nthreadsi = (jl_generating_output() || single_threaded) ? 0 : 1;
    char *endptr, *endptri;

    if (jl_options.nthreads != 0) { // --threads specified
        if (jl_options.nthreads_per_pool == NULL) {
            // An embedder may set only `nthreads`. All of these threads go to the default pool.
            jl_options.nthreadpools = 1;
            jl_options.nthreads_per_pool = &jl_options.nthreads;
        }
        nthreads = jl_options.nthreads_per_pool[0];
        if (nthreads < 0)
            nthreads = jl_effective_threads();
        nthreadsi = (jl_options.nthreadpools == 1) ? 0 : jl_options.nthreads_per_pool[1];
    }
    else if ((cp = getenv(NUM_THREADS_NAME))) { // ENV[NUM_THREADS_NAME] specified
        if (!strncmp(cp, "auto", 4)) {
            nthreads = jl_effective_threads();
            cp += 4;
        }
        else {
            errno = 0;
            nthreads = strtol(cp, &endptr, 10);
            if (errno != 0 || endptr == cp || nthreads <= 0)
                nthreads = 1;
            cp = endptr;
            if (nthreads == 1) // User asked for 1 thread so let's assume they don't want an interactive thread
                nthreadsi = 0;
        }
        if (*cp == ',') {
            cp++;
            if (!strncmp(cp, "auto", 4)) {
                nthreadsi = 1;
                cp += 4;
            }
            else {
                errno = 0;
                nthreadsi = strtol(cp, &endptri, 10);
                if (errno != 0 || endptri == cp || nthreadsi < 0)
                    nthreadsi = 1;
                cp = endptri;
            }
        }
    }

    // GC threads are never stopped, so they do not count here
    if (single_threaded && nthreads + nthreadsi > 1) {
        jl_error("Cannot use `--handle-signals=no` with multiple threads.\n"
                 "This will cause segmentation faults due to GC safepoint failures.\n"
                 "Remove `--handle-signals=no`, or use only one thread (`--threads=1` or JULIA_NUM_THREADS=1).\n"
                 "See: https://github.com/JuliaLang/julia/issues/50278");
    }

    int cpu = jl_effective_threads();
    jl_n_markthreads = jl_options.nmarkthreads - 1;
    jl_n_sweepthreads = jl_options.nsweepthreads;
    if (jl_n_markthreads == -1) { // --gcthreads not specified
        if ((cp = getenv(NUM_GC_THREADS_NAME))) { // ENV[NUM_GC_THREADS_NAME] specified
            errno = 0;
            long nmarkthreads = strtol(cp, &endptr, 10);
            if (errno != 0 || endptr == cp || nmarkthreads < 1 || nmarkthreads >= INT16_MAX)
                jl_errorf("julia: %s=<n>[,<m>]; n must be an integer >= 1", NUM_GC_THREADS_NAME);
            jl_n_markthreads = nmarkthreads - 1;
            cp = endptr;
            if (*cp == ',') {
                cp++;
                errno = 0;
                long nsweepthreads = strtol(cp, &endptri, 10);
                if (errno != 0 || endptri == cp || *endptri != 0 || nsweepthreads < 0 || nsweepthreads > 1)
                    jl_errorf("julia: %s=<n>,<m>; m must be 0 or 1", NUM_GC_THREADS_NAME);
                jl_n_sweepthreads = (int)nsweepthreads;
            }
        }
        else if (strstr(jl_gc_active_impl(), "stock")) {
            // if `--gcthreads` or ENV[NUM_GCTHREADS_NAME] was not specified,
            // set the number of mark threads to the number of compute threads
            // and number of sweep threads to 0
            jl_n_markthreads = nthreads - 1; // -1 for the master (mutator) thread which may also do marking
            // if `--gcthreads` or ENV[NUM_GCTHREADS_NAME] was not specified,
            // cap the number of threads that may run the mark phase to
            // the number of CPU cores
            if (jl_n_markthreads + 1 >= cpu) {
                jl_n_markthreads = cpu - 1;
            }
        }
        // else: leave -1 as a sentinel to non-stock GCs (MMTk)
        // so that they can do their own default sizing
    }
    // warn the user if they try to run with a number
    // of GC threads which is larger than the number
    // of physical cores
    if (jl_n_markthreads + 1 > cpu) {
        jl_safe_printf("WARNING: running Julia with %d GC threads on %d CPU cores\n", jl_n_markthreads + 1, cpu);
    }
    int16_t ngcthreads = jl_n_markthreads + jl_n_sweepthreads;

    if (strstr(jl_gc_active_impl(), "MMTk")) {
        ngcthreads = 0;
    }

    jl_all_tls_states_size = nthreads + nthreadsi + ngcthreads;
    jl_n_threads_per_pool = (int*)calloc_s(jl_n_threadpools * sizeof(int));
    jl_n_threads_per_pool[JL_THREADPOOL_ID_INTERACTIVE] = nthreadsi;
    jl_n_threads_per_pool[JL_THREADPOOL_ID_DEFAULT] = nthreads;
    assert(jl_all_tls_states_size > 0);
    jl_atomic_store_release(&jl_all_tls_states, (jl_ptls_t*)calloc(jl_all_tls_states_size, sizeof(jl_ptls_t)));
    jl_atomic_store_release(&jl_n_threads, jl_all_tls_states_size);
    jl_n_gcthreads = ngcthreads;
    gc_first_tid = nthreads + nthreadsi;
}

uv_barrier_t thread_init_done;

// The affinity mask to start subprocesses with (`uv_cpumask_size()` entries), or NULL to let them
// inherit the mask of the thread that starts them.
char *jl_startup_cpumask = NULL;

// The first CPU after `cpu` in the affinity mask `allowed`, or simply the next one if
// the mask is unknown.
static int next_allowed_cpu(const char *allowed, int masksize, int cpu)
{
    do {
        cpu++;
    } while (allowed && cpu < masksize && !allowed[cpu]);
    assert(cpu < masksize);
    return cpu;
}

// The runtime cannot start without this thread: say why it could not be created, and exit.
// `err` is a libuv error code.
void JL_NORETURN jl_thread_create_error(const char *purpose, int err)
{
    jl_safe_printf("ERROR: Could not create a thread for %s: %s (%s)\n",
                   purpose, uv_strerror(err), uv_err_name(err));
#ifndef _OS_WINDOWS_
    // Unless it is unlimited, the stack size limit is normally the stack size of a new thread too
    struct rlimit rl;
    if (err == UV_EAGAIN && getrlimit(RLIMIT_STACK, &rl) == 0 && rl.rlim_cur != RLIM_INFINITY) {
        jl_safe_printf("The process may be out of memory or threads, or its stack size limit "
                       "(`ulimit -s`, now %" PRIu64 " KiB) may be too large.\n",
                       (uint64_t)rl.rlim_cur / 1024);
    }
#endif
    exit(1);
}

void jl_start_threads(void)
{
    int nthreads = jl_atomic_load_relaxed(&jl_n_threads);
    int ninteractive_threads = jl_n_threads_per_pool[JL_THREADPOOL_ID_INTERACTIVE];
    int ndefault_threads = jl_n_threads_per_pool[JL_THREADPOOL_ID_DEFAULT];
    int nmutator_threads = nthreads - jl_n_gcthreads;

    int cpumasksize = uv_cpumask_size();
    char *cp;
    int i, exclusive;
    uv_thread_t uvtid;
    if (cpumasksize < nthreads) // also handles error case
        cpumasksize = nthreads;
    char *mask = (char*)alloca(cpumasksize);

    // do we have exclusive use of the machine? default is no
    exclusive = DEFAULT_MACHINE_EXCLUSIVE;
    cp = getenv(MACHINE_EXCLUSIVE_NAME);
    if (cp && strcmp(cp, "0") != 0)
        exclusive = 1;

    // exclusive use: pin each default pool thread to its own CPU, in order,
    // from the CPUs this process may run on ('compact' policy)
    // non-exclusive: no affinity settings; let the kernel move threads about
    char *allowed = NULL; // inherited affinity mask, NULL if unknown (macOS)
    int cpu = -1;
    if (exclusive) {
        // Each thread needs a CPU of its own, so check against the affinity mask, not
        // against the parallelism budget (CPU quota, JULIA_CPU_THREADS) that `auto` uses.
        allowed = (char*)calloc_s(cpumasksize); // libuv only fills uv_cpumask_size() entries
        uvtid = uv_thread_self();
        int ncpus = 0;
        if (uv_thread_getaffinity(&uvtid, allowed, cpumasksize) == 0) {
            for (i = 0; i < cpumasksize; i++)
                ncpus += allowed[i] != 0;
        }
        else { // affinity mask unavailable (macOS): fall back to CPUs 0 to N-1
            free(allowed);
            allowed = NULL;
            ncpus = jl_cpu_threads();
        }
        if (ndefault_threads > ncpus) {
            jl_printf(JL_STDERR, "ERROR: Too many threads requested for %s option.\n", MACHINE_EXCLUSIVE_NAME);
            exit(1);
        }
#ifndef _OS_WINDOWS_ // there, subprocesses inherit the mask of the process, not of a thread
        jl_startup_cpumask = allowed;
#endif
        memset(mask, 0, cpumasksize);

        // If there are no interactive threads, the master thread is in the
        // default pool and we must affinitize it
        if (ninteractive_threads == 0) {
            cpu = next_allowed_cpu(allowed, cpumasksize, cpu);
            mask[cpu] = 1;
            uv_thread_setaffinity(&uvtid, mask, NULL, cpumasksize);
            mask[cpu] = 0;
        }
    }

    // create threads
    uv_barrier_init(&thread_init_done, nthreads);

    // GC/System threads need to be after the worker threads.
    for (i = 1; i < nmutator_threads; ++i) {
        jl_threadarg_t *t = (jl_threadarg_t *)malloc_s(sizeof(jl_threadarg_t)); // ownership will be passed to the thread
        t->tid = i;
        t->barrier = &thread_init_done;
        int err = uv_thread_create(&uvtid, jl_threadfun, t); // NOLINT[julia-first-decl-annotations]
        if (err != 0)
            jl_thread_create_error("running tasks", err);

        // Interactive pool threads get the low IDs, so check if this is a
        // default pool thread.
        if (exclusive && i >= ninteractive_threads) {
            cpu = next_allowed_cpu(allowed, cpumasksize, cpu);
            mask[cpu] = 1;
            uv_thread_setaffinity(&uvtid, mask, NULL, cpumasksize);
            mask[cpu] = 0;
        }
    }
}

_Atomic(unsigned) _threadedregion; // keep track of whether to prioritize IO or threading
_Atomic(uint16_t) io_loop_tid; // mark which thread is assigned to run the uv_loop

JL_DLLEXPORT int jl_in_threaded_region(void)
{
    return jl_atomic_load_relaxed(&_threadedregion) != 0;
}

JL_DLLEXPORT void jl_enter_threaded_region(void)
{
    jl_atomic_fetch_add(&_threadedregion, 1);
}

JL_DLLEXPORT void jl_exit_threaded_region(void)
{
    if (jl_atomic_fetch_add(&_threadedregion, -1) == 1) {
        // make sure no more callbacks will run while user code continues
        // outside thread region and might touch an I/O object.
        JL_UV_LOCK();
        JL_UV_UNLOCK();
        // make sure thread 0 is not using the sleep_lock
        // so that it may enter the libuv event loop instead
        jl_fence();
        jl_wakeup_thread(jl_atomic_load_relaxed(&io_loop_tid));
    }
}

JL_DLLEXPORT void jl_set_io_loop_tid(int16_t tid) JL_CANSAFEPOINT
{
    if (tid < 0 || tid >= jl_atomic_load_relaxed(&jl_n_threads)) {
        // TODO: do we care if this thread has exited or not started yet,
        // since ptls2 might not be defined yet and visible on all threads yet
        return;
    }
    jl_atomic_store_relaxed(&io_loop_tid, tid);
    jl_fence();
    if (jl_atomic_load_relaxed(&_threadedregion) == 0) {
        // make sure the previous io_loop_tid leaves the libuv event loop
        JL_UV_LOCK();
        JL_UV_UNLOCK();
        // make sure thread io_loop_tid is not using the sleep_lock
        // so that it may enter the libuv event loop instead
        jl_wakeup_thread(tid);
    }
}

// Profiling stubs

void _jl_mutex_init(jl_mutex_t *lock, const char *name) JL_NOTSAFEPOINT
{
    jl_atomic_store_relaxed(&lock->owner, (jl_task_t*)NULL);
    lock->count = 0;
#if defined(_COMPILER_TSAN_ENABLED_) && defined(ENABLE_TIMINGS)
    __tsan_mutex_pre_divert(lock, 0);
#endif
    jl_profile_lock_init(lock, name);
#ifdef _COMPILER_TSAN_ENABLED_
#ifdef ENABLE_TIMINGS
    __tsan_mutex_post_divert(lock, 0);
#endif
    __tsan_mutex_create(lock, __tsan_mutex_write_reentrant);
#endif
}

// Wait until the lock is free and take it, parking the thread while it is held.
static NOINLINE void _jl_mutex_acquire_slow(jl_task_t *self, jl_mutex_t *lock, int safepoint) JL_CANSAFEPOINT JL_NO_SAFEPOINT_ANALYSIS
{
    JL_TIMING(LOCK_SPIN, LOCK_SPIN);
    jl_task_t *owner;
    uint32_t idx = jl_mutex_park_idx(lock);
    while (1) {
        owner = jl_atomic_load_relaxed(&lock->owner);
        if (jl_mutex_owner(owner) == NULL) {
            // Owner slot is free -- grab it.
            if (jl_atomic_cmpswap(&lock->owner, &owner, self)) {
                return;
            }
            continue; // raced; retry
        }
        // Held by another task: set the parked bit so release wakes us, then park
        // on the bucket (GC-safe unless a nogc waiter). We park rather than spin
        // first: benchmarking showed a pre-park spin only adds owner-cacheline
        // contention here and never helps the long-held locks that actually
        // contend (they outlast any spin), losing up to ~2x under contention.
        if (!jl_mutex_parked(owner) &&
            !jl_atomic_cmpswap(&lock->owner, &owner, jl_mutex_with_park(owner)))
            continue; // raced; retry
        int8_t gc_state = 0;
        if (safepoint)
            gc_state = jl_gc_safe_enter(self->ptls);
        uv_mutex_lock(&jl_mutex_park[idx].mtx);
        // Re-check under the bucket lock (the release broadcast is serialized by
        // it): only sleep while the lock is held and flagged parked.
        owner = jl_atomic_load_relaxed(&lock->owner);
        if (jl_mutex_owner(owner) != NULL && jl_mutex_parked(owner))
            uv_cond_wait(&jl_mutex_park[idx].cond, &jl_mutex_park[idx].mtx);
        uv_mutex_unlock(&jl_mutex_park[idx].mtx);
        if (safepoint)
            jl_gc_safe_leave(self->ptls, gc_state);
    }
}

// Inlined into its callers, so that taking a free lock needs no further call.
STATIC_INLINE void _jl_mutex_acquire(jl_task_t *self, jl_mutex_t *lock, int safepoint) JL_CANSAFEPOINT JL_NO_SAFEPOINT_ANALYSIS
{
    jl_task_t *owner = jl_atomic_load_relaxed(&lock->owner);
    if (jl_mutex_owner(owner) == self) {
        lock->count++;
        return;
    }
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_pre_divert(lock, 0);
#endif
    // Don't use JL_TIMING for instant acquires, results in large blowup of events
    jl_profile_lock_start_wait(lock);
    if (__unlikely(owner != NULL || !jl_atomic_cmpswap(&lock->owner, &owner, self)))
        _jl_mutex_acquire_slow(self, lock, safepoint);
    lock->count = 1;
    jl_profile_lock_acquired(lock);
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_post_divert(lock, 0);
#endif
}

void _jl_mutex_wait(jl_task_t *self, jl_mutex_t *lock, int safepoint) JL_NO_SAFEPOINT_ANALYSIS
{
    _jl_mutex_acquire(self, lock, safepoint);
}

static void jl_lock_frame_push(jl_task_t *self, jl_mutex_t *lock) JL_NOTSAFEPOINT
{
    jl_ptls_t ptls = self->ptls;
    small_arraylist_t *locks = &ptls->locks;
    uint32_t len = locks->len;
    if (__unlikely(len >= locks->max)) {
        small_arraylist_grow(locks, 1);
    }
    else {
        locks->len = len + 1;
    }
    locks->items[len] = (void*)lock;
}

static void jl_lock_frame_pop(jl_task_t *self)
{
    jl_ptls_t ptls = self->ptls;
    assert(ptls->locks.len > 0);
    ptls->locks.len--;
}

void _jl_mutex_lock(jl_task_t *self, jl_mutex_t *lock)
{
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_pre_lock(lock, __tsan_mutex_write_reentrant);
#endif
    JL_SIGATOMIC_BEGIN_self();
    _jl_mutex_acquire(self, lock, 1);
    jl_lock_frame_push(self, lock);
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_post_lock(lock, __tsan_mutex_write_reentrant, 1);
#endif
}

int _jl_mutex_trylock_nogc(jl_task_t *self, jl_mutex_t *lock) JL_NO_SAFEPOINT_ANALYSIS
{
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_pre_lock(lock, __tsan_mutex_try_lock | __tsan_mutex_write_reentrant);
#endif
    jl_task_t *owner = jl_atomic_load_acquire(&lock->owner);
    int ret = 0;
    if (jl_mutex_owner(owner) == self) {
        lock->count++;
        ret = 1;
        goto done;
    }
    if (jl_mutex_owner(owner) == NULL) {
        // Owner slot is free -- grab it. Unlock clears the parked bit on release,
        // so a free lock is never flagged parked.
        if (jl_atomic_cmpswap(&lock->owner, &owner, self)) {
            lock->count = 1;
            ret = 1;
            goto done;
        }
    }
done:
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_post_lock(lock,
                           __tsan_mutex_try_lock |
                               (ret ? 0 : __tsan_mutex_try_lock_failed) |
                               __tsan_mutex_write_reentrant,
                           1);
#endif
    return ret;
}

int _jl_mutex_trylock(jl_task_t *self, jl_mutex_t *lock) JL_NO_SAFEPOINT_ANALYSIS
{
    int got = _jl_mutex_trylock_nogc(self, lock);
    if (got) {
        JL_SIGATOMIC_BEGIN_self();
        jl_lock_frame_push(self, lock);
    }
    return got;
}

int jl_mutex_held(jl_mutex_t *lock)
{
    return jl_mutex_owner(jl_atomic_load_relaxed(&lock->owner)) == jl_current_task;
}

void _jl_mutex_unlock_nogc(jl_mutex_t *lock) JL_NO_SAFEPOINT_ANALYSIS
{
#ifndef __clang_gcanalyzer__
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_pre_unlock(lock, 0);
#endif
    assert(jl_mutex_owner(jl_atomic_load_relaxed(&lock->owner)) == jl_current_task &&
           "Unlocking a lock in a different thread.");
    if (--lock->count == 0) {
        jl_profile_lock_release_start(lock);
        // Release the lock and read whether a waiter is parked in one atomic
        // step; if the parked bit was set, broadcast its bucket to wake it.
        jl_task_t *prev = jl_atomic_exchange(&lock->owner, (jl_task_t*)NULL);
        if (jl_mutex_parked(prev)) {
            uint32_t idx = jl_mutex_park_idx(lock);
            uv_mutex_lock(&jl_mutex_park[idx].mtx);
            uv_cond_broadcast(&jl_mutex_park[idx].cond);
            uv_mutex_unlock(&jl_mutex_park[idx].mtx);
        }
        jl_profile_lock_release_end(lock);
    }
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_post_unlock(lock, 0);
#endif
#endif
}

void _jl_mutex_unlock(jl_task_t *self, jl_mutex_t *lock) JL_NO_SAFEPOINT_ANALYSIS
{
    _jl_mutex_unlock_nogc(lock);
    jl_lock_frame_pop(self);
    JL_SIGATOMIC_END_self();
    if (jl_atomic_load_relaxed(&jl_gc_have_pending_finalizers)) {
        jl_gc_run_pending_finalizers(self); // may GC
    }
}


// Make gc alignment available for threading
// see threads.jl alignment
JL_DLLEXPORT int jl_alignment(size_t sz)
{
    return jl_gc_alignment(sz);
}

// Return values:
//     0  == success
//     1  == invalid thread id provided
//     2  == ptls2 was NULL
//     <0 == uv_thread_getaffinity exit code
JL_DLLEXPORT int jl_getaffinity(int16_t tid, char *mask, int cpumasksize) {
    int nthreads = jl_atomic_load_acquire(&jl_n_threads);
    if (tid < 0 || tid >= nthreads)
        return 1;

    // TODO: use correct lock. system_id is only legal if the thread is alive.
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    if (ptls2 == NULL)
        return 2;
    uv_thread_t uvtid = ptls2->system_id;

    int ret_uv = uv_thread_getaffinity(&uvtid, mask, cpumasksize);
    if (ret_uv != 0)
        return ret_uv;

    return 0; // success
}

// Return values:
//     0  == success
//     1  == invalid thread id provided
//     2  == ptls2 was NULL
//     <0 == uv_thread_setaffinity exit code
JL_DLLEXPORT int jl_setaffinity(int16_t tid, char *mask, int cpumasksize) {
    int nthreads = jl_atomic_load_acquire(&jl_n_threads);
    if (tid < 0 || tid >= nthreads)
        return 1;

    // TODO: use correct lock. system_id is only legal if the thread is alive.
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    if (ptls2 == NULL)
        return 2;
    uv_thread_t uvtid = ptls2->system_id;

    int ret_uv = uv_thread_setaffinity(&uvtid, mask, NULL, cpumasksize);
    if (ret_uv != 0)
        return ret_uv;

    return 0; // success
}

#ifdef __cplusplus
}
#endif
