// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef JL_LOCKS_H
#define JL_LOCKS_H

#ifdef _COMPILER_TSAN_ENABLED_
#include <sanitizer/tsan_interface.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

// Lock acquire and release primitives

// JL_LOCK and jl_mutex_lock are GC safe points, use uv_mutex_t if that is not desired.
// Always use JL_LOCK unless no one holding the lock can trigger a GC or GC
// safepoint. uv_mutex_t should only be needed for GC internal locks.
// The JL_LOCK* and JL_UNLOCK* macros are no-op for non-threading build
// while the jl_mutex_* functions are always locking and unlocking the locks.

JL_DLLEXPORT void _jl_mutex_init(jl_mutex_t *lock, const char *name) JL_NOTSAFEPOINT;
JL_DLLEXPORT void _jl_mutex_wait(jl_task_t *self, jl_mutex_t *lock, int safepoint) JL_CANSAFEPOINT;
JL_DLLEXPORT void _jl_mutex_lock(jl_task_t *self, jl_mutex_t *lock) JL_CANSAFEPOINT;
JL_DLLEXPORT int _jl_mutex_trylock_nogc(jl_task_t *self, jl_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1);
JL_DLLEXPORT int _jl_mutex_trylock(jl_task_t *self, jl_mutex_t *lock) JL_NOTSAFEPOINT;
JL_DLLEXPORT void _jl_mutex_unlock(jl_task_t *self, jl_mutex_t *lock) JL_CANSAFEPOINT;
JL_DLLEXPORT void _jl_mutex_unlock_nogc(jl_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;

static inline void jl_mutex_wait(jl_mutex_t *lock, int safepoint) JL_CANSAFEPOINT
{
    _jl_mutex_wait(jl_current_task, lock, safepoint);
}

static inline void jl_mutex_lock_nogc(jl_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER JL_NO_SAFEPOINT_ANALYSIS
{
#ifndef __clang_gcanalyzer__
    // Hide this body from the analyzer, otherwise it complains that we're calling
    // a non-safepoint from this function. The 0 arguments guarantees that we do
    // not reach the safepoint, but the analyzer can't figure that out
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_pre_lock(lock, __tsan_mutex_write_reentrant);
#endif
    jl_mutex_wait(lock, 0);
#ifdef _COMPILER_TSAN_ENABLED_
    __tsan_mutex_post_lock(lock, __tsan_mutex_write_reentrant, 1);
#endif
#endif
}

#define JL_SIGATOMIC_BEGIN() do {               \
        jl_current_task->ptls->defer_signal++;  \
        jl_signal_fence();                      \
    } while (0)
#define JL_SIGATOMIC_END() do {                                 \
        jl_signal_fence();                                      \
        if (--jl_current_task->ptls->defer_signal == 0) {       \
            jl_sigint_safepoint(jl_current_task->ptls);         \
        }                                                       \
    } while (0)

#define JL_SIGATOMIC_BEGIN_self() do {          \
        self->ptls->defer_signal++;             \
        jl_signal_fence();                      \
    } while (0)
#define JL_SIGATOMIC_END_self() do {            \
        jl_signal_fence();                      \
        if (--self->ptls->defer_signal == 0) {  \
            jl_sigint_safepoint(self->ptls);    \
        }                                       \
    } while (0)

static inline void jl_mutex_lock(jl_mutex_t *lock) JL_CANSAFEPOINT
{
    _jl_mutex_lock(jl_current_task, lock);
}

static inline int jl_mutex_trylock_nogc(jl_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1)
{
    return _jl_mutex_trylock_nogc(jl_current_task, lock);
}

static inline int jl_mutex_trylock(jl_mutex_t *lock) JL_NOTSAFEPOINT
{
    return _jl_mutex_trylock(jl_current_task, lock);
}

static inline void jl_mutex_unlock(jl_mutex_t *lock) JL_CANSAFEPOINT
{
    _jl_mutex_unlock(jl_current_task, lock);
}

static inline void jl_mutex_unlock_nogc(jl_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE
{
    _jl_mutex_unlock_nogc(lock);
}

static inline void jl_mutex_init(jl_mutex_t *lock, const char *name) JL_NOTSAFEPOINT
{
    _jl_mutex_init(lock, name);
}

#define JL_MUTEX_INIT(m, name) jl_mutex_init(m, name)
#define JL_LOCK(m) jl_mutex_lock(m)
#define JL_UNLOCK(m) jl_mutex_unlock(m)
#define JL_LOCK_NOGC(m) jl_mutex_lock_nogc(m)
#define JL_UNLOCK_NOGC(m) jl_mutex_unlock_nogc(m)

JL_DLLEXPORT void jl_lock_value(jl_mutex_t *v) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
JL_DLLEXPORT void jl_unlock_value(jl_mutex_t *v) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
JL_DLLEXPORT void jl_lock_field(jl_mutex_t *v) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
JL_DLLEXPORT void jl_unlock_field(jl_mutex_t *v) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;

// Redeclare platform locks with NOTSAFEPOINT enter/leave annotations
// n.b. we should add mutex_lock_safe aliases, which assert !jl_gcunsaferegion instead of enter/leave
#ifdef JL_LIBRARY_EXPORTS
UV_EXTERN void uv_mutex_lock(uv_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
UV_EXTERN void uv_mutex_unlock(uv_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
UV_EXTERN int uv_mutex_trylock(uv_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(0);
#ifndef _OS_WINDOWS_
int pthread_mutex_lock(pthread_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
int pthread_mutex_trylock(pthread_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(0);
int pthread_mutex_unlock(pthread_mutex_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
int pthread_rwlock_rdlock(pthread_rwlock_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
int pthread_rwlock_tryrdlock(pthread_rwlock_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(0);
int pthread_rwlock_wrlock(pthread_rwlock_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
int pthread_rwlock_trywrlock(pthread_rwlock_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(0);
int pthread_rwlock_unlock(pthread_rwlock_t *lock) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
#endif
#endif

// GC-safe regions that use state exit() destroys (see safepoint.c)
JL_DLLEXPORT int8_t jl_exit_unsafe_enter(jl_ptls_t ptls) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_exit_unsafe_leave(jl_ptls_t ptls, int8_t old) JL_NOTSAFEPOINT;
JL_DLLEXPORT void JL_NORETURN jl_exit_unsafe_park(void) JL_NOTSAFEPOINT;

#ifdef __cplusplus
}

#include <mutex>
#include <shared_mutex>
#include <condition_variable>

// n.b. we should add mutex_lock_safe aliases, which assert !jl_gcunsaferegion instead of enter/leave
#ifdef __clang_safetyanalysis__
#define JL_TSA_ANNOTATE_SCOPED_LOCK(Template, Name, Mutex) \
    template JL_NOTSAFEPOINT_ENTER Template<Mutex>::Name(Mutex&); \
    template JL_NOTSAFEPOINT_LEAVE Template<Mutex>::~Name()
#define JL_TSA_ANNOTATE_LOCK(Template, Name, Mutex) \
    JL_TSA_ANNOTATE_SCOPED_LOCK(Template, Name, Mutex); \
    template JL_NOTSAFEPOINT_ENTER void Template<Mutex>::lock(); \
    template JL_NOTSAFEPOINT_LEAVE void Template<Mutex>::unlock()

// The qualified destructor name (e.g. std::lock_guard<std::mutex>::~lock_guard)
// draws a pedantic -Wdtor-name because the name after `::~` is not visible at
// this scope; that is expected for these explicit instantiations, so silence it.
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdtor-name"
#ifdef _LIBCPP_SCOPED_LOCKABLE
// libc++ marks lock_guard scoped_lockable, so its destructor already releases
// everything the constructor acquired, jl_notsafepoint included.
template JL_NOTSAFEPOINT_ENTER std::lock_guard<std::mutex>::lock_guard(std::mutex&);
#else
JL_TSA_ANNOTATE_SCOPED_LOCK(std::lock_guard, lock_guard, std::mutex);
#endif
JL_TSA_ANNOTATE_LOCK(std::unique_lock, unique_lock, std::mutex);
JL_TSA_ANNOTATE_LOCK(std::unique_lock, unique_lock, std::shared_mutex);
JL_TSA_ANNOTATE_LOCK(std::shared_lock, shared_lock, std::shared_mutex);
#pragma clang diagnostic pop

#undef JL_TSA_ANNOTATE_SCOPED_LOCK
#undef JL_TSA_ANNOTATE_LOCK
#endif

// simple C++ shim around a gc-safe region: the thread is gc-safe from construction to
// destruction, unless the region is moved into a jl_unique_gcsafe_lock, which then ends it
class jl_gcsafe_region {
    jl_ptls_t ptls; // null once moved from
    int8_t gc_state;
public:
    jl_gcsafe_region() JL_CANSAFEPOINT_LEAVE
    {
        ptls = jl_current_task->ptls;
        gc_state = jl_gc_safe_enter(ptls); // contains jl_gc_safepoint after enter
    }
    jl_gcsafe_region(jl_gcsafe_region &&other) JL_NOTSAFEPOINT
        : ptls(other.ptls), gc_state(other.gc_state)
    {
        other.ptls = nullptr;
    }
    jl_gcsafe_region(const jl_gcsafe_region &) = delete;
    jl_gcsafe_region &operator=(jl_gcsafe_region &&) = delete;
    jl_gcsafe_region &operator=(const jl_gcsafe_region &) = delete;
    ~jl_gcsafe_region() JL_CANSAFEPOINT_ENTER
    {
        if (ptls)
            jl_gc_safe_leave(ptls, gc_state); // contains jl_gc_safepoint after leave
    }
};

// simple C++ shim around a std::unique_lock + gc-safe + disabled finalizers region
// since we nearly always want that combination together
class jl_unique_gcsafe_lock {
    jl_gcsafe_region gcsafe;
public:
    std::unique_lock<std::mutex> native;
    explicit jl_unique_gcsafe_lock(std::mutex &native) JL_CANSAFEPOINT_LEAVE
        : jl_unique_gcsafe_lock(native, jl_gcsafe_region()) {}
    // takes over a gc-safe region the thread is already in
    jl_unique_gcsafe_lock(std::mutex &native, jl_gcsafe_region &&gcsafe) JL_NOTSAFEPOINT
        : gcsafe(std::move(gcsafe))
    {
        this->native = std::unique_lock<std::mutex>(native);
        jl_current_task->ptls->engine_nqueued++; // disables finalizers until inference is finished on this method graph
    }
    jl_unique_gcsafe_lock(jl_unique_gcsafe_lock &&native) = delete;
    jl_unique_gcsafe_lock(jl_unique_gcsafe_lock &native) = delete;
    ~jl_unique_gcsafe_lock() JL_CANSAFEPOINT_ENTER
    {
        native.unlock();
        jl_current_task->ptls->engine_nqueued--; // enable finalizers (but don't run them until the next gc)
    } // ~gcsafe then leaves the gc-safe region
};

// A GC-safe region that uses LLVM or codegen state, which exit() destroys: exit waits for other
// threads to leave such regions or to park in them, and a thread that enters one later parks for
// good. Construct it while GC-safe.
class jl_exit_unsafe_region {
    jl_ptls_t ptls;
    int8_t old;
public:
    jl_exit_unsafe_region() JL_NOTSAFEPOINT : ptls(jl_current_task->ptls)
    {
        old = jl_exit_unsafe_enter(ptls);
        if (old < 0)
            jl_exit_unsafe_park();
    }
    // `lock` is released if this thread parks (not analyzed, as it never returns then)
    explicit jl_exit_unsafe_region(std::unique_lock<std::mutex> &lock) JL_NOTSAFEPOINT JL_NO_SAFEPOINT_ANALYSIS : ptls(jl_current_task->ptls)
    {
        old = jl_exit_unsafe_enter(ptls);
        if (old < 0) {
            lock.unlock();
            jl_exit_unsafe_park();
        }
    }
    jl_exit_unsafe_region(const jl_exit_unsafe_region &) = delete;
    jl_exit_unsafe_region &operator=(const jl_exit_unsafe_region &) = delete;
    ~jl_exit_unsafe_region() JL_NOTSAFEPOINT
    {
        jl_exit_unsafe_leave(ptls, old);
    }
    // Wait for another thread, which exit may park meanwhile, as if outside a region.
    static void wait(std::unique_lock<std::mutex> &lock, std::condition_variable &cond) JL_NOTSAFEPOINT JL_NO_SAFEPOINT_ANALYSIS
    {
        jl_ptls_t ptls = jl_current_task->ptls;
        int8_t old = jl_atomic_load_relaxed(&ptls->exit_unsafe);
        jl_exit_unsafe_leave(ptls, 0);
        cond.wait(lock);
        if (old && jl_exit_unsafe_enter(ptls) < 0) {
            lock.unlock();
            jl_exit_unsafe_park();
        }
    }
};

#endif

#endif
