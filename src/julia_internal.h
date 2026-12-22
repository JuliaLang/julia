// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef JL_INTERNAL_H
#define JL_INTERNAL_H

#include "julia.h"
#include "dtypes.h"
#include "options.h"
#include "julia_assert.h"
#include "julia_locks.h"
#include "julia_threads.h"
#include "support/utils.h"
#include "support/hashing.h"
#include "support/ptrhash.h"
#include "support/strtod.h"
#include "gc-alloc-profiler.h"
#include "support/rle.h"
#include <ctype.h>
#include <stdint.h>
#include <uv.h>
#include <llvm-c/Types.h>
#include <llvm-c/Orc.h>
#include <llvm-version.h>

#define STR(x) #x
#define XSTR(x) STR(x)

#if !defined(_WIN32)
#include <unistd.h>
#else
#define sleep(x) Sleep(1000*x)
#endif
#if defined(_CPU_ARM_)
#include <sys/time.h>
#endif

// Windows exports are selected by the linker; Clang's hidden visibility would
// exclude these symbols even when they match the export map.
#ifndef _OS_WINDOWS_
// pragma visibility is more useful than -fvisibility
#pragma GCC visibility push(hidden)
#endif

#ifdef __cplusplus
extern "C" {
#endif
#if defined(_OS_LINUX_) || defined(_OS_DARWIN_)
JL_DLLEXPORT int jl_ptr_demangle_available(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT uintptr_t jl_ptr_demangle(uintptr_t p) JL_NOTSAFEPOINT;
#endif
#ifdef _COMPILER_ASAN_ENABLED_
#if defined(__GLIBC__) && defined(_CPU_X86_64_)
#define JB_RSP 6
static inline uintptr_t jmpbuf_sp(jl_jmp_buf *buf)
{
    return jl_ptr_demangle((uintptr_t)(*buf)[0].__jmpbuf[JB_RSP]);
}
#elif defined(_OS_DARWIN_) && (defined(_CPU_AARCH64_) || defined(_CPU_X86_64_))
static inline uintptr_t jmpbuf_sp(jl_jmp_buf *buf)
{
    // See the Darwin setjmp layouts in stackwalk.c.
#ifdef _CPU_AARCH64_
    return jl_ptr_demangle(((uintptr_t*)buf)[12]);
#else
    return jl_ptr_demangle(((uintptr_t*)buf)[2]);
#endif
}
#else
#error Need to implement jmpbuf_sp for this architecture
#endif
JL_DLLIMPORT void __sanitizer_start_switch_fiber(void**, const void*, size_t);
JL_DLLIMPORT void __sanitizer_finish_switch_fiber(void*, const void**, size_t*);
JL_DLLIMPORT void __asan_unpoison_stack_memory(uintptr_t addr, size_t size);
static inline void asan_unpoison_task_stack(jl_task_t *ct, jl_jmp_buf *buf)
{
    if (!ct)
        return;
    /* Unpoison everything from the base of the stack allocation to the address
       that we're resetting to. The idea is to remove the poison from the frames
       that we're skipping over, since they won't be unwound. */
    uintptr_t bottom;
    uintptr_t stacktop;
    if (ct->ctx.copy_stack) {
        stacktop = (uintptr_t)ct->ptls->stackbase;
        bottom = stacktop - ct->ptls->stacksize;
    }
    else {
        bottom = (uintptr_t)ct->ctx.stkbuf;
        stacktop = bottom + ct->ctx.bufsz;
    }
    uintptr_t top = stacktop;
    if (jl_ptr_demangle_available()) {
        top = jmpbuf_sp(buf);
        if (top < bottom || top > stacktop)
            top = stacktop;
    }
    __asan_unpoison_stack_memory(bottom, top - bottom);
}
static inline void asan_unpoison_stack_memory(uintptr_t addr, size_t size) {
    __asan_unpoison_stack_memory(addr, size);
}
#else
static inline void asan_unpoison_task_stack(jl_task_t *ct, jl_jmp_buf *buf) JL_NOTSAFEPOINT {}
static inline void asan_unpoison_stack_memory(uintptr_t addr, size_t size) JL_NOTSAFEPOINT {}
#endif
#ifdef _COMPILER_MSAN_ENABLED_
JL_DLLIMPORT void __msan_unpoison(const volatile void *a, size_t size) JL_NOTSAFEPOINT;
JL_DLLIMPORT void __msan_allocated_memory(const volatile void *a, size_t size) JL_NOTSAFEPOINT;
JL_DLLIMPORT void __msan_unpoison_string(const volatile char *a) JL_NOTSAFEPOINT;
static inline void msan_allocated_memory(const volatile void *a, size_t size) JL_NOTSAFEPOINT {
    __msan_allocated_memory(a, size);
}
static inline void msan_unpoison(const volatile void *a, size_t size) JL_NOTSAFEPOINT {
    __msan_unpoison(a, size);
}
static inline void msan_unpoison_string(const volatile char *a) JL_NOTSAFEPOINT {
    __msan_unpoison_string(a);
}
#else
static inline void msan_unpoison(const volatile void *a, size_t size) JL_NOTSAFEPOINT {}
static inline void msan_allocated_memory(const volatile void *a, size_t size) JL_NOTSAFEPOINT {}
static inline void msan_unpoison_string(const volatile char *a) JL_NOTSAFEPOINT {}
#endif

#ifndef _OS_WINDOWS_
    #if defined(_CPU_ARM_) || defined(_CPU_PPC_) || defined(_CPU_WASM_)
        #define MAX_ALIGN 8
    #elif defined(_CPU_AARCH64_) || defined(_CPU_RISCV64_) || defined(_CPU_X86_64_) || defined(_CPU_X86_) || defined(_CPU_PPC64_)
    // int128 is 16 bytes aligned on aarch64, riscv, x86 and ppc64
        #define MAX_ALIGN 16
    #elif defined(_P64)
    // Generically we assume MAX_ALIGN is sizeof(void*)
        #define MAX_ALIGN 8
    #else
        #define MAX_ALIGN 4
    #endif
#else
        #define MAX_ALIGN 16
#endif

#ifndef alignof
#  ifndef __cplusplus
#    ifdef __GNUC__
#      define alignof _Alignof
#    else
#      define alignof(...) 1
#    endif
#  endif
#endif

#if defined(__GLIBC__) && defined(JULIA_HAS_IFUNC_SUPPORT)
// Make sure both the compiler and the glibc supports it.
// Only enable this on known working glibc versions.
#  if (defined(_CPU_X86_) || defined(_CPU_X86_64_)) && __GLIBC_PREREQ(2, 12)
#    define JL_USE_IFUNC 1
#  elif (defined(_CPU_ARM_) || defined(_CPU_AARCH64_)) && __GLIBC_PREREQ(2, 18)
// This is the oldest tested version that supports ifunc.
#    define JL_USE_IFUNC 1
#  endif
// TODO: PPC probably supports ifunc on some glibc versions too
#endif
// Make sure JL_USE_IFUNC is always defined to catch include errors.
#ifndef JL_USE_IFUNC
#  define JL_USE_IFUNC 0
#endif

#include "arch/cfi_noreturn.h"

#if defined(HAVE_SSP) && (defined(_OS_DARWIN_) || defined(_OS_FREEBSD_))
// This is provided by libSystem on Darwin and libc on FreeBSD, and imported
extern JL_DLLIMPORT uintptr_t __stack_chk_guard;
#elif defined(HAVE_SSP)
// Added by compiler runtime in final link - not DLLIMPORT
extern uintptr_t __stack_chk_guard;
#else
// The system doesn't have it - we define our own
extern JL_DLLEXPORT uintptr_t __stack_chk_guard;
#endif

#ifdef JL_NDEBUG
# if jl_has_builtin(__builtin_unreachable) || defined(_COMPILER_GCC_) || defined(_COMPILER_INTEL_)
#   define jl_unreachable() __builtin_unreachable()
# else
#   define jl_unreachable() ((void)jl_assume(0))
# endif
#else
# define jl_unreachable() assert(0 && "unreachable")
#endif

// If this is detected in a backtrace of segfault, it means the functions
// that use this value must be reworked into their async form with cb arg
// provided and with JL_UV_LOCK used around the calls
static uv_loop_t *const unused_uv_loop_arg = (uv_loop_t *)0xBAD10;

extern jl_mutex_t jl_uv_mutex;
extern _Atomic(int) jl_uv_n_waiters;
// Set when a thread finds the event loop idle before it sleeps. Cleared before the
// scheduler runs the loop, and by jl_iolock_end when it wakes the event loop thread.
// Protected by jl_uv_mutex.
extern int jl_uv_loop_unwatched;

// whether the current task holds `lock`
int jl_mutex_held(jl_mutex_t *lock) JL_NOTSAFEPOINT;

// Global data structures for accessing symbols and other globals
#include "jl_internal_data.inc"

#if defined(__clang_analyzer__)
#define XX(name, type) extern JL_HIDDEN type jl_##name JL_GLOBALLY_ROOTED;
JL_INTERNAL_DATA(XX)
#undef XX
#else
// Struct definition for internal data access
struct jl_internal_global {
#define XX(name, type) type name JL_GLOBALLY_ROOTED;
JL_INTERNAL_DATA(XX)
#undef XX
};

extern JL_HIDDEN struct jl_internal_global internal_global;

// Define accessor macros for internal data
#define jl_method_table (internal_global.method_table)
#endif

// Generated macros to access globals
void JL_UV_LOCK(void) JL_CANSAFEPOINT;
#define JL_UV_UNLOCK() JL_UNLOCK(&jl_uv_mutex)
extern _Atomic(unsigned) _threadedregion;
extern _Atomic(uint16_t) io_loop_tid;

JL_DLLEXPORT void jl_init_(jl_image_buf_t sysimage) JL_CANSAFEPOINT_ENTER;
JL_DLLEXPORT void jl_enter_threaded_region(void);
JL_DLLEXPORT void jl_exit_threaded_region(void) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_running_under_rr(int recheck) JL_NOTSAFEPOINT;
int jl_running_under_sanitizer(int recheck) JL_NOTSAFEPOINT;

//--------------------------------------------------
// timers
// Returns time in nanosec
JL_DLLEXPORT uint64_t jl_hrtime(void) JL_NOTSAFEPOINT;

JL_DLLEXPORT double jl_get_profile_peek_duration(void);
JL_DLLEXPORT void jl_set_profile_peek_duration(double);

JL_DLLEXPORT void jl_init_profile_lock(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_lock_profile(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
JL_DLLEXPORT int jl_lock_profile_rd(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1);
JL_DLLEXPORT void jl_unlock_profile(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
JL_DLLEXPORT int jl_lock_profile_wr(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1);
JL_DLLEXPORT void jl_unlock_profile_wr(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;

arraylist_t *jl_get_all_tasks_arraylist(void) JL_NOTSAFEPOINT;
typedef struct {
    size_t bt_size;
    int tid;
} jl_record_backtrace_result_t;
JL_DLLEXPORT JL_DLLEXPORT size_t jl_try_record_thread_backtrace(jl_ptls_t ptls2, struct _jl_bt_element_t *bt_data,
                                                                size_t max_bt_size) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_record_backtrace_result_t jl_record_backtrace(jl_task_t *t, struct _jl_bt_element_t *bt_data,
                                                              size_t max_bt_size, int all_tasks_profiler) JL_NOTSAFEPOINT;
extern volatile struct _jl_bt_element_t *profile_bt_data_prof;
extern volatile size_t profile_bt_size_max;
extern volatile size_t profile_bt_size_cur;
extern volatile int profile_running;
extern volatile int profile_all_tasks;
// Ensures that we can safely read the `live_tasks`field of every TLS when profiling.
// We want to avoid the case that a GC gets interleaved with `jl_profile_task` and shrinks
// the `live_tasks` array while we are reading it or frees tasks that are being profiled.
// Because of that, this lock must be held in `jl_profile_task` and `jl_gc_sweep_stack_pools_and_mtarraylist_buffers`.
extern uv_mutex_t live_tasks_lock;
// Ensures that we can safely write to `profile_bt_data_prof` and `profile_bt_size_cur`.
// We want to avoid the case that:
// - We start to profile a task very close to the profiling time window end.
// - The profiling time window ends and we start to read the profile data in a compute thread.
// - We write to the profile in a profiler thread while the compute thread is reading it.
// Locking discipline: `bt_data_prof_lock` must be held inside the scope of `live_tasks_lock`.
extern uv_mutex_t bt_data_prof_lock;
#define PROFILE_STATE_THREAD_NOT_SLEEPING (1)
#define PROFILE_STATE_THREAD_SLEEPING (2)
#define PROFILE_STATE_WALL_TIME_PROFILING (3)
void jl_profile_task(void) JL_NOTSAFEPOINT;
#if defined(_OS_WINDOWS_)
JL_DLLEXPORT void jl_set_profile_abort_ptr(_Atomic(int) *abort_ptr) JL_NOTSAFEPOINT;
void jl_profile_prefault_tls(void) JL_NOTSAFEPOINT;
#endif

// number of cycles since power-on
static inline uint64_t cycleclock(void) JL_NOTSAFEPOINT
{
#if defined(_CPU_X86_64_)
    // This is nopl 0(%rax, %rax, 1), but assembler are inconsistent about whether
    // they emit that as a 4 or 5 byte sequence and we need to be guaranteed to use
    // the 5 byte one.
#define NOP5_OVERRIDE_NOP ".byte 0x0f, 0x1f, 0x44, 0x00, 0x00\n\t"
    uint64_t low, high;
    // This instruction sequence is promised by rr to be patchable. rr can usually
    // also patch `rdtsc` in regular code, but without the preceding nop, there could
    // be an interfering branch into the middle of rr's patch region. Using this
    // sequence prevents a massive rr-induced slowdown if the compiler happens to emit
    // an unlucky pattern. See https://github.com/rr-debugger/rr/pull/3580.
    __asm__ volatile(NOP5_OVERRIDE_NOP "rdtsc" : "=a"(low), "=d"(high));
    return (high << 32) | low;
#elif defined(_CPU_X86_)
    int64_t ret;
    __asm__ volatile("rdtsc" : "=A"(ret));
    return ret;
#elif defined(_CPU_AARCH64_)
    // System timer of ARMv8 runs at a different frequency than the CPU's.
    // The frequency is fixed, typically in the range 1-50MHz.  It can be
    // read at CNTFRQ special register.  We assume the OS has set up
    // the virtual timer properly.
    int64_t virtual_timer_value;
    __asm__ volatile("mrs %0, cntvct_el0" : "=r"(virtual_timer_value));
    return virtual_timer_value;
#elif defined(_CPU_ARM_)
    // V6 is the earliest arch that has a standard cyclecount
#if (__ARM_ARCH >= 6)
    uint32_t pmccntr;
    uint32_t pmuseren;
    uint32_t pmcntenset;
    // Read the user mode perf monitor counter access permissions.
    asm volatile("mrc p15, 0, %0, c9, c14, 0" : "=r"(pmuseren));
    if (pmuseren & 1) {  // Allows reading perfmon counters for user mode code.
        asm volatile("mrc p15, 0, %0, c9, c12, 1" : "=r"(pmcntenset));
        if (pmcntenset & 0x80000000ul) {  // Is it counting?
            asm volatile("mrc p15, 0, %0, c9, c13, 0" : "=r"(pmccntr));
            // The counter is set up to count every 64th cycle
            return (int64_t)(pmccntr) * 64;  // Should optimize to << 6
        }
    }
#endif
    struct timeval tv;
    gettimeofday(&tv, NULL);
    return (int64_t)(tv.tv_sec) * 1000000 + tv.tv_usec;
#elif defined(_CPU_RISCV64_)
    // Linux may restrict user access to `cycle`. Use the fixed-frequency `time`
    // counter, which is also used by the vDSO and is readable from user mode.
    uint64_t ret;
    __asm__ volatile("rdtime %0" : "=r"(ret));
    return ret;
#elif defined(_CPU_PPC64_)
    // This returns a time-base, which is not always precisely a cycle-count.
    // https://reviews.llvm.org/D78084
    int64_t tb;
    asm volatile("mfspr %0, 268" : "=r" (tb));
    return tb;
#else
    #warning No cycleclock() definition for your platform
    // copy from https://github.com/google/benchmark/blob/v1.5.0/src/cycleclock.h
    return 0;
#endif
}

#include "timing.h"

JL_DLLEXPORT uint64_t jl_typeinf_timing_begin(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_typeinf_timing_end(uint64_t start, int is_recompile) JL_NOTSAFEPOINT;

// Global *atomic* integers controlling *process-wide* measurement of compilation time.
extern JL_DLLEXPORT _Atomic(uint8_t) jl_measure_compile_time_enabled;
extern JL_DLLEXPORT _Atomic(uint64_t) jl_cumulative_compile_time;
extern JL_DLLEXPORT _Atomic(uint64_t) jl_cumulative_recompile_time;

// Global *atomic* integer controlling *process-wide* task timing.
extern JL_DLLEXPORT _Atomic(uint8_t) jl_task_metrics_enabled;

#define jl_return_address() ((uintptr_t)__builtin_return_address(0))

STATIC_INLINE uint32_t jl_int32hash_fast(uint32_t a)
{
//    a = (a+0x7ed55d16) + (a<<12);
//    a = (a^0xc761c23c) ^ (a>>19);
//    a = (a+0x165667b1) + (a<<5);
//    a = (a+0xd3a2646c) ^ (a<<9);
//    a = (a+0xfd7046c5) + (a<<3);
//    a = (a^0xb55a4f09) ^ (a>>16);
    return a;  // identity hashing seems to work well enough here
}


static inline void memassign_safe(int hasptr, char *dst, const jl_value_t *src, size_t nb) JL_NOTSAFEPOINT
{
    assert(nb == jl_datatype_size(jl_typeof(src)));
    if (hasptr) {
        size_t nptr = nb / sizeof(void*);
        memmove_refs((_Atomic(void*)*)dst, (_Atomic(void*)*)src, nptr);
        nb -= nptr * sizeof(void*);
        if (__likely(nb == 0))
            return;
        src = (jl_value_t*)((char*)src + nptr * sizeof(void*));
        dst = dst + nptr * sizeof(void*);
    }
    else if (nb >= 16) {
        memcpy(dst, jl_assume_aligned(src, 16), nb);
        return;
    }
    memcpy(dst, jl_assume_aligned(src, sizeof(void*)), nb);
}

// -- GC -- //

#define GC_CLEAN  0 // freshly allocated
#define GC_MARKED 1 // reachable and young
#define GC_OLD    2 // if it is reachable it will be marked as old
// permanent and not yet in the `image_remset` (only with `GC_PERM`); it is the lower bit so
// that the write barrier can compare levels (see `jl_gc_wb_must_remember`)
#define GC_PERM_NOT_REMSET 4
// permanent (in an image or from `jl_gc_permobj`): never freed, nor traced except from the
// `image_remset`; `jl_object_in_image` tells which objects are in an image
#define GC_PERM 8

#define GC_OLD_MARKED (GC_OLD | GC_MARKED) // reachable and old
#define GC_PERM_BITS (GC_OLD_MARKED | GC_PERM | GC_PERM_NOT_REMSET) // a new permanent object

// data structures for runtime codegen
typedef struct _jl_abi_t {
    jl_value_t *sigt;
    jl_value_t *rt;
    int specsig; // bool
    // OpaqueClosure Methods override the first argument of their signature
    int is_opaque_closure;
} jl_abi_t;

// The compiler uses the specific integer values returned by jl_invoke_api
typedef enum {
    JL_INVOKE_ARGS        = 1,  // jl_fptr_args
    JL_INVOKE_CONST       = 2,  // jl_fptr_const
    JL_INVOKE_SPARAM      = 3,  // jl_fptr_sparam
    JL_INVOKE_INTERPRETED = 4,  // jl_fptr_interpret_call
    JL_INVOKE_SPECSIG     = 5,  // jfptr_* wrapper
} jl_invoke_api_t;

// The symbol prefix for invoke -> specsig wrappers
#define JL_SYM_INVOKE_SPECSIG     "jfptr_"
#define JL_SYM_INVOKE_IMG_SPECSIG "jsysw_"

// Symbol prefixes for specptr functions
#define JL_SYM_SPECPTR_ARGS    "japi1_"
#define JL_SYM_SPECPTR_CONST   "jconst_"
#define JL_SYM_SPECPTR_SPARAM  "japi3_"
#define JL_SYM_SPECPTR_SPECSIG "julia_"

#define JL_SYM_SPECPTR_IMG_ARGS    "jsys1_"
#define JL_SYM_SPECPTR_IMG_SPARAM  "jsys3_"
#define JL_SYM_SPECPTR_IMG_SPECSIG "jlsys_"

// Other defined symbols
#define JL_SYM_CFUNCTION "jlcapi_"

// Symbol prefixes for pre-linking specptr function prototypes
#define JL_SYM_PROTO_ARGS    "j1_"
#define JL_SYM_PROTO_SPECSIG "j_"

// Symbol prefix for the GOT entry for a CodeInstance PLT
#define JL_SYM_JLPLT_GOT "jlpkg_got_"
// Symbol prefix for the PLT thunk for a CodeInstance
#define JL_SYM_JLPLT "jlpkg_"

typedef enum {
    JL_SYMBOL_INVOKE_DEF,
    JL_SYMBOL_INVOKE_IMG,
    JL_SYMBOL_SPECPTR_DEF,
    JL_SYMBOL_SPECPTR_PROTO,
    JL_SYMBOL_SPECPTR_IMG,
} jl_symbol_prefix_t;

static inline jl_invoke_api_t jl_callptr_invoke_api(jl_callptr_t ptr) JL_NOTSAFEPOINT
{
    if (ptr == jl_fptr_args_addr)
        return JL_INVOKE_ARGS;
    else if (ptr == jl_fptr_const_return_addr)
        return JL_INVOKE_CONST;
    else if (ptr == jl_fptr_sparam_addr)
        return JL_INVOKE_SPARAM;
    else if (ptr == jl_fptr_interpret_call_addr)
        return JL_INVOKE_INTERPRETED;
    return JL_INVOKE_SPECSIG;
}

static inline jl_callptr_t jl_invoke_api_callptr(jl_invoke_api_t type) JL_NOTSAFEPOINT
{
    switch (type) {
    case JL_INVOKE_ARGS: return jl_fptr_args_addr;
    case JL_INVOKE_CONST: return jl_fptr_const_return_addr;
    case JL_INVOKE_SPARAM: return jl_fptr_sparam_addr;
    case JL_INVOKE_INTERPRETED: return jl_fptr_interpret_call_addr;
    case JL_INVOKE_SPECSIG: return NULL;
    default: jl_unreachable();
    }
}

// useful constants
extern JL_DLLEXPORT _Atomic(size_t) jl_world_counter;

// === world age segments ===
//
// A package image is compiled in a process whose history is not part of the
// history of the process that loads it. World ages are therefore only partially
// ordered: a world is a packed (segment, index) pair with the segment id in the
// high bits. A segment is a run of consecutive worlds, and the segments form a
// directed acyclic graph. With a single segment, segment 0, worlds are just
// consecutive integers.
//
// A segment's parents are fixed when it is created, and all of their worlds are
// part of its history. (Normally the parents are complete by then. Any world
// that is added to one later becomes part of that history as well.) This gives
// the central predicate, jl_world_reaches: code running at world (sb, ib) can
// see what happened at world (sa, ia)
//
//    iff  sa == sb ? ia <= ib : sa is an ancestor of sb
//
// We write this a <= b below. The ancestors of a segment are stored in an
// immutable bitset, so readers need no locks. Segment ids are assigned in order
// of creation, so ancestors have smaller ids. Segments that are not materialized,
// i.e. have no such bitset, are ordered by their ids alone. This is the case for
// most of the boot prefix (see jl_world_seg_kind) and for the reserved last
// segment, which contains sentinels such as ~(size_t)0.
//
// The spine is the chain of segments that the world counter has traversed.
// Loading a package image adds a side branch: a segment for the image's
// definitions, whose parents are the boot prefix and the image's dependencies
// but not the spine. The spine then continues in a new segment that merges the
// branch. Definitions made in the session are therefore invisible from an
// image's own worlds, which is what gives a world token (Core.WorldToken) the
// same meaning in every process. An image that contains tokens keeps one
// segment per run of its precompilation history, and any other image has a
// single segment with all of its definitions at index 1.
//
// Two kinds of objects carry a [min_world, max_world] pair, and the upper bound
// means something different for each:
//
//  - Definitions (method table entries, binding partitions, `using` records)
//    exist from the event `min_world` until the event `max_world + 1`. They are
//    visible at w iff  min_world <= w  and not  max_world + 1 <= w. A world on a
//    branch that never saw the deletion still sees the definition.
//    See jl_world_in_lifetime.
//
//  - Derived results (CodeInstances, method cache entries, inference's world
//    ranges) are facts about a set of definitions. They hold at w iff
//    min_world <= w <= max_world, where ~(size_t)0 is above every world. If
//    max_world is an actual world, then branches that do not lead up to it are
//    not covered, because their definitions were never considered. See
//    jl_world_in_range.
//
// The two agree as long as all worlds involved are on the spine. A result with
// max_world == ~(size_t)0 also covers branches that do not exist yet. Backedges
// make sure of that: any event that affects the result, including the loading of
// an image, caps it at the last world before that event.
//
// Merging is not symmetric. A segment and its first parent, that segment's first
// parent, and so on, make up its trunk. The other parents are side branches, and
// everything in them counts as happening at the merge point: after everything
// already on the trunk, and before everything that follows. This gives each
// world a total order on the history that it can see
// (jl_world_ordered_before). Worlds on different branches have no maximum under
// <=, so combining lower bounds takes an observer and uses that order
// (jl_world_join), and combining upper bounds takes one as well (jl_world_meet).
//
// Two worlds on the same trunk, and so any two worlds on the spine, compare
// exactly as integers.

// The segment id takes 16 bits on every platform, since a single image can take
// up several segments. This leaves only 16 bits for the index on 32-bit
// platforms. When a segment runs out of indices, the spine continues in a new
// one (see jl_world_next_locked).
#define JL_WORLD_IDX_BITS (8 * sizeof(size_t) - 16)
#define JL_WORLD_IDX_MASK ((~(size_t)0) >> 16)
// The number of segments that can be created. The last segment id is reserved
// for sentinel worlds (~(size_t)0 and values near it).
#define JL_WORLD_MAX_SEGMENTS ((size_t)0xffff)
#define JL_WORLD_PACK(seg, idx) ((((size_t)(seg)) << JL_WORLD_IDX_BITS) | (size_t)(idx))

STATIC_INLINE size_t jl_world_seg(size_t world) JL_NOTSAFEPOINT
{
    return world >> JL_WORLD_IDX_BITS;
}
STATIC_INLINE size_t jl_world_idx(size_t world) JL_NOTSAFEPOINT
{
    return world & JL_WORLD_IDX_MASK;
}

// Segment kinds. The spine starts with the boot prefix: the worlds that the
// system image was built at, which are the same in every process that loads it.
// Its segments are BOOT segments. Normally each of them just continues the
// previous one, and they are not materialized. RUN segments make up the rest of
// the spine. IMAGE segments hold the worlds of a package image and are
// identified by (image id, run ordinal), which is the same in every process
// that loads the image. If a system image is saved after loading package images,
// their segments are among those that it restores. OTHER segments have no such
// identity, so package images cannot refer to them.
enum jl_world_seg_kind {
    JL_WORLD_SEG_BOOT = 0,
    JL_WORLD_SEG_RUN = 1,
    JL_WORLD_SEG_IMAGE = 2,
    JL_WORLD_SEG_OTHER = 3,
};

typedef struct _jl_world_segment_t {
    uint32_t id;
    uint32_t anc_nbits;         // number of valid bits in anc_row (== id)
    _Atomic(size_t) end_idx;    // index of the last world once closed; JL_WORLD_IDX_MASK while open
    _Atomic(size_t) spine_merge; // first world of the spine run that merged this side branch; 0 if none
    uint8_t kind;               // enum jl_world_seg_kind
    uint8_t keeps_history;      // IMAGE: the image contains world tokens, so its objects keep their own worlds
    uint32_t run;               // RUN: spine run ordinal; IMAGE: run ordinal within the image
    uint64_t image_id;          // IMAGE: build id of the image; 0 otherwise
    size_t image_final;         // IMAGE: last world of the image's last run
    struct _jl_world_segment_t *image_next; // IMAGE: next segment in the same hash bucket
    uint32_t nparents;
    size_t *parents;            // parent worlds; parents[0] continues the trunk
#ifdef __cplusplus
    uint64_t anc_row[1];        // ancestor segment bitset, immutable after publication
#else
    uint64_t anc_row[];         // ancestor segment bitset, immutable after publication
#endif
} jl_world_segment_t;

JL_DLLEXPORT int jl_world_seg_reaches(size_t sa, size_t sb) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_new_segment(size_t *parent_worlds, size_t nparents) JL_CANSAFEPOINT;
JL_DLLEXPORT size_t jl_world_advance_into_segment(size_t *extra_parent_worlds, size_t nextra) JL_CANSAFEPOINT;
JL_DLLEXPORT size_t jl_world_next_locked(void) JL_CANSAFEPOINT;
void jl_world_restore_boot_segment(const jl_world_segment_t *saved) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_world_init_runs(void) JL_CANSAFEPOINT;
JL_DLLEXPORT size_t jl_world_new_image_run(uint64_t image_id, uint32_t run, size_t end_idx, size_t *parent_worlds, size_t nparents) JL_CANSAFEPOINT;
JL_DLLEXPORT size_t jl_world_image_run(uint64_t image_id, uint32_t run) JL_NOTSAFEPOINT;
void jl_world_finish_image(uint64_t image_id, uint32_t nruns, size_t final_world, int keeps_history) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_image_final(size_t w) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_world_image_keeps_history(size_t w) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_generator_age(size_t primary_world, size_t world) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_world_in_session(size_t w) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_world_segment_t *jl_world_get_segment(size_t seg) JL_NOTSAFEPOINT;
JL_DLLEXPORT uint32_t jl_world_nsegments(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_world_on_spine(size_t w) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_branch_end(size_t w) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_cap_before(size_t event, size_t observer) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_spine_before(size_t event) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_join(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT;
JL_DLLEXPORT size_t jl_world_meet(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_world_ordered_before(size_t a, size_t b, size_t observer) JL_NOTSAFEPOINT;

// mirror of Core.WorldToken
typedef struct {
    size_t world;
} jl_worldtoken_t;

// a <= b: is the state of the world as of `a` part of the history of `b`?
STATIC_INLINE int jl_world_reaches(size_t a, size_t b) JL_NOTSAFEPOINT
{
    if (jl_world_seg(a) == jl_world_seg(b))
        return a <= b;
    return jl_world_seg_reaches(jl_world_seg(a), jl_world_seg(b));
}

// The world to run at when asked for `world`: worlds that do not exist yet
// stand for the latest one.
STATIC_INLINE size_t jl_world_clamp(size_t world) JL_NOTSAFEPOINT
{
    size_t latest = jl_atomic_load_acquire(&jl_world_counter);
    return jl_world_reaches(latest, world) ? latest : world;
}

// Is a definition with these bounds visible at `world`? It was created at
// `min_world` and, unless `max_world` is ~(size_t)0, deleted or replaced at
// `max_world + 1`.
STATIC_INLINE int jl_world_in_lifetime(size_t world, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    return jl_world_reaches(min_world, world) &&
        (max_world == ~(size_t)0 || !jl_world_reaches(max_world + 1, world));
}

// Does a derived result with these bounds hold at `world`?
STATIC_INLINE int jl_world_in_range(size_t world, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    return jl_world_reaches(min_world, world) &&
        (max_world == ~(size_t)0 || jl_world_reaches(world, max_world));
}

// Does a derived result with bounds [min_world, max_world] hold at every world
// in the range [query_min, query_max]?
STATIC_INLINE int jl_world_range_in_range(size_t query_min, size_t query_max, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    return jl_world_reaches(min_world, query_min) &&
        (max_world == ~(size_t)0 || jl_world_reaches(query_max, max_world));
}

typedef void (*tracer_cb)(jl_value_t *tracee);
extern tracer_cb jl_newmeth_tracer;
void jl_call_tracer(tracer_cb callback, jl_value_t *tracee) JL_CANSAFEPOINT;
void print_func_loc(JL_STREAM *s, jl_method_t *m) JL_CANSAFEPOINT;
extern jl_array_t *_jl_debug_method_invalidation JL_GLOBALLY_ROOTED;

extern JL_DLLEXPORT size_t jl_page_size;
extern JL_DLLEXPORT size_t jl_hugepage_size;
extern JL_DLLEXPORT jl_value_t *jl_typeinf_func JL_GLOBALLY_ROOTED;
extern JL_DLLEXPORT jl_value_t *jl_write_compiler_output_func JL_GLOBALLY_ROOTED;
void jl_set_compiler_output_pending(int pending) JL_NOTSAFEPOINT;
extern JL_DLLEXPORT size_t jl_typeinf_world;
extern JL_DLLEXPORT jl_value_t *jl_libdl_dlopen_func JL_GLOBALLY_ROOTED;
extern _Atomic(jl_typemap_entry_t*) call_cache[N_CALL_CACHE] JL_GLOBALLY_ROOTED;

void free_stack(void *stkbuf, size_t bufsz) JL_NOTSAFEPOINT;

JL_DLLEXPORT extern _Atomic(int) jl_lineno;
JL_DLLEXPORT extern _Atomic(const char *) jl_filename;

jl_value_t *jl_gc_small_alloc_noinline(jl_ptls_t ptls, int offset,
                                   int osize) JL_CANSAFEPOINT;
jl_value_t *jl_gc_big_alloc_noinline(jl_ptls_t ptls, size_t allocsz) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_gc_classify_pools(size_t sz, int *osize) JL_NOTSAFEPOINT;
extern arraylist_t image_remset;
extern jl_mutex_t image_remset_lock;

// pools are 16376 bytes large (GC_POOL_SZ - GC_PAGE_OFFSET)
static const int jl_gc_sizeclasses[] = {
#ifdef _P64
    8,
#elif MAX_ALIGN > 4
    // ARM and PowerPC have max alignment larger than pointer,
    // make sure allocation of size 8 has that alignment.
    4, 8,
#else
    4, 8, 12,
#endif

    // 16 pools at 8-byte spacing
    // the 8-byte aligned pools are only used for Strings
    16, 24, 32, 40, 48, 56, 64, 72, 80, 88, 96, 104, 112, 120, 128, 136,
    // 8 pools at 16-byte spacing
    144, 160, 176, 192, 208, 224, 240, 256,

    // the following tables are computed for maximum packing efficiency via the formula:
    // pg = GC_SMALL_PAGE ? 2^12 : 2^14
    // sz = (div.(pg-8, rng).÷16)*16; hcat(sz, (pg-8).÷sz, pg .- (pg-8).÷sz.*sz)'

#ifdef GC_SMALL_PAGE
    // rng = 15:-1:2 (14 pools)
    272, 288, 304, 336, 368, 400, 448, 496, 576, 672, 816, 1008, 1360, 2032
//  15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, /pool
//  16, 64, 144, 64, 48, 96, 64, 128, 64, 64, 16, 64, 16, 32, bytes lost
#else
    // rng = 60:-4:32 (8 pools)
    272, 288, 304, 336, 368, 400, 448, 496,
//  60, 56, 53, 48, 44, 40, 36, 33, /pool
//  64, 256, 272, 256, 192, 384, 256,  16, bytes lost

    // rng = 30:-2:16 (8 pools)
    544, 576, 624, 672, 736, 816, 896, 1008,
//  30, 28, 26, 24, 22, 20, 18, 16, /pool
//  64, 256, 160, 256, 192,  64, 256, 256, bytes lost

    // rng = 15:-1:8 (8 pools)
    1088, 1168, 1248, 1360, 1488, 1632, 1808, 2032
//   15, 14, 13, 12, 11, 10, 9, 8, /pool
//   64, 32, 160, 64, 16, 64, 112,  128, bytes lost
#endif
};
#ifdef GC_SMALL_PAGE
#ifdef _P64
#  define JL_GC_N_POOLS 39
#elif MAX_ALIGN > 4
#  define JL_GC_N_POOLS 40
#else
#  define JL_GC_N_POOLS 41
#endif
#else
#ifdef _P64
#  define JL_GC_N_POOLS 49
#elif MAX_ALIGN > 4
#  define JL_GC_N_POOLS 50
#else
#  define JL_GC_N_POOLS 51
#endif
#endif
static_assert(sizeof(jl_gc_sizeclasses) / sizeof(jl_gc_sizeclasses[0]) == JL_GC_N_POOLS, "");

STATIC_INLINE int jl_gc_alignment(size_t sz) JL_NOTSAFEPOINT
{
    if (sz == 0)
        return sizeof(void*);
#ifdef _P64
    (void)sz;
    return 16;
#elif MAX_ALIGN > 4
    return sz <= 4 ? 8 : 16;
#else
    // szclass 8
    if (sz <= 4)
        return 8;
    // szclass 12
    if (sz <= 8)
        return 4;
    // szclass 16+
    return 16;
#endif
}
JL_DLLEXPORT int jl_alignment(size_t sz) JL_NOTSAFEPOINT;

// the following table is computed as:
// [searchsortedfirst(jl_gc_sizeclasses, i) - 1 for i = 0:16:jl_gc_sizeclasses[end]]
static const uint8_t szclass_table[] =
#ifdef GC_SMALL_PAGE
    {0,1,3,5,7,9,11,13,15,17,18,19,20,21,22,23,24,25,26,27,28,28,29,29,30,30,31,31,31,32,32,32,33,33,33,33,33,34,34,34,34,34,34,35,35,35,35,35,35,35,35,35,36,36,36,36,36,36,36,36,36,36,36,36,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,37,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38,38};
#else
    {0,1,3,5,7,9,11,13,15,17,18,19,20,21,22,23,24,25,26,27,28,28,29,29,30,30,31,31,31,32,32,32,33,33,33,34,34,35,35,35,36,36,36,37,37,37,37,38,38,38,38,38,39,39,39,39,39,40,40,40,40,40,40,40,41,41,41,41,41,42,42,42,42,42,43,43,43,43,43,44,44,44,44,44,44,44,45,45,45,45,45,45,45,45,46,46,46,46,46,46,46,46,46,47,47,47,47,47,47,47,47,47,47,47,48,48,48,48,48,48,48,48,48,48,48,48,48,48};
#endif
static_assert(sizeof(szclass_table) == 128, "");

STATIC_INLINE uint8_t JL_CONST_FUNC jl_gc_szclass(unsigned sz) JL_NOTSAFEPOINT
{
    assert(sz <= 2032);
#ifdef _P64
    if (sz <= 8)
        return 0;
    const int N = 0;
#elif MAX_ALIGN > 4
    if (sz <= 8)
        return (sz >= 4 ? 1 : 0);
    const int N = 1;
#else
    if (sz <= 12)
        return (sz >= 8 ? 2 : (sz >= 4 ? 1 : 0));
    const int N = 2;
#endif
    uint8_t klass = szclass_table[(sz + 15) / 16];
    return klass + N;
}

STATIC_INLINE uint8_t JL_CONST_FUNC jl_gc_szclass_align8(unsigned sz) JL_NOTSAFEPOINT
{
    if (sz >= 16 && sz <= 152) {
#ifdef _P64
        const int N = 0;
#elif MAX_ALIGN > 4
        const int N = 1;
#else
        const int N = 2;
#endif
        return (sz + 7)/8 - 1 + N;
    }
    return jl_gc_szclass(sz);
}

#define JL_SMALL_BYTE_ALIGNMENT 16
// JL_HEAP_ALIGNMENT is the maximum alignment that the GC can provide
#define JL_HEAP_ALIGNMENT JL_SMALL_BYTE_ALIGNMENT
#define GC_MAX_SZCLASS (2032-sizeof(void*))
static_assert(ARRAY_CACHE_ALIGN_THRESHOLD > GC_MAX_SZCLASS, "");

// A GenericMemory whose data fits a GC pool together with its header is allocated as a single
// object, with the data at this offset. Larger ones get their data from
// `jl_gc_malloc_genericmemory_data`.
#define JL_GENERICMEMORY_INLINE_DATA_OFFSET LLT_ALIGN(sizeof(jl_genericmemory_t), JL_SMALL_BYTE_ALIGNMENT)
STATIC_INLINE int jl_genericmemory_data_inline(size_t nbytes) JL_NOTSAFEPOINT
{
    return nbytes <= GC_MAX_SZCLASS - JL_GENERICMEMORY_INLINE_DATA_OFFSET;
}

/* Programming style note: When using jl_gc_alloc, do not JL_GC_PUSH it into a
 * gc frame, until it has been fully initialized. An uninitialized value in a
 * gc frame can crash upon encountering the first safepoint. By delaying use of
 * the JL_GC_PUSH macro until the value has been initialized, any accidental
 * safepoints will be caught by the GC analyzer.
 */
JL_DLLEXPORT jl_value_t *jl_gc_alloc(jl_ptls_t ptls, size_t sz, void *ty) JL_CANSAFEPOINT;
// Informs the collector that `v` (freshly allocated) requires weak
// processing when it dies - collector-side bookkeeping beyond freeing the
// memory, dispatched on the object's type (currently: unlinking a
// cancellation token source from its parents' child lists).
void jl_gc_set_needs_weak_processing(jl_ptls_t ptls, jl_value_t *v) JL_NOTSAFEPOINT;
// Declare that `v` may be *written* by the GC's weak-processing pass in the
// cycle in which it dies (e.g. a parent whose intrusive child list dead
// children splice themselves out of), so its memory must not be reclaimed
// before that pass has run.
void jl_gc_set_weak_processing_target(jl_ptls_t ptls, jl_value_t *v) JL_NOTSAFEPOINT;
// On GCC, only inline when sz is constant
#ifdef __GNUC__
#  define jl_gc_alloc(ptls, sz, ty)  \
    (__builtin_constant_p(sz) ?      \
     jl_gc_alloc_(ptls, sz, ty) :    \
     (jl_gc_alloc)(ptls, sz, ty))
#else
#  define jl_gc_alloc(ptls, sz, ty) jl_gc_alloc_(ptls, sz, ty)
#endif

// jl_buff_tag must be an actual pointer here, so it cannot be confused for an actual type reference.
// defined as uint64_t[3] so that we can get the right alignment of this and a "type tag" on it
const extern uint64_t _jl_buff_tag[3];
#define jl_buff_tag ((uintptr_t)LLT_ALIGN((uintptr_t)&_jl_buff_tag[1],16))
JL_DLLEXPORT uintptr_t jl_get_buff_tag(void) JL_NOTSAFEPOINT;

// A GC-allocated buffer, tracked by the static analyzer
typedef struct JL_GC_TRACKED_TYPE _jl_gc_tracked_buffer_t jl_gc_tracked_buffer_t;
STATIC_INLINE jl_gc_tracked_buffer_t *jl_gc_alloc_buf(jl_ptls_t ptls, size_t sz) JL_CANSAFEPOINT
{
    return (jl_gc_tracked_buffer_t*)jl_gc_alloc(ptls, sz, (void*)jl_buff_tag);
}

jl_value_t *jl_permbox8(jl_datatype_t *t, uintptr_t tag, uint8_t x) JL_NOTSAFEPOINT;
jl_value_t *jl_permbox32(jl_datatype_t *t, uintptr_t tag, uint32_t x) JL_NOTSAFEPOINT;
jl_svec_t *jl_perm_symsvec(size_t n, ...);

// this sizeof(__VA_ARGS__) trick can't be computed until C11, but that only matters to Clang in some situations
#if !defined(__clang_analyzer__) && !(defined(_COMPILER_ASAN_ENABLED_) || defined(_COMPILER_TSAN_ENABLED_))
#ifdef _COMPILER_GCC_
#define jl_perm_symsvec(n, ...) \
    (jl_perm_symsvec)(__extension__({                                         \
            static_assert(                                                    \
                n == sizeof((char *[]){ __VA_ARGS__ })/sizeof(char *),        \
                "Number of passed arguments does not match expected number"); \
            n;                                                                \
        }), __VA_ARGS__)
#ifdef jl_svec
#undef jl_svec
#define jl_svec(n, ...) \
    (ijl_svec)(__extension__({                                                \
            static_assert(                                                    \
                n == sizeof((void *[]){ __VA_ARGS__ })/sizeof(void *),        \
                "Number of passed arguments does not match expected number"); \
            n;                                                                \
        }), __VA_ARGS__)
#else
#define jl_svec(n, ...) \
    (jl_svec)(__extension__({                                                 \
            static_assert(                                                    \
                n == sizeof((void *[]){ __VA_ARGS__ })/sizeof(void *),        \
                "Number of passed arguments does not match expected number"); \
            n;                                                                \
        }), __VA_ARGS__)
#endif
#endif
#endif

// flags stored in the low bits of a `mallocarrays` entry
#define GC_MALLOCD_ALIGNED 1 // allocated with `jl_malloc_aligned`
#define GC_MALLOCD_OFFSET  2 // data starts past the allocation, within its first page
#define GC_MALLOCD_FLAGS   (GC_MALLOCD_ALIGNED | GC_MALLOCD_OFFSET)
void jl_gc_track_malloced_genericmemory(jl_ptls_t ptls, jl_genericmemory_t *m, int flags) JL_NOTSAFEPOINT;
size_t jl_genericmemory_nbytes(jl_genericmemory_t *a) JL_NOTSAFEPOINT;
size_t memory_block_usable_size(void *mem, int isaligned) JL_NOTSAFEPOINT;
// Counted allocators behind `jl_malloc` and friends; with `usable` set they count the usable
// size of the block instead of the requested size.
void *jl_gc_counted_malloc_(size_t sz, int usable) JL_NOTSAFEPOINT;
void *jl_gc_counted_calloc_(size_t nm, size_t sz, int usable) JL_NOTSAFEPOINT;
void *jl_gc_counted_realloc_(void *p, size_t old, size_t sz, int usable) JL_NOTSAFEPOINT;
void jl_gc_count_allocd(size_t sz) JL_NOTSAFEPOINT;
void jl_gc_run_all_finalizers(jl_task_t *ct) JL_CANSAFEPOINT;
void jl_release_task_stack(jl_ptls_t ptls, jl_task_t *task);
void jl_gc_add_finalizer_(jl_ptls_t ptls, void *v, void *f) JL_NOTSAFEPOINT;

void jl_gc_debug_fprint_status(ios_t *s) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_gc_debug_fprint_critical_error(ios_t *s) JL_NOTSAFEPOINT;
void jl_print_gc_stats(JL_STREAM *s);
void jl_gc_reset_alloc_count(void) JL_NOTSAFEPOINT;
uint32_t jl_get_gs_ctr(void);
void jl_set_gs_ctr(uint32_t ctr);

#define JL_STATIC_SHOW_VERBOSITY_MINIMAL 0
#define JL_STATIC_SHOW_VERBOSITY_DEFAULT 1
#define JL_STATIC_SHOW_VERBOSITY_FULL 2

typedef struct _jl_static_show_config_t {
    uint8_t verbosity;
} jl_static_show_config_t;
size_t jl_static_show_func_sig_(JL_STREAM *s, jl_value_t *type, jl_static_show_config_t ctx) JL_NOTSAFEPOINT;

STATIC_INLINE jl_value_t *undefref_check(jl_datatype_t *dt, jl_value_t *v) JL_NOTSAFEPOINT
{
     if (dt->layout->first_ptr >= 0) {
        jl_value_t *nullp = ((jl_value_t**)v)[dt->layout->first_ptr];
        if (__unlikely(nullp == NULL))
            return NULL;
    }
    return v;
}

// -- helper types -- //

typedef struct {
    uint16_t propagate_inbounds:1;
    uint16_t has_fcall:1;
    uint16_t has_image_globalref:1;
    uint16_t nospecializeinfer:1;
    uint16_t isva:1;
    uint16_t nargsmatchesmethod:1;
    uint16_t inlining:2; // 0 = use heuristic; 1 = aggressive; 2 = none
    uint16_t constprop:2; // 0 = use heuristic; 1 = aggressive; 2 = none
    uint16_t has_ssaflags:1;
} jl_code_info_flags_bitfield_t;

typedef union {
    jl_code_info_flags_bitfield_t bits;
    uint16_t packed;
} jl_code_info_flags_t;

// -- functions -- //

// Also defined in typeinfer.jl - See documentation there.
#define SOURCE_MODE_NOT_REQUIRED            0x0
#define SOURCE_MODE_ABI                     0x1

// dispatch_status bits.
// - LATEST_WHICH: invoke of this mi's exact specTypes yields exactly this result.
// - LATEST_ONLY: dispatch of this mi's exact specTypes yields only this result);
//   the corresponding Method-level fact is the method's `interferences` set being empty.
// - NO_LOSERS: this method is not strictly morespecific than any method it
//   intersects (its strict out-neighborhood is empty, the opposite pole from an
//   empty interference set, which means it beats everything it intersects).
#define METHOD_SIG_LATEST_WHICH             0b0001
#define METHOD_SIG_LATEST_ONLY              0b0010
#define METHOD_SIG_NO_LOSERS                0b0100

void jl_init_engine(void) JL_NOTSAFEPOINT;
void jl_engine_sweep(jl_ptls_t *gc_all_tls_states) JL_NOTSAFEPOINT;
int jl_engine_hasreserved(jl_method_instance_t *m, jl_value_t *owner) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_engine_reserve(jl_method_instance_t *m, jl_value_t *owner) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_engine_fulfill(jl_code_instance_t *ci, jl_code_info_t *src) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_code_instance_t *jl_type_infer(jl_method_instance_t *li JL_PROPAGATES_ROOT, size_t world, uint8_t source_mode) JL_CANSAFEPOINT;
JL_DLLEXPORT int8_t jl_get_type_infer_preserve_ir(void);
JL_DLLEXPORT void jl_set_type_infer_preserve_ir(int8_t v);
JL_DLLEXPORT int jl_image_drops_source(jl_method_t *def, uint32_t ipo_effects);
JL_DLLEXPORT jl_code_info_t *jl_gdbcodetyped1(jl_method_instance_t *mi, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_compile_method_internal(jl_method_instance_t *meth JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_get_method_uninferred(
        jl_method_instance_t *mi JL_PROPAGATES_ROOT, jl_value_t *rettype,
        size_t min_world, size_t max_world, jl_debuginfo_t *di, jl_svec_t *edges) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_ci_replace_nulldebuginfo(jl_code_instance_t *ci, jl_debuginfo_t *di) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_mi_cache_has_ci(jl_method_instance_t *mi, jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_read_codeinst_invoke(jl_code_instance_t *ci, uint8_t *specsigflags, jl_callptr_t *invoke, void **specptr, int waitcompile) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_add_codeinsts_to_jit(jl_array_t *codeinsts, jl_array_t *srcs) JL_CANSAFEPOINT;

jl_value_t *jl_invoke_oneshot(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *meth) JL_CANSAFEPOINT;
jl_value_t *jl_invoke_fromdispatch(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_code_instance_t *jl_new_codeinst_uninit(jl_method_instance_t *mi, jl_value_t *owner) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_new_codeinst(
        jl_method_instance_t *mi, jl_value_t *owner,
        jl_value_t *rettype, jl_value_t *exctype,
        jl_value_t *inferred_const, jl_value_t *inferred,
        int32_t const_flags, size_t min_world, size_t max_world,
        uint32_t effects, jl_value_t *analysis_results,
        jl_debuginfo_t *di, jl_svec_t *edges /* , int absolute_max*/) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_get_ci_equiv(jl_code_instance_t *ci JL_PROPAGATES_ROOT, size_t target_world) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_is_ci_equiv(jl_code_instance_t *ci JL_PROPAGATES_ROOT, jl_code_instance_t *codeinst, size_t target_world) JL_NOTSAFEPOINT;
STATIC_INLINE jl_method_instance_t *jl_get_ci_mi(jl_code_instance_t *ci JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    jl_value_t *def = ci->def;
    if (jl_is_abioverride(def))
        return ((jl_abi_override_t*)def)->def;
    assert(jl_is_method_instance(def));
    return (jl_method_instance_t*)def;
}

// Resolve a static-parameter env slot for a direct (defined) read: a plain
// value is itself; a pinned (lb == ub) env uncertainty marker
// (`svec(tvar, constrained)`, see `subtype.c`) is defined up to type equality
// and reads as its `==`-representative `lb`. Returns NULL when the slot has no
// statically defined value (unconstrained markers).
STATIC_INLINE jl_value_t *jl_sparam_defined_value(jl_value_t *sp JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    if (jl_is_svec(sp)) {
        if (jl_svec_len(sp) != 2)
            return NULL;
        jl_value_t *inner = jl_svecref(sp, 0);
        if (!jl_is_typevar(inner))
            return NULL;
        if (jl_svecref(sp, 1) != jl_true)
            return NULL;
        jl_tvar_t *v = (jl_tvar_t*)inner;
        if (v->lb != v->ub) // pinned markers share one bound object
            return NULL;
        sp = v->lb;
    }
    return sp;
}
JL_DLLEXPORT jl_value_t *jl_sparam_slot_value(jl_value_t *sp JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;

JL_DLLEXPORT jl_module_t *jl_debuginfo_module1(jl_value_t *debuginfo_def) JL_NOTSAFEPOINT;
JL_DLLEXPORT const char *jl_debuginfo_name(jl_value_t *func) JL_NOTSAFEPOINT;

JL_DLLEXPORT int jl_is_compiled_codeinst(jl_code_instance_t *codeinst) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_compile_method_instance(jl_method_instance_t *mi, jl_tupletype_t *types, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_compile_method_sig(jl_method_t *m, jl_value_t *types, jl_svec_t *sparams, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_compile_hint(jl_tupletype_t *types) JL_CANSAFEPOINT;
jl_code_info_t *jl_code_for_interpreter(jl_method_instance_t *lam JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT;
jl_value_t *jl_code_or_ci_for_interpreter(jl_method_instance_t *lam JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT;
int jl_code_requires_compiler(jl_code_info_t *src, int include_force_compile) JL_CANSAFEPOINT;
jl_code_info_t *jl_new_code_info_from_ir(jl_expr_t *ast) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_info_t *jl_new_code_info_uninit(void) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_resolve_definition_effects_in_ir(jl_array_t *stmts, jl_module_t *m, jl_svec_t *sparam_vals, jl_value_t *binding_edge,
                                           int binding_effects) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_maybe_add_binding_backedge(jl_binding_t *b, jl_value_t *edge, jl_method_t *in_method) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_add_binding_backedge(jl_binding_t *b, jl_value_t *edge) JL_CANSAFEPOINT;

static const uint8_t MI_FLAG_BACKEDGES_INUSE = 0b0100;
static const uint8_t MI_FLAG_BACKEDGES_DIRTY = 0b1000;
static const uint8_t MI_FLAG_BACKEDGES_ALL = 0b1100;

STATIC_INLINE jl_array_t *jl_mi_get_backedges_mutate(jl_method_instance_t *mi JL_PROPAGATES_ROOT, uint8_t *flags) {
    *flags = jl_atomic_load_relaxed(&mi->flags) & (MI_FLAG_BACKEDGES_ALL);
    jl_array_t *ret = mi->backedges;
    if (ret)
        jl_atomic_fetch_or_relaxed(&mi->flags, MI_FLAG_BACKEDGES_INUSE);
    return ret;
}

STATIC_INLINE jl_array_t *jl_mi_get_backedges(jl_method_instance_t *mi JL_PROPAGATES_ROOT) {
    assert(!(jl_atomic_load_relaxed(&mi->flags) & MI_FLAG_BACKEDGES_ALL));
    jl_array_t *ret = mi->backedges;
    return ret;
}

int get_next_edge(jl_array_t *list JL_PROPAGATES_ROOT, int i,
                  jl_value_t **invokesig JL_OUT_ROOTED_BY_ARG(0),
                  jl_code_instance_t **caller JL_OUT_ROOTED_BY_ARG(0)) JL_NOTSAFEPOINT;
int set_next_edge(jl_array_t *list JL_PROPAGATES_ROOT, int i,
                  jl_value_t *invokesig JL_ROOTED_BY_ARG(0),
                  jl_code_instance_t *caller JL_ROOTED_BY_ARG(0)) JL_NOTSAFEPOINT;
int clear_next_edge(jl_array_t *list JL_PROPAGATES_ROOT, int i,
                    jl_value_t *invokesig, jl_code_instance_t *caller) JL_NOTSAFEPOINT;
void push_edge(jl_array_t *list, jl_value_t *invokesig, jl_code_instance_t *caller) JL_CANSAFEPOINT;
void jl_mi_done_backedges(jl_method_instance_t *mi JL_PROPAGATES_ROOT, uint8_t old_flags);

JL_DLLEXPORT void jl_add_method_root(jl_method_t *m, jl_module_t *mod, jl_value_t* root) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_method_has_root(jl_method_t *m, jl_value_t *root) JL_CANSAFEPOINT;
void jl_append_method_roots(jl_method_t *m, uint64_t modid, jl_array_t* roots) JL_CANSAFEPOINT;
int get_root_reference(rle_reference *rr, jl_method_t *m, size_t i) JL_NOTSAFEPOINT;
jl_value_t *lookup_root(jl_method_t *m, uint64_t key, int index) JL_NOTSAFEPOINT;
int nroots_with_key(jl_method_t *m, uint64_t key) JL_NOTSAFEPOINT;

int jl_valid_type_param(jl_value_t *v);

void JL_NORETURN jl_method_error(jl_value_t *F, jl_value_t **args, size_t na, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_get_exceptionf(jl_datatype_t *exception_type, const char *fmt, ...) JL_CANSAFEPOINT;

JL_DLLEXPORT void jl_typeassert(jl_value_t *x, jl_value_t *t) JL_CANSAFEPOINT;

#define JL_CALLABLE(name)                                               \
    JL_DLLEXPORT jl_value_t *name(jl_value_t *F, jl_value_t **args, uint32_t nargs)

JL_CALLABLE(jl_f_tuple) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_apply_generic_spans(jl_value_t *F, size_t nspans, ...) JL_CANSAFEPOINT;
void jl_install_default_signal_handlers(void) JL_NOTSAFEPOINT;
void restore_signals(void) JL_NOTSAFEPOINT;
#ifndef _OS_WINDOWS_
void jl_exit_with_parent(pid_t parent) JL_NOTSAFEPOINT;
#endif
void jl_install_thread_signal_handler(jl_ptls_t ptls) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_wakeup_thread_from_foreign(int16_t tid) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_membarrier(void) JL_NOTSAFEPOINT;
extern _Atomic(int) jl_sigint_dispatch_pending;
extern _Atomic(int) jl_exit_thread0_pending;
#ifndef _OS_WINDOWS_
void jl_exit_thread0_pending_cb(void) JL_CANSAFEPOINT;
#endif

extern uv_loop_t *jl_io_loop;
JL_DLLEXPORT void jl_uv_flush(uv_stream_t *stream) JL_CANSAFEPOINT;

typedef struct JL_GC_TRACKED_TYPE jl_typeenv_t {
    jl_tvar_t *var;
    jl_value_t *val;
    struct jl_typeenv_t *prev;
} jl_typeenv_t;

int jl_tuple_isa(jl_value_t **child, size_t cl, jl_datatype_t *pdt) JL_CANSAFEPOINT;
int jl_tuple1_isa(jl_value_t *child1, jl_value_t **child, size_t cl, jl_datatype_t *pdt) JL_CANSAFEPOINT;

enum atomic_kind {
    isatomic_none = 0,
    isatomic_object = 1,
    isatomic_field = 2
};

JL_DLLEXPORT int jl_has_intersect_type_not_kind(jl_value_t *t);
int jl_is_typeofbottom_param(jl_value_t *t) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_has_concrete_subtype(jl_value_t *typ);
jl_tupletype_t *jl_inst_arg_tuple_type(jl_value_t *arg1, jl_value_t **args, size_t nargs, int leaf) JL_CANSAFEPOINT;
jl_tupletype_t *jl_lookup_arg_tuple_type(jl_value_t *arg1 JL_PROPAGATES_ROOT, jl_value_t **args, size_t nargs, int leaf) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_method_table_insert(jl_methtable_t *mt, jl_method_t *method) JL_CANSAFEPOINT;
void jl_method_table_activate(jl_method_t *method) JL_CANSAFEPOINT;
void jl_method_table_invalidate_deferred(jl_array_t *deferred, size_t max_world) JL_CANSAFEPOINT;
jl_method_t *jl_mk_builtin_func(jl_datatype_t *dt, jl_sym_t *name, jl_fptr_args_t fptr) JL_CANSAFEPOINT JL_GC_DISABLED;
int jl_obviously_unequal(jl_value_t *a, jl_value_t *b);
int jl_has_bound_typevars(jl_value_t *v, jl_typeenv_t *env) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_array_t *jl_find_free_typevars(jl_value_t *v) JL_CANSAFEPOINT;
int jl_has_fixed_layout(jl_datatype_t *t) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_struct_try_layout(jl_datatype_t *dt) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_type_mappable_to_c(jl_value_t *ty) JL_CANSAFEPOINT;
jl_svec_t *jl_outer_unionall_vars(jl_value_t *u) JL_CANSAFEPOINT;
jl_value_t *jl_type_intersection_env_s(jl_value_t *a, jl_value_t *b, jl_svec_t **penv, int *issubty) JL_CANSAFEPOINT;
jl_value_t *jl_type_intersection_env(jl_value_t *a, jl_value_t *b, jl_svec_t **penv) JL_CANSAFEPOINT;
int jl_subtype_matching(jl_value_t *a, jl_value_t *b, jl_svec_t **penv) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_types_struct_equiv(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT;
// specificity comparison assuming !(a <: b) and !(b <: a)
JL_DLLEXPORT int jl_type_morespecific_no_subtype(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_instantiate_type_with(jl_value_t *t, jl_value_t **env, size_t n) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_instantiate_type_in_env(jl_value_t *ty, jl_unionall_t *env, jl_value_t **vals) JL_CANSAFEPOINT;
jl_value_t *jl_substitute_var(jl_value_t *t, jl_tvar_t *var, jl_value_t *val) JL_CANSAFEPOINT;
jl_value_t *jl_substitute_var_nothrow(jl_value_t *t, jl_tvar_t *var, jl_value_t *val, int nothrow) JL_CANSAFEPOINT;
jl_unionall_t *jl_rename_unionall(jl_unionall_t *u) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_unwrap_unionall(jl_value_t *v JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_rewrap_unionall(jl_value_t *t, jl_value_t *u) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_rewrap_unionall_(jl_value_t *t, jl_value_t *u) JL_CANSAFEPOINT;
jl_value_t* jl_substitute_datatype(jl_value_t *t, jl_datatype_t * x, jl_datatype_t * y) JL_CANSAFEPOINT;
int jl_count_union_components(jl_value_t *v);
JL_DLLEXPORT jl_value_t *jl_nth_union_component(jl_value_t *v JL_PROPAGATES_ROOT, int i) JL_NOTSAFEPOINT;
int jl_find_union_component(jl_value_t *haystack, jl_value_t *needle, unsigned *nth) JL_NOTSAFEPOINT;
jl_datatype_t *jl_new_abstracttype(jl_value_t *name, jl_module_t *module,
                                   jl_datatype_t *super, jl_svec_t *parameters) JL_CANSAFEPOINT;
jl_datatype_t *jl_new_uninitialized_datatype(void) JL_CANSAFEPOINT;
void jl_precompute_memoized_dt(jl_datatype_t *dt, int cacheable);
JL_DLLEXPORT jl_typeeq_t *jl_wrap_Type(jl_value_t *t) JL_CANSAFEPOINT;  // x -> Type{x}
JL_DLLEXPORT jl_value_t *jl_wrap_TypeEgal(jl_value_t *t) JL_CANSAFEPOINT;  // x -> TypeEgal{x} (egality; free typevars allowed, but never bound later)
jl_vararg_t *jl_wrap_vararg(jl_value_t *t, jl_value_t *n, int check, int nothrow) JL_CANSAFEPOINT;
// The types of an instantiation (or a typegroup resolution, or the uniquing of
// an image's types) that cannot be published yet, because they depend on a type
// whose construction may still fail or is incomplete: the region of
// `typecache_lock` that the current task holds lends this to every instantiation
// nested in it, and commits each type once the types it depends on are complete,
// or drops it with them (see jltypes.c). A typegroup's members, and the image's
// new types, are level 0, so what references them waits for the group or image.
typedef struct {
    jl_array_t *list;   // deferred types and pending writes `svec(type, super or types)`, in creation order
    arraylist_t lows;   // the level each entry of `list` depends on
    arraylist_t frames; // the types the region is building; frame `i` is level `i + 1`
    htable_t pending;   // uncommitted type -> its level (see `region_low`), while `dirty` is set
    htable_t writes;    // `t` (or `t + 1`) -> the pending write of its supertype (or field types)
    void **index;       // the datatypes of a long `list` by hash, open-addressed
    size_t indexsz, nindexed, indexgen;
    int dirty;          // the shallowest level of an uncommitted type handed out, or
                        // `INT_MAX` if none was: nothing can depend on one
} jl_deferred_typecache_t;
void jl_typecache_region_begin(jl_deferred_typecache_t *region) JL_CANSAFEPOINT;
void jl_typegroup_region_member(jl_deferred_typecache_t *region, jl_datatype_t *dt) JL_NOTSAFEPOINT;
void jl_typegroup_region_drop(jl_deferred_typecache_t *region, size_t i) JL_NOTSAFEPOINT;
void jl_typecache_region_layouts(jl_deferred_typecache_t *region) JL_CANSAFEPOINT;
void jl_typecache_region_end(jl_deferred_typecache_t *region, int publish) JL_CANSAFEPOINT;
void jl_reinstantiate_inner_types(jl_datatype_t *t) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_eval_closure_type(jl_module_t *mod, jl_sym_t *name, jl_svec_t *capt_sp,
                                              jl_svec_t *field_names, jl_svec_t *field_is_box,
                                              jl_value_t *field_is_nospec) JL_CANSAFEPOINT;
void jl_finish_inner_types(jl_datatype_t *t) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_datatype_t *jl_datatype_compute_super(jl_datatype_t *ndt JL_PROPAGATES_ROOT) JL_CANSAFEPOINT;
// The supertype of `dt`, computed on first use if it was deferred; NULL while the definition is in progress.
STATIC_INLINE jl_datatype_t *jl_get_super(jl_datatype_t *dt JL_PROPAGATES_ROOT) JL_CANSAFEPOINT
{
    jl_datatype_t *super = jl_atomic_load_relaxed(&dt->super);
    return super != NULL ? super : jl_datatype_compute_super(dt);
}
// The supertype declared for the wrapper of `tn`, which has the same type-name as the
// supertype of every instantiation of `tn`, but is set at definition and never deferred:
// a walk that only follows type-names may use it without computing a lazy supertype.
// NULL while the definition is in progress.
STATIC_INLINE jl_datatype_t *jl_typename_super(jl_typename_t *tn JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    jl_value_t *wrapper = tn->wrapper;
    return wrapper == NULL ? NULL : jl_atomic_load_relaxed(&((jl_datatype_t*)jl_unwrap_unionall(wrapper))->super);
}
int equiv_type(jl_value_t *ta, jl_value_t *tb) JL_CANSAFEPOINT;
int references_name(jl_value_t *p, jl_typename_t *name, int affects_layout, int freevars) JL_NOTSAFEPOINT;
jl_datatype_t *jl_lookup_cache_type_(jl_datatype_t *type) JL_CANSAFEPOINT;
jl_datatype_t *jl_lookup_or_defer_type_(jl_datatype_t *dt) JL_CANSAFEPOINT;
jl_svec_t *jl_publish_fieldtypes(jl_datatype_t *st JL_PROPAGATES_ROOT, jl_svec_t *types) JL_NOTSAFEPOINT;
jl_value_t *jl_lookup_foreignsymbol(jl_value_t *v) JL_CANSAFEPOINT;
void jl_cache_type_(jl_datatype_t *type) JL_CANSAFEPOINT;
void jl_cache_new_type_(jl_datatype_t *type) JL_CANSAFEPOINT;
jl_svec_t *cache_rehash_set(jl_svec_t *a, size_t newsz) JL_CANSAFEPOINT;
void set_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic) JL_NOTSAFEPOINT;
jl_value_t *swap_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic) JL_CANSAFEPOINT;
jl_value_t *modify_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *op, jl_value_t *rhs, int isatomic, jl_value_t *op_target) JL_CANSAFEPOINT;
jl_value_t *jl_apply_modifyop(jl_value_t *op, jl_value_t **args, jl_value_t *op_target) JL_CANSAFEPOINT;
jl_value_t *replace_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *expected, jl_value_t *rhs, int isatomic) JL_CANSAFEPOINT;
int set_nth_fieldonce(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic) JL_CANSAFEPOINT;
jl_value_t *swap_bits(jl_value_t *ty, char *v, uint8_t *psel, jl_value_t *parent, jl_value_t *rhs, enum atomic_kind isatomic) JL_CANSAFEPOINT;
jl_value_t *replace_value(jl_value_t *ty, _Atomic(jl_value_t*) *p, jl_value_t *parent, jl_value_t *expected, jl_value_t *rhs, int isatomic) JL_CANSAFEPOINT;
jl_value_t *replace_bits(jl_value_t *ty, char *p, uint8_t *psel, jl_value_t *parent, jl_value_t *expected, jl_value_t *rhs, enum atomic_kind isatomic) JL_CANSAFEPOINT;
jl_value_t *modify_value(jl_value_t *ty, _Atomic(jl_value_t*) *p, jl_value_t *parent, jl_value_t *op, jl_value_t *rhs, int isatomic, jl_value_t *op_target) JL_CANSAFEPOINT;
jl_value_t *modify_bits(jl_value_t *ty, char *p, uint8_t *psel, jl_value_t *parent, jl_value_t *op, jl_value_t *rhs, enum atomic_kind isatomic, jl_value_t *op_target) JL_CANSAFEPOINT;
int setonce_bits(jl_datatype_t *rty, char *p, jl_value_t *owner, jl_value_t *rhs, enum atomic_kind isatomic);
jl_expr_t *jl_exprn(jl_sym_t *head, size_t n) JL_CANSAFEPOINT;
jl_value_t *jl_new_generic_function(jl_sym_t *name, jl_module_t *module, size_t new_world) JL_CANSAFEPOINT;
jl_value_t *jl_new_generic_function_with_supertype(jl_sym_t *name, jl_module_t *module, jl_datatype_t *st, size_t new_world) JL_CANSAFEPOINT;
int jl_foreach_reachable_mtable(int (*visit)(jl_methtable_t *mt, void *env) JL_CANSAFEPOINT, jl_array_t *mod_array, void *env) JL_CANSAFEPOINT;
void jl_init_main_module(void) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_is_submodule(jl_module_t *child, jl_module_t *parent) JL_NOTSAFEPOINT;
jl_array_t *jl_get_loaded_modules(void) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_precompile_suppressed(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_datatype_isinlinealloc(jl_datatype_t *ty, int pointerfree) JL_CANSAFEPOINT;
int jl_type_equality_is_identity(jl_value_t *t1, jl_value_t *t2) JL_NOTSAFEPOINT;

// can the generic struct constructors (`new`) allocate an instance of `type`? Not if
// it is not concrete, or if its instances hold data that its layout does not describe
// (`hiddenfields`); they throw for those
STATIC_INLINE int jl_is_generic_new_type(jl_value_t *type) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(type))
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)type;
    return dt->isconcretetype && dt->layout != NULL && !dt->name->hiddenfields;
}

// whether `new` accepts `na` field values for `dt` (which must satisfy
// `jl_is_generic_new_type`): at least the fields that every inner constructor
// initializes, and at most all of them
STATIC_INLINE int jl_is_generic_new_nargs(jl_datatype_t *dt, size_t na) JL_NOTSAFEPOINT
{
    size_t nf = jl_datatype_nfields(dt);
    return nf - dt->name->n_uninitialized <= na && na <= nf;
}

jl_value_t *jl_check_binding_assign_value(jl_binding_t *b JL_PROPAGATES_ROOT, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *rhs, const char *msg) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_declare_global(jl_module_t *m, jl_value_t *arg, jl_value_t *set_type, int strong) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_binding_partition_t *jl_declare_constant_val3(jl_binding_t *b, jl_module_t *mod, jl_sym_t *var, jl_value_t *val JL_ROOTED_BY_ARG(1) JL_MAYBE_UNROOTED, enum jl_partition_kind, size_t new_world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT void jl_check_top_level_effect(jl_module_t *m, const char *fname) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_toplevel_eval_flex(jl_module_t *m, jl_value_t *e, int fast, int expanded, const char **toplevel_filename, int *toplevel_lineno) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_eval_thunk(jl_module_t *JL_NONNULL m, jl_code_info_t *thk, int fast) JL_CANSAFEPOINT;
int jl_module_public_(jl_module_t *from, jl_sym_t *s, int exported, size_t new_world) JL_CANSAFEPOINT;
void jl_module_initial_using(jl_module_t *to, jl_module_t *from) JL_CANSAFEPOINT;
void jl_add_usings_backedge(jl_module_t *from, jl_module_t *to) JL_CANSAFEPOINT;
typedef struct _modstack_t {
    jl_binding_t *b;
    struct _modstack_t *prev;
} modstack_t;

#ifndef __clang_gcanalyzer__
// The analyzer doesn't like looking through the arraylist, so just model the
// access for it using this function
STATIC_INLINE struct _jl_module_using *module_usings_getidx(jl_module_t *m JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT {
    return (struct _jl_module_using *)&(m->usings.items[4*i]);
}
STATIC_INLINE jl_module_t *module_usings_getmod(jl_module_t *m JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT {
    return module_usings_getidx(m, i)->mod;
}
#endif
struct _jl_module_using *module_usings_getidx(jl_module_t *m JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT;
jl_module_t *module_usings_getmod(jl_module_t *m JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT;

STATIC_INLINE size_t module_usings_length(jl_module_t *m) JL_NOTSAFEPOINT {
    return m->usings.len/4;
}

STATIC_INLINE size_t module_usings_max(jl_module_t *m) JL_NOTSAFEPOINT {
    return m->usings.max/4;
}

JL_DLLEXPORT jl_sym_t *jl_module_name(jl_module_t *m) JL_NOTSAFEPOINT;
jl_module_t *jl_module_root(jl_module_t *m);
void jl_add_scanned_method(jl_module_t *m, jl_method_t *meth) JL_CANSAFEPOINT;
jl_value_t *jl_eval_global_var(jl_module_t *m JL_PROPAGATES_ROOT, jl_sym_t *e, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_eval_globalref(jl_globalref_t *g, size_t world) JL_CANSAFEPOINT;
jl_value_t *jl_get_globalref_value(jl_globalref_t *gr, size_t world) JL_CANSAFEPOINT;
jl_value_t *jl_get_global_value(jl_module_t *m, jl_sym_t *var, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_get_binding_partition_value(jl_binding_partition_t *bpart JL_PROPAGATES_ROOT) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_get_binding_partition_boundp(jl_binding_partition_t *bpart) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_get_binding_partition_leaf_value(jl_binding_partition_t *bpart JL_PROPAGATES_ROOT) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_binding_partition_t *jl_get_binding_leaf_partition_depwarn(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_binding_partition_t *jl_get_leaf_binding_partition(jl_binding_partition_t *bpart JL_PROPAGATES_ROOT, size_t world, int depwarn) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
jl_value_t *jl_apply_generic_site(jl_value_t *F, jl_value_t **args, uint32_t nargs, uint32_t callsite) JL_CANSAFEPOINT;
jl_value_t *jl_apply_generic_cached(jl_value_t *F, jl_value_t **args, uint32_t nargs,
                                    jl_genericmemory_t *sites, size_t i, uint32_t callsite,
                                    size_t world) JL_CANSAFEPOINT;
// the interpreter's dispatch caches, by the code they are for (see interpreter.c)
extern jl_genericmemory_t *jl_interp_call_sites JL_GLOBALLY_ROOTED;
extern jl_mutex_t jl_interp_call_sites_lock;
jl_value_t *jl_interpret_opaque_closure(jl_opaque_closure_t *clos, jl_value_t **args, size_t nargs) JL_CANSAFEPOINT;
jl_value_t *jl_interpret_toplevel_thunk(jl_module_t *m, jl_code_info_t *src) JL_CANSAFEPOINT;
jl_value_t *jl_interpret_toplevel_expr_in(jl_module_t *m, jl_value_t *e,
                                          jl_code_info_t *src,
                                          jl_svec_t *sparam_vals) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_is_toplevel_only_expr(jl_value_t *e) JL_NOTSAFEPOINT;
int jl_isa_ast_node(jl_value_t *e) JL_NOTSAFEPOINT;

jl_method_instance_t *jl_builtin_method_lookup(jl_value_t *builtin) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_method_instance_t *jl_method_lookup(jl_value_t **args, size_t nargs, size_t world) JL_CANSAFEPOINT;
jl_method_instance_t *jl_apply_lookup(jl_value_t **args, size_t nargs, size_t world) JL_CANSAFEPOINT;

jl_value_t *jl_gf_invoke_by_method(jl_method_t *method, jl_value_t *gf, jl_value_t **args, size_t nargs) JL_CANSAFEPOINT;
jl_value_t *jl_gf_invoke(jl_value_t *types, jl_value_t *f, jl_value_t **args, size_t nargs) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_gf_invoke_lookup_worlds(jl_value_t *types, jl_value_t *mt, size_t world, size_t *min_world, size_t *max_world) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_matching_methods(jl_tupletype_t *types, jl_value_t *mt, int lim, int include_ambiguous,
                                             size_t world, size_t *min_valid, size_t *max_valid, int *ambig) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_gf_invoke_lookup_worlds(jl_value_t *types, jl_value_t *mt, size_t world, size_t *min_world, size_t *max_world);
JL_DLLEXPORT jl_value_t *jl_invoke_target(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_value_t *target) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_invoke_modify(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_value_t *op_target) JL_CANSAFEPOINT;

jl_datatype_t *jl_nth_argument_datatype(jl_value_t *argtypes JL_PROPAGATES_ROOT, int n) JL_NOTSAFEPOINT;
jl_typename_t *jl_nth_argument_datatypename(jl_value_t *argtypes JL_PROPAGATES_ROOT, int n) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_argument_datatype(jl_value_t *argt JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_argument_datatypename(jl_value_t *argt JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_methtable_t *jl_method_table_for(
    jl_value_t *argtypes JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_methcache_t *jl_method_cache_for(
    jl_value_t *argtypes JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
jl_methcache_t *jl_kwmethod_cache_for(
    jl_value_t *argtypes JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_methtable_t *jl_method_get_table(
    jl_method_t *method JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_methcache_t *jl_method_get_cache(
    jl_method_t *method JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;

JL_DLLEXPORT int jl_pointer_egal(jl_value_t *t);
JL_DLLEXPORT jl_value_t *jl_nth_slot_type(jl_value_t *sig JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT;
void jl_compute_field_offsets(jl_datatype_t *st) JL_CANSAFEPOINT;
void jl_check_valid_supertype(jl_value_t *super, const char *type_name) JL_CANSAFEPOINT;
void jl_check_field_types(jl_svec_t *ftypes, jl_sym_t *type_name);
void jl_module_run_initializer(jl_module_t *m) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_binding_t *jl_get_module_binding(jl_module_t *m JL_PROPAGATES_ROOT, jl_sym_t *var, int alloc) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_binding_deprecation_warning(jl_binding_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_binding_depwarn(jl_binding_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_binding_partition_t *jl_replace_binding_locked(jl_binding_t *b JL_PROPAGATES_ROOT,
    jl_binding_partition_t *old_bpart, jl_value_t *restriction_val, enum jl_partition_kind kind, size_t new_world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT jl_binding_partition_t *jl_replace_binding_locked2(jl_binding_t *b JL_PROPAGATES_ROOT,
    jl_binding_partition_t *old_bpart, jl_value_t *restriction_val, size_t kind, size_t new_world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT void jl_supersede_loaded_bpart(jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *restriction, size_t kind) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_reresolve_loaded_bpart(jl_binding_t *b, jl_binding_partition_t *bpart, size_t final_world, size_t resolve_world) JL_CANSAFEPOINT;
extern jl_array_t *jl_module_init_order JL_GLOBALLY_ROOTED;
extern htable_t jl_current_modules JL_GLOBALLY_ROOTED;
extern jl_module_t *jl_precompile_toplevel_module JL_GLOBALLY_ROOTED;
extern jl_genericmemory_t *jl_off_spine_partitions JL_GLOBALLY_ROOTED;
extern jl_genericmemory_t *jl_global_roots_list JL_GLOBALLY_ROOTED;
extern jl_genericmemory_t *jl_global_roots_keyset JL_GLOBALLY_ROOTED;
JL_DLLEXPORT extern size_t jl_require_world;
JL_DLLEXPORT int jl_is_globally_rooted(jl_value_t *val JL_MAYBE_UNROOTED) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_as_global_root(jl_value_t *val, int insert) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
extern jl_svec_t *precompile_field_replace JL_GLOBALLY_ROOTED;
JL_DLLEXPORT void jl_set_precompile_field_replace(jl_value_t *val, jl_value_t *field, jl_value_t *newval) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;

jl_opaque_closure_t *jl_new_opaque_closure(jl_tupletype_t *argt, jl_value_t *rt_lb, jl_value_t *rt_ub,
    jl_value_t *source,  jl_value_t **env, size_t nenv, int do_compile) JL_CANSAFEPOINT;
jl_method_t *jl_make_opaque_closure_method(jl_module_t *module, jl_value_t *name,
    int nargs, jl_value_t *functionloc, jl_code_info_t *ci, int isva, int isinferred) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_is_valid_oc_argtype(jl_tupletype_t *argt, jl_method_t *source);

STATIC_INLINE int jl_bkind_is_some_import(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_CONST || kind == PARTITION_KIND_IMPLICIT_GLOBAL || kind == PARTITION_KIND_EXPLICIT || kind == PARTITION_KIND_IMPORTED;
}

STATIC_INLINE int jl_bkind_is_some_explicit_import(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_EXPLICIT || kind == PARTITION_KIND_IMPORTED;
}

// Whether the partition's restriction is another `jl_binding_t` that an access must still
// walk to. Its negation is a leaf partition: one whose restriction is the binding's own value or declared type,
// so an access needs no further resolution.
// Equivalently, this is `jl_bkind_is_some_import(kind) && !jl_bkind_is_some_constant(kind)`.
STATIC_INLINE int jl_bkind_is_some_binding_import(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_GLOBAL || jl_bkind_is_some_explicit_import(kind);
}

STATIC_INLINE int jl_bkind_is_some_guard(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_FAILED || kind == PARTITION_KIND_GUARD;
}

// Whether the partition is a global variable: one accessed through the binding's own value
// slot (typed for PARTITION_KIND_GLOBAL, `Any` for a weakly-declared one). Every other kind
// has its value stored on the partition itself (a constant, a guard) or by another binding (an import).
STATIC_INLINE int jl_bkind_is_some_global(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_GLOBAL || kind == PARTITION_KIND_DECLARED;
}

STATIC_INLINE int jl_bkind_is_some_implicit(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_CONST || kind == PARTITION_KIND_IMPLICIT_GLOBAL || jl_bkind_is_some_guard(kind);
}

STATIC_INLINE int jl_bkind_is_some_constant(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_CONST || kind == PARTITION_KIND_CONST || kind == PARTITION_KIND_CONST_IMPORT || kind == PARTITION_KIND_UNDEF_CONST || kind == PARTITION_KIND_BACKDATED_CONST;
}

STATIC_INLINE int jl_bkind_is_defined_constant(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_CONST || kind == PARTITION_KIND_CONST || kind == PARTITION_KIND_CONST_IMPORT || kind == PARTITION_KIND_BACKDATED_CONST;
}

STATIC_INLINE int jl_bkind_is_real_constant(enum jl_partition_kind kind) JL_NOTSAFEPOINT {
    return kind == PARTITION_KIND_IMPLICIT_CONST || kind == PARTITION_KIND_CONST || kind == PARTITION_KIND_CONST_IMPORT;
}

// The newest partition of `b` if it holds `world`, else NULL: the common case of
// `jl_get_binding_partition`, which otherwise searches the older partitions and may resolve
// an implicit import.
STATIC_INLINE jl_binding_partition_t *jl_get_binding_partition_if_newest(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED
{
    jl_binding_partition_t *bpart = jl_atomic_load_relaxed(&b->partitions);
    if (bpart != NULL && jl_is_binding_partition((jl_value_t*)bpart) &&
            jl_world_in_range(world, jl_atomic_load_relaxed(&bpart->min_world),
                              jl_atomic_load_relaxed(&bpart->max_world)))
        return bpart;
    return NULL;
}

// The value of `b` in `world` when the newest partition of it, and of each binding its
// imports name, holds `world` without a deprecation; else NULL, for the full lookup, which
// also reports an unset global. `seqcst` selects the ordering of a global's load.
STATIC_INLINE jl_value_t *jl_get_binding_value_if_newest(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world, int seqcst) JL_NOTSAFEPOINT
{
    while (1) {
        jl_binding_partition_t *bpart = jl_get_binding_partition_if_newest(b, world);
        if (bpart == NULL || (bpart->kind & PARTITION_FLAG_DEPWARN))
            return NULL;
        enum jl_partition_kind kind = jl_binding_kind(bpart);
        if (jl_bkind_is_real_constant(kind))
            return bpart->restriction;
        if (jl_bkind_is_some_global(kind))
            return seqcst ? jl_atomic_load(&b->value) : jl_atomic_load_relaxed(&b->value);
        // an explicit import names the binding it was made from, which may be an import itself;
        // an implicit one names the global it resolved to
        if (!jl_bkind_is_some_binding_import(kind))
            return NULL;
        b = (jl_binding_t*)bpart->restriction;
    }
}

STATIC_INLINE int jl_bpart_is_exported(size_t flags) JL_NOTSAFEPOINT {
    return (flags & (PARTITION_FLAG_EXPORTED | PARTITION_FLAG_IMPLICITLY_EXPORTED)) != 0;
}

size_t jl_carried_binding_flags(jl_binding_partition_t *bpart) JL_NOTSAFEPOINT;

JL_DLLEXPORT jl_binding_partition_t *jl_get_binding_partition(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT jl_binding_partition_t *jl_get_binding_partition_with_hint(jl_binding_t *b JL_PROPAGATES_ROOT, jl_binding_partition_t *previous_part, size_t world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT jl_binding_t *jl_binding_partition_owner(jl_binding_partition_t *bpart JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT;

// The value of a primordial constant binding, or NULL if `b` is not one.
JL_DLLEXPORT jl_value_t *jl_binding_primordial_const(jl_binding_t *b JL_PROPAGATES_ROOT) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;

void check_safe_newbinding(jl_module_t *m, jl_sym_t *var) JL_CANSAFEPOINT;

STATIC_INLINE int is10digit(char c) JL_NOTSAFEPOINT
{
    return (c >= '0' && c <= '9');
}

STATIC_INLINE int is_anonfn_typename(char *name)
{
    if (name[0] != '#' || name[1] == '#')
        return 0;
    char *other = strrchr(name, '#');
    return other > &name[1] && is10digit(other[1]);
}

// Returns true for typenames of anonymous functions that have been canonicalized (i.e.
// we mangled the name of the outermost enclosing function in their name).
STATIC_INLINE int is_canonicalized_anonfn_typename(char *name) JL_NOTSAFEPOINT
{
    char *delim = strchr(&name[1], '#');
    if (delim == NULL)
        return 0;
    if (delim[1] != '#')
        return 0;
    if (!is10digit(delim[2]))
        return 0;
    return 1;
}

// Each tuple can exist in one of 4 Vararg states:
//   NONE: no vararg                            Tuple{Int,Float32}
//   INT: vararg with integer length            Tuple{Int,Vararg{Float32,2}}
//   BOUND: vararg with bound TypeVar length    Tuple{Int,Vararg{Float32,N}}
//   UNBOUND: vararg with unbound length        Tuple{Int,Vararg{Float32}}
typedef enum {
    JL_VARARG_NONE    = 0,
    JL_VARARG_INT     = 1,
    JL_VARARG_BOUND   = 2,
    JL_VARARG_UNBOUND = 3
} jl_vararg_kind_t;

STATIC_INLINE jl_value_t *jl_unwrap_vararg(jl_vararg_t *v JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    assert(jl_is_vararg((jl_value_t*)v));
    jl_value_t *T = ((jl_vararg_t*)v)->T;
    return T ? T : (jl_value_t*)jl_any_type;
}
#define jl_unwrap_vararg(v) (jl_unwrap_vararg)((jl_vararg_t *)v)

STATIC_INLINE jl_value_t *jl_unwrap_vararg_num(jl_vararg_t *v JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    assert(jl_is_vararg((jl_value_t*)v));
    return ((jl_vararg_t*)v)->N;
}
#define jl_unwrap_vararg_num(v) (jl_unwrap_vararg_num)((jl_vararg_t *)v)

STATIC_INLINE jl_vararg_kind_t jl_vararg_kind(jl_value_t *v) JL_NOTSAFEPOINT
{
    if (!jl_is_vararg(v))
        return JL_VARARG_NONE;
    jl_vararg_t *vm = (jl_vararg_t *)v;
    if (!vm->N)
        return JL_VARARG_UNBOUND;
    if (jl_is_long(vm->N))
        return JL_VARARG_INT;
    return JL_VARARG_BOUND;
}

STATIC_INLINE int jl_is_va_tuple(jl_datatype_t *t) JL_NOTSAFEPOINT
{
    assert(jl_is_tuple_type(t));
    size_t l = jl_svec_len(t->parameters);
    return (l>0 && jl_is_vararg(jl_tparam(t,l-1)));
}

// `Type{Union{}}` (a `TypeEq`) is laid out as the singleton `typeof(Union{})`
// `DataType`. Code that inspects a field's declared type for layout purposes
// must use this normalized form, otherwise it sees a non-`DataType` kind.
STATIC_INLINE jl_value_t *normalize_typeofbottom_layout_alias(jl_value_t *ty JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    if (jl_typeofbottom_type != NULL && jl_is_typeeq(ty) && jl_typeeq_T(ty) == jl_bottom_type)
        return (jl_value_t*)jl_typeofbottom_type;
    return ty;
}

STATIC_INLINE size_t jl_vararg_length(jl_value_t *v) JL_NOTSAFEPOINT
{
    assert(jl_is_vararg(v));
    jl_value_t *len = jl_unwrap_vararg_num(v);
    assert(jl_is_long(len));
    return jl_unbox_long(len);
}

STATIC_INLINE jl_vararg_kind_t jl_va_tuple_kind(jl_datatype_t *t) JL_NOTSAFEPOINT
{
    t = (jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)t);
    assert(jl_is_tuple_type(t));
    size_t l = jl_svec_len(t->parameters);
    if (l == 0)
        return JL_VARARG_NONE;
    return jl_vararg_kind(jl_tparam(t,l-1));
}

// -- init.c -- //

void jl_init_types(void) JL_CANSAFEPOINT JL_GC_DISABLED;
void jl_init_flisp(void) JL_NOTSAFEPOINT;
void jl_init_common_symbols(void) JL_NOTSAFEPOINT;
void jl_init_primitives(void) JL_CANSAFEPOINT JL_GC_DISABLED;
void jl_init_llvm(void) JL_CANSAFEPOINT;
void jl_init_runtime_ccall(void) JL_NOTSAFEPOINT;
void jl_init_intrinsic_functions(void) JL_CANSAFEPOINT JL_GC_DISABLED;
void jl_init_intrinsic_properties(void) JL_GC_DISABLED JL_NOTSAFEPOINT;
void jl_init_staticdata(void) JL_NOTSAFEPOINT;
// TypeApp: immutable struct with head::Any, param::Any
// Represents a single lazy type application step (like UnionAll for where bindings).
typedef struct JL_GC_TRACKED_TYPE {
    JL_DATA_TYPE
    jl_value_t *head;
    jl_value_t *param;
} jl_typeapp_t;

JL_DLLEXPORT jl_value_t *jl_resolve_typegroup(jl_module_t *module, jl_svec_t *typevars, jl_svec_t *struct_infos, jl_svec_t *old_types) JL_CANSAFEPOINT;
// Type predicate for TypeApp (inline: called per type node on hot type-query paths)
STATIC_INLINE int jl_is_typeapp(jl_value_t *v) JL_NOTSAFEPOINT
{
    // TypeApp has no small type tag, so its tag is the type pointer itself
    return jl_typetagis(v, jl_typeapp_type) && jl_typeapp_type != NULL;
}

// Structural traversal of a type term, shared by the predicates that look for
// something in a type (free or bound typevars, a typename, an occurrence of a
// variable in some kind of position, ...). Each predicate is a visitor, called
// on every node reachable from the root through Union/Intersect components,
// UnionAll binder bounds (except the trivial `Union{}` and `Any`) and bodies,
// datatype parameters, `Vararg` element and length, `Type{}`/`TypeEgal{}`
// parameters and `TypeApp` head and parameter; the bounds of a typevar node
// are not entered. `pos` says how the node was
// reached (`JL_WALK_*` flags, accumulated along the path) and `binders` lists
// the UnionAll vars bound on that path, innermost first. The visitor returns 0
// to descend into the node, a positive value to stop the walk (which returns
// it), or a negative value to skip the node's subterms.
enum jl_type_walk_pos {
    JL_WALK_PARAM     = 1 << 0, // under a parameter: of a datatype, `Type{}`, `TypeEgal{}` or `TypeApp`, or a `Vararg` element or length
    JL_WALK_INVARIANT = 1 << 1, // under an invariant parameter: any of those but a Tuple parameter or `Vararg` element
    JL_WALK_VARARG    = 1 << 2, // under a `Vararg` element type
    JL_WALK_TYPEEGAL  = 1 << 3, // under a `TypeEgal{}` parameter
    JL_WALK_UNIONALL  = 1 << 4, // under the bounds or body of a UnionAll met during the walk
    JL_WALK_UB        = 1 << 5, // under the upper bound of a UnionAll met during the walk
    JL_WALK_LB        = 1 << 6, // under the lower bound of a UnionAll met during the walk
};
typedef int (*jl_type_visit_t)(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT;

// One node of the walk. `walk` is the specialized walker the node's subterms
// recurse into: `JL_TYPE_WALKER` passes itself and its visitor as constants,
// so once this body is inlined there both calls are direct (and the visitor
// inlined), as fast as a hand-written traversal.
FORCE_INLINE int jl_type_walk_node(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx,
                                   jl_type_visit_t visit, jl_type_visit_t walk) JL_NOTSAFEPOINT
{
    while (1) {
        int r = visit(t, pos, binders, ctx);
        if (r != 0)
            return r > 0 ? r : 0;
        if (jl_is_datatype(t)) {
            jl_datatype_t *dt = (jl_datatype_t*)t;
            size_t i, np = jl_nparams(dt);
            if (np == 0)
                return 0;
            pos |= JL_WALK_PARAM | (jl_is_tuple_type(t) ? 0 : JL_WALK_INVARIANT);
            for (i = 0; i + 1 < np; i++) {
                r = walk(jl_tparam(dt, i), pos, binders, ctx);
                if (r)
                    return r;
            }
            t = jl_tparam(dt, np - 1);
        }
        else if (jl_is_typevar(t)) {
            return 0; // its bounds are not entered
        }
        else if (jl_is_uniontype(t) || jl_is_intersecttype(t)) {
            r = walk(((jl_uniontype_t*)t)->a, pos, binders, ctx);
            if (r)
                return r;
            t = ((jl_uniontype_t*)t)->b;
        }
        else if (jl_is_unionall(t)) {
            jl_unionall_t *ua = (jl_unionall_t*)t;
            pos |= JL_WALK_UNIONALL;
            if (ua->var->lb != jl_bottom_type) {
                r = walk(ua->var->lb, pos | JL_WALK_LB, binders, ctx);
                if (r)
                    return r;
            }
            if (ua->var->ub != (jl_value_t*)jl_any_type) {
                r = walk(ua->var->ub, pos | JL_WALK_UB, binders, ctx);
                if (r)
                    return r;
            }
            jl_typeenv_t *inner = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            inner->var = ua->var;
            inner->val = NULL;
            inner->prev = binders;
            binders = inner;
            t = ua->body;
        }
        else if (jl_is_vararg(t)) {
            jl_vararg_t *vm = (jl_vararg_t*)t;
            if (vm->N) {
                r = walk(vm->N, pos | JL_WALK_PARAM | JL_WALK_INVARIANT, binders, ctx);
                if (r)
                    return r;
            }
            if (!vm->T)
                return 0;
            pos |= JL_WALK_PARAM | JL_WALK_VARARG;
            t = vm->T;
        }
        else if (jl_is_typeeq(t)) {
            pos |= JL_WALK_PARAM | JL_WALK_INVARIANT;
            t = ((jl_typeeq_t*)t)->T;
        }
        else if (jl_is_typeegal(t)) {
            pos |= JL_WALK_PARAM | JL_WALK_INVARIANT | JL_WALK_TYPEEGAL;
            t = ((jl_typeeq_t*)t)->T;
        }
        else if (jl_is_typeapp(t)) {
            // a deferred application: nothing can be substituted into it, so
            // treat both parts as invariant parameters
            jl_typeapp_t *ta = (jl_typeapp_t*)t;
            pos |= JL_WALK_PARAM | JL_WALK_INVARIANT;
            r = walk(ta->head, pos, binders, ctx);
            if (r)
                return r;
            t = ta->param;
        }
        else {
            return 0; // a plain parameter value
        }
    }
}

// allocate a UnionAll node (no normalization or validation: see `jl_type_unionall`)
JL_DLLEXPORT jl_value_t *jl_new_unionall(jl_tvar_t *var, jl_value_t *body) JL_CANSAFEPOINT;

// a memoized `UnionAll` fact (`JL_UNIONALL_*` bit pair): 1 or 0 when known, -1 if
// not computed yet
STATIC_INLINE int jl_unionall_flag(jl_unionall_t *u, uint32_t known, uint32_t bit) JL_NOTSAFEPOINT
{
    uint32_t f = jl_atomic_load_relaxed(&u->flags);
    return (f & known) ? (f & bit) != 0 : -1;
}

// record a computed `UnionAll` fact (racing writers store the same value)
STATIC_INLINE int jl_unionall_set_flag(jl_unionall_t *u, uint32_t known, uint32_t bit, int value) JL_NOTSAFEPOINT
{
    jl_atomic_fetch_or_relaxed(&u->flags, known | (value ? bit : 0));
    return value;
}

// is `t` known, without walking it, to have no free typevars? (a datatype's
// flag, or a UnionAll's memo once computed.) A walk looking for occurrences
// of variables bound outside `t` may skip such a subterm.
STATIC_INLINE int jl_is_known_closed(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(t))
        return !((jl_datatype_t*)t)->hasfreetypevars;
    return jl_is_unionall(t) &&
        jl_unionall_flag((jl_unionall_t*)t, JL_UNIONALL_FREEVARS_KNOWN, JL_UNIONALL_FREEVARS) == 0;
}

// define `static int name(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx)`,
// the walk with the visitor `visit`; start it as `name(t, 0, NULL, ctx)`
#define JL_TYPE_WALKER(name, visit) \
    static int name(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT \
    { \
        return jl_type_walk_node(t, pos, binders, ctx, visit, name); \
    }

// Floating-point control state (rounding mode, exception masks, flush-to-zero,
// etc.) is saved per task at switch-out and restored at switch-in, so
// that it behaves as task-local rather than thread-local state, and the
// runtime switches to the default state while it runs inference, LLVM codegen
// or finalizers. Only the control bits are preserved, so we can mask off the others.
// The libc fegetenv/fesetenv routines are avoided for this purpose: they go through the
// microcoded fnstenv/fldenv instructions on x86 and alone cost about as much as a task
// switch, whereas accessing the control registers directly costs a few nanoseconds.
#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    uint32_t mxcsr;
    uint16_t x87cw;
    __asm__ volatile ("stmxcsr %0\n\tfnstcw %1" : "=m"(mxcsr), "=m"(x87cw));
    // bits 0-5 of mxcsr are the exception status flags, so we can mask those off
    return ((uint64_t)x87cw << 32) | (mxcsr & ~(uint32_t)0x3f);
}
static inline void jl_fpctrl_set(uint64_t fpctrl) JL_NOTSAFEPOINT
{
    uint32_t mxcsr = (uint32_t)fpctrl;
    uint16_t x87cw = (uint16_t)(fpctrl >> 32);
    __asm__ volatile ("ldmxcsr %0\n\tfldcw %1" :: "m"(mxcsr), "m"(x87cw));
}
// the architectural reset state: round to nearest, all exceptions masked,
// no flush-to-zero or denormals-are-zero, x87 extended precision (`fninit`).
// The Windows C runtime starts threads at 53-bit x87 precision (0x27f)
// instead; the extended setting is kept here since mingw `long double` is the
// 80-bit type and expects it.
#define JL_FPCTRL_DEFAULT (((uint64_t)0x37f << 32) | 0x1f80)
#elif defined(_CPU_AARCH64_)
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    uint64_t fpcr;
    __asm__ volatile ("mrs %0, fpcr" : "=r"(fpcr));
    return fpcr;
}
static inline void jl_fpctrl_set(uint64_t fpcr) JL_NOTSAFEPOINT
{
    __asm__ volatile ("msr fpcr, %0" :: "r"(fpcr));
}
// the architectural reset state: round to nearest, no traps, no flush-to-zero,
// no default NaN
#define JL_FPCTRL_DEFAULT ((uint64_t)0)
// `mrs fpcr` is 1 cycle while `msr fpcr` is 11 cycles on Apple Firestorm and
// may flush the pipeline when the value changes on Cortex cores, so a restore
// compares first
#define JL_FPCTRL_GUARDED_RESTORE
#elif defined(_CPU_ARM_)
// FPSCR: bits 8-26 are control (exception trap enables, Len/Stride, FZ16,
// RMode, FZ, DN, AHP); bits 0-7 (cumulative exception flags), bit 27 (QC, the
// cumulative saturation flag) and bits 28-31 (NZCV) are status
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    uint32_t fpscr;
    __asm__ volatile ("vmrs %0, fpscr" : "=r"(fpscr));
    return fpscr & 0x07ffff00u;
}
static inline void jl_fpctrl_set(uint64_t fpctrl) JL_NOTSAFEPOINT
{
    uint32_t fpscr = (uint32_t)fpctrl;
    __asm__ volatile ("vmsr fpscr, %0" :: "r"(fpscr));
}
// the architectural reset state: round to nearest, no traps, no flush-to-zero
#define JL_FPCTRL_DEFAULT ((uint64_t)0)
#elif defined(_CPU_RISCV64_)
// only the rounding mode (frm) is control state: fflags are status, and the
// architecture has no exception trap enables
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    uint64_t frm;
    __asm__ volatile ("csrr %0, frm" : "=r"(frm));
    return frm;
}
static inline void jl_fpctrl_set(uint64_t frm) JL_NOTSAFEPOINT
{
    __asm__ volatile ("csrw frm, %0" :: "r"(frm));
}
// round to nearest, ties to even
#define JL_FPCTRL_DEFAULT ((uint64_t)0)
#elif defined(_CPU_PPC64_)
// FPSCR: the low byte holds the binary control bits (RN, NI and the
// VE/OE/UE/ZE/XE exception enables) and bits 32-34 of the 64-bit register
// hold DRN, the decimal rounding mode; everything else is status (sticky
// exception bits and FPRF).
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    uint64_t fpscr;
    __asm__ volatile ("mffs %0" : "=f"(fpscr));
    return fpscr & (0xffull | (0x7ull << 32));
}
static inline void jl_fpctrl_set(uint64_t fpscr) JL_NOTSAFEPOINT
{
    __asm__ volatile ("mtfsf 255, %0, 1, 0" :: "f"(fpscr));
}
// the architectural reset state: round to nearest, no exception enables
#define JL_FPCTRL_DEFAULT ((uint64_t)0)
#else
// generic fallback through the libc environment, which carries the status
// flags as well and must fit in the task field
#include <fenv.h>
static_assert(sizeof(fenv_t) <= sizeof(uint64_t), "fenv_t does not fit in the fpctrl task field; add a port above");
static inline uint64_t jl_fpctrl_get(void) JL_NOTSAFEPOINT
{
    fenv_t env;
    uint64_t fpctrl = 0;
    fegetenv(&env);
    memcpy(&fpctrl, &env, sizeof(env));
    return fpctrl;
}
static inline void jl_fpctrl_set(uint64_t fpctrl) JL_NOTSAFEPOINT
{
    fenv_t env;
    memcpy(&env, &fpctrl, sizeof(env));
    fesetenv(&env);
}
static inline void jl_fpctrl_set_default(void) JL_NOTSAFEPOINT
{
    fesetenv(FE_DFL_ENV);
}
#endif

#ifdef JL_FPCTRL_DEFAULT
static inline void jl_fpctrl_set_default(void) JL_NOTSAFEPOINT
{
    jl_fpctrl_set(JL_FPCTRL_DEFAULT);
}
#endif

// Restore a previously saved control state.
//
// Whether to compare with the current state first depends on the relative cost of the read
// and the write. For example, On x86 it is not guarded: the costs are inverted between
// Intel and AMD (per uops.info), with `stmxcsr` a 15-cycle microcoded instruction and
// `ldmxcsr` 1-2 cycles on AMD Zen, versus 1 cycle and 3-6 cycles on Intel, so a guard would
// cost about 5 ns per switch on Zen to save at most 1-2 ns on Intel, and the write costs
// the same whether or not the value changes. Architectures where the read is cheap and the
// write is the expensive one define `JL_FPCTRL_GUARDED_RESTORE` instead.
static inline void jl_fpctrl_restore(uint64_t fpctrl) JL_NOTSAFEPOINT
{
#ifdef JL_FPCTRL_GUARDED_RESTORE
    if (jl_fpctrl_get() == fpctrl)
        return;
#endif
    jl_fpctrl_set(fpctrl);
}

// Runtime code that enters Julia internals or LLVM (type inference, codegen and the JIT,
// finalizers) must run under the default control state. Otherwise an exception unmasked by
// the user (`feenableexcept`) traps inside the compiler (#63570), a non-default rounding
// mode changes what inference constant-folds, and LLVM's own floating-point heuristics
// (e.g. spill weights) see different values. This mirrors the errno handling at the
// inference and finalizer sites.
static inline uint64_t jl_fpctrl_enter_default(void) JL_NOTSAFEPOINT
{
    uint64_t saved = jl_fpctrl_get();
    jl_fpctrl_set_default();
    return saved;
}

void jl_init_tasks(void) JL_GC_DISABLED JL_NOTSAFEPOINT;
void jl_init_stack_limits(int ismaster, void **stack_hi, void **stack_lo) JL_NOTSAFEPOINT;
jl_task_t *jl_init_root_task(jl_ptls_t ptls, void *stack_lo, void *stack_hi) JL_CANSAFEPOINT;
void jl_init_serializer(void) JL_CANSAFEPOINT;
void jl_init_uv(void) JL_NOTSAFEPOINT;
void jl_init_box_caches(void) JL_NOTSAFEPOINT;
int jl_adopt_image_constants(jl_image_buf_t buf) JL_CANSAFEPOINT;
void jl_set_symtab(jl_sym_t *root) JL_NOTSAFEPOINT;
// The order of the symbol table's search tree, a strict total order: compares the name `str` of
// length `len`, whose hash is `h`, with `sym`, by hash, then by name
STATIC_INLINE int jl_symbol_order(uintptr_t h, const char *str, size_t len, jl_sym_t *sym) JL_NOTSAFEPOINT
{
    if (h != sym->hash)
        return h < sym->hash ? -1 : 1;
    const char *name = jl_symbol_name(sym);
    int x = strncmp(str, name, len);
    return x != 0 ? x : name[len] == 0 ? 0 : -1; // a prefix of `name` comes first
}
JL_DLLEXPORT void jl_init_options(void) JL_NOTSAFEPOINT;

extern JL_DLLEXPORT const int jl_tls_elf_support;
void jl_init_threading(void) JL_NOTSAFEPOINT;
void jl_start_threads(void) JL_CANSAFEPOINT;

// Whether the GC is running
extern uv_mutex_t safepoint_lock;
extern char *jl_safepoint_pages;
STATIC_INLINE int jl_addr_is_safepoint(uintptr_t addr)
{
    uintptr_t safepoint_addr = (uintptr_t)jl_safepoint_pages;
    return addr >= safepoint_addr && addr < safepoint_addr + jl_page_size * 4;
}
extern _Atomic(uint32_t) jl_gc_running;
extern _Atomic(uint32_t) jl_gc_disable_counter;
// All the functions are safe to be called from within a signal handler
// provided that the thread will not be interrupted by another asynchronous
// signal.
// Initialize the safepoint
void jl_safepoint_init(void) JL_NOTSAFEPOINT;
// Start the GC, return `1` if the thread should be running the GC.
// Otherwise, the thread will wait in this function until the GC finishes on
// another thread and return `0`.
// The caller should have saved the `gc_state` and set it to `WAITING`
// before calling this function. If the calling thread is to run the GC,
// it should also wait for the mutator threads to hit a safepoint **AFTER**
// this function returns
int jl_safepoint_start_gc(jl_task_t *ct) JL_CANSAFEPOINT;
// Like `jl_safepoint_start_gc`, but for a GC worker thread (no `ptls`/`ct` of its own), for GC
// implementations that don't drive GCs from mutator threads. The caller must guarantee it is
// the only such caller for the current pause.
void jl_safepoint_start_gc_from_gc_thread(void) JL_NOTSAFEPOINT;
// Can only be called by the thread that have got a `1` return value from
// `jl_safepoint_start_gc()` (or that called `jl_safepoint_start_gc_from_gc_thread()`). This
// disables the safepoint (for GC) and wakes up waiting threads if there's any.
// The caller should restore `gc_state` **AFTER** calling this function.
void jl_safepoint_end_gc(void) JL_CANSAFEPOINT;
// Wait for the GC to finish
// This function does **NOT** modify the `gc_state` to inform the GC thread
// The caller should set it **BEFORE** calling this function.
void jl_safepoint_wait_gc(jl_task_t *ct) JL_NOTSAFEPOINT;
void jl_safepoint_wait_thread_resume(jl_task_t *ct) JL_NOTSAFEPOINT;
void jl_safepoint_take_sleep_lock(jl_ptls_t ptls) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
void jl_safepoint_exclude_gc_begin(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER;
void jl_safepoint_exclude_gc_end(void) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
void jl_wake_libuv(void) JL_NOTSAFEPOINT;
void jl_init_signal_watchers(uv_async_cb cb);
void jl_wake_signal_watchers(void) JL_NOTSAFEPOINT;
void jl_wake_io_loop_thread(void) JL_NOTSAFEPOINT;
void jl_send_abandon_signal(int16_t tid) JL_NOTSAFEPOINT;
int jl_abandon_try_commit(jl_ptls_t ptls) JL_NOTSAFEPOINT;
void JL_NORETURN jl_abandon_task_cb(void) JL_CANSAFEPOINT;

void jl_set_pgcstack(jl_gcframe_t **) JL_NOTSAFEPOINT;
#if defined(_OS_WINDOWS_)
typedef DWORD jl_pgcstack_key_t;
#elif defined(_OS_DARWIN_)
typedef pthread_key_t jl_pgcstack_key_t;
#else
typedef jl_gcframe_t ***(*jl_pgcstack_key_t)(void) JL_NOTSAFEPOINT;
#endif
JL_DLLEXPORT void jl_pgcstack_getkey(jl_get_pgcstack_func_t *f, jl_pgcstack_key_t *k) JL_NOTSAFEPOINT;

#if !defined(_OS_WINDOWS_) && !defined(__APPLE__) && !defined(JL_DISABLE_LIBUNWIND)
extern pthread_mutex_t in_signal_lock;
#endif

void jl_set_gc_and_wait(jl_task_t *ct) JL_CANSAFEPOINT;
void jl_gc_safe_enter_from_nonmutator(jl_ptls_t ptls) JL_CANSAFEPOINT_LEAVE;

// Query if this object is perm-allocated in an image.
JL_DLLEXPORT uint8_t jl_object_in_image(jl_value_t* v) JL_NOTSAFEPOINT;
// Objects in the sysimage occupy (jl_sysimage_start, jl_sysimage_start + jl_sysimage_size];
// the range is empty until the sysimage is loaded.
extern uintptr_t jl_sysimage_start;
extern uintptr_t jl_sysimage_size;
// Package images whose heap is read from a .ji are mapped in
// [jl_pkgimage_range_start, jl_pkgimage_range_start + jl_pkgimage_range_size),
// which holds nothing else. The size is 0 where no range could be reserved.
extern uintptr_t jl_pkgimage_range_start;
extern uintptr_t jl_pkgimage_range_size;
// The linkage blob (image) owning `v`, or -1 for an object of no image.
JL_DLLEXPORT size_t jl_external_blob_index(jl_value_t *v) JL_NOTSAFEPOINT;
// The world in which `blob` activated its methods if it is `image`, the sysimage, or a dependency of `image`, else 0.
JL_DLLEXPORT size_t jl_linkage_blob_dep_world(size_t image, size_t blob) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_linkage_blob_deps_replaced(size_t image) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_linkage_blob_deps_replaced_locked(size_t image) JL_CANSAFEPOINT;
int jl_image_binding_replaced(jl_module_t *m, size_t new_world) JL_NOTSAFEPOINT;
// The world since which every method on the typenames of `sig` in `mt` came from `image` or one of its dependencies, else 0.
JL_DLLEXPORT size_t jl_sig_contributors_world(jl_value_t *sig, jl_methtable_t *mt, size_t image) JL_CANSAFEPOINT;
void jl_method_table_activate_with_record(jl_method_t *method, jl_array_t *record, size_t image, jl_array_t *deferred) JL_CANSAFEPOINT;
// The ext_backinterferences of a method: It is the back direction of `interferences`, computed for external methods during incremental precompile.
JL_DLLEXPORT jl_value_t *jl_get_ext_backinterferences(jl_method_t *method) JL_NOTSAFEPOINT;
extern JL_DLLEXPORT jl_genericmemory_t *jl_ext_backinterferences JL_GLOBALLY_ROOTED;
// GC configuration baked into generated code; must match between an image and the runtime that loads it.
JL_DLLEXPORT const char *jl_gc_image_abi(void) JL_NOTSAFEPOINT;

// the first argument to jl_idtable_rehash is used to return a value
// make sure it is rooted if it is used after the function returns
JL_DLLEXPORT jl_genericmemory_t *jl_idtable_rehash(jl_genericmemory_t *a, size_t newsz) JL_CANSAFEPOINT;
_Atomic(jl_value_t*) *jl_table_peek_bp(jl_genericmemory_t *a, jl_value_t *key) JL_NOTSAFEPOINT;

JL_DLLEXPORT jl_method_t *jl_new_method_uninit(jl_module_t*) JL_CANSAFEPOINT;

// must match Core.set_edition and Core.get_edition
#define OLDEST_EDITION (((uint32_t)1 << 16) | ((uint32_t)13))
#define BOOTSTRAP_EDITION (((uint32_t)1 << 16) | ((uint32_t)14))

jl_module_t *jl_new_module_(jl_sym_t *name, jl_module_t *parent, uint32_t edition, uint8_t default_using_core, uint8_t self_name) JL_CANSAFEPOINT;
jl_module_t *jl_add_standard_imports(jl_module_t *m) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_methtable_t *jl_new_method_table(jl_sym_t *name, jl_module_t *module) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_methcache_t *jl_new_method_cache(void) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_get_specialization1(jl_tupletype_t *types JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT;
jl_method_instance_t *jl_get_specialized(jl_method_t *m, jl_value_t *types, jl_svec_t *sp) JL_CANSAFEPOINT JL_PROPAGATES_ROOT;
JL_DLLEXPORT jl_value_t *jl_rettype_inferred(jl_value_t *owner, jl_method_instance_t *li JL_PROPAGATES_ROOT, size_t min_world, size_t max_world) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_rettype_inferred_native(jl_method_instance_t *mi, size_t min_world, size_t max_world) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_method_compiled(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_methtable_lookup(jl_value_t *type, size_t world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;
JL_DLLEXPORT jl_method_instance_t *jl_specializations_get_linfo(
    jl_method_t *m JL_PROPAGATES_ROOT, jl_value_t *type, jl_svec_t *sparams) JL_CANSAFEPOINT;
jl_method_instance_t *jl_specializations_get_or_insert(jl_method_instance_t *mi_ins JL_PROPAGATES_ROOT) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_method_instance_add_backedge(jl_method_instance_t *callee, jl_value_t *invokesig, jl_code_instance_t *caller) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_method_table_add_backedge(jl_value_t *typ, jl_code_instance_t *caller) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_mi_cache_insert(jl_method_instance_t *mi,
                                     jl_code_instance_t *ci JL_ROOTED_BY_ARG(0) JL_MAYBE_UNROOTED) JL_CANSAFEPOINT;
JL_DLLEXPORT int jl_mi_try_insert(jl_method_instance_t *mi,
                                   jl_code_instance_t *expected_ci,
                                   jl_code_instance_t *ci JL_ROOTED_BY_ARG(0) JL_MAYBE_UNROOTED) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_cached_uninferred(jl_code_instance_t *codeinst JL_PROPAGATES_ROOT, size_t world);
JL_DLLEXPORT jl_code_instance_t *jl_cache_uninferred(jl_method_instance_t *mi JL_PROPAGATES_ROOT, jl_code_instance_t *checked, size_t world, jl_code_instance_t *newci JL_MAYBE_UNROOTED) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_code_instance_t *jl_new_codeinst_for_uninferred(jl_method_instance_t *mi, jl_code_info_t *src) JL_CANSAFEPOINT;
JL_DLLEXPORT extern jl_value_t *(*const jl_rettype_inferred_addr)(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t min_world, size_t max_world) JL_NOTSAFEPOINT;

JL_DLLEXPORT void jl_force_trace_compile_timing_enable(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_force_trace_compile_timing_disable(void) JL_NOTSAFEPOINT;

JL_DLLEXPORT void jl_force_trace_dispatch_enable(void);
JL_DLLEXPORT void jl_force_trace_dispatch_disable(void);

JL_DLLEXPORT void jl_tag_newly_inferred_enable(void);
JL_DLLEXPORT void jl_tag_newly_inferred_disable(void);

JL_DLLEXPORT uint32_t jl_module_next_counter(jl_module_t *m) JL_NOTSAFEPOINT;
jl_tupletype_t *arg_type_tuple(jl_value_t *arg1, jl_value_t **args, size_t nargs) JL_CANSAFEPOINT;

JL_DLLEXPORT int jl_has_meta(jl_array_t *body, jl_sym_t *sym) JL_NOTSAFEPOINT;

//--------------------------------------------------
// Backtraces

// Backtrace buffers:
//
// A backtrace buffer conceptually contains a stack of instruction pointers
// ordered from the inner-most frame to the outermost. We store them in a
// special raw format for two reasons:
//
//   * Efficiency: Every `throw()` must populate the trace so it must be as
//     efficient as possible.
//   * Signal safety: For signal-based exceptions such as StackOverflowError
//     the trace buffer needs to be filled from a signal handler where most
//     operations are not allowed (including malloc) so we choose a flat
//     preallocated buffer.
//
// The raw buffer layout contains "frame entries" composed of one or several
// values of type `jl_bt_element_t`. From the point of view of the GC, an entry
// is either:
//
// 1. A single instruction pointer to native code, not GC-managed.
// 2. An "extended entry": a mixture of raw data and pointers to julia objects
//    which must be treated as GC roots.
//
// A single extended entry is serialized using multiple elements from the raw
// buffer; if `e` is the pointer to the first slot we have:
//
//   e[0]  JL_BT_NON_PTR_ENTRY  - Special marker to distinguish extended entries
//   e[1]  descriptor           - A bit packed uintptr_t containing a tag and
//                                the number of GC- managed and non-managed values
//   e[2+j]                     - GC managed data
//   e[2+ngc+i]                 - Non-GC-managed data
//
// The format of `descriptor` is, from LSB to MSB:
//   0:2     ngc     Number of GC-managed pointers for this frame entry
//   3:5     nptr    Number of non-GC-managed buffer elements
//   6:9     tag     Entry type
//   10:...  header  Entry-specific header data
typedef struct _jl_bt_element_t {
    union {
        uintptr_t   uintptr; // Metadata or native instruction ptr
        jl_value_t* jlvalue; // Pointer to GC-managed value
    };
} jl_bt_element_t;

#define JL_BT_NON_PTR_ENTRY (((uintptr_t)0)-1)
// Maximum size for an extended backtrace entry (likely significantly larger
// than the actual size of 3-4 for an interpreter frame)
#define JL_BT_MAX_ENTRY_SIZE 16

STATIC_INLINE int jl_bt_is_native(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    return bt_entry[0].uintptr != JL_BT_NON_PTR_ENTRY;
}

// Extended backtrace entry header packing; the bit packing is done manually
// for precise layout control for interop with julia side.
STATIC_INLINE uintptr_t jl_bt_entry_descriptor(int ngc, int nptr,
                                               int tag, uintptr_t header) JL_NOTSAFEPOINT
{
    assert(((ngc & 0x7) == ngc) && ((nptr & 0x7) == nptr) && ((tag & 0xf) == tag));
    return (ngc & 0x7) | (nptr & 0x7) << 3 | (tag & 0xf) << 6 | header << 10;
}

// Unpacking of extended backtrace entry data
STATIC_INLINE size_t jl_bt_num_jlvals(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    assert(!jl_bt_is_native(bt_entry));
    return bt_entry[1].uintptr & 0x7;
}
STATIC_INLINE size_t jl_bt_num_uintvals(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    assert(!jl_bt_is_native(bt_entry));
    return (bt_entry[1].uintptr >> 3) & 0x7;
}
STATIC_INLINE int jl_bt_entry_tag(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    assert(!jl_bt_is_native(bt_entry));
    return (bt_entry[1].uintptr >> 6) & 0xf;
}
STATIC_INLINE uintptr_t jl_bt_entry_header(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    assert(!jl_bt_is_native(bt_entry));
    return bt_entry[1].uintptr >> 10;
}

// Return `i`th GC-managed pointer for extended backtrace entry
// The returned value is rooted for the lifetime of the parent exception stack.
STATIC_INLINE jl_value_t *jl_bt_entry_jlvalue(jl_bt_element_t *bt_entry, size_t i) JL_NOTSAFEPOINT
{
    return bt_entry[2 + i].jlvalue;
}

#define JL_BT_INTERP_FRAME_TAG    1  // An interpreter frame

// Number of bt elements in frame.
STATIC_INLINE size_t jl_bt_entry_size(jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    return jl_bt_is_native(bt_entry) ?
        1 : 2 + jl_bt_num_jlvals(bt_entry) + jl_bt_num_uintvals(bt_entry);
}

//------------------------------
// Stack walking and debug info lookup

// Function metadata arising from debug info lookup of instruction pointer
typedef struct {
    char *func_name;
    char *file_name;
    int line;
    // PC within the inlined frame's CodeInfo, or 0 if unavailable.
    // Carried in the DWARF column field by codegen (see `update_lineinfo` in codegen.cpp).
    int pc;
    jl_code_instance_t *ci;
    int fromC;
    int inlined;
} jl_frame_t;

#ifdef _OS_WINDOWS_
#include <dbghelp.h>
JL_DLLEXPORT EXCEPTION_DISPOSITION NTAPI __julia_personality(
        PEXCEPTION_RECORD ExceptionRecord, void *EstablisherFrame, PCONTEXT ContextRecord, void *DispatcherContext);
extern HANDLE hMainThread;
typedef CONTEXT bt_context_t;
#if defined(_CPU_X86_64_)
typedef CONTEXT bt_cursor_t;
#else
typedef struct {
    STACKFRAME_EX stackframe;
    CONTEXT context;
} bt_cursor_t;
#endif
extern JL_DLLEXPORT uv_mutex_t jl_dll_notify_lock;
extern JL_DLLEXPORT uv_mutex_t jl_in_stackwalk;
JL_DLLEXPORT void jl_profile_process_dll_events(void) JL_NOTSAFEPOINT;
#elif defined(JL_USE_FRAMEHOP)
#pragma GCC visibility push(default)
#  include "framehopunwind.h"
#pragma GCC visibility pop
#  ifdef _OS_DARWIN_
#    include <mach/thread_status.h>
#    ifdef _CPU_AARCH64_
typedef arm_thread_state64_t bt_context_t;
#    else
typedef x86_thread_state64_t bt_context_t;
#    endif
#  else
#    include <ucontext.h>
typedef ucontext_t bt_context_t;
#  endif
typedef fh_cursor bt_cursor_t;
void jl_unw_init_framehop(void) JL_NOTSAFEPOINT;
#elif !defined(JL_DISABLE_LIBUNWIND)
// This gives unwind only local unwinding options ==> faster code
#  define UNW_LOCAL_ONLY
#pragma GCC visibility push(default)
#  include <libunwind.h>
#pragma GCC visibility pop
typedef unw_context_t bt_context_t;
typedef unw_cursor_t bt_cursor_t;
#  if (!defined(SYSTEM_LIBUNWIND) || UNW_VERSION_MAJOR > 1 ||   \
       (UNW_VERSION_MAJOR == 1 && UNW_VERSION_MINOR != 0 && UNW_VERSION_MINOR != 1))
// Enable our memory manager only for libunwind with our patch or
// on a newer release
#    define JL_UNW_HAS_FORMAT_IP 1
#  endif
#else
// Unwinding is disabled
typedef int bt_context_t;
typedef int bt_cursor_t;
#endif
size_t rec_backtrace(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT;
// Record backtrace from a signal handler. `ctx` is the context of the code
// which was asynchronously interrupted.
size_t rec_backtrace_ctx(jl_bt_element_t *bt_data, size_t maxsize, bt_context_t *ctx,
                         jl_gcframe_t *pgcstack) JL_NOTSAFEPOINT;
#ifdef LLVMLIBUNWIND
size_t rec_backtrace_ctx_dwarf(jl_bt_element_t *bt_data, size_t maxsize, bt_context_t *ctx, jl_gcframe_t *pgcstack) JL_NOTSAFEPOINT;
#endif
JL_DLLEXPORT jl_value_t *jl_get_backtrace(void) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_backtrace_from_here(int returnsp, int skip) JL_CANSAFEPOINT;
void jl_fprint_critical_error(ios_t *t, int sig, int si_code, bt_context_t *context, jl_task_t *ct) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_raise_debugger(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_print_task_backtraces(int show_done) JL_NOTSAFEPOINT;
void jl_fprint_native_codeloc(ios_t *s, uintptr_t ip) JL_NOTSAFEPOINT;
void jl_fprint_bt_entry_codeloc(ios_t *s, jl_bt_element_t *bt_data) JL_NOTSAFEPOINT;
void jl_thread_resume(int tid) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE;
int jl_thread_suspend(int16_t tid, bt_context_t *ctx) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1);

// *to is NULL or malloc'd pointer, from is allowed to be NULL
STATIC_INLINE char *jl_copy_str(char **to, const char *from) JL_NOTSAFEPOINT
{
    if (!from) {
        free(*to);
        *to = NULL;
        return NULL;
    }
    size_t len = strlen(from) + 1;
    *to = (char*)realloc_s(*to, len);
    memcpy(*to, from, len);
    return *to;
}

JL_DLLEXPORT size_t jl_capture_interp_frame(jl_bt_element_t *bt_data,
        void *frameend, size_t space_remaining) JL_NOTSAFEPOINT;

//--------------------------------------------------
// Exception stack access and manipulation

// Exception stack: a stack of pairs of (exception,raw_backtrace).
// The stack may be traversed and accessed with the functions below.
struct JL_GC_TRACKED_TYPE _jl_excstack_t { // typedef in julia.h
    size_t top;
    size_t reserved_size;
    // Pack all stack entries into a growable buffer to amortize allocation
    // across repeated exception handling.
    // Layout: [bt_data1... bt_size1 exc1  bt_data2... bt_size2 exc2  ..]
    // jl_bt_element_t data[]; // Access with jl_excstack_raw
};

STATIC_INLINE jl_bt_element_t *jl_excstack_raw(jl_excstack_t *stack) JL_NOTSAFEPOINT
{
    return (jl_bt_element_t*)(stack + 1);
}

// Exception stack access
STATIC_INLINE jl_value_t *jl_excstack_exception(jl_excstack_t *stack JL_PROPAGATES_ROOT,
                                                size_t itr) JL_NOTSAFEPOINT
{
    return jl_excstack_raw(stack)[itr-1].jlvalue;
}
STATIC_INLINE size_t jl_excstack_bt_size(jl_excstack_t *stack, size_t itr) JL_NOTSAFEPOINT
{
    return jl_excstack_raw(stack)[itr-2].uintptr;
}
STATIC_INLINE jl_bt_element_t *jl_excstack_bt_data(jl_excstack_t *stack, size_t itr) JL_NOTSAFEPOINT
{
    return jl_excstack_raw(stack) + itr-2 - jl_excstack_bt_size(stack, itr);
}
// Exception stack iteration (start at itr=stack->top, stop at itr=0)
STATIC_INLINE size_t jl_excstack_next(jl_excstack_t *stack, size_t itr) JL_NOTSAFEPOINT
{
    return itr-2 - jl_excstack_bt_size(stack, itr);
}
// Exception stack manipulation
void jl_push_excstack(jl_task_t *ct, jl_excstack_t **stack JL_REQUIRE_ROOTED_SLOT,
                      jl_value_t *exception JL_ROOTED_BY_ARG(1),
                      jl_bt_element_t *bt_data, size_t bt_size) JL_CANSAFEPOINT;

// System util to get maximum RSS
JL_DLLEXPORT size_t jl_maxrss(void) JL_NOTSAFEPOINT;

//--------------------------------------------------
// congruential random number generator
// for a small amount of thread-local randomness

//TODO: utilize https://github.com/openssl/openssl/blob/master/crypto/rand/rand_uniform.c#L13-L99
// for better performance, it does however require making users expect a 32bit random number.

STATIC_INLINE uint64_t cong(uint64_t max, uint64_t *seed) JL_NOTSAFEPOINT // Open interval [0, max)
{
    if (max < 2)
        return 0;
    uint64_t mask = ~(uint64_t)0;
    int zeros = __builtin_clzll(max);
    int bits = CHAR_BIT * sizeof(uint64_t) - zeros;
    mask = mask >> zeros;
    do {
        uint64_t value = 69069 * (*seed) + 362437;
        *seed = value;
        uint64_t x = value & mask;
        if (x < max) {
            return x;
        }
        int bits_left = zeros;
        while (bits_left >= bits) {
            value >>= bits;
            x = value & mask;
            if (x < max) {
                return x;
            }
            bits_left -= bits;
        }
    } while (1);
}

JL_DLLEXPORT uint64_t jl_rand(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_srand(uint64_t) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_init_rand(void) JL_NOTSAFEPOINT;

JL_DLLEXPORT extern void *jl_exe_handle;
#ifdef _OS_DARWIN_
#include <dlfcn.h>
// jl_macho_dlopen takes native RTLD_* flags. Its handles also work with
// the runtime's library lookup and close functions.
void *jl_macho_dlopen(const char *path, int flags, char *err, size_t errlen) JL_NOTSAFEPOINT;
void *jl_macho_dlsym(void *handle, const char *symbol) JL_NOTSAFEPOINT;
int jl_macho_dlclose(void *handle) JL_NOTSAFEPOINT;
int jl_macho_is_handle(void *handle) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_macho_dladdr(const void *addr, Dl_info *info) JL_NOTSAFEPOINT;
#endif

JL_DLLEXPORT extern void *jl_libjulia_handle;
JL_DLLEXPORT extern void *jl_libjulia_internal_handle;
JL_DLLEXPORT extern void *jl_RTLD_DEFAULT_handle;

#if defined(_OS_WINDOWS_)
JL_DLLEXPORT extern const char *jl_crtdll_basename;
JL_DLLEXPORT extern void *jl_ntdll_handle;
JL_DLLEXPORT extern void *jl_kernel32_handle;
JL_DLLEXPORT extern void *jl_crtdll_handle;
JL_DLLEXPORT extern void *jl_winsock_handle;
void win32_formatmessage(DWORD code, char *reason, int len) JL_NOTSAFEPOINT;
#endif

JL_DLLEXPORT void *jl_get_library_(const char *f_lib, int throw_err) JL_CANSAFEPOINT;
JL_DLLEXPORT void *jl_find_dynamic_library_by_addr(void *symbol, int throw_err, int close) JL_NOTSAFEPOINT;
#define jl_get_library(f_lib) jl_get_library_(f_lib, 1)
JL_DLLEXPORT void *jl_load_and_lookup(const char *f_lib, const char *f_name, _Atomic(void*) *hnd) JL_CANSAFEPOINT_ENTER_LEAVE;
JL_DLLEXPORT void *jl_lazy_load_and_lookup(jl_value_t *lib_val, jl_value_t *f_name) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_get_cfunction_trampoline(
    jl_value_t *fobj, jl_datatype_t *result, htable_t *cache, jl_svec_t *fill,
    void *(*init_trampoline)(void *tramp, void **nval),
    jl_unionall_t *env, jl_value_t **vals) JL_CANSAFEPOINT;
JL_DLLEXPORT void *jl_get_abi_converter(jl_task_t *ct, void *data) JL_CANSAFEPOINT;
JL_DLLIMPORT void *jl_jit_abi_converter(jl_task_t *ct, jl_abi_t from_abi, jl_code_instance_t *codeinst) JL_CANSAFEPOINT;


// Special filenames used to refer to internal julia libraries
#define JL_EXE_LIBNAME                  ((const char*)1)
#define JL_LIBJULIA_DL_LIBNAME          ((const char*)2)
#define JL_LIBJULIA_INTERNAL_DL_LIBNAME ((const char*)3)
JL_DLLEXPORT const char *jl_dlfind(const char *name);
JL_DLLEXPORT int jl_dlfind_internal(const char **f_lib, const char **f_name);

// -- Runtime intrinsics -- //
JL_DLLEXPORT const char *jl_intrinsic_name(int f) JL_NOTSAFEPOINT;
JL_DLLEXPORT unsigned jl_intrinsic_nargs(int f) JL_NOTSAFEPOINT;

STATIC_INLINE int is_valid_intrinsic_elptr(jl_value_t *ety)
{
    return ety == (jl_value_t*)jl_any_type || (jl_is_concrete_type(ety) && !jl_is_layout_opaque(((jl_datatype_t*)ety)->layout) && !jl_is_array_type(ety));
}
JL_DLLEXPORT jl_value_t *jl_bitcast(jl_value_t *ty, jl_value_t *v) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_pointerref(jl_value_t *p, jl_value_t *i, jl_value_t *align) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_pointerset(jl_value_t *p, jl_value_t *x, jl_value_t *align, jl_value_t *i);
JL_DLLEXPORT jl_value_t *jl_atomic_fence(jl_value_t *order, jl_value_t *syncscope);
JL_DLLEXPORT jl_value_t *jl_atomic_pointerref(jl_value_t *p, jl_value_t *order) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_atomic_pointerset(jl_value_t *p, jl_value_t *x, jl_value_t *order);
JL_DLLEXPORT jl_value_t *jl_atomic_pointerswap(jl_value_t *p, jl_value_t *x, jl_value_t *order) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_atomic_pointermodify(jl_value_t *p, jl_value_t *f, jl_value_t *x, jl_value_t *order) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_atomic_pointermodify_invoke(jl_value_t *p, jl_value_t *f, jl_value_t *x, jl_value_t *order, jl_value_t *op_target) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_atomic_pointerreplace(jl_value_t *p, jl_value_t *x, jl_value_t *expected, jl_value_t *success_order, jl_value_t *failure_order) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_cglobal(jl_value_t *v, jl_value_t *ty) JL_CANSAFEPOINT; // deprecated
JL_DLLEXPORT jl_value_t *jl_cglobal_auto(jl_value_t *v) JL_CANSAFEPOINT; // deprecated

JL_DLLEXPORT jl_value_t *jl_neg_int(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_add_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sub_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_mul_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sdiv_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_udiv_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_srem_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_urem_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_add_ptr(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sub_ptr(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_neg_float(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_add_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sub_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_mul_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_div_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_min_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_max_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_fma_float(jl_value_t *a, jl_value_t *b, jl_value_t *c) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_muladd_float(jl_value_t *a, jl_value_t *b, jl_value_t *c) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_eq_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ne_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_slt_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ult_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sle_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ule_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_eq_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ne_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_lt_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_le_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_fpiseq(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_not_int(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_and_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_or_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_xor_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_shl_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_lshr_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ashr_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_bswap_int(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ctpop_int(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_ctlz_int(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_cttz_int(jl_value_t *a) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_sext_int(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_zext_int(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_trunc_int(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sitofp(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_uitofp(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_fptoui(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_fptosi(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_fptrunc(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_fpext(jl_value_t *ty, jl_value_t *a) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_checked_sadd_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_uadd_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_ssub_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_usub_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_smul_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_umul_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_sdiv_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_udiv_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_srem_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_checked_urem_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_ceil_llvm(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_floor_llvm(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_trunc_llvm(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_rint_llvm(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sqrt_llvm(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_sqrt_llvm_fast(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_abs_float(jl_value_t *a) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_copysign_float(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_flipsign_int(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_have_fma(jl_value_t *a);
JL_DLLEXPORT jl_value_t *jl_cpu_supports(jl_value_t *feat);
JL_DLLEXPORT int jl_stored_inline(jl_value_t *el_type) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *(jl_array_data_owner)(jl_array_t *a);
JL_DLLEXPORT jl_array_t *jl_array_copy(jl_array_t *ary) JL_CANSAFEPOINT;
jl_genericmemory_t *jl_genericmemory_copy(jl_genericmemory_t *mem) JL_CANSAFEPOINT;
jl_genericmemory_t *jl_genericmemory_copy_slice(jl_genericmemory_t *mem, void *data, size_t len) JL_CANSAFEPOINT;
jl_genericmemoryref_t *jl_new_memoryref(jl_value_t *typ, jl_genericmemory_t *mem, void *data) JL_CANSAFEPOINT;
jl_value_t *jl_memoryrefget(jl_genericmemoryref_t m JL_PROPAGATES_ROOT, int isatomic) JL_CANSAFEPOINT;
jl_value_t *jl_memoryref_isassigned(jl_genericmemoryref_t m, int isatomic) JL_GLOBALLY_ROOTED;
jl_genericmemoryref_t jl_memoryrefindex(jl_genericmemoryref_t m JL_PROPAGATES_ROOT, size_t idx) JL_NOTSAFEPOINT;
void jl_memoryrefset(jl_genericmemoryref_t m, jl_value_t *v JL_ROOTED_BY_ARG(0) JL_MAYBE_UNROOTED, int isatomic) JL_CANSAFEPOINT;
void jl_memoryrefunset(jl_genericmemoryref_t m, int isatomic);
jl_value_t *jl_memoryrefswap(jl_genericmemoryref_t m, jl_value_t *v, int isatomic) JL_CANSAFEPOINT;
jl_value_t *jl_memoryrefmodify(jl_genericmemoryref_t m, jl_value_t *op, jl_value_t *v, int isatomic, jl_value_t *op_target) JL_CANSAFEPOINT;
jl_value_t *jl_memoryrefreplace(jl_genericmemoryref_t m, jl_value_t *expected, jl_value_t *v, int isatomic) JL_CANSAFEPOINT;
jl_value_t *jl_memoryrefsetonce(jl_genericmemoryref_t m, jl_value_t *v, int isatomic) JL_CANSAFEPOINT;

JL_DLLEXPORT uintptr_t jl_object_id_(uintptr_t tv, jl_value_t *v) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_set_next_task(jl_task_t *task) JL_NOTSAFEPOINT;

JL_DLLEXPORT uint16_t julia_double_to_half(double param) JL_NOTSAFEPOINT;
JL_DLLEXPORT uint16_t julia_float_to_half(float param) JL_NOTSAFEPOINT;
JL_DLLEXPORT float julia_half_to_float(uint16_t param) JL_NOTSAFEPOINT;
uint16_t julia_float_to_bfloat(float param) JL_NOTSAFEPOINT;
float julia_bfloat_to_float(uint16_t param) JL_NOTSAFEPOINT;


// -- synchronization utilities -- //

extern jl_mutex_t typecache_lock;
extern jl_mutex_t world_counter_lock;

// -- smallintset.c -- //

typedef uint_t (*smallintset_hash)(size_t val, jl_value_t *data);
typedef int (*smallintset_eq)(size_t val, const void *key, jl_value_t *data, uint_t hv);
ssize_t jl_smallintset_lookup(jl_genericmemory_t *cache, smallintset_eq eq, const void *key, jl_value_t *data, uint_t hv, int pop);

// An insert that probes further than this checks the load and doubles a table that is more
// than half full. 2 * log2(sz), capped below the max probe (16) of small tables.
STATIC_INLINE size_t jl_table_long_probe(size_t sz) JL_NOTSAFEPOINT
{
    size_t p = 2 * (size_t)__builtin_ctzll(sz);
    return sz <= 1024 && p > 8 ? 8 : p;
}
// the load is estimated from at most 1024 evenly spaced slots
#define jl_table_sample_stride(sz) ((sz) > 1024 ? (sz) / 1024 : 1)

// probe sequence, shared by lookup and insert
#define smallintset_max_probe(size) ((size) <= 1024 ? 16 : (size) >> 6)
#define smallintset_h2index(hv, sz) (size_t)((hv) & ((sz)-1))

FORCE_INLINE ssize_t smallintset_probe_(jl_genericmemory_t *cache, smallintset_eq eq JL_NOTSAFEPOINT, const void *key, jl_value_t *data, uint_t hv, int pop, size_t w) JL_NOTSAFEPOINT
{
    size_t sz = cache->length;
    size_t maxprobe = smallintset_max_probe(sz);
    size_t tombstone = w == 1 ? UINT8_MAX : w == 2 ? UINT16_MAX : UINT32_MAX;
    size_t index = smallintset_h2index(hv, sz);
    size_t orig = index;
    void *ix = cache->ptr;
    for (size_t iter = 0; iter <= maxprobe; iter++) {
        size_t val1 = w == 1 ? jl_atomic_load_acquire(&((_Atomic(uint8_t)*)ix)[index]) :
                      w == 2 ? jl_atomic_load_acquire(&((_Atomic(uint16_t)*)ix)[index]) :
                               jl_atomic_load_acquire(&((_Atomic(uint32_t)*)ix)[index]);
        if (val1 == 0)
            return -1;
        if (val1 != tombstone && eq(val1 - 1, key, data, hv)) {
            if (pop) { // replace with tombstone
                if (w == 1)
                    jl_atomic_store_release(&((_Atomic(uint8_t)*)ix)[index], UINT8_MAX);
                else if (w == 2)
                    jl_atomic_store_release(&((_Atomic(uint16_t)*)ix)[index], UINT16_MAX);
                else
                    jl_atomic_store_release(&((_Atomic(uint32_t)*)ix)[index], UINT32_MAX);
            }
            return val1 - 1;
        }
        index = (index + 1) & (sz - 1);
        if (index == orig)
            break;
    }
    return -1;
}

// `jl_smallintset_lookup` without the GC frame: if `eq` can safepoint, the caller must
// root `cache` (as `jl_smallintset_lookup` does). With a constant `eq` the comparison
// is inlined, and the index width is dispatched once.
FORCE_INLINE ssize_t smallintset_lookup_(jl_genericmemory_t *cache, smallintset_eq eq JL_NOTSAFEPOINT, const void *key, jl_value_t *data, uint_t hv, int pop) JL_NOTSAFEPOINT
{
    if (cache->length == 0)
        return -1;
    jl_value_t *el = (jl_value_t*)jl_typetagof(cache);
    if (el == jl_memory_uint8_type)
        return smallintset_probe_(cache, eq, key, data, hv, pop, 1);
    if (el == jl_memory_uint16_type)
        return smallintset_probe_(cache, eq, key, data, hv, pop, 2);
    if (el == jl_memory_uint32_type)
        return smallintset_probe_(cache, eq, key, data, hv, pop, 4);
    abort();
}

void jl_smallintset_insert(_Atomic(jl_genericmemory_t*) *pcache, jl_value_t *parent, smallintset_hash hash, size_t val, jl_value_t *data) JL_CANSAFEPOINT;
size_t jl_ordereddict_reserve(_Atomic(jl_genericmemory_t*) *pcache, jl_value_t *parent, size_t stride) JL_CANSAFEPOINT;
jl_genericmemory_t* smallintset_rehash(jl_genericmemory_t* a, smallintset_hash hash, jl_value_t *data, size_t newsz, size_t np) JL_CANSAFEPOINT;
void smallintset_empty(const jl_genericmemory_t *a) JL_NOTSAFEPOINT;

JL_DLLEXPORT jl_genericmemory_t *jl_idset_rehash(jl_genericmemory_t *keys, jl_genericmemory_t *idxs, size_t newsz) JL_CANSAFEPOINT;
JL_DLLEXPORT ssize_t jl_idset_peek_bp(jl_genericmemory_t *keys, jl_genericmemory_t *idxs, jl_value_t *key) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_idset_get(jl_genericmemory_t *keys JL_PROPAGATES_ROOT, jl_genericmemory_t *idxs, jl_value_t *key) JL_NOTSAFEPOINT;
size_t jl_idset_max(jl_genericmemory_t *keys) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_genericmemory_t *jl_idset_put_key(jl_genericmemory_t *keys, jl_value_t *key, size_t *max, ssize_t *newidx) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_genericmemory_t *jl_idset_put_idx(jl_genericmemory_t *keys, jl_genericmemory_t *idxs, ssize_t idx) JL_CANSAFEPOINT;
JL_DLLEXPORT ssize_t jl_idset_pop(jl_genericmemory_t *keys, jl_genericmemory_t *idxs, jl_value_t *key) JL_NOTSAFEPOINT;

// -- typemap.c -- //

void jl_typemap_insert(_Atomic(jl_typemap_t*) *cache, jl_value_t *parent,
        jl_typemap_entry_t *newrec, int8_t offs) JL_CANSAFEPOINT;
jl_typemap_entry_t *jl_typemap_alloc(
        jl_tupletype_t *type, jl_svec_t *guardsigs,
        jl_value_t *newvalue, size_t min_world, size_t max_world) JL_CANSAFEPOINT;

struct jl_typemap_assoc {
    // inputs
    jl_value_t *const types;
    size_t const world;
    // outputs
    jl_svec_t *env; // subtype env (initialize to null to perform intersection without an environment)
};

jl_typemap_entry_t *jl_typemap_assoc_by_type(
        jl_typemap_t *ml_or_cache JL_PROPAGATES_ROOT,
        struct jl_typemap_assoc *search,
        int8_t offs, uint8_t subtype) JL_CANSAFEPOINT;

jl_typemap_entry_t *jl_typemap_level_assoc_exact(jl_typemap_level_t *cache, jl_value_t *arg1, jl_value_t **args, size_t n, int8_t offs, size_t world) JL_CANSAFEPOINT;
jl_typemap_entry_t *jl_typemap_entry_assoc_exact(jl_typemap_entry_t *mn, jl_value_t *arg1, jl_value_t **args, size_t n, size_t world) JL_CANSAFEPOINT;
STATIC_INLINE jl_typemap_entry_t *jl_typemap_assoc_exact(
    jl_typemap_t *ml_or_cache JL_PROPAGATES_ROOT,
    jl_value_t *arg1, jl_value_t **args, size_t n, int8_t offs, size_t world) JL_CANSAFEPOINT
{
    // NOTE: This function is a huge performance hot spot!!
    if (jl_typeof(ml_or_cache) == (jl_value_t *)jl_typemap_entry_type) {
        return jl_typemap_entry_assoc_exact(
            (jl_typemap_entry_t *)ml_or_cache, arg1, args, n, world);
    }
    else if (jl_typeof(ml_or_cache) == (jl_value_t*)jl_typemap_level_type) {
        return jl_typemap_level_assoc_exact(
            (jl_typemap_level_t *)ml_or_cache, arg1, args, n, offs, world);
    }
    return NULL;
}
typedef int (*jl_typemap_visitor_fptr)(jl_typemap_entry_t *l, void *closure) JL_CANSAFEPOINT;
int jl_typemap_visitor(jl_typemap_t *a, jl_typemap_visitor_fptr fptr, void *closure) JL_CANSAFEPOINT;

struct JL_GC_TRACKED_TYPE typemap_intersection_env;
typedef int (*jl_typemap_intersection_visitor_fptr)(jl_typemap_entry_t *l, struct typemap_intersection_env *closure) JL_CANSAFEPOINT;
struct JL_GC_TRACKED_TYPE typemap_intersection_env {
    // input values
    jl_typemap_intersection_visitor_fptr const fptr; // fptr to call on a match
    jl_value_t *const type; // type to match
    jl_value_t *const va; // the tparam0 for the vararg in type, if applicable (or NULL)
    size_t search_bottom;
    // output values
    size_t min_valid;
    size_t max_valid;
    jl_value_t *ti; // intersection type
    jl_svec_t *env; // intersection env (initialize to null to perform intersection without an environment)
    int issubty;    // if `a <: b` is true in `intersect(a,b)`
    int emptiness_only; // if set, `ti` and `env` are not materialized (`ti` is only a
                        // nonempty/bottom placeholder); the callback may consume just
                        // the match verdict and `issubty`
    int (*entry_filter)(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure) JL_NOTSAFEPOINT;
                        // if set, entries for which this returns 0 are skipped before any intersection
};
int jl_typemap_intersection_visitor(jl_typemap_t *a, int offs, struct typemap_intersection_env *closure) JL_CANSAFEPOINT;
void typemap_bottom_search(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure) JL_CANSAFEPOINT;

// -- simplevector.c -- //

// check whether the specified number of arguments is compatible with the
// specified number of parameters of the tuple type
JL_DLLEXPORT int jl_tupletype_length_compat(jl_value_t *v, size_t nargs) JL_NOTSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_argtype_with_function(jl_value_t *f, jl_value_t *types0) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_argtype_with_function_type(jl_value_t *ft JL_MAYBE_UNROOTED, jl_value_t *types0) JL_CANSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_argtype_without_function(jl_value_t *ftypes) JL_CANSAFEPOINT;

JL_DLLEXPORT unsigned jl_special_vector_alignment(size_t nfields, jl_value_t *field_type) JL_CANSAFEPOINT;

void register_eh_frames(uint8_t *Addr, size_t Size) JL_NOTSAFEPOINT;
void deregister_eh_frames(uint8_t *Addr, size_t Size) JL_NOTSAFEPOINT;

STATIC_INLINE void *jl_get_frame_addr(void) JL_NOTSAFEPOINT
{
#ifdef __GNUC__
    return __builtin_frame_address(0);
#else
    void *dummy = NULL;
    // The mask is to suppress the compiler warning about returning
    // address of local variable
    return (void*)((uintptr_t)&dummy & ~(uintptr_t)15);
#endif
}

// Log `msg` to the current logger by calling CoreLogging.logmsg_shim() on the
// julia side. If any of module, group, id, file or line are NULL, these will
// be passed to the julia side as `nothing`.  If `kwargs` is NULL an empty set
// of keyword arguments will be passed.
void jl_log(int level, jl_value_t *module, jl_value_t *group, jl_value_t *id,
            jl_value_t *file, jl_value_t *line, jl_value_t *kwargs,
            jl_value_t *msg) JL_CANSAFEPOINT;

JL_DLLEXPORT int jl_isabspath(const char *in) JL_NOTSAFEPOINT;

// Commonly used symbols (jl_sym_t* values)
#define JL_COMMON_SYMBOLS(XX) \
    XX(acquire_release_sym) \
    XX(acquire_sym) \
    XX(aggressive_constprop_sym) \
    XX(aliasscope_sym) \
    XX(all_sym) \
    XX(as_sym) \
    XX(assign_sym) \
    XX(atom_sym) \
    XX(atomic_sym) \
    XX(block_sym) \
    XX(boundscheck_sym) \
    XX(call_sym) \
    XX(cfunction_sym) \
    XX(colon_sym) \
    XX(compile_sym) \
    XX(const_sym) \
    XX(copyast_sym) \
    XX(core_sym) \
    XX(coverageeffect_sym) \
    XX(do_sym) \
    XX(dot_sym) \
    XX(empty_sym) \
    XX(enter_sym) \
    XX(error_sym) \
    XX(escape_sym) \
    XX(eval_sym) \
    XX(exc_sym) \
    XX(export_sym) \
    XX(force_compile_sym) \
    XX(foreigncall_sym) \
    XX(foreignglobal_sym) \
    XX(gc_preserve_begin_sym) \
    XX(gc_preserve_end_sym) \
    XX(generated_only_sym) \
    XX(generated_sym) \
    XX(getfield_undefref_sym) \
    XX(global_sym) \
    XX(globalref_sym) \
    XX(goto_ifnot_sym) \
    XX(goto_sym) \
    XX(hygienicscope_sym) \
    XX(inbounds_sym) \
    XX(include_sym) \
    XX(incomplete_sym) \
    XX(inert_sym) \
    XX(infer_sym) \
    XX(inline_sym) \
    XX(invoke_modify_sym) \
    XX(invoke_sym) \
    XX(isdefined_sym) \
    XX(lambda_sym) \
    XX(latestworld_sym) \
    XX(leave_sym) \
    XX(line_sym) \
    XX(lineinfo_sym) \
    XX(list_sym) \
    XX(local_sym) \
    XX(loopinfo_sym) \
    XX(macrocall_sym) \
    XX(max_methods_sym) \
    XX(meta_sym) \
    XX(method_sym) \
    XX(module_sym) \
    XX(monotonic_sym) \
    XX(new_opaque_closure_sym) \
    XX(new_sym) \
    XX(newvar_sym) \
    XX(no_constprop_sym) \
    XX(noinline_sym) \
    XX(nospecialize_sym) \
    XX(nospecializeinfer_sym) \
    XX(not_atomic_sym) \
    XX(opaque_closure_method_sym) \
    XX(optlevel_sym) \
    XX(polly_sym) \
    XX(pop_exception_sym) \
    XX(popaliasscope_sym) \
    XX(propagate_inbounds_sym) \
    XX(public_sym) \
    XX(purity_sym) \
    XX(quote_sym) \
    XX(release_sym) \
    XX(return_sym) \
    XX(sequentially_consistent_sym) \
    XX(slot_sym) \
    XX(specialize_sym) \
    XX(splatnew_sym) \
    XX(statement_sym) \
    XX(static_parameter_sym) \
    XX(thismodule_sym) \
    XX(throw_undef_if_not_sym) \
    XX(thunk_sym) \
    XX(top_sym) \
    XX(toplevel_sym) \
    XX(tuple_sym) \
    XX(trim_sym) \
    XX(uninferred_sym) \
    XX(unordered_sym) \
    XX(unused_sym) \
    XX(singlethread_sym) \
    XX(system_sym)

#define XX(name) extern JL_DLLEXPORT jl_sym_t *jl_##name;
JL_COMMON_SYMBOLS(XX)
#undef XX

JL_DLLEXPORT enum jl_memory_order jl_get_atomic_order(jl_sym_t *order, char loading, char storing);
JL_DLLEXPORT enum jl_memory_order jl_get_atomic_order_checked(jl_sym_t *order, char loading, char storing);

struct _jl_image_fptrs_t;

void jl_init_coverage(void) JL_NOTSAFEPOINT;
void jl_write_malloc_log(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_write_coverage_data(const char*) JL_NOTSAFEPOINT;

extern uv_mutex_t symtab_lock;
jl_sym_t *_jl_symbol(const char *str, size_t len) JL_NOTSAFEPOINT;

// This prevents `ct` from returning via error handlers or other unintentional
// means by destroying some old state before we start destroying that state in atexit hooks.
void post_boot_hooks(void) JL_CANSAFEPOINT;
int obviously_disjoint(jl_value_t *a, jl_value_t *b, int specificity) JL_CANSAFEPOINT;
int tname_intersection(jl_value_t *a, jl_typename_t *bname, int8_t tparam) JL_NOTSAFEPOINT;
JL_CALLABLE(jl_f_opaque_closure_call) JL_CANSAFEPOINT;
uint_t bindingkey_hash(size_t idx, jl_value_t *data);
uint_t speccache_hash(size_t idx, jl_value_t *data);
void JL_NORETURN jl_finish_task(jl_task_t *ct) JL_CANSAFEPOINT;
void jl_wait_empty_begin(void) JL_CANSAFEPOINT;
void jl_wait_empty_end(void);
// concurrent reads are permitted, using the same pattern as mtsmall_arraylist
// it is implemented separately because the API of direct jl_all_tls_states use is already widely prevalent
void jl_init_thread_scheduler(jl_ptls_t ptls) JL_NOTSAFEPOINT;
void jl_lisp_prompt(void) JL_CANSAFEPOINT;
void jl_task_frame_noreturn(jl_task_t *ct) JL_CANSAFEPOINT;
void scheduler_delete_thread(jl_ptls_t ptls) JL_NOTSAFEPOINT;
void surprise_wakeup(jl_ptls_t ptls) JL_NOTSAFEPOINT;
void _jl_free_stack(jl_ptls_t ptls, void *stkbuf, size_t bufsz) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_id_start_char(uint32_t wc) JL_NOTSAFEPOINT; // declared also in flisp.h
JL_DLLEXPORT int jl_id_char(uint32_t wc) JL_NOTSAFEPOINT; // declared also in flisp.h
jl_value_t *simple_union(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT;
jl_value_t *simple_intersect(jl_value_t *a, jl_value_t *b, int overesi) JL_CANSAFEPOINT;
int simple_subtype(jl_value_t *a, jl_value_t *b, int hasfree, int isUnion) JL_CANSAFEPOINT;
void jl_rng_split(uint64_t dst[JL_RNG_SIZE], uint64_t src[JL_RNG_SIZE]) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_path_is_tracked_by(const char *path, const char *tracked) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_path_is_tracked(const char *path) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_path_is_coverage_excluded(const char *path) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_coverage_enabled_for(jl_module_t *m, const char *filename) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_coverage_visit_line(const char *filename, size_t len, int line) JL_CANSAFEPOINT;
JL_DLLEXPORT void jl_coverage_alloc_line(const char *filename, int line) JL_NOTSAFEPOINT;
JL_DLLEXPORT _Atomic(uint64_t) *jl_coverage_data_pointer(const char *filename, int line) JL_NOTSAFEPOINT;
JL_DLLEXPORT void jl_coverage_register_counter(_Atomic(uint64_t) *slot, _Atomic(uint64_t) *counter) JL_NOTSAFEPOINT;

// Coverage instrumentation of an image (jl_image_coverage_config): none, or
// the mode of the counters compiled into every statement of the image.
#define JL_IMAGE_COVERAGE_NONE  0
#define JL_IMAGE_COVERAGE_HIT   1
#define JL_IMAGE_COVERAGE_COUNT 2
// Coverage counters compiled into an image (sysimage or pkgimage), exposed by
// the image as the `jl_image_coverage` symbol.
typedef struct {
    const char *file;
    _Atomic(uint64_t) *counter;
    int32_t line;
    uint32_t flags; // JL_IMAGE_COVERAGE_ENTRY_*
} jl_image_coverage_entry_t;
#define JL_IMAGE_COVERAGE_ENTRY_USER 1 // the location is user code
typedef struct {
    uint32_t config; // JL_IMAGE_COVERAGE_HIT or JL_IMAGE_COVERAGE_COUNT
    uint64_t nentries;
    const jl_image_coverage_entry_t *entries;
} jl_image_coverage_t;
int jl_register_image_coverage(const void *table, int is_sysimg) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_codeinst_coverage_compatible(jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLEXPORT uint8_t jl_image_coverage_config(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_match_cache_coverage(uint8_t requested, uint8_t actual) JL_NOTSAFEPOINT;
JL_DLLEXPORT uint8_t jl_sysimage_coverage_config(void) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_coverage_plain_image_accepted(uint64_t hi, uint64_t lo);
JL_DLLEXPORT void jl_coverage_accept_plain_image(uint64_t hi, uint64_t lo);
JL_DLLEXPORT _Atomic(uint64_t) *jl_malloc_data_pointer(const char *filename, int line) JL_NOTSAFEPOINT;
JL_DLLEXPORT NOINLINE int failed_to_sample_task_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT;
JL_DLLEXPORT NOINLINE int failed_to_stop_thread_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT;
JL_DLLEXPORT NOINLINE int failed_to_unwind_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT;
int jl_simulate_longjmp(jl_jmp_buf mctx, bt_context_t *c, int val) JL_NOTSAFEPOINT;
#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_)
#include <mach/thread_status.h>
// Restores the callee-saved d8-d15 that jl_simulate_longjmp leaves alone.
void jl_simulate_longjmp_neon(jl_jmp_buf mctx, arm_neon_state64_t *fp) JL_NOTSAFEPOINT;
#endif

// Values a compiled cancellation reset point's setjmp returns when a
// shootdown is delivered to it (the longjmp value; see
// llvm-cancellation-lowering.cpp and the deliveries in signals-*.c):
#define JL_RESET_CODE_CANCEL  1 // the region's governing source was cancelled
#define JL_RESET_CODE_PREEMPT 2 // cooperative yield requested; no source checked
void export_jl_small_typeof(void);
void export_jl_sysimg_globals(void);



// Tools for locally disabling spurious compiler warnings
//
// Particular calls which are used elsewhere in the code include:
//
// * JL_GCC_IGNORE_START(-Wclobbered) - gcc misidentifies some variables which
//   are used inside a JL_TRY as being "clobbered" if JL_CATCH is entered. This
//   warning is spurious if the variable is not modified inside the JL_TRY.
//   See https://gcc.gnu.org/bugzilla/show_bug.cgi?id=65041
#define JL_DO_PRAGMA(s) _Pragma(#s)
#ifdef _COMPILER_GCC_
#define JL_GCC_IGNORE_START(warning) \
    JL_DO_PRAGMA(GCC diagnostic push) \
    JL_DO_PRAGMA(GCC diagnostic ignored warning)
#define JL_GCC_IGNORE_STOP \
    JL_DO_PRAGMA(GCC diagnostic pop)
#else
#define JL_GCC_IGNORE_START(w)
#define JL_GCC_IGNORE_STOP
#endif // _COMPILER_GCC_

#ifdef _COMPILER_CLANG_
#define JL_CLANG_IGNORE_START(warning) \
    JL_DO_PRAGMA(clang diagnostic push) \
    JL_DO_PRAGMA(clang diagnostic ignored warning)
#define JL_CLANG_IGNORE_STOP \
    JL_DO_PRAGMA(clang diagnostic pop)
#else
#define JL_CLANG_IGNORE_START(w)
#define JL_CLANG_IGNORE_STOP
#endif // _COMPILER_CLANG_

#define JL_CC_IGNORE_START(warning) \
    JL_GCC_IGNORE_START(warning) \
    JL_CLANG_IGNORE_START(warning)
#define JL_CC_IGNORE_STOP \
    JL_GCC_IGNORE_STOP \
    JL_CLANG_IGNORE_STOP

#ifdef __clang_gcanalyzer__
  // Not a safepoint (so it doesn't free other values), but an artificial use.
  // Usually this is unnecessary because the analyzer can see all real uses,
  // but sometimes real uses are harder for the analyzer to see, or it may
  // give up before it sees it, so this can be helpful to be explicit.
  void JL_GC_ASSERT_LIVE(jl_value_t *v) JL_NOTSAFEPOINT;
#else
  #define JL_GC_ASSERT_LIVE(x) (void)(x)
#endif

JL_DLLEXPORT uint32_t jl_crc32c(uint32_t crc, const char *buf, size_t len);

// -- exports from codegen -- //

#define IR_FLAG_INBOUNDS 0x01
// This statement is proven :reset_safe (sync with Compiler/src/optimize.jl)
#define IR_FLAG_RESET_SAFE (1 << 14)

JL_DLLIMPORT void jl_generate_fptr_for_unspecialized(jl_code_instance_t *unspec) JL_CANSAFEPOINT;
JL_DLLIMPORT int jl_compile_codeinst(jl_code_instance_t *unspec) JL_CANSAFEPOINT;
JL_DLLIMPORT void jl_emit_codeinsts_to_jit(jl_code_instance_t **codeinsts, jl_code_info_t **srcs, int len) JL_CANSAFEPOINT;

typedef struct {
    LLVMOrcThreadSafeModuleRef TSM;
    LLVMValueRef F;
    char *pass_output;  // LLVM pass instrumentation output (freed by jl_dump_function_ir or jl_dump_function_asm)
} jl_llvmf_dump_t;

JL_DLLIMPORT jl_value_t *jl_dump_method_asm(jl_method_instance_t *linfo, size_t world,
        char emit_mc, char getwrapper, const char* asm_variant, const char *debuginfo, char binary) JL_CANSAFEPOINT;
JL_DLLIMPORT void jl_get_llvmf_defn(jl_llvmf_dump_t* dump, jl_method_instance_t *linfo, jl_code_info_t *src, char getwrapper, char optimize, const char *llvm_options, const jl_cgparams_t params) JL_CANSAFEPOINT;
JL_DLLIMPORT jl_value_t *jl_dump_fptr_asm(uint64_t fptr, char emit_mc, const char* asm_variant, const char *debuginfo, char binary) JL_CANSAFEPOINT;
JL_DLLIMPORT jl_value_t *jl_dump_function_ir(jl_llvmf_dump_t *dump, char strip_ir_metadata, char dump_module, const char *debuginfo) JL_CANSAFEPOINT;
JL_DLLIMPORT jl_value_t *jl_dump_function_asm(jl_llvmf_dump_t *dump, char emit_mc, const char* asm_variant, const char *debuginfo, char binary, char raw) JL_CANSAFEPOINT;

typedef jl_value_t *(*jl_codeinstance_lookup_t)(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t min_world, size_t max_world);
// how `jl_create_system_image` serializes an image
typedef struct {
    int8_t trim;            // keep only what the native code and the inferred code reach
    int8_t strip_ir;        // drop the source and the inferred code of methods
    int8_t strip_metadata;  // drop file names, line numbers and other debug info
    int8_t preserve_method_caches; // save the method caches as they are, not rebuilt from the code
    int8_t emit_split;      // the native code is written to a separate file
    int8_t no_native;       // a split package image has no native code, so none is written
    int8_t compress;        // compress the serialized data
    const char *cpu_target; // the targets of the native code, for a split package image
} jl_image_options_t;
ios_t *jl_prepare_system_image(jl_array_t *worklist, const jl_image_options_t *opts, jl_array_t *mod_array, jl_array_t **udeps JL_REQUIRE_ROOTED_SLOT) JL_CANSAFEPOINT;
uint32_t jl_create_system_image(void *native_data, jl_value_t *code, jl_array_t *worklist, const jl_image_options_t *opts, ios_t *f, jl_array_t *mod_array, jl_array_t *module_init_order, jl_array_t *ext_foreign_cis) JL_CANSAFEPOINT;
JL_DLLIMPORT void *jl_create_native(jl_array_t *codeinfos, int external_linkage, int reuse_method_roots,
                                    jl_array_t *foreign_link_policy) JL_CANSAFEPOINT;
JL_DLLIMPORT void *jl_emit_native(jl_array_t *codeinfos, LLVMOrcThreadSafeModuleRef llvmmod, const jl_cgparams_t *cgparams, int _external_linkage) JL_CANSAFEPOINT;
JL_DLLIMPORT void jl_dump_native(void *native_code,
        const char *bc_fname, const char *unopt_bc_fname, const char *obj_fname, const char *asm_fname,
        ios_t *z, uint32_t checksum, const char *unpack_func, jl_emission_params_t *params);
JL_DLLIMPORT void jl_free_native(void *native_code);
JL_DLLIMPORT int jl_native_code_is_empty(void *native_code);
JL_DLLIMPORT void jl_get_llvm_gvs(void *native_code, size_t *num_els, void **gvs);
JL_DLLIMPORT void jl_get_llvm_gv_inits(void *native_code, size_t *num_els, void **inits);
JL_DLLIMPORT void jl_get_llvm_external_fns(void *native_code, size_t *num_els,
                                           jl_code_instance_t *fns);
JL_DLLIMPORT void jl_get_function_id(void *native_code, jl_code_instance_t *ncode,
        int32_t *func_idx, int32_t *specfunc_idx);
JL_DLLIMPORT void jl_register_fptrs(uint64_t image_base, const struct _jl_image_fptrs_t *fptrs,
                                    jl_code_instance_t **linfos, size_t n);
JL_DLLIMPORT void jl_get_llvm_cis(void *native_code, size_t *num_els,
                                  jl_code_instance_t **CIs);
JL_DLLIMPORT void jl_init_codegen(void) JL_CANSAFEPOINT;
JL_DLLIMPORT void jl_teardown_codegen(void) JL_NOTSAFEPOINT;
JL_DLLIMPORT void jl_decorate_llvm_module(LLVMModuleRef m) JL_NOTSAFEPOINT;
JL_DLLIMPORT int jl_getFunctionInfo(jl_frame_t **frames, uintptr_t pointer, int skipC, int noInline) JL_NOTSAFEPOINT;
// n.b. this might be called from unmanaged thread:
JL_DLLIMPORT uint64_t jl_getUnwindInfo(uint64_t dwBase) JL_NOTSAFEPOINT;
JL_DLLIMPORT void jl_jit_register_ci(jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLIMPORT void jl_jit_unregister_ci(jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLIMPORT void jl_jit_link_deferred_stubs(jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_drop_deferred_source(jl_code_instance_t *ci) JL_NOTSAFEPOINT;
JL_DLLEXPORT jl_value_t *jl_invoke_deferred(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_code_instance_t *codeinst) JL_CANSAFEPOINT;

#ifdef __cplusplus
}
#endif

#ifndef _OS_WINDOWS_
#pragma GCC visibility pop
#endif


#ifdef USE_DTRACE
// Generated file, needs to be searched in include paths so that the builddir
// retains priority
#include <uprobes.h.gen>

// uprobes.h.gen on systems with DTrace, is auto-generated to include
// `JL_PROBE_{PROBE}` and `JL_PROBE_{PROBE}_ENABLED()` macros for every probe
// defined in uprobes.d
//
// If the arguments to `JL_PROBE_{PROBE}` are expensive to compute, the call to
// these functions must be guarded by a JL_PROBE_{PROBE}_ENABLED() check, to
// minimize performance impact when probing is off. As an example:
//
//    if (JL_PROBE_GC_STOP_THE_WORLD_ENABLED())
//        JL_PROBE_GC_STOP_THE_WORLD();

#else
// define a dummy version of the probe functions
#define JL_PROBE_GC_BEGIN(collection) do ; while (0)
#define JL_PROBE_GC_STOP_THE_WORLD() do ; while (0)
#define JL_PROBE_GC_MARK_BEGIN() do ; while (0)
#define JL_PROBE_GC_MARK_END(scanned_bytes, perm_scanned_bytes) do ; while (0)
#define JL_PROBE_GC_SWEEP_BEGIN(full) do ; while (0)
#define JL_PROBE_GC_SWEEP_END() do ; while (0)
#define JL_PROBE_GC_END() do ; while (0)
#define JL_PROBE_GC_FINALIZER() do ; while (0)
#define JL_PROBE_RT_RUN_TASK(task) do ; while (0)
#define JL_PROBE_RT_PAUSE_TASK(task) do ; while (0)
#define JL_PROBE_RT_NEW_TASK(parent, child) do ; while (0)
#define JL_PROBE_RT_START_TASK(task) do ; while (0)
#define JL_PROBE_RT_FINISH_TASK(task) do ; while (0)
#define JL_PROBE_RT_START_PROCESS_EVENTS(task) do ; while (0)
#define JL_PROBE_RT_FINISH_PROCESS_EVENTS(task) do ; while (0)
#define JL_PROBE_RT_TASKQ_INSERT(ptls, task) do ; while (0)
#define JL_PROBE_RT_TASKQ_GET(ptls, task) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_WAKE(other, old_state) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_WAKEUP(ptls) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_SLEEP(ptls) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_TASKQ_WAKE(ptls) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_TASK_WAKE(ptls) do ; while (0)
#define JL_PROBE_RT_SLEEP_CHECK_UV_WAKE(ptls) do ; while (0)

#define JL_PROBE_GC_BEGIN_ENABLED() (0)
#define JL_PROBE_GC_STOP_THE_WORLD_ENABLED() (0)
#define JL_PROBE_GC_MARK_BEGIN_ENABLED() (0)
#define JL_PROBE_GC_MARK_END_ENABLED() (0)
#define JL_PROBE_GC_SWEEP_BEGIN_ENABLED() (0)
#define JL_PROBE_GC_SWEEP_END_ENABLED()  (0)
#define JL_PROBE_GC_END_ENABLED() (0)
#define JL_PROBE_GC_FINALIZER_ENABLED() (0)
#define JL_PROBE_RT_RUN_TASK_ENABLED() (0)
#define JL_PROBE_RT_PAUSE_TASK_ENABLED() (0)
#define JL_PROBE_RT_NEW_TASK_ENABLED() (0)
#define JL_PROBE_RT_START_TASK_ENABLED() (0)
#define JL_PROBE_RT_FINISH_TASK_ENABLED() (0)
#define JL_PROBE_RT_START_PROCESS_EVENTS_ENABLED() (0)
#define JL_PROBE_RT_FINISH_PROCESS_EVENTS_ENABLED() (0)
#define JL_PROBE_RT_TASKQ_INSERT_ENABLED() (0)
#define JL_PROBE_RT_TASKQ_GET_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_WAKE_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_WAKEUP_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_SLEEP_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_TASKQ_WAKE_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_TASK_WAKE_ENABLED() (0)
#define JL_PROBE_RT_SLEEP_CHECK_UV_WAKE_ENABLED() (0)
#endif

#endif
