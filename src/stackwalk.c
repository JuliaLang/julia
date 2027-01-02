// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  stackwalk.c
  utilities for walking the stack and looking up information about code addresses
*/
#include <inttypes.h>
#include "gc-common.h"
#include "julia.h"
#include "julia_internal.h"
#include "threading.h"
#include "julia_assert.h"
#ifndef _OS_WINDOWS_
#include <dlfcn.h>
#endif

// define `jl_unw_get` as a macro, since (like setjmp)
// returning from the callee function will invalidate the context
#ifdef _OS_WINDOWS_
#include <winternl.h>
uv_mutex_t jl_in_stackwalk;
uv_mutex_t jl_dll_notify_lock;
#define jl_unw_get(context) (RtlCaptureContext(context), 0)
#elif defined(JL_USE_FRAMEHOP)
#define jl_unw_get(context) (fh_capture_context(context), 0)
#elif !defined(JL_DISABLE_LIBUNWIND)
#define jl_unw_get(context) unw_getcontext(context)
#else
int jl_unw_get(void *context) { return -1; }
#endif

// Release what the cursor holds, once stepping is done.
#ifdef JL_USE_FRAMEHOP
#define jl_unw_fini(cursor) fh_cursor_fini(cursor)
#else
#define jl_unw_fini(cursor) ((void)0)
#endif

// What jl_unw_get fills. A walk from it starts with jl_unw_init_here, which is told
// whether the walk may allocate, as it may not in a signal handler.
#ifdef JL_USE_FRAMEHOP
typedef fh_context jl_unw_here_t;
static int jl_unw_init_here(bt_cursor_t *cursor, jl_unw_here_t *context, int may_alloc) JL_NOTSAFEPOINT;
#else
typedef bt_context_t jl_unw_here_t;
#define jl_unw_init_here(cursor, context, may_alloc) jl_unw_init(cursor, context, 0)
#endif

#ifdef __cplusplus
extern "C" {
#endif

typedef int (*unw_ensure_tls_func_t)(void) JL_NOTSAFEPOINT;

// Allocate libunwind's TLS for the calling thread, which holds its register state cache.
// If the first unwind did that instead, the dynamic linker might take its lock and call
// `malloc`. This isn't async-signal-safe, and it deadlocks when the thread that is being
// unwound was suspended while it held that lock (e.g. in `dlsym`).
void jl_unw_ensure_tls(void)
{
#if !defined(_OS_WINDOWS_) && !defined(JL_DISABLE_LIBUNWIND) && !defined(LLVMLIBUNWIND) && !defined(JL_USE_FRAMEHOP)
    // Only our patched libunwind has this function. Don't use `jl_RTLD_DEFAULT_handle` here:
    // the signal listener thread starts before that is set.
    unw_ensure_tls_func_t ensure_tls = NULL;
    jl_dlsym(RTLD_DEFAULT, "unw_ensure_tls", (void**)&ensure_tls, 0, 1);
    if (ensure_tls)
        ensure_tls();
#endif
}

static int jl_unw_init(bt_cursor_t *cursor, bt_context_t *context, int from_signal_handler) JL_NOTSAFEPOINT;
static int jl_unw_step(bt_cursor_t *cursor, int from_signal_handler, uintptr_t *ip, uintptr_t *sp) JL_NOTSAFEPOINT;

static jl_gcframe_t *is_enter_interpreter_frame(jl_gcframe_t **ppgcstack, uintptr_t sp) JL_NOTSAFEPOINT
{
    jl_gcframe_t *pgcstack = *ppgcstack;
    while (pgcstack != NULL) {
        jl_gcframe_t *prev = pgcstack->prev;
        // only interpreter frames (JL_GC_PUSHFRAME) are preceded by a frame pointer
        if ((pgcstack->nroots & JL_GCFRAME_KIND_MASK) == JL_GCFRAME_INTERP) {
            uintptr_t frame_fp = ((uintptr_t*)pgcstack)[-1];
            if (frame_fp != 0) { // check that frame was fully initialized
                if (frame_fp >= sp)
                    break; // stack grows down, so frame pointer is monotonically increasing
                *ppgcstack = prev;
                return pgcstack;
            }
        }
        *ppgcstack = pgcstack = prev;
    }
    return NULL;
}


// Record backtrace entries into bt_data by stepping cursor with jl_unw_step
// until the outermost frame is encountered or the buffer bt_data is (close to)
// full. Returned instruction pointers are adjusted to point to the address of
// the call instruction. The first `skip` frames are not included in `bt_data`.
//
// `maxsize` is the size of the buffer `bt_data` (and `sp` if non-NULL). It
// must be at least `JL_BT_MAX_ENTRY_SIZE + 1` to accommodate extended backtrace
// entries.  If `sp != NULL`, the stack pointer corresponding `bt_data[i]` is
// stored in `sp[i]`.
//
// `*ppgcstack` should be given if you want to record extended backtrace
// entries in `bt_data` for each julia interpreter frame.
//
// Flag `from_signal_handler==1` should be set if the cursor was obtained by
// asynchronously interrupting the code.
//
// jl_unw_stepn will return 1 if there are more frames to come. The number of
// elements written to bt_data (and sp if non-NULL) are returned in bt_size.
static int jl_unw_stepn(bt_cursor_t *cursor, jl_bt_element_t *bt_data, size_t *bt_size,
                        uintptr_t *sp, size_t maxsize, int skip, jl_gcframe_t **ppgcstack,
                        int from_signal_handler) JL_NOTSAFEPOINT
{
    volatile size_t n = 0;
    volatile int need_more_space = 0;
    uintptr_t return_ip = 0;
    uintptr_t thesp = 0;
#if defined(_OS_WINDOWS_)
#if !defined(_CPU_X86_64_)
    if (!from_signal_handler) {
        // Workaround 32-bit windows bug missing top frame
        // See for example https://bugs.chromium.org/p/crashpad/issues/detail?id=53
        skip--;
    }
#endif
    if (!jl_lock_profile_rd())
        return 0;
#endif
// Windows guards RtlVirtualUnwind in jl_unw_step so recovery cannot bypass
// cleanup of locks acquired during function-table lookup.
#if !defined(_OS_WINDOWS_)
    jl_jmp_buf *old_buf = jl_get_safe_restore();
    jl_jmp_buf buf;
    jl_set_safe_restore(&buf);
    if (!jl_setjmp(buf, 0)) {
#endif
        int have_more_frames = 1;
        while (have_more_frames) {
            if (n + JL_BT_MAX_ENTRY_SIZE + 1 > maxsize) {
                // Postpone advancing the cursor: may need more space
                need_more_space = 1;
                break;
            }
            uintptr_t oldsp = thesp;
            have_more_frames = jl_unw_step(cursor, from_signal_handler, &return_ip, &thesp);
            if ((n < 2 ? oldsp > thesp : oldsp >= thesp) && !jl_running_under_rr(0)) {
                // The stack pointer is clearly bad, as it must grow downwards,
                // But sometimes the external unwinder doesn't check that.
                // Except for n==0 when there is no oldsp and n==1 on all platforms but i686/x86_64.
                // (on x86, the platform first pushes the new stack frame, then does the
                // call, on almost all other platforms, the platform first does the call,
                // then the user pushes the link register to the frame).
                have_more_frames = 0;
            }
            if (return_ip == 0) {
                // The return address is clearly wrong, and while the unwinder
                // might try to continue (by popping another stack frame), that
                // likely won't work well, and it'll confuse the stack frame
                // separator detection logic (double-NULL).
                have_more_frames = 0;
            }
            if (skip > 0) {
                skip--;
                from_signal_handler = 0;
                continue;
            }
            // For the purposes of looking up debug info for functions, we want
            // to harvest addresses for the *call* instruction `call_ip` during
            // stack walking.  However, this information isn't directly
            // available. Instead, the stack walk discovers the address
            // `return_ip` which would be *returned to* as the stack is
            // unwound.
            //
            // To infer `call_ip` in full generality we need to understand each
            // platform ABI instruction pointer encoding and calling
            // conventions, noting that the latter may vary per stack frame.
            //
            // See also:
            // * The LLVM unwinder functions step() and setInfoBasedOnIPRegister()
            //   https://github.com/llvm/llvm-project/blob/master/libunwind/src/UnwindCursor.hpp
            // * The way that libunwind handles it in `unw_get_proc_name`:
            //   https://lists.nongnu.org/archive/html/libunwind-devel/2014-06/msg00025.html
            uintptr_t call_ip = return_ip;
            #if defined(_CPU_ARM_)
            // ARM instruction pointer encoding uses the low bit as a flag for
            // thumb mode, which must be cleared before further use. (Note not
            // needed for ARM AArch64.) See
            // https://github.com/libunwind/libunwind/pull/131
            call_ip &= ~(uintptr_t)0x1;
            #endif
            // Now there's two main cases to adjust for:
            // * Normal stack frames where compilers emit a `call` instruction
            //   which we can get from the return address via `call_ip = return_ip - 1`.
            // * Code which was interrupted asynchronously (eg, via a signal)
            //   is expected to have `call_ip == return_ip`.
            if (!from_signal_handler)
                call_ip -= 1; // normal frame
            from_signal_handler = 0;
            if (call_ip == JL_BT_NON_PTR_ENTRY || call_ip == 0) {
                // Never leave special marker in the bt data as it can corrupt the GC.
                have_more_frames = 0;
                call_ip = 0;
            }
            jl_bt_element_t *bt_entry = bt_data + n;
            jl_gcframe_t *pgcstack;
            if ((pgcstack = is_enter_interpreter_frame(ppgcstack, thesp))) {
                size_t add = jl_capture_interp_frame(bt_entry, (void*)((char*)pgcstack - sizeof(void*)), maxsize - n);
                n += add;
                bt_entry += add;
                while ((pgcstack = is_enter_interpreter_frame(ppgcstack, thesp))) {
                    // If the compiler got inlining-happy, or the user tried to
                    // push multiple frames (or the unwinder got very
                    // confused), we could end up here. That doesn't happen
                    // now, so just ignore this possibility. If we want this,
                    // we can work on adding support for it later.
                }
            }
            bt_entry->uintptr = call_ip;
            if (sp)
                sp[n] = thesp;
            n++;
        }
        // NOTE: if we have some pgcstack entries remaining (because the
        // unwinder failed and returned !have_more_frames early), we could
        // consider still appending those frames here
#if !defined(_OS_WINDOWS_)
    }
    else {
        // The unwinding fails likely because a invalid memory read.
        // Back off one frame since it is likely invalid.
        // This seems to be good enough on x86 to make the LLVM debug info
        // reader happy.
        if (n > 0) n -= 1;
    }
    jl_set_safe_restore(old_buf);
#else
    jl_unlock_profile();
#endif
    *bt_size = n;
    return need_more_space;
}

#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_) && defined(LLVMLIBUNWIND)
// Some libsystem_kernel syscall stubs have no unwind info but leave SP and
// callee-saved registers unchanged. Try LR once when unwinding stops at the
// first frame. Missing unwind info does not prove this assumption.
static int jl_unw_lr_context(bt_cursor_t *cursor, bt_context_t *context,
                             bt_context_t *caller) JL_NOTSAFEPOINT
{
    unw_proc_info_t pi;
    if (unw_get_proc_info(cursor, &pi) != UNW_ENOINFO)
        return 0;
    // Only the GPR prefix is guaranteed here (see jl_to_bt_context).
    arm_thread_state64_t *state = (arm_thread_state64_t*)caller;
    memset(caller, 0, sizeof(*caller));
    memcpy(state, context, sizeof(*state));
    if (state->__lr <= 1)
        return 0;
    // Use LR - 1 for lookup and recording, matching a normal caller.
    state->__pc = state->__lr - 1;
    return 1;
}
#endif

NOINLINE size_t rec_backtrace_ctx(jl_bt_element_t *bt_data, size_t maxsize,
                                  bt_context_t *context, jl_gcframe_t *pgcstack) JL_NOTSAFEPOINT
{
    bt_cursor_t cursor;
    if (!jl_unw_init(&cursor, context, 1))
        return 0;
#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_) && defined(LLVMLIBUNWIND)
    bt_context_t caller;
    int try_lr = jl_unw_lr_context(&cursor, context, &caller);
#endif
    size_t bt_size = 0;
    jl_unw_stepn(&cursor, bt_data, &bt_size, NULL, maxsize, 0, &pgcstack, 1);
    jl_unw_fini(&cursor);
#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_) && defined(LLVMLIBUNWIND)
    // This needs a new cursor: setting the IP does not clear libunwind's
    // missing-info state.
    if (try_lr && bt_size == 1 && bt_data[0].uintptr != 0 &&
        jl_unw_init(&cursor, &caller, 1)) {
        size_t n = 0;
        jl_unw_stepn(&cursor, bt_data + 1, &n, NULL, maxsize - 1, 0, &pgcstack, 1);
        bt_size += n;
    }
#endif
    return bt_size;
}

// Records a backtrace from `context`. Call it from the same frame that called
// jl_unw_get(context). Pass may_alloc = 0 if this can run in a signal handler.
static size_t jl_unw_backtrace(jl_unw_here_t *context, jl_bt_element_t *bt_data,
                               size_t maxsize, int skip, int may_alloc) JL_NOTSAFEPOINT
{
    // set up the unwinder even if there is nothing to record
    bt_cursor_t cursor;
    if (!jl_unw_init_here(&cursor, context, may_alloc))
        return 0;
    size_t bt_size = 0;
    // there is no task yet in the call from jl_init_, which records nothing
    if (maxsize > 0) {
        jl_gcframe_t *pgcstack = jl_pgcstack;
        jl_unw_stepn(&cursor, bt_data, &bt_size, NULL, maxsize, skip, &pgcstack, 0);
    }
    jl_unw_fini(&cursor);
    return bt_size;
}

// Record backtrace into buffer `bt_data`, using a maximum of `maxsize`
// elements, and returning the number of elements written.
//
// The first `skip` frames are omitted, in addition to omitting the frame from
// `rec_backtrace` itself.
NOINLINE size_t rec_backtrace(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT
{
    jl_unw_here_t context;
    memset(&context, 0, sizeof(context));
    if (jl_unw_get(&context) < 0)
        return 0;
    return jl_unw_backtrace(&context, bt_data, maxsize, skip + 1, 1);
}

JL_DLLEXPORT NOINLINE int failed_to_sample_task_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT
{
    if (maxsize < 1) {
        return 0;
    }
    bt_data[0].uintptr = (uintptr_t) &failed_to_sample_task_fun;
    return 1;
}

JL_DLLEXPORT NOINLINE int failed_to_stop_thread_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT
{
    if (maxsize < 1) {
        return 0;
    }
    bt_data[0].uintptr = (uintptr_t) &failed_to_stop_thread_fun;
    return 1;
}

JL_DLLEXPORT NOINLINE int failed_to_unwind_fun(jl_bt_element_t *bt_data, size_t maxsize, int skip) JL_NOTSAFEPOINT
{
    if (maxsize < 1) {
        return 0;
    }
    bt_data[0].uintptr = (uintptr_t) &failed_to_unwind_fun;
    return 1;
}

static jl_value_t *array_ptr_void_type JL_ALWAYS_LEAFTYPE = NULL;
// Return backtrace information as an svec of (bt1, bt2, [sp])
//
// The stack pointers `sp` are returned only when `returnsp` evaluates to true.
// bt1 contains raw backtrace entries, while bt2 exists to root any julia
// objects associated with the entries in bt1.
//
// The frame from jl_backtrace_from_here will be skipped; set `skip > 0` to
// skip additional native frames from the start of the backtrace.
JL_DLLEXPORT jl_value_t *jl_backtrace_from_here(int returnsp, int skip)
{
    jl_array_t *ip = NULL;
    jl_array_t *sp = NULL;
    jl_array_t *bt2 = NULL;
    JL_GC_PUSH3(&ip, &sp, &bt2);
    if (array_ptr_void_type == NULL) {
        array_ptr_void_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_voidpointer_type, jl_box_long(1));
    }
    ip = jl_alloc_array_1d(array_ptr_void_type, 0);
    sp = returnsp ? jl_alloc_array_1d(array_ptr_void_type, 0) : NULL;
    bt2 = jl_alloc_array_1d(jl_array_any_type, 0);
    const size_t maxincr = 1000;
    jl_unw_here_t context;
    bt_cursor_t cursor;
    memset(&context, 0, sizeof(context));
    int r = jl_unw_get(&context);
    jl_gcframe_t *pgcstack = jl_pgcstack;
    if (r == 0 && jl_unw_init_here(&cursor, &context, 1)) {
        // Skip frame for jl_backtrace_from_here itself
        skip += 1;
        size_t offset = 0;
        JL_TRY {
            int have_more_frames = 1;
            while (have_more_frames) {
                jl_array_grow_end(ip, maxincr);
                uintptr_t *sp_ptr = NULL;
                if (returnsp) {
                    jl_array_grow_end(sp, maxincr);
                    sp_ptr = jl_array_data(sp, uintptr_t) + offset;
                }
                size_t size_incr = 0;
                have_more_frames = jl_unw_stepn(&cursor, jl_array_data(ip, jl_bt_element_t) + offset,
                                                &size_incr, sp_ptr, maxincr, skip, &pgcstack, 0);
                skip = 0;
                offset += size_incr;
            }
        }
        JL_CATCH {
            jl_unw_fini(&cursor);
            jl_rethrow();
        }
        jl_unw_fini(&cursor);
        jl_array_del_end(ip, jl_array_nrows(ip) - offset);
        if (returnsp)
            jl_array_del_end(sp, jl_array_nrows(sp) - offset);

        size_t n = 0;
        jl_bt_element_t *bt_data = jl_array_data(ip, jl_bt_element_t);
        while (n < jl_array_nrows(ip)) {
            jl_bt_element_t *bt_entry = bt_data + n;
            if (!jl_bt_is_native(bt_entry)) {
                size_t njlvals = jl_bt_num_jlvals(bt_entry);
                for (size_t j = 0; j < njlvals; j++) {
                    jl_value_t *v = jl_bt_entry_jlvalue(bt_entry, j);
                    JL_GC_PROMISE_ROOTED(v);
                    jl_array_ptr_1d_push(bt2, v);
                }
            }
            n += jl_bt_entry_size(bt_entry);
        }
    }
    jl_value_t *bt = returnsp ? (jl_value_t*)jl_svec(3, ip, bt2, sp) : (jl_value_t*)jl_svec(2, ip, bt2);
    JL_GC_POP();
    return bt;
}

static void decode_backtrace(jl_bt_element_t *bt_data, size_t bt_size,
                             jl_array_t **btout JL_REQUIRE_ROOTED_SLOT,
                             jl_array_t **bt2out JL_REQUIRE_ROOTED_SLOT) JL_CANSAFEPOINT
{
    jl_array_t *bt, *bt2;
    if (array_ptr_void_type == NULL) {
        array_ptr_void_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_voidpointer_type, jl_box_long(1));
    }
    bt = *btout = jl_alloc_array_1d(array_ptr_void_type, bt_size);
    static_assert(sizeof(jl_bt_element_t) == sizeof(void*),
                  "jl_bt_element_t is presented as Ptr{Cvoid} on julia side");
    if (bt_data != NULL) {
        memcpy(jl_array_data(bt, jl_bt_element_t), bt_data, bt_size * sizeof(jl_bt_element_t));
    } else {
        assert(bt_size == 0);
    }
    bt2 = *bt2out = jl_alloc_array_1d(jl_array_any_type, 0);
    // Scan the backtrace buffer for any gc-managed values
    for (size_t i = 0; i < bt_size; i += jl_bt_entry_size(bt_data + i)) {
        jl_bt_element_t* bt_entry = bt_data + i;
        if (jl_bt_is_native(bt_entry))
            continue;
        size_t njlvals = jl_bt_num_jlvals(bt_entry);
        for (size_t j = 0; j < njlvals; j++) {
            jl_value_t *v = jl_bt_entry_jlvalue(bt_entry, j);
            JL_GC_PROMISE_ROOTED(v);
            jl_array_ptr_1d_push(bt2, v);
        }
    }
}

JL_DLLEXPORT jl_value_t *jl_get_backtrace(void)
{
    JL_TIMING(STACKWALK, STACKWALK_Backtrace);
    jl_excstack_t *s = jl_current_task->excstack;
    jl_bt_element_t *bt_data = NULL;
    size_t bt_size = 0;
    if (s && s->top) {
        bt_data = jl_excstack_bt_data(s, s->top);
        bt_size = jl_excstack_bt_size(s, s->top);
    }
    jl_array_t *bt = NULL, *bt2 = NULL;
    JL_GC_PUSH2(&bt, &bt2);
    decode_backtrace(bt_data, bt_size, &bt, &bt2);
    jl_svec_t *pair = jl_svec2(bt, bt2);
    JL_GC_POP();
    return (jl_value_t*)pair;
}

// Return data from the exception stack for `task` as an array of Any, starting
// with the top of the stack and returning up to `max_entries`. If requested by
// setting the `include_bt` flag, backtrace data in bt,bt2 format is
// interleaved.
JL_DLLEXPORT jl_value_t *jl_get_excstack(jl_task_t* task, int include_bt, int max_entries) JL_CANSAFEPOINT
{
    JL_TYPECHK(current_exceptions, task, (jl_value_t*)task);
    JL_TIMING(STACKWALK, STACKWALK_Excstack);
    jl_task_t *ct = jl_current_task;
    if (task != ct && jl_atomic_load_relaxed(&task->_state) == JL_TASK_STATE_RUNNABLE) {
        jl_error("Inspecting the exception stack of a task which might "
                 "be running concurrently isn't allowed.");
    }
    jl_array_t *stack = NULL;
    jl_array_t *bt = NULL;
    jl_array_t *bt2 = NULL;
    JL_GC_PUSH3(&stack, &bt, &bt2);
    stack = jl_alloc_array_1d(jl_array_any_type, 0);
    jl_excstack_t *excstack = task->excstack;
    size_t itr = excstack ? excstack->top : 0;
    int i = 0;
    while (itr > 0 && i < max_entries) {
        jl_array_ptr_1d_push(stack, jl_excstack_exception(excstack, itr));
        if (include_bt) {
            decode_backtrace(jl_excstack_bt_data(excstack, itr),
                             jl_excstack_bt_size(excstack, itr),
                             &bt, &bt2);
            jl_array_ptr_1d_push(stack, (jl_value_t*)bt);
            jl_array_ptr_1d_push(stack, (jl_value_t*)bt2);
        }
        itr = jl_excstack_next(excstack, itr);
        i++;
    }
    JL_GC_POP();
    return (jl_value_t*)stack;
}

#if defined(_OS_WINDOWS_)

static __thread _Atomic(int) *abort_profile_ptr = NULL;

// XXX: these caches should be per-thread
#ifdef _CPU_X86_64_
static __thread UNWIND_HISTORY_TABLE HistoryTable;

static PVOID CALLBACK JuliaFunctionTableAccess64(
        _In_  HANDLE hProcess,
        _In_  DWORD64 AddrBase)
{
    DWORD64 ImageBase;
    PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(AddrBase, &ImageBase, &HistoryTable);
    if (fn)
        return fn;
    uv_mutex_lock(&jl_in_stackwalk);
    PVOID ftable = SymFunctionTableAccess64(hProcess, AddrBase);
    uv_mutex_unlock(&jl_in_stackwalk);
    return ftable;
}
static DWORD64 WINAPI JuliaGetModuleBase64(
        _In_  HANDLE hProcess,
        _In_  DWORD64 dwAddr)
{
    DWORD64 ImageBase;
    PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(dwAddr, &ImageBase, &HistoryTable);
    if (fn)
        return ImageBase;
    uv_mutex_lock(&jl_in_stackwalk);
    DWORD64 fbase = SymGetModuleBase64(hProcess, dwAddr);
    uv_mutex_unlock(&jl_in_stackwalk);
    return fbase;
}
#else
static __thread struct {
    DWORD64 dwAddr;
    DWORD64 ImageBase;
} HistoryTable;
static PVOID CALLBACK JuliaFunctionTableAccess64(
        _In_  HANDLE hProcess,
        _In_  DWORD64 AddrBase)
{
    return SymFunctionTableAccess64(hProcess, AddrBase);
}
static DWORD64 WINAPI JuliaGetModuleBase64(
        _In_  HANDLE hProcess,
        _In_  DWORD64 dwAddr)
{
    if (dwAddr == HistoryTable.dwAddr)
        return HistoryTable.ImageBase;
    DWORD64 ImageBase = jl_getUnwindInfo(dwAddr);
    if (ImageBase) {
        HistoryTable.dwAddr = dwAddr;
        HistoryTable.ImageBase = ImageBase;
        return ImageBase;
    }
    return SymGetModuleBase64(hProcess, dwAddr);
}

// StackWalkEx (dbghelp 6.3, Windows 8.1) is not declared by the mingw-w64 headers
typedef BOOL (WINAPI *jl_StackWalkEx_t)(DWORD, HANDLE, HANDLE, LPSTACKFRAME_EX, PVOID,
                                        PREAD_PROCESS_MEMORY_ROUTINE64,
                                        PFUNCTION_TABLE_ACCESS_ROUTINE64,
                                        PGET_MODULE_BASE_ROUTINE64,
                                        PTRANSLATE_ADDRESS_ROUTINE64, DWORD);
#define JL_SYM_STKWALK_DEFAULT 0x00000000
#define JL_SYM_STKWALK_FORCE_FRAMEPTR 0x00000001
static jl_StackWalkEx_t pStackWalkEx;
#endif

// Might be called from unmanaged thread.
static PVOID dll_notification_cookie;

// Structure definitions for LdrDllNotification
typedef struct _LDR_DLL_LOADED_NOTIFICATION_DATA {
    ULONG Flags;
    PCUNICODE_STRING FullDllName;
    PCUNICODE_STRING BaseDllName;
    PVOID DllBase;
    ULONG SizeOfImage;
} LDR_DLL_LOADED_NOTIFICATION_DATA;
typedef const LDR_DLL_LOADED_NOTIFICATION_DATA *PCLDR_DLL_LOADED_NOTIFICATION_DATA;

typedef struct _LDR_DLL_UNLOADED_NOTIFICATION_DATA {
    ULONG Flags;
    PCUNICODE_STRING FullDllName;
    PCUNICODE_STRING BaseDllName;
    PVOID DllBase;
    ULONG SizeOfImage;
} LDR_DLL_UNLOADED_NOTIFICATION_DATA;
typedef const LDR_DLL_UNLOADED_NOTIFICATION_DATA *PCLDR_DLL_UNLOADED_NOTIFICATION_DATA;

typedef union _LDR_DLL_NOTIFICATION_DATA {
    LDR_DLL_LOADED_NOTIFICATION_DATA Loaded;
    LDR_DLL_UNLOADED_NOTIFICATION_DATA Unloaded;
} LDR_DLL_NOTIFICATION_DATA;
typedef const LDR_DLL_NOTIFICATION_DATA *PCLDR_DLL_NOTIFICATION_DATA;

#define LDR_DLL_NOTIFICATION_REASON_LOADED   1
#define LDR_DLL_NOTIFICATION_REASON_UNLOADED 2

typedef struct dll_notification_event {
    ULONG      NotificationReason;
    wchar_t   *FullDllName;
    wchar_t   *BaseDllName;
    uintptr_t  DllBase;
    ULONG      SizeOfImage;
    struct dll_notification_event *next;
} dll_notification_event_t;
static dll_notification_event_t *dll_notify_queue = NULL;

// Forward declarations for ntdll functions
typedef VOID CALLBACK (*PLDR_DLL_NOTIFICATION_FUNCTION)(
  ULONG                       NotificationReason,
  PCLDR_DLL_NOTIFICATION_DATA NotificationData,
  PVOID                       Context
);
NTSTATUS NTAPI LdrRegisterDllNotification(ULONG Flags, PLDR_DLL_NOTIFICATION_FUNCTION NotificationFunction, PVOID Context, PVOID *Cookie);
NTSTATUS NTAPI LdrUnregisterDllNotification(PVOID Cookie);

// caller should hold jl_in_stackwalk and jl_dll_notify_lock locks
void jl_profile_process_dll_events(void) JL_NOTSAFEPOINT
{
    dll_notification_event_t *event = dll_notify_queue;
    while (event) {
        if (event->NotificationReason == LDR_DLL_NOTIFICATION_REASON_LOADED) {
            SymLoadModuleExW(GetCurrentProcess(), NULL,
                             event->FullDllName,
                             event->BaseDllName,
                             event->DllBase,
                             event->SizeOfImage,
                             NULL,
                             0);
            free(event->FullDllName);
            free(event->BaseDllName);
        }
        else if (event->NotificationReason == LDR_DLL_NOTIFICATION_REASON_UNLOADED) {
            // if this unload event has an earlier load event in the queue, process neither
            //
            // this ensures that we do not try to process DLL symbols for a module that was
            // already unloaded, or which is concurrently unloading
            int prior_enqueued_load_of_same_module = 0;
            dll_notification_event_t *prior_event = event;
            while (prior_event->next) {
                if (prior_event->next->DllBase == event->DllBase) {
                    assert(prior_event->next->NotificationReason == LDR_DLL_NOTIFICATION_REASON_LOADED);
                    prior_enqueued_load_of_same_module = 1;
                    break;
                }
                prior_event = prior_event->next;
            }
            if (prior_enqueued_load_of_same_module) {
                // skip processing for the prior load event and this unload event
                dll_notification_event_t *load_event = prior_event->next;
                prior_event->next = load_event->next;
                free(load_event->FullDllName);
                free(load_event->BaseDllName);
                free(load_event);
            } else {
                SymUnloadModule64(GetCurrentProcess(), event->DllBase);
            }
        }

        dll_notification_event_t *next = event->next;
        free(event);
        event = next;
    }
    dll_notify_queue = NULL;
}

// Callback for LdrRegisterDllNotification
static VOID CALLBACK dll_notification_callback(
    ULONG NotificationReason,
    PCLDR_DLL_NOTIFICATION_DATA NotificationData,
    PVOID Context)
{
    (void)Context;

    dll_notification_event_t *event = (dll_notification_event_t*)malloc(sizeof(dll_notification_event_t));
    if (NotificationReason == LDR_DLL_NOTIFICATION_REASON_LOADED) {
        const LDR_DLL_LOADED_NOTIFICATION_DATA *data = &NotificationData->Loaded;
        event->FullDllName = _wcsdup(data->FullDllName->Buffer);
        event->BaseDllName = _wcsdup(data->BaseDllName->Buffer);
        event->DllBase = (uintptr_t)data->DllBase;
        event->SizeOfImage = data->SizeOfImage;
    }
    else if (NotificationReason == LDR_DLL_NOTIFICATION_REASON_UNLOADED) {
        event->DllBase = (uintptr_t)NotificationData->Unloaded.DllBase;
    }

    // This lock guards both the data structure, as well as the possibility
    // that a DLL is about to unloaded that is concurrently being processed
    // by `SymLoadModuleExW`
    uv_mutex_lock(&jl_dll_notify_lock);

    event->NotificationReason = NotificationReason;
    event->next = dll_notify_queue;
    dll_notify_queue = event;

    uv_mutex_unlock(&jl_dll_notify_lock);
    return; // process later
}

// Initialize stackwalk infrastructure (DLL tracking and profiling)
void jl_init_stackwalk(void)
{
    uv_mutex_init(&jl_in_stackwalk);
    uv_mutex_init(&jl_dll_notify_lock);
    SymSetOptions(SYMOPT_UNDNAME | SYMOPT_DEFERRED_LOADS | SYMOPT_LOAD_LINES | SYMOPT_IGNORE_CVREC);
    if (!SymInitialize(GetCurrentProcess(), "", 1))
        jl_safe_printf("WARNING: failed to initialize stack walk info\n");
#if !defined(_CPU_X86_64_)
    pStackWalkEx = (jl_StackWalkEx_t)GetProcAddress(GetModuleHandleW(L"dbghelp.dll"), "StackWalkEx");
#endif
    LdrRegisterDllNotification(0, dll_notification_callback, NULL, &dll_notification_cookie);
}

// Finalize stackwalk infrastructure
void jl_fin_stackwalk(void)
{
    // To avoid deadlocks (due to suspending the main thread during `ExitProcess()`)
    // and other misbehavior (due to missed DLL notifications during exit), take the
    // profile lock here to effectively disable any active profiling threads.
    jl_lock_profile_wr();
    if (dll_notification_cookie) {
        LdrUnregisterDllNotification(dll_notification_cookie);
        dll_notification_cookie = NULL;
    }
}

// Set the abort_profile_ptr in TLS
JL_DLLEXPORT void jl_set_profile_abort_ptr(_Atomic(int) *abort_ptr) JL_NOTSAFEPOINT
{
    abort_profile_ptr = abort_ptr;
}

// Touch the thread-locals the unwinder uses while another thread is suspended.
// mingw emulates TLS, and `__emutls_get_address` calls `calloc` on a variable's
// first use in each thread - under the process heap lock, which a suspended
// thread can be holding. The sampler thread calls this before it suspends
// anything.
void jl_profile_prefault_tls(void) JL_NOTSAFEPOINT
{
    abort_profile_ptr = NULL;
    memset(&HistoryTable, 0, sizeof(HistoryTable));
}

// Open the abort window around a Windows-runtime call made while the profiled
// thread is suspended (dbghelp, `RtlLookupFunctionEntry`, ...): the watchdog
// resumes that thread if the call blocks on a lock it holds, and the unwind
// then gives up rather than reading a stack that is running again. Returns
// whether the window opened; `close` reports whether the step may continue.
STATIC_INLINE int profile_abort_window_open(_Atomic(int) **abort_ptr) JL_NOTSAFEPOINT
{
    _Atomic(int) *p = abort_profile_ptr;
    *abort_ptr = p;
    if (p && jl_atomic_exchange_relaxed(p, 1) != 0) {
        jl_atomic_store_relaxed(p, 3);
        return 0;
    }
    return 1;
}

STATIC_INLINE int profile_abort_window_close(_Atomic(int) *abort_ptr) JL_NOTSAFEPOINT
{
    if (abort_ptr && jl_atomic_exchange_relaxed(abort_ptr, 0) != 1) {
        jl_atomic_store_relaxed(abort_ptr, 3);
        return 0;
    }
    return 1;
}

#if !defined(_CPU_X86_64_)
// Without FPO data, which dbghelp has for none of our code, StackWalk64 follows the
// EBP chain but also searches the stack for return addresses. That search sometimes
// reports a stack slot as a return address and drops real frames (#55900), even
// though all Julia code keeps frame pointers. So we ask StackWalkEx to follow the
// frame pointer, and only redo a step with the default heuristics when that gives an
// implausible frame, as with foreign code that uses EBP as a general register (the
// libuv in libjulia-internal does). The caller holds jl_in_stackwalk.
static BOOL jl_stackwalk_x86(bt_cursor_t *cursor, int force_frameptr) JL_NOTSAFEPOINT
{
    HANDLE hProcess = GetCurrentProcess();
    if (!pStackWalkEx)
        return StackWalk64(IMAGE_FILE_MACHINE_I386, hProcess, hMainThread,
                           (LPSTACKFRAME64)&cursor->stackframe, &cursor->context, NULL,
                           JuliaFunctionTableAccess64, JuliaGetModuleBase64, NULL);
    if (force_frameptr) {
        STACKFRAME_EX frame = cursor->stackframe;
        CONTEXT context = cursor->context;
        if (pStackWalkEx(IMAGE_FILE_MACHINE_I386, hProcess, hMainThread, &cursor->stackframe,
                         &cursor->context, NULL, JuliaFunctionTableAccess64,
                         JuliaGetModuleBase64, NULL, JL_SYM_STKWALK_FORCE_FRAMEPTR)) {
            DWORD64 pc = cursor->stackframe.AddrPC.Offset;
            if (pc != 0 && cursor->stackframe.AddrStack.Offset > frame.AddrStack.Offset &&
                JuliaGetModuleBase64(hProcess, pc - 1) != 0)
                return TRUE;
        }
        cursor->stackframe = frame;
        cursor->context = context;
    }
    return pStackWalkEx(IMAGE_FILE_MACHINE_I386, hProcess, hMainThread, &cursor->stackframe,
                        &cursor->context, NULL, JuliaFunctionTableAccess64,
                        JuliaGetModuleBase64, NULL, JL_SYM_STKWALK_DEFAULT);
}
#endif

static int jl_unw_init(bt_cursor_t *cursor, bt_context_t *Context, int from_signal_handler)
{
    int result;
    (void)from_signal_handler;

#if !defined(_CPU_X86_64_)
    memset(&cursor->stackframe, 0, sizeof(cursor->stackframe));
    cursor->stackframe.AddrPC.Offset = Context->Eip;
    cursor->stackframe.AddrStack.Offset = Context->Esp;
    cursor->stackframe.AddrFrame.Offset = Context->Ebp;
    cursor->stackframe.AddrPC.Mode = AddrModeFlat;
    cursor->stackframe.AddrStack.Mode = AddrModeFlat;
    cursor->stackframe.AddrFrame.Mode = AddrModeFlat;
    cursor->stackframe.StackFrameSize = sizeof(cursor->stackframe);
    cursor->stackframe.InlineFrameContext = INLINE_FRAME_CONTEXT_IGNORE;
    cursor->context = *Context;
    _Atomic(int) *abort_ptr;
    if (!profile_abort_window_open(&abort_ptr))
        return 0;
    // Fails only if this thread holds the write lock; jl_unw_stepn would fail too.
    if (!jl_lock_profile_rd()) {
        profile_abort_window_close(abort_ptr);
        return 0;
    }
    uv_mutex_lock(&jl_in_stackwalk);
    result = jl_stackwalk_x86(cursor, 0);
    uv_mutex_unlock(&jl_in_stackwalk);
    jl_unlock_profile();
    if (!profile_abort_window_close(abort_ptr))
        return 0;
#else
    *cursor = *Context;
    result = 1;
#endif
    return result;
}

static int readable_pointer(LPCVOID pointer)
{
    // Check whether the pointer is valid and executable before dereferencing
    // to avoid segfault while recording. See #10638.
    MEMORY_BASIC_INFORMATION mInfo;
    if (VirtualQuery(pointer, &mInfo, sizeof(MEMORY_BASIC_INFORMATION)) == 0)
        return 0;
    DWORD X = mInfo.AllocationProtect;
    if (!((X&PAGE_READONLY) || (X&PAGE_READWRITE) || (X&PAGE_WRITECOPY) || (X&PAGE_EXECUTE_READ)) ||
          (X&PAGE_GUARD) || (X&PAGE_NOACCESS))
        return 0;
    return 1;
}

static int jl_unw_step(bt_cursor_t *cursor, int from_signal_handler, uintptr_t *ip, uintptr_t *sp)
{
    // Might be called from unmanaged thread.
#ifndef _CPU_X86_64_
    *ip = (uintptr_t)cursor->stackframe.AddrPC.Offset;
    *sp = (uintptr_t)cursor->stackframe.AddrStack.Offset;
    if (*ip == 0) {
        if (!readable_pointer((LPCVOID)*sp))
            return 0;
        cursor->stackframe.AddrPC.Offset = *(DWORD32*)*sp;      // POP EIP (aka RET)
        cursor->stackframe.AddrStack.Offset += sizeof(void*);
        return cursor->stackframe.AddrPC.Offset != 0;
    }

    _Atomic(int) *abort_ptr;
    if (!profile_abort_window_open(&abort_ptr))
        return 0;
    uv_mutex_lock(&jl_in_stackwalk);
    // A sample can land in a prologue, where EBP is still the caller's.
    BOOL result = jl_stackwalk_x86(cursor, !from_signal_handler);
    uv_mutex_unlock(&jl_in_stackwalk);
    if (!profile_abort_window_close(abort_ptr))
        return 0;
    return result;
#else
    *ip = (uintptr_t)cursor->Rip;
    *sp = (uintptr_t)cursor->Rsp;
    if (*ip == 0 && from_signal_handler) {
        if (!readable_pointer((LPCVOID)*sp))
            return 0;
        cursor->Rip = *(DWORD64*)*sp;      // POP RIP (aka RET)
        cursor->Rsp += sizeof(void*);
        return cursor->Rip != 0;
    }

    _Atomic(int) *abort_ptr;
    if (!profile_abort_window_open(&abort_ptr))
        return 0;

    DWORD64 ImageBase = JuliaGetModuleBase64(GetCurrentProcess(), cursor->Rip - !from_signal_handler);
    PRUNTIME_FUNCTION FunctionEntry = ImageBase ? (PRUNTIME_FUNCTION)JuliaFunctionTableAccess64(
        GetCurrentProcess(), cursor->Rip - !from_signal_handler) : NULL;

    if (!profile_abort_window_close(abort_ptr))
        return 0;

    if (!FunctionEntry) {
        // Not code or bad unwind?
        return 0;
    }
    else {
        PVOID HandlerData;
        DWORD64 EstablisherFrame;
        // An asynchronous sample can have registers inconsistent with the unwind
        // info (e.g. during a task switch), causing RtlVirtualUnwind to fault.
        // Recover here to truncate the backtrace and let the profiler resume
        // the sampled thread. Keep function-table lookup outside this guard:
        // it can hold locks that recovery would leave locked.
        jl_jmp_buf *old_buf = jl_get_safe_restore();
        jl_jmp_buf buf;
        jl_set_safe_restore(&buf);
        if (jl_setjmp(buf, 0)) {
            jl_set_safe_restore(old_buf);
            return 0;
        }
        (void)RtlVirtualUnwind(
                0 /*UNW_FLAG_NHANDLER*/,
                ImageBase,
                cursor->Rip,
                FunctionEntry,
                cursor,
                &HandlerData,
                &EstablisherFrame,
                NULL);
        jl_set_safe_restore(old_buf);
    }
    return cursor->Rip != 0;
#endif
}

#elif defined(JL_USE_FRAMEHOP)
// stacktrace using framehop

// For walks that cannot allocate: in a signal handler, or of a suspended thread.
static int jl_unw_nonalloc_pool = -1;

void jl_unw_init_framehop(void)
{
    fh_init(8);
    jl_unw_nonalloc_pool = fh_slot_pool_create(8);
}

static int jl_unw_init_here(bt_cursor_t *cursor, jl_unw_here_t *context, int may_alloc)
{
    // no stack bounds, as with libunwind: jl_unw_stepn recovers from bad reads
    if (may_alloc)
        return fh_cursor_init(cursor, context, 0, UINT64_MAX, 0, 0) == 0;
    return fh_cursor_init_no_alloc(cursor, context, 0, UINT64_MAX, 0, 0, jl_unw_nonalloc_pool) == 0;
}

// The walk did not capture this context: it is in a signal handler, or of a suspended thread.
static int jl_unw_init(bt_cursor_t *cursor, bt_context_t *context, int from_signal_handler)
{
    (void)from_signal_handler;
    fh_context c;
#ifdef _OS_DARWIN_
    fh_context_from_thread_state(&c, (const void*)context);
#else
    fh_context_from_ucontext(&c, (const void*)context);
#endif
    return jl_unw_init_here(cursor, &c, 0);
}

static int jl_unw_step(bt_cursor_t *cursor, int from_signal_handler, uintptr_t *ip, uintptr_t *sp)
{
    (void)from_signal_handler;
    uint64_t i = 0, s = 0;
    int r = fh_step(cursor, &i, &s);
    *ip = (uintptr_t)i;
    *sp = (uintptr_t)s;
    return r > 0;
}

#elif !defined(JL_DISABLE_LIBUNWIND)
// stacktrace using libunwind

static int jl_unw_init(bt_cursor_t *cursor, bt_context_t *context, int from_signal_handler)
{
#if !defined(LLVMLIBUNWIND)
    if (from_signal_handler)
        return unw_init_local2(cursor, context, UNW_INIT_SIGNAL_FRAME) == 0;
#else
    (void)from_signal_handler;
#endif
    return unw_init_local(cursor, context) == 0;
}

static int jl_unw_step(bt_cursor_t *cursor, int from_signal_handler, uintptr_t *ip, uintptr_t *sp)
{
    (void)from_signal_handler; // libunwind also tracks this
    unw_word_t reg;
    if (unw_get_reg(cursor, UNW_REG_IP, &reg) < 0)
        return 0;
    msan_unpoison(&reg, sizeof(reg)); // libunwind isn't instrumented for msan
    *ip = reg;
    if (unw_get_reg(cursor, UNW_REG_SP, &reg) < 0)
        return 0;
    msan_unpoison(&reg, sizeof(reg));
    *sp = reg;
    return unw_step(cursor) > 0;
}

#ifdef LLVMLIBUNWIND
NOINLINE size_t rec_backtrace_ctx_dwarf(jl_bt_element_t *bt_data, size_t maxsize,
                                        bt_context_t *context, jl_gcframe_t *pgcstack)
{
    size_t bt_size = 0;
    bt_cursor_t cursor;
    if (unw_init_local_dwarf(&cursor, context) != UNW_ESUCCESS)
        return 0;
    jl_unw_stepn(&cursor, bt_data, &bt_size, NULL, maxsize, 0, &pgcstack, 1);
    return bt_size;
}
#endif

#else
// stacktraces are disabled
static int jl_unw_init(bt_cursor_t *cursor, bt_context_t *context, int from_signal_handler)
{
    return 0;
}

static int jl_unw_step(bt_cursor_t *cursor, int from_signal_handler, uintptr_t *ip, uintptr_t *sp)
{
    return 0;
}
#endif

// The debuginfo that the `pc` of `frame` is an index into, or NULL if there is none
static jl_debuginfo_t *jl_frame_debuginfo(jl_frame_t *frame) JL_NOTSAFEPOINT
{
    if (frame->debuginfo || !frame->ci)
        return frame->debuginfo;
    return jl_atomic_load_relaxed(&frame->ci->debuginfo);
}

typedef struct {
    jl_value_t *func;
    const char *file;
    int line;
} debuginfo_frame_t;

// Append the frames of statement `pc` to the `n` ones in `frames`, outermost first, in the
// same order as `update_lineinfo` in codegen.cpp. Returns the new number of frames, which
// can be more than the `max` ones that are stored. Adds none if `pc` is out of range.
static size_t debuginfo_frames(jl_debuginfo_t *debuginfo, jl_value_t *func, size_t pc,
                               debuginfo_frame_t *frames, size_t n, size_t max) JL_NOTSAFEPOINT
{
    if (!jl_is_symbol(debuginfo->def)) // this is a path or
        func = debuginfo->def; // this is inlined code
    struct jl_codeloc_t stmt = jl_uncompress1_codeloc(debuginfo, pc);
    if (stmt.loc < 0)
        return n;
    if (pc > 0 && jl_is_debuginfo(debuginfo->linetable)) {
        n = debuginfo_frames((jl_debuginfo_t*)debuginfo->linetable, func, stmt.loc, frames, n, max);
    }
    else {
        if (n < max) {
            int line = pc > 0 ? jl_cdi_firstxy(debuginfo, pc).first : stmt.loc;
            frames[n].func = func;
            frames[n].file = jl_cdi_file(debuginfo);
            frames[n].line = line < 0 ? 0 : line;
        }
        n++;
    }
    if (stmt.to != 0)
        n = debuginfo_frames((jl_debuginfo_t*)jl_svecref(debuginfo->edges, stmt.to - 1), NULL,
                             stmt.pc, frames, n, max);
    return n;
}

// If `frames` is for merged code, add the inlined frames that the merged statements have in
// common. Returns the new number of frames.
static int add_shared_frames(jl_frame_t **frames, int n) JL_NOTSAFEPOINT
{
    if (n != 1)
        return n;
    jl_frame_t outer = (*frames)[0];
    if (outer.fromC || outer.shared_frames == 0 || outer.ci == NULL)
        return n;
    jl_debuginfo_t *di = jl_frame_debuginfo(&outer);
    if (di == NULL || !jl_is_debuginfo(di))
        return n;
    jl_value_t *def = (jl_value_t*)jl_get_ci_mi(outer.ci);
    size_t pc = outer.shared_frames >> 9;
    size_t depth = (outer.shared_frames >> 2) & JL_SHARED_FRAMES_MAX_DEPTH;
    int lines = outer.shared_frames & 3;

    debuginfo_frame_t found[JL_SHARED_FRAMES_MAX_DEPTH + 1], other[JL_SHARED_FRAMES_MAX_DEPTH + 1];
    // ignore debuginfo that isn't from the same code
    if (debuginfo_frames(di, def, pc, found, 0, depth + 1) <= depth || found[0].line != outer.line)
        return n;
    if (lines != JL_SHARED_ALL_LINES) {
        // Every statement with these frames may be one of the merged ones, so keep only the
        // lines that are the same in all of them.
        int innermost_line = found[depth].line;
        size_t nother;
        for (pc = 1; (nother = debuginfo_frames(di, def, pc, other, 0, depth + 1)) != 0; pc++) {
            int same = nother > depth && other[0].line == found[0].line;
            for (size_t i = 0; same && i <= depth; i++)
                same = other[i].func == found[i].func && other[i].file == found[i].file;
            for (size_t i = 1; same && i <= depth; i++) {
                if (other[i].line != found[i].line)
                    found[i].line = 0;
            }
        }
        if (lines == JL_SHARED_INNERMOST_LINE)
            found[depth].line = innermost_line;
    }

    free(*frames);
    *frames = (jl_frame_t*)calloc(depth + 1, sizeof(jl_frame_t));
    (*frames)[depth] = outer;
    for (size_t i = 1; i <= depth; i++) {
        jl_frame_t *frame = &(*frames)[depth - i];
        jl_copy_str(&frame->func_name, jl_debuginfo_name(found[i].func));
        jl_copy_str(&frame->file_name, found[i].file);
        frame->line = found[i].line;
        frame->inlined = 1;
    }
    return depth + 1;
}

JL_DLLEXPORT jl_value_t *jl_lookup_code_address(void *ip, int skipC) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_frame_t *frames = NULL;
    int8_t gc_state = jl_gc_safe_enter(ct->ptls);
    int n = jl_getFunctionInfo(&frames, (uintptr_t)ip, skipC, 0);
    jl_gc_safe_leave(ct->ptls, gc_state);
    n = add_shared_frames(&frames, n);
    jl_value_t *rs = (jl_value_t*)jl_alloc_svec(n);
    JL_GC_PUSH1(&rs);
    for (int i = 0; i < n; i++) {
        jl_frame_t frame = frames[i];
        jl_value_t *r = (jl_value_t*)jl_alloc_svec(8);
        jl_svecset(rs, i, r);
        if (frame.func_name)
            jl_svecset(r, 0, jl_symbol(frame.func_name));
        else
            jl_svecset(r, 0, jl_empty_sym);
        free(frame.func_name);
        if (frame.file_name)
            jl_svecset(r, 1, jl_symbol(frame.file_name));
        else
            jl_svecset(r, 1, jl_empty_sym);
        free(frame.file_name);
        jl_svecset(r, 2, jl_box_long(frame.line));
        jl_svecset(r, 3, frame.ci != NULL ? (jl_value_t*)frame.ci : jl_nothing);
        jl_svecset(r, 4, jl_box_bool(frame.fromC));
        jl_svecset(r, 5, jl_box_bool(frame.inlined));
        jl_svecset(r, 6, jl_box_long(frame.pc));
        jl_debuginfo_t *debuginfo = jl_frame_debuginfo(&frame);
        jl_svecset(r, 7, debuginfo != NULL ? (jl_value_t*)debuginfo : jl_nothing);
    }
    free(frames);
    JL_GC_POP();
    return rs;
}

static void jl_safe_fprint_codeloc(ios_t *s, const char* func_name, const char* file_name,
                                   int line, int col, int pc, int inlined) JL_NOTSAFEPOINT
{
    const char *inlined_str = inlined ? " [inlined]" : "";
    if (col == -1) {
        col = 0;
    }
    if (line != -1) {
        if (pc > 0)
            jl_safe_fprintf(s, "%s at %s:%d:%d (pc: %d)%s\n",
                            func_name, file_name, line, col, pc, inlined_str);
        else
            jl_safe_fprintf(s, "%s at %s:%d:%d%s\n", func_name, file_name, line, col, inlined_str);
    }
    else {
        jl_safe_fprintf(s, "%s at %s (unknown line)%s\n", func_name, file_name, inlined_str);
    }
}

static void jl_fprint_debugloc(ios_t *s, jl_debuginfo_t *debuginfo, jl_value_t *func, size_t ip, int inlined) JL_NOTSAFEPOINT;

// Print function, file and line containing native instruction pointer `ip` by
// looking up debug info. Prints multiple such frames when `ip` points to
// inlined code.
void jl_fprint_native_codeloc(ios_t *s, uintptr_t ip) JL_NOTSAFEPOINT
{
    // This function is not allowed to reference any TLS variables since
    // it can be called from an unmanaged thread on OSX.
    // it means calling getFunctionInfo with noInline = 1
    jl_frame_t *frames = NULL;
    int n = jl_getFunctionInfo(&frames, ip, 0, 0);
    int i;
    n = add_shared_frames(&frames, n);

    // Like StackTraces.lookup: when DWARF gives a statement index for the outermost
    // frame, rebuild the inlined frames from the debuginfo of the code, since image
    // code may have no DWARF inline scopes.
    jl_debuginfo_t *di = NULL;
    jl_frame_t *outer = &frames[n - 1];
    if (outer->func_name && !outer->fromC && outer->pc > 0 && outer->ci)
        di = jl_frame_debuginfo(outer);
    if (di && jl_is_debuginfo(di)) {
        jl_value_t *def = outer->ci->def;
        if (jl_is_abioverride(def))
            def = (jl_value_t*)((jl_abi_override_t*)def)->def;
        jl_fprint_debugloc(s, di, def, outer->pc, 0);
        for (i = 0; i < n; i++) {
            free(frames[i].func_name);
            free(frames[i].file_name);
        }
        free(frames);
        return;
    }

    for (i = 0; i < n; i++) {
        jl_frame_t frame = frames[i];
        const char *file_name = frame.file_name ? frame.file_name : "(unknown file)";
        if (!frame.func_name) {
            jl_safe_fprintf(s, "unknown function (ip: %p) at %s\n", (void*)ip, file_name);
        }
        else {
            int col = frame.fromC ? frame.pc : 0;
            int pc = frame.fromC ? 0 : frame.pc;
            jl_safe_fprint_codeloc(
                s, frame.func_name, file_name, frame.line, col, pc, frame.inlined);
            free(frame.func_name);
        }
        free(frame.file_name);
    }
    free(frames);
}

jl_module_t *jl_debuginfo_module1(jl_value_t *debuginfo_def)
{
    if (jl_is_method_instance(debuginfo_def))
        debuginfo_def = ((jl_method_instance_t*)debuginfo_def)->def.value;
    if (jl_is_method(debuginfo_def))
        debuginfo_def = (jl_value_t*)((jl_method_t*)debuginfo_def)->module;
    if (jl_is_module(debuginfo_def))
        return (jl_module_t*)debuginfo_def;
    return NULL;
}

const char *jl_debuginfo_name(jl_value_t *func)
{
    if (func == NULL)
        return "macro expansion";
    if (jl_is_method_instance(func))
        func = ((jl_method_instance_t*)func)->def.value;
    if (jl_is_method(func))
        func = (jl_value_t*)((jl_method_t*)func)->name;
    if (jl_is_symbol(func))
        return jl_symbol_name((jl_sym_t*)func);
    if (jl_is_module(func))
        return "top-level scope";
    return "<unknown>";
}

// func == module : top-level
// func == NULL : macro expansion
static void jl_fprint_debugloc(ios_t *s, jl_debuginfo_t *debuginfo, jl_value_t *func, size_t ip, int inlined) JL_NOTSAFEPOINT
{
    if (!jl_is_symbol(debuginfo->def)) // this is a path or
        func = debuginfo->def; // this is inlined code
    struct jl_codeloc_t stmt = jl_uncompress1_codeloc(debuginfo, ip);
    intptr_t edges_idx = stmt.to;
    if (edges_idx) {
        jl_debuginfo_t *edge = (jl_debuginfo_t*)jl_svecref(debuginfo->edges, edges_idx - 1);
        assert(jl_typetagis(edge, jl_debuginfo_type));
        jl_fprint_debugloc(s, edge, NULL, stmt.pc, 1);
    }
    intptr_t ip2 = stmt.loc;
    if (ip2 >= 0 && ip > 0 && jl_is_debuginfo(debuginfo->linetable)) {
        jl_fprint_debugloc(s, (jl_debuginfo_t*)debuginfo->linetable, func, ip2, inlined);
    }
    else {
        if (ip2 < 0) // set broken debug info to ignored
            ip2 = 0;
        const char *func_name = jl_debuginfo_name(func);
        const char *file = jl_cdi_file(debuginfo);
        jl_locspan_t xy = jl_cdi_firstxy(debuginfo, ip);
        jl_safe_fprint_codeloc(s, func_name, file, xy.first, xy.second, (int)ip, inlined);
    }
}

// Return the code that runs in an interpreter frame (or NULL if that is unknown), and in `*def`
// its method instance, or its module if it is top-level code.
static jl_code_info_t *jl_bt_interp_frame_source(jl_bt_element_t *bt_entry, jl_value_t **def) JL_NOTSAFEPOINT
{
    jl_value_t *code = jl_bt_entry_jlvalue(bt_entry, 0);
    if (jl_is_code_instance(code)) {
        jl_code_instance_t *ci = (jl_code_instance_t*)code;
        *def = (jl_value_t*)ci->def;
        code = jl_atomic_load_relaxed(&ci->inferred);
    }
    else if (jl_is_method_instance(code)) {
        // When interpreting a method instance, need to unwrap to find the code info
        *def = code;
        code = ((jl_method_instance_t*)code)->def.method->source;
    }
    else {
        *def = jl_bt_entry_jlvalue(bt_entry, 1);
    }
    return code && jl_is_code_info(code) ? (jl_code_info_t*)code : NULL;
}

// Print code location for backtrace buffer entry at *bt_entry
void jl_fprint_bt_entry_codeloc(ios_t *s, jl_bt_element_t *bt_entry) JL_NOTSAFEPOINT
{
    if (jl_bt_is_native(bt_entry)) {
        jl_fprint_native_codeloc(s, bt_entry[0].uintptr);
    }
    else if (jl_bt_entry_tag(bt_entry) == JL_BT_INTERP_FRAME_TAG) {
        size_t ip = jl_bt_entry_header(bt_entry); // zero-indexed
        jl_value_t *def = NULL;
        jl_code_info_t *src = jl_bt_interp_frame_source(bt_entry, &def);
        if (src) {
            // See also the debug info handling in codegen.cpp.
            jl_fprint_debugloc(s, src->debuginfo, def, ip + 1, 0);
        }
        else {
            // If we're using this function something bad has already happened;
            // be a bit defensive to avoid crashing while reporting the crash.
            jl_safe_fprintf(s, "No code info - unknown interpreter state!\n");
        }
    }
    else {
        jl_safe_fprintf(s, "Non-native bt entry with tag and header bits 0x%" PRIxPTR "\n",
                        bt_entry[1].uintptr);
    }
}

// Set `*file` and `*line` to the location of the innermost function (or top-level code) running
// at `pc` that is not part of Base or Core, if there is one. A line that comes from a macro
// replaces the line of the macro call only if both are in the same file: in `@testset begin ... end`
// it is a line of the block, but in `@test x` it is one of Test.jl.
static void jl_debuginfo_user_codeloc(jl_debuginfo_t *debuginfo, jl_value_t *func, size_t pc,
                                      const char **file, int *line) JL_NOTSAFEPOINT
{
    while (pc > 0) {
        if (!jl_is_symbol(debuginfo->def))
            func = debuginfo->def;
        struct jl_codeloc_t stmt = jl_uncompress1_codeloc(debuginfo, pc);
        if (stmt.loc < 0)
            break; // broken debug info
        if (jl_is_debuginfo(debuginfo->linetable)) {
            jl_debuginfo_user_codeloc((jl_debuginfo_t*)debuginfo->linetable, func, stmt.loc, file, line);
        }
        else {
            const char *stmt_file = jl_cdi_file(debuginfo);
            int stmt_line = jl_cdi_firstxy(debuginfo, pc).first;
            jl_module_t *m = func ? jl_debuginfo_module1(func) : NULL;
            int usable = func ? !jl_is_submodule(m, jl_base_module) && !jl_is_submodule(m, jl_core_module) :
                                *file && strcmp(*file, stmt_file) == 0;
            if (usable && stmt_line > 0 && *stmt_file) {
                *file = stmt_file;
                *line = stmt_line;
            }
        }
        if (stmt.to == 0)
            break;
        debuginfo = (jl_debuginfo_t*)jl_svecref(debuginfo->edges, stmt.to - 1);
        func = NULL;
        pc = stmt.pc;
    }
}

// The same for compiled top-level code. The backtrace cannot find its code instance, but its line
// table has the inlined frames, innermost first. It does not tell their modules, so that only
// those in the same file are used.
static void jl_toplevel_frames_user_codeloc(jl_frame_t *frames, int n,
                                            const char **file, int *line) JL_NOTSAFEPOINT
{
    jl_frame_t *top = n > 0 ? &frames[n - 1] : NULL;
    if (!top || top->fromC || top->ci || top->line <= 0 || !top->file_name ||
        !top->func_name || strcmp(top->func_name, "top-level scope") != 0)
        return;
    *file = jl_symbol_name(jl_symbol(top->file_name)); // the caller frees `frames`
    *line = top->line;
    for (int i = n - 2; i >= 0; i--) {
        if (frames[i].line > 0 && frames[i].file_name && strcmp(frames[i].file_name, top->file_name) == 0)
            *line = frames[i].line;
    }
}

// Find the location of the code that a warning is about: the innermost frame on the stack that is
// not part of Base or Core, since `M.x` is a call of `Base.getproperty`, for example. Without such
// a frame, it is the top-level expression that is being evaluated. Returns 0 if it is unknown.
int jl_user_codeloc(const char **file, int *line)
{
    jl_bt_element_t bt_data[256]; // only the innermost frames matter
    size_t bt_size = rec_backtrace(bt_data, sizeof(bt_data) / sizeof(bt_data[0]), 1);
    int toplevel_line = jl_atomic_load_relaxed(&jl_lineno); // not positive if unknown
    *file = NULL;
    for (size_t i = 0; i < bt_size; i += jl_bt_entry_size(bt_data + i)) {
        jl_bt_element_t *bt_entry = bt_data + i;
        jl_debuginfo_t *debuginfo = NULL;
        jl_value_t *def = NULL;
        size_t pc = 0;
        if (jl_bt_is_native(bt_entry)) {
            jl_frame_t *frames = NULL;
            int n = jl_getFunctionInfo(&frames, bt_entry[0].uintptr, 1, 0);
            jl_toplevel_frames_user_codeloc(frames, n, file, line);
            for (int j = 0; j < n; j++) {
                jl_frame_t *frame = &frames[j];
                // The debug info of the outermost frame describes what is inlined into it
                if (j == n - 1 && !frame->fromC && frame->ci) {
                    debuginfo = jl_frame_debuginfo(frame);
                    def = frame->ci->def;
                    if (jl_is_abioverride(def))
                        def = (jl_value_t*)((jl_abi_override_t*)def)->def;
                    pc = frame->pc;
                }
                free(frame->func_name);
                free(frame->file_name);
            }
            free(frames);
        }
        else if (jl_bt_entry_tag(bt_entry) == JL_BT_INTERP_FRAME_TAG) {
            jl_code_info_t *src = jl_bt_interp_frame_source(bt_entry, &def);
            if (src)
                debuginfo = src->debuginfo;
            pc = jl_bt_entry_header(bt_entry) + 1;
        }
        if (debuginfo && jl_is_debuginfo(debuginfo))
            jl_debuginfo_user_codeloc(debuginfo, def, pc, file, line);
        if (*file)
            return 1;
        // `eval` can access a global without a frame for the evaluated code, which is then at `jl_lineno`
        if (toplevel_line > 0 && def && jl_is_method_instance(def)) {
            jl_method_t *m = ((jl_method_instance_t*)def)->def.method;
            if (jl_is_method(m) && m->module == jl_core_module && m->name == jl_eval_sym)
                break;
        }
    }
    *file = jl_atomic_load_relaxed(&jl_filename);
    *line = toplevel_line;
    return toplevel_line > 0;
}


#ifdef _OS_LINUX_
// glibc mangles the pointers in jmp_buf as `rotl(p ^ key, rot)`. Neither the
// key's location nor the rotation is stable ABI, so derive both at runtime.
// glibc 2.44 changed both:
// https://sourceware.org/git/?p=glibc.git;a=commit;h=a5ec880f808ee7268d985bed4f961799bdc0a4bf
// https://sourceware.org/git/?p=glibc.git;a=commit;h=78f1f0e39cd41d28ae771eb3498bc33780c85cfd
// The probe follows the approach used by LLVM's aarch64 TSAN runtime:
// https://github.com/llvm/llvm-project/commit/daa3ebce283a753f280c549cdb103fbb2972f08e
#if defined(__GLIBC__) && (defined(_CPU_AARCH64_) || defined(_CPU_ARM_) || \
                           defined(_CPU_X86_64_) || defined(_CPU_X86_))
// Index of the mangled SP within glibc's jmp_buf.
#if defined(_CPU_AARCH64_)
#define LONG_JMP_SP_ENV_SLOT 13
#elif defined(_CPU_ARM_)
#define LONG_JMP_SP_ENV_SLOT 0
#elif defined(_CPU_X86_64_)
#define LONG_JMP_SP_ENV_SLOT 6
#else
#define LONG_JMP_SP_ENV_SLOT 4
#endif
#define PTR_MANGLE_ROTATE (2 * sizeof(uintptr_t) + 1)

// -1 unusable, 0 not probed yet, 1 usable
static _Atomic(int) julia_longjmp_state;
static _Atomic(uintptr_t) julia_longjmp_xor_key;
static _Atomic(unsigned) julia_longjmp_rotate;

static uintptr_t rotate_right(uintptr_t p, unsigned n) JL_NOTSAFEPOINT
{
    return n == 0 ? p : (p >> n) | (p << (8 * sizeof(uintptr_t) - n));
}

static uintptr_t rotate_left(uintptr_t p, unsigned n) JL_NOTSAFEPOINT
{
    return n == 0 ? p : (p << n) | (p >> (8 * sizeof(uintptr_t) - n));
}

static NOINLINE uintptr_t probe_mangled_sp(uintptr_t *sp) JL_NOTSAFEPOINT
{
    jmp_buf env;
#if defined(_CPU_X86_)
    // _setjmp saves the stack pointer as it is when the call returns. On i686
    // its argument is on the stack until the caller pops it, so read the stack
    // pointer before that.
    int (*setjmp_fn)(struct __jmp_buf_tag*) = _setjmp;
    asm volatile ("pushl %1\n\t"
                  "call *%2\n\t"
                  "movl %%esp, %0\n\t"
                  "addl $4, %%esp"
                  : "=r" (*sp)
                  : "r" (env), "r" (setjmp_fn)
                  : "eax", "ecx", "edx", "memory", "cc");
#else
    _setjmp(env);
#if defined(_CPU_AARCH64_) || defined(_CPU_ARM_)
    asm volatile ("mov %0, sp" : "=r" (*sp));
#else
    asm volatile ("movq %%rsp, %0" : "=r" (*sp));
#endif
#endif
    // libc isn't instrumented for msan
    msan_unpoison(&env, sizeof(env));
    return ((uintptr_t*)&env)[LONG_JMP_SP_ENV_SLOT];
}

static NOINLINE uintptr_t probe_mangled_sp_deep(uintptr_t *sp) JL_NOTSAFEPOINT
{
    volatile char pad[512];
    uintptr_t mangled = probe_mangled_sp(sp);
    pad[0] = 0; // Keep the frame live and prevent a tail call.
    (void)pad[0];
    return mangled;
}

// Derive the key and rotation from two probes at different stack depths.
// A failure disables simulated longjmp rather than resuming at a wild address.
static int derive_longjmp_mangling(void) JL_NOTSAFEPOINT
{
    uintptr_t sp1, sp2;
    uintptr_t mangled1 = probe_mangled_sp(&sp1);
    uintptr_t mangled2 = probe_mangled_sp_deep(&sp2);
    uintptr_t sp_delta = sp1 ^ sp2;
    if (sp_delta == 0 || sp_delta == ~(uintptr_t)0)
        return -1;
    unsigned rot;
    if ((mangled1 ^ mangled2) == sp_delta)
        rot = 0;
    else if (rotate_right(mangled1 ^ mangled2, PTR_MANGLE_ROTATE) == sp_delta)
        rot = PTR_MANGLE_ROTATE;
    else
        return -1;
    uintptr_t key = rotate_right(mangled1, rot) ^ sp1;
    if (rotate_left(sp2 ^ key, rot) != mangled2)
        return -1;
    jl_atomic_store_relaxed(&julia_longjmp_xor_key, key);
    jl_atomic_store_relaxed(&julia_longjmp_rotate, rot);
    return 1;
}
#endif

// Keep lazy initialization lock-free because the first probe may run in a
// signal handler. Racing probes derive the same process-wide values.
JL_DLLEXPORT int jl_ptr_demangle_available(void) JL_NOTSAFEPOINT
{
#if defined(LONG_JMP_SP_ENV_SLOT)
    int state = jl_atomic_load_acquire(&julia_longjmp_state);
    if (state == 0) {
        state = derive_longjmp_mangling();
        jl_atomic_store_release(&julia_longjmp_state, state);
    }
    return state > 0;
#else
    return 1;
#endif
}

JL_DLLEXPORT uintptr_t jl_ptr_demangle(uintptr_t p) JL_NOTSAFEPOINT
{
#if defined(LONG_JMP_SP_ENV_SLOT)
    assert(jl_atomic_load_relaxed(&julia_longjmp_state) > 0);
    p = rotate_right(p, jl_atomic_load_relaxed(&julia_longjmp_rotate))
        ^ jl_atomic_load_relaxed(&julia_longjmp_xor_key);
#endif
    return p;
}
#endif

// n.b. musl does not mangle pointers, but intentionally makes that impossible
// to determine (https://www.openwall.com/lists/musl/2013/03/29/13) so we do
// not support musl here.

// n.b. We have not looked at other libc (e.g. ulibc), though they are probably
// often compatible with glibc (perhaps with or without pointer mangling).


#ifdef _OS_DARWIN_
// from https://github.com/apple/darwin-xnu/blame/main/libsyscall/os/tsd.h
#define __TSD_PTR_MUNGE 7

#if defined(__i386__) || defined(__x86_64__)

#if defined(__has_attribute)
#if __has_attribute(address_space)
#define OS_GS_RELATIVE  __attribute__((address_space(256)))
#endif
#endif

#ifdef OS_GS_RELATIVE
#define _os_tsd_get_base() ((void * OS_GS_RELATIVE *)0)
#else
__attribute__((always_inline))
static __inline__ void*
_os_tsd_get_direct(unsigned long slot)
{
    void *ret;
    __asm__("mov %%gs:%1, %0" : "=r" (ret) : "m" (*(void **)(slot * sizeof(void *))));
    return ret;
}
#endif

#elif defined(__arm__) || defined(__arm64__)
// Unconditionally defined ptrauth_strip (instead of using the ptrauth.h header)
// since libsystem will likely be compiled with -mbranch-protection, and we currently are not.
// code from https://github.com/llvm/llvm-project/blob/7714e0317520207572168388f22012dd9e152e9e/compiler-rt/lib/sanitizer_common/sanitizer_ptrauth.h
// Unused when sanitizers disable jl_simulate_longjmp.
JL_UNUSED static inline uint64_t ptrauth_strip(uint64_t __value, unsigned int __key) JL_NOTSAFEPOINT {
  // On the stack the link register is protected with Pointer
  // Authentication Code when compiled with -mbranch-protection.
  // Let's strip the PAC unconditionally because xpaclri is in the NOP space,
  // so will do nothing when it is not enabled or not available.
  uint64_t ret;
  asm volatile(
      "mov x30, %1\n\t"
      "hint #7\n\t"  // xpaclri
      "mov %0, x30\n\t"
      : "=r"(ret)
      : "r"(__value)
      : "x30");
  return ret;
}

__attribute__((always_inline, pure))
static __inline__ void**
_os_tsd_get_base(void) JL_NOTSAFEPOINT
{
#if defined(__arm__)
    uintptr_t tsd;
    __asm__("mrc p15, 0, %0, c13, c0, 3\n"
            "bic %0, %0, #0x3\n" : "=r" (tsd));
    /* lower 2-bits contain CPU number */
#elif defined(__arm64__)
    uint64_t tsd;
    __asm__("mrs %0, TPIDRRO_EL0\n"
            "bic %0, %0, #0x7\n" : "=r" (tsd));
    /* lower 3-bits contain CPU number */
#endif

    return (void**)(uintptr_t)tsd;
}
#define _os_tsd_get_base()  _os_tsd_get_base()
#endif

#ifdef _os_tsd_get_base
__attribute__((always_inline))
static __inline__ void*
_os_tsd_get_direct(unsigned long slot) JL_NOTSAFEPOINT
{
    return _os_tsd_get_base()[slot];
}
#endif

__attribute__((always_inline, pure))
static __inline__ uintptr_t
_os_ptr_munge_token(void) JL_NOTSAFEPOINT
{
    return (uintptr_t)_os_tsd_get_direct(__TSD_PTR_MUNGE);
}

JL_DLLEXPORT int jl_ptr_demangle_available(void) JL_NOTSAFEPOINT
{
    return 1;
}

JL_DLLEXPORT uintptr_t jl_ptr_demangle(uintptr_t ptr) JL_NOTSAFEPOINT
{
    return ptr ^ _os_ptr_munge_token();
}
#endif


// Reject values that cannot be user-space longjmp targets. A wrong mangling
// scheme otherwise turns both values into effectively random addresses.
#if defined(_CPU_X86_64_) || defined(_CPU_RISCV64_)
#define JL_VA_USER_BITS 47
#elif defined(_CPU_AARCH64_)
// AArch64 uses its full unsigned VA range, including bit 47 on 48-bit kernels,
// and supports a 52-bit userspace range with LVA.
#define JL_VA_USER_BITS 52
#endif
JL_UNUSED static int valid_longjmp_target(uintptr_t sp, uintptr_t pc) JL_NOTSAFEPOINT
{
    if (sp == 0 || pc == 0 || sp % sizeof(void*) != 0)
        return 0;
#ifdef JL_VA_USER_BITS
    if ((sp >> JL_VA_USER_BITS) != 0 || (pc >> JL_VA_USER_BITS) != 0)
        return 0;
#endif
    return 1;
}

// Some notes: this simulates a longjmp call occurring in context `c`, as if the
// user was to set the PC in `c` to call longjmp and the PC in the longjmp to
// return here. This helps work around many cases where siglongjmp out of a
// signal handler is not supported (e.g. missing a _sigunaltstack call).
// Additionally note that this doesn't restore the MXCSR or FP control word
// (which some, but not most longjmp implementations do).  It also doesn't
// support shadow stacks, so if those are in use, you might need to use a direct
// jl_longjmp instead to leave the signal frame instead of relying on simulating
// it and attempting to return normally.
int jl_simulate_longjmp(jl_jmp_buf mctx, bt_context_t *c, int val) JL_NOTSAFEPOINT
{
    assert(val != 0); // setjmp's second return must be distinguishable
    msan_unpoison(mctx, sizeof(jl_jmp_buf)); // set by libc, which isn't instrumented for msan
#if (defined(_COMPILER_ASAN_ENABLED_) || defined(_COMPILER_TSAN_ENABLED_))
    // https://github.com/llvm/llvm-project/blob/main/compiler-rt/lib/hwasan/hwasan_interceptors.cpp
    return 0;
#elif defined(_OS_WINDOWS_)
    _JUMP_BUFFER* _ctx = (_JUMP_BUFFER*)mctx;
    #if defined(_CPU_X86_64_)
    c->Rbx = _ctx->Rbx;
    c->Rsp = _ctx->Rsp;
    c->Rbp = _ctx->Rbp;
    c->Rsi = _ctx->Rsi;
    c->Rdi = _ctx->Rdi;
    c->R12 = _ctx->R12;
    c->R13 = _ctx->R13;
    c->R14 = _ctx->R14;
    c->R15 = _ctx->R15;
    c->Rip = _ctx->Rip;
    memcpy(&c->Xmm6, &_ctx->Xmm6, 10 * sizeof(_ctx->Xmm6)); // Xmm6-Xmm15
    // c->MxCsr = _ctx->MxCsr;
    // c->FloatSave.ControlWord = _ctx->FpCsr;
    // c->SegGS[0] = _ctx->Frame;
    c->Rax = val;
    c->Rsp += sizeof(void*);
    // the interrupted code may have set the direction flag, which C code expects clear
    c->EFlags &= ~0x400;
    assert(c->Rsp % 16 == 0);
    return 1;
    #elif defined(_CPU_X86_)
    c->Ebp = _ctx->Ebp;
    c->Ebx = _ctx->Ebx;
    c->Edi = _ctx->Edi;
    c->Esi = _ctx->Esi;
    c->Esp = _ctx->Esp;
    c->Eip = _ctx->Eip;
    // c->SegFS[0] = _ctx->Registration;
    // c->FloatSave.ControlWord = _ctx->FpCsr;
    c->Eax = val;
    c->Esp += sizeof(void*);
    // the interrupted code may have set the direction flag, which C code expects clear
    c->EFlags &= ~0x400;
    // Scrub the interrupted x87 state to all-registers-empty (see the
    // linux i686 branch): the resumed code expects the function-boundary
    // FPU state. Both the legacy FNSAVE area and the FXSAVE area (used by
    // the kernel when SSE is present) are cleared.
    c->FloatSave.StatusWord = 0;
    c->FloatSave.TagWord = 0xffff;        // FNSAVE convention: all empty
    c->ExtendedRegisters[2] = c->ExtendedRegisters[3] = 0; // FSW
    c->ExtendedRegisters[4] = 0;          // abridged FTW: all empty
    assert(c->Esp % 16 == 0);
    return 1;
    #else
    #error Windows is currently only supported on x86 and x86_64
    #endif
#elif defined(_OS_LINUX_) && defined(__GLIBC__)
    if (!jl_ptr_demangle_available())
        return 0;
    __jmp_buf *_ctx = &mctx->__jmpbuf;
    #if defined(_CPU_AARCH64_) && !defined(JL_USE_FRAMEHOP)
    // Only on aarch64-linux libunwind uses a different struct than system's one:
    // <https://github.com/libunwind/libunwind/blob/e63e024b72d35d4404018fde1a546fde976da5c5/include/libunwind-aarch64.h#L193-L205>.
    struct unw_sigcontext *mc = &c->uc_mcontext;
    #else
    mcontext_t *mc = &c->uc_mcontext;
    #endif
    #if defined(_CPU_X86_)
    // https://github.com/bminor/glibc/blame/master/sysdeps/i386/__longjmp.S
    // https://github.com/bminor/glibc/blame/master/sysdeps/i386/jmpbuf-offsets.h
    // https://github.com/bminor/musl/blame/master/src/setjmp/i386/longjmp.s
    mc->gregs[REG_EBX] = (*_ctx)[0];
    mc->gregs[REG_ESI] = (*_ctx)[1];
    mc->gregs[REG_EDI] = (*_ctx)[2];
    mc->gregs[REG_EBP] = (*_ctx)[3];
    mc->gregs[REG_ESP] = (*_ctx)[4];
    mc->gregs[REG_EIP] = (*_ctx)[5];
    // ifdef PTR_DEMANGLE ?
    mc->gregs[REG_ESP] = jl_ptr_demangle(mc->gregs[REG_ESP]);
    mc->gregs[REG_EIP] = jl_ptr_demangle(mc->gregs[REG_EIP]);
    mc->gregs[REG_EAX] = val;
    // the interrupted code may have set the direction flag, which C code expects clear
    mc->gregs[REG_EFL] &= ~0x400;
    // The simulated longjmp resumes code that expects the i386 ABI's
    // function-boundary FPU state (an empty x87 register stack), but the
    // kernel will restore the *interrupted* state - possibly mid-computation
    // with live stack entries, which would overflow the target's x87 stack
    // and poison every later float result with NaNs. Scrub the saved x87
    // state to all-registers-empty (the control word is preserved).
    if (mc->fpregs != NULL) {
        mc->fpregs->sw = 0;               // clear TOP and exception flags
        mc->fpregs->tag = 0xffffffffu;    // all registers empty
    }
    return valid_longjmp_target(mc->gregs[REG_ESP], mc->gregs[REG_EIP]);
    #elif defined(_CPU_X86_64_)
    // https://github.com/bminor/glibc/blame/master/sysdeps/x86_64/__longjmp.S
    // https://github.com/bminor/glibc/blame/master/sysdeps/x86_64/jmpbuf-offsets.h
    // https://github.com/bminor/musl/blame/master/src/setjmp/x86_64/setjmp.s
    mc->gregs[REG_RBX] = (*_ctx)[0];
    mc->gregs[REG_RBP] = (*_ctx)[1];
    mc->gregs[REG_R12] = (*_ctx)[2];
    mc->gregs[REG_R13] = (*_ctx)[3];
    mc->gregs[REG_R14] = (*_ctx)[4];
    mc->gregs[REG_R15] = (*_ctx)[5];
    mc->gregs[REG_RSP] = (*_ctx)[6];
    mc->gregs[REG_RIP] = (*_ctx)[7];
    // ifdef PTR_DEMANGLE ?
    mc->gregs[REG_RBP] = jl_ptr_demangle(mc->gregs[REG_RBP]);
    mc->gregs[REG_RSP] = jl_ptr_demangle(mc->gregs[REG_RSP]);
    mc->gregs[REG_RIP] = jl_ptr_demangle(mc->gregs[REG_RIP]);
    mc->gregs[REG_RAX] = val;
    // the interrupted code may have set the direction flag, which C code expects clear
    mc->gregs[REG_EFL] &= ~0x400;
    return valid_longjmp_target(mc->gregs[REG_RSP], mc->gregs[REG_RIP]);
    #elif defined(_CPU_ARM_)
    // https://github.com/bminor/glibc/blame/master/sysdeps/arm/__longjmp.S
    // https://github.com/bminor/glibc/blame/master/sysdeps/arm/include/bits/setjmp.h
    // https://github.com/bminor/musl/blame/master/src/setjmp/arm/longjmp.S
    mc->arm_sp = (*_ctx)[0];
    mc->arm_lr = (*_ctx)[1];
    mc->arm_r4 = (*_ctx)[2]; // aka v1
    mc->arm_r5 = (*_ctx)[3]; // aka v2
    mc->arm_r6 = (*_ctx)[4]; // aka v3
    mc->arm_r7 = (*_ctx)[5]; // aka v4
    mc->arm_r8 = (*_ctx)[6]; // aka v5
    mc->arm_r9 = (*_ctx)[7]; // aka v6 aka sb
    mc->arm_r10 = (*_ctx)[8]; // aka v7 aka sl
    mc->arm_fp = (*_ctx)[10]; // aka v8 aka r11
    // ifdef PTR_DEMANGLE ?
    mc->arm_sp = jl_ptr_demangle(mc->arm_sp);
    mc->arm_lr = jl_ptr_demangle(mc->arm_lr);
    mc->arm_pc = mc->arm_lr;
    mc->arm_r0 = val;
    return valid_longjmp_target(mc->arm_sp, mc->arm_pc);
    #elif defined(_CPU_AARCH64_)
    // https://github.com/bminor/glibc/blame/master/sysdeps/aarch64/__longjmp.S
    // https://github.com/bminor/glibc/blame/master/sysdeps/aarch64/jmpbuf-offsets.h
    // https://github.com/bminor/musl/blame/master/src/setjmp/aarch64/longjmp.s
    // https://github.com/libunwind/libunwind/blob/ec171c9ba7ea3abb2a1383cee2988a7abd483a1f/src/aarch64/unwind_i.h#L62
    // The first record of __reserved holds the 128-bit V registers; d_k is the low
    // half of v_k, at vregs[2*k] when they are read as pairs. Only d8-d15 are callee-saved.
    #ifdef JL_USE_FRAMEHOP
    uint64_t *vregs = (uint64_t*)((struct fpsimd_context*)&mc->__reserved)->vregs;
    #else
    uint64_t *vregs = ((unw_fpsimd_context_t*)&mc->__reserved)->vregs;
    #endif
    mc->regs[19] = (*_ctx)[0];
    mc->regs[20] = (*_ctx)[1];
    mc->regs[21] = (*_ctx)[2];
    mc->regs[22] = (*_ctx)[3];
    mc->regs[23] = (*_ctx)[4];
    mc->regs[24] = (*_ctx)[5];
    mc->regs[25] = (*_ctx)[6];
    mc->regs[26] = (*_ctx)[7];
    mc->regs[27] = (*_ctx)[8];
    mc->regs[28] = (*_ctx)[9];
    mc->regs[29] = (*_ctx)[10]; // aka fp
    mc->regs[30] = (*_ctx)[11]; // aka lr
    // Yes, they did skip 12 when writing the code originally; and, no, I do not know why.
    mc->sp = (*_ctx)[13];
    vregs[2*8] = (*_ctx)[14]; // aka d8
    vregs[2*9] = (*_ctx)[15]; // aka d9
    vregs[2*10] = (*_ctx)[16]; // aka d10
    vregs[2*11] = (*_ctx)[17]; // aka d11
    vregs[2*12] = (*_ctx)[18]; // aka d12
    vregs[2*13] = (*_ctx)[19]; // aka d13
    vregs[2*14] = (*_ctx)[20]; // aka d14
    vregs[2*15] = (*_ctx)[21]; // aka d15
    // ifdef PTR_DEMANGLE ?
    mc->sp = jl_ptr_demangle(mc->sp);
    mc->regs[30] = jl_ptr_demangle(mc->regs[30]);
    mc->pc = mc->regs[30];
    mc->regs[0] = val;
    return valid_longjmp_target(mc->sp, mc->pc);
    #elif defined(_CPU_RISCV64_)
    // https://github.com/bminor/glibc/blob/master/sysdeps/riscv/bits/setjmp.h
    // https://github.com/llvm/llvm-project/blob/7714e0317520207572168388f22012dd9e152e9e/libunwind/src/Registers.hpp -> Registers_riscv
    mc->__gregs[1] = (*_ctx)->__pc;        // ra
    mc->__gregs[8] = (*_ctx)->__regs[0];   // s0
    mc->__gregs[9] = (*_ctx)->__regs[1];   // s1
    mc->__gregs[18] = (*_ctx)->__regs[2];  // s2
    mc->__gregs[19] = (*_ctx)->__regs[3];  // s3
    mc->__gregs[20] = (*_ctx)->__regs[4];  // s4
    mc->__gregs[21] = (*_ctx)->__regs[5];  // s5
    mc->__gregs[22] = (*_ctx)->__regs[6];  // s6
    mc->__gregs[23] = (*_ctx)->__regs[7];  // s7
    mc->__gregs[24] = (*_ctx)->__regs[8];  // s8
    mc->__gregs[25] = (*_ctx)->__regs[9];  // s9
    mc->__gregs[26] = (*_ctx)->__regs[10]; // s10
    mc->__gregs[27] = (*_ctx)->__regs[11]; // s11
    mc->__gregs[2] = (*_ctx)->__sp;        // sp
    #ifndef __riscv_float_abi_soft
    mc->__fpregs.__d.__f[8] = (unsigned long long) (*_ctx)->__fpregs[0];   // fs0
    mc->__fpregs.__d.__f[9] = (unsigned long long) (*_ctx)->__fpregs[1];   // fs1
    mc->__fpregs.__d.__f[18] = (unsigned long long) (*_ctx)->__fpregs[2];  // fs2
    mc->__fpregs.__d.__f[19] = (unsigned long long) (*_ctx)->__fpregs[3];  // fs3
    mc->__fpregs.__d.__f[20] = (unsigned long long) (*_ctx)->__fpregs[4];  // fs4
    mc->__fpregs.__d.__f[21] = (unsigned long long) (*_ctx)->__fpregs[5];  // fs5
    mc->__fpregs.__d.__f[22] = (unsigned long long) (*_ctx)->__fpregs[6];  // fs6
    mc->__fpregs.__d.__f[23] = (unsigned long long) (*_ctx)->__fpregs[7];  // fs7
    mc->__fpregs.__d.__f[24] = (unsigned long long) (*_ctx)->__fpregs[8];  // fs8
    mc->__fpregs.__d.__f[25] = (unsigned long long) (*_ctx)->__fpregs[9];  // fs9
    mc->__fpregs.__d.__f[26] = (unsigned long long) (*_ctx)->__fpregs[10]; // fs10
    mc->__fpregs.__d.__f[27] = (unsigned long long) (*_ctx)->__fpregs[11]; // fs11
    #endif
    // ifdef PTR_DEMANGLE ?
    mc->__gregs[REG_SP] = jl_ptr_demangle(mc->__gregs[REG_SP]);
    mc->__gregs[REG_RA] = jl_ptr_demangle(mc->__gregs[REG_RA]);
    mc->__gregs[REG_PC] = mc->__gregs[REG_RA];
    mc->__gregs[REG_A0] = val;
    return valid_longjmp_target(mc->__gregs[REG_SP], mc->__gregs[REG_PC]);
    #else
    #pragma message("jl_record_backtrace not defined for ASM/SETJMP on unknown linux")
    (void)mc;
    (void)mctx;
    return 0;
    #endif
#elif defined(_OS_DARWIN_)
    #if defined(_CPU_X86_64_)
    // from https://github.com/apple/darwin-libplatform/blob/main/src/setjmp/x86_64/_setjmp.s
    x86_thread_state64_t *mc = (x86_thread_state64_t*)c;
    mc->__rbx = ((uint64_t*)mctx)[0];
    mc->__rbp = ((uint64_t*)mctx)[1];
    mc->__rsp = ((uint64_t*)mctx)[2];
    mc->__r12 = ((uint64_t*)mctx)[3];
    mc->__r13 = ((uint64_t*)mctx)[4];
    mc->__r14 = ((uint64_t*)mctx)[5];
    mc->__r15 = ((uint64_t*)mctx)[6];
    mc->__rip = ((uint64_t*)mctx)[7];
    // added in libsystem_platform 177.200.16 (macOS Mojave 10.14.3)
    // prior to that _os_ptr_munge_token was (hopefully) typically 0,
    // so x ^ 0 == x and this is a no-op
    mc->__rbp = jl_ptr_demangle(mc->__rbp);
    mc->__rsp = jl_ptr_demangle(mc->__rsp);
    mc->__rip = jl_ptr_demangle(mc->__rip);
    mc->__rax = val;
    // the interrupted code may have set the direction flag, which C code expects clear
    mc->__rflags &= ~0x400;
    assert(mc->__rsp % 16 == 0);
    return 1;
    #elif defined(_CPU_AARCH64_)
    // from https://github.com/apple/darwin-libplatform/blob/main/src/setjmp/arm64/setjmp.s
    // https://github.com/apple/darwin-xnu/blob/main/osfmk/mach/arm/_structs.h
    // https://github.com/llvm/llvm-project/blob/7714e0317520207572168388f22012dd9e152e9e/libunwind/src/Registers.hpp -> Registers_arm64
    arm_thread_state64_t *mc = (arm_thread_state64_t*)c;
    mc->__x[19] = ((uint64_t*)mctx)[0];
    mc->__x[20] = ((uint64_t*)mctx)[1];
    mc->__x[21] = ((uint64_t*)mctx)[2];
    mc->__x[22] = ((uint64_t*)mctx)[3];
    mc->__x[23] = ((uint64_t*)mctx)[4];
    mc->__x[24] = ((uint64_t*)mctx)[5];
    mc->__x[25] = ((uint64_t*)mctx)[6];
    mc->__x[26] = ((uint64_t*)mctx)[7];
    mc->__x[27] = ((uint64_t*)mctx)[8];
    mc->__x[28] = ((uint64_t*)mctx)[9];
    mc->__x[10] = ((uint64_t*)mctx)[10];
    mc->__x[11] = ((uint64_t*)mctx)[11];
    mc->__x[12] = ((uint64_t*)mctx)[12];
    // 13 is reserved/unused
    // 14-21 are d8-d15. What follows `mc` in memory depends on the caller
    // (NEON state in a signal context, libunwind's FP registers in an
    // unw_context_t, nothing in a Mach exception reply), so they are
    // restored separately, by jl_simulate_longjmp_neon.
    mc->__fp = jl_ptr_demangle(mc->__x[10]);
    mc->__lr = jl_ptr_demangle(mc->__x[11]);
    mc->__x[12] = jl_ptr_demangle(mc->__x[12]);
    mc->__sp = mc->__x[12];
    // libunwind is broken for signed-pointers, but perhaps best not to leave the signed pointer lying around either
    mc->__pc = ptrauth_strip(mc->__lr, 0);
    mc->__pad = 0; // aka __ra_sign_state = not signed
    mc->__x[0] = val;
    assert(mc->__sp % 16 == 0);
    return 1;
    #else
    #pragma message("jl_record_backtrace not defined for ASM/SETJMP on unknown darwin")
    (void)mctx;
    return 0;
#endif
#elif defined(_OS_FREEBSD_)
    mcontext_t *mc = &c->uc_mcontext;
    #if defined(_CPU_X86_64_)
    // https://github.com/freebsd/freebsd-src/blob/releng/13.1/lib/libc/amd64/gen/_setjmp.S
    mc->mc_rip = ((long*)mctx)[0];
    mc->mc_rbx = ((long*)mctx)[1];
    mc->mc_rsp = ((long*)mctx)[2];
    mc->mc_rbp = ((long*)mctx)[3];
    mc->mc_r12 = ((long*)mctx)[4];
    mc->mc_r13 = ((long*)mctx)[5];
    mc->mc_r14 = ((long*)mctx)[6];
    mc->mc_r15 = ((long*)mctx)[7];
    mc->mc_rax = val;
    mc->mc_rsp += sizeof(void*);
    // the interrupted code may have set the direction flag, which C code expects clear
    mc->mc_rflags &= ~0x400;
    return valid_longjmp_target(mc->mc_rsp, mc->mc_rip);
    #elif defined(_CPU_AARCH64_)
    // https://github.com/freebsd/freebsd-src/blob/main/lib/libc/aarch64/gen/_setjmp.S
    // The jump buffer is a packed array of 8-byte words (the __int128_t element
    // type in <machine/setjmp.h> only forces alignment/size, it is not the stride):
    //   [0] magic, [1] sp, [2..13] x19..x30, [14..21] d8..d15
    uint64_t magic = ((uint64_t*)mctx)[0];
    if (magic != 0xfb5d25837d7ff700 /* _JB_MAGIC__SETJMP */ &&
        magic != 0xfb5d25837d7ff701 /* _JB_MAGIC_SETJMP */)
        return 0;
    mc->mc_gpregs.gp_sp = ((long*)mctx)[1];
    mc->mc_gpregs.gp_x[19] = ((long*)mctx)[2];
    mc->mc_gpregs.gp_x[20] = ((long*)mctx)[3];
    mc->mc_gpregs.gp_x[21] = ((long*)mctx)[4];
    mc->mc_gpregs.gp_x[22] = ((long*)mctx)[5];
    mc->mc_gpregs.gp_x[23] = ((long*)mctx)[6];
    mc->mc_gpregs.gp_x[24] = ((long*)mctx)[7];
    mc->mc_gpregs.gp_x[25] = ((long*)mctx)[8];
    mc->mc_gpregs.gp_x[26] = ((long*)mctx)[9];
    mc->mc_gpregs.gp_x[27] = ((long*)mctx)[10];
    mc->mc_gpregs.gp_x[28] = ((long*)mctx)[11];
    mc->mc_gpregs.gp_x[29] = ((long*)mctx)[12]; // aka fp
    mc->mc_gpregs.gp_lr = ((long*)mctx)[13]; // aka x30
    // d8-d15 are the low halves of q8-q15
    for (int i = 0; i < 8; i++)
        mc->mc_fpregs.fp_q[8 + i] = ((uint64_t*)mctx)[14 + i];
    mc->mc_flags |= _MC_FP_VALID;
    // AArch64 resumes from a signal at ELR, not LR, so the restored return
    // address has to be installed as the pc as well.
    mc->mc_gpregs.gp_elr = mc->mc_gpregs.gp_lr;
    mc->mc_gpregs.gp_x[0] = val;
    return valid_longjmp_target(mc->mc_gpregs.gp_sp, mc->mc_gpregs.gp_elr);
    #else
    #pragma message("jl_record_backtrace not defined for ASM/SETJMP on unknown freebsd")
    (void)mctx;
    return 0;
    #endif
#else
return 0;
#endif
}

#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_)
void jl_simulate_longjmp_neon(jl_jmp_buf mctx, arm_neon_state64_t *fp) JL_NOTSAFEPOINT
{
    // words 14-21 of the jmp_buf (see jl_simulate_longjmp); writing d_k
    // zeroes the upper half of v_k, as longjmp's `ldp d8, d9` does
    for (int i = 0; i < 8; i++)
        fp->__v[8 + i] = ((uint64_t*)mctx)[14 + i];
}
#endif

JL_DLLEXPORT size_t jl_try_record_thread_backtrace(jl_ptls_t ptls2, jl_bt_element_t *bt_data, size_t max_bt_size)
{
    int16_t tid = ptls2->tid;
    jl_task_t *t = NULL;
    bt_context_t *context = NULL;
    bt_context_t c;
    size_t bt_size = 0;
    if (jl_thread_suspend(tid, &c)) {
        // thread is stopped, safe to read the task it was running before we stopped it
        t = jl_atomic_load_relaxed(&ptls2->current_task);
        context = &c;
        bt_size = rec_backtrace_ctx(bt_data, max_bt_size, context, ptls2->previous_task ? NULL : t->gcstack);
        jl_thread_resume(tid);
    }
    return bt_size;
}

static size_t rec_backtrace_task(jl_task_t *t, bt_context_t *c, int use_ctx,  jl_bt_element_t *bt_data, size_t max_bt_size, int all_tasks_profiler) JL_NOTSAFEPOINT
{
    if (!use_ctx && !t->ctx.copy_stack && t->ctx.started && t->ctx.ctx != NULL) {
        // need to read the context from the task stored state
        jl_jmp_buf *mctx = &t->ctx.ctx->uc_mcontext;
#if defined(JL_TASK_SWITCH_WINDOWS)
        memset(c, 0, sizeof(*c));
        if (jl_simulate_longjmp(*mctx, c, 1))
            use_ctx = 1;
#elif defined(JL_TASK_SWITCH_LIBUNWIND)
        context = t->ctx.ctx;
#elif defined(JL_TASK_SWITCH_ASM)
        memset(c, 0, sizeof(*c));
        if (jl_simulate_longjmp(*mctx, c, 1))
            use_ctx = 1;
#else
     #pragma message("jl_record_backtrace not defined for unknown task system")
#endif
    }
    if (use_ctx)
        return rec_backtrace_ctx(bt_data, max_bt_size, c, all_tasks_profiler ? NULL : t->gcstack);
    return 0;
}

JL_DLLEXPORT jl_record_backtrace_result_t jl_record_backtrace(jl_task_t *t, jl_bt_element_t *bt_data, size_t max_bt_size, int all_tasks_profiler) JL_NOTSAFEPOINT
{
    jl_record_backtrace_result_t result = {0, -1};
    int16_t tid = INT16_MAX; // assign invalid id to non-native tasks
    jl_task_t *ct = NULL;
    if (!all_tasks_profiler) {
        ct = jl_get_current_task();
        if (ct) {
            tid = ct->ptls->tid;
            if (t == ct) {
                // may be in a signal handler, as for the task dump of a fatal signal
                jl_unw_here_t context;
                memset(&context, 0, sizeof(context));
                if (jl_unw_get(&context) == 0)
                    result.bt_size = jl_unw_backtrace(&context, bt_data, max_bt_size, 0, 0);
                result.tid = tid;
                return result;
            }
        }
    }
    bt_context_t c;
    int16_t old;
    while (1) {
        old = -1;
        // Try to lock this task, if free, otherwise get the id of the thread running it
        if (jl_atomic_cmpswap(&t->tid, &old, tid))
            break; // temporary claim successful
        if (old == INT16_MAX)
            return result; // another (non-native) thread already claimed it
        if (old == tid)
            break; // already claimed by this thread
        // Try to stop that thread
        if (!jl_thread_suspend(old, &c)) {
            if (jl_atomic_load_relaxed(&t->tid) != old)
                continue;
            return result;
        }
        if (jl_atomic_load_relaxed(&t->tid) == old) {
            jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[old];
            int use_ctx = 0;
            if (ptls2->previous_task == t || // we might print the wrong stack here, since we can't know whether we executed the swapcontext yet or not, but it at least avoids trying to access the state inside uc_mcontext which might not be set yet
                (ptls2->previous_task == NULL && jl_atomic_load_relaxed(&ptls2->current_task) == t)) { // this case should be always accurate
                // use the thread context for the unwind state
                use_ctx = 1;
            }
            result.bt_size = rec_backtrace_task(t, &c, use_ctx, bt_data, max_bt_size, all_tasks_profiler);
            result.tid = old;
            jl_thread_resume(old);
            return result;
        }
        // got the wrong thread stopped, try again
        jl_thread_resume(old);
    }
    // This task is locked to our thread
    result.bt_size = rec_backtrace_task(t, &c, 0, bt_data, max_bt_size, all_tasks_profiler);
    result.tid = old;
    if (old == -1)
        jl_atomic_store_relaxed(&t->tid, old);
    return result;
}

//--------------------------------------------------
// Tools for interactive debugging in gdb

JL_DLLEXPORT void jl_gdblookup(void* ip) JL_NOTSAFEPOINT
{
    jl_fprint_native_codeloc(ios_safe_stderr, (uintptr_t)ip);
}

// Print backtrace for current exception in catch block
JL_DLLEXPORT void jl_fprint_backtrace(ios_t *s) JL_NOTSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    if (ct->ptls == NULL)
        return;
    jl_excstack_t *stack = ct->excstack;
    if (!stack)
        return;
    size_t i, bt_size = jl_excstack_bt_size(stack, stack->top);
    jl_bt_element_t *bt_data = jl_excstack_bt_data(stack, stack->top);
    for (i = 0; i < bt_size; i += jl_bt_entry_size(bt_data + i)) {
        jl_fprint_bt_entry_codeloc(s, bt_data + i);
    }
}

JL_DLLEXPORT void jlbacktrace(void) JL_NOTSAFEPOINT
{
    jl_fprint_backtrace(ios_safe_stderr);
}

JL_DLLEXPORT void jl_print_backtrace(void) JL_NOTSAFEPOINT
{
    jl_fprint_backtrace(ios_safe_stderr);
}

// Print backtrace for specified task to `s`
JL_DLLEXPORT void jl_fprint_backtracet(ios_t *s, jl_task_t *t) JL_NOTSAFEPOINT
{
    jl_bt_element_t *bt_data;
    jl_task_t *ct = jl_get_current_task();
    size_t max_bt_size;
    if (ct && ct->ptls != NULL) {
        jl_ptls_t ptls = ct->ptls;
        ptls->bt_size = 0;
        bt_data = ptls->bt_data;
        max_bt_size = JL_MAX_BT_SIZE;
    }
    else {
        max_bt_size = 1024; //8kb of stack should be safe
        bt_data = (jl_bt_element_t *)alloca(max_bt_size * sizeof(jl_bt_element_t));
    }
    jl_record_backtrace_result_t r = jl_record_backtrace(t, bt_data, max_bt_size, 0);
    size_t bt_size = r.bt_size;
    size_t i;
    for (i = 0; i < bt_size; i += jl_bt_entry_size(bt_data + i)) {
        jl_fprint_bt_entry_codeloc(s, bt_data + i);
    }
    if (bt_size == 0)
        jl_safe_fprintf(s, "      no backtrace recorded\n");
}

JL_DLLEXPORT void jlbacktracet(jl_task_t *t) JL_NOTSAFEPOINT
{
    jl_fprint_backtracet(ios_safe_stderr, t);
}

// Print backtraces for all live tasks, for all threads, to jl_safe_printf stderr
JL_DLLEXPORT void jl_fprint_task_backtraces(ios_t *s, int show_done) JL_NOTSAFEPOINT
{
    size_t nthreads = jl_atomic_load_acquire(&jl_n_threads);
    jl_ptls_t *allstates = jl_atomic_load_relaxed(&jl_all_tls_states);
    for (size_t i = 0; i < nthreads; i++) {
        jl_ptls_t ptls2 = allstates[i];
        if (gc_is_collector_thread(i)) {
            jl_safe_fprintf(s, "==== Skipping backtrace for parallel/concurrent GC thread %zu\n", i + 1);
            continue;
        }
        if (ptls2 == NULL) {
            continue;
        }
        small_arraylist_t *live_tasks = &ptls2->gc_tls_common.heap.live_tasks;
        size_t n = mtarraylist_length(live_tasks);
        int t_state = JL_TASK_STATE_DONE;
        jl_task_t *t = ptls2->root_task;
        if (t != NULL)
            t_state = jl_atomic_load_relaxed(&t->_state);
        jl_safe_fprintf(s, "==== Thread %d created %zu live tasks\n",
                ptls2->tid + 1, n + (t_state != JL_TASK_STATE_DONE));
        if (show_done || t_state != JL_TASK_STATE_DONE) {
            jl_safe_fprintf(s, "     ---- Root task (%p)\n", ptls2->root_task);
            if (t != NULL) {
                jl_safe_fprintf(s, "          (sticky: %d, started: %d, state: %d, tid: %d)\n",
                        t->sticky, t->ctx.started, t_state,
                        jl_atomic_load_relaxed(&t->tid) + 1);
                jl_fprint_backtracet(s, t);
            }
            jl_safe_fprintf(s, "     ---- End root task\n");
        }

        for (size_t j = 0; j < n; j++) {
            jl_task_t *t = (jl_task_t*)mtarraylist_get(live_tasks, j);
            if (t == NULL)
                continue;
            int t_state = jl_atomic_load_relaxed(&t->_state);
            if (!show_done && t_state == JL_TASK_STATE_DONE)
                continue;
            jl_safe_fprintf(s, "     ---- Task %zu (%p)\n", j + 1, t);
            // n.b. this information might not be consistent with the stack printing after it, since it could start running or change tid, etc.
            jl_safe_fprintf(s, "          (sticky: %d, started: %d, state: %d, tid: %d)\n",
                    t->sticky, t->ctx.started, t_state,
                    jl_atomic_load_relaxed(&t->tid) + 1);
            jl_fprint_backtracet(ios_safe_stderr, t);
            jl_safe_fprintf(s, "     ---- End task %zu\n", j + 1);
        }
        jl_safe_fprintf(s, "==== End thread %d\n", ptls2->tid + 1);
    }
    jl_safe_fprintf(s, "==== Done\n");
}

// Print backtraces for all live tasks, for all threads, to jl_safe_printf stderr
JL_DLLEXPORT void jl_print_task_backtraces(int show_done) JL_NOTSAFEPOINT
{
    jl_fprint_task_backtraces(ios_safe_stderr, show_done);
}

#ifdef __cplusplus
}
#endif
