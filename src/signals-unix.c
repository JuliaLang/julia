// This file is a part of Julia. License is MIT: https://julialang.org/license

// Note that this file is `#include`d by "signal-handling.c"

#include <signal.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/mman.h>
#include <pthread.h>
#include <time.h>
#include <errno.h>

#include "julia.h"
#include "julia_internal.h"

#if defined(_OS_DARWIN_) && !defined(MAP_ANONYMOUS)
#define MAP_ANONYMOUS MAP_ANON
#endif

#ifdef __APPLE__
#include <AvailabilityMacros.h>
#ifdef MAC_OS_X_VERSION_10_9
#include <sys/_types/_ucontext64.h>
#else
#define __need_ucontext64_t
#include <machine/_structs.h>
#endif
#endif

// Figure out the best signals/timers to use for this platform
#if defined(__APPLE__) // Darwin's mach ports allow signal-free thread management
#define HAVE_MACH
#define HAVE_KEVENT
#elif defined(__OpenBSD__)
#define HAVE_KEVENT
#else // generic Linux or FreeBSD
#define HAVE_TIMER
#endif

#ifdef HAVE_KEVENT
#include <sys/event.h>
#endif
#ifdef _OS_FREEBSD_
#include <sys/procctl.h>
#endif

// 8M signal stack, same as default stack size (though we barely use this)
static const size_t sig_stack_size = 8 * 1024 * 1024;

#include "julia_gcext.h"
#include "julia_assert.h"

// helper function for returning the unw_context_t inside a ucontext_t
static bt_context_t *jl_to_bt_context(void *sigctx) JL_NOTSAFEPOINT
{
#ifdef __APPLE__
    return (bt_context_t*)&((ucontext64_t*)sigctx)->uc_mcontext64->__ss;
#elif defined(_CPU_ARM_)
    // libunwind does not use `ucontext_t` on ARM.
    // `unw_context_t` is a struct of 16 `unsigned long` which should
    // have the same layout as the `arm_r0` to `arm_pc` fields in `sigcontext`
    ucontext_t *ctx = (ucontext_t*)sigctx;
    return (bt_context_t*)&ctx->uc_mcontext.arm_r0;
#else
    return (bt_context_t*)sigctx;
#endif
}

static int thread0_exit_count = 0;
static void jl_exit_thread0(int signo, jl_bt_element_t *bt_data, size_t bt_size);
static void jl_longjmp_in_ctx(int sig, void *_ctx, jl_jmp_buf jmpbuf, int val);

static int is_addr_on_sigstack(jl_ptls_t ptls, void *ptr) JL_NOTSAFEPOINT
{
    // One guard page for signal_stack.
    return ptls->signal_stack == NULL ||
           ((char*)ptr >= (char*)ptls->signal_stack - jl_page_size &&
            (char*)ptr <= (char*)ptls->signal_stack + (ptls->signal_stack_size ? ptls->signal_stack_size : sig_stack_size));
}

#if !defined(_OS_DARWIN_)
extern void jl_fake_signal_return(void);
// A trampoline function that does the stack manipulations for jl_call_in_ctx/jl_call_in_state
// The callee-saved registers still may get smashed (by the cdecl fptr), since we didn't explicitly copy all of the
// state to the stack (to build a real sigreturn frame).
#if ((defined(_OS_LINUX_) || defined(_OS_FREEBSD_) || defined(_OS_OPENBSD_)) && defined(_CPU_X86_64_)) || \
    ((defined(_OS_LINUX_) || defined(_OS_FREEBSD_)) && (defined(_CPU_X86_) || defined(_CPU_AARCH64_)))
// Defined in arch/<arch>/unix_signal_call_trampoline.S
#else
extern void JL_NORETURN jl_fake_signal_return(void)
{
    CFI_NORETURN
    abort();
}
#endif

static inline uintptr_t jl_get_rsp_from_ctx(const void *_ctx)
{
#if defined(_OS_LINUX_) && defined(_CPU_X86_64_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.gregs[REG_RSP];
#elif defined(_OS_LINUX_) && defined(_CPU_X86_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.gregs[REG_ESP];
#elif defined(_OS_LINUX_) && defined(_CPU_AARCH64_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.sp;
#elif defined(_OS_LINUX_) && defined(_CPU_ARM_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.arm_sp;
#elif defined(_OS_LINUX_) && (defined(_CPU_RISCV64_))
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.__gregs[REG_SP];
#elif defined(_OS_FREEBSD_) && defined(_CPU_X86_64_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.mc_rsp;
#elif defined(_OS_FREEBSD_) && defined(_CPU_AARCH64_)
    const ucontext_t *ctx = (const ucontext_t*)_ctx;
    return ctx->uc_mcontext.mc_gpregs.gp_sp;
#elif defined(_OS_OPENBSD_) && defined(_CPU_X86_64_)
    const struct sigcontext *ctx = (const struct sigcontext *)_ctx;
    return ctx->sc_rsp;
#else
    // TODO Add support for PowerPC(64)?
    return 0;
#endif
}

// Modify signal context `_ctx` so that `fptr` will execute when the signal returns, on the stack below `rsp`
// The function `fptr` itself must not return.
JL_NO_ASAN static void jl_call_in_ctx(jl_ptls_t ptls, void (*fptr)(void) JL_CANSAFEPOINT, int sig, void *_ctx, uintptr_t rsp)
{
    // Modifying the ucontext should work but there is concern that
    // sigreturn oriented programming mitigation can work against us
    // by rejecting ucontext that is modified.
    // The current (staged) implementation in the Linux Kernel only
    // checks that the syscall is made in the signal handler and that
    // the ucontext address is valid. Hopefully the value of the ucontext
    // will not be part of the validation...
    rsp = (rsp - 256) & ~(uintptr_t)15; // redzone and re-alignment
    assert(rsp % 16 == 0);
#if defined(_OS_LINUX_) && defined(_CPU_X86_64_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->uc_mcontext.gregs[REG_RIP];
    ptls->signal_ctx_sp = ctx->uc_mcontext.gregs[REG_RSP];
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.gregs[REG_RDI];
    ctx->uc_mcontext.gregs[REG_RSP] = rsp; // set stack pointer
    ctx->uc_mcontext.gregs[REG_RDI] = (uintptr_t)&ptls->signal_ctx_pc; // first arg points to signal_ctx
    ctx->uc_mcontext.gregs[REG_RIP] = (uintptr_t)&jl_fake_signal_return; // "call" jl_fake_signal_return
#elif defined(_OS_FREEBSD_) && defined(_CPU_X86_64_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->uc_mcontext.mc_rip;
    ptls->signal_ctx_sp = ctx->uc_mcontext.mc_rsp;
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.mc_rdi;
    ctx->uc_mcontext.mc_rsp = rsp; // set stack pointer
    ctx->uc_mcontext.mc_rdi = (uintptr_t)&ptls->signal_ctx_pc; // first arg points to signal_ctx
    ctx->uc_mcontext.mc_rip = (uintptr_t)&jl_fake_signal_return; // "call" jl_fake_signal_return
#elif defined(_OS_LINUX_) && defined(_CPU_X86_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->uc_mcontext.gregs[REG_EIP];
    ptls->signal_ctx_sp = ctx->uc_mcontext.gregs[REG_ESP];
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.gregs[REG_EAX];
    ctx->uc_mcontext.gregs[REG_ESP] = rsp; // set stack pointer
    ctx->uc_mcontext.gregs[REG_EAX] = (uintptr_t)&ptls->signal_ctx_pc; // set eax to point to signal_ctx
    ctx->uc_mcontext.gregs[REG_EIP] = (uintptr_t)&jl_fake_signal_return; // "call" jl_fake_signal_return
#elif defined(_OS_FREEBSD_) && defined(_CPU_X86_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->uc_mcontext.mc_eip;
    ptls->signal_ctx_sp = ctx->uc_mcontext.mc_esp;
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.mc_eax;
    ctx->uc_mcontext.mc_esp = rsp; // set stack pointer
    ctx->uc_mcontext.mc_eax = (uintptr_t)&ptls->signal_ctx_pc; // set eax to point to signal_ctx
    ctx->uc_mcontext.mc_eip = (uintptr_t)&jl_fake_signal_return; // "call" jl_fake_signal_return
#elif defined(_OS_OPENBSD_) && defined(_CPU_X86_64_)
    struct sigcontext *ctx = (struct sigcontext *)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->sc_rip;
    ptls->signal_ctx_sp = ctx->sc_rsp;
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->sc_rdi;
    ctx->sc_rsp = rsp; // set stack pointer
    ctx->sc_rdi = (uintptr_t)&ptls->signal_ctx_pc; // first arg points to signal_ctx
    ctx->sc_rip = (uintptr_t)&jl_fake_signal_return; // "call" jl_fake_signal_return
#elif defined(_OS_LINUX_) && defined(_CPU_AARCH64_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = (uintptr_t)ctx->uc_mcontext.pc;
    ptls->signal_ctx_sp = ctx->uc_mcontext.sp;
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.regs[0];
    ctx->uc_mcontext.sp = rsp; // sp
    ctx->uc_mcontext.regs[0] = (uintptr_t)&ptls->signal_ctx_pc; // first arg points to signal_ctx
    ctx->uc_mcontext.pc = (uint64_t)&jl_fake_signal_return; // pc
    ctx->uc_mcontext.regs[30] = 0; // clear lr (x30)
#elif defined(_OS_FREEBSD_) && defined(_CPU_AARCH64_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    // Save context in ptls for stack unwinding
    ptls->signal_ctx_pc = ctx->uc_mcontext.mc_gpregs.gp_elr;
    ptls->signal_ctx_sp = ctx->uc_mcontext.mc_gpregs.gp_sp;
    ptls->signal_ctx_fptr = fptr;
    ptls->signal_ctx_arg = ctx->uc_mcontext.mc_gpregs.gp_x[0];
    ctx->uc_mcontext.mc_gpregs.gp_sp = rsp; // set stack pointer
    ctx->uc_mcontext.mc_gpregs.gp_x[0] = (uintptr_t)&ptls->signal_ctx_pc; // first arg points to signal_ctx
    ctx->uc_mcontext.mc_gpregs.gp_elr = (uintptr_t)&jl_fake_signal_return; // pc
    ctx->uc_mcontext.mc_gpregs.gp_lr = 0; // clear lr (x30)
#elif defined(_OS_LINUX_) && defined(_CPU_ARM_)
    ucontext_t *ctx = (ucontext_t*)_ctx;
    uintptr_t target = (uintptr_t)fptr;
    // Apparently some glibc's sigreturn target is running in thumb state.
    // Mimic a `bx` instruction by setting the T(5) bit of CPSR
    // depending on the target address.
    uintptr_t cpsr = ctx->uc_mcontext.arm_cpsr;
    // Thumb mode function pointer should have the lowest bit set
    if (target & 1) {
        target = target & ~((uintptr_t)1);
        cpsr = cpsr | (1 << 5);
    }
    else {
        cpsr = cpsr & ~(1 << 5);
    }
    ctx->uc_mcontext.arm_cpsr = cpsr;
    ctx->uc_mcontext.arm_sp = rsp;
    ctx->uc_mcontext.arm_lr = 0; // Clear link register
    ctx->uc_mcontext.arm_pc = target;
#elif defined(_OS_LINUX_) && (defined(_CPU_RISCV64_))
    ucontext_t *ctx = (ucontext_t*)_ctx;
    ctx->uc_mcontext.__gregs[REG_SP] = rsp;
    ctx->uc_mcontext.__gregs[REG_RA] = 0; // Clear return address address (ra)
    ctx->uc_mcontext.__gregs[REG_PC] = (uintptr_t)fptr;
#else
#pragma message("julia: throw-in-context not supported on this platform")
    // TODO Add support for PowerPC(64)?
    sigset_t sset;
    sigemptyset(&sset);
    sigaddset(&sset, sig);
    pthread_sigmask(SIG_UNBLOCK, &sset, NULL);
    fptr();
#endif
}
#endif

// Throw the pending exception to `ct->eh`. The handler starts with `jl_eh_restore_state`, which copies
// the backtrace to `ct->excstack`. After a stack overflow, it can have too little stack left to allocate
// memory for that, so allocate it here, on the signal stack.
static void JL_NORETURN jl_throw_in_ctx_cb(void) JL_CANSAFEPOINT_ENTER_LEAVE
{
    jl_task_t *ct = jl_get_current_task();
    jl_ptls_t ptls = ct->ptls;
    // A finalizer that overflows the signal stack would end the process, so don't run any here. Until
    // this is reset, `jl_abandon_try_commit` also refuses to abandon the task.
    ptls->finalizers_inhibited++;
    jl_handler_t *eh = ct->eh;
    ct->gcstack = eh->gcstack;
    int8_t old_state = jl_gc_unsafe_enter(ptls);
    // GC extensions that scan stacks expect the GC to run on the stack of the current task. If there can
    // be one, disable the GC here. A collection that is due then starts in the handler.
    int gc_disabled = jl_gc_conservative_gc_support_enabled() && jl_gc_enable(0);
    // `JL_CATCH` would take the pending exception
    jl_value_t *e = ptls->sig_exception;
    ptls->sig_exception = NULL;
    JL_TRY {
        jl_reserve_excstack(ct, &ct->excstack, ptls->bt_size);
        // Run a collection that is due here instead of in the handler. It can have been due before, or be
        // due because of the allocation above.
        jl_gc_alloc(ptls, sizeof(void*), jl_nothing_type);
    }
    JL_CATCH {
        // Out of memory. `ptls->bt_size` is 0 now, so the pending exception has no backtrace.
    }
    if (gc_disabled)
        jl_gc_enable(1);
    ptls->sig_exception = e;
    jl_gc_unsafe_leave(ptls, old_state);
    ptls->finalizers_inhibited--;
    jl_longjmp(eh->eh_ctx, 1);
    jl_unreachable();
}

// Make `e` the pending exception of the thread `ptls`, and return the handler of its task `ct` to
// throw it to. This pops the current handler if it can't be used.
static jl_handler_t *jl_set_sig_exception(jl_ptls_t ptls, jl_task_t *ct, jl_value_t *e) JL_NOTSAFEPOINT
{
    // A handler starts with `jl_eh_restore_state`, which first pops it, and later takes the pending
    // exception. So if the handler that the pending exception was thrown to is still `ct->eh`, the
    // stack overflowed before it was popped. It would do so again, so continue with the next one.
    if (ptls->sig_exception != NULL && ct->eh != NULL && ct->eh == ptls->sig_eh)
        ct->eh = ct->eh->prev;
    ptls->sig_eh = ct->eh;
    ptls->sig_exception = e;
    return ct->eh;
}

static void jl_throw_in_ctx(jl_task_t *ct, jl_value_t *e, int sig, void *sigctx)
{
    jl_ptls_t ptls = ct->ptls;
    assert(!jl_get_safe_restore());
    // This redirect abandons every frame between the interrupted context and
    // the handler. A reset context published in one of those frames would
    // dangle - and unlike the chains below, it may be consumed
    // asynchronously (a pending cancellation signal, or an off-thread
    // sender) before any handler code runs - so clear it before rewriting
    // the context. The matching jl_eh_restore_state republishes the outer
    // context saved at handler entry. The same applies to a foreign-call
    // cancellation-handler guard published in an abandoned frame.
    jl_atomic_store_release(&ct->reset_ctx, NULL);
    jl_atomic_store_release(&ct->cancel_handler_ctx, NULL);
    ptls->bt_size =
        rec_backtrace_ctx(ptls->bt_data, JL_MAX_BT_SIZE, jl_to_bt_context(sigctx),
                            ct->gcstack);
    ptls->io_wait = 0;
    jl_handler_t *eh = jl_set_sig_exception(ptls, ct, e);
    if (eh != NULL) {
        asan_unpoison_task_stack(ct, &eh->eh_ctx);
#if !defined(_OS_DARWIN_)
        if (!is_addr_on_sigstack(ptls, (void*)jl_get_rsp_from_ctx(sigctx))) {
            size_t ssize = ptls->signal_stack_size ? ptls->signal_stack_size : sig_stack_size;
            jl_call_in_ctx(ptls, jl_throw_in_ctx_cb, sig, sigctx, (uintptr_t)ptls->signal_stack + ssize);
            // Don't unwind into the interrupted code from there. If there is no memory for its backtrace,
            // the `OutOfMemoryError` would get one that is about as long, so throwing it would fail for the
            // same reason, again and again.
            ptls->signal_ctx_pc = 0;
            return;
        }
#endif
        jl_longjmp_in_ctx(sig, sigctx, eh->eh_ctx, 1);
    }
    else {
        jl_no_exc_handler(e, ct);
    }
}

static pthread_t signals_thread;

static int is_addr_on_stack(jl_task_t *ct, void *addr) JL_NOTSAFEPOINT
{
    if (ct->ctx.copy_stack) {
        jl_ptls_t ptls = ct->ptls;
        return ((char*)addr > (char*)ptls->stackbase - ptls->stacksize &&
                (char*)addr < (char*)ptls->stackbase);
    }
    return ((char*)addr > (char*)ct->ctx.stkbuf &&
            (char*)addr < (char*)ct->ctx.stkbuf + ct->ctx.bufsz);
}

static void sigdie_handler(int sig, siginfo_t *info, void *context) JL_CANSAFEPOINT
{
    signal(sig, SIG_DFL);
    uv_tty_reset_mode();
    if (sig == SIGILL)
        jl_fprint_sigill(ios_safe_stderr, context);
    // si_addr is only valid for fault-generated signals (positive si_code),
    // not for signals sent by kill/sigqueue and friends
    if ((sig == SIGSEGV || sig == SIGBUS) && info->si_code > 0)
        jl_safe_fprintf(ios_safe_stderr, "Fault at memory address: %p\n", info->si_addr);
    jl_task_t *ct = jl_get_current_task();
    jl_fprint_critical_error(ios_safe_stderr, sig, info->si_code, jl_to_bt_context(context), ct);
    if (ct)
        jl_atomic_store_relaxed(&ct->ptls->safepoint, (size_t*)NULL + 1);
    if (info->si_code == 0 ||
        info->si_code == SI_USER ||
#ifdef SI_KERNEL
        info->si_code == SI_KERNEL ||
#endif
        info->si_code == SI_QUEUE ||
#ifdef SI_MESGQ
        info->si_code == SI_MESGQ ||
#endif
#ifdef SI_ASYNCIO
        info->si_code == SI_ASYNCIO ||
#endif
#ifdef SI_SIGIO
        info->si_code == SI_SIGIO ||
#endif
#ifdef SI_TKILL
        info->si_code == SI_TKILL ||
#endif
        info->si_code == SI_TIMER)
        raise(sig);
    else if (sig != SIGSEGV &&
             sig != SIGBUS &&
             sig != SIGILL &&
             sig != SIGFPE &&
             sig != SIGTRAP)
        raise(sig);
    // fall-through return to re-execute faulting statement (but without the
    // error handler and the pgcstack having been destroyed)
}

#if defined(_CPU_X86_64_) || defined(_CPU_X86_)
enum x86_trap_flags {
    USER_MODE = 0x4,
    WRITE_FAULT = 0x2,
    PAGE_PRESENT = 0x1 // whether this page is currently mapped into memory
};

int exc_reg_is_write_fault(uintptr_t err) {
    return err & WRITE_FAULT;
}
#elif defined(_CPU_AARCH64_)
enum aarch64_esr_layout {
    EC_MASK = ((uint32_t)0b111111) << 26,
    EC_DATA_ABORT = ((uint32_t)0b100100) << 26,
    DFSC_MASK = ((uint32_t)0b111111) << 0,
    ISR_DA_WnR = ((uint32_t)1) << 6
};

int exc_reg_is_write_fault(uintptr_t esr) {
    // n.b. we check that DFSC is either a permission fault (page in memory but not writable) or a translation fault (page not in memory)
    // but because of info->si_code == SEGV_ACCERR, we know the kernel could have brought the page into memory.
    // Access faults happen when trying to write to code or secure memory, which is a more severe violation, so we ignore those.
    // AArch64 appears to leaves it up to a given implementer whether atomic update errors are reported as read or write faults.
    return (esr & EC_MASK) == EC_DATA_ABORT &&
           (((esr & DFSC_MASK) >= 0b000100 &&   // Translation flag fault, level 0.
             (esr & DFSC_MASK) <= 0b000111) ||  // Translation fault, level 3.
            ((esr & DFSC_MASK) >= 0b001100 &&   // Permission flag fault, level 0.
             (esr & DFSC_MASK) <= 0b001111)) && // Permission fault, level 3.
           (esr & ISR_DA_WnR); // Attempted write
}
#endif

static int jl_thread_suspend_and_get_state(int tid, int timeout, bt_context_t *ctx) JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1);

// Thread 0 is suspended and will exit. Nothing may replace the exit: no jump back to the interrupted
// code for a cancellation or preemption, and no switch to another task because the current one is
// abandoned (see `jl_abandon_try_commit`).
static void jl_exit_thread0_commit(jl_ptls_t ptls2) JL_NOTSAFEPOINT
{
    jl_task_t *ct2 = jl_atomic_load_relaxed(&ptls2->current_task);
    jl_atomic_store_release(&ct2->reset_ctx, NULL);
    jl_atomic_store_release(&ct2->cancel_handler_ctx, NULL);
    jl_atomic_store_release(&jl_exit_thread0_requested, 1);
}

// Thread 0 is suspended while parked in the scheduler. Redirecting it out of
// its condition variable wait corrupts pthread state (FreeBSD's libthr aborts
// the next wait), so resume and wake it; jl_task_get_next then runs the exit.
// The same is used while thread 0 takes or holds coverage_lock, which the exit
// needs: unlock_coverage then runs the exit, and the wakeup does nothing.
static void jl_exit_thread0_wake(jl_ptls_t ptls2, int signo) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE
{
    if (jl_atomic_load_relaxed(&jl_exit_cleanup_done)) {
        // another thread runs the exit, and doesn't let thread 0 continue
        jl_safe_printf("\n[%d] signal %d: %s\n", (int)getpid(), signo, jl_strsignal(signo));
        for (size_t i = 0; i < ptls2->bt_size; i += jl_bt_entry_size(ptls2->bt_data + i))
            jl_fprint_bt_entry_codeloc(ios_safe_stderr, ptls2->bt_data + i);
        jl_raise(signo);
    }
    jl_atomic_store_release(&jl_exit_thread0_pending, signo);
    jl_thread_resume(0);
    // resume before locking: thread 0 may own sleep_lock
    uv_mutex_lock(&ptls2->sleep_lock);
    uv_cond_signal(&ptls2->wake_signal);
    uv_mutex_unlock(&ptls2->sleep_lock);
}

// Thread 0 is suspended, to redirect it to the exit. Return whether it first has to finish waiting for a
// collection. Otherwise `safepoint_cond_end` still counts it as a waiter, and the next broadcast, at the
// end of another collection, can wait for it forever. It may also hold `safepoint_lock` or its `sleep_lock`.
static int jl_thread0_waits_for_gc(jl_ptls_t ptls2) JL_NOTSAFEPOINT
{
    // This doesn't take long, since `signal_listener` has disabled the GC and waited for a running
    // collection. But if another thread has suspended thread 0, it may never continue.
    if (jl_atomic_load_relaxed(&ptls2->gc_state) == JL_GC_STATE_WAITING &&
        jl_atomic_load_relaxed(&ptls2->suspend_count) == 0)
        return 1;
    // The wait ends in `jl_safepoint_wait_thread_resume`, which changes the state before it unlocks this
    if (uv_mutex_trylock(&ptls2->sleep_lock) != 0)
        return 1;
    uv_mutex_unlock(&ptls2->sleep_lock);
    return 0;
}

#if defined(HAVE_MACH)
#include "signals-mach.c"
#else
#include <poll.h>
#include <sys/eventfd.h>
#include <link.h>

typedef struct {
    int16_t tid;
    bt_context_t *ctx;
    int success;
} callback_data_t;
static int with_dl_iterate_phdr_lock(struct dl_phdr_info *info, size_t size, void *data)
{
    jl_lock_profile();
    callback_data_t *cb_data = (callback_data_t*)data;
    cb_data->success = jl_thread_suspend_and_get_state(cb_data->tid, 1, cb_data->ctx);
    jl_unlock_profile();
    return 1; // only call this once
}

int jl_thread_suspend(int16_t tid, bt_context_t *ctx)
{
    callback_data_t cb_data = {tid, ctx, 0};
    dl_iterate_phdr(with_dl_iterate_phdr_lock, &cb_data);
    return cb_data.success;
}

#if defined(_OS_LINUX_) && (defined(_CPU_X86_64_) || defined(_CPU_X86_))
int is_write_fault(void *context, void *addr) {
    ucontext_t *ctx = (ucontext_t*)context;
    return exc_reg_is_write_fault(ctx->uc_mcontext.gregs[REG_ERR]);
}
#elif defined(_OS_LINUX_) && defined(_CPU_AARCH64_)
struct linux_aarch64_ctx_header {
    uint32_t magic;
    uint32_t size;
};
const uint32_t linux_esr_magic = 0x45535201;

int is_write_fault(void *context, void *addr) {
    ucontext_t *ctx = (ucontext_t*)context;
    struct linux_aarch64_ctx_header *extra =
        (struct linux_aarch64_ctx_header *)ctx->uc_mcontext.__reserved;
    while (extra->magic != 0) {
        if (extra->magic == linux_esr_magic) {
            return exc_reg_is_write_fault(*(uint64_t*)&extra[1]);
        }
        extra = (struct linux_aarch64_ctx_header *)
            (((uint8_t*)extra) + extra->size);
    }
    return 0;
}
#elif defined(_OS_FREEBSD_) && (defined(_CPU_X86_64_) || defined(_CPU_X86_))
int is_write_fault(void *context, void *addr) {
    ucontext_t *ctx = (ucontext_t*)context;
    return exc_reg_is_write_fault(ctx->uc_mcontext.mc_err);
}
#elif defined(_OS_FREEBSD_) && defined(_CPU_AARCH64_)
// FreeBSD seems not to expose a means of accessing ESR via `ucontext_t` on AArch64.
// TODO: Is there an alternative approach that can be taken? ESR may become accessible
// in a future release though.
int is_write_fault(void *context, void *addr) {
    return 0;
}
#elif defined(_OS_OPENBSD_) && defined(_CPU_X86_64_)
int is_write_fault(void *context, void *addr) {
    struct sigcontext *ctx = (struct sigcontext *)context;
    return exc_reg_is_write_fault(ctx->sc_err);
}
#elif defined(_OS_LINUX_) && defined(_CPU_RISCV64_)
// The riscv64 `mcontext_t` only carries the integer and floating-point register
// files; the trap cause (`scause`) is not exposed to user space. Instead, classify
// the instruction that faulted: a write fault can only come from a store, a
// store-conditional, an atomic memory operation, or a cache-block zero. Loads,
// reservations and instruction fetches are not writes.
int is_write_fault(void *context, void *addr) {
    ucontext_t *ctx = (ucontext_t*)context;
    const uint16_t *pc = (const uint16_t*)ctx->uc_mcontext.__gregs[REG_PC];
    // An instruction-fetch fault can point at either halfword. Do not read an
    // inaccessible PC or interpret non-executable memory as a store instruction.
    if ((uintptr_t)addr - (uintptr_t)pc < 4)
        return 0;
    // Instructions are only guaranteed to be 2-byte aligned when the compressed
    // extension is in use, so fetch the encoding as halfwords.
    uint16_t lo = pc[0];
    if ((lo & 0x3) != 0x3) {
        // 16-bit compressed encoding: quadrant in bits [1:0], funct3 in bits [15:13].
        // The store forms are C.FSD/C.SW/C.SD (quadrant 0) and their
        // stack-pointer-relative counterparts C.FSDSP/C.SWSP/C.SDSP (quadrant 2),
        // all of which have funct3 >= 5. Zcb adds C.SB/C.SH in quadrant 0 under
        // funct3 == 4, distinguished from C.LBU/C.LH/C.LHU by bit 11.
        unsigned quadrant = lo & 0x3;
        unsigned funct3 = (lo >> 13) & 0x7;
        if (quadrant == 0x1)
            return 0;
        if (funct3 >= 5)
            return 1;
        return quadrant == 0x0 && funct3 == 4 && (lo & 0x0800) != 0;
    }
    if ((lo & 0x1f) == 0x1f)
        return 0; // 48-bit or longer encoding; none defined that store
    uint32_t insn = lo | ((uint32_t)pc[1] << 16);
    unsigned opcode = insn & 0x7f;
    switch (opcode) {
    case 0x23: // STORE: SB/SH/SW/SD
    case 0x27: // STORE-FP: FSH/FSW/FSD, and the vector stores
        return 1;
    case 0x2f: { // AMO: LR is a load, SC and every AMO* write
        unsigned funct5 = insn >> 27;
        return funct5 != 0x02; // LR.W/LR.D
    }
    case 0x0f: { // MISC-MEM: only CBO.ZERO (funct3 == 2, imm == 4) writes
        unsigned funct3 = (insn >> 12) & 0x7;
        unsigned imm = insn >> 20;
        return funct3 == 2 && imm == 4;
    }
    default:
        return 0;
    }
}
#else
#pragma message("Implement this query for consistent PROT_NONE handling")
int is_write_fault(void *context, void *addr) {
    return 0;
}
#endif

static int jl_is_on_sigstack(jl_ptls_t ptls, void *ptr, void *context) JL_NOTSAFEPOINT
{
    return (ptls->signal_stack != NULL &&
            is_addr_on_sigstack(ptls, ptr) &&
            is_addr_on_sigstack(ptls, (void*)jl_get_rsp_from_ctx(context)));
}

JL_NO_ASAN static void segv_handler(int sig, siginfo_t *info, void *context) JL_CANSAFEPOINT
{
    assert(sig == SIGSEGV || sig == SIGBUS);
    jl_jmp_buf *saferestore = jl_get_safe_restore();
    if (saferestore) { // restarting jl_ or profile
        // The code there sets the previous value. If there is another fault before that, don't jump there again.
        jl_set_safe_restore(NULL);
        jl_longjmp_in_ctx(sig, context, *saferestore, 1);
        return;
    }
    jl_task_t *ct = jl_get_current_task();
    if (ct == NULL || ct->ptls == NULL || jl_atomic_load_relaxed(&ct->ptls->gc_state) == JL_GC_STATE_WAITING) {
        sigdie_handler(sig, info, context);
        return;
    }
    if (sig == SIGSEGV && info->si_code == SEGV_ACCERR && jl_addr_is_safepoint((uintptr_t)info->si_addr) && !is_write_fault(context, info->si_addr)) {
        jl_set_gc_and_wait(ct);
        // (vestigial thread-0 gate from the old sigint force-throw, which
        // is now delivered through the cancellation system instead - see
        // jl_sigint_request_cancellation; nothing arms the sigint page
        // anymore)
        if (jl_atomic_load_relaxed(&ct->tid) != 0)
            return;
        // n.b. if the user might have seen that we were in a state where it
        // was safe to run GC concurrently, we might briefly enter a state
        // where our execution is not consistent with the gc_state of this
        // thread. That will quickly be rectified when we rerun the faulting
        // instruction and end up right back here, or we start to run the
        // exception handler and immediately hit the safepoint there.
        return;
    }
    if (ct->eh == NULL)
        sigdie_handler(sig, info, context);
    if ((sig != SIGBUS || info->si_code == BUS_ADRERR) && is_addr_on_stack(ct, info->si_addr)) { // stack overflow and not a BUS_ADRALN (alignment error)
        stack_overflow_warning();
        jl_throw_in_ctx(ct, jl_stackovf_exception, sig, context);
    }
    else if (jl_is_on_sigstack(ct->ptls, info->si_addr, context)) {
        // This mainly happens when one of the finalizers during final cleanup
        // on the signal stack has a deep/infinite recursion.
        // There isn't anything more we can do
        // (we are already corrupting that stack running this function)
        // so just call `_exit` to terminate immediately.
        jl_safe_printf("ERROR: Signal stack overflow, exit\n");
        jl_raise(sig);
    }
    else if (sig == SIGSEGV && info->si_code == SEGV_ACCERR && is_write_fault(context, info->si_addr)) {  // writing to read-only memory (e.g., mmap)
        jl_throw_in_ctx(ct, jl_readonlymemory_exception, sig, context);
    }
    else {
        sigdie_handler(sig, info, context);
    }
}

pthread_mutex_t in_signal_lock; // shared with jl_delete_thread
static bt_context_t *usr2_signal_context; // protected by in_signal_lock
static int usr2_on_sigstack; // whether that context is on the signal stack; protected by in_signal_lock
static int exit_signal_cond = -1;
static int signal_caught_cond = -1;
static int signals_inflight = 0;

static int jl_thread_suspend_and_get_state(int tid, int timeout, bt_context_t *ctx) JL_NOTSAFEPOINT_ENTER_CONDITIONAL(1)
{
    if (tid < 0 || tid >= jl_atomic_load_acquire(&jl_n_threads))
        return 0;
    int err;
    pthread_mutex_lock(&in_signal_lock);
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    jl_task_t *ct2 = ptls2 ? jl_atomic_load_relaxed(&ptls2->current_task) : NULL;
    if (ct2 == NULL) {
        // this thread is not alive or already dead
        pthread_mutex_unlock(&in_signal_lock);
        return 0;
    }
    while (signals_inflight) {
        // something is wrong, or there is already a usr2 in flight elsewhere
        // try to wait for it to finish or wait for timeout
        struct pollfd event = {signal_caught_cond, POLLIN, 0};
        do {
            err = poll(&event, 1, timeout * 1000);
        } while (err == -1 && errno == EINTR);
        if (err == -1 || (event.revents & POLLIN) == 0) {
            // not ready after timeout: cancel this request
            pthread_mutex_unlock(&in_signal_lock);
            return 0;
        }
        // consume it before continuing
        eventfd_t got;
        do {
            err = read(signal_caught_cond, &got, sizeof(eventfd_t));
        } while (err == -1 && errno == EINTR);
        if (err != sizeof(eventfd_t)) abort();
        assert(signals_inflight >= got);
        signals_inflight -= got;
    }
    signals_inflight++;
    sig_atomic_t request = jl_atomic_exchange(&ptls2->signal_request, 1);
    // The slot carries only suspend-handshake states: fire-and-forget
    // requests (cancel/preempt/abandon) travel in the signal_request_flags
    // bitmask and cannot occupy it. The handshake states 1-4 settle under
    // in_signal_lock, which we hold, so only idle/processing can appear.
    assert(request == 0 || request == -1);
    request = 1;
    err = pthread_kill(ptls2->system_id, SIGUSR2);
    if (err == 0) {
        // wait for thread to acknowledge or timeout
        struct pollfd event = {signal_caught_cond, POLLIN, 0};
        do {
            err = poll(&event, 1, timeout * 1000);
        } while (err == -1 && errno == EINTR);
        if (err != 1 || (event.revents & POLLIN) == 0)
            err = -1;
    }
    if (err == -1) {
        // not ready after timeout: try to cancel this request
        if (jl_atomic_cmpswap(&ptls2->signal_request, &request, 0)) {
            signals_inflight--;
            pthread_mutex_unlock(&in_signal_lock);
            return 0;
        }
    }
    eventfd_t got;
    do {
        err = read(signal_caught_cond, &got, sizeof(eventfd_t));
    } while (err == -1 && errno == EINTR);
    if (err != sizeof(eventfd_t)) abort();
    assert(signals_inflight >= got);
    signals_inflight -= got;
    signals_inflight++;
    // Now the other thread is waiting on exit_signal_cond (verify that here by
    // checking it is 0, and add an acquire barrier for good measure)
    request = jl_atomic_load_acquire(&ptls2->signal_request);
    assert(request == 0 || request == -1); (void) request;
    jl_atomic_store_release(&ptls2->signal_request, 4); // prepare to resume normally, but later code may change this
    *ctx = *usr2_signal_context;
    return 1;
}

void jl_thread_resume(int tid)
{
    int err;
    eventfd_t got = 1;
    err = write(exit_signal_cond, &got, sizeof(eventfd_t));
    if (err != sizeof(eventfd_t)) abort();
    pthread_mutex_unlock(&in_signal_lock);
}

// Send a signal to the specified thread to deliver a pending cancellation of
// its current task's bound token source to the task's published reset_ctx, if
// available: longjmp to a compiled reset point (see usr2_handler request 5).
static void jl_send_reset_signal(int16_t tid, int reset_code) JL_NOTSAFEPOINT
{
    uint8_t bit = reset_code == JL_RESET_CODE_PREEMPT ? JL_SIGNAL_REQ_PREEMPT
                                                      : JL_SIGNAL_REQ_CANCEL;
    if (tid < 0 || tid >= jl_atomic_load_acquire(&jl_n_threads))
        return;
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    if (ptls2 == NULL)
        return;
    // Only send if the task has an interruptible-region context published
    // (a compiled reset point, or a foreign call with a cancellation
    // handler) - a purely polling victim between cancellation points never
    // has one, and recovers level-triggered at its next check.
    jl_task_t *ct = jl_atomic_load_relaxed(&ptls2->current_task);
    if (ct == NULL || (jl_atomic_load_relaxed(&ct->reset_ctx) == NULL &&
                       jl_atomic_load_relaxed(&ct->cancel_handler_ctx) == NULL))
        return;
    pthread_mutex_lock(&in_signal_lock);
    // Re-check liveness under the lock: thread teardown clears current_task
    // while holding in_signal_lock (see jl_free_thread_gc_state), so a
    // non-NULL read here guarantees the thread has not exited and its
    // pthread id is still valid to signal.
    ct = jl_atomic_load_relaxed(&ptls2->current_task);
    if (ct == NULL || (jl_atomic_load_relaxed(&ct->reset_ctx) == NULL &&
                       jl_atomic_load_relaxed(&ct->cancel_handler_ctx) == NULL)) {
        pthread_mutex_unlock(&in_signal_lock);
        return;
    }
    // This request is best-effort and produces no acknowledgment token (see
    // the handler): do not count it in signals_inflight. The request bit
    // cannot be coalesced away - the handler consumes the whole mask on
    // every delivery, whichever request the signal was sent for.
    jl_atomic_fetch_or(&ptls2->signal_request_flags, bit);
    pthread_kill(ptls2->system_id, SIGUSR2);
    pthread_mutex_unlock(&in_signal_lock);
}



// Send a signal to the specified thread to abandon the current task.
// The target task to switch to must already be published in
// ptls2->abandon_to (state JL_ABANDON_PENDING; see jl_abandon_task_request).
void jl_send_abandon_signal(int16_t tid) JL_NOTSAFEPOINT
{
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
    if (ptls2 == NULL)
        return;
    pthread_mutex_lock(&in_signal_lock);
    // Like the cancellation sender, this produces no acknowledgment token;
    // the request bit cannot be coalesced away (see jl_send_reset_signal).
    // The requester's verdict is the abandon slot's own settle - a single
    // delivery either commits or refuses there.
    jl_atomic_fetch_or(&ptls2->signal_request_flags, JL_SIGNAL_REQ_ABANDON);
    pthread_kill(ptls2->system_id, SIGUSR2);
    pthread_mutex_unlock(&in_signal_lock);
}

// Write only by signal handling thread, read only by main thread
// no sync necessary.
static int thread0_exit_signo = 0;
static void jl_exit_thread0_cb(void) JL_CANSAFEPOINT
{
    int cleanup_done = jl_atomic_load_relaxed(&jl_exit_cleanup_done);
    // C `exit` may have been interrupted, and may hold locks that the report needs
    if (cleanup_done == 2)
        jl_raise(thread0_exit_signo);
    if (!cleanup_done)
        jl_gc_enable_from_nonmutator(1);
    jl_fprint_critical_error(ios_safe_stderr, thread0_exit_signo, 0, NULL, jl_current_task);
    // `jl_raise` runs no destructors, so the other threads don't have to be stopped
    if (!cleanup_done)
        jl_exit_cleanup(128);
    jl_raise(thread0_exit_signo);
}

void jl_exit_thread0_pending_cb(void) JL_NO_SAFEPOINT_ANALYSIS
{
    // clear the request before the exit hooks can reenter the scheduler
    if (jl_atomic_exchange(&jl_exit_thread0_pending, 0))
        jl_exit_thread0_cb();
}

// Thread 0 is suspended, to redirect it to the exit. Return whether it is in a signal handler that it first
// has to leave. An exit on the signal stack can switch to another task, and the next signal, for example at a
// GC safepoint, then overwrites the frames of the exit.
static int jl_thread0_on_sigstack(jl_ptls_t ptls2) JL_NOTSAFEPOINT
{
    // If another thread has suspended thread 0, it waits in `segv_handler`, and may never leave
    return usr2_on_sigstack && jl_atomic_load_relaxed(&ptls2->suspend_count) == 0;
}

// If thread 0 can't leave the signal stack, the exit gets a new stack of `sig_stack_size` bytes: this one,
// or NULL if there is no memory. There can be only one exit, see `thread0_exit_count`.
static char *thread0_exit_stack = NULL;
extern const size_t jl_guard_size; // in gc-stacks.c

// Not `jl_malloc_stack`: the listener has no task, and the suspended thread can hold the lock of the pool
static char *alloc_exit_stack(void) JL_NOTSAFEPOINT
{
    int flags = MAP_PRIVATE | MAP_ANONYMOUS;
#ifdef _OS_OPENBSD_
    flags |= MAP_STACK;
#endif
    void *stk = mmap(NULL, sig_stack_size, PROT_READ | PROT_WRITE, flags, -1, 0);
    if (stk == MAP_FAILED)
        return NULL;
#ifndef _OS_OPENBSD_ // it has guard pages already
    mprotect(stk, jl_guard_size, PROT_NONE); // as for other stacks, since C code can skip a single page
#endif
    return (char*)stk;
}

static void jl_exit_thread0(int signo, jl_bt_element_t *bt_data, size_t bt_size)
{
    jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[0];
    bt_context_t signal_context;
    // The handler can be stuck, for example in the report of a crash. Then exit anyway, on a new stack.
    uint64_t sigstack_deadline = uv_hrtime() + 5 * (uint64_t)1000000000;
    while (1) {
        // This also makes sure `sleep` is aborted.
        if (!jl_thread_suspend_and_get_state(0, 30, &signal_context)) {
            // thread 0 is gone? just do the exit ourself
            jl_raise(signo);
        }
        if (!jl_thread0_waits_for_gc(ptls2) &&
            !(jl_thread0_on_sigstack(ptls2) && uv_hrtime() < sigstack_deadline))
            break;
        jl_thread_resume(0);
        uv_sleep(1);
    }
    jl_exit_thread0_commit(ptls2);
    thread0_exit_signo = signo;
    ptls2->bt_size = bt_size; // <= JL_MAX_BT_SIZE
    memcpy(ptls2->bt_data, bt_data, ptls2->bt_size * sizeof(bt_data[0]));
    if (jl_atomic_load_relaxed(&ptls2->sleep_parked) ||
        jl_atomic_load_relaxed(&ptls2->coverage_locked)) {
        jl_exit_thread0_wake(ptls2, signo);
    }
    else {
        if (usr2_on_sigstack)
            thread0_exit_stack = alloc_exit_stack();
        jl_atomic_store_release(&ptls2->signal_request, 3);
        jl_thread_resume(0); // resume with message 3 (call jl_exit_thread0_cb)
    }
}

// request:
// -1: processing
//  0: nothing [not from here]
//  1: get state & wait for request
//  2: unused (was the sigint force-throw request, removed with the old ^C
//     mechanism)
//  3: raise `thread0_exit_signo` and try to exit
//  4: no-op
//  5: deliver a pending cancellation to the current task's published
//     interruptible-region context(s), if any and the task's bound token
//     source is cancelled (for task cancellation): run a foreign call's
//     cancellation handler, or longjmp to a compiled reset point
//  6: preempt shootdown: like 5's reset flavor, but without checking any
//     token source - the reset point's re-execution observes the
//     JL_RESET_CODE_PREEMPT setjmp return and yields cooperatively. Never
//     delivered while a handler context is published: its span (e.g. a
//     protected allocator) must not be unwound for a mere yield request.
// Deliver pending cancel/preempt requests (the fire-and-forget bits of
// signal_request_flags) to the current task's published asynchronously
// interruptible regions, if any.
static void usr2_deliver_reset(jl_task_t *ct, jl_ptls_t ptls, uint8_t reqflags,
                               int sig, void *ctx)
{
        // Deliver a pending cancellation (5) or preempt (6) shootdown to
        // the published context(s) of the current task's asynchronously
        // interruptible regions, if any. N.B.: these are only ever consumed
        // for the thread's *current* task, whose stack is live at its
        // canonical address (copied stacks are swapped in before a task
        // becomes current), so the buffer addresses are valid here.
        // Cancellation delivery is gated on an actual cancellation of the
        // task's bound token source: level-triggered, so a request racing a
        // region's teardown is simply dropped and recovered at the task's
        // next cancellation point. bound_cancel_token is coherent with the
        // published regions: exception handlers restore the pair together,
        // and finalizers only run with the region unpublished. A preempt
        // shootdown checks no source:
        // the reset point's re-execution observes the setjmp return code
        // and yields.
        jl_value_t *bound = jl_atomic_load_relaxed(&ct->bound_cancel_token);
        int bound_cancelled = bound != NULL && bound != jl_nothing &&
            jl_atomic_load_relaxed(&((jl_cancel_source_t*)bound)->state) != 0;
        jl_cancel_handler_ctx_t *hctx = jl_atomic_load_acquire(&ct->cancel_handler_ctx);
        if (hctx != NULL) {
            // Handler flavor: run the registered cancellation handler right
            // here, inside the delivering signal handler, and resume the
            // interrupted computation by returning. The kernel's signal
            // frame preserves the complete interrupted register state
            // (including FP), so the handler may clobber anything an
            // ordinary C function may; it just runs under the usual
            // signal-handler discipline, which its contract demands anyway.
            // Reentrancy needs no bookkeeping: this signal is masked while
            // its own handler runs, so at most one delivery is in flight
            // per thread, and a redelivery arriving meanwhile runs the
            // (idempotent) handler again afterwards - the context stays
            // published. While the handler region is published, never fall
            // through to the reset - for a cancellation OR a preemption:
            // its span, e.g. a protected allocator, is exactly where a
            // longjmp must not land (the handler defers a cancellation and
            // chains into the reset on region exit; a preemption stays
            // pending in the polled request byte). The handler fires only
            // for an actual cancellation of the bound token, level-
            // triggered - whichever request delivered the signal.
            if (bound_cancelled) {
                uint8_t sev = jl_atomic_load_relaxed(&((jl_cancel_source_t*)bound)->state);
                hctx->fn(hctx->state, sev);
            }
        }
        else {
            // Reset flavor, additionally gated on the thread running Julia
            // code (gc_state == 0): a thread inside a GC-safe region (e.g.
            // a foreign call reached through a reset-safe callee) may be
            // raced by a concurrent stop-the-world, and a longjmp back into
            // Julia code would break that protocol.
            // A deliverable cancellation takes precedence over a
            // coincident preemption (the preempt request byte stays set and
            // is consumed at the reset point's own check).
            int reset_code = (reqflags & JL_SIGNAL_REQ_CANCEL) && bound_cancelled ?
                JL_RESET_CODE_CANCEL : JL_RESET_CODE_PREEMPT;
            jl_reset_ctx_t *reset_ctx = jl_atomic_load_acquire(&ct->reset_ctx);
            if (reset_ctx != NULL && reset_ctx->sp != 0 &&
                ((reqflags & JL_SIGNAL_REQ_PREEMPT) || bound_cancelled) &&
                jl_atomic_load_relaxed(&ptls->gc_state) == JL_GC_STATE_UNSAFE) {
                // Abandon the interrupted register state and longjmp to the
                // reset point, whose re-executed check observes the
                // cancellation and throws. Clear reset_ctx before the
                // longjmp to prevent a double reset, and restore the
                // GC-frame chain head and the innermost exception handler
                // saved at establishment: the interrupt may have landed
                // inside a reset-safe callee whose pushes onto either chain
                // die with the abandoned stack region.
                jl_atomic_store_relaxed(&ct->reset_ctx, NULL);
                ct->gcstack = reset_ctx->gcstack;
                ct->eh = reset_ctx->eh;
                // The frames being abandoned were never unwound by the
                // sanitizer's longjmp interceptor, so unpoison them
                // explicitly.
                asan_unpoison_task_stack(ct, &reset_ctx->mctx);
                jl_longjmp_in_ctx(sig, ctx, reset_ctx->mctx, reset_code);
            }
        }
    }

void usr2_handler(int sig, siginfo_t *info, void *ctx) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_get_current_task();
    if (ct == NULL)
        return;
    jl_ptls_t ptls = ct->ptls;
    if (ptls == NULL)
        return;
    int errno_save = errno;
    // Fire-and-forget requests (cancel/preempt/abandon) travel as bits and
    // are consumed wholesale, first: any of the value-slot paths below may
    // never return (an exit callback), and with the bits
    // consumed here no request can be stranded without a signal to carry
    // it. An abandonment commit does not return; the cancel/preempt bits
    // die with the abandoned task, which is their level-triggered
    // delivery semantics anyway.
    uint8_t reqflags = jl_atomic_exchange(&ptls->signal_request_flags, 0);
    if (reqflags & JL_SIGNAL_REQ_ABANDON) {
        // Task abandonment: validate the pending request against this
        // thread's actual state (we ARE the victim thread, stopped in this
        // handler, so nothing can change under the check) and, on commit,
        // redirect into the abandon callback (which must not return) to
        // switch to ptls->abandon_to. On refusal the requester observes the
        // verdict and withdraws; the current task continues untouched.
        if (jl_abandon_try_commit(ptls)) {
            // The stack of the task may be almost full, so use the signal stack, unless the interrupted code is
            // on it already or this thread has none of ours (`is_addr_on_sigstack` is true for both).
            uintptr_t rsp = jl_get_rsp_from_ctx(ctx);
            if (!is_addr_on_sigstack(ptls, (void*)rsp))
                rsp = (uintptr_t)ptls->signal_stack + (ptls->signal_stack_size ? ptls->signal_stack_size : sig_stack_size);
            jl_call_in_ctx(ptls, jl_abandon_task_cb, sig, ctx, rsp);
        }
    }
    if (reqflags & (JL_SIGNAL_REQ_CANCEL | JL_SIGNAL_REQ_PREEMPT)) {
        usr2_deliver_reset(ct, ptls, reqflags, sig, ctx);
    }
    sig_atomic_t request = jl_atomic_load(&ptls->signal_request);
    if (request == 0) {
        errno = errno_save;
        return;
    }
    if (!jl_atomic_cmpswap(&ptls->signal_request, &request, -1)) {
        errno = errno_save;
        return;
    }
    if (request == 1) {
        usr2_signal_context = jl_to_bt_context(ctx);
        usr2_on_sigstack = jl_is_on_sigstack(ptls, (void*)jl_get_rsp_from_ctx(ctx), ctx);
        // acknowledge that we saw the signal_request and set usr2_signal_context
        int err;
        eventfd_t got = 1;
        err = write(signal_caught_cond, &got, sizeof(eventfd_t));
        if (err != sizeof(eventfd_t)) abort();
        sig_atomic_t processing = -1;
        jl_atomic_cmpswap(&ptls->signal_request, &processing, 0);
        // wait for exit signal
        do {
            err = read(exit_signal_cond, &got, sizeof(eventfd_t));
        } while (err == -1 && errno == EINTR);
        if (err != sizeof(eventfd_t)) abort();
        assert(got == 1);
        request = jl_atomic_exchange(&ptls->signal_request, -1);
        usr2_signal_context = NULL;
        assert(request == 3 || request == 4);
    }
    {
        // Acknowledge the request to its synchronously waiting sender (the
        // slot carries only the suspend handshake now; fire-and-forget
        // requests travel in the flags bitmask consumed above).
        int err;
        eventfd_t got = 1;
        err = write(signal_caught_cond, &got, sizeof(eventfd_t));
        if (err != sizeof(eventfd_t)) abort();
    }
    sig_atomic_t processing = -1;
    jl_atomic_cmpswap(&ptls->signal_request, &processing, 0);
    if (request == 3) {
        // The callback clears `ct->eh` itself, but it can overflow the stack before that. The interrupted
        // code must not get this exception, since it could catch it and go on.
        ct->eh = NULL;
        uintptr_t rsp = jl_get_rsp_from_ctx(ctx);
        if (thread0_exit_stack != NULL) {
            // The exit goes on as the current task, and can switch to others, so this is its stack now
            ct->ctx.stkbuf = thread0_exit_stack;
            ct->ctx.bufsz = sig_stack_size;
            ct->ctx.copy_stack = 0;
            rsp = (uintptr_t)thread0_exit_stack + sig_stack_size;
        }
        jl_call_in_ctx(ct->ptls, jl_exit_thread0_cb, sig, ctx, rsp);
    }
    errno = errno_save;
}

// Because SIGUSR1 is dual-purpose, and the timer can have trailing signals after being deleted,
// a 2-second grace period is imposed to ignore any trailing timer-created signals so they don't get
// confused for user triggers
uint64_t last_timer_delete_time = 0;

int timer_graceperiod_elapsed(void)
{
    return jl_hrtime() > (last_timer_delete_time + 2e9);
}

#if defined(HAVE_TIMER)
// Linux-style
#include <time.h>
#include <string.h>  // for memset

static timer_t timerprof;

// Start the timer for one sample
static int profile_arm_timer(void) JL_NOTSAFEPOINT
{
    uint64_t delay = profile_random_delay(nsecprof);
    struct itimerspec itsprof;
    itsprof.it_interval.tv_sec = 0;
    itsprof.it_interval.tv_nsec = 0;
    itsprof.it_value.tv_sec = delay / GIGA;
    itsprof.it_value.tv_nsec = delay % GIGA;
    return timer_settime(timerprof, 0, &itsprof, NULL);
}

JL_DLLEXPORT int jl_profile_start_timer(uint8_t all_tasks)
{
    struct sigevent sigprof;

    // Establish the signal event
    memset(&sigprof, 0, sizeof(struct sigevent));
    sigprof.sigev_notify = SIGEV_SIGNAL;
    sigprof.sigev_signo = SIGUSR1;
    sigprof.sigev_value.sival_ptr = &timerprof;
    // hold the lock so that `jl_profile_init` cannot free the buffer while we transition to running.
    // Safe to hold across `timer_settime`: SIGUSR1 is blocked in every thread and consumed by the
    // dedicated `signal_listener` thread via `sigwait`, so no in-thread handler can run here and
    // deadlock trying to take this same lock.
    uv_mutex_lock(&bt_data_prof_lock);
    // Because SIGUSR1 is multipurpose, set `profile_running` before so that we know that the first SIGUSR1 came from the timer
    profile_running = 1;
    profile_all_tasks = all_tasks;
    if (timer_create(CLOCK_REALTIME, &sigprof, &timerprof) == -1) {
        profile_running = 0;
        profile_all_tasks = 0;
        uv_mutex_unlock(&bt_data_prof_lock);
        return -2;
    }

    if (profile_arm_timer() == -1) {
        profile_running = 0;
        profile_all_tasks = 0;
        uv_mutex_unlock(&bt_data_prof_lock);
        return -3;
    }
    uv_mutex_unlock(&bt_data_prof_lock);
    return 0;
}

JL_DLLEXPORT void jl_profile_stop_timer(void)
{
    uv_mutex_lock(&bt_data_prof_lock);
    if (profile_running) {
        timer_delete(timerprof);
        last_timer_delete_time = jl_hrtime();
        profile_running = 0;
    }
    uv_mutex_unlock(&bt_data_prof_lock);
}

#elif defined(__OpenBSD__)

JL_DLLEXPORT int jl_profile_start_timer(void)
{
    return -1;
}

JL_DLLEXPORT void jl_profile_stop_timer(void)
{
}

#else

#error no profile tools available

#endif
#endif // HAVE_MACH

static void allocate_segv_handler(void)
{
    struct sigaction act;
    memset(&act, 0, sizeof(struct sigaction));
    sigemptyset(&act.sa_mask);
    act.sa_sigaction = segv_handler; // NOLINT(julia-first-decl-annotations)
    act.sa_flags = SA_ONSTACK | SA_SIGINFO;
    if (sigaction(SIGSEGV, &act, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
    // On AArch64, stack overflow triggers a SIGBUS
    if (sigaction(SIGBUS, &act, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
}

void jl_install_thread_signal_handler(jl_ptls_t ptls)
{
#ifdef HAVE_MACH
    attach_exception_port(pthread_mach_thread_np(ptls->system_id), 0);
#endif
    stack_t ss;
    if (sigaltstack(NULL, &ss) < 0)
        jl_errorf("fatal error: sigaltstack: %s", strerror(errno));
    if ((ss.ss_flags & SS_DISABLE) != SS_DISABLE)
        return; // someone else appears to have already set this up, so just use that
    size_t ssize = sig_stack_size;
    void *signal_stack = jl_malloc_stack(&ssize, NULL);
    ss.ss_flags = 0;
    ss.ss_size = ssize;
    assert(ssize != 0);

#ifndef _OS_OPENBSD_
    /* fallback to malloc(), but it isn't possible on OpenBSD */
    if (signal_stack == NULL) {
        signal_stack = malloc(ssize);
        ssize = 0;
        if (signal_stack == NULL)
            jl_safe_printf("\nwarning: julia signal alt stack could not be allocated (StackOverflowError will be fatal on this thread).\n");
        else
            jl_safe_printf("\nwarning: julia signal stack allocated without guard page (launch foreign threads earlier to avoid this warning).\n");
    }
#endif

    if (signal_stack != NULL) {
        ss.ss_sp = signal_stack;
        if (sigaltstack(&ss, NULL) < 0)
            jl_errorf("fatal error: sigaltstack: %s", strerror(errno));
        ptls->signal_stack = signal_stack;
        ptls->signal_stack_size = ssize;
    }
}

const static int sigwait_sigs[] = {
    SIGINT, SIGTERM, SIGQUIT,
#ifdef SIGINFO
    SIGINFO,
#else
    SIGUSR1,
#endif
#if defined(HAVE_TIMER)
    SIGUSR1,
#endif
    0
};

// The process whose exit should terminate ours, if any
static pid_t exit_with_parent_pid = 0;

static void jl_sigsetset(sigset_t *sset)
{
    sigemptyset(sset);
    for (const int *sig = sigwait_sigs; *sig; sig++)
        sigaddset(sset, *sig);
}

// Terminate this process when `parent` exits. This is best-effort: we keep
// running if the platform does not support it, if setting it up fails, or if
// Julia does not handle signals. Must be called before any threads are started.
void jl_exit_with_parent(pid_t parent) JL_NOTSAFEPOINT
{
    if (jl_options.handle_signals != JL_OPTIONS_HANDLE_SIGNALS_ON)
        return;
#if defined(_OS_LINUX_) || defined(_OS_FREEBSD_)
    // have the kernel send SIGUSR1 when our parent exits, and keep it blocked
    // until the signal listener waits for it
    sigset_t sset;
    sigemptyset(&sset);
    sigaddset(&sset, SIGUSR1);
    if (pthread_sigmask(SIG_BLOCK, &sset, NULL) != 0)
        return;
#if defined(_OS_LINUX_)
    if (prctl(PR_SET_PDEATHSIG, SIGUSR1) != 0)
        return;
#else
    int sig = SIGUSR1;
    if (procctl(P_PID, 0, PROC_PDEATHSIG_CTL, &sig) != 0)
        return;
#endif
    exit_with_parent_pid = parent;
#elif defined(HAVE_KEVENT)
    exit_with_parent_pid = parent;
#endif
}

#ifdef HAVE_KEVENT
static void sigint_handler(int sig);
static void kqueue_signal(int *sigqueue, struct kevent *ev, int sig)
{
    if (*sigqueue == -1)
        return;
    EV_SET(ev, sig, EVFILT_SIGNAL, EV_ADD, 0, 0, 0);
    if (kevent(*sigqueue, ev, 1, NULL, 0, NULL)) {
        perror("signal kevent");
        close(*sigqueue);
        *sigqueue = -1;
    }
    else {
        // kqueue gets signals before SIG_IGN, but does not remove them from pending (unlike sigwait)
        // Installing SIG_IGN for SIGINT can race with its handler installation.
        signal(sig, sig == SIGINT ? sigint_handler : SIG_IGN);
    }
}

// Returns whether the parent already exited before we started watching it, in
// which case registering fails or no exit event will be delivered.
static int kqueue_parent(int sigqueue, struct kevent *ev)
{
    EV_SET(ev, exit_with_parent_pid, EVFILT_PROC, EV_ADD, NOTE_EXIT, 0, NULL);
    return (kevent(sigqueue, ev, 1, NULL, 0, NULL) != 0 && errno == ESRCH) ||
           getppid() != exit_with_parent_pid;
}
#endif

void trigger_profile_peek(void)
{
    jl_safe_printf("\n======================================================================================\n");
    jl_safe_printf("Information request received. A stacktrace will print followed by a %.1f second profile.\n", profile_peek_duration);
    jl_safe_printf("--trace-compile is enabled during profile collection.\n");
    jl_safe_printf("======================================================================================\n");
    if (profile_bt_size_max == 0) {
        // If the buffer hasn't been initialized, initialize with default size
        // Keep these values synchronized with Profile.default_init()
        if (jl_profile_init(10000000, 1000000) == -1) {
            jl_safe_printf("ERROR: could not initialize the profile buffer");
            return;
        }
    }
    profile_bt_size_cur = 0; // clear profile buffer
    if (jl_profile_start_timer(0) < 0)
        jl_safe_printf("ERROR: Could not start profile timer\n");
    else
        profile_autostop_time = jl_hrtime() + (profile_peek_duration * 1e9);
}

#if !defined(JL_DISABLE_LIBUNWIND)

static jl_bt_element_t signal_bt_data[JL_MAX_BT_SIZE + 1];
static size_t signal_bt_size = 0;
static void do_critical_profile(void)
{
    bt_context_t signal_context;
    // sample each thread, round-robin style in reverse order
    // (so that thread zero gets notified last)
    int nthreads = jl_atomic_load_acquire(&jl_n_threads);
    for (int i = nthreads; i-- > 0; ) {
        // notify thread to stop
        if (!jl_thread_suspend(i, &signal_context))
            continue;

        // do backtrace on thread contexts for critical signals
        // this part must be signal-handler safe
        signal_bt_size += rec_backtrace_ctx(signal_bt_data + signal_bt_size,
                JL_MAX_BT_SIZE / nthreads - 1,
                &signal_context, NULL);
        signal_bt_data[signal_bt_size++].uintptr = 0;
        jl_thread_resume(i);
    }
}

static void do_profile(void) JL_NOTSAFEPOINT
{
    bt_context_t signal_context;
    int nthreads = jl_atomic_load_acquire(&jl_n_threads);
    int *randperm = profile_get_randperm(nthreads);
    for (int idx = nthreads; idx-- > 0; ) {
        // Stop the threads in the random order.
        int tid = randperm[idx];
        // do backtrace for profiler
        if (!profile_running)
            return;
        if (jl_profile_is_buffer_full()) {
            // Buffer full: Delete the timer
            jl_profile_stop_timer();
            return;
        }
        // notify thread to stop
        if (!jl_thread_suspend(tid, &signal_context))
            return;
        // unwinding can fail, so keep track of the current state
        // and restore from the SEGV handler if anything happens.
        jl_jmp_buf *old_buf = jl_get_safe_restore();
        jl_jmp_buf buf;
        size_t bt_size_start = profile_bt_size_cur;

        jl_set_safe_restore(&buf);
        if (jl_setjmp(buf, 0)) {
            jl_safe_printf("WARNING: profiler attempt to access an invalid memory location\n");
        }
        else {
            // Get backtrace data
            profile_bt_size_cur += rec_backtrace_ctx((jl_bt_element_t*)profile_bt_data_prof + profile_bt_size_cur,
                    profile_bt_size_max - profile_bt_size_cur - 1, &signal_context, NULL);
        }
        jl_set_safe_restore(old_buf);
        if (profile_bt_size_cur == bt_size_start) {
            // unwinding produced no frames: record a marker so the sample is not silently dropped
            profile_bt_size_cur += failed_to_unwind_fun((jl_bt_element_t*)profile_bt_data_prof + profile_bt_size_cur,
                    profile_bt_size_max - profile_bt_size_cur - 1, 0);
        }

        jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];

        // store threadid but add 1 as 0 is preserved to indicate end of block
        profile_bt_data_prof[profile_bt_size_cur++].uintptr = ptls2->tid + 1;

        // store task id (never null)
        profile_bt_data_prof[profile_bt_size_cur++].jlvalue = (jl_value_t*)jl_atomic_load_relaxed(&ptls2->current_task);

        // store cpu cycle clock
        profile_bt_data_prof[profile_bt_size_cur++].uintptr = cycleclock();

        // store whether thread is sleeping (don't ever encode a state as `0` since it is preserved to indicate end of block)
        int state = jl_atomic_load_relaxed(&ptls2->sleep_check_state) == 0 ? PROFILE_STATE_THREAD_NOT_SLEEPING : PROFILE_STATE_THREAD_SLEEPING;
        profile_bt_data_prof[profile_bt_size_cur++].uintptr = state;

        // Mark the end of this block with two 0's
        profile_bt_data_prof[profile_bt_size_cur++].uintptr = 0;
        profile_bt_data_prof[profile_bt_size_cur++].uintptr = 0;

        // notify thread to resume
        jl_thread_resume(tid);
    }
}
#endif

JL_DLLEXPORT int jl_signal_is_reserved(int sig)
{
    switch (sig) {
    case SIGILL:
    case SIGABRT:
    case SIGFPE:
    case SIGSEGV:
    case SIGBUS:
    case SIGTRAP:
    case SIGSYS:
    case SIGPIPE:
    case SIGCHLD: // libuv uses it to reap child processes
    case SIGKILL:
    case SIGSTOP:
#if !defined(HAVE_MACH)
    case SIGUSR2: // thread suspension
#endif
        return 1;
    default:
#ifdef SIGRTMIN
        // Signals below SIGRTMIN are kept by the C library or unused.
        if (sig >= 32 && sig < SIGRTMIN)
            return 1;
#endif
#ifdef SIGRTMAX
        // FreeBSD's NSIG counts only the old signals, not the real-time ones.
        return sig <= 0 || sig > SIGRTMAX;
#else
        return sig <= 0 || sig >= NSIG;
#endif
    }
}

static int is_sigwait_sig(int sig)
{
    for (const int *s = sigwait_sigs; *s; s++) {
        if (*s == sig)
            return 1;
    }
    return 0;
}

// What was installed for each watched signal before the handler below.
static struct sigaction saved_handlers[JL_MAX_WATCHED_SIGNAL + 1];

// without an embedder, the previous action is the default or an inherited SIG_IGN
static void run_saved_handler(int sig)
{
    struct sigaction *prev = &saved_handlers[sig];
    if (!(prev->sa_flags & SA_SIGINFO) && prev->sa_handler == SIG_IGN)
        return;
    switch (sig) {
    case SIGCONT:
    case SIGURG:
    case SIGWINCH:
        return; // the default is to do nothing
    }
    // Take the default action, such as exiting, by raising the signal again without a handler.
    struct sigaction dfl, ours;
    memset(&dfl, 0, sizeof(dfl));
    sigemptyset(&dfl.sa_mask);
    dfl.sa_handler = SIG_DFL;
    sigaction(sig, &dfl, &ours);
    sigset_t sset;
    sigemptyset(&sset);
    sigaddset(&sset, sig);
    raise(sig);
    pthread_sigmask(SIG_UNBLOCK, &sset, NULL);
    // Only reached if the default action stopped the process and it was resumed.
    pthread_sigmask(SIG_BLOCK, &sset, NULL);
    sigaction(sig, &ours, NULL);
}

// While an exit waits for the other threads, no watcher runs anymore, and a cancellation only helps
// if the thread that it waits for can be cancelled. So let a request to end the process end it then.
// Other intercepted signals are still dropped, so that a clock or a notification doesn't end it.
static int signal_ends_waiting_exit(int sig) JL_NOTSAFEPOINT
{
    return (sig == SIGHUP || sig == SIGINT || sig == SIGQUIT || sig == SIGTERM) &&
           jl_atomic_load_relaxed(&jl_exit_cleanup_done) == 1;
}

static void signal_watch_handler(int sig)
{
    int last_errno = errno;
    if (signal_ends_waiting_exit(sig) || !jl_notify_signal_watchers(sig))
        run_saved_handler(sig);
    errno = last_errno;
}

// The signal thread already gets the signals it waits for, so only the others need a handler.
static int jl_signal_watch_install(int sig)
{
    if (is_sigwait_sig(sig))
        return 0;
    struct sigaction act;
    memset(&act, 0, sizeof(act));
    sigemptyset(&act.sa_mask);
    act.sa_handler = signal_watch_handler;
    act.sa_flags = SA_RESTART | SA_ONSTACK;
    if (sigaction(sig, &act, &saved_handlers[sig]) != 0)
        return -errno;
    return 0;
}

static void jl_signal_watch_uninstall(int sig)
{
    if (!is_sigwait_sig(sig))
        sigaction(sig, &saved_handlers[sig], NULL);
}

// SIGRTMIN and SIGRTMAX can be run-time values, so they cannot be Julia constants.
JL_DLLEXPORT int jl_sigrtmin(void)
{
#ifdef SIGRTMIN
    return SIGRTMIN;
#else
    return -1;
#endif
}

JL_DLLEXPORT int jl_sigrtmax(void)
{
#ifdef SIGRTMAX
    return SIGRTMAX;
#else
    return -1;
#endif
}

static void *signal_listener(void *arg) JL_NOTSAFEPOINT
{
    sigset_t sset;
    int sig, critical, profile;
    // this thread unwinds other threads while they are suspended
    jl_unw_ensure_tls();
    jl_sigsetset(&sset);
#if defined(_POSIX_C_SOURCE) && _POSIX_C_SOURCE >= 199309L
    siginfo_t info;
#endif
#if !defined(HAVE_MACH) && !defined(JL_DISABLE_LIBUNWIND) && !defined(LLVMLIBUNWIND) && !defined(JL_USE_FRAMEHOP)
    // The first step allocates libunwind's thread-local storage for this thread. glibc can take
    // locks of the dynamic loader and of malloc for that. Do it now, before this thread suspends
    // another one that may hold them (in dlopen, dladdr or malloc).
    bt_context_t context;
    memset(&context, 0, sizeof(context));
    rec_backtrace_ctx(signal_bt_data, JL_BT_MAX_ENTRY_SIZE + 1, &context, NULL);
#endif
#ifdef HAVE_KEVENT
    struct kevent ev;
    int parent_gone = 0;
    int sigqueue = kqueue();
    if (sigqueue == -1) {
        perror("signal kqueue");
    }
    else {
        for (const int *sig = sigwait_sigs; *sig; sig++)
            kqueue_signal(&sigqueue, &ev, *sig);
        if (sigqueue == -1) {
            // re-enable sigwait for these
            for (const int *sig = sigwait_sigs; *sig; sig++)
                signal(*sig, SIG_DFL);
        }
        else if (exit_with_parent_pid) {
            parent_gone = kqueue_parent(sigqueue, &ev);
        }
    }
#endif
    while (1) {
        sig = 0;
        errno = 0;
        int parent_exited = 0;
#ifdef HAVE_KEVENT
        if (parent_gone) {
            // exit as if terminated, as we would on the parent's exit event
            parent_gone = 0;
            sig = SIGTERM;
            parent_exited = 1;
        }
        else if (sigqueue != -1) {
            int nevents = kevent(sigqueue, NULL, 0, &ev, 1, NULL);
            if (nevents == -1) {
                if (errno == EINTR)
                    continue;
                perror("signal kevent");
            }
            if (nevents != 1) {
                close(sigqueue);
                sigqueue = -1;
                for (const int *sig = sigwait_sigs; *sig; sig++)
                    signal(*sig, SIG_DFL);
                continue;
            }
            // exit as if terminated when our parent exits
            parent_exited = ev.filter == EVFILT_PROC;
            sig = parent_exited ? SIGTERM : ev.ident;
        }
        else
#endif
#if defined(_POSIX_C_SOURCE) && _POSIX_C_SOURCE >= 199309L
        sig = sigwaitinfo(&sset, &info);
#else
        if (sigwait(&sset, &sig))
            sig = -1;
#endif
        if (sig == -1) {
            if (errno == EINTR)
                continue;
            sig = SIGABRT; // this branch can't occur, unless we had stack memory corruption of sset
        }
#if defined(_OS_LINUX_) || defined(_OS_FREEBSD_)
        // exit as if terminated when our parent exits.
        // Linux also sends this when the thread that spawned us exits, in which case
        // another thread of the parent adopts us and we handle it as a normal SIGUSR1.
        if (sig == SIGUSR1 && exit_with_parent_pid && getppid() != exit_with_parent_pid) {
            sig = SIGTERM;
            parent_exited = 1;
        }
#endif
        profile = 0;
#ifndef HAVE_MACH
#if defined(HAVE_TIMER)
        profile = (sig == SIGUSR1);
#if defined(_POSIX_C_SOURCE) && _POSIX_C_SOURCE >= 199309L
        if (profile && !(info.si_code == SI_TIMER &&
                info.si_value.sival_ptr == &timerprof))
            profile = 0;
#endif
#endif
#endif
        if (sig == SIGINT && jl_ignore_sigint())
            continue;
        int exit_waits = signal_ends_waiting_exit(sig);
        // Watchers do not see a parent's exit, which must always end this process.
        if (!profile && !parent_exited && !exit_waits && jl_notify_signal_watchers(sig))
            continue;

        if (sig == SIGINT) {
            if (exit_waits || jl_sigint_get_policy() == JL_SIGINT_EXIT ||
                    !jl_sigint_request_cancellation()) {
                critical = 1;
            }
            else {
                continue;
            }
        }
        else {
            critical = 0;
        }

        critical |= (sig == SIGTERM);
        critical |= (sig == SIGABRT);
        critical |= (sig == SIGQUIT);
#ifdef SIGINFO
        critical |= (sig == SIGINFO);
#else
        critical |= (sig == SIGUSR1 && !profile);
#endif

        int doexit = critical;
#ifdef SIGINFO
        if (sig == SIGINFO) {
            if (profile_running != 1)
                trigger_profile_peek();
            doexit = 0;
        }
#else
        if (sig == SIGUSR1) {
            if (profile_running != 1 && timer_graceperiod_elapsed())
                trigger_profile_peek();
            doexit = 0;
        }
#endif
        if (doexit) {
            // The exit can get stuck if it happens at an unfortunate spot in thread 0
            // (unavoidable due to its async nature).
            // Try much harder to exit next time, if we get multiple exit requests.
            // 1. unblock the signal, so this thread can be killed by it
            // 2. reset the tty next, because we might die before we get another chance to do that
            // 3. attempt a graceful cleanup of julia, followed by an abrupt end to the C runtime (except for fflush)
            // 4. kill this thread with `raise`, to preserve the signo / exit code / and coredump configuration
            // Similar to jl_raise, but a slightly different order of operations
            sigset_t sset;
            sigemptyset(&sset);
            sigaddset(&sset, sig);
            pthread_sigmask(SIG_UNBLOCK, &sset, NULL);
#ifdef HAVE_KEVENT
            signal(sig, SIG_DFL);
#endif
            uv_tty_reset_mode();
            thread0_exit_count++;
            fflush(NULL);
            if (thread0_exit_count > 1) {
                raise(sig); // very unlikely to return
                _exit(128 + sig);
            }
        }

        signal_bt_size = 0;
#if !defined(JL_DISABLE_LIBUNWIND)
        if (critical) {
            do_critical_profile();
        }
        else if (profile) {
#ifdef JL_USE_FRAMEHOP
            // pick up libraries loaded without jl_dlopen
            fh_modules_refresh();
#endif
            if (profile_all_tasks) {
                // Don't take the stackwalk lock here since it's already taken in `jl_rec_backtrace`
                jl_profile_task();
            }
            else {
                do_profile();
            }
        }
#ifndef HAVE_MACH
        if (profile_running) {
            jl_check_profile_autostop();
#if defined(HAVE_TIMER)
            profile_arm_timer();
#endif
        }
#endif
#endif

        // this part is async with the running of the rest of the program
        // and must be thread-safe, but not necessarily signal-handler safe
        if (doexit) {
//            // this is probably always SI_USER (0x10001 / 65537), so we suppress it
//            int si_code = 0;
//#if defined(_POSIX_C_SOURCE) && _POSIX_C_SOURCE >= 199309L && !HAVE_KEVENT
//            si_code = info.si_code;
//#endif
            // Keep GC from running while thread 0 is redirected, and wait out a
            // running one. Undone by jl_exit_thread0_cb (here and signals-mach.c).
            // At the end of the exit, don't wait: a running one may wait for the same thread as
            // the exit, and jl_exit_thread0_cb then runs no Julia code.
            if (!jl_atomic_load_relaxed(&jl_exit_cleanup_done))
                jl_gc_enable_from_nonmutator(0);
            jl_exit_thread0(sig, signal_bt_data, signal_bt_size);
        }
        else if (critical) {
            // critical in this case actually means SIGINFO request
#ifndef SIGINFO // SIGINFO already prints something similar automatically
            int nthreads = jl_atomic_load_acquire(&jl_n_threads);
            int n_threads_running = 0;
            for (int idx = nthreads; idx-- > 0; ) {
                jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[idx];
                n_threads_running += !jl_atomic_load_relaxed(&ptls2->sleep_check_state);
            }
            jl_safe_printf("\ncmd: %s %d running %d of %d\n", jl_options.julia_bin ? jl_options.julia_bin : "julia", uv_os_getpid(), n_threads_running, nthreads);
#endif

            jl_safe_printf("\nsignal (%d): %s\n", sig, jl_strsignal(sig));
            size_t i;
            for (i = 0; i < signal_bt_size; i += jl_bt_entry_size(signal_bt_data + i)) {
                jl_fprint_bt_entry_codeloc(ios_safe_stderr, signal_bt_data + i);
            }
            jl_safe_printf("\n");
            // Enable trace compilation to stderr with timing during profile collection
            jl_force_trace_compile_timing_enable();
        }
    }
    return NULL;
}

void restore_signals(void)
{
    sigemptyset(&jl_sigint_sset);
    sigaddset(&jl_sigint_sset, SIGINT);

    sigset_t sset;
    jl_sigsetset(&sset);
    pthread_sigmask(SIG_SETMASK, &sset, 0);

#if !defined(HAVE_MACH)
    exit_signal_cond = eventfd(0, EFD_CLOEXEC);
    signal_caught_cond = eventfd(0, EFD_CLOEXEC);
    if (pthread_mutex_init(&in_signal_lock, NULL) != 0 ||
            exit_signal_cond == -1 ||
            signal_caught_cond == -1) {
        jl_error("SIGUSR pthread init failed");
    }
#endif

    int err = pthread_create(&signals_thread, NULL, signal_listener, NULL);
    if (err != 0)
        jl_thread_create_error("signal handling", uv_translate_sys_error(err));
}

static void fpe_handler(int sig, siginfo_t *info, void *context) JL_CANSAFEPOINT
{
    (void)info;
    jl_jmp_buf *saferestore = jl_get_safe_restore();
    if (saferestore) { // restarting jl_ or profile
        jl_longjmp_in_ctx(sig, context, *saferestore, 1);
        return;
    }
    jl_task_t *ct = jl_get_current_task();
    if (ct == NULL || ct->eh == NULL) // exception on foreign thread is fatal
        sigdie_handler(sig, info, context);
    else
        jl_throw_in_ctx(ct, jl_diverror_exception, sig, context);
}

static void jl_longjmp_in_ctx(int sig, void *_ctx, jl_jmp_buf jmpbuf, int val)
{
#if defined(_OS_DARWIN_)
    jl_longjmp_in_state((host_thread_state_t*)jl_to_bt_context(_ctx), jl_to_float_state(_ctx), jmpbuf, val);
#else
    if (jl_simulate_longjmp(jmpbuf, jl_to_bt_context(_ctx), val))
        return;
    sigset_t sset;
    sigemptyset(&sset);
    sigaddset(&sset, sig);
    pthread_sigmask(SIG_UNBLOCK, &sset, NULL);
    jl_longjmp(jmpbuf, val);
#endif
}

static void sigint_handler(int sig)
{
    jl_sigint_passed = 1;
}

#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_)
static void sigtrap_handler(int sig, siginfo_t *info, void *context) JL_CANSAFEPOINT
{
    uintptr_t pc = ((ucontext_t*)context)->uc_mcontext->__ss.__pc; // TODO: Do this in linux as well
    uint32_t* code = (uint32_t*)(pc);                              // https://gcc.gnu.org/legacy-ml/gcc-patches/2013-11/msg02228.html
    if (*code == 0xd4200020) { // brk #0x1 which is what LLVM defines as trap
        signal(sig, SIG_DFL);
        sig = SIGILL; // redefine this as an "unreachable reached" error message
        sigdie_handler(sig, info, context);
    }
}
#endif

void jl_install_default_signal_handlers(void)
{
#ifdef _OS_LINUX_
    (void)jl_ptr_demangle_available();
#endif
    struct sigaction actf;
    memset(&actf, 0, sizeof(struct sigaction));
    sigemptyset(&actf.sa_mask);
    actf.sa_sigaction = fpe_handler; // NOLINT(julia-first-decl-annotations)
    actf.sa_flags = SA_SIGINFO;
    if (sigaction(SIGFPE, &actf, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
#if defined(_OS_DARWIN_) && defined(_CPU_AARCH64_)
    struct sigaction acttrap;
    memset(&acttrap, 0, sizeof(struct sigaction));
    sigemptyset(&acttrap.sa_mask);
    acttrap.sa_sigaction = sigtrap_handler; // NOLINT(julia-first-decl-annotations)
    acttrap.sa_flags = SA_SIGINFO;
    if (sigaction(SIGTRAP, &acttrap, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
#else
    if (signal(SIGTRAP, SIG_IGN) == SIG_ERR) {
        jl_error("fatal error: Couldn't set SIGTRAP");
    }
#endif
    struct sigaction actint;
    memset(&actint, 0, sizeof(struct sigaction));
    sigemptyset(&actint.sa_mask);
    actint.sa_handler = sigint_handler;
    actint.sa_flags = 0;
    if (sigaction(SIGINT, &actint, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
    if (signal(SIGPIPE, SIG_IGN) == SIG_ERR) {
        jl_error("fatal error: Couldn't set SIGPIPE");
    }

#if defined(HAVE_MACH)
    allocate_mach_handler();
#else
    struct sigaction act;
    memset(&act, 0, sizeof(struct sigaction));
    sigemptyset(&act.sa_mask);
    act.sa_sigaction = usr2_handler; // NOLINT(julia-first-decl-annotations)
    act.sa_flags = SA_SIGINFO | SA_RESTART;
    // With rr, the frame of a second handler with SA_ONSTACK can overwrite that of the first, if the first
    // is in a system call (rr-debugger/rr#3903).
    if (!jl_running_under_rr(0))
        act.sa_flags |= SA_ONSTACK;
    if (sigaction(SIGUSR2, &act, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
#endif

    allocate_segv_handler();

    struct sigaction act_die;
    memset(&act_die, 0, sizeof(struct sigaction));
    sigemptyset(&act_die.sa_mask);
    act_die.sa_sigaction = sigdie_handler; // NOLINT(julia-first-decl-annotations)
    act_die.sa_flags = SA_SIGINFO | SA_RESETHAND;
    if (sigaction(SIGILL, &act_die, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
    if (sigaction(SIGABRT, &act_die, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
    if (sigaction(SIGSYS, &act_die, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
    // need to ensure the following signals are not SIG_IGN, even though they will be blocked
    act_die.sa_flags = SA_SIGINFO | SA_RESTART | SA_RESETHAND;
#ifdef SIGINFO
    if (sigaction(SIGINFO, &act_die, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
#else
    if (sigaction(SIGUSR1, &act_die, NULL) < 0) {
        jl_errorf("fatal error: sigaction: %s", strerror(errno));
    }
#endif
}

JL_DLLEXPORT void jl_install_sigint_handler(void)
{
    // TODO: ?
}

JL_DLLEXPORT int jl_repl_raise_sigtstp(void)
{
    return raise(SIGTSTP);
}

#if !defined(_OS_DARWIN_)
// Thread suspension based membarrier fallback.
// This is a sound but slow implementation that suspends and resumes each thread
// to force them to execute memory barriers via the signal handling mechanism.
// This is used as a fallback when neither the membarrier syscall nor the mprotect
// hack are available or working.
static void jl_thread_suspend_membarrier(void) JL_NOTSAFEPOINT
{
    bt_context_t ctx;
    // Suspend each thread and immediately resume it.
    // The act of suspending/resuming forces a memory barrier via
    // the signal handler mechanism.
    // jl_thread_suspend tries to interrupt the thread for up to 1 second,
    // so we retry in a loop until it succeeds or we determine the thread
    // is no longer alive.
    jl_task_t *ct = jl_get_current_task();
    int16_t self_tid = ct == NULL ? -1 : jl_atomic_load_relaxed(&ct->tid);
    for (int tid = 0; tid < jl_atomic_load_acquire(&jl_n_threads); tid++) {
        if (tid == self_tid)
            continue; // the calling thread is synchronized by program order
        while (!jl_thread_suspend(tid, &ctx)) {
            jl_ptls_t ptls2 = jl_atomic_load_relaxed(&jl_all_tls_states)[tid];
            jl_task_t *ct2 = ptls2 ? jl_atomic_load_relaxed(&ptls2->current_task) : NULL;
            if (ct2 == NULL) {
                // this thread is not alive or already dead, move to next
                goto next_thread;
            }
            // thread is alive but suspend failed, retry
        }
        jl_thread_resume(tid);
next_thread:;
    }
}

// Implementation of the `mprotect` based membarrier fallback.
// This is a common fallback based on the observation that `mprotect` happens to
// issue the necessary memory barriers. However, there is no spec that
// guarantees this behavior. On AArch64, it is known not to work on either
// Linux or FreeBSD, and nothing establishes that it works on RISC-V, so we don't use
// it there. However, we use it as a fallback here for older versions of Linux and
// FreeBSD on x86 where we know that it happens to work.
#if !defined(_CPU_AARCH64_) && !defined(_CPU_ARM_) && !defined(_CPU_RISCV64_)
static pthread_mutex_t mprotect_barrier_lock = PTHREAD_MUTEX_INITIALIZER;
static _Atomic(uint64_t) *mprotect_barrier_page = NULL;
// Returns 1 on success, 0 on failure (e.g. mlock fails)
static int jl_init_mprotect_membarrier(void) JL_NOTSAFEPOINT
{
    int result = pthread_mutex_lock(&mprotect_barrier_lock);
    assert(result == 0);
    if (mprotect_barrier_page == NULL) {
        size_t pagesize = jl_getpagesize();

        mprotect_barrier_page = (_Atomic(uint64_t) *)
                                     mmap(NULL, pagesize, PROT_READ | PROT_WRITE,
                                     MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
        if (mprotect_barrier_page == MAP_FAILED) {
            mprotect_barrier_page = NULL;
            result = pthread_mutex_unlock(&mprotect_barrier_lock);
            assert(result == 0);
            return 0;
        }
        result = mlock(mprotect_barrier_page, pagesize);
        if (result != 0) {
            // mlock failed (e.g. RLIMIT_MEMLOCK too low), fall back to thread suspension
            munmap(mprotect_barrier_page, pagesize);
            mprotect_barrier_page = NULL;
            result = pthread_mutex_unlock(&mprotect_barrier_lock);
            assert(result == 0);
            return 0;
        }
    }
    result = pthread_mutex_unlock(&mprotect_barrier_lock);
    assert(result == 0);
    (void)result;
    return 1;
}

static void jl_mprotect_membarrier(void) JL_NOTSAFEPOINT
{
    int result = pthread_mutex_lock(&mprotect_barrier_lock);
    assert(result == 0);
    size_t pagesize = jl_getpagesize();
    result = mprotect(mprotect_barrier_page, pagesize, PROT_READ | PROT_WRITE);
    jl_atomic_fetch_add_relaxed(mprotect_barrier_page, 1);
    assert(result == 0);
    result = mprotect(mprotect_barrier_page, pagesize, PROT_NONE);
    assert(result == 0);
    result = pthread_mutex_unlock(&mprotect_barrier_lock);
    assert(result == 0);
    (void)result;
}
#endif // !_CPU_AARCH64_ && !_CPU_ARM_ && !_CPU_RISCV64_

// Membarrier implementation selection
enum membarrier_implementation {
    MEMBARRIER_IMPLEMENTATION_UNKNOWN        = 0,
    MEMBARRIER_IMPLEMENTATION_SYS_MEMBARRIER = 1,
    MEMBARRIER_IMPLEMENTATION_MPROTECT       = 2,
    MEMBARRIER_IMPLEMENTATION_THREAD_SUSPEND = 3
};

static _Atomic(enum membarrier_implementation) membarrier_impl = MEMBARRIER_IMPLEMENTATION_UNKNOWN;

// Linux and FreeBSD have compatible membarrier syscall support
#if defined(_OS_LINUX_)
#   include <sys/syscall.h>
#   if defined(__NR_membarrier)
enum membarrier_cmd {
    MEMBARRIER_CMD_QUERY                        = 0,
    MEMBARRIER_CMD_PRIVATE_EXPEDITED            = (1 << 3),
    MEMBARRIER_CMD_REGISTER_PRIVATE_EXPEDITED   = (1 << 4),
};
#    define membarrier(...) syscall(__NR_membarrier, __VA_ARGS__)
#    define HAVE_MEMBARRIER_SYSCALL
#  else
#    warning "Missing linux kernel headers for membarrier syscall, support disabled"
#  endif
#elif defined(_OS_FREEBSD_)
#  include <sys/param.h>
#  if __FreeBSD_version >= 1401500
#    include <sys/membarrier.h>
#    define HAVE_MEMBARRIER_SYSCALL
#  endif
#endif

static enum membarrier_implementation jl_init_membarrier(void) JL_NOTSAFEPOINT {
#ifdef HAVE_MEMBARRIER_SYSCALL
    int ret = membarrier(MEMBARRIER_CMD_QUERY, 0, 0);
    int needed = MEMBARRIER_CMD_PRIVATE_EXPEDITED | MEMBARRIER_CMD_REGISTER_PRIVATE_EXPEDITED;
    if (ret > 0 && ((ret & needed) == needed)) {
        // supported
        if (membarrier(MEMBARRIER_CMD_REGISTER_PRIVATE_EXPEDITED, 0, 0) == 0) {
            // working
            jl_atomic_store_relaxed(&membarrier_impl, MEMBARRIER_IMPLEMENTATION_SYS_MEMBARRIER);
            return MEMBARRIER_IMPLEMENTATION_SYS_MEMBARRIER;
        }
    }
#endif
    // The mprotect fallback is only known to work on x86
#if !defined(_CPU_AARCH64_) && !defined(_CPU_ARM_) && !defined(_CPU_RISCV64_)
    if (jl_init_mprotect_membarrier()) {
        jl_atomic_store_relaxed(&membarrier_impl, MEMBARRIER_IMPLEMENTATION_MPROTECT);
        return MEMBARRIER_IMPLEMENTATION_MPROTECT;
    }
#endif
    // Fall back to thread suspension (sound but slow)
    jl_atomic_store_relaxed(&membarrier_impl, MEMBARRIER_IMPLEMENTATION_THREAD_SUSPEND);
    return MEMBARRIER_IMPLEMENTATION_THREAD_SUSPEND;
}

JL_DLLEXPORT void jl_membarrier(void) JL_NOTSAFEPOINT {
    enum membarrier_implementation impl = jl_atomic_load_relaxed(&membarrier_impl);
    if (impl == MEMBARRIER_IMPLEMENTATION_UNKNOWN) {
        impl = jl_init_membarrier();
    }
    switch (impl) {
#ifdef HAVE_MEMBARRIER_SYSCALL
    case MEMBARRIER_IMPLEMENTATION_SYS_MEMBARRIER: {
        int ret = membarrier(MEMBARRIER_CMD_PRIVATE_EXPEDITED, 0, 0);
        assert(ret == 0);
        (void)ret;
        break;
    }
#endif
#if !defined(_CPU_AARCH64_) && !defined(_CPU_ARM_) && !defined(_CPU_RISCV64_)
    case MEMBARRIER_IMPLEMENTATION_MPROTECT:
        jl_mprotect_membarrier();
        break;
#endif
    case MEMBARRIER_IMPLEMENTATION_THREAD_SUSPEND:
        jl_thread_suspend_membarrier();
        break;
    default:
        abort();
    }
}

#endif // !_OS_DARWIN_
