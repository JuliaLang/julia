// What a thread can learn about itself on macOS without admin rights, in about 0.2 us.
//
// The workload calls `probe_sample` after every few operations. Between two samples, wall time minus
// CPU time is exactly the time the thread spent off a core. See "On macOS" in MMU_SPEC.md.
//
// Times are CLOCK_MONOTONIC_RAW, the clock of Julia's `time_ns`. It goes on while the machine sleeps,
// and mach_wait_until's clock does not, so sleeps are converted to relative ones.
//
// build: clang -O2 -dynamiclib -o libprobe.dylib probe.c
#include <mach/mach_time.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

// Private, but exported by libsystem_kernel: {instructions, cycles} of the calling thread.
extern int thread_selfcounts(int kind, void *buf, size_t size);

typedef struct { uint64_t time, cpu, instructions, cycles, core; } sample_t;

// Returns the thread id that the runtime's trace uses.
uint64_t probe_tid(void)
{
    uint64_t id;
    pthread_threadid_np(NULL, &id);
    return (uint32_t)id;
}

// Outside the GC heap and already touched, so that recording neither allocates nor faults.
sample_t *probe_buffer(size_t n)
{
    sample_t *b = malloc(n * sizeof(sample_t));
    if (b)
        memset(b, 0xff, n * sizeof(sample_t));
    return b;
}

void probe_sample(sample_t *s)
{
    // Time and CPU time must belong to the same moment: retry if the thread lost its core in between.
    uint64_t before, after;
    do {
        before = clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW);
        s->cpu = clock_gettime_nsec_np(CLOCK_THREAD_CPUTIME_ID);
        after = clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW);
    } while (after - before > 2000);
    s->time = after;
    thread_selfcounts(1, &s->instructions, 16);
    size_t core;
    pthread_cpu_number_np(&core);
    s->core = core;
}

// Sleep that timer coalescing does not stretch. Returns when it woke up.
uint64_t probe_sleep_until(uint64_t ns)
{
    mach_timebase_info_data_t tb;
    mach_timebase_info(&tb);
    uint64_t now = clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW);
    if (ns > now)
        mach_wait_until(mach_absolute_time() + (ns - now) * tb.denom / tb.numer);
    return clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW);
}

// A planted pause: a pre-GC callback that runs once, with every application thread stopped. It spins,
// because the thread that collects is at work. In C, since Julia code would stop at the safepoint itself.
uint64_t probe_stop_ns, probe_stopped[2];
void probe_hold_pause(int collection)
{
    (void)collection;
    uint64_t n = probe_stop_ns;
    if (n == 0)
        return;
    probe_stop_ns = 0;
    uint64_t a = clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW), b = a;
    while (b - a < n)
        b = clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW);
    probe_stopped[0] = a;
    probe_stopped[1] = b;
}

// The same for MMTk, which does not run those callbacks: its own stop and resume, called from a
// thread in a GC-safe region while no collection is under way.
#include <dlfcn.h>
void probe_mmtk_stop(uint64_t n)
{
    void (*stop)(int) = (void (*)(int))dlsym(RTLD_DEFAULT, "jl_gc_mmtk_stop_the_world");
    void (*resume)(void) = (void (*)(void))dlsym(RTLD_DEFAULT, "jl_gc_mmtk_resume_the_world");
    if (!stop || !resume)
        abort();
    probe_stop_ns = n;
    stop(1);
    probe_hold_pause(1);
    resume();
}

// Ask for fast cores for every thread of the process alike: workers, GC threads, and the thread that
// delivers safepoint faults. Returns how many threads took it, and in `refused` how many did not.
#include <mach/mach.h>
#include <pthread/qos.h>
int probe_raise_all(int *refused)
{
    thread_act_array_t threads;
    mach_msg_type_number_t n;
    int raised = 0;
    *refused = 0;
    if (task_threads(mach_task_self(), &threads, &n) != KERN_SUCCESS)
        return -1;
    for (mach_msg_type_number_t i = 0; i < n; i++) {
        pthread_t t = pthread_from_mach_thread_np(threads[i]);
        // held until the process ends
        if (t && pthread_override_qos_class_start_np(t, QOS_CLASS_USER_INTERACTIVE, 0))
            raised++;
        else
            ++*refused;
        mach_port_deallocate(mach_task_self(), threads[i]);
    }
    vm_deallocate(mach_task_self(), (vm_address_t)threads, n * sizeof(*threads));
    return raised;
}

// Keeps a process on fast cores that would often sleep. macOS moves such a process to slow cores as a
// whole, whatever its threads ask for, and it does so for some collectors more than for others. One thread
// that never sleeps prevents it. It costs a fast core, and its CPU time is reported so it can be taken off.
static uint64_t keeper_ns;
static void *keep(void *arg)
{
    (void)arg;
    pthread_set_qos_class_self_np(QOS_CLASS_USER_INTERACTIVE, 0);
    for (;;)
        __atomic_store_n(&keeper_ns, clock_gettime_nsec_np(CLOCK_THREAD_CPUTIME_ID), __ATOMIC_RELAXED);
}
int probe_keep_fast(void)
{
    pthread_t t;
    return pthread_create(&t, NULL, keep, NULL);
}
uint64_t probe_keeper_ns(void) { return __atomic_load_n(&keeper_ns, __ATOMIC_RELAXED); }
