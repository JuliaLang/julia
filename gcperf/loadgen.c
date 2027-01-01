// Open-loop event source. Sends each event at its scheduled time whether or not the application
// keeps up, so a stalled application accumulates arrivals instead of hiding them.
//
// usage: loadgen <schedule> <sent-log> <t0-ns>   (events go to stdout, normally a pipe)
// schedule: array of {uint64 offset_ns; uint32 id; uint32 class}
// wire:     {uint64 scheduled_ns; uint32 id; uint32 class}, ending with id = UINT32_MAX
// sent-log: uint64 actual send time per event, to check the generator itself was on time
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>
#include <unistd.h>
#ifdef __APPLE__
#include <mach/mach.h>
#include <mach/mach_time.h>
#include <mach/thread_policy.h>
#include <pthread.h>
#else
#include <sys/prctl.h>
#endif

typedef struct { uint64_t t; uint32_t id, class; } event_t;

#ifdef __APPLE__
// The clock of Julia's `time_ns`. A time-constraint thread is woken within microseconds and its timers
// are not coalesced. It needs no special rights.
static mach_timebase_info_data_t tb;
static uint64_t now(void) { return clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW); }
static void prepare(void)
{
    mach_timebase_info(&tb);
    uint64_t ms = 1000000ull * tb.denom / tb.numer;
    thread_time_constraint_policy_data_t p = {(uint32_t)(3 * ms), (uint32_t)(ms / 20), (uint32_t)ms, 1};
    thread_policy_set(pthread_mach_thread_np(pthread_self()), THREAD_TIME_CONSTRAINT_POLICY,
                      (thread_policy_t)&p, THREAD_TIME_CONSTRAINT_POLICY_COUNT);
}
static void sleep_until(uint64_t t)
{
    uint64_t n = now(); // it goes on while the machine sleeps, unlike mach_absolute_time
    if (t > n)
        mach_wait_until(mach_absolute_time() + (t - n) * tb.denom / tb.numer);
}
#else
static uint64_t now(void)
{
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return ts.tv_sec * 1000000000ull + ts.tv_nsec;
}
static void prepare(void)
{
    prctl(PR_SET_TIMERSLACK, 1);
    fcntl(1, F_SETPIPE_SZ, 1 << 20);
}
static void sleep_until(uint64_t t)
{
    struct timespec ts = {t / 1000000000ull, t % 1000000000ull};
    while (clock_nanosleep(CLOCK_MONOTONIC, TIMER_ABSTIME, &ts, NULL) == EINTR) {}
}
#endif

int main(int argc, char **argv)
{
    if (argc != 4)
        return 2;
    FILE *f = fopen(argv[1], "rb"), *log = fopen(argv[2], "wb");
    uint64_t t0 = strtoull(argv[3], NULL, 10);
    if (!f || !log)
        return 2;
    prepare();
    event_t e;
    while (fread(&e, sizeof e, 1, f) == 1) {
        e.t += t0;
        sleep_until(e.t);
        uint64_t sent = now();
        if (write(1, &e, sizeof e) != sizeof e)
            return 1;
        fwrite(&sent, sizeof sent, 1, log);
    }
    e = (event_t){now(), UINT32_MAX, 0};
    if (write(1, &e, sizeof e) != sizeof e)
        return 1;
    return fclose(log) != 0;
}
