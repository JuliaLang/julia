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
#include <sys/prctl.h>
#include <time.h>
#include <unistd.h>

typedef struct { uint64_t t; uint32_t id, class; } event_t;

static uint64_t now(void)
{
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return ts.tv_sec * 1000000000ull + ts.tv_nsec;
}

int main(int argc, char **argv)
{
    if (argc != 4)
        return 2;
    FILE *f = fopen(argv[1], "rb"), *log = fopen(argv[2], "wb");
    uint64_t t0 = strtoull(argv[3], NULL, 10);
    if (!f || !log)
        return 2;
    prctl(PR_SET_TIMERSLACK, 1);
    fcntl(1, F_SETPIPE_SZ, 1 << 20);
    event_t e;
    while (fread(&e, sizeof e, 1, f) == 1) {
        e.t += t0;
        struct timespec ts = {e.t / 1000000000ull, e.t % 1000000000ull};
        while (clock_nanosleep(CLOCK_MONOTONIC, TIMER_ABSTIME, &ts, NULL) == EINTR) {}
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
