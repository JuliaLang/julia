// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef THREADING_H
#define THREADING_H

#include <stdint.h>
#include <uv.h>
#include "julia.h"

#ifdef __cplusplus
extern "C" {
#endif

#define PROFILE_JL_THREADING            0

extern uv_barrier_t thread_init_done;

extern _Atomic(jl_ptls_t*) jl_all_tls_states JL_GLOBALLY_ROOTED; /* thread local storage */

typedef struct _jl_threadarg_t {
    int16_t tid;
    uv_barrier_t *barrier;
    void *arg;
} jl_threadarg_t;

// Foreign threads that cannot yet handle a safepoint fault.
extern _Atomic(uint32_t) jl_adopting_threads;

// each thread must initialize its TLS
jl_ptls_t jl_init_threadtls(int16_t tid) JL_CANSAFEPOINT_ENTER;

// provided by a threading infrastructure
void jl_init_threadinginfra(void) JL_NOTSAFEPOINT;
void jl_parallel_gc_threadfun(void *arg) JL_CANSAFEPOINT_ENTER_LEAVE;
void jl_concurrent_gc_threadfun(void *arg) JL_CANSAFEPOINT_ENTER_LEAVE;
void jl_threadfun(void *arg) JL_CANSAFEPOINT_ENTER_LEAVE;

#ifdef __cplusplus
}
#endif

#endif  /* THREADING_H */
