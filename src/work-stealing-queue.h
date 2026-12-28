// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef WORK_STEALING_QUEUE_H
#define WORK_STEALING_QUEUE_H

#include <stdalign.h>

#include "dtypes.h"
#include "julia_atomics.h"
#include "assert.h"

#ifdef __cplusplus
extern "C" {
#endif

// =======
// Chase and Lev's work-stealing queue, optimized for
// weak memory models by Le et al.
//
// * Chase D., Lev Y. Dynamic Circular Work-Stealing queue
// * Le N. M. et al. Correct and Efficient Work-Stealing for
//   Weak Memory Models
// =======

typedef struct {
    char *buffer;
    int32_t capacity;
    int32_t mask;
} ws_array_t;

static inline ws_array_t *create_ws_array(size_t capacity, int32_t eltsz) JL_NOTSAFEPOINT
{
    assert(eltsz % sizeof(uintptr_t) == 0); // see `ws_slot_store`
    ws_array_t *a = (ws_array_t *)malloc_s(sizeof(ws_array_t));
    a->buffer = (char *)malloc_s(capacity * eltsz);
    a->capacity = capacity;
    a->mask = capacity - 1;
    return a;
}

static inline void free_ws_array(ws_array_t *a)
{
    free(a->buffer);
    free(a);
}

typedef struct {
    // align to JL_CACHE_BYTE_ALIGNMENT
    alignas(JL_CACHE_BYTE_ALIGNMENT) _Atomic(int64_t) top;
    alignas(JL_CACHE_BYTE_ALIGNMENT) _Atomic(int64_t) bottom;
    alignas(JL_CACHE_BYTE_ALIGNMENT) _Atomic(ws_array_t *) array;
} ws_queue_t;

// A thief may still be copying the item in a slot while the owner replaces it with a new one.
// The thief's CAS on `top` then fails, so it discards its copy (which can be a mix of the two
// items), but the accesses must be atomic. The owner can read a slot with plain loads, because
// no other thread writes to it.
FORCE_INLINE void ws_slot_store(char *slot, const void *elt, int32_t eltsz) JL_NOTSAFEPOINT
{
    for (int32_t i = 0; i < eltsz; i += sizeof(uintptr_t)) {
        uintptr_t word;
        memcpy(&word, (const char*)elt + i, sizeof(word));
        jl_atomic_store_relaxed((_Atomic(uintptr_t)*)(slot + i), word);
    }
}

FORCE_INLINE void ws_slot_load(void *dest, char *slot, int32_t eltsz) JL_NOTSAFEPOINT
{
    for (int32_t i = 0; i < eltsz; i += sizeof(uintptr_t)) {
        uintptr_t word = jl_atomic_load_relaxed((_Atomic(uintptr_t)*)(slot + i));
        memcpy((char*)dest + i, &word, sizeof(word));
    }
}

static inline ws_array_t *ws_queue_push(ws_queue_t *q, void *elt, int32_t eltsz) JL_NOTSAFEPOINT
{
    int64_t b = jl_atomic_load_relaxed(&q->bottom);
    int64_t t = jl_atomic_load_acquire(&q->top);
    ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
    ws_array_t *old_ary = NULL;
    if (__unlikely(b - t > ary->capacity - 1)) {
        ws_array_t *new_ary = create_ws_array(2 * ary->capacity, eltsz);
        for (int i = 0; i < ary->capacity; i++) {
            memcpy(new_ary->buffer + ((t + i) & new_ary->mask) * eltsz, ary->buffer + ((t + i) & ary->mask) * eltsz, eltsz);
        }
        jl_atomic_store_release(&q->array, new_ary);
        old_ary = ary;
        ary = new_ary;
    }
    ws_slot_store(ary->buffer + (b & ary->mask) * eltsz, elt, eltsz);
    jl_fence_release();
    jl_atomic_store_relaxed(&q->bottom, b + 1);
    return old_ary;
}

FORCE_INLINE void ws_queue_pop(ws_queue_t *q, void *dest, int32_t eltsz) JL_NOTSAFEPOINT
{
    int64_t b = jl_atomic_load_relaxed(&q->bottom) - 1;
    ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
    jl_atomic_store_relaxed(&q->bottom, b);
    jl_fence();
    int64_t t = jl_atomic_load_relaxed(&q->top);
    if (__likely(t <= b)) {
        memcpy(dest, ary->buffer + (b & ary->mask) * eltsz, eltsz);
        if (t == b) {
            if (!jl_atomic_cmpswap(&q->top, &t, t + 1))
                memset(dest, 0, eltsz);
            jl_atomic_store_relaxed(&q->bottom, b + 1);
        }
    }
    else {
        memset(dest, 0, eltsz);
        jl_atomic_store_relaxed(&q->bottom, b + 1);
    }
}

// Pop for a queue that no other thread can steal from
FORCE_INLINE void ws_queue_pop_nosteal(ws_queue_t *q, void *dest, int32_t eltsz) JL_NOTSAFEPOINT
{
    int64_t b = jl_atomic_load_relaxed(&q->bottom) - 1;
    if (__likely(jl_atomic_load_relaxed(&q->top) <= b)) {
        ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
        jl_atomic_store_relaxed(&q->bottom, b);
        memcpy(dest, ary->buffer + (b & ary->mask) * eltsz, eltsz);
    }
    else {
        memset(dest, 0, eltsz);
    }
}

static inline void ws_queue_steal_from(ws_queue_t *q, void *dest, int32_t eltsz) JL_NOTSAFEPOINT
{
    int64_t t = jl_atomic_load_acquire(&q->top);
    jl_fence();
    int64_t b = jl_atomic_load_acquire(&q->bottom);
    if (t < b) {
        ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
        ws_slot_load(dest, ary->buffer + (t & ary->mask) * eltsz, eltsz);
        if (!jl_atomic_cmpswap(&q->top, &t, t + 1))
            memset(dest, 0, eltsz);
    }
}

// Variants for queues of pointers that let a thief take several items with one CAS.
// The owner may then only take the bottom item without a CAS while at least `margin`
// items are left above it.
// `margin` must be no less than the `max` of every `ws_queue_steal_ptrs_from` on this
// queue, or the owner and a thief can take the same item.
FORCE_INLINE void *ws_queue_pop_ptr(ws_queue_t *q, int64_t margin) JL_NOTSAFEPOINT
{
    int64_t b = jl_atomic_load_relaxed(&q->bottom) - 1;
    ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
    int64_t t = jl_atomic_load_relaxed(&q->top);
    if (__likely(b - t >= margin)) {
        jl_atomic_store_relaxed(&q->bottom, b);
        jl_fence();
        t = jl_atomic_load_relaxed(&q->top);
        if (__likely(b - t >= margin))
            return ((void**)ary->buffer)[b & ary->mask];
        jl_atomic_store_relaxed(&q->bottom, b + 1);
    }
    // few items left: compete with the thieves for the oldest one
    while (t <= b) {
        void *v = ((void**)ary->buffer)[t & ary->mask];
        if (jl_atomic_cmpswap(&q->top, &t, t + 1))
            return v;
    }
    return NULL;
}

// Steal half of the items, at most `max`, which must not exceed the `margin` the owner
// passes to `ws_queue_pop_ptr`. Returns how many were stolen.
static inline int ws_queue_steal_ptrs_from(ws_queue_t *q, void **dest, int max) JL_NOTSAFEPOINT
{
    int64_t t = jl_atomic_load_acquire(&q->top);
    jl_fence();
    int64_t b = jl_atomic_load_acquire(&q->bottom);
    int64_t n = b - t;
    if (n <= 0)
        return 0;
    n = (n + 1) / 2;
    if (n > max)
        n = max;
    ws_array_t *ary = jl_atomic_load_relaxed(&q->array);
    for (int64_t i = 0; i < n; i++)
        dest[i] = jl_atomic_load_relaxed(&((_Atomic(void*)*)ary->buffer)[(t + i) & ary->mask]);
    if (!jl_atomic_cmpswap(&q->top, &t, t + n))
        return 0;
    return (int)n;
}

#ifdef __cplusplus
}
#endif

#endif
