// This file is a part of Julia. License is MIT: https://julialang.org/license

#ifndef JL_ARRAYLIST_H
#define JL_ARRAYLIST_H

#include "dtypes.h"

#define AL_N_INLINE 29

#define SMALL_AL_N_INLINE 5

#ifdef __cplusplus
extern "C" {
#endif

#include "analyzer_annotations.h"

typedef struct { // 32 words
    size_t len;
    size_t max;
    void **items;
    void *_space[AL_N_INLINE];
} arraylist_t;

JL_DLLEXPORT arraylist_t *arraylist_new(arraylist_t *a, size_t size) JL_NOTSAFEPOINT;
JL_DLLEXPORT void arraylist_free(arraylist_t *a) JL_NOTSAFEPOINT;

JL_DLLEXPORT void arraylist_push(arraylist_t *a, void *elt) JL_NOTSAFEPOINT;
JL_DLLEXPORT void *arraylist_pop(arraylist_t *a) JL_NOTSAFEPOINT;
JL_DLLEXPORT void arraylist_grow(arraylist_t *a, size_t n) JL_NOTSAFEPOINT;

// `arraylist_push` and `arraylist_pop` cost less than a call to them: these inline versions are
// for loops that push and pop millions of times (inlining them everywhere would also grow cold
// paths of hot loops, such as the GC's mark loop)
STATIC_INLINE void arraylist_push_inline(arraylist_t *a, void *elt) JL_NOTSAFEPOINT
{
    size_t len = a->len;
    if (__unlikely(len >= a->max))
        arraylist_grow(a, 1);
    else
        a->len = len + 1;
    a->items[len] = elt;
}

STATIC_INLINE void *arraylist_pop_inline(arraylist_t *a) JL_NOTSAFEPOINT
{
    if (a->len == 0)
        return NULL;
    void *p = a->items[--a->len];
    a->items[a->len] = NULL;
    return p;
}

typedef struct { // 8 words
    size_t len;
    size_t max;
    void **items;
    void *_space[SMALL_AL_N_INLINE];
} small_arraylist_t;


JL_DLLEXPORT small_arraylist_t *small_arraylist_new(small_arraylist_t *a, uint32_t size) JL_NOTSAFEPOINT;
JL_DLLEXPORT void small_arraylist_free(small_arraylist_t *a) JL_NOTSAFEPOINT;

JL_DLLEXPORT void small_arraylist_push(small_arraylist_t *a, void *elt) JL_NOTSAFEPOINT;
JL_DLLEXPORT void *small_arraylist_pop(small_arraylist_t *a) JL_NOTSAFEPOINT;
JL_DLLEXPORT void small_arraylist_grow(small_arraylist_t *a, uint32_t n) JL_NOTSAFEPOINT;

#ifdef __cplusplus
}
#endif

#endif
