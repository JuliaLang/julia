// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "julia.h"
#include "julia_internal.h"
#include "mapped-images.h"

#ifdef _OS_WINDOWS_
#include <windows.h>
#else
#include <pthread.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

// Read from signal handlers and by the unwinder of a suspended thread, so neither the
// images nor the tables listing them are ever moved or freed: a full table is copied
// into one twice its size, and the old one is left in place for readers still in it.
typedef struct {
    size_t capacity;
    _Atomic(jl_mapped_image_t*) images[];
} mapped_table_t;
static _Atomic(mapped_table_t*) mapped_table;
static _Atomic(size_t) mapped_nimages;
#ifdef _OS_WINDOWS_
static SRWLOCK mapped_lock = SRWLOCK_INIT;
#else
static pthread_mutex_t mapped_lock = PTHREAD_MUTEX_INITIALIZER;
#endif

jl_mapped_image_t *jl_mapped_image_find(uintptr_t addr) JL_NOTSAFEPOINT
{
    size_t n = jl_atomic_load_acquire(&mapped_nimages);
    mapped_table_t *table = jl_atomic_load_acquire(&mapped_table);
    for (size_t i = 0; i < n; i++) {
        jl_mapped_image_t *img = jl_atomic_load_relaxed(&table->images[i]);
        uintptr_t base = jl_atomic_load_relaxed(&img->base);
        if (base && addr - base < img->size)
            return img;
    }
    return NULL;
}

void jl_mapped_image_add(jl_mapped_image_t *img) JL_NOTSAFEPOINT
{
#ifdef _OS_WINDOWS_
    AcquireSRWLockExclusive(&mapped_lock);
#else
    pthread_mutex_lock(&mapped_lock);
#endif
    size_t n = jl_atomic_load_relaxed(&mapped_nimages);
    mapped_table_t *table = jl_atomic_load_relaxed(&mapped_table);
    if (table == NULL || n == table->capacity) {
        size_t capacity = table ? 2 * table->capacity : 64;
        mapped_table_t *grown = (mapped_table_t*)calloc_s(sizeof(mapped_table_t) + capacity * sizeof(jl_mapped_image_t*));
        grown->capacity = capacity;
        for (size_t i = 0; i < n; i++)
            jl_atomic_store_relaxed(&grown->images[i], jl_atomic_load_relaxed(&table->images[i]));
        jl_atomic_store_release(&mapped_table, grown);
        table = grown;
    }
    jl_atomic_store_relaxed(&table->images[n], img);
    jl_atomic_store_release(&mapped_nimages, n + 1);
#ifdef _OS_WINDOWS_
    ReleaseSRWLockExclusive(&mapped_lock);
#else
    pthread_mutex_unlock(&mapped_lock);
#endif
}

#ifdef __cplusplus
}
#endif
