// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "julia.h"
#include "julia_internal.h"

// ---- dispatch-trampoline cache (invokelatest trampoline) ----
// Maps (sigt, abi) -> jl_dispatch_trampoline_t, keyed on the dispatch sig
// `sigt` = `Tuple{typeof(f), A...}`, with a list for each `sigt`

static jl_dispatch_trampoline_t *trampoline_alloc_entry(jl_task_t *ct, jl_value_t *sigt, jl_call_abi_t *abi) JL_CANSAFEPOINT
{
    jl_dispatch_trampoline_t *e = (jl_dispatch_trampoline_t*)jl_gc_alloc(ct->ptls, sizeof(jl_dispatch_trampoline_t), jl_dispatch_trampoline_type);
    e->caller_abi = abi;
    e->sigt = sigt;
    e->last_invokee = NULL; // unresolved
    jl_atomic_store_relaxed(&e->fptr, (void*)NULL);
    jl_atomic_store_relaxed(&e->last_world, (size_t)0);
    jl_atomic_store_relaxed(&e->next, (jl_dispatch_trampoline_t*)NULL);
    return e;
}

JL_DLLEXPORT void jl_reinit_dispatch_trampoline_cache(jl_dispatch_trampoline_cache_t *c) JL_NOTSAFEPOINT
{
    JL_MUTEX_INIT(&c->writelock, "jl_dispatch_trampolines->writelock");
}

static jl_dispatch_trampoline_t *trampoline_list(jl_value_t *sigt) JL_CANSAFEPOINT
{
    return (jl_dispatch_trampoline_t*)jl_typemap_get(jl_atomic_load_acquire(&jl_dispatch_trampolines->cache), sigt);
}

// Fallible lock-free lookup; NULL indicates absence - or a concurrent write
static jl_dispatch_trampoline_t *trampoline_lookup(jl_value_t *sigt, jl_call_abi_t *abi) JL_CANSAFEPOINT
{
    jl_dispatch_trampoline_t *tr = trampoline_list(sigt);
    while (tr != NULL && tr->caller_abi != abi)
        tr = jl_atomic_load_acquire(&tr->next);
    return tr;
}

// Caller holds the writelock and has confirmed that `tr` is absent.
static void trampoline_insert(jl_dispatch_trampoline_t *tr) JL_CANSAFEPOINT
{
    jl_dispatch_trampoline_t *head = trampoline_list(tr->sigt);
    if (head != NULL)
        jl_gc_write_atomic(tr, tr->next, jl_dispatch_trampoline_t, head, relaxed);
    jl_typemap_put(&jl_dispatch_trampolines->cache, (jl_value_t*)jl_dispatch_trampolines, tr->sigt, (jl_value_t*)tr);
}

// Return the trampoline for (sigt, abi), creating it if needed.
JL_DLLEXPORT jl_dispatch_trampoline_t *jl_get_dispatch_trampoline(jl_value_t *sigt, jl_call_abi_t *abi) JL_CANSAFEPOINT
{
    jl_dispatch_trampoline_t *e = NULL;
    JL_GC_PUSH1(&e);
    e = trampoline_lookup(sigt, abi);
    if (e == NULL) {
        JL_LOCK(&jl_dispatch_trampolines->writelock);
        e = trampoline_lookup(sigt, abi);
        if (e == NULL) {
            e = trampoline_alloc_entry(jl_current_task, sigt, abi);
            trampoline_insert(e);
        }
        JL_UNLOCK(&jl_dispatch_trampolines->writelock);
    }
    JL_GC_POP();
    return e;
}

// Insert a DispatchTrampoline loaded from an image into the cache, unless an equivalent is already present.
JL_DLLEXPORT void jl_insert_dispatch_trampoline(jl_dispatch_trampoline_t *tr) JL_CANSAFEPOINT
{
    JL_GC_PUSH1(&tr);
    jl_gc_write(tr, tr->caller_abi, jl_call_abi_t, jl_intern_call_abi(tr->caller_abi));
    JL_LOCK(&jl_dispatch_trampolines->writelock);
    if (trampoline_lookup(tr->sigt, tr->caller_abi) == NULL)
        trampoline_insert(tr);
    JL_UNLOCK(&jl_dispatch_trampolines->writelock);
    JL_GC_POP();
}
