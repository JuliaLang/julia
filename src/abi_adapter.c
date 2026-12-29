// This file is a part of Julia. License is MIT: https://julialang.org/license

#include "julia.h"
#include "julia_internal.h"

// ---- ABIAdapter cache ----
// Holds each CallABI, in a list for each `sigt`. A CallABI holds its own ABIAdapters. Lookups are
// lock-free, but a miss is definitive only under the writelock.

static jl_call_abi_t *call_abi_list(jl_value_t *sigt) JL_CANSAFEPOINT
{
    return (jl_call_abi_t*)jl_typemap_get(jl_atomic_load_acquire(&jl_abi_adapters->cache), sigt);
}

static jl_call_abi_t *call_abi_lookup(jl_value_t *sigt, jl_value_t *rt, int specsig, jl_abi_kind_t kind) JL_CANSAFEPOINT
{
    for (jl_call_abi_t *abi = call_abi_list(sigt); abi != NULL; abi = jl_atomic_load_acquire(&abi->next)) {
        // match `rt` by type equality, as the TypeMap does for `sigt`
        if (abi->specsig == (specsig != 0) && (jl_abi_kind_t)abi->kind == kind &&
            (abi->rt == rt || jl_types_equal(abi->rt, rt)))
            return abi;
    }
    return NULL;
}

// Insert a new CallABI into the cache.
void jl_call_abi_insert(jl_call_abi_t *abi)
{
    JL_LOCK(&jl_abi_adapters->writelock);
    assert(call_abi_lookup(abi->sigt, abi->rt, abi->specsig, (jl_abi_kind_t)abi->kind) == NULL); // CallABIs must be unique
    jl_call_abi_t *head = call_abi_list(abi->sigt);
    if (head != NULL)
        jl_gc_write_atomic(abi, abi->next, jl_call_abi_t, head, relaxed);
    jl_typemap_put(&jl_abi_adapters->cache, (jl_value_t*)jl_abi_adapters, abi->sigt, (jl_value_t*)abi);
    JL_UNLOCK(&jl_abi_adapters->writelock);
}

// Return the CallABI for (sigt, rt, specsig, kind), creating it if needed.
JL_DLLEXPORT jl_call_abi_t *jl_get_call_abi(jl_value_t *sigt, jl_value_t *rt, int specsig, jl_abi_kind_t kind) JL_CANSAFEPOINT
{
    jl_call_abi_t *abi = NULL;
    JL_GC_PUSH1(&abi);
    abi = call_abi_lookup(sigt, rt, specsig, kind);
    if (abi == NULL) {
        JL_LOCK(&jl_abi_adapters->writelock);
        abi = call_abi_lookup(sigt, rt, specsig, kind);
        if (abi == NULL) {
            abi = (jl_call_abi_t*)jl_gc_alloc(jl_current_task->ptls, sizeof(jl_call_abi_t), jl_call_abi_type);
            abi->sigt = sigt;
            abi->rt = rt;
            abi->specsig = specsig ? 1 : 0;
            abi->kind = kind;
            jl_atomic_store_relaxed(&abi->unspecialized, (jl_abi_adapter_t*)NULL);
            jl_atomic_store_relaxed(&abi->adapters, (jl_genericmemory_t*)NULL);
            jl_atomic_store_relaxed(&abi->next, (jl_call_abi_t*)NULL);
            jl_call_abi_insert(abi);
        }
        JL_UNLOCK(&jl_abi_adapters->writelock);
    }
    JL_GC_POP();
    return abi;
}

// Return whether `ci`'s `api` entry point can be called directly with `from_abi`.
JL_DLLEXPORT int jl_abi_matches_invoke_api(jl_call_abi_t *from_abi, jl_invoke_api_t api,
        jl_code_instance_t *ci) JL_CANSAFEPOINT
{
    // Non-standard kinds require their own frame conversion.
    if (from_abi->kind != JL_ABI_STD)
        return 0;
    if (api == JL_INVOKE_ARGS)
        return !from_abi->specsig && jl_subtype(ci->rettype, from_abi->rt);
    if (api == JL_INVOKE_SPECSIG)
        return from_abi->specsig && jl_egal(jl_get_ci_abi(ci), from_abi->sigt) && jl_egal(ci->rettype, from_abi->rt);
    return 0;
}

// Return a directly compatible specptr, or describe the target to create an adapter for.
static void *abi_adapter_resolve_target(jl_call_abi_t *from_abi, jl_code_instance_t *codeinst,
        void **target, int *target_specsig, jl_callptr_t *invoke) JL_CANSAFEPOINT
{
    *target = NULL;
    *target_specsig = 0;
    *invoke = NULL;
    if (codeinst == NULL)
        return NULL;
    uint8_t specsigflags;
    void *specptr = NULL;
    jl_callptr_t invoke_ = NULL;
    jl_read_codeinst_invoke(codeinst, &specsigflags, &invoke_, &specptr, /* waitcompile */ 0);
    *invoke = invoke_;
    if (invoke_ == NULL)
        return NULL;
    if (invoke_ == jl_fptr_const_return_addr) {
        return NULL;
    }
    else if (invoke_ == jl_fptr_args_addr) {
        assert(specptr != NULL);
        if (jl_abi_matches_invoke_api(from_abi, JL_INVOKE_ARGS, codeinst))
            return specptr; // no adapter required
        *target = specptr;
        *target_specsig = 0;
    }
    else if (specsigflags & JL_CI_FLAGS_SPECPTR_SPECIALIZED) {
        assert(specptr != NULL);
        if (jl_abi_matches_invoke_api(from_abi, JL_INVOKE_SPECSIG, codeinst))
            return specptr; // no adapter required
        *target = specptr;
        *target_specsig = 1;
    }
    return NULL;
}

static jl_abi_adapter_t *abi_adapter_lookup(jl_call_abi_t *abi JL_PROPAGATES_ROOT, jl_code_instance_t *ci) JL_NOTSAFEPOINT
{
    if (ci == NULL)
        return jl_atomic_load_acquire(&abi->unspecialized);
    jl_genericmemory_t *adapters = jl_atomic_load_acquire(&abi->adapters);
    return adapters == NULL ? NULL : (jl_abi_adapter_t*)jl_eqtable_get(adapters, (jl_value_t*)ci, NULL);
}

// Return a matching target entry point or cached adapter without compiling.
// On a miss, the optional target outputs describe the adapter to compile.
JL_DLLEXPORT void *jl_lookup_abi_adapter(jl_call_abi_t *from_abi, jl_code_instance_t *codeinst,
        void **target, int *target_specsig, jl_callptr_t *invoke, jl_value_t **invokee) JL_CANSAFEPOINT
{
    void *tgt = NULL;
    int ts = 0;
    jl_callptr_t invoke_ = NULL;
    if (invokee)
        *invokee = NULL;
    void *shortcut = abi_adapter_resolve_target(from_abi, codeinst, &tgt, &ts, &invoke_);
    if (target)
        *target = tgt;
    if (target_specsig)
        *target_specsig = ts;
    if (invoke)
        *invoke = invoke_;
    if (shortcut != NULL) {
        if (invokee)
            *invokee = (jl_value_t*)codeinst; // bare CI: no ABIAdapter required
        return shortcut;
    }
    jl_abi_adapter_t *e = abi_adapter_lookup(from_abi, codeinst);
    if (e == NULL) {
        JL_LOCK(&jl_abi_adapters->writelock);
        e = abi_adapter_lookup(from_abi, codeinst);
        JL_UNLOCK(&jl_abi_adapters->writelock);
    }
    if (e == NULL)
        return NULL;
    // Cached ABIAdapters always carry a valid fptr, set before publication.
    void *f = jl_atomic_load_relaxed(&e->fptr);
    assert(f != NULL);
    if (invokee)
        *invokee = (jl_value_t*)e;
    return f;
}

// Allocate an uncached ABIAdapter; the caller roots `abi` and `ci`.
JL_DLLEXPORT jl_abi_adapter_t *jl_new_abi_adapter(jl_call_abi_t *abi, jl_code_instance_t *ci, void *fptr) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_abi_adapter_t *e = (jl_abi_adapter_t*)jl_gc_alloc(ct->ptls, sizeof(jl_abi_adapter_t), jl_abi_adapter_type);
    e->caller_abi = abi;
    e->ci = ci;
    jl_atomic_store_relaxed(&e->fptr, fptr);
    return e;
}

// Insert an ABIAdapter into the cache, in place of any existing one for the same ABI and target.
JL_DLLEXPORT void jl_abi_adapter_insert(jl_abi_adapter_t *e)
{
    assert(jl_atomic_load_relaxed(&e->fptr) != NULL);
    jl_call_abi_t *abi = e->caller_abi;
    JL_LOCK(&jl_abi_adapters->writelock);
    if (e->ci == NULL) {
        jl_gc_write_atomic(abi, abi->unspecialized, jl_abi_adapter_t, e, release);
    }
    else {
        jl_genericmemory_t *adapters = jl_atomic_load_relaxed(&abi->adapters);
        if (adapters == NULL)
            adapters = (jl_genericmemory_t*)jl_an_empty_memory_any;
        adapters = jl_eqtable_put(adapters, (jl_value_t*)e->ci, (jl_value_t*)e, NULL);
        jl_gc_write_atomic(abi, abi->adapters, jl_genericmemory_t, adapters, release);
    }
    JL_UNLOCK(&jl_abi_adapters->writelock);
}
