// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  Generic Functions
  . method table and lookup
  . GF constructor
  . dispatch
  . static parameter inference
  . method specialization and caching, invoking type inference
*/
#include <stdlib.h>
#include <string.h>
#include "julia.h"
#include "julia_internal.h"
#ifndef _OS_WINDOWS_
#include <unistd.h>
#endif
#include "julia_assert.h"

// The compilation signature is not used to cache the method if the number of overlapping methods is greater than this
#define MAX_UNSPECIALIZED_CONFLICTS 32

#ifdef __cplusplus
extern "C" {
#endif

// Record of which caches were involved in choosing this compile target.
// To populate after compile for caching.
enum internal_compilation_triggers {
    TRIGGER_NONE, // No cache should be updated
    TRIGGER_FOREIGN, // Unmanageable cache, requires exact updates
    TRIGGER_DISPATCH, // Insert to global dispatch cache
    TRIGGER_INVOKE // Insert to local (invoke) dispatch cache
};

_Atomic(int) allow_new_worlds = 1;
JL_DLLEXPORT _Atomic(size_t) jl_world_counter = 1; // uses atomic acquire/release
jl_mutex_t world_counter_lock;
static _Atomic(size_t) jl_method_cache_insert_generation = 1;

static inline size_t jl_method_cache_insert_generation_load(void) JL_NOTSAFEPOINT
{
    return jl_atomic_load_acquire(&jl_method_cache_insert_generation);
}

static inline void jl_method_cache_inserted(void)
{
    jl_atomic_fetch_add(&jl_method_cache_insert_generation, 1);
}

JL_DLLEXPORT size_t jl_get_world_counter(void) JL_NOTSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    if (ct->ptls->in_pure_callback)
        return ~(size_t)0;
    return jl_atomic_load_acquire(&jl_world_counter);
}

// The world counter, once any ongoing replacement has finished invalidation and published
// its world.
JL_DLLEXPORT size_t jl_get_world_counter_locked(void) JL_CANSAFEPOINT
{
    JL_LOCK(&world_counter_lock);
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    JL_UNLOCK(&world_counter_lock);
    return world;
}

JL_DLLEXPORT size_t jl_get_tls_world_age(void) JL_NOTSAFEPOINT
{
    return jl_current_task->world_age;
}

// Compute the maximum number of times to unroll Varargs{T}, based on
// m->max_varargs (if specified) or a heuristic based on the maximum number of
// non-varargs arguments for the function type of the method signature.
//
// If provided, `may_increase` is set to 1 if the returned value is
// heuristic-based and has a chance of increasing in the future.
static size_t get_max_varargs(
        jl_method_t *m,
        uint8_t *may_increase) JL_NOTSAFEPOINT
{
    size_t max_varargs = 1;
    if (may_increase != NULL)
        *may_increase = 0;

    if (m->max_varargs != UINT8_MAX) {
        max_varargs = m->max_varargs;
    }
    else {
        jl_typename_t *tn1 = jl_nth_argument_datatypename(m->sig, 1);
        jl_typename_t *tn;
        if (jl_kwcall_type && tn1 == jl_kwcall_type->name)
            tn = jl_nth_argument_datatypename(m->sig, 3);
        else
            tn = tn1;
        if (tn != NULL && (!jl_kwcall_type || tn != jl_kwcall_type->name)) {
            if (may_increase != NULL)
                *may_increase = 1; // `max_args` can increase as new methods are inserted

            max_varargs = jl_atomic_load_relaxed(&tn->max_args) + 2;
            if (jl_kwcall_type && tn1 == jl_kwcall_type->name)
                max_varargs += 2;
            if (max_varargs > m->nargs)
                max_varargs -= m->nargs;
            else
                max_varargs = 0;
        }
    }
    return max_varargs;
}

/// ----- Handling for Julia callbacks ----- ///

JL_DLLEXPORT int8_t jl_is_in_pure_context(void)
{
    jl_task_t *ct = jl_current_task;
    return ct->ptls->in_pure_callback;
}

tracer_cb jl_newmeth_tracer = NULL;
JL_DLLEXPORT void jl_register_newmeth_tracer(void (*callback)(jl_method_t *tracee))
{
    jl_newmeth_tracer = (tracer_cb)callback;
}

void jl_call_tracer(tracer_cb callback, jl_value_t *tracee)
{
    jl_task_t *ct = jl_current_task;
    int last_in = ct->ptls->in_pure_callback;
    JL_TRY {
        ct->ptls->in_pure_callback = 1;
        callback(tracee);
        ct->ptls->in_pure_callback = last_in;
    }
    JL_CATCH {
        ct->ptls->in_pure_callback = last_in;
        jl_printf((JL_STREAM*)STDERR_FILENO, "WARNING: tracer callback function threw an error:\n");
        jl_static_show((JL_STREAM*)STDERR_FILENO, jl_current_exception(ct));
        jl_printf((JL_STREAM*)STDERR_FILENO, "\n");
        jl_fprint_backtrace(ios_safe_stderr);
    }
}

/// ----- Definitions for various internal TypeMaps ----- ///

static int8_t jl_cachearg_offset(void)
{
    return 0;
}

/// ----- Insertion logic for special entries ----- ///


uint_t speccache_hash(size_t idx, jl_value_t *data)
{
    jl_method_instance_t *ml = (jl_method_instance_t*)jl_svecref(data, idx); // This must always happen inside the lock
    jl_value_t *sig = ml->specTypes;
    if (jl_is_unionall(sig))
        sig = jl_unwrap_unionall(sig);
    return ((jl_datatype_t*)sig)->hash;
}

static int speccache_eq(size_t idx, const void *ty, jl_value_t *data, uint_t hv) JL_CANSAFEPOINT
{
    if (idx >= jl_svec_len(data))
        return 0; // We got a OOB access, probably due to a data race
    jl_method_instance_t *ml = (jl_method_instance_t*)jl_svecref(data, idx);
    if (ml == NULL || (jl_value_t*)ml == jl_nothing)
        return 0; // slot not yet published, probably due to a data race
    jl_value_t *sig = ml->specTypes;
    if (ty == sig)
        return 1;
    uint_t h2 = ((jl_datatype_t*)(jl_is_unionall(sig) ? jl_unwrap_unionall(sig) : sig))->hash;
    if (h2 != hv)
        return 0;
    return jl_types_equal(sig, (jl_value_t*)ty);
}

static int jl_is_builtinfunc(jl_method_t *m)
{
    return m->source == NULL && m->generator == NULL &&
        jl_atomic_load_relaxed(&m->unspecialized) != NULL &&
        m != jl_opaque_closure_method && !m->is_for_opaque_closure;
    // jl_value_t *tt = m->sig;
    // if (!jl_is_datatype(tt) || jl_nparams(tt) != 2)
    //     return 0;
    // jl_datatype_t *t = jl_unwrap_unionall(jl_tparam(tt, 0));
    // if (!jl_is_datatype(t))
    //     return 0;
    // for (; t->super != t; t = t->super)
    //     if (t == jl_builtin_type)
    //         return 1;
    // return 0;
}


// get or create the MethodInstance for a specialization
// With `known_new`, the caller guarantees that no specialization `==` to `type` exists
// (`mi_insert` is then inserted without searching for one): only the free slot is looked for.
static jl_method_instance_t *jl_specializations_get_linfo_(jl_method_t *m JL_PROPAGATES_ROOT, jl_value_t *type, jl_svec_t *sparams, jl_method_instance_t *mi_insert, int known_new) JL_CANSAFEPOINT
{
    if (jl_is_builtinfunc(m))
        return jl_atomic_load_relaxed(&m->unspecialized); // handle builtin methods
    jl_value_t *ut = jl_is_unionall(type) ? jl_unwrap_unionall(type) : type;
    JL_TYPECHK(specializations, datatype, ut);
    uint_t hv = ((jl_datatype_t*)ut)->hash;
    jl_genericmemory_t *speckeyset = NULL;
    jl_value_t *specializations = NULL;
    size_t i = -1, cl = 0, lastcl;
    for (int locked = 0; locked < 2; locked++) {
        if (locked) {
            if (!sparams) // can't insert without knowing this
                return NULL;
            JL_LOCK(&m->writelock);
        }
        else if (known_new) {
            continue; // nothing to find: go and insert under the lock
        }
        lastcl = cl;
        speckeyset = jl_atomic_load_acquire(&m->speckeyset);
        specializations = jl_atomic_load_relaxed(&m->specializations);
        if (specializations == (jl_value_t*)jl_emptysvec)
            continue;
        if (!jl_is_svec(specializations)) {
            jl_method_instance_t *mi = (jl_method_instance_t*)specializations;
            if (!known_new && jl_types_equal(mi->specTypes, type)) {
                if (locked)
                    JL_UNLOCK(&m->writelock);
                return mi;
            }
            continue;
        }
        cl = jl_svec_len(specializations);
        if (known_new) {
            if (!hv) {
                // the unhashed entries fill the svec from its end: find the free slot below them
                _Atomic(jl_method_instance_t*) *data = (_Atomic(jl_method_instance_t*)*)jl_svec_data(specializations);
                for (i += cl - lastcl; i > 0; i--) {
                    if ((jl_value_t*)jl_atomic_load_relaxed(&data[i]) == jl_nothing)
                        break;
                }
            }
        }
        else if (hv) {
            ssize_t jl_smallintset_lookup(jl_genericmemory_t *cache, smallintset_eq eq JL_CANSAFEPOINT, const void *key, jl_value_t *data, uint_t hv, int pop) JL_CANSAFEPOINT;
            ssize_t idx = jl_smallintset_lookup(speckeyset, speccache_eq, type, specializations, hv, 0);
            if (idx != -1) {
                jl_method_instance_t *mi = (jl_method_instance_t*)jl_svecref(specializations, idx);
                if (locked)
                    JL_UNLOCK(&m->writelock);
                return mi;
            }
        }
        else {
            _Atomic(jl_method_instance_t*) *data = (_Atomic(jl_method_instance_t*)*)jl_svec_data(specializations);
            JL_GC_PUSH1(&specializations); // clang-sa doesn't realize this loop uses specializations
            // the last lastcl-i-1 elements are already checked when locked, so start search with the new elements only
            i += cl - lastcl;
            if (!locked) {
                // Nearly every successful lookup is for an identical type. Look for one first,
                // since testing equality with each other entry on the way there may need full subtyping.
                for (size_t j = i; j > 0; j--) {
                    jl_method_instance_t *mi = jl_atomic_load_relaxed(&data[j]);
                    if ((jl_value_t*)mi == jl_nothing)
                        break;
                    if (jl_types_struct_equiv(mi->specTypes, type)) {
                        JL_GC_POP();
                        return mi;
                    }
                }
            }
            for (; i > 0; i--) {
                jl_method_instance_t *mi = jl_atomic_load_relaxed(&data[i]);
                if ((jl_value_t*)mi == jl_nothing)
                    break;
                if (jl_types_equal(mi->specTypes, type)) {
                    if (locked)
                        JL_UNLOCK(&m->writelock);
                    JL_GC_POP();
                    return mi;
                }
            }
            // i points to the first unchecked element, or the place to insert
            JL_GC_POP();
        }
    }
    jl_method_instance_t *mi = mi_insert ? mi_insert : jl_get_specialized(m, type, sparams);
    if (specializations == (jl_value_t*)jl_emptysvec) {
        jl_gc_write_atomic(m, m->specializations, jl_value_t, (jl_value_t*)mi, release);
    }
    else {
        JL_GC_PUSH1(&mi);
        if (!jl_is_svec(specializations)) {
            jl_method_instance_t *mi = (jl_method_instance_t*)specializations;
            jl_value_t *type = mi->specTypes;
            jl_value_t *ut = jl_is_unionall(type) ? jl_unwrap_unionall(type) : type;
            uint_t hv = ((jl_datatype_t*)ut)->hash;
            cl = 7;
            i = cl - 1;
            specializations = (jl_value_t*)jl_svec_fill(cl, jl_nothing);
            jl_svecset(specializations, hv ? 0 : i--, mi);
            jl_gc_write_atomic(m, m->specializations, jl_value_t, specializations, release);
            if (hv)
                jl_smallintset_insert(&m->speckeyset, (jl_value_t*)m, speccache_hash, 0, specializations);
        }
        if (hv) {
            _Atomic(jl_method_instance_t*) *data = (_Atomic(jl_method_instance_t*)*)jl_svec_data(specializations);
            // Free slots form one contiguous run, even after image compaction.
            // Skip trailing unhashed entries, then bisect for the first free slot.
            size_t hi = cl;
            while (hi > 0 && (jl_value_t*)jl_atomic_load_relaxed(&data[hi - 1]) != jl_nothing)
                hi--;
            if (hi == 0) {
                i = cl; // no free slot
            }
            else {
                size_t lo = 0;
                hi--; // data[hi] is free
                while (lo < hi) {
                    size_t mid = lo + (hi - lo) / 2;
                    if ((jl_value_t*)jl_atomic_load_relaxed(&data[mid]) == jl_nothing)
                        hi = mid;
                    else
                        lo = mid + 1;
                }
                i = lo;
            }
#ifndef JL_NDEBUG
            for (size_t j = 0; j < i; j++) {
                jl_method_instance_t *mi = jl_atomic_load_relaxed(&data[j]);
                assert((jl_value_t*)mi != jl_nothing && !jl_types_equal(mi->specTypes, type));
            }
#endif
            // i points at the place to insert
        }
        if (hv ? (i + 1 >= cl || jl_svecref(specializations, i + 1) != jl_nothing) : (i <= 1 || jl_svecref(specializations, i - 2) != jl_nothing)) {
            size_t ncl = cl < 7 ? 7 : (cl*3)>>1;
            jl_svec_t *nc = jl_alloc_svec_uninit(ncl);
            if (i > 0)
                memcpy((char*)jl_svec_data(nc), jl_svec_data(specializations), sizeof(void*) * i);
            for (int j = 0; j < ncl - cl; j++) {
                jl_gc_write_fresh(nc, jl_svec_data(nc)[j+i], jl_value_t, jl_nothing);
            }
            if (i < cl)
                memcpy((char*)jl_svec_data(nc) + sizeof(void*) * (i + ncl - cl),
                       (char*)jl_svec_data(specializations) + sizeof(void*) * i,
                       sizeof(void*) * (cl - i));
            specializations = (jl_value_t*)nc;
            jl_gc_write_atomic(m, m->specializations, jl_value_t, specializations, release);
            if (!hv)
                i += ncl - cl;
        }
        assert(jl_svecref(specializations, i) == jl_nothing);
        jl_svecset(specializations, i, mi);
        if (hv)
            jl_smallintset_insert(&m->speckeyset, (jl_value_t*)m, speccache_hash, i, specializations);
        JL_GC_POP();
    }
    JL_UNLOCK(&m->writelock); // may gc
    return mi;
}

JL_DLLEXPORT jl_method_instance_t *jl_specializations_get_linfo(jl_method_t *m JL_PROPAGATES_ROOT, jl_value_t *type, jl_svec_t *sparams)
{
    return jl_specializations_get_linfo_(m, type, sparams, NULL, 0);
}

// Insert `mi` into the specializations of its method, which the caller knows to have none
// `==` to it, without searching for one. A specialization whose `specTypes` is unhashed
// would otherwise be compared with every unhashed one of the method.
void jl_specializations_insert_new(jl_method_instance_t *mi)
{
    jl_method_t *m = mi->def.method;
    jl_value_t *type = mi->specTypes;
    jl_svec_t *sparams = mi->sparam_vals;
    jl_method_instance_t *ins = jl_specializations_get_linfo_(m, type, sparams, mi, 1);
    assert(ins == mi); (void)ins;
}

JL_DLLEXPORT jl_value_t *jl_specializations_lookup(jl_method_t *m, jl_value_t *type) JL_CANSAFEPOINT
{
    jl_value_t *mi = (jl_value_t*)jl_specializations_get_linfo(m, type, NULL);
    if (mi == NULL)
        return jl_nothing;
    return mi;
}

JL_DLLEXPORT jl_value_t *jl_methtable_lookup(jl_value_t *type, size_t world)
{
    // TODO: this is sort of an odd lookup strategy (and the only user of
    // jl_typemap_assoc_by_type with subtype=0), while normally jl_gf_invoke_lookup would be
    // expected to be used instead
    struct jl_typemap_assoc search = {type, world, NULL};
    jl_typemap_entry_t *sf = jl_typemap_assoc_by_type(jl_atomic_load_relaxed(&jl_method_table->defs), &search, 0, /*subtype*/0);
    if (!sf)
        return jl_nothing;
    return sf->func.value;
}

// ----- MethodInstance specialization instantiation ----- //

jl_method_t *jl_mk_builtin_func(jl_datatype_t *dt, jl_sym_t *sname, jl_fptr_args_t fptr) JL_GC_DISABLED
{
    jl_value_t *params[2];
    params[0] = dt->name->wrapper;
    params[1] = jl_tparam0(jl_anytuple_type);
    jl_datatype_t *tuptyp = (jl_datatype_t*)jl_apply_tuple_type_v(params, 2);

    jl_typemap_entry_t *newentry = NULL;
    jl_method_t *m = NULL;
    JL_GC_PUSH3(&m, &newentry, &tuptyp);

    m = jl_new_method_uninit(jl_core_module);
    m->name = sname;
    m->module = jl_core_module;
    m->isva = 1;
    m->nargs = 2;
    jl_atomic_store_relaxed(&m->primary_world, 1);
    jl_atomic_store_relaxed(&m->dispatch_status, METHOD_SIG_LATEST_WHICH | METHOD_SIG_NO_LOSERS);
    m->sig = (jl_value_t*)tuptyp;
    m->slot_syms = jl_an_empty_string;
    m->nospecialize = 0;
    m->nospecialize = ~m->nospecialize;

    jl_method_instance_t *mi = jl_get_specialized(m, (jl_value_t*)tuptyp, jl_emptysvec);
    jl_gc_write_atomic(m, m->unspecialized, jl_method_instance_t, mi, relaxed);

    jl_debuginfo_t *di = NULL;
    jl_svec_t *edges = jl_emptysvec;
    jl_code_instance_t *codeinst = jl_new_codeinst(mi, jl_nothing,
        (jl_value_t*)jl_any_type, (jl_value_t*)jl_any_type, jl_nothing, jl_nothing,
        0, 1, ~(size_t)0, 0, jl_nothing, di, edges);
    jl_atomic_store_relaxed(&codeinst->specptr.fptr1, fptr);
    jl_atomic_store_relaxed(&codeinst->invoke, jl_fptr_args);
    jl_mi_cache_insert(mi, codeinst);

    newentry = jl_typemap_alloc(tuptyp, jl_emptysvec,
            (jl_value_t*)m, 1, ~(size_t)0);
    jl_typemap_insert(&jl_method_table->defs, (jl_value_t*)jl_method_table, newentry, 0);

    JL_GC_POP();
    return m;
}

// only relevant for bootstrapping. otherwise fairly broken.
static int emit_codeinst_and_edges(jl_code_instance_t *codeinst) JL_CANSAFEPOINT
{
    jl_value_t *code = jl_atomic_load_relaxed(&codeinst->inferred);
    if (code) {
        if (jl_atomic_load_relaxed(&codeinst->invoke) != NULL)
            return 1;
        if (code != jl_nothing) {
            JL_GC_PUSH1(&code);
            jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
            jl_method_t *def = mi->def.method;
            if (jl_is_method(def))
                code = (jl_value_t*)jl_uncompress_ir(def, codeinst, (jl_value_t*)code);
            if (jl_is_code_info(code)) {
                jl_emit_codeinsts_to_jit(&codeinst, (jl_code_info_t **)&code, 1);
                JL_GC_POP();
                return 1;
            }
            JL_GC_POP();
        }
    }
    return 0;
}

// Opportunistic SOURCE_MODE_ABI cache lookup, only for bootstrapping.
static jl_code_instance_t *jl_method_inferred_with_abi(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT
{
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    for (; codeinst; codeinst = jl_atomic_load_relaxed(&codeinst->next)) {
        if (codeinst->owner != jl_nothing)
            continue;
        if (jl_atomic_load_relaxed(&codeinst->min_world) <= world && world <= jl_atomic_load_relaxed(&codeinst->max_world)) {
            if (emit_codeinst_and_edges(codeinst) && jl_atomic_load_relaxed(&codeinst->invoke) != NULL)
                return codeinst;
        }
    }
    return NULL;
}

// run type inference on lambda "mi" for given argument types.
// returns the inferred source, and may cache the result in mi
// if successful, also updates the mi argument to describe the validity of this src
// if inference doesn't occur (or can't finish), returns NULL instead
jl_code_instance_t *jl_type_infer(jl_method_instance_t *mi, size_t world, uint8_t source_mode)
{
    if (jl_typeinf_func == NULL)
        return NULL;
    jl_task_t *ct = jl_current_task;
    if (ct->reentrant_timing & 0b1000) {
        // We must avoid attempting to re-enter inference here
        assert(0 && "attempted to enter inference while writing out image");
        abort();
    }
    // In case we use higher bits later, mask them out
    if ((ct->reentrant_timing & 0b1111) >= 0b110)
        return NULL;

    jl_code_instance_t *ci = NULL;
#ifdef ENABLE_INFERENCE
    if (jl_engine_hasreserved(mi, jl_nothing)) // don't recur on a thread on the same MethodInstance--force it to interpret it until the inference has finished
        return NULL;
    JL_TIMING(INFERENCE, INFERENCE);
    jl_value_t **fargs;
    JL_GC_PUSHARGS(fargs, 4);
    fargs[0] = (jl_value_t*)jl_typeinf_func;
    fargs[1] = (jl_value_t*)mi;
    fargs[2] = jl_box_ulong(world);
    fargs[3] = jl_box_uint8(source_mode);
    int last_errno = errno;
    uint64_t last_fpctrl = jl_fpctrl_enter_default();
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif

    jl_timing_show_method_instance(mi, JL_TIMING_DEFAULT_BLOCK);
#ifdef TRACE_INFERENCE
    if (mi->specTypes != (jl_value_t*)jl_emptytuple_type) {
        jl_printf(JL_STDERR,"inference on ");
        jl_static_show_func_sig(JL_STDERR, (jl_value_t*)mi->specTypes);
        jl_printf(JL_STDERR, "\n");
    }
#endif
    int last_pure = ct->ptls->in_pure_callback;
    ct->ptls->in_pure_callback = 0;
    size_t last_age = ct->world_age;
    ct->world_age = jl_typeinf_world;
    // first bit is for reentrant timing,
    // so adding 1 to the bit above performs
    // inference reentrancy counter addition.
    // Note that this is only safe because
    // the counter varies from 0-3; if we
    // increase that limit, we'll need to
    // allocate another bit for the counter.
    ct->reentrant_timing += 0b10;
    // An asynchronous interruption in the middle of inference corrupts the
    // compiler's state; sigatomic defers asynchronous unwinds (e.g. task
    // abandonment) until inference has finished.
    JL_SIGATOMIC_BEGIN();
    JL_TRY {
        ci = (jl_code_instance_t*)jl_apply(fargs, 4);
    }
    JL_CATCH {
        jl_value_t *e = jl_current_exception(ct);
        jl_printf((JL_STREAM*)STDERR_FILENO, "Internal error: during type inference of\n");
        jl_static_show_func_sig((JL_STREAM*)STDERR_FILENO, (jl_value_t*)mi->specTypes);
        jl_printf((JL_STREAM*)STDERR_FILENO, "\nEncountered ");
        if (e == jl_stackovf_exception) {
            jl_printf((JL_STREAM*)STDERR_FILENO, "stack overflow.\n");
            jl_printf((JL_STREAM*)STDERR_FILENO, "This might be caused by recursion over very long tuples or argument lists.\n");
        }
        else {
            jl_printf((JL_STREAM*)STDERR_FILENO, "unexpected error in runtime:\n");
            jl_static_show((JL_STREAM*)STDERR_FILENO, e);
            jl_printf((JL_STREAM*)STDERR_FILENO, "\n");
            jl_fprint_backtrace(ios_safe_stderr);
        }
        ci = NULL;
#ifndef JL_NDEBUG
        abort();
#endif
    }
    ct->world_age = last_age;
    ct->reentrant_timing -= 0b10;
    ct->ptls->in_pure_callback = last_pure;
#ifdef _OS_WINDOWS_
    SetLastError(last_error);
#endif
    errno = last_errno;
    jl_fpctrl_restore(last_fpctrl);

    if (ci && !jl_is_code_instance(ci)) {
        ci = NULL;
    }

    // Record inference entrance backtrace if enabled
    if (ci) {
        JL_GC_PUSH1(&ci);
        jl_push_inference_entrance_backtraces((jl_value_t*)ci);
        JL_GC_POP();
    }

    // end the deferral region, now that the compiler state is consistent
    // again; keep `ci` rooted across the safepoint
    fargs[0] = (jl_value_t*)ci;
    JL_SIGATOMIC_END();
    JL_GC_POP();
#endif

    return ci;
}

// Attempt to run `Core.Compiler.code_typed` on the lambda "mi"
JL_DLLEXPORT jl_code_info_t *jl_gdbcodetyped1(jl_method_instance_t *mi, size_t world)
{
    jl_task_t *ct = jl_current_task;
    jl_code_info_t *ci = NULL;
    int last_errno = errno;
    uint64_t last_fpctrl = jl_fpctrl_enter_default();
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif
    int last_pure = ct->ptls->in_pure_callback;
    ct->ptls->in_pure_callback = 0;
    size_t last_age = ct->world_age;
    ct->world_age = jl_typeinf_world;
    jl_value_t **fargs;
    JL_GC_PUSHARGS(fargs, 4);
    jl_module_t *CC = (jl_module_t*)jl_get_global_value(jl_core_module, jl_symbol("Compiler"), ct->world_age);
    if (CC != NULL && jl_is_module(CC)) {
        JL_GC_PROMISE_ROOTED(CC);
        fargs[0] = jl_get_global_value(CC, jl_symbol("NativeInterpreter"), ct->world_age);
        fargs[1] = jl_box_ulong(world);
        fargs[1] = jl_apply(fargs, 2);
        fargs[0] = jl_get_global_value(CC, jl_symbol("typeinf_code"), ct->world_age);
        fargs[2] = (jl_value_t*)mi;
        fargs[3] = jl_true;
        ci = (jl_code_info_t*)jl_apply(fargs, 4);
    }
    ct->world_age = last_age;
    ct->ptls->in_pure_callback = last_pure;
#ifdef _OS_WINDOWS_
    SetLastError(last_error);
#endif
    errno = last_errno;
    jl_fpctrl_restore(last_fpctrl);
    if (ci && !jl_is_code_info(ci)) {
        ci = NULL;
    }
    JL_GC_POP();
    return ci;
}

JL_DLLEXPORT jl_value_t *jl_call_in_typeinf_world(jl_value_t **args, int nargs) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    ct->world_age = jl_typeinf_world;
    int last_pure = ct->ptls->in_pure_callback;
    ct->ptls->in_pure_callback = 0;
    uint64_t last_fpctrl = jl_fpctrl_enter_default();
    jl_value_t *ret = NULL;
    JL_TRY {
        ret = jl_apply(args, nargs);
    }
    JL_CATCH {
        jl_fpctrl_restore(last_fpctrl);
        ct->ptls->in_pure_callback = last_pure;
        jl_rethrow();
    }
    jl_fpctrl_restore(last_fpctrl);
    ct->ptls->in_pure_callback = last_pure;
    ct->world_age = last_age;
    return ret;
}

JL_DLLEXPORT void jl_ci_replace_nulldebuginfo(jl_code_instance_t *ci, jl_debuginfo_t *di)
{
    static jl_debuginfo_t *nulldebuginfo = NULL;
    if (nulldebuginfo == NULL) {
        nulldebuginfo = (jl_debuginfo_t*)jl_get_global(jl_core_module, jl_symbol("NullDebugInfo"));
        if (nulldebuginfo == NULL)
            return;
    }
    jl_debuginfo_t *debuginfo = jl_atomic_load_relaxed(&ci->debuginfo);
    if (di == NULL || debuginfo != nulldebuginfo || di == nulldebuginfo)
        return;
    jl_gc_wb(ci, (void*)&ci->debuginfo, di);
    jl_atomic_cmpswap_release(&ci->debuginfo, &debuginfo, di);
}

static jl_code_instance_t *lookup_method_uninferred(
        jl_method_instance_t *mi JL_PROPAGATES_ROOT, jl_value_t *owner, jl_value_t *rettype,
        size_t min_world, size_t max_world, jl_debuginfo_t *di, jl_svec_t *edges) JL_CANSAFEPOINT
{
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    for (; codeinst; codeinst = jl_atomic_load_relaxed(&codeinst->next)) {
        if (jl_atomic_load_relaxed(&codeinst->min_world) <= min_world &&
            jl_atomic_load_relaxed(&codeinst->max_world) >= max_world &&
            jl_egal(codeinst->owner, owner) &&
            jl_egal(codeinst->rettype, rettype)) {
            if (di == NULL)
                return codeinst;
            jl_debuginfo_t *debuginfo = jl_atomic_load_relaxed(&codeinst->debuginfo);
            if (di != debuginfo) {
                jl_gc_wb(codeinst, (void*)&codeinst->debuginfo, di);
                if (!(debuginfo == NULL && jl_atomic_cmpswap_relaxed(&codeinst->debuginfo, &debuginfo, di)))
                    if (!(debuginfo && jl_egal((jl_value_t*)debuginfo, (jl_value_t*)di)))
                        continue;
            }
            // n.b.: this is implied by the matching worlds for min_world, but not max_world == ~0 (which couldn't compute this)
            jl_svec_t *e = jl_atomic_load_relaxed(&codeinst->edges);
            if (e && jl_egal((jl_value_t*)e, (jl_value_t*)edges))
                return codeinst;
        }
    }
    return NULL;
}

JL_DLLEXPORT jl_code_instance_t *jl_get_method_uninferred(
        jl_method_instance_t *mi JL_PROPAGATES_ROOT, jl_value_t *rettype,
        size_t min_world, size_t max_world, jl_debuginfo_t *di, jl_svec_t *edges)
{
    jl_value_t *owner = jl_nothing; // TODO: owner should be arg
    jl_code_instance_t *codeinst = lookup_method_uninferred(mi, owner, rettype, min_world, max_world, di, edges);
    if (codeinst)
        return codeinst;
    codeinst = jl_new_codeinst(
        mi, owner, rettype, (jl_value_t*)jl_any_type, NULL, NULL,
        0, min_world, max_world, 0, NULL, di, edges);
    JL_GC_PUSH1(&codeinst);
    // Look again under the lock, so that racing threads share one CodeInstance
    jl_method_t *def = mi->def.method;
    if (jl_is_method(def))
        JL_LOCK(&def->writelock);
    jl_code_instance_t *existing = lookup_method_uninferred(mi, owner, rettype, min_world, max_world, di, edges);
    if (existing)
        codeinst = existing;
    else
        jl_mi_cache_insert(mi, codeinst);
    if (jl_is_method(def))
        JL_UNLOCK(&def->writelock);
    JL_GC_POP();
    return codeinst;
}

JL_DLLEXPORT int jl_mi_cache_has_ci(jl_method_instance_t *mi,
                                    jl_code_instance_t *ci)
{
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    while (codeinst) {
        if (codeinst == ci)
            return 1;
        codeinst = jl_atomic_load_relaxed(&codeinst->next);
    }
    return 0;
}

// return whether the ci has more restrictions than the other arguments (more edges and narrower worlds)
static int jl_codeinst_edges_sub(jl_code_instance_t *ci, size_t min_world2, size_t max_world2, jl_svec_t *edges2) JL_NOTSAFEPOINT
{
    size_t min_world = jl_atomic_load_relaxed(&ci->min_world);
    size_t max_world = jl_atomic_load_relaxed(&ci->max_world);
    jl_svec_t *edges = jl_atomic_load_relaxed(&ci->edges);
    // n.b.: edges matching is implied sufficiently by the matching worlds for min_world, but not max_world == ~0 (which couldn't compute that)
    return min_world >= min_world2 && max_world <= max_world2 && edges; // TODO: && jl_egal((jl_value_t*)edges, (jl_value_t*)edges2);
}

// return whether the codeinst can be substituted in place of ci for an invoke target in target_world
JL_DLLEXPORT int jl_is_ci_equiv(jl_code_instance_t *ci JL_PROPAGATES_ROOT, jl_code_instance_t *codeinst, size_t target_world) JL_NOTSAFEPOINT
{
    jl_value_t *def = ci->def;
    jl_value_t *owner = ci->owner;
    jl_value_t *rettype = ci->rettype;
    if ((!jl_atomic_load_relaxed(&codeinst->inferred)) == (!jl_atomic_load_relaxed(&ci->inferred)) &&
        jl_egal(codeinst->def, def) &&
        jl_egal(codeinst->owner, owner) &&
        jl_egal(codeinst->rettype, rettype)) {
        if (!target_world || jl_atomic_load_relaxed(&codeinst->invoke) != NULL) {
            size_t min_world = jl_atomic_load_relaxed(&ci->min_world);
            size_t max_world = jl_atomic_load_relaxed(&ci->max_world);
            size_t min_world2 = jl_atomic_load_relaxed(&codeinst->min_world);
            size_t max_world2 = jl_atomic_load_relaxed(&codeinst->max_world);
            if (target_world || (min_world2 == min_world && max_world2 == max_world)) {
                jl_svec_t *edges2 = jl_atomic_load_relaxed(&codeinst->edges);
                if (jl_codeinst_edges_sub(ci, min_world2, max_world2, edges2)) {
                    return 1;
                }
            }
        }
    }
    return 0;
}

// look for something with an egal ABI and properties that is already in the JIT for the target_world, or could be added to the JIT instead of ci to satisfy the same invoke edge with the same src.
JL_DLLEXPORT jl_code_instance_t *jl_get_ci_equiv(jl_code_instance_t *ci JL_PROPAGATES_ROOT, size_t target_world) JL_NOTSAFEPOINT
{
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    while (codeinst) {
        if (codeinst != ci && jl_is_ci_equiv(ci, codeinst, target_world))
            return codeinst;
        codeinst = jl_atomic_load_relaxed(&codeinst->next);
    }
    return ci;
}


JL_DLLEXPORT jl_code_instance_t *jl_new_codeinst(
        jl_method_instance_t *mi, jl_value_t *owner,
        jl_value_t *rettype, jl_value_t *exctype,
        jl_value_t *inferred_const, jl_value_t *inferred,
        int32_t const_flags, size_t min_world, size_t max_world,
        uint32_t effects, jl_value_t *analysis_results,
        jl_debuginfo_t *di, jl_svec_t *edges /*, int absolute_max*/)
{
    assert(min_world <= max_world && "attempting to set invalid world constraints");
    //assert((!jl_is_method(mi->def.value) || max_world != ~(size_t)0 || min_world <= 1 || edges == NULL || jl_svec_len(edges) != 0) && "missing edges");
    jl_task_t *ct = jl_current_task;
    jl_code_instance_t *codeinst = (jl_code_instance_t*)jl_gc_alloc(ct->ptls, sizeof(jl_code_instance_t),
            jl_code_instance_type);
    codeinst->def = (jl_value_t*)mi;
    codeinst->owner = owner;
    jl_atomic_store_relaxed(&codeinst->edges, edges);
    jl_atomic_store_relaxed(&codeinst->min_world, min_world);
    jl_atomic_store_relaxed(&codeinst->max_world, max_world);
    codeinst->rettype = rettype;
    codeinst->exctype = exctype;
    jl_atomic_store_release(&codeinst->inferred, inferred);
    if ((const_flags & 2) == 0)
        inferred_const = NULL;
    codeinst->rettype_const = inferred_const;
    jl_atomic_store_relaxed(&codeinst->debuginfo, (jl_value_t*)di == jl_nothing ? NULL : di);
    jl_atomic_store_relaxed(&codeinst->specptr.fptr, NULL);
    jl_atomic_store_relaxed(&codeinst->invoke, NULL);
    if ((const_flags & 1) != 0) {
        assert(const_flags & 2);
        jl_atomic_store_relaxed(&codeinst->invoke, jl_fptr_const_return);
    }
    codeinst->time_infer_total = 0;
    codeinst->time_infer_cache_saved = 0;
    codeinst->time_infer_self = 0;
    jl_atomic_store_relaxed(&codeinst->time_compile, 0);
    jl_atomic_store_relaxed(&codeinst->flags, 0);
    jl_atomic_store_relaxed(&codeinst->next, NULL);
    jl_atomic_store_relaxed(&codeinst->ipo_purity_bits, effects);
    codeinst->analysis_results = analysis_results;

    jl_jit_register_ci(codeinst);

    return codeinst;
}

JL_DLLEXPORT void jl_fill_codeinst(
        jl_code_instance_t *codeinst,
        jl_value_t *rettype, jl_value_t *exctype,
        jl_value_t *inferred_const,
        jl_value_t *inferred,
        int32_t const_flags, size_t min_world, size_t max_world,
        uint32_t effects, jl_value_t *analysis_results,
        double time_infer_total, double time_infer_cache_saved, double time_infer_self,
        jl_debuginfo_t *di, jl_svec_t *edges /* , int absolute_max*/)
{
    assert(min_world <= max_world && "attempting to set invalid world constraints");
    //assert((!jl_is_method(codeinst->def->def.value) || max_world != ~(size_t)0 || min_world <= 1 || jl_svec_len(edges) != 0) && "missing edges");
    jl_gc_write(codeinst, codeinst->rettype, jl_value_t, rettype);
    jl_gc_write(codeinst, codeinst->exctype, jl_value_t, exctype);
    if ((const_flags & 2) != 0) {
        jl_gc_write(codeinst, codeinst->rettype_const, jl_value_t, inferred_const);
    }
    jl_gc_write(codeinst, codeinst->analysis_results, jl_value_t, analysis_results);
    codeinst->time_infer_total = julia_double_to_half(time_infer_total);
    codeinst->time_infer_cache_saved = julia_double_to_half(time_infer_cache_saved);
    codeinst->time_infer_self = julia_double_to_half(time_infer_self);
    jl_atomic_store_relaxed(&codeinst->ipo_purity_bits, effects);
    jl_gc_write_atomic(codeinst, codeinst->debuginfo, jl_debuginfo_t, di, relaxed);
    jl_gc_write_atomic(codeinst, codeinst->edges, jl_svec_t, edges, relaxed);
    if ((const_flags & 1) != 0) {
        // TODO: may want to follow ordering restrictions here (see jitlayers.cpp)
        assert(const_flags & 2);
        jl_atomic_store_release(&codeinst->invoke, jl_fptr_const_return);
    }
    assert(jl_atomic_load_relaxed(&codeinst->min_world) == 1);
    assert(jl_atomic_load_relaxed(&codeinst->max_world) == 0);
    jl_gc_write_atomic(codeinst, codeinst->inferred, jl_value_t, inferred, relaxed);
    jl_atomic_store_release(&codeinst->min_world, min_world);
    jl_atomic_store_release(&codeinst->max_world, max_world);
}

JL_DLLEXPORT jl_code_instance_t *jl_new_codeinst_uninit(jl_method_instance_t *mi, jl_value_t *owner)
{
    jl_code_instance_t *codeinst = jl_new_codeinst(mi, owner, NULL, NULL, NULL, NULL, 0, 0, 0, 0, NULL, NULL, NULL);
    jl_atomic_store_relaxed(&codeinst->min_world, 1); // sentinel: temporarily invalid so jl_fill_codeinst can assert correct initial state
    return codeinst;
}

JL_DLLEXPORT void jl_mi_cache_insert(jl_method_instance_t *mi,
                                     jl_code_instance_t *ci JL_MAYBE_UNROOTED)
{
    JL_GC_PUSH1(&ci);
    if (jl_is_method(mi->def.method))
        JL_LOCK(&mi->def.method->writelock);
    // Set native_cache_valid bit when inserting into cache
    jl_atomic_fetch_or_relaxed(&ci->flags, JL_CI_FLAGS_NATIVE_CACHE_VALID);
    // find the preferred location for insertion of ci now:
    //   - invoke+inferred group
    //   - inferred group
    //   - others group
    //   - unmoved
    //   - after existing entries with same applicable range
    jl_value_t *parent = (jl_value_t*)mi;
    _Atomic(jl_code_instance_t*) *slot = &mi->cache;
    jl_code_instance_t *oldci = jl_atomic_load_relaxed(slot);
    int hasinferred = jl_atomic_load_relaxed(&ci->inferred) != NULL;
    int hasinvoke = hasinferred && jl_atomic_load_relaxed(&ci->invoke) != NULL;
    size_t max_world = jl_atomic_load_relaxed(&ci->max_world);
    jl_code_instance_t *next = jl_atomic_load_relaxed(&ci->next);
    while (oldci) {
        if (oldci == ci)
            break;
        int old_hasinferred = jl_atomic_load_relaxed(&oldci->inferred) != NULL;
        int old_hasinvoke = old_hasinferred && jl_atomic_load_relaxed(&oldci->invoke) != NULL;
        size_t old_max_world = jl_atomic_load_relaxed(&oldci->max_world);
        if (hasinvoke && !old_hasinvoke)
            break;
        if (hasinferred && !old_hasinferred)
            break;
        if (next == NULL && old_max_world < max_world)
            break;
        parent = (jl_value_t*)oldci;
        slot = &oldci->next;
        oldci = jl_atomic_load_relaxed(slot);
    }
    if (oldci != ci) {
        jl_gc_write_atomic(ci, ci->next, jl_code_instance_t, oldci, relaxed);
        jl_gc_write_atomic(parent, *slot, jl_code_instance_t, ci, release);
        if (oldci != NULL) {
            // list is now potentially circular, need to go find old pointer to ci starting from oldci and insert next there
            do {
                parent = (jl_value_t*)oldci;
                slot = &oldci->next;
                oldci = jl_atomic_load_relaxed(slot);
            } while (oldci && oldci != ci);
            if (oldci) {
                jl_gc_write_atomic(parent, *slot, jl_code_instance_t, next, release);
            }
        }
    }
    if (jl_is_method(mi->def.method))
        JL_UNLOCK(&mi->def.method->writelock);
    JL_GC_POP();
    return;
}

JL_DLLEXPORT int jl_mi_try_insert(jl_method_instance_t *mi,
                                   jl_code_instance_t *expected_ci,
                                   jl_code_instance_t *ci JL_MAYBE_UNROOTED)
{
    JL_GC_PUSH1(&ci);
    if (jl_is_method(mi->def.method))
        JL_LOCK(&mi->def.method->writelock);
    jl_code_instance_t *oldci = jl_atomic_load_relaxed(&mi->cache);
    int ret = 0;
    if (oldci == expected_ci) {
        jl_gc_write_atomic(ci, ci->next, jl_code_instance_t, oldci, relaxed);
        jl_gc_write_atomic(mi, mi->cache, jl_code_instance_t, ci, release);
        ret = 1;
    }
    if (jl_is_method(mi->def.method))
        JL_UNLOCK(&mi->def.method->writelock);
    JL_GC_POP();
    return ret;
}

enum top_typename_facts {
    EXACTLY_ANY = 1 << 0,
    HAVE_TYPE = 1 << 1,
    EXACTLY_TYPE = 1 << 2,
    HAVE_FUNCTION = 1 << 3,
    EXACTLY_FUNCTION = 1 << 4,
    HAVE_KWCALL = 1 << 5,
    EXACTLY_KWCALL = 1 << 6,
    SHORT_TUPLE = 1 << 7,
    // The argument is a kind (DataType, UnionAll, ...), which can meet a Type{T} slot of any family
    HAVE_KIND = 1 << 8,
};

static void foreach_top_nth_typename(void (*f)(jl_typename_t*, int, void*) JL_CANSAFEPOINT, jl_value_t *a JL_PROPAGATES_ROOT, int n, unsigned *facts, void *env) JL_CANSAFEPOINT
{
    arraylist_t workqueue;
    arraylist_new(&workqueue, 0);

    // Push initial work item as jl_value_t* then int (cast to void*)
    arraylist_push_inline(&workqueue, a);
    arraylist_push_inline(&workqueue, (void*)(uintptr_t)n);

    while (workqueue.len > 0) {
        // Pop int n then jl_value_t* a (reverse order)
        int current_n = (int)(uintptr_t)arraylist_pop_inline(&workqueue);
        jl_value_t *current_a = (jl_value_t*)arraylist_pop_inline(&workqueue);
        JL_GC_PROMISE_ROOTED(current_a);

        if (jl_is_some_Type(current_a)) {
            *facts |= HAVE_TYPE;
            if (jl_is_typeofbottom_param(current_a)) {
                // Type{Union{}} is a subtype of Type{<:T} for every T, so key it under
                // Type itself rather than descending into Union{}, which has no typename
                *facts |= EXACTLY_TYPE;
            }
            else {
                arraylist_push_inline(&workqueue, jl_some_Type_T(current_a));
                arraylist_push_inline(&workqueue, (void*)(uintptr_t)-1);
            }
        }
        else if (jl_is_datatype(current_a)) {
            if (current_n <= 0) {
                jl_datatype_t *dt = ((jl_datatype_t*)current_a);
                if (dt == jl_function_type) {
                    if (current_n == -1) // key Type{>:Function} as Type instead of Function
                        *facts |= EXACTLY_TYPE; // HAVE_TYPE is already set
                    else
                        *facts |= HAVE_FUNCTION | EXACTLY_FUNCTION;
                }
                else if (dt == jl_any_type) {
                    if (current_n == -1) // key Type{>:Any} and kinds as Type instead of Any
                        *facts |= EXACTLY_TYPE; // HAVE_TYPE is already set
                    else
                        *facts |= EXACTLY_ANY;
                }
                else if (dt == jl_kwcall_type) {
                    if (current_n == -1) // key Type{>:typeof(kwcall)} as exactly kwcall
                        *facts |= EXACTLY_KWCALL;
                    else
                        *facts |= HAVE_KWCALL;
                }
                else {
                    while (1) {
                        jl_datatype_t *super = jl_typename_super(dt->name);
                        if (super == jl_function_type) {
                            *facts |= HAVE_FUNCTION;
                            break;
                        }
                        if (super == NULL || super == jl_any_type || jl_typename_super(super->name) == dt)
                            break;
                        dt = super;
                    }
                    if (current_n == 0 && dt == jl_anytype_type)
                        *facts |= HAVE_KIND;
                    f(dt->name, 1, env);
                }
            }
            else if (jl_is_tuple_type(current_a)) {
                size_t np = jl_nparams(current_a);
                jl_value_t *last = np > 0 ? jl_tparam(current_a, np - 1) : NULL;
                if (last != NULL && jl_is_vararg(last) && np <= (size_t)current_n) {
                    // The nth argument, if there is one, comes from the trailing Vararg
                    arraylist_push_inline(&workqueue, jl_unwrap_vararg(last));
                    arraylist_push_inline(&workqueue, (void*)(uintptr_t)0);
                    *facts |= SHORT_TUPLE;
                }
                else if (np >= (size_t)current_n) {
                    arraylist_push_inline(&workqueue, jl_tparam(current_a, current_n - 1));
                    arraylist_push_inline(&workqueue, (void*)(uintptr_t)0);
                }
                else
                    *facts |= SHORT_TUPLE;
            }
        }
        else if (jl_is_typevar(current_a)) {
            arraylist_push_inline(&workqueue, ((jl_tvar_t*)current_a)->ub);
            arraylist_push_inline(&workqueue, (void*)(uintptr_t)current_n);
        }
        else if (jl_is_unionall(current_a)) {
            arraylist_push_inline(&workqueue, ((jl_unionall_t*)current_a)->body);
            arraylist_push_inline(&workqueue, (void*)(uintptr_t)current_n);
        }
        else if (jl_is_uniontype(current_a)) {
            jl_uniontype_t *u = (jl_uniontype_t*)current_a;
            // Add both union branches to workqueue (push a second to visit first)
            arraylist_push_inline(&workqueue, u->b);
            arraylist_push_inline(&workqueue, (void*)(uintptr_t)current_n);
            arraylist_push_inline(&workqueue, u->a);
            arraylist_push_inline(&workqueue, (void*)(uintptr_t)current_n);
        }
    }

    arraylist_free(&workqueue);
}

// Inspect type `argtypes` for all backedge keys that might be relevant to it, splitting it
// up on some commonly observed patterns to make a better distribution.
// (It could do some of that balancing automatically, but for now just hard-codes kwcall.)
// Along the way, record some facts about what was encountered, so that those additional
// calls can be added later if needed for completeness.
// The `int explct` argument instructs the caller if the callback is due to an exactly
// encountered type or if it rather encountered a subtype.
// This is not capable of walking to all top-typenames for an explicitly encountered
// Function or Any, so the caller has a fallback that can scan the entire table in that case.
// We do not de-duplicate calls when encountering a Union.
static int jl_foreach_top_typename_for(void (*f)(jl_typename_t*, int, void*) JL_CANSAFEPOINT, jl_value_t *argtypes JL_PROPAGATES_ROOT, int all_subtypes, void *env) JL_CANSAFEPOINT
{
    unsigned facts = 0;
    foreach_top_nth_typename(f, argtypes, 1, &facts, env);
    if (facts & HAVE_KWCALL) {
        // split kwcall on the 3rd argument instead, using the same logic
        unsigned kwfacts = 0;
        foreach_top_nth_typename(f, argtypes, 3, &kwfacts, env);
        // copy kwfacts to original facts
        if (kwfacts & SHORT_TUPLE)
            kwfacts |= (all_subtypes ? EXACTLY_ANY : EXACTLY_KWCALL);
        facts |= kwfacts;
    }
    if (all_subtypes && (facts & (EXACTLY_FUNCTION | EXACTLY_TYPE | EXACTLY_ANY | HAVE_KIND)))
        // flag that we have an explicit match that is necessitating a full table scan
        return 0;
    // or inform caller of only which supertypes are applicable
    if (facts & HAVE_FUNCTION)
        f(jl_function_type->name, facts & EXACTLY_FUNCTION ? 1 : 0, env);
    if (facts & HAVE_TYPE) {
        f(jl_type_typename, facts & EXACTLY_TYPE ? 1 : 0, env);
        // kinds are keyed under their common supertype, and a Type{T} slot meets them
        f(jl_anytype_type->name, 0, env);
    }
    if (facts & (HAVE_KWCALL | EXACTLY_KWCALL))
        f(jl_kwcall_type->name, facts & EXACTLY_KWCALL ? 1 : 0, env);
    f(jl_any_type->name, facts & EXACTLY_ANY ? 1 : 0, env);
    return 1;
}


int jl_foreach_reachable_mtable(int (*visit)(jl_methtable_t *mt, void *env), jl_array_t *mod_array, void *env)
{
    if (!visit(jl_method_table, env))
        return 0;

    if (!mod_array)
        return 1;

    arraylist_t workqueue;
    arraylist_new(&workqueue, 0);

    // Add initial toplevel modules to workqueue
    for (size_t i = 0; i < jl_array_nrows(mod_array); i++) {
        jl_module_t *m = (jl_module_t*)jl_array_ptr_ref(mod_array, i);
        assert(jl_is_module(m));
        if (m->parent == m) // some toplevel modules (really just Base) aren't actually
            arraylist_push(&workqueue, m);
    }

    int result = 1;

    while (workqueue.len > 0) {
        jl_module_t *current_m = (jl_module_t*)arraylist_pop(&workqueue);
        JL_GC_PROMISE_ROOTED(current_m);

        jl_svec_t *table = jl_atomic_load_relaxed(&current_m->bindings);
        for (size_t i = 0; i < jl_svec_len(table); i++) {
            jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
            if ((void*)b == jl_nothing)
                break;
            jl_sym_t *name = b->globalref->name;
            jl_value_t *v = jl_get_latest_binding_value_if_const(b);
            if (v) {
                if (jl_is_module(v)) {
                    jl_module_t *child = (jl_module_t*)v;
                    if (child != current_m && child->parent == current_m && child->name == name) {
                        // this is the original/primary binding for the submodule
                        arraylist_push(&workqueue, child);
                    }
                }
                else if (jl_is_mtable(v)) {
                    jl_methtable_t *mt = (jl_methtable_t*)v;
                    if (mt && mt != jl_method_table && mt->module == current_m && mt->name == name) {
                        if (!visit(mt, env)) {
                            result = 0;
                            goto cleanup;
                        }
                    }
                }
            }
            table = jl_atomic_load_relaxed(&current_m->bindings);
        }
    }

cleanup:
    arraylist_free(&workqueue);
    return result;
}

jl_value_t *jl_typeinf_func JL_GLOBALLY_ROOTED = NULL;
JL_DLLEXPORT size_t jl_typeinf_world = 1;

// Force Compiler (and staticdata serialization) not to throw away Julia IR,
// even when it is not needed for inlining, etc. - intended for debugging only
static _Atomic(int8_t) jl_type_infer_preserve_ir = 0;

JL_DLLEXPORT int8_t jl_get_type_infer_preserve_ir(void)
{
    return jl_atomic_load_relaxed(&jl_type_infer_preserve_ir);
}

JL_DLLEXPORT void jl_set_type_infer_preserve_ir(int8_t v)
{
    jl_atomic_store_relaxed(&jl_type_infer_preserve_ir, v);
}

static int invalidate_all_entries(jl_typemap_entry_t *entry, void *env)
{
    jl_atomic_store_relaxed(&entry->max_world, 0);
    return 1;
}

static void drop_all_methcache(jl_methcache_t *mc) JL_CANSAFEPOINT
{
    JL_LOCK(&mc->writelock);
    jl_typemap_visitor(jl_atomic_load_relaxed(&mc->cache), invalidate_all_entries, NULL);
    jl_gc_write_atomic(mc, mc->cache, jl_value_t, jl_nothing, relaxed);
    JL_UNLOCK(&mc->writelock);
}

static void end_uninferred(jl_method_instance_t *mi, size_t max_world) JL_NOTSAFEPOINT
{
    jl_code_instance_t *ci = jl_atomic_load_relaxed(&mi->cache);
    for (; ci; ci = jl_atomic_load_relaxed(&ci->next)) {
        if (jl_atomic_load_relaxed(&ci->max_world) == ~(size_t)0)
            jl_atomic_store_relaxed(&ci->max_world, max_world);
    }
}

static int end_uninferred_method(jl_typemap_entry_t *entry, void *closure) JL_CANSAFEPOINT
{
    jl_method_t *m = entry->func.method;
    size_t max_world = *(size_t*)closure;
    if (m->source == NULL)
        return 1; // builtin
    jl_method_instance_t *unspec = jl_atomic_load_relaxed(&m->unspecialized);
    if (unspec)
        end_uninferred(unspec, max_world);
    jl_value_t *specs = jl_atomic_load_relaxed(&m->specializations);
    if (!jl_is_svec(specs)) {
        end_uninferred((jl_method_instance_t*)specs, max_world);
        return 1;
    }
    for (size_t i = 0; i < jl_svec_len(specs); i++) {
        jl_value_t *mi = jl_svecref(specs, i);
        if (mi != jl_nothing)
            end_uninferred((jl_method_instance_t*)mi, max_world);
    }
    return 1;
}

// the world that the compiler is being bootstrapped in, or 0 (only set while single-threaded)
static size_t bootstrap_world = 0;

// Start bootstrapping the compiler in the current world. Code compiled before this could not
// resolve globals, so compile it again on its next use.
JL_DLLEXPORT void jl_start_bootstrap(void) JL_CANSAFEPOINT
{
    if (jl_typeinf_func != NULL)
        return; // replacing the compiler of a running session
    size_t world = jl_get_tls_world_age();
    size_t max_world = world - 1;
    jl_typemap_visitor(jl_atomic_load_relaxed(&jl_method_table->defs), end_uninferred_method, &max_world);
    drop_all_methcache(jl_method_table->cache);
    bootstrap_world = world;
}

JL_DLLEXPORT void jl_set_typeinf_func(jl_value_t *f) JL_CANSAFEPOINT
{
    if (jl_typeinf_func == NULL) {
        bootstrap_world = 0;
        // drop the major caches, so that their structure can now be inferred
        drop_all_methcache(jl_method_table->cache);
    }
    jl_typeinf_func = (jl_value_t*)f;
    jl_typeinf_world = jl_get_tls_world_age();
}

static int very_general_type(jl_value_t *t) JL_CANSAFEPOINT
{
    return (t == (jl_value_t*)jl_any_type || jl_types_equal(t, (jl_value_t*)jl_type_type));
}

// The type value that a signature slot holds an argument to be: exactly, for
// `TypeEgal{A}`, or up to `==`, for `Type{A}`. `Union{}` has two `==` spellings, the
// dispatch key `typeof(Union{})` and `Type{Union{}}`, which share its rules. Both are
// kept: specializations are deduplicated by `==`, so either may be a `specTypes`.
static jl_value_t *slot_type_value(jl_value_t *elt JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    if (elt == (jl_value_t*)jl_typeofbottom_type)
        return jl_bottom_type;
    if (jl_is_some_Type(elt))
        return jl_some_Type_T(elt);
    return NULL;
}

// Whether `elt` is a nested `Type{Type{...}}` (either spelling of `Union{}` included) that
// is too deep to specialize on: in a slot with free typevars, which can match one level,
// only a `Type{Type{Type{...}}}` is
static int is_nested_Type(jl_value_t *elt, int decl_closed) JL_NOTSAFEPOINT
{
    jl_value_t *tval = slot_type_value(elt);
    tval = tval ? slot_type_value(tval) : NULL;
    return tval && (decl_closed || slot_type_value(tval));
}

// What a nested `Type{Type{...}}` argument is widened to, when it is not specialized on:
// the slot's declared type `type_i` restricted to `Type`, or `Type` if that is a kind so
// that it lands in the cache ordered as a Type rather than a kind for more efficient lookup
static jl_value_t *nested_type_widening(jl_value_t *type_i) JL_CANSAFEPOINT
{
    jl_value_t *di = jl_type_intersection(type_i, (jl_value_t*)jl_type_type);
    assert(di != (jl_value_t*)jl_bottom_type);
    return jl_is_kind(di) ? (jl_value_t*)jl_type_type : di;
}

// Whether `elt` is the `nested_type_widening` (other than `Type`) of a slot of declared
// type `type_i` that some argument `is_nested_Type` can reach. This is a property of the
// slot, not of the shape of `elt`, which may be `Type{T} where T<:Type` or a `Union`.
static int is_nested_type_widening(jl_value_t *elt, jl_value_t *type_i, int decl_closed) JL_CANSAFEPOINT
{
    jl_value_t *di = NULL, *nested = NULL;
    JL_GC_PUSH2(&di, &nested);
    di = jl_type_intersection(type_i, (jl_value_t*)jl_type_type);
    int iswidening = !jl_is_kind(di) && jl_types_equal(di, elt);
    if (iswidening) {
        // `Type{Type{T}} where T`, or `Type{Type{Type{T}}} where T` in a slot with free typevars
        jl_unionall_t *typeT = (jl_unionall_t*)jl_type_type;
        nested = jl_apply_type1((jl_value_t*)jl_type_type, typeT->body);
        if (!decl_closed)
            nested = jl_apply_type1((jl_value_t*)jl_type_type, nested);
        nested = jl_type_unionall(typeT->var, nested);
        iswidening = !jl_has_empty_intersection(di, nested);
    }
    JL_GC_POP();
    return iswidening;
}

// The rules of a compilation signature for one slot, in order: the first rule that applies
// to an element `elt` decides it. The result is what jl_compilation_sig puts in the slot
// in place of `elt` (NULL keeps `elt`). Only when `compileable` is given, it is also set to
// whether jl_isa_compileable_sig accepts `elt`: where its rule puts `elt` itself, for an
// argument that can reach the rule. Lines marked "check:" decide only that.
// The slot is the `i`th of `definition`, declared as `decl_i` (`type_i` rewrapped in the
// static parameters it uses); `vararg_elt` is whether `elt` was unwrapped from a `Vararg`.
static jl_value_t *compile_slot(jl_method_t *definition, size_t i, jl_value_t *decl_i, jl_value_t *type_i,
                                jl_value_t *elt, int vararg_elt, int *compileable) JL_CANSAFEPOINT
{
    // facts about the slot, and about how the method uses the argument in it
    size_t nargs = definition->nargs;
    size_t i_arg = (i < nargs - 1 ? i : nargs - 1);
    int closed = !jl_has_free_typevars(decl_i);
    int vatail = i >= nargs && definition->isva; // past the first slot of the declared vararg
    int nospecialize = i_arg > 0 && i_arg <= sizeof(definition->nospecialize) * 8 &&
                       (definition->nospecialize & (1 << (i_arg - 1)));
    // `called` records only the first 8 arguments (see jl_method_set_source), and not
    // the function itself, so neither `called` nor `uncalled` is known for the others
    int called_known = i_arg > 0 && i_arg <= 8;
    int called = called_known && (definition->called & (1 << (i_arg - 1)));
    int uncalled = called_known && !(definition->called & (1 << (i_arg - 1)));
    jl_value_t *Type = (jl_value_t*)jl_type_type, *Function = (jl_value_t*)jl_function_type;
    jl_value_t *tval = slot_type_value(elt);

    // a slot declared as a kind: that kind, since the match was against the kind (not a
    // `Type`). Either spelling of `Union{}` is its kind.
    if (jl_is_kind(type_i)) {
        if (compileable)
            *compileable = tval ? tval == jl_bottom_type && jl_subtype((jl_value_t*)jl_typeofbottom_type, type_i)
                                : jl_is_kind(elt) && jl_subtype(elt, type_i);
        return type_i;
    }

    // a type value in a closed slot that admits it only through its kind (such as
    // `::Union{DataType,Int}`): the kind, which is simpler to cache than the type, for an
    // exact type value (one with a single kind)
    int kind_only = tval && closed && jl_subtype(jl_typeof(tval), type_i) && !jl_subtype(Type, type_i);
    if (kind_only && (jl_is_typeegal(elt) || tval == jl_bottom_type)) {
        if (compileable)
            *compileable = tval == jl_bottom_type;
        return jl_typeof(tval);
    }

    // check: the equality key `Type{A}` there also admits `==`-equal values of other kinds,
    // such as `Union{Tuple{Int},Tuple{String}}` for `Tuple{Union{Int,String}}`, so it is
    // not compileable
    if (compileable && kind_only) {
        *compileable = 0;
        return NULL;
    }

    // a kind (not from a dispatch tuple): kept where the slot admits it only as a kind,
    // with guard entries for the `Type`s, else widened like `Type`
    if (!tval && jl_is_kind(elt)) {
        int kept = jl_subtype(elt, type_i) && !jl_subtype(Type, type_i);
        if (compileable)
            *compileable = kept;
        if (kept)
            return NULL;
        return nospecialize && closed && !jl_is_kind(decl_i) ? decl_i : Type;
    }

    // a `@nospecialize` argument in a closed slot that is not a kind: the declared type
    // (n.b. it is possible that !(elt <: decl_i), if `elt` was something unusual from
    // intersection, so this may narrow it slightly, still compatibly with the declaration)
    if (nospecialize && closed && !jl_is_kind(decl_i)) {
        if (compileable)
            *compileable = jl_egal(elt, decl_i);
        return decl_i != elt ? decl_i : NULL;
    }

    // check: the equality key `Type{A}` admits all `==`-equal argument values, so it is
    // compileable only where no static parameter can tell them apart (the dispatch key is
    // the egality key `TypeEgal{A}`). `Type{Union{}}` is the other spelling of the
    // dispatch key `typeof(Union{})`.
    if (compileable && jl_is_typeeq(elt) && tval != jl_bottom_type && !closed && !vararg_elt) {
        *compileable = 0;
        return NULL;
    }

    // `Type` itself, in either spelling (specializations are deduplicated by
    // type-equality): kept. Check: it is the widening of an uncalled type value in a
    // general slot, or of a nested `Type{Type{...}}` in a slot that admits every type.
    if (jl_types_equal(elt, Type)) {
        if (compileable)
            *compileable = jl_subtype(Type, type_i) || vatail;
        return NULL;
    }

    // a non-`DataType` subset of `Type` (not from a dispatch tuple): kept if it is the
    // widening of a nested `Type{Type{...}}` (below), else widened to `Type`
    if (!tval && !jl_is_datatype(elt) && jl_subtype(elt, Type)) {
        int widening = !vatail && !(jl_is_typeeq(decl_i) && closed) &&
                       is_nested_type_widening(elt, type_i, closed);
        if (compileable)
            *compileable = widening;
        return widening ? NULL : Type;
    }

    if (tval) {
        /*
          Here's a fairly simple heuristic: if this argument slot's
          declared type is general (Type or Any),
          then don't specialize for every Type that got passed.

          Since every type x has its own type Type{x}, this would be
          excessive specialization for an Any slot.

          This may require guard entries due to other potential matches.
          In particular, TypeConstructors are problematic because they can
          be alternate representations of any type. Extensionally, TC == TC.body,
          but typeof(TC) != typeof(TC.body). This creates an ambiguity:
          Type{TC} is type-equal to Type{TC.body}, yet a slot
          x::TypeConstructor matches the first but not the second, while
          also matching all other TypeConstructors. This means neither
          Type{TC} nor TypeConstructor is more specific.

          But don't apply this heuristic if the argument is called (issue #36783).
        */
        if (closed && very_general_type(type_i) && !called) {
            if (compileable)
                *compileable = 0;
            return Type;
        }
        // the slot is declared as a concrete `Type{X}`, so only one type matches it, and
        // the dispatch key `TypeEgal{A}` is kept
        if (jl_is_typeeq(decl_i) && closed) {
            if (compileable)
                *compileable = 1;
            return NULL;
        }
        /*
          actual argument was Type{...}, we computed its type as
          Type{Type{...}}. we like to avoid unbounded nesting here, so
          compile (and hopefully cache) the signature as Type{T},
          unless something more specific like Type{Type{Int32}} was
          actually declared. this can be determined using a type
          intersection.
        */
        if (is_nested_Type(elt, closed)) {
            if (compileable) {
                *compileable = !vatail && is_nested_type_widening(elt, type_i, closed);
                return NULL; // avoid computing the widening
            }
            return vatail ? Type : nested_type_widening(type_i);
        }
        if (compileable)
            *compileable = 1;
        return NULL;
    }

    // a subtype of `Function` that is not called, in a closed slot that admits every
    // `Function` (Function, Callable, Any, or a Union{Function, T}): `Function`
    if (uncalled && closed && jl_subtype(elt, Function) && jl_subtype(Function, type_i)) {
        if (compileable)
            *compileable = elt == Function;
        return Function;
    }

    // otherwise kept. Check: from a dispatch tuple, so it is concrete.
    if (compileable)
        *compileable = jl_is_concrete_type(elt);
    return NULL;
}

jl_value_t *jl_nth_slot_type(jl_value_t *sig, size_t i) JL_NOTSAFEPOINT
{
    sig = jl_unwrap_unionall(sig);
    size_t len = jl_nparams(sig);
    if (i < len-1)
        return jl_tparam(sig, i);
    jl_value_t *p = jl_tparam(sig, len-1);
    if (jl_is_vararg(p))
        p = jl_unwrap_vararg(p);
    return p;
}

// if concrete_match returns false, the sig may specify `Type{T::DataType}`, while the `tt` contained DataType
// in this case, subtyping is wrong, and this may not actually match at runtime
// since it may instead match any kind of `Type{T::Type}`
//static int concrete_match(jl_tupletype_t *tt, jl_value_t *sig)
//{
//    size_t i, np;
//    for (i = 0, np = jl_nparams(tt); i < np; i++) {
//        jl_value_t *elt = jl_tparam(tt, i);
//        jl_value_t *decl_i = jl_nth_slot_type((jl_value_t*)sig, i);
//        if (jl_is_kind(elt)) {
//            // check whether this match may be exact at runtime
//            if (!jl_subtype(elt, decl_i))
//                return 0;
//        }
//    }
//    return 1;
//}

static jl_value_t *inst_varargp_in_env(jl_value_t *decl, jl_svec_t *sparams) JL_CANSAFEPOINT
{
    jl_value_t *unw = jl_unwrap_unionall(decl);
    jl_value_t *vm = jl_tparam(unw, jl_nparams(unw) - 1);
    assert(jl_is_vararg(vm));
    int nsp = jl_svec_len(sparams);
    if (nsp > 0 && jl_has_free_typevars(vm)) {
        jl_value_t *Nroot = NULL;
        JL_GC_PUSH2(&vm, &Nroot);
        assert(jl_subtype_env_size(decl) == nsp);
        vm = jl_instantiate_type_in_env(vm, (jl_unionall_t*)decl, jl_svec_data(sparams));
        assert(jl_is_vararg(vm));
        // rewrap_unionall(lastdeclt, sparams) if any sparams isa TypeVar
        // for example, `Tuple{Vararg{Union{Nothing,Int,Val{T}}}} where T`
        // and the user called it with `Tuple{Vararg{Union{Nothing,Int},N}}`, then T is unbound
        jl_value_t **sp = jl_svec_data(sparams);
        while (jl_is_unionall(decl)) {
            jl_tvar_t *v = NULL;
            if (jl_is_svec(*sp))
                v = (jl_tvar_t*)jl_svecref(*sp, 0);
            if (v && jl_is_typevar(v)) {
                // must unwrap and re-wrap Vararg object explicitly here since jl_type_unionall handles it differently
                jl_value_t *T = ((jl_vararg_t*)vm)->T;
                Nroot = ((jl_vararg_t*)vm)->N;
                int T_has_tv = T && jl_has_typevar(T, v);
                // n.b. JL_VARARG_UNBOUND check means this should be false
                int N_has_tv = Nroot && jl_has_typevar(Nroot, v);
                assert(!N_has_tv || Nroot == (jl_value_t*)v);
                vm = T_has_tv ? jl_type_unionall(v, T) : T;
                if (N_has_tv)
                    Nroot = NULL;
                vm = (jl_value_t*)jl_wrap_vararg(vm, Nroot, 1, 0); // this cannot throw for these inputs
                Nroot = NULL;
            }
            sp++;
            decl = ((jl_unionall_t*)decl)->body;
            nsp--;
        }
        assert(nsp == 0);
        JL_GC_POP();
    }
    return vm;
}

static jl_value_t *ml_matches(jl_methtable_t *mt, jl_methcache_t *mc,
                              jl_tupletype_t *type, int lim, int include_ambiguous,
                              int intersections, size_t world, int cache_result_recursion,
                              size_t *min_valid, size_t *max_valid, int *ambig) JL_CANSAFEPOINT;

// get the compilation signature specialization for this method
static void jl_compilation_sig(
    jl_tupletype_t *const tt, // the original tupletype of the call (or DataType from precompile)
    jl_svec_t *sparams,
    jl_method_t *definition,
    intptr_t max_varargs,
    // output:
    jl_svec_t **const newparams JL_REQUIRE_ROOTED_SLOT) JL_CANSAFEPOINT
{
    assert(jl_is_tuple_type(tt));
    jl_value_t *decl = definition->sig;
    size_t nargs = definition->nargs; // == jl_nparams(jl_unwrap_unionall(decl));
    size_t nspec = max_varargs + nargs;

    if (definition->generator) {
        // staged functions aren't optimized
        // so assume the caller was intelligent about calling us
        return;
    }

    if (jl_is_builtinfunc(definition)) {
        assert(jl_is_datatype(decl));
        *newparams = ((jl_datatype_t*)decl)->parameters; // handle builtin methods
        return;
    }

    // some early sanity checks
    size_t i, np = jl_nparams(tt);
    switch (jl_va_tuple_kind((jl_datatype_t*)decl)) {
    case JL_VARARG_NONE:
        if (jl_is_va_tuple(tt))
            // odd
            return;
        if (np != nargs)
            // there are not enough input parameters to make this into a compilation sig
            return;
        break;
    case JL_VARARG_INT:
    case JL_VARARG_BOUND:
        if (jl_is_va_tuple(tt))
            // the length needed is not known, but required for compilation
            return;
        if (np < nargs - 1)
            // there are not enough input parameters to make this into a compilation sig
            return;
        break;
    case JL_VARARG_UNBOUND:
        if (np < nspec && jl_is_va_tuple(tt))
            // there are insufficient given parameters for jl_isa_compileable_sig now to like this type
            // (there were probably fewer methods defined when we first selected this signature, or
            //  the max varargs limit was not reached indicating the type is already fully-specialized)
            return;
        break;
    }

    jl_value_t *type_i = NULL, *target = NULL;
    JL_GC_PUSH2(&type_i, &target);
    for (i = 0; i < np; i++) {
        jl_value_t *elt = jl_tparam(tt, i);
        if (jl_is_vararg(elt))
            elt = jl_unwrap_vararg(elt);
        jl_value_t *decl_i = jl_nth_slot_type(decl, i);
        type_i = jl_rewrap_unionall(decl_i, decl);
        target = compile_slot(definition, i, decl_i, type_i, elt, 0, NULL);
        if (target) {
            if (!*newparams) *newparams = jl_svec_copy(tt->parameters);
            jl_svecset(*newparams, i, target);
        }
    }

    // for varargs methods, only specialize up to max_args.
    // in general, here we want to find the biggest type that's not a
    // supertype of any other method signatures. so far we are conservative
    // and the types we find should be bigger.
    if (np >= nspec && jl_va_tuple_kind((jl_datatype_t*)decl) == JL_VARARG_UNBOUND) {
        if (!*newparams) *newparams = tt->parameters;
        if (max_varargs > 0 && nspec >= 2) {
            type_i = jl_svecref(*newparams, nspec - 2);
        }
        else {
            // If max varargs is zero, always specialize to (Any...) since
            // there is no preceding parameter to use for `type_i`
            type_i = jl_bottom_type;
        }
        // if all subsequent arguments are subtypes of type_i, specialize
        // on that instead of decl. for example, if decl is
        // (Any...)
        // and type is
        // (Symbol, Symbol, Symbol)
        // then specialize as (Symbol...), but if type is
        // (Symbol, Int32, Expr)
        // then specialize as (Any...)
        size_t j = nspec - 1;
        int all_are_subtypes = 1;
        for (; j < jl_svec_len(*newparams); j++) {
            jl_value_t *paramj = jl_svecref(*newparams, j);
            if (jl_is_vararg(paramj))
                paramj = jl_unwrap_vararg(paramj);
            if (!jl_subtype(paramj, type_i)) {
                all_are_subtypes = 0;
                break;
            }
        }
        if (all_are_subtypes && is_nested_Type(type_i, 1)) {
            // avoid Vararg{Type{Type{...}}}: limit it to `Vararg{Type}` only if the
            // declared tail admits that, else to the declared tail (such as `Type{T}...`
            // with `T` fixed by the prefix), which is what renormalizing it would give
            type_i = inst_varargp_in_env(decl, sparams);
            if (jl_subtype((jl_value_t*)jl_type_type, jl_unwrap_vararg(type_i)))
                type_i = (jl_value_t*)jl_wrap_vararg((jl_value_t*)jl_type_type, (jl_value_t*)NULL, 1, 0); // this cannot throw for these inputs
        }
        else if (all_are_subtypes) {
            type_i = (jl_value_t*)jl_wrap_vararg(type_i, (jl_value_t*)NULL, 1, 0); // this cannot throw for these inputs
        }
        else {
            type_i = inst_varargp_in_env(decl, sparams);
        }
        jl_svec_t *limited = jl_alloc_svec(nspec);
        size_t i;
        for (i = 0; i < nspec - 1; i++) {
            jl_svecset(limited, i, jl_svecref(*newparams, i));
        }
        jl_svecset(limited, i, type_i);
        *newparams = limited;
    }
    JL_GC_POP();
}

// compute whether this type signature is a possible return value from jl_compilation_sig given a concrete-type for `tt`
JL_DLLEXPORT int jl_isa_compileable_sig(
    jl_tupletype_t *type,
    jl_svec_t *sparams,
    jl_method_t *definition)
{
    jl_value_t *decl = definition->sig;

    if (!jl_is_datatype(type) || jl_has_free_typevars((jl_value_t*)type)) {
        return 0;
    }
    if (jl_is_builtinfunc(definition))
        return jl_egal((jl_value_t*)type, definition->sig); // handle builtin methods

    size_t i, np = jl_nparams(type);
    size_t nargs = definition->nargs; // == jl_nparams(jl_unwrap_unionall(decl));
    if (np == 0)
        return nargs == 0;

    if (definition->generator) {
        // staged functions aren't optimized
        // so assume the caller was intelligent about calling us
        return (definition->isva ? np >= nargs - 1 : np == nargs) && type->isdispatchtuple;
    }

    // for varargs methods, only specialize up to max_args (>= nargs + 1).
    // in general, here we want to find the biggest type that's not a
    // supertype of any other method signatures. so far we are conservative
    // and the types we find should be bigger.
    if (definition->isva) {
        unsigned nspec_min = nargs + 1; // min number of arg values (including tail vararg)
        unsigned nspec_max = INT32_MAX; // max number of arg values (including tail vararg)
        // try to refine estimate of min and max
        uint8_t heuristic_used = 0;
        nspec_max = nspec_min = nargs + get_max_varargs(definition, &heuristic_used);
        if (heuristic_used)
            nspec_max = INT32_MAX; // new methods may be added, increasing nspec_min later
        int isunbound = (jl_va_tuple_kind((jl_datatype_t*)decl) == JL_VARARG_UNBOUND);
        if (jl_is_vararg(jl_tparam(type, np - 1))) {
            if (!isunbound || np < nspec_min || np > nspec_max)
                return 0;
        }
        else {
            if (np < nargs - 1 || (isunbound && np >= nspec_max))
                return 0;
        }
    }
    else if (np != nargs || jl_is_vararg(jl_tparam(type, np - 1))) {
        return 0;
    }

    jl_value_t *type_i = NULL;
    JL_GC_PUSH1(&type_i);
    for (i = 0; i < np; i++) {
        jl_value_t *elt = jl_tparam(type, i);
        int vararg_elt = jl_is_vararg(elt);
        if (vararg_elt) {
            type_i = inst_varargp_in_env(decl, sparams);
            if (jl_has_free_typevars(type_i)) {
                JL_GC_POP();
                return 0; // something went badly wrong?
            }
            if (jl_egal(elt, type_i))
                continue; // elt could be chosen by inst_varargp_in_env for these sparams
            elt = jl_unwrap_vararg(elt);
            if (is_nested_Type(elt, 1)) {
                JL_GC_POP();
                return 0; // elt would be set equal to jl_type_type instead
            }
            if (!jl_subtype(elt, jl_unwrap_vararg(type_i))) {
                JL_GC_POP();
                return 0; // the tail would be limited to the declared one instead
            }
            // else, elt also needs to meet the usual rules
        }

        jl_value_t *decl_i = jl_nth_slot_type(decl, i);
        type_i = jl_rewrap_unionall(decl_i, decl);
        int compileable;
        compile_slot(definition, i, decl_i, type_i, elt, vararg_elt, &compileable);
        if (!compileable) {
            JL_GC_POP();
            return 0;
        }
    }
    JL_GC_POP();
    return 1;
}

static jl_typemap_entry_t *mt_find_cache_entry(_Atomic(jl_typemap_t*) *cache JL_PROPAGATES_ROOT, jl_datatype_t *tt, size_t world, int offs) JL_CANSAFEPOINT
{
    struct jl_typemap_assoc search = {(jl_value_t*)tt, world, NULL};
    assert(cache);
    // the lookup can reach a safepoint, and another thread may replace the
    // cache (via Base.drop_all_caches) when the caller doesn't hold the
    // method cache's writelock, so keep the root rooted
    jl_typemap_t *root = jl_atomic_load_relaxed(cache);
    JL_GC_PUSH1(&root);
    jl_typemap_entry_t *entry = jl_typemap_assoc_by_type(root, &search, offs, /*subtype*/1);
    JL_GC_POP();
    return entry;
}

JL_DLLEXPORT jl_typemap_entry_t *jl_mt_find_cache_entry(jl_methcache_t *cache, jl_datatype_t *tt, size_t world) JL_CANSAFEPOINT
{ // exported only for debugging purposes, not for casual use
    return mt_find_cache_entry(&cache->cache, tt, world, jl_cachearg_offset());
}

static void cache_insert(
        jl_methcache_t *mc, _Atomic(jl_typemap_t*) *cache, jl_value_t *parent JL_PROPAGATES_ROOT,
        jl_method_t *definition,
        size_t min_valid, size_t max_valid, size_t current_world,
        jl_tupletype_t *cachett,
        jl_svec_t *guardsigs,
        jl_method_instance_t *newmeth,
        int offs) JL_CANSAFEPOINT
{
    // exact-dispatch lookups (`jl_typemap_entry_assoc_exact`) require datatype sigs
    assert(jl_is_datatype(cachett));
    int unconstrained_max = max_valid == ~(size_t)0;
    if (max_valid > current_world)
        max_valid = current_world;
    jl_typemap_entry_t *newentry = NULL;
    JL_GC_PUSH1(&newentry);
    newentry = jl_typemap_alloc(cachett, guardsigs, (jl_value_t*)newmeth, min_valid, max_valid);
    jl_typemap_insert(cache, parent, newentry, offs);
    if (mc) {
        jl_method_cache_inserted();
        JL_UNLOCK(&mc->writelock); // before acquiring world_counter_lock

        // Only set METHOD_SIG_LATEST_ONLY on method instance if the method-level fact
        // (an empty interference set) does not already cover it, no guards are required,
        // and min_valid == primary_world
        int should_set_dispatch_status = jl_atomic_load_relaxed(&definition->interferences)->length != 0 &&
            (jl_value_t*)cachett == newmeth->specTypes && jl_svec_len(guardsigs) == 0 &&
            min_valid == jl_atomic_load_relaxed(&definition->primary_world) &&
            !(jl_atomic_load_relaxed(&newmeth->dispatch_status) & METHOD_SIG_LATEST_ONLY);

        // Combined trylock for both dispatch_status setting and max_world restoration
        if ((should_set_dispatch_status || unconstrained_max) &&
            jl_atomic_load_relaxed(&jl_world_counter) == current_world) {
            JL_LOCK(&world_counter_lock);
            if (jl_atomic_load_relaxed(&jl_world_counter) == current_world) {
                if (should_set_dispatch_status) {
                    jl_atomic_store_relaxed(&newmeth->dispatch_status, METHOD_SIG_LATEST_ONLY);
                }
                if (unconstrained_max) {
                    jl_atomic_store_relaxed(&newentry->max_world, ~(size_t)0);
                }
            }
            JL_UNLOCK(&world_counter_lock);
        }
    }

    JL_GC_POP();
}

STATIC_INLINE jl_method_instance_t *typemap_entry_linfo(jl_typemap_entry_t *entry JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    return jl_atomic_load_relaxed((_Atomic(jl_method_instance_t*)*)&entry->func.linfo);
}

static jl_method_instance_t *cache_result(
        jl_methtable_t *mt, jl_methcache_t *mc, _Atomic(jl_typemap_t*) *cache, jl_value_t *parent JL_PROPAGATES_ROOT,
        jl_tupletype_t *tt, // the original tupletype of the signature
        jl_method_t *definition,
        size_t world, size_t min_valid, size_t max_valid, size_t current_world,
        jl_svec_t *sparams,
        // set by callers that have already proven `tt` is absent from the cache
        // immediately before acquiring the lock and that no insertion can have
        // happened since, allowing the redundant re-check below to be skipped
        int tt_known_absent) JL_CANSAFEPOINT
{
    // caller must hold the parent->writelock, which this releases
    int8_t offs = mc ? jl_cachearg_offset() : 1;
    // short-circuit (now that we hold the lock) if this entry is already present
    if (!tt_known_absent) {
        jl_typemap_entry_t *entry = mt_find_cache_entry(cache, tt, world, offs);
        if (entry) {
            jl_method_instance_t *mi = typemap_entry_linfo(entry); // `entry` may not outlive the lock
            if (mc) JL_UNLOCK(&mc->writelock);
            return mi;
        }
    }

    jl_method_instance_t *newmeth = NULL;
    if (jl_is_builtinfunc(definition)) {
        newmeth = jl_atomic_load_relaxed(&definition->unspecialized);
        assert(newmeth != NULL); // handle builtin methods de-specialization (for invoke, or if the global cache entry somehow gets lost)
        jl_tupletype_t *cachett = (jl_tupletype_t*)definition->sig;
        jl_typemap_entry_t *newentry = jl_typemap_alloc(cachett, jl_emptysvec, (jl_value_t*)newmeth, min_valid, max_valid);
        JL_GC_PUSH1(&newentry);
        jl_typemap_insert(cache, parent, newentry, offs);
        if (mc)
            jl_method_cache_inserted();
        JL_GC_POP();
        if (mc) JL_UNLOCK(&mc->writelock);
        return newmeth;
    }

    newmeth = jl_specializations_get_linfo(definition, (jl_value_t*)tt, sparams);
    JL_GC_PUSH1(&newmeth);
    cache_insert(mc, cache, parent, definition, min_valid, max_valid, current_world, tt,
        jl_emptysvec, newmeth, offs);
    JL_GC_POP();
    return newmeth;
}

// `jl_fptr_sparam` reads static parameters from its CodeInstance's
// MethodInstance. Sharing code across different static parameters requires
// a CodeInstance copied to the call's own MethodInstance.
static int need_copy_to_mi_cache(jl_svec_t *sparams, jl_method_instance_t *mi2,
    enum internal_compilation_triggers cause)
{
    return cause == TRIGGER_FOREIGN ||
        !jl_egal((jl_value_t*)sparams, (jl_value_t*)mi2->sparam_vals);
}

static int method_morespecific_recorded(jl_method_t *target_method, jl_method_t *start_method) JL_CANSAFEPOINT;

static void recache_method(
        jl_methtable_t *mt, jl_methcache_t *mc, _Atomic(jl_typemap_t*) *cache, jl_value_t *parent JL_PROPAGATES_ROOT,
        jl_tupletype_t *tt, // the original tupletype of the signature
        jl_method_t *definition,
        size_t world, size_t min_valid, size_t max_valid, size_t current_world,
        jl_svec_t *sparams,
        jl_method_instance_t *newmeth,
        jl_value_t *compilationsig) JL_CANSAFEPOINT
{
    // caller must hold the parent->writelock, which this releases
    assert(jl_egal((jl_value_t*)sparams, (jl_value_t*)newmeth->sparam_vals));
    int8_t offs = mc ? jl_cachearg_offset() : 1;
    // check each cache this might be present in, and update it there
    // TODO: should/how do we check min/max valid on the previous entry before updating to newmeth?
    int orig_in_cache = 0;
    { // scope block
        struct jl_typemap_assoc search = {tt ? (jl_value_t*)tt : compilationsig, world, NULL};
        assert(cache);
        jl_typemap_entry_t *entry = jl_typemap_assoc_by_type(jl_atomic_load_relaxed(cache), &search, offs, /*subtype*/1);
        if (entry) {
            // an existing entry already covers this signature, so don't add another;
            // retarget it only if `newmeth` can serve all of it
            int retarget = typemap_entry_linfo(entry)->def.method == definition &&
                jl_subtype((jl_value_t*)entry->sig, (jl_value_t*)newmeth->specTypes);
            if (retarget)
                jl_gc_write_atomic(entry, *(_Atomic(jl_method_instance_t*)*)&entry->func.linfo,
                       jl_method_instance_t, newmeth, release);
            if (!retarget || jl_subtype(compilationsig, (jl_value_t*)entry->sig)) {
                if (mc) JL_UNLOCK(&mc->writelock);
                return; // cache entry already sufficient
            }
            orig_in_cache = 1;
            // `entry` serves `tt` alone, which may have hidden one for `compilationsig`
            struct jl_typemap_assoc search2 = {compilationsig, world, NULL};
            if (jl_typemap_assoc_by_type(jl_atomic_load_relaxed(cache), &search2, offs, /*subtype*/1)) {
                if (mc) JL_UNLOCK(&mc->writelock);
                return; // cache entry already sufficient
            }
        }
    }

    // cache it generically too, if valid
    int cache_with_orig = newmeth->cache_with_orig;
    if (!cache_with_orig && !jl_subtype(compilationsig, (jl_value_t*)definition->sig))
        // TODO: use (compilationsig = definition->sig; cache_with_orig = jl_is_unionall(definition->sig);) here instead?
        cache_with_orig = 1;
    if (!cache_with_orig && (!jl_is_datatype(compilationsig) || ((jl_datatype_t*)compilationsig)->hasfreetypevars))
        // a UnionAll or free-typevar signature (e.g. the specTypes of a sig-widened
        // MethodInstance) can never serve as an exact-dispatch cache key
        cache_with_orig = 1;
    if (cache_with_orig && (orig_in_cache || tt == NULL)) {
        if (mc) JL_UNLOCK(&mc->writelock);
        return; // the entry for `tt` alone is sufficient (or no orig tt to cache with)
    }

    jl_value_t *matches = NULL;
    jl_svec_t *guardsigs = jl_emptysvec;
    JL_GC_PUSH2(&matches, &guardsigs);

    // Now there may be a problem: the widened signature is more general
    // than just the given arguments, so it might conflict with another
    // definition that does not have cache instances yet. To fix this, we
    // may insert guard cache entries for all intersections of this
    // signature and definitions. Those guard entries will supersede this
    // one in conflicted cases, alerting us that there should actually be a
    // cache miss. Alternatively, we may use the original signature in the
    // cache, but use this return for compilation.
    //
    // In most cases `!jl_isa_compileable_sig(tt, sparams, definition)`,
    // although for some cases, (notably Varargs)
    // we might choose a replacement type that's preferable but not strictly better
    // an invoke cache holds only `definition`, so it needs no guards
    jl_value_t *cachett = cache_with_orig || mt ? (jl_value_t*)tt : compilationsig;
    if (!cache_with_orig && mt) {
        // now examine what will happen if we chose to use this sig in the cache
        size_t min_valid2 = 1;
        size_t max_valid2 = ~(size_t)0;
        // TODO: check if inferences is empty, before doing the filtered lookup
        matches = ml_matches(mt, mc, (jl_tupletype_t*)compilationsig, MAX_UNSPECIALIZED_CONFLICTS, 1, 1, world, 0, &min_valid2, &max_valid2, NULL);
        int guards = 0;
        if (matches == jl_nothing) {
            cache_with_orig = 1;
        }
        else {
            size_t i, l = jl_array_nrows(matches);
            for (i = 0; i < l; i++) {
                jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(matches, i);
                // `definition` covers all of `compilationsig`, so it beats any method it is more specific than
                if (matc->method == definition || method_morespecific_recorded(definition, matc->method))
                    continue;
                if (matc->fully_covers) {
                    // another method covers all of `compilationsig`, so only `tt` can dispatch to `definition`
                    cache_with_orig = 1;
                    break;
                }
                // `typeintersect` may be conservative (notably with diagonal type vars), and
                // a guard wider than the method could block calls that dispatch to
                // `definition` (even `tt`), so then guard with the method's own signature
                jl_value_t *guard = (jl_value_t*)matc->spec_types;
                if (!jl_subtype(guard, matc->method->sig))
                    guard = matc->method->sig;
                if (!jl_is_datatype(guard) || guards > MAX_UNSPECIALIZED_CONFLICTS) {
                    // a guard with type vars would cost a full subtype check on every
                    // lookup, so cache each signature individually instead (the
                    // overlapping definitions are better fixed by their author)
                    //
                    // also bail if this requires too many guard entries
                    cache_with_orig = 1;
                    break;
                }
                // collect the guards at the front
                jl_array_ptr_set(matches, guards, guard);
                guards++;
            }
        }
        if (!cache_with_orig && guards > 0) {
            // use guard entries as placeholders to prevent this cached method
            // from matching when another more specific definition also exists
            size_t i;
            guardsigs = jl_alloc_svec(guards);
            for (i = 0; i < guards; i++)
                jl_svecset(guardsigs, i, jl_array_ptr_ref(matches, i));
        }
        if (!cache_with_orig) {
            // determined above that there's no ambiguity in also using compilationsig as the cacheablesig
            min_valid = min_valid2;
            max_valid = max_valid2;
            cachett = compilationsig;
        }
        else {
            // do not revisit this decision
            newmeth->cache_with_orig = 1;
            if (orig_in_cache || tt == NULL) {
                if (mc) JL_UNLOCK(&mc->writelock);
                JL_GC_POP();
                return; // the entry for `tt` alone is sufficient (or no orig tt to cache with)
            }
        }
    }

    cache_insert(mc, cache, parent, definition, min_valid, max_valid, current_world, (jl_tupletype_t*)cachett,
        guardsigs, newmeth, offs);
    JL_GC_POP();
    return;
}

static jl_method_match_t *_gf_invoke_lookup(jl_value_t *types JL_PROPAGATES_ROOT, jl_methtable_t *mt, size_t world, int cache_result_recursion, size_t *min_valid, size_t *max_valid) JL_CANSAFEPOINT;

static void promote_cache_method(jl_value_t *F, jl_value_t **args, uint32_t nargs, size_t world,
    jl_method_instance_t *newmeth, jl_value_t *compilationsig,
    enum internal_compilation_triggers cause) JL_CANSAFEPOINT
{
    if (F == NULL)
        return;
    if (cause == TRIGGER_DISPATCH) {
        jl_tupletype_t *tt = arg_type_tuple(F, args, nargs + 1);
        jl_method_match_t *matc = NULL;
        JL_GC_PUSH2(&tt, &matc);
        jl_methtable_t *mt = jl_method_table;
        size_t current_world = jl_atomic_load_acquire(&jl_world_counter);
        size_t min_valid = 0;
        size_t max_valid = ~(size_t)0;
        matc = _gf_invoke_lookup((jl_value_t*)tt, mt, world, 0, &min_valid, &max_valid);
        jl_method_t *definition = newmeth->def.method;
        if (matc && matc->method == definition) {
            jl_methcache_t *mc = mt->cache;
            JL_LOCK(&mc->writelock);
            recache_method(
                mt, mc, &mc->cache, (jl_value_t*)mc, tt, definition, world,
                min_valid, max_valid, current_world, matc->sparams, newmeth, compilationsig);
        }
        JL_GC_POP();
    }
    else if (cause == TRIGGER_INVOKE) {
        jl_tupletype_t *tt = arg_type_tuple(F, args, nargs + 1);
        JL_GC_PUSH1(&tt);
        jl_method_t *definition = newmeth->def.method;
        JL_LOCK(&definition->writelock);
        recache_method(
            NULL, NULL, &definition->invokes, (jl_value_t*)definition, tt, definition,
            1, 1, 1, 1, newmeth->sparam_vals, newmeth, compilationsig);
        JL_UNLOCK(&definition->writelock);
        JL_GC_POP();
    }
}

// Like promote_cache_method(TRIGGER_DISPATCH) but takes the type tuple and its
// static parameters directly.
// Called from the abstract interpreter after inferring a compilation signature,
// to record in the dispatch/ml_lookup cache that dispatching/lookup of `tt` should use
// `newmeth` to avoid making unnecessary new types for cache_result.
JL_DLLEXPORT void jl_recache_method_by_type(jl_value_t *tt, jl_svec_t *sparams,
    jl_method_instance_t *newmeth, jl_value_t *compilationsig, size_t world,
    size_t min_valid, size_t max_valid, size_t current_world) JL_CANSAFEPOINT
{
    if (newmeth->cache_with_orig)
        return;
    if (need_copy_to_mi_cache(sparams, newmeth, TRIGGER_NONE))
        // The compilation signature left some static parameters undetermined
        // that `tt` determines, so `newmeth` cannot serve this call. Leave it
        // to dispatch to cache a MethodInstance with the call's parameters.
        return;
    // The entry is keyed by the compilation signature, so every call it matches
    // would run with `newmeth`'s static parameters. When `tt` does not determine
    // them either (such as `T` for `::Type{T}` given a `Type`), a call may still
    // determine them, and `newmeth` cannot serve it.
    for (size_t i = 0; i < jl_svec_len(newmeth->sparam_vals); i++) {
        jl_value_t *sp = jl_svecref(newmeth->sparam_vals, i);
        if (jl_is_svec(sp))
            return;
    }
    jl_method_t *definition = newmeth->def.method;
    if (!jl_is_dispatch_tupletype(tt))
        tt = NULL;
    jl_methtable_t *mt = jl_method_table;
    jl_methcache_t *mc = mt->cache;
    JL_LOCK(&mc->writelock);
    recache_method(mt, mc, &mc->cache, (jl_value_t*)mc, (jl_tupletype_t*)tt, definition, world,
        min_valid, max_valid, current_world,
        sparams, newmeth, compilationsig);
}

JL_DLLEXPORT void jl_promote_cis_to_current(jl_code_instance_t **cis, size_t n, size_t validated_world) JL_CANSAFEPOINT
{
    size_t current_world = jl_atomic_load_relaxed(&jl_world_counter);
    // No need to acquire the lock if we've been invalidated anyway
    if (current_world > validated_world)
        return;
    JL_LOCK(&world_counter_lock);
    current_world = jl_atomic_load_relaxed(&jl_world_counter);
    if (current_world == validated_world) {
        arraylist_t workqueue;
        arraylist_new(&workqueue, 0);
        for (size_t i = 0; i < n; i++)
            arraylist_push_inline(&workqueue, cis[i]);
        while (workqueue.len > 0) {
            jl_code_instance_t *current_ci = (jl_code_instance_t *)arraylist_pop_inline(&workqueue);
            if (jl_atomic_load_relaxed(&current_ci->max_world) != validated_world)
                continue;
            jl_atomic_store_relaxed(&current_ci->max_world, ~(size_t)0);
            jl_svec_t *edges = jl_atomic_load_relaxed(&current_ci->edges);
            for (size_t i = 0; i < jl_svec_len(edges); i++) {
                jl_value_t *edge = jl_svecref(edges, i);
                if (!jl_is_code_instance(edge))
                    continue;
                arraylist_push_inline(&workqueue, edge);
            }
        }
        arraylist_free(&workqueue);
    }
    JL_UNLOCK(&world_counter_lock);
}

JL_DLLEXPORT void jl_promote_ci_to_current(jl_code_instance_t *ci, size_t validated_world) JL_CANSAFEPOINT
{
    jl_promote_cis_to_current(&ci, 1, validated_world);
}

JL_DLLEXPORT void jl_promote_mi_to_current(jl_method_instance_t *mi, size_t min_world, size_t validated_world) JL_CANSAFEPOINT
{
    size_t current_world = jl_atomic_load_relaxed(&jl_world_counter);
    // No need to acquire the lock if we've been invalidated anyway
    if (current_world > validated_world)
        return;
    // Only set METHOD_SIG_LATEST_ONLY on method instance if the method-level fact
    // (an empty interference set) does not already cover it and min_valid == primary_world
    jl_method_t *definition = mi->def.method;
    if (jl_atomic_load_relaxed(&definition->interferences)->length == 0 ||
        min_world != jl_atomic_load_relaxed(&definition->primary_world) ||
        (jl_atomic_load_relaxed(&mi->dispatch_status) & METHOD_SIG_LATEST_ONLY))
        return;
    JL_LOCK(&world_counter_lock);
    current_world = jl_atomic_load_relaxed(&jl_world_counter);
    if (current_world == validated_world) {
        jl_atomic_store_relaxed(&mi->dispatch_status, METHOD_SIG_LATEST_ONLY);
    }
    JL_UNLOCK(&world_counter_lock);
}

static jl_method_instance_t *jl_mt_assoc_by_type(
    jl_methtable_t *mt, jl_methcache_t *mc JL_PROPAGATES_ROOT, jl_datatype_t *tt, size_t world) JL_CANSAFEPOINT
{
    size_t cache_insert_generation = jl_method_cache_insert_generation_load();
    jl_typemap_entry_t *entry = mt_find_cache_entry(&mc->cache, tt, world, jl_cachearg_offset());
    if (entry)
        return typemap_entry_linfo(entry);
    assert(tt->isdispatchtuple || tt->hasfreetypevars);
    JL_TIMING(METHOD_LOOKUP_SLOW, METHOD_LOOKUP_SLOW);
    jl_method_match_t *matc = NULL;
    JL_LOCK(&mc->writelock);
    jl_method_instance_t *mi = NULL;
    // No need to re-check if no method cache insertion happened since the
    // lock-free probe above.
    int tt_known_absent = jl_method_cache_insert_generation_load() == cache_insert_generation;
    if (!tt_known_absent) {
        entry = mt_find_cache_entry(&mc->cache, tt, world, jl_cachearg_offset());
        if (entry)
            mi = typemap_entry_linfo(entry);
    }
    if (!mi) {
        size_t current_world = jl_atomic_load_acquire(&jl_world_counter);
        size_t min_valid = 0;
        size_t max_valid = ~(size_t)0;
        matc = _gf_invoke_lookup((jl_value_t*)tt, mt, world, 0, &min_valid, &max_valid);
        if (matc) {
            JL_GC_PUSH1(&matc);
            jl_method_t *m = matc->method;
            jl_svec_t *env = matc->sparams;
            // TODO: get mi from jl_specializations_get_linfo?
            mi = cache_result(mt, mc, &mc->cache, (jl_value_t*)mc, tt, m, world, min_valid, max_valid, current_world, env, tt_known_absent);
            JL_GC_POP();
            return mi;
        }
    }
    JL_UNLOCK(&mc->writelock);
    return mi;
}

struct matches_env {
    struct typemap_intersection_env match;
    jl_typemap_entry_t *newentry;
    jl_value_t *shadowed;
    jl_typemap_entry_t *replaced;
    const jl_image_cover_t *cover; // the methods an entry filter skips, or NULL
    const struct spec_filter *filter; // of the new signature, which an entry filter applies, or NULL
    int want_subtypes; // collect `subtypes`
    jl_array_t *subtypes; // the SCAN_* bits of each method added to `shadowed`, as boxed UInt8s
};

// What the scan for the methods intersecting a new signature finds out about the
// subtyping of the two signatures, for each method it adds to `shadowed`: whether the
// new signature is a subtype of the old one, and then whether the old one is a subtype
// of the new one too.
enum {
    SCAN_NEW_SUBTYPE = 1, // new <: old
    SCAN_OLD_SUBTYPE = 2, // old <: new, known when SCAN_NEW_SUBTYPE is
};

static int get_intersect_visitor(jl_typemap_entry_t *oldentry, struct typemap_intersection_env *closure0) JL_CANSAFEPOINT
{
    struct matches_env *closure = container_of(closure0, struct matches_env, match);
    jl_method_t *oldmethod = oldentry->func.method;
    assert(oldentry != closure->newentry && "entry already added");
    assert(jl_atomic_load_relaxed(&oldentry->min_world) <= jl_atomic_load_relaxed(&closure->newentry->min_world) && "old method cannot be newer than new method");
    //assert(jl_atomic_load_relaxed(&oldentry->max_world) != jl_atomic_load_relaxed(&closure->newentry->min_world) && "method cannot be added at the same time as method deleted");
    assert((jl_atomic_load_relaxed(&oldentry->max_world) == ~(size_t)0));
    // don't need to consider other similar methods if this oldentry will always fully intersect with them and dominates all of them
    uint8_t subtypes = 0;
    if (closure->match.issubty) { // e.g. jl_subtype(closure->newentry.sig, oldentry->sig)
        subtypes = SCAN_NEW_SUBTYPE;
        if (jl_subtype(oldmethod->sig, (jl_value_t*)closure->newentry->sig)) { // e.g. jl_type_equal(closure->newentry->sig, oldentry->sig)
            subtypes |= SCAN_OLD_SUBTYPE;
            if (closure->replaced == NULL || jl_atomic_load_relaxed(&closure->replaced->min_world) < jl_atomic_load_relaxed(&oldentry->min_world))
                closure->replaced = oldentry; // must pick the newest insertion (both are still valid)
        }
    }
    if (closure->shadowed == NULL)
        closure->shadowed = (jl_value_t*)jl_alloc_vec_any(0);
    // Record every intersecting method so the interference relation is complete.
    jl_array_ptr_1d_push((jl_array_t*)closure->shadowed, (jl_value_t*)oldmethod);
    if (closure->want_subtypes) {
        if (closure->subtypes == NULL)
            closure->subtypes = jl_alloc_vec_any(0);
        jl_array_ptr_1d_push(closure->subtypes, jl_box_uint8(subtypes));
    }
    typemap_bottom_search(oldentry, &closure->match);
    return 1;
}

#ifndef NDEBUG
static int method_covered_by_record(jl_method_t *m, size_t image) JL_NOTSAFEPOINT;
#endif

// the element type of the vararg tail of the signature `type`, or NULL (for setting `va` of
// a `typemap_intersection_env` struct)
static jl_value_t *sig_vararg_type(jl_value_t *type JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    jl_value_t *ttypes = jl_unwrap_unionall(type);
    size_t l = jl_nparams(ttypes);
    jl_value_t *va = l > 0 ? jl_tparam(ttypes, l - 1) : NULL;
    return va && jl_is_vararg(va) ? jl_unwrap_vararg(va) : NULL;
}

// the entries of the methods the cover does not cover: methods of images outside the
// dependencies of the image it is for, and of no image
static int intersect_entry_uncovered(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_NOTSAFEPOINT
{
    struct matches_env *closure = container_of(closure0, struct matches_env, match);
    // the entry is active in the scanned world, so its method was activated
    int covered = jl_image_cover_active_method(closure->cover, ml->func.method);
    assert(covered == method_covered_by_record(ml->func.method, closure->cover->image));
    return !covered;
}

static int intersect_entry_unfiltered(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_NOTSAFEPOINT;

// The methods intersecting `entry`, appended to `shadowed` (see `get_intersect_matches`);
// given `filter`, the filter of `entry`'s signature, the entries that it rejects are skipped.
static jl_value_t *intersect_matches(jl_typemap_t *defs, jl_typemap_intersection_visitor_fptr visitor, jl_typemap_entry_t *entry,
        jl_typemap_entry_t **replaced, size_t world, const jl_image_cover_t *cover, const struct spec_filter *filter,
        jl_value_t *shadowed, jl_array_t **subtypes) JL_CANSAFEPOINT
{
    jl_tupletype_t *type = entry->sig;
    jl_value_t *va = sig_vararg_type((jl_value_t*)type);
    struct matches_env env = {{visitor, (jl_value_t*)type, va, /* .search_bottom = */ 0,
            /* .min_valid = */ world, /* .max_valid = */ world,
            /* .ti = */ NULL, /* .env = */ NULL, /* .issubty = */ 0,
            /* .emptiness_only = */ 1,
            /* .entry_filter = */ filter != NULL ? intersect_entry_unfiltered : cover != NULL ? intersect_entry_uncovered : NULL},
        /* .newentry = */ entry, /* .shadowed */ shadowed, /* .replaced */ NULL, cover, filter,
        /* .want_subtypes = */ subtypes != NULL, /* .subtypes = */ NULL};
    JL_GC_PUSH4(&env.match.env, &env.match.ti, &env.shadowed, &env.subtypes);
    jl_typemap_intersection_visitor(defs, 0, &env.match);
    env.match.env = NULL;
    env.match.ti = NULL;
    if (replaced)
        *replaced = env.replaced;
    if (subtypes)
        *subtypes = env.subtypes;
    JL_GC_POP();
    return env.shadowed;
}

// the methods intersecting `newentry` in `world`, appended to `shadowed` (or a new
// array), with the method of equal signature it replaces in `*replaced`; given a
// `cover` (not NULL), only the methods it does not cover. For each method appended,
// its SCAN_* bits are in `*subtypes` (NULL if none was). `filter` is the filter of
// `newentry`'s signature.
static jl_value_t *get_intersect_matches(jl_typemap_t *defs, jl_typemap_entry_t *newentry, jl_typemap_entry_t **replaced, size_t world, const jl_image_cover_t *cover,
                                         const struct spec_filter *filter, jl_value_t *shadowed, jl_array_t **subtypes) JL_CANSAFEPOINT
{
    // search for all intersecting methods active in the previous world, to determine the changes needed to be made for the next world
    return intersect_matches(defs, get_intersect_visitor, newentry, replaced, world, cover, filter, shadowed, subtypes);
}

void print_func_loc(JL_STREAM *s, jl_method_t *m)
{
    long lno = m->line;
    if (lno > 0) {
        char *fname = jl_symbol_name((jl_sym_t*)m->file);
        jl_printf(s, " at %s:%ld", fname, lno);
    }
}

static void method_overwrite(jl_typemap_entry_t *newentry, jl_method_t *oldvalue) JL_CANSAFEPOINT
{
    // method overwritten
    jl_method_t *method = (jl_method_t*)newentry->func.method;
    jl_module_t *newmod = method->module;
    jl_module_t *oldmod = oldvalue->module;
    jl_typename_t *tn = jl_nth_argument_datatypename(oldvalue->sig, 1);
    if (jl_kwcall_type && tn == jl_kwcall_type->name)
        tn = jl_nth_argument_datatypename(oldvalue->sig, 3);
    int anon = tn && is_anonfn_typename(jl_symbol_name(tn->name));
    if ((jl_options.warn_overwrite == JL_OPTIONS_WARN_OVERWRITE_ON) ||
        (jl_options.incremental && jl_generating_output()) || anon) {
        JL_STREAM *s = JL_STDERR;
        jl_printf(s, "WARNING: Method definition ");
        jl_static_show_func_sig(s, (jl_value_t*)newentry->sig);
        jl_printf(s, " in module %s", jl_symbol_name(oldmod->name));
        print_func_loc(s, oldvalue);
        jl_printf(s, " overwritten");
        if (oldmod != newmod)
            jl_printf(s, " in module %s", jl_symbol_name(newmod->name));
        if (method->line > 0 && method->line == oldvalue->line && method->file == oldvalue->file)
            jl_printf(s, anon ? " on the same line" : " on the same line (check for duplicate calls to `include`)");
        else
            print_func_loc(s, method);
        jl_printf(s, ".\n");
        jl_uv_flush(s);
    }
    if (jl_generating_output() && jl_options.incremental) {
        jl_printf(JL_STDERR, "ERROR: Method overwriting is not permitted during Module precompilation. Use `__precompile__(false)` to opt-out of precompilation.\n");
        jl_throw(jl_precompilable_error);
    }
}

static void update_max_args(jl_value_t *type)
{
    type = jl_unwrap_unionall(type);
    jl_typename_t *tn = jl_nth_argument_datatypename(type, 1);
    if (tn == NULL || (jl_kwcall_type && tn == jl_kwcall_type->name))
        return;
    assert(jl_is_datatype(type));
    size_t na = jl_nparams(type);
    if (jl_va_tuple_kind((jl_datatype_t*)type) == JL_VARARG_UNBOUND)
        na--;
    // update occurs inside global writelock
    if (na > jl_atomic_load_relaxed(&tn->max_args))
        jl_atomic_store_relaxed(&tn->max_args, na);
}

jl_array_t *_jl_debug_method_invalidation JL_GLOBALLY_ROOTED = NULL;
JL_DLLEXPORT jl_value_t *jl_debug_method_invalidation(int state) JL_CANSAFEPOINT
{
    /* After calling with `state = 1`, caller is responsible for
       holding a reference to the returned array until this is called
       again with `state = 0`. */
    if (state) {
        if (_jl_debug_method_invalidation)
            return (jl_value_t*) _jl_debug_method_invalidation;
        _jl_debug_method_invalidation = jl_alloc_array_1d(jl_array_any_type, 0);
        return (jl_value_t*) _jl_debug_method_invalidation;
    }
    _jl_debug_method_invalidation = NULL;
    return jl_nothing;
}

static void _invalidate_backedges(jl_method_instance_t *replaced_mi, jl_code_instance_t *replaced_ci, size_t max_world, int depth) JL_CANSAFEPOINT;

// Discard the source a callee left to be compiled when first called kept until then (see
// `keep_deferred_sources!`). Inference discards the source of what is not inlined, so it
// is only kept otherwise by code from an image, or when the IR is kept on purpose.
JL_DLLEXPORT int jl_drop_deferred_source(jl_code_instance_t *ci) JL_NOTSAFEPOINT
{
    jl_value_t *src = jl_atomic_load_relaxed(&ci->inferred);
    if (src == NULL || !jl_is_string(src) || ci->owner != jl_nothing ||
            (jl_atomic_load_relaxed(&ci->flags) & JL_CI_FLAGS_FROM_IMAGE) ||
            jl_ir_inlining_cost(src) != UINT16_MAX || jl_generating_output() ||
            jl_atomic_load_relaxed(&jl_type_infer_preserve_ir))
        return 0;
    return jl_atomic_cmpswap(&ci->inferred, &src, jl_nothing);
}

// recursively invalidate cached methods that had an edge to a replaced method
static void invalidate_code_instance(jl_code_instance_t *replaced, size_t max_world, int depth) JL_CANSAFEPOINT
{
    jl_timing_counter_inc(JL_TIMING_COUNTER_Invalidations, 1);
    if (_jl_debug_method_invalidation) {
        jl_value_t *boxeddepth = NULL;
        JL_GC_PUSH1(&boxeddepth);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)replaced->def);
        boxeddepth = jl_box_int32(depth);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, boxeddepth);
        JL_GC_POP();
    }
    //jl_static_show(JL_STDERR, (jl_value_t*)replaced->def);
    jl_method_instance_t *replaced_mi = jl_get_ci_mi(replaced);
    if (!jl_is_method(replaced_mi->def.method))
        return; // shouldn't happen, but better to be safe
    JL_LOCK(&replaced_mi->def.method->writelock);
    size_t replacedmaxworld = jl_atomic_load_relaxed(&replaced->max_world);
    if (replacedmaxworld == ~(size_t)0) {
        assert(jl_atomic_load_relaxed(&replaced->min_world) - 1 <= max_world && "attempting to set illogical world constraints (probable race condition)");
        jl_atomic_store_release(&replaced->max_world, max_world);
        // it will not be compiled for the worlds it was kept for
        jl_drop_deferred_source(replaced);
        // recurse to all backedges to update their valid range also
        _invalidate_backedges(replaced_mi, replaced, max_world, depth + 1);
        // TODO: should we visit all forward edges now and delete ourself from all of those lists too?
    }
    else {
        assert(jl_atomic_load_relaxed(&replaced->max_world) <= max_world);
    }
    JL_UNLOCK(&replaced_mi->def.method->writelock);
}

JL_DLLEXPORT void jl_invalidate_code_instance(jl_code_instance_t *replaced, size_t max_world) JL_CANSAFEPOINT
{
    invalidate_code_instance(replaced, max_world, 1);
}

JL_DLLEXPORT void jl_maybe_log_binding_invalidation(jl_value_t *replaced) JL_CANSAFEPOINT
{
    if (_jl_debug_method_invalidation) {
        if (replaced) {
            jl_array_ptr_1d_push(_jl_debug_method_invalidation, replaced);
        }
        jl_value_t *loctag = jl_cstr_to_string("jl_maybe_log_binding_invalidation");
        JL_GC_PUSH1(&loctag);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
        JL_GC_POP();
    }
}

static void _invalidate_backedges(jl_method_instance_t *replaced_mi, jl_code_instance_t *replaced_ci, size_t max_world, int depth) {
    uint8_t recursion_flags = 0;
    jl_array_t *backedges = jl_mi_get_backedges_mutate(replaced_mi, &recursion_flags);
    if (!backedges)
        return;
    // invalidate callers (if any)
    if (!replaced_ci) {
        // We know all backedges are deleted - clear them eagerly
        // Clears both array and flags
        jl_gc_write(replaced_mi, replaced_mi->backedges, jl_array_t, NULL);
        jl_atomic_fetch_and_relaxed(&replaced_mi->flags, ~MI_FLAG_BACKEDGES_ALL);
    }
    JL_GC_PUSH1(&backedges);
    size_t i = 0, l = jl_array_nrows(backedges);
    size_t ins = 0;
    jl_code_instance_t *replaced;
    while (i < l) {
        jl_value_t *invokesig = NULL;
        i = get_next_edge(backedges, i, &invokesig, &replaced);
        if (!replaced) {
            ins = i;
            continue;
        }
        if (replaced_ci) {
            // If we're invalidating a particular codeinstance, only invalidate
            // this backedge it actually has an edge for our codeinstance.
            jl_svec_t *edges = jl_atomic_load_relaxed(&replaced->edges);
            for (size_t j = 0; j < jl_svec_len(edges); ++j) {
                jl_value_t *edge = jl_svecref(edges, j);
                if (edge == (jl_value_t*)replaced_mi || edge == (jl_value_t*)replaced_ci)
                    goto found;
            }
            ins = set_next_edge(backedges, ins, invokesig, replaced);
            continue;
        found:;
            ins = clear_next_edge(backedges, ins, invokesig, replaced);
            jl_atomic_fetch_or(&replaced_mi->flags, MI_FLAG_BACKEDGES_DIRTY);
            /* fallthrough */
        }
        invalidate_code_instance(replaced, max_world, depth);
        if (replaced_ci && !replaced_mi->backedges) {
            // Fast-path early out. If `invalidate_code_instance` invalidated
            // the entire mi via a recursive edge, there's no point to keep
            // iterating - they'll already have been invalidated.
            break;
        }
    }
    if (replaced_ci)
        jl_mi_done_backedges(replaced_mi, recursion_flags);
    JL_GC_POP();
}

// The number of `Union`s in the type `t`, at any depth (in parameters and bounds), or
// at least `max` if that is more.
static size_t type_union_count(jl_value_t *t, size_t max, int depth) JL_NOTSAFEPOINT
{
    if (depth > 16)
        return max;
    size_t n = 0;
    while (jl_is_unionall(t) && n < max) {
        jl_tvar_t *v = ((jl_unionall_t*)t)->var;
        n += type_union_count(v->lb, max, depth + 1);
        n += type_union_count(v->ub, max, depth + 1);
        t = ((jl_unionall_t*)t)->body;
    }
    if (n >= max)
        return n;
    if (jl_is_uniontype(t)) {
        n += 1 + type_union_count(((jl_uniontype_t*)t)->a, max, depth + 1);
        return n >= max ? n : n + type_union_count(((jl_uniontype_t*)t)->b, max, depth + 1);
    }
    if (jl_is_vararg(t)) {
        jl_value_t *T = jl_unwrap_vararg(t);
        return T == NULL ? n : n + type_union_count(T, max, depth + 1);
    }
    if (jl_is_datatype(t)) {
        jl_svec_t *p = ((jl_datatype_t*)t)->parameters;
        for (size_t i = 0, l = jl_svec_len(p); i < l && n < max; i++)
            n += type_union_count(jl_svecref(p, i), max, depth + 1);
        return n;
    }
    if (jl_is_some_Type(t))
        return n + type_union_count(jl_some_Type_T(t), max, depth + 1);
    return jl_is_intersecttype(t) ? max : n;
}

static int jl_type_intersection2(jl_value_t *t1, jl_value_t *t2, jl_value_t **isect JL_REQUIRE_ROOTED_SLOT, jl_value_t **isect2 JL_REQUIRE_ROOTED_SLOT) JL_CANSAFEPOINT
{
    *isect2 = NULL;
    int is_subty = 0, exact = 0;
    *isect = jl_type_intersection_exact(t1, t2, &is_subty, &exact);
    if (*isect == jl_bottom_type)
        return 0;
    if (is_subty)
        return 1;
    if (exact) {
        // `t2 <: t1`, so the intersection is `t2`, and so is the reversed one (which finds
        // the same subtype relation first)
        assert(*isect == t2);
        return 1;
    }
    // TODO: sometimes type intersection returns types with free variables
    if (jl_has_free_typevars(t1) || jl_has_free_typevars(t2))
        return 1;
    // An intersection that lies within both types is exact: the reversed one, which
    // contains the exact intersection too, is then not empty, and could only be a
    // wider type, which is a subtype of no type that `*isect` is not a subtype of.
    // (Not tested for an intersection, or a first type, with many unions: those subtype
    // tests can cost far more than the reversed intersection.)
    if (!jl_has_free_typevars(*isect) && type_union_count(*isect, 17, 0) <= 16 &&
            type_union_count(t1, 17, 0) <= 16 &&
            jl_subtype(*isect, t1) && jl_subtype(*isect, t2)) {
        return 1;
    }
    // determine if type-intersection can be convinced to give a better, non-bad answer
    // if the intersection was imprecise, see if we can do better by switching the types
    *isect2 = jl_type_intersection(t2, t1);
    if (*isect2 == jl_bottom_type) {
        *isect = jl_bottom_type;
        *isect2 = NULL;
        return 0;
    }
    if (jl_types_struct_equiv(*isect2, *isect)) {
        *isect2 = NULL;
    }
    return 1;
}


// check if `type` is replacing `m` with an ambiguity here, given other methods in `d` that already match it
static int is_replacing(char ambig, jl_value_t *type, jl_method_t *m, jl_method_t *const *d, size_t n, jl_value_t *isect, jl_value_t *isect2, char *morespec) JL_CANSAFEPOINT
{
    size_t k;
    for (k = 0; k < n; k++) {
        jl_method_t *m2 = d[k];
        // without an ambiguity, a method m2 that covers the intersection too matters only if
        // it is more specific than the new method (below): skip the subtype tests otherwise
        if (m == m2 || (!ambig && !morespec[k]))
            continue;
        // see if m2 also fully covered this intersection
        if (!(jl_subtype(isect, m2->sig) || (isect2 && jl_subtype(isect2, m2->sig))))
            continue;
        if (morespec[k])
            // not actually shadowing this--m2 will still be better
            return 0;
        // if type is not more specific than m (thus now dominating it)
        // then there is a new ambiguity here,
        // since m2 was also a previous match over isect,
        // see if m was previously dominant over all m2
        // or if this was already ambiguous before
        if (ambig && !jl_type_morespecific(m->sig, m2->sig)) {
            // m and m2 were previously ambiguous over the full intersection of mi with type, and will still be ambiguous with addition of type
            return 0;
        }
    }
    return 1;
}

static int _invalidate_dispatch_backedges(jl_method_instance_t *mi, jl_value_t *type, jl_method_t *m,
        jl_method_t *const *d, size_t n, int replaced_dispatch, int ambig,
        size_t max_world, char *morespec) JL_CANSAFEPOINT
{
    uint8_t backedge_recursion_flags = 0;
    jl_array_t *backedges = jl_mi_get_backedges_mutate(mi, &backedge_recursion_flags);
    if (!backedges)
        return 0;
    size_t ib = 0, insb = 0, nb = jl_array_nrows(backedges);
    jl_value_t *invokeTypes = NULL;
    jl_code_instance_t *caller = NULL;
    JL_GC_PUSH2(&caller, &invokeTypes);
    int invalidated_any = 0;
    while (mi->backedges && ib < nb) {
        ib = get_next_edge(backedges, ib, &invokeTypes, &caller);
        if (!caller) {
            insb = ib;
            continue;
        }
        int replaced_edge;
        if (invokeTypes) {
            // n.b. normally we must have mi.specTypes <: invokeTypes <: m.sig (though it might not strictly hold), so we only need to check the other subtypes
            if (jl_egal(invokeTypes, jl_get_ci_mi(caller)->def.method->sig))
                replaced_edge = 0; // if invokeTypes == m.sig, then the only way to change this invoke is to replace the method itself
            else
                replaced_edge = jl_subtype(invokeTypes, type) && is_replacing(ambig, type, m, d, n, invokeTypes, NULL, morespec);
        }
        else {
            replaced_edge = replaced_dispatch;
        }
        if (replaced_edge && invokeTypes == NULL && ambig) {
            // the new method only makes calls to `mi` ambiguous: avoid the invalidation
            // if every edge from `caller` to `mi` is marked as possibly ambiguous
            jl_svec_t *edges = jl_atomic_load_relaxed(&caller->edges);
            size_t nedges = jl_svec_len(edges);
            int found_ambig = 0;
            int edge_ambig = 0;
            for (size_t j = 0; j < nedges; ) {
                jl_value_t *edge = jl_svecref(edges, j);
                if (jl_typetagis(edge, jl_possibly_ambiguous_type)) {
                    edge_ambig = 1;
                    j += 1;
                    continue;
                }
                size_t first = j, n = 1;
                if (jl_is_long(edge)) {
                    ssize_t nmatches = jl_unbox_long(edge);
                    first = j + 2;
                    n = nmatches < 0 ? -nmatches : nmatches;
                }
                for (size_t k = first; k < first + n && k < nedges; k++) {
                    jl_value_t *callee = jl_svecref(edges, k);
                    if (jl_is_code_instance(callee))
                        callee = (jl_value_t*)jl_get_ci_mi((jl_code_instance_t*)callee);
                    if (callee == (jl_value_t*)mi) {
                        if (!edge_ambig)
                            goto must_invalidate;
                        found_ambig = 1;
                    }
                }
                j = first + n;
                edge_ambig = 0;
            }
            if (found_ambig) {
                insb = set_next_edge(backedges, insb, invokeTypes, caller);
                continue;
            }
        must_invalidate:;
        }
        if (replaced_edge) {
            invalidate_code_instance(caller, max_world, 1);
            insb = clear_next_edge(backedges, insb, invokeTypes, caller);
            jl_atomic_fetch_or(&mi->flags, MI_FLAG_BACKEDGES_DIRTY);
            invalidated_any = 1;
        }
        else {
            insb = set_next_edge(backedges, insb, invokeTypes, caller);
        }
    }
    JL_GC_POP();
    jl_mi_done_backedges(mi, backedge_recursion_flags);
    return invalidated_any;
}

// invalidate cached methods that overlap this definition
static void invalidate_backedges(jl_method_instance_t *replaced_mi, size_t max_world, const char *why) JL_CANSAFEPOINT
{
    // Reset dispatch_status when method instance is replaced
    JL_LOCK(&replaced_mi->def.method->writelock);
    _invalidate_backedges(replaced_mi, NULL, max_world, 1);
    JL_UNLOCK(&replaced_mi->def.method->writelock);
    if (why && _jl_debug_method_invalidation) {
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)replaced_mi);
        jl_value_t *loctag = jl_cstr_to_string(why);
        JL_GC_PUSH1(&loctag);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
        JL_GC_POP();
    }
    jl_atomic_store_relaxed(&replaced_mi->dispatch_status, 0);
}

// add a backedge from callee to caller
JL_DLLEXPORT void jl_method_instance_add_backedge(jl_method_instance_t *callee, jl_value_t *invokesig, jl_code_instance_t *caller)
{
    if (!jl_atomic_load_relaxed(&allow_new_worlds))
        return;
    if (invokesig == jl_nothing)
        invokesig = NULL;      // julia uses `nothing` but C uses NULL (#undef)
    assert(jl_is_method_instance(callee));
    assert(jl_is_code_instance(caller));
    assert(invokesig == NULL || jl_is_type(invokesig));
    JL_LOCK(&callee->def.method->writelock);
    if (jl_atomic_load_relaxed(&allow_new_worlds)) {
        assert(!(jl_atomic_load_relaxed(&callee->flags) & MI_FLAG_BACKEDGES_ALL));
        jl_array_t *backedges = callee->backedges; // may be chained
        // TODO: use jl_cache_type_(invokesig) like cache_insert does to save memory
        if (!backedges) {
            // lazy-init the backedges array
            backedges = jl_alloc_vec_any(0);
            jl_gc_write(callee, callee->backedges, jl_array_t, backedges);
        }
        else if (jl_object_in_image((jl_value_t*)backedges)) {
            // a list in an image cannot grow (it may share its memory): chain it to a new one
            jl_array_t *head = jl_alloc_vec_any(1);
            jl_array_ptr_set(head, 0, backedges);
            backedges = head;
            jl_gc_write(callee, callee->backedges, jl_array_t, backedges);
        }
        push_edge(backedges, invokesig, caller);
    }
    JL_UNLOCK(&callee->def.method->writelock);
}

// The backedges of `mi` as one array of the heap, or NULL: the list is chained after an image load.
JL_DLLEXPORT jl_array_t *jl_mi_backedges(jl_method_instance_t *mi)
{
    if (!jl_is_method(mi->def.method))
        return mi->backedges;
    JL_LOCK(&mi->def.method->writelock);
    jl_array_t *backedges = mi->backedges;
    // a list in an image is copied too: it shares its memory, so it must not be grown
    if (backedges && (jl_backedges_chained(backedges) || jl_object_in_image((jl_value_t*)backedges)) &&
            !(jl_atomic_load_relaxed(&mi->flags) & MI_FLAG_BACKEDGES_ALL))
        backedges = jl_mi_flatten_backedges(mi);
    JL_UNLOCK(&mi->def.method->writelock);
    return backedges;
}

// Link the caller lists of a package image in front of the backedges of their callees.
// A list arrives with its callee in the first slot, which then holds the link. The lists
// of images only link to lists of images, so that none of them ever refers to the heap:
// an array of the heap stays at the head of the chain.
void jl_link_image_backedges(jl_array_t *lists)
{
    if (!jl_atomic_load_relaxed(&allow_new_worlds))
        return;
    jl_array_t *callers = NULL;
    jl_method_instance_t *callee = NULL;
    JL_GC_PUSH2(&callers, &callee);
    for (size_t i = 0, n = jl_array_nrows(lists); i < n; i++) {
        callers = (jl_array_t*)jl_array_ptr_ref(lists, i);
        callee = (jl_method_instance_t*)jl_array_ptr_ref(callers, 0);
        assert(jl_is_method_instance(callee) && jl_is_method(callee->def.method));
        JL_LOCK(&callee->def.method->writelock);
        if (jl_atomic_load_relaxed(&allow_new_worlds)) {
            jl_array_t *backedges = callee->backedges;
            if (backedges == NULL || jl_object_in_image((jl_value_t*)backedges)) {
                jl_array_ptr_set(callers, 0, backedges);
                jl_gc_write(callee, callee->backedges, jl_array_t, callers);
            }
            else if (jl_backedges_chained(backedges)) {
                // goes between the array of the heap and the lists it is chained to
                jl_array_ptr_set(callers, 0, jl_array_ptr_ref(backedges, 0));
                jl_array_ptr_set(backedges, 0, callers);
            }
            else {
                // give the array of the heap a link
                size_t l = jl_array_nrows(backedges);
                jl_array_t *head = jl_alloc_vec_any(l + 1);
                jl_array_ptr_set(head, 0, callers);
                for (size_t j = 0; j < l; j++)
                    jl_array_ptr_set(head, j + 1, jl_array_ptr_ref(backedges, j));
                jl_gc_write(callee, callee->backedges, jl_array_t, head);
                jl_array_ptr_set(callers, 0, NULL);
            }
        }
        JL_UNLOCK(&callee->def.method->writelock);
    }
    JL_GC_POP();
}

static int jl_foreach_top_typename_for(void (*f)(jl_typename_t*, int, void*) JL_CANSAFEPOINT, jl_value_t *argtypes JL_PROPAGATES_ROOT, int all_subtypes, void *env) JL_CANSAFEPOINT;

struct _typename_add_backedge {
    jl_value_t *typ;
    jl_value_t *caller;
};

// Missing-method backedges are recorded as a two-level map
//     typename => (sig => Vector{CodeInstance})
// so that adding an edge is a hash lookup (jl_object_id hashes types
// structurally), rather than a linear scan through every recorded edge with
// `jl_types_equal`, and so that invalidation intersects each distinct
// signature only once, no matter how many callers recorded it.
static void _typename_add_backedge(jl_typename_t *tn, int explct, void *env0) JL_CANSAFEPOINT
{
    struct _typename_add_backedge *env = (struct _typename_add_backedge*)env0;
    JL_GC_PROMISE_ROOTED(env->typ);
    JL_GC_PROMISE_ROOTED(env->caller);
    if (!explct)
        return;
    jl_genericmemory_t *allbackedges = jl_method_table->backedges;
    jl_genericmemory_t *table = (jl_genericmemory_t*)jl_eqtable_get(allbackedges, (jl_value_t*)tn, NULL);
    jl_array_t *callers = table == NULL ? NULL : (jl_array_t*)jl_eqtable_get(table, env->typ, NULL);
    if (callers == NULL) {
        // first edge for this signature: add a callers list to the
        // per-typename table, creating the table itself if necessary
        jl_array_t *newcallers = jl_alloc_vec_any(0);
        jl_genericmemory_t *oldtable = table;
        JL_GC_PUSH2(&newcallers, &table);
        if (table == NULL)
            table = (jl_genericmemory_t*)jl_an_empty_memory_any;
        table = jl_eqtable_put(table, env->typ, (jl_value_t*)newcallers, NULL);
        if (table != oldtable) {
            jl_genericmemory_t *newtable = jl_eqtable_put(allbackedges, (jl_value_t*)tn, (jl_value_t*)table, NULL);
            if (newtable != allbackedges) {
                jl_gc_write(jl_method_table, jl_method_table->backedges, jl_genericmemory_t, newtable);
            }
        }
        JL_GC_POP();
        callers = newcallers;
    }
    // avoid adding a duplicate edge; a single caller records each signature at
    // most once in immediate succession, so checking the last entry suffices
    size_t n = jl_array_nrows(callers);
    if (n > 0 && jl_array_ptr_ref(callers, n - 1) == env->caller)
        return; // this edge already recorded
    jl_array_ptr_1d_push(callers, env->caller);
}

// add a backedge from a non-existent signature to caller
JL_DLLEXPORT void jl_method_table_add_backedge(jl_value_t *typ, jl_code_instance_t *caller)
{
    assert(jl_is_code_instance(caller));
    if (!jl_atomic_load_relaxed(&allow_new_worlds))
        return;
    // try to pick the best cache(s) for this typ edge
    jl_methtable_t *mt = jl_method_table;
    jl_methcache_t *mc = mt->cache;
    JL_LOCK(&mc->writelock);
    if (jl_atomic_load_relaxed(&allow_new_worlds)) {
        struct _typename_add_backedge env = {typ, (jl_value_t*)caller};
        jl_foreach_top_typename_for(_typename_add_backedge, typ, 0, &env);
    }
    JL_UNLOCK(&mc->writelock);
}

// Register the backedges that the forward edges list `edges` of `caller` gives, all of them:
// `store_backedges` for an edges list known to give no backedge twice, which code of package
// images is (`CI_FLAGS_UNIQUE_BACKEDGES`). It walks the list as `ForwardToBackedgeIterator` does
// and adds each backedge as `add_backedge!` does, in one call for the whole list.
static void code_instance_add_backedges(jl_code_instance_t *caller, jl_svec_t *edges, int methods) JL_CANSAFEPOINT
{
    assert(jl_is_code_instance(caller));
    jl_method_t *def = (jl_method_t*)jl_get_ci_mi(caller)->def.value;
    if (!jl_is_method(def))
        return; // no backedges to a toplevel method instance
    size_t i = 0, l = jl_svec_len(edges);
    while (i < l) {
        jl_value_t *item = jl_svecref(edges, i);
        if (jl_typetagis(item, jl_possibly_ambiguous_type) || jl_is_method(item)) {
            i += 1; // a marker, or a `Method` edge (from e.g. a failed `abstract_call_method`)
        }
        else if (jl_is_long(item)) {
            i += 2; // the query information of a dispatch edge: its matches follow
        }
        else if (jl_is_binding(item)) {
            jl_maybe_add_binding_backedge((jl_binding_t*)item, (jl_value_t*)caller, def);
            i += 1;
        }
        else if (jl_is_code_instance(item)) {
            if (methods)
                jl_method_instance_add_backedge(jl_get_ci_mi((jl_code_instance_t*)item), jl_nothing, caller);
            i += 1;
        }
        else if (jl_is_method_instance(item)) {
            if (methods)
                jl_method_instance_add_backedge((jl_method_instance_t*)item, jl_nothing, caller);
            i += 1;
        }
        else {
            // an `invoke` signature, or the signature of an abstract dispatch, and its target
            jl_value_t *callee = jl_svecref(edges, i + 1);
            i += 2;
            if (jl_is_method(callee))
                continue;
            if (jl_is_mtable(callee)) {
                jl_method_table_add_backedge(item, caller);
                continue;
            }
            if (jl_is_code_instance(callee))
                callee = (jl_value_t*)jl_get_ci_mi((jl_code_instance_t*)callee);
            assert(jl_is_method_instance(callee));
            if (methods)
                jl_method_instance_add_backedge((jl_method_instance_t*)callee, item, caller);
        }
    }
}

JL_DLLEXPORT void jl_code_instance_add_backedges(jl_code_instance_t *caller, jl_svec_t *edges)
{
    code_instance_add_backedges(caller, edges, 1);
}

// The same without the backedges of method instances, which a package image holds already.
JL_DLLEXPORT void jl_code_instance_add_nonmethod_backedges(jl_code_instance_t *caller, jl_svec_t *edges)
{
    code_instance_add_backedges(caller, edges, 0);
}

// ---- method-table contributors ----
// Per top typename (keyed like the backedges), the linkage blobs that activated or
// deleted methods under it this session, or -1 for a change made at run time.
// If all of them are dependencies of an image, a signature on those typenames
// matches the same methods that image's precompile worker saw. Load order doesn't
// matter, since overwriting a method is an error during precompilation. The tags
// name this process's blobs, so the table is not saved in images.
// Writers hold the world counter lock. Readers take no lock, since a tag vector is
// replaced, never grown in place.

// add `tag` to the contributors of `tn` in `mt`, unless already present
static void contributor_add_tag(jl_methtable_t *mt, jl_typename_t *tn, int32_t tag) JL_CANSAFEPOINT
{
    jl_genericmemory_t *contributors = jl_atomic_load_relaxed(&mt->contributors);
    jl_array_t *tags = (jl_array_t*)jl_eqtable_get(contributors, (jl_value_t*)tn, NULL);
    size_t l = tags == NULL ? 0 : jl_array_nrows(tags);
    for (size_t i = 0; i < l; i++)
        if (jl_array_data(tags, int32_t)[i] == tag)
            return;
    jl_array_t *newtags = jl_alloc_array_1d(jl_array_int32_type, l + 1);
    if (l > 0)
        memcpy(jl_array_data(newtags, int32_t), jl_array_data(tags, int32_t), l * sizeof(int32_t));
    jl_array_data(newtags, int32_t)[l] = tag;
    JL_GC_PUSH1(&newtags);
    jl_genericmemory_t *newtable = jl_eqtable_put(contributors, (jl_value_t*)tn, (jl_value_t*)newtags, NULL);
    JL_GC_POP();
    if (newtable != contributors)
        jl_gc_write_atomic(mt, mt->contributors, jl_genericmemory_t, newtable, release);
}

struct _typename_tag_contributor_env {
    jl_methtable_t *mt;
    int32_t tag;
};

static void _typename_tag_contributor(jl_typename_t *tn, int explct, void *env0) JL_CANSAFEPOINT
{
    struct _typename_tag_contributor_env *env = (struct _typename_tag_contributor_env*)env0;
    JL_GC_PROMISE_ROOTED(env->mt);
    // tag only the typenames the signature names explicitly, like the backedge
    // table; the query checks every typename it is called for
    if (!explct)
        return;
    contributor_add_tag(env->mt, tn, env->tag);
}

struct _typename_check_contributor_env {
    jl_methtable_t *mt;
    size_t image; // the linkage blob whose dependencies bound the contributors
    size_t min_world; // the world since which the contributors seen so far have all been active
    int clean;
};

static void _typename_check_contributor(jl_typename_t *tn, int explct, void *env0) JL_NOTSAFEPOINT
{
    struct _typename_check_contributor_env *env = (struct _typename_check_contributor_env*)env0;
    (void)explct;
    if (!env->clean)
        return;
    jl_genericmemory_t *contributors = jl_atomic_load_relaxed(&env->mt->contributors);
    jl_array_t *tags = (jl_array_t*)jl_eqtable_get(contributors, (jl_value_t*)tn, NULL);
    if (tags == NULL)
        return; // no contributor this session: the sysimage's methods are not tagged
    size_t l = jl_array_nrows(tags);
    int32_t *d = jl_array_data(tags, int32_t);
    for (size_t i = 0; i < l; i++) {
        size_t world = d[i] < 0 ? 0 : jl_linkage_blob_dep_world(env->image, (size_t)d[i]);
        if (world == 0) {
            env->clean = 0;
            return;
        }
        if (world > env->min_world)
            env->min_world = world;
    }
}

static void contributor_tag_method(jl_methtable_t *mt, jl_method_t *method, int32_t tag) JL_CANSAFEPOINT
{
    struct _typename_tag_contributor_env env = {mt, tag};
    jl_foreach_top_typename_for(_typename_tag_contributor, (jl_value_t*)method->sig, 0, &env);
}

static int32_t contributor_tag_for(jl_method_t *method) JL_NOTSAFEPOINT
{
    return jl_object_in_image((jl_value_t*)method) ? (int32_t)jl_external_blob_index((jl_value_t*)method) : -1;
}

// If every contributor to the typenames of `sig` in `mt` is the image at
// linkage blob `image` or one of its dependencies, the world in which the
// youngest of them was activated, else 0.
JL_DLLEXPORT size_t jl_sig_contributors_world(jl_value_t *sig, jl_methtable_t *mt, size_t image) JL_CANSAFEPOINT
{
    if (image == (size_t)-1)
        return 0;
    // the sysimage's methods are not tagged, and are active from the require world
    struct _typename_check_contributor_env env = {mt, image, jl_require_world, 1};
    int decomposed = jl_foreach_top_typename_for(_typename_check_contributor, sig, 1, &env);
    return decomposed && env.clean ? env.min_world : 0;
}

struct covered_matches_env {
    struct typemap_intersection_env match;
    jl_image_cover_t cover;
    size_t world;
    size_t min_world; // the newest activation world among the covered entries skipped
    int changed;      // the scan stopped at a method that `ml_matches` must return
};

static int covered_entry_active(struct covered_matches_env *closure, jl_typemap_entry_t *ml) JL_NOTSAFEPOINT
{
    size_t min_world = jl_atomic_load_relaxed(&ml->min_world);
    return min_world <= closure->world && closure->world <= jl_atomic_load_relaxed(&ml->max_world) &&
           jl_image_cover_active_method(&closure->cover, ml->func.method);
}

// Skip, without intersecting it, an entry active in `world` whose method the image's own
// compilation saw: one of the image, of a dependency of it, or of the sysimage. Keep the
// entries of any other method, and the entries not active in `world` (replaced, deleted
// or newer), for the intersection with the signature. While the scan is in the bucket of
// `Type{Union{}}`, keep them all: the visitor below then lets the matches there end that
// search as `ml_matches` does (`typemap_bottom_search`).
static int covered_entry_filter(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_NOTSAFEPOINT
{
    struct covered_matches_env *closure = container_of(closure0, struct covered_matches_env, match);
    if (closure0->search_bottom || !covered_entry_active(closure, ml))
        return 1;
    size_t min_world = jl_atomic_load_relaxed(&ml->min_world);
    if (closure->min_world < min_world)
        closure->min_world = min_world;
    return 0;
}

static int covered_matches_visitor(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_CANSAFEPOINT
{
    struct covered_matches_env *closure = container_of(closure0, struct covered_matches_env, match);
    if (closure0->search_bottom && covered_entry_active(closure, ml)) {
        size_t min_world = jl_atomic_load_relaxed(&ml->min_world);
        if (closure->min_world < min_world)
            closure->min_world = min_world;
        typemap_bottom_search(ml, closure0);
        return 1;
    }
    // an entry that the image's compilation did not see, or one not active in `world`,
    // intersects the signature. If it is active, the image's compilation did not see it, and
    // no method is more specific than it or ambiguous with it (no interferences), `ml_matches`
    // returns it (it counts it against `lim` as such), so the matches have changed.
    if (!closure0->search_bottom &&
        jl_atomic_load_relaxed(&ml->min_world) <= closure->world &&
        closure->world <= jl_atomic_load_relaxed(&ml->max_world) &&
        !jl_image_cover_active_method(&closure->cover, ml->func.method) &&
        jl_atomic_load_relaxed(&ml->func.method->interferences)->length == 0)
        closure->changed = 1;
    return 0;
}

// Whether the methods that `ml_matches` would find for `sig` in the worlds `min_world` to
// `world` are exactly those that the compilation of the image at linkage blob `image`
// found: if every method of `mt` that intersects `sig` (as `ml_matches` decides it) in one
// of these worlds is active in all of them, and is a method of the image, of a dependency
// of it, or of the sysimage, the newest world in which one of the methods the scan skipped
// for this was activated (at least `min_world`; those include every method that intersects
// `sig`, and possibly others), else 0. This is `jl_sig_contributors_world` decided per method
// instead of per typename: it intersects `sig` with just the methods of other images, of
// no image, and those not active in `world`, that the scan of `ml_matches` would visit.
// If it returns 0 because the scan met a method that `ml_matches` returns in `world` and that
// the image's compilation did not see, it sets `*changed` (when not NULL): these matches are
// not the ones the image was compiled with.
JL_DLLEXPORT size_t jl_sig_matches_covered_or_changed(jl_value_t *sig, jl_methtable_t *mt, size_t image, size_t min_world, size_t world, int *changed) JL_CANSAFEPOINT
{
    if (changed)
        *changed = 0;
    if (image == (size_t)-1 || min_world == 0 || min_world > world)
        return 0;
    if (world > jl_atomic_load_acquire(&jl_world_counter))
        return 0;
    jl_value_t *unw = jl_unwrap_unionall(sig);
    if (!jl_is_tuple_type(unw) || unw == (jl_value_t*)jl_emptytuple_type || jl_tparam0(unw) == jl_bottom_type)
        return 0;
    if (((jl_datatype_t*)unw)->isdispatchtuple && mt->cache) {
        // a dispatch tuple that `ml_matches` answers from the dispatch cache is a cheaper
        // lookup than this scan (the same test as there)
        jl_typemap_entry_t *entry = mt_find_cache_entry(&mt->cache->cache, (jl_datatype_t*)unw, world, jl_cachearg_offset());
        if (entry && (jl_egal((jl_value_t*)entry->sig, unw) ||
                      jl_atomic_load_relaxed(&entry->min_world) ==
                          jl_atomic_load_relaxed(&typemap_entry_linfo(entry)->def.method->primary_world)))
            return 0;
    }
    struct covered_matches_env env = {
        /* match */ {
            /* fptr / callback */ covered_matches_visitor,
            /* sig */ sig,
            /* vararg type / tparam0 */ sig_vararg_type(sig),
            /* .search_bottom = */ 0,
            // an entry no longer active in `min_world` cannot change the matches in these
            // worlds (`ml_matches` skips it once it has narrowed its range to them)
            /* .min_valid = */ min_world,
            /* .max_valid = */ ~(size_t)0,
            /* .ti = */ NULL,
            /* .env = */ NULL, // no sparams: only whether the intersection is empty
            /* .issubty = */ 0,
            /* .emptiness_only = */ 0, // the same intersection as `ml_matches`
            /* .entry_filter = */ covered_entry_filter,
            /* .lazy_env = */ 1,
        },
        /* .cover = */ {0},
        /* .world = */ world,
        /* .min_world = */ min_world,
        /* .changed = */ 0,
    };
    JL_GC_PUSH1(&env.match.ti);
    // the cover reads the world -> image table, which grows with world_counter_lock held (as
    // during method insertion, a costly intersection in the scan then also holds up method
    // definitions on other threads)
    JL_LOCK(&world_counter_lock);
    int clean = jl_image_cover_try_init(&env.cover, image) &&
        jl_typemap_intersection_visitor(jl_atomic_load_relaxed(&mt->defs), 0, &env.match);
    JL_UNLOCK(&world_counter_lock);
    JL_GC_POP();
    if (!clean && changed)
        *changed = env.changed;
    return clean ? env.min_world : 0;
}

// ---- ext_backinterferences: the activation records of methods ----
// During incremental image building, we keep a record of all interferences that get added to other methods
// against the methods in this new image. When re-activating our methods against our dependencies,
// we can quickly and cheaply skip computing the inferences info by retrieving it from a serialized copy of this.
JL_DLLEXPORT jl_genericmemory_t *jl_ext_backinterferences = NULL;

// Records are made while an incremental image is generated, which saves those of its methods.
static int recording_ext_backinterferences(void) JL_NOTSAFEPOINT
{
    return jl_generating_output() && jl_options.incremental;
}

#ifndef NDEBUG
// Is `m` a method of an image that the record of a method of the image at linkage blob
// `image` covers, that image's dependencies? (What `jl_image_cover_t` tells faster.)
static int method_covered_by_record(jl_method_t *m, size_t image) JL_NOTSAFEPOINT
{
    if (!jl_object_in_image((jl_value_t*)m))
        return 0;
    return jl_linkage_blob_dep_world(image, jl_external_blob_index((jl_value_t*)m)) != 0;
}
#endif

static void record_ext_backinterferences(jl_method_t *method, jl_array_t *record) JL_CANSAFEPOINT
{
    if (jl_ext_backinterferences == NULL)
        jl_ext_backinterferences = (jl_genericmemory_t*)jl_an_empty_memory_any;
    jl_genericmemory_t *newtable = jl_eqtable_put(jl_ext_backinterferences, (jl_value_t*)method, (jl_value_t*)record, NULL);
    if (newtable != jl_ext_backinterferences)
        jl_ext_backinterferences = newtable;
}

JL_DLLEXPORT jl_value_t *jl_get_ext_backinterferences(jl_method_t *method) JL_NOTSAFEPOINT
{
    if (jl_ext_backinterferences == NULL)
        return jl_nothing;
    jl_value_t *record = jl_eqtable_get(jl_ext_backinterferences, (jl_value_t*)method, NULL);
    return record == NULL ? jl_nothing : record;
}

// Is `m`, in the interference set of a method of the image `cover` is for, activating
// with its record, a method of another image the record covers? The methods of the
// activating image itself are not replayed: the image carries their interaction.
static int interference_covered_by_record(jl_method_t *m, const jl_image_cover_t *cover) JL_NOTSAFEPOINT
{
    size_t blob = jl_image_cover_object_blob(cover, (jl_value_t*)m);
    assert((blob != (size_t)-1) == method_covered_by_record(m, cover->image));
    return blob != (size_t)-1 && blob != cover->image;
}

// A necessary condition for a specialization's `specTypes` to intersect a method
// signature, derived once per signature: the lengths, and for some parameter
// positions of the signature a test on the specialization's parameter there that
// costs a few loads and compares. A specialization is nearly always a dispatch tuple
// (concrete types and `Type{X}`), against which these tests are sharp; what they do
// not reject is left to the type intersection. They reject only what has an empty
// intersection with the signature at that position, using that there is no multiple
// inheritance (two `DataType`s intersect only if one has the name of the other among
// its supertypes) and that the values of `Type{X}` are types, which are the instances
// of the kinds (concrete types whose supertype is `AnyType`), and not of a concrete or
// abstract type outside `AnyType`.
enum spec_filter_kind {
    // the concrete type `v`, neither a `Tuple` nor a kind
    SPEC_FILTER_EXACT,
    // a subtype of the `DataType` `v` (with free typevars, perhaps), which is not `Any` and
    // outside `AnyType`
    SPEC_FILTER_SUB,
    // a `Type{Y}`: a type
    SPEC_FILTER_TYPE,
    // a `Type{v}` (as for `SPEC_FILTER_SUB`)
    SPEC_FILTER_TYPE_EQ,
    // a `Type{T}` with `T <: v` (as for `SPEC_FILTER_SUB`)
    SPEC_FILTER_TYPE_SUB,
};
#define SPEC_FILTER_MAXTESTS 6
#define SPEC_FILTER_MAXALTS 8
struct spec_filter_test {
    size_t pos; // of the parameter
    int nalts; // the parameter is a union of these alternatives (or just the one)
    struct {
        enum spec_filter_kind kind;
        jl_datatype_t *v; // rooted by the signature
    } alts[SPEC_FILTER_MAXALTS];
};
struct spec_filter {
    size_t nfixed; // the signature's parameters before its `Vararg`, if any
    int va; // whether it ends in a `Vararg`
    int ntests;
    // when the first test is for a concrete type alone, that type and its position, for a
    // quick check of a concrete parameter there
    jl_value_t *exact;
    size_t exact_pos;
    struct spec_filter_test tests[SPEC_FILTER_MAXTESTS];
};
// rejects nothing
static const struct spec_filter spec_filter_none = {0, 1, 0, NULL, 0};

// The supertype of `dt`, or one with the same type-name if it is not computed yet, or
// NULL while its definition is in progress.
STATIC_INLINE jl_datatype_t *spec_filter_super(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    jl_datatype_t *super = jl_atomic_load_relaxed(&dt->super);
    return super != NULL ? super : jl_typename_super(dt->name);
}

// Whether a supertype of `dt` (or `dt` itself) may be named `tn`.
STATIC_INLINE int spec_filter_has_supername(jl_datatype_t *dt, jl_typename_t *tn) JL_NOTSAFEPOINT
{
    while (1) {
        if (dt->name == tn)
            return 1;
        if (dt == jl_any_type)
            return 0;
        dt = spec_filter_super(dt);
        if (dt == NULL)
            return 1;
    }
}

// Whether `dt` is a concrete type whose instances are not types (not a kind).
STATIC_INLINE int spec_filter_concrete_nonkind(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    if (!dt->isconcretetype)
        return 0;
    jl_datatype_t *super = spec_filter_super(dt);
    return super != NULL && super != jl_anytype_type;
}

// `t` without its outer typevars: the upper bound of what it stands for
static jl_value_t *spec_filter_unwrap(jl_value_t *t) JL_NOTSAFEPOINT
{
    while (jl_is_typevar(t) || jl_is_unionall(t))
        t = jl_is_typevar(t) ? ((jl_tvar_t*)t)->ub : ((jl_unionall_t*)t)->body;
    return t;
}

// Whether `t` is a `DataType` other than `Any`, outside `AnyType`.
static int spec_filter_ordinary(jl_value_t *t) JL_NOTSAFEPOINT
{
    return jl_is_datatype(t) && !jl_datatype_may_contain_types((jl_datatype_t*)t);
}

// The test for `a`, a parameter of a signature or a member of a union there, if any.
static int spec_filter_alt(jl_value_t *a, enum spec_filter_kind *kind, jl_datatype_t **v) JL_NOTSAFEPOINT
{
    if (jl_is_concrete_type(a) && ((jl_datatype_t*)a)->name != jl_tuple_typename) {
        if (!spec_filter_concrete_nonkind((jl_datatype_t*)a))
            return 0;
        *kind = SPEC_FILTER_EXACT;
        *v = (jl_datatype_t*)a;
        return 1;
    }
    a = spec_filter_unwrap(a);
    if (jl_is_typeeq(a)) {
        jl_value_t *y = jl_typeeq_T(a);
        *kind = SPEC_FILTER_TYPE;
        if (jl_is_typevar(y) || jl_is_datatype(y)) {
            jl_value_t *b = spec_filter_unwrap(y);
            if (spec_filter_ordinary(b)) {
                *kind = jl_is_typevar(y) ? SPEC_FILTER_TYPE_SUB : SPEC_FILTER_TYPE_EQ;
                *v = (jl_datatype_t*)b;
            }
        }
        return 1;
    }
    if (spec_filter_ordinary(a)) {
        *kind = SPEC_FILTER_SUB;
        *v = (jl_datatype_t*)a;
        return 1;
    }
    return 0;
}

// The tests for the members of the union `u`, appended to `t`, if every member has one.
static int spec_filter_union(jl_value_t *u, struct spec_filter_test *t) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(u))
        return spec_filter_union(((jl_uniontype_t*)u)->a, t) && spec_filter_union(((jl_uniontype_t*)u)->b, t);
    if (t->nalts == SPEC_FILTER_MAXALTS || !spec_filter_alt(u, &t->alts[t->nalts].kind, &t->alts[t->nalts].v))
        return 0;
    t->nalts++;
    return 1;
}

static void spec_filter_init(struct spec_filter *f, jl_value_t *type) JL_NOTSAFEPOINT
{
    *f = spec_filter_none;
    jl_value_t *sig = jl_unwrap_unionall(type);
    if (!jl_is_tuple_type(sig))
        return;
    size_t np = jl_nparams(sig);
    f->va = jl_is_va_tuple((jl_datatype_t*)sig);
    f->nfixed = np - f->va;
    // the first parameter, usually the type of the function and so the same for every
    // specialization of its methods, last
    for (size_t k = 1; k <= f->nfixed && f->ntests < SPEC_FILTER_MAXTESTS; k++) {
        size_t i = k == f->nfixed ? 0 : k;
        jl_value_t *a = jl_tparam(sig, i);
        struct spec_filter_test *t = &f->tests[f->ntests];
        t->pos = i;
        t->nalts = 0;
        if (!jl_is_concrete_type(a) && jl_is_uniontype(spec_filter_unwrap(a))) {
            if (!spec_filter_union(spec_filter_unwrap(a), t))
                continue;
        }
        else if (spec_filter_alt(a, &t->alts[0].kind, &t->alts[0].v)) {
            t->nalts = 1;
        }
        else {
            continue;
        }
        f->ntests++;
    }
    if (f->ntests > 0 && f->tests[0].nalts == 1 && f->tests[0].alts[0].kind == SPEC_FILTER_EXACT) {
        f->exact = (jl_value_t*)f->tests[0].alts[0].v;
        f->exact_pos = f->tests[0].pos;
    }
}

// Whether a member of the union `x` (or `x` itself) is a `DataType` not named `tn`
// among its supertypes, so that `x` is not a subtype of a type named `tn`.
static int spec_filter_member_lacks(jl_value_t *x, jl_typename_t *tn) JL_NOTSAFEPOINT
{
    while (jl_is_unionall(x))
        x = ((jl_unionall_t*)x)->body;
    if (jl_is_uniontype(x))
        return spec_filter_member_lacks(((jl_uniontype_t*)x)->a, tn) ||
            spec_filter_member_lacks(((jl_uniontype_t*)x)->b, tn);
    return jl_is_datatype(x) && !spec_filter_has_supername((jl_datatype_t*)x, tn);
}

// Whether `s`, a parameter of a specialization without its outer typevars, cannot
// intersect the alternative `k` with `v`.
FORCE_INLINE int spec_filter_alt_rejects(enum spec_filter_kind k, jl_datatype_t *v, jl_value_t *s) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(s)) {
        jl_datatype_t *dt = (jl_datatype_t*)s;
        switch (k) {
        case SPEC_FILTER_EXACT:
            // two concrete types other than tuples are equal only if identical
            if (dt->isconcretetype)
                return s != (jl_value_t*)v;
            return !spec_filter_has_supername(v, dt->name);
        case SPEC_FILTER_SUB:
            return !spec_filter_has_supername(dt, v->name) &&
                (dt->isconcretetype || !spec_filter_has_supername(v, dt->name));
        default:
            // all but `Any`, `AnyType` and the kinds have no instance that is a type
            if (dt->isconcretetype)
                return spec_filter_concrete_nonkind(dt);
            return !jl_datatype_may_contain_types(dt);
        }
    }
    if (jl_is_some_Type(s)) {
        // its values (a single one for `TypeEgal{X}`) are types equal to `X`
        jl_value_t *x = jl_some_Type_T(s);
        switch (k) {
        case SPEC_FILTER_EXACT:
        case SPEC_FILTER_SUB:
            return 1;
        case SPEC_FILTER_TYPE_EQ:
        case SPEC_FILTER_TYPE_SUB:
            // `X` must be a subtype of `v` (equal to an instance of it for `SPEC_FILTER_TYPE_EQ`,
            // and so named alike if it is a `DataType` too)
            while (jl_is_unionall(x))
                x = ((jl_unionall_t*)x)->body;
            if (jl_is_datatype(x))
                return k == SPEC_FILTER_TYPE_EQ ? ((jl_datatype_t*)x)->name != v->name
                                                : !spec_filter_has_supername((jl_datatype_t*)x, v->name);
            if (jl_is_uniontype(x))
                return spec_filter_member_lacks(x, v->name);
            if (jl_is_typevar(x) && k == SPEC_FILTER_TYPE_EQ && v->name != jl_tuple_typename) {
                // one of the types within the bounds of `X`, but not `Union{}`, as an instance of `v` is
                // not (a `Tuple` may be), so the upper bound of `X` is a supertype of that instance
                x = spec_filter_unwrap(x);
                return jl_is_datatype(x) && !spec_filter_has_supername(v, ((jl_datatype_t*)x)->name);
            }
            return 0;
        default:
            return 0;
        }
    }
    return 0;
}

// Whether the parameter `s` of a specialization fails the test `t`.
FORCE_INLINE int spec_filter_param_rejects(const struct spec_filter_test *t, jl_value_t *s) JL_NOTSAFEPOINT
{
    while (jl_is_unionall(s))
        s = ((jl_unionall_t*)s)->body;
    for (int j = 0; j < t->nalts; j++) {
        if (!spec_filter_alt_rejects(t->alts[j].kind, t->alts[j].v, s))
            return 0;
    }
    return 1;
}

// Whether `spec` cannot intersect the signature of the filter `f`.
FORCE_INLINE int spec_filter_rejects(const struct spec_filter *f, jl_value_t *spec) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(spec))
        spec = jl_unwrap_unionall(spec);
    if (!jl_is_datatype(spec) || ((jl_datatype_t*)spec)->name != jl_tuple_typename)
        return 0;
    jl_svec_t *p = ((jl_datatype_t*)spec)->parameters;
    size_t n = jl_svec_len(p);
    if (f->va ? n < f->nfixed : n != f->nfixed) {
        // unless a `Vararg` at the end of `spec` makes up the difference
        if (n == 0 || !jl_is_vararg(jl_svecref(p, n - 1)) || (!f->va && n - 1 > f->nfixed))
            return 1;
    }
    // that `Vararg` may be a parameter tested here: it passes every test
    if (f->exact != NULL && f->exact_pos < n) {
        jl_value_t *s = jl_svecref(p, f->exact_pos);
        if (s != f->exact && jl_is_concrete_type(s))
            return 1;
    }
    for (int k = 0; k < f->ntests; k++) {
        const struct spec_filter_test *t = &f->tests[k];
        if (t->pos < n && spec_filter_param_rejects(t, jl_svecref(p, t->pos)))
            return 1;
    }
    return 0;
}

// The entries of the methods that the filter of the new signature does not reject, among
// those of the cover, if any, that it does not cover: a method that the filter rejects has
// an empty intersection with the new signature.
static int intersect_entry_unfiltered(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_NOTSAFEPOINT
{
    struct matches_env *closure = container_of(closure0, struct matches_env, match);
    if (closure->cover != NULL && !intersect_entry_uncovered(ml, closure0))
        return 0;
    return !spec_filter_rejects(closure->filter, (jl_value_t*)ml->sig);
}

// Calls that pass `Union{}` (an argument of type `Type{Union{}}`) are dispatched to the
// methods of a function written for them, such as `convert(::Type{Union{}}, _...)`, which
// are more specific than any other method on them. A new signature with a `Type{T}`
// parameter (`T <: X`) often meets another signature (a specialization, or a missing
// backedge) only at such calls: where the other has a `Type{S}` (`S <: Y`) with `X` and
// `Y` of unrelated names (neither among the other's supertypes, so that only `Union{}` is
// below both). Their intersection then lies within such a method, if the intersecting
// methods hold one, and the new method changes no dispatch there; whatever that
// intersection is, which can cost far more to compute than to tell.
#define BOTTOM_COVER_MAXPOS 8
struct bottom_cover {
    int state; // 0: not computed yet; 1: computed
    uint8_t mask; // the positions at which a method covers the `Union{}` calls
    jl_datatype_t *bound[BOTTOM_COVER_MAXPOS]; // `X` at those positions
};

// For a parameter `Type{T}` with `T` (or the upper bound of the typevar `T`) a `DataType`
// other than `Any` and outside `AnyType`, that `DataType`; else NULL.
static jl_datatype_t *bottom_cover_bound(jl_value_t *t) JL_NOTSAFEPOINT
{
    t = jl_unwrap_unionall(t);
    if (!jl_is_some_Type(t))
        return NULL;
    t = spec_filter_unwrap(jl_some_Type_T(t));
    return spec_filter_ordinary(t) ? (jl_datatype_t*)t : NULL;
}

// The position, among the bits of `candidates`, of the one `Type{Union{}}` parameter of the
// method signature `sig` when `sig` matches every call of the tuple type `tt` that passes
// `Union{}` there (it has `Any` everywhere else but in the function's position, where it
// has what `tt` has), else 0.
static size_t bottom_cover_pos(jl_value_t *sig, jl_datatype_t *tt, unsigned candidates) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(sig))
        return 0; // a signature with typevars
    jl_datatype_t *s = (jl_datatype_t*)sig;
    size_t nt = jl_nparams(tt), ns = jl_nparams(s);
    if (nt == 0 || ns == 0)
        return 0;
    int tva = jl_is_vararg(jl_tparam(tt, nt - 1));
    int sva = jl_is_vararg(jl_tparam(s, ns - 1));
    size_t sfixed = sva ? ns - 1 : ns;
    if (sva) {
        jl_value_t *va = jl_tparam(s, ns - 1);
        if (jl_unwrap_vararg(va) != (jl_value_t*)jl_any_type || jl_unwrap_vararg_num(va) != NULL)
            return 0;
    }
    // every number of arguments of the calls of `tt` is one that `s` takes
    if (tva ? !sva || sfixed > nt - 1 : (sva ? sfixed > nt : sfixed != nt))
        return 0;
    jl_value_t *f = jl_tparam(s, 0);
    if (f != (jl_value_t*)jl_any_type && !jl_egal(f, jl_tparam(tt, 0)))
        return 0;
    size_t pos = 0;
    for (size_t i = 1; i < sfixed; i++) {
        jl_value_t *x = jl_tparam(s, i);
        if (x == (jl_value_t*)jl_any_type)
            continue;
        if (pos == 0 && i < BOTTOM_COVER_MAXPOS && ((candidates >> i) & 1) &&
                !jl_is_typevar(x) && !jl_is_uniontype(x) && jl_is_typeofbottom_param(x)) {
            pos = i;
            continue;
        }
        return 0;
    }
    return pos;
}

// Fill `bc` for the new signature `type` and its intersecting methods `d`: a method
// counts that is more specific than `type`, as `morespec` tells, or, without `morespec`,
// one that `type` is not more specific than.
static void bottom_cover_init(struct bottom_cover *bc, jl_value_t *type, jl_method_t *const *d, size_t n,
                              const char *morespec) JL_CANSAFEPOINT
{
    bc->state = 1;
    bc->mask = 0;
    jl_value_t *tt = jl_unwrap_unionall(type);
    if (n == 0 || !jl_is_datatype(tt))
        return;
    size_t nt = jl_nparams((jl_datatype_t*)tt);
    unsigned candidates = 0;
    for (size_t p = 1; p < nt && p < BOTTOM_COVER_MAXPOS; p++) {
        jl_datatype_t *b = bottom_cover_bound(jl_tparam(tt, p));
        bc->bound[p] = b;
        if (b != NULL)
            candidates |= 1u << p;
    }
    if (candidates == 0)
        return;
    for (size_t k = 0; k < n && bc->mask != candidates; k++) {
        if (morespec != NULL && !morespec[k])
            continue;
        size_t p = bottom_cover_pos(d[k]->sig, (jl_datatype_t*)tt, candidates & ~bc->mask);
        if (p == 0)
            continue;
        if (morespec == NULL && jl_type_morespecific(type, d[k]->sig))
            continue;
        bc->mask |= 1u << p;
    }
}

// Whether every call that both `type` (whose cover `bc` is) and `other` match passes
// `Union{}` at a position where a method covers those calls.
static int bottom_cover_covers(const struct bottom_cover *bc, jl_value_t *other) JL_NOTSAFEPOINT
{
    jl_value_t *ot = jl_unwrap_unionall(other);
    if (!jl_is_datatype(ot) || ((jl_datatype_t*)ot)->name != jl_tuple_typename)
        return 0;
    size_t no = jl_nparams((jl_datatype_t*)ot);
    for (size_t p = 1; p < no && p < BOTTOM_COVER_MAXPOS; p++) {
        if (!((bc->mask >> p) & 1))
            continue;
        jl_datatype_t *y = bottom_cover_bound(jl_tparam(ot, p));
        jl_datatype_t *x = bc->bound[p];
        if (y != NULL && !spec_filter_has_supername(x, y->name) && !spec_filter_has_supername(y, x->name))
            return 1;
    }
    return 0;
}

struct _typename_invalidate_backedge {
    jl_value_t *type;
    jl_value_t **isect;
    jl_value_t **isect2;
    jl_method_t *const *d;
    size_t n;
    size_t max_world;
    int invalidated;
    const struct spec_filter *filter; // of `type`
    struct bottom_cover bottom; // of `type`, by the methods of `d` it is not more specific than
};

// Whether the intersection of the new signature with the missing backedge `sig` lies
// within a method it is not more specific than.
static int backedge_bottom_covered(struct _typename_invalidate_backedge *env, jl_value_t *sig) JL_CANSAFEPOINT
{
    if (env->n == 0)
        return 0;
    if (!env->bottom.state)
        bottom_cover_init(&env->bottom, env->type, env->d, env->n, NULL);
    if (!env->bottom.mask || !bottom_cover_covers(&env->bottom, sig))
        return 0;
    return 1;
}

static void _typename_invalidate_backedges(jl_typename_t *tn, int explct, void *env0) JL_CANSAFEPOINT
{
    struct _typename_invalidate_backedge *env = (struct _typename_invalidate_backedge*)env0;
    JL_GC_PROMISE_ROOTED(env->type);
    JL_GC_PROMISE_ROOTED(env->isect); // isJuliaType considers jl_value_t** to be a julia object too
    JL_GC_PROMISE_ROOTED(env->isect2); // isJuliaType considers jl_value_t** to be a julia object too
    jl_genericmemory_t *table = (jl_genericmemory_t*)jl_eqtable_get(jl_method_table->backedges, (jl_value_t*)tn, NULL);
    if (table == NULL)
        return;
    _Atomic(jl_value_t*) *tab = (_Atomic(jl_value_t*)*)table->ptr;
    size_t i, na = table->length;
    size_t alive = 0;
    for (i = 0; i < na; i += 2) {
        jl_value_t *backedgetyp = jl_atomic_load_relaxed(&tab[i]);
        jl_value_t *callers = jl_atomic_load_relaxed(&tab[i + 1]);
        if (callers == NULL)
            continue; // empty or deleted slot
        JL_GC_PROMISE_ROOTED(backedgetyp);
        JL_GC_PROMISE_ROOTED(callers);
        int missing = 0;
        if (spec_filter_rejects(env->filter, backedgetyp)) {
            // no intersection
        }
        else if (backedge_bottom_covered(env, backedgetyp)) {
            // the intersection lies within a method the new one is not more specific than,
            // which makes the edge not missing (see below)
        }
        else if (jl_type_intersection2(backedgetyp, (jl_value_t*)env->type, env->isect, env->isect2)) {
            // See if the intersection was actually already fully
            // covered, but that the new method is ambiguous.
            //  -> no previous method: now there is one, need to update the missing edge
            //  -> one+ previously matching method(s):
            //    -> more specific then all of them: need to update the missing edge
            //      -> some may have been ambiguous: now there is a replacement
            //      -> some may have been called: now there is a replacement (also will be detected in the loop later)
            //    -> less specific or ambiguous with any one of them: can ignore the missing edge (not missing)
            //      -> some may have been ambiguous: still are
            //      -> some may have been called: they may be partly replaced (will be detected in the loop later)
            // c.f. `is_replacing`, which is a similar query, but with an existing method match to compare against
            missing = 1;
            for (size_t j = 0; j < env->n; j++) {
                jl_method_t *m = env->d[j];
                JL_GC_PROMISE_ROOTED(m);
                if (jl_subtype(*env->isect, m->sig) || (*env->isect2 && jl_subtype(*env->isect2, m->sig))) {
                    // We now know that there actually was a previous
                    // method for this part of the type intersection.
                    if (!jl_type_morespecific(env->type, m->sig)) {
                        missing = 0;
                        break;
                    }
                }
            }
        }
        *env->isect = *env->isect2 = NULL;
        if (missing) {
            size_t j, l = jl_array_nrows(callers);
            for (j = 0; j < l; j++) {
                jl_code_instance_t *backedge = (jl_code_instance_t*)jl_array_ptr_ref(callers, j);
                JL_GC_PROMISE_ROOTED(backedge);
                invalidate_code_instance(backedge, env->max_world, 0);
                env->invalidated = 1;
                if (_jl_debug_method_invalidation)
                    jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)backedgetyp);
            }
            // remove this entry (cf. `jl_eqtable_pop`)
            jl_gc_write_atomic(table, tab[i], jl_value_t, jl_nothing, relaxed); // clear the key
            jl_gc_write_atomic(table, tab[i + 1], jl_value_t, NULL, relaxed); // and the value
        }
        else {
            alive++;
        }
    }
    if (alive == 0)
        jl_eqtable_pop(jl_method_table->backedges, (jl_value_t*)tn, NULL, NULL);
}

static void invalidate_missing_backedges(struct _typename_invalidate_backedge *env) JL_CANSAFEPOINT
{
    if (!jl_foreach_top_typename_for(_typename_invalidate_backedges, env->type, 1, env)) {
        jl_genericmemory_t *allbackedges = jl_method_table->backedges;
        for (size_t i = 0, n = allbackedges->length; i < n; i += 2) {
            jl_value_t *tn = jl_genericmemory_ptr_ref(allbackedges, i);
            jl_value_t *backedges = jl_genericmemory_ptr_ref(allbackedges, i+1);
            if (tn && tn != jl_nothing && backedges)
                _typename_invalidate_backedges((jl_typename_t*)tn, 0, env);
        }
    }
}

struct invalidate_mt_env {
    struct typemap_intersection_env match; // `match.type` is the new signature
    jl_value_t *const *shadowed; // the shadowed MethodInstances, every `stride`-th of `n`
    size_t n, stride;
    size_t max_world;
};

// Whether a new method that shadows the specialization behind an (intersecting) dispatch
// cache entry can change what that entry returns.
static int mt_cache_entry_shadowed(jl_typemap_entry_t *oldentry, jl_value_t *newentry_sig) JL_CANSAFEPOINT
{
    // if it already matches an existing guardsigs, this is already safe to keep
    size_t i, l;
    for (i = 0, l = jl_svec_len(oldentry->guardsigs); i < l; i++) {
        // see corresponding code in jl_typemap_entry_assoc_exact
        if (jl_subtype(newentry_sig, jl_svecref(oldentry->guardsigs, i)))
            return 0;
    }
    return 1;
}

static void invalidate_mt_cache_entry(jl_typemap_entry_t *oldentry, size_t max_world) JL_CANSAFEPOINT
{
    if (_jl_debug_method_invalidation) {
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)oldentry->func.linfo);
        jl_value_t *loctag = jl_cstr_to_string("invalidate_mt_cache");
        JL_GC_PUSH1(&loctag);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
        JL_GC_POP();
    }
    jl_atomic_store_relaxed(&oldentry->max_world, max_world);
}

static int invalidate_mt_cache_filter(jl_typemap_entry_t *oldentry, struct typemap_intersection_env *closure0) JL_NOTSAFEPOINT
{
    struct invalidate_mt_env *env = container_of(closure0, struct invalidate_mt_env, match);
    jl_value_t *mi = (jl_value_t*)oldentry->func.linfo;
    for (size_t i = 0; i < env->n; i++) {
        if (mi == env->shadowed[i * env->stride])
            return 1;
    }
    return 0;
}

static int invalidate_mt_cache(jl_typemap_entry_t *oldentry, struct typemap_intersection_env *closure0) JL_CANSAFEPOINT
{
    struct invalidate_mt_env *env = container_of(closure0, struct invalidate_mt_env, match);
    if (mt_cache_entry_shadowed(oldentry, closure0->type))
        invalidate_mt_cache_entry(oldentry, env->max_world);
    return 1;
}

// End the entries of the dispatch cache (with `mc->writelock` held) for the `n` MethodInstances
// at each `stride` of `shadowed`, where the new signature `type` intersects them. `stride` is
// 1 for an array of MethodInstances, or 2 for the (MethodInstance, signature) pairs of `deferred`.
static void invalidate_mt_cache_shadowed(jl_methcache_t *mc, jl_value_t *type, jl_value_t *const *shadowed, size_t n, size_t stride, size_t max_world) JL_CANSAFEPOINT
{
    // only entries still valid in the latest world (`max_world == ~0`) are visited
    struct invalidate_mt_env env = {{invalidate_mt_cache, type, sig_vararg_type(type), /* .search_bottom = */ 0,
            /* .min_valid = */ ~(size_t)0, /* .max_valid = */ ~(size_t)0,
            /* .ti = */ NULL, /* .env = */ NULL, /* .issubty = */ 0,
            /* .emptiness_only = */ 1, /* .entry_filter = */ invalidate_mt_cache_filter},
        shadowed, n, stride, max_world};
    JL_GC_PUSH2(&env.match.env, &env.match.ti);
    jl_typemap_intersection_visitor(jl_atomic_load_relaxed(&mc->cache), jl_cachearg_offset(), &env.match);
    JL_GC_POP();
}

// Apply the dispatch cache invalidations that methods activated together in one world
// recorded instead of applying.
void jl_method_table_invalidate_deferred(jl_array_t *deferred, size_t max_world) JL_CANSAFEPOINT
{
    // `deferred` holds (shadowed MethodInstance, new signature) pairs, those of each new
    // method together
    size_t i, j, n = jl_array_nrows(deferred) / 2;
    if (n == 0)
        return;
    jl_value_t *const *pairs = jl_array_ptr_data(deferred);
    jl_methcache_t *mc = jl_method_table->cache;
    JL_LOCK(&mc->writelock);
    for (i = 0; i < n; i = j) {
        jl_value_t *type = pairs[2 * i + 1];
        for (j = i + 1; j < n && pairs[2 * j + 1] == type; j++)
            ;
        invalidate_mt_cache_shadowed(mc, type, &pairs[2 * i], j - i, 2, max_world);
    }
    JL_UNLOCK(&mc->writelock);
}

struct disable_mt_env {
    jl_method_t *replaced;
    size_t max_world;
};
static int disable_mt_cache(jl_typemap_entry_t *oldentry, void *closure0)
{
    struct disable_mt_env *env = (struct disable_mt_env*)closure0;
    if (jl_atomic_load_relaxed(&oldentry->max_world) < ~(size_t)0)
        return 1;
    jl_method_t *m = oldentry->func.linfo->def.method;
    if (m == env->replaced)
        jl_atomic_store_relaxed(&oldentry->max_world, env->max_world);
    return 1;
}

static int typemap_search(jl_typemap_entry_t *entry, void *closure)
{
    if ((void*)(entry->func.method) == *(jl_method_t**)closure) {
        *(jl_typemap_entry_t**)closure = entry;
        return 0;
    }
    return 1;
}

static jl_typemap_entry_t *do_typemap_search(jl_methtable_t *mt JL_PROPAGATES_ROOT, jl_method_t *method) JL_CANSAFEPOINT
{
    jl_value_t *closure = (jl_value_t*)(method);
    if (jl_typemap_visitor(jl_atomic_load_relaxed(&mt->defs), typemap_search, &closure))
        jl_error("method not in method table");
    return (jl_typemap_entry_t *)closure;
}

static void _method_table_invalidate(jl_methcache_t *mc, void *env0) JL_CANSAFEPOINT
{
    // drop this method from mc->cache
    // Insertions relink the lists of mc->cache in place, under this lock alone. Walk them without
    // it, and the walk may end early, leaving a deleted method to be called still.
    JL_LOCK(&mc->writelock);
    jl_typemap_visitor(jl_atomic_load_relaxed(&mc->cache), disable_mt_cache, env0);
    JL_UNLOCK(&mc->writelock);
}

static int invalidate_deleted_dispatch(jl_typemap_entry_t *deleted, size_t max_world) JL_CANSAFEPOINT;

// Invalidate everything compiled against `replaced`. `deleted` is its method table
// entry when the method is being removed outright, or NULL when it is being
// replaced by one with the same signature.
static void jl_method_table_invalidate(jl_method_t *replaced, size_t max_world, jl_typemap_entry_t *deleted) JL_CANSAFEPOINT
{
    assert(!replaced->is_for_opaque_closure);
    assert(jl_atomic_load_relaxed(&jl_world_counter) == max_world);
    // Invalidate the backedges
    int invalidated = 0;
    jl_value_t *specializations = jl_atomic_load_relaxed(&replaced->specializations);
    JL_GC_PUSH1(&specializations);
    if (!jl_is_svec(specializations))
        specializations = (jl_value_t*)jl_svec1(specializations);
    size_t i, l = jl_svec_len(specializations);
    for (i = 0; i < l; i++) {
        jl_method_instance_t *mi = (jl_method_instance_t*)jl_svecref(specializations, i);
        if ((jl_value_t*)mi != jl_nothing) {
            invalidated = 1;
            invalidate_backedges(mi, max_world, "jl_method_table_disable");
        }
    }

    jl_methtable_t *mt = jl_method_get_table(replaced);
    struct disable_mt_env mt_cache_env;
    mt_cache_env.max_world = max_world;
    mt_cache_env.replaced = replaced;
    _method_table_invalidate(mt->cache, &mt_cache_env);
    if (deleted) {  // xref #63224; ambiguous callees may not leave backedges, so scan the signature edges too
        jl_value_t *isect = NULL, *isect2 = NULL;
        JL_GC_PUSH2(&isect, &isect2);
        jl_methcache_t *mc = jl_method_table->cache;
        JL_LOCK(&mc->writelock);
        struct _typename_invalidate_backedge typename_env = {(jl_value_t*)replaced->sig, &isect, &isect2, NULL, 0, max_world, 0, &spec_filter_none};
        invalidate_missing_backedges(&typename_env);
        JL_UNLOCK(&mc->writelock);
        JL_GC_POP();
        invalidated |= typename_env.invalidated;
        invalidated |= invalidate_deleted_dispatch(deleted, max_world);
    }
    JL_GC_POP();
    if (invalidated && _jl_debug_method_invalidation) {
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)replaced);
        jl_value_t *loctag = jl_cstr_to_string("jl_method_table_disable");
        JL_GC_PUSH1(&loctag);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
        JL_GC_POP();
    }
}

static int erase_method_backedges(jl_typemap_entry_t *def, void *closure) JL_CANSAFEPOINT
{
    jl_method_t *method = def->func.method;
    JL_LOCK(&method->writelock);
    jl_value_t *specializations = jl_atomic_load_relaxed(&method->specializations);
    if (jl_is_svec(specializations)) {
        size_t i, l = jl_svec_len(specializations);
        for (i = 0; i < l; i++) {
            jl_method_instance_t *mi = (jl_method_instance_t*)jl_svecref(specializations, i);
            if ((jl_value_t*)mi != jl_nothing) {
                jl_gc_write(mi, mi->backedges, jl_array_t, NULL);
            }
        }
    }
    else {
        jl_method_instance_t *mi = (jl_method_instance_t*)specializations;
        jl_gc_write(mi, mi->backedges, jl_array_t, NULL);
    }
    JL_UNLOCK(&method->writelock);
    return 1;
}

static int erase_all_backedges(jl_methtable_t *mt, void *env) JL_CANSAFEPOINT
{
    return jl_typemap_visitor(jl_atomic_load_relaxed(&mt->defs), erase_method_backedges, env);
}

JL_DLLEXPORT void jl_disable_new_worlds(void) JL_CANSAFEPOINT
{
    if (jl_generating_output())
        jl_error("Disabling Method changes is not possible when generating output.");
    JL_LOCK(&world_counter_lock);
    jl_atomic_store_relaxed(&allow_new_worlds, 0);
    JL_UNLOCK(&world_counter_lock);
    jl_array_t *mod_array = jl_get_loaded_modules();
    JL_GC_PUSH1(&mod_array);
    jl_foreach_reachable_mtable(erase_all_backedges, mod_array, (void*)NULL);

    JL_LOCK(&jl_method_table->cache->writelock);
    jl_gc_write(jl_method_table, jl_method_table->backedges, jl_genericmemory_t, (jl_genericmemory_t*)jl_an_empty_memory_any);
    JL_UNLOCK(&jl_method_table->cache->writelock);
    JL_GC_POP();
}

JL_DLLEXPORT void jl_method_table_disable(jl_method_t *method) JL_CANSAFEPOINT
{
    // The image being generated cannot carry a deletion: the method's own image
    // keeps it, and the activation records of the methods defined meanwhile would
    // vouch for a method table without it. So refuse before touching anything.
    if (jl_options.incremental && jl_generating_output())
        jl_error("Method deletion is not possible during Module precompile.");
    jl_methtable_t *mt = jl_method_get_table(method);
    JL_LOCK(&world_counter_lock);
    if (!jl_atomic_load_relaxed(&allow_new_worlds))
        jl_error("Method changes have been disabled via a call to disable_new_worlds.");
    // the entry stays in the table while we hold world_counter_lock (see jl_method_table_activate_with_record)
    jl_typemap_entry_t *methodentry = do_typemap_search(mt, method);
    int enabled = jl_atomic_load_relaxed(&methodentry->max_world) == ~(size_t)0;
    if (enabled) {
        // Narrow the world age on the method to make it uncallable
        size_t world = jl_atomic_load_relaxed(&jl_world_counter);
        assert(method == methodentry->func.method);
        jl_atomic_store_relaxed(&method->dispatch_status, 0);
        jl_atomic_store_relaxed(&methodentry->max_world, world);
        jl_method_table_invalidate(method, world, methodentry);
        contributor_tag_method(mt, method, -1); // a deletion is a contributor of no image
        jl_atomic_store_release(&jl_world_counter, world + 1);
    }
    JL_UNLOCK(&world_counter_lock);
    if (!enabled)
        jl_errorf("Method of %s already disabled", jl_symbol_name(method->name));
}

static int has_key(jl_genericmemory_t *keys, jl_value_t *key)
{
    for (size_t l = keys->length, i = 0; i < l; i++) {
        jl_value_t *k = jl_genericmemory_ptr_ref(keys, i);
        if (k == NULL)
            return 0;
        if (jl_genericmemory_ptr_ref(keys, i) == key)
            return 1;
    }
    return 0;
}

// Check if m2 is in m1's interferences set, which means !morespecific(m1, m2)
// for two methods that were at any point live in the same table at the same time
// over some type-intersection
static int method_in_interferences(jl_method_t *m2, jl_method_t *m1)
{
    return has_key(jl_atomic_load_relaxed(&m1->interferences), (jl_value_t*)m2);
}

// Find the index of a method in the method match array
static int find_method_in_matches(jl_array_t *t, jl_method_t *method)
{
    size_t len = jl_array_nrows(t);
    for (size_t i = 0; i < len; i++) {
        jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(t, i);
        if (matc->method == method)
            return i;
    }
    return -1;
}

// Whether `target_method` is morespecific than `start_method`, and has an type-intersection
static int method_morespecific_recorded(jl_method_t *target_method, jl_method_t *start_method) JL_CANSAFEPOINT
{
    if (target_method == start_method)
        return 0;
    int result = method_in_interferences(target_method, start_method) &&
                 !method_in_interferences(start_method, target_method);
    //// Expensive cross-check: the recorded relation must agree with ground truth
    //// for every intersecting pair.
    //assert(result == jl_method_morespecific(target_method, start_method) ||
    //       jl_has_empty_intersection(target_method->sig, start_method->sig) ||
    //       jl_has_empty_intersection(start_method->sig, target_method->sig));
    assert(!result || !(jl_atomic_load_relaxed(&target_method->dispatch_status) & METHOD_SIG_NO_LOSERS));
    return result;
}

// Whether `m2` is admissible as a cover of `m`: reported in the match list,
// strictly morespecific than `m` (a one-directional recorded edge), and
// already finalized by the sort, so that a method still tangled in the cycle
// being resolved cannot serve as a cover.
static int admissible_cover(jl_method_t *m, jl_method_t *m2, jl_array_t *t, arraylist_t *visited)
{
    if (m2 == NULL)
        return 0;
    if (jl_atomic_load_relaxed(&m2->dispatch_status) & METHOD_SIG_NO_LOSERS)
        return 0; // not strictly morespecific than anything
    int idx = find_method_in_matches(t, m2);
    if (idx < 0)
        return 0;
    if (method_in_interferences(m, m2))
        return 0; // mutually ambiguous, so not a dominator
    if (visited->items[idx] != (void*)1)
        return 0; // not finalized yet (part of the same SCC cycle, handled by ambiguity later)
    return 1;
}

// Whether `ti` is contained in the union of the signatures of the `n` methods
// in `ms` (trivially false for an empty list).
static int union_of_sigs_covers(jl_value_t *ti, jl_method_t **ms, size_t n) JL_CANSAFEPOINT
{
    if (n == 0)
        return 0;
    arraylist_t sigs;
    arraylist_new(&sigs, n);
    for (size_t i = 0; i < n; i++)
        arraylist_push(&sigs, (void*)ms[i]->sig);
    jl_value_t *u = NULL;
    JL_GC_PUSH1(&u);
    u = jl_type_union((jl_value_t**)sigs.items, sigs.len);
    arraylist_free(&sigs);
    int result = jl_subtype(ti, u);
    JL_GC_POP();
    return result;
}

// About to remove match `D` (matching the query over `ti`), which the
// strictly-morespecific `covers` jointly contain, so `D` can never be selected
// there. But removing `D` also removes it as evidence against `S` being selected:
// `S` stays visibly unselectable at a point only while some reported match
// that `S` does not beat still applies there, whether `D` was strictly beating
// `S` or merely unordered with it. Check that this holds at every point of
// `ti` ∩ `S` for the given `S` (using the query ∩ `S` in place of `S`).
//
// Since the covers jointly contain `ti`, some cover applies at any such point,
// and a cover applying at a point of `S`'s region intersects `S` there. So if
// `S` beats none of the covers, whichever cover applies also blocks `S`, and
// the transfer is automatic. Only when `S` strictly beats some cover -- a
// directed specificity cycle through `D` -- can a point be left where every
// applicable cover is beaten by `S`: then require the union of the covers that
// `S` does not beat to contain the region where `D` was the witness (test
// `AmbigTransferRegion` requires the region check; `AmbigCycle3` fails if the
// cycle is ignored altogether). A cover need not survive into the report
// itself: its own removal was subject to this same check against covers
// finalized before it, so by induction a reported blocker exists at every
// point it took over.
static int check_blocker_transfer(jl_value_t *ti, jl_value_t *ti_S, jl_method_t *S, jl_method_t **covers, size_t ncovers) JL_CANSAFEPOINT
{
    size_t j;
    for (j = 0; j < ncovers; j++) {
        if (method_morespecific_recorded(S, covers[j]))
            break;
    }
    if (j == ncovers)
        return 1;
    int result = 0;
    jl_value_t *region = NULL;
    JL_GC_PUSH1(&region);
    region = jl_type_intersection(ti, ti_S);
    if (region == jl_bottom_type) {
        // D was never a witness of S within the query, so S doesn't block its removal
        result = 1;
    }
    else {
        arraylist_t blockers;
        arraylist_new(&blockers, 0);
        for (j = 0; j < ncovers; j++) {
            // a cover that S does not beat blocks S, whether it is strictly
            // morespecific than S or merely unordered with it
            if (method_in_interferences(covers[j], S))
                arraylist_push(&blockers, (void*)covers[j]);
        }
        result = union_of_sigs_covers(region, (jl_method_t**)blockers.items, blockers.len);
        arraylist_free(&blockers);
    }
    JL_GC_POP();
    return result;
}

// About to remove match `D`, which the strictly-morespecific `covers` dominate
// over all of its region `ti`, so `D` can never be selected there.
// But dominance alone is not enough to remove it, because every member of a
// specificity cycle is dominated by another member: removing them all on that
// basis would delete the cycle and report the call as unambiguous (test
// `AmbigCycle3`). And removing `D` also removes it as a witness: a match `S`
// that `D` was unordered with needs `D` present to stay unselectable. Since
// selection requires beating every applicable match, the removal would turn
// an ambiguous call into apparently a resolved one (test `AmbigNoBeatAll`).
// Both obligations transfer to the covers under the same pointwise rule.
static int check_dominance_transfer(jl_method_t *D, jl_value_t *ti, jl_method_t **covers, size_t ncovers, jl_array_t *t) JL_CANSAFEPOINT
{
    // First, the matches D was unordered with. Both members of such a pair
    // record each other, so D's own interference set is enough to enumerate
    // them.
    // (n.b. even with `!include_ambiguous`, where D is dropped either way, this
    // scan is still needed to compute *has_ambiguity: usually a surviving S
    // re-reports the same pair from `check_fully_ambiguous`, but S can be
    // exempt from that scan -- notably when S is the minmax method, which the
    // sort never visits -- leaving this check as the only witness of the pair
    // when D's only cover is a match that S beats (test `AmbigMinmaxPartner`))
    jl_genericmemory_t *interferences = jl_atomic_load_relaxed(&D->interferences);
    JL_GC_PUSH1(&interferences);
    for (size_t i = 0; i < interferences->length; i++) {
        jl_method_t *S = (jl_method_t*)jl_genericmemory_ptr_ref(interferences, i);
        if (S == NULL)
            continue;
        if (!method_in_interferences(D, S))
            continue; // S is morespecific than D, so D was not blocking it
        int idx = find_method_in_matches(t, S);
        if (idx < 0)
            continue;
        jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(t, idx);
        if (!check_blocker_transfer(ti, (jl_value_t*)matc->spec_types, S, covers, ncovers)) {
            JL_GC_POP();
            return 0;
        }
    }
    JL_GC_POP();
    // Next, the methods `D` was beating: those stay unselectable through the
    // covers by the same rule.
    //
    // If D is not strictly morespecific than anything it intersects
    // (METHOD_SIG_NO_LOSERS), it was beating nobody and there is nothing more to
    // transfer: the removal is silent (as a fast-path).
    if (jl_atomic_load_relaxed(&D->dispatch_status) & METHOD_SIG_NO_LOSERS)
        return 1;
    size_t len = jl_array_nrows(t);
    for (size_t i = 0; i < len; i++) {
        jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(t, i);
        jl_method_t *S = matc->method;
        if (S == D)
            continue;
        // An S that beats nothing can never strictly beat a cover, so its
        // blocking transfers automatically (as a fast-path)
        if (jl_atomic_load_relaxed(&S->dispatch_status) & METHOD_SIG_NO_LOSERS)
            continue;
        if (!method_morespecific_recorded(D, S))
            continue;
        if (!check_blocker_transfer(ti, (jl_value_t*)matc->spec_types, S, covers, ncovers))
            return 0;
    }
    return 1;
}

// Check if some morespecific method (or a union of them) covers the given
// type intersection, meaning this match can never be the dispatch winner and
// can be removed from the returned matches without any dispatch noticing. When the
// removal would not go unnoticed after all (`check_dominance_transfer` fails), because
// the covering relation is entangled in a specificity cycle or because this
// match was blocking another match, sets *has_ambiguity; in that case the match
// is only reported as covered when `include_ambiguous` is false, so that
// ambiguity-reporting consumers still see it.
//
// The return value certifies whether to drop m from the reported matches.
static int check_interferences_covers(jl_method_t *m, jl_value_t *ti, jl_array_t *t, arraylist_t *visited, jl_method_t *minmaxm, int include_ambiguous, int *has_ambiguity) JL_CANSAFEPOINT
{
    // Outcome of the cover analysis for one match `m` over its region `ti`, in
    // increasing strength -- each step of the analysis only ever raises it:
    enum {
        COVER_NONE = 0,      // no strictly-morespecific cover contains ti: m may still be selectable
        COVER_AMBIGUOUS = 1, // covers contain ti (so m can never win) but could not take over the
                             // roles m had in the sort, so the apparent ambiguity is real
        COVER_CERTIFIED = 2, // covers contain ti and took over m's roles: dropping m is silent
    } status = COVER_NONE;

    // Optimization: when ambiguity is already known and the caller does not want ambiguous
    // matches reported, m is dropped either way, so skip the transfer proofs.
    int prove_transfer = include_ambiguous || !*has_ambiguity;

    // The minmax method contains every match's region, is reported unconditionally,
    // and is pre-finalized, so whenever it strictly beats `m` it is an admissible cover:
    // probe it directly before scanning the interference set in storage order.
    int probed_minmax = 0;
    if (minmaxm != NULL && method_morespecific_recorded(minmaxm, m) &&
        jl_subtype(ti, (jl_value_t*)minmaxm->sig)) {
        probed_minmax = 1;
        // m can never win dispatch here.
        // Drop m if minmaxm also takes over the roles m had in the sort:
        // a specificity cycle may lead back from a cover to a method that only
        // m beat, or m may be the last match blocking another one, and either
        // way the apparent ambiguity is real.
        if (prove_transfer && !check_dominance_transfer(m, ti, &minmaxm, 1, t))
            status = COVER_AMBIGUOUS;
        else
            return 1; // COVER_CERTIFIED
    }
    // Scan the interference set: each admissible cover (recorded
    // strictly-morespecific interference the sort has already finalized) is
    // both attempted as a single cover of ti and collected for the union check
    // below. (The transfer obligations are the same as for the minmax probe
    // above.)
    arraylist_t covers;
    arraylist_new(&covers, 0);
    jl_genericmemory_t *interferences = jl_atomic_load_relaxed(&m->interferences);
    JL_GC_PUSH1(&interferences);
    for (size_t i = 0; status != COVER_CERTIFIED && i < interferences->length; i++) {
        jl_method_t *m2 = (jl_method_t*)jl_genericmemory_ptr_ref(interferences, i);
        if (!admissible_cover(m, m2, t, visited))
            continue;
        arraylist_push(&covers, (void*)m2);
        if (probed_minmax && m2 == minmaxm)
            continue; // its transfer already failed above
        if (!jl_subtype(ti, (jl_value_t*)m2->sig))
            continue;
        status = (prove_transfer && !check_dominance_transfer(m, ti, &m2, 1, t)) ?
                 COVER_AMBIGUOUS : COVER_CERTIFIED;
    }
    JL_GC_POP();
    // No single morespecific method certified covering ti, but a union of them
    // may (e.g. several methods each covering one component of a Union-typed
    // argument). Whether such a union really certifies the removal is left to
    // `check_dominance_transfer` again: a cover may be tangled in a specificity
    // cycle that leads back to `m`, or may fail to block what `m` was blocking
    // (test `AmbigUnionCycle`).
    if (status != COVER_CERTIFIED && covers.len > 1 &&
        union_of_sigs_covers(ti, (jl_method_t**)covers.items, covers.len)) {
        status = (prove_transfer &&
                  !check_dominance_transfer(m, ti, (jl_method_t**)covers.items, covers.len, t)) ?
                 COVER_AMBIGUOUS : COVER_CERTIFIED;
    }
    arraylist_free(&covers);
    if (status == COVER_AMBIGUOUS) {
        // Some cover, or the union of the covers, dominated m over all of ti,
        // but none of them could take over the roles m had in the sort: the
        // apparent ambiguity is real. Per the contract above, the dominated m
        // is still dropped when `!include_ambiguous`, but kept as a witness
        // when ambiguity-reporting consumers need to see it.
        *has_ambiguity = 1;
        return !include_ambiguous;
    }
    return status == COVER_CERTIFIED;
}

static int check_fully_ambiguous(jl_method_t *m, jl_value_t *ti, jl_array_t *t, int include_ambiguous, int *has_ambiguity) JL_CANSAFEPOINT
{
    if (include_ambiguous && *has_ambiguity)
        return 0; // this can only compute *has_ambiguity, which is already known
    int result = 0;
    jl_value_t *region = NULL;
    jl_genericmemory_t *interferences = jl_atomic_load_relaxed(&m->interferences);
    JL_GC_PUSH2(&interferences, &region);
    for (size_t i = 0; i < interferences->length; i++) {
        jl_method_t *m2 = (jl_method_t*)jl_genericmemory_ptr_ref(interferences, i);
        if (m2 == NULL)
            continue;
        int idx = find_method_in_matches(t, m2);
        if (idx < 0)
            continue;
        if (!method_in_interferences(m, m2))
            continue;
        if (!*has_ambiguity) {
            jl_method_match_t *matc2 = (jl_method_match_t*)jl_array_ptr_ref(t, idx);
            // A match's region can lose a constraint its signature imposes
            // (the diagonal `T` of `(::Type{T}, ::T) where T`), so intersect
            // both regions with both signatures to try to eliminate the
            // intersection before setting the (potentially costly) ambiguity flag.
            // Start with `m2->sig`: intersecting the two regions first can give a
            // `Union` of variables whose bounds mention many outer variables, and
            // intersecting that with a signature with dependent bounds is very
            // slow (#65566).
            region = jl_type_intersection(ti, (jl_value_t*)m2->sig);
            if (region != jl_bottom_type)
                region = jl_type_intersection(region, (jl_value_t*)matc2->spec_types);
            if (region != jl_bottom_type)
                region = jl_type_intersection(region, (jl_value_t*)m->sig);
            if (region == jl_bottom_type) {
                // The pair is recorded as overlapping, but not anywhere inside
                // this query, so nothing here can dispatch ambiguously between
                // them. Nor can `m2` cover `ti`, which it does not even
                // intersect, so there is nothing else to do with this partner.
                continue;
            }
            *has_ambiguity = 1;
        }
        if (include_ambiguous)
            break; // the rest of the scan could only set *has_ambiguity again
        if (jl_subtype(ti, m2->sig)) {
            result = 1;
            break;
        }
    }
    JL_GC_POP();
    return result;
}



// State of one activation shared by its passes over the intersecting methods.
struct activate_env {
    size_t max_world;
    size_t interferences_max; // of the new method's interference set
    int dispatch_bits; // of the new method
    int invalidated;
    const char *why; // the `_jl_debug_method_invalidation` tag
    const struct spec_filter *filter; // of the new or deleted signature
    struct bottom_cover bottom; // of the new signature, by the intersecting methods more specific than it
};

// The specializations of `m`: `*specs` receives `m->specializations`, which keeps
// the returned slots alive; each of the `l` slots at `*data` is a MethodInstance or `nothing`.
static size_t method_specializations(jl_method_t *m, jl_value_t **specs, _Atomic(jl_method_instance_t*) **data) JL_NOTSAFEPOINT
{
    *specs = jl_atomic_load_relaxed(&m->specializations);
    if (jl_is_svec(*specs)) {
        *data = (_Atomic(jl_method_instance_t*)*)jl_svec_data(*specs);
        return jl_svec_len(*specs);
    }
    *data = (_Atomic(jl_method_instance_t*)*)specs;
    return 1;
}

// Invalidate what the new or deleted method `type` changes for `mi`, a specialization of the
// not more specific `m` among the intersecting methods `d`: its dispatch backedges,
// and its own dispatch if `replaced_dispatch`, which also queues it in `oldmi` (if any).
static void invalidate_specialization(struct activate_env *env, jl_method_instance_t *mi, jl_value_t *type, jl_method_t *m,
                                      jl_method_t *const *d, size_t n, int replaced_dispatch, char ambig, char *morespec,
                                      jl_array_t *oldmi) JL_CANSAFEPOINT
{
    // call invalidate_backedges(mi, max_world, "jl_method_table_insert"), but ignore invoke-type edges
    int invalidatedmi = _invalidate_dispatch_backedges(mi, type, m, d, n, replaced_dispatch, ambig, env->max_world, morespec);
    if (replaced_dispatch) {
        // found that this specialization's dispatch got replaced by the new method
        jl_atomic_store_relaxed(&mi->dispatch_status, 0);
        if (oldmi)
            jl_array_ptr_1d_push(oldmi, (jl_value_t*)mi);
    }
    if (_jl_debug_method_invalidation && invalidatedmi) {
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)mi);
        jl_value_t *loctag = jl_cstr_to_string(env->why);
        JL_GC_PUSH1(&loctag);
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
        JL_GC_POP();
    }
    env->invalidated |= invalidatedmi;
}

// Invalidate what the new or deleted method `type` changes for `mi`, a specialization of
// the not more specific `m`, if they intersect.
static NOINLINE void invalidate_specialization_dispatch(struct activate_env *env, jl_method_instance_t *mi, jl_value_t *type, jl_method_t *m,
                                                        jl_method_t *const *d, size_t n, char ambig, char *morespec,
                                                        jl_array_t *oldmi) JL_CANSAFEPOINT
{
    if (n > 0 && morespec != NULL) {
        if (!env->bottom.state)
            bottom_cover_init(&env->bottom, type, d, n, morespec);
        if (env->bottom.mask && bottom_cover_covers(&env->bottom, mi->specTypes)) {
            // the intersection lies within a method more specific than the new one, which
            // `is_replacing` finds, so the new method replaces no dispatch of `mi`
            invalidate_specialization(env, mi, type, m, d, n, 0, ambig, morespec, oldmi);
            return;
        }
    }
    jl_value_t *isect = NULL;
    jl_value_t *isect2 = NULL;
    JL_GC_PUSH2(&isect, &isect2);
    if (jl_type_intersection2(type, mi->specTypes, &isect, &isect2)) {
        // Replacing a method--see if this really was the selected method previously
        // over the intersection (not ambiguous) and the new method will be selected now (morespec).
        // TODO: this only checks pair-wise for ambiguities, but the ambiguities could arise from the interaction of multiple methods
        // and thus might miss a case where we introduce an ambiguity between`.u two existing methods
        // We could instead work to sort this into 3 groups `morespecific .. ambiguous .. lesspecific`, with `type` in ambiguous,
        // such that everything in `morespecific` dominates everything in `ambiguous`, and everything in `ambiguous` dominates everything in `lessspecific`
        // And then compute where each isect falls, and whether it changed group--necessitating invalidation--or not.
        int replaced_dispatch = is_replacing(ambig, type, m, d, n, isect, isect2, morespec);
        invalidate_specialization(env, mi, type, m, d, n, replaced_dispatch, ambig, morespec, oldmi);
    }
    // TODO: do we have any interesting cases left where isect3 is useful
    //jl_value_t *isect3 = NULL;
    //jl_value_t *isect4 = NULL;
    //jl_value_t *isect5 = NULL;
    //JL_GC_PUSH3(&isec3, &isect4, &isect5);
    //isect3 = jl_type_intersection(m->sig, (jl_value_t*)mi->specTypes);
    //jl_type_intersection2(type, isect3, &isect4, &isect5);
    //if (!jl_types_equal(isect, isect4) && (!isect2 || !jl_types_equal(isect2, isect4)) &&
    //    (!isect5 || (!jl_types_equal(isect, isect5) && (!isect2 || !jl_types_equal(isect2, isect5))))) {
    //    jl_(type);
    //    jl_(mi->specTypes);
    //    jl_(m->sig);
    //}
    //JL_GC_POP();
    JL_GC_POP();
}

// Invalidate the specializations of `m`, not more specific than `type`, whose dispatch
// the new or deleted method `type` changes, given the other intersecting methods `d`
// (none for a deletion, so that every specialization within `type` counts as replaced).
// Most do not intersect `type`, which the filter of `type` tells for most of those.
static void invalidate_method_dispatch(struct activate_env *env, jl_method_t *m, jl_value_t *type,
                                       jl_method_t *const *d, size_t n, char ambig, char *morespec,
                                       jl_array_t *oldmi) JL_CANSAFEPOINT
{
    jl_value_t *specs = NULL;
    jl_method_instance_t *intersecting = NULL;
    JL_GC_PUSH2(&specs, &intersecting);
    _Atomic(jl_method_instance_t*) *data;
    size_t l = method_specializations(m, &specs, &data);
    const struct spec_filter *filter = env->filter;
    jl_value_t *nothing = jl_nothing;
    for (size_t i = 0; i < l; i++) {
        jl_method_instance_t *mi = jl_atomic_load_relaxed(&data[i]);
        if ((jl_value_t*)mi == nothing)
            continue;
        if (!spec_filter_rejects(filter, mi->specTypes)) {
            intersecting = mi;
            invalidate_specialization_dispatch(env, intersecting, type, m, d, n, ambig, morespec, oldmi);
        }
    }
    JL_GC_POP();
}

// The activation of `method` over `d`, the `n` methods intersecting it: settle the
// specificity of each pair, given in `morespec` and `ambigs` for the first `nknown`
// methods (replayed from a record) and computed into them for the rest, which are
// recorded with `newrecord` when they are methods of images not more specific than
// the new one, while a method of an image completes the record of each scanned
// method of no image that it is not more specific than; update both interference
// sets and the NO_LOSERS bits; and invalidate the specializations of each not more
// specific method whose dispatch the new method changes. Returns the new method's
// interference set, `interferences` extended.
static jl_genericmemory_t *activate_against_methods(struct activate_env *env, jl_method_t *method, jl_value_t *type,
                                                     jl_method_t *const *d, size_t n, char *morespec, char *ambigs, size_t nknown,
                                                     jl_array_t *subtypes, jl_genericmemory_t *interferences, jl_array_t *oldmi,
                                                     jl_array_t *newrecord) JL_CANSAFEPOINT
{
    JL_GC_PUSH1(&interferences);
    size_t j;
    // Compute the morespec and ambig values not given upfront: is old m more specific than
    // the new method, and if not, is there an ambiguity between them (neither is more specific)?
    // The scan that found m has tested whether the new signature is a subtype of m's.
    for (j = nknown; j < n; j++) {
        uint8_t sub = jl_unbox_uint8(jl_array_ptr_ref(subtypes, j - nknown));
        int newmore;
        morespec[j] = (char)jl_type_morespecific_both(d[j]->sig, type, (sub & SCAN_NEW_SUBTYPE) != 0,
                (sub & SCAN_NEW_SUBTYPE) ? (sub & SCAN_OLD_SUBTYPE) != 0 : -1, &newmore);
        ambigs[j] = !morespec[j] && !newmore;
    }
    // `d` has no duplicates, so a duplicate key can only be one of the entries
    // already present at loop entry (a precompile re-activation, or a replayed
    // record); for a freshly defined method the set starts empty and the probe
    // would be a guaranteed-miss linear scan of the growing set.
    int check_dup_key = interferences->length > 0;
    // This method, when of an image, is what the record of each scanned method of
    // no image it does not beat would have held had this image been loaded when
    // that method activated: that record is completed with it below.
    int completing = n > nknown && recording_ext_backinterferences() && jl_ext_backinterferences != NULL && jl_object_in_image((jl_value_t*)method);
    for (j = 0; j < n; j++) {
        jl_method_t *m = d[j];
        char ambig = ambigs[j];
        if (newrecord && j >= nknown && !morespec[j] && jl_object_in_image((jl_value_t*)m))
            jl_array_ptr_1d_push(newrecord, (jl_value_t*)m); // gains the new method in its interference set below
        if (morespec[j] || ambig) {
            // !morespecific(new, old): add the old method to this interference set
            ssize_t idx;
            if (!check_dup_key || !has_key(interferences, (jl_value_t*)m))
                interferences = jl_idset_put_key(interferences, (jl_value_t*)m, &env->interferences_max, &idx);
            if (completing && j >= nknown && !jl_object_in_image((jl_value_t*)m)) {
                jl_value_t *record = jl_eqtable_get(jl_ext_backinterferences, (jl_value_t*)m, NULL);
                if (record != NULL)
                    jl_array_ptr_1d_push((jl_array_t*)record, (jl_value_t*)method);
            }
        }
        if (morespec[j]) {
            // morespecific(old, new): the old method gained a strict loser
            // (a replayed method's image was saved before this method existed)
            int m_dispatch = jl_atomic_load_relaxed(&m->dispatch_status);
            if (m_dispatch & METHOD_SIG_NO_LOSERS)
                jl_atomic_store_relaxed(&m->dispatch_status, m_dispatch & ~METHOD_SIG_NO_LOSERS);
        }
        else if (!ambig) {
            // morespecific(new, old): the new method beats something
            env->dispatch_bits &= ~METHOD_SIG_NO_LOSERS;
        }
        if (!morespec[j]) {
            // !morespecific(old, new): add the new method to its interference set.
            // Live, no duplicate-key probe is needed: `d` was collected against the
            // prior world, and the methods of a loaded image activate together in a
            // single world bump, so a same-image method -- the only kind whose
            // serialized interference set could already contain `method` -- never
            // appears in `d`. A replay still probes, as a duplicate key would stay in the set.
            if (j >= nknown || !method_in_interferences(method, m)) {
                jl_genericmemory_t *m_interferences = jl_atomic_load_relaxed(&m->interferences);
                ssize_t idx;
                size_t m_max = jl_idset_max(m_interferences);
                m_interferences = jl_idset_put_key(m_interferences, (jl_value_t*)method, &m_max, &idx);
                jl_gc_write_atomic(m, m->interferences, jl_genericmemory_t, m_interferences, release);
            }
        }
        // Now examine if this caused any invalidations.
        jl_method_instance_t *unspec = jl_atomic_load_relaxed(&m->unspecialized);
        if (unspec && !morespec[j])
            jl_array_ptr_1d_push(oldmi, (jl_value_t*)unspec);
        if (morespec[j])
            continue;
        invalidate_method_dispatch(env, m, type, d, n, ambig, morespec, oldmi);
    }
    JL_GC_POP();
    return interferences;
}

// unlike `get_intersect_visitor`, no `Union{}`-key pruning: that reasons about an insertion
static int collect_intersect_visitor(jl_typemap_entry_t *oldentry, struct typemap_intersection_env *closure0) JL_CANSAFEPOINT
{
    struct matches_env *closure = container_of(closure0, struct matches_env, match);
    if (oldentry->func.method != closure->newentry->func.method) {
        if (closure->shadowed == NULL)
            closure->shadowed = (jl_value_t*)jl_alloc_vec_any(0);
        jl_array_ptr_1d_push((jl_array_t*)closure->shadowed, (jl_value_t*)oldentry->func.method);
    }
    return 1;
}

// A caller whose lookup dropped `deleted` from its matches (e.g. as ambiguous) holds edges
// only to the methods that remained, so walk their backedges as an insertion at `deleted->sig` would.
static int invalidate_deleted_dispatch(jl_typemap_entry_t *deleted, size_t max_world) JL_CANSAFEPOINT
{
    jl_method_t *method = deleted->func.method;
    jl_value_t *type = method->sig;
    jl_array_t *shadowed = (jl_array_t*)intersect_matches(jl_atomic_load_relaxed(&jl_method_get_table(method)->defs),
            collect_intersect_visitor, deleted, NULL, max_world, NULL, NULL, NULL, NULL);
    if (shadowed == NULL)
        return 0;
    struct spec_filter filter;
    spec_filter_init(&filter, type);
    struct activate_env env = {max_world, 0, 0, /* .invalidated = */ 0, /* .why = */ "jl_method_table_disable", &filter};
    JL_GC_PUSH1(&shadowed);
    for (size_t j = 0, n = jl_array_nrows(shadowed); j < n; j++) {
        jl_method_t *m = (jl_method_t*)jl_array_ptr_ref(shadowed, j);
        if (!jl_type_morespecific(m->sig, type)) // otherwise m wins wherever both match
            invalidate_method_dispatch(&env, m, type, NULL, 0, 0, NULL, NULL);
    }
    JL_GC_POP();
    return env.invalidated;
}

void jl_method_table_activate(jl_method_t *method)
{
    jl_method_table_activate_with_record(method, NULL, (size_t)-1, NULL);
}

// Add `method`, of the image at linkage blob `image` (or -1), to its table and activate
// it, replaying `record` (its ext_backinterferences, or NULL) for the dependencies of
// that image. With `deferred`, the dispatch cache invalidations are
// not applied but recorded in it as (MethodInstance, signature) pairs, to be applied
// later in one pass for all the methods activated in this world.
void jl_method_table_activate_with_record(jl_method_t *method, jl_array_t *record, size_t image, jl_array_t *deferred) JL_CANSAFEPOINT
{
    JL_TIMING(ADD_METHOD, ADD_METHOD);
    jl_methtable_t *mt = jl_method_get_table(method);
    assert(jl_is_mtable(mt));
    assert(jl_is_method(method));
    jl_timing_show_method(method, JL_TIMING_DEFAULT_BLOCK);
    jl_value_t *type = method->sig;
    jl_typemap_entry_t *newentry = NULL;
    jl_value_t *oldvalue = NULL;
    jl_array_t *oldmi = NULL;
    size_t world = jl_atomic_load_relaxed(&method->primary_world);
    assert(world == jl_atomic_load_relaxed(&jl_world_counter) + 1); // min-world
    assert((jl_atomic_load_relaxed(&method->dispatch_status) & METHOD_SIG_LATEST_WHICH) == 0);
    size_t max_world = world - 1;
    jl_value_t *loctag = NULL;  // debug info for invalidation
    jl_value_t *isect = NULL;
    jl_value_t *isect2 = NULL;
    jl_genericmemory_t *interferences = NULL;
    jl_array_t *newrecord = NULL; // the record being made, when recording
    jl_array_t *subtypes = NULL; // the SCAN_* bits of the methods the scan appends to `oldvalue`
    JL_GC_PUSH9(&newentry, &oldvalue, &oldmi, &loctag, &isect, &isect2, &interferences, &newrecord, &subtypes);
    newentry = jl_typemap_alloc((jl_tupletype_t*)type, jl_emptysvec, (jl_value_t*)method, world, ~(size_t)0);
    // only a method of no image can be saved with its record (as an extext method of
    // the image being generated); an image's method is replayed or scanned, not recorded
    int recording = recording_ext_backinterferences() && mt == jl_method_table && !jl_object_in_image((jl_value_t*)method);
    int replaying = record != NULL && image != (size_t)-1 && mt == jl_method_table;
    jl_image_cover_t cover; // the methods the record covers, when replaying
    if (replaying)
        jl_image_cover_init(&cover, image);
    // does every contributor to this signature's typenames lie in an image the record
    // covers? Then its scan saw every method on them.
    int all_covered = replaying && jl_sig_contributors_world(type, mt, image) != 0;
    jl_typemap_entry_t *replaced = NULL;
    // Holds the set of all intersecting methods not more specific than this one.
    interferences = (jl_genericmemory_t*)jl_atomic_load_relaxed(&method->interferences);
    // When replaying, `oldvalue` starts with the methods the record covers, as the
    // worker found them: those the record lists (the methods of covered images not
    // more specific than this one), then, from the interference set the image
    // preserved, the more specific methods of covered images; the scan appends the
    // methods of uncovered images after them.
    size_t rn = 0; // that replayed head
    size_t nrec = 0; // of which the record's own entries
    if (replaying) {
        // allocated for a head that is not empty: most methods of an image have none
        nrec = jl_array_nrows(record);
        if (nrec > 0) {
            oldvalue = (jl_value_t*)jl_alloc_vec_any(0);
            for (size_t i = 0; i < nrec; i++)
                jl_array_ptr_1d_push((jl_array_t*)oldvalue, jl_array_ptr_ref(record, i));
        }
        size_t nint = jl_idset_max(interferences);
        for (size_t i = 0; i < nint; i++) {
            jl_method_t *m = (jl_method_t*)jl_genericmemory_ptr_ref(interferences, i);
            if (m == NULL || !interference_covered_by_record(m, &cover))
                continue;
            size_t j = 0;
            while (j < nrec && jl_array_ptr_ref(oldvalue, j) != (jl_value_t*)m)
                j++;
            if (j < nrec)
                continue; // ambiguous, listed above
            if (oldvalue == NULL)
                oldvalue = (jl_value_t*)jl_alloc_vec_any(0);
            jl_array_ptr_1d_push((jl_array_t*)oldvalue, (jl_value_t*)m);
        }
        rn = oldvalue == NULL ? 0 : jl_array_nrows(oldvalue);
        // a recorded method was deleted or replaced since, so scan everything
        for (size_t i = 0; i < rn && replaying; i++) {
            jl_method_t *m = (jl_method_t*)jl_array_ptr_ref(oldvalue, i);
            if (!(jl_atomic_load_relaxed(&m->dispatch_status) & METHOD_SIG_LATEST_WHICH))
                replaying = 0;
        }
        if (!replaying) {
            oldvalue = NULL;
            rn = 0;
        }
    }
    struct spec_filter filter;
    spec_filter_init(&filter, type);
    // scan only the methods of other images; the checks below still see every intersecting method
    if (replaying && all_covered) {
        // no other image has a method on these typenames, so the scan would find nothing
    }
    else {
        oldvalue = get_intersect_matches(jl_atomic_load_relaxed(&mt->defs), newentry, &replaced, max_world, replaying ? &cover : NULL, &filter, oldvalue, &subtypes);
    }
    recording = recording && !replaying && replaced == NULL;
    jl_method_t *const *d;
    size_t j, n;
    if (oldvalue == NULL) {
        d = NULL;
        n = 0;
    }
    else {
        assert(jl_is_array(oldvalue));
        d = (jl_method_t**)jl_array_ptr_data((jl_array_t*)oldvalue);
        n = jl_array_nrows(oldvalue);
        oldmi = jl_alloc_vec_any(0); // the specializations whose dispatch may have changed
    }
    if (recording)
        newrecord = jl_alloc_vec_any(0);

    int precompiled_status = jl_atomic_load_relaxed(&method->dispatch_status);
    struct activate_env env = {
        max_world,
        jl_idset_max(interferences),
        // Always set LATEST_WHICH and carry over NO_LOSERS from initialization and across precompilation
        METHOD_SIG_LATEST_WHICH | (precompiled_status & METHOD_SIG_NO_LOSERS),
        /* .invalidated = */ 0,
        /* .why = */ "jl_method_table_insert",
        /* .filter = */ &filter,
    };
    if (oldvalue && replaced) {
        jl_method_t *m = replaced->func.method;
        env.invalidated = 1;
        method_overwrite(newentry, m);
        // This is an optimized version of below, given we know the type-intersection is exact
        jl_method_table_invalidate(m, max_world, NULL);
        // The replacement strictly beats the replaced method (the recency
        // tiebreak in `jl_method_morespecific` for type-equal signatures).
        env.dispatch_bits &= ~METHOD_SIG_NO_LOSERS;
        // Clear METHOD_SIG_LATEST_WHICH bit
        jl_atomic_store_relaxed(&m->dispatch_status, 0);
        // Take over the interference list from the replaced method.
        // (TODO: we should consider recomputing it instead, since type-equal
        // doesn't imply more-specific-equal: an inherited edge may misstate
        // this method's specificity against a third method, making the
        // interference records incorrect.
        jl_genericmemory_t *m_interferences = jl_atomic_load_relaxed(&m->interferences);
        if (interferences->length == 0) {
            interferences = jl_genericmemory_copy(m_interferences);
        }
        else {
            for (size_t i = 0; i < m_interferences->length; i++) {
                jl_value_t *k = jl_genericmemory_ptr_ref(m_interferences, i);
                if (k && !has_key(interferences, (jl_value_t*)k)) {
                    ssize_t idx;
                    interferences = jl_idset_put_key(interferences, (jl_value_t*)k, &env.interferences_max, &idx);
                }
            }
        }
        ssize_t idx;
        size_t m_max = jl_idset_max(m_interferences);
        m_interferences = jl_idset_put_key(m_interferences, (jl_value_t*)method, &m_max, &idx);
        jl_gc_write_atomic(m, m->interferences, jl_genericmemory_t, m_interferences, release);
        // over every intersecting method, replayed and scanned alike (a replayed
        // method could not be the replaced one: the worker would have refused it)
        for (j = 0; j < n; j++) {
            jl_method_t *m2 = d[j];
            if (!m2 || m == m2)
                continue;
            if (method_in_interferences(m, m2)) {
                jl_genericmemory_t *m2_interferences = jl_atomic_load_relaxed(&m2->interferences);
                ssize_t idx;
                size_t m2_max = jl_idset_max(m2_interferences);
                m2_interferences = jl_idset_put_key(m2_interferences, (jl_value_t*)method, &m2_max, &idx);
                jl_gc_write_atomic(m2, m2->interferences, jl_genericmemory_t, m2_interferences, release);
            }
        }
        _Atomic(jl_method_instance_t*) *data;
        size_t l = method_specializations(m, &loctag, &data); // loctag roots the specializations
        for (size_t i = 0; i < l; i++) {
            jl_method_instance_t *mi = jl_atomic_load_relaxed(&data[i]);
            if ((jl_value_t*)mi == jl_nothing)
                continue;
            jl_array_ptr_1d_push(oldmi, (jl_value_t*)mi);
        }
        jl_method_instance_t *unspec = jl_atomic_load_relaxed(&m->unspecialized);
        if (unspec)
            jl_array_ptr_1d_push(oldmi, (jl_value_t*)unspec);
        d = NULL;
        n = 0;
    }
    else if (n > 0) {
        char *morespec = (char*)alloca(n);
        char *ambigs = (char*)alloca(n);
        // the specificity of the replayed head, as the worker's scan found it: a method
        // the record lists is not more specific (ambiguous when also in the preserved
        // interference set), one taken from that set alone is more specific
        for (j = 0; j < rn; j++) {
            morespec[j] = j >= nrec;
            ambigs[j] = j < nrec && has_key(interferences, (jl_value_t*)d[j]);
        }
        assert(subtypes == NULL ? n == rn : jl_array_nrows(subtypes) == n - rn);
        interferences = activate_against_methods(&env, method, type, d, n, morespec, ambigs, rn, subtypes, interferences, oldmi, newrecord);
    }

    // the method joins the contributors of its typenames as it is activated (a method
    // activated for an image is of that image)
    assert(image == (size_t)-1 || (size_t)contributor_tag_for(method) == image);
    contributor_tag_method(mt, method, image != (size_t)-1 ? (int32_t)image : contributor_tag_for(method));
    jl_methcache_t *mc = jl_method_table->cache;
    JL_LOCK(&mc->writelock);
    struct _typename_invalidate_backedge typename_env = {type, &isect, &isect2, d, n, max_world, env.invalidated, &filter};
    invalidate_missing_backedges(&typename_env);
    env.invalidated |= typename_env.invalidated;
    if (oldmi && jl_array_nrows(oldmi)) {
        if (deferred) {
            for (size_t i = 0, l = jl_array_nrows(oldmi); i < l; i++) {
                jl_array_ptr_1d_push(deferred, jl_array_ptr_ref(oldmi, i));
                jl_array_ptr_1d_push(deferred, type);
            }
        }
        else {
            invalidate_mt_cache_shadowed(mc, type, jl_array_ptr_data(oldmi), jl_array_nrows(oldmi), 1, max_world);
        }
    }
    JL_UNLOCK(&mc->writelock);
    if (env.invalidated && _jl_debug_method_invalidation) {
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, (jl_value_t*)method);
        loctag = jl_cstr_to_string("jl_method_table_insert");
        jl_array_ptr_1d_push(_jl_debug_method_invalidation, loctag);
    }
    // published only now, complete: a list conversion copies definitions, so changes made
    // through `newentry` after this would be lost (see jl_method_convert_list_to_cache).
    // Live method tables' `defs` change only under world_counter_lock (insertions, and so
    // conversions, here; narrowing by jl_method_table_disable).
    JL_LOCK(&mt->cache->writelock);
    jl_typemap_insert(&mt->defs, (jl_value_t*)mt, newentry, 0);
    if (mt == jl_method_table)
        update_max_args(method->sig);
    JL_UNLOCK(&mt->cache->writelock);
    jl_atomic_store_relaxed(&method->dispatch_status, env.dispatch_bits); // TODO: this should be sequenced fully after the world counter store
    jl_gc_write_atomic(method, method->interferences, jl_genericmemory_t, interferences, release);
    if (newrecord != NULL)
        record_ext_backinterferences(method, newrecord); // completed by the activations of the images loaded from now on
    JL_GC_POP();
}

JL_DLLEXPORT void jl_method_table_insert(jl_methtable_t *mt, jl_method_t *method)
{
    assert(mt == jl_method_get_table(method)); (void)mt; // activation inserts it there
    assert(jl_atomic_load_relaxed(&method->primary_world) == ~(size_t)0); // min-world
    JL_LOCK(&world_counter_lock);
    if (!jl_atomic_load_relaxed(&allow_new_worlds))
        jl_error("Method changes have been disabled via a call to disable_new_worlds.");
    size_t world = jl_atomic_load_relaxed(&jl_world_counter) + 1;
    jl_atomic_store_relaxed(&method->primary_world, world);
    jl_method_table_activate(method);
    jl_atomic_store_release(&jl_world_counter, world);
    JL_UNLOCK(&world_counter_lock);
}

static void JL_NORETURN jl_method_error_bare(jl_value_t *f, jl_value_t *args, size_t world) JL_CANSAFEPOINT
{
    if (jl_methoderror_type) {
        jl_value_t *e = jl_new_struct_uninit(jl_methoderror_type);
        struct jl_method_error {
            jl_value_t *f;
            jl_value_t *args;
            size_t world;
        } *pe = (struct jl_method_error*)e,
           ee = {f, args, world};
        *pe = ee;
        jl_throw(e);
    }
    else {
        jl_printf((JL_STREAM*)STDERR_FILENO, "A method error occurred before the base MethodError type was defined. Aborting...\n");
        jl_static_show((JL_STREAM*)STDERR_FILENO,(jl_value_t*)f); jl_printf((JL_STREAM*)STDERR_FILENO," world %u\n", (unsigned)world);
        jl_static_show((JL_STREAM*)STDERR_FILENO,args); jl_printf((JL_STREAM*)STDERR_FILENO,"\n");
        jl_ptls_t ptls = jl_current_task->ptls;
        ptls->bt_size = rec_backtrace(ptls->bt_data, JL_MAX_BT_SIZE, 0);
        jl_fprint_critical_error(ios_safe_stderr, 0, 0, NULL, jl_current_task);
        abort();
    }
    // not reached
}

void JL_NORETURN JL_NO_SAFEPOINT_ANALYSIS jl_method_error(jl_value_t *f, jl_value_t **args, size_t na, size_t world)
{
    jl_value_t *argtup = jl_f_tuple(NULL, args, na - 1);
    JL_GC_PUSH1(&argtup);
    jl_method_error_bare(f, argtup, world);
    // not reached
}

jl_tupletype_t *arg_type_tuple(jl_value_t *arg1, jl_value_t **args, size_t nargs)
{
    return jl_inst_arg_tuple_type(arg1, args, nargs, 1);
}

// hook provided for caching-enhanced fast method instance lookup
// for when the expensive caching cost is justified for some reason
JL_DLLEXPORT jl_value_t *jl_method_lookup_by_tt(jl_tupletype_t *tt, size_t world, jl_value_t *_mt) JL_CANSAFEPOINT
{
    jl_methtable_t *mt;
    if (_mt == jl_nothing) {
        mt = jl_method_table;
    }
    else {
        assert(jl_is_mtable(_mt));
        mt = (jl_methtable_t*) _mt;
    }
    if (tt == jl_emptytuple_type)
        return jl_nothing;
    jl_methcache_t *mc = mt->cache;
    jl_method_instance_t *mi = jl_mt_assoc_by_type(mt, mc, tt, world);
    if (!mi)
        return jl_nothing;
    return (jl_value_t*)mi;
}

// hook provided for legacy staticdata lookups
JL_DLLEXPORT jl_value_t *jl_gf_invoke_lookup(jl_value_t *types, jl_value_t *mt, size_t world) JL_CANSAFEPOINT;
jl_method_instance_t *jl_builtin_method_lookup(jl_value_t *builtin)
{
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(builtin);
    jl_value_t *params[2];
    params[0] = dt->name->wrapper;
    params[1] = jl_tparam0(jl_anytuple_type);
    jl_tupletype_t *tt = (jl_datatype_t*)jl_apply_tuple_type_v(params, 2);
    JL_GC_PUSH1(&tt);
    jl_method_t *m = (jl_method_t*)jl_gf_invoke_lookup((jl_value_t*)tt, (jl_value_t*)jl_method_table, 1);
    assert(jl_is_method(m) && jl_atomic_load_relaxed(&m->unspecialized));
    JL_GC_POP();
    return jl_atomic_load_relaxed(&m->unspecialized);
}

// return a Vector{Any} of svecs, each describing a method match:
// Any[svec(tt, spvals, m, full), ...]
// tt is the intersection of the type argument and the method signature,
// spvals is any matched static parameter values, m is the Method,
// full is a boolean indicating if that method fully covers the input
//
// lim is the max # of methods to return. if there are more, returns jl_nothing.
// Negative values stand for no limit.
// Unless lim == -1, remove matches that are unambiguously covered by earlier ones
JL_DLLEXPORT jl_value_t *jl_matching_methods(jl_tupletype_t *types, jl_value_t *mt, int lim, int include_ambiguous,
                                             size_t world, size_t *min_valid, size_t *max_valid, int *ambig)
{
    if (ambig != NULL)
        *ambig = 0;
    jl_value_t *unw = jl_unwrap_unionall((jl_value_t*)types);
    if (!jl_is_tuple_type(unw))
        return (jl_value_t*)jl_an_empty_vec_any;
    if (unw == (jl_value_t*)jl_emptytuple_type || jl_tparam0(unw) == jl_bottom_type)
        return (jl_value_t*)jl_an_empty_vec_any;
    if (mt == jl_nothing)
        mt = (jl_value_t*)jl_method_table;
    jl_methcache_t *mc = ((jl_methtable_t*)mt)->cache;
    return ml_matches((jl_methtable_t*)mt, mc, types, lim, include_ambiguous, 1, world, 1, min_valid, max_valid, ambig);
}

JL_DLLEXPORT jl_method_instance_t *jl_get_unspecialized(jl_method_t *def JL_PROPAGATES_ROOT) JL_CANSAFEPOINT
{
    // one unspecialized version of a function can be shared among all cached specializations
    if (!jl_is_method(def)) {
        // generated functions might instead randomly just never get inferred, sorry
        return (jl_method_instance_t*)jl_nothing;
    }
    jl_method_instance_t *unspec = jl_atomic_load_relaxed(&def->unspecialized);
    if (unspec == NULL) {
        if (def->source == NULL)
            return (jl_method_instance_t*)jl_nothing;
        JL_LOCK(&def->writelock);
        unspec = jl_atomic_load_relaxed(&def->unspecialized);
        if (unspec == NULL) {
            unspec = jl_get_specialized(def, def->sig, jl_emptysvec);
            jl_gc_write_atomic(def, def->unspecialized, jl_method_instance_t, unspec, release);
        }
        JL_UNLOCK(&def->writelock);
    }
    return unspec;
}

STATIC_INLINE jl_value_t *_jl_rettype_inferred(jl_value_t *owner, jl_method_instance_t *mi, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    while (codeinst) {
        if (jl_atomic_load_relaxed(&codeinst->min_world) <= min_world &&
            max_world <= jl_atomic_load_relaxed(&codeinst->max_world) &&
            jl_egal(codeinst->owner, owner)) {

            jl_value_t *code = jl_atomic_load_relaxed(&codeinst->inferred);
            if (code)
                return (jl_value_t*)codeinst;
        }
        codeinst = jl_atomic_load_relaxed(&codeinst->next);
    }
    return (jl_value_t*)jl_nothing;
}

JL_DLLEXPORT jl_value_t *jl_rettype_inferred(jl_value_t *owner, jl_method_instance_t *mi, size_t min_world, size_t max_world)
{
    return (jl_value_t*)_jl_rettype_inferred(owner, mi, min_world, max_world);
}

JL_DLLEXPORT jl_value_t *jl_rettype_inferred_native(jl_method_instance_t *mi, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    return (jl_value_t*)_jl_rettype_inferred(jl_nothing, mi, min_world, max_world);
}

JL_DLLEXPORT jl_value_t *(*const jl_rettype_inferred_addr)(jl_method_instance_t *mi, size_t min_world, size_t max_world) JL_NOTSAFEPOINT = jl_rettype_inferred_native;

STATIC_INLINE jl_callptr_t jl_method_compiled_callptr(jl_method_instance_t *mi, size_t world, jl_code_instance_t **codeinst_out) JL_NOTSAFEPOINT
{
    jl_code_instance_t *codeinst = jl_atomic_load_relaxed(&mi->cache);
    for (; codeinst; codeinst = jl_atomic_load_relaxed(&codeinst->next)) {
        if (codeinst->owner != jl_nothing)
            continue;
        if (jl_atomic_load_relaxed(&codeinst->min_world) <= world && world <= jl_atomic_load_relaxed(&codeinst->max_world)) {
            jl_callptr_t invoke = jl_atomic_load_acquire(&codeinst->invoke);
            if (!invoke)
                continue;
            *codeinst_out = codeinst;
            return invoke;
        }
    }
    return NULL;
}

jl_code_instance_t *jl_method_compiled(jl_method_instance_t *mi, size_t world) JL_NOTSAFEPOINT
{
    jl_code_instance_t *codeinst = NULL;
    jl_method_compiled_callptr(mi, world, &codeinst);
    return codeinst;
}

jl_mutex_t precomp_statement_out_lock;

_Atomic(uint8_t) jl_force_trace_compile_timing_enabled = 0;

/**
 * @brief Enable force trace compile to stderr with timing.
 */
JL_DLLEXPORT void jl_force_trace_compile_timing_enable(void)
{
    // Increment the flag to allow reentrant callers to `@trace_compile`.
    jl_atomic_fetch_add(&jl_force_trace_compile_timing_enabled, 1);
}
/**
 * @brief Disable force trace compile to stderr with timing.
 */
JL_DLLEXPORT void jl_force_trace_compile_timing_disable(void)
{
    // Decrement the flag to allow reentrant callers to `@trace_compile`.
    jl_atomic_fetch_add(&jl_force_trace_compile_timing_enabled, -1);
}

// the caller must hold the lock for f
static JL_STREAM *open_statement_stream(ios_t *f, const char *path, int force_stderr, const char *kind) JL_CANSAFEPOINT
{
    if (force_stderr || !strncmp(path, "stderr", 6))
        return JL_STDERR;
    jl_ptls_t ptls = jl_current_task->ptls;
    int8_t gc_state = jl_gc_safe_enter(ptls); // file I/O may block
    int opened = ios_file(f, path, 1, 1, 1, 1) != NULL;
    jl_gc_safe_leave(ptls, gc_state);
    if (!opened)
        jl_errorf("cannot open %s statement file \"%s\" for writing", kind, path);
    ios_bufmode(f, bm_none); // each statement is a single write
    return (JL_STREAM*)f;
}

// writes out and frees buf; the caller must hold the lock for s
static void write_statement(JL_STREAM *s, ios_t *buf) JL_CANSAFEPOINT
{
    jl_ptls_t ptls = jl_current_task->ptls;
    int8_t gc_state = jl_gc_safe_enter(ptls); // I/O may block
    jl_uv_puts(s, buf->buf, buf->size);
    jl_gc_safe_leave(ptls, gc_state);
    ios_close(buf);
}

static void record_precompile_statement(jl_method_instance_t *mi, double compilation_time, int is_recompile) JL_CANSAFEPOINT
{
    static ios_t f_precompile;
    static JL_STREAM* s_precompile = NULL;
    jl_method_t *def = mi->def.method;
    uint8_t force_trace_compile = jl_atomic_load_relaxed(&jl_force_trace_compile_timing_enabled);
    if (force_trace_compile == 0 && jl_options.trace_compile == NULL)
        return;
    if (!jl_is_method(def) || jl_is_builtinfunc(def))
        return;
    if (def->is_for_opaque_closure)
        return; // OpaqueClosure methods cannot be looked up by their types, so are incompatible with `precompile(...)`

    JL_LOCK(&precomp_statement_out_lock);
    if (s_precompile == NULL)
        s_precompile = open_statement_stream(&f_precompile, jl_options.trace_compile, force_trace_compile, "precompile");
    if (!jl_has_free_typevars(mi->specTypes)) {
        ios_t buf;
        ios_mem(&buf, 0);
        if (is_recompile && s_precompile == JL_STDERR && jl_options.color != JL_OPTIONS_COLOR_OFF)
            jl_printf((JL_STREAM*)&buf, "\e[33m");
        if (force_trace_compile || jl_options.trace_compile_timing)
            jl_printf((JL_STREAM*)&buf, "#= %6.1f ms =# ", compilation_time / 1e6);
        jl_printf((JL_STREAM*)&buf, "precompile(");
        jl_static_show((JL_STREAM*)&buf, mi->specTypes);
        jl_printf((JL_STREAM*)&buf, ")");
        if (is_recompile) {
            jl_printf((JL_STREAM*)&buf, " # recompile");
            if (s_precompile == JL_STDERR && jl_options.color != JL_OPTIONS_COLOR_OFF) {
                jl_printf((JL_STREAM*)&buf, "\e[0m");
            }
        }
        jl_printf((JL_STREAM*)&buf, "\n");
        write_statement(s_precompile, &buf);
    }
    JL_UNLOCK(&precomp_statement_out_lock);
}

jl_mutex_t dispatch_statement_out_lock;

_Atomic(uint8_t) jl_force_trace_dispatch_enabled = 0;

/**
 * @brief Enable force trace dispatch to stderr.
 */
JL_DLLEXPORT void jl_force_trace_dispatch_enable(void)
{
    // Increment the flag to allow reentrant callers to `@trace_dispatch`.
    jl_atomic_fetch_add(&jl_force_trace_dispatch_enabled, 1);
}
/**
 * @brief Disable force trace dispatch to stderr.
 */
JL_DLLEXPORT void jl_force_trace_dispatch_disable(void)
{
    // Decrement the flag to allow reentrant callers to `@trace_dispatch`.
    jl_atomic_fetch_add(&jl_force_trace_dispatch_enabled, -1);
}

static void record_dispatch_statement(jl_method_instance_t *mi) JL_CANSAFEPOINT
{
    static ios_t f_dispatch;
    static JL_STREAM* s_dispatch = NULL;
    jl_method_t *def = mi->def.method;
    if (!jl_is_method(def))
        return;

    uint8_t force_trace_dispatch = jl_atomic_load_relaxed(&jl_force_trace_dispatch_enabled);
    JL_LOCK(&dispatch_statement_out_lock);
    if (s_dispatch == NULL)
        s_dispatch = open_statement_stream(&f_dispatch, jl_options.trace_dispatch, force_trace_dispatch, "dispatch");
    // NOTE: For builtin functions, the specTypes is just `Tuple`, which is not useful to print.
    if (!jl_has_free_typevars(mi->specTypes) && (jl_datatype_t*)mi->specTypes != jl_tuple_type) {
        ios_t buf;
        ios_mem(&buf, 0);
        jl_printf((JL_STREAM*)&buf, "precompile(");
        jl_static_show((JL_STREAM*)&buf, mi->specTypes);
        jl_printf((JL_STREAM*)&buf, ")\n");
        write_statement(s_dispatch, &buf);
    }
    JL_UNLOCK(&dispatch_statement_out_lock);
}

// returns whether it was recorded, and so may have reached a safepoint
static int record_dispatch_statement_on_first_dispatch(jl_method_instance_t *mfunc) JL_CANSAFEPOINT {
    uint8_t force_trace_dispatch = jl_atomic_load_relaxed(&jl_force_trace_dispatch_enabled);
    if (force_trace_dispatch || jl_options.trace_dispatch != NULL) {
        uint8_t miflags = jl_atomic_load_relaxed(&mfunc->flags);
        uint8_t was_dispatched = miflags & JL_MI_FLAGS_MASK_DISPATCHED;
        if (!was_dispatched) {
            jl_atomic_fetch_or_relaxed(&mfunc->flags, JL_MI_FLAGS_MASK_DISPATCHED);
            record_dispatch_statement(mfunc);
            return 1;
        }
    }
    return 0;
}

// If waitcompile is 0, this will return NULL if compiling is on-going in the JIT. This is
// useful for the JIT itself, since it just doesn't cause redundant work or missed updates,
// but merely causes it to look into the current JIT worklist.
void jl_read_codeinst_invoke(jl_code_instance_t *ci, uint8_t *specsigflags, jl_callptr_t *invoke, void **specptr, int waitcompile)
{
    uint8_t flags = jl_atomic_load_acquire(&ci->flags); // happens-before for subsequent read of fptr
    while (1) {
        jl_callptr_t initial_invoke = jl_atomic_load_acquire(&ci->invoke); // happens-before for subsequent read of fptr
        if (initial_invoke == jl_fptr_wait_for_compiled_addr) {
            if (!waitcompile) {
                *invoke = NULL;
                *specptr = NULL;
                *specsigflags = 0b00;
                return;
            }
            jl_compile_codeinst(ci);
            initial_invoke = jl_atomic_load_acquire(&ci->invoke); // happens-before for subsequent read of fptr
        }
        void *fptr = jl_atomic_load_relaxed(&ci->specptr.fptr);
        // TODO: if fptr is NULL, it may mean we read this too fast, and should have spun and waited for jl_compile_codeinst to finish
        if (initial_invoke == NULL || fptr == NULL) {
            *invoke = initial_invoke;
            *specptr = NULL;
            *specsigflags = 0b00;
            return;
        }
        while (!(flags & JL_CI_FLAGS_INVOKE_MATCHES_SPECPTR)) {
            jl_cpu_pause();
            flags = jl_atomic_load_acquire(&ci->flags);
        }
        jl_callptr_t final_invoke = jl_atomic_load_relaxed(&ci->invoke);
        if (final_invoke == initial_invoke) {
            *invoke = final_invoke;
            *specptr = fptr;
            *specsigflags = flags;
            return;
        }
    }
}

JL_DLLEXPORT jl_method_instance_t *jl_normalize_to_compilable_mi(jl_method_instance_t *mi JL_PROPAGATES_ROOT) JL_CANSAFEPOINT;

JL_DLLEXPORT void jl_add_codeinsts_to_jit(jl_array_t *codeinsts, jl_array_t *srcs)
{
    assert(jl_array_dim0(codeinsts) == jl_array_dim0(srcs));
    size_t ncodeinsts = jl_array_dim0(codeinsts);
    jl_emit_codeinsts_to_jit((jl_code_instance_t **)jl_array_ptr_data(codeinsts),
                             (jl_code_info_t **)jl_array_ptr_data(srcs),
                             ncodeinsts);
    // since the user just injected new code for mi,
    // drop any currently unspecialized caches for mi,
    // this ensures they can be recomputed on the next dispatch
    jl_methcache_t *mc = jl_method_table->cache;
    JL_LOCK(&mc->writelock);
    for (size_t i = 0; i < ncodeinsts; i++) {
        jl_code_instance_t *codeinst = (jl_code_instance_t*)jl_array_ptr_ref(codeinsts, i);
        jl_method_instance_t *mi = (jl_method_instance_t*)codeinst->def;
        if (!jl_is_method(mi->def.method))
            continue;
        jl_method_t *m = mi->def.method;
        jl_method_instance_t *unspecialized = jl_atomic_load_relaxed(&m->unspecialized);
        if (unspecialized == NULL)
            continue;
        invalidate_mt_cache_shadowed(mc, mi->specTypes, (jl_value_t**)&unspecialized, 1, 1, 0);
    }
    JL_UNLOCK(&mc->writelock);
}

JL_DLLEXPORT int jl_method_is_macro(jl_method_t *m)
{
    return jl_symbol_name(m->name)[0] == '@';
}

static jl_code_instance_t *copy_to_mi_cache(jl_method_instance_t *mi JL_PROPAGATES_ROOT, jl_code_instance_t *codeinst2) JL_CANSAFEPOINT
{
    size_t current_world = jl_get_world_counter();
    size_t max_world2 = jl_atomic_load_relaxed(&codeinst2->max_world);
    // if codeinst2 is still valid beyond current_world, link codeinst to
    // it so that invalidation of codeinst2 also invalidates codeinst
    jl_method_t *m = mi->def.method;
    jl_svec_t *copy_edge = jl_is_method(m) ? jl_svec2(m->sig, codeinst2) : jl_emptysvec;
    JL_GC_PUSH1(&copy_edge);
    jl_code_instance_t *codeinst = jl_get_method_uninferred(
            mi, codeinst2->rettype,
            jl_atomic_load_relaxed(&codeinst2->min_world),
            max_world2 < current_world ? max_world2 : current_world,
            jl_atomic_load_relaxed(&codeinst2->debuginfo),
            copy_edge);
    JL_GC_POP();
    if (jl_atomic_load_relaxed(&codeinst->invoke) == NULL) {
        if (max_world2 == ~(size_t)0) {
            JL_LOCK(&world_counter_lock);
            if (jl_atomic_load_relaxed(&codeinst2->max_world) == ~(size_t)0) {
                jl_method_instance_add_backedge(mi, NULL, codeinst);
                jl_atomic_store_relaxed(&codeinst->max_world, ~(size_t)0); // jl_promote_ci_to_current
            }
            JL_UNLOCK(&world_counter_lock);
        }
        jl_gc_write(codeinst, codeinst->rettype_const, jl_value_t, codeinst2->rettype_const);
        uint8_t specsigflags;
        jl_callptr_t invoke;
        void *fptr;
        jl_read_codeinst_invoke(codeinst2, &specsigflags, &invoke, &fptr, 1);
        if (fptr != NULL && (specsigflags & JL_CI_FLAGS_SPECPTR_SPECIALIZED)) {
            // A specsig specptr is ABI'd to codeinst2's MethodInstance, not to
            // `mi`, so it must not be adopted here (consumers such as
            // `linkCISymbol` and `jl_jit_abi_converter` would compute the
            // specsig ABI from the wrong specTypes). Adopt only the boxed-ABI
            // invoke wrapper, which is self-contained (it ignores its
            // CodeInstance argument).
            fptr = NULL;
        }
        if (fptr != NULL) {
            void *prev_fptr = NULL;
            // see jitlayers.cpp for the ordering restrictions here
            if (jl_atomic_cmpswap_acqrel(&codeinst->specptr.fptr, &prev_fptr, fptr)) {
                jl_atomic_store_release(&codeinst->invoke, invoke);
                // unspec is not specsig (that is checked above), but might be
                // using specptr in a compatible way (jl_fptr_args passes the
                // arguments through unmodified and jl_fptr_sparam substitutes
                // this MethodInstance's own sparam_vals)
                jl_atomic_fetch_or_relaxed(&codeinst->flags, JL_CI_FLAGS_INVOKE_MATCHES_SPECPTR);
            }
            else {
                // someone else already compiled it
                while (!(jl_atomic_load_acquire(&codeinst->flags) & JL_CI_FLAGS_INVOKE_MATCHES_SPECPTR)) {
                    jl_cpu_pause();
                }
                // codeinst is now set up fully, safe to return
            }
        }
        else {
            jl_callptr_t prev = NULL;
            jl_atomic_cmpswap_acqrel(&codeinst->invoke, &prev, invoke);
        }
    }
    return codeinst;
}

// a cacheable sig is normally the same as a compileable sig
// except in the case where we can't execute the compileable sig without copying
// (because of jl_fptr_sparam environment usage)
static jl_value_t *normalize_to_cacheable_sig(jl_method_instance_t *mi JL_PROPAGATES_ROOT) JL_CANSAFEPOINT
{
    jl_method_instance_t *mi2 = jl_normalize_to_compilable_mi(mi);
    if (mi != mi2 && need_copy_to_mi_cache(mi->sparam_vals, mi2, TRIGGER_NONE)) // rarely true
        mi2 = mi;
    return mi2->specTypes;
}

static jl_code_instance_t *jl_compile_method_very_internal(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world,
    jl_value_t *F, jl_value_t **args, uint32_t nargs,
    enum internal_compilation_triggers cause) JL_CANSAFEPOINT
{
    // Quick check if we already have a compiled result
    // (which also catches any builtin functions).
    jl_code_instance_t *codeinst = jl_method_compiled(mi, world);
    if (codeinst) {
        promote_cache_method(F, args, nargs, world, mi, normalize_to_cacheable_sig(mi), cause);
        return codeinst;
    }

    // And additionally we want to catch OpaqueClosure explicitly, since it is not a Builtin subtype,
    // but many of the code paths here would be invalid if we reached them.
    jl_method_t *def = mi->def.method;
    if (def == jl_opaque_closure_method) {
        codeinst = jl_method_compiled(jl_atomic_load_relaxed(&def->unspecialized), world);
        promote_cache_method(F, args, nargs, world, mi, def->sig, cause);
        return codeinst;
    }

    // We don't really want to compile (or infer) unspecialized, since it confuses various heuristics and caches,
    // so re-acquire the specialized MethodInstance, and work forward with that
    if (jl_is_method(def) && mi == jl_atomic_load_relaxed(&def->unspecialized)) {
        if (F) {
            jl_tupletype_t *tt = arg_type_tuple(F, args, nargs + 1);
            jl_svec_t *env = NULL;
            JL_GC_PUSH2(&tt, &env);
            // this just calls jl_subtype_env (since we know that `tt <: def->sig`)
            jl_value_t *ti = jl_type_intersection_env((jl_value_t*)tt, (jl_value_t*)def->sig, &env);
            assert(ti != jl_bottom_type); (void)ti;
            mi = jl_specializations_get_linfo(def, (jl_value_t*)tt, env);
            JL_GC_POP();
        }
        else {
            mi = jl_specializations_get_linfo(def, mi->specTypes, mi->sparam_vals);
        }
    }

    jl_method_instance_t *mi2 = mi;
    int compile_option = jl_options.compile_enabled;
    // disabling compilation per-module can override global setting
    if (jl_is_method(def)) {
        int mod_setting = jl_get_module_compile(((jl_method_t*)def)->module);
        if (mod_setting == JL_OPTIONS_COMPILE_OFF ||
            mod_setting == JL_OPTIONS_COMPILE_MIN)
            compile_option = ((jl_method_t*)def)->module->compile;
    }

    // if compilation is disabled or source is unavailable, try calling unspecialized version
    if (jl_is_method(def)) {
        if (compile_option == JL_OPTIONS_COMPILE_OFF ||
            compile_option == JL_OPTIONS_COMPILE_MIN ||
            def->source == jl_nothing) {
            // copy fptr from the template method definition, if present
            jl_method_instance_t *unspec = jl_atomic_load_relaxed(&def->unspecialized);
            if (unspec) {
                codeinst = jl_method_compiled(unspec, world);
                if (codeinst) {
                    if (need_copy_to_mi_cache(mi->sparam_vals, unspec, cause)) {
                        codeinst = copy_to_mi_cache(mi, codeinst);
                        mi2 = mi;
                    }
                    else {
                        mi2 = unspec;
                    }
                    promote_cache_method(F, args, nargs, world, mi2, mi == mi2 ? mi->specTypes : normalize_to_cacheable_sig(mi), cause);
                    return codeinst;
                }
            }
        }
    }

    // if that didn't work and compilation is off, try running in the interpreter
    if (compile_option == JL_OPTIONS_COMPILE_OFF ||
        compile_option == JL_OPTIONS_COMPILE_MIN) {
        jl_code_info_t *src = jl_code_for_interpreter(mi, world);
        // Root src explicitly: it is reachable as m->source only until a
        // concurrent thread publishes its own uncompressed copy there.
        JL_GC_PUSH1(&src);
        int interpretable = !jl_code_requires_compiler(src, 0);
        JL_GC_POP();
        if (interpretable) {
            jl_debuginfo_t *di = NULL;
            jl_svec_t *edges = jl_emptysvec;
            jl_code_instance_t *codeinst = jl_new_codeinst(mi, jl_nothing,
                (jl_value_t*)jl_any_type, (jl_value_t*)jl_any_type, NULL, NULL,
                0, 1, ~(size_t)0, 0, jl_nothing, di, edges);
            jl_atomic_store_release(&codeinst->invoke, jl_fptr_interpret_call);
            jl_mi_cache_insert(mi, codeinst);
            promote_cache_method(F, args, nargs, world, mi, mi == mi2 ? mi->specTypes : normalize_to_cacheable_sig(mi), cause);
            return codeinst;
        }
    }

    // Ok, compilation is enabled. We'll need to try to compile something (probably).
    jl_atomic_store_relaxed(&mi->precompile, 1);

    // Everything from here on is considered (user facing) compile time
    uint64_t compilation_start = jl_hrtime();
    uint64_t inference_start = jl_typeinf_timing_begin(); // Special-handling for reentrancy

    // Is a recompile if there is cached code, and it was compiled (not only inferred) before
    int is_recompile = 0;
    jl_code_instance_t *codeinst_old = jl_atomic_load_relaxed(&mi->cache);
    while (codeinst_old != NULL) {
        if (jl_atomic_load_relaxed(&codeinst_old->invoke) != NULL) {
            is_recompile = 1;
            break;
        }
        codeinst_old = jl_atomic_load_relaxed(&codeinst_old->next);
    }

    // jl_type_infer will internally do a cache lookup and jl_engine_reserve call
    // to synchronize this across threads
    assert(!codeinst);
    // Don't bother inferring toplevel thunks or macros - the performance cost of inference is likely
    // to significantly exceed the actual runtime.
    int should_skip_inference = !jl_is_method(mi->def.method) || jl_method_is_macro(mi->def.method);
    if (!should_skip_inference)
        codeinst = jl_type_infer(mi, world, SOURCE_MODE_ABI);

    if (codeinst) {
        mi2 = jl_get_ci_mi(codeinst);
        if (mi2 != mi) {
            if (need_copy_to_mi_cache(mi->sparam_vals, mi2, cause)) {
                codeinst = copy_to_mi_cache(mi, codeinst);
                mi2 = mi;
            }
        }
        if (jl_is_compiled_codeinst(codeinst)) {
            promote_cache_method(F, args, nargs, world, mi2, mi2->specTypes, cause);
            jl_typeinf_timing_end(inference_start, is_recompile);
            // Already compiled - e.g. constabi, or compiled by a different thread while we were waiting.
            return codeinst;
        }
        if (compile_option == JL_OPTIONS_COMPILE_OFF) {
            jl_printf(JL_STDERR, "No compiled code available for ");
            jl_static_show(JL_STDERR, (jl_value_t*)mi);
            jl_printf(JL_STDERR, " : sysimg may not have been built with --compile=all\n");
        }

        JL_GC_PUSH1(&codeinst);
        int did_compile = jl_compile_codeinst(codeinst);
        double compile_time = jl_hrtime() - compilation_start;

        if (jl_atomic_load_relaxed(&codeinst->invoke) == NULL) {
            // Something went wrong. Bail to the fallback path.
            codeinst = NULL;
        }
        else if (did_compile && codeinst->owner == jl_nothing) {
            record_precompile_statement(mi, compile_time, is_recompile);
        }
        JL_GC_POP();
    }
    if (!codeinst) {
        // primarily a bootstrapping fallback--use default heuristics
        // and try to populate some caches
        mi2 = jl_normalize_to_compilable_mi(mi);
        if (mi != mi2) {
            if (need_copy_to_mi_cache(mi->sparam_vals, mi2, cause)) {
                // `mi2`'s code cannot serve this call's sparams, so the inner
                // call must not promote it for `F`/`args`; the promotion
                // below records the copy in `mi` instead.
                codeinst = jl_compile_method_very_internal(mi2, world, NULL, NULL, 0, cause);
                codeinst = copy_to_mi_cache(mi, codeinst);
                mi2 = mi;
            }
            else {
                // the inner call promotes its result for `F`/`args` directly
                codeinst = jl_compile_method_very_internal(mi2, world, F, args, nargs, cause);
                jl_typeinf_timing_end(inference_start, is_recompile);
                return codeinst;
            }
        }
        else {
            codeinst = jl_method_inferred_with_abi(mi, world);
            if (!codeinst) {
                jl_method_instance_t *unspec = jl_get_unspecialized(def);
                if ((jl_value_t*)unspec == jl_nothing)
                    unspec = mi;
                else
                    codeinst = jl_method_compiled(unspec, world);
                if (!codeinst || jl_atomic_load_relaxed(&codeinst->invoke) == NULL) {
                    // while bootstrapping, compile for this world only, so that global reads can be resolved
                    int only_world = world == bootstrap_world && jl_is_method(def);
                    codeinst = jl_get_method_uninferred(unspec, (jl_value_t*)jl_any_type,
                        only_world ? world : 1, only_world ? world : ~(size_t)0, NULL, NULL);
                    // ask codegen to make the fptr for unspec
                    jl_callptr_t ucache_invoke = jl_atomic_load_acquire(&codeinst->invoke);
                    if (ucache_invoke == NULL) {
                        if ((!jl_is_method(def) || def->source == jl_nothing) &&
                            !jl_cached_uninferred(jl_atomic_load_relaxed(&jl_get_ci_mi(codeinst)->cache), world)) {
                            // end the timing region before escaping, so the task's
                            // reentrant_timing bit is not left set if this is caught
                            jl_typeinf_timing_end(inference_start, is_recompile);
                            jl_throw(jl_new_struct(jl_missingcodeerror_type, (jl_value_t*)mi));
                        }
                        jl_generate_fptr_for_unspecialized(codeinst);
                    }
                }
                if (need_copy_to_mi_cache(mi->sparam_vals, unspec, cause)) {
                    // only these care about the exact specTypes (actually sparam_vals), otherwise we can use it directly
                    codeinst = copy_to_mi_cache(mi, codeinst);
                }
                else {
                    mi2 = unspec;
                }
            }
        }
    }
    promote_cache_method(F, args, nargs, world, mi2, mi == mi2 ? mi->specTypes : normalize_to_cacheable_sig(mi), cause);
    jl_typeinf_timing_end(inference_start, is_recompile);
    return codeinst;
}

jl_code_instance_t *jl_compile_method_internal(jl_method_instance_t *mi, size_t world)
{
    return jl_compile_method_very_internal(mi, world, NULL, NULL, 0, TRIGGER_FOREIGN);
}

jl_value_t *jl_fptr_const_return(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *m)
{
    return m->rettype_const;
}

jl_value_t *jl_fptr_args(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *m)
{
    jl_fptr_args_t invoke = jl_atomic_load_relaxed(&m->specptr.fptr1);
    assert(invoke && "Forgot to set specptr for jl_fptr_args!");
    return invoke(f, args, nargs);
}

// Out-of-line entry point for `jl_sparam_defined_value`, for reads of runtime
// static-parameter env slots from generated code: returns the slot's defined
// value (a pinned uncertainty marker reads as its `==`-representative), or
// NULL when the slot is genuinely undefined.
JL_DLLEXPORT jl_value_t *jl_sparam_slot_value(jl_value_t *sp JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    return jl_sparam_defined_value(sp);
}

jl_value_t *jl_fptr_sparam(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *m)
{
    jl_svec_t *sparams = jl_get_ci_mi(m)->sparam_vals;
    assert(sparams != jl_emptysvec);
    jl_fptr_sparam_t invoke = jl_atomic_load_relaxed(&m->specptr.fptr3);
    assert(invoke && "Forgot to set specptr for jl_fptr_sparam!");
    return invoke(f, args, nargs, sparams);
}

static jl_value_t *jl_fptr_wait_for_compiled(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *m) JL_CANSAFEPOINT
{
    jl_callptr_t invoke = jl_atomic_load_acquire(&m->invoke);
    if (invoke == &jl_fptr_wait_for_compiled) {
        int64_t last_alloc = jl_options.malloc_log ? jl_gc_diff_total_bytes() : 0;
        int last_errno = errno;
#ifdef _OS_WINDOWS_
        DWORD last_error = GetLastError();
#endif
        jl_compile_codeinst(m);
#ifdef _OS_WINDOWS_
        SetLastError(last_error);
#endif
        errno = last_errno;
        if (jl_options.malloc_log)
            jl_gc_sync_total_bytes(last_alloc); // discard allocation count from compilation
        invoke = jl_atomic_load_acquire(&m->invoke);
    }
    return invoke(f, args, nargs, m);
}

// test whether codeinst->invoke is usable already without further compilation needed
JL_DLLEXPORT int jl_is_compiled_codeinst(jl_code_instance_t *codeinst)
{
    jl_callptr_t invoke = jl_atomic_load_relaxed(&codeinst->invoke);
    if (invoke == NULL || invoke == &jl_fptr_wait_for_compiled)
        return 0;
    return 1;
}

JL_DLLEXPORT const jl_callptr_t jl_fptr_args_addr = &jl_fptr_args;

JL_DLLEXPORT const jl_callptr_t jl_fptr_const_return_addr = &jl_fptr_const_return;

JL_DLLEXPORT const jl_callptr_t jl_fptr_sparam_addr = &jl_fptr_sparam;

JL_DLLEXPORT const jl_callptr_t jl_f_opaque_closure_call_addr = (jl_callptr_t)&jl_f_opaque_closure_call;

JL_DLLEXPORT const jl_callptr_t jl_fptr_wait_for_compiled_addr = &jl_fptr_wait_for_compiled;

// Return the index of the invoke api, if known
JL_DLLEXPORT int32_t jl_invoke_api(jl_code_instance_t *codeinst)
{
    jl_callptr_t f = jl_atomic_load_relaxed(&codeinst->invoke);
    if (f == NULL)
        return 0;
    jl_invoke_api_t t = jl_callptr_invoke_api(f);
    return t == JL_INVOKE_SPECSIG ? -1 : (int32_t)t;
}

JL_DLLEXPORT jl_value_t *jl_normalize_to_compilable_sig(jl_tupletype_t *ti, jl_svec_t *env, jl_method_t *m,
                                                        int return_if_compileable) JL_CANSAFEPOINT
{
    jl_tupletype_t *tt = NULL;
    jl_svec_t *newparams = NULL;
    JL_GC_PUSH2(&tt, &newparams);
    intptr_t max_varargs = get_max_varargs(m, NULL);
    jl_compilation_sig(ti, env, m, max_varargs, &newparams);
    int is_compileable = ((jl_datatype_t*)ti)->isdispatchtuple;
    if (newparams) {
        tt = (jl_datatype_t*)jl_apply_tuple_type(newparams, 1);
        if (!is_compileable) {
            // compute new env, if used below
            jl_value_t *ti = jl_type_intersection_env((jl_value_t*)tt, (jl_value_t*)m->sig, &newparams);
            assert(ti != jl_bottom_type); (void)ti;
            env = newparams;
        }
    }
    else {
        tt = ti;
    }
    if (!is_compileable)
        is_compileable = jl_isa_compileable_sig(tt, env, m);
    JL_GC_POP();
    return (!return_if_compileable || is_compileable) ? (jl_value_t*)tt : jl_nothing;
}

JL_DLLEXPORT jl_method_instance_t *jl_normalize_to_compilable_mi(jl_method_instance_t *mi JL_PROPAGATES_ROOT)
{
    jl_method_t *def = mi->def.method;
    if (!jl_is_method(def) || !jl_is_datatype(mi->specTypes) || def->is_for_opaque_closure)
        return mi;
    jl_value_t *compilationsig = jl_normalize_to_compilable_sig((jl_datatype_t*)mi->specTypes, mi->sparam_vals, def, 1);
    if (compilationsig == jl_nothing || jl_egal(compilationsig, mi->specTypes))
        return mi;
    jl_svec_t *env = NULL;
    JL_GC_PUSH2(&compilationsig, &env);
    jl_value_t *ti = jl_type_intersection_env((jl_value_t*)compilationsig, (jl_value_t*)def->sig, &env);
    assert(ti != jl_bottom_type); (void)ti;
    mi = jl_specializations_get_linfo(def, (jl_value_t*)compilationsig, env);
    JL_GC_POP();
    return mi;
}

// return a MethodInstance for a compileable method_match, if valid
static jl_value_t *jl_method_match_to_mi(jl_method_match_t *match, size_t world, size_t min_valid, size_t max_valid) JL_CANSAFEPOINT
{
    jl_method_t *m = match->method;
    JL_GC_PROMISE_ROOTED(m);
    jl_svec_t *env = match->sparams;
    jl_tupletype_t *ti = match->spec_types;
    jl_value_t *mi = jl_nothing;
    if (jl_is_datatype(ti)) {
        jl_value_t *tt = jl_normalize_to_compilable_sig(ti, env, m, 1);
        if (tt != jl_nothing) {
            JL_GC_PUSH2(&tt, &env);
            if (!jl_egal(tt, (jl_value_t*)ti)) {
                jl_value_t *ti = jl_type_intersection_env((jl_value_t*)tt, (jl_value_t*)m->sig, &env);
                assert(ti != jl_bottom_type); (void)ti;
            }
            mi = (jl_value_t*)jl_specializations_get_linfo(m, (jl_value_t*)tt, env);
            JL_GC_POP();
        }
    }
    return mi;
}

// compile-time method lookup
// intersect types with the MT, and return a single compileable specialization that covers the intersection.
jl_value_t *jl_get_specialization1(jl_tupletype_t *types, size_t world)
{
    if (jl_has_free_typevars((jl_value_t*)types))
        return jl_nothing; // don't poison the cache due to a malformed query
    if (!jl_has_concrete_subtype((jl_value_t*)types))
        return jl_nothing;

    // find if exactly 1 method matches (issue #7302)
    size_t min_valid2 = 1;
    size_t max_valid2 = ~(size_t)0;
    int ambig = 0;
    jl_value_t *matches = jl_matching_methods(types, jl_nothing, 1, 1, world, &min_valid2, &max_valid2, &ambig);
    if (matches == jl_nothing || jl_array_nrows(matches) != 1 || ambig)
        return jl_nothing;
    JL_GC_PUSH1(&matches);
    jl_method_match_t *match = (jl_method_match_t*)jl_array_ptr_ref(matches, 0);
    jl_value_t *mi = jl_method_match_to_mi(match, world, min_valid2, max_valid2);
    JL_GC_POP();
    return mi;
}

// Try to get a MethodInstance for a precompile() call. This uses a special kind of lookup that
// tries to find a method for which the requested signature is compileable.
JL_DLLEXPORT jl_value_t *jl_get_compile_hint_specialization(jl_tupletype_t *types JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT
{
    if (jl_has_free_typevars((jl_value_t*)types))
        return jl_nothing; // don't poison the cache due to a malformed query
    if (!jl_has_concrete_subtype((jl_value_t*)types))
        return jl_nothing;

    size_t min_valid2 = 1;
    size_t max_valid2 = ~(size_t)0;
    int ambig = 0;
    jl_value_t *matches = jl_matching_methods(types, jl_nothing, -1, 0, world, &min_valid2, &max_valid2, &ambig);
    size_t i, n = jl_array_nrows(matches);
    if (n == 0)
        return jl_nothing;
    JL_GC_PUSH1(&matches);
    jl_method_match_t *match = NULL;
    if (n == 1) {
        match = (jl_method_match_t*)jl_array_ptr_ref(matches, 0);
    }
    else if (jl_is_datatype(types)) {
        // first, select methods for which `types` is compileable
        size_t count = 0;
        for (i = 0; i < n; i++) {
            jl_method_match_t *match1 = (jl_method_match_t*)jl_array_ptr_ref(matches, i);
            if (jl_isa_compileable_sig(types, match1->sparams, match1->method))
                jl_array_ptr_set(matches, count++, (jl_value_t*)match1);
        }
        jl_array_del_end((jl_array_t*)matches, n - count);
        n = count;
        // now remove methods that are more specific than others in the list.
        // this is because the intent of precompiling e.g. f(::DataType) is to
        // compile that exact method if it exists, and not lots of f(::Type{X}) methods
        int exclude;
        count = 0;
        for (i = 0; i < n; i++) {
            jl_method_match_t *match1 = (jl_method_match_t*)jl_array_ptr_ref(matches, i);
            exclude = 0;
            for (size_t j = n-1; j > i; j--) {  // more general methods maybe more likely to be at end
                jl_method_match_t *match2 = (jl_method_match_t*)jl_array_ptr_ref(matches, j);
                if (jl_method_morespecific(match1->method, match2->method)) {
                    exclude = 1;
                    break;
                }
            }
            if (!exclude)
                jl_array_ptr_set(matches, count++, (jl_value_t*)match1);
            if (count > 1)
                break;
        }
        // at this point if there are 0 matches left we found nothing, or if there are
        // more than one the request is ambiguous and we ignore it.
        if (count == 1)
            match = (jl_method_match_t*)jl_array_ptr_ref(matches, 0);
    }
    jl_value_t *mi = jl_nothing;
    if (match != NULL) {
        JL_GC_PROMISE_ROOTED(match); // by `matches`
        mi = jl_method_match_to_mi(match, world, min_valid2, max_valid2);
    }
    JL_GC_POP();
    return mi;
}

JL_DLLEXPORT void jl_compile_method_instance(jl_method_instance_t *mi, jl_tupletype_t *types, size_t world)
{
    jl_atomic_fetch_or_relaxed(&mi->flags, JL_MI_FLAGS_MASK_PRECOMPILED);
    if (jl_generating_output()) {
        jl_atomic_store_relaxed(&mi->precompile, 1);
        jl_push_newly_inferred((jl_value_t*)mi);
    }
    else {
        // Otherwise (this branch), assuming we are at runtime (normal JIT) and
        // we should generate the native code immediately in preparation for use.
        (void)jl_compile_method_internal(mi, world);
    }
}

JL_DLLEXPORT void jl_compile_method_sig(jl_method_t *m, jl_value_t *types, jl_svec_t *env, size_t world)
{
    jl_method_instance_t *mi = jl_specializations_get_linfo(m, types, env);
    jl_compile_method_instance(mi, NULL, world);
}

JL_DLLEXPORT int jl_is_compilable(jl_tupletype_t *types) JL_CANSAFEPOINT
{
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    jl_value_t *mi = jl_get_compile_hint_specialization(types, world);
    return mi == jl_nothing ? 0 : 1;
}

JL_DLLEXPORT int jl_compile_hint(jl_tupletype_t *types)
{
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    jl_value_t *mi = jl_get_compile_hint_specialization(types, world);
    if (mi == jl_nothing)
        return 0;
    JL_GC_PROMISE_ROOTED(mi);
    jl_compile_method_instance((jl_method_instance_t*)mi, types, world);
    return 1;
}


// add type of `f` to front of argument tuple type
jl_value_t *jl_argtype_with_function(jl_value_t *f, jl_value_t *types0)
{
    return jl_argtype_with_function_type(jl_is_type(f) ? (jl_value_t*)jl_wrap_Type(f) : jl_typeof(f), types0);
}

jl_value_t *jl_argtype_with_function_type(jl_value_t *ft JL_MAYBE_UNROOTED, jl_value_t *types0)
{
    jl_value_t *types = jl_unwrap_unionall(types0);
    size_t l = jl_nparams(types);
    jl_value_t *tt = NULL;
    JL_GC_PUSH2(&tt, &ft);
    tt = (jl_value_t*)jl_alloc_svec(1+l);
    jl_svecset(tt, 0, ft);
    for (size_t i = 0; i < l; i++)
        jl_svecset(tt, i+1, jl_tparam(types,i));
    tt = (jl_value_t*)jl_apply_tuple_type((jl_svec_t*)tt, 1);
    tt = jl_rewrap_unionall_(tt, types0);
    JL_GC_POP();
    return tt;
}

// undo jl_argtype_with_function transform
jl_value_t *jl_argtype_without_function(jl_value_t *ftypes)
{
    jl_value_t *types = jl_unwrap_unionall(ftypes);
    size_t l = jl_nparams(types);
    if (l == 1 && jl_is_vararg(jl_tparam0(types)))
        return ftypes;
    jl_value_t *tt = (jl_value_t*)jl_alloc_svec(l - 1);
    JL_GC_PUSH1(&tt);
    for (size_t i = 1; i < l; i++)
        jl_svecset(tt, i - 1, jl_tparam(types, i));
    tt = (jl_value_t*)jl_apply_tuple_type((jl_svec_t*)tt, 0);
    tt = jl_rewrap_unionall_(tt, types);
    JL_GC_POP();
    return tt;
}

#ifdef JL_TRACE
static int trace_en = 0;
static int error_en = 1;
static void __attribute__ ((unused)) enable_trace(int x) { trace_en=x; }
static void show_call(jl_value_t *F, jl_value_t **args, uint32_t nargs)
{
    jl_static_show(JL_STDOUT, F);
    jl_printf(JL_STDOUT, "(");
    for(size_t i=0; i < nargs; i++) {
        if (i > 0) jl_printf(JL_STDOUT, ", ");
        jl_static_show(JL_STDOUT, jl_typeof(args[i]));
    }
    jl_printf(JL_STDOUT, ")");
}
#endif

STATIC_INLINE jl_value_t *verify_type(jl_value_t *v) JL_NOTSAFEPOINT
{
    assert(v && jl_typeof(v) && jl_typeof(jl_typeof(v)) == (jl_value_t*)jl_datatype_type);
    return v;
}

// Kept out of line so that the frame of every dynamic call (`jl_apply_generic`) stays small
// `deferred`: if not NULL, the CodeInstance whose trampolines to point at the compiled
// code before calling it (see jl_invoke_deferred)
static NOINLINE jl_value_t *_jl_invoke_compile(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc, size_t world,
   enum internal_compilation_triggers cause, jl_code_instance_t *deferred) JL_CANSAFEPOINT
{
    int64_t last_alloc = jl_options.malloc_log ? jl_gc_diff_total_bytes() : 0;
    int last_errno = errno;
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif
    jl_code_instance_t *codeinst = jl_compile_method_very_internal(mfunc, world, F, args, nargs, cause);
#ifdef _OS_WINDOWS_
    SetLastError(last_error);
#endif
    errno = last_errno;
    if (jl_options.malloc_log)
        jl_gc_sync_total_bytes(last_alloc); // discard allocation count from compilation
    if (deferred)
        jl_jit_link_deferred_stubs(deferred);
    jl_callptr_t invoke = jl_atomic_load_acquire(&codeinst->invoke);
    jl_value_t *res = invoke(F, args, nargs, codeinst);
    return verify_type(res);
}

STATIC_INLINE jl_value_t *_jl_invoke(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc, size_t world,
   enum internal_compilation_triggers cause) JL_CANSAFEPOINT
{
    jl_code_instance_t *codeinst = NULL;
    jl_callptr_t invoke = jl_method_compiled_callptr(mfunc, world, &codeinst);
    if (invoke) {
        jl_value_t *res = invoke(F, args, nargs, codeinst);
        return verify_type(res);
    }
    return _jl_invoke_compile(F, args, nargs, mfunc, world, cause, NULL);
}

JL_DLLEXPORT jl_value_t *jl_invoke(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc)
{
    size_t world = jl_current_task->world_age;
    return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_FOREIGN);
}

// A call from compiled code to `codeinst`, which had no code when its caller was linked, as
// when it was left out of its caller's batch because the call might not run (see
// `add_codeinsts_to_jit!`), so is made through a trampoline (see linkCallTarget). Compiles
// the callee if it has no code yet, and points the trampolines for calls to it at its code,
// so that from then on they go straight there.
JL_DLLEXPORT jl_value_t *jl_invoke_deferred(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_code_instance_t *codeinst)
{
    size_t world = jl_current_task->world_age;
    jl_method_instance_t *mfunc = jl_get_ci_mi(codeinst);
    jl_code_instance_t *compiled = NULL;
    jl_callptr_t invoke = jl_method_compiled_callptr(mfunc, world, &compiled);
    if (!invoke)
        return _jl_invoke_compile(F, args, nargs, mfunc, world, TRIGGER_FOREIGN, codeinst);
    jl_jit_link_deferred_stubs(codeinst);
    return verify_type(invoke(F, args, nargs, compiled));
}

jl_value_t *jl_invoke_target(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_value_t *target)
{
    if (jl_is_method_instance(target))
        return jl_invoke(F, args, nargs, (jl_method_instance_t*)target);
    assert(jl_is_code_instance(target));
    jl_code_instance_t *codeinst = (jl_code_instance_t*)target;
    assert(jl_atomic_load_relaxed(&codeinst->min_world) <= jl_current_task->world_age &&
           jl_current_task->world_age <= jl_atomic_load_relaxed(&codeinst->max_world));
    jl_callptr_t invoke = jl_atomic_load_acquire(&codeinst->invoke);
    if (!invoke) {
        jl_compile_codeinst(codeinst);
        invoke = jl_atomic_load_acquire(&codeinst->invoke);
    }
    if (invoke)
        return invoke(F, args, nargs, codeinst);
    if (codeinst->owner != jl_nothing)
        jl_error("Failed to invoke or compile external codeinst");
    return jl_invoke(F, args, nargs, jl_get_ci_mi(codeinst));
}

// Apply the modify function `op`, using the forwarded op_target from `:invoke_modify` if present
jl_value_t *jl_apply_modifyop(jl_value_t *op, jl_value_t **args, jl_value_t *op_target)
{
    if (op_target)
        return jl_invoke_target(op, args, 2, op_target);
    return jl_apply_generic(op, args, 2);
}

jl_value_t *jl_invoke_fromdispatch(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc)
{
    size_t world = jl_current_task->world_age;
    return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_DISPATCH);
}

// Used by jl_eval_thunk to invoke top-level thunks.  They will be
// garbage-collectable as soon as they are invoked, so their ORC symbols must be
// unregistered before we enter invoke, which may never return.
jl_value_t *jl_invoke_oneshot(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc)
{
    size_t world = jl_current_task->world_age;

    int64_t last_alloc = jl_options.malloc_log ? jl_gc_diff_total_bytes() : 0;
    int last_errno = errno;
#ifdef _OS_WINDOWS_
    DWORD last_error = GetLastError();
#endif
    jl_code_instance_t *codeinst = jl_compile_method_very_internal(mfunc, world, F, args, nargs, TRIGGER_NONE);
    if (jl_options.malloc_log)
        jl_gc_sync_total_bytes(last_alloc); // discard allocation count from compilation
    uint8_t specsigflags;
    jl_callptr_t invoke;
    void *specptr;
    jl_read_codeinst_invoke(codeinst, &specsigflags, &invoke, &specptr, 1);
    jl_jit_unregister_ci(codeinst);
#ifdef _OS_WINDOWS_
    SetLastError(last_error);
#endif
    errno = last_errno;

    jl_value_t *res = invoke(F, args,  nargs, codeinst);
    return verify_type(res);
}

jl_value_t *jl_invoke_oc(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_method_instance_t *mfunc)
{
    jl_opaque_closure_t *oc = (jl_opaque_closure_t*)F;
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    size_t world = oc->world;
    ct->world_age = world;
    jl_value_t *ret = _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_NONE);
    ct->world_age = last_age;
    return ret;
}

STATIC_INLINE int sig_match_fast(jl_value_t *arg1t, jl_value_t **args, jl_value_t **sig, size_t n) JL_NOTSAFEPOINT
{
    // NOTE: This function is a huge performance hot spot!!
    if (arg1t != sig[0])
        return 0;
    size_t i;
    for (i = 1; i < n; i++) {
        jl_value_t *decl = sig[i];
        jl_value_t *a = args[i - 1];
        if (jl_typeof(a) != decl) {
            /*
              we are only matching concrete types here, and those types are
              hash-consed, so pointer comparison should work.
            */
            return 0;
        }
    }
    return 1;
}

_Atomic(jl_typemap_entry_t*) call_cache[N_CALL_CACHE] JL_GLOBALLY_ROOTED;
static _Atomic(uint8_t) pick_which[N_CALL_CACHE];
#ifdef JL_GF_PROFILE
size_t ncalls;
void call_cache_stats()
{
    int pick_which_stat[4] = {0, 0, 0, 0};
    int i, count = 0;
    for (i = 0; i < N_CALL_CACHE; i++) {
        if (jl_atomic_load_relaxed(&call_cache[i]))
            count++;
        ++pick_which_stat[jl_atomic_load_relaxed(&pick_which[i]) & 3];
    }
    jl_safe_printf("cache occupied: %d / %d; pick_which stats: {%d, %d, %d, %d}\n",
            count, N_CALL_CACHE,
            pick_which_stat[0], pick_which_stat[1], pick_which_stat[2], pick_which_stat[3]);
}
#endif

// compute the entry hashes
// use different parts of the value
// so that a collision across all of
// them is less likely
STATIC_INLINE void call_cache_indices(uint32_t callsite, uint32_t cache_idx[4]) JL_NOTSAFEPOINT
{
    cache_idx[0] = (callsite) & (N_CALL_CACHE - 1);
    cache_idx[1] = (callsite >> 8) & (N_CALL_CACHE - 1);
    cache_idx[2] = (callsite >> 16) & (N_CALL_CACHE - 1);
    cache_idx[3] = (callsite >> 24 | callsite << 8) & (N_CALL_CACHE - 1);
}

// The lookup beyond the call-site cache, kept out of line so that the frame of
// every dynamic call (`jl_apply_generic`) stays small
static NOINLINE jl_method_instance_t *jl_lookup_generic_slow(jl_value_t *F, jl_value_t **args, uint32_t nargs,
                                                             uint32_t callsite, size_t world, int for_call,
                                                             jl_typemap_entry_t **entry_out) JL_CANSAFEPOINT
{
    // recomputed rather than passed in: taking the address of the caller's array
    // would put it on the stack and add a stack-protector check to `jl_apply_generic`
    uint32_t cache_idx[4];
    call_cache_indices(callsite, cache_idx);
    jl_typemap_entry_t *entry = NULL;
    jl_tupletype_t *tt = NULL;
    int64_t last_alloc = 0;
    // if no method was found in the associative cache, check the full cache
    JL_TIMING(METHOD_LOOKUP_FAST, METHOD_LOOKUP_FAST);
    jl_methcache_t *mc = jl_method_table->cache;
    // the lookup can reach a safepoint, and another thread may replace
    // mc->cache (via Base.drop_all_caches), so keep the root rooted
    jl_typemap_t *cache = jl_atomic_load_relaxed(&mc->cache);
    JL_GC_PUSH1(&cache);
    entry = jl_typemap_assoc_exact(cache, F, args, nargs, jl_cachearg_offset(), world);
    JL_GC_POP();
    if (entry == NULL) {
        last_alloc = jl_options.malloc_log ? jl_gc_diff_total_bytes() : 0;
        tt = arg_type_tuple(F, args, nargs);
    }
    if (entry != NULL && entry->isleafsig && entry->guardsigs == jl_emptysvec) {
        // put the entry into the cache if it's valid for a leafsig lookup,
        // using pick_which to slightly randomize where it ends up
        // (intentionally not atomically synchronized, since we're just using it for randomness)
        // TODO: use the thread's `cong` instead as a source of randomness
        int which = jl_atomic_load_relaxed(&pick_which[cache_idx[0]]) + 1;
        jl_atomic_store_relaxed(&pick_which[cache_idx[0]], which);
        jl_atomic_store_release(&call_cache[cache_idx[which & 3]], entry);
    }

    jl_method_instance_t *mfunc;
    if (entry) {
        mfunc = typemap_entry_linfo(entry);
        // mfunc was found in slow path, so log --trace-dispatch
        if (for_call && record_dispatch_statement_on_first_dispatch(mfunc))
            entry = NULL; // not rooted
        if (entry_out)
            *entry_out = entry;
    }
    else {
        assert(tt);
        // cache miss case
        JL_GC_PUSH1(&tt);
        mfunc = jl_mt_assoc_by_type(jl_method_table, mc, tt, world);
        JL_GC_POP();
        if (jl_options.malloc_log)
            jl_gc_sync_total_bytes(last_alloc); // discard allocation count from compilation
        if (for_call) {
            if (mfunc == NULL) {
#ifdef JL_TRACE
                if (error_en)
                    show_call(F, args, nargs);
#endif
                jl_method_error(F, args, nargs, world);
                // unreachable
            }
            // mfunc was found in slow path, so log --trace-dispatch
            record_dispatch_statement_on_first_dispatch(mfunc);
        }
    }
    return mfunc;
}

STATIC_INLINE jl_method_instance_t *jl_lookup_generic_(jl_value_t *F, jl_value_t **args, uint32_t nargs,
                                                       uint32_t callsite, size_t world, int for_call,
                                                       jl_typemap_entry_t **entry_out) JL_CANSAFEPOINT
{
#ifdef JL_GF_PROFILE
    ncalls++;
#endif
#ifdef JL_TRACE
    int traceen = trace_en; //&& ((char*)&mt < jl_stack_hi-6000000);
    if (traceen && for_call)
        show_call(F, args, nargs);
#endif
    nargs++; // add f to argument count
    jl_value_t *FT = jl_typeof(F);

    /*
      search order:
      check associative hash based on callsite address for leafsig match
      look at concrete signatures
      if there is an exact match, return it
      otherwise look for a matching generic signature
      if no concrete or generic match, raise error
      if no generic match, use the concrete one even if inexact
      otherwise instantiate the generic method and use it
    */
    uint32_t cache_idx[4];
    call_cache_indices(callsite, cache_idx);
    jl_typemap_entry_t *entry;
    jl_method_instance_t *mfunc;
    // check each cache entry to see if it matches
    //#pragma unroll
    //for (i = 0; i < 4; i++) {
    //    LOOP_BODY(i);
    //}
#define LOOP_BODY(_i) do { \
            entry = jl_atomic_load_relaxed(&call_cache[cache_idx[_i]]); \
            if (entry && nargs == jl_svec_len(entry->sig->parameters) && \
                sig_match_fast(FT, args, jl_svec_data(entry->sig->parameters), nargs) && \
                world >= jl_atomic_load_relaxed(&entry->min_world) && world <= jl_atomic_load_relaxed(&entry->max_world)) { \
                goto have_entry; \
            } \
        } while (0);
    LOOP_BODY(0);
    LOOP_BODY(1);
    LOOP_BODY(2);
    LOOP_BODY(3);
#undef LOOP_BODY
    mfunc = jl_lookup_generic_slow(F, args, nargs, callsite, world, for_call, entry_out);
    goto done;
have_entry:
    mfunc = typemap_entry_linfo(entry);
    if (entry_out)
        *entry_out = entry;
done:

#ifdef JL_TRACE
    if (traceen && for_call)
        jl_printf(JL_STDOUT, " at %s:%d\n", jl_symbol_name(mfunc->def.method->file), mfunc->def.method->line);
#endif

    return mfunc;
}

// introspect the expected result of jl_apply_generic (e.g. for applicable and macro expand)
jl_method_instance_t *jl_apply_lookup(jl_value_t **args, size_t nargs, size_t world)
{
    assert(nargs);
    return jl_lookup_generic_(args[0], &args[1], nargs - 1,
            jl_int32hash_fast(jl_return_address()), world, 0, NULL);
}

JL_DLLEXPORT jl_value_t *jl_apply_generic(jl_value_t *F, jl_value_t **args, uint32_t nargs)
{
    size_t world = jl_current_task->world_age;
    jl_method_instance_t *mfunc = jl_lookup_generic_(F, args, nargs,
                                                     jl_int32hash_fast(jl_return_address()),
                                                     world, 1, NULL);
    JL_GC_PROMISE_ROOTED(mfunc);
    return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_DISPATCH);
}

// jl_apply_generic for the interpreter, whose calls would otherwise all share one return
// address in the call-site cache
jl_value_t *jl_apply_generic_site(jl_value_t *F, jl_value_t **args, uint32_t nargs, uint32_t callsite)
{
    size_t world = jl_current_task->world_age;
    jl_method_instance_t *mfunc = jl_lookup_generic_(F, args, nargs, callsite, world, 1, NULL);
    JL_GC_PROMISE_ROOTED(mfunc); // as in jl_apply_generic
    return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_DISPATCH);
}

// What a call site's cache matches an argument on: its type, or TypeEgal{T} for an argument
// that is the type T, on whose value dispatch can depend (NULL for a T with free typevars,
// which is not cached). No argument has a TypeEgal{T} as its type, so the two cannot be confused.
static jl_value_t *site_key(jl_value_t *a) JL_CANSAFEPOINT
{
    jl_value_t *t = jl_typeof(a);
    if (!jl_is_kind(t))
        return t;
    return jl_has_free_typevars(a) ? NULL : jl_wrap_TypeEgal(a);
}

STATIC_INLINE int site_key_matches(jl_value_t *k, jl_value_t *a) JL_NOTSAFEPOINT
{
    return jl_typeof(a) == k || (jl_is_typeegal(k) && jl_egal(jl_typeegal_T(k), a));
}

// jl_apply_generic for an interpreted call site with a cache of one dispatch, `sites[i]`:
// svec(typemap entry, key of F, key of each argument), or NULL. A hit costs a comparison
// per argument and a world check; on a miss the call is dispatched as usual, and replaces
// what the site holds when its lookup found a method cache entry.
jl_value_t *jl_apply_generic_cached(jl_value_t *F, jl_value_t **args, uint32_t nargs,
                                    jl_genericmemory_t *sites, size_t i, uint32_t callsite,
                                    size_t world)
{
    _Atomic(jl_value_t*) *slot = &((_Atomic(jl_value_t*)*)jl_genericmemory_ptr_data(sites))[i];
    jl_svec_t *site = (jl_svec_t*)jl_atomic_load_acquire(slot);
    // (the interpreter keeps other things at a site, which are never a typemap entry)
    if (site != NULL && jl_svec_len(site) == nargs + 2 && site_key_matches(jl_svecref(site, 1), F) &&
            jl_typetagis(jl_svecref(site, 0), jl_typemap_entry_type)) {
        uint32_t j;
        for (j = 0; j < nargs; j++) {
            if (!site_key_matches(jl_svecref(site, j + 2), args[j]))
                break;
        }
        jl_typemap_entry_t *entry = (jl_typemap_entry_t*)jl_svecref(site, 0);
        if (j == nargs && world >= jl_atomic_load_relaxed(&entry->min_world) &&
                world <= jl_atomic_load_relaxed(&entry->max_world)) {
            jl_method_instance_t *mfunc = typemap_entry_linfo(entry);
            // owned by its method, not by `site`, which another thread may replace
            JL_GC_PROMISE_ROOTED(mfunc);
            return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_DISPATCH);
        }
    }
    jl_typemap_entry_t *entry = NULL;
    jl_method_instance_t *mfunc = jl_lookup_generic_(F, args, nargs, callsite, world, 1, &entry);
    if (entry != NULL) {
        jl_value_t *k = NULL;
        site = NULL;
        JL_GC_PUSH4(&entry, &mfunc, &site, &k);
        site = jl_alloc_svec(nargs + 2);
        jl_svecset(site, 0, (jl_value_t*)entry);
        uint32_t j;
        for (j = 0; j <= nargs; j++) {
            k = site_key(j == 0 ? F : args[j - 1]);
            if (k == NULL)
                break;
            jl_svecset(site, j + 1, k);
        }
        if (j > nargs) {
            jl_atomic_store_release(slot, (jl_value_t*)site);
            jl_gc_wb(sites, slot, site);
        }
        JL_GC_POP();
    }
    JL_GC_PROMISE_ROOTED(mfunc); // as in jl_apply_generic
    return _jl_invoke(F, args, nargs, mfunc, world, TRIGGER_DISPATCH);
}

// buggy way to lookup a method given a list of arguments
JL_DLLEXPORT jl_method_instance_t *jl_method_lookup(jl_value_t **args, size_t nargs, size_t world)
{
    assert(nargs > 0 && "expected caller to handle this case");
    jl_methcache_t *mc = jl_method_table->cache;
    // the lookup can reach a safepoint, and another thread may replace
    // mc->cache (via Base.drop_all_caches), so keep the root rooted
    jl_typemap_entry_t *entry;
    {
        jl_typemap_t *cache = jl_atomic_load_relaxed(&mc->cache);
        JL_GC_PUSH1(&cache);
        entry = jl_typemap_assoc_exact(cache, args[0], &args[1], nargs, jl_cachearg_offset(), world);
        JL_GC_POP();
    }
    if (entry)
        return typemap_entry_linfo(entry);
    jl_tupletype_t *tt = arg_type_tuple(args[0], &args[1], nargs);
    JL_GC_PUSH1(&tt);
    jl_method_instance_t *mi = jl_mt_assoc_by_type(jl_method_table, mc, tt, world);
    JL_GC_POP();
    return mi;
}

static jl_method_match_t *_gf_invoke_lookup(jl_value_t *types JL_PROPAGATES_ROOT, jl_methtable_t *mt, size_t world, int cache_result_recursion, size_t *min_valid, size_t *max_valid)
{
    jl_value_t *unw = jl_unwrap_unionall((jl_value_t*)types);
    if (!jl_is_tuple_type(unw))
        return NULL;
    if (unw == (jl_value_t*)jl_emptytuple_type || jl_tparam0(unw) == jl_bottom_type)
        return NULL;
    jl_methcache_t *mc = ((jl_methtable_t*)mt)->cache;
    jl_value_t *matches = ml_matches((jl_methtable_t*)mt, mc, (jl_tupletype_t*)types, 1, 0, 0, world, cache_result_recursion, min_valid, max_valid, NULL);
    if (matches == jl_nothing || jl_array_nrows(matches) != 1)
        return NULL;
    jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(matches, 0);
    return matc;
}

JL_DLLEXPORT jl_value_t *jl_gf_invoke_lookup(jl_value_t *types, jl_value_t *mt, size_t world)
{
    // Deprecated: Use jl_gf_invoke_lookup_worlds for future development
    size_t min_valid = 0;
    size_t max_valid = ~(size_t)0;
    if (mt == jl_nothing)
        mt = (jl_value_t*)jl_method_table;
    jl_method_match_t *matc = _gf_invoke_lookup(types, (jl_methtable_t*)mt, world, 1, &min_valid, &max_valid);
    if (matc == NULL)
        return jl_nothing;
    return (jl_value_t*)matc->method;
}


JL_DLLEXPORT jl_value_t *jl_gf_invoke_lookup_worlds(jl_value_t *types, jl_value_t *mt, size_t world, size_t *min_world, size_t *max_world)
{
    if (mt == jl_nothing)
        mt = (jl_value_t*)jl_method_table;
    jl_method_match_t *matc = _gf_invoke_lookup(types, (jl_methtable_t*)mt, world, 1, min_world, max_world);
    if (matc == NULL)
        return jl_nothing;
    return (jl_value_t*)matc;
}

// invoke()
// this does method dispatch with a set of types to match other than the
// types of the actual arguments. this means it sometimes does NOT call the
// most specific method for the argument types, so we need different logic.
// first we use the given types to look up a definition, then we perform
// caching and specialization within just that definition.
// every definition has its own private method table for this purpose.
//
// NOTE: assumes argument type is a subtype of the lookup type.
jl_value_t *jl_gf_invoke(jl_value_t *types0, jl_value_t *gf, jl_value_t **args, size_t nargs)
{
    size_t world = jl_current_task->world_age;
    jl_value_t *types = NULL;
    JL_GC_PUSH1(&types);
    types = jl_argtype_with_function((jl_value_t*)gf, types0);
    jl_method_t *method = (jl_method_t*)jl_gf_invoke_lookup(types, jl_nothing, world);
    JL_GC_PROMISE_ROOTED(method);

    if ((jl_value_t*)method == jl_nothing) {
        jl_method_error_bare(gf, types0, world);
        // unreachable
    }

    // now we have found the matching definition.
    // next look for or create a specialization of this definition.
    JL_GC_POP();
    return jl_gf_invoke_by_method(method, gf, args, nargs);
}

jl_value_t *jl_gf_invoke_by_method(jl_method_t *method, jl_value_t *gf, jl_value_t **args, size_t nargs)
{
    jl_method_instance_t *mfunc = NULL;
    jl_typemap_entry_t *tm = NULL;
    jl_typemap_t *invokes = jl_atomic_load_relaxed(&method->invokes);
    if (invokes != jl_nothing)
        tm = jl_typemap_assoc_exact(invokes, gf, args, nargs, 1, 1);
    if (tm) {
        mfunc = typemap_entry_linfo(tm);
    }
    else {
        int64_t last_alloc = jl_options.malloc_log ? jl_gc_diff_total_bytes() : 0;
        jl_svec_t *tpenv = jl_emptysvec;
        jl_tupletype_t *tt = NULL;
        JL_GC_PUSH2(&tpenv, &tt);
        JL_LOCK(&method->writelock);
        invokes = jl_atomic_load_relaxed(&method->invokes);
        tm = jl_typemap_assoc_exact(invokes, gf, args, nargs, 1, 1);
        if (tm) {
            mfunc = typemap_entry_linfo(tm);
        }
        else {
            tt = arg_type_tuple(gf, args, nargs);
            if (jl_is_unionall(method->sig)) {
                int sub = jl_subtype_matching((jl_value_t*)tt, (jl_value_t*)method->sig, &tpenv);
                assert(sub); (void)sub;
            }
            // TODO: get this mi from jl_specializations_get_linfo instead?
            mfunc = cache_result(NULL, NULL, &method->invokes, (jl_value_t*)method, tt, method, 1, 1, 1, 1, tpenv, /*tt_known_absent*/0);
        }
        JL_UNLOCK(&method->writelock);
        JL_GC_POP();
        if (jl_options.malloc_log)
            jl_gc_sync_total_bytes(last_alloc); // discard allocation count from compilation
    }
    JL_GC_PROMISE_ROOTED(mfunc);
    uint8_t force_trace_dispatch = jl_atomic_load_relaxed(&jl_force_trace_dispatch_enabled);
    if (force_trace_dispatch || jl_options.trace_dispatch != NULL) {
        uint8_t miflags = jl_atomic_load_relaxed(&mfunc->flags);
        uint8_t was_dispatched = miflags & JL_MI_FLAGS_MASK_DISPATCHED;
        if (!was_dispatched) {
            jl_atomic_fetch_or_relaxed(&mfunc->flags, JL_MI_FLAGS_MASK_DISPATCHED);
            record_dispatch_statement(mfunc);
        }
    }
    size_t world = jl_current_task->world_age;
    return _jl_invoke(gf, args, nargs - 1, mfunc, world, TRIGGER_INVOKE);
}

static jl_sym_t *jl_gf_supertype_name(jl_sym_t *name)
{
    size_t l = strlen(jl_symbol_name(name));
    char *prefixed;
    prefixed = (char*)malloc_s(l+2);
    prefixed[0] = '#';
    strcpy(&prefixed[1], jl_symbol_name(name));
    jl_sym_t *tname = jl_symbol(prefixed);
    free(prefixed);
    return tname;
}

// Return value is rooted globally
jl_value_t *jl_new_generic_function_with_supertype(jl_sym_t *name, jl_module_t *module, jl_datatype_t *st, size_t new_world)
{
    // type name is function name prefixed with #
    jl_sym_t *tname = jl_gf_supertype_name(name);
    jl_datatype_t *ftype = (jl_datatype_t*)jl_new_datatype(
            tname, module, st, jl_emptysvec, jl_emptysvec, jl_emptysvec, jl_emptysvec,
            0, 0, 0);
    assert(jl_is_datatype(ftype));
    JL_GC_PUSH1(&ftype);
    jl_gc_write(ftype->name, ftype->name->singletonname, jl_sym_t, name);
    jl_declare_constant_val3(NULL, module, tname, (jl_value_t*)ftype, PARTITION_KIND_CONST, new_world);
    jl_value_t *f = jl_new_struct(ftype);
    jl_gc_write(ftype, ftype->instance, jl_value_t, f);
    JL_GC_POP();
    return (jl_value_t*)f;
}

jl_value_t *jl_new_generic_function(jl_sym_t *name, jl_module_t *module, size_t new_world)
{
    return jl_new_generic_function_with_supertype(name, module, jl_function_type, new_world);
}

struct ml_matches_env {
    // inputs:
    struct typemap_intersection_env match;
    int intersections;
    size_t world;
    int lim;
    int include_ambiguous;
    // results:
    jl_value_t *t; // array of method matches
    jl_method_match_t *matc; // current working method match
};

static jl_method_match_t *make_method_match(jl_tupletype_t *spec_types, jl_svec_t *sparams, jl_method_t *method, int fully_covers) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_method_match_t *match = (jl_method_match_t*)jl_gc_alloc(ct->ptls, sizeof(jl_method_match_t), jl_method_match_type);
    match->spec_types = spec_types;
    match->sparams = sparams;
    match->method = method;
    match->fully_covers = fully_covers != 0;
    return match;
}

// callback for typemap_visitor
//
// This will exit the search early (by returning 0 / false) if the match limit is proven to be
// exceeded early. This is only best-effort, since specificity means that many matched methods
// may be sorted and removed in the output processing for ml_matches and therefore we can only
// conservatively under-approximate the matches during the search.
static int ml_matches_visitor(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure0) JL_CANSAFEPOINT
{
    struct ml_matches_env *closure = container_of(closure0, struct ml_matches_env, match);
    if (closure->intersections == 0 && !closure0->issubty)
        return 1;

    // First, check the world range of the typemap entry to ensure that it intersects
    // the query world. If it does not, narrow the result world range to guarantee
    // excluding it from the results is valid for the full span.
    size_t min_world = jl_atomic_load_relaxed(&ml->min_world);
    size_t max_world = jl_atomic_load_relaxed(&ml->max_world);
    if (closure->world < min_world) {
        // exclude method table entries that are part of a later world
        if (closure->match.max_valid >= min_world)
            closure->match.max_valid = min_world - 1;
        return 1;
    }
    else if (closure->world > max_world) {
        // exclude method table entries that have been replaced in the current world
        if (closure->match.min_valid <= max_world)
            closure->match.min_valid = max_world + 1;
        return 1;
    }
    // Every entry possibly matched here may affect the final answer,
    // whether directly or through ambiguity. Whether it affects the answer can be tricky to compute,
    // and unlikely to be profitable to be exact, so just use the range of every method intersected.
    if (closure->match.min_valid < min_world)
        closure->match.min_valid = min_world;
    if (closure->match.max_valid > max_world)
        closure->match.max_valid = max_world;
    jl_method_t *meth = ml->func.method;
    int only = jl_atomic_load_relaxed(&meth->interferences)->length == 0;
    if (closure->lim >= 0 && only) {
        if (closure->lim == 0) {
            closure->t = jl_an_empty_vec_any;
            return 0;
        }
        closure->lim--;
    }
    if (closure->match.env == JL_ENV_DEFERRED && (jl_value_t*)ml->sig != meth->sig) {
        // ml_matches completes a deferred env against the method's signature
        closure->match.env = jl_type_intersection_env_finish(closure->match.ti, (jl_value_t*)ml->sig);
    }
    closure->matc = make_method_match((jl_tupletype_t*)closure->match.ti,
        closure->match.env, meth,
        closure->match.issubty);
    size_t len = jl_array_nrows(closure->t);
    if (closure->match.issubty && only) {
        if (len == 0)
            closure->t = (jl_value_t*)jl_alloc_vec_any(1);
        else if (len > 1)
            jl_array_del_end((jl_array_t*)closure->t, len - 1);
        jl_array_ptr_set(closure->t, 0, (jl_value_t*)closure->matc);
        return 0;
    }
    if (len == 0) {
        closure->t = (jl_value_t*)jl_alloc_vec_any(1);
        jl_array_ptr_set(closure->t, 0, (jl_value_t*)closure->matc);
    }
    else {
        jl_array_ptr_1d_push((jl_array_t*)closure->t, (jl_value_t*)closure->matc);
    }
    // don't need to consider other similar methods if this ml will always fully intersect with them and dominates all of them
    if (!closure->include_ambiguous || closure->lim != -1)
        typemap_bottom_search(ml, &closure->match);
    return 1;
}

// Visit the candidate methods, starting from t[idx], to determine a possible valid sort ordering,
// where every morespecific method appears before any method which it has a common
// intersection with but is not partly ambiguous with (ambiguity is not transitive, since morespecific is not transitive).
// Implements Tarjan's SCC (strongly connected components) algorithm, simplified to remove the count variable
// Inputs:
//  * `t`: the array of vertexes (method matches)
//  * `idx`: the next vertex to add to the output
//  * `visited`: the state of the algorithm for each vertex in `t`: either 1 if we visited it already or 1+depth if we are visiting it now
//  * `stack`: the state of the algorithm for the current vertex (up to length equal to `t`): the list of all vertexes currently in the depth-first path or in the current SCC
//  * `result`: the output of the algorithm, a sorted list of vertexes (up to length `lim`)
//  * `lim`: either -1 for unlimited matches, or the maximum length for `result` before returning failure (return -1).
//  * `include_ambiguous`: whether to filter out fully ambiguous matches from `result`
//  * `*has_ambiguity`: whether the algorithm does not need to compute if there is an unresolved ambiguity
// Outputs:
//  * `*has_ambiguity`: whether there are any ambiguities that mean the sort order is not exact
// Stack frame for iterative sort_mlmatches implementation
enum sort_state {
    STATE_VISITING,            // Initial visit and setup
    STATE_PROCESSING_INTERFERENCES, // Processing interference loop
    STATE_CHECK_COVERS,        // Check coverage conditions
    STATE_FINALIZE_SCC         // SCC processing and cleanup
};

typedef struct {
    size_t idx;                    // Current method match index
    size_t interference_index;     // Current position in interferences loop
    size_t interference_count;     // Interferences count when the frame was created
    size_t depth;                  // Stack depth when frame created
    size_t cycle;                  // Cycle depth tracking
    jl_method_match_t *matc;       // Current method match
    jl_method_t *m;                // Current method
    jl_value_t *ti;                // Type intersection
    int child_result;              // Result from child recursive call
    enum sort_state state;
} sort_stack_frame_t;

// Returns:
//  * -1: too many matches for lim, other outputs are undefined
//  *  0: the child(ren) have been added to the output
//  * 1+: the children are part of this SCC (up to this depth)
static int sort_mlmatches(jl_array_t *t, size_t idx, arraylist_t *visited, arraylist_t *stack, arraylist_t *result, int lim, int include_ambiguous, jl_method_t *minmaxm, int *has_ambiguity) JL_CANSAFEPOINT
{
    // Use arraylist_t for explicit stack of processing frames
    arraylist_t frame_stack;
    arraylist_new(&frame_stack, 0);

    // Push initial frame
    sort_stack_frame_t initial_frame = {
        .idx = idx,
        .interference_index = 0,
        .interference_count = 0,
        .depth = 0,
        .cycle = 0,
        .matc = NULL,
        .m = NULL,
        .ti = NULL,
        .child_result = 0,
        .state = STATE_VISITING
    };
    arraylist_push(&frame_stack, memcpy(malloc(sizeof(sort_stack_frame_t)), &initial_frame, sizeof(sort_stack_frame_t)));

    int final_result = 0;

    while (1) {
        sort_stack_frame_t *current = (sort_stack_frame_t*)frame_stack.items[frame_stack.len - 1];
        JL_GC_PROMISE_ROOTED(current->m);
        JL_GC_PROMISE_ROOTED(current->ti);

        switch (current->state) {
            case STATE_VISITING: {
                size_t cycle = (size_t)visited->items[current->idx];
                if (cycle != 0) {
                    final_result = cycle - 1;
                    goto propagate_to_parent;
                }

                arraylist_push(stack, (void*)current->idx);
                current->depth = stack->len;
                visited->items[current->idx] = (void*)(1 + current->depth);
                current->matc = (jl_method_match_t*)jl_array_ptr_ref(t, current->idx);
                current->m = current->matc->method;
                current->ti = (jl_value_t*)current->matc->spec_types;
                current->cycle = current->depth;
                current->interference_count = jl_atomic_load_relaxed(&current->m->interferences)->length;
                current->interference_index = 0;
                current->state = STATE_PROCESSING_INTERFERENCES;
                break;
            }

            case STATE_PROCESSING_INTERFERENCES: {
                // If we have a child result to process, handle it first
                if (current->child_result != 0) {
                    if (current->child_result == -1) {
                        final_result = -1;
                        goto propagate_to_parent;
                    }
                    // record the cycle will resolve at depth "cycle"
                    if (current->child_result && current->child_result < current->cycle)
                        current->cycle = current->child_result;
                    current->child_result = 0; // Clear after processing
                }

                // Process interferences iteratively.
                while (current->interference_index < current->interference_count) {
                    jl_genericmemory_t *interferences = jl_atomic_load_relaxed(&current->m->interferences);
                    jl_method_t *m2 = (jl_method_t*)jl_genericmemory_ptr_ref(interferences, current->interference_index);
                    current->interference_index++;

                    if (m2 == NULL)
                        continue;
                    if (jl_atomic_load_relaxed(&m2->dispatch_status) & METHOD_SIG_NO_LOSERS)
                        continue; // not strictly morespecific than anything

                    int childidx = find_method_in_matches(t, m2);
                    if (childidx < 0 || (size_t)childidx == current->idx)
                        continue;

                    int child_cycle = (size_t)visited->items[childidx];
                    if (child_cycle == 1)
                        continue; // already handled
                    if (child_cycle != 0 && child_cycle - 1 >= current->cycle)
                        continue; // already part of this cycle
                    if (method_in_interferences(current->m, m2))
                        continue;

                    // m2 is morespecific, so attempt to visit it first
                    if (child_cycle != 0) {
                        // Child already being processed, use cached result
                        int child_result = child_cycle - 1;
                        if (child_result == -1) {
                            final_result = -1;
                            goto propagate_to_parent;
                        }
                        if (child_result && child_result < current->cycle)
                            current->cycle = child_result;
                    }
                    else {
                        // Need to process child - push new frame and pause current processing
                        sort_stack_frame_t child_frame = {
                            .idx = childidx,
                            .interference_index = 0,
                            .interference_count = 0,
                            .depth = 0,
                            .cycle = 0,
                            .matc = NULL,
                            .m = NULL,
                            .ti = NULL,
                            .child_result = 0,
                            .state = STATE_VISITING
                        };
                        arraylist_push(&frame_stack, memcpy(malloc(sizeof(sort_stack_frame_t)), &child_frame, sizeof(sort_stack_frame_t)));
                        goto continue_main_loop; // Resume processing after child completes
                    }
                }

                current->state = STATE_CHECK_COVERS;
                break;
            }

            case STATE_CHECK_COVERS: {
                // There is some probability that this method is already fully covered
                // now, and we can delete this vertex now without anyone noticing.
               if (check_interferences_covers(current->m, current->ti, t, visited, minmaxm, include_ambiguous, has_ambiguity)) {
                    visited->items[current->idx] = (void*)1;
                }
                else if (check_fully_ambiguous(current->m, current->ti, t, include_ambiguous, has_ambiguity)) {
                    visited->items[current->idx] = (void*)1;
                }

                // If there were no cycles hit either, then we can potentially delete all of its edges too.
                if ((size_t)visited->items[current->idx] == 1 && stack->len == current->depth) {
                    // n.b. cycle might be < depth, if we had a cycle with a child
                    // idx, but since we are on the top of the stack, nobody
                    // observed that and so we are content to ignore this
                    size_t childidx = (size_t)arraylist_pop(stack);
                    assert(childidx == current->idx); (void)childidx;
                    final_result = 0;
                    goto propagate_to_parent;
                }

                if (current->cycle != current->depth) {
                    final_result = current->cycle;
                    goto propagate_to_parent;
                }

                current->state = STATE_FINALIZE_SCC;
                break;
            }

            case STATE_FINALIZE_SCC: {
                // If this is in an SCC group, do some additional checks before returning or setting has_ambiguity
                if (current->depth != stack->len) {
                    int scc_count = 0;
                    for (size_t i = current->depth - 1; i < stack->len; i++) {
                        size_t childidx = (size_t)stack->items[i];
                        if (visited->items[childidx] == (void*)1)
                            continue;
                        scc_count++;
                    }
                    if (scc_count > 1)
                        *has_ambiguity = 1;
                }

                // copy this cycle into the results
                for (size_t i = current->depth - 1; i < stack->len; i++) {
                    size_t childidx = (size_t)stack->items[i];
                    if ((size_t)visited->items[childidx] == 1)
                        continue;
                    assert(visited->items[childidx] == (void*)(2 + i));
                    visited->items[childidx] = (void*)1;
                    if (lim == -1 || result->len < lim)
                        arraylist_push(result, (void*)childidx);
                    else {
                        final_result = -1;
                        goto propagate_to_parent;
                    }
                }

                // now finally cleanup the stack
                while (stack->len >= current->depth) {
                    size_t childidx = (size_t)arraylist_pop(stack);
                    assert(visited->items[childidx] == (void*)1); (void)childidx;
                }

                final_result = 0;
                goto propagate_to_parent;
            }
        }

        continue_main_loop:
            continue;

        propagate_to_parent:
            // Propagate result to parent if exists
            free(arraylist_pop(&frame_stack));
            if (frame_stack.len == 0)
                break;
            sort_stack_frame_t *parent = (sort_stack_frame_t*)frame_stack.items[frame_stack.len - 1];
            parent->child_result = final_result;
    }
    assert(frame_stack.len == 0);
    arraylist_free(&frame_stack);
    return final_result;
}


// Sort the intersecting matches in `t` (a Vector{Any} of MethodMatch, as
// collected for a single query type) into dispatch order, removing every match
// that can never be the dispatch target over its intersection with the query
// (being fully covered by more specific methods). When `approximate_ambig`
// is set, the caller does not need *has_ambiguity computed accurately and it
// is pessimistically set to 1 without attempting to prove otherwise.
// Returns the new length of `t`, or -1 if `lim` was exceeded (in which case
// the contents of `t` are left in an unspecified state).
//
// Dispatch selects a match only when it is morespecific than every other
// applicable match, so a call is ambiguous whenever no match beats all the
// others. That has two shapes, which the two checks will correspond to: a pair
// that is unordered (a mutual ambiguity, `check_fully_ambiguous`) or a
// specificity cycle, where every match is beaten by another one (the SCC pass in
// `sort_mlmatches`). A match is reportable when it can be selected somewhere in
// its region, and also when it blocks another match from being selected there
// and include_ambiguous is set -- dominance alone therefore justifies removing
// it from the selection answer, while `sort_method_matches` separately keeps
// enough blockers to witness each ambiguity it reports.
static ssize_t sort_method_matches(jl_array_t *t, int lim, int include_ambiguous, int approximate_ambig, int *has_ambiguity_out) JL_CANSAFEPOINT
{
    int has_ambiguity = 0;
    size_t i, j, len = jl_array_nrows(t);
    size_t len_in = len;

    // the 'minmax' method is a method that (1) fully-covers the queried type, and (2) is
    // more-specific than any other fully-covering method (but if !all_subtypes, there are
    // non-fully-covering methods to which it is _likely_ not more specific).
    // n.b. its absence does not mean the query is unresolvable, and in particular
    // must not be short-circuited into an empty result: the sort below still has to
    // run to compute `has_ambiguity` and to keep the matches that witness the
    // ambiguity, else an ambiguous call would be reported as having no applicable
    // method (see test `AmbigNoBeatAll`).
    jl_method_match_t *minmax = NULL;
    size_t minmax_idx = 0;
    int minmax_dominates = 0;
    int any_subtypes = 0;
    if (len > 1) {
        // First try to pre-process the results to find the most specific option
        // among the fully-covering methods, since we can do this in O(n^2)
        // time, and the rest is O(n^3).
        //   - First, find a candidate for the best of these method results.
        for (i = 0; i < len; i++) {
            jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(t, i);
            if (matc->fully_covers) {
                any_subtypes = 1;
                jl_method_t *m = matc->method;
                // A fully-covering match with an empty interference set is
                // strictly morespecific than every method it intersects
                // meaning it is already proven to be the `minmax` choice
                // without exploring the list any further.
                if (jl_atomic_load_relaxed(&m->interferences)->length == 0) {
                    minmax = matc;
                    minmax_idx = i;
                    minmax_dominates = 1;
                    break;
                }
                for (j = 0; j < len; j++) {
                    if (i == j)
                        continue;
                    jl_method_match_t *matc2 = (jl_method_match_t*)jl_array_ptr_ref(t, j);
                    if (matc2->fully_covers) {
                        jl_method_t *m2 = matc2->method;
                        if (!method_morespecific_recorded(m, m2))
                            break;
                    }
                }
                if (j == len) {
                    // Found the minmax method.
                    minmax = matc;
                    minmax_idx = i;
                    break;
                }
            }
        }
        //   - It may even dominate (be more specific than) some choices that are not fully-covering!
        //     If it dominates all of them, the fast-return below applies; otherwise
        //     the sort rediscovers minmax as the certifying cover for each match it
        //     dominates (`check_interferences_covers` probes it first).
        //   - We could always check here if *any* fully-covering method is
        //     more-specific (instead of just considering minmax), but that may
        //     cost much extra and is less likely to help us hit a fast path
        //     (we will look for this later, when we compute the full sort).
        int all_subtypes = any_subtypes;
        if (any_subtypes && !minmax_dominates) {
            jl_method_t *minmaxm = NULL;
            if (minmax != NULL)
                minmaxm = minmax->method;
            for (i = 0; i < len; i++) {
                jl_method_match_t *matc = (jl_method_match_t*)jl_array_ptr_ref(t, i);
                if (!matc->fully_covers) {
                    jl_method_t *m = matc->method;
                    if (minmaxm != NULL && method_morespecific_recorded(minmaxm, m))
                        continue; // minmax dominates this match too
                    all_subtypes = 0;
                    break;
                }
            }
        }
        //    - Now we might have a fast-return here, if we see that
        //      we've already processed all of the possible outputs.
        if (all_subtypes) {
            if (minmax == NULL) {
                // All intersecting methods are fully-covering, but none of them
                // is more specific than every other one. Since `morespecific` is
                // not transitive, that does not make the call unresolvable: the
                // comparison may be blocked by a method that is itself dominated
                // (m1 ≻ m2, m2 ≻ m3, m3 unordered with m1 leaves no
                // beat-everything winner even though removing m2 and m3 leaves
                // m1 alone). Fall through to the coverage and SCC pass below,
                // which removes the dominated matches and reports an ambiguity
                // only if one actually remains.
            }
            else {
                // `minmax` is more-specific than all other matches and is fully-covering
                // we can return it as our only result
                jl_array_ptr_set(t, 0, minmax);
                jl_array_del_end(t, len - 1);
                len = 1;
            }
        }
        if (minmax && lim == 0) {
            // protect some later algorithms from underflow
            return -1;
        }
    }
    if (len > 1) {
        arraylist_t stack, visited, result;
        arraylist_new(&result, lim != -1 && lim < len ? lim : len);
        arraylist_new(&stack, 0);
        arraylist_new(&visited, len);
        arraylist_grow(&visited, len);
        memset(visited.items, 0, len * sizeof(size_t));
        // minmax is reported unconditionally (appended after the sort below),
        // so pre-mark it as finalized: the sort then never visits it, and it is
        // admissible as a cover for every dominance check, so a match it
        // dominates is certified against it together with the other finalized
        // covers and their union -- a lone minmax transfer could consult
        // neither (tests `AmbigMinmaxSkip`, `AmbigMinmaxUnion`).
        jl_method_t *minmaxm = NULL;
        if (minmax != NULL) {
            minmaxm = minmax->method;
            assert((jl_method_match_t*)jl_array_ptr_ref(t, minmax_idx) == minmax);
            visited.items[minmax_idx] = (void*)1;
        }
        if (approximate_ambig) // if we don't care about the result, set it now so we won't bother attempting to compute it accurately later
            has_ambiguity = 1;
        for (i = 0; i < len; i++) {
            assert(visited.items[i] == (void*)0 || visited.items[i] == (void*)1);
            int child_cycle = sort_mlmatches(t, i, &visited, &stack, &result, lim == -1 || minmax == NULL ? lim : lim - 1, include_ambiguous, minmaxm, &has_ambiguity);
            if (child_cycle == -1) {
                arraylist_free(&visited);
                arraylist_free(&stack);
                arraylist_free(&result);
                return -1;
            }
            assert(child_cycle == 0); (void)child_cycle;
            assert(stack.len == 0);
            assert(visited.items[i] == (void*)1);
        }
        arraylist_free(&visited);
        arraylist_free(&stack);
        for (j = 0; j < result.len; j++) {
            i = (size_t)result.items[j];
            result.items[j] = (void*)jl_array_ptr_ref(t, i);
        }
        if (minmax) {
            arraylist_push(&result, minmax);
            j++;
        }
        // A method is only selected when it is morespecific than every applicable
        // method, so an ambiguity has to be witnessed by at least two reported
        // methods: with only one left, the caller would read the result as a
        // resolved call (and an error would come out as `no method matching`).
        // Since a dominated match may only be dropped above when the matches that
        // certified the removal also block everything it was blocking
        // (`check_dominance_transfer`), the last blocker of the survivor
        // should not have been removed.
        // (n.b. `approximate_ambig` sets `has_ambiguity` without computing it)
        assert(!(include_ambiguous && !approximate_ambig && has_ambiguity && result.len == 1) &&
               "dropped the last witness of an ambiguity");
        memcpy(jl_array_data(t, jl_method_match_t*), result.items, j * sizeof(jl_method_match_t*));
        arraylist_free(&result);
        if (j != len)
            jl_array_del_end(t, len - j);
        len = j;
    }
    // Every match can only be removed by being dominated or by being part of an
    // ambiguity, and a chain of dominated matches has to bottom out somewhere
    // unless it makes a cycle (which is an ambiguity). So emptying a non-empty
    // match list means the query is ambiguous, never that no method applies --
    // reporting the latter would turn an ambiguous call into a `no method
    // matching` error (test `AmbigNoBeatAll`).
    assert((len > 0 || len_in == 0 || has_ambiguity) &&
           "dropped every applicable method without recording an ambiguity");
    (void)len_in;
    *has_ambiguity_out = has_ambiguity;
    return len;
}

// Re-sort a (possibly filtered) vector of MethodMatch objects, as collected by
// jl_matching_methods for a single query type, removing matches that can no
// longer be the dispatch target, and return whether any dispatch ambiguity
// remains between the remaining matches. Used by `Base.isambiguous` to decide
// whether an ambiguity remains after filtering out matches whose intersection
// has a Union{} type parameter.
JL_DLLEXPORT int jl_sort_method_matches(jl_array_t *t, int include_ambiguous) JL_CANSAFEPOINT
{
    JL_TYPECHK(sort_method_matches, array_any, (jl_value_t*)t);
    int has_ambiguity = 0;
    ssize_t sorted = sort_method_matches(t, -1, include_ambiguous, 0, &has_ambiguity);
    assert(sorted != -1); (void)sorted; // lim == -1 cannot be exceeded
    return has_ambiguity;
}

// This is the collect form of calling jl_typemap_intersection_visitor
// with optimizations to skip fully shadowed methods.
//
// Returns a match as an array of svec(argtypes, static_params, Method, fully-covers).
//
// See below for the meaning of lim.
//
// fully-covers is a Bool indicating whether the queried type is a subtype of
// the method signature.
static jl_value_t *ml_matches(jl_methtable_t *mt, jl_methcache_t *mc,
                              jl_tupletype_t *type, int lim, int include_ambiguous,
                              int intersections, size_t world, int cache_result_recursion,
                              size_t *min_valid, size_t *max_valid, int *ambig)
{
    size_t current_world = jl_atomic_load_acquire(&jl_world_counter);
    if (world > current_world)
        return jl_nothing; // the future is not enumerable
    JL_TIMING(METHOD_MATCH, METHOD_MATCH);
    int has_ambiguity = 0;
    jl_value_t *unw = jl_unwrap_unionall((jl_value_t*)type);
    assert(jl_is_datatype(unw));
    jl_value_t *va = sig_vararg_type((jl_value_t*)type);
    struct ml_matches_env env = {
        /* match */ {
            /* inputs */
            /* fptr / callback */ ml_matches_visitor,
            /* sig */ (jl_value_t*)type,
            /* vararg type / tparam0 */ va,

            /* temporaries */
            /* .search_bottom = */ 0,

            /* outputs */
            /* .min_valid = */ *min_valid,
            /* .max_valid = */ *max_valid,
            /* .ti = */ NULL,
            /* .env = */ jl_emptysvec,
            /* .issubty = */ 0,
            /* .emptiness_only = */ 0,
            /* .entry_filter = */ NULL,
            /* .lazy_env = */ 1, // only the matches returned need their sparams
        },
        /* inputs */
        intersections,
        world,
        lim,
        include_ambiguous,

        /* outputs */
        /* .t = */ jl_an_empty_vec_any,

        /* temporaries */
        /* .matc = */ NULL
    };
    struct jl_typemap_assoc search = {(jl_value_t*)type, world, jl_emptysvec};
    jl_value_t *isect2 = NULL;
    JL_GC_PUSH6(&env.t, &env.matc, &env.match.env, &search.env, &env.match.ti, &isect2);

    if (mc) {
        // first check the cache, for a dispatch tuple
        if (((jl_datatype_t*)unw)->isdispatchtuple) {
            // the lookup can reach a safepoint, and another thread may replace
            // mc->cache (via Base.drop_all_caches), so keep the root rooted
            jl_typemap_t *cache = jl_atomic_load_relaxed(&mc->cache);
            JL_GC_PUSH1(&cache);
            jl_typemap_entry_t *entry = jl_typemap_assoc_by_type(cache, &search, jl_cachearg_offset(), /*subtype*/1);
            JL_GC_POP();
            if (entry) {
                // found a match, construct the MethodMatch by computing the effective
                // types + sparams and the world bounds
                jl_method_instance_t *mi = typemap_entry_linfo(entry);
                jl_method_t *meth = mi->def.method;
                size_t min_world = jl_atomic_load_relaxed(&entry->min_world);
                // the world bounds of an entry for exactly `type` were computed for it, but only
                // return another if it appears min_world is fully computed, otherwise do the full
                // lookup to compute min_world exactly
                int exact = jl_egal((jl_value_t*)entry->sig, (jl_value_t*)type);
                if (exact || min_world == jl_atomic_load_relaxed(&meth->primary_world)) {
                    size_t max_world = jl_atomic_load_relaxed(&entry->max_world);
                    if (!jl_is_unionall(meth->sig)) {
                        env.match.env = jl_emptysvec;
                        env.match.ti = unw;
                    }
                    else if (exact && jl_egal((jl_value_t*)type, mi->specTypes)) {
                        env.match.env = mi->sparam_vals;
                        env.match.ti = mi->specTypes;
                    }
                    else {
                        // this just calls jl_subtype_env (since we know that `type <: meth->sig` by transitivity)
                        env.match.ti = jl_type_intersection_env((jl_value_t*)type, (jl_value_t*)meth->sig, &env.match.env);
                    }
                    env.matc = make_method_match((jl_tupletype_t*)env.match.ti,
                        env.match.env, meth, 1);
                    env.t = (jl_value_t*)jl_alloc_vec_any(1);
                    jl_array_ptr_set(env.t, 0, env.matc);
                    if (*min_valid < min_world)
                        *min_valid = min_world;
                    if (*max_valid > max_world)
                        *max_valid = max_world;
                    JL_GC_POP();
                    return env.t;
                }
            }
        }
    }
    // then scan everything
    if (!jl_typemap_intersection_visitor(jl_atomic_load_relaxed(&mt->defs), 0, &env.match) && env.t == jl_an_empty_vec_any) {
        JL_GC_POP();
        // if we return early without returning methods, lim was proven to be exceeded
        // during the search set only the min/max valid collected from matching
        *min_valid = env.match.min_valid;
        *max_valid = env.match.max_valid;
        return jl_nothing;
    }
    // if we return early, set only the min/max valid collected from matching
    *min_valid = env.match.min_valid;
    *max_valid = env.match.max_valid;
    // done with many of these values now
    env.match.ti = NULL; env.matc = NULL; env.match.env = NULL; search.env = NULL;

    // all intersecting methods have been collected now. the remaining work is to sort
    // these and apply specificity to determine a list of dispatch-possible call targets
    size_t len;
    {
        ssize_t sorted = sort_method_matches((jl_array_t*)env.t, lim, include_ambiguous, ambig == NULL, &has_ambiguity);
        if (sorted == -1) {
            JL_GC_POP();
            return jl_nothing;
        }
        len = (size_t)sorted;
    }
    // compute the sparams that the scan deferred (`lazy_env`), for the matches returned
    for (size_t i = 0; i < len && !(lim >= 0 && len > lim); i++) {
        env.matc = (jl_method_match_t*)jl_array_ptr_ref(env.t, i);
        if (env.matc->sparams == JL_ENV_DEFERRED) {
            jl_svec_t *sparams = jl_type_intersection_env_finish((jl_value_t*)env.matc->spec_types, env.matc->method->sig);
            jl_gc_write(env.matc, env.matc->sparams, jl_svec_t, sparams);
        }
    }
    if (mc && cache_result_recursion && ((jl_datatype_t*)unw)->isdispatchtuple) { // cache_result_recursion prevents lock confusion and unnecessary work
        if (len == 1 && !has_ambiguity) {
            env.matc = (jl_method_match_t*)jl_array_ptr_ref(env.t, 0);
            jl_method_t *meth = env.matc->method;
            jl_svec_t *tpenv = env.matc->sparams;
            if (tpenv == JL_ENV_DEFERRED) // not completed above when over `lim`
                tpenv = env.match.env = jl_type_intersection_env_finish((jl_value_t*)env.matc->spec_types, meth->sig);
            JL_LOCK(&mc->writelock);
            // a matching entry may already be present here (e.g. ml_matches fell
            // through the full-cache check above to recompute min_world exactly),
            // so cache_method must keep its own presence check to avoid a
            // duplicate insertion
            cache_result(mt, mc, &mc->cache, (jl_value_t*)mc, (jl_tupletype_t*)unw, meth, world, env.match.min_valid, env.match.max_valid, current_world, tpenv, /*tt_known_absent*/0);
        }
    }
    *min_valid = env.match.min_valid;
    *max_valid = env.match.max_valid;
    if (ambig != NULL)
        *ambig = has_ambiguity;
    JL_GC_POP();
    if (lim >= 0 && len > lim)
        return jl_nothing;
    return env.t;
}

// see if it might be possible to construct an instance of `typ`
// if n_uninitialized == 0, but a fieldtype is Union{},
// that type will not be constructable, for example, tested recursively
JL_DLLEXPORT int jl_has_concrete_subtype(jl_value_t *typ)
{
    if (typ == jl_bottom_type)
        return 0;
    typ = jl_unwrap_unionall(typ);
    if (jl_is_vararg(typ))
        typ = jl_unwrap_vararg(typ);
    if (!jl_is_datatype(typ))
        return 1;
    return ((jl_datatype_t*)typ)->has_concrete_subtype;
}

JL_DLLEXPORT uint64_t jl_typeinf_timing_begin(void)
{
    jl_task_t *ct = jl_current_task;
    if (ct->reentrant_timing & 1)
        return 0;
    ct->reentrant_timing |= 1;
    return jl_hrtime();
}

JL_DLLEXPORT void jl_typeinf_timing_end(uint64_t start, int is_recompile)
{
    if (!start)
        return;
    jl_task_t *ct = jl_current_task;
    ct->reentrant_timing &= ~1u;
    if (jl_atomic_load_relaxed(&jl_measure_compile_time_enabled)) {
        uint64_t inftime = jl_hrtime() - start;
        jl_atomic_fetch_add_relaxed(&jl_cumulative_compile_time, inftime);
        if (is_recompile) {
            jl_atomic_fetch_add_relaxed(&jl_cumulative_recompile_time, inftime);
        }
    }
}

// declare a C-callable entry point; called during code loading from the toplevel
JL_DLLEXPORT void jl_extern_c(jl_value_t *name, jl_value_t *declrt, jl_tupletype_t *sigt) JL_CANSAFEPOINT
{
    // validate arguments. try to do as many checks as possible here to avoid
    // throwing errors later during codegen.
    JL_TYPECHK(@ccallable, type, declrt);
    if (!jl_is_tuple_type(sigt))
        jl_type_error("@ccallable", (jl_value_t*)jl_anytuple_type_type, (jl_value_t*)sigt);
    // check that f is a guaranteed singleton type
    jl_datatype_t *ft = (jl_datatype_t*)jl_tparam0(sigt);
    if (!jl_is_datatype(ft) || !jl_is_datatype_singleton(ft))
        jl_error("@ccallable: function object must be a singleton");

    // compute / validate return type
    if (!jl_type_mappable_to_c(declrt))
        jl_error("@ccallable: return type doesn't correspond to a C type");

    // validate method signature
    size_t i, nargs = jl_nparams(sigt);
    for (i = 1; i < nargs; i++) {
        jl_value_t *ati = jl_tparam(sigt, i);
        if (!jl_is_concrete_type(ati) || jl_is_kind(ati) || !jl_type_mappable_to_c(ati))
            jl_error("@ccallable: argument types must be concrete");
    }

    // save a record of this so that the alias is generated when we write an object file
    jl_method_t *meth = (jl_method_t*)jl_methtable_lookup((jl_value_t*)sigt, jl_atomic_load_acquire(&jl_world_counter));
    if (!jl_is_method(meth))
        jl_error("@ccallable: could not find requested method");
    JL_GC_PUSH1(&meth);
    if (name == jl_nothing)
        jl_gc_write(meth, meth->ccallable, jl_svec_t, jl_svec2(declrt, (jl_value_t*)sigt));
    else
        jl_gc_write(meth, meth->ccallable, jl_svec_t, jl_svec3(declrt, (jl_value_t*)sigt, name));
    JL_GC_POP();
}

// Drop all method caches and increment world age as if adding a method that intersects everything
static void invalidate_method_instance_caches(jl_method_instance_t *mi, size_t world)
{
    if ((jl_value_t*)mi == jl_nothing)
        return;

    // Walk through all code instances for this method instance
    jl_code_instance_t *ci = jl_atomic_load_relaxed(&mi->cache);
    while (ci != NULL) {
        // Invalidate this code instance by setting max_world to current world
        if (jl_atomic_load_relaxed(&ci->max_world) == ~(size_t)0) {
            jl_atomic_store_release(&ci->max_world, world);
        }
        ci = jl_atomic_load_relaxed(&ci->next);
    }
}

static int invalidate_all_specializations(jl_typemap_entry_t *def, void *closure) JL_CANSAFEPOINT
{
    size_t world = *(size_t*)closure;
    jl_method_t *method = def->func.method;
    JL_LOCK(&method->writelock);
    jl_value_t *specializations = jl_atomic_load_relaxed(&method->specializations);
    if (jl_is_svec(specializations)) {
        size_t i, l = jl_svec_len(specializations);
        for (i = 0; i < l; i++) {
            jl_method_instance_t *mi = (jl_method_instance_t*)jl_svecref(specializations, i);
            invalidate_method_instance_caches(mi, world);
        }
    }
    else if (specializations != NULL) {
        jl_method_instance_t *mi = (jl_method_instance_t*)specializations;
        invalidate_method_instance_caches(mi, world);
    }
    JL_UNLOCK(&method->writelock);
    return 1;
}

static void invalidate_all_caches(jl_methtable_t *mt, size_t current_world) JL_CANSAFEPOINT
{
    jl_typemap_visitor(jl_atomic_load_relaxed(&mt->defs), invalidate_all_specializations, &current_world);
    drop_all_methcache(mt->cache);
}

JL_DLLEXPORT void jl_drop_all_caches(void)
{
    JL_LOCK(&world_counter_lock);

    // Get current world age - we'll invalidate everything at this world
    size_t current_world = jl_atomic_load_relaxed(&jl_world_counter);

    invalidate_all_caches(jl_method_table, current_world);

    // Increment world age - this forces all subsequent compilation to happen in the new world
    size_t new_world = current_world + 1;
    jl_atomic_store_release(&jl_world_counter, new_world);

    JL_UNLOCK(&world_counter_lock);
}


#ifdef __cplusplus
}
#endif
