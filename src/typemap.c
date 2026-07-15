// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <stdlib.h>
#include <string.h>
#include "julia.h"
#include "julia_internal.h"
#ifndef _OS_WINDOWS_
#include <unistd.h>
#endif
#include "julia_assert.h"

#define MAX_METHLIST_COUNT 6 // this helps configure the sysimg size and speed.

#ifdef __cplusplus
extern "C" {
#endif

// compute whether the specificity of this type is equivalent to Any in the sort order
static int jl_is_any(jl_value_t *t1)
{
    while (jl_is_typevar(t1))
        t1 = ((jl_tvar_t*)t1)->ub;
    return t1 == (jl_value_t*)jl_any_type;
}

// The typename every type above `lb` is filed under, or on whose supertype chain it is
// filed: above a datatype, or its wrapper, lie only that chain and unions, which are filed
// under `Any` where the chain ends. A typevar lies above its own lower bound, and a union
// above each member. NULL where no one chain serves: a union of two names, or a kind or
// `Type{...}`, whose supers are filed by other rules.
static jl_value_t *jl_type_extract_lb_name(jl_value_t *lb JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    lb = jl_unwrap_unionall(lb);
    if (lb == jl_bottom_type)
        return (jl_value_t*)jl_typeofbottom_type->name;
    if (jl_is_typevar(lb))
        return jl_type_extract_lb_name(((jl_tvar_t*)lb)->lb);
    if (jl_is_uniontype(lb)) {
        jl_value_t *tn1 = jl_type_extract_lb_name(((jl_uniontype_t*)lb)->a);
        jl_value_t *tn2 = jl_type_extract_lb_name(((jl_uniontype_t*)lb)->b);
        if (tn1 == (jl_value_t*)jl_typeofbottom_type->name)
            return tn2;
        if (tn2 == (jl_value_t*)jl_typeofbottom_type->name || tn1 == tn2)
            return tn1;
        return NULL;
    }
    if (jl_is_datatype(lb) && !jl_is_kind(lb) && !jl_is_some_Type(lb))
        return (jl_value_t*)((jl_datatype_t*)lb)->name;
    return NULL;
}

// The typename under which `t1` is filed, or NULL when it doesn't have one
// - `*precise` cleared unless no bucket but its own and those of its supertype chain can hold
//    a match for it (a NULL name is never precise); callers start it at 1, and it is never set.
// - `invariant` returns the parameter of a `Type{...}`.
// - `for_lookup` marks a lookup (as opposed to an insert) such that it will visit every supertype.
static jl_value_t *jl_type_extract_name(jl_value_t *t1 JL_PROPAGATES_ROOT, int invariant, int for_lookup, int *precise) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(t1))
        t1 = jl_unwrap_unionall(t1);
    if (jl_is_vararg(t1)) {
        return jl_type_extract_name(jl_unwrap_vararg(t1), invariant, for_lookup, precise);
    }
    else if (t1 == jl_bottom_type || (invariant && jl_is_typeofbottom_param(t1))) {
        // file all spellings to Type{Union{}} in the same bucket, then walk to the other type buckets from there
        return (jl_value_t*)jl_typeofbottom_type->name;
    }
    else if (jl_is_typevar(t1)) {
        jl_tvar_t *tv = (jl_tvar_t*)t1;
        if (for_lookup && invariant) {
            // `T` is named from below, by its lower bound, and exactly so, wherever that
            // bound has a name; `ub` names it from above, and a union there names nothing.
            // Subtyping ignores `lb` in covariant position, insertion files by `ub`, and so
            // must an exact lookup (which examines only the insertion bucket).
            jl_value_t *name = jl_type_extract_lb_name(tv->lb);
            if (name != NULL && name != (jl_value_t*)jl_typeofbottom_type->name)
                return name;
        }
        jl_value_t *name = jl_type_extract_name(tv->ub, 0, for_lookup, precise);
        // as a `Type{T}` parameter, a `T` bounded by a kind or wrapper (whose name folds to
        // `AnyType`) may also be a `Type{...}`, `TypeEgal{...}` or kind object, which is filed
        // under its own name rather than an ancestor's
        if (invariant && name == (jl_value_t*)jl_anytype_type->name)
            *precise = 0;
        return name;
    }
    else if (jl_is_some_Type(t1)) {
        // invariantly this is the wrapper's own name; covariantly the key must lie on
        // both the `typeof(arg)` and the wrapper supertype chains, which meet at `AnyType`
        if (invariant)
            return jl_is_typeeq(t1) ? (jl_value_t*)jl_type_typename : (jl_value_t*)jl_typeegal_type->name;
        return (jl_value_t*)jl_anytype_type->name;
    }
    else if (jl_is_datatype(t1)) {
        jl_datatype_t *dt = (jl_datatype_t*)t1;
        if (!invariant && dt->name->abstract)
            *precise = 0; // covariantly, the subtypes of an abstract type are filed under their own names
        if (jl_is_kind(t1) && !invariant)
            return (jl_value_t*)jl_anytype_type->name;
        // `AnyType == Type`, and every `TypeEq{...}` spelling of it is filed under its
        // subtype `TypeEq`, so give it that name invariantly
        if (dt == jl_anytype_type && invariant)
            return (jl_value_t*)jl_type_typename;
        return (jl_value_t*)dt->name;
    }
    else if (jl_is_uniontype(t1)) {
        jl_uniontype_t *u1 = (jl_uniontype_t*)t1;
        jl_value_t *tn1 = jl_type_extract_name(u1->a, invariant, for_lookup, precise);
        jl_value_t *tn2 = jl_type_extract_name(u1->b, invariant, for_lookup, precise);
        // TODO: if invariant is false, instead find the nearest common ancestor
        if (tn1 != tn2) {
            *precise = 0;
            return NULL;
        }
        return tn1;
    }
    *precise = 0;
    return NULL;
}

// return whether Type{Union{}} is a subtype of Type{t1} (which may have free typevars)
static int jl_parameter_includes_bottom(jl_value_t *t1)
{
    if (t1 == jl_bottom_type)
        return 1;
    else if (jl_is_typevar(t1)) // `Union{}` lies below every upper bound; only the lower bound can forbid it
        return jl_parameter_includes_bottom(((jl_tvar_t*)t1)->lb);
    else if (jl_is_uniontype(t1)) {
        jl_uniontype_t *u1 = (jl_uniontype_t*)t1;
        return jl_parameter_includes_bottom(u1->a) && jl_parameter_includes_bottom(u1->b);
    }
    return 0;
}


// ----- Type Signature Subtype Testing ----- //

static int sig_match_by_type_leaf(jl_value_t **types, jl_tupletype_t *sig, size_t n) JL_CANSAFEPOINT
{
    size_t i;
    for (i = 0; i < n; i++) {
        jl_value_t *decl = jl_tparam(sig, i);
        jl_value_t *a = types[i];
        if (jl_is_typeegal(a)) // decl is not Type, because it wouldn't be leafsig
            a = jl_typeof(jl_typeegal_T(a));
        if (!jl_types_equal(a, decl))
            return 0;
    }
    return 1;
}

// Returns true if every value of type `a` is itself a type (i.e., a <: AnyType)
static int jl_subtype_anytype(jl_value_t *a) JL_NOTSAFEPOINT
{
    while (1) {
        if (a == (jl_value_t*)jl_anytype_type || jl_is_kind(a) || jl_is_some_Type(a))
            return 1;
        else if (jl_is_unionall(a))
            a = jl_unwrap_unionall(a);
        else if (jl_is_uniontype(a)) {
            jl_uniontype_t *u = (jl_uniontype_t*)a;
            if (!jl_subtype_anytype(u->a))
                return 0;
            a = u->b;
        }
        else if (jl_is_typevar(a))
            a = ((jl_tvar_t*)a)->ub;
        else
            return 0;
    }
}

static int sig_match_by_type_simple(jl_value_t **types, size_t n, jl_tupletype_t *sig, size_t lensig, int va) JL_CANSAFEPOINT
{
    size_t i;
    if (va) lensig -= 1;
    size_t first = lensig; // the first slot left to the second pass, if any
    for (i = 0; i < lensig; i++) {
        jl_value_t *decl = jl_tparam(sig, i);
        jl_value_t *a = types[i];
        if (jl_is_vararg(a))
            return 0;
        if (jl_is_typeeq(decl)) {
            jl_value_t *tp0 = jl_typeeq_T(decl);
            // either query wrapper matches by type equality (egal implies equal)
            if (jl_is_some_Type(a)) {
                if (!jl_types_equal(jl_some_Type_T(a), tp0))
                    return 0;
            }
            else {
                return 0;
            }
        }
        else if (jl_is_typeegal(decl)) {
            // an egality key matches only an `===`-equal egality key
            if (!(jl_is_typeegal(a) && jl_egal(jl_typeegal_T(a), jl_typeegal_T(decl))))
                return 0;
        }
        else if (decl == (jl_value_t*)jl_any_type) {
        }
        else if (decl == (jl_value_t*)jl_anytype_type) {
            if (!jl_subtype_anytype(a))
                return 0;
        }
        else if (!jl_is_concrete_type(decl)) {
            // tested by subtyping in the second pass, once the cheaper slots have passed
            if (first == lensig)
                first = i;
        }
        else {
            // decl is concrete here, and of the two wrappers only `TypeEgal{T}` is a subtype of the
            // kind `typeof(T)` (`Type{Int} <: DataType` is false)
            if (jl_is_typeegal(a))
                a = jl_typeof(jl_typeegal_T(a));
            if (!jl_types_equal(a, decl))
                return 0;
        }
    }
    for (size_t j = first; j < lensig; j++) {
        jl_value_t *decl = jl_tparam(sig, j);
        if (!jl_is_typeeq(decl) && !jl_is_typeegal(decl) && decl != (jl_value_t*)jl_any_type &&
                decl != (jl_value_t*)jl_anytype_type && !jl_is_concrete_type(decl) &&
                !jl_subtype(types[j], decl))
            return 0;
    }
    if (va) {
        jl_value_t *decl = jl_tparam(sig, i);
        assert(jl_is_vararg(decl));
        if (jl_vararg_kind(decl) == JL_VARARG_INT) {
            if (n - i != jl_unbox_long(jl_tparam1(decl)))
                return 0;
        }
        jl_value_t *t = jl_unwrap_vararg(decl);
        if (jl_is_typevar(t))
            t = ((jl_tvar_t*)t)->ub;
        for (; i < n; i++) {
            jl_value_t *ti = types[i];
            if (i == n - 1 && jl_is_vararg(ti))
                ti = jl_unwrap_vararg(ti);
            if (!jl_subtype(ti, t))
                return 0;
        }
        return 1;
    }
    return 1;
}

static inline int sig_match_leaf(jl_value_t *arg1, jl_value_t **args, jl_value_t **sig, size_t n)
{
    // NOTE: This function is a huge performance hot spot!!
    size_t i;
    if (jl_typeof(arg1) != sig[0])
        return 0;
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

// An inline fast-path for isa, since even a function call is expensive here.
// The caller already checked `Any` and concrete, so what's left is various sorts of types,
// before running the full subtype algorithm.
STATIC_INLINE int sig_match_slot(jl_value_t *decl, jl_value_t *a) JL_CANSAFEPOINT
{
    if (jl_is_typeegal(decl)) // an egality key matches exactly its (`===`) instance
        return jl_is_type(a) && jl_egal(a, jl_typeegal_T(decl));
    if (jl_is_typeeq(decl)) {
        if (!jl_is_type(a))
            return 0;
        jl_value_t *tp0 = jl_typeeq_T(decl);
        if (a == tp0)
            return 1;
        jl_datatype_t *da = (jl_datatype_t*)jl_unwrap_unionall(a);
        jl_datatype_t *dt = (jl_datatype_t*)jl_unwrap_unionall(tp0);
        if (jl_is_datatype(da) && jl_is_datatype(dt) && da->name != dt->name)
            return 0; // quick rejection test
        return jl_types_equal(a, tp0);
    }
    if (decl == (jl_value_t*)jl_anytype_type || decl == (jl_value_t*)jl_type_type) // `Type == AnyType`
        return jl_is_type(a);
    return jl_isa(a, decl);
}

static inline int sig_match_simple(jl_value_t *arg1, jl_value_t **args, size_t n, jl_value_t **sig,
                                   int va, size_t lensig) JL_CANSAFEPOINT
{
    // NOTE: This function is a performance hot spot!!
    // Reject first by pointer comparison on the concrete slots, then `sig_match_slot` for the others.
    size_t i;
    if (va)
        lensig -= 1;
    size_t first = lensig; // the first slot that needs `sig_match_slot`, if any
    for (i = 0; i < lensig; i++) {
        jl_value_t *decl = sig[i];
        jl_value_t *a = (i == 0 ? arg1 : args[i - 1]);
        if (jl_typeof(a) != decl && decl != (jl_value_t*)jl_any_type) {
            // concrete types are hash-consed, so pointer comparison is the full test
            if (jl_is_concrete_type(decl))
                return 0;
            if (first == lensig)
                first = i;
        }
    }
    if (va) {
        jl_value_t *decl = sig[i];
        if (jl_vararg_kind(decl) == JL_VARARG_INT) {
            if (n - i != jl_unbox_long(jl_tparam1(decl)))
                return 0;
        }
        // the same tests as a slot, but chosen once for the whole tail
        jl_value_t *t = jl_unwrap_vararg(decl);
        if (t == (jl_value_t*)jl_any_type) {
        }
        else if (jl_is_concrete_type(t)) {
            for (; i < n; i++) {
                if (jl_typeof(i == 0 ? arg1 : args[i - 1]) != t)
                    return 0;
            }
        }
        else {
            for (; i < n; i++) {
                if (!sig_match_slot(t, i == 0 ? arg1 : args[i - 1]))
                    return 0;
            }
        }
    }
    for (i = first; i < lensig; i++) {
        jl_value_t *decl = sig[i];
        jl_value_t *a = (i == 0 ? arg1 : args[i - 1]);
        if (jl_typeof(a) != decl && decl != (jl_value_t*)jl_any_type && !jl_is_concrete_type(decl) &&
                !sig_match_slot(decl, a))
            return 0;
    }
    return 1;
}


// ----- MethodCache helper functions ----- //

// predicate to fast-test if this type is a leaf type that can exist in the cache
// and does not need a more expensive linear scan to find all intersections
// we try not to put non-leaf types or DataType/UnionAll/Union in the
// argument cache, since they should have a lower priority and so will go in some
// later list
static int is_cache_leaf(jl_value_t *ty, int tparam)
{
    if (ty == jl_bottom_type)
        return 1;
    return (jl_is_concrete_type(ty) && (tparam || !jl_is_kind(ty)));
}

// The key to split the bucket of the leaf type `ty` (named `name`) by: its own type,
// unless `name` names only that one type. `Tuple` is the one name whose wrapper is a
// `DataType` and yet has many leaf types.
static jl_value_t *leaf_doublesplit(jl_typename_t *name, jl_value_t *ty JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(name->wrapper) && name != jl_tuple_typename)
        return NULL;
    return ty;
}

// A `mtcache` is an insertion-ordered dictionary stored inline in a Memory{Any},
// so that iteration is deterministic (for repeatable builds) and table scans are
// a simple linear walk. Slot [0] holds a `smallintset` mapping the hash of each
// key to its logical pair index; pair `p` (0-based) then stores its key at slot
// `1 + 2*p` and its value at slot `2 + 2*p`. Empty tables are the shared
// `jl_an_empty_memory_any` (length 0), which grows on first insertion.
// This mirrors the module `bindings`/`idset` pattern (see src/module.c, src/idset.c).
#define MTCACHE_KEY_SLOT(p) (1 + 2 * (p))
#define MTCACHE_VAL_SLOT(p) (2 + 2 * (p))

static uint_t mtcache_hash(size_t p, jl_value_t *data) JL_NOTSAFEPOINT
{
    jl_value_t *key = jl_genericmemory_ptr_ref(data, MTCACHE_KEY_SLOT(p));
    // key should not be NULL, unless there was concurrent corruption
    return key == NULL ? 0 : (uint_t)jl_object_id(key);
}

// The lookup key, with the key slots loaded once rather than after every index probe
typedef struct {
    jl_value_t *ty;
    _Atomic(jl_value_t*) *data;
    size_t len;
} mtcache_key_t;

static int mtcache_eq(size_t p, const void *key, jl_value_t *cache, uint_t hv) JL_NOTSAFEPOINT
{
    const mtcache_key_t *mk = (const mtcache_key_t*)key;
    size_t ki = MTCACHE_KEY_SLOT(p);
    if (ki >= mk->len)
        return 0; // OOB access, probably due to a data race
    jl_value_t *k = jl_atomic_load_relaxed(&mk->data[ki]);
    return k != NULL && jl_egal(k, mk->ty);
}

static int mtcache_eq_id(size_t p, const void *key, jl_value_t *cache, uint_t hv) JL_NOTSAFEPOINT
{
    const mtcache_key_t *mk = (const mtcache_key_t*)key;
    size_t ki = MTCACHE_KEY_SLOT(p);
    return ki < mk->len && jl_atomic_load_relaxed(&mk->data[ki]) == mk->ty;
}

static ssize_t mtcache_hash_peek(jl_genericmemory_t *cache JL_PROPAGATES_ROOT, jl_value_t *ty) JL_NOTSAFEPOINT
{
    if (cache == (jl_genericmemory_t*)jl_an_empty_memory_any)
        return -1;
    jl_genericmemory_t *idxs = (jl_genericmemory_t*)jl_genericmemory_ptr_ref(cache, 0); // acquire
    JL_GC_PROMISE_ROOTED(idxs);
    assert(ty != NULL);
    mtcache_key_t key = {ty, (_Atomic(jl_value_t*)*)cache->ptr, cache->length};
    uintptr_t tag = jl_typetagof(ty);
    uint_t hv = (uint_t)jl_object_id_(tag, ty);
    // TypeName keys are compared by identity
    if (tag == (uintptr_t)jl_typename_type)
        return smallintset_lookup_(idxs, mtcache_eq_id, &key, (jl_value_t*)cache, hv, 0);
    return smallintset_lookup_(idxs, mtcache_eq, &key, (jl_value_t*)cache, hv, 0);
}

static _Atomic(jl_value_t*) *mtcache_hash_lookup_bp(jl_genericmemory_t *cache JL_PROPAGATES_ROOT, jl_value_t *ty) JL_NOTSAFEPOINT
{
    ssize_t p = mtcache_hash_peek(cache, ty);
    if (p == -1)
        return NULL;
    _Atomic(jl_value_t*) *pml = &((_Atomic(jl_value_t*)*)cache->ptr)[MTCACHE_VAL_SLOT(p)];
    JL_GC_PROMISE_ROOTED(pml); // clang-sa doesn't trust our JL_PROPAGATES_ROOT claim
    return pml;
}

static void mtcache_hash_insert(_Atomic(jl_genericmemory_t*) *pcache, jl_value_t *parent, jl_value_t *key, jl_typemap_t *val) JL_CANSAFEPOINT
{
    size_t p = jl_ordereddict_reserve(pcache, parent, 2); // reserve one key/value pair
    jl_genericmemory_t *a = jl_atomic_load_relaxed(pcache);
    jl_genericmemory_ptr_set(a, MTCACHE_KEY_SLOT(p), key); // release
    jl_genericmemory_ptr_set(a, MTCACHE_VAL_SLOT(p), (jl_value_t*)val); // release
    // publish the entry last, so a concurrent lookup that observes it in the
    // index also observes the key and value written above
    jl_smallintset_insert((_Atomic(jl_genericmemory_t*)*)a->ptr, (jl_value_t*)a, mtcache_hash, p, (jl_value_t*)a);
}

static jl_typemap_t *mtcache_hash_lookup(jl_genericmemory_t *cache JL_PROPAGATES_ROOT, jl_value_t *ty) JL_NOTSAFEPOINT
{
    ssize_t p = mtcache_hash_peek(cache, ty);
    if (p == -1)
        return (jl_typemap_t*)jl_nothing;
    jl_typemap_t *ml = (jl_typemap_t*)jl_genericmemory_ptr_ref(cache, MTCACHE_VAL_SLOT(p));
    return ml == NULL ? (jl_typemap_t*)jl_nothing : ml;
}

// ----- Sorted Type Signature Lookup Matching ----- //

static int jl_typemap_memory_visitor(jl_genericmemory_t *a, jl_typemap_visitor_fptr fptr, void *closure) JL_CANSAFEPOINT
{
    size_t i, l = a->length;
    _Atomic(jl_typemap_t*) *data = (_Atomic(jl_typemap_t*)*) a->ptr;
    for (i = 2; i < l; i += 2) { // values live on even slots >= 2 (slot 0 is the index)
        jl_value_t *d = jl_atomic_load_relaxed(&data[i]);
        JL_GC_PROMISE_ROOTED(d);
        if (d == NULL)
            continue;
        if (jl_is_genericmemory(d)) {
            if (!jl_typemap_memory_visitor((jl_genericmemory_t*)d, fptr, closure))
                return 0;
        }
        else {
            if (!jl_typemap_visitor(d, fptr, closure))
                return 0;
        }
    }
    return 1;
}


// calls fptr on each jl_typemap_entry_t in cache in sort order, until fptr returns false
// (the list walks below root the entry they are at: a conversion may meanwhile have taken
// a method table's list out of the typemap, see jl_method_convert_list_to_cache)
static int jl_typemap_node_visitor(jl_typemap_entry_t *ml, jl_typemap_visitor_fptr fptr, void *closure) JL_CANSAFEPOINT
{
    int ret = 1;
    JL_GC_PUSH1(&ml);
    while (ml != (void*)jl_nothing) {
        if (!fptr(ml, closure)) {
            ret = 0;
            break;
        }
        ml = jl_atomic_load_relaxed(&ml->next);
    }
    JL_GC_POP();
    return ret;
}

int jl_typemap_visitor(jl_typemap_t *cache, jl_typemap_visitor_fptr fptr, void *closure)
{
    if (jl_typeof(cache) == (jl_value_t*)jl_typemap_level_type) {
        jl_typemap_level_t *node = (jl_typemap_level_t*)cache;
        jl_genericmemory_t *a = NULL;
        JL_GC_PUSH1(&a);
        a = jl_atomic_load_relaxed(&node->targ);
        if (a != (jl_genericmemory_t*)jl_an_empty_memory_any)
            if (!jl_typemap_memory_visitor(a, fptr, closure))
                goto exit;
        a = jl_atomic_load_relaxed(&node->arg1);
        if (a != (jl_genericmemory_t*)jl_an_empty_memory_any)
            if (!jl_typemap_memory_visitor(a, fptr, closure))
                goto exit;
        a = jl_atomic_load_relaxed(&node->tname);
        if (a != (jl_genericmemory_t*)jl_an_empty_memory_any)
            if (!jl_typemap_memory_visitor(a, fptr, closure))
                goto exit;
        a = jl_atomic_load_relaxed(&node->name1);
        if (a != (jl_genericmemory_t*)jl_an_empty_memory_any)
            if (!jl_typemap_memory_visitor(a, fptr, closure))
                goto exit;
        if (!jl_typemap_node_visitor(jl_atomic_load_relaxed(&node->linear), fptr, closure))
            goto exit;
        if (!jl_typemap_visitor(jl_atomic_load_relaxed(&node->any), fptr, closure))
            goto exit;
        JL_GC_POP();
        return 1;
exit:
        JL_GC_POP();
        return 0;
    }
    else {
        return jl_typemap_node_visitor((jl_typemap_entry_t*)cache, fptr, closure);
    }
}

// jl_typemap_list_t: two-tier cache that:
//  1. Maps `sigt` to a list of items, then
//  2. Selects an item from the list via a user-provided `match` / `hash`
//
// Intrusive data structure. Uses a combined linked-list / hashmap representation
// for buckets, depending on size. Entry objects must have a `next` field for the
// linked-list representation and encode their own keys for `match` / `hash`.
//
// Same concurrency requirements as the underlying TypeMap: Mutation is serialized
// by the owning cache's writelock; readers need no lock, but a cache miss is
// possibly spurious in the presence of concurrent writers.

static inline _Atomic(jl_value_t*) *typemap_list_next(jl_value_t *v, size_t next_offset) JL_NOTSAFEPOINT
{
    return (_Atomic(jl_value_t*)*)((char*)v + next_offset);
}

// Return the first matching item in the list.
static jl_value_t *typemap_list_find(jl_typemap_list_t *map, jl_value_t *head JL_PROPAGATES_ROOT,
        void *key) JL_CANSAFEPOINT
{
    const jl_typemap_list_config_t *cfg = map->config;
    for (jl_value_t *e = head; e != NULL; e = jl_atomic_load_acquire(typemap_list_next(e, cfg->next_offset))) {
        JL_GC_PROMISE_ROOTED(e); // rooted by the cache (items are never removed)
        if (cfg->match(e, key))
            return e;
    }
    return NULL;
}

// Return the exact TypeMap entry for `sigt`.
static jl_typemap_entry_t *typemap_list_entry(jl_typemap_list_t *map JL_PROPAGATES_ROOT,
        jl_value_t *sigt) JL_CANSAFEPOINT
{
    jl_typemap_t *tm = jl_atomic_load_relaxed(&map->root);
    if ((jl_value_t*)tm == jl_nothing)
        return NULL;
    struct jl_typemap_assoc search = { sigt, jl_atomic_load_acquire(&jl_world_counter), NULL };
    return jl_typemap_assoc_by_type(tm, &search, /*offs*/0, /*subtype*/0);
}

// Caller holds the cache writelock; `v`'s next field is NULL.
static void typemap_list_append(jl_value_t *head, jl_value_t *v,
        size_t next_offset) JL_NOTSAFEPOINT
{
    jl_value_t *tail = head;
    for (;;) {
        jl_value_t *n = jl_atomic_load_relaxed(typemap_list_next(tail, next_offset));
        if (n == NULL)
            break;
        tail = n;
    }
    jl_gc_write_atomic(tail, *typemap_list_next(tail, next_offset), jl_value_t, v, release);
}

static size_t typemap_table_maxprobe(size_t len) JL_NOTSAFEPOINT
{
    return len > 128 ? len >> 3 : 16;
}

static jl_value_t *typemap_table_find(jl_typemap_list_t *map, jl_genericmemory_t *tbl,
        uintptr_t hash, void *key) JL_CANSAFEPOINT
{
    const jl_typemap_list_config_t *cfg = map->config;
    size_t len = tbl->length;
    size_t mask = len - 1;
    size_t maxprobe = typemap_table_maxprobe(len);
    _Atomic(jl_value_t*) *slots = (_Atomic(jl_value_t*)*)tbl->ptr;
    for (size_t i = hash & mask, p = 0; p < maxprobe; i = (i + 1) & mask, p++) {
        jl_value_t *e = jl_atomic_load_acquire(&slots[i]);
        if (e == NULL)
            return NULL;
        JL_GC_PROMISE_ROOTED(e); // rooted by the table (rooted by the caller)
        if (cfg->match(e, key))
            return e;
    }
    return NULL;
}

// Caller holds the cache writelock.
static int typemap_table_assign(const jl_typemap_list_config_t *cfg, jl_genericmemory_t *tbl,
        jl_value_t *v) JL_NOTSAFEPOINT
{
    size_t len = tbl->length;
    size_t mask = len - 1;
    size_t maxprobe = typemap_table_maxprobe(len);
    _Atomic(jl_value_t*) *slots = (_Atomic(jl_value_t*)*)tbl->ptr;
    uintptr_t hash = cfg->hash(v);
    for (size_t i = hash & mask, p = 0; p < maxprobe; i = (i + 1) & mask, p++) {
        if (jl_atomic_load_relaxed(&slots[i]) == NULL) {
            jl_gc_write_atomic(tbl, slots[i], jl_value_t, v, release);
            return 1;
        }
    }
    return 0;
}

// Build a `len`-slot table holding `v` plus every item in `old` (a list or a
// smaller table); NULL if `len` cannot satisfy the probe bound.
static jl_genericmemory_t *typemap_table_rebuild(jl_typemap_list_t *map, jl_value_t *old,
        jl_value_t *v, size_t len) JL_CANSAFEPOINT
{
    const jl_typemap_list_config_t *cfg = map->config;
    jl_genericmemory_t *tbl = jl_alloc_memory_any(len);
    JL_GC_PUSH1(&tbl);
    int ok = typemap_table_assign(cfg, tbl, v);
    if (ok && jl_is_genericmemory(old)) {
        jl_genericmemory_t *old_table = (jl_genericmemory_t*)old;
        _Atomic(jl_value_t*) *slots = (_Atomic(jl_value_t*)*)old_table->ptr;
        for (size_t i = 0; ok && i < old_table->length; i++) {
            jl_value_t *e = jl_atomic_load_relaxed(&slots[i]);
            if (e != NULL)
                ok = typemap_table_assign(cfg, tbl, e);
        }
    }
    else if (ok) {
        // The list's links are left untouched, so concurrent readers of the old
        // representation keep a complete view of pre-existing items.
        for (jl_value_t *e = old; ok && e != NULL;
             e = jl_atomic_load_relaxed(typemap_list_next(e, cfg->next_offset)))
            ok = typemap_table_assign(cfg, tbl, e);
    }
    JL_GC_POP();
    return ok ? tbl : NULL;
}

// Return the item matching (`sigt`, `match(key)`); NULL if absent. `hash` is the
// query key's hash under the cache's scheme.
//
// A miss may be spurious due to a concurrent writer, unless holding the owning
// cache's writelock.
JL_DLLEXPORT jl_value_t *jl_typemap_list_lookup(jl_typemap_list_t *map JL_PROPAGATES_ROOT,
        jl_value_t *sigt, uintptr_t hash, void *key) JL_CANSAFEPOINT
{
    jl_typemap_entry_t *te = typemap_list_entry(map, sigt);
    if (te == NULL)
        return NULL;
    jl_value_t *bucket = jl_atomic_load_acquire((_Atomic(jl_value_t*)*)&te->func.value);
    if (bucket == NULL)
        return NULL;
    jl_value_t *r;
    // Keep a concurrently swapped-out table alive across safepoints in `match`.
    JL_GC_PUSH1(&bucket);
    if (jl_is_genericmemory(bucket))
        r = typemap_table_find(map, (jl_genericmemory_t*)bucket, hash, key);
    else
        r = typemap_list_find(map, bucket, key);
    JL_GC_POP();
    return r;
}

// Insert an absent item. Caller holds the cache writelock.
JL_DLLEXPORT void jl_typemap_list_insert(jl_typemap_list_t *map, jl_value_t *owner,
        jl_value_t *sigt, jl_value_t *v) JL_CANSAFEPOINT
{
    const jl_typemap_list_config_t *cfg = map->config;
    jl_typemap_entry_t *te = typemap_list_entry(map, sigt);
    if (te == NULL) {
        jl_typemap_entry_t *newentry = jl_typemap_alloc((jl_tupletype_t*)sigt,
                jl_emptysvec, v, 1, ~(size_t)0);
        JL_GC_PUSH1(&newentry);
        jl_typemap_insert(&map->root, owner, newentry, /*offs*/0);
        JL_GC_POP();
        return;
    }
    jl_value_t *repr = jl_atomic_load_relaxed((_Atomic(jl_value_t*)*)&te->func.value);
    if (!jl_is_genericmemory(repr)) {
        size_t count = 1;
        for (jl_value_t *n = repr; (n = jl_atomic_load_relaxed(typemap_list_next(n, cfg->next_offset))) != NULL; )
            count++;
        if (count < cfg->max_list_count) {
            typemap_list_append(repr, v, cfg->next_offset);
            return;
        }
    }
    else if (typemap_table_assign(cfg, (jl_genericmemory_t*)repr, v)) {
        return;
    }
    // Promote the list or grow the table. The old representation is left intact, so
    // concurrent readers can only miss `v` itself (rechecked under the writelock).
    jl_genericmemory_t *tbl = NULL;
    JL_GC_PUSH1(&tbl);
    size_t len = jl_is_genericmemory(repr) ? ((jl_genericmemory_t*)repr)->length * 2 : 16;
    while ((tbl = typemap_table_rebuild(map, repr, v, len)) == NULL)
        len *= 2;
    jl_gc_write_atomic(te, *(_Atomic(jl_value_t*)*)&te->func.value, jl_value_t, (jl_value_t*)tbl, release);
    JL_GC_POP();
}

// the walks over type-names here follow `jl_typename_super`, so they never compute a lazy supertype
static unsigned jl_supertype_height(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    unsigned height = 1;
    while (dt != NULL && dt != jl_any_type) {
        height++;
        dt = jl_typename_super(dt->name);
    }
    return height;
}

// return true if a and b might intersect in the type domain (taken over just b's type-name):
// whether the supertype chains of `a` and `b.wrapper` meet.
static int tname_intersection_dt(jl_datatype_t *a, jl_typename_t *bname, unsigned ha) JL_NOTSAFEPOINT
{
    if (a == jl_any_type)
        return 1;
    jl_datatype_t *b = (jl_datatype_t*)jl_unwrap_unionall(bname->wrapper);
    // Additionally, a `TypeEq` meets every kind name (`TypeEq{R} <: Union{DataType, UnionAll, ...}`),
    // and every kind meets both wrapper names (`TypeEgal{X} <: typeof(X)`, `TypeEq{Vector} intersects UnionAll`).
    if ((a == jl_typeeq_type && jl_is_kind((jl_value_t*)b)) ||
        (jl_is_kind((jl_value_t*)a) && (b == jl_typeeq_type || b == jl_typeegal_type)))
        return 1;
    unsigned hb = 1;
    while (b != NULL && b != jl_any_type) {
        if (a->name == b->name)
            return 1;
        hb++;
        b = jl_typename_super(b->name);
    }
    while (ha > hb) {
        a = jl_typename_super(a->name);
        ha--;
        if (a == NULL)
            return 1; // definition in progress: conservatively may intersect
    }
    return a->name == bname;
}

// The bucket after `super` in a `tname` walk that ends at `Any` (or NULL): the supertype
// chain for datatype, with an added parent for TypeofBottom.
static jl_datatype_t *tname_super(jl_datatype_t *super JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    if (super == jl_any_type)
        return NULL;
    if (super == jl_typeofbottom_type)
        return jl_typeeq_type;
    return jl_typename_super(super->name); // NULL if the definition is in progress
}

// Return true if `a` might intersect a type named `bname` (tparam 0), or `Type{X}` or
// `TypeEgal{X}` for some `X` named `bname` (tparam 1), over just the type-names: `a` may be
// any type, including a kind, union, typevar or wrapper, and a `Type{...}` parameter that is
// a typevar, union or nested wrapper is treated covariantly, which is conservative
int tname_intersection(jl_value_t *a, jl_typename_t *bname, int8_t tparam) JL_NOTSAFEPOINT
{
    if (a == (jl_value_t*)jl_any_type)
        return 1;
    a = jl_unwrap_unionall(a);
    assert(!jl_is_vararg(a));
    if (jl_is_uniontype(a))
        return tname_intersection(((jl_uniontype_t*)a)->a, bname, tparam) ||
               tname_intersection(((jl_uniontype_t*)a)->b, bname, tparam);
    if (jl_is_typevar(a))
        return tname_intersection(((jl_tvar_t*)a)->ub, bname, tparam);
    if (tparam) {
        if (jl_is_kind(a) || a == (jl_value_t*)jl_anytype_type)
            return 1; // a kind contains the `X` of any `Type{X}`
        if (!jl_is_some_Type(a))
            return 0;
        a = jl_unwrap_unionall(jl_some_Type_T(a));
        if (a == jl_bottom_type || jl_is_typeofbottom_param(a))
            a = (jl_value_t*)jl_typeofbottom_type; // filed under the `TypeofBottom` name, as `jl_type_extract_name`
        else if (!jl_is_datatype(a))
            return tname_intersection(a, bname, 0);
    }
    // a wrapper is not a datatype, so it has no supertype chain of its own: replace it with
    // the kind of its instances, `typeof(X)` for the single instance of a `TypeEgal{X}`, and
    // `TypeEq` for a `Type{X}`, whose spellings may be of several kinds (which
    // `tname_intersection_dt` then meets with every kind name)
    else if (jl_is_typeegal(a))
        a = jl_typeof(jl_typeegal_T(a));
    else if (jl_is_typeeq(a))
        a = (jl_value_t*)jl_typeeq_type;
    if (jl_is_datatype(a))
        return tname_intersection_dt((jl_datatype_t*)a, bname, jl_supertype_height((jl_datatype_t*)a));
    return 0;
}

// Classify how `t` can match a type object, as a total query over what `t` meets.
// `*by_kind` is set if `t` contains an entire kind (e.g. `DataType <: t`, or `Any`), so a
// match need not depend on which type object it is: the `Type{...}` tables are scanned, and
// the `TypeofBottom` bucket is visited unconditionally. `*by_identity` is set if
// `t` otherwise intersects some `Type{<:Name}`, so a match depends on the identity of the
// type object and `Type{...}` signatures can be filtered by name. This could be phrased as
// subtype queries against each kind, but is cheaper as a single walk here.
// Two kinds are not counted: every `Type{<:U}` contains `TypeofBottom`, whose only instance
// `Union{}` is handled by the separate `exclude_typeofbottom` logic, and an unbounded
// `Type{T} where T` contains every kind, but its `Any` bound already leaves the name filter
// with nothing to exclude.
static void typemap_type_components(jl_value_t *t, int *by_identity, int *by_kind) JL_NOTSAFEPOINT
{
    while (1) {
        t = jl_unwrap_unionall(t);
        if (jl_is_typevar(t)) {
            t = ((jl_tvar_t*)t)->ub;
        }
        else if (jl_is_uniontype(t)) {
            typemap_type_components(((jl_uniontype_t*)t)->a, by_identity, by_kind);
            t = ((jl_uniontype_t*)t)->b;
        }
        else {
            break;
        }
    }
    assert(!jl_is_vararg(t));
    if (t == (jl_value_t*)jl_any_type || jl_is_kind(t) || t == (jl_value_t*)jl_anytype_type) {
        *by_kind = 1;
    }
    else if (jl_is_some_Type(t)) {
        *by_identity = 1;
    }
}

static int concrete_intersects(jl_value_t *t, jl_value_t *ty, int8_t tparam) JL_CANSAFEPOINT
{
    if (ty == (jl_value_t*)jl_any_type) // easy case: Any always matches
        return 1;
    if (tparam & 1)
        return jl_isa(t, ty); // (Type{t} <: ty), where is_leaf_type(t) => isa(t, ty)
    else
        return t == ty || jl_subtype(t, ty);
}

// tparam bit 0 is ::Type{T} (vs. T)
// tparam bit 1 is typename(T) (vs. T)
static int jl_typemap_intersection_memory_visitor(jl_genericmemory_t *a, jl_value_t *ty, int8_t tparam,
                                                 int8_t offs, struct typemap_intersection_env *closure) JL_CANSAFEPOINT
{
    JL_GC_PUSH1(&a);
    size_t i, l = a->length;
    _Atomic(jl_typemap_t*) *data = (_Atomic(jl_typemap_t*)*) a->ptr;
    unsigned height = 0;
    jl_datatype_t *tydt = jl_any_type;
    if (tparam & 2) {
        // try to extract a description of ty for intersections, but since we
        jl_value_t *ttype = jl_unwrap_unionall(ty);
        if (tparam & 1)
            // extract T from Type{T} (if possible)
            ttype = jl_is_some_Type(ttype) ? jl_some_Type_T(ttype) : NULL;
        if (ttype && jl_is_datatype(ttype)) {
            tydt = (jl_datatype_t*)ttype;
        }
        else if (ttype) {
            int precise = 1;
            ttype = jl_type_extract_name(ttype, tparam & 1, 1, &precise);
            tydt = ttype ? (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)ttype)->wrapper) : NULL;
        }
        if (tydt == jl_any_type)
            ty = (jl_value_t*)jl_any_type;
        else if (tydt == NULL)
            tydt = jl_any_type;
        else
            height = jl_supertype_height(tydt);
    }
    for (i = 1; i < l; i += 2) { // key on odd slot i, value on even slot i+1 (slot 0 is the index)
        jl_value_t *t = jl_atomic_load_relaxed(&data[i]);
        JL_GC_PROMISE_ROOTED(t);
        if (t == jl_nothing || t == NULL)
            continue;
        if (tparam & 2) {
            jl_typemap_t *ml = jl_atomic_load_relaxed(&data[i + 1]);
            JL_GC_PROMISE_ROOTED(ml);
            // the value is published (release) after its key, so ml may be NULL if
            // we're racing with the thread inserting this entry; skip incomplete entries
            if (ml == NULL)
                continue;
            if (tydt == jl_any_type ?
                    tname_intersection(ty, (jl_typename_t*)t, tparam & 1) :
                    tname_intersection_dt(tydt, (jl_typename_t*)t, height)) {
                if ((tparam & 4) && t == (jl_value_t*)jl_typeofbottom_type->name) // skip Type{Union{}} and Type{typeof(Union{})}, since the caller already handled those
                    continue;
                if (jl_is_genericmemory(ml)) {
                    if (!jl_typemap_intersection_memory_visitor((jl_genericmemory_t*)ml, ty, tparam & ~2, offs, closure))
                        goto exit;
                }
                else {
                    if (!jl_typemap_intersection_visitor(ml, offs + 1, closure))
                        goto exit;
                }
            }
        }
        else {
            // `t` is a leaftype, so intersection test becomes subtype (after excluding kinds)
            if (concrete_intersects(t, ty, tparam)) {
                jl_typemap_t *ml = jl_atomic_load_relaxed(&data[i + 1]);
                JL_GC_PROMISE_ROOTED(ml);
                // NOTE: ml might be NULL if we're racing with the thread that's inserting the item
                if (ml != NULL && !jl_typemap_intersection_visitor(ml, offs + 1, closure))
                    goto exit;
            }
        }
    }
    JL_GC_POP();
    return 1;

exit:
    JL_GC_POP();
    return 0;
}


// calls fptr on each jl_typemap_entry_t in cache in sort order
// for which type ∩ ml->type != Union{}, until fptr return false
static int jl_typemap_intersection_node_visitor(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure) JL_CANSAFEPOINT
{
    // slow-path scan everything in ml
    // mark this `register` because (for branch prediction)
    // that can be absolutely critical for speed
    register jl_typemap_intersection_visitor_fptr fptr = closure->fptr;
    int ret = 1;
    JL_GC_PUSH1(&ml);
    for (;  ml != (void*)jl_nothing; ml = jl_atomic_load_relaxed(&ml->next)) {
        if (closure->max_valid < jl_atomic_load_relaxed(&ml->min_world))
            continue;
        if (closure->min_valid > jl_atomic_load_relaxed(&ml->max_world))
            continue;
        if (closure->entry_filter && !closure->entry_filter(ml, closure))
            continue;
        int nonempty;
        if (closure->emptiness_only) {
            // The callback consumes only the match verdict and `issubty`; skip
            // materializing the intersection type and the typevar environment.
            // (`issubty` matches the full path: jl_type_intersection_env_s
            // reports `type <: ml->sig`; the emptiness verdict is the same
            // conservative one the full intersection would give.)
            closure->issubty = jl_subtype(closure->type, (jl_value_t*)ml->sig);
            nonempty = closure->issubty || !jl_has_empty_intersection(closure->type, (jl_value_t*)ml->sig);
            closure->ti = nonempty ? (jl_value_t*)jl_any_type : jl_bottom_type;
        }
        else {
            jl_svec_t **penv = NULL;
            if (closure->env) {
                closure->env = jl_emptysvec;
                penv = &closure->env;
            }
            closure->ti = jl_type_intersection_env_s(closure->type, (jl_value_t*)ml->sig, penv, &closure->issubty);
            nonempty = closure->ti != (jl_value_t*)jl_bottom_type;
        }
        if (nonempty) {
            // In some corner cases type intersection is conservative and returns something
            // for intersect(A, B) even though A is a dispatch tuple and !(A <: B).
            // For dispatch purposes in such a case we know there's no match. This check
            // fixes issue #30394.
            if (closure->issubty || !jl_is_dispatch_tupletype(closure->type)) {
                if (!fptr(ml, closure)) {
                    ret = 0;
                    break;
                }
            }
        }
    }
    JL_GC_POP();
    return ret;
}

// if TypeVar tv is used covariantly, it cannot be Union{}
static int has_covariant_var(jl_datatype_t *ttypes, jl_tvar_t *tv)
{
    size_t i, l = jl_nparams(ttypes);
    for (i = 0; i < l; i++)
        if (jl_tparam(ttypes, i) == (jl_value_t*)tv)
            return 1;
    return 0;
}

// Wrap `t` in the unionalls surrounding `u`, as `jl_rewrap_unionall`, except that `tv` is
// instantiated as `Union{}` at the `where` that binds it, so that it is also substituted
// into the bounds of the typevars bound inside it. Returns NULL if that is not a valid
// instantiation. Reuses the wrappers of `u` while `t` is still its body.
static jl_value_t *rewrap_unionall_bottom(jl_value_t *t, jl_value_t *u, jl_tvar_t *tv) JL_CANSAFEPOINT
{
    if (!jl_is_unionall(u))
        return t;
    jl_unionall_t *ua = (jl_unionall_t*)u;
    t = rewrap_unionall_bottom(t, ua->body, tv);
    if (t == NULL)
        return NULL;
    JL_GC_PUSH1(&t);
    if (ua->var == tv)
        t = jl_substitute_var_nothrow(t, tv, jl_bottom_type, 1);
    else if (t == ua->body)
        t = u;
    else
        t = jl_type_unionall(ua->var, t);
    JL_GC_POP();
    return t;
}

// Handles calls that subtype `closure->type` whose argument at `offs` is `Union{}`, for
// `typemap_bottom_search` to compare against a method found under the `Type{Union{}}` key
// at this level. This computes `typeintersect(closure->type, Tuple{Vararg{Any, offs}...,
// Type{Union{}}, Vararg{Any}})` directly. It shares one bug with `typeintersect` (#63345):
// replacing an argument that holds the only invariant occurrence of a typevar can make its remaining
// covariant occurrences diagonal, e.g. `Tuple{T, T, Type{<:Ref{T}}} where T` loses `Tuple{Int, Float64, Type{Union{}}}`.
static jl_value_t *typemap_bottom_calls(struct typemap_intersection_env *closure, size_t offs) JL_CANSAFEPOINT
{
    jl_value_t *ttypes = jl_unwrap_unionall(closure->type);
    size_t l = jl_nparams(ttypes);
    int unroll = closure->va && l <= offs + 1;
    jl_value_t *ty = unroll ? closure->va : jl_tparam(ttypes, offs);
    jl_tvar_t *tv = NULL;
    if (jl_is_typeeq(ty) && jl_is_typevar(jl_typeeq_T(ty))) {
        // `T` must be `Union{}`, so instantiate it as that at its `where` to form a tighter
        // bound in case `T` got used elsewhere too, which is exact (up to its own bound, when
        // that is open). If that is not a valid instantiation (e.g. `T` is also a `Vararg`
        // count, or a parameter of `B{X>:Int}`), there are no such calls, and so any method
        // "covers" them.
        tv = (jl_tvar_t*)jl_typeeq_T(ty);
        if (!jl_parameter_includes_bottom((jl_value_t*)tv)) {
            // `T` above a non-empty `lb` cannot be `Union{}`: there are no such calls
            return jl_bottom_type;
        }
        if (!unroll) {
            jl_value_t *bottom_calls = rewrap_unionall_bottom(ttypes, closure->type, tv);
            return bottom_calls ? bottom_calls : jl_bottom_type; // NULL will pass the subtype query trivially (and would be a valid optimization even without the special bottom method)
        }
    }
    // Otherwise rebuild the tuple, unrolled through `offs` if needed, with this slot rewritten
    // to `Type{Union{}}` directly (which is also what substituting `T` would make it)
    jl_value_t *bottom_calls = NULL;
    jl_svec_t *params = NULL;
    jl_value_t *count = NULL;
    JL_GC_PUSH3(&bottom_calls, &params, &count);
    if (unroll) {
        // `offs` is in the trailing `Vararg`: unroll it through `offs`. That only adds
        // covariant copies of its element, and keeps the `Vararg` (so any typevar in it is
        // already diagonal), so the argument at `offs` is a new copy that is safe to replace
        // (it avoids the hole above).
        jl_value_t *n = jl_unwrap_vararg_num(jl_tparam(ttypes, l - 1));
        ssize_t rest = -1;
        if (n && jl_is_long(n)) {
            rest = jl_unbox_long(n) - (ssize_t)(offs + 2 - l);
            if (rest < 0) {
                // there are no calls with an argument at `offs`
                JL_GC_POP();
                return jl_bottom_type;
            }
        }
        params = jl_alloc_svec(rest == 0 ? offs + 1 : offs + 2);
        for (size_t i = 0; i <= offs; i++)
            jl_svecset(params, i, i < l - 1 ? jl_tparam(ttypes, i) : closure->va);
        if (rest != 0) {
            if (rest > 0)
                count = jl_box_long(rest);
            jl_svecset(params, offs + 1, jl_wrap_vararg(closure->va, count, 1, 0));
        }
    }
    else {
        assert(offs < l);
        params = jl_svec_copy(((jl_datatype_t*)ttypes)->parameters);
    }
    jl_svecset(params, offs, jl_wrap_Type(jl_bottom_type));
    bottom_calls = (jl_value_t*)jl_apply_tuple_type(params, 1);
    if (tv == NULL)
        bottom_calls = jl_rewrap_unionall(bottom_calls, closure->type);
    else
        bottom_calls = rewrap_unionall_bottom(bottom_calls, closure->type, tv);
    JL_GC_POP();
    return bottom_calls ? bottom_calls : jl_bottom_type;
}

// Records whether `ml` is the dispatch target of every call in `closure->type` whose
// argument at `closure->search_bottom - 1` is `Union{}`. A method whose argument type there
// is `Type{Union{}}` is more specific than any other method on those calls, so the typemap
// level being scanned may then skip its other `Union{}` overlaps. The level is shared by
// other prefix signatures (e.g. `AbstractVector{Int}` and `AbstractVector{Float64}` share a
// name bucket), so the current key alone does not show this without comparing the whole lookup type against the ml->sig.
void typemap_bottom_search(jl_typemap_entry_t *ml, struct typemap_intersection_env *closure) JL_CANSAFEPOINT
{
    if (closure->search_bottom == 0)
        return;
    jl_value_t *bottom_calls = typemap_bottom_calls(closure, closure->search_bottom - 1);
    JL_GC_PUSH1(&bottom_calls);
    if (jl_subtype(bottom_calls, (jl_value_t*)ml->sig)) {
        // instruct typemap it can set exclude_typeofbottom on this parameter
        closure->search_bottom = 0;
    }
    JL_GC_POP();
}

int jl_typemap_intersection_visitor(jl_typemap_t *map, int offs,
                                    struct typemap_intersection_env *closure)
{
    jl_value_t *ttypes = jl_unwrap_unionall(closure->type);
    assert(jl_is_datatype(ttypes));
    //TODO: fast-path for leaf-type tuples?
    //if (ttypes->isdispatchtuple) {
    //    register jl_typemap_intersection_visitor_fptr fptr = closure->fptr;
    //    struct jl_typemap_assoc search = {(jl_value_t*)closure->type, world, closure->env, 0, ~(size_t)0};
    //    jl_typemap_entry_t *ml = jl_typemap_assoc_by_type(map, search, offs, /*subtype*/1);
    //    if (ml) {
    //        closure->env = search->env;
    //        if (!fptr(ml, closure))
    //            return 0;
    //    }
    //    return 1;
    //}
    if (jl_typeof(map) == (jl_value_t *)jl_typemap_level_type) {
        jl_typemap_level_t *cache = (jl_typemap_level_t*)map;
        jl_value_t *ty;
        size_t l = jl_nparams(ttypes);
        if (closure->va && l <= offs + 1) {
            ty = closure->va;
        }
        else if (l > offs) {
            ty = jl_tparam(ttypes, offs);
        }
        else {
            ty = NULL;
        }
        if (ty) {
            while (jl_is_typevar(ty))
                ty = ((jl_tvar_t*)ty)->ub;
            // approxify the tparam until we have a valid type
            if (jl_has_free_typevars(ty))
                ty = jl_rewrap_unionall(ty, closure->type);
            JL_GC_PUSH1(&ty);
            jl_genericmemory_t *targ = jl_atomic_load_relaxed(&cache->targ);
            jl_genericmemory_t *tname = jl_atomic_load_relaxed(&cache->tname);
            int maybe_type = 0;
            int maybe_kind = 0;
            int exclude_typeofbottom = 0;
            jl_value_t *typetype = NULL;
            jl_value_t *name = NULL;
            int name_precise = 0; // `name` is exact: no other bucket, save its supers, can hold a match
            // pre-check: optimized pre-intersection test to see if `ty` could intersect with any Type or Kind
            if (targ != (jl_genericmemory_t*)jl_an_empty_memory_any || tname != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                int by_identity = 0;
                typemap_type_components(ty, &by_identity, &maybe_kind);
                maybe_type = by_identity || maybe_kind;
                if (maybe_type && !maybe_kind) { // a kind query keeps the `TypeofBottom` bucket
                    typetype = jl_unwrap_unionall(ty);
                    typetype = jl_is_some_Type(typetype) ? jl_some_Type_T(typetype) : NULL;
                    if (!typetype) {
                        exclude_typeofbottom = !jl_subtype((jl_value_t*)jl_typeofbottom_type, ty);
                    }
                    else {
                        name_precise = 1;
                        name = jl_type_extract_name(typetype, 1, 1, &name_precise);
                        // `T` cannot be `Union{}` if it is also used covariantly, or if anything lies beneath it
                        exclude_typeofbottom = !jl_parameter_includes_bottom(typetype) ||
                            (jl_is_typevar(typetype) && has_covariant_var((jl_datatype_t*)ttypes, (jl_tvar_t*)typetype));
                    }
                }
            }
            // Decide whether to visit the `Type{Union{}}` buckets, before either is
            // searched: they hold the methods that can dominate the query for intersections
            // at `Type{Union{}}`, so a covering method found in one lets all the rest of
            // the `TypeEq{...}` buckets be skipped. Note that `Type{typeof(Union{})}` is
            // filed under the same name, so a query by that name visits them too, and a
            // query that may be it under another spelling (a union, or a typevar that cannot
            // be `Union{}`) has no precise name, so its scan below includes them instead.
            int visit_bottom = !exclude_typeofbottom || name == (jl_value_t*)jl_typeofbottom_type->name;
            int8_t scan_tparam = visit_bottom ? 3 | 4 : 3; // bit 4: skip those buckets, already visited
            // First check for intersections with methods defined on Type{T}, where T was a concrete type
            if (targ != (jl_genericmemory_t*)jl_an_empty_memory_any && maybe_type) {
                if (visit_bottom) {
                    // detect Type{Union{}}, Type{Type{Union{}}}, and Type{typeof(Union{}} and do those early here
                    // otherwise the possibility of encountering `Type{Union{}}` in this intersection may
                    // be forcing us to do some extra work here whenever we see a typevar, even though
                    // the likelihood of that value actually occurring is frequently likely to be
                    // zero (or result in an ambiguous match)
                    targ = jl_atomic_load_relaxed(&cache->targ); // may be GC'd during type-intersection
                    jl_value_t *ml = mtcache_hash_lookup(targ, (jl_value_t*)jl_typeofbottom_type->name);
                    if (ml != jl_nothing) {
                        size_t search_bottom = closure->search_bottom;
                        closure->search_bottom = offs + 1;
                        if (!jl_typemap_intersection_visitor((jl_typemap_t*)ml, offs+1, closure)) {
                            closure->search_bottom = search_bottom;
                            JL_GC_POP();
                            return 0;
                        }
                        if (closure->search_bottom == 0)
                            exclude_typeofbottom = 1;
                        closure->search_bottom = search_bottom;
                    }
                }
                if (name != (jl_value_t*)jl_typeofbottom_type->name &&
                        (!typetype || jl_has_free_typevars(typetype) || is_cache_leaf(typetype, 1))) { // otherwise cannot contain this particular kind, so don't bother with checking
                    targ = jl_atomic_load_relaxed(&cache->targ); // may be GC'd earlier
                    if (exclude_typeofbottom && name_precise) {
                        // attempt semi-direct lookup of types via their names
                        // consider the type name first
                        jl_value_t *ml = mtcache_hash_lookup(targ, (jl_value_t*)name);
                        if (jl_is_genericmemory(ml)) {
                            if (typetype && !jl_has_free_typevars(typetype)) {
                                // direct lookup of leaf types
                                if (is_cache_leaf(typetype, 1)) {
                                    ml = mtcache_hash_lookup((jl_genericmemory_t*)ml, typetype);
                                    if (ml != jl_nothing) {
                                        if (!jl_typemap_intersection_visitor((jl_typemap_t*)ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                                    }
                                }
                            }
                            else {
                                if (!jl_typemap_intersection_memory_visitor((jl_genericmemory_t*)ml, ty, 1, offs, closure)) { JL_GC_POP(); return 0; }
                            }
                        }
                        else if (ml != jl_nothing) {
                            if (!jl_typemap_intersection_visitor((jl_typemap_t*)ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                        }
                    }
                    else {
                        // else a scan is required to consider all the possible subtypes
                        if (!jl_typemap_intersection_memory_visitor(targ, exclude_typeofbottom ? ty : (jl_value_t*)jl_any_type, scan_tparam, offs, closure)) { JL_GC_POP(); return 0; }
                    }
                }
            }
            jl_genericmemory_t *cachearg1 = jl_atomic_load_relaxed(&cache->arg1);
            if (cachearg1 != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                if (is_cache_leaf(ty, 0)) {
                    jl_typename_t *name = ty == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)ty)->name;
                    // direct lookup of leaf types
                    jl_value_t *ml = mtcache_hash_lookup(cachearg1, (jl_value_t*)name);
                    if (jl_is_genericmemory(ml))
                        ml = mtcache_hash_lookup((jl_genericmemory_t*)ml, ty);
                    if (ml != jl_nothing) {
                        if (!jl_typemap_intersection_visitor(ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                    }
                }
                else {
                    int precise = 1;
                    jl_value_t *name = jl_type_extract_name(ty, 0, 1, &precise);
                    if (precise) {
                        // direct lookup of leaf types
                        jl_value_t *ml = mtcache_hash_lookup(cachearg1, name);
                        if (jl_is_genericmemory(ml)) {
                            if (!jl_typemap_intersection_memory_visitor((jl_genericmemory_t*)ml, ty, 0, offs, closure)) { JL_GC_POP(); return 0; }
                        }
                        else {
                            if (!jl_typemap_intersection_visitor((jl_typemap_t*)ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                        }
                    }
                    else {
                        // else a scan is required to check subtypes
                        if (!jl_typemap_intersection_memory_visitor(cachearg1, ty, 2, offs, closure)) { JL_GC_POP(); return 0; }
                    }
                }
            }
            // Next check for intersections with methods defined on Type{T}, where T was not concrete (it might even have been a TypeVar), but had an extractable TypeName
            if (tname != (jl_genericmemory_t*)jl_an_empty_memory_any && maybe_type) {
                if (visit_bottom) {
                    // Detect Type{Union{}}, Type{Type{Union{}}}, and Type{typeof(Union{}} and do those early here
                    // otherwise the possibility of encountering `Type{Union{}}` in this intersection may
                    // be forcing us to do some extra work here whenever we see a typevar, even though
                    // the likelihood of that value actually occurring is frequently likely to be
                    // zero (or result in an ambiguous match).
                    tname = jl_atomic_load_relaxed(&cache->tname);  // may be GC'd earlier
                    jl_value_t *ml = mtcache_hash_lookup(tname, (jl_value_t*)jl_typeofbottom_type->name);
                    if (ml != jl_nothing) {
                        size_t search_bottom = closure->search_bottom;
                        closure->search_bottom = offs + 1;
                        if (!jl_typemap_intersection_visitor((jl_typemap_t*)ml, offs+1, closure)) {
                            closure->search_bottom = search_bottom;
                            JL_GC_POP();
                            return 0;
                        }
                        if (closure->search_bottom == 0)
                            exclude_typeofbottom = 1;
                        closure->search_bottom = search_bottom;
                    }
                }
                if (exclude_typeofbottom && name_precise) {
                    // semi-direct lookup of types
                    // just consider the type and its direct super types
                    jl_datatype_t *start = (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)name)->wrapper);
                    jl_datatype_t *super = start;
                    if (start == jl_typeofbottom_type)
                        super = tname_super(start); // the `TypeofBottom` bucket was already visited above
                    while (super != NULL) {
                        tname = jl_atomic_load_relaxed(&cache->tname); // reload after callback
                        jl_typemap_t *ml = mtcache_hash_lookup(tname, (jl_value_t*)super->name);
                        if (ml != jl_nothing) {
                            if (!jl_typemap_intersection_visitor(ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                        }
                        super = tname_super(super);
                    }
                }
                else {
                    // else a scan is required to check subtypes of typetype too
                    tname = jl_atomic_load_relaxed(&cache->tname);  // may be GC'd earlier
                    if (!jl_typemap_intersection_memory_visitor(tname, exclude_typeofbottom ? ty : (jl_value_t*)jl_any_type, scan_tparam, offs, closure)) { JL_GC_POP(); return 0; }
                }
            }
            jl_genericmemory_t *name1 = jl_atomic_load_relaxed(&cache->name1);
            if (name1 != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                int precise = 1;
                jl_value_t *name = jl_type_extract_name(ty, 0, 1, &precise);
                if (precise) {
                    jl_datatype_t *super = (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)name)->wrapper);
                    // direct lookup of concrete types
                    while (1) {
                        name1 = jl_atomic_load_relaxed(&cache->name1); // reload after callback
                        jl_typemap_t *ml = mtcache_hash_lookup(name1, (jl_value_t*)super->name);
                        if (ml != jl_nothing) {
                            if (!jl_typemap_intersection_visitor(ml, offs+1, closure)) { JL_GC_POP(); return 0; }
                        }
                        if (super == jl_any_type)
                            break;
                        super = jl_typename_super(super->name);
                        if (super == NULL)
                            break; // definition in progress
                    }
                }
                else {
                    // else a scan is required to check subtypes
                    if (!jl_typemap_intersection_memory_visitor(name1, ty, 2, offs, closure)) { JL_GC_POP(); return 0; }
                }
            }
            JL_GC_POP();
        }
        if (!jl_typemap_intersection_node_visitor(jl_atomic_load_relaxed(&cache->linear), closure))
            return 0;
        return jl_typemap_intersection_visitor(jl_atomic_load_relaxed(&cache->any), offs+1, closure);
    }
    else {
        return jl_typemap_intersection_node_visitor(
            (jl_typemap_entry_t*)map, closure);
    }
}


/*
  Method caches are divided into three parts: one for signatures where
  the first argument is a singleton kind (Type{Foo}), one indexed by the
  UID of the first argument's type in normal cases, and a fallback
  table of everything else.

  Note that the "primary key" is the type of the first *argument*, since
  there tends to be lots of variation there. The type of the 0th argument
  (the function) is always the same for most functions.
*/
static jl_typemap_entry_t *jl_typemap_entry_assoc_by_type(
        jl_typemap_entry_t *ml,
        struct jl_typemap_assoc *search) JL_CANSAFEPOINT
{
    jl_value_t *types = search->types;
    JL_GC_PROMISE_ROOTED(types);
    jl_value_t *unw = jl_unwrap_unionall((jl_value_t*)types);
    int isua = jl_is_unionall(types);
    size_t n = jl_nparams(unw);
    int typesisva = n == 0 ? 0 : jl_is_vararg(jl_tparam(unw, n-1));
    JL_GC_PUSH1(&ml);
    for (; ml != (void*)jl_nothing; ml = jl_atomic_load_relaxed(&ml->next)) {
        if (search->world < jl_atomic_load_relaxed(&ml->min_world) || search->world > jl_atomic_load_relaxed(&ml->max_world))
            continue;
        size_t lensig = jl_nparams(jl_unwrap_unionall((jl_value_t*)ml->sig));
        if (lensig == n || (ml->va && lensig <= n+1)) {
            int resetenv = 0, ismatch = 1;
            if (ml->isleafsig && !typesisva && !isua)
                ismatch = sig_match_by_type_leaf(jl_svec_data(((jl_datatype_t*)types)->parameters),
                                                 ml->sig, lensig);
            else if (ml->issimplesig && !typesisva && !isua)
                ismatch = sig_match_by_type_simple(jl_svec_data(((jl_datatype_t*)types)->parameters), n,
                                                   ml->sig, lensig, ml->va);
            else {
                ismatch = jl_subtype_matching(types, (jl_value_t*)ml->sig, search->env ? &search->env : NULL);
                if (ismatch && search->env)
                    resetenv = 1;
            }
            if (ismatch) {
                size_t i, l;
                for (i = 0, l = jl_svec_len(ml->guardsigs); i < l; i++) {
                    // see corresponding code in jl_typemap_entry_assoc_exact
                    if (jl_subtype(types, jl_svecref(ml->guardsigs, i))) {
                        ismatch = 0;
                        break;
                    }
                }
                if (ismatch) {
                    JL_GC_POP();
                    return ml;
                }
            }
            if (resetenv)
                search->env = jl_emptysvec;
        }
    }
    JL_GC_POP();
    return NULL;
}

static jl_typemap_entry_t *jl_typemap_entry_lookup_by_type(
        jl_typemap_entry_t *ml, struct jl_typemap_assoc *search) JL_CANSAFEPOINT
{
    JL_GC_PUSH1(&ml);
    for (; ml != (void*)jl_nothing; ml = jl_atomic_load_relaxed(&ml->next)) {
        if (search->world < jl_atomic_load_relaxed(&ml->min_world) || search->world > jl_atomic_load_relaxed(&ml->max_world))
            continue;
        // unroll the first few cases here, to the extent that is possible to do fast and easily
        jl_value_t *types = search->types;
        JL_GC_PROMISE_ROOTED(types);
        jl_value_t *a = jl_unwrap_unionall(types);
        jl_value_t *b = jl_unwrap_unionall((jl_value_t*)ml->sig);
        size_t na = jl_nparams(a);
        size_t nb = jl_nparams(b);
        int va_a = na > 0 && jl_is_vararg(jl_tparam(a, na - 1));
        int va_b = nb > 0 && jl_is_vararg(jl_tparam(b, nb - 1));
        if (!va_a && !va_b) {
            if (na != nb)
                continue;
        }
        if (na - va_a > 0 && nb - va_b > 0) {
            if (jl_obviously_unequal(jl_tparam(a, 0), jl_tparam(b, 0)))
                continue;
            if (na - va_a > 1 && nb - va_b > 1) {
                if (jl_obviously_unequal(jl_tparam(a, 1), jl_tparam(b, 1)))
                    continue;
                if (na - va_a > 2 && nb - va_b > 2) {
                    if (jl_obviously_unequal(jl_tparam(a, 2), jl_tparam(b, 2)))
                        continue;
                }
            }
        }
        if (jl_types_equal(types, (jl_value_t*)ml->sig)) {
            JL_GC_POP();
            return ml;
        }
    }
    JL_GC_POP();
    return NULL;
}


// this is the general entry point for looking up a type in the cache
// as a subtype, or with type_equal
jl_typemap_entry_t *jl_typemap_assoc_by_type(
        jl_typemap_t *ml_or_cache,
        struct jl_typemap_assoc *search,
        int8_t offs, uint8_t subtype)
{
    if (jl_typeof(ml_or_cache) == (jl_value_t *)jl_typemap_level_type) {
        jl_typemap_level_t *cache = (jl_typemap_level_t*)ml_or_cache;
        // called object is the primary key for constructors, otherwise first argument
        jl_value_t *ty;
        jl_value_t *ttypes = jl_unwrap_unionall((jl_value_t*)search->types);
        JL_GC_PROMISE_ROOTED(ttypes);
        assert(jl_is_datatype(ttypes));
        size_t l = jl_nparams(ttypes);
        int isva = 0;
        // compute the type at offset `offs` into `types`, which may be a Vararg
        if (l <= offs + 1) {
            ty = jl_tparam(ttypes, l - 1);
            if (jl_is_vararg(ty)) {
                ty = jl_unwrap_vararg(ty);
                isva = 1;
            }
            else if (l <= offs) {
                ty = NULL;
            }
        }
        else if (l > offs) {
            ty = jl_tparam(ttypes, offs);
        }
        else {
            ty = NULL;
        }
        // If there is a type at offs, look in the optimized leaf type caches
        if (ty && !subtype) {
            if (jl_is_any(ty))
                return jl_typemap_assoc_by_type(jl_atomic_load_relaxed(&cache->any), search, offs + 1, subtype);
            if (isva) // in lookup mode, want to match Vararg exactly, not as a subtype
                ty = NULL;
        }
        if (ty) {
            // now look at the optimized leaftype caches
            if (jl_is_some_Type(ty)) {
                jl_value_t *a0 = jl_some_Type_T(ty);
                if (is_cache_leaf(a0, 1)) {
                    jl_genericmemory_t *targ = jl_atomic_load_relaxed(&cache->targ);
                    if (targ != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                        jl_typename_t *name = a0 == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)a0)->name;
                        jl_value_t *ml = mtcache_hash_lookup(targ, (jl_value_t*)name);
                        if (jl_is_genericmemory(ml))
                            ml = mtcache_hash_lookup((jl_genericmemory_t*)ml, a0);
                        if (ml != jl_nothing) {
                            jl_typemap_entry_t *li = jl_typemap_assoc_by_type((jl_typemap_t*)ml, search, offs + 1, subtype);
                            if (li) return li;
                        }
                    }
                    if (!subtype) return NULL;
                }
            }
            if (is_cache_leaf(ty, 0)) {
                jl_genericmemory_t *cachearg1 = jl_atomic_load_relaxed(&cache->arg1);
                if (cachearg1 != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                    jl_typename_t *name = ty == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)ty)->name;
                    jl_value_t *ml = mtcache_hash_lookup(cachearg1, (jl_value_t*)name);
                    if (jl_is_genericmemory(ml))
                        ml = mtcache_hash_lookup((jl_genericmemory_t*)ml, ty);
                    if (ml != jl_nothing) {
                        jl_typemap_entry_t *li = jl_typemap_assoc_by_type((jl_typemap_t*)ml, search, offs + 1, subtype);
                        if (li) return li;
                    }
                }
                if (!subtype) return NULL;
            }
        }
        if (ty || subtype) {
            // now look at the optimized TypeName caches
            jl_genericmemory_t *tname = jl_atomic_load_relaxed(&cache->tname);
            if (tname != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                int precise = 1;
                jl_value_t *a0 = ty && jl_is_some_Type(ty) ? jl_type_extract_name(jl_some_Type_T(ty), 1, subtype, &precise) : NULL;
                if (a0) { // TODO: if we start analyzing Union types in jl_type_extract_name, then a0 might be over-approximated here, leading us to miss possible subtypes
                    jl_datatype_t *super = (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)a0)->wrapper);
                    while (super != NULL) {
                        tname = jl_atomic_load_relaxed(&cache->tname); // reload after tree descent (which may hit safepoints)
                        jl_typemap_t *ml = mtcache_hash_lookup(tname, (jl_value_t*)super->name);
                        if (ml != (void*)jl_nothing) {
                            jl_typemap_entry_t *li = jl_typemap_assoc_by_type(ml, search, offs + 1, subtype);
                            if (li) return li;
                        }
                        if (!subtype)
                            break;
                        super = tname_super(super);
                    }
                }
                else {
                    if (!ty || !jl_has_empty_intersection((jl_value_t*)jl_type_type, ty)) {
                        jl_genericmemory_t *tname = jl_atomic_load_relaxed(&cache->tname); // reload after type-intersect
                        // couldn't figure out unique `a0` initial point, so scan all for matches
                        size_t i, l = tname->length;
                        _Atomic(jl_typemap_t*) *data = (_Atomic(jl_typemap_t*)*) jl_genericmemory_ptr_data(tname);
                        JL_GC_PUSH1(&tname);
                        for (i = 2; i < l; i += 2) { // values live on even slots >= 2 (slot 0 is the index)
                            jl_typemap_t *ml = jl_atomic_load_relaxed(&data[i]);
                            if (ml == NULL || ml == jl_nothing)
                                continue;
                            jl_typemap_entry_t *li = jl_typemap_assoc_by_type(ml, search, offs + 1, subtype);
                            if (li) {
                                JL_GC_POP();
                                return li;
                            }
                        }
                        JL_GC_POP();
                    }
                }
            }
            jl_genericmemory_t *name1 = jl_atomic_load_relaxed(&cache->name1);
            if (name1 != (jl_genericmemory_t*)jl_an_empty_memory_any) {
                if (ty) {
                    int precise = 1;
                    jl_value_t *a0 = jl_type_extract_name(ty, 0, subtype, &precise);
                    if (a0) { // TODO: if we start analyzing Union types in jl_type_extract_name, then a0 might be over-approximated here, leading us to miss possible subtypes
                        jl_datatype_t *super = (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)a0)->wrapper);
                        while (1) {
                            name1 = jl_atomic_load_relaxed(&cache->name1); // reload after tree descent (which may hit safepoints)
                            jl_typemap_t *ml = mtcache_hash_lookup(name1, (jl_value_t*)super->name);
                            if (ml != (void*)jl_nothing) {
                                jl_typemap_entry_t *li =
                                    jl_typemap_assoc_by_type(ml, search, offs + 1, subtype);
                                if (li) return li;
                            }
                            if (super == jl_any_type || !subtype)
                                break;
                            super = jl_typename_super(super->name);
                            if (super == NULL)
                                break; // definition in progress
                        }
                    }
                }
                else {
                    // doing subtype, but couldn't figure out unique `ty`, so scan all for supertypes
                    size_t i, l = name1->length;
                    _Atomic(jl_typemap_t*) *data = (_Atomic(jl_typemap_t*)*) jl_genericmemory_ptr_data(name1);
                    JL_GC_PUSH1(&name1);
                    for (i = 2; i < l; i += 2) { // values live on even slots >= 2 (slot 0 is the index)
                        jl_typemap_t *ml = jl_atomic_load_relaxed(&data[i]);
                        if (ml == NULL || ml == jl_nothing)
                            continue;
                        jl_typemap_entry_t *li = jl_typemap_assoc_by_type(ml, search, offs + 1, subtype);
                        if (li) {
                            JL_GC_POP();
                            return li;
                        }
                    }
                    JL_GC_POP();
                }
            }
        }
        // Always check the list (since offs doesn't always start at 0)
        if (subtype) {
            jl_typemap_entry_t *li = jl_typemap_entry_assoc_by_type(jl_atomic_load_relaxed(&cache->linear), search);
            if (li) return li;
            return jl_typemap_assoc_by_type(jl_atomic_load_relaxed(&cache->any), search, offs + 1, subtype);
        }
        else {
            return jl_typemap_entry_lookup_by_type(jl_atomic_load_relaxed(&cache->linear), search);
        }
    }
    else {
        jl_typemap_entry_t *leaf = (jl_typemap_entry_t*)ml_or_cache;
        return subtype ?
            jl_typemap_entry_assoc_by_type(leaf, search) :
            jl_typemap_entry_lookup_by_type(leaf, search);
    }
}

jl_typemap_entry_t *jl_typemap_entry_assoc_exact(jl_typemap_entry_t *ml, jl_value_t *arg1, jl_value_t **args, size_t n, size_t world)
{
    // some manually-unrolled common special cases
    while (ml->guardsigs == jl_emptysvec && ml->isleafsig) {
        // use a tight loop for as long as possible
        if (world >= jl_atomic_load_relaxed(&ml->min_world) && world <= jl_atomic_load_relaxed(&ml->max_world)) {
            if (n == jl_nparams(ml->sig) && jl_typeof(arg1) == jl_tparam(ml->sig, 0)) {
                if (n == 1)
                    return ml;
                if (n == 2) {
                    if (jl_typeof(args[0]) == jl_tparam(ml->sig, 1))
                        return ml;
                }
                else if (n == 3) {
                    if (jl_typeof(args[0]) == jl_tparam(ml->sig, 1) &&
                        jl_typeof(args[1]) == jl_tparam(ml->sig, 2))
                        return ml;
                }
                else {
                    if (sig_match_leaf(arg1, args, jl_svec_data(ml->sig->parameters), n))
                        return ml;
                }
            }
        }
        ml = jl_atomic_load_relaxed(&ml->next);
        if (ml == (void*)jl_nothing)
            return NULL;
    }

    for (; ml != (void*)jl_nothing; ml = jl_atomic_load_relaxed(&ml->next)) {
        if (world < jl_atomic_load_relaxed(&ml->min_world) || world > jl_atomic_load_relaxed(&ml->max_world))
            continue; // ignore replaced methods
        size_t lensig = jl_nparams(ml->sig);
        if (lensig == n || (ml->va && lensig <= n+1)) {
            if (ml->isleafsig) {
                if (!sig_match_leaf(arg1, args, jl_svec_data(ml->sig->parameters), n))
                    continue;
            }
            else if (ml->issimplesig) {
                if (!sig_match_simple(arg1, args, n, jl_svec_data(ml->sig->parameters), ml->va, lensig))
                    continue;
            }
            else {
                if (!jl_tuple1_isa(arg1, args, n, ml->sig))
                    continue;
            }

            size_t i, l;
            if (ml->guardsigs != jl_emptysvec) {
                for (i = 0, l = jl_svec_len(ml->guardsigs); i < l; i++) {
                    // checking guard entries requires a more
                    // expensive subtype check, since guard entries added for @nospecialize might be
                    // abstract. this fixed issue #12967.
                    if (jl_tuple1_isa(arg1, args, n, (jl_tupletype_t*)jl_svecref(ml->guardsigs, i))) {
                        goto nomatch;
                    }
                }
            }
            return ml;
nomatch:
            continue;
        }
    }
    return NULL;
}

jl_typemap_entry_t *jl_typemap_level_assoc_exact(jl_typemap_level_t *cache, jl_value_t *arg1, jl_value_t **args, size_t n, int8_t offs, size_t world)
{
    if (n > offs) {
        jl_value_t *a1 = (offs == 0 ? arg1 : args[offs - 1]);
        jl_value_t *ty = jl_typeof(a1);
        assert(jl_is_datatype(ty));
        jl_genericmemory_t *targ = jl_atomic_load_relaxed(&cache->targ);
        if (targ != (jl_genericmemory_t*)jl_an_empty_memory_any && is_cache_leaf(a1, 1)) {
            jl_typename_t *name = a1 == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)a1)->name;
            jl_value_t *ml_or_cache = mtcache_hash_lookup(targ, (jl_value_t*)name);
            if (jl_is_genericmemory(ml_or_cache))
                ml_or_cache = mtcache_hash_lookup((jl_genericmemory_t*)ml_or_cache, a1);
            jl_typemap_entry_t *ml = jl_typemap_assoc_exact(ml_or_cache, arg1, args, n, offs+1, world);
            if (ml) return ml;
        }
        jl_genericmemory_t *cachearg1 = jl_atomic_load_relaxed(&cache->arg1);
        if (cachearg1 != (jl_genericmemory_t*)jl_an_empty_memory_any && is_cache_leaf(ty, 0)) {
            jl_typename_t *name = ty == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)ty)->name;
            jl_value_t *ml_or_cache = mtcache_hash_lookup(cachearg1, (jl_value_t*)name);
            if (jl_is_genericmemory(ml_or_cache))
                ml_or_cache = mtcache_hash_lookup((jl_genericmemory_t*)ml_or_cache, ty);
            jl_typemap_entry_t *ml = jl_typemap_assoc_exact((jl_typemap_t*)ml_or_cache, arg1, args, n, offs+1, world);
            if (ml) return ml;
        }
        jl_genericmemory_t *tname = jl_atomic_load_relaxed(&cache->tname);
        if (jl_is_kind(ty) && tname != (jl_genericmemory_t*)jl_an_empty_memory_any) {
            int precise = 1;
            jl_value_t *name = jl_type_extract_name(a1, 1, 1, &precise);
            if (name) {
                jl_datatype_t *super = (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)name)->wrapper);
                while (super != NULL) {
                    tname = jl_atomic_load_relaxed(&cache->tname); // reload after tree descent (which may hit safepoints)
                    jl_typemap_t *ml_or_cache = mtcache_hash_lookup(tname, (jl_value_t*)super->name);
                    jl_typemap_entry_t *ml = jl_typemap_assoc_exact(ml_or_cache, arg1, args, n, offs+1, world);
                    if (ml) return ml;
                    super = tname_super(super);
                }
            }
            else {
                // couldn't figure out unique `name` initial point, so must scan all for matches
                size_t i, l = tname->length;
                _Atomic(jl_typemap_t*) *data = (_Atomic(jl_typemap_t*)*) jl_genericmemory_ptr_data(tname);
                JL_GC_PUSH1(&tname);
                for (i = 2; i < l; i += 2) { // values live on even slots >= 2 (slot 0 is the index)
                    jl_typemap_t *ml_or_cache = jl_atomic_load_relaxed(&data[i]);
                    if (ml_or_cache == NULL || ml_or_cache == jl_nothing)
                        continue;
                    jl_typemap_entry_t *ml = jl_typemap_assoc_exact(ml_or_cache, arg1, args, n, offs + 1, world);
                    if (ml) {
                        JL_GC_POP();
                        return ml;
                    }
                }
                JL_GC_POP();
            }
        }
        jl_genericmemory_t *name1 = jl_atomic_load_relaxed(&cache->name1);
        if (name1 != (jl_genericmemory_t*)jl_an_empty_memory_any) {
            while (1) {
                name1 = jl_atomic_load_relaxed(&cache->name1); // reload after tree descent (which may hit safepoints)
                jl_typemap_t *ml_or_cache = mtcache_hash_lookup(
                        name1, (jl_value_t*)((jl_datatype_t*)ty)->name);
                jl_typemap_entry_t *ml = jl_typemap_assoc_exact(ml_or_cache, arg1, args, n, offs+1, world);
                if (ml) return ml;
                if (ty == (jl_value_t*)jl_any_type)
                    break;
                ty = (jl_value_t*)jl_typename_super(((jl_datatype_t*)ty)->name);
                if (ty == NULL)
                    break; // definition in progress
            }
        }
    }
    jl_typemap_entry_t *linear = jl_atomic_load_relaxed(&cache->linear);
    if (linear != (jl_typemap_entry_t*)jl_nothing) {
        jl_typemap_entry_t *ml = jl_typemap_entry_assoc_exact(linear, arg1, args, n, world);
        if (ml) return ml;
    }
    jl_typemap_t *cacheany = jl_atomic_load_relaxed(&cache->any);
    if (cacheany != (jl_typemap_t*)jl_nothing)
        return jl_typemap_assoc_exact(cacheany, arg1, args, n, offs+1, world);
    return NULL;
}


// ----- Method List Insertion Management ----- //

static unsigned jl_typemap_list_count_locked(jl_typemap_entry_t *ml) JL_NOTSAFEPOINT
{
    unsigned count = 0;
    while (ml != (void*)jl_nothing) {
        count++;
        ml = jl_atomic_load_relaxed(&ml->next);
    }
    return count;
}

static void jl_typemap_level_insert_(jl_typemap_t *map, jl_typemap_level_t *cache, jl_typemap_entry_t *newrec, int8_t offs) JL_CANSAFEPOINT;

static jl_typemap_level_t *jl_new_typemap_level(void) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_typemap_level_t *cache =
        (jl_typemap_level_t*)jl_gc_alloc(ct->ptls, sizeof(jl_typemap_level_t),
                                         jl_typemap_level_type);
    jl_atomic_store_relaxed(&cache->arg1, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&cache->targ, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&cache->name1, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&cache->tname, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&cache->linear, (jl_typemap_entry_t*)jl_nothing);
    jl_atomic_store_relaxed(&cache->any, jl_nothing);
    return cache;
}

static void jl_typemap_memory_insert_(
        jl_typemap_t *map, _Atomic(jl_genericmemory_t*) *pcache, jl_value_t *key, jl_typemap_entry_t *newrec,
        jl_value_t *parent, int8_t tparam, int8_t offs, jl_value_t *doublesplit) JL_CANSAFEPOINT;

static jl_typemap_entry_t *jl_typemap_entry_copy(jl_typemap_entry_t *ml) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_typemap_entry_t *newrec =
        (jl_typemap_entry_t*)jl_gc_alloc(ct->ptls, sizeof(jl_typemap_entry_t),
                                         jl_typemap_entry_type);
    newrec->sig = ml->sig;
    newrec->func.value = ml->func.value;
    newrec->guardsigs = ml->guardsigs;
    jl_atomic_store_relaxed(&newrec->next, (jl_typemap_entry_t*)jl_nothing);
    jl_atomic_store_relaxed(&newrec->min_world, jl_atomic_load_relaxed(&ml->min_world));
    jl_atomic_store_relaxed(&newrec->max_world, jl_atomic_load_relaxed(&ml->max_world));
    newrec->va = ml->va;
    newrec->issimplesig = ml->issimplesig;
    newrec->isleafsig = ml->isleafsig;
    return newrec;
}

// Typemaps are walked without a lock, while another thread inserts. Two rules make that safe,
// and they ask opposite things of a conversion, which changes the `next` of an entry it moves:
//
//  - A walk of the `defs` of a method table must meet every method active in its world. So a
//    published entry there is never moved (its `next` changes only to link in a new entry), and
//    its bounds change only in jl_method_table_disable. That and every insertion into a live
//    table hold world_counter_lock. Here the entries are copied, and the old list is left to
//    the walks still on it, which must root their entry, as the table no longer does.
//
//  - A lookup in a dispatch cache may miss an entry, as it then looks again under the lock or
//    in `defs`. A walk to invalidate may not, so it holds the lock of the cache. The call cache
//    and the call sites of the interpreter hold these entries by identity: copy one, and the
//    original would never be invalidated. Here the entries are moved.
static jl_value_t *jl_method_convert_list_to_cache(
        jl_typemap_t *map, jl_typemap_entry_t *ml, int8_t tparam, int8_t offs, int8_t doublesplit) JL_CANSAFEPOINT
{
    _Atomic(jl_genericmemory_t*) dblcache = (jl_genericmemory_t*)jl_an_empty_memory_any;
    jl_typemap_level_t *cache = doublesplit ? NULL : jl_new_typemap_level();
    jl_typemap_entry_t *next = NULL;
    jl_typemap_entry_t *entry = NULL;
    JL_GC_PUSH5(&cache, &dblcache, &next, &ml, &entry);
    while (ml != (void*)jl_nothing) {
        next = jl_atomic_load_relaxed(&ml->next);
        if (jl_is_method(ml->func.value)) {
            entry = jl_typemap_entry_copy(ml);
        }
        else {
            entry = ml;
            jl_gc_write_atomic(ml, ml->next, jl_typemap_entry_t, (jl_typemap_entry_t*)jl_nothing, relaxed);
        }
        if (doublesplit) {
            jl_value_t *key = jl_unwrap_unionall((jl_value_t*)ml->sig);
            size_t len = jl_nparams(key);
            if (offs < len-1)
                key = jl_tparam(key, offs);
            else
                key = jl_tparam(key, len-1);
            if (jl_is_vararg(key))
                key = jl_unwrap_vararg(key);
            if (tparam) {
                assert(jl_is_some_Type(key));
                key = jl_some_Type_T(key);
            }
            jl_typemap_memory_insert_(map, &dblcache, key, entry, NULL, 0, offs, NULL);
        }
        else
            jl_typemap_level_insert_(map, cache, entry, offs);
        ml = next;
    }
    JL_GC_POP();
    return doublesplit ? (jl_value_t*)jl_atomic_load_relaxed(&dblcache) : (jl_value_t*)cache;
}

static void jl_typemap_list_insert_(
        jl_typemap_t *map, _Atomic(jl_typemap_entry_t*) *pml, jl_value_t *parent,
        jl_typemap_entry_t *newrec)
{
    jl_typemap_entry_t *l = jl_atomic_load_relaxed(pml);

    // Pick the first intersection point that guarantees that the list ordering
    // will be (leaf sigs..., simple sigs..., other sigs...)
    while ((jl_value_t*)l != jl_nothing) {
        if (newrec->isleafsig || !l->isleafsig)
            if (newrec->issimplesig || !l->issimplesig)
                break;
        pml = &l->next;
        parent = (jl_value_t*)l;
        l = jl_atomic_load_relaxed(&l->next);
    }

    jl_gc_write_atomic(newrec, newrec->next, jl_typemap_entry_t, l, relaxed);
    jl_gc_write_atomic(parent, *pml, jl_typemap_entry_t, newrec, release);
}

// n.b. tparam value only needed if doublesplit is set (for jl_method_convert_list_to_cache)
static void jl_typemap_insert_generic(
        jl_typemap_t *map, _Atomic(jl_value_t*) *pml, jl_value_t *parent,
        jl_typemap_entry_t *newrec, int8_t tparam, int8_t offs, jl_value_t *doublesplit) JL_CANSAFEPOINT
{
    jl_value_t *ml = jl_atomic_load_relaxed(pml);
    if (jl_is_genericmemory(ml)) {
        assert(doublesplit);
        jl_typemap_memory_insert_(map, (_Atomic(jl_genericmemory_t*)*)pml, doublesplit, newrec, parent, 0, offs, NULL);
        return;
    }

    if (jl_typeof(ml) == (jl_value_t*)jl_typemap_level_type) {
        assert(!doublesplit);
        jl_typemap_level_insert_(map, (jl_typemap_level_t*)ml, newrec, offs);
        return;
    }

    unsigned count = jl_typemap_list_count_locked((jl_typemap_entry_t*)ml);
    if (count > MAX_METHLIST_COUNT) {
        ml = jl_method_convert_list_to_cache(
            map, (jl_typemap_entry_t*)ml, tparam, offs, doublesplit != NULL);
        jl_gc_write_atomic(parent, *pml, jl_value_t, ml, release);
        if (doublesplit)
            jl_typemap_memory_insert_(map, (_Atomic(jl_genericmemory_t*)*)pml, doublesplit, newrec, parent, 0, offs, NULL);
        else
            jl_typemap_level_insert_(map, (jl_typemap_level_t*)ml, newrec, offs);
        return;
    }

    jl_typemap_list_insert_(map, (_Atomic(jl_typemap_entry_t*)*)pml,
        parent, newrec);
}

static void jl_typemap_memory_insert_(
        jl_typemap_t *map, _Atomic(jl_genericmemory_t*) *pcache, jl_value_t *key, jl_typemap_entry_t *newrec,
        jl_value_t *parent, int8_t tparam, int8_t offs, jl_value_t *doublesplit)
{
    jl_genericmemory_t *cache = jl_atomic_load_relaxed(pcache);
    _Atomic(jl_value_t*) *pml = mtcache_hash_lookup_bp(cache, key);
    if (pml == NULL)
        mtcache_hash_insert(pcache, parent, key, (jl_typemap_t*)newrec);
    else
        jl_typemap_insert_generic(map, pml, (jl_value_t*) cache, newrec, tparam, offs + (doublesplit ? 0 : 1), doublesplit);
}

static void jl_typemap_level_insert_(
        jl_typemap_t *map, jl_typemap_level_t *cache, jl_typemap_entry_t *newrec, int8_t offs)
{
    jl_value_t *ttypes = jl_unwrap_unionall((jl_value_t*)newrec->sig);
    size_t l = jl_nparams(ttypes);
    // compute the type at offset `offs` into `sig`, which may be a Vararg
    jl_value_t *t1;
    int isva = 0;
    if (l <= offs + 1) {
        t1 = jl_tparam(ttypes, l - 1);
        if (jl_is_vararg(t1)) {
            isva = 1;
            t1 = jl_unwrap_vararg(t1);
        }
        else if (l <= offs) {
            t1 = NULL;
        }
    }
    else if (l > offs) {
        t1 = jl_tparam(ttypes, offs);
    }
    else {
        t1 = NULL;
    }
    // If the type at `offs` is Any, put it in the Any list
    if (t1 && jl_is_any(t1)) {
        jl_typemap_insert_generic(map, &cache->any, (jl_value_t*)cache, newrec, 0, offs+1, NULL);
        return;
    }
    // Don't put Varargs in the optimized caches (too hard to handle in lookup and bp)
    if (t1 && !isva) {
        // try to put in leaf type caches
        if (jl_is_some_Type(t1)) {
            // if the argument is Type{...}, this method has specializations for singleton kinds
            // and we use the table indexed for that purpose.
            jl_value_t *a0 = jl_some_Type_T(t1);
            if (is_cache_leaf(a0, 1)) {
                jl_typename_t *name = a0 == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)a0)->name;
                jl_typemap_memory_insert_(map, &cache->targ, (jl_value_t*)name, newrec, (jl_value_t*)cache, 1, offs, leaf_doublesplit(name, a0));
                return;
            }
        }
        if (is_cache_leaf(t1, 0)) {
            jl_typename_t *name = t1 == jl_bottom_type ? jl_typeofbottom_type->name : ((jl_datatype_t*)t1)->name;
            jl_typemap_memory_insert_(map, &cache->arg1, (jl_value_t*)name, newrec, (jl_value_t*)cache, 0, offs, leaf_doublesplit(name, t1));
            return;
        }

        // try to put in TypeName caches
        jl_value_t *a0;
        int precise = 1;
        t1 = jl_unwrap_unionall(t1);
        if (jl_is_some_Type(t1)) {
            jl_value_t *tp0 = jl_some_Type_T(t1);
            a0 = jl_type_extract_name(tp0, 1, 0, &precise);
            jl_datatype_t *super = a0 ? (jl_datatype_t*)jl_unwrap_unionall(((jl_typename_t*)a0)->wrapper) : jl_any_type;
            jl_typename_t *name = super->name;
            jl_typemap_memory_insert_(map, &cache->tname, (jl_value_t*)name, newrec, (jl_value_t*)cache, 1, offs, NULL);
            return;
        }
        if (jl_is_typeofbottom_param(t1)) {
            // A parameter that admits only `Union{}`, such as `T<:Type{Union{}}`,
            // ranks above every other in specificity, and must not get skipped by the filter
            // logic, even if the above code didn't notice it shares that specificity rule.
            jl_typemap_memory_insert_(map, &cache->tname, (jl_value_t*)jl_typeofbottom_type->name, newrec, (jl_value_t*)cache, 1, offs, NULL);
            return;
        }
        a0 = jl_type_extract_name(t1, 0, 0, &precise);
        if (a0 && a0 != (jl_value_t*)jl_any_type->name) {
            jl_typemap_memory_insert_(map, &cache->name1, a0, newrec, (jl_value_t*)cache, 0, offs, NULL);
            return;
        }
    }
    jl_typemap_list_insert_(map, &cache->linear, (jl_value_t*)cache, newrec);
}

jl_typemap_entry_t *jl_typemap_alloc(
        jl_tupletype_t *type, jl_svec_t *guardsigs,
        jl_value_t *newvalue, size_t min_world, size_t max_world)
{
    jl_task_t *ct = jl_current_task;
    assert(min_world > 0 && max_world > 0);
    jl_value_t *ttype = jl_unwrap_unionall((jl_value_t*)type);
    assert(jl_is_tuple_type(ttype));
    // compute the complexity of this type signature
    int isva = jl_is_va_tuple((jl_datatype_t*)ttype);
    int issimplesig = !jl_is_unionall(type); // a TypeVar environment needs a complex matching test
    int isleafsig = issimplesig && !isva; // entirely leaf types don't need to be sorted
    size_t i, l;
    for (i = 0, l = jl_nparams(ttype); i < l && issimplesig; i++) {
        jl_value_t *decl = jl_tparam(ttype, i);
        if (jl_is_kind(decl) || decl == (jl_value_t*)jl_anytype_type)
            isleafsig = 0; // Type{} may have a higher priority than a kind; both are
                           // still simple for sig_match_simple
        else if (jl_is_some_Type(decl))
            isleafsig = 0; // Type{}/TypeEgal{} may need special processing to compute the match
        else if (jl_is_vararg(decl))
            isleafsig = 0; // makes iteration easier when the endpoints are the same
        else if (decl == (jl_value_t*)jl_any_type)
            isleafsig = 0; // Any needs to go in the general cache
        else if (!jl_is_concrete_type(decl)) // tested by `isa` in sig_match_simple
            isleafsig = 0;
    }

    jl_typemap_entry_t *newrec =
        (jl_typemap_entry_t*)jl_gc_alloc(ct->ptls, sizeof(jl_typemap_entry_t),
                                         jl_typemap_entry_type);
    newrec->sig = type;
    newrec->func.value = newvalue;
    newrec->guardsigs = guardsigs;
    jl_atomic_store_relaxed(&newrec->next, (jl_typemap_entry_t*)jl_nothing);
    jl_atomic_store_relaxed(&newrec->min_world, min_world);
    jl_atomic_store_relaxed(&newrec->max_world, max_world);
    newrec->va = isva;
    newrec->issimplesig = issimplesig;
    newrec->isleafsig = isleafsig;
    return newrec;
}

void jl_typemap_insert(_Atomic(jl_typemap_t *) *pcache, jl_value_t *parent,
        jl_typemap_entry_t *newrec, int8_t offs)
{
    jl_typemap_t *cache = jl_atomic_load_relaxed(pcache);
    jl_typemap_insert_generic(cache, pcache, parent, newrec, 0, offs, NULL);
}

#ifdef __cplusplus
}
#endif
