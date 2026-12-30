// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  Types
  . type union, type cache, and instantiation
  . builtin type definitions
*/
#include <stdlib.h>
#include <string.h>
#ifdef _OS_WINDOWS_
#include <malloc.h>
#endif
#include "julia.h"
#include "julia_internal.h"
#include "builtin_proto.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

_Atomic(jl_value_t*) cmpswap_names JL_GLOBALLY_ROOTED;
jl_datatype_t *ijl_small_typeof[(jl_max_tags << 4) / sizeof(*ijl_small_typeof)]; // 16-bit aligned, like the GC

// Global data structures for accessing symbols and other globals
#if !defined(__clang_analyzer__)
struct jl_sysimg_global sysimg_global;
struct jl_const_globals const_globals;
struct jl_internal_global internal_global;
#endif

// compute empirical max-probe for a given size
#define max_probe(size) ((size) <= 1024 ? 16 : (size) >> 6)
#define h2index(hv, sz) (size_t)((hv) & ((sz)-1))

// --- type properties and predicates ---

static int typeenv_has(jl_typeenv_t *env, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    while (env != NULL) {
        if (env->var == v)
            return 1;
        env = env->prev;
    }
    return 0;
}

static int typeenv_has_ne(jl_typeenv_t *env, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    while (env != NULL) {
        if (env->var == v)
            return env->val != (jl_value_t*)v; // consider it actually not present if it is bound to itself unchanging
        env = env->prev;
    }
    return 0;
}


static int free_typevars_walk(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT;

// Is a field or union member of type `t` boxed, whatever is substituted for the typevars free
// outside `env`? A name without `mayinlinealloc` is; so is a `Type{X}`, unless `X` may yet
// become `Union{}`, whose class is stored as the `TypeofBottom` singleton; and a union with
// such a member.
static int layout_always_boxed(jl_value_t *t, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    t = normalize_typeofbottom_layout_alias(t);
    if (jl_is_datatype(t))
        return !((jl_datatype_t*)t)->name->mayinlinealloc;
    if (jl_is_uniontype(t))
        return layout_always_boxed(((jl_uniontype_t*)t)->a, env) || layout_always_boxed(((jl_uniontype_t*)t)->b, env);
    return jl_is_some_Type(t) && !free_typevars_walk(t, 0, env, NULL);
}

// the members of a union, in whatever nesting of `Union` and `UnionAll` bodies they are found
static int union_member_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT
{
    if (pos & (JL_WALK_LB | JL_WALK_UB))
        return -1;
    if (jl_is_uniontype(v) || jl_is_unionall(v))
        return 0;
    if (jl_is_intersecttype(v) || jl_is_typeapp(v))
        return 1; // substitution may make it any type
    int free = free_typevars_walk(v, 0, binders, NULL);
    if (!free && jl_is_typevar(v)) // bound here, but its bounds may yet be substituted
        free = free_typevars_walk(((jl_tvar_t*)v)->lb, 0, binders, NULL) ||
               free_typevars_walk(((jl_tvar_t*)v)->ub, 0, binders, NULL);
    int boxed = (pos & JL_WALK_UNIONALL) || layout_always_boxed(v, binders); // a `UnionAll` member is boxed
    arraylist_push((arraylist_t*)ctx, v);
    arraylist_push((arraylist_t*)ctx, (void*)(uintptr_t)((free ? 1 : 0) | (boxed ? 0 : 2)));
    return -1;
}

JL_TYPE_WALKER(union_members_walk, union_member_visit)

// Substituting the typevars free outside `env` merges two members of `u` only by making one
// a subtype of the other, which needs their type names' supertype chains to meet. Where
// they do not, the member set will hold under any field layout rule; although the member
// order does not. A member that may change on its own, as a tuple or `Type{T}` into
// `Union{}`, is handled in `layout_uses_free_typevars`.
static int union_members_may_coincide(jl_value_t *u, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    arraylist_t members; // pairs: a member, and flags (1: has typevars free outside `env`, 2: may be stored inline)
    arraylist_new(&members, 0);
    int r = union_members_walk(u, 0, env, &members);
    size_t i, j, n = members.len;
    for (i = 0; !r && i < n; i += 2) {
        jl_value_t *a = (jl_value_t*)members.items[i];
        for (j = i + 2; !r && j < n; j += 2) {
            uintptr_t flags = (uintptr_t)members.items[i + 1] | (uintptr_t)members.items[j + 1];
            if (flags != 3) // closed members never merge; boxed ones merge unseen
                continue;
            jl_value_t *b = (jl_value_t*)members.items[j];
            r = jl_is_datatype(b) ? tname_intersection(a, ((jl_datatype_t*)b)->name, 0) :
                jl_is_datatype(a) ? tname_intersection(b, ((jl_datatype_t*)a)->name, 0) : 1;
        }
    }
    arraylist_free(&members);
    return r;
}

static int bottom_walk(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT;

// Do all instantiations of the struct `tn` have the layout of its primary type?
static int has_shared_layout(jl_typename_t *tn) JL_NOTSAFEPOINT
{
    return tn->layoutpending || ((jl_datatype_t*)jl_unwrap_unionall(tn->wrapper))->layout != NULL;
}

// is the bound `b` of a slot, over the `slots` before it as substituted, the type `t`?
static int slot_bound_egal(jl_value_t *b, jl_typeenv_t *slots, jl_value_t *t) JL_NOTSAFEPOINT
{
    for (jl_typeenv_t *e = slots; jl_is_typevar(b) && e != NULL; e = e->prev) {
        if (e->var == (jl_tvar_t*)b)
            return jl_egal(e->val, t);
    }
    return !jl_has_bound_typevars(b, slots) && jl_egal(b, t);
}

// Can substituting the typevars free outside `binders` turn `v` into `Union{}`? (conservative) A
// free typevar is safe in one place alone: directly in a parameter slot left unbounded, or
// bounded exactly as the typevar is, if the size of no type that it is in depends on it.
static int bottom_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT
{
    if (jl_is_typevar(v))
        return !typeenv_has(binders, (jl_tvar_t*)v);
    if (jl_is_known_closed(v))
        return -1;
    if (!jl_is_datatype(v))
        return 0; // walk its parts: a failure anywhere within makes the whole field `Union{}`
    jl_datatype_t *dt = (jl_datatype_t*)v;
    jl_typename_t *tn = dt->name;
    jl_datatype_t *super = jl_typename_super(tn);
    if (super == NULL)
        return 1; // definition in progress
    // the parameters of `GenericMemory` and `GenericMemoryRef` are also checked in other ways
    // than by a bound (see `inst_datatype_inner`)
    if ((tn == jl_genericmemory_typename || tn == jl_genericmemoryref_typename) &&
        (free_typevars_walk(jl_tparam(dt, 0), 0, binders, NULL) || free_typevars_walk(jl_tparam(dt, 2), 0, binders, NULL)))
        return 1;
    // A type can also be too large. An array is not, whatever its elements are. Whether the size of an
    // inline field or union member itself is fixed, `layout_uses_free_typevars` looks at next.
    int fixedsize = tn->abstract || has_shared_layout(tn) || (pos == 0 && tn->mayinlinealloc) ||
        (jl_is_array_type(dt) && !jl_is_typevar(jl_tparam1(dt)));
    if (!fixedsize)
        return free_typevars_walk(v, 0, binders, NULL) ? 1 : -1;
    if (jl_is_tuple_type(v))
        return 0;
    // the bound of each slot, as `dt` has it, is the declared one over the parameters before it
    jl_typeenv_t *slots = NULL;
    jl_value_t *w = tn->wrapper;
    size_t i, np = jl_nparams(dt);
    for (i = 0; i < np; i++, w = ((jl_unionall_t*)w)->body) {
        assert(jl_is_unionall(w)); // one typevar per parameter, but for `Tuple`
        jl_tvar_t *slot = ((jl_unionall_t*)w)->var;
        jl_value_t *p = jl_tparam(dt, i);
        int lb_free = slot->lb == jl_bottom_type;
        int ub_free = slot->ub == (jl_value_t*)jl_any_type;
        if (jl_is_typevar(p) && !typeenv_has(binders, (jl_tvar_t*)p)) {
            jl_tvar_t *tv = (jl_tvar_t*)p;
            if (!(lb_free || slot_bound_egal(slot->lb, slots, tv->lb)) ||
                !(ub_free || slot_bound_egal(slot->ub, slots, tv->ub)))
                return 1;
        }
        else if (lb_free && ub_free ? bottom_walk(p, pos | JL_WALK_PARAM, binders, ctx) :
                                      free_typevars_walk(p, 0, binders, NULL)) {
            return 1;
        }
        else {
            for (jl_typeenv_t *e = slots; e != NULL; e = e->prev) {
                if ((jl_has_typevar(slot->lb, e->var) || jl_has_typevar(slot->ub, e->var)) &&
                    free_typevars_walk(e->val, 0, binders, NULL))
                    return 1; // the bound of `p` changes
            }
        }
        jl_typeenv_t *e = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
        e->var = slot;
        e->val = p;
        e->prev = slots;
        slots = e;
    }
    // Instantiation checks the supertype too, which may break a bound of its own: ask of the
    // declared one, over the wrapper's typevars. That is the same question for every type of this
    // name, so asking it once is enough.
    htable_t *supers = (htable_t*)ctx;
    if (ptrhash_get(supers, tn) != HT_NOTFOUND)
        return -1;
    ptrhash_put(supers, tn, tn);
    return bottom_walk((jl_value_t*)super, 0, NULL, supers) ? 1 : -1;
}

JL_TYPE_WALKER(bottom_walk, bottom_visit)

static int may_become_bottom(jl_value_t *v, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    htable_t supers; // the type names whose declared supertypes `bottom_walk` has looked at
    htable_new(&supers, 0);
    int r = bottom_walk(v, 0, env, &supers);
    htable_free(&supers);
    return r;
}

// Can substituting typevars turn `Type{X}` into `Type{Union{}}`? (conservative) For this, `X` has to
// consist of typevars. An `X` like `Tag{T}` can be invalid for some `T`, but then `Type{X}` is, too.
static int type_param_may_be_bottom(jl_value_t *X) JL_NOTSAFEPOINT
{
    while (jl_is_unionall(X)) // `Union{S,T} where S<:T`
        X = ((jl_unionall_t*)X)->body;
    if (jl_is_uniontype(X)) {
        jl_uniontype_t *u = (jl_uniontype_t*)X;
        return type_param_may_be_bottom(u->a) && type_param_may_be_bottom(u->b);
    }
    return jl_is_typevar(X) || jl_is_intersecttype(X) || jl_is_typeapp(X);
}

// What `layout_uses_free_typevars` assumes about a type that may turn into `Union{}`, which is
// laid out unlike it
typedef enum {
    LAYOUT_SET, // it has not: the layout only has to be right where a value of the type is stored
    LAYOUT_MAY_BE_UNSET, // it may have: the layout also has to be right where no value is stored
    LAYOUT_IGNORE_BOTTOM, // leave this question out, at every level, and look for other dependencies
} layout_mode_t;

// The structs whose fields one question has followed, by `jl_egal`, for `LAYOUT_MAY_BE_UNSET` and
// for the other modes: the fields of each only have to be looked at once. With `compute`, these
// structs also get their layout. It is computed once for all that are `jl_egal`, since types with
// free typevars can be equal without being the same object.
typedef struct {
    jl_genericmemory_t *unset;
    jl_genericmemory_t *other;
    int compute;
} layout_seen_t;

static int layout_uses_free_typevars(jl_value_t *v, jl_typeenv_t *env, layout_mode_t mode, layout_seen_t *seen) JL_CANSAFEPOINT;

// Does the layout of a field in `types` depend on the typevars free outside `env`? For the
// fields after the first `ninit`, this includes that their type may turn into `Union{}`, which
// is stored as a pointer. The caller knows for which fields that matters. With `ignore_bottom`,
// it matters for none.
static int fields_use_free_typevars(jl_svec_t *types, size_t ninit, jl_typeenv_t *env, int ignore_bottom, layout_seen_t *seen) JL_CANSAFEPOINT
{
    size_t i, l = jl_svec_len(types);
    for (i = 0; i < l; i++) {
        jl_value_t *ft = jl_svecref(types, i);
        layout_mode_t mode = ignore_bottom ? LAYOUT_IGNORE_BOTTOM :
            i >= ninit && !layout_always_boxed(ft, env) ? LAYOUT_MAY_BE_UNSET : LAYOUT_SET;
        if (layout_uses_free_typevars(ft, env, mode, seen))
            return 1; // this might be inline-alloc, but we don't know the layout
    }
    return 0;
}

// Does the layout of a field or union member of type `v` depend on the typevars free outside
// `env`? With `LAYOUT_MAY_BE_UNSET`, the layout is also used where no value of `v` exists, so `v`
// may also turn into `Union{}`. That is so for a field that `new` leaves unset, a union member,
// and every field of a struct in such a place. It is also so for any field of a primary type, whose
// layout is also the one of instantiations without values.
static int layout_uses_free_typevars(jl_value_t *v, jl_typeenv_t *env, layout_mode_t mode, layout_seen_t *seen) JL_CANSAFEPOINT
{
    while (1) {
        if (jl_is_typevar(v))
            return !typeenv_has(env, (jl_tvar_t*)v);
        if (jl_is_typeapp(v))
            return 1;
        if (mode == LAYOUT_MAY_BE_UNSET && may_become_bottom(v, env))
            return 1;
        // substituting into a `UnionAll` (as into its bounds) may fix its vars
        if (jl_is_unionall(v) && free_typevars_walk(v, 0, env, NULL))
            return 1;
        while (jl_is_unionall(v)) {
            jl_unionall_t *ua = (jl_unionall_t*)v;
            jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            newenv->var = ua->var;
            newenv->val = NULL;
            newenv->prev = env;
            env = newenv;
            v = ua->body;
        }
        if (jl_is_datatype(v)) {
            jl_datatype_t *dt = (jl_datatype_t*)v;
            if (dt->isconcretetype)
                return 0;
            // A layout of its own presumes all fields of all subtypes must be set by `new` -- yet a type no value can have
            // still has a layout, and a `Union` holding it (as under `LAYOUT_MAY_BE_UNSET`) can be sized by it.
            if (has_shared_layout(dt->name) || (dt->layout && mode != LAYOUT_MAY_BE_UNSET) || layout_always_boxed(v, env))
                return 0;
            if (dt->name == jl_namedtuple_typename) {
                jl_value_t *names = jl_tparam0(dt);
                jl_value_t *types = jl_tparam1(dt);
                return layout_uses_free_typevars(names, env, mode, seen) || layout_uses_free_typevars(types, env, mode, seen);
            }
            if (dt->name == jl_tuple_typename)
                // conservative, since we don't want to inline an abstract tuple,
                // and we currently declare !has_fixed_layout for these, but that
                // means we also won't be able to inline a tuple which is concrete
                // except for the use of free type-vars
                return 1;
            if (env != NULL || (mode == LAYOUT_IGNORE_BOTTOM && dt->name->layoutunlessbottom))
                return 0; // (a `UnionAll` that `dt` is in has no free typevars, see above)
            jl_genericmemory_t **followed = mode == LAYOUT_MAY_BE_UNSET ? &seen->unset : &seen->other;
            jl_value_t *same = *followed == NULL ? NULL : jl_eqtable_get(*followed, v, NULL);
            if (same != NULL) { // the answer was 0, else it would have ended the question
                if (seen->compute && dt->layout == NULL)
                    jl_copy_layout(dt, (jl_datatype_t*)same);
                return 0;
            }
            jl_get_fieldtypes(dt);
            jl_svec_t *types = dt->types;
            if (types == NULL)
                return 1; // not kept yet (see `compute_fieldtypes_`): `dt` can't get a layout now
            size_t ninit = mode == LAYOUT_MAY_BE_UNSET ? 0 : jl_svec_len(types) - dt->name->n_uninitialized;
            if (fields_use_free_typevars(types, ninit, env, mode == LAYOUT_IGNORE_BOTTOM, seen))
                return 1;
            if (seen->compute && dt->layout == NULL)
                jl_compute_field_offsets(dt);
            if (*followed == NULL)
                *followed = jl_alloc_memory_any(32);
            *followed = jl_eqtable_put(*followed, v, v, NULL);
            return 0;
        }
        else if (jl_is_uniontype(v)) {
            if (union_members_may_coincide(v, env))
                return 1;
            if (mode == LAYOUT_SET && !layout_always_boxed(v, env))
                mode = LAYOUT_MAY_BE_UNSET;
            int i, n = jl_count_union_components(v);
            for (i = 0; i < n - 1; i++) {
                if (layout_uses_free_typevars(jl_nth_union_component(v, i), env, mode, seen))
                    return 1;
            }
            v = jl_nth_union_component(v, n - 1);
        }
        else if (jl_is_intersecttype(v)) {
            if (layout_uses_free_typevars(((jl_uniontype_t*)v)->a, env, mode, seen))
                return 1;
           v = ((jl_uniontype_t*)v)->b;
        }
        else if (jl_is_some_Type(v)) {
            // A `Type{X}` is a reference to a type, whatever the layout of `X` is, except for
            // `Type{Union{}}`, which needs no space.
            return !layout_always_boxed(v, env) && type_param_may_be_bottom(jl_some_Type_T(v));
        }
        else if (jl_is_vararg(v)) {
            jl_vararg_t *vm = (jl_vararg_t*)v;
            if (!vm->T)
                return 0;
            if (vm->N) {
                if (layout_uses_free_typevars(vm->N, env, mode, seen))
                    return 1;
            }
            v = vm->T;
        }
        else {
            return 0;
        }
    }
}

// does the UnionAll `u` have free typevars? (memoized in `u->flags`)
static int unionall_has_free_typevars(jl_unionall_t *u) JL_NOTSAFEPOINT;

static int free_typevar_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT
{
    if (jl_is_typevar(v))
        return !typeenv_has(binders, (jl_tvar_t*)v);
    if (jl_is_typeapp(v))
        return 1;
    // a datatype's flag, and a UnionAll's memo, are authoritative unless an
    // enclosing binder may bind one of the free typevars; outside every
    // binder, a UnionAll's memo is computed (once) instead of walking it here
    if (jl_is_datatype(v)) {
        if (!((jl_datatype_t*)v)->hasfreetypevars)
            return -1;
        if (binders == NULL)
            return 1;
    }
    else if (jl_is_unionall(v)) {
        if (binders == NULL)
            return unionall_has_free_typevars((jl_unionall_t*)v) ? 1 : -1;
        if (jl_is_known_closed(v))
            return -1;
    }
    return 0;
}

JL_TYPE_WALKER(free_typevars_walk, free_typevar_visit)

extern JL_DLLEXPORT int jl_has_free_typevars(jl_value_t *v) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_has_free_typevars_slow(jl_value_t *v) JL_NOTSAFEPOINT
{
    return free_typevars_walk(v, 0, NULL, NULL);
}

static int unionall_has_free_typevars(jl_unionall_t *u) JL_NOTSAFEPOINT
{
    int r = jl_unionall_flag(u, JL_UNIONALL_FREEVARS_KNOWN, JL_UNIONALL_FREEVARS);
    if (r >= 0)
        return r;
    jl_typeenv_t binder = { u->var, NULL, NULL };
    r = free_typevars_walk(u->var->lb, JL_WALK_UNIONALL | JL_WALK_LB, NULL, NULL) ||
        free_typevars_walk(u->var->ub, JL_WALK_UNIONALL | JL_WALK_UB, NULL, NULL) ||
        free_typevars_walk(u->body, JL_WALK_UNIONALL, &binder, NULL);
    return jl_unionall_set_flag(u, JL_UNIONALL_FREEVARS_KNOWN, JL_UNIONALL_FREEVARS, r);
}

static int has_unionall_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *seen) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(t))
        return 1;
    if (!jl_is_datatype(t))
        return 0;
    if (jl_is_concrete_type(t) || ptrhash_has((htable_t*)seen, t))
        return -1; // a concrete type is a unique object
    ptrhash_put((htable_t*)seen, t, t);
    return 0;
}

JL_TYPE_WALKER(has_unionall_walk, has_unionall_visit)

// Can a type be `===` to `t`, but hold other `TypeVar`s? `===` doesn't compare the
// identity of the variables that a `UnionAll` binds.
JL_DLLEXPORT int jl_has_unionall(jl_value_t *t) JL_NOTSAFEPOINT
{
    // Visit each type once: a type with the same parameter in several places, at several
    // levels, would otherwise take exponential time.
    htable_t seen;
    htable_new(&seen, 0);
    int r = has_unionall_walk(t, 0, NULL, &seen);
    htable_free(&seen);
    return r;
}

static void find_free_typevars(jl_value_t *v, jl_typeenv_t *env, jl_array_t *out) JL_CANSAFEPOINT
{
    while (1) {
        if (jl_is_typevar(v)) {
            jl_tvar_t *var = (jl_tvar_t*)v;
            if (!typeenv_has(env, var)) {
                jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
                newenv->var = var;
                newenv->val = NULL;
                newenv->prev = env;
                env = newenv;
                if (var->lb != jl_bottom_type)
                    find_free_typevars(var->lb, env, out);
                if (var->ub != (jl_value_t*)jl_any_type)
                    find_free_typevars(var->ub, env, out);
                jl_array_ptr_1d_push(out, v);
            }
            return;
        }
        if (jl_is_typeapp(v)) {
            jl_array_ptr_1d_push(out, v);
            return;
        }
        while (jl_is_unionall(v)) {
            jl_unionall_t *ua = (jl_unionall_t*)v;
            if (ua->var->lb != jl_bottom_type)
                find_free_typevars(ua->var->lb, env, out);
            if (ua->var->ub != (jl_value_t*)jl_any_type)
                find_free_typevars(ua->var->ub, env, out);
            jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            newenv->var = ua->var;
            newenv->val = NULL;
            newenv->prev = env;
            env = newenv;
            v = ua->body;
        }
        if (jl_is_datatype(v)) {
            if (!((jl_datatype_t*)v)->hasfreetypevars)
                return;
            size_t i;
            for (i = 0; i < jl_nparams(v); i++) {
                jl_value_t *p = jl_tparam(v, i);
                find_free_typevars(p, env, out);
            }
            return;
        }
        else if (jl_is_uniontype(v) || jl_is_intersecttype(v)) {
            find_free_typevars(((jl_uniontype_t*)v)->a, env, out);
            v = ((jl_uniontype_t*)v)->b;
        }
        else if (jl_is_some_Type(v)) {
            v = jl_some_Type_T(v);
        }
        else if (jl_is_vararg(v)) {
            jl_vararg_t *vm = (jl_vararg_t *)v;
            if (!vm->T)
                return;
            if (vm->N) { // this swap the visited order, but we don't mind it
                find_free_typevars(vm->N, env, out);
            }
            v = vm->T;
        }
        else {
            return;
        }
    }
}

JL_DLLEXPORT jl_array_t *jl_find_free_typevars(jl_value_t *v)
{
    jl_array_t *out = jl_alloc_vec_any(0);
    JL_GC_PUSH1(&out);
    find_free_typevars(v, NULL, out);
    JL_GC_POP();
    return out;
}

typedef struct JL_GC_TRACKED_TYPE {
    jl_svec_t *params;
    htable_t *group; // may be NULL
    jl_tvar_t *found;
} outer_typevar_t;

static int outer_typevar_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT
{
    if (!jl_is_typevar(t))
        return jl_is_known_closed(t) ? -1 : 0;
    if (typeenv_has(binders, (jl_tvar_t*)t))
        return 0;
    outer_typevar_t *env = (outer_typevar_t*)ctx;
    for (size_t i = 0; i < jl_svec_len(env->params); i++) {
        if (jl_svecref(env->params, i) == t)
            return 0;
    }
    if (env->group != NULL && ptrhash_get(env->group, t) != HT_NOTFOUND)
        return 0;
    env->found = (jl_tvar_t*)t;
    return 1;
}

JL_TYPE_WALKER(outer_typevar_walk, outer_typevar_visit)

static void check_typedef_part(jl_sym_t *name, const char *kind, const char *part, jl_sym_t *part_name,
                               jl_value_t *t, outer_typevar_t *env)
{
    if (outer_typevar_walk(t, 0, NULL, env))
        jl_exceptionf(jl_argumenterror_type,
                      "invalid %s in definition of %s: %s%s references %s, which is neither "
                      "a type parameter of %s nor a type whose definition is complete",
                      kind, jl_symbol_name(name), part, part_name ? jl_symbol_name(part_name) : "",
                      jl_symbol_name(env->found->name), jl_symbol_name(name));
}

// Check that the definition of the type `name` has no free typevars but its
// own parameters and those in `group`, the placeholders of the typegroup.
// The name and the parameters of a struct are typevars while the struct is
// defined, and a type that is defined inside of its definition can refer to
// them. Nothing would replace them in that type, so refuse it.
// `fieldnames` with `fieldtypes`, and `group`, may be NULL.
void jl_check_typedef_typevars(jl_sym_t *name, jl_svec_t *params, jl_value_t *super,
                               jl_svec_t *fieldnames, jl_svec_t *fieldtypes, htable_t *group)
{
    outer_typevar_t env = { params, group, NULL };
    for (size_t i = 0; i < jl_svec_len(params); i++) {
        jl_tvar_t *p = (jl_tvar_t*)jl_svecref(params, i);
        if (jl_is_typevar(p)) {
            check_typedef_part(name, "type parameter bound", "bound of ", p->name, p->lb, &env);
            check_typedef_part(name, "type parameter bound", "bound of ", p->name, p->ub, &env);
        }
    }
    check_typedef_part(name, "subtyping", "supertype", NULL, super, &env);
    if (fieldtypes != NULL) {
        for (size_t i = 0; i < jl_svec_len(fieldtypes); i++)
            check_typedef_part(name, "field type", "type of ", (jl_sym_t*)jl_svecref(fieldnames, i),
                               jl_svecref(fieldtypes, i), &env);
    }
}

// test whether a type has vars bound by the given environment
static int bound_typevar_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *env) JL_NOTSAFEPOINT
{
    // a binder met on the way shadows the environment's entry for the same var
    if (jl_is_typevar(v))
        return !typeenv_has(binders, (jl_tvar_t*)v) && typeenv_has_ne((jl_typeenv_t*)env, (jl_tvar_t*)v);
    if (jl_is_known_closed(v))
        return -1;
    return 0;
}

JL_TYPE_WALKER(bound_typevars_walk, bound_typevar_visit)

int jl_has_bound_typevars(jl_value_t *v, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    return bound_typevars_walk(v, 0, NULL, env);
}

extern JL_DLLEXPORT int jl_has_typevar(jl_value_t *t, jl_tvar_t *v) JL_NOTSAFEPOINT;
JL_DLLEXPORT int jl_has_typevar_slow(jl_value_t *t, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    jl_typeenv_t env = { v, NULL, NULL };
    return jl_has_bound_typevars(t, &env);
}

static int _jl_has_typevar_from_ua(jl_value_t *t, jl_unionall_t *ua, jl_typeenv_t *prev)
{
    jl_typeenv_t env = { ua->var, NULL, prev };
    if (jl_is_unionall(ua->body))
        return _jl_has_typevar_from_ua(t, (jl_unionall_t*)ua->body, &env);
    else
        return jl_has_bound_typevars(t, &env);
}

JL_DLLEXPORT int jl_has_typevar_from_unionall(jl_value_t *t, jl_unionall_t *ua)
{
    return _jl_has_typevar_from_ua(t, ua, NULL);
}

// Can `dt` get a layout? The structs in its fields that have to be followed for this get theirs here.
int jl_has_fixed_layout(jl_datatype_t *dt)
{
    // A type with isconcretetype=1 but types=NULL is currently being instantiated
    // and doesn't have a fixed layout yet. This prevents infinite recursion when
    // computing layouts for mutually recursive parametric types.
    if (dt->isconcretetype && dt->types != NULL)
        return 1;
    if (jl_is_genericmemory_type(dt)) { // GenericMemory{kind,addrspace,T} uses T for final layout, which is a parameter not a field however
        // optionally: return !layout_uses_free_typevars(jl_tparam1(dt), env, 0);
        return 0;
    }
    if (dt->layout)
        return 1;
    if (dt->name->abstract)
        return 0;
    if (dt->name == jl_tuple_typename)
        return 0;
    layout_seen_t seen = { NULL, NULL, 1 };
    int fixed = 0;
    JL_GC_PUSH2(&seen.unset, &seen.other);
    if (dt->name == jl_namedtuple_typename) {
        fixed = !layout_uses_free_typevars(jl_tparam0(dt), NULL, LAYOUT_SET, &seen) &&
                !layout_uses_free_typevars(jl_tparam1(dt), NULL, LAYOUT_SET, &seen);
    }
    else if (has_shared_layout(dt->name)) {
        fixed = 1;
    }
    else if (dt != (jl_datatype_t*)jl_unwrap_unionall(dt->name->wrapper) || !jl_has_free_typevars((jl_value_t*)dt)) {
        // No other type takes over the layout of a partial instantiation. So it only has to be right
        // for instantiations with values, in which a field that `new` always sets is not `Union{}`.
        // (Where a field of this type may hold no value, `LAYOUT_MAY_BE_UNSET` is asked for.)
        jl_get_fieldtypes(dt);
        jl_svec_t *types = dt->types; // NULL: not kept yet (see `compute_fieldtypes_`), no layout can be computed from them
        fixed = types != NULL && !fields_use_free_typevars(types, jl_svec_len(types) - dt->name->n_uninitialized, NULL, 0, &seen);
    } // else there is no shared layout, `jl_decide_shared_layouts` has decided that
    JL_GC_POP();
    return fixed;
}

// Decide for the new structs in `defs`, which one definition makes, on what their layouts depend.
// This is done before the first of them is laid out, and never again, so that it doesn't depend on
// what is asked first later. It doesn't depend on the order of `defs` either, unless that decides
// which of them are stored inline (`mayinlinealloc`).
void jl_decide_shared_layouts(jl_value_t **defs, size_t n)
{
    layout_seen_t seen = { NULL, NULL, 0 };
    JL_GC_PUSH2(&seen.unset, &seen.other);
    for (size_t i = 0; i < n; i++) {
        jl_datatype_t *dt = (jl_datatype_t*)jl_unwrap_unionall(defs[i]);
        assert(dt == (jl_datatype_t*)jl_unwrap_unionall(dt->name->wrapper));
        if (dt->types == NULL || !jl_has_free_typevars((jl_value_t*)dt))
            continue;
        seen.unset = seen.other = NULL;
        // This follows the fields of the other `defs`, so it only saves time if one has its flag already
        if (!fields_use_free_typevars(dt->types, 0, NULL, 1, &seen))
            dt->name->layoutunlessbottom = dt->name->layoutpending = 1;
    }
    // All instantiations of a struct with a shared layout have it, also those without values, in
    // which any field may be `Union{}`. Whether one can be may depend on the size of the structs
    // themselves (behind a pointer), so assume that all of them share, until none is found that can't.
    int changed;
    do {
        changed = 0;
        for (size_t i = 0; i < n; i++) {
            jl_datatype_t *dt = (jl_datatype_t*)jl_unwrap_unionall(defs[i]);
            if (!dt->name->layoutpending)
                continue;
            seen.unset = seen.other = NULL;
            if (fields_use_free_typevars(dt->types, 0, NULL, 0, &seen)) {
                dt->name->layoutpending = 0;
                changed = 1;
            }
        }
    } while (changed && n > 1);
    JL_GC_POP();
}

int jl_type_mappable_to_c(jl_value_t *ty)
{
    assert(!jl_is_typevar(ty) && jl_is_type(ty));
    if (jl_is_array_type(ty) || jl_is_genericmemory_type(ty) ||
        (jl_is_datatype(ty) && ((jl_datatype_t*)ty)->layout != NULL &&
            jl_is_layout_opaque(((jl_datatype_t*)ty)->layout)))
        return 1; // as boxed
    if (jl_is_structtype(ty))
        return jl_has_fixed_layout((jl_datatype_t*)ty) && ((jl_datatype_t*)ty)->name->atomicfields == NULL;
    if (jl_is_primitivetype(ty))
        return 1; // as isbits
    if (ty == (jl_value_t*)jl_any_type || ty == (jl_value_t*)jl_bottom_type || jl_is_abstract_ref_type(ty))
        return 1; // as boxed
    return 0; // refuse to map Union and UnionAll to C
}

// Return true for any type (Integer or Unsigned) that can fit in a
// size_t and pass back value, else return false
JL_DLLEXPORT int jl_get_size(jl_value_t *val, size_t *pnt)
{
    if (jl_is_long(val)) {
        ssize_t slen = jl_unbox_long(val);
        if (slen < 0)
            jl_errorf("size or dimension is negative: %zd", slen);
        *pnt = slen;
        return 1;
    }
    return 0;
}

// --- type union ---

int jl_count_union_components(jl_value_t *v) JL_NOTSAFEPOINT
{
    size_t c = 0;
    while (jl_is_uniontype(v)) {
        jl_uniontype_t *u = (jl_uniontype_t*)v;
        c += jl_count_union_components(u->a);
        v = u->b;
    }
    return c + 1;
}

// Return the `*pi`th element of a nested type union, according to a
// standard traversal order. Anything that is not itself a `Union` is
// considered an "element". `*pi` is destroyed in the process.
static jl_value_t *nth_union_component(jl_value_t *v, int *pi) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(v)) {
        jl_uniontype_t *u = (jl_uniontype_t*)v;
        jl_value_t *a = nth_union_component(u->a, pi);
        if (a) return a;
        v = u->b;
    }
    if (*pi == 0)
        return v;
    (*pi)--;
    return NULL;
}

jl_value_t *jl_nth_union_component(jl_value_t *v, int i) JL_NOTSAFEPOINT
{
    return nth_union_component(v, &i);
}

// inverse of jl_nth_union_component
static int union_component_matches(jl_value_t *haystack, jl_value_t *needle) JL_NOTSAFEPOINT
{
    if (needle == haystack)
        return 1;
    if (jl_typeofbottom_type == NULL)
        return 0;
    if (needle == (jl_value_t*)jl_typeofbottom_type &&
        jl_is_typeeq(haystack) && jl_typeeq_T(haystack) == jl_bottom_type)
        return 1;
    if (haystack == (jl_value_t*)jl_typeofbottom_type &&
        jl_is_typeeq(needle) && jl_typeeq_T(needle) == jl_bottom_type)
        return 1;
    return 0;
}

int jl_find_union_component(jl_value_t *haystack, jl_value_t *needle, unsigned *nth) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(haystack)) {
        jl_uniontype_t *u = (jl_uniontype_t*)haystack;
        if (jl_find_union_component(u->a, needle, nth))
            return 1;
        haystack = u->b;
    }
    if (union_component_matches(haystack, needle))
        return 1;
    (*nth)++;
    return 0;
}

STATIC_INLINE const char *datatype_module_name(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (((jl_datatype_t*)t)->name->module == NULL)
        return NULL;
    return jl_symbol_name(((jl_datatype_t*)t)->name->module->name);
}

STATIC_INLINE const char *str_(const char *s) JL_NOTSAFEPOINT
{
    return s == NULL ? "" : s;
}

STATIC_INLINE int cmp_(int a, int b) JL_NOTSAFEPOINT
{
    return a < b ? -1 : a > b;
}

STATIC_INLINE int is_value_param(jl_value_t *p) JL_NOTSAFEPOINT
{
    return !jl_is_type(p) && !jl_is_typevar(p) && !jl_is_vararg(p);
}

static int datatype_name_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT;
static int value_param_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT;
static int param_name_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT;

// `datatype_name_cmp`, but `Type{T}` and `TypeEgal{T}` are ordered like datatypes with the
// name of their kind, `Core.TypeEq` or `Core.TypeEgal`, and the parameter `T`
static int type_name_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    int Ta = jl_is_some_Type(a), Tb = jl_is_some_Type(b);
    if (Ta && Tb && jl_typeof(a) == jl_typeof(b))
        return param_name_cmp(jl_some_Type_T(a), jl_some_Type_T(b));
    return datatype_name_cmp(Ta ? jl_typeof(a) : a, Tb ? jl_typeof(b) : b);
}

// order two type parameters; 0 if they are equal or not compared, such as a datatype and
// a UnionAll, or anything with a typevar or a `Union`
static int param_name_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (a == b)
        return 0;
    if ((jl_is_datatype(a) || jl_is_some_Type(a)) && (jl_is_datatype(b) || jl_is_some_Type(b)))
        return type_name_cmp(a, b);
    if (jl_is_unionall(a) && jl_is_unionall(b))
        return type_name_cmp(jl_unwrap_unionall(a), jl_unwrap_unionall(b));
    if (is_value_param(a) && is_value_param(b))
        return value_param_cmp(a, b);
    return 0;
}

// order two value type parameters by their type, then by value; 0 if there is
// no deterministic order
static int value_param_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(a);
    if (dt != (jl_datatype_t*)jl_typeof(b))
        return datatype_name_cmp((jl_value_t*)dt, jl_typeof(b));
    if (dt == jl_long_type) {
        // numerically, so e.g. `Val{-1}` prints before `Val{1}`
        ssize_t x = jl_unbox_long(a), y = jl_unbox_long(b);
        return x < y ? -1 : x > y;
    }
    if (dt == jl_symbol_type)
        return strcmp(jl_symbol_name((jl_sym_t*)a), jl_symbol_name((jl_sym_t*)b));
    // padding bytes are undefined, so only padding-free bits values compare by bytes
    if (dt->isbitstype && !dt->layout->flags.haspadding)
        return memcmp(a, b, jl_datatype_size(dt));
    return 0;
}

// a/b are jl_datatype_t* & not NULL
static int datatype_name_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(a))
        return jl_is_datatype(b) ? 1 : 0;
    if (!jl_is_datatype(b))
        return -1;
    int cmp = strcmp(str_(datatype_module_name(a)), str_(datatype_module_name(b)));
    if (cmp != 0)
        return cmp;
    cmp = strcmp(str_(jl_typename_str(a)), str_(jl_typename_str(b)));
    if (cmp != 0)
        return cmp;
    cmp = cmp_(jl_nparams(a), jl_nparams(b));
    if (cmp != 0)
        return cmp;
    // compare up to 3 type parameters
    for (int i = 0; i < 3 && i < jl_nparams(a); i++) {
        cmp = param_name_cmp(jl_tparam(a, i), jl_tparam(b, i));
        if (cmp != 0)
            return cmp;
    }
    return cmp;
}

// sort singletons first, then DataTypes, then UnionAlls,
// ties broken alphabetically including module name & type parameters
//
// `Type{T}` is sorted like a DataType, and typevars come last. This order decides how
// typevars are bound: `foo(Int)` with `foo(::Union{T, Type{<:T}}) where T` matches both
// components, and the first one, `Type{<:T}`, gives `T = Int`.
static int union_sort_cmp(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (a == NULL)
        return b == NULL ? 0 : 1;
    if (b == NULL)
        return -1;
    if (jl_is_datatype(a)) {
        if (jl_is_some_Type(b))
            return jl_is_datatype_singleton((jl_datatype_t*)a) || jl_isbits(a) ? -1 : type_name_cmp(a, b);
        if (!jl_is_datatype(b))
            return -1;
        if (jl_is_datatype_singleton((jl_datatype_t*)a)) {
            if (jl_is_datatype_singleton((jl_datatype_t*)b))
                return datatype_name_cmp(a, b);
            return -1;
        }
        else if (jl_is_datatype_singleton((jl_datatype_t*)b)) {
            return 1;
        }
        else if (jl_isbits(a)) {
            if (jl_isbits(b))
                return datatype_name_cmp(a, b);
            return -1;
        }
        else if (jl_isbits(b)) {
            return 1;
        }
        else {
            return datatype_name_cmp(a, b);
        }
    }
    else {
        if (jl_is_datatype(b))
            return jl_is_some_Type(a) ? -union_sort_cmp(b, a) : 1;
        if (jl_is_some_Type(a) != jl_is_some_Type(b))
            return jl_is_some_Type(a) ? -1 : 1;
        return type_name_cmp(jl_unwrap_unionall(a), jl_unwrap_unionall(b));
    }
}

// Whether a type parameter that is written as `t` is often another object, because `t` has
// more than one usual spelling, such as `Vector` and `Vector{S} where S`. The type caches
// compare parameters by `==`, so the parameter keeps the spelling that was used first.
// Normalization of parameters (see `normalize_unionalls`) and the cache itself leave only one
// spelling of the wrapper of a type, and of any closed `DataType` that is not a tuple type.
// Other objects are `==` to those too, but only if they are written with unusual bounds, such
// as `Ref{S} where Int<:S<:(Union{A,B} where {A<:Int,B<:Int})`, and they are not considered.
// Free typevars of `t` count as having one spelling.
JL_DLLEXPORT int jl_param_has_spellings(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (!jl_is_type(t) || t == jl_bottom_type || jl_is_typeegal(t))
        return 0;
    if (t == (jl_value_t*)jl_typeofbottom_type || t == (jl_value_t*)jl_anytype_type)
        return 1; // `Type{Union{}}` and `Type`
    if (jl_is_typeeq(t))
        return jl_typeeq_T(t) == jl_bottom_type || jl_param_has_spellings(jl_typeeq_T(t));
    if (jl_is_uniontype(t)) {
        int i, n = jl_count_union_components(t);
        for (i = 0; i < n; i++) {
            jl_value_t *c = jl_nth_union_component(t, i);
            // `Union{Tuple{A},Tuple{B}}` is `Tuple{Union{A,B}}`
            if (jl_is_tuple_type(c) || jl_param_has_spellings(c))
                return 1;
            // is the order the one in which the components were written?
            if (i > 0 && union_sort_cmp(jl_nth_union_component(t, i - 1), c) >= 0)
                return 1;
        }
        return 0;
    }
    jl_value_t *ut = jl_unwrap_unionall(t);
    if (jl_is_datatype(ut) && ((jl_datatype_t*)ut)->name->wrapper == t)
        return 0;
    if (!jl_is_tuple_type(t))
        return !jl_is_datatype(t);
    size_t i, n = jl_nparams(t);
    for (i = 0; i < n; i++) {
        jl_value_t *p = jl_tparam(t, i);
        // `Tuple{Vararg{T}}` is `Tuple{Vararg{T,N}} where N`
        if (jl_is_vararg(p) || jl_is_uniontype(p) || jl_param_has_spellings(p))
            return 1;
    }
    return 0;
}

// Can this component of a `Union` be replaced by several, by switching the
// UnionAll and the union in it?
static int is_flattenable_unionall(jl_value_t *e)
{
    return jl_is_unionall(e) && jl_is_uniontype(jl_unwrap_unionall(e)) &&
           jl_unionall_distributes((jl_unionall_t*)e);
}

static int count_union_components(jl_value_t **types, size_t n, int widen)
{
    size_t i, c = 0;
    for (i = 0; i < n; i++) {
        jl_value_t *e = types[i];
        while (jl_is_uniontype(e)) {
            jl_uniontype_t *u = (jl_uniontype_t*)e;
            c += count_union_components(&u->a, 1, widen);
            e = u->b;
        }
        if (widen && is_flattenable_unionall(e)) {
            jl_uniontype_t *u = (jl_uniontype_t*)jl_unwrap_unionall(e);
            c += count_union_components(&u->a, 2, widen);
        }
        else {
            c++;
        }
    }
    return c;
}

static void flatten_type_union(jl_value_t **types, size_t n, jl_value_t **out, size_t *idx, int widen) JL_CANSAFEPOINT
{
    size_t i;
    for (i = 0; i < n; i++) {
        jl_value_t *e = types[i];
        while (jl_is_uniontype(e)) {
            jl_uniontype_t *u = (jl_uniontype_t*)e;
            flatten_type_union(&u->a, 1, out, idx, widen);
            e = u->b;
        }
        if (widen && is_flattenable_unionall(e)) {
            // flatten this UnionAll into place by switching the union and unionall
            jl_uniontype_t *u = (jl_uniontype_t*)jl_unwrap_unionall(e);
            size_t old_idx = *idx;
            flatten_type_union(&u->a, 2, out, idx, widen);
            for (; old_idx < *idx; old_idx++)
                out[old_idx] = jl_rewrap_unionall(out[old_idx], e);
        }
        else {
            out[*idx] = e;
            (*idx)++;
        }
    }
}


static void isort_union(jl_value_t **a, size_t len) JL_NOTSAFEPOINT
{
    size_t i, j;
    for (i = 1; i < len; i++) {
        jl_value_t *x = a[i];
        for (j = i; j > 0; j--) {
            jl_value_t *y = a[j - 1];
            if (!(union_sort_cmp(x, y) < 0))
                break;
            a[j] = y;
        }
        a[j] = x;
    }
}

int simple_subtype(jl_value_t *a, jl_value_t *b, int hasfree, int isUnion)
{
    assert(hasfree == (jl_has_free_typevars(a) | (jl_has_free_typevars(b) << 1)));
    if (a == jl_bottom_type || b == (jl_value_t*)jl_any_type)
        return 1;
    if (jl_egal(a, b))
        return 1;
    if (hasfree == 0) {
        int mergeable = isUnion;
        if (!mergeable) // issue #24521: don't merge Type{T} where typeof(T) varies
            mergeable = !(jl_is_typeeq(a) && jl_is_typeeq(b) &&
             jl_typeof(jl_typeeq_T(a)) != jl_typeof(jl_typeeq_T(b)));
        return mergeable && jl_subtype(a, b);
    }
    if (jl_is_typevar(a)) {
        jl_value_t *na = ((jl_tvar_t*)a)->ub;
        hasfree &= (jl_has_free_typevars(na) | 2);
        return simple_subtype(na, b, hasfree, isUnion);
    }
    if (jl_is_typevar(b)) {
        jl_value_t *nb = ((jl_tvar_t*)b)->lb;
        // This branch is not valid if `b` obeys diagonal rule,
        // as it might normalize `Union` into a single `TypeVar`, e.g.
        // Tuple{Union{Int,T},T} where {T>:Int} != Tuple{T,T} where {T>:Int}
        if (is_leaf_bound(nb))
            return 0;
        hasfree &= ((jl_has_free_typevars(nb) << 1) | 1);
        return simple_subtype(a, nb, hasfree, isUnion);
    }
    if (b == (jl_value_t*)jl_typeofbottom_type) {
        // `Type{Union{}} == TypeofBottom` (the bottom object is unique). No
        // other `Type{T}` lies in a kind: its members include `UnionAll`
        // spellings of `T` (#33136).
        return jl_is_typeeq(a) && jl_typeeq_T(a) == jl_bottom_type;
    }
    return 0;
}

// Replace `Tuple{T, ..., Vararg{T, N}} where N` by `Tuple{T, ..., Vararg{T}}`, which is the same type,
// so that merge_vararg_unions does not depend on how it was written. This is only valid if it
// is not the only component: on its own, the `UnionAll` can be applied to a length.
static void unbind_vararg_lengths(jl_value_t **temp, size_t nt) JL_CANSAFEPOINT
{
    size_t i, j, count = 0;
    for (i = 0; i < nt; i++)
        count += temp[i] != NULL;
    if (count < 2)
        return;
    for (i = 0; i < nt; i++) {
        if (!(temp[i] && jl_is_unionall(temp[i]))) continue;
        jl_value_t *tt = jl_unwrap_unionall(temp[i]);
        if (!jl_is_tuple_type(tt)) continue;
        size_t nfields = jl_nparams(tt);
        if (nfields <= 1) continue; // merge_vararg_unions ignores these
        jl_value_t *va = jl_tparam(tt, nfields-1);
        if (jl_vararg_kind(va) != JL_VARARG_BOUND) continue;
        jl_tvar_t *v = (jl_tvar_t*)jl_unwrap_vararg_num(va);
        if (v->lb != jl_bottom_type || v->ub != (jl_value_t*)jl_any_type) continue;
        // the variable has to be bound here, and only be used as the length
        jl_value_t *u = temp[i];
        while (jl_is_unionall(u) && ((jl_unionall_t*)u)->var != v)
            u = ((jl_unionall_t*)u)->body;
        if (!jl_is_unionall(u)) continue;
        jl_value_t *t = jl_unwrap_vararg(va);
        if (jl_has_typevar(t, v)) continue;
        for (j = 0; j < nfields-1; j++)
            if (!jl_egal(jl_tparam(tt, j), t)) goto outer_loop;

        jl_value_t **params;
        JL_GC_PUSHARGS(params, nfields);
        for (j = 0; j < nfields-1; j++)
            params[j] = t;
        params[nfields-1] = (jl_value_t*)jl_wrap_vararg(t, NULL, 1, 0);
        params[0] = jl_apply_type((jl_value_t*)jl_tuple_type, params, nfields);
        temp[i] = jl_rewrap_unionall(params[0], temp[i]);
        JL_GC_POP();
        // simple_subtype does not see that the two are equal if `T` has free typevars
        for (j = 0; j < nt; j++) {
            if (j != i && temp[j] && jl_egal(temp[i], temp[j])) {
                temp[i] = NULL;
                break;
            }
        }
 outer_loop:
        continue;
    }
}

// Return `Tuple{t, ..., t}` with `n` times `t`, followed by the `Vararg` `va` if it isn't NULL,
// in the same `UnionAll`s as `u`.
static jl_value_t *make_uniform_tuple(jl_value_t *t, size_t n, jl_value_t *va, jl_value_t *u) JL_CANSAFEPOINT
{
    jl_value_t **params;
    JL_GC_PUSHARGS(params, n+1);
    for (size_t i = 0; i < n; i++)
        params[i] = t;
    params[n] = va;
    params[0] = jl_apply_tuple_type_v(params, va == NULL ? n : n+1);
    jl_value_t *tt = jl_rewrap_unionall(params[0], u);
    JL_GC_POP();
    return tt;
}

// If `a` is `Tuple{t, ..., t}` or `Tuple{t, ..., Vararg{t}}`, in the same `UnionAll`s as `u`,
// return how many `t` are in front of the `Vararg`, else -1. `Tuple{}` is of this form for every `t`.
static ssize_t uniform_tuple_length(jl_value_t *a, jl_value_t *t, jl_value_t *u) JL_CANSAFEPOINT
{
    jl_value_t *body = jl_unwrap_unionall(a);
    if (!jl_is_tuple_type(body))
        return -1;
    size_t nfields = jl_nparams(body), n = nfields;
    jl_vararg_kind_t kind = jl_va_tuple_kind((jl_datatype_t*)body);
    if (kind == JL_VARARG_INT) // not expanded to `Tuple{T, T}` if `T` has free typevars
        n += jl_vararg_length(jl_tparam(body, nfields-1)) - 1;
    else if (kind == JL_VARARG_UNBOUND)
        n--;
    else if (kind != JL_VARARG_NONE)
        return -1;
    if (nfields == 0)
        return 0;
    if (!jl_is_unionall(a) && !jl_is_unionall(u)) {
        for (size_t i = 0; i < nfields; i++) {
            jl_value_t *p = jl_tparam(body, i);
            if (!jl_egal(jl_is_vararg(p) ? jl_unwrap_vararg(p) : p, t))
                return -1;
        }
        return n;
    }
    // the variables of `a` and `u` are different, or only one of them has any
    if (n > nfields)
        return -1;
    jl_value_t *ub = jl_unwrap_unionall(u);
    jl_value_t *tt = make_uniform_tuple(t, n, kind == JL_VARARG_UNBOUND ? jl_tparam(ub, jl_nparams(ub)-1) : NULL, u);
    return jl_types_struct_equiv(a, tt) ? (ssize_t)n : -1;
}

// Whether the union of all components except `temp[i]` contains `Tuple{t, ..., t}`, with `n` times `t`.
static int union_contains_uniform_tuple(jl_value_t **temp, size_t nt, size_t i, jl_value_t *t, size_t n) JL_CANSAFEPOINT
{
    int has_free = jl_has_free_typevars(temp[i]);
    int found = 0;
    jl_value_t *rest = jl_bottom_type, *tt = NULL;
    JL_GC_PUSH2(&rest, &tt);
    for (size_t j = 0; j < nt && !found; j++) {
        jl_value_t *ttj = temp[j];
        if (j == i || ttj == NULL) continue;
        jl_value_t *body = jl_unwrap_unionall(ttj);
        if (!jl_is_tuple_type(body)) continue;
        // skip tuples that can't have this length
        size_t nfieldsj = jl_nparams(body);
        jl_vararg_kind_t kind = jl_va_tuple_kind((jl_datatype_t*)body);
        if (kind == JL_VARARG_INT)
            nfieldsj += jl_vararg_length(jl_tparam(body, nfieldsj-1)) - 1;
        if (kind == JL_VARARG_NONE || kind == JL_VARARG_INT ? nfieldsj != n : nfieldsj-1 > n) continue;
        // these are easy to see, also if there are free typevars
        found = uniform_tuple_length(ttj, t, temp[i]) >= 0 ||
            (n == 0 && kind == JL_VARARG_UNBOUND);
        if (!has_free && !jl_has_free_typevars(ttj))
            rest = rest == jl_bottom_type ? ttj : jl_new_struct(jl_uniontype_type, ttj, rest);
    }
    if (!found && rest != jl_bottom_type) {
        tt = make_uniform_tuple(t, n, NULL, temp[i]);
        found = jl_subtype(tt, rest);
    }
    JL_GC_POP();
    return found;
}

// Merge `Union{Tuple{}, Tuple{T}, Tuple{T, T, Vararg{T}}}` into `Tuple{Vararg{T}}`.
//
// Subtyping doesn't see that these are equal, so the result must not depend on the order in which
// the components were added. A shorter tuple can fit more than one `Vararg` tuple, and it may be
// contained in another component already, e.g. in a `Vararg` tuple that has been merged with it.
// So every `Tuple{T, ..., Vararg{T}}` starts at the least length for which the union has all
// longer `Tuple{T, ..., T}`, also if this makes some components overlap. Each of the components
// may also be in a `UnionAll` of its own.
static void merge_vararg_unions(jl_value_t **temp, size_t nt) JL_CANSAFEPOINT
{
    jl_value_t *u = NULL;
    JL_GC_PUSH1(&u);
    for (size_t i = 0; i < nt; i++) {
        // match types of form Tuple{T, ..., Vararg{T}}
        u = temp[i];
        if (u == NULL) continue;
        jl_value_t *tt = jl_unwrap_unionall(u);
        if (!(jl_is_tuple_type(tt) && jl_va_tuple_kind((jl_datatype_t*)tt) == JL_VARARG_UNBOUND)) continue;
        jl_value_t *va = jl_tparam(tt, jl_nparams(tt)-1);
        jl_value_t *t = jl_unwrap_vararg(va);
        ssize_t nfixed = uniform_tuple_length(tt, t, tt);
        ssize_t n = nfixed;
        while (n > 0 && union_contains_uniform_tuple(temp, nt, i, t, n-1))
            n--;
        if (n == nfixed) continue;
        temp[i] = make_uniform_tuple(t, n, va, u);

        // remove the components that are now redundant
        int has_free = jl_has_free_typevars(temp[i]);
        for (size_t j = 0; j < nt; j++) {
            if (j == i || temp[j] == NULL) continue;
            int has_free2 = jl_has_free_typevars(temp[j]) | (has_free << 1);
            if (uniform_tuple_length(temp[j], t, temp[i]) >= n || simple_subtype(temp[j], temp[i], has_free2, 1))
                temp[j] = NULL;
        }
    }
    JL_GC_POP();
}

JL_DLLEXPORT jl_value_t *jl_type_union(jl_value_t **ts, size_t n)
{
    if (n == 0)
        return (jl_value_t*)jl_bottom_type;
    size_t i;
    for (i = 0; i < n; i++) {
        jl_value_t *pi = ts[i];
        // reject the internal `Intersect` meet node (see #61917): it must not
        // be embedded into a user-visible `Union`.
        if (!(jl_is_type(pi) || jl_is_typevar(pi)))
            jl_type_error("Union", (jl_value_t*)jl_type_type, pi);
    }
    if (n == 1)
        return ts[0];

    size_t nt = count_union_components(ts, n, 1);
    jl_value_t **temp;
    JL_GC_PUSHARGS(temp, nt+1);
    size_t count = 0;
    flatten_type_union(ts, n, temp, &count, 1);
    assert(count == nt);
    size_t j;
    for (i = 0; i < nt; i++) {
        int has_free = temp[i] != NULL && jl_has_free_typevars(temp[i]);
        for (j = 0; j < nt; j++) {
            if (j != i && temp[i] && temp[j]) {
                int has_free2 = has_free | (jl_has_free_typevars(temp[j]) << 1);
                if (simple_subtype(temp[i], temp[j], has_free2, 1))
                    temp[i] = NULL;
            }
        }
    }
    unbind_vararg_lengths(temp, nt);
    merge_vararg_unions(temp, nt);
    isort_union(temp, nt);
    jl_value_t **ptu = &temp[nt];
    *ptu = jl_bottom_type;
    int k;
    for (k = (int)nt-1; k >= 0; --k) {
        if (temp[k] != NULL) {
            if (*ptu == jl_bottom_type)
                *ptu = temp[k];
            else
                *ptu = jl_new_struct(jl_uniontype_type, temp[k], *ptu);
        }
    }
    assert(*ptu != NULL);
    jl_value_t *tu = *ptu;
    JL_GC_POP();
    return tu;
}

static int simple_subtype2(jl_value_t *a, jl_value_t *b, int hasfree, int isUnion) JL_CANSAFEPOINT
{
    assert(hasfree == (jl_has_free_typevars(a) | (jl_has_free_typevars(b) << 1)));
    int subab = 0, subba = 0;
    if (jl_egal(a, b)) {
        subab = subba = 1;
    }
    else if (a == jl_bottom_type || b == (jl_value_t*)jl_any_type) {
        subab = 1;
    }
    else if (b == jl_bottom_type || a == (jl_value_t*)jl_any_type) {
        subba = 1;
    }
    else if (hasfree != 0) {
        subab = simple_subtype(a, b, hasfree, isUnion);
        subba = simple_subtype(b, a, ((hasfree & 2) >> 1) | ((hasfree & 1) << 1), isUnion);
    }
    else if (jl_is_typeeq(a) && jl_is_typeeq(b) &&
             jl_typeof(jl_typeeq_T(a)) != jl_typeof(jl_typeeq_T(b))) {
        // issue #24521: don't merge Type{T} where typeof(T) varies
    }
    else if (jl_typeof(a) == jl_typeof(b) && jl_types_struct_equiv(a, b)) {
        subab = subba = 1;
    }
    else {
        subab = jl_subtype(a, b);
        subba = jl_subtype(b, a);
    }
    return subab | (subba<<1);
}

jl_value_t *simple_union(jl_value_t *a, jl_value_t *b)
{
    size_t nta = count_union_components(&a, 1, 1);
    size_t ntb = count_union_components(&b, 1, 1);
    size_t nt = nta + ntb;
    jl_value_t **temp;
    JL_GC_PUSHARGS(temp, nt+1);
    size_t count = 0;
    flatten_type_union(&a, 1, temp, &count, 1);
    flatten_type_union(&b, 1, temp, &count, 1);
    assert(count == nt);
    size_t i, j;
    size_t ra = nta, rb = ntb;
    // first remove cross-redundancy and check if `a >: b` or `a <: b`.
    for (i = 0; i < nta; i++) {
        if (temp[i] == NULL) continue;
        int has_free = jl_has_free_typevars(temp[i]);
        for (j = nta; j < nt; j++) {
            if (temp[j] == NULL) continue;
            int has_free2 = has_free | (jl_has_free_typevars(temp[j]) << 1);
            int subs = simple_subtype2(temp[i], temp[j], has_free2, 0);
            int subab = subs & 1, subba = subs >> 1;
            if (subab) {
                temp[i] = NULL;
                if (!subba) ra = 0;
                count--;
                break;
            }
            else if (subba) {
                temp[j] = NULL;
                rb = 0;
                count--;
            }
        }
    }
    if (count == ra) {
        JL_GC_POP();
        return a;
    }
    if (count == rb) {
        JL_GC_POP();
        return b;
    }
    // then remove self-redundancy
    for (i = 0; i < nt; i++) {
        int has_free = temp[i] != NULL && jl_has_free_typevars(temp[i]);
        size_t jmin = i < nta ? 0 : nta;
        size_t jmax = i < nta ? nta : nt;
        for (j = jmin; j < jmax; j++) {
            if (j != i && temp[i] && temp[j]) {
                int has_free2 = has_free | (jl_has_free_typevars(temp[j]) << 1);
                if (simple_subtype(temp[i], temp[j], has_free2, 0))
                    temp[i] = NULL;
            }
        }
    }
    unbind_vararg_lengths(temp, nt);
    merge_vararg_unions(temp, nt);
    isort_union(temp, nt);
    temp[nt] = jl_bottom_type;
    size_t k;
    for (k = nt; k-- > 0; ) {
        if (temp[k] != NULL) {
            if (temp[nt] == jl_bottom_type)
                temp[nt] = temp[k];
            else
                temp[nt] = jl_new_struct(jl_uniontype_type, temp[k], temp[nt]);
        }
    }
    assert(temp[nt] != NULL);
    jl_value_t *tu = temp[nt];
    JL_GC_POP();
    return tu;
}

jl_value_t *simple_intersect(jl_value_t *a, jl_value_t *b, int overesi)
{
    // Unlike `Union`, we don't unwrap `UnionAll` here to avoid possible widening.
    size_t nta = count_union_components(&a, 1, 0);
    size_t ntb = count_union_components(&b, 1, 0);
    size_t nt = nta + ntb;
    jl_value_t **temp;
    JL_GC_PUSHARGS(temp, nt+1);
    size_t count = 0;
    flatten_type_union(&a, 1, temp, &count, 0);
    flatten_type_union(&b, 1, temp, &count, 0);
    assert(count == nt);
    size_t i, j;
    int8_t *stemp = (int8_t *)alloca(count);
    // first remove disjoint elements.
    memset(stemp, 0, count);
    for (i = 0; i < nta; i++) {
        int hasfree = jl_has_free_typevars(temp[i]);
        for (j = nta; j < nt; j++) {
            if (!stemp[i] || !stemp[j]) {
                int intersect = !hasfree && !jl_has_free_typevars(temp[j]);
                if (!(intersect ? jl_has_empty_intersection(temp[i], temp[j]) : obviously_disjoint(temp[i], temp[j], 0)))
                    stemp[i] = stemp[j] = 1;
            }
        }
    }
    for (i = 0; i < nt; i++) {
        temp[i] = stemp[i] ? temp[i] : NULL;
    }
    // then check subtyping.
    // stemp[k] == -1 : ∃i temp[k] >:ₛ temp[i]
    // stemp[k] == 1 : ∃i temp[k] == temp[i]
    // stemp[k] == 2 : ∃i temp[k] <:ₛ temp[i]
    memset(stemp, 0, count);
    int all_disjoint = 1, subs[2] = {1, 1}, rs[2] = {1, 1};
    for (i = 0; i < nta; i++) {
        if (temp[i] == NULL) continue;
        all_disjoint = 0;
        int has_free = jl_has_free_typevars(temp[i]);
        for (j = nta; j < nt; j++) {
            if (temp[j] == NULL) continue;
            int has_free2 = has_free | (jl_has_free_typevars(temp[j]) << 1);
            int subs = simple_subtype2(temp[i], temp[j], has_free2, 0);
            int subab = subs & 1, subba = subs >> 1;
            if (subba && !subab) {
                stemp[i] = -1;
                if (stemp[j] >= 0) stemp[j] = 2;
            }
            else if (subab && !subba) {
                stemp[j] = -1;
                if (stemp[i] >= 0) stemp[i] = 2;
            }
            else if (subs) {
                if (stemp[i] == 0) stemp[i] = 1;
                if (stemp[j] == 0) stemp[j] = 1;
            }
        }
    }
    if (!all_disjoint) {
        for (i = 0; i < nt; i++) {
            subs[i >= nta] &= (temp[i] == NULL || stemp[i] > 0);
            rs[i >= nta] &= (temp[i] != NULL && stemp[i] > 0);
        }
        // return a(b) if a(b) <: b(a)
        if (rs[0]) {
            JL_GC_POP();
            return a;
        }
        if (rs[1]) {
            JL_GC_POP();
            return b;
        }
    }
    // return `Union{}` for `merge_env` if we can't prove `<:` or `>:`
    if (all_disjoint || (!overesi && !subs[0] && !subs[1])) {
        JL_GC_POP();
        return jl_bottom_type;
    }
    if (!subs[0] && !subs[1] && overesi == 1) {
        // Neither operand subsumes the other and they are not disjoint, so the
        // meet is not expressible as a single existing type. With `overesi==1`
        // (exact-meet mode, used on the subtype path) keep it as an internal
        // `Intersect{a, b}` node rather than over-approximating to one side,
        // which would silently drop the other. `overesi==2` falls through to
        // the legacy over-approximation below (used to widen an `Intersect`
        // before it could escape into a static parameter). See #61917.
        JL_GC_POP();
        return jl_new_struct(jl_intersect_type, a, b);
    }
    nt = subs[0] ? nta : subs[1] ? nt  : nt;
    i  = subs[0] ? 0   : subs[1] ? nta : 0;
    count = nt - i;
    if (!subs[0] && !subs[1]) {
        // over-approximate (`overesi==2`): keep only `a` components with strict
        // `<:` and all of `b`, then union them.
        for (j = 0; j < nt; j++)
            if (stemp[j] < (j < nta ? 2 : 0))
                temp[j] = NULL;
    }
    isort_union(&temp[i], count);
    temp[nt] = jl_bottom_type;
    size_t k;
    for (k = nt; k-- > i; ) {
        if (temp[k] != NULL) {
            if (temp[nt] == jl_bottom_type)
                temp[nt] = temp[k];
            else
                temp[nt] = jl_new_struct(jl_uniontype_type, temp[k], temp[nt]);
        }
    }
    assert(temp[nt] != NULL);
    jl_value_t *tu = temp[nt];
    JL_GC_POP();
    return tu;
}

// unionall types -------------------------------------------------------------

JL_DLLEXPORT jl_value_t *jl_new_unionall(jl_tvar_t *var, jl_value_t *body)
{
    jl_task_t *ct = jl_current_task;
    jl_unionall_t *u = (jl_unionall_t*)jl_gc_alloc(ct->ptls, sizeof(jl_unionall_t), jl_unionall_type);
    jl_set_typetagof(u, jl_unionall_tag, 0);
    u->var = var;
    u->body = body;
    jl_atomic_store_relaxed(&u->flags, 0);
    return (jl_value_t*)u;
}

// does `v` occur inside a `TypeEgal` parameter of `t`?
static int typevar_in_typeegal_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *v) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)v)
        return (pos & JL_WALK_TYPEEGAL) != 0;
    if (jl_is_unionall(t) && ((jl_unionall_t*)t)->var == (jl_tvar_t*)v)
        return -1; // shadowed
    if (jl_is_datatype(t) && !((jl_datatype_t*)t)->hasfreetypevars)
        return -1;
    return 0;
}

JL_TYPE_WALKER(typevar_in_typeegal, typevar_in_typeegal_visit)

JL_DLLEXPORT jl_value_t *jl_type_unionall(jl_tvar_t *v, jl_value_t *body)
{
    if (jl_is_vararg(body)) {
        if (jl_options.depwarn) {
            if (jl_options.depwarn == JL_OPTIONS_DEPWARN_ERROR)
                jl_error("Wrapping `Vararg` directly in UnionAll is deprecated (wrap the tuple instead).\nYou may need to write `f(x::Vararg{T})` rather than `f(x::Vararg{<:T})` or `f(x::Vararg{T}) where T` instead of `f(x::Vararg{T} where T)`.");
            jl_printf(JL_STDERR, "WARNING: Wrapping `Vararg` directly in UnionAll is deprecated (wrap the tuple instead).\nYou may need to write `f(x::Vararg{T})` rather than `f(x::Vararg{<:T})` or `f(x::Vararg{T}) where T` instead of `f(x::Vararg{T} where T)`.\nTo make this warning an error, and hence obtain a stack trace, use `julia --depwarn=error`.\n");
        }
        jl_vararg_t *vm = (jl_vararg_t*)body;
        int T_has_tv = vm->T && jl_has_typevar(vm->T, v);
        int N_has_tv = vm->N && jl_has_typevar(vm->N, v);
        if (!T_has_tv && !N_has_tv) {
            return body;
        }
        if (T_has_tv && N_has_tv) {
            jl_error("Wrapping `Vararg` directly in UnionAll is disallowed if the typevar occurs in both `T` and `N`");
        }
        if (T_has_tv) {
            jl_value_t *wrapped = jl_type_unionall(v, vm->T);
            JL_GC_PUSH1(&wrapped);
            wrapped = (jl_value_t*)jl_wrap_vararg(wrapped, vm->N, 1, 0);
            JL_GC_POP();
            return wrapped;
        }
        else {
            assert(N_has_tv);
            assert(vm->N == (jl_value_t*)v);
            return (jl_value_t*)jl_wrap_vararg(vm->T, NULL, 1, 0);
        }
    }
    if (!jl_is_type(body) && !jl_is_typevar(body) && !jl_is_typeapp(body))
        jl_type_error("UnionAll", (jl_value_t*)jl_type_type, body);
    // `TypeEgal{T}` is an egality key: its parameter is a value compared by
    // `===`, never a pattern, so a binder may not reach into it
    if (typevar_in_typeegal(body, 0, NULL, v))
        jl_errorf("UnionAll: type variable `%s` occurs inside a `TypeEgal` parameter, which cannot bind a variable",
                  jl_symbol_name(v->name));
    // normalize `T where T<:S` => S
    if (body == (jl_value_t*)v)
        return v->ub;
    // where var doesn't occur in body just return body
    if (jl_is_typeeq(body) && v->ub != (jl_value_t*)jl_any_type) {
        if (!jl_has_typevar(body, v))
            return body;
    }
    else if (!jl_has_typevar(body, v))
        return body;
    //if (v->lb == v->ub)  // TODO maybe
    //    return jl_substitute_var(body, v, v->ub);
    return jl_new_unionall(v, body);
}

// --- type instantiation and cache ---

static int typekey_eq(jl_datatype_t *tt, jl_value_t **key, size_t n) JL_CANSAFEPOINT
{
    size_t j;
    // TODO: This shouldn't be necessary
    JL_GC_PROMISE_ROOTED(tt);
    size_t tnp = jl_nparams(tt);
    if (n != tnp)
        return 0;
    for (j = 0; j < n; j++) {
        jl_value_t *kj = key[j];
        jl_value_t *tj = jl_svecref(tt->parameters, j);
        if (tj != kj) {
            if (tt->name == jl_tuple_typename) {
                // require exact same Type{T} in covariant context. see e.g. issue #22842
                // this should work because `Tuple{Type}`s don't need unique pointers, and aren't the
                // direct tags of values (concrete) so we don't rely on pointer equality.
                if (jl_is_some_Type(tj) || jl_is_some_Type(kj))
                    return 0;
            }
            if (jl_type_equality_is_identity(tj, kj))
                return 0;
            if (!jl_types_equal(tj, kj))
                return 0;
        }
    }
    return 1;
}

// These `value` functions return the same values as the primary functions,
// but operate on the typeof/Typeof each object in an array
static int typekeyvalue_eq(jl_datatype_t *tt, jl_value_t *key1, jl_value_t **key, size_t n, int leaf) JL_CANSAFEPOINT
{
    size_t j;
    // TODO: This shouldn't be necessary
    JL_GC_PROMISE_ROOTED(tt);
    size_t tnp = jl_nparams(tt);
    if (n != tnp)
        return 0;
    for (j = 0; j < n; j++) {
        jl_value_t *kj = j == 0 ? key1 : key[j - 1];
        jl_value_t *tj = jl_svecref(tt->parameters, j);
        if (leaf && jl_is_typeeq(tj)) {
            // a `Type{T}` key can only belong to a by-type constructed tuple,
            // which must not capture (`==`-equal but non-egal) argument values
            // (#61323); `jl_inst_arg_tuple_type` always keys type values by egality
            return 0;
        }
        else if (leaf && jl_is_typeegal(tj)) {
            // `TypeEgal{T}` matches the argument value by egality (`===`)
            jl_value_t *tp0 = jl_typeegal_T(tj);
            if (!(kj == tp0 || jl_egal(tp0, kj)))
                return 0;
        }
        else if (jl_typeof(kj) != tj) {
            return 0;
        }
        else if (leaf && jl_is_kind(tj)) {
            // type-valued arguments are keyed through the wrappers above, except
            // `Union{}` (the unique instance of `typeof(Union{})`)
            if (tj != (jl_value_t*)jl_typeofbottom_type)
                return 0;
        }
    }
    return 1;
}

static unsigned typekey_hash(jl_typename_t *tn, jl_value_t **key, size_t n, int nofail) JL_NOTSAFEPOINT;
static unsigned typekeyvalue_hash(jl_typename_t *tn, jl_value_t *key1, jl_value_t **key, size_t n, int leaf) JL_NOTSAFEPOINT;
static jl_value_t *extract_wrapper(jl_value_t *t JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED;

/* returns val if key is in hash, otherwise NULL */
// A comparison may compute a lazy supertype, which can insert into this cache: an
// insert lands later in this probe, but a rehash (which always grows the table)
// moves every entry, so reload the cache every step and restart the probe on one.
static jl_datatype_t *lookup_type_set(jl_typename_t *tn, jl_value_t **key, size_t n, uint_t hv) JL_CANSAFEPOINT
{
    while (1) {
        jl_svec_t *cache = jl_atomic_load_relaxed(&tn->cache);
        size_t sz = jl_svec_len(cache);
        if (sz == 0)
            return NULL;
        size_t maxprobe = max_probe(sz);
        size_t index = h2index(hv, sz);
        size_t orig = index;
        size_t iter = 0;
        do {
            jl_datatype_t *val = jl_atomic_load_relaxed(&((_Atomic(jl_datatype_t*)*)jl_svec_data(cache))[index]);
            if ((jl_value_t*)val == jl_nothing)
                return NULL;
            if (val->hash == hv && typekey_eq(val, key, n))
                return val;
            cache = jl_atomic_load_relaxed(&tn->cache);
            if (jl_svec_len(cache) != sz)
                break; // rehashed: restart the probe in the new table
            index = (index + 1) & (sz - 1);
            iter++;
        } while (iter <= maxprobe && index != orig);
        if (jl_svec_len(cache) == sz)
            return NULL;
    }
}

/* returns val if key is in hash, otherwise NULL */
static jl_datatype_t *lookup_type_setvalue(jl_typename_t *tn, jl_value_t *key1, jl_value_t **key, size_t n, uint_t hv, int leaf) JL_CANSAFEPOINT
{
    while (1) {
        jl_svec_t *cache = jl_atomic_load_relaxed(&tn->cache);
        size_t sz = jl_svec_len(cache);
        if (sz == 0)
            return NULL;
        size_t maxprobe = max_probe(sz);
        size_t index = h2index(hv, sz);
        size_t orig = index;
        size_t iter = 0;
        do {
            jl_datatype_t *val = jl_atomic_load_relaxed(&((_Atomic(jl_datatype_t*)*)jl_svec_data(cache))[index]);
            if ((jl_value_t*)val == jl_nothing)
                return NULL;
            if (val->hash == hv && typekeyvalue_eq(val, key1, key, n, leaf))
                return val;
            cache = jl_atomic_load_relaxed(&tn->cache);
            if (jl_svec_len(cache) != sz)
                break; // rehashed: restart the probe in the new table
            index = (index + 1) & (sz - 1);
            iter++;
        } while (iter <= maxprobe && index != orig);
        if (jl_svec_len(cache) == sz)
            return NULL;
    }
}

// look up a type in a cache by linear search.
// if found, returns the index of the found item. if not found, returns
// ~n, where n is the index where the type should be inserted.
// A comparison may compute a lazy supertype, which can append to (or regrow) this
// cache, so reload it every step: entries are only appended, and keep their index.
static ssize_t lookup_type_idx_linear(jl_typename_t *tn, jl_value_t **key, size_t n) JL_CANSAFEPOINT
{
    if (n == 0)
        return -1;
    for (size_t i = 0; ; i++) {
        jl_svec_t *cache = jl_atomic_load_relaxed(&tn->linearcache);
        if (i >= jl_svec_len(cache))
            return ~(ssize_t)i;
        jl_datatype_t *tt = jl_atomic_load_relaxed(&((_Atomic(jl_datatype_t*)*)jl_svec_data(cache))[i]);
        if ((jl_value_t*)tt == jl_nothing)
            return ~(ssize_t)i;
        if (typekey_eq(tt, key, n))
            return i;
    }
}

static ssize_t lookup_type_idx_linearvalue(jl_typename_t *tn, jl_value_t *key1, jl_value_t **key, size_t n) JL_CANSAFEPOINT
{
    if (n == 0)
        return -1;
    for (size_t i = 0; ; i++) {
        jl_svec_t *cache = jl_atomic_load_relaxed(&tn->linearcache);
        if (i >= jl_svec_len(cache))
            return ~(ssize_t)i;
        jl_datatype_t *tt = jl_atomic_load_relaxed(&((_Atomic(jl_datatype_t*)*)jl_svec_data(cache))[i]);
        if ((jl_value_t*)tt == jl_nothing)
            return ~(ssize_t)i;
        if (typekeyvalue_eq(tt, key1, key, n, 1))
            return i;
    }
}

static jl_value_t *lookup_type(jl_typename_t *tn JL_PROPAGATES_ROOT, jl_value_t **key, size_t n) JL_CANSAFEPOINT
{
    JL_TIMING(TYPE_CACHE_LOOKUP, TYPE_CACHE_LOOKUP);
    unsigned hv = typekey_hash(tn, key, n, 0);
    if (hv) {
        return (jl_value_t*)lookup_type_set(tn, key, n, hv);
    }
    else {
        ssize_t idx = lookup_type_idx_linear(tn, key, n);
        return (idx < 0) ? NULL : jl_svecref(jl_atomic_load_relaxed(&tn->linearcache), idx);
    }
}

static jl_value_t *lookup_typevalue(jl_typename_t *tn, jl_value_t *key1, jl_value_t **key, size_t n, int leaf) JL_CANSAFEPOINT
{
    JL_TIMING(TYPE_CACHE_LOOKUP, TYPE_CACHE_LOOKUP);
    unsigned hv = typekeyvalue_hash(tn, key1, key, n, leaf);
    if (hv) {
        return (jl_value_t*)lookup_type_setvalue(tn, key1, key, n, hv, leaf);
    }
    else {
        assert(leaf);
        ssize_t idx = lookup_type_idx_linearvalue(tn, key1, key, n);
        return (idx < 0) ? NULL : jl_svecref(jl_atomic_load_relaxed(&tn->linearcache), idx);
    }
}

// returns 1 + the probe distance, or 0 if full
static size_t cache_insert_type_set_(jl_svec_t *a, jl_datatype_t *val, uint_t hv, int atomic)
{
    _Atomic(jl_value_t*) *tab = (_Atomic(jl_value_t*)*)jl_svec_data(a);
    size_t sz = jl_svec_len(a);
    if (sz <= 1)
        return 0;
    size_t orig, index, iter;
    iter = 0;
    index = h2index(hv, sz);
    orig = index;
    size_t maxprobe = max_probe(sz);
    do {
        jl_value_t *tab_i = jl_atomic_load_relaxed(&tab[index]);
        if (tab_i == jl_nothing) {
            jl_gc_wb(a, (void*)&tab[index], (jl_value_t*)val);
            if (atomic)
                jl_atomic_store_release(&tab[index], (jl_value_t*)val);
            else
                jl_atomic_store_relaxed(&tab[index], (jl_value_t*)val);
            return iter + 1;
        }
        index = (index + 1) & (sz - 1);
        iter++;
    } while (iter <= maxprobe && index != orig);

    return 0;
}

static void cache_insert_type_set(jl_datatype_t *val, uint_t hv) JL_CANSAFEPOINT
{
    jl_svec_t *a = jl_atomic_load_relaxed(&val->name->cache);
    while (1) {
        JL_GC_PROMISE_ROOTED(a);
        size_t probe = cache_insert_type_set_(a, val, hv, 1);
        size_t sz = jl_svec_len(a);
        if (probe) {
            if (probe - 1 <= jl_table_long_probe(sz))
                return;
            jl_value_t **tab = jl_svec_data(a);
            size_t step = jl_table_sample_stride(sz), n = 0;
            for (size_t i = 0; i < sz; i += step)
                n += tab[i] != jl_nothing;
            if (2 * n * step <= sz)
                return;
            a = cache_rehash_set(a, sz << 1);
            jl_gc_write_atomic(val->name, val->name->cache, jl_svec_t, a, release);
            return;
        }

        /* table full */
        /* rehash to grow and retry the insert */
        /* it's important to grow the table really fast; otherwise we waste */
        /* lots of time rehashing all the keys over and over. */
        size_t newsz;
        if (sz < HT_N_INLINE)
            newsz = HT_N_INLINE;
        else if (sz >= (1 << 19) || (sz <= (1 << 8)))
            newsz = sz << 1;
        else
            newsz = sz << 2;
        a = cache_rehash_set(a, newsz);
        jl_gc_write_atomic(val->name, val->name->cache, jl_svec_t, a, release);
    }
}

jl_svec_t *cache_rehash_set(jl_svec_t *a, size_t newsz)
{
    newsz = newsz ? next_power_of_two(newsz) : 0;
    jl_value_t **ol = jl_svec_data(a);
    size_t sz = jl_svec_len(a);
    while (1) {
        size_t i;
        jl_svec_t *newa = jl_svec_fill(newsz, jl_nothing);
        JL_GC_PUSH1(&newa);
        for (i = 0; i < sz; i += 1) {
            jl_value_t *val = ol[i];
            if (val != jl_nothing) {
                uint_t hv = ((jl_datatype_t*)val)->hash;
                if (!cache_insert_type_set_(newa, (jl_datatype_t*)val, hv, 0)) {
                    break;
                }
            }
        }
        JL_GC_POP();
        if (i == sz)
            return newa;
        newsz <<= 1;
    }
}

static void cache_insert_type_linear(jl_datatype_t *type, ssize_t insert_at) JL_CANSAFEPOINT
{
    jl_svec_t *cache = jl_atomic_load_relaxed(&type->name->linearcache);
    assert(jl_is_svec(cache));
    size_t n = jl_svec_len(cache);
    if (n == 0 || jl_svecref(cache, n - 1) != jl_nothing) {
        jl_svec_t *nc = jl_svec_fill(n < 4 ? 4 : n * 2, jl_nothing);
        memcpy(jl_svec_data(nc), jl_svec_data(cache), sizeof(void*) * n);
        jl_gc_write_atomic(type->name, type->name->linearcache, jl_svec_t, nc, release);
        cache = nc;
    }
    assert(jl_svecref(cache, insert_at) == jl_nothing);
    jl_svecset(cache, insert_at, (jl_value_t*)type); // todo: make this an atomic-store
}

#ifndef NDEBUG
static int is_cacheable(jl_datatype_t *type)
{
    // ensure cache only contains types whose behavior will not depend on the
    // identities of contained TypeVars
    return !jl_has_free_typevars((jl_value_t*)type);
}
#endif


void jl_cache_type_(jl_datatype_t *type)
{
    JL_TIMING(TYPE_CACHE_INSERT, TYPE_CACHE_INSERT);
    assert(is_cacheable(type));
    jl_value_t **key = jl_svec_data(type->parameters);
    int n = jl_svec_len(type->parameters);
    unsigned hv = typekey_hash(type->name, key, n, 0);
    if (hv) {
        assert(hv == type->hash);
        // Type cache keys must be unique.
        assert(jl_lookup_cache_type_(type) == NULL);
        cache_insert_type_set(type, hv);
    }
    else {
        ssize_t idx = lookup_type_idx_linear(type->name, key, n);
        assert(idx < 0);
        cache_insert_type_linear(type, ~idx);
    }
}

// Insert a type whose key no cached type has, without comparing it to the
// cached ones: a comparison may compute a lazy supertype, and so instantiate
// (and cache) types
void jl_cache_new_type_(jl_datatype_t *type)
{
    JL_TIMING(TYPE_CACHE_INSERT, TYPE_CACHE_INSERT);
    assert(is_cacheable(type));
    jl_value_t **key = jl_svec_data(type->parameters);
    int n = jl_svec_len(type->parameters);
    unsigned hv = typekey_hash(type->name, key, n, 0);
    if (hv) {
        assert(hv == type->hash);
        cache_insert_type_set(type, hv);
    }
    else {
        jl_svec_t *cache = jl_atomic_load_relaxed(&type->name->linearcache);
        size_t i, l = jl_svec_len(cache);
        for (i = 0; i < l; i++)
            if (jl_svecref(cache, i) == jl_nothing)
                break;
        cache_insert_type_linear(type, i);
    }
}

jl_datatype_t *jl_lookup_cache_type_(jl_datatype_t *type)
{
    assert(is_cacheable(type));
    jl_value_t **key = jl_svec_data(type->parameters);
    int n = jl_svec_len(type->parameters);
    return (jl_datatype_t*)lookup_type(type->name, key, n);
}

// compute whether kj might actually be a subtype of something in the cache
// (which otherwise would normally be comparable with pointer-egal)
static int maybe_subtype_of_cache(jl_value_t *kj, int covariant) JL_NOTSAFEPOINT
{
    jl_value_t *uw = jl_is_unionall(kj) ? jl_unwrap_unionall(kj) : kj;
    if (jl_is_datatype(uw)) {
        jl_datatype_t *dt = (jl_datatype_t*)uw;
        return dt->maybe_subtype_of_cache;
    }
    else if (jl_is_uniontype(uw)) {
        int ca = maybe_subtype_of_cache(((jl_uniontype_t*)uw)->a, covariant);
        int cb = maybe_subtype_of_cache(((jl_uniontype_t*)uw)->b, covariant);
        return ca && cb;
    }
    else if (uw == jl_bottom_type) {
        return 1;
    }
    else if (jl_is_typevar(uw) && !covariant) { // assume Tuple's bounds are always degenerate
        // TODO: improve this bound if we can prove that typeintersect(lb,ub) is a leaftype
        jl_tvar_t *tv = (jl_tvar_t*)uw;
        return tv->lb == tv->ub ||
               tv->lb != jl_bottom_type;
    }
    return 1;
}

// compute whether kj might have a supertype which is actually concrete
static int has_concrete_supertype(jl_value_t *kj) JL_NOTSAFEPOINT
{
    jl_value_t *uw = jl_is_unionall(kj) ? jl_unwrap_unionall(kj) : kj;
    if (jl_is_datatype(uw)) {
        jl_datatype_t *dt = (jl_datatype_t*)uw;
        if (dt->name->abstract)
            return 0;
        if (!dt->maybe_subtype_of_cache)
            return 0;
        if (dt->name == jl_tuple_typename) {
            // check tuple parameters recursively for has_concrete_supertype
            size_t i, n = jl_nparams(dt);
            for (i = 0; i < n; i++) {
                jl_value_t *p = jl_tparam(dt, i);
                if (jl_is_vararg(p))
                    p = jl_unwrap_vararg(p);
                if (!has_concrete_supertype(p))
                    return 0;
            }
        }
        return 1;
    }
    else if (jl_is_uniontype(uw)) {
        int ca = has_concrete_supertype(((jl_uniontype_t*)uw)->a);
        int cb = has_concrete_supertype(((jl_uniontype_t*)uw)->b);
        return ca && cb;
    }
    else if (jl_is_some_Type(uw)) {
        return 1;
    }
    else if (uw == jl_bottom_type) {
        return 1;
    }
    else if (jl_is_typevar(uw)) {
        jl_tvar_t *tv = (jl_tvar_t*)uw;
        return has_concrete_supertype(tv->ub);
    }
    return 0;
}

int jl_type_equality_is_identity(jl_value_t *t1, jl_value_t *t2) JL_NOTSAFEPOINT
{
    int c1 = jl_is_concrete_type(t1);
    int c2 = jl_is_concrete_type(t2);
    if (c1 && c2) {
        if (((jl_datatype_t*)t1)->name != jl_tuple_typename)
            return 1;
        if (((jl_datatype_t*)t2)->name != jl_tuple_typename)
            return 1;
        if (((jl_datatype_t*)t1)->has_concrete_subtype && ((jl_datatype_t*)t2)->has_concrete_subtype)
            return 1;
        // e.g. Tuple{Union{}} and Tuple{Int} are both concrete!
    }
    if (c1 && !has_concrete_supertype(t2))
        return 1;
    if (c2 && !has_concrete_supertype(t1))
        return 1;
    return 0;
}

// type instantiation

static int within_typevar(jl_value_t *t, jl_value_t *vlb, jl_value_t *vub) JL_CANSAFEPOINT
{
    jl_value_t *lb = t, *ub = t;
    if (jl_is_typevar(t) || jl_has_free_typevars(t)) {
        // TODO: automatically restrict typevars in method definitions based on
        // types they are used in.
        return 1;
        //lb = ((jl_tvar_t*)t)->lb;
        //ub = ((jl_tvar_t*)t)->ub;
    }
    else if (!jl_is_type(t)) {
        return vlb == jl_bottom_type && vub == (jl_value_t*)jl_any_type;
    }
    return ((jl_has_free_typevars(vlb) || jl_subtype(vlb, lb)) &&
            (jl_has_free_typevars(vub) || jl_subtype(ub, vub)));
}

struct _jl_typestack_t;
typedef struct _jl_typestack_t jl_typestack_t;

static jl_value_t *inst_datatype_inner(jl_datatype_t *dt, jl_svec_t *p, jl_value_t **iparams, size_t ntp,
                                       jl_typestack_t *stack, int check, int nothrow) JL_CANSAFEPOINT;
static jl_value_t *inst_type_w_(jl_value_t *t, jl_typeenv_t *env, jl_typestack_t *stack, int check, int nothrow) JL_CANSAFEPOINT;
static jl_value_t *jl_apply_tuple_type_v_(jl_value_t **p, size_t np, jl_svec_t *params, int check) JL_CANSAFEPOINT;
static jl_svec_t *compute_fieldtypes_(jl_datatype_t *st, void *stack, int cacheable) JL_CANSAFEPOINT;
static jl_svec_t *inst_fieldtypes(jl_datatype_t *st, jl_typestack_t *stack, int cacheable, int *failed) JL_CANSAFEPOINT;

// Substitute `params[i]`, ..., `params[n-1]` for the variables of the outermost UnionAlls of `tc`,
// with the values of the variables around `tc` in `env`. Throw if a parameter is not within the
// bounds of its variable, as far as that is known without the values of free type variables.
// All are substituted at once, since substituting only one can drop a later UnionAll: 0 for `N` in
// `NTuple{N,T} where {N,T}` gives `Tuple{}`. The next parameters would then no longer belong to
// the next UnionAlls.
static jl_value_t *apply_unionall_(jl_value_t *tc, jl_value_t **params, size_t n, size_t i,
                                   jl_typeenv_t *env) JL_CANSAFEPOINT
{
    if (i == n)
        return inst_type_w_(tc, env, NULL, 1, 0);
    if (!jl_is_unionall(tc)) {
        char *typ = "";
        if (jl_is_datatype(tc))
            typ = jl_symbol_name_(((jl_datatype_t*)tc)->name->name);
        jl_errorf("too many parameters for type `%s`: expected %zu, got %zu", typ, i, n);
    }
    jl_unionall_t *ua = (jl_unionall_t*)tc;
    jl_value_t *pi = params[i];
    jl_tvar_t *var = ua->var;
    jl_value_t *lb = var->lb, *ub = var->ub;
    JL_GC_PUSH3(&var, &lb, &ub);
    if (env != NULL) {
        lb = inst_type_w_(lb, env, NULL, 1, 0);
        ub = inst_type_w_(ub, env, NULL, 1, 0);
        if (lb != var->lb || ub != var->ub)
            var = jl_new_typevar(var->name, lb, ub);
    }
    if (!jl_has_free_typevars(lb) && !jl_has_free_typevars(ub) && !within_typevar(pi, lb, ub)) {
        jl_datatype_t *inner = (jl_datatype_t*)jl_unwrap_unionall(tc);
        jl_type_error_rt(jl_is_datatype(inner) ? jl_symbol_name(inner->name->name) : "Type",
                         jl_symbol_name(var->name), (jl_value_t*)var, pi);
    }
    JL_GC_POP();
    jl_typeenv_t e = { ua->var, pi, env };
    return apply_unionall_(ua->body, params, n, i + 1, &e);
}

static jl_value_t *apply_type_(jl_value_t *tc, jl_value_t **params, size_t n) JL_CANSAFEPOINT
{
    if (tc == (jl_value_t*)jl_anytuple_type)
        return jl_apply_tuple_type_v_(params, n, NULL, 1);
    if (tc == (jl_value_t*)jl_uniontype_type)
        return (jl_value_t*)jl_type_union(params, n);
    if (tc == (jl_value_t*)jl_typeeq_type) {
        if (n == 0)
            return (jl_value_t*)jl_type_type;
        if (n != 1)
            jl_errorf("too many parameters for type `TypeEq`: expected 1, got %zu", n);
        if (!jl_valid_type_param(params[0]))
            jl_type_error_rt("TypeEq", "parameter", (jl_value_t*)jl_type_type, params[0]);
        return (jl_value_t*)jl_wrap_Type(params[0]);
    }
    if (tc == (jl_value_t*)jl_typeegal_type) {
        if (n != 1)
            jl_errorf("wrong number of parameters for type `TypeEgal`: expected 1, got %zu", n);
        return jl_wrap_TypeEgal(params[0]); // checks that the parameter is a type
    }
    if (n > 1) {
        // detect common case of applying a wrapper, where we know that all parameters will
        // end up as direct parameters of a certain datatype, which can be optimized.
        jl_value_t *u = jl_unwrap_unionall(tc);
        if (jl_is_datatype(u) && n == jl_nparams((jl_datatype_t*)u) &&
            ((jl_datatype_t*)u)->name->wrapper == tc) {
            return inst_datatype_inner((jl_datatype_t*)u, NULL, params, n, NULL, 1, 0);
        }
    }
    if (n == 0)
        return tc;
    return apply_unionall_(tc, params, n, 0, NULL);
}

jl_value_t *jl_apply_type(jl_value_t *tc, jl_value_t **params, size_t n)
{
    return apply_type_(tc, params, n);
}

JL_DLLEXPORT jl_value_t *jl_apply_type1(jl_value_t *tc, jl_value_t *p1)
{
    return jl_apply_type(tc, &p1, 1);
}

JL_DLLEXPORT jl_value_t *jl_apply_type2(jl_value_t *tc, jl_value_t *p1, jl_value_t *p2)
{
    jl_value_t *args[2];
    args[0] = p1;
    args[1] = p2;
    return jl_apply_type(tc, args, 2);
}

JL_DLLEXPORT jl_value_t *jl_apply_type3(jl_value_t *tc, jl_value_t *p1, jl_value_t *p2, jl_value_t *p3)
{
    jl_value_t *args[3];
    args[0] = p1;
    args[1] = p2;
    args[2] = p3;
    return jl_apply_type(tc, args, 3);
}

jl_datatype_t *jl_apply_modify_type(jl_value_t *dt)
{
    jl_datatype_t *rettyp = (jl_datatype_t*)jl_apply_type2(jl_pair_type, dt, dt);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    return rettyp;
}

jl_datatype_t *jl_apply_cmpswap_type(jl_value_t *ty)
{
    jl_value_t *params[2];
    jl_value_t *names = jl_atomic_load_relaxed(&cmpswap_names);
    if (names == NULL) {
        params[0] = (jl_value_t*)jl_symbol("old");
        params[1] = (jl_value_t*)jl_symbol("success");
        jl_value_t *lnames = jl_f_tuple(NULL, params, 2);
        if (jl_atomic_cmpswap(&cmpswap_names, &names, lnames))
            names = jl_atomic_load_relaxed(&cmpswap_names); // == lnames
    }
    params[0] = ty;
    params[1] = (jl_value_t*)jl_bool_type;
    jl_value_t *tuptyp = jl_apply_tuple_type_v(params, 2);
    JL_GC_PUSH1(&tuptyp);
    jl_datatype_t *rettyp = (jl_datatype_t*)jl_apply_type2((jl_value_t*)jl_namedtuple_type, names, tuptyp);
    JL_GC_POP();
    return rettyp;
}

JL_EXTENSION struct _jl_typestack_t {
    jl_datatype_t *tt;
    struct _jl_typestack_t *prev;
};

// The instantiation stack of the critical region of `inst_datatype_inner`, or
// of a lazy supertype computation (both under `typecache_lock`), on the task
// holding the lock. Outside one it is NULL, or left over from one whose handler
// did not run (`jl_typecache_lock` resets it). An instantiation nested in that
// region continues from it, so that a type the region is still building is found
// on the stack by name and parameters instead of being instantiated a second time
static jl_typestack_t *typecache_stack = NULL;

#ifndef NDEBUG
// whether `base` is `stack` or one of its tails
static int typestack_extends(jl_typestack_t *stack, jl_typestack_t *base) JL_NOTSAFEPOINT
{
    while (stack != base) {
        if (stack == NULL)
            return 0;
        stack = stack->prev;
    }
    return 1;
}
#endif

// `typecache_stack` when the current task holds `typecache_lock`, else NULL
// (it then belongs to another task's region, or to none)
static jl_typestack_t *typecache_stack_held(void) JL_NOTSAFEPOINT
{
    return jl_mutex_held(&typecache_lock) ? typecache_stack : NULL;
}

// The types of the same region that cannot be published yet (see
// `jl_deferred_typecache_t`), lent the same way as `typecache_stack`
static jl_deferred_typecache_t *typecache_region = NULL;
// the `list` of every region: one exists at a time, and it starts empty (`jl_typecache_lock`)
jl_array_t *jl_typecache_region_list JL_GLOBALLY_ROOTED = NULL;
// the length of `list` from which its datatypes are indexed by hash
#define REGION_INDEX_MIN 32

// Take `typecache_lock`. If this task didn't hold it already, no region is open, but
// the globals may still point to one whose handler did not run (see `region_pop_frame`)
void jl_typecache_lock(void)
{
    JL_LOCK(&typecache_lock); // Might GC
    if (typecache_lock.count > 1)
        return;
    typecache_stack = NULL;
    typecache_region = NULL;
    if (jl_typecache_region_list != NULL)
        jl_array_del_end(jl_typecache_region_list, jl_array_nrows(jl_typecache_region_list));
}

static jl_deferred_typecache_t *typecache_region_held(void) JL_NOTSAFEPOINT
{
    return jl_mutex_held(&typecache_lock) ? typecache_region : NULL;
}

// What an uncommitted type depends on is a level: 0 for the members of a
// typegroup, `i + 1` for frame `i` of the region. A type is committed (cached,
// or its pending write performed) when the frame of the lowest level it
// depends on completes, and dropped when that frame fails. One of level
// `REGION_NONE` depends on none of them. It only waits for field types, its own
// or those of a type it mentions (see `region_late_begin`).
#define REGION_NONE INT_MAX
#define region_encode(level) ((void*)(uintptr_t)(2 + (uintptr_t)(level)))
#define region_decode_level(v) ((int)((uintptr_t)(v) - 2))
#define region_entry_level(r, i) ((int)(uintptr_t)(r)->lows.items[i])

#define region_clean(r) ((r)->dirty == REGION_NONE)
#define region_waits(r) ((r) != NULL && (r)->waiting != SIZE_MAX)

// An uncommitted type of `level` was handed out: until that level completes,
// what a new type references decides whether it may be committed. The frames
// at `dirty` and deeper are in `pending`
static void region_dirty(jl_deferred_typecache_t *r, int level) JL_NOTSAFEPOINT
{
    if (level >= r->dirty)
        return;
    size_t i, end = r->frames.len;
    if (region_clean(r)) {
        htable_new(&r->pending, 0);
        htable_new(&r->writes, 0);
    }
    else
        end = r->dirty - 1;
    for (i = level > 0 ? level - 1 : 0; i < end; i++)
        ptrhash_put(&r->pending, r->frames.items[i], region_encode(i + 1));
    r->dirty = level;
}

// The frame at `level` is gone: if it was the shallowest one handed out, what
// depended on it is committed or dropped, and the region is clean again
static void region_pop(jl_deferred_typecache_t *r, int level) JL_NOTSAFEPOINT
{
    if (r->dirty != level || r->lows.len != 0)
        return;
    htable_free(&r->pending);
    htable_free(&r->writes);
    r->dirty = REGION_NONE;
}

// Remove the frame at `level`, and any deeper one. A deeper one is left behind if its
// handler did not run: after a stack overflow, `jl_eh_restore_state` allocates memory
// for the backtrace before the `JL_CATCH` block starts, and that can overflow the
// stack again
static void region_pop_frame(jl_deferred_typecache_t *r, int level) JL_NOTSAFEPOINT
{
    while (r->frames.len >= (size_t)level) {
        void *t = arraylist_pop(&r->frames);
        if (!region_clean(r))
            ptrhash_remove(&r->pending, t);
    }
}

// The level of the frame of the region building `t`, or 0 if none is
static int region_frame_level(jl_deferred_typecache_t *r, jl_datatype_t *t) JL_NOTSAFEPOINT
{
    for (size_t i = r->frames.len; i > 0; i--)
        if (r->frames.items[i - 1] == (void*)t)
            return i;
    return 0;
}

// the slot of an entry of the index since committed or dropped
#define REGION_INDEX_GONE ((void*)(uintptr_t)1)

// Whether lookups of the key of `dt` go by hash: as in the cache, only a key
// with a stable hash (`typekey_hash`) does, and then it is `dt->hash`
static int region_hashed(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    return typekey_hash(dt->name, jl_svec_data(dt->parameters), jl_svec_len(dt->parameters), 0) != 0;
}

static void region_index_insert(jl_deferred_typecache_t *r, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    if (!region_hashed(dt))
        return;
    size_t mask = r->indexsz - 1, i = dt->hash & mask;
    while (r->index[i] != NULL && r->index[i] != REGION_INDEX_GONE)
        i = (i + 1) & mask;
    if (r->index[i] == NULL)
        r->nindexed++;
    r->index[i] = dt;
}

static void region_index_remove(jl_deferred_typecache_t *r, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    if (r->index == NULL)
        return;
    size_t mask = r->indexsz - 1;
    for (size_t i = dt->hash & mask; r->index[i] != NULL; i = (i + 1) & mask) {
        if (r->index[i] == dt) {
            r->index[i] = REGION_INDEX_GONE;
            return;
        }
    }
}

// Index the datatypes of the list anew
static void region_reindex(jl_deferred_typecache_t *r) JL_NOTSAFEPOINT
{
    size_t i, len = r->lows.len;
    free(r->index);
    r->indexgen++;
    r->indexsz = next_power_of_two(4 * len);
    r->index = (void**)calloc_s(r->indexsz * sizeof(void*));
    r->nindexed = 0;
    for (i = 0; i < len; i++) {
        jl_datatype_t *e = (jl_datatype_t*)jl_array_ptr_ref(r->list, i);
        if (e != NULL && jl_is_datatype(e))
            region_index_insert(r, e);
    }
}

static void region_unindex(jl_deferred_typecache_t *r) JL_NOTSAFEPOINT
{
    free(r->index);
    r->index = NULL;
    r->indexsz = r->nindexed = 0;
    r->indexgen++;
}

static void region_init(jl_deferred_typecache_t *r) JL_NOTSAFEPOINT
{
    r->list = jl_typecache_region_list;
    r->dirty = REGION_NONE;
    r->complete = 0;
    r->index = NULL;
    r->indexsz = r->nindexed = r->indexgen = 0;
    arraylist_new(&r->lows, 0);
    arraylist_new(&r->frames, 0);
    r->late_level = -1;
    r->waiting = SIZE_MAX;
}

static void region_free(jl_deferred_typecache_t *r) JL_NOTSAFEPOINT
{
    if (!region_clean(r)) {
        htable_free(&r->pending);
        htable_free(&r->writes);
    }
    region_unindex(r);
    arraylist_free(&r->lows);
    arraylist_free(&r->frames);
}

typedef struct {
    jl_deferred_typecache_t *r;
    int low;
} region_low_ctx_t;

static int region_low_walk(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT;

// stops the walk once level 0 is found
static int region_low_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    region_low_ctx_t *ctx = (region_low_ctx_t*)ctx_;
    if (jl_is_datatype(t)) {
        void *v = ptrhash_get(&ctx->r->pending, t);
        if (v == HT_NOTFOUND) // an instantiation of a typegroup's member
            v = ptrhash_get(&ctx->r->pending, ((jl_datatype_t*)t)->name);
        if (v == HT_NOTFOUND)
            return 0;
        int level = region_decode_level(v);
        if (level < ctx->low)
            ctx->low = level;
        return ctx->low == 0 ? 1 : -1;
    }
    if (jl_is_typevar(t)) {
        // the walk does not enter the bounds of a typevar itself
        jl_tvar_t *tv = (jl_tvar_t*)t;
        return region_low_walk(tv->lb, 0, NULL, ctx) || region_low_walk(tv->ub, 0, NULL, ctx);
    }
    return 0;
}

JL_TYPE_WALKER(region_low_walk, region_low_visit)

// The lowest level among `low` and those of the uncommitted types `t` (a type
// or an svec of them) mentions
static int region_low(jl_deferred_typecache_t *r, jl_value_t *t, int low) JL_NOTSAFEPOINT
{
    if (t == NULL || low == 0)
        return low;
    region_low_ctx_t ctx = { r, low };
    if (jl_is_svec(t)) {
        size_t i, l = jl_svec_len(t);
        for (i = 0; i < l; i++) {
            jl_value_t *e = jl_svecref(t, i);
            if (e != NULL && region_low_walk(e, 0, NULL, &ctx))
                break;
        }
    }
    else {
        region_low_walk(t, 0, NULL, &ctx);
    }
    return ctx.low;
}

// a key for the supertype (`types == 0`) or the field types (`types == 1`) of `t`
#define region_write_key(t, types) ((void*)((char*)(t) + (types)))

// Record `v` (an uncommitted type, or a pending write) as depending on level `low`
static void region_defer(jl_deferred_typecache_t *r, jl_value_t *v, int low) JL_CANSAFEPOINT
{
    assert(!region_clean(r));
    JL_GC_PUSH1(&v);
    if (r->list == NULL)
        r->list = jl_typecache_region_list = jl_alloc_vec_any(0);
    jl_array_ptr_1d_push(r->list, v);
    arraylist_push(&r->lows, (void*)(uintptr_t)low);
    if (low == REGION_NONE && r->waiting == SIZE_MAX)
        r->waiting = r->lows.len - 1;
    if (jl_is_datatype(v)) {
        jl_datatype_t *dt = (jl_datatype_t*)v;
        ptrhash_put(&r->pending, v, region_encode(low));
        if (r->index != NULL ? 2 * (r->nindexed + 1) > r->indexsz : r->lows.len > REGION_INDEX_MIN)
            region_reindex(r);
        else if (r->index != NULL)
            region_index_insert(r, dt);
    }
    else {
        jl_value_t *t = jl_svecref(v, 0);
        ptrhash_put(&r->writes, region_write_key(t, jl_is_svec(jl_svecref(v, 1))), v);
    }
    JL_GC_POP();
}

// Look up a type in the region: a linear scan while it holds few, since it
// holds only the types that depend on one still in progress, else by hash
static jl_value_t *lookup_deferred_type(jl_deferred_typecache_t *r, jl_typename_t *tn, jl_value_t **key, size_t n) JL_CANSAFEPOINT
{
restart:
    if (r == NULL || region_clean(r) || r->lows.len == 0)
        return NULL;
    unsigned hv = r->index == NULL ? 0 : typekey_hash(tn, key, n, 0);
    if (hv != 0) {
        size_t gen = r->indexgen, mask = r->indexsz - 1;
        for (size_t i = hv & mask; r->index[i] != NULL; i = (i + 1) & mask) {
            jl_datatype_t *e = (jl_datatype_t*)r->index[i];
            if (e == REGION_INDEX_GONE || e->hash != hv || e->name != tn)
                continue;
            if (typekey_eq(e, key, n))
                return (jl_value_t*)e;
            if (r->indexgen != gen) // `typekey_eq` added entries, and rebuilt it
                goto restart;
        }
        return NULL;
    }
    // `typekey_eq` may add entries; the ones scanned stay put meanwhile
    size_t gen = r->indexgen;
    for (size_t j = 0; j < r->lows.len; j++) {
        jl_datatype_t *e = (jl_datatype_t*)jl_array_ptr_ref(r->list, j);
        if (e != NULL && jl_is_datatype(e) && e->name == tn && jl_svec_len(e->parameters) == n &&
                (r->index == NULL || !region_hashed(e)) && typekey_eq(e, key, n))
            return (jl_value_t*)e;
        if (r->indexgen != gen) // it built the index, which the rest must be looked up in
            goto restart;
    }
    return NULL;
}

// The supertype (`types == 0`) or field types (`types == 1`) of `t` computed
// lazily in the region, waiting there for a type they depend on
static jl_value_t *region_pending_write(jl_deferred_typecache_t *r, jl_datatype_t *t, int types) JL_NOTSAFEPOINT
{
    if (r == NULL || region_clean(r))
        return NULL;
    jl_value_t *w = (jl_value_t*)ptrhash_get(&r->writes, region_write_key(t, types));
    return w == HT_NOTFOUND ? NULL : jl_svecref(w, 1);
}

// Whether the lazily computed supertype or field types `v` of `t` must wait in
// the region instead of being published now: they mention a type that may
// still fail, or may mention one that waits. Those of a frame's own type are not
// kept at all: the frame sets its own, and nothing (such as a layout) may be
// computed from them meanwhile
static int region_hold_write(jl_deferred_typecache_t *r, jl_datatype_t *t, jl_value_t *v) JL_CANSAFEPOINT
{
    if (r == NULL || region_clean(r))
        return 0;
    if (region_frame_level(r, t))
        return 1;
    int low = region_low(r, v, REGION_NONE);
    if (low == REGION_NONE && r->waiting == SIZE_MAX)
        return 0;
    jl_value_t *w = NULL;
    JL_GC_PUSH2(&v, &w);
    w = (jl_value_t*)jl_svec2(t, v);
    region_defer(r, w, low);
    JL_GC_POP();
    return 1;
}

// Remove the entry `e` of the list from the lookups of the region
static void region_forget(jl_deferred_typecache_t *r, jl_value_t *e) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(e)) {
        ptrhash_remove(&r->pending, e);
        region_index_remove(r, (jl_datatype_t*)e);
    }
    else {
        void *key = region_write_key(jl_svecref(e, 0), jl_is_svec(jl_svecref(e, 1)));
        assert(ptrhash_get(&r->writes, key) == (void*)e); // one pending write per slot
        ptrhash_remove(&r->writes, key);
    }
}

// Compute the layout of `t` if it is concrete, has its field types and has none yet
static void region_layout(jl_datatype_t *t) JL_CANSAFEPOINT
{
    if (t->layout == NULL && t->types != NULL && t->isconcretetype)
        jl_compute_field_offsets(t);
}

static void region_publish(jl_value_t *e) JL_CANSAFEPOINT
{
    if (jl_is_svec(e)) {
        jl_datatype_t *t = (jl_datatype_t*)jl_svecref(e, 0);
        jl_value_t *v = jl_svecref(e, 1);
        if (jl_is_svec(v)) {
            jl_publish_fieldtypes(t, (jl_svec_t*)v);
        }
        else {
            jl_datatype_t *unset = NULL;
            jl_gc_wb(t, (void*)&t->super, v);
            jl_atomic_cmpswap(&t->super, &unset, (jl_datatype_t*)v);
        }
    }
    else {
        // the region owns every type with this key: lookups find it there
        jl_datatype_t *t = (jl_datatype_t*)e;
        region_layout(t);
        jl_cache_type_(t);
    }
}

// Remove the entries from `mark` on at the levels `min` to `max`, publishing
// them first if `publish`, so that a lookup nested in the publication still
// finds each in the region or in the cache. What the publication adds at that
// level depends on them: it goes with them
static void region_remove(jl_deferred_typecache_t *r, size_t mark, int min, int max, int publish) JL_CANSAFEPOINT
{
    if (region_clean(r) || r->lows.len == mark)
        return;
    size_t i, j, waiting = r->waiting < mark ? r->waiting : SIZE_MAX;
    if (publish) {
        for (i = mark; i < r->lows.len; i++) {
            jl_value_t *e = jl_array_ptr_ref(r->list, i);
            if (e != NULL && region_entry_level(r, i) >= min && region_entry_level(r, i) <= max)
                region_publish(e);
        }
    }
    for (i = j = mark; i < r->lows.len; i++) {
        jl_value_t *e = jl_array_ptr_ref(r->list, i);
        int level = region_entry_level(r, i);
        if (level >= min && level <= max) {
            if (e != NULL)
                region_forget(r, e);
            continue;
        }
        if (level == REGION_NONE && waiting == SIZE_MAX)
            waiting = j;
        jl_array_ptr_set(r->list, j, e);
        r->lows.items[j] = r->lows.items[i];
        j++;
    }
    jl_array_del_end(r->list, r->lows.len - j);
    r->lows.len = j;
    r->waiting = waiting;
    if (j == 0)
        region_unindex(r);
}

// The state of `typecache_lock` that an instantiation changes, for a `JL_CATCH` that goes
// on after a failed one: the handlers that take it back may not have run (`region_pop_frame`)
typedef struct {
    int held;
    jl_typestack_t *stack;
    jl_deferred_typecache_t *region;
    size_t nframes;
    size_t nentries;
    int late_level;
} jl_typecache_state_t;

static jl_typecache_state_t typecache_save(void) JL_NOTSAFEPOINT
{
    jl_typecache_state_t st = { jl_mutex_held(&typecache_lock), typecache_stack_held(), typecache_region_held(), 0, 0, -1 };
    if (st.region != NULL) {
        st.nframes = st.region->frames.len;
        st.nentries = st.region->lows.len;
        st.late_level = st.region->late_level;
    }
    return st;
}

// With `drop`, also remove the types that were deferred since then: they may mention one that is given
// up. Without it, the caller has to do that. (It may need some of them for the exception, see `region_fail`.)
static void typecache_restore(jl_typecache_state_t *st, int drop) JL_CANSAFEPOINT
{
    if (!st->held)
        return;
    typecache_stack = st->stack;
    typecache_region = st->region;
    if (st->region != NULL) {
        region_pop_frame(st->region, st->nframes + 1);
        st->region->late_level = st->late_level;
        if (drop)
            region_remove(st->region, st->nentries, 0, REGION_NONE, 0);
    }
    else if (jl_typecache_region_list != NULL) {
        // the region was opened since then
        jl_array_del_end(jl_typecache_region_list, jl_array_nrows(jl_typecache_region_list));
    }
}

// Compute the layouts of the entries from `mark` on at `level` or above before
// any is published: if one fails, they all go
static void region_layouts(jl_deferred_typecache_t *r, size_t mark, int level) JL_CANSAFEPOINT
{
    for (size_t i = mark; i < r->lows.len; i++) {
        jl_datatype_t *t = (jl_datatype_t*)jl_array_ptr_ref(r->list, i);
        if (t != NULL && jl_is_datatype(t) && region_entry_level(r, i) >= level)
            region_layout(t);
    }
}

// Move the entries from `mark` on at the levels `min` to `max` to `level`
static void region_move(jl_deferred_typecache_t *r, size_t mark, int min, int max, int level) JL_NOTSAFEPOINT
{
    if (max == REGION_NONE && r->waiting != SIZE_MAX && r->waiting >= mark)
        r->waiting = SIZE_MAX;
    for (size_t i = mark; i < r->lows.len; i++) {
        if (region_entry_level(r, i) >= min && region_entry_level(r, i) <= max) {
            r->lows.items[i] = (void*)(uintptr_t)level;
            jl_value_t *e = jl_array_ptr_ref(r->list, i);
            if (jl_is_datatype(e))
                ptrhash_put(&r->pending, e, region_encode(level));
            if (level == REGION_NONE && r->waiting == SIZE_MAX)
                r->waiting = i;
        }
    }
}

// The bound of a field's type may ask for a supertype that is being computed: with
// `struct S{T} <: A{C{S{T}}} end`, that of `S{Int}`, if a field of `C{X}` has the type `B{X}` and
// `B{X<:A}`. So a type begun while a supertype is computed gets its field types only after that is
// set (`region_late_end`), and waits for them in the region. Returns 0 if the types begun now
// already wait for an outer supertype
static int region_late_begin(jl_deferred_typecache_t *r) JL_NOTSAFEPOINT
{
    if (r->late_level != -1)
        return 0;
    r->late_level = r->frames.len;
    return 1;
}

// The supertype is set: give the types that waited for it, entries from `mark` on, their field
// types. Then commit what depends on no type in progress
static void region_late_end(jl_deferred_typecache_t *r, size_t mark) JL_CANSAFEPOINT
{
    int low = REGION_NONE;
    r->late_level = -1;
    for (size_t i = mark, end = r->lows.len; i < end; i++) {
        jl_datatype_t *t = (jl_datatype_t*)jl_array_ptr_ref(r->list, i);
        // the definition of its typename gives them to one in `partial`
        if (!jl_is_datatype(t) || t->types != NULL ||
                ((jl_datatype_t*)jl_unwrap_unionall(t->name->wrapper))->types == NULL)
            continue;
        jl_typestack_t top = { t, typecache_stack };
        low = region_low(r, (jl_value_t*)jl_publish_fieldtypes(t, inst_fieldtypes(t, &top, 1, NULL)), low);
    }
    if (low != REGION_NONE) {
        // the others may mention one that depends on `low` now
        region_move(r, mark, low + 1, REGION_NONE, low);
    }
    else if (r->waiting == SIZE_MAX || r->waiting >= mark) { // else they may mention an outer one that waits
        region_layouts(r, mark, REGION_NONE);
        region_remove(r, mark, REGION_NONE, REGION_NONE, 1);
    }
}

// The frame at `level` whose entries start at `mark` failed, or a supertype computed at that level.
// Drop the entries that depend on a type in progress. The ones that only wait are valid, and the
// exception `exc` may mention them. So complete them, unless they still wait for an outer supertype
// or there may be no stack or memory for it
static void region_fail(jl_deferred_typecache_t *r, size_t mark, int level, jl_value_t *exc) JL_CANSAFEPOINT
{
    region_remove(r, mark, 0, REGION_NONE - 1, 0);
    if (r->late_level != -1 && r->late_level < level)
        return;
    r->late_level = -1;
    if (r->lows.len == mark)
        return;
    volatile int drop = exc != NULL && (exc == jl_stackovf_exception || exc == jl_memory_exception);
    if (!drop) {
        jl_typecache_state_t st = typecache_save();
        JL_TRY {
            region_late_end(r, mark);
        }
        JL_CATCH {
            typecache_restore(&st, 1);
            drop = 1;
        }
    }
    if (drop) {
        r->late_level = -1;
        region_remove(r, mark, 0, REGION_NONE, 0);
    }
}

// `ndt`, the type of the region's frame at `level` whose entries start at
// `mark`, is complete: cache it, with the entries that depend only on it, if it
// depends on no type of a lower level; else it waits in the region with them
static void region_finish(jl_deferred_typecache_t *r, jl_datatype_t *ndt, int level, size_t mark) JL_CANSAFEPOINT
{
    // no frame shallower than `dirty` was handed out: the one at it is a root
    int low = REGION_NONE;
    if (r->dirty < level) {
        // `ndt` itself, for its typename (an instantiation of a typegroup's member
        // depends on the group, whatever its parameters) and its parameters
        low = region_low(r, (jl_value_t*)ndt, low);
        low = region_low(r, (jl_value_t*)jl_atomic_load_relaxed(&ndt->super), low);
        low = region_low(r, (jl_value_t*)ndt->types, low);
    }
    if (low < level) {
        // the entries at its level may mention it
        region_move(r, mark, level, REGION_NONE - 1, low);
        region_defer(r, (jl_value_t*)ndt, low);
    }
    else if (r->waiting != SIZE_MAX || (r->late_level != -1 && ndt->types == NULL)) {
        // it waits for its field types, or may mention one that does
        if (r->late_level != -1)
            region_dirty(r, r->late_level);
        region_move(r, mark, level, REGION_NONE, REGION_NONE);
        region_defer(r, (jl_value_t*)ndt, REGION_NONE);
    }
    else {
        // laid out only when it is cached: until what it depends on is complete,
        // a layout would bake in wrong assumptions about it (cf. #40050)
        region_layout(ndt);
        region_layouts(r, mark, level);
        jl_cache_type_(ndt);
        region_remove(r, mark, level, REGION_NONE, 1);
    }
}

void jl_typecache_region_begin(jl_deferred_typecache_t *r)
{
    jl_typecache_lock();
    assert(typecache_region == NULL);
    region_init(r);
    region_dirty(r, 0);
    region_late_begin(r);
    typecache_region = r;
}

// Compute the field types of the types begun since `jl_typecache_region_begin`, once the members
// of the typegroup have their supertypes, or the image loader has looked up its types
void jl_typecache_region_fieldtypes(jl_deferred_typecache_t *r)
{
    assert(typecache_region == r && r->frames.len == 0);
    region_late_end(r, 0);
}

void jl_typegroup_region_member(jl_deferred_typecache_t *r, jl_datatype_t *dt)
{
    ptrhash_put(&r->pending, dt, region_encode(0));
    ptrhash_put(&r->pending, dt->name, region_encode(0));
}

// Drop entry `i` of a region of level 0 before its publication
void jl_typegroup_region_drop(jl_deferred_typecache_t *r, size_t i)
{
    assert(typecache_region == r && r->dirty == 0);
    jl_value_t *e = jl_array_ptr_ref(r->list, i);
    if (e != NULL) {
        region_forget(r, e);
        if (jl_is_svec(e)) {
            // `compute_fieldtypes_` may have stored these field types already
            jl_datatype_t *t = (jl_datatype_t*)jl_svecref(e, 0);
            if ((jl_value_t*)t->types == jl_svecref(e, 1))
                t->types = NULL;
        }
        jl_array_ptr_set(r->list, i, NULL);
    }
}

// Compute the layouts of the types a region of level 0 (a typegroup's, or the
// image loader's) waits to publish. They may fail, so this precedes
// `jl_typecache_region_end` (and can go before what must not)
void jl_typecache_region_layouts(jl_deferred_typecache_t *r)
{
    assert(typecache_region == r && r->frames.len == 0);
    region_layouts(r, 0, 0);
}

// Publish the entries of a region of level 0 that are not NULL, if `publish`
// (after `jl_typecache_region_layouts`), and close it
void jl_typecache_region_end(jl_deferred_typecache_t *r, int publish)
{
    if (!publish)
        region_pop_frame(r, 1);
    assert(typecache_region == r && r->frames.len == 0);
    if (!publish)
        region_fail(r, 0, 0, jl_current_exception(jl_current_task));
    JL_TRY {
        for (size_t i = 0; publish && i < r->lows.len; i++) {
            jl_value_t *e = jl_array_ptr_ref(r->list, i);
            if (e != NULL)
                region_publish(e);
        }
    }
    JL_CATCH {
        jl_typecache_region_end(r, 0);
        jl_rethrow();
    }
    if (r->lows.len != 0)
        jl_array_del_end(r->list, r->lows.len);
    typecache_region = NULL;
    region_free(r);
    JL_UNLOCK(&typecache_lock); // Might GC
}

// For the image loader, inside the region it holds (`jl_typecache_region_begin`):
// return the type with the key of `dt` (a complete type whose name and parameters
// are already unique), cached or waiting in the region, else `dt` itself, which
// waits in the region at level 0 until the loader publishes it, with whatever is
// built meanwhile that mentions it. The lookup compares keys by subtyping, which
// may compute a lazy supertype that instantiates this very key: `dt` stands for it
// on the instantiation stack meanwhile, as a type of level 0, so that
// instantiation adopts `dt` instead of creating the type
jl_datatype_t *jl_lookup_or_defer_type_(jl_datatype_t *dt)
{
    jl_deferred_typecache_t *r = typecache_region_held();
    assert(r != NULL && r->dirty == 0);
    jl_svec_t *p = dt->parameters;
    ptrhash_put(&r->pending, dt, region_encode(0));
    jl_typestack_t *saved = typecache_stack;
    jl_typestack_t top = { dt, saved };
    typecache_stack = &top;
    jl_datatype_t *lkup = NULL;
    JL_TRY {
        lkup = jl_lookup_cache_type_(dt);
        if (lkup == NULL)
            lkup = (jl_datatype_t*)lookup_deferred_type(r, dt->name, jl_svec_data(p), jl_svec_len(p));
        if (lkup == NULL) {
            region_defer(r, (jl_value_t*)dt, 0);
            lkup = dt;
        }
    }
    JL_CATCH {
        typecache_stack = saved;
        ptrhash_remove(&r->pending, dt);
        jl_rethrow();
    }
    typecache_stack = saved;
    if (lkup != dt) // nothing adopted it: the lookups that missed this key found it nowhere either
        ptrhash_remove(&r->pending, dt);
    return lkup;
}

static int inst_bounds(jl_value_t **lb, jl_value_t **ub, jl_typeenv_t *env, jl_typestack_t *stack, int check, int nothrow) JL_CANSAFEPOINT;
static jl_vararg_t *wrap_vararg_(jl_value_t *t, jl_value_t *n, int check, int nothrow,
                                 jl_typestack_t *stack) JL_CANSAFEPOINT;
static jl_svec_t *inst_ftypes(jl_svec_t *p, jl_typeenv_t *env, jl_typestack_t *stack, int cacheable, int *failed) JL_CANSAFEPOINT;

JL_DLLEXPORT jl_value_t *jl_instantiate_unionall(jl_unionall_t *u, jl_value_t *p)
{
    jl_typeenv_t env = { u->var, p, NULL };
    return inst_type_w_(u->body, &env, NULL, 1, 0);
}

jl_unionall_t *jl_rename_unionall(jl_unionall_t *u)
{
    jl_tvar_t *v = jl_new_typevar(u->var->name, u->var->lb, u->var->ub);
    jl_value_t *t = NULL;
    JL_GC_PUSH2(&v, &t);
    jl_typeenv_t env = { u->var, (jl_value_t *)v, NULL };
    t = inst_type_w_(u->body, &env, NULL, 0, 0);
    t = jl_new_unionall(v, t);
    // the memoized facts are invariant under renaming the binder
    jl_atomic_store_relaxed(&((jl_unionall_t*)t)->flags, jl_atomic_load_relaxed(&u->flags));
    JL_GC_POP();
    return (jl_unionall_t*)t;
}

static jl_value_t *substitute_var_(jl_value_t *t, jl_tvar_t *var, jl_value_t *val, int nothrow,
                                   jl_typestack_t *stack) JL_CANSAFEPOINT
{
    if (val == (jl_value_t*)var)
        return t;
    nothrow = jl_is_typevar(val) ? 0 : nothrow;
    jl_typeenv_t env = { var, val, NULL };
    return inst_type_w_(t, &env, stack, 1, nothrow);
}

jl_value_t *jl_substitute_var_nothrow(jl_value_t *t, jl_tvar_t *var, jl_value_t *val, int nothrow)
{
    return substitute_var_(t, var, val, nothrow, NULL);
}

// Replace `var` in the bounds of another type variable as `jl_substitute_var_nothrow` does with
// `nothrow` == 2. Return 0 if nothing can be between them then.
int jl_substitute_var_in_bounds(jl_value_t **lb, jl_value_t **ub, jl_tvar_t *var, jl_value_t *val)
{
    jl_typeenv_t env = { var, val, NULL };
    return inst_bounds(lb, ub, &env, NULL, 1, jl_is_typevar(val) ? 0 : 2);
}

jl_value_t *jl_substitute_var(jl_value_t *t, jl_tvar_t *var, jl_value_t *val)
{
    if (val == (jl_value_t*)var)
        return t;
    jl_typeenv_t env = { var, val, NULL };
    return inst_type_w_(t, &env, NULL, 1, 0);
}

extern JL_DLLEXPORT jl_value_t *jl_unwrap_unionall(jl_value_t *v) JL_NOTSAFEPOINT;

// wrap `t` in the same unionalls that surround `u`
// where `t` is derived from `u`, so the error checks in jl_type_unionall are unnecessary
jl_value_t *jl_rewrap_unionall(jl_value_t *t, jl_value_t *u)
{
    if (!jl_is_unionall(u))
        return t;
    t = jl_rewrap_unionall(t, ((jl_unionall_t*)u)->body);
    jl_tvar_t *v = ((jl_unionall_t*)u)->var;
    // normalize `T where T<:S` => S
    if (t == (jl_value_t*)v)
        return v->ub;
    // where var doesn't occur in body just return body
    if (!jl_has_typevar(t, v))
        return t;
    JL_GC_PUSH1(&t);
    //if (v->lb == v->ub)  // TODO maybe
    //    t = jl_substitute_var(body, v, v->ub);
    //else
    t = jl_new_unionall(v, t);
    JL_GC_POP();
    return t;
}

// wrap `t` in the same unionalls that surround `u`
// where `t` is extended from `u`, so the checks in jl_rewrap_unionall are unnecessary
jl_value_t *jl_rewrap_unionall_(jl_value_t *t, jl_value_t *u)
{
    if (!jl_is_unionall(u))
        return t;
    t = jl_rewrap_unionall_(t, ((jl_unionall_t*)u)->body);
    JL_GC_PUSH1(&t);
    t = jl_new_unionall(((jl_unionall_t*)u)->var, t);
    JL_GC_POP();
    return t;
}

// Create a copy of type expression t where any occurrence of data type x is replaced by y.
// If x does not occur in t, return t without any copy.
// For example, jl_substitute_datatype(Foo{Bar}, Foo{T}, Qux{S}) is Qux{Bar}, with T and S
// free type variables.
// To substitute type variables, use jl_substitute_var instead.
jl_value_t *jl_substitute_datatype(jl_value_t *t, jl_datatype_t * x, jl_datatype_t * y)
{
    if jl_is_datatype(t) {
        jl_datatype_t *typ = (jl_datatype_t*)t;
        // For datatypes call itself recursively on the parameters to form new parameters.
        // Then, if typename(t) == typename(x), rewrap the wrapper of y around the new
        // parameters. Otherwise, do the same around the wrapper of t.
        // This ensures that the types and supertype are properly set.
        // Start by check whether there is a parameter that needs replacing.
        long i_firstnewparam = -1;
        size_t nparams = jl_svec_len(typ->parameters);
        jl_value_t *firstnewparam = NULL;
        JL_GC_PUSH1(&firstnewparam);
        for (size_t i = 0; i < nparams; i++) {
            jl_value_t *param = NULL;
            JL_GC_PUSH1(&param);
            param = jl_svecref(typ->parameters, i);
            firstnewparam = jl_substitute_datatype(param, x, y);
            if (param != firstnewparam) {
                i_firstnewparam = i;
                JL_GC_POP();
                break;
            }
            JL_GC_POP();
        }
        // If one of the parameters needs to be updated, or if the type name is that to
        // substitute, create a new datataype
        if (i_firstnewparam != -1 || typ->name == x->name) {
            jl_datatype_t *uw = typ->name == x->name ? y : typ; // substitution occurs here
            jl_value_t *wrapper = uw->name->wrapper;
            jl_datatype_t *w = (jl_datatype_t*)jl_unwrap_unionall(wrapper);
            jl_svec_t *sv = jl_alloc_svec(jl_svec_len(uw->parameters));
            JL_GC_PUSH1(&sv);
            jl_value_t **vals = jl_svec_data(sv);
            // no JL_GC_PUSHARGS(vals, ...) since GC is already aware of sv
            for (long i = 0; i < i_firstnewparam; i++) { // copy the identical parameters
                vals[i] = jl_svecref(typ->parameters, i); // value
            }
            if (i_firstnewparam != -1) { // insert the first non-identical parameter
                vals[i_firstnewparam] = firstnewparam;
            }
            for (size_t i = i_firstnewparam+1; i < nparams; i++) { // insert the remaining parameters
                jl_svecset(sv, i, jl_substitute_datatype(jl_svecref(typ->parameters, i), x, y));
            }
            if (jl_is_tuple_type(wrapper)) {
                // special case for tuples, since the wrapper (Tuple) does not have as
                // many parameters as t (it only has a Vararg instead).
                t = jl_apply_tuple_type(sv, 0);
            } else {
                t = jl_instantiate_type_in_env((jl_value_t*)w, (jl_unionall_t*)wrapper, vals);
            }
            JL_GC_POP();
        }
        JL_GC_POP();
    }
    else if jl_is_unionall(t) { // recursively call itself on body and var bounds
        jl_unionall_t* ut = (jl_unionall_t*)t;
        jl_value_t *lb = NULL;
        jl_value_t *ub = NULL;
        jl_value_t *body = NULL;
        JL_GC_PUSH3(&lb, &ub, &body);
        lb = jl_substitute_datatype(ut->var->lb, x, y);
        ub = jl_substitute_datatype(ut->var->ub, x, y);
        body = jl_substitute_datatype(ut->body, x, y);
        if (lb != ut->var->lb || ub != ut->var->ub) {
            jl_tvar_t *newtvar = jl_new_typevar(ut->var->name, lb, ub);
            JL_GC_PUSH1(&newtvar);
            body = jl_substitute_var(body, ut->var, (jl_value_t*)newtvar);
            t = jl_new_unionall(newtvar, body);
            JL_GC_POP();
        }
        else if (body != ut->body) {
            t = jl_new_unionall(ut->var, body);
        }
        JL_GC_POP();
    }
    else if jl_is_uniontype(t) { // recursively call itself on a and b
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        jl_value_t *a = NULL;
        jl_value_t *b = NULL;
        JL_GC_PUSH2(&a, &b);
        a = jl_substitute_datatype(u->a, x, y);
        b = jl_substitute_datatype(u->b, x, y);
        if (a != u->a || b != u->b) {
            t = jl_new_struct(jl_uniontype_type, a, b);
        }
        JL_GC_POP();
    }
    else if (jl_is_some_Type(t)) {
        int egal = jl_is_typeegal(t);
        jl_typeeq_t *te = (jl_typeeq_t*)t;
        jl_value_t *T = NULL;
        JL_GC_PUSH1(&T);
        T = jl_substitute_datatype(te->T, x, y);
        if (T != te->T)
            t = egal ? jl_wrap_TypeEgal(T) : (jl_value_t*)jl_wrap_Type(T);
        JL_GC_POP();
    }
    else if jl_is_vararg(t) { // recursively call itself on T
        jl_vararg_t *vt = (jl_vararg_t*)t;
        if (vt->T) { // vt->T could be NULL
            jl_value_t *rT = NULL;
            JL_GC_PUSH1(&rT);
            rT = jl_substitute_datatype(vt->T, x, y);
            if (rT != vt->T) {
                jl_task_t *ct = jl_current_task;
                t = jl_gc_alloc(ct->ptls, sizeof(jl_vararg_t), jl_vararg_type);
                jl_set_typetagof((jl_vararg_t *)t, jl_vararg_tag, 0);
                ((jl_vararg_t *)t)->T = rT;
                ((jl_vararg_t *)t)->N = vt->N;
            }
            JL_GC_POP();
        }
    }
    return t;
}

static jl_value_t *lookup_type_stack(jl_typestack_t *stack, jl_datatype_t *tt, size_t ntp,
                                     jl_value_t **iparams) JL_CANSAFEPOINT
{
    // if an identical instantiation is already in process somewhere up the
    // stack, return it. this computes a fixed point for recursive types.
    jl_typename_t *tn = tt->name;
    while (stack != NULL) {
        JL_GC_PROMISE_ROOTED(stack->tt);
        if (stack->tt->name == tn &&
            ntp == jl_svec_len(stack->tt->parameters) &&
            typekey_eq(stack->tt, iparams, ntp)) {
            // an unfinished type handed out: what mentions it must wait for it
            // (a type that is not cacheable has no frame and is not in
            // `pending`: `region_low` looks through it to its parameters)
            jl_deferred_typecache_t *region = typecache_region_held();
            if (region != NULL) {
                int level = region_frame_level(region, stack->tt);
                region_dirty(region, level ? level : region->frames.len);
            }
            return (jl_value_t*)stack->tt;
        }
        stack = stack->prev;
    }
    return NULL;
}

static unsigned typeeq_hash(jl_value_t *T, int nofail) JL_NOTSAFEPOINT;
static unsigned typeegal_hash(jl_value_t *T) JL_NOTSAFEPOINT;

// stable numbering for types--starts with name->hash, then falls back to objectid
// returns 0 if (and only if) the hash value isn't stable, unless nofail is set
static unsigned type_hash(jl_value_t *kj, int nofail) JL_NOTSAFEPOINT
{
    jl_value_t *uw = jl_is_unionall(kj) ? jl_unwrap_unionall(kj) : kj;
    if (jl_is_datatype(uw)) {
        jl_datatype_t *dt = (jl_datatype_t*)uw;
        unsigned hash = dt->hash;
        if (!hash) {
            // A typename wrapper whose body has no stable hash (e.g. because its typevars'
            // bounds contain a Union, such as `Broadcasted`) can still be hashed
            // structurally, since everything `==` to the wrapper is normalized to the
            // wrapper itself at construction.
            if (!nofail && dt->name->wrapper != kj)
                return 0;
            // compute a hash now, only for the parent object we are putting in the cache
            hash = typekey_hash(dt->name, jl_svec_data(dt->parameters), jl_svec_len(dt->parameters), 1);
        }
        return hash;
    }
    else if (jl_is_typevar(uw)) {
        // ignore var and lb, since those might get normalized out in equality testing
        return type_hash(((jl_tvar_t*)uw)->ub, nofail);
    }
    else if (jl_is_uniontype(uw)) {
        if (!nofail)
            return 0;
        // compute a hash now, only for the parent object we are putting in the cache
        unsigned hasha = type_hash(((jl_uniontype_t*)uw)->a, 1);
        unsigned hashb = type_hash(((jl_uniontype_t*)uw)->b, 1);
        // use an associative mixing function, with well-defined overflow
        // since Union is associative
        unsigned hash = hasha + hashb;
        return hash ? hash : 1;
    }
    else if (jl_is_typeeq(uw)) {
        if (jl_is_typeofbottom_param(uw))
            return jl_typeofbottom_type->hash;
        return typeeq_hash(jl_typeeq_T(uw), nofail);
    }
    else if (jl_is_typeegal(uw)) {
        return typeegal_hash(jl_typeegal_T(uw));
    }
    else {
        unsigned hash = jl_object_id(uw);
        return hash ? hash : 1;
    }
}

// return true if T is Any, or a TypeVar with the upper bound Any, traced recursively
static int type_ub_is_any(jl_value_t *T) JL_NOTSAFEPOINT
{
    while (jl_is_typevar(T))
        T = ((jl_tvar_t*)T)->ub;
    return T == (jl_value_t*)jl_any_type;
}

// hash of `TypeEq{T}`, similar to a normal datatype, with two exceptions
static unsigned typeeq_hash(jl_value_t *T, int nofail) JL_NOTSAFEPOINT
{
    // `TypeEq{Union{}}` is hashed as `typeof(Union{})` by the callers, not here
    assert(T != jl_bottom_type);
    // `TypeEq{T} where T == AnyType`. Ignore lower bounds, as `type_hash` does for other variables:
    // one that can be `Union{}` makes no difference (`TypeEq{T} where {S, T>:S} == AnyType`), and
    // types that aren't equal may have the same hash. `T` may be `Any` itself, since
    // `TypeEq{T} where T>:Any == TypeEq{Any}`.
    if (type_ub_is_any(T))
        return type_hash((jl_value_t*)jl_anytype_type, nofail);
    return typekey_hash(jl_type_typename, &T, 1, nofail);
}

// hash of `TypeEgal{T}`. Its keys compare by egality, so it never fails (returns 0) for a non-structural hash.
static unsigned typeegal_hash(jl_value_t *T) JL_NOTSAFEPOINT
{
    unsigned hash = bitmix(jl_typeegal_type->name->hash, type_hash(T, 1));
    return hash ? hash : 1;
}

// the hash of `v` (may be 0 if its `==` class has no stable hash defined)
JL_DLLEXPORT uintptr_t jl_type_hash(jl_value_t *v) JL_NOTSAFEPOINT
{
    return type_hash(v, 0);
}

// `jl_type_hash(v)`, or if that is 0, a hash that may differ between some types that are `==`,
// such as `Tuple{Union{A,B}}` and `Union{Tuple{A},Tuple{B}}`, but not if only the names of
// typevars differ
uintptr_t jl_type_hash_nofail(jl_value_t *v) JL_NOTSAFEPOINT
{
    return type_hash(v, 1);
}

static unsigned typekey_hash(jl_typename_t *tn, jl_value_t **key, size_t n, int nofail) JL_NOTSAFEPOINT
{
    assert(tn != jl_type_typename || n == 0 || key[0] != jl_bottom_type); // `TypeEq{Union{}}` gets returned directly by `jl_wrap_Type`, so the hash isn't relevant to compute here
    size_t j;
    unsigned hash = 3;
    for (j = 0; j < n; j++) {
        jl_value_t *p = key[j];
        size_t repeats = 1;
        if (jl_is_vararg(p)) {
            jl_vararg_t *vm = (jl_vararg_t*)p;
            if (vm->N && jl_is_long(vm->N))
                repeats = jl_unbox_long(vm->N);
            else
                hash = bitmix(0x064eeaab, hash); // 0x064eeaab is just a randomly chosen constant
            p = vm->T ? vm->T : (jl_value_t*)jl_any_type;
        }
        unsigned hashp = type_hash(p, nofail);
        if (!hashp)
            return 0;
        while (repeats--)
            hash = bitmix(hashp, hash);
    }
    hash = bitmix(~tn->hash, hash);
    return hash ? hash : 1;
}

static unsigned typekeyvalue_hash(jl_typename_t *tn, jl_value_t *key1, jl_value_t **key, size_t n, int leaf) JL_NOTSAFEPOINT
{
    size_t j;
    unsigned hash = 3;
    for (j = 0; j < n; j++) {
        jl_value_t *kj = j == 0 ? key1 : key[j - 1];
        uint_t hj;
        if (leaf && jl_is_kind(jl_typeof(kj))) {
            // hash to match whichever key `jl_inst_arg_tuple_type` stores
            // (`Union{}` is keyed as `typeof(Union{})`, see `jl_wrap_TypeEgal`)
            if (kj == jl_bottom_type)
                hj = jl_typeofbottom_type->hash;
            else
                hj = typeegal_hash(kj);
        }
        else {
            hj = ((jl_datatype_t*)jl_typeof(kj))->hash;
        }
        hash = bitmix(hj, hash);
    }
    hash = bitmix(~tn->hash, hash);
    return hash ? hash : 1;
}

void jl_precompute_memoized_dt(jl_datatype_t *dt, int cacheable)
{
    int istuple = (dt->name == jl_tuple_typename);
    dt->hasfreetypevars = 0;
    dt->maybe_subtype_of_cache = 1;
    dt->isconcretetype = !dt->name->abstract;
    dt->isdispatchtuple = istuple;
    size_t i, l = jl_nparams(dt);
    for (i = 0; i < l; i++) {
        jl_value_t *p = jl_tparam(dt, i);
        if (!dt->hasfreetypevars) {
            dt->hasfreetypevars = jl_has_free_typevars(p);
            if (dt->hasfreetypevars)
                dt->isconcretetype = 0;
        }
        if (istuple) {
            if (dt->isconcretetype)
                dt->isconcretetype = (jl_is_datatype(p) && ((jl_datatype_t*)p)->isconcretetype) ||
                    p == jl_bottom_type;
            if (dt->isdispatchtuple) {
                // a type-valued slot is a dispatch slot only in the egality form
                // `TypeEgal{T}` that `jl_inst_arg_tuple_type` produces; an equality
                // `Type{T}` slot also admits `==`-equal but non-egal arguments --
                // except `Type{Union{}}`, whose sole instance is the unique bottom
                // object (and which aliases the dispatch slot `typeof(Union{})`)
                dt->isdispatchtuple =
                    (jl_is_datatype(p) && ((!jl_is_kind(p) && ((jl_datatype_t*)p)->isconcretetype) ||
                     (p == (jl_value_t*)jl_typeofbottom_type))) ||
                    jl_is_typeegal(p) ||
                    (jl_is_typeeq(p) && jl_typeeq_T(p) == jl_bottom_type);
            }
        }
        if (jl_is_vararg(p))
            p = ((jl_vararg_t*)p)->T;
        else if (istuple && dt->has_concrete_subtype) {
            // tuple types like Tuple{:x} and Tuple{Union{}} cannot have instances
            if (p && !jl_is_type(p) && !jl_is_typevar(p))
                dt->has_concrete_subtype = 0;
            if (p == jl_bottom_type)
                dt->has_concrete_subtype = 0;
        }
        if (dt->maybe_subtype_of_cache) {
            dt->maybe_subtype_of_cache = !p || maybe_subtype_of_cache(p, istuple) || !jl_has_free_typevars(p);
        }
    }
    assert(dt->isconcretetype || dt->isdispatchtuple ? dt->maybe_subtype_of_cache : 1);
    dt->hash = typekey_hash(dt->name, jl_svec_data(dt->parameters), l, cacheable);
}

static int check_datatype_parameters(jl_typename_t *tn, jl_value_t **params, size_t np, int nothrow,
                                     jl_typestack_t *stack) JL_CANSAFEPOINT
{
    jl_value_t *wrapper = tn->wrapper;
    jl_value_t **bounds;
    JL_GC_PUSHARGS(bounds, np*2);
    int i = 0;
    while (jl_is_unionall(wrapper)) {
        jl_tvar_t *tv = ((jl_unionall_t*)wrapper)->var;
        bounds[i++] = tv->lb;
        bounds[i++] = tv->ub;
        wrapper = ((jl_unionall_t*)wrapper)->body;
    }
    assert(i == np*2);
    wrapper = tn->wrapper;
    for (i = 0; i < np; i++) {
        assert(jl_is_unionall(wrapper));
        jl_tvar_t *tv = ((jl_unionall_t*)wrapper)->var;
        if (!within_typevar(params[i], bounds[2*i], bounds[2*i+1])) {
            if (nothrow) {
                JL_GC_POP();
                return 1;
            }
            if (tv->lb != bounds[2*i] || tv->ub != bounds[2*i+1])
                // pass a new version of `tv` containing the instantiated bounds
                tv = jl_new_typevar(tv->name, bounds[2*i], bounds[2*i+1]);
            JL_GC_PUSH1(&tv);
            jl_type_error_rt(jl_symbol_name(tn->name), jl_symbol_name(tv->name), (jl_value_t*)tv, params[i]);
        }
        int j;
        for (j = 2*i + 2; j < 2*np; j++) {
            jl_value_t *bj = bounds[j];
            if (bj != (jl_value_t*)jl_any_type && bj != jl_bottom_type) {
                int isub = j & 1;
                // use different nothrow level for lb and ub substitution.
                // TODO: This assuming the top instantiation could only start with
                // `nothrow == 2` or `nothrow == 0`. If `nothrow` is initially set to 1
                // then we might miss some inner error, perhaps the normal path should
                // also follow this rule？
                jl_value_t *nb = substitute_var_(bj, tv, params[i], nothrow ? (isub ? 3 : 1) : 0, stack);
                if (nb == NULL) {
                    assert(nothrow);
                    JL_GC_POP();
                    return 1;
                }
                bounds[j] = nb;
            }
        }
        wrapper = ((jl_unionall_t*)wrapper)->body;
    }
    JL_GC_POP();
    return 0;
}

static jl_value_t *extract_wrapper(jl_value_t *t JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT JL_GLOBALLY_ROOTED
{
    t = jl_unwrap_unionall(t);
    if (jl_is_datatype(t))
        return ((jl_datatype_t*)t)->name->wrapper;
    if (jl_is_typeeq(t)) {
        // `Type{T}` and `Type{Union{S, T}}` can be equal to `Type`, but not e.g. `Type{Array{T}}`
        jl_value_t *T = jl_typeeq_T(t);
        return jl_is_typevar(T) || jl_is_uniontype(T) ? (jl_value_t*)jl_type_type : NULL;
    }
    if (jl_is_uniontype(t)) {
        jl_value_t *n1 = extract_wrapper(((jl_uniontype_t*)t)->a);
        jl_value_t *n2 = extract_wrapper(((jl_uniontype_t*)t)->b);
        // prefer the largest one: `Any`, then `Type`
        if (n1 == NULL || n2 == (jl_value_t*)jl_any_type)
            return n2;
        if (n2 == (jl_value_t*)jl_type_type && n1 != (jl_value_t*)jl_any_type)
            return n2;
        return n1;
    }
    if (jl_is_typevar(t))
        return extract_wrapper(((jl_tvar_t*)t)->ub);
    return NULL;
}

typedef struct {
    jl_value_t *var;
    int element; // whether `var` is an element of a tuple, or can become one with the whole type
} element_use_ctx_t;

// stops at a use of `var` as an invariant parameter
static int element_use_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    element_use_ctx_t *ctx = (element_use_ctx_t*)ctx_;
    if (jl_is_unionall(t) && (jl_value_t*)((jl_unionall_t*)t)->var == ctx->var)
        return -1; // shadowed
    if (t != ctx->var || (pos & (JL_WALK_LB | JL_WALK_UB)))
        return 0;
    ctx->element = 1;
    return (pos & JL_WALK_INVARIANT) != 0;
}

JL_TYPE_WALKER(element_use_walk, element_use_visit)

typedef struct {
    jl_value_t *body;
    jl_tvar_t *var;
    jl_typeenv_t *outer; // the variables of the `where`s directly around `body where var`
    int in_tuple; // whether the type in these `where`s is an element of a tuple
    int cov_count;
} may_substitute_ub_ctx_t;

// stops at a variable in the bound of `ctx->var` that may become diagonal if the bound replaces it
static int may_become_diagonal_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    may_substitute_ub_ctx_t *ctx = (may_substitute_ub_ctx_t*)ctx_;
    if (!jl_is_typevar(t) || (pos & JL_WALK_INVARIANT))
        return 0;
    if ((pos & (JL_WALK_LB | JL_WALK_UB)) && !(pos & JL_WALK_PARAM))
        return 0; // a whole bound isn't an element
    if (jl_is_concrete_type(((jl_tvar_t*)t)->ub))
        return 0; // it can only be concrete or `Union{}` anyway
    for (; binders != NULL; binders = binders->prev) {
        if ((jl_value_t*)binders->var == t)
            return 0;
    }
    element_use_ctx_t use = { t, 0 };
    if (element_use_walk(ctx->body, 0, NULL, &use))
        return 0; // never diagonal
    jl_typeenv_t *env = ctx->outer;
    while (env != NULL && (jl_value_t*)env->var != t)
        env = env->prev;
    if (env == NULL)
        return ctx->in_tuple; // it can also be used outside of the element. A parameter is invariant.
    return use.element;
}

JL_TYPE_WALKER(may_become_diagonal, may_become_diagonal_visit)

// stops at an occurrence of `var` that forbids the substitution
static int may_substitute_ub_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    may_substitute_ub_ctx_t *ctx = (may_substitute_ub_ctx_t*)ctx_;
    if (v == (jl_value_t*)ctx->var) {
        // treat as invariant inside vararg, for the sake of this algorithm. In a lower bound,
        // a larger type allows less: `Ref{Int}` is in `Ref{>:T} where T<:Real`, not in `Ref{>:Real}`
        if ((pos & (JL_WALK_INVARIANT | JL_WALK_LB)) || ((pos & JL_WALK_VARARG) && !jl_is_concrete_type(ctx->var->ub)))
            return 1;
        ctx->cov_count++;
        if (ctx->cov_count > 1 && !jl_is_concrete_type(ctx->var->ub))
            return 1;
        // `A` isn't diagonal in `Tuple{A,B} where {A,B<:A}`, but would be with `A` for `B`
        return !(pos & (JL_WALK_LB | JL_WALK_UB)) && may_become_diagonal(ctx->var->ub, 0, NULL, ctx);
    }
    if (jl_is_unionall(v) && ((jl_unionall_t*)v)->var == ctx->var)
        return -1; // shadowed
    return 0;
}

// Check whether `var` may be replaced with its upper bound `ub` in `v where var<:ub`
// Conditions:
//  * `var` does not appear in invariant position or in the lower bound of another variable
//  * `var` appears at most once (in covariant position) and not in a `Vararg`
//    unless the upper bound is concrete (diagonal rule)
//  * no variable in the upper bound becomes diagonal, if `var` appears outside of other bounds
JL_TYPE_WALKER(may_not_substitute_ub_walk, may_substitute_ub_visit)

static int may_substitute_ub(jl_value_t *v, jl_tvar_t *var, jl_typeenv_t *outer, int in_tuple) JL_NOTSAFEPOINT
{
    may_substitute_ub_ctx_t ctx = { v, var, outer, in_tuple, 0 };
    return !may_not_substitute_ub_walk(v, 0, NULL, &ctx);
}

// `outer` has the variables of the `where`s directly around `t`, and `in_tuple` is whether this is an
// element of a tuple, not a parameter of another type
static jl_value_t *normalize_unionalls(jl_value_t *t, int in_tuple, jl_typeenv_t *outer, jl_typestack_t *stack) JL_CANSAFEPOINT
{
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        jl_value_t *a = NULL;
        jl_value_t *b = NULL;
        JL_GC_PUSH2(&a, &b);
        in_tuple |= outer != NULL; // these `where`s can have an element that isn't in `u->a`
        a = normalize_unionalls(u->a, in_tuple, NULL, stack);
        b = normalize_unionalls(u->b, in_tuple, NULL, stack);
        if (a != u->a || b != u->b) {
            t = jl_new_struct(jl_uniontype_type, a, b);
        }
        JL_GC_POP();
    }
    else if (jl_is_typeeq(t)) {
        jl_typeeq_t *te = (jl_typeeq_t*)t;
        jl_value_t *T = normalize_unionalls(te->T, 0, NULL, stack);
        JL_GC_PUSH1(&T);
        if (T != te->T && jl_typeof(T) == jl_typeof(te->T))
            t = (jl_value_t*)jl_wrap_Type(T);
        JL_GC_POP();
    }
    else if (jl_is_typeegal(t)) {
        // `TypeEgal{T}` pins `T` by object identity: substituting a normalized
        // (`==`-equal but non-egal) rep would change which object the kind
        // claims its instance is
    }
    else if (jl_is_unionall(t)) {
        jl_unionall_t *u = (jl_unionall_t*)t;
        jl_typeenv_t inner = { u->var, NULL, outer };
        jl_value_t *body = normalize_unionalls(u->body, in_tuple, &inner, stack);
        JL_GC_PUSH2(&body, &t);
        if (body != u->body) {
            t = jl_new_unionall(u->var, body);
            u = (jl_unionall_t*)t;
        }

        if (u->var->lb == u->var->ub || may_substitute_ub(body, u->var, outer, in_tuple)) {
            body = (jl_value_t*)u;
            jl_typecache_state_t st = typecache_save();
            JL_TRY {
                jl_typeenv_t env = { u->var, u->var->ub, NULL };
                t = inst_type_w_(u->body, &env, stack, 1, 0);
            }
            JL_CATCH {
                typecache_restore(&st, 1);
                // just skip normalization
                // (may happen for bounds inconsistent with the wrapper's bounds)
            }
        }
        JL_GC_POP();
    }
    return t;
}

// used to expand an NTuple to a flat representation
static jl_value_t *jl_tupletype_fill(size_t n, jl_value_t *t, int check, int nothrow,
                                     jl_typestack_t *stack) JL_CANSAFEPOINT
{
    jl_value_t *p = NULL;
    JL_GC_PUSH1(&p);
    if (check) {
        // Since we are skipping making the Vararg and skipping checks later,
        // we inline the checks from jl_wrap_vararg here now
        if (!jl_valid_type_param(t)) {
            if (nothrow) {
                JL_GC_POP();
                return NULL;
            }
            jl_type_error_rt("Vararg", "type", (jl_value_t*)jl_type_type, t);
        }
        // jl_wrap_vararg sometimes simplifies the type, so we only do this 1 time, instead of for each n later
        t = normalize_unionalls(t, 1, NULL, stack);
        p = t;
        jl_value_t *tw = extract_wrapper(t);
        if (tw && t != tw && !jl_has_free_typevars(t) && jl_types_equal(t, tw))
            t = tw;
        p = t;
        check = 0; // remember that checks are already done now
    }
    p = (jl_value_t*)jl_svec_fill(n, t);
    p = inst_datatype_inner(jl_anytuple_type, (jl_svec_t*)p, jl_svec_data((jl_svec_t*)p), n, stack, check, nothrow);
    JL_GC_POP();
    return p;
}

static jl_value_t *_jl_instantiate_type_in_env(jl_value_t *ty, jl_unionall_t *env, jl_value_t **vals, jl_typeenv_t *prev, jl_typestack_t *stack) JL_CANSAFEPOINT;

// the number of instantiations of `tn` in progress on `stack`, up to `max`
static int typename_depth_on_stack(jl_typestack_t *stack, jl_typename_t *tn, int max) JL_NOTSAFEPOINT
{
    int depth = 0;
    while (stack != NULL && depth < max) {
        if (stack->tt && stack->tt->name == tn)
            depth++;
        stack = stack->prev;
    }
    return depth;
}

// is a definition still proving its supertype graph: are the field types of
// `primarydt` still being evaluated, or is `stack` draining a definition's `partial`
// list (`jl_reinstantiate_inner_types`, whose bottom frame is a primary type)?
static int definition_in_progress(jl_datatype_t *primarydt, jl_typestack_t *stack) JL_NOTSAFEPOINT
{
    if (primarydt->types == NULL)
        return 1;
    if (stack == NULL)
        return 0;
    while (stack->prev != NULL)
        stack = stack->prev;
    jl_datatype_t *tt = stack->tt;
    return tt != NULL && (jl_value_t*)tt == jl_unwrap_unionall(tt->name->wrapper);
}

// does `t` (a type or parameter value) mention an application of `tn`? Used to
// recognize self-referential definitions, whose supertype/field-type graph may
// have no finite materialization when the recursive applications are
// structurally increasing (issue #61347), and is refused instead.
static int typename_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *tn) JL_NOTSAFEPOINT
{
    return jl_is_datatype(t) && ((jl_datatype_t*)t)->name == (jl_typename_t*)tn;
}

JL_TYPE_WALKER(typename_walk, typename_visit)

static int typename_occurs_in(jl_value_t *t, jl_typename_t *tn) JL_NOTSAFEPOINT
{
    // n.b. free TypeVar bounds are not walked: materialized typevar bound
    // graphs may be cyclic
    return t != NULL && typename_walk(t, 0, NULL, tn);
}

// Does the supertype declaration `decl` of `tn` close a cycle of declarations
// on `stack`: is `tn` in progress, and does `decl` mention it or a typename
// instantiated since (`struct S{T} <: A{R{Tuple{T}}}` with
// `struct R{T} <: A{S{Tuple{T}}}`)?
static int super_cycle_on_stack(jl_typestack_t *stack, jl_typename_t *tn, jl_value_t *decl) JL_NOTSAFEPOINT
{
    if (!typename_depth_on_stack(stack, tn, 1))
        return 0;
    for (; stack != NULL; stack = stack->prev) {
        if (stack->tt == NULL)
            continue;
        if (typename_occurs_in(decl, stack->tt->name))
            return 1;
        if (stack->tt->name == tn)
            return 0;
    }
    return 0;
}

static jl_value_t *inst_datatype_complete(jl_datatype_t *ndt, jl_typestack_t *stack,
                                          int check, int nothrow, int cacheable, int defer) JL_CANSAFEPOINT;
static jl_value_t *inst_datatype_region(jl_datatype_t *ndt, jl_typestack_t *stack,
                                        int check, int nothrow, int low) JL_CANSAFEPOINT;

static jl_value_t *inst_datatype_inner(jl_datatype_t *dt, jl_svec_t *p, jl_value_t **iparams, size_t ntp,
                                       jl_typestack_t *stack, int check, int nothrow)
{
    jl_typestack_t top;
    jl_typename_t *tn = dt->name;
    int istuple = (tn == jl_tuple_typename);
    int isnamedtuple = (tn == jl_namedtuple_typename);

    // check if type cache will be applicable
    // n.b. for deferred instantiations, `cacheable` still controls the cache
    // lookup, hash computation and eager field/layout instantiation; only the
    // write side (cache insertion, global-root interning) is redirected below
    int cacheable = 1;
    if (istuple) {
        size_t i;
        for (i = 0; i < ntp; i++) {
            jl_value_t *pi = iparams[i];
            if (jl_is_vararg(pi) && !((jl_vararg_t*)pi)->T && jl_anytuple_type) {
                // normalize Tuple{..., Vararg} to Tuple{..., Vararg{Any}}, so the
                // two spellings are `===` (the replacement is globally rooted)
                pi = jl_tparam0(jl_anytuple_type);
                if (p)
                    jl_gc_write(p, iparams[i], jl_value_t, pi);
                else
                    iparams[i] = pi;
            }
            if (jl_is_vararg(pi) && jl_unwrap_vararg(pi) == jl_bottom_type) {
                jl_value_t *va1 = jl_unwrap_vararg_num(pi);
                if (va1 && jl_is_long(va1)) {
                    ssize_t nt = jl_unbox_long(va1);
                    if (nt == 0)
                        va1 = NULL;
                    else
                        pi = jl_bottom_type; // trigger errorf below
                }
                // This imposes an implicit constraint that va1==0,
                // so we keep the Vararg if it has a TypeVar
                if (va1 == NULL) {
                    p = NULL;
                    ntp -= 1;
                    assert(i == ntp);
                    break;
                }
            }
            if (pi == jl_bottom_type) {
                if (nothrow)
                    return NULL;
                jl_errorf("Tuple field type cannot be Union{}");
            }
            if (cacheable && !jl_is_concrete_type(pi))
                cacheable = 0;
        }
    }
    else {
        size_t i;
        for (i = 0; cacheable && i < ntp; i++)
            if (jl_has_free_typevars(iparams[i]))
                cacheable = 0;
    }
    // if applicable, check the cache first for a match
    jl_deferred_typecache_t *region = typecache_region_held();
    if (cacheable) {
        jl_value_t *lkup = (jl_value_t*)lookup_type(tn, iparams, ntp);
        if (lkup == NULL)
            lkup = lookup_deferred_type(region, tn, iparams, ntp);
        if (lkup != NULL)
            return lkup;
    }
    jl_datatype_t *ndt = NULL;
    jl_value_t *res = NULL;
    JL_GC_PUSH3(&p, &ndt, &res);
    // if some normalization might be needed, do that now
    if (check) {
        size_t i;
        for (i = 0; i < ntp; i++) {
            jl_value_t *pi = iparams[i];
            if (pi == jl_bottom_type)
                continue;
            if (jl_is_datatype(pi))
                continue;
            if (jl_is_vararg(pi))
                // This is already handled in jl_wrap_vararg instead
                continue;
            if (!cacheable && jl_has_free_typevars(pi))
                continue;
            // normalize types equal to wrappers
            jl_value_t *tw = extract_wrapper(pi);
            if (tw && tw != pi &&
                    !jl_has_free_typevars(pi) && jl_types_equal(pi, tw)) {
                if (p == NULL) {
                    // Normalize a copy rather than the caller's iparams: those
                    // may be the only root of values that are still in use.
                    p = jl_alloc_svec_uninit(ntp);
                    for (size_t k = 0; k < ntp; k++)
                        jl_gc_write_fresh(p, jl_svec_data(p)[k], jl_value_t, iparams[k]);
                    iparams = jl_svec_data(p);
                }
                jl_gc_write(p, iparams[i], jl_value_t, tw);
            }
        }
    }
    // then check the cache again, if applicable
    if (cacheable) {
        jl_value_t *lkup = (jl_value_t*)lookup_type(tn, iparams, ntp);
        if (lkup != NULL) {
            JL_GC_POP();
            return lkup;
        }
    }
    if (stack == NULL)
        stack = typecache_stack_held();
    jl_value_t *stack_lkup = lookup_type_stack(stack, dt, ntp, iparams);
    if (stack_lkup) {
        JL_GC_POP();
        return stack_lkup;
    }

    // check parameters against bounds in type definition
    // for whether this is even valid
    if (check && !istuple) {
        assert(ntp > 0);
        if (check_datatype_parameters(tn, iparams, ntp, nothrow, stack)) {
            JL_GC_POP();
            return NULL;
        }
    }
    else if (ntp == 0 && jl_emptytuple_type != NULL) {
        // empty tuple type case
        assert(istuple);
        JL_GC_POP();
        return (jl_value_t*)jl_emptytuple_type;
    }

    jl_value_t *last = iparams[ntp - 1];
    if (istuple && ntp > 0 && jl_is_vararg(last)) {
        // normalize Tuple{..., Vararg{Int, 3}} to Tuple{..., Int, Int, Int}
        jl_value_t *va = jl_unwrap_unionall(last);
        jl_value_t *va0 = jl_unwrap_vararg(va), *va1 = jl_unwrap_vararg_num(va);
        // return same `Tuple` object for types equal to it
        if (ntp == 1 && va0 == (jl_value_t*)jl_any_type && !va1) {
            JL_GC_POP();
            return (jl_value_t*)jl_anytuple_type;
        }
        if (va1 && jl_is_long(va1)) {
            ssize_t nt = jl_unbox_long(va1);
            assert(nt >= 0);
            if (nt == 0 || !jl_has_free_typevars(va0)) {
                if (ntp == 1) {
                    JL_GC_POP();
                    return jl_tupletype_fill(nt, va0, 0, 0, stack);
                }
                size_t i, l;
                p = jl_alloc_svec(ntp - 1 + nt);
                for (i = 0, l = ntp - 1; i < l; i++)
                    jl_svecset(p, i, iparams[i]);
                l = ntp - 1 + nt;
                for (; i < l; i++)
                    jl_svecset(p, i, va0);
                size_t np = jl_svec_len(p);
                jl_value_t **pp = jl_svec_data(p);
                jl_value_t *ndt = inst_datatype_inner(jl_anytuple_type, p, pp, np, stack, check, nothrow);
                JL_GC_POP();
                return ndt;
            }
        }
    }

    if (p == NULL) {
        // slots in iparams are untracked by the GC static analyzer so it won't
        // complain, but this is used as rooting storage for normalized types
        // below so it must be rooted properly by the GC
        p = jl_alloc_svec_uninit(ntp);
        for (size_t i = 0; i < ntp; i++) {
            jl_gc_write_fresh(p, jl_svec_data(p)[i], jl_value_t, iparams[i]);
        }
        iparams = jl_svec_data(p);
    }
    assert(jl_is_svec(p) && iparams == jl_svec_data(p));

    // try to simplify some type parameters
    if (check) {
        int changed = 0, closed = 0;
        if (istuple) // normalization might change Tuple's cacheable status
            cacheable = 1;
        size_t i;
        for (i = 0; i < ntp; i++) {
            jl_value_t *pi = iparams[i];
            jl_value_t *newp = normalize_unionalls(pi, istuple, NULL, stack);
            if (newp != pi) {
                // normalization can remove free typevars, e.g. `T` from `Union{S,T} where S`,
                // which is `Any`
                if (!istuple && !cacheable && jl_has_free_typevars(pi) && !jl_has_free_typevars(newp))
                    closed = 1;
                jl_gc_write(p, iparams[i], jl_value_t, newp);
                changed = 1;
            }
            if (istuple && cacheable && !jl_is_concrete_type(newp))
                cacheable = 0;
        }
        if (closed) {
            // Now this type may be cacheable, and what was skipped above for a parameter
            // with free typevars (normalization to a wrapper and the check of its bounds)
            // applies, so start again with the new parameters.
            jl_value_t *t = inst_datatype_inner(dt, NULL, iparams, ntp, stack, 1, nothrow);
            JL_GC_POP();
            return t;
        }
        if (changed) {
            // If this changed something, we need to check the cache again, in
            // case we missed the match earlier before the normalizations
            //
            // e.g. return inst_datatype_inner(dt, p, iparams, ntp, stack, 0);
            if (cacheable) {
                jl_value_t *lkup = (jl_value_t*)lookup_type(tn, iparams, ntp);
                if (lkup == NULL)
                    lkup = lookup_deferred_type(region, tn, iparams, ntp);
                if (lkup != NULL) {
                    JL_GC_POP();
                    return lkup;
                }
            }
            jl_value_t *stack_lkup = lookup_type_stack(stack, dt, ntp, iparams);
            if (stack_lkup) {
                JL_GC_POP();
                return stack_lkup;
            }
        }
    }

    // the level of the unfinished types the parameters mention (see
    // `region_finish`), or of its typename, a typegroup's member; one that
    // depends on a typegroup (`defer`) is made without its layout
    int low = REGION_NONE;
    if (cacheable && region != NULL && !region_clean(region)) {
        void *v = ptrhash_get(&region->pending, tn);
        if (v != HT_NOTFOUND)
            low = region_decode_level(v);
        low = region_low(region, (jl_value_t*)p, low);
    }
    int defer = low == 0;

    // try to reduce duplication in objects (if the caller didn't already check) by
    // comparing them against a list of objects already known to be globally rooted and
    // swapping them as possible
    if (check && jl_global_roots_list != NULL) {
        for (size_t i = 0; i < ntp; i++) {
            jl_value_t *pi = iparams[i];
            if (cacheable || !jl_has_free_typevars(pi)) {
                pi = jl_as_global_root(pi, cacheable && low == REGION_NONE && !region_waits(region));
                if (pi != NULL) {
                    jl_gc_write(p, iparams[i], jl_value_t, pi);
                }
            }
        }
    }

    ndt = jl_new_uninitialized_datatype();

    // create and initialize new type
    ndt->isprimitivetype = dt->isprimitivetype;
    // Usually dt won't have ismutationfree set at this point, but it is
    // overridden for `Type`, which we handle here.
    ndt->ismutationfree = dt->ismutationfree;
    jl_gc_write(ndt, ndt->name, jl_typename_t, tn);
    jl_atomic_store_relaxed(&ndt->super, NULL);
    jl_gc_write(ndt, ndt->parameters, jl_svec_t, p);
    ndt->types = NULL; // to be filled in below
    int invalid = 0;
    if (istuple) {
        jl_gc_write(ndt, ndt->types, jl_svec_t, p); // TODO: this may need to filter out certain types
    }
    else if (isnamedtuple) {
        jl_value_t *names_tup = jl_svecref(p, 0);
        jl_value_t *values_tt = jl_svecref(p, 1);
        if (!jl_has_free_typevars(names_tup) && !jl_has_free_typevars(values_tt)) {
            if (!jl_is_tuple(names_tup)) {
                if (!nothrow)
                    jl_type_error_rt("NamedTuple", "names", (jl_value_t*)jl_anytuple_type, names_tup);
                invalid = 1;
            }
            size_t nf = jl_nfields(names_tup);
            for (size_t i = 0; i < nf; i++) {
                jl_value_t *ni = jl_fieldref(names_tup, i);
                if (!jl_is_symbol(ni)) {
                    if (!nothrow)
                        jl_type_error_rt("NamedTuple", "name", (jl_value_t*)jl_symbol_type, ni);
                    invalid = 1; break;
                }
                for (size_t j = 0; j < i; j++) {
                    if (ni == jl_fieldref_noalloc(names_tup, j)) {
                        if (!nothrow)
                            jl_errorf("duplicate field name in NamedTuple: \"%s\" is not unique", jl_symbol_name((jl_sym_t*)ni));
                        invalid = 1; break;
                    }
                }
                if (invalid) break;
            }
            if (values_tt == jl_bottom_type && nf > 0) {
                jl_gc_write(ndt, ndt->types, jl_svec_t, jl_svec_fill(nf, jl_bottom_type));
            }
            else {
                if (!jl_is_datatype(values_tt)) {
                    // reachable for `NamedTuple{(), Union{}}`, e.g. from type intersection
                    if (!nothrow)
                        jl_error("NamedTuple field type must be a tuple datatype");
                    invalid = 1;
                }
                else {
                    if (jl_is_va_tuple((jl_datatype_t*)values_tt) || jl_nparams(values_tt) != nf) {
                        if (!nothrow)
                            jl_error("NamedTuple names and field types must have matching lengths");
                        invalid = 1;
                    }
                    jl_gc_write(ndt, ndt->types, jl_svec_t, ((jl_datatype_t*)values_tt)->parameters);
                }
            }
        }
        else {
            ndt->types = jl_emptysvec; // XXX: this is essentially always incorrect
        }
    }
    else if (tn == jl_genericmemoryref_typename || tn == jl_genericmemory_typename) {
        jl_value_t *isatomic = jl_svecref(p, 0);
        if (!jl_is_typevar(isatomic) && !jl_is_symbol(isatomic)) {
            if (!nothrow)
                jl_type_error_rt("GenericMemory", "isatomic parameter", (jl_value_t*)jl_symbol_type, isatomic);
            invalid = 1;
        }
        jl_value_t *addrspace = jl_svecref(p, 2);
        if (!jl_is_typevar(addrspace) && !jl_is_addrspace(addrspace)) {
            if (!nothrow)
                jl_type_error_rt("GenericMemory", "addrspace parameter", (jl_value_t*)jl_addrspace_type, addrspace);
            invalid = 1;
        }
    }

    if (nothrow && invalid) {
        JL_GC_POP();
        return NULL;
    }
    jl_precompute_memoized_dt(ndt, cacheable);
    // associate these parameters with the new type on
    // the stack, in case one of its field types references it.
    top.tt = (jl_datatype_t*)ndt;
    top.prev = stack;
    stack = &top;
    if (cacheable)
        res = inst_datatype_region(ndt, stack, check, nothrow, low);
    else
        res = inst_datatype_complete(ndt, stack, check, nothrow, cacheable, defer);
    JL_GC_POP();
    return res;
}

// Complete the cacheable `ndt` under `typecache_lock`, as a frame of the
// current region (`typecache_region`), or of a new one if there is none.
// `low` is the level of what its parameters mention
static jl_value_t *inst_datatype_region(jl_datatype_t *ndt, jl_typestack_t *stack,
                                        int check, int nothrow, int low)
{
    int defer = low == 0;
    jl_value_t *res = NULL;
    JL_GC_PUSH1(&res);
    // acquire the write lock now that we know we need a new object
    // since we're going to immediately leak it globally via the instantiation stack
    jl_typecache_lock();
    jl_deferred_typecache_t local;
    region_init(&local);
    // lend the stack and the region to what is nested in this region: lazy
    // supertypes and field types, and every instantiation that starts without a
    // stack (`typecache_stack_held`); every exit takes them back, except if the
    // handler below does not run (see `region_pop_frame`)
    jl_typestack_t *saved = typecache_stack;
    // a nested region continues the stack it replaces (every instantiation
    // hands over its stack), so lazy supertypes still see the outer types
    assert(typestack_extends(stack, saved));
    jl_deferred_typecache_t *region = typecache_region ? typecache_region : &local;
    assert(region != &local || local.list == NULL || jl_array_nrows(local.list) == 0);
    size_t mark = region->lows.len;
    arraylist_push(&region->frames, ndt);
    int level = region->frames.len;
    // what mentions the frame also waits for what its parameters mention
    if (!region_clean(region))
        ptrhash_put(&region->pending, ndt, region_encode(low < level ? low : level));
    typecache_stack = stack;
    typecache_region = region;
    volatile int done = 0;
    JL_TRY {
        res = inst_datatype_complete(ndt, stack, check, nothrow, 1, defer);
        region_pop_frame(region, level);
        done = 1;
        if (res == (jl_value_t*)ndt) {
            region_finish(region, ndt, level, mark);
        }
        else { // a `nothrow` failure, or a duplicate of a cached type: what mentions it goes with it
            typecache_stack = saved;
            region_fail(region, mark, level, NULL);
        }
        region_pop(region, level);
    }
    JL_CATCH {
        if (!done)
            region_pop_frame(region, level);
        typecache_stack = saved;
        region_fail(region, mark, level, jl_current_exception(jl_current_task));
        region_pop(region, level);
        typecache_region = region == &local ? NULL : region;
        region_free(&local);
        jl_rethrow();
    }
    typecache_stack = saved;
    typecache_region = region == &local ? NULL : region;
    assert(local.lows.len == 0);
    region_free(&local);
    JL_UNLOCK(&typecache_lock); // Might GC
    JL_GC_POP();
    return res;
}

// the supertype declaration of `primarydt`, the definition of `ndt`, at its parameters
static jl_value_t *inst_declared_super(jl_datatype_t *primarydt, jl_datatype_t *ndt, jl_typestack_t *stack,
                                       int nothrow) JL_CANSAFEPOINT
{
    size_t nparams = jl_svec_len(primarydt->parameters), pi;
    jl_typeenv_t *penv = (jl_typeenv_t*)alloca(nparams * sizeof(jl_typeenv_t));
    for (pi = 0; pi < nparams; pi++) {
        penv[pi].var = (jl_tvar_t*)jl_svecref(primarydt->parameters, pi);
        penv[pi].val = jl_svecref(ndt->parameters, pi);
        penv[pi].prev = pi == 0 ? NULL : &penv[pi - 1];
    }
    return inst_type_w_((jl_value_t*)jl_atomic_load_relaxed(&primarydt->super), nparams == 0 ? NULL : &penv[nparams - 1],
                        stack, 1, nothrow);
}

// Whether computing the supertype of an instantiation of `dt` can begin a type with fields. It
// only begins the supertypes themselves if each of their parameters is one of `dt` or has no free
// typevars
static int super_applies_types(jl_datatype_t *dt) JL_CANSAFEPOINT
{
    while (dt != jl_any_type) {
        dt = jl_get_super(dt);
        if (dt == NULL)
            return 1;
        for (size_t i = 0; i < jl_nparams(dt); i++) {
            jl_value_t *p = jl_tparam(dt, i);
            if (!jl_is_typevar(p) && jl_has_free_typevars(p))
                return 1;
        }
    }
    return 0;
}

// Compute the supertype of `ndt`, on top of `stack`, and set it. If it mentions an uncommitted
// type, it waits for that in the region instead. Returns NULL for a `nothrow` failure
static jl_value_t *inst_super(jl_datatype_t *primarydt, jl_datatype_t *ndt, jl_typestack_t *stack,
                              int nothrow) JL_CANSAFEPOINT
{
    jl_typecache_lock();
    jl_deferred_typecache_t local, *r = typecache_region;
    if (r == NULL) {
        region_init(&local);
        typecache_region = r = &local;
    }
    jl_typecache_state_t st = typecache_save();
    jl_typestack_t *saved = st.stack;
    assert(typestack_extends(stack, saved));
    typecache_stack = stack;
    int late = region_late_begin(r);
    size_t mark = r->lows.len;
    jl_value_t *super = NULL;
    JL_GC_PUSH1(&super);
    JL_TRY {
        super = inst_declared_super(primarydt, ndt, stack, nothrow);
        typecache_stack = saved;
        if (super != NULL && !region_hold_write(r, ndt, super)) {
            // concurrent first queries compute equal values; the compare-and-swap
            // keeps a single winner
            jl_datatype_t *unset = NULL;
            jl_gc_wb(ndt, (void*)&ndt->super, super);
            if (!jl_atomic_cmpswap(&ndt->super, &unset, (jl_datatype_t*)super))
                super = (jl_value_t*)unset;
        }
        if (late)
            region_late_end(r, mark);
        if (r == &local)
            jl_typecache_region_layouts(r);
    }
    JL_CATCH {
        typecache_restore(&st, 0);
        if (late)
            region_fail(r, mark, r->frames.len, jl_current_exception(jl_current_task));
        if (r == &local)
            jl_typecache_region_end(r, 0);
        jl_rethrow();
    }
    if (r == &local)
        jl_typecache_region_end(r, 1);
    else
        JL_UNLOCK(&typecache_lock);
    JL_GC_POP();
    return super;
}

static int distinct_free_typevar_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *env) JL_NOTSAFEPOINT
{
    if (jl_is_known_closed(v))
        return -1;
    if (jl_is_typevar(v) && !typeenv_has(binders, (jl_tvar_t*)v)) {
        arraylist_t *vars = (arraylist_t*)env;
        for (size_t i = 0; i < vars->len; i++) {
            if (vars->items[i] == (void*)v)
                return 0;
        }
        arraylist_push(vars, v);
    }
    return 0;
}

JL_TYPE_WALKER(distinct_free_typevars_walk, distinct_free_typevar_visit)

// Do `a` and `b` differ only in what their free typevars are? `avars` are those of `a`, each
// once, in the order in which they occur. Their bounds don't count: they may differ, too.
static int types_equiv_renamed(jl_value_t *a, arraylist_t *avars, jl_value_t *b) JL_NOTSAFEPOINT
{
    int equiv = 0;
    size_t i, n = avars->len;
    arraylist_t bvars;
    arraylist_new(&bvars, 0);
    distinct_free_typevars_walk(b, 0, NULL, &bvars);
    if (bvars.len == n) {
        jl_typeenv_t *env = (jl_typeenv_t*)alloca(n * sizeof(jl_typeenv_t));
        for (i = 0; i < n; i++) {
            env[i].var = (jl_tvar_t*)avars->items[i];
            env[i].val = (jl_value_t*)bvars.items[i];
            env[i].prev = i == 0 ? NULL : &env[i - 1];
        }
        equiv = jl_types_struct_equiv_env(a, b, n == 0 ? NULL : &env[n - 1]);
    }
    arraylist_free(&bvars);
    return equiv;
}

// Is there a type on `stack` that differs from `dt` only in what its free typevars are? Then
// computing the supertype of `dt` would repeat what is in progress already. A type without free
// typevars ends the search: `lookup_type_stack` finds that one from now on, so what was begun
// before it isn't repeated (and that may be the field types, not the supertype).
static int renamed_type_on_stack(jl_typestack_t *stack, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    int found = 0;
    arraylist_t vars;
    arraylist_new(&vars, 0);
    for (; stack != NULL && !found; stack = stack->prev) {
        jl_datatype_t *tt = stack->tt;
        if (tt != NULL && !tt->hasfreetypevars)
            break;
        if (tt == NULL || tt->name != dt->name)
            continue;
        if (vars.len == 0)
            distinct_free_typevars_walk((jl_value_t*)dt, 0, NULL, &vars);
        found = types_equiv_renamed((jl_value_t*)dt, &vars, (jl_value_t*)tt);
    }
    arraylist_free(&vars);
    return found;
}

// Finish `ndt`, which has its name, parameters and memoized flags and sits on
// top of `stack`: look the key up once more under `typecache_lock` (it was
// taken for a cacheable, non-deferred type), then compute the layout, the
// supertype and the field types, and publish. The lookup compares keys by
// subtyping, which may compute a lazy supertype whose instantiation reaches
// the key of `ndt` itself; it finds `ndt` on the stack (`typecache_stack`).
// Returns the cached type if one exists, NULL for a `nothrow` failure, else `ndt`
static jl_value_t *inst_datatype_complete(jl_datatype_t *ndt, jl_typestack_t *stack,
                                          int check, int nothrow, int cacheable, int defer)
{
    jl_typename_t *tn = ndt->name;
    int istuple = (tn == jl_tuple_typename);
    int isnamedtuple = (tn == jl_namedtuple_typename);
    jl_deferred_typecache_t *region = cacheable ? typecache_region : NULL;
    // from the lookup on: that can already begin types that mention `ndt`
    int late = cacheable && region_late_begin(region);
    size_t mark = cacheable ? region->lows.len : 0;
    if (cacheable) {
        jl_svec_t *p = ndt->parameters;
        jl_value_t *lkup = defer ? NULL : (jl_value_t*)lookup_type(tn, jl_svec_data(p), jl_svec_len(p));
        if (lkup == NULL)
            lkup = lookup_deferred_type(region, tn, jl_svec_data(p), jl_svec_len(p));
        if (lkup)
            return lkup;
    }
    jl_datatype_t *primarydt = ((jl_datatype_t*)jl_unwrap_unionall(tn->wrapper));
    // for deferred instantiations, the layout is computed at publication:
    // the group's types are still incomplete here, and computing it now
    // would bake in wrong assumptions (cf. #40050)
    if (primarydt->layout && !defer)
        jl_compute_field_offsets(ndt);

    // A supertype declaration that applies the type being defined at structurally
    // increasing parameters (issue #61347, e.g. `struct S{T} <: A{S{Tuple{T}}} end`),
    // directly or through other declarations, has an infinite supertype graph. Until the
    // definition has its field types and has instantiated its template levels, the
    // declaration is refused once the typename is this deep on the stack, which a finite
    // graph does not reach. Any later graph substitutes into a finite one, so it is not
    // counted.
    // Same-parameter self-references never get here (`lookup_type_stack` ties that knot).
    // the supertype declaration is still being evaluated: the definition fills in the
    // supertypes of the types made meanwhile when it completes (`partial`)
    int super_pending = jl_atomic_load_relaxed(&primarydt->super) == NULL;
    if (istuple || isnamedtuple) {
        jl_atomic_store_relaxed(&ndt->super, jl_any_type);
    }
    else if (!super_pending && !check) {
        // Only the copies that `jl_rename_unionall` makes for subtyping and intersection get
        // here without `check`. Their supertype is seldom needed, and making it looks up the
        // types in it by comparing, which may rename again, without end. So leave it unset:
        // `jl_datatype_compute_super` fills it in on demand.
    }
    else if (!super_pending && !cacheable && renamed_type_on_stack(stack->prev, ndt)) {
        // The supertype of `W{A,B}` in `abstract type W{A,B} <: Ref{W{B}} end` contains
        // `W{B,C}`, that of `W{B,C}` contains `W{C,D}`, and so on, each with another
        // typevar. This would not end, and only repeats what is on the stack already, so
        // leave it unset, too.
    }
    else if (!super_pending) {
        if (super_cycle_on_stack(stack->prev, tn, (jl_value_t*)jl_atomic_load_relaxed(&primarydt->super)) &&
                typename_depth_on_stack(stack->prev, tn, 64) == 64 && definition_in_progress(primarydt, stack)) {
            if (nothrow)
                return NULL;
            jl_errorf("supertype declaration of %s applies it at structurally increasing parameters, "
                      "so its supertypes cannot be instantiated", jl_symbol_name(tn->name));
        }
        // from the declaration, not from the template that is applied: it may be
        // loaded from an image, with its supertype unset
        if (!cacheable && super_applies_types(primarydt)) {
            if (inst_super(primarydt, ndt, stack, nothrow) == NULL)
                return NULL;
        }
        else {
            jl_value_t *super = inst_declared_super(primarydt, ndt, stack, nothrow);
            if (nothrow && super == NULL)
                return NULL;
            // on the lent stack, a cacheable `ndt` is never given one lazily meanwhile
            // (`jl_datatype_compute_super`); one that is not may be, and ours replaces it
            assert(!cacheable || jl_atomic_load_relaxed(&ndt->super) == NULL);
            jl_gc_write_atomic(ndt, ndt->super, jl_datatype_t, (jl_datatype_t*)super, release);
        }
    }
    if (late)
        region_late_end(region, mark);
    jl_svec_t *ftypes = primarydt->types;
    // `partial` is drained only when the definition completes, so a type made
    // afterwards never goes there, even from a template whose supertype is
    // unset: its supertype and field types are computed lazily
    if (ftypes == NULL || super_pending) {
        // in the process of creating this type definition:
        // need to instantiate the super and types fields later
        if (tn->partial == NULL) {
            jl_gc_write(tn, tn->partial, jl_array_t, jl_alloc_vec_any(0));
        }
        jl_array_ptr_1d_push(tn->partial, (jl_value_t*)ndt);
    }
    else if (!isnamedtuple && !istuple) {
        assert(ftypes != jl_emptysvec || jl_field_names(ndt) == jl_emptysvec);
        assert(ftypes == jl_emptysvec || !ndt->name->abstract);
        if (ftypes == jl_emptysvec) {
            jl_publish_fieldtypes(ndt, ftypes);
        }
        else if (cacheable && region->late_level == -1) { // else `region_late_end` does this
            // recursively instantiate the types of the fields, also from the declaration
            // and with the normalized parameters of `ndt`: the field types of the
            // template, or the parameters as they were given, may lead to another layout.
            // A lazy query does not publish the field types of a frame
            // (`region_hold_write`), so this sets them
            jl_publish_fieldtypes(ndt, inst_fieldtypes(ndt, stack, cacheable && !defer, NULL));
        }
    }

    // the caller publishes a cacheable result (`region_finish`)
    return (jl_value_t*)ndt;
}

static jl_value_t *jl_apply_tuple_type_v_(jl_value_t **p, size_t np, jl_svec_t *params, int check)
{
    return inst_datatype_inner(jl_anytuple_type, params, p, np, NULL, check, 0);
}

JL_DLLEXPORT jl_value_t *jl_apply_tuple_type(jl_svec_t *params, int check)
{
    return jl_apply_tuple_type_v_(jl_svec_data(params), jl_svec_len(params), params, check);
}

JL_DLLEXPORT jl_value_t *jl_apply_tuple_type_v(jl_value_t **p, size_t np)
{
    return jl_apply_tuple_type_v_(p, np, NULL, 1);
}

jl_tupletype_t *jl_lookup_arg_tuple_type(jl_value_t *arg1, jl_value_t **args, size_t nargs, int leaf)
{
    return (jl_datatype_t*)lookup_typevalue(jl_tuple_typename, arg1, args, nargs, leaf);
}

jl_tupletype_t *jl_inst_arg_tuple_type(jl_value_t *arg1, jl_value_t **args, size_t nargs, int leaf)
{
    jl_tupletype_t *tt = (jl_datatype_t*)lookup_typevalue(jl_tuple_typename, arg1, args, nargs, leaf);
    if (tt == NULL) {
        size_t i;
        jl_svec_t *params = jl_alloc_svec(nargs);
        JL_GC_PUSH1(&params);
        for (i = 0; i < nargs; i++) {
            jl_value_t *ai = (i == 0 ? arg1 : args[i - 1]);
            if (leaf && jl_is_type(ai)) {
                // key the dispatch cache on the type value by egality, so `==`-equal
                // but non-egal type objects get distinct entries (#61323). If `ai`
                // has free type vars this will not be a valid (concrete) type, but
                // the key still binds static parameters (#61242).
                // TODO: it would be really nice to only dispatch and cache
                // those as `jl_typeof(ai)`, but that will require some
                // redesign of the caching logic.
                ai = jl_wrap_TypeEgal(ai);
            }
            else {
                ai = jl_typeof(ai);
            }
            jl_svecset(params, i, ai);
        }
        tt = (jl_datatype_t*)inst_datatype_inner(jl_anytuple_type, params, jl_svec_data(params), nargs, NULL, 1, 0);
        JL_GC_POP();
    }
    return tt;
}

// Instantiate the field types `p` in `env`. One whose instantiation throws is
// `Union{}`, and sets `*failed` if given
static jl_svec_t *inst_ftypes(jl_svec_t *p, jl_typeenv_t *env, jl_typestack_t *stack, int cacheable, int *failed)
{
    size_t i;
    size_t lp = jl_svec_len(p);
    jl_svec_t *np = jl_alloc_svec(lp);
    jl_value_t *pi = NULL;
    JL_GC_PUSH2(&np, &pi);
    jl_deferred_typecache_t *region = typecache_region_held();
    for (i = 0; i < lp; i++) {
        pi = jl_svecref(p, i);
        jl_typecache_state_t st = typecache_save();
        JL_TRY {
            pi = inst_type_w_(pi, env, stack, 1, 0);
            if (!jl_is_type(pi) && !jl_is_typevar(pi)) {
                pi = jl_bottom_type;
            }
        }
        JL_CATCH {
            typecache_restore(&st, 1);
            pi = jl_bottom_type;
            if (failed)
                *failed = 1;
        }
        // one that mentions a type that may still fail is not made a global root
        int root = cacheable && (region == NULL || region_clean(region) ||
                                 (!region_waits(region) && region_low(region, pi, REGION_NONE) == REGION_NONE));
        jl_value_t *globalpi = jl_as_global_root(pi, root);
        jl_svecset(np, i, globalpi ? globalpi : pi);
    }
    JL_GC_POP();
    return np;
}

static jl_value_t *inst_tuple_w_(jl_value_t *t, jl_typeenv_t *env, jl_typestack_t *stack, int check, int nothrow) JL_CANSAFEPOINT
{
    jl_datatype_t *tt = (jl_datatype_t*)t;
    jl_svec_t *tp = tt->parameters;
    size_t ntp = jl_svec_len(tp);
    // Instantiate Tuple{Vararg{T,N}} where T is fixed and N is known, such as Dims{3}
    // And avoiding allocating the intermediate steps
    // Note this does not instantiate Tuple{Vararg{Int,3}}; that's done in inst_datatype_inner
    // Note this does not instantiate NTuple{N,T}, since it is unnecessary and inefficient to expand that now
    if (jl_is_va_tuple(tt) && ntp == 1) {
        // If this is a Tuple{Vararg{T,N}} with known N and T, expand it to
        // a fixed-length tuple
        jl_value_t *T=NULL, *N=NULL;
        jl_value_t *va = jl_tparam0(tt);
        jl_value_t *ttT = jl_unwrap_vararg(va);
        jl_value_t *ttN = jl_unwrap_vararg_num(va);
        jl_typeenv_t *e = env;
        while (e != NULL) {
            // an inner binding of a variable shadows the outer ones
            if ((jl_value_t*)e->var == ttT)
                T = T ? T : e->val;
            else if ((jl_value_t*)e->var == ttN)
                N = N ? N : e->val;
            e = e->prev;
        }
        if (T != NULL && N != NULL && jl_is_long(N)) { // TODO: && !jl_has_free_typevars(T) to match inst_datatype_inner, or even && jl_is_concrete_type(T)
            // Since this is skipping jl_wrap_vararg, we inline the checks from it here
            ssize_t nt = jl_unbox_long(N);
            if (nt >= 0)
                return jl_tupletype_fill(nt, T, check, nothrow, stack);
            if (nothrow)
                return NULL;
            jl_errorf("Vararg length is negative: %zd", nt);
        }
    }
    jl_value_t **iparams;
    int onstack = ntp < jl_page_size/sizeof(jl_value_t*);
    JL_GC_PUSHARGS(iparams, onstack ? ntp : 1);
    jl_svec_t *ip_heap = NULL;
    if (!onstack) {
        ip_heap = jl_alloc_svec(ntp);
        iparams[0] = (jl_value_t*)ip_heap;
        iparams = jl_svec_data(ip_heap);
    }
    int i, bound = 0;
    for (i = 0; i < ntp; i++) {
        jl_value_t *elt = jl_svecref(tp, i);
        jl_value_t *pi = inst_type_w_(elt, env, stack, check, nothrow);
        if (pi == NULL) {
            assert(nothrow);
            if (nothrow == 1 || (i == ntp-1 && jl_is_vararg(elt))) {
                t = NULL;
                break;
            }
            else {
                pi = jl_bottom_type;
            }
        }
        if (ip_heap)
            jl_gc_write(ip_heap, iparams[i], jl_value_t, pi);
        else
            iparams[i] = pi;
        bound |= (pi != elt);
    }
    if (t != NULL && bound)
        t = inst_datatype_inner(tt, ip_heap, iparams, ntp, stack, check, nothrow);
    JL_GC_POP();
    return t;
}

// Would the variable of `ua` capture one that is free in the values which `env` puts into its
// body? `S{B}` in the definition of `S{A,B}` puts `B` for `A` into `S{A,B} where B`, whose
// own `B` is the same variable.
static int unionall_captures(jl_unionall_t *ua, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    for (; env != NULL; env = env->prev) {
        if (env->var != ua->var && jl_has_typevar(env->val, ua->var) && jl_has_typevar(ua->body, env->var))
            return 1;
    }
    return 0;
}

// Whether `env` replaces a member of the union `t`, or `t` itself, by a value that isn't a type
static int has_value_member(jl_value_t *t, jl_typeenv_t *env) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(t))
        return has_value_member(((jl_uniontype_t*)t)->a, env) || has_value_member(((jl_uniontype_t*)t)->b, env);
    for (; jl_is_typevar(t) && env != NULL; env = env->prev) {
        if (env->var == (jl_tvar_t*)t)
            return !jl_is_typevar_bound(env->val);
    }
    return 0;
}

// Instantiate the bounds of a type variable. Return 0 if a bound is invalid and can't be replaced,
// and 2 if `Union{}` replaced an invalid upper bound.
static int inst_bounds(jl_value_t **lb, jl_value_t **ub, jl_typeenv_t *env, jl_typestack_t *stack, int check, int nothrow) JL_CANSAFEPOINT
{
    // set nothrow <= 1 to ensure lb's accuracy.
    *lb = inst_type_w_(*lb, env, stack, check, nothrow ? 1 : 0);
    int badlb = nothrow && (*lb == NULL || !jl_is_typevar_bound(*lb));
    if (badlb) {
        if (nothrow != 2)
            return 0;
        *lb = jl_bottom_type;
    }
    if (nothrow == 2 && (*lb == jl_bottom_type || jl_has_free_typevars(*lb)) && has_value_member(*ub, env)) {
        // The type variable can also have that value, and so can a variable in the lower bound.
        *ub = (jl_value_t*)jl_any_type;
        return 1;
    }
    *ub = inst_type_w_(*ub, env, stack, check, nothrow);
    if (nothrow && (*ub == NULL || !jl_is_typevar_bound(*ub))) {
        if (*lb != jl_bottom_type || nothrow == 3)
            return 0;
        // only `Union{}` is below another invalid bound
        *ub = jl_bottom_type;
        if (!badlb)
            return 2;
    }
    if (badlb) {
        // `Union{}` isn't above an invalid bound, so it must not become the only type that is left,
        // not even when another type variable in `ub` is replaced later.
        if (*ub == jl_bottom_type)
            return 0;
        if (jl_has_free_typevars(*ub))
            *ub = (jl_value_t*)jl_any_type;
    }
    return 1;
}

// Does the value of `v` matter in `t` outside of the elements of tuples?
static int typevar_beyond_elements_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *v) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)v)
        return (pos & (JL_WALK_INVARIANT | JL_WALK_LB)) != 0;
    if (jl_is_unionall(t) && ((jl_unionall_t*)t)->var == (jl_tvar_t*)v)
        return -1; // shadowed
    return jl_is_datatype(t) && !((jl_datatype_t*)t)->hasfreetypevars ? -1 : 0;
}

JL_TYPE_WALKER(typevar_beyond_elements, typevar_beyond_elements_visit)

// The var of `ua` gets the bounds `lb` and `ub`. Would only this make it diagonal? `Tuple{A,A}
// where A>:V` is `Tuple{Any,Any}`, whatever `V` is (issue #26453), but `Tuple{A,A} where A>:Int`
// isn't. So with `Int` for `V`, `A` has to be replaced by its upper bound, which gives an equal
// type if it only occurs in elements. Vars in the upper bound could become diagonal by that, so
// then, `A` stays.
static int becomes_diagonal(jl_unionall_t *ua, jl_value_t *lb, jl_value_t *ub) JL_NOTSAFEPOINT
{
    return lb != ua->var->lb && is_leaf_bound(lb) && !is_leaf_bound(ua->var->lb) && !jl_has_free_typevars(ub) &&
        jl_has_typevar(ua->body, ua->var) && !typevar_beyond_elements(ua->body, 0, NULL, ua->var);
}

// `nothrow` means that when type checking fails, the type instantiation should
// return `NULL` instead of immediately throwing an error. If `nothrow` == 2 then
// we further assume that the imprecise instantiation for non invariant parameters
// is acceptable, and inner error (`NULL`) would be ignored. This includes an invalid
// lower bound of a type variable, which `subtype` can match, but no type can express.
// `nothrow` == 3 is for the upper bounds that parameters are checked against. It only ignores
// invalid members of a `Union`: a larger bound would allow types that can't exist.
static jl_value_t *inst_type_w_(jl_value_t *t, jl_typeenv_t *env, jl_typestack_t *stack, int check, int nothrow)
{
    size_t i;
    if (jl_is_typeapp(t) || jl_is_known_closed(t))
        return t;
    if (jl_is_typevar(t)) {
        jl_typeenv_t *e = env;
        while (e != NULL) {
            if (e->var == (jl_tvar_t*)t) {
                jl_value_t *val = e->val;
                return val;
            }
            e = e->prev;
        }
        return t;
    }
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        jl_value_t *lb = NULL;
        jl_value_t *var = NULL;
        jl_value_t *newbody = NULL;
        JL_GC_PUSH3(&lb, &var, &newbody);
        lb = ua->var->lb;
        var = ua->var->ub;
        int valid = inst_bounds(&lb, &var, env, stack, check, nothrow);
        if (!valid) {
            t = NULL;
        }
        else {
            if (lb == ua->var->lb && var == ua->var->ub && !unionall_captures(ua, env))
                var = (jl_value_t*)ua->var;
            // If the upper bound was invalid, `Union{}` itself takes the place of the variable, and
            // the `where` is dropped below. But an unused `where` is kept there, so it needs a
            // variable. A valid bound can be `Union{}`, too, but `Tuple{T} where T<:Union{}` is a
            // type. The same goes for the upper bound of a variable that must not become diagonal.
            else if ((nothrow != 2 || valid != 2 || !jl_has_typevar(ua->body, ua->var)) && !becomes_diagonal(ua, lb, var))
                var = (jl_value_t*)jl_new_typevar(ua->var->name, lb, var);
            jl_typeenv_t newenv = { ua->var, var, env };
            newbody = inst_type_w_(ua->body, &newenv, stack, check, nothrow);
            if (newbody == NULL) {
                t = NULL;
            }
            else if (!jl_has_typevar(newbody, (jl_tvar_t *)var) && jl_has_typevar(ua->body, ua->var)) {
                // inner instantiation made a typevar disappear, e.g.
                // NTuple{0,T} => Tuple{}; drop the now-vacuous UnionAll
                // However, if the original body was degenerate and didn't have the typevar (special
                // case in method signature creation, then we don't normalize it here either to avoid
                // confusing subtyping).
                t = newbody;
            }
            else if (newbody != ua->body || var != (jl_value_t*)ua->var) {
                // if t's parameters are not bound in the environment, return it uncopied (#9378)
                t = jl_new_unionall((jl_tvar_t*)var, newbody);
            }
        }
        JL_GC_POP();
        return t;
    }
    if (jl_is_uniontype(t)) {
        // Normalize the union once for all members, since that compares each pair of them
        size_t n = 1, count = 0;
        for (jl_value_t *u = t; jl_is_uniontype(u); u = ((jl_uniontype_t*)u)->b)
            n++;
        jl_value_t **members;
        JL_GC_PUSHARGS(members, n);
        int changed = 0;
        jl_value_t *rest = t;
        for (i = 0; i < n; i++) {
            jl_value_t *old = rest;
            if (i < n - 1) {
                old = ((jl_uniontype_t*)rest)->a;
                rest = ((jl_uniontype_t*)rest)->b;
            }
            jl_value_t *m = inst_type_w_(old, env, stack, check, nothrow);
            if (nothrow && m != NULL && !(jl_is_typevar(m) || jl_is_type(m)))
                m = NULL; // ensure jl_type_union nothrow.
            changed |= m != old;
            if (m != NULL)
                members[count++] = m;
        }
        assert(count == n || nothrow);
        if (count == 0 || (count < n && nothrow == 1)) {
            t = NULL;
        }
        else if (changed && check) {
            t = jl_type_union(members, count);
        }
        else if (changed) {
            // fast path for `jl_rename_unionall`.
            for (i = n - 1; i > 0; i--)
                members[i - 1] = jl_new_struct(jl_uniontype_type, members[i - 1], members[i]);
            t = members[0];
        }
        JL_GC_POP();
        return t;
    }
    if (jl_is_typeeq(t)) {
        jl_typeeq_t *te = (jl_typeeq_t*)t;
        jl_value_t *T = inst_type_w_(te->T, env, stack, check, nothrow ? 1 : 0);
        JL_GC_PUSH1(&T);
        if (T == NULL) {
            assert(nothrow);
            t = NULL;
        }
        else if (T != te->T) {
            t = (jl_value_t*)jl_wrap_Type(T);
        }
        JL_GC_POP();
        return t;
    }
    if (jl_is_typeegal(t)) {
        jl_typeeq_t *te = (jl_typeeq_t*)t;
        jl_value_t *T = inst_type_w_(te->T, env, stack, check, nothrow ? 1 : 0);
        JL_GC_PUSH1(&T);
        if (T == NULL) {
            assert(nothrow);
            t = NULL;
        }
        else if (T != te->T) {
            t = jl_wrap_TypeEgal(T);
        }
        JL_GC_POP();
        return t;
    }
    if (jl_is_vararg(t)) {
        jl_vararg_t *v = (jl_vararg_t*)t;
        jl_value_t *T = NULL;
        jl_value_t *N = NULL;
        JL_GC_PUSH2(&T, &N);
        if (v->T) {
            T = inst_type_w_(v->T, env, stack, check, nothrow);
            if (T == NULL) {
                if (nothrow == 2)
                    T = jl_bottom_type;
                else
                    t = NULL;
            }
            if (t && v->N) {
                // set nothrow <= 1 to ensure invariant parameter's accuracy.
                N = inst_type_w_(v->N, env, stack, check, nothrow ? 1 : 0);
                if (N == NULL)
                    t = NULL;
            }
        }
        if (t && (T != v->T || N != v->N))
            t = (jl_value_t*)wrap_vararg_(T, N, check, nothrow, stack);
        JL_GC_POP();
        return t;
    }
    if (!jl_is_datatype(t))
        return t;
    jl_datatype_t *tt = (jl_datatype_t*)t;
    jl_svec_t *tp = tt->parameters;
    if (tp == jl_emptysvec)
        return t;
    jl_typename_t *tn = tt->name;
    if (tn == jl_tuple_typename)
        return inst_tuple_w_(t, env, stack, check, nothrow);
    size_t ntp = jl_svec_len(tp);
    jl_value_t **iparams;
    JL_GC_PUSHARGS(iparams, ntp);
    int bound = 0;
    for (i = 0; i < ntp; i++) {
        jl_value_t *elt = jl_svecref(tp, i);
        // set nothrow <= 1 to ensure invariant parameter's accuracy.
        jl_value_t *pi = inst_type_w_(elt, env, stack, check, nothrow ? 1 : 0);
        if (pi == NULL) {
            assert(nothrow);
            t = NULL;
            break;
        }
        iparams[i] = pi;
        bound |= (pi != elt);
    }
    // if t's parameters are not bound in the environment, return it uncopied (#9378)
    if (t != NULL && bound)
        t = inst_datatype_inner(tt, NULL, iparams, ntp, stack, check, nothrow);
    JL_GC_POP();
    return t;
}

static jl_value_t *instantiate_with(jl_value_t *t, jl_value_t **env, size_t n, jl_typeenv_t *te) JL_CANSAFEPOINT
{
    if (n > 0) {
        jl_typeenv_t en = { (jl_tvar_t*)env[0], env[1], te };
        return instantiate_with(t, &env[2], n-1, &en );
    }
    return inst_type_w_(t, te, NULL, 1, 0);
}

jl_value_t *jl_instantiate_type_with(jl_value_t *t, jl_value_t **env, size_t n)
{
    return instantiate_with(t, env, n, NULL);
}

static jl_value_t *_jl_instantiate_type_in_env(jl_value_t *ty, jl_unionall_t *env, jl_value_t **vals, jl_typeenv_t *prev, jl_typestack_t *stack)
{
    // `svec(inner, constrained::Bool)` is the env-entry marker for an uncertain
    // sparam value produced by subtyping/intersection. `inner` is either the
    // TypeVar itself (identity preserved) or a DataType that still contains
    // free typevars; either way it is the value to substitute here.
    jl_value_t *val = vals[0];
    if (jl_is_svec(val) && jl_svec_len((jl_svec_t*)val) == 2) {
        jl_value_t *second = jl_svecref((jl_svec_t*)val, 1);
        if (second == jl_true || second == jl_false)
            val = jl_svecref((jl_svec_t*)val, 0);
    }
    jl_typeenv_t en = { env->var, val, prev };
    if (jl_is_unionall(env->body))
        return _jl_instantiate_type_in_env(ty, (jl_unionall_t*)env->body, vals + 1, &en, stack);
    else
        return inst_type_w_(ty, &en, stack, 1, 0);
}

JL_DLLEXPORT jl_value_t *jl_instantiate_type_in_env(jl_value_t *ty, jl_unionall_t *env, jl_value_t **vals)
{
    jl_value_t *typ = ty;
    if (jl_is_unionall(env)) {
        jl_typecache_state_t st = typecache_save();
        JL_TRY {
            typ = _jl_instantiate_type_in_env(ty, env, vals, NULL, NULL);
        }
        JL_CATCH {
            typecache_restore(&st, 1);
            typ = jl_bottom_type;
        }
    }
    return typ;
}

jl_typeeq_t *jl_wrap_Type(jl_value_t *t)
{
    if (jl_is_typeeq(t) && jl_typeeq_T(t) == jl_bottom_type)
        t = (jl_value_t*)jl_typeofbottom_type;
    jl_value_t *tw = extract_wrapper(t);
    if (tw && tw != t && jl_typeof(t) == jl_typeof(tw) &&
            !jl_has_free_typevars(t) && jl_types_equal(t, tw)) {
        t = tw;
    }
    if (t == jl_bottom_type && jl_typeofbottom_type && jl_typeofbottom_type->name) {
        jl_value_t *cached = jl_atomic_load_relaxed(&jl_typeofbottom_type->name->Typeofwrapper);
        if (cached)
            return (jl_typeeq_t*)cached;
    }
    jl_task_t *ct = jl_current_task;
    JL_GC_PUSH1(&t);
    jl_typeeq_t *te = (jl_typeeq_t*)jl_gc_alloc(ct->ptls, sizeof(jl_typeeq_t), jl_typeeq_type);
    jl_set_typetagof(te, jl_typeeq_tag, 0);
    te->T = t;
    if (t == jl_bottom_type && jl_typeofbottom_type && jl_typeofbottom_type->name) {
        jl_gc_write_atomic(jl_typeofbottom_type->name, jl_typeofbottom_type->name->Typeofwrapper, jl_value_t, (jl_value_t*)te, relaxed);
    }
    JL_GC_POP();
    return te;
}

jl_value_t *jl_wrap_TypeEgal(jl_value_t *t)
{
    // `TypeEgal` pins a type value by egality; non-type parameters are not
    // valid. A parameter may have free typevars (`Core.Typeof` of any type
    // value is its `TypeEgal`); what it may not do is bind one of them later:
    // `jl_type_unionall` refuses to close a binder over a `TypeEgal` parameter,
    // so an egality key is always a closed value to the type system.
    if (!jl_is_type(t))
        jl_type_error_rt("TypeEgal", "parameter", (jl_value_t*)jl_type_type, t);
    // `typeof(Union{})` already denotes exactly the single-instance set `{Union{}}`
    // (the bottom object is unique), so normalize to it
    if (t == jl_bottom_type)
        return (jl_value_t*)jl_typeofbottom_type;
    jl_task_t *ct = jl_current_task;
    JL_GC_PUSH1(&t);
    jl_value_t *te = jl_gc_alloc(ct->ptls, sizeof(jl_typeeq_t), jl_typeegal_type);
    jl_set_typetagof(te, jl_typeegal_tag, 0);
    ((jl_typeeq_t*)te)->T = t;
    JL_GC_POP();
    return te;
}

static jl_vararg_t *wrap_vararg_(jl_value_t *t, jl_value_t *n, int check, int nothrow,
                                 jl_typestack_t *stack)
{
    int valid = 1;
    jl_vararg_t *vm = NULL;
    jl_task_t *ct = jl_current_task;
    JL_GC_PUSH1(&t);
    if (check) {
        if (n) {
            if (jl_is_typevar(n)) {
                // TODO: this is disabled due to #39698; it is also inconsistent
                // with other similar checks, where we usually only check substituted
                // values and not the bounds of variables.
                /*
                jl_tvar_t *N = (jl_tvar_t*)n;
                if (valid && !(N->lb == jl_bottom_type && N->ub == (jl_value_t*)jl_any_type)) {
                    if (!nothrow)
                        jl_error("TypeVar in Vararg length must have bounds Union{} and Any");
                    invalid = 1;
                }
                */
            }
            else if (valid && !jl_is_long(n)) {
                if (!nothrow)
                    jl_type_error_rt("Vararg", "count", (jl_value_t*)jl_long_type, n);
                valid = 0;
            }
            else if (valid && jl_unbox_long(n) < 0) {
                if (!nothrow)
                    jl_errorf("Vararg length is negative: %zd", jl_unbox_long(n));
                valid = 0;
            }
        }
        if (t) {
            if (valid && !jl_valid_type_param(t)) {
                if (!nothrow)
                    jl_type_error_rt("Vararg", "type", (jl_value_t*)jl_type_type, t);
                valid = 0;
            }
            if (valid) {
                t = normalize_unionalls(t, 1, NULL, stack);
                jl_value_t *tw = extract_wrapper(t);
                if (tw && t != tw && !jl_has_free_typevars(t) && jl_types_equal(t, tw))
                    t = tw;
            }
        }
    }
    if (valid) {
        vm = (jl_vararg_t *)jl_gc_alloc(ct->ptls, sizeof(jl_vararg_t), jl_vararg_type);
        jl_set_typetagof(vm, jl_vararg_tag, 0);
        vm->T = t;
        vm->N = n;
    }
    JL_GC_POP();
    return vm;
}

jl_vararg_t *jl_wrap_vararg(jl_value_t *t, jl_value_t *n, int check, int nothrow)
{
    return wrap_vararg_(t, n, check, nothrow, NULL);
}

// Instantiate the field types of `st`, which is on top of `stack`, from its type's declaration
static jl_svec_t *inst_fieldtypes(jl_datatype_t *st, jl_typestack_t *stack, int cacheable, int *failed) JL_CANSAFEPOINT
{
    assert(st->name != jl_namedtuple_typename && st->name != jl_tuple_typename);
    jl_datatype_t *wt = (jl_datatype_t*)jl_unwrap_unionall(st->name->wrapper);
    size_t i, n = jl_svec_len(wt->parameters);
    assert(n > 0 && "expected empty case to be handled during construction");
    //if (n == 0)
    //    return ((st->types = jl_emptysvec));
    if (wt->types == NULL)
        jl_errorf("cannot determine field types of incomplete type %s",
                  jl_symbol_name(st->name->name));
    jl_typeenv_t *env = (jl_typeenv_t*)alloca(n * sizeof(jl_typeenv_t));
    for (i = 0; i < n; i++) {
        env[i].var = (jl_tvar_t*)jl_svecref(wt->parameters, i);
        env[i].val = jl_svecref(st->parameters, i);
        env[i].prev = i == 0 ? NULL : &env[i - 1];
    }
    return inst_ftypes(wt->types, &env[n - 1], stack, cacheable, failed);
}

// The result is not always kept (in `st` or in the region): the caller roots it
static jl_svec_t *compute_fieldtypes_(jl_datatype_t *st, void *stack, int cacheable) JL_CANSAFEPOINT
{
    jl_deferred_typecache_t *region = typecache_region_held();
    // Then what these field types depend on is complete, and no instantiation is in progress that may
    // still fail. (That an empty `region->frames` isn't enough for: a type is laid out after its frame
    // is removed.) So they may be stored, although they mention the typegroup, since then `st` does too:
    // nobody else has it before the typegroup is published. The region also keeps them, so that they
    // are taken back if they mention a member that is discarded (`jl_typegroup_region_drop`).
    int complete = region != NULL && region->complete && typecache_stack == NULL;
    jl_svec_t *types = (jl_svec_t*)region_pending_write(region, st, 1);
    int failed = 0, held = types != NULL;
    // a lazy query continues the stack of the instantiation it is nested in.
    // Unlike `jl_datatype_compute_super`, it does not lend `st`: the types left
    // lazy are those of a type with free typevars, or of a provisional type the
    // loader lends itself (`jl_lookup_or_defer_type_`)
    jl_typestack_t top = { st, stack ? (jl_typestack_t*)stack : typecache_stack_held() };
    if (!held)
        types = inst_fieldtypes(st, &top, cacheable, &failed);
    // a field that failed in a region that is still building types may have
    // failed on its state (such as a supertype still being computed): it is not
    // kept, and the next query computes it again
    if (failed && region != NULL && !region_clean(region) && !complete)
        return types;
    JL_GC_PUSH1(&types);
    if (!held)
        held = region_hold_write(region, st, (jl_value_t*)types);
    if (!held || complete)
        types = jl_publish_fieldtypes(st, types);
    JL_GC_POP();
    return types;
}

// Set the field types of `st` unless they are already set, and return the ones
// it keeps. Field types are filled in lazily (`jl_get_fieldtypes`) and published
// by the instantiation or the loader that made `st`, so several writers can race
// on the same type: they compute equal values, and the compare-and-swap keeps a
// single winner
jl_svec_t *jl_publish_fieldtypes(jl_datatype_t *st, jl_svec_t *types)
{
    _Atomic(jl_svec_t*) *typesp = (_Atomic(jl_svec_t*)*)&st->types;
    jl_svec_t *unset = NULL;
    jl_gc_wb(st, (void*)typesp, types);
    if (jl_atomic_cmpswap(typesp, &unset, types))
        return types;
    return unset;
}

JL_DLLEXPORT jl_svec_t *jl_compute_fieldtypes(jl_datatype_t *st, void *stack, int cacheable)
{
    return compute_fieldtypes_(st, stack, cacheable);
}


// Fill in the supertype of an instantiation that does not have it yet, from
// its type's declaration. Returns NULL if the type's definition is still in
// progress, or if its own instantiation is still computing it. Consumers that do not funnel through here (raw `getfield`,
// direct C reads) see either the published value or an undefined field: the
// Julia-side metadata declares `super` maybe-undefined, non-const and atomic,
// so an unfilled slot reads as `UndefRefError`, never as garbage.
JL_DLLEXPORT jl_datatype_t *jl_datatype_compute_super(jl_datatype_t *ndt JL_PROPAGATES_ROOT)
{
    // one-time lazy initialization; the acquire pairs with the releasing
    // compare-and-swap in `inst_super` and makes the computed object graph visible
    _Atomic(jl_datatype_t*) *superp = &ndt->super;
    jl_datatype_t *super = jl_atomic_load_acquire(superp);
    if (super != NULL)
        return super;
    if (ndt->name->wrapper == NULL)
        return NULL; // too early in bootstrap
    jl_datatype_t *primarydt = (jl_datatype_t*)jl_unwrap_unionall(ndt->name->wrapper);
    if (primarydt == ndt || jl_atomic_load_relaxed(&primarydt->super) == NULL)
        return NULL; // definition in progress
    jl_value_t *held = region_pending_write(typecache_region_held(), ndt, 0);
    if (held != NULL)
        return (jl_datatype_t*)held;
    jl_typecache_lock();
    super = jl_atomic_load_acquire(superp);
    if (super != NULL) { // another task published it while we waited
        JL_UNLOCK(&typecache_lock);
        return super;
    }
    // nested in an instantiation of the current task (through the subtyping
    // of a cache lookup), continue its stack: a type that instantiation is
    // still building is found there instead of being created a second time
    jl_typestack_t *stack = typecache_stack;
    // computing it again would reach the same demand (`struct S{T} <: A{B{S{T}}}`
    // with `B{X<:A}`): as for a definition, subtyping reports the circularity
    for (jl_typestack_t *st = stack; st != NULL; st = st->prev) {
        if (st->tt == ndt) {
            JL_UNLOCK(&typecache_lock);
            return NULL;
        }
    }
    // the same for a type with free typevars, which comes back with other ones
    if (ndt->hasfreetypevars && renamed_type_on_stack(stack, ndt)) {
        JL_UNLOCK(&typecache_lock);
        return NULL;
    }
    // `ndt` is lent with the stack, or the check above never sees it: a cache
    // lookup made for this declaration asks subtyping for this very supertype,
    // and the computation begins again, without end
    jl_typestack_t stop = { ndt, stack };
    JL_GC_PUSH1(&super);
    super = (jl_datatype_t*)inst_super(primarydt, ndt, &stop, 0);
    JL_UNLOCK(&typecache_lock);
    JL_GC_POP();
    return super;
}

void jl_reinstantiate_inner_types(jl_datatype_t *t) // can throw!
{
    assert(jl_is_datatype(t));
    // `t` is the bottom frame (`definition_in_progress`): no instantiation is lent
    assert(typecache_stack_held() == NULL);
    jl_typestack_t top;
    top.tt = t;
    top.prev = NULL;
    size_t i, j, n = jl_svec_len(t->parameters);
    jl_array_t *partial = t->name->partial;
    if (partial == NULL)
        return;
    if (n == 0) {
        assert(jl_array_nrows(partial) == 0);
        return;
    }

    jl_typeenv_t *env = (jl_typeenv_t*)alloca(n * sizeof(jl_typeenv_t));
    for (i = 0; i < n; i++) {
        env[i].var = (jl_tvar_t*)jl_svecref(t->parameters, i);
        env[i].val = NULL;
        env[i].prev = i == 0 ? NULL : &env[i - 1];
    }

    jl_deferred_typecache_t *region = typecache_region_held();
    for (j = 0; j < jl_array_nrows(partial); j++) {
        jl_datatype_t *ndt = (jl_datatype_t*)jl_array_ptr_ref(partial, j);
        if (ndt == NULL)
            continue;
        assert(jl_unwrap_unionall(ndt->name->wrapper) == (jl_value_t*)t);
        // one made for an instantiation that failed was dropped with it
        if (region != NULL && ndt->isconcretetype && ptrhash_get(&region->pending, ndt) == HT_NOTFOUND) {
            jl_array_ptr_set(partial, j, NULL);
            continue;
        }
        // one computed lazily since step 3 set the declaration is kept: it
        // came from that declaration
        if (jl_atomic_load_relaxed(&ndt->super) == NULL) {
            jl_value_t *super = inst_declared_super(t, ndt, &top, 0);
            jl_datatype_t *unset = NULL;
            jl_gc_wb(ndt, (void*)&ndt->super, super);
            jl_atomic_cmpswap(&ndt->super, &unset, (jl_datatype_t*)super);
        }
    }

    assert(t->types != jl_emptysvec || jl_field_names(t) == jl_emptysvec);
    for (j = 0; j < jl_array_nrows(partial); j++) {
        jl_datatype_t *ndt = (jl_datatype_t*)jl_array_ptr_ref(partial, j);
        if (ndt == NULL)
            continue;
        for (i = 0; i < n; i++)
            env[i].val = jl_svecref(ndt->parameters, i);
        // Push ndt onto the stack for cycle detection.
        // This is important for mutually recursive types: if a field type
        // of ndt references ndt (directly or indirectly), we need ndt on
        // the stack so lookup_type_stack can find it and return the
        // in-progress type instead of recursing infinitely.
        jl_typestack_t ndt_top = { ndt, &top };
        jl_publish_fieldtypes(ndt, inst_ftypes(t->types, &env[n - 1], &ndt_top, region == NULL, NULL));
        // in a region, the layout is computed at publication, once every
        // instantiation of the group has its field types
        if (region == NULL && ndt->isconcretetype)
            jl_compute_field_offsets(ndt);
        assert(region == NULL || !ndt->isconcretetype || ptrhash_get(&region->pending, ndt) != HT_NOTFOUND);
        // a non-concrete one takes the layout of `t`, which is computed next
        if (ndt->isconcretetype)
            jl_array_ptr_set(partial, j, NULL);
    }
}

// Once `t` has its layout, give it to the instantiations made during its
// definition that take it, as it is given to those made afterwards
void jl_finish_inner_types(jl_datatype_t *t)
{
    jl_array_t *partial = t->name->partial;
    if (partial == NULL)
        return;
    for (size_t j = 0; t->layout && j < jl_array_nrows(partial); j++) {
        jl_datatype_t *ndt = (jl_datatype_t*)jl_array_ptr_ref(partial, j);
        if (ndt != NULL && ndt->layout == NULL)
            jl_compute_field_offsets(ndt);
    }
    jl_gc_write(t->name, t->name->partial, jl_array_t, NULL);
}

// initialization -------------------------------------------------------------

static jl_tvar_t *tvar(const char *name) JL_CANSAFEPOINT
{
    return jl_new_typevar(jl_symbol(name), (jl_value_t*)jl_bottom_type,
                          (jl_value_t*)jl_any_type);
}

void export_jl_small_typeof(void)
{
#define XX(name) \
    ijl_small_typeof[(jl_##name##_tag << 4) / sizeof(*ijl_small_typeof)] = jl_##name##_type;
    JL_SMALL_TYPEOF(XX)
#undef XX
    memcpy(&jl_small_typeof, &ijl_small_typeof, sizeof(jl_small_typeof));
}

#ifdef JL_LIBRARY_STATIC
// defined in static_exports.c
extern const void **const jl_static_exported_data_ptrs[];

void export_jl_sysimg_globals(void)
{
    // fill the public copies defined in static_exports.c through the table,
    // since their names are macros for the internal copies here
    size_t i = 0;
#define XX(name, type) *jl_static_exported_data_ptrs[i++] = (const void*)jl_##name;
    JL_EXPORTED_DATA_POINTERS(XX)
    JL_CONST_GLOBAL_VARS(XX)
#undef XX
}
#else
void export_jl_sysimg_globals(void)
{
    // Use jl_dlsym to reference "jl_"#name from the jl_libjulia_handle instead
    // of directly making a symbol from it which will have problems with cpp
#define XX(name, type) do { \
        type *ptr; \
        jl_dlsym(jl_libjulia_handle, "jl_" #name, (void**)&ptr, 1, 0); \
        *ptr = jl_##name; \
    } while (0);
    JL_EXPORTED_DATA_POINTERS(XX)
#undef XX
#define YY(name, type) do { \
        type *ptr; \
        jl_dlsym(jl_libjulia_handle, "jl_" #name, (void**)&ptr, 1, 0); \
        *ptr = jl_##name; \
    } while (0);
    JL_CONST_GLOBAL_VARS(YY)
#undef YY
}
#endif

#define XX(name) \
    ijl_small_typeof[(jl_##name##_tag << 4) / sizeof(*ijl_small_typeof)] = jl_##name##_type; \
    jl_##name##_type->smalltag = jl_##name##_tag;
void jl_init_types(void) JL_GC_DISABLED
{
    // n.b. When adding fields to existing types, update const/atomic field bitvectors carefully:
    //   Bits represent field positions (0-indexed).
    //   Prefer `0b` notation (converting if needed from `0x`).
    //   Only set bits for new atomic/const fields, shift existing bits as needed.
    //   Only 32 bits in one field, overflow goes into the next field.

    jl_module_t *core = NULL; // will need to be assigned later
    jl_task_t *ct = jl_current_task;

    // create base objects
    jl_datatype_type = jl_new_uninitialized_datatype();
    XX(datatype);
    jl_typename_type = jl_new_uninitialized_datatype();
    jl_symbol_type = jl_new_uninitialized_datatype();
    XX(symbol);
    jl_simplevector_type = jl_new_uninitialized_datatype();
    XX(simplevector);
    jl_methcache_type = jl_new_uninitialized_datatype();
    jl_methtable_type = jl_new_uninitialized_datatype();
    jl_method_table = jl_new_method_table(jl_symbol("methodtable"), core);

    jl_emptysvec = (jl_svec_t*)jl_gc_permobj(ct->ptls, sizeof(void*), jl_simplevector_type, 0);
    jl_set_typetagof(jl_emptysvec, jl_simplevector_tag, GC_PERM_BITS);
    jl_svec_set_len_unsafe(jl_emptysvec, 0);

    jl_any_type = (jl_datatype_t*)jl_new_abstracttype((jl_value_t*)jl_symbol("Any"), core, NULL, jl_emptysvec);
    jl_atomic_store_relaxed(&jl_any_type->super, jl_any_type);

    jl_anytype_type = jl_new_abstracttype((jl_value_t*)jl_symbol("AnyType"), core, jl_any_type, jl_emptysvec);
    jl_type_type = (jl_unionall_t*)jl_any_type; // replaced with TypeEq(T) where T below
    jl_type_typename = NULL;

    // initialize them. lots of cycles.
    // NOTE: types are not actually mutable, but we want to ensure they are heap-allocated with stable addresses
    jl_datatype_type->name = jl_new_typename_in(jl_symbol("DataType"), core, 0, 1);
    jl_datatype_type->name->wrapper = (jl_value_t*)jl_datatype_type;
    jl_atomic_store_relaxed(&jl_datatype_type->super, jl_anytype_type);
    jl_datatype_type->parameters = jl_emptysvec;
    // only `name` is guaranteed initialized: `super` of a deferred
    // self-referential instantiation stays NULL until
    // `jl_datatype_compute_super` fills it (reads then see an undefined
    // field, matching the interpreter), and `types`/`layout` are lazy too
    jl_datatype_type->name->n_uninitialized = 8 - 1;
    jl_datatype_type->name->names = jl_perm_symsvec(8,
            "name",
            "super",
            "parameters",
            "types",
            "instance",
            "layout",
            "hash",
            "flags"); // "hasfreetypevars", "isconcretetype", "isdispatchtuple", "isbitstype", "zeroinit", "has_concrete_subtype", "maybe_subtype_of_cache"
    jl_datatype_type->types = jl_svec(8,
            jl_typename_type,
            jl_datatype_type,
            jl_simplevector_type,
            jl_simplevector_type,
            jl_any_type, // instance
            jl_any_type /*jl_voidpointer_type*/,
            jl_any_type /*jl_int32_type*/,
            jl_any_type /*jl_uint16_type*/);
    const static uint32_t datatype_constfields[1] = { 0x00000055 }; // (1<<0)|(1<<2)|(1<<4)|(1<<6)
    const static uint32_t datatype_atomicfields[1] = { 0x0000002a }; // (1<<1)|(1<<3)|(1<<5)
    jl_datatype_type->name->constfields = datatype_constfields;
    jl_datatype_type->name->atomicfields = datatype_atomicfields;
    jl_precompute_memoized_dt(jl_datatype_type, 1);

    jl_typename_type->name = jl_new_typename_in(jl_symbol("TypeName"), core, 0, 1);
    jl_typename_type->name->wrapper = (jl_value_t*)jl_typename_type;
    jl_atomic_store_relaxed(&jl_typename_type->super, jl_any_type);
    jl_typename_type->parameters = jl_emptysvec;
    jl_typename_type->name->n_uninitialized = 18 - 2;
    jl_typename_type->name->names = jl_perm_symsvec(18, "name", "module", "singletonname",
                                                    "names", "atomicfields", "constfields",
                                                    "wrapper", "Typeofwrapper", "cache", "linearcache",
                                                    "partial", "hash", "max_args", "n_uninitialized",
                                                    "flags", // "abstract", "mutable", "mayinlinealloc", "hiddenfields", "layoutunlessbottom", "layoutpending",
                                                    "max_methods", "constprop_heuristic",
                                                    "concrete_only");
    const static uint32_t typename_constfields[1]  = { 0b000110100001001011 }; // TODO: put back atomicfields and constfields in this list
    const static uint32_t typename_atomicfields[1] = { 0b000001001110000000 };
    jl_typename_type->name->constfields = typename_constfields;
    jl_typename_type->name->atomicfields = typename_atomicfields;
    jl_precompute_memoized_dt(jl_typename_type, 1);
    jl_typename_type->types = jl_svec(18, jl_symbol_type, jl_any_type /*jl_module_type*/, jl_symbol_type,
                                      jl_simplevector_type,
                                      jl_any_type/*jl_voidpointer_type*/, jl_any_type/*jl_voidpointer_type*/,
                                      jl_type_type, jl_simplevector_type, jl_simplevector_type,
                                      jl_simplevector_type, jl_any_type,
                                      jl_any_type /*jl_long_type*/,
                                      jl_any_type /*jl_int32_type*/,
                                      jl_any_type /*jl_int32_type*/,
                                      jl_any_type /*jl_uint8_type*/,
                                      jl_any_type /*jl_uint8_type*/,
                                      jl_any_type /*jl_uint8_type*/,
                                      jl_any_type /*jl_bool_type*/);

    jl_methcache_type->name = jl_new_typename_in(jl_symbol("MethodCache"), core, 0, 1);
    jl_methcache_type->name->wrapper = (jl_value_t*)jl_methcache_type;
    jl_atomic_store_relaxed(&jl_methcache_type->super, jl_any_type);
    jl_methcache_type->parameters = jl_emptysvec;
    jl_methcache_type->name->n_uninitialized = 3 - 1;
    jl_methcache_type->name->names = jl_perm_symsvec(3, "cache", "", "");
    const static uint32_t methcache_atomicfields[1] = { 0b111 };
    jl_methcache_type->name->atomicfields = methcache_atomicfields;
    jl_precompute_memoized_dt(jl_methcache_type, 1);
    jl_methcache_type->types = jl_svec(3, jl_any_type, jl_any_type/*voidpointer*/, jl_any_type/*int32*/);

    jl_methtable_type->name = jl_new_typename_in(jl_symbol("MethodTable"), core, 0, 1);
    jl_methtable_type->name->wrapper = (jl_value_t*)jl_methtable_type;
    jl_atomic_store_relaxed(&jl_methtable_type->super, jl_any_type);
    jl_methtable_type->parameters = jl_emptysvec;
    jl_methtable_type->name->n_uninitialized = 0;
    jl_methtable_type->name->names = jl_perm_symsvec(6, "defs", "cache", "name", "module", "backedges", "contributors");
    const static uint32_t methtable_constfields[1] = { 0b001110 };
    const static uint32_t methtable_atomicfields[1] = { 0b100001 };
    jl_methtable_type->name->constfields = methtable_constfields;
    jl_methtable_type->name->atomicfields = methtable_atomicfields;
    jl_precompute_memoized_dt(jl_methtable_type, 1);
    jl_methtable_type->types = jl_svec(6, jl_any_type, jl_methcache_type, jl_symbol_type, jl_any_type /*jl_module_type*/, jl_any_type, jl_any_type);

    jl_symbol_type->name = jl_new_typename_in(jl_symbol("Symbol"), core, 0, 1);
    jl_symbol_type->name->wrapper = (jl_value_t*)jl_symbol_type;
    jl_atomic_store_relaxed(&jl_symbol_type->super, jl_any_type);
    jl_symbol_type->parameters = jl_emptysvec;
    jl_symbol_type->name->n_uninitialized = 0;
    jl_symbol_type->name->names = jl_emptysvec;
    jl_symbol_type->types = jl_emptysvec;
    jl_precompute_memoized_dt(jl_symbol_type, 1);

    jl_simplevector_type->name = jl_new_typename_in(jl_symbol("SimpleVector"), core, 0, 1);
    jl_simplevector_type->name->wrapper = (jl_value_t*)jl_simplevector_type;
    jl_atomic_store_relaxed(&jl_simplevector_type->super, jl_any_type);
    jl_simplevector_type->parameters = jl_emptysvec;
    jl_simplevector_type->name->n_uninitialized = 0;
    jl_simplevector_type->name->names = jl_emptysvec;
    jl_simplevector_type->types = jl_emptysvec;
    jl_precompute_memoized_dt(jl_simplevector_type, 1);

    // now they can be used to create the remaining base kinds and types
    jl_nothing_type = jl_new_datatype(jl_symbol("Nothing"), core, jl_any_type, jl_emptysvec,
                                      jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 0, 0);
    XX(nothing);
    jl_nothing_type->instance = jl_nothing;

    jl_tvar_type = jl_new_datatype(jl_symbol("TypeVar"), core, jl_any_type, jl_emptysvec,
                                   jl_perm_symsvec(3, "name", "lb", "ub"),
                                   jl_svec(3, jl_symbol_type, jl_any_type, jl_any_type),
                                   jl_emptysvec, 0, 1, 3);
    XX(tvar);
    const static uint32_t tvar_constfields[1] = { 0x00000007 }; // all fields are constant, even though TypeVar itself has identity
    jl_tvar_type->name->constfields = tvar_constfields;

    jl_typeofbottom_type = jl_new_datatype(jl_symbol("TypeofBottom"), core, jl_anytype_type, jl_emptysvec,
                                           jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 0, 0);
    XX(typeofbottom);
    jl_bottom_type = jl_gc_permobj(ct->ptls, 0, jl_typeofbottom_type, 0);
    jl_set_typetagof(jl_bottom_type, jl_typeofbottom_tag, GC_PERM_BITS);
    jl_typeofbottom_type->instance = jl_bottom_type;

    jl_unionall_type = jl_new_datatype(jl_symbol("UnionAll"), core, jl_anytype_type, jl_emptysvec,
                                       jl_perm_symsvec(2, "var", "body"),
                                       jl_svec(2, jl_tvar_type, jl_any_type),
                                       jl_emptysvec, 0, 0, 2);
    XX(unionall);
    // It seems like we probably usually end up needing the box for kinds (often used in an Any context), so force it to exist
    jl_unionall_type->name->mayinlinealloc = 0;

    jl_uniontype_type = jl_new_datatype(jl_symbol("Union"), core, jl_anytype_type, jl_emptysvec,
                                        jl_perm_symsvec(2, "a", "b"),
                                        jl_svec(2, jl_any_type, jl_any_type),
                                        jl_emptysvec, 0, 0, 2);
    XX(uniontype);
    // It seems like we probably usually end up needing the box for kinds (often used in an Any context), so force it to exist
    jl_uniontype_type->name->mayinlinealloc = 0;

    jl_value_t *anytype_or_typevar_types[2] = { (jl_value_t*)jl_anytype_type, (jl_value_t*)jl_tvar_type };
    jl_value_t *kind_or_typevar_type = jl_type_union(anytype_or_typevar_types, 2);
    jl_svecset(jl_tvar_type->types, 1, kind_or_typevar_type);
    jl_svecset(jl_tvar_type->types, 2, kind_or_typevar_type);

    // Internal-use-only kind dual to Union (see #61917). Not registered as a
    // small_typeof tag: it is recognized by identity (jl_is_intersecttype) and
    // only ever lives transiently inside the subtyping algorithm.
    jl_intersect_type = jl_new_datatype(jl_symbol("Intersect"), core, jl_anytype_type, jl_emptysvec,
                                        jl_perm_symsvec(2, "a", "b"),
                                        jl_svec(2, jl_any_type, jl_any_type),
                                        jl_emptysvec, 0, 0, 2);
    jl_intersect_type->name->mayinlinealloc = 0;

    // `T` must be declared `Any`: jl_valid_type_param admits non-type values
    // (`Type{1}`), so a narrower field type would be unsound (#62897)
    jl_typeeq_type = jl_new_datatype(jl_symbol("TypeEq"), core, jl_anytype_type, jl_emptysvec,
                                     jl_perm_symsvec(1, "T"),
                                     jl_svec(1, jl_any_type),
                                     jl_emptysvec, 0, 0, 1);
    XX(typeeq);
    // It seems like we probably usually end up needing the box for kinds (often used in an Any context), so force it to exist
    jl_typeeq_type->name->mayinlinealloc = 0;
    jl_typeeq_type->ismutationfree = 1;
    jl_type_typename = jl_typeeq_type->name;

    jl_tvar_t *tttvar = tvar("T");
    jl_value_t *typeeq_body = (jl_value_t*)jl_wrap_Type((jl_value_t*)tttvar);
    JL_GC_PUSH1(&typeeq_body);
    jl_type_type = (jl_unionall_t*)jl_new_unionall(tttvar, typeeq_body);
    JL_GC_POP();
    jl_wrap_Type(jl_bottom_type);

    // egality-based dual of `TypeEq`: the only instance of `TypeEgal{T}` is `T`
    // itself, matched by `===` (see `boot.jl`)
    jl_typeegal_type = jl_new_datatype(jl_symbol("TypeEgal"), core, jl_anytype_type, jl_emptysvec,
                                       jl_perm_symsvec(1, "T"),
                                       jl_svec(1, jl_anytype_type),
                                       jl_emptysvec, 0, 0, 1);
    XX(typeegal);
    jl_typeegal_type->name->mayinlinealloc = 0;
    jl_typeegal_type->ismutationfree = 1;

    jl_vararg_type = jl_new_datatype(jl_symbol("TypeofVararg"), core, jl_any_type, jl_emptysvec,
                                            jl_perm_symsvec(2, "T", "N"),
                                            jl_svec(2, jl_any_type, jl_any_type),
                                            jl_emptysvec, 0, 0, 0);
    XX(vararg);
    // It seems like we probably usually end up needing the box for kinds (often used in an Any context), so force it to exist
    jl_vararg_type->name->mayinlinealloc = 0;
    jl_vararg_type->ismutationfree = 1;

    jl_svec_t *anytuple_params = jl_svec(1, jl_wrap_vararg((jl_value_t*)jl_any_type, (jl_value_t*)NULL, 0, 0));
    jl_anytuple_type = jl_new_datatype(jl_symbol("Tuple"), core, jl_any_type, anytuple_params,
                                       jl_emptysvec, anytuple_params, jl_emptysvec, 0, 0, 0);
    jl_tuple_typename = jl_anytuple_type->name;
    // fix some miscomputed values, since we didn't know this was going to be a Tuple in jl_precompute_memoized_dt
    jl_tuple_typename->wrapper = (jl_value_t*)jl_anytuple_type; // remove UnionAll wrappers
    jl_anytuple_type->isconcretetype = 0;
    jl_anytuple_type->maybe_subtype_of_cache = 0;
    jl_anytuple_type->layout = NULL;

    jl_atomic_store_relaxed(&jl_typeofbottom_type->super, jl_anytype_type);
    jl_emptytuple_type = (jl_datatype_t*)jl_apply_tuple_type(jl_emptysvec, 0);
    jl_emptytuple = jl_gc_permobj(ct->ptls, 0, jl_emptytuple_type, 0);
    jl_emptytuple_type->instance = jl_emptytuple;

    // non-primitive definitions follow
    jl_int32_type = jl_new_primitivetype((jl_value_t*)jl_symbol("Int32"), core,
                                         jl_any_type, jl_emptysvec, 32);
    XX(int32);
    jl_int64_type = jl_new_primitivetype((jl_value_t*)jl_symbol("Int64"), core,
                                         jl_any_type, jl_emptysvec, 64);
    XX(int64);
    jl_uint32_type = jl_new_primitivetype((jl_value_t*)jl_symbol("UInt32"), core,
                                          jl_any_type, jl_emptysvec, 32);
    XX(uint32);
    jl_uint64_type = jl_new_primitivetype((jl_value_t*)jl_symbol("UInt64"), core,
                                          jl_any_type, jl_emptysvec, 64);
    XX(uint64);
    jl_uint8_type = jl_new_primitivetype((jl_value_t*)jl_symbol("UInt8"), core,
                                         jl_any_type, jl_emptysvec, 8);
    XX(uint8);
    jl_uint16_type = jl_new_primitivetype((jl_value_t*)jl_symbol("UInt16"), core,
                                          jl_any_type, jl_emptysvec, 16);
    XX(uint16);

    jl_ssavalue_type = jl_new_datatype(jl_symbol("SSAValue"), core, jl_any_type, jl_emptysvec,
                                       jl_perm_symsvec(1, "id"),
                                       jl_svec1(jl_long_type),
                                       jl_emptysvec, 0, 0, 1);
    XX(ssavalue);

    jl_slotnumber_type = jl_new_datatype(jl_symbol("SlotNumber"), core, jl_any_type, jl_emptysvec,
                                         jl_perm_symsvec(1, "id"),
                                         jl_svec1(jl_long_type),
                                         jl_emptysvec, 0, 0, 1);
    XX(slotnumber);

    jl_argument_type = jl_new_datatype(jl_symbol("Argument"), core, jl_any_type, jl_emptysvec,
                                       jl_perm_symsvec(1, "n"),
                                       jl_svec1(jl_long_type),
                                       jl_emptysvec, 0, 0, 1);
    XX(argument);

    jl_bool_type = NULL;
    jl_bool_type = jl_new_primitivetype((jl_value_t*)jl_symbol("Bool"), core,
                                        jl_any_type, jl_emptysvec, 1);
    // Unlike in other types, the unused bits have to be zero, so they are not padding
    static const jl_datatype_layout_t bool_layout = {1, 0, 0, -1, 1, { .isbitsegal=1, .unused_bits=7 }};
    jl_bool_type->layout = &bool_layout;
    XX(bool);
    jl_false = jl_permbox8(jl_bool_type, jl_bool_tag, 0);
    jl_true  = jl_permbox8(jl_bool_type, jl_bool_tag, 1);

    jl_abstractstring_type = jl_new_abstracttype((jl_value_t*)jl_symbol("AbstractString"), core, jl_any_type, jl_emptysvec);
    jl_string_type = jl_new_datatype(jl_symbol("String"), core, jl_abstractstring_type, jl_emptysvec,
                                     jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 1, 0);
    XX(string);
    jl_string_type->instance = NULL;
    jl_compute_field_offsets(jl_string_type); // re-compute now that we assigned jl_string_type
    jl_an_empty_string = jl_pchar_to_string("\0", 1);
    *(size_t*)jl_an_empty_string = 0;

    jl_typemap_level_type =
        jl_new_datatype(jl_symbol("TypeMapLevel"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(6,
                            "arg1",
                            "targ",
                            "name1",
                            "tname",
                            "list",
                            "any"),
                        jl_svec(6,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type),
                        jl_emptysvec,
                        0, 1, 6);
    const static uint32_t typemap_level_atomicfields[1] = { 0x0000003f }; // (1<<0)|(1<<1)|(1<<2)|(1<<3)|(1<<4)|(1<<5)
    jl_typemap_level_type->name->atomicfields = typemap_level_atomicfields;

    jl_typemap_entry_type =
        jl_new_datatype(jl_symbol("TypeMapEntry"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(9,
                            "next",
                            "sig",
                            "guardsigs",
                            "min_world",
                            "max_world",
                            "func",
                            "isleafsig",
                            "issimplesig",
                            "va"),
                        jl_svec(9,
                            jl_any_type, // Union{TypeMapEntry, Nothing}
                            jl_type_type, // TupleType
                            jl_any_type, // SimpleVector{TupleType}
                            jl_ulong_type, // UInt
                            jl_ulong_type, // UInt
                            jl_any_type, // Any
                            jl_bool_type,
                            jl_bool_type,
                            jl_bool_type),
                        jl_emptysvec,
                        0, 1, 3);
    const static uint32_t typemap_entry_constfields[1] = { 0x000001e6 }; // (1<<1)|(1<<2)|(1<<5)|(1<<6)|(1<<7)|(1<<8)
    const static uint32_t typemap_entry_atomicfields[1] = { 0x00000019 }; // (1<<0)|(1<<3)|(1<<4)
    jl_typemap_entry_type->name->constfields = typemap_entry_constfields;
    jl_typemap_entry_type->name->atomicfields = typemap_entry_atomicfields;

    jl_function_type = jl_new_abstracttype((jl_value_t*)jl_symbol("Function"), core, jl_any_type, jl_emptysvec);
    jl_builtin_type  = jl_new_abstracttype((jl_value_t*)jl_symbol("Builtin"), core, jl_function_type, jl_emptysvec);

    jl_svec_t *tv;

    jl_module_type =
        jl_new_datatype(jl_symbol("Module"), core, jl_any_type, jl_emptysvec,
                        jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 1, 0);
    XX(module);
    assert(jl_module_type->instance == NULL);
    jl_compute_field_offsets(jl_module_type);

    jl_binding_partition_type =
        jl_new_datatype(jl_symbol("BindingPartition"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(5, "restriction", "min_world", "max_world", "next", "kind"),
                        jl_svec(5, jl_any_type,
                        jl_ulong_type, jl_ulong_type, jl_any_type/*Union{jl_binding_partition_type, jl_binding_type}*/, jl_ulong_type),
                        jl_emptysvec, 0, 1, 0);
    const static uint32_t binding_partition_atomicfields[] = { 0b01110 }; // Set fields 2, 3, 4 as atomic
    jl_binding_partition_type->name->atomicfields = binding_partition_atomicfields;
    const static uint32_t binding_partition_constfields[]  = { 0b10001 }; // Set fields 1, 5 as constant
    jl_binding_partition_type->name->constfields = binding_partition_constfields;

    jl_binding_type =
        jl_new_datatype(jl_symbol("Binding"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(5, "globalref", "value", "partitions", "backedges", "flags"),
                        jl_svec(5, jl_any_type/*jl_globalref_type*/, jl_any_type, jl_binding_partition_type,
                                   jl_any_type, jl_uint8_type),
                        jl_emptysvec, 0, 1, 0);
    const static uint32_t binding_atomicfields[] = { 0x0016 }; // Set fields 2, 3, 5 as atomic
    jl_binding_type->name->atomicfields = binding_atomicfields;
    const static uint32_t binding_constfields[] = { 0x0001 }; // Set fields 1 as constant
    jl_binding_type->name->constfields = binding_constfields;

    jl_globalref_type =
        jl_new_datatype(jl_symbol("GlobalRef"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(3, "mod", "name", "binding"),
                        jl_svec(3, jl_module_type, jl_symbol_type, jl_binding_type),
                        jl_emptysvec, 0, 0, 3);
    jl_globalref_type->name->mayinlinealloc = 0; // not at all worthwhile, since the only constructor returns a boxed object
    XX(globalref);

    jl_core_module = jl_new_module_(jl_symbol("Core"), NULL, BOOTSTRAP_EDITION, 1, 1);

    tv = jl_svec1(tvar("Backend"));
    jl_addrspace_typename =
        jl_new_primitivetype((jl_value_t*)jl_symbol("AddrSpace"), core, jl_any_type, tv, 8)->name;
    jl_addrspace_type = (jl_unionall_t*)jl_addrspace_typename->wrapper;
    jl_addrspacecore_type = (jl_datatype_t*)jl_apply_type1((jl_value_t*)jl_addrspace_type, (jl_value_t*)jl_core_module);
    XX(addrspacecore);
    jl_value_t *cpumem = jl_permbox8(jl_addrspacecore_type, jl_addrspacecore_tag, 0);

    tv = jl_svec1(tvar("T"));
    jl_ref_type = (jl_unionall_t*)
        jl_new_abstracttype((jl_value_t*)jl_symbol("Ref"), core, jl_any_type, tv)->name->wrapper;

    tv = jl_svec1(tvar("T"));
    jl_pointer_typename =
        jl_new_primitivetype((jl_value_t*)jl_symbol("Ptr"), core,
                             (jl_datatype_t*)jl_apply_type((jl_value_t*)jl_ref_type, jl_svec_data(tv), 1),
                             tv,
                             sizeof(void*) * 8)->name;
    jl_pointer_type = (jl_unionall_t*)jl_pointer_typename->wrapper;
    jl_value_t *pointer_void = jl_apply_type1((jl_value_t*)jl_pointer_type, (jl_value_t*)jl_nothing_type);
    jl_voidpointer_type = (jl_datatype_t*)pointer_void;

    tv = jl_svec2(tvar("T"), tvar("N"));
    jl_abstractarray_type = (jl_unionall_t*)
        jl_new_abstracttype((jl_value_t*)jl_symbol("AbstractArray"), core,
                            jl_any_type, tv)->name->wrapper;

    tv = jl_svec2(tvar("T"), tvar("N"));
    jl_densearray_type = (jl_unionall_t*)
        jl_new_abstracttype((jl_value_t*)jl_symbol("DenseArray"), core,
                            (jl_datatype_t*)jl_apply_type((jl_value_t*)jl_abstractarray_type, jl_svec_data(tv), 2),
                            tv)->name->wrapper;

    tv = jl_svec(3, tvar("isatomic"), tvar("T"), tvar("addrspace"));
    jl_datatype_t *jl_memory_supertype = (jl_datatype_t*)jl_apply_type2((jl_value_t*)jl_densearray_type, jl_svecref(tv, 1), jl_box_long(1));
    jl_datatype_t *memory_datatype =
        jl_new_datatype(jl_symbol("GenericMemory"), core, jl_memory_supertype, tv,
                        jl_perm_symsvec(2, "length", "ptr"),
                        jl_svec(2, jl_long_type, pointer_void),
                        jl_emptysvec, 0, 1, 2);
    jl_genericmemory_typename = memory_datatype->name;
    jl_genericmemory_type = (jl_unionall_t*)jl_genericmemory_typename->wrapper;
    const static uint32_t memory_constfields[1] = { 0x00000003 }; // (1<<1)|(1<<0)
    memory_datatype->name->constfields = memory_constfields;
    memory_datatype->ismutationfree = 0;

    jl_datatype_t *jl_memoryref_supertype = (jl_datatype_t*)jl_apply_type1((jl_value_t*)jl_ref_type, jl_svecref(tv, 1));
    jl_datatype_t *memoryref_datatype =
        jl_new_datatype(jl_symbol("GenericMemoryRef"), core, jl_memoryref_supertype, tv,
                        jl_perm_symsvec(2, "ptr_or_offset", "mem"),
                        jl_svec(2, pointer_void, memory_datatype),
                        jl_emptysvec, 0, 0, 2);
    jl_genericmemoryref_typename = memoryref_datatype->name;
    jl_genericmemoryref_type = (jl_unionall_t*)jl_genericmemoryref_typename->wrapper;
    memoryref_datatype->ismutationfree = 0;

    jl_memory_any_type = jl_apply_type3((jl_value_t*)jl_genericmemory_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_any_type, cpumem);
    jl_memory_uint8_type = jl_apply_type3((jl_value_t*)jl_genericmemory_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_uint8_type, cpumem);
    jl_memory_uint16_type = jl_apply_type3((jl_value_t*)jl_genericmemory_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_uint16_type, cpumem);
    jl_memory_uint32_type = jl_apply_type3((jl_value_t*)jl_genericmemory_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_uint32_type, cpumem);
    jl_memory_uint64_type = jl_apply_type3((jl_value_t*)jl_genericmemory_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_uint64_type, cpumem);
    jl_memoryref_any_type = jl_apply_type3((jl_value_t*)jl_genericmemoryref_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_any_type, cpumem);
    jl_memoryref_uint8_type = jl_apply_type3((jl_value_t*)jl_genericmemoryref_type, (jl_value_t*)jl_not_atomic_sym, (jl_value_t*)jl_uint8_type, cpumem);

    tv = jl_svec2(tvar("T"), tvar("N"));
    jl_array_typename = jl_new_datatype(jl_symbol("Array"), core,
                        (jl_datatype_t*)jl_apply_type((jl_value_t*)jl_densearray_type, jl_svec_data(tv), 2),
                        tv,
                        jl_perm_symsvec(2, "ref", "size"),
                        jl_svec(2,
                            jl_apply_type3((jl_value_t*)jl_genericmemoryref_type, (jl_value_t*)jl_not_atomic_sym, jl_svecref(tv, 0), cpumem),
                            jl_apply_type1((jl_value_t*)jl_tuple_type, (jl_value_t*)jl_wrap_vararg((jl_value_t*)jl_long_type, jl_svecref(tv, 1), 0, 0))),
                            jl_emptysvec, 0, 1, 2)->name;
    jl_array_type = (jl_unionall_t*)jl_array_typename->wrapper;

    jl_array_any_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_any_type, jl_box_long(1));
    jl_array_symbol_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_symbol_type, jl_box_long(1));
    jl_array_uint8_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_uint8_type, jl_box_long(1));
    jl_array_uint32_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_uint32_type, jl_box_long(1));
    jl_array_int32_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_int32_type, jl_box_long(1));
    jl_array_uint64_type = jl_apply_type2((jl_value_t*)jl_array_type, (jl_value_t*)jl_uint64_type, jl_box_long(1));
    jl_an_empty_vec_any = (jl_value_t*)jl_alloc_vec_any(0); // used internally
    jl_an_empty_memory_any = (jl_value_t*)jl_alloc_memory_any(0); // used internally

    // finish initializing module Core
    core = jl_core_module;
    jl_method_table->module = core;
    jl_method_table->backedges = (jl_genericmemory_t*)jl_an_empty_memory_any;
    jl_atomic_store_relaxed(&jl_method_table->contributors, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&core->bindingkeyset, (jl_genericmemory_t*)jl_an_empty_memory_any);
    // export own name, so "using Foo" makes "Foo" itself visible
    jl_set_initial_const(core, core->name, (jl_value_t*)core, 1);
    jl_set_initial_const(core, jl_symbol("CPU"), (jl_value_t*)cpumem, 0);
    core = NULL;

    jl_expr_type =
        jl_new_datatype(jl_symbol("Expr"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "head", "args"),
                        jl_svec(2, jl_symbol_type, jl_array_any_type),
                        jl_emptysvec, 0, 1, 2);

    jl_value_t *symornothing[2] = { (jl_value_t*)jl_symbol_type, (jl_value_t*)jl_nothing_type };
    jl_linenumbernode_type =
        jl_new_datatype(jl_symbol("LineNumberNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "line", "file"),
                        jl_svec(2, jl_long_type, jl_type_union(symornothing, 2)),
                        jl_emptysvec, 0, 0, 2);

    jl_lineinfonode_type =
        jl_new_datatype(jl_symbol("LegacyLineInfoNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(3, "file", "line", "inlined_at"),
                        jl_svec(3, jl_symbol_type, jl_int32_type, jl_int32_type),
                        jl_emptysvec, 0, 0, 3);

    jl_gotonode_type =
        jl_new_datatype(jl_symbol("GotoNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "label"),
                        jl_svec(1, jl_long_type),
                        jl_emptysvec, 0, 0, 1);
    XX(gotonode);

    jl_gotoifnot_type =
        jl_new_datatype(jl_symbol("GotoIfNot"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "cond", "dest"),
                        jl_svec(2, jl_any_type, jl_long_type),
                        jl_emptysvec, 0, 0, 2);
    XX(gotoifnot);

    jl_enternode_type =
        jl_new_datatype(jl_symbol("EnterNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "catch_dest", "scope"),
                        jl_svec(2, jl_long_type, jl_any_type),
                        jl_emptysvec, 0, 0, 1);
    XX(enternode);

    jl_returnnode_type =
        jl_new_datatype(jl_symbol("ReturnNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "val"),
                        jl_svec(1, jl_any_type),
                        jl_emptysvec, 0, 0, 0);
    XX(returnnode);

    jl_pinode_type =
        jl_new_datatype(jl_symbol("PiNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "val", "typ"),
                        jl_svec(2, jl_any_type, jl_any_type),
                        jl_emptysvec, 0, 0, 2);
    XX(pinode);

    jl_phinode_type =
        jl_new_datatype(jl_symbol("PhiNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(2, "edges", "values"),
                        jl_svec(2, jl_array_int32_type, jl_array_any_type),
                        jl_emptysvec, 0, 0, 2);
    XX(phinode);

    jl_phicnode_type =
        jl_new_datatype(jl_symbol("PhiCNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "values"),
                        jl_svec(1, jl_array_any_type),
                        jl_emptysvec, 0, 0, 1);
    XX(phicnode);

    jl_upsilonnode_type =
        jl_new_datatype(jl_symbol("UpsilonNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "val"),
                        jl_svec(1, jl_any_type),
                        jl_emptysvec, 0, 0, 0);
    XX(upsilonnode);

    jl_quotenode_type =
        jl_new_datatype(jl_symbol("QuoteNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "value"),
                        jl_svec(1, jl_any_type),
                        jl_emptysvec, 0, 0, 1);
    XX(quotenode);

    jl_newvarnode_type =
        jl_new_datatype(jl_symbol("NewvarNode"), core, jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(1, "slot"),
                        jl_svec(1, jl_slotnumber_type),
                        jl_emptysvec, 0, 0, 1);

    jl_debuginfo_type =
        jl_new_datatype(jl_symbol("DebugInfo"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(4,
                            "def",
                            "linetable",
                            "edges",
                            "codelocs"),
                        jl_svec(4,
                            jl_any_type, // union(jl_method_instance_type, jl_method_type, jl_symbol_type),
                            jl_any_type, // union(jl_nothing, jl_debuginfo_type)
                            jl_simplevector_type, // memory{debuginfo}
                            jl_string_type),
                        jl_emptysvec, 0, 0, 4);
    jl_debuginfo_type->name->mayinlinealloc = 0;

    jl_code_info_type =
        jl_new_datatype(jl_symbol("CodeInfo"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(23,
                            "code",
                            "debuginfo",
                            "ssavaluetypes",
                            "ssaflags",
                            "slotnames",
                            "slotflags",
                            "slottypes",
                            "rettype",
                            "parent",
                            "edges",
                            "min_world",
                            "max_world",
                            "method_for_inference_limit_heuristics",
                            "nargs",
                            "propagate_inbounds",
                            "has_fcall",
                            "has_image_globalref",
                            "nospecializeinfer",
                            "isva",
                            "inlining",
                            "constprop",
                            "purity",
                            "inlining_cost"),
                        jl_svec(23,
                            jl_array_any_type,
                            jl_debuginfo_type,
                            jl_any_type,
                            jl_array_uint32_type,
                            jl_array_symbol_type,
                            jl_array_uint8_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type, // prefers svec, but tolerates Vector{Any}
                            jl_ulong_type,
                            jl_ulong_type,
                            jl_any_type,
                            jl_ulong_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_uint8_type,
                            jl_uint8_type,
                            jl_uint16_type,
                            jl_uint16_type),
                        jl_emptysvec,
                        0, 1, 22);

    jl_method_type =
        jl_new_datatype(jl_symbol("Method"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(33,
                            "name",
                            "module",
                            "file",
                            "line",
                            "dispatch_status", // atomic
                            "interferences", // atomic
                            "primary_world", // atomic
                            "sig",
                            "specializations", // !const
                            "speckeyset", // !const
                            "slot_syms",
                            "external_mt",
                            "source", // !const
                            "debuginfo", // !const
                            "unspecialized", // !const
                            "generator", // !const
                            "roots", // !const
                            "root_blocks", // !const
                            "nroots_sysimg",
                            "ccallable", // !const
                            "invokes", // !const
                            "recursion_relation", // !const
                            "nargs",
                            "called",
                            "nospecialize",
                            "nkw",
                            "isva",
                            "is_for_opaque_closure",
                            "nospecializeinfer",
                            "did_scan_source",
                            "constprop",
                            "max_varargs",
                            "purity"),
                        jl_svec(33,
                            jl_symbol_type,
                            jl_module_type,
                            jl_symbol_type,
                            jl_int32_type,
                            jl_uint8_type,
                            jl_memory_any_type,
                            jl_ulong_type,
                            jl_type_type,
                            jl_any_type, // union(jl_simplevector_type, jl_method_instance_type),
                            jl_genericmemory_type, // union(jl_memory_uint8_type, jl_memory_uint16_type, jl_memory_uint32_type, jl_memory_uint64_type, jl_memory_any_type)
                            jl_string_type,
                            jl_any_type,
                            jl_any_type,
                            jl_debuginfo_type,
                            jl_any_type, // jl_method_instance_type
                            jl_any_type,
                            jl_array_any_type,
                            jl_array_uint64_type,
                            jl_int32_type,
                            jl_simplevector_type,
                            jl_any_type,
                            jl_any_type,
                            jl_int32_type,
                            jl_int32_type,
                            jl_int32_type,
                            jl_int32_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_bool_type,
                            jl_uint8_type,
                            jl_uint8_type,
                            jl_uint8_type,
                            jl_uint16_type),
                        jl_emptysvec,
                        0, 1, 10);
    //const static uint32_t method_constfields[] = { 0b0, 0b0 }; // (1<<0)|(1<<1)|(1<<2)|(1<<3)|(1<<6)|(1<<9)|(1<<10)|(1<<17)|(1<<21)|(1<<22)|(1<<23)|(1<<24)|(1<<25)|(1<<26)|(1<<27)|(1<<28)|(1<<29)|(1<<30);
    //jl_method_type->name->constfields = method_constfields;
    const static uint32_t method_atomicfields[] = { 0x20000070, 0x0 }; // (1<<4)|(1<<5)|(1<<6)|(1<<29)
    jl_method_type->name->atomicfields = method_atomicfields;

    jl_method_instance_type =
        jl_new_datatype(jl_symbol("MethodInstance"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(9,
                            "def",
                            "specTypes",
                            "sparam_vals",
                            "backedges",
                            "cache",
                            "cache_with_orig",
                            "flags",
                            "dispatch_status",
                            "precompile"),
                        jl_svec(9,
                            jl_new_struct(jl_uniontype_type, jl_method_type, jl_module_type),
                            jl_any_type,
                            jl_simplevector_type,
                            jl_array_any_type,
                            jl_any_type/*jl_code_instance_type*/,
                            jl_bool_type,
                            jl_bool_type,
                            jl_uint8_type,
                            jl_bool_type),
                        jl_emptysvec,
                        0, 1, 3);
    // These fields should be constant, but Serialization wants to mutate them in initialization
    //const static uint32_t method_instance_constfields[1] = { 0b00000111 }; // fields 1, 2, 3
    const static uint32_t method_instance_atomicfields[1]  = { 0b111010000 }; // fields 5, 7, 8, 9
    //Fields 4 and 5 must be protected by method->write_lock, and thus all operations on jl_method_instance_t are threadsafe.
    //jl_method_instance_type->name->constfields = method_instance_constfields;
    jl_method_instance_type->name->atomicfields = method_instance_atomicfields;

    jl_code_instance_type =
        jl_new_datatype(jl_symbol("CodeInstance"), core,
                        jl_any_type, jl_emptysvec,
                        jl_perm_symsvec(20,
                            "def",
                            "owner",
                            "next",
                            "min_world",
                            "max_world",
                            "rettype",
                            "exctype",
                            "rettype_const",
                            "inferred",
                            "debuginfo",
                            "edges",
                            "analysis_results",
                            "ipo_purity_bits",
                            "time_infer_total",
                            "time_infer_cache_saved",
                            "time_infer_self",
                            "time_compile",
                            //"absolute_max",
                            "flags",
                            "invoke", "specptr"), // function object decls
                        jl_svec(20,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_ulong_type,
                            jl_ulong_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_any_type,
                            jl_debuginfo_type,
                            jl_simplevector_type,
                            jl_any_type,
                            jl_uint32_type,
                            jl_uint16_type,
                            jl_uint16_type,
                            jl_uint16_type,
                            jl_uint16_type,
                            //jl_bool_type,
                            jl_uint8_type,
                            jl_any_type, jl_any_type), // fptrs
                        jl_emptysvec,
                        0, 1, 1);
    jl_svecset(jl_code_instance_type->types, 2, jl_code_instance_type);
    const static uint32_t code_instance_constfields[1]  = { 0b00001110000011100011 }; // Set fields 1, 2, 6-8, 14-16 as const
    const static uint32_t code_instance_atomicfields[1] = { 0b11110001011100011100 }; // Set fields 3-5, 9-12, 13, 17-20 as atomic
    // Fields 4-5 are only operated on by construction and deserialization, so are effectively const at runtime
    // Fields ipo_purity_bits and analysis_results are not currently threadsafe or reliable, as they get mutated after optimization, but are not declared atomic
    // and there is no way to tell (during inference) if their value is finalized yet (to wait for them to be narrowed if applicable)
    jl_code_instance_type->name->constfields = code_instance_constfields;
    jl_code_instance_type->name->atomicfields = code_instance_atomicfields;

    jl_method_match_type = jl_new_datatype(jl_symbol("MethodMatch"), core, jl_any_type, jl_emptysvec,
                                       jl_perm_symsvec(4, "spec_types", "sparams", "method", "fully_covers"),
                                       jl_svec(4, jl_type_type, jl_simplevector_type, jl_method_type, jl_bool_type),
                                       jl_emptysvec, 0, 0, 4);

    jl_intrinsic_type = jl_new_primitivetype((jl_value_t*)jl_symbol("IntrinsicFunction"), core,
                                             jl_builtin_type, jl_emptysvec, 32);
    XX(intrinsic);

    // LLVMPtr{T, AS} where {T, AS}
    jl_tvar_t *elvar = tvar("T");
    tv = jl_svec2(elvar, tvar("AS"));
    jl_svec_t *tv_base = jl_svec1(elvar);
    jl_llvmpointer_type = (jl_unionall_t*)
        jl_new_primitivetype((jl_value_t*)jl_symbol("LLVMPtr"), core,
                             (jl_datatype_t*)jl_apply_type((jl_value_t*)jl_ref_type, jl_svec_data(tv_base), 1), tv,
                             sizeof(void*)*8)->name->wrapper;
    jl_llvmpointer_typename = ((jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)jl_llvmpointer_type))->name;

    // Type{T} where T<:Tuple
    tttvar = jl_new_typevar(jl_symbol("T"),
                            (jl_value_t*)jl_bottom_type,
                            (jl_value_t*)jl_anytuple_type);
    jl_anytuple_type_type = (jl_unionall_t*)jl_new_unionall(tttvar, (jl_value_t*)jl_wrap_Type((jl_value_t*)tttvar));

    jl_tvar_t *ntval_var = jl_new_typevar(jl_symbol("T"), (jl_value_t*)jl_bottom_type,
                                          (jl_value_t*)jl_anytuple_type);
    tv = jl_svec2(tvar("names"), ntval_var);
    jl_datatype_t *ntt = jl_new_datatype(jl_symbol("NamedTuple"), core, jl_any_type, tv,
                                         jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 0, 0);
    jl_namedtuple_type = (jl_unionall_t*)ntt->name->wrapper;
    // This was computed for a type without fields, but the fields depend on the parameters
    jl_datatype_t *ntt_primary = (jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)jl_namedtuple_type);
    ntt_primary->layout = NULL;
    ntt_primary->ismutationfree = ntt_primary->isidentityfree = 0;
    jl_namedtuple_typename = ntt->name;

    // Variable-sized (see jl_cancel_source_t) - only the fixed fields are exposed to
    // julia.
    jl_cancel_source_type = (jl_datatype_t*)
        jl_new_datatype(jl_symbol("CancellationTokenSource"), core, jl_any_type,
                        jl_emptysvec,
                        jl_perm_symsvec(7,
                                        "child_head",
                                        "waiters_head",
                                        "walk_lock",
                                        "state",
                                        "nparents",
                                        "dead_count",
                                        "reg_count"),
                        jl_svec(7,
                                jl_any_type, // Union{Nothing, CancellationTokenSource}, weak
                                jl_any_type, // Union{Nothing, WaitEntry}, strong
                                jl_any_type, // Union{Nothing, ReentrantLock}, strong
                                jl_uint8_type,
                                jl_uint16_type,
                                jl_uint32_type,
                                jl_uint32_type),
                        jl_emptysvec,
                        0, 1, 7);
    // Field 5 (nparents) is const; fields 1-4 (child_head, waiters_head,
    // walk_lock, state), 6 (dead_count) and 7 (reg_count) are atomic
    const static uint32_t cancel_source_constfields[1]  = { 0b0010000 };
    const static uint32_t cancel_source_atomicfields[1] = { 0b1101111 };
    jl_cancel_source_type->name->constfields = cancel_source_constfields;
    jl_cancel_source_type->name->atomicfields = cancel_source_atomicfields;
    XX(cancel_source);
    assert(jl_datatype_size(jl_cancel_source_type) == sizeof(jl_cancel_source_t));

    // Variable-sized (see jl_wait_entry_t) - only the fixed fields are exposed
    // to julia; the trailing wait slots are reached through the
    // jl_wait_entry_slot_* accessors.
    jl_wait_entry_type = (jl_datatype_t*)
        jl_new_datatype(jl_symbol("WaitEntryN"), core, jl_any_type,
                        jl_emptysvec,
                        jl_perm_symsvec(2,
                                        "task",
                                        "nslots"),
                        jl_svec(2,
                                jl_any_type, // Union{Nothing, Task}
                                jl_uint32_type),
                        jl_emptysvec,
                        0, 1, 2);
    // Field 2 (nslots) is const; field 1 (task) is atomic (accessed
    // relaxed - see jl_wait_entry_t)
    const static uint32_t wait_entry_constfields[1] = { 0b10 };
    const static uint32_t wait_entry_atomicfields[1] = { 0b01 };
    jl_wait_entry_type->name->constfields = wait_entry_constfields;
    jl_wait_entry_type->name->atomicfields = wait_entry_atomicfields;
    XX(wait_entry);
    assert(jl_datatype_size(jl_wait_entry_type) == sizeof(jl_wait_entry_t));

    jl_task_type = (jl_datatype_t*)
        jl_new_datatype(jl_symbol("Task"),
                        NULL,
                        jl_any_type,
                        jl_emptysvec,
                        jl_perm_symsvec(32,
                                        "next",
                                        "queue",
                                        "storage",
                                        "donenotify",
                                        "result",
                                        "scope",
                                        "code",
                                        "_state",
                                        "sticky",
                                        "priority",
                                        "_isexception",
                                        "preempt_request",
                                        "bound_cancel_default",
                                        "pad02",
                                        "rngState0",
                                        "rngState1",
                                        "rngState2",
                                        "rngState3",
                                        "rngState4",
                                        "metrics_enabled",
                                        "pad10",
                                        "pad11",
                                        "pad12",
                                        "first_enqueued_at",
                                        "last_started_running_at",
                                        "running_time_ns",
                                        "finished_at",
                                        "waiting_on",
                                        "cached_wait_entry",
                                        "cached_cancel_entry",
                                        "invoked",
                                        "bound_cancel_token"),
                        jl_svec(32,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_uint8_type,
                                jl_bool_type,
                                jl_uint16_type,
                                jl_bool_type,
                                jl_uint8_type,
                                jl_uint8_type,
                                jl_uint8_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_bool_type,
                                jl_uint8_type,
                                jl_uint8_type,
                                jl_uint8_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_uint64_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type,
                                jl_any_type),
                        jl_emptysvec,
                        0, 1, 6);
    XX(task);
    jl_value_t *listt = jl_new_struct(jl_uniontype_type, jl_task_type, jl_nothing_type);
    jl_svecset(jl_task_type->types, 0, listt);
    // Declare bound_cancel_token as Union{Nothing, CancellationTokenSource}
    // so reads narrow with a `=== nothing` check instead of a type-tag load
    // (the tag load is a volatile unsafe point that would tear a published
    // reset region on every cache-hit token lookup).
    jl_value_t *boundt = jl_new_struct(jl_uniontype_type, (jl_value_t*)jl_cancel_source_type, jl_nothing_type);
    jl_svecset(jl_task_type->types, 31, boundt);
    // Set field 20 (metrics_enabled) as const
    // Set fields 8 (_state), 12 (preempt_request), 24-27 (metric counters),
    // 28 (waiting_on) and 32 (bound_cancel_token) as atomic
    const static uint32_t task_constfields[1]  = { 0b00000000000010000000000000000000 };
    const static uint32_t task_atomicfields[1] = { 0b10001111100000000000100010000000 };
    jl_task_type->name->constfields = task_constfields;
    jl_task_type->name->atomicfields = task_atomicfields;

    tv = jl_svec2(tvar("A"), tvar("R"));
    jl_opaque_closure_type = (jl_unionall_t*)jl_new_datatype(jl_symbol("OpaqueClosure"), core, jl_function_type, tv,
        // N.B.: OpaqueClosure call code relies on specptr being field 5.
        // Update that code if you change this.
        jl_perm_symsvec(5, "captures", "world", "source", "invoke", "specptr"),
        jl_svec(5, jl_any_type, jl_long_type, jl_any_type, pointer_void, pointer_void),
        jl_emptysvec, 0, 0, 5)->name->wrapper;
    jl_opaque_closure_typename = ((jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)jl_opaque_closure_type))->name;
    jl_compute_field_offsets((jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)jl_opaque_closure_type));

    // complete builtin type metadata
    jl_uint8pointer_type = (jl_datatype_t*)jl_apply_type1((jl_value_t*)jl_pointer_type, (jl_value_t*)jl_uint8_type);
    jl_svecset(jl_datatype_type->types, 5, jl_voidpointer_type);
    jl_svecset(jl_datatype_type->types, 6, jl_int32_type);
    jl_svecset(jl_datatype_type->types, 7, jl_uint16_type);
    jl_svecset(jl_typename_type->types, 1, jl_module_type);
    jl_svecset(jl_typename_type->types, 4, jl_voidpointer_type);
    jl_svecset(jl_typename_type->types, 5, jl_voidpointer_type);
    jl_svecset(jl_typename_type->types, 6, jl_type_type);
    jl_svecset(jl_typename_type->types, 7, jl_type_type);
    jl_svecset(jl_typename_type->types, 11, jl_long_type);
    jl_svecset(jl_typename_type->types, 12, jl_int32_type);
    jl_svecset(jl_typename_type->types, 13, jl_int32_type);
    jl_svecset(jl_typename_type->types, 14, jl_uint8_type);
    jl_svecset(jl_typename_type->types, 15, jl_uint8_type);
    jl_svecset(jl_typename_type->types, 16, jl_uint8_type);
    jl_svecset(jl_typename_type->types, 17, jl_bool_type);
    jl_svecset(jl_methcache_type->types, 1, jl_long_type); // voidpointer
    jl_svecset(jl_methcache_type->types, 2, jl_long_type); // uint32_t plus alignment
    jl_svecset(jl_methtable_type->types, 3, jl_module_type);
    jl_svecset(jl_method_type->types, 14, jl_method_instance_type);
    //jl_svecset(jl_debuginfo_type->types, 0, jl_method_instance_type); // union(jl_method_instance_type, jl_method_type, jl_symbol_type)
    jl_svecset(jl_method_instance_type->types, 4, jl_code_instance_type);
    jl_svecset(jl_code_instance_type->types, 18, jl_voidpointer_type);
    jl_svecset(jl_code_instance_type->types, 19, jl_voidpointer_type);
    jl_svecset(jl_binding_type->types, 0, jl_globalref_type);
    jl_svecset(jl_binding_type->types, 3, jl_array_any_type);
    jl_value_t *partition_next_types[2] = { (jl_value_t*)jl_binding_partition_type, (jl_value_t*)jl_binding_type };
    jl_svecset(jl_binding_partition_type->types, 3, jl_type_union(partition_next_types, 2));
    jl_value_t *wait_entry_task_types[2] = { (jl_value_t*)jl_nothing_type, (jl_value_t*)jl_task_type };
    jl_svecset(jl_wait_entry_type->types, 0, jl_type_union(wait_entry_task_types, 2));

    jl_compute_field_offsets(jl_datatype_type);
    jl_compute_field_offsets(jl_typename_type);
    jl_compute_field_offsets(jl_uniontype_type);
    jl_compute_field_offsets(jl_intersect_type);
    jl_compute_field_offsets(jl_typeeq_type);
    jl_compute_field_offsets(jl_typeegal_type);
    jl_compute_field_offsets(jl_tvar_type);
    jl_compute_field_offsets(jl_methtable_type);
    jl_compute_field_offsets(jl_methcache_type);
    jl_compute_field_offsets(jl_method_instance_type);
    jl_compute_field_offsets(jl_code_instance_type);
    jl_compute_field_offsets(jl_unionall_type);
    jl_compute_field_offsets(jl_simplevector_type);
    jl_compute_field_offsets(jl_symbol_type);
    jl_compute_field_offsets(jl_binding_partition_type);
    // now with the size of the whole C struct (see `hidden_struct_size`)
    jl_compute_field_offsets(jl_method_type);
    jl_compute_field_offsets(jl_task_type);
    assert(jl_datatype_size(jl_method_type) == sizeof(jl_method_t));
    assert(jl_datatype_size(jl_task_type) == sizeof(jl_task_t));
    assert(jl_datatype_size(jl_unionall_type) == sizeof(jl_unionall_t));

    // types whose instances hold data that their Julia-visible fields do not describe
    jl_method_type->name->hiddenfields = 1; // writelock, interp_sites
    jl_task_type->name->hiddenfields = 1; // stack, context, gcstack, ...
    jl_unionall_type->name->hiddenfields = 1; // flags
    jl_cancel_source_type->name->hiddenfields = 1; // trailing parent links
    jl_wait_entry_type->name->hiddenfields = 1; // trailing slots
    // opaque layouts
    jl_module_type->name->hiddenfields = 1;
    jl_symbol_type->name->hiddenfields = 1;
    jl_string_type->name->hiddenfields = 1;
    jl_simplevector_type->name->hiddenfields = 1;
    jl_genericmemory_typename->hiddenfields = 1;

    // override ismutationfree for builtin types that are mutable for identity
    jl_string_type->ismutationfree = jl_string_type->isidentityfree = 1;
    jl_symbol_type->ismutationfree = jl_symbol_type->isidentityfree = 1;
    // not `jl_simplevector_type`: it is compared by its elements, but these can have an identity
    jl_typename_type->ismutationfree = 1;
    jl_datatype_type->ismutationfree = 1;
    jl_uniontype_type->ismutationfree = 1;
    jl_intersect_type->ismutationfree = 1;
    jl_unionall_type->ismutationfree = 1;
    jl_typeeq_type->ismutationfree = 1;
    jl_typeegal_type->ismutationfree = 1;
    assert(((jl_datatype_t*)jl_array_any_type)->ismutationfree == 0);
    assert(((jl_datatype_t*)jl_array_uint8_type)->ismutationfree == 0);

    // Technically not ismutationfree, but there's a separate system to deal
    // with mutations for global state.
    jl_module_type->ismutationfree = 1;
    // Module object identity is determined by its name and parent name.
    jl_module_type->isidentityfree = 1;

    export_jl_small_typeof();
    export_jl_sysimg_globals();
}

static jl_value_t *core(const char *name) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED
{
    return jl_get_global(jl_core_module, jl_symbol(name));
}


// fetch references to things defined in boot.jl
void post_boot_hooks(void)
{
    jl_char_type    = (jl_datatype_t*)core("Char");
    XX(char);
    jl_int8_type    = (jl_datatype_t*)core("Int8");
    XX(int8);
    jl_int16_type   = (jl_datatype_t*)core("Int16");
    XX(int16);
    jl_float16_type = (jl_datatype_t*)core("Float16");
    //XX(float16);
    jl_float32_type = (jl_datatype_t*)core("Float32");
    //XX(float32);
    jl_float64_type = (jl_datatype_t*)core("Float64");
    //XX(float64);
    jl_bfloat16_type = (jl_datatype_t*)core("BFloat16");
    //XX(bfloat16);
    jl_floatingpoint_type = (jl_datatype_t*)core("AbstractFloat");
    jl_number_type  = (jl_datatype_t*)core("Number");
    jl_signed_type  = (jl_datatype_t*)core("Signed");
    jl_datatype_t *jl_unsigned_type = (jl_datatype_t*)core("Unsigned");
    jl_datatype_t *jl_integer_type = (jl_datatype_t*)core("Integer");

    jl_gc_write_atomic(jl_bool_type, jl_bool_type->super, jl_datatype_t, jl_integer_type, relaxed);
    jl_gc_write_atomic(jl_uint8_type, jl_uint8_type->super, jl_datatype_t, jl_unsigned_type, relaxed);
    jl_gc_write_atomic(jl_uint16_type, jl_uint16_type->super, jl_datatype_t, jl_unsigned_type, relaxed);
    jl_gc_write_atomic(jl_uint32_type, jl_uint32_type->super, jl_datatype_t, jl_unsigned_type, relaxed);
    jl_gc_write_atomic(jl_uint64_type, jl_uint64_type->super, jl_datatype_t, jl_unsigned_type, relaxed);
    jl_gc_write_atomic(jl_int32_type, jl_int32_type->super, jl_datatype_t, jl_signed_type, relaxed);
    jl_gc_write_atomic(jl_int64_type, jl_int64_type->super, jl_datatype_t, jl_signed_type, relaxed);

    jl_stackovf_exception       = jl_new_struct_uninit((jl_datatype_t*)core("StackOverflowError"));
    jl_diverror_exception       = jl_new_struct_uninit((jl_datatype_t*)core("DivideError"));
    jl_undefref_exception       = jl_new_struct_uninit((jl_datatype_t*)core("UndefRefError"));
    jl_interrupt_exception      = jl_new_struct_uninit((jl_datatype_t*)core("InterruptException"));
    jl_memory_exception         = jl_new_struct_uninit((jl_datatype_t*)core("OutOfMemoryError"));
    jl_readonlymemory_exception = jl_new_struct_uninit((jl_datatype_t*)core("ReadOnlyMemoryError"));
    jl_precompilable_error      = jl_new_struct_uninit((jl_datatype_t*)core("PrecompilableError"));

    jl_errorexception_type   = (jl_datatype_t*)core("ErrorException");
    jl_undefvarerror_type    = (jl_datatype_t*)core("UndefVarError");
    jl_fielderror_type       = (jl_datatype_t*)core("FieldError");
    jl_atomicerror_type      = (jl_datatype_t*)core("ConcurrencyViolationError");
    jl_boundserror_type      = (jl_datatype_t*)core("BoundsError");
    jl_typeerror_type        = (jl_datatype_t*)core("TypeError");
    jl_argumenterror_type    = (jl_datatype_t*)core("ArgumentError");
    jl_methoderror_type      = (jl_datatype_t*)core("MethodError");
    jl_loaderror_type        = (jl_datatype_t*)core("LoadError");
    jl_initerror_type        = (jl_datatype_t*)core("InitError");
    jl_missingcodeerror_type = (jl_datatype_t*)core("MissingCodeError");

    jl_pair_type             = core("Pair");
    jl_value_t *kwcall_func  = core("kwcall");
    jl_kwcall_type = (jl_datatype_t*)jl_typeof(kwcall_func);
    jl_atomic_store_relaxed(&jl_kwcall_type->name->max_args, 0);

    // Initialize TypeApp type reference for mutually recursive types
    jl_typeapp_type = (jl_datatype_t*)core("TypeApp");
    // While a typegroup is defined, a TypeVar bound may be a TypeApp (see
    // jl_new_typevar), so declare the bound fields accordingly now that it exists
    jl_value_t *bound_types[3] = { (jl_value_t*)jl_anytype_type, (jl_value_t*)jl_tvar_type, (jl_value_t*)jl_typeapp_type };
    jl_value_t *bound_type = jl_type_union(bound_types, 3);
    jl_svecset(jl_tvar_type->types, 1, bound_type);
    jl_svecset(jl_tvar_type->types, 2, bound_type);

    jl_weakref_type = (jl_datatype_t*)core("WeakRef");
    jl_vecelement_typename = ((jl_datatype_t*)jl_unwrap_unionall(core("VecElement")))->name;
    jl_abioverride_type = (jl_datatype_t*)core("ABIOverride");

    jl_const_type = (jl_datatype_t*)core("Const");
    jl_partial_struct_type = (jl_datatype_t*)core("PartialStruct");
    jl_interconditional_type = (jl_datatype_t*)core("InterConditional");
    jl_partial_opaque_type = (jl_datatype_t*)core("PartialOpaque");
    jl_partial_task_type = (jl_datatype_t*)core("PartialTask");
    jl_possibly_ambiguous_type = (jl_datatype_t*)core("PossiblyAmbiguous");
    jl_inter_must_alias_type = (jl_datatype_t*)core("InterMustAlias");

    export_jl_small_typeof();
    export_jl_sysimg_globals();
}

#undef XX

#ifdef __cplusplus
}
#endif
