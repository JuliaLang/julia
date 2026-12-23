// This file is a part of Julia. License is MIT: https://julialang.org/license
//

/*
  modules and top-level bindings
*/
#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

// A fresh partition is the last (oldest) in its chain, so its `next` field holds
// a backreference to the owning binding rather than another partition. Callers
// that link it ahead of another partition overwrite this.
static jl_binding_partition_t *new_binding_partition(jl_binding_t *b) JL_CANSAFEPOINT
{
    jl_binding_partition_t *bpart = (jl_binding_partition_t*)jl_gc_alloc(jl_current_task->ptls, sizeof(jl_binding_partition_t), jl_binding_partition_type);
    bpart->restriction = NULL;
    bpart->kind = (size_t)PARTITION_KIND_GUARD;
    jl_atomic_store_relaxed(&bpart->min_world, 0);
    jl_atomic_store_relaxed(&bpart->max_world, (size_t)-1);
    jl_gc_write_atomic_fresh(bpart, bpart->next, jl_binding_partition_t, (jl_binding_partition_t*)b, relaxed);
    return bpart;
}

// Whether `p`, a value loaded from a partition's `next` field (or a binding's
// `partitions` field), refers to an actual partition, as opposed to NULL (an
// empty chain) or the owning-binding backreference stored in the last partition
// of a chain.
STATIC_INLINE int is_some_partition(jl_binding_partition_t *p) JL_NOTSAFEPOINT
{
    return p != NULL && jl_is_binding_partition((jl_value_t*)p);
}

// Recover the `jl_binding_t` that owns `bpart` by walking the chain to its end:
// the last (oldest) partition's `next` is a backreference to the owning binding.
JL_DLLEXPORT jl_binding_t *jl_binding_partition_owner(jl_binding_partition_t *bpart JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    jl_binding_partition_t *next = jl_atomic_load_relaxed(&bpart->next);
    while (is_some_partition(next)) {
        bpart = next;
        next = jl_atomic_load_relaxed(&bpart->next);
    }
    return (jl_binding_t*)next;
}

struct implicit_search_gap {
    _Atomic(jl_binding_partition_t *) *insert;
    jl_binding_partition_t *replace;
    jl_value_t *parent;

    size_t min_world;
    size_t max_world;
    size_t inherited_flags;
};

STATIC_INLINE jl_binding_partition_t *jl_get_binding_partition__(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world, struct implicit_search_gap *gap) JL_GLOBALLY_ROOTED
{
    // Iterate through the list of binding partitions, keeping track of where to insert a new one for an implicit
    // resolution if necessary.
    while (is_some_partition(gap->replace)) {
        size_t replace_min_world = jl_atomic_load_relaxed(&gap->replace->min_world);
        if (world >= replace_min_world)
            break;
        gap->insert = &gap->replace->next;
        gap->max_world = replace_min_world - 1;
        gap->parent = (jl_value_t*)gap->replace;
        // The last partition's `next` is the owning-binding backreference, so
        // `gap->replace` becomes that binding (not a partition) at end-of-chain.
        gap->replace = jl_atomic_load_relaxed(gap->insert);
    }
    if (is_some_partition(gap->replace) && world <= jl_atomic_load_relaxed(&gap->replace->max_world)) {
        return gap->replace;
    }
    gap->min_world = is_some_partition(gap->replace) ? jl_atomic_load_relaxed(&gap->replace->max_world) + 1 : 0;
    if (is_some_partition(gap->replace))
        gap->inherited_flags = gap->replace->kind & PARTITION_MASK_FLAG;
    else
        gap->inherited_flags = 0;
    return NULL;
}

STATIC_INLINE jl_binding_partition_t *jl_get_binding_partition_if_present(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world, struct implicit_search_gap *gap)
{
    gap->parent = (jl_value_t*)b;
    gap->insert = &b->partitions;
    gap->replace = jl_atomic_load_relaxed(gap->insert);
    gap->min_world = 0;
    gap->max_world = ~(size_t)0;
    gap->inherited_flags = 0;
    return jl_get_binding_partition__(b, world, gap);
}

struct implicit_search_resolution {
    enum jl_partition_kind ultimate_kind;
    jl_value_t *binding_or_const;
    size_t min_world;
    size_t max_world;
    int should_be_reexported;  // Set if resolved through a using with JL_MODULE_USING_REEXPORT
    //// Not semantic, but used for reflection.
    // If non-null, the unique module from which this binding was imported
    jl_module_t *debug_only_import_from;
    // If non-null, the unique binding imported. For PARTITION_KIND_IMPLICIT_GLOBAL, always matches binding_or_const.
    // Must have trust_cache = 0.
    jl_binding_t *debug_only_ultimate_binding;
    // Deprecation flags (PARTITION_FLAG_DEPRECATED / _DEPWARN, together with
    // _IMPLICITLY_DEPRECATED to mark their provenance) to set on the resolved
    // partition. A deprecated constant imported through `using` resolves to IMPLICIT_CONST
    // (its value), so -- unlike a deprecated global, whose flag lives on the leaf the depwarn
    // walk reaches -- there is no leaf to carry the deprecation. Recording it here and OR-ing
    // it onto the importer's partition lets the walk (and `isdeprecated`)
    // find it directly on the resolved partition, so access through `using` warns consistently
    // for constants and globals. It is OR-ed together when constants unify.
    size_t deprecation_flags;
};

static const size_t DEPWARN_FLAGS = PARTITION_FLAG_DEPRECATED | PARTITION_FLAG_DEPWARN | PARTITION_FLAG_IMPLICITLY_DEPRECATED;
// Flags that implicit resolution determines
static const size_t IMPLICIT_FLAGS = DEPWARN_FLAGS | PARTITION_FLAG_IMPLICITLY_EXPORTED;

// Whether the deprecation comes from the imported binding. If it was removed from an implicit import again, only
// _IMPLICITLY_DEPRECATED is set, to not restore it when the import is resolved again.
static int is_implicitly_deprecated(size_t flags) JL_NOTSAFEPOINT
{
    return (flags & PARTITION_FLAG_IMPLICITLY_DEPRECATED) && (flags & PARTITION_FLAG_DEPRECATED);
}

// Flags to carry over when replacing a partition. Deprecation and reexports set by implicit
// resolution belong to the imported binding, so they do not survive replacement; explicitly
// set deprecation and exports do.
size_t jl_carried_binding_flags(jl_binding_partition_t *bpart) JL_NOTSAFEPOINT
{
    size_t flags = bpart->kind & PARTITION_MASK_FLAG & ~(size_t)PARTITION_FLAG_IMPLICITLY_EXPORTED;
    if (is_implicitly_deprecated(flags))
        flags &= ~DEPWARN_FLAGS;
    return flags;
}

static size_t WORLDMAX(size_t a, size_t b) JL_NOTSAFEPOINT { return a > b ? a : b; }
static size_t WORLDMIN(size_t a, size_t b) JL_NOTSAFEPOINT { return a > b ? b : a; }

static void update_implicit_resolution(struct implicit_search_resolution *to_update, struct implicit_search_resolution resolution)
{
    if (resolution.ultimate_kind == PARTITION_KIND_GUARD) {
        // Ignore guard imports
        return;
    }
    // If only deprecated imports are ambiguous, others still take precedence over them, so that stays deprecated.
    // But there is no access to warn about.
    if (resolution.ultimate_kind == PARTITION_KIND_FAILED)
        resolution.deprecation_flags &= ~(size_t)PARTITION_FLAG_DEPWARN;
    if (to_update->ultimate_kind == PARTITION_KIND_GUARD) {
        to_update->ultimate_kind = resolution.ultimate_kind;
        to_update->binding_or_const = resolution.binding_or_const;
        to_update->deprecation_flags = resolution.deprecation_flags;
        to_update->debug_only_import_from = resolution.debug_only_import_from;
        to_update->debug_only_ultimate_binding = resolution.debug_only_ultimate_binding;
        return;
    }
    int same;
    if (resolution.ultimate_kind != to_update->ultimate_kind) {
        same = 0;
    }
    else if (resolution.ultimate_kind == PARTITION_KIND_IMPLICIT_CONST) {
        // Unify constants by `egal`
        same = jl_egal(resolution.binding_or_const, to_update->binding_or_const);
    }
    else {
        same = resolution.binding_or_const == to_update->binding_or_const;
    }
    if (same) {
        // Deprecation is weak: unified constants are deprecated only if every contributing
        // import was (`impstate`/`depimpstate` keep deprecated and non-deprecated resolutions
        // apart, so this only OR-s together same-strength imports).
        to_update->deprecation_flags |= resolution.deprecation_flags;
        if (resolution.debug_only_import_from != to_update->debug_only_import_from) {
            to_update->debug_only_import_from = NULL;
        }
        if (resolution.debug_only_ultimate_binding != to_update->debug_only_ultimate_binding) {
            to_update->debug_only_ultimate_binding = NULL;
        }
        return;
    }
    to_update->ultimate_kind = PARTITION_KIND_FAILED;
    to_update->binding_or_const = NULL;
    to_update->deprecation_flags &= ~(size_t)PARTITION_FLAG_DEPWARN;
    to_update->debug_only_import_from = NULL;
    to_update->debug_only_ultimate_binding = NULL;
}

static jl_binding_partition_t *jl_implicit_import_resolved(jl_binding_t *b, struct implicit_search_gap gap, struct implicit_search_resolution resolution) JL_CANSAFEPOINT
{
    // The deprecation flags come from the resolution (the imported binding), not from the
    // importer's own inherited flags, so a stale deprecation from a prior resolution of this
    // binding does not persist across a re-resolution (e.g. after the source is un-deprecated).
    size_t new_kind = resolution.ultimate_kind | (gap.inherited_flags & ~IMPLICIT_FLAGS) | resolution.deprecation_flags;
    // If the resolution indicates this should be reexported, add the implicit export flag
    if (resolution.should_be_reexported) {
        new_kind |= PARTITION_FLAG_IMPLICITLY_EXPORTED;
    }
    size_t new_max_world = gap.max_world < resolution.max_world ? gap.max_world : resolution.max_world;
    size_t new_min_world = gap.min_world > resolution.min_world ? gap.min_world : resolution.min_world;
    jl_binding_partition_t *next = gap.replace;
    if (jl_is_binding_partition(gap.parent)) {
        // Check if we can merge this into the previous binding partition
        jl_binding_partition_t *prev = (jl_binding_partition_t *)gap.parent;
        assert(new_max_world != ~(size_t)0); // It is inconsistent to have a gap with `gap.parent` set, but max_world == ~(size_t)0
        size_t expected_prev_min_world = new_max_world + 1;
        if (prev->restriction == resolution.binding_or_const && prev->kind == new_kind) {
retry:
            if (!jl_atomic_cmpswap(&prev->min_world, &expected_prev_min_world, new_min_world)) {
                if (expected_prev_min_world <= new_min_world) {
                    return prev;
                }
                else if (expected_prev_min_world <= new_max_world) {
                    // Concurrent modification of the partition. However, our lookup is still valid,
                    // so we should still be able to extend the partition.
                    goto retry;
                }
                // There remains a gap - proceed
            } else {
                if (is_some_partition(next)) {
                    size_t next_min_world = jl_atomic_load_relaxed(&next->min_world);
                    expected_prev_min_world = new_min_world;
                    for (;;) {
                        // We've updated the previous partition - check if we've closed a gap
                        size_t next_max_world = jl_atomic_load_relaxed(&next->max_world);
                        if (next_max_world >= expected_prev_min_world-1 && next->kind == new_kind && next->restriction == resolution.binding_or_const) {
                            if (jl_atomic_cmpswap(&prev->min_world, &expected_prev_min_world, next_min_world)) {
                                jl_binding_partition_t *nextnext = jl_atomic_load_relaxed(&next->next);
                                jl_gc_wb(prev, (void*)&prev->next, nextnext);
                                if (!jl_atomic_cmpswap(&prev->next, &next, nextnext)) {
                                    // `next` may have been merged into its subsequent partition - we need to retry
                                    assert(is_some_partition(next));
                                    continue;
                                }
                                // N.B.: This can lose modifications to next->{min_world, next}.
                                // However, those modifications could only have been for another implicit
                                // partition, so we are ok to lose them and recompute them later if necessary.
                            }
                            assert(expected_prev_min_world <= new_min_world);
                        }
                        break;
                    }
                }
                return prev;
            }
        }
    }
    jl_binding_partition_t *new_bpart = new_binding_partition(b);
    jl_atomic_store_relaxed(&new_bpart->max_world, new_max_world);
    new_bpart->kind = new_kind;
    jl_gc_write_fresh(new_bpart, new_bpart->restriction, jl_value_t, resolution.binding_or_const);

    if (is_some_partition(next)) {
        // See if we can merge the next partition into this one
        size_t next_max_world = jl_atomic_load_relaxed(&next->max_world);
        if (next_max_world == new_min_world - 1 && next->kind == new_kind && next->restriction == resolution.binding_or_const) {
            // See above for potentially losing modifications to next.
            new_min_world = jl_atomic_load_acquire(&next->min_world);
            next = jl_atomic_load_relaxed(&next->next);
        }
    }

    jl_atomic_store_relaxed(&new_bpart->min_world, new_min_world);
    if (is_some_partition(next))
        jl_atomic_store_relaxed(&new_bpart->next, next);
    // else `new_bpart` is the last in the chain, so leave its `next` as the
    // owning-binding backreference set by `new_binding_partition`.
    jl_gc_wb(gap.parent, (void*)gap.insert, new_bpart);
    if (!jl_atomic_cmpswap(gap.insert, &gap.replace, new_bpart))
        return NULL;
    return new_bpart;
}

// What `settle_implicit_imports` has found out about an implicit import
enum {
    IMPORT_IGNORES_DEPRECATED = 0x1, // it has sources that are not deprecated
    IMPORT_RESOLVES = 0x2,
    IMPORT_HAS_SOURCE = 0x4, // even if it is not known yet what that resolves to
    IMPORT_IS_REEXPORTED = 0x8
};
enum { MAX_ESTIMATE, MIN_ESTIMATE };

// An implicit import that is being resolved. It can depend on implicit imports into the modules that its own
// module is `using`, if those reexport names or are not resolved yet. The dependencies can form cycles, so this
// collects all of them first, and then passes on what they resolve to until nothing changes anymore.
typedef struct _implicit_import_t {
    jl_binding_t *b;
    struct implicit_search_gap gap; // where to cache the resolution, unless there is a partition
    int has_partition;
    size_t deprecation_flags; // if they were set for this import, independently of what it resolves to
    // What it gets from sources that are not deprecated, and from those that are
    struct implicit_search_resolution impstate;
    struct implicit_search_resolution depimpstate;
    // The same without other imports that are being resolved
    struct implicit_search_resolution known_impstate;
    struct implicit_search_resolution known_depimpstate;
    int has_source; // even if it is not known yet what that resolves to
    int use_depimpstate; // whether to pass on `depimpstate`
    int in_sink_component; // see `settle_implicit_imports`, also for `estimates`
    int estimates[2];
    int is_queued;
    size_t visited;
    size_t nreachable;
    struct _implicit_dependency_t *dependencies;
    struct _implicit_dependency_t *users;
} implicit_import_t;

// The way in which an implicit import gets a name from a module that it is `using`
typedef struct {
    jl_module_t *mod;
    int is_reexport; // whether it is `@reexport using`
    int is_explicit; // whether it leads through an explicit import in `mod`
    size_t flags; // of the partition in `mod`
} implicit_import_source_t;

typedef struct _implicit_dependency_t {
    implicit_import_source_t source;
    implicit_import_t *import;
    implicit_import_t *user;
    struct _implicit_dependency_t *next_dependency; // of `user`
    struct _implicit_dependency_t *next_user; // of `import`
} implicit_dependency_t;

typedef struct {
    size_t world;
    int trust_cache;
    size_t root_flags; // those of the partition of the first import, or of the one that will replace that
    // The worlds in which all of this is the same
    size_t min_world;
    size_t max_world;
    arraylist_t imports;
    htable_t import_for_binding; // if there is more than one
} implicit_resolver_t;

static implicit_import_t *find_implicit_import(implicit_resolver_t *resolver, jl_binding_t *b) JL_NOTSAFEPOINT
{
    implicit_import_t *root = (implicit_import_t*)resolver->imports.items[0];
    if (b == root->b)
        return root;
    if (resolver->imports.len == 1)
        return NULL;
    void *import = ptrhash_get(&resolver->import_for_binding, b);
    return import == HT_NOTFOUND ? NULL : (implicit_import_t*)import;
}

static implicit_import_t *add_implicit_import(implicit_resolver_t *resolver, jl_binding_t *b, size_t flags) JL_NOTSAFEPOINT
{
    implicit_import_t *import = (implicit_import_t*)calloc_s(sizeof(implicit_import_t));
    import->b = b;
    if ((flags & DEPWARN_FLAGS) != 0 && !is_implicitly_deprecated(flags))
        import->deprecation_flags = flags & DEPWARN_FLAGS;
    import->known_impstate.ultimate_kind = import->known_depimpstate.ultimate_kind = PARTITION_KIND_GUARD;
    if (resolver->imports.len == 1)
        htable_new(&resolver->import_for_binding, 0);
    if (resolver->imports.len > 0)
        ptrhash_put(&resolver->import_for_binding, b, import);
    arraylist_push(&resolver->imports, import);
    return import;
}

static void restrict_worlds(implicit_resolver_t *resolver, size_t min_world, size_t max_world) JL_NOTSAFEPOINT
{
    resolver->min_world = WORLDMAX(resolver->min_world, min_world);
    resolver->max_world = WORLDMIN(resolver->max_world, max_world);
}

// Add what an import gets from `source` to `impstate` or `depimpstate`. Returns whether that changed anything.
static int add_implicit_source(struct implicit_search_resolution *impstate, struct implicit_search_resolution *depimpstate,
                               implicit_import_source_t source, struct implicit_search_resolution resolution) JL_CANSAFEPOINT
{
    if (source.is_explicit)
        resolution.deprecation_flags = source.flags & DEPWARN_FLAGS;
    // Copy the imported binding's deprecation onto the importer's partition, marked implicit so it is
    // dropped again if the partition is replaced.
    int is_deprecated = (resolution.deprecation_flags & PARTITION_FLAG_DEPRECATED) != 0;
    resolution.deprecation_flags = is_deprecated ? resolution.deprecation_flags | PARTITION_FLAG_IMPLICITLY_DEPRECATED : 0;
    resolution.debug_only_import_from = source.mod;
    struct implicit_search_resolution *state = is_deprecated ? depimpstate : impstate;
    struct implicit_search_resolution old = *state;
    update_implicit_resolution(state, resolution);
    if (source.is_reexport)
        state->should_be_reexported = 1;
    return state->ultimate_kind != old.ultimate_kind || state->binding_or_const != old.binding_or_const ||
           state->deprecation_flags != old.deprecation_flags ||
           state->should_be_reexported != old.should_be_reexported ||
           state->debug_only_import_from != old.debug_only_import_from ||
           state->debug_only_ultimate_binding != old.debug_only_ultimate_binding;
}

static int is_reexported_import(implicit_import_t *import) JL_NOTSAFEPOINT
{
    return import->impstate.should_be_reexported || (import->use_depimpstate && import->depimpstate.should_be_reexported);
}

// Whether the user of `dep` can see the name in the module that it is `using`
static int is_visible_dependency(implicit_dependency_t *dep) JL_NOTSAFEPOINT
{
    return (dep->source.flags & PARTITION_FLAG_EXPORTED) || (!dep->source.is_explicit && is_reexported_import(dep->import));
}

// The same as `add_implicit_source` for another import that is being resolved
static int add_implicit_dependency(implicit_dependency_t *dep) JL_CANSAFEPOINT
{
    implicit_import_t *import = dep->import;
    if (!is_visible_dependency(dep) || !import->has_source)
        return 0;
    int changed = import != dep->user && !dep->user->has_source;
    dep->user->has_source |= changed;
    // Whether this is deprecated can depend on what it resolves to. If not, it is already known that it is a source.
    int is_known_source = dep->source.is_explicit || import->deprecation_flags;
    for (int deprecated = 0; deprecated <= import->use_depimpstate; deprecated++) {
        struct implicit_search_resolution resolution = deprecated ? import->depimpstate : import->impstate;
        if (resolution.ultimate_kind == PARTITION_KIND_GUARD && !is_known_source)
            continue;
        if (import->deprecation_flags)
            resolution.deprecation_flags = import->deprecation_flags;
        // An explicit import that leads back here is not another source for the name, but can still reexport it
        if (import == dep->user)
            resolution.ultimate_kind = PARTITION_KIND_GUARD;
        changed |= add_implicit_source(&dep->user->impstate, &dep->user->depimpstate, dep->source, resolution);
    }
    return changed;
}

static struct implicit_search_resolution current_implicit_resolution(implicit_import_t *import) JL_NOTSAFEPOINT
{
    int is_deprecated = import->impstate.ultimate_kind == PARTITION_KIND_GUARD &&
                        import->depimpstate.ultimate_kind != PARTITION_KIND_GUARD;
    struct implicit_search_resolution resolution = is_deprecated ? import->depimpstate : import->impstate;
    resolution.should_be_reexported = resolution.ultimate_kind != PARTITION_KIND_GUARD && is_reexported_import(import);
    if (import->deprecation_flags)
        resolution.deprecation_flags = import->deprecation_flags;
    return resolution;
}

// What an implicit import of `b` resolves to if that has the partition `bpart`
static struct implicit_search_resolution resolution_for_partition(jl_binding_t *b, jl_binding_partition_t *bpart) JL_NOTSAFEPOINT
{
    struct implicit_search_resolution resolution = { PARTITION_KIND_GUARD, NULL, 0, ~(size_t)0, 0, NULL, NULL, 0 };
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    resolution.deprecation_flags = bpart->kind & DEPWARN_FLAGS;
    if (kind == PARTITION_KIND_IMPLICIT_GLOBAL) {
        resolution.binding_or_const = bpart->restriction;
        resolution.debug_only_ultimate_binding = (jl_binding_t*)bpart->restriction;
        resolution.ultimate_kind = PARTITION_KIND_IMPLICIT_GLOBAL;
    } else if (kind == PARTITION_KIND_GLOBAL || kind == PARTITION_KIND_DECLARED || kind == PARTITION_KIND_BACKDATED_CONST) {
        resolution.binding_or_const = (jl_value_t *)b;
        resolution.debug_only_ultimate_binding = b;
        resolution.ultimate_kind = PARTITION_KIND_IMPLICIT_GLOBAL;
    } else if (jl_bkind_is_defined_constant(kind)) {
        assert(bpart->restriction);
        resolution.binding_or_const = bpart->restriction;
        resolution.ultimate_kind = PARTITION_KIND_IMPLICIT_CONST;
        resolution.debug_only_ultimate_binding = b;
    } else if (kind == PARTITION_KIND_FAILED) {
        resolution.debug_only_ultimate_binding = b;
        resolution.ultimate_kind = PARTITION_KIND_FAILED;
    }
    return resolution;
}

// Go through the modules that the one of `import` is `using`, and add the dependencies of `import` to `resolver`
static void collect_implicit_sources(implicit_resolver_t *resolver, implicit_import_t *import) JL_CANSAFEPOINT
{
    jl_module_t *m = import->b->globalref->mod;
    jl_sym_t *var = import->b->globalref->name;
    size_t world = resolver->world;

    JL_LOCK(&m->lock);
    int i = (int)module_usings_length(m) - 1;
    JL_UNLOCK(&m->lock);
    for (; i >= 0; --i) {
        JL_LOCK(&m->lock);
        struct _jl_module_using data = *module_usings_getidx(m, i);
        JL_UNLOCK(&m->lock);
        if (data.min_world > world) {
            restrict_worlds(resolver, 0, data.min_world - 1);
            continue;
        }
        if (data.max_world < world) {
            restrict_worlds(resolver, data.max_world + 1, ~(size_t)0);
            continue;
        }
        restrict_worlds(resolver, data.min_world, data.max_world);

        jl_module_t *imp = data.mod;
        uint8_t has_reexports = jl_atomic_load_relaxed(&imp->has_reexports);
        JL_GC_PROMISE_ROOTED(imp);
        jl_binding_t *tempb = jl_get_module_binding(imp, var, 0);
        if (!tempb) {
            // If the binding has never been allocated, it could not have been marked exported, so
            // it is irrelevant for our resolution. We can move on.
            // Exception: if this module has reexports, the binding might be reexported from another module,
            // so we need to create the binding to trigger implicit resolution
            if (!has_reexports)
                continue;
            tempb = jl_get_module_binding(imp, var, 1);  // Create the binding
        }

        struct implicit_search_gap gap;
        jl_binding_partition_t *tempbpart = jl_get_binding_partition_if_present(tempb, world, &gap);
        implicit_import_source_t source = { imp, (data.flags & JL_MODULE_USING_REEXPORT) != 0, 0,
            tempbpart ? (tempbpart->kind & PARTITION_MASK_FLAG) : gap.inherited_flags };

        // Look for an import that is being resolved first, since that can still have the partition of a definition
        // or explicit import that `jl_disable_binding` is about to delete.
        implicit_import_t *dependency = find_implicit_import(resolver, tempb);
        if (dependency == resolver->imports.items[0])
            source.flags = resolver->root_flags;
        while (!dependency && tempbpart && jl_bkind_is_some_explicit_import(jl_binding_kind(tempbpart))) {
            restrict_worlds(resolver, jl_atomic_load_relaxed(&tempbpart->min_world), jl_atomic_load_relaxed(&tempbpart->max_world));
            source.is_explicit = 1;
            tempb = (jl_binding_t*)tempbpart->restriction;
            tempbpart = jl_get_binding_partition_if_present(tempb, world, &gap);
            dependency = find_implicit_import(resolver, tempb);
        }

        if (!dependency && tempbpart && (resolver->trust_cache || !jl_bkind_is_some_implicit(jl_binding_kind(tempbpart)))) {
            restrict_worlds(resolver, jl_atomic_load_relaxed(&tempbpart->min_world), jl_atomic_load_relaxed(&tempbpart->max_world));
            struct implicit_search_resolution resolution = resolution_for_partition(tempb, tempbpart);
            if (jl_bpart_is_exported(source.flags) && resolution.ultimate_kind != PARTITION_KIND_GUARD)
                add_implicit_source(&import->known_impstate, &import->known_depimpstate, source, resolution);
            continue;
        }

        restrict_worlds(resolver, tempbpart ? jl_atomic_load_relaxed(&tempbpart->min_world) : gap.min_world, gap.max_world);
        if (!(source.flags & PARTITION_FLAG_EXPORTED) && (source.is_explicit || !has_reexports)) {
            // Not exported - skip. `jl_module_using` takes care of it if `imp` gets its first reexport.
            continue;
        }

        if (!dependency) {
            dependency = add_implicit_import(resolver, tempb, tempbpart ? tempbpart->kind : gap.inherited_flags);
            dependency->gap = gap;
            dependency->has_partition = tempbpart != NULL;
        }
        implicit_dependency_t *dep = (implicit_dependency_t*)malloc_s(sizeof(implicit_dependency_t));
        dep->source = source;
        dep->import = dependency;
        dep->user = import;
        dep->next_dependency = import->dependencies;
        import->dependencies = dep;
        dep->next_user = dependency->users;
        dependency->users = dep;
    }
}

// Pass on what the imports resolve to until nothing changes anymore. This only ever adds to that, so it ends, and
// the order does not matter. Which imports ignore deprecated sources is taken from the estimate `from`, or none if
// that is negative. Returns whether the result differs from the estimate `to`, which it replaces.
static int propagate_implicit_imports(implicit_resolver_t *resolver, int from, int to) JL_CANSAFEPOINT
{
    arraylist_t queue;
    arraylist_new(&queue, 0);
    for (size_t i = resolver->imports.len; i-- > 0;) {
        implicit_import_t *import = (implicit_import_t*)resolver->imports.items[i];
        import->impstate = import->known_impstate;
        import->depimpstate = import->known_depimpstate;
        import->has_source = import->impstate.ultimate_kind != PARTITION_KIND_GUARD ||
                           import->depimpstate.ultimate_kind != PARTITION_KIND_GUARD;
        import->use_depimpstate = from < 0 || !(import->estimates[from] & IMPORT_IGNORES_DEPRECATED) || import->in_sink_component;
        import->is_queued = 1;
        arraylist_push(&queue, import);
    }
    while (queue.len > 0) {
        implicit_import_t *import = (implicit_import_t*)arraylist_pop(&queue);
        import->is_queued = 0;
        for (implicit_dependency_t *dep = import->users; dep; dep = dep->next_user) {
            if (add_implicit_dependency(dep) && !dep->user->is_queued) {
                dep->user->is_queued = 1;
                arraylist_push(&queue, dep->user);
            }
        }
    }
    arraylist_free(&queue);
    int changed = 0;
    for (size_t i = 0; i < resolver->imports.len; i++) {
        implicit_import_t *import = (implicit_import_t*)resolver->imports.items[i];
        int estimate = 0;
        if (import->impstate.ultimate_kind != PARTITION_KIND_GUARD)
            estimate |= IMPORT_IGNORES_DEPRECATED | IMPORT_RESOLVES;
        if (import->depimpstate.ultimate_kind != PARTITION_KIND_GUARD)
            estimate |= IMPORT_RESOLVES;
        if (import->has_source)
            estimate |= IMPORT_HAS_SOURCE;
        if (is_reexported_import(import))
            estimate |= IMPORT_IS_REEXPORTED;
        changed |= (estimate ^ import->estimates[to]) & IMPORT_IGNORES_DEPRECATED;
        import->estimates[to] = estimate;
    }
    return changed;
}

// Count the imports that are reachable from `import` in the graph of those whose estimates differ, including itself
static size_t count_reachable_unsettled(implicit_import_t *import, size_t visited) JL_NOTSAFEPOINT
{
    size_t n = 0;
    arraylist_t queue;
    arraylist_new(&queue, 0);
    arraylist_push(&queue, import);
    import->visited = visited;
    for (; n < queue.len; n++) {
        import = (implicit_import_t*)queue.items[n];
        for (implicit_dependency_t *dep = import->dependencies; dep; dep = dep->next_dependency) {
            implicit_import_t *other = dep->import;
            int estimate = other->estimates[MAX_ESTIMATE];
            int differs = estimate ^ other->estimates[MIN_ESTIMATE];
            if (other->visited == visited || !differs || !is_visible_dependency(dep))
                continue;
            int is_deprecated = dep->source.is_explicit ? (dep->source.flags & PARTITION_FLAG_DEPRECATED) != 0 :
                                other->deprecation_flags ? (other->deprecation_flags & PARTITION_FLAG_DEPRECATED) != 0 :
                                !(estimate & IMPORT_IGNORES_DEPRECATED);
            // If it is ignored, all that matters is whether it is a source at all
            if (is_deprecated && !import->in_sink_component && (import->estimates[MAX_ESTIMATE] & IMPORT_IGNORES_DEPRECATED)) {
                if (dep->source.is_explicit || (dep->source.flags & PARTITION_FLAG_EXPORTED))
                    differs &= ~IMPORT_IS_REEXPORTED;
                if (!(differs & (IMPORT_HAS_SOURCE | IMPORT_IS_REEXPORTED)))
                    continue;
            }
            other->visited = visited;
            arraylist_push(&queue, other);
        }
    }
    arraylist_free(&queue);
    return n;
}

// Find out what the imports resolve to. An import ignores deprecated sources if it has others, which depends on what
// those resolve to. So this computes an alternating fixpoint: it starts from an upper estimate for which imports have
// others. If all of those ignore the deprecated ones, some may turn out to not have others, which provides a lower
// estimate, and so on. Usually, both soon agree. If not, there is a cycle like this, where `Dep.x` is deprecated:
//
//     module A; using Dep; module B; import ..A: x; export x; end; module C; using ..B; export x; end; using .C; end
//
// `B.x` is not deprecated, since explicit imports are not (see `jl_walk_binding_inplace_depwarn`). So `A` would ignore
// `Dep.x`, but then nothing provides `x`. Deprecating a name should not break that, so `A` has to use it after all.
//
// This only applies to the cycle itself. Something that depends on it can have a deprecated source as well, and has to
// ignore that. Otherwise, the result would be different from when `A.x` had been looked up before. So this looks for
// the sink components (strongly connected components that do not depend on another one) of the graph of the imports
// for which the estimates differ, and then continues with the others.
static void settle_implicit_imports(implicit_resolver_t *resolver) JL_CANSAFEPOINT
{
    implicit_import_t **imports = (implicit_import_t**)resolver->imports.items;
    size_t n = resolver->imports.len;
    propagate_implicit_imports(resolver, -1, MAX_ESTIMATE);
    int any_deprecated = 0;
    for (size_t i = 0; i < n; i++)
        any_deprecated |= imports[i]->depimpstate.ultimate_kind != PARTITION_KIND_GUARD || imports[i]->depimpstate.should_be_reexported;
    size_t visited = 0;
    while (any_deprecated) {
        propagate_implicit_imports(resolver, MAX_ESTIMATE, MIN_ESTIMATE);
        int settled = 1;
        for (size_t i = 0; i < n; i++)
            settled &= !((imports[i]->estimates[MAX_ESTIMATE] ^ imports[i]->estimates[MIN_ESTIMATE]) & IMPORT_IGNORES_DEPRECATED);
        if (settled)
            break;
        if (propagate_implicit_imports(resolver, MIN_ESTIMATE, MAX_ESTIMATE))
            continue;
        // The imports from which the fewest others are reachable are in a sink component
        size_t fewest = ~(size_t)0;
        for (size_t i = 0; i < n; i++) {
            imports[i]->nreachable = 0;
            if (!imports[i]->in_sink_component && (imports[i]->estimates[MAX_ESTIMATE] & IMPORT_IGNORES_DEPRECATED) &&
                !(imports[i]->estimates[MIN_ESTIMATE] & IMPORT_IGNORES_DEPRECATED)) {
                imports[i]->nreachable = count_reachable_unsettled(imports[i], ++visited);
                fewest = WORLDMIN(fewest, imports[i]->nreachable);
            }
        }
        assert(fewest != ~(size_t)0);
        for (size_t i = 0; i < n; i++)
            imports[i]->in_sink_component |= imports[i]->nreachable == fewest;
    }
}

// find a binding from a module's `usings` list. `flags` are those of its partition, which matter
// if the modules in that list get the name from this module. `min_world` is the first world in which it
// has those flags, unless they are already on its current partition.
static struct implicit_search_resolution jl_resolve_implicit_import(jl_binding_t *b, size_t flags, size_t min_world, size_t world, int trust_cache) JL_CANSAFEPOINT
{
    implicit_resolver_t resolver;
    resolver.world = world;
    resolver.trust_cache = trust_cache;
    resolver.root_flags = flags & PARTITION_MASK_FLAG;
    resolver.min_world = min_world;
    resolver.max_world = ~(size_t)0;
    arraylist_new(&resolver.imports, 0);
    implicit_import_t *root = add_implicit_import(&resolver, b, flags);
    for (size_t i = 0; i < resolver.imports.len; i++)
        collect_implicit_sources(&resolver, (implicit_import_t*)resolver.imports.items[i]);
    settle_implicit_imports(&resolver);
    struct implicit_search_resolution resolution = current_implicit_resolution(root);
    resolution.min_world = resolver.min_world;
    resolution.max_world = resolver.max_world;
    if (resolver.imports.len > 1)
        htable_free(&resolver.import_for_binding);
    for (size_t i = 0; i < resolver.imports.len; i++) {
        implicit_import_t *import = (implicit_import_t*)resolver.imports.items[i];
        // Independent of whether or not we trust the cache, we have independently computed the implicit resolution,
        // so we can put it in the cache. Invalidation relies on this for everything that `b` depends on, including
        // what turned out not to be exported. The caller does the same for `b`.
        if (import != root && !import->has_partition) {
            struct implicit_search_resolution import_resolution = current_implicit_resolution(import);
            import_resolution.min_world = resolver.min_world;
            import_resolution.max_world = resolver.max_world;
            jl_implicit_import_resolved(import->b, import->gap, import_resolution);
        }
        implicit_dependency_t *dep = import->dependencies;
        while (dep) {
            implicit_dependency_t *next = dep->next_dependency;
            free(dep);
            dep = next;
        }
    }
    for (size_t i = 0; i < resolver.imports.len; i++)
        free(resolver.imports.items[i]);
    arraylist_free(&resolver.imports);
    return resolution;
}

JL_DLLEXPORT jl_binding_partition_t *jl_maybe_reresolve_implicit(jl_binding_t *b, size_t new_max_world) JL_CANSAFEPOINT
{
    struct implicit_search_gap gap;
    while (1) {
        jl_binding_partition_t *bpart = jl_get_binding_partition_if_present(b, new_max_world+1, &gap);
        assert(bpart == jl_atomic_load_relaxed(&b->partitions));
        assert(bpart);
        struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, bpart->kind, 0, new_max_world+1, 0);
        int resolution_unchanged = bpart->restriction == resolution.binding_or_const && jl_binding_kind(bpart) == resolution.ultimate_kind &&
                                   (bpart->kind & DEPWARN_FLAGS) == resolution.deprecation_flags &&
                                   ((bpart->kind & PARTITION_FLAG_IMPLICITLY_EXPORTED) != 0) == resolution.should_be_reexported;
        size_t bpart_min_world = jl_atomic_load_relaxed(&bpart->min_world);
        if (resolution.min_world == bpart_min_world) {
            // The resolution has the same world bounds - it must be unchanged
            assert(resolution_unchanged);
            return bpart;
        } else if (resolution_unchanged) {
            // If the resolution is unchanged, we can still keep the bpart
            assert(resolution.min_world > bpart_min_world);
            return bpart;
        }
        assert(resolution.min_world == new_max_world+1 && "Missed an invalidation or bad resolution bounds");
        size_t expected_max_world = ~(size_t)0;
        if (jl_atomic_cmpswap(&bpart->max_world, &expected_max_world, new_max_world))
        {
            gap.min_world = new_max_world+1;
            gap.inherited_flags = bpart->kind & PARTITION_MASK_FLAG;
            jl_binding_partition_t *new_bpart = jl_implicit_import_resolved(b, gap, resolution);
            if (new_bpart)
                return new_bpart;
        }
    }
}

// Resolve an implicit import again after loading it from a package image. As when it is replaced
// at runtime, a different result goes in a new partition. The old one is how the binding resolved
// for the code in the image, which is compared to the new one to see if that code is still valid.
JL_DLLEXPORT void jl_reresolve_loaded_bpart(jl_binding_t *b, jl_binding_partition_t *bpart)
{
    assert(bpart == jl_atomic_load_relaxed(&b->partitions));
    struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, bpart->kind, 0, jl_atomic_load_acquire(&jl_world_counter), 0);
    assert(resolution.max_world == ~(size_t)0);
    size_t new_kind = resolution.ultimate_kind | (bpart->kind & PARTITION_MASK_FLAG & ~IMPLICIT_FLAGS) | resolution.deprecation_flags;
    if (resolution.should_be_reexported)
        new_kind |= PARTITION_FLAG_IMPLICITLY_EXPORTED;
    // The flags matter as well, since code has to warn when it accesses a deprecated name
    if (bpart->kind == new_kind && bpart->restriction == resolution.binding_or_const)
        return;
    // The new partition has to start after the old one for the difference to be noticed
    size_t new_min_world = WORLDMAX(resolution.min_world, jl_atomic_load_relaxed(&bpart->min_world) + 1);
    JL_GC_PUSH1(&resolution.binding_or_const);
    jl_binding_partition_t *new_bpart = new_binding_partition(b);
    JL_GC_POP();
    new_bpart->kind = new_kind;
    jl_gc_write_fresh(new_bpart, new_bpart->restriction, jl_value_t, resolution.binding_or_const);
    jl_atomic_store_relaxed(&new_bpart->min_world, new_min_world);
    jl_gc_write_atomic_fresh(new_bpart, new_bpart->next, jl_binding_partition_t, bpart, relaxed);
    jl_atomic_store_release(&bpart->max_world, new_min_world - 1);
    jl_gc_write_atomic(b, b->partitions, jl_binding_partition_t, new_bpart, release);
}

static void jl_walk_binding_inplace(jl_binding_t **bnd, jl_binding_partition_t **pbpart, size_t world) JL_CANSAFEPOINT
{
    jl_binding_partition_t *bpart = *pbpart;
    while (1) {
        enum jl_partition_kind kind = jl_binding_kind(bpart);
        if (!jl_bkind_is_some_binding_import(kind))
            break;
        assert(jl_is_binding(bpart->restriction));
        *bnd = (jl_binding_t*)bpart->restriction;
        bpart = jl_get_binding_partition(*bnd, world);
    }
    *pbpart = bpart;
}

// Walk imports to the leaf while reporting whether any partition along the way carries a
// deprecation `flag` (`PARTITION_FLAG_DEPWARN` for the access warning, or
// `PARTITION_FLAG_DEPRECATED` for `isdeprecated`), suppressed once an explicit import is
// passed (the `import`/`using: x` site is what should be fixed).
// `skip_initial` leaves `*pbpart` itself out of that report, for a caller that was handed the
// partition and so owns its deprecation: only what the walk reaches from there is reported.
static void jl_walk_binding_inplace_depwarn(jl_binding_t **bnd, jl_binding_partition_t **pbpart, size_t world, size_t flag, int *found, int skip_initial) JL_CANSAFEPOINT
{
    int passed_explicit = 0;
    int skip = skip_initial;
    jl_binding_partition_t *bpart = *pbpart;
    while (1) {
        enum jl_partition_kind kind = jl_binding_kind(bpart);
        if (!passed_explicit && !skip && found)
            *found |= bpart->kind & flag;
        skip = 0;
        if (!jl_bkind_is_some_binding_import(kind))
            break;
        if (kind != PARTITION_KIND_IMPLICIT_GLOBAL)
            passed_explicit = 1;
        assert(jl_is_binding(bpart->restriction)); // as in `jl_walk_binding_inplace`
        *bnd = (jl_binding_t*)bpart->restriction;
        bpart = jl_get_binding_partition(*bnd, world);
    }
    *pbpart = bpart;
}

// Walk `(b, bpart)` to the leaf of the access, warning for a deprecation the walk reports.
// `depwarn` selects whether to apply the deprecation rule at all; `skip_initial` is passed
// through, and decides whether `bpart` itself is part of what is reported.
static jl_binding_partition_t *walk_to_leaf_depwarn(jl_binding_t *b, jl_binding_partition_t *bpart, size_t world, int depwarn, int skip_initial) JL_CANSAFEPOINT
{
    if (depwarn && jl_options.depwarn) {
        int needs_depwarn = 0;
        jl_walk_binding_inplace_depwarn(&b, &bpart, world, PARTITION_FLAG_DEPWARN, &needs_depwarn, skip_initial);
        if (needs_depwarn)
            jl_binding_deprecation_warning(b);
    }
    else {
        jl_walk_binding_inplace(&b, &bpart, world);
    }
    return bpart;
}

STATIC_INLINE jl_binding_partition_t *jl_get_binding_partition_(jl_binding_t *b JL_PROPAGATES_ROOT, jl_value_t *parent, _Atomic(jl_binding_partition_t *)*insert, size_t world, size_t max_world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED
{
    assert(jl_is_binding(b));
    struct implicit_search_gap gap;
    gap.parent = parent;
    gap.insert = insert;
    gap.inherited_flags = 0;
    gap.min_world = 0;
    gap.max_world = max_world;
    while (1) {
        gap.replace = jl_atomic_load_relaxed(gap.insert);
        jl_binding_partition_t *bpart = jl_get_binding_partition__(b, world, &gap);
        if (bpart)
            return bpart;
        struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, gap.inherited_flags, 0, world, 1);
        jl_binding_partition_t *new_bpart = jl_implicit_import_resolved(b, gap, resolution);
        if (new_bpart)
            return new_bpart;
    }
}

static NOINLINE jl_binding_partition_t *jl_get_binding_partition_slow(jl_binding_t *b JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED
{
    // Duplicate the code for the entry frame for branch prediction
    return jl_get_binding_partition_(b, (jl_value_t*)b, &b->partitions, world, ~(size_t)0);
}

jl_binding_partition_t *jl_get_binding_partition(jl_binding_t *b, size_t world) {
    if (!b)
        return NULL;
    // without the frame of the search when the newest partition holds `world`
    jl_binding_partition_t *bpart = jl_get_binding_partition_if_newest(b, world);
    return bpart ? bpart : jl_get_binding_partition_slow(b, world);
}

jl_binding_partition_t *jl_get_binding_partition_with_hint(jl_binding_t *b, jl_binding_partition_t *prev, size_t world) JL_GLOBALLY_ROOTED {
    // Helper for getting a binding partition for an older world after we've already looked up the partition for a newer world
    assert(b);
    size_t prev_min_world = jl_atomic_load_relaxed(&prev->min_world);
    return jl_get_binding_partition_(b, (jl_value_t*)prev, &prev->next, world, prev_min_world-1);
}

JL_DLLEXPORT size_t jl_binding_backedges_length(jl_binding_t *b) JL_CANSAFEPOINT
{
    JL_LOCK(&b->globalref->mod->lock);
    size_t len = 0;
    if (b->backedges)
        len = jl_array_len(b->backedges);
    JL_UNLOCK(&b->globalref->mod->lock);
    return len;
}

JL_DLLEXPORT jl_value_t *jl_binding_backedges_getindex(jl_binding_t *b, size_t i) JL_CANSAFEPOINT
{
    JL_LOCK(&b->globalref->mod->lock);
    assert(b->backedges);
    jl_value_t *ret = jl_array_ptr_ref(b->backedges, i-1);
    JL_UNLOCK(&b->globalref->mod->lock);
    return ret;
}

static jl_module_t *jl_new_module__(jl_sym_t *name, jl_module_t *parent) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    const jl_uuid_t uuid_zero = {0, 0};
    jl_module_t *m = (jl_module_t*)jl_gc_alloc(ct->ptls, sizeof(jl_module_t),
                                               jl_module_type);
    jl_set_typetagof(m, jl_module_tag, 0);
    assert(jl_is_symbol(name));
    m->name = name;
    m->parent = parent ? parent : m;
    m->istopmod = 0;
    m->uuid = uuid_zero;
    static _Atomic(unsigned int) mcounter; // simple counter backup, in case hrtime is not incrementing
    unsigned int count = jl_atomic_fetch_add_relaxed(&mcounter, 1);
    // TODO: this is used for ir decompression and is liable to hash collisions so use more of the bits
    m->build_id.lo = bitmix(jl_hrtime() + count, jl_rand());
    if (!m->build_id.lo)
        m->build_id.lo++; // build id 0 is invalid
    m->build_id.hi = ~(uint64_t)0;
    jl_atomic_store_relaxed(&m->counter, 1);
    m->usings_backedges = jl_nothing;
    m->scanned_methods = jl_nothing;
    m->nospecialize = 0;
    m->optlevel = -1;
    m->compile = -1;
    m->infer = -1;
    m->max_methods = -1;
    jl_atomic_store_relaxed(&m->has_reexports, 0);
    m->file = jl_empty_sym;
    m->line = 0;
    m->hash = parent == NULL ? bitmix(name->hash, jl_module_type->hash) :
        bitmix(name->hash, parent->hash);
    JL_MUTEX_INIT(&m->lock, "module->lock");
    jl_atomic_store_relaxed(&m->bindings, jl_emptysvec);
    jl_atomic_store_relaxed(&m->bindingkeyset, (jl_genericmemory_t*)jl_an_empty_memory_any);
    arraylist_new(&m->usings, 0);
    return m;
}

static void jl_add_default_names(jl_module_t *m, uint8_t default_using_core, uint8_t self_name) JL_CANSAFEPOINT
{
    if (jl_core_module) {
        // Bootstrap: Before jl_core_module is defined, we don't have enough infrastructure
        // for bindings, so Core itself gets special handling in jltypes.c
        if (default_using_core) {
            jl_module_initial_using(m, jl_core_module);
        }
        if (self_name) {
            // export own name, so "using Foo" makes "Foo" itself visible
            jl_set_initial_const(m, m->name, (jl_value_t*)m, 1);
        }
    }
}

jl_module_t *jl_new_module_(jl_sym_t *name, jl_module_t *parent, uint32_t edition,
                            uint8_t default_using_core, uint8_t self_name)
{
    jl_module_t *m = jl_new_module__(name, parent);
    JL_GC_PUSH1(&m);
    jl_set_module_edition(m, edition);
    JL_LOCK(&world_counter_lock);
    jl_add_default_names(m, default_using_core, self_name);
    JL_UNLOCK(&world_counter_lock);
    JL_GC_POP();
    return m;
}


// Policy check (like method overwriting during precompilation, see gf.c): refuse to
// redefine a constant, e.g. by a second `const`, `struct` or `module` definition of the
// same name with a different value, which is most likely a duplicate `include`. This does
// not apply to explicit binding changes such as `Base.delete_binding`.
static void check_precompile_const_redefinition(jl_binding_t *b) JL_CANSAFEPOINT
{
    if (!(jl_options.incremental && jl_generating_output()))
        return;
    jl_printf(JL_STDERR, "ERROR: Redefinition of constant `%s.%s` is not permitted during Module precompilation "
              "(check for duplicate calls to `include`). Use `__precompile__(false)` to opt-out of precompilation.\n",
              jl_symbol_name(b->globalref->mod->name), jl_symbol_name(b->globalref->name));
    jl_throw(jl_precompilable_error);
}

// Precondition: world_counter_lock is held
JL_DLLEXPORT jl_binding_partition_t *jl_declare_constant_val3(
    jl_binding_t *b, jl_module_t *mod, jl_sym_t *var, jl_value_t *val,
    enum jl_partition_kind constant_kind, size_t new_world)
{
    jl_binding_partition_t *new_prev_bpart = NULL;
    JL_GC_PUSH2(&val, &new_prev_bpart);
    if (!b) {
        b = jl_get_module_binding(mod, var, 1);
    }
    jl_binding_partition_t *new_bpart = NULL;
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, new_world);
    while (!new_bpart) {
        enum jl_partition_kind kind = jl_binding_kind(bpart);
        if (jl_bkind_is_some_constant(kind) && !jl_bkind_is_some_implicit(kind)) {
            if (!val) {
                new_bpart = bpart;
                break;
            }
            jl_value_t *old = bpart->restriction;
            JL_GC_PROMISE_ROOTED(old);
            if (val == old || (val && old && jl_egal(val, old))) {
                new_bpart = bpart;
                break;
            }
            // Giving a value to `const x` (declared without one) is not a redefinition
            if (kind != PARTITION_KIND_UNDEF_CONST) {
                // Report the semantic restriction (on closed modules) before the policy one
                check_safe_newbinding(b->globalref->mod, b->globalref->name);
                check_precompile_const_redefinition(b);
            }
        } else if (jl_bkind_is_some_explicit_import(kind)) {
            jl_errorf("cannot declare %s.%s constant; it was already declared as an import",
                      jl_symbol_name(mod->name), jl_symbol_name(var));
        } else if (kind == PARTITION_KIND_GLOBAL) {
            jl_errorf("cannot declare %s.%s constant; it was already declared global",
                      jl_symbol_name(mod->name), jl_symbol_name(var));
        }
        if (jl_atomic_load_relaxed(&bpart->min_world) == new_world) {
            bpart->kind = constant_kind | jl_carried_binding_flags(bpart);
            jl_gc_write(bpart, bpart->restriction, jl_value_t, val);
            new_bpart = bpart;
        } else {
            new_bpart = jl_replace_binding_locked(b, bpart, val, constant_kind, new_world);
        }
        int need_backdate = new_world && val;
        if (need_backdate) {
            // We will backdate as long as this partition was never explicitly
            // declared const, global, or imported.
            jl_binding_partition_t *prev_bpart = bpart;
            for (;;) {
                enum jl_partition_kind prev_kind = jl_binding_kind(prev_bpart);
                if (jl_bkind_is_some_constant(prev_kind) || prev_kind == PARTITION_KIND_GLOBAL ||
                    jl_bkind_is_some_import(prev_kind)) {
                    need_backdate = 0;
                    break;
                }
                size_t prev_bpart_min_world = jl_atomic_load_relaxed(&prev_bpart->min_world);
                if (prev_bpart_min_world == 0)
                    break;
                prev_bpart = jl_get_binding_partition(b, prev_bpart_min_world - 1);
            }
        }
        // If backdate is required, replace each existing partition by a new one.
        // We can't use one binding to cover the entire range, because we need to
        // keep the flags partitioned.
        if (need_backdate) {
            jl_binding_partition_t *prev_bpart = bpart;
            jl_binding_partition_t *backdate_bpart = new_binding_partition(b);
            new_prev_bpart = backdate_bpart;
            while (1) {
                backdate_bpart->kind = (size_t)PARTITION_KIND_BACKDATED_CONST | (prev_bpart->kind & 0xf0);
                jl_gc_write_fresh(backdate_bpart, backdate_bpart->restriction, jl_value_t, val);
                jl_atomic_store_relaxed(&backdate_bpart->min_world,
                    jl_atomic_load_relaxed(&prev_bpart->min_world));
                jl_atomic_store_relaxed(&backdate_bpart->max_world,
                    jl_atomic_load_relaxed(&prev_bpart->max_world));
                prev_bpart = jl_atomic_load_relaxed(&prev_bpart->next);
                if (!is_some_partition(prev_bpart))
                    break;
                jl_binding_partition_t *next_prev_bpart = new_binding_partition(b);
                jl_gc_write_atomic(backdate_bpart, backdate_bpart->next, jl_binding_partition_t, next_prev_bpart, relaxed);
                backdate_bpart = next_prev_bpart;
            }
            jl_gc_write_atomic(new_bpart, new_bpart->next, jl_binding_partition_t, new_prev_bpart, release);
        }
    }
    JL_GC_POP();
    return new_bpart;
}

JL_DLLEXPORT jl_module_t *jl_new_module(jl_sym_t *name, jl_module_t *parent)
{
    uint32_t edition = parent ? jl_get_module_edition(parent) : OLDEST_EDITION;
    return jl_new_module_(name, parent, edition, 1, 1);
}

JL_DLLEXPORT uint32_t jl_module_next_counter(jl_module_t *m)
{
    return jl_atomic_fetch_add_relaxed(&m->counter, 1);
}

JL_DLLEXPORT jl_value_t *jl_f_new_module(jl_sym_t *name, uint8_t std_imports, uint8_t default_names) JL_CANSAFEPOINT
{
    // TODO: should we prohibit this during incremental compilation?
    // TODO: the parent module is a lie
    jl_module_t *m = jl_new_module_(
        name, jl_main_module, OLDEST_EDITION, default_names, default_names);
    JL_GC_PUSH1(&m);
    if (std_imports && jl_base_module != NULL)
        jl_add_standard_imports(m);
    JL_GC_POP();
    // TODO: should we somehow try to gc-root this correctly?
    return (jl_value_t*)m;
}

JL_DLLEXPORT void jl_set_module_edition(jl_module_t *m, uint32_t ed)
{
    jl_atomic_store_relaxed(&m->edition, ed);
}

JL_DLLEXPORT uint32_t jl_get_module_edition(jl_module_t *m)
{
    return jl_atomic_load_relaxed(&m->edition);
}

JL_DLLEXPORT void jl_set_module_nospecialize(jl_module_t *self, int on)
{
    self->nospecialize = (on ? -1 : 0);
}

JL_DLLEXPORT void jl_set_module_optlevel(jl_module_t *self, int lvl)
{
    self->optlevel = lvl;
}

JL_DLLEXPORT int jl_get_module_optlevel(jl_module_t *m)
{
    int lvl = m->optlevel;
    while (lvl == -1 && m->parent != m && m != jl_base_module) {
        m = m->parent;
        lvl = m->optlevel;
    }
    return lvl;
}

JL_DLLEXPORT void jl_set_module_compile(jl_module_t *self, int value)
{
    self->compile = value;
}

JL_DLLEXPORT int jl_get_module_compile(jl_module_t *m)
{
    int value = m->compile;
    while (value == -1 && m->parent != m && m != jl_base_module) {
        m = m->parent;
        value = m->compile;
    }
    return value;
}

JL_DLLEXPORT void jl_set_module_infer(jl_module_t *self, int value)
{
    self->infer = value;
    // no reason to specialize if inference is off
    if (!value)
        jl_set_module_nospecialize(self, 1);
}

JL_DLLEXPORT int jl_get_module_infer(jl_module_t *m)
{
    int value = m->infer;
    while (value == -1 && m->parent != m && m != jl_base_module) {
        m = m->parent;
        value = m->infer;
    }
    return value;
}

JL_DLLEXPORT void jl_set_module_max_methods(jl_module_t *self, int value)
{
    self->max_methods = value;
}

JL_DLLEXPORT int jl_get_module_max_methods(jl_module_t *m)
{
    int value = m->max_methods;
    while (value == -1 && m->parent != m && m != jl_base_module) {
        m = m->parent;
        value = m->max_methods;
    }
    return value;
}

JL_DLLEXPORT void jl_set_istopmod(jl_module_t *self, uint8_t isprimary)
{
    self->istopmod = 1;
    if (isprimary) {
        jl_top_module = self;
    }
}

JL_DLLEXPORT uint8_t jl_istopmod(jl_module_t *mod)
{
    return mod->istopmod;
}

static jl_globalref_t *jl_new_globalref(jl_module_t *mod, jl_sym_t *name, jl_binding_t *b) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    jl_globalref_t *g = (jl_globalref_t*)jl_gc_alloc(ct->ptls, sizeof(jl_globalref_t), jl_globalref_type);
    jl_set_typetagof(g, jl_globalref_tag, 0);
    jl_gc_write_fresh(g, g->mod, jl_module_t, mod);
    jl_gc_write_fresh(g, g->name, jl_sym_t, name);
    jl_gc_write_fresh(g, g->binding, jl_binding_t, b);
    return g;
}

static jl_binding_t *new_binding(jl_module_t *mod, jl_sym_t *name) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    assert(jl_is_module(mod) && jl_is_symbol(name));
    jl_binding_t *b = (jl_binding_t*)jl_gc_alloc(ct->ptls, sizeof(jl_binding_t), jl_binding_type);
    jl_atomic_store_relaxed(&b->value, NULL);
    jl_atomic_store_relaxed(&b->partitions, NULL);
    b->globalref = NULL;
    b->backedges = NULL;
    jl_atomic_store_relaxed(&b->flags, 0);
    JL_GC_PUSH1(&b);
    jl_gc_write(b, b->globalref, jl_globalref_t, jl_new_globalref(mod, name, b));
    JL_GC_POP();
    return b;
}

extern jl_mutex_t jl_modules_mutex;

static int is_module_open(jl_module_t *m) JL_CANSAFEPOINT
{
    JL_LOCK(&jl_modules_mutex);
    int open = ptrhash_has(&jl_current_modules, (void*)m);
    if (!open && jl_module_init_order != NULL) {
        size_t i, l = jl_array_len(jl_module_init_order);
        for (i = 0; i < l; i++) {
            if (m == (jl_module_t*)jl_array_ptr_ref(jl_module_init_order, i)) {
                open = 1;
                break;
            }
        }
    }
    JL_UNLOCK(&jl_modules_mutex);
    return open;
}

void check_safe_newbinding(jl_module_t *m, jl_sym_t *var)
{
    if (jl_current_task->ptls->in_pure_callback)
        jl_errorf("new strong globals cannot be created in a generated function. Declare them outside using `global x::Any`.");
    if (jl_options.incremental && jl_generating_output() && !is_module_open(m)) {
        jl_errorf("Creating a new global in closed module `%s` (`%s`) breaks incremental compilation "
                    "because the side effects will not be permanent.",
                    jl_symbol_name(m->name), jl_symbol_name(var));
    }
}

static jl_module_t *jl_binding_dbgmodule(jl_binding_t *b) JL_CANSAFEPOINT JL_GLOBALLY_ROOTED;

// Raise the error for a write to a binding that is not a writable global.
static void JL_NORETURN jl_binding_not_writable_error(jl_binding_t *b, jl_module_t *m, jl_sym_t *s, enum jl_partition_kind kind) JL_CANSAFEPOINT
{
    assert(kind != PARTITION_KIND_GLOBAL && kind != PARTITION_KIND_DECLARED);
    if (jl_bkind_is_some_guard(kind)) {
        jl_errorf("Global %s.%s does not exist and cannot be assigned.\n"
                    "Note: Julia 1.9 and 1.10 inadvertently omitted this error check (#56933).\n"
                    "Hint: Declare it using `global %s` inside `%s` before attempting assignment.",
                    jl_symbol_name(m->name), jl_symbol_name(s),
                    jl_symbol_name(s), jl_symbol_name(m->name));
    }
    else if (jl_bkind_is_some_constant(kind) && kind != PARTITION_KIND_IMPLICIT_CONST) {
        jl_errorf("invalid assignment to constant %s.%s. This redefinition may be permitted using the `const` keyword.",
                    jl_symbol_name(m->name), jl_symbol_name(s));
    }
    else {
        jl_module_t *from = jl_binding_dbgmodule(b);
        if (from == m || !from)
            jl_errorf("cannot assign a value to imported variable %s.%s",
                      jl_symbol_name(m->name), jl_symbol_name(s));
        else
            jl_errorf("cannot assign a value to imported variable %s.%s from module %s",
                      jl_symbol_name(from->name), jl_symbol_name(s), jl_symbol_name(m->name));
    }
}

// Checks that the binding in general is currently writable, but does not perform any checks on the
// value to be written into the binding.
// `bpart` is the partition the caller resolved this store against, or NULL to resolve `b` at the current world.
JL_DLLEXPORT void jl_check_binding_currently_writable(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *m, jl_sym_t *s)
{
    if (bpart == NULL) {
        bpart = jl_get_binding_partition(b, jl_current_task->world_age);
        if (bpart->kind & PARTITION_FLAG_DEPWARN)
            jl_binding_depwarn(b);
    }
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (kind != PARTITION_KIND_GLOBAL && kind != PARTITION_KIND_DECLARED)
        jl_binding_not_writable_error(b, m, s, kind);
}

JL_DLLEXPORT jl_binding_t *jl_get_binding_wr(jl_module_t *m JL_PROPAGATES_ROOT, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    jl_check_binding_currently_writable(b, NULL, m, var);
    return b;
}

// return module of binding
JL_DLLEXPORT jl_module_t *jl_get_module_of_binding(jl_module_t *m, jl_sym_t *var) JL_CANSAFEPOINT
{
    size_t world = jl_current_task->world_age;
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, world);
    jl_walk_binding_inplace(&b, &bpart, world);
    if (jl_binding_kind(bpart) == PARTITION_KIND_IMPLICIT_CONST) {
        struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, bpart->kind, 0, world, 0);
        if (!resolution.debug_only_ultimate_binding)
            jl_error("Constant binding was imported from multiple modules");
        b = resolution.debug_only_ultimate_binding;
    }
    return b ? b->globalref->mod : m;
}

static NOINLINE void print_backdate_admonition(jl_binding_t *b) JL_NOTSAFEPOINT
{
    jl_safe_printf(
        "WARNING: Detected access to binding `%s.%s` in a world prior to its definition world.\n"
        "  Julia 1.12 has introduced more strict world age semantics for global bindings.\n"
        "  !!! This code may malfunction under Revise.\n"
        "  !!! This code will error in future versions of Julia.\n"
        "Hint: Add an appropriate `invokelatest` around the access to this binding.\n"
        "To make this warning an error, and hence obtain a stack trace, use `julia --depwarn=error`.\n",
        jl_symbol_name(b->globalref->mod->name), jl_symbol_name(b->globalref->name));
}

static inline void check_backdated_binding(jl_binding_t *b, enum jl_partition_kind kind) JL_NOTSAFEPOINT
{
    if (__unlikely(kind == PARTITION_KIND_BACKDATED_CONST)) {
        // We don't want functions that inference executes speculatively to print this warning, so turn those into
        // an error for inference purposes.
        if (jl_current_task->ptls->in_pure_callback || jl_options.depwarn == JL_OPTIONS_DEPWARN_ERROR)
            jl_undefined_var_error(b->globalref->name, (jl_value_t*)b->globalref->mod);
        if (!(jl_atomic_fetch_or_relaxed(&b->flags, BINDING_FLAG_DID_PRINT_BACKDATE_ADMONITION) & BINDING_FLAG_DID_PRINT_BACKDATE_ADMONITION))
            print_backdate_admonition(b);
    }
}

// What a read of a resolved access means: `bpart` is the leaf it resolved to and `b` the
// binding that owns `bpart`, or NULL to look it up only if needed. `seqcst` selects the
// ordering of the mutable-binding load.
static jl_value_t *binding_leaf_value(jl_binding_t *b, jl_binding_partition_t *bpart, int seqcst) JL_CANSAFEPOINT
{
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    assert(!jl_bkind_is_some_binding_import(kind));
    if (jl_bkind_is_some_guard(kind))
        return NULL;
    if (jl_bkind_is_some_constant(kind)) {
        if (__unlikely(kind == PARTITION_KIND_BACKDATED_CONST))
            check_backdated_binding(b ? b : jl_binding_partition_owner(bpart), kind);
        return bpart->restriction;
    }
    assert(!jl_bkind_is_some_import(kind));
    if (b == NULL)
        b = jl_binding_partition_owner(bpart);
    return seqcst ? jl_atomic_load(&b->value) : jl_atomic_load_relaxed(&b->value);
}

// What a definedness query on a resolved access means, as `binding_leaf_value` is for a read.
// Always seq_cst.
static int binding_leaf_boundp(jl_binding_t *b, jl_binding_partition_t *bpart) JL_CANSAFEPOINT
{
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    assert(!jl_bkind_is_some_binding_import(kind));
    if (jl_bkind_is_some_global(kind)) {
        if (b == NULL)
            b = jl_binding_partition_owner(bpart);
        return jl_atomic_load(&b->value) != NULL;
    }
    if (jl_bkind_is_defined_constant(kind)) {
        if (__unlikely(kind == PARTITION_KIND_BACKDATED_CONST))
            return !(jl_current_task->ptls->in_pure_callback || jl_options.depwarn == JL_OPTIONS_DEPWARN_ERROR);
        // N.B.: No backdated admonition for isdefined
        return 1;
    }
    // A guard, or a `const` declared without a value.
    return 0;
}

JL_DLLEXPORT jl_value_t *jl_get_binding_value(jl_binding_t *b)
{
    return jl_get_binding_value_in_world(b, jl_current_task->world_age);
}

static NOINLINE jl_value_t *jl_get_binding_value_in_world_slow(jl_binding_t *b, size_t world) JL_CANSAFEPOINT
{
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, world);
    jl_walk_binding_inplace(&b, &bpart, world);
    return binding_leaf_value(b, bpart, 0);
}

JL_DLLEXPORT jl_value_t *jl_get_binding_value_in_world(jl_binding_t *b, size_t world)
{
    jl_value_t *v = jl_get_binding_value_if_newest(b, world, 0);
    return v ? v : jl_get_binding_value_in_world_slow(b, world);
}

// Read the value of an already-resolved leaf binding partition `bpart`.
JL_DLLEXPORT jl_value_t *jl_get_binding_partition_value(jl_binding_partition_t *bpart)
{
    return binding_leaf_value(NULL, bpart, 0);
}

// Definedness query on an already-resolved leaf binding partition `bpart`.
JL_DLLEXPORT int jl_get_binding_partition_boundp(jl_binding_partition_t *bpart)
{
    return binding_leaf_boundp(NULL, bpart);
}

// Read the value of a binding partition, following its imports to the leaf at the current
// world. This is what a bare `Core.BindingPartition` in the IR means.
JL_DLLEXPORT jl_value_t *jl_get_binding_partition_leaf_value(jl_binding_partition_t *bpart)
{
    bpart = jl_get_leaf_binding_partition(bpart, jl_current_task->world_age, 1);
    return jl_get_binding_partition_value(bpart);
}

// Follow `bpart`'s imports to the leaf partition of the access it names, at `world`.
// `depwarn` warns for a deprecation that walk reaches, but never for `bpart` itself,
// which the caller supplied and is responsible for.
JL_DLLEXPORT jl_binding_partition_t *jl_get_leaf_binding_partition(jl_binding_partition_t *bpart, size_t world, int depwarn)
{
    if (!jl_bkind_is_some_binding_import(jl_binding_kind(bpart)))
        return bpart; // walks nowhere, so reports nothing, and needs no owner
    return walk_to_leaf_depwarn(jl_binding_partition_owner(bpart), bpart, world, depwarn, 1);
}

// Resolve `b`'s access to its leaf binding partition in `world`, following imports and
// issuing `getglobal`'s deprecation warning.
JL_DLLEXPORT jl_binding_partition_t *jl_get_binding_leaf_partition_depwarn(jl_binding_t *b, size_t world)
{
    return walk_to_leaf_depwarn(b, jl_get_binding_partition(b, world), world, 1, 0);
}

// Read a binding's value at `world`, warning if it is deprecated (unless reached through an
// explicit import, which `jl_walk_binding_inplace_depwarn` suppresses).
static NOINLINE jl_value_t *jl_get_binding_value_depwarn_slow(jl_binding_t *b, size_t world, int seqcst) JL_CANSAFEPOINT
{
    jl_binding_partition_t *bpart = jl_get_binding_leaf_partition_depwarn(b, world);
    return binding_leaf_value(NULL, bpart, seqcst);
}

STATIC_INLINE jl_value_t *jl_get_binding_value_depwarn_(jl_binding_t *b, size_t world, int seqcst) JL_CANSAFEPOINT
{
    assert(b); // alloc=1 parameter ensured that jl_get_module_binding returns a valid binding
    jl_value_t *v = jl_get_binding_value_if_newest(b, world, seqcst);
    return v ? v : jl_get_binding_value_depwarn_slow(b, world, seqcst);
}

static jl_value_t *jl_get_binding_value_depwarn(jl_binding_t *b, size_t world) JL_CANSAFEPOINT
{
    return jl_get_binding_value_depwarn_(b, world, 0);
}

JL_DLLEXPORT jl_value_t *jl_get_binding_value_seqcst(jl_binding_t *b) JL_CANSAFEPOINT
{
    return jl_get_binding_value_depwarn_(b, jl_current_task->world_age, 1);
}

JL_DLLEXPORT jl_value_t *jl_get_latest_binding_value_if_const(jl_binding_t *b)
{
    // See note below. Note that this is for some deprecated uses, and should not be added to new code.
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, world);
    jl_walk_binding_inplace(&b, &bpart, world);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_guard(kind))
        return NULL;
    if (!jl_bkind_is_real_constant(kind))
        return NULL;
    return bpart->restriction;
}

JL_DLLEXPORT jl_value_t *jl_get_latest_binding_value_if_resolved_and_const_debug_only(jl_binding_t *b)
{
    // Unlike jl_get_latest_binding_value_if_const this doesn't try to allocate new binding partitions if they
    // don't already exist, making this JL_NOTSAFEPOINT. However, as a result, this may fail to return
    // a value - even if one does exist. It should only be used for reflection/debugging when the integrity
    // of the runtime is not guaranteed.
    if (!b)
        return NULL;
    jl_binding_partition_t *bpart = jl_atomic_load_relaxed(&b->partitions);
    if (!bpart)
        return NULL;
    size_t max_world = jl_atomic_load_relaxed(&bpart->max_world);
    if (max_world != ~(size_t)0)
        return NULL;
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_guard(kind))
        return NULL;
    if (!jl_bkind_is_real_constant(kind))
        return NULL;
    return bpart->restriction;
}

JL_DLLEXPORT jl_value_t *jl_get_latest_binding_value_if_resolved_debug_only(jl_binding_t *b)
{
    // See note above. Use for debug/reflection purposes only.
    if (!b)
        return NULL;
    jl_binding_partition_t *bpart = jl_atomic_load_relaxed(&b->partitions);
    if (!bpart)
        return NULL;
    size_t max_world = jl_atomic_load_relaxed(&bpart->max_world);
    if (max_world != ~(size_t)0)
        return NULL;
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_guard(kind))
        return NULL;
    if (jl_bkind_is_some_import(kind))
        return NULL;
    if (jl_bkind_is_some_constant(kind)) {
        return bpart->restriction;
    }
    return jl_atomic_load_relaxed(&b->value);
}

JL_DLLEXPORT jl_value_t *jl_bpart_get_restriction_value(jl_binding_partition_t *bpart)
{
    jl_value_t *v = bpart->restriction;
    if (!v)
        jl_throw(jl_undefref_exception);
    return v;
}

// for error message printing: look up the module that exported a binding to m as var
// this might not be the same as the owner of the binding, since the binding itself may itself have been imported from elsewhere
static jl_module_t *jl_binding_dbgmodule(jl_binding_t *b)
{
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_explicit_import(kind) || kind == PARTITION_KIND_IMPLICIT_GLOBAL) {
        return ((jl_binding_t*)bpart->restriction)->globalref->mod;
    }
    if (kind == PARTITION_KIND_IMPLICIT_CONST) {
        struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, bpart->kind, 0, jl_current_task->world_age, 1);
        return resolution.debug_only_import_from;
    }
    return b->globalref->mod;
}

// Look at the given binding and decide whether to add a new method to an existing generic function
// or ask for the creation of a new generic function (NULL return), checking various error conditions
// along the way.
JL_DLLEXPORT jl_value_t *jl_get_existing_strong_gf(jl_binding_t *b, size_t new_world)
{
    assert(new_world > jl_atomic_load_relaxed(&jl_world_counter));
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, new_world);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_constant(kind) && kind != PARTITION_KIND_IMPLICIT_CONST)
        return bpart->restriction;
    if (jl_bkind_is_some_guard(kind) || kind == PARTITION_KIND_DECLARED) {
        check_safe_newbinding(b->globalref->mod, b->globalref->name);
        return NULL;
    }
    if (!jl_bkind_is_some_import(kind)) {
        jl_errorf("cannot define function %s; it already has a value", jl_symbol_name(b->globalref->name));
    }
    jl_binding_t *ownerb = b;
    jl_walk_binding_inplace(&ownerb, &bpart, new_world);
    jl_value_t *f = NULL;
    if (jl_bkind_is_some_constant(jl_binding_kind(bpart)))
        f = bpart->restriction;
    if (f == NULL) {
        if (jl_bkind_is_some_implicit(kind)) {
            check_safe_newbinding(b->globalref->mod, b->globalref->name);
            return NULL;
        }
        jl_module_t *from = jl_binding_dbgmodule(b);
        assert(from); // Can only be NULL if implicit, which we excluded above
        jl_errorf("invalid method definition in %s: imported function %s.%s does not exist",
                    jl_module_debug_name(b->globalref->mod), jl_module_debug_name(from), jl_symbol_name(b->globalref->name));
    }
    int istype = f && jl_is_type(f);
    if (!istype) {
        if (jl_bkind_is_some_implicit(kind)) {
            check_safe_newbinding(b->globalref->mod, b->globalref->name);
            return NULL;
        }
        else if (kind != PARTITION_KIND_IMPORTED) {
            // TODO: we might want to require explicitly importing types to add constructors
            //       or we might want to drop this error entirely
            jl_module_t *from = jl_binding_dbgmodule(b);
            assert(from); // Can only be NULL if implicit, which we excluded above
            jl_errorf("invalid method definition in %s: function %s.%s must be explicitly imported to be extended",
                        jl_module_debug_name(b->globalref->mod), jl_module_debug_name(from), jl_symbol_name(b->globalref->name));
        }
    }
    else if (kind != PARTITION_KIND_IMPORTED) {
        int should_error = strcmp(jl_symbol_name(b->globalref->name), "=>") == 0;
        jl_module_t *from = jl_binding_dbgmodule(b);
        if (should_error) {
            jl_errorf("invalid method definition in %s: function %s.%s must be explicitly imported to be extended",
                        jl_module_debug_name(b->globalref->mod), from ? jl_module_debug_name(from) : "<multiple modules>", jl_symbol_name(b->globalref->name));
        }
        else if (!(jl_atomic_fetch_or_relaxed(&b->flags, BINDING_FLAG_DID_PRINT_IMPLICIT_IMPORT_ADMONITION) &
                                              BINDING_FLAG_DID_PRINT_IMPLICIT_IMPORT_ADMONITION)) {
            jl_printf(JL_STDERR, "WARNING: Constructor for type \"%s\" was extended in `%s` without explicit qualification or import.\n"
                                 "  NOTE: Assumed \"%s\" refers to `%s.%s`. This behavior is deprecated and may differ in future versions.\n"
                                 "  NOTE: This behavior may have differed in Julia versions prior to 1.12.\n"
                                 "  Hint: If you intended to create a new generic function of the same name, use `function %s end`.\n"
                                 "  Hint: To silence the warning, qualify `%s` as `%s.%s` in the method signature or explicitly `import %s: %s`.\n",
                jl_symbol_name(b->globalref->name), jl_module_debug_name(b->globalref->mod),
                jl_symbol_name(b->globalref->name), jl_module_debug_name(from), jl_symbol_name(b->globalref->name),
                jl_symbol_name(b->globalref->name), jl_symbol_name(b->globalref->name), jl_module_debug_name(from), jl_symbol_name(b->globalref->name),
                jl_module_debug_name(from), jl_symbol_name(b->globalref->name));
        }
    }
    return f;
}

static void jl_binding_dep_message(jl_binding_t *b, size_t world) JL_CANSAFEPOINT;

// get type of binding m.var, without resolving the binding
JL_DLLEXPORT jl_value_t *jl_get_binding_type(jl_module_t *m, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 0);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    if (b == NULL)
        return jl_nothing;
    jl_walk_binding_inplace(&b, &bpart, jl_current_task->world_age);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (jl_bkind_is_some_guard(kind) || kind == PARTITION_KIND_DECLARED)
        return jl_nothing;
    if (jl_bkind_is_some_constant(kind)) {
        // TODO: We would like to return the type of the constant, but
        // currently code relies on this returning any to bypass conversion
        // before an attempted assignment to a constant.
        // return bpart->restriction;
        return (jl_value_t*)jl_any_type;
    }
    return bpart->restriction;
}

JL_DLLEXPORT jl_binding_t *jl_get_binding(jl_module_t *m, jl_sym_t *var)
{
    return jl_get_module_binding(m, var, 1);
}

JL_DLLEXPORT jl_value_t *jl_module_globalref(jl_module_t *m, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    jl_globalref_t *globalref = b->globalref;
    assert(globalref != NULL);
    return (jl_value_t*)globalref;
}

// does module m explicitly import s?
JL_DLLEXPORT int jl_is_imported(jl_module_t *m, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 0);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    return b && jl_binding_kind(bpart) == PARTITION_KIND_IMPORTED;
}

extern _Atomic(const char *) jl_filename;
extern _Atomic(int) jl_lineno;

static char const dep_message_prefix[] = "_dep_message_";

static void jl_print_dep_message_value(jl_value_t *dep_message) JL_CANSAFEPOINT
{
    if (jl_is_string(dep_message))
        jl_uv_puts(JL_STDERR, jl_string_data(dep_message), jl_string_len(dep_message));
    else
        jl_static_show(JL_STDERR, dep_message);
}

// A binding deprecated only through `using` imports likely has no `_dep_message_<name>` in
// its own module: the message(s) live on the source module(s) (which do not export them).
// Walk `m`'s usings to each exported source of `name`, resolve reexports to the defining
// leaf, and print every deprecated source's message -- so importing the same deprecated
// constant from several modules reports each one's guidance. Returns 1 if any message was
// printed. `msgsym` is the `_dep_message_<name>` symbol.
static int jl_print_using_dep_messages(jl_module_t *m, jl_sym_t *name, jl_sym_t *msgsym, size_t world) JL_CANSAFEPOINT
{
    int printed = 0;
    JL_LOCK(&m->lock);
    size_t usings_len = module_usings_length(m);
    JL_UNLOCK(&m->lock);
    for (size_t i = 0; i < usings_len; i++) {
        JL_LOCK(&m->lock);
        struct _jl_module_using data = *module_usings_getidx(m, i);
        JL_UNLOCK(&m->lock);
        if (data.min_world > world || data.max_world < world)
            continue;
        jl_module_t *imp = data.mod;
        JL_GC_PROMISE_ROOTED(imp); // rooted via `m->usings`
        jl_binding_t *tempb = jl_get_module_binding(imp, name, 0);
        if (!tempb)
            continue;
        jl_binding_partition_t *tempbpart = jl_get_binding_partition(tempb, world);
        if (!jl_bpart_is_exported(tempbpart->kind))
            continue;
        // Resolve reexports to the module that defines the binding (and holds the message).
        jl_walk_binding_inplace(&tempb, &tempbpart, world);
        if (!(tempbpart->kind & PARTITION_FLAG_DEPRECATED))
            continue;
        jl_binding_t *msgb = jl_get_module_binding(tempb->globalref->mod, msgsym, 0);
        if (!msgb)
            continue;
        jl_value_t *msg = jl_get_binding_value_in_world(msgb, world);
        if (!msg)
            continue;
        JL_GC_PUSH1(&msg);
        jl_print_dep_message_value(msg);
        JL_GC_POP();
        printed = 1;
    }
    return printed;
}

static void jl_binding_dep_message(jl_binding_t *b, size_t world)
{
    jl_module_t *m = b->globalref->mod;
    jl_sym_t *name = b->globalref->name;
    size_t prefix_len = strlen(dep_message_prefix);
    size_t name_len = strlen(jl_symbol_name(name));
    char *dep_binding_name = (char*)alloca(prefix_len+name_len+1);
    memcpy(dep_binding_name, dep_message_prefix, prefix_len);
    memcpy(dep_binding_name + prefix_len, jl_symbol_name(name), name_len);
    dep_binding_name[prefix_len+name_len] = '\0';
    jl_sym_t *msgsym = jl_symbol(dep_binding_name);
    jl_binding_t *dep_message_binding = jl_get_binding(m, msgsym);
    jl_value_t *dep_message = NULL;
    if (dep_message_binding != NULL)
        dep_message = jl_get_binding_value_in_world(dep_message_binding, world);
    JL_GC_PUSH1(&dep_message);
    if (dep_message != NULL) {
        jl_print_dep_message_value(dep_message);
    }
    // No message on `m` itself: the deprecation may come through `using`, so gather the
    // source module(s)' messages before falling back to describing the value.
    else if (!jl_print_using_dep_messages(m, name, msgsym, world)) {
        jl_value_t *v = jl_get_binding_value_in_world(b, world);
        dep_message = v; // use as gc-root
        if (v) {
            if (jl_is_type(v) || jl_is_module(v)) {
                jl_printf(JL_STDERR, ", use ");
                jl_static_show(JL_STDERR, v);
                jl_printf(JL_STDERR, " instead.");
            }
            else {
                jl_typename_t *tn = ((jl_datatype_t*)jl_typeof(v))->name;
                if (tn != NULL) {
                    jl_printf(JL_STDERR, ", use ");
                    if (tn->module != jl_core_module) {
                        jl_static_show(JL_STDERR, (jl_value_t*)tn->module);
                        jl_printf(JL_STDERR, ".");
                    }
                    jl_printf(JL_STDERR, "%s", jl_symbol_name(tn->singletonname));
                    jl_printf(JL_STDERR, " instead.");
                }
            }
        }
    }
    jl_printf(JL_STDERR, "\n");
    JL_GC_POP();
}

JL_DLLEXPORT void check_safe_import_from(jl_module_t *m)
{
    if (jl_options.incremental && jl_generating_output() && m == jl_main_module) {
        jl_errorf("Any `import` or `using` from `Main` is prohibited during incremental compilation.");
    }
}

static int eq_bindings(jl_binding_partition_t *owner, jl_binding_t *alias, size_t world) JL_CANSAFEPOINT
{
    jl_binding_t *ownerb = NULL;
    jl_binding_partition_t *alias_bpart = jl_get_binding_partition(alias, world);
    if (owner == alias_bpart)
        return 1;
    jl_walk_binding_inplace(&ownerb, &owner, world);
    jl_walk_binding_inplace(&alias, &alias_bpart, world);
    if (jl_bkind_is_some_constant(jl_binding_kind(owner)) &&
        jl_bkind_is_some_constant(jl_binding_kind(alias_bpart)) &&
        owner->restriction &&
        alias_bpart->restriction == owner->restriction)
        return 1;
    return owner == alias_bpart;
}

// Deprecated bindings assigned to `nothing` are silently not imported (to allow later mutation)
static int jl_import_skipped(jl_binding_t *b, jl_binding_partition_t *bpart, size_t world) JL_CANSAFEPOINT
{
    return (bpart->kind & PARTITION_FLAG_DEPRECATED) && jl_get_binding_value_in_world(b, world) == jl_nothing;
}

// Warn about importing `b` (`from.s`, with partition `bpart` in `world`) into `to` as `asname`
static void jl_import_warnings(jl_module_t *to, jl_module_t *from, jl_sym_t *asname, jl_sym_t *s,
                               jl_binding_t *b, jl_binding_partition_t *bpart, size_t world) JL_CANSAFEPOINT
{
    if ((bpart->kind & PARTITION_FLAG_DEPRECATED) && to != jl_main_module && to != jl_base_module &&
            jl_options.depwarn != JL_OPTIONS_DEPWARN_OFF) {
        /* with #22763, external packages wanting to replace
            deprecated Base bindings should simply export the new
            binding */
        jl_printf(JL_STDERR,
                    "WARNING: importing deprecated binding %s.%s into %s%s%s",
                    jl_symbol_name(from->name), jl_symbol_name(s),
                    jl_symbol_name(to->name),
                    asname == s ? "" : " as ",
                    asname == s ? "" : jl_symbol_name(asname));
        jl_binding_dep_message(b, world);
    }

    jl_binding_t *ownerb = b;
    jl_binding_partition_t *ownerbpart = bpart;
    jl_walk_binding_inplace(&ownerb, &ownerbpart, world);

    if (jl_bkind_is_some_guard(jl_binding_kind(ownerbpart))) {
        jl_printf(JL_STDERR,
                  "WARNING: Imported binding %s.%s was undeclared at import time during import to %s.\n",
                  jl_symbol_name(from->name), jl_symbol_name(s),
                  jl_symbol_name(to->name));
    }
}

// NOTE: we use explici since explicit is a C++ keyword
JL_DLLEXPORT void jl_module_import(jl_module_t *to, jl_module_t *from, jl_sym_t *asname, jl_sym_t *s, int explici)
{
    check_safe_import_from(from);
    jl_binding_t *b = jl_get_binding(from, s);
    // Like `using`, this acts on the latest world rather than the caller's world age, which
    // may predate `b` (e.g. if the import statement had to `require` `from` first).
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, world);
    if (jl_import_skipped(b, bpart, world))
        return;
    jl_binding_t *bto = jl_get_module_binding(to, asname, 1);
    if (bto == b) {
        // importing a binding on top of itself. harmless.
        jl_import_warnings(to, from, asname, s, b, bpart, world);
        return;
    }

    JL_LOCK(&world_counter_lock);
    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;
    // The world may have changed since the check above
    bpart = jl_get_binding_partition(b, new_world);
    if (jl_import_skipped(b, bpart, new_world)) {
        JL_UNLOCK(&world_counter_lock);
        return;
    }
    jl_import_warnings(to, from, asname, s, b, bpart, new_world);

    jl_binding_partition_t *btopart = jl_get_binding_partition(bto, new_world);
    enum jl_partition_kind btokind = jl_binding_kind(btopart);
    if (jl_bkind_is_some_implicit(btokind)) {
        // If `b` gets the name from `bto`, this import already changes it
        jl_add_binding_backedge(b, (jl_value_t*)bto);
        jl_replace_binding_locked(bto, btopart, (jl_value_t*)b, (explici != 0) ? PARTITION_KIND_IMPORTED : PARTITION_KIND_EXPLICIT, new_world);
        jl_atomic_store_release(&jl_world_counter, new_world);
    }
    else {
        if (eq_bindings(bpart, bto, new_world)) {
            // already imported - potentially upgrade _EXPLICIT to _IMPORTED
            if (btokind == PARTITION_KIND_EXPLICIT && explici != 0) {
                jl_replace_binding_locked(bto, btopart, (jl_value_t*)b, PARTITION_KIND_IMPORTED, new_world);
                jl_atomic_store_release(&jl_world_counter, new_world);
            }
        }
        else if (jl_bkind_is_some_import(btokind)) {
            // already imported from somewhere else
            jl_printf(JL_STDERR,
                        "WARNING: ignoring conflicting import of %s.%s into %s\n",
                        jl_symbol_name(from->name), jl_symbol_name(s),
                        jl_symbol_name(to->name));
        }
        else {
            // conflict with name owned by destination module
            jl_printf(JL_STDERR,
                        "WARNING: import of %s.%s into %s conflicts with an existing identifier; ignored.\n",
                        jl_symbol_name(from->name), jl_symbol_name(s),
                        jl_symbol_name(to->name));
        }
    }
    JL_UNLOCK(&world_counter_lock);
}

JL_DLLEXPORT void jl_import_module(jl_task_t *ct, jl_module_t *JL_NONNULL m, jl_module_t *import, jl_sym_t *asname)
{
    assert(m);
    jl_sym_t *name = asname ? asname : import->name;
    // TODO: this is a bit race-y with what error message we might print
    jl_binding_t *b = jl_get_module_binding(m, name, 1);
    size_t world = jl_atomic_load_acquire(&jl_world_counter);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, world);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    if (!jl_bkind_is_some_implicit(kind) && kind != PARTITION_KIND_DECLARED) {
        // Unlike regular constant declaration, we allow this as long as we eventually end up at a constant.
        jl_walk_binding_inplace(&b, &bpart, world);
        if (jl_bkind_is_some_constant(jl_binding_kind(bpart))) {
            // Already declared (e.g. on another thread) or imported.
            if (bpart->restriction == (jl_value_t*)import)
                return;
        }
        jl_errorf("importing %s into %s conflicts with an existing global",
                    jl_symbol_name(name), jl_symbol_name(m->name));
    }
    jl_declare_constant_val2(b, m, name, (jl_value_t*)import, PARTITION_KIND_CONST_IMPORT);
}

void jl_add_usings_backedge(jl_module_t *from, jl_module_t *to)
{
    JL_LOCK(&from->lock);
    if (from->usings_backedges == jl_nothing) {
        jl_gc_write(from, from->usings_backedges, jl_value_t, (jl_value_t*)jl_alloc_vec_any(0));
    }
    jl_array_ptr_1d_push((jl_array_t*)from->usings_backedges, (jl_value_t*)to);
    JL_UNLOCK(&from->lock);
}

void jl_module_initial_using(jl_module_t *to, jl_module_t *from)
{
    struct _jl_module_using new_item = {
        .mod = from,
        .min_world = 0,
        .max_world = ~(size_t)0,
        .flags = 0
    };
    jl_gc_wb_module_usings(to, from);
    arraylist_grow(&to->usings, sizeof(struct _jl_module_using)/sizeof(void*));
    memcpy(&to->usings.items[to->usings.len-4], &new_item, sizeof(struct _jl_module_using));
    jl_add_usings_backedge(from, to);
}

// Resolve `b` again if it is an implicit import that was looked up in the latest world
static void recompute_implicit_import(jl_binding_t *b, size_t new_world) JL_CANSAFEPOINT
{
    jl_binding_partition_t *bpart = jl_atomic_load_relaxed(&b->partitions);
    if (bpart && jl_bkind_is_some_implicit(jl_binding_kind(bpart)) &&
        jl_atomic_load_relaxed(&bpart->max_world) == ~(size_t)0)
        jl_replace_binding_locked(b, bpart, NULL, PARTITION_FAKE_KIND_IMPLICIT_RECOMPUTE, new_world);
}

static void recompute_implicit_imports(jl_module_t *m, size_t new_world) JL_CANSAFEPOINT
{
    jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
    for (size_t i = 0; i < jl_svec_len(table); i++) {
        jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
        if ((void*)b == jl_nothing)
            break;
        recompute_implicit_import(b, new_world);
        table = jl_atomic_load_relaxed(&m->bindings);
    }
}

JL_DLLEXPORT void jl_module_using(jl_module_t *to, jl_module_t *from, size_t flags)
{
    if (to == from)
        return;
    check_safe_import_from(from);
    JL_LOCK(&world_counter_lock);
    JL_LOCK(&to->lock);

    // Check if this module is already in the usings list
    size_t existing_idx = (size_t)-1;
    for (size_t i = 0; i < module_usings_length(to); i++) {
        if (from == module_usings_getmod(to, i)) {
            existing_idx = i;
            break;
        }
    }

    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;

    if (existing_idx == (size_t)-1) {
        // Add new using entry
        struct _jl_module_using new_item = {
            .mod = from,
            .min_world = new_world,
            .max_world = ~(size_t)0,
            .flags = flags
        };
        jl_gc_wb_module_usings(to, from);
        arraylist_grow(&to->usings, sizeof(struct _jl_module_using)/sizeof(void*));
        memcpy(&to->usings.items[to->usings.len-4], &new_item, sizeof(struct _jl_module_using));
    } else {
        // Update existing entry to add new flags
        struct _jl_module_using *existing = module_usings_getidx(to, existing_idx);
        // Early out if reexport is already set (strongest form), or if all requested flags are already set
        if ((existing->flags & JL_MODULE_USING_REEXPORT) || (existing->flags & flags) == flags) {
            JL_UNLOCK(&to->lock);
            JL_UNLOCK(&world_counter_lock);
            return;
        }
        existing->flags |= flags;
    }

    // Set has_reexports flag if this is a reexport using
    int is_first_reexport = 0;
    if (flags & JL_MODULE_USING_REEXPORT) {
        is_first_reexport = !jl_atomic_load_relaxed(&to->has_reexports);
        jl_atomic_store_relaxed(&to->has_reexports, 1);
    }

    // Adding a using can change name resolution without replacing an existing binding.
    if (to != jl_main_module)
        jl_image_binding_replaced(to, new_world);

    JL_UNLOCK(&to->lock);

    // Go through all exported bindings. If we have a binding for this in the
    // importing module and it is some import or guard, we need to recompute
    // it.
    if (jl_atomic_load_relaxed(&from->has_reexports)) {
        // `from` only has bindings for the reexported names that were looked up in it before,
        // so go through the bindings of the importing module instead.
        recompute_implicit_imports(to, new_world);
    }
    else {
        jl_svec_t *table = jl_atomic_load_relaxed(&from->bindings);
        for (size_t i = 0; i < jl_svec_len(table); i++) {
            jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
            if ((void*)b == jl_nothing)
                break;
            jl_binding_partition_t *frombpart = jl_get_binding_partition(b, new_world);
            if (jl_bpart_is_exported(frombpart->kind)) {
                jl_binding_t *tob = jl_get_module_binding(to, b->globalref->name, 0);
                if (tob)
                    recompute_implicit_import(tob, new_world);
            }
            table = jl_atomic_load_relaxed(&from->bindings);
        }
    }

    // Before the first reexport, a lookup through the importing module did not create a binding
    // there, so the modules that are `using` it do not find out through the above.
    if (is_first_reexport && to->usings_backedges != jl_nothing) {
        jl_array_t *users = (jl_array_t*)to->usings_backedges;
        for (size_t i = 0; i < jl_array_nrows(users); i++)
            recompute_implicit_imports((jl_module_t*)jl_array_ptr_ref(users, i), new_world);
    }

    jl_add_usings_backedge(from, to);

    jl_atomic_store_release(&jl_world_counter, new_world);
    JL_UNLOCK(&world_counter_lock);
}

JL_DLLEXPORT jl_value_t *jl_get_module_usings_backedges(jl_module_t *m)
{
    // We assume the caller holds the world_counter_lock, which is the only place we set this
    // TODO: We may want to make this more precise with the module lock
    return m->usings_backedges;
}

JL_DLLEXPORT size_t jl_module_scanned_methods_length(jl_module_t *m) JL_CANSAFEPOINT
{
    JL_LOCK(&m->lock);
    size_t len = 0;
    if (m->scanned_methods != jl_nothing)
        len = jl_array_len(m->scanned_methods);
    JL_UNLOCK(&m->lock);
    return len;
}

JL_DLLEXPORT jl_value_t *jl_module_scanned_methods_getindex(jl_module_t *m, size_t i) JL_CANSAFEPOINT
{
    JL_LOCK(&m->lock);
    assert(m->scanned_methods != jl_nothing);
    jl_value_t *ret = jl_array_ptr_ref(m->scanned_methods, i-1);
    JL_UNLOCK(&m->lock);
    return ret;
}

JL_DLLEXPORT jl_value_t *jl_get_module_binding_or_nothing(jl_module_t *m, jl_sym_t *s)
{
    jl_binding_t *b = jl_get_module_binding(m, s, 0);
    if (!b)
        return jl_nothing;
    return (jl_value_t*)b;
}

static void jl_replace_binding_flags(jl_binding_t *b, jl_binding_partition_t *bpart, size_t flags, size_t new_world) JL_CANSAFEPOINT
{
    size_t kind = flags | jl_binding_kind(bpart);
    jl_value_t *restriction = bpart->restriction;
    if (jl_bkind_is_some_implicit(jl_binding_kind(bpart))) {
        // If a module that this one is `using` gets the name from here, the flags can change the resolution
        kind = flags | PARTITION_FAKE_KIND_IMPLICIT_RECOMPUTE;
        restriction = NULL;
    }
    jl_replace_binding_locked2(b, bpart, restriction, kind, new_world);
}

static void jl_set_binding_exported(jl_binding_t *b, jl_binding_partition_t *bpart, int exported, size_t new_world) JL_CANSAFEPOINT
{
    size_t flags = bpart->kind & PARTITION_MASK_FLAG & ~(size_t)PARTITION_FLAG_EXPORTED;
    jl_replace_binding_flags(b, bpart, flags | (exported ? PARTITION_FLAG_EXPORTED : 0), new_world);
}

int jl_module_public_(jl_module_t *from, jl_sym_t *s, int exported, size_t new_world)
{
    // caller must hold world_counter_lock
    jl_binding_t *b = jl_get_module_binding(from, s, 1);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, new_world);
    int was_exported = (bpart->kind & PARTITION_FLAG_EXPORTED) != 0;
    if (jl_atomic_load_relaxed(&b->flags) & BINDING_FLAG_PUBLICP) {
        // check for conflicting declarations
        if (was_exported && !exported)
            jl_errorf("cannot declare %s.%s public; it is already declared exported",
                      jl_symbol_name(from->name), jl_symbol_name(s));
        if (!was_exported && exported)
            jl_errorf("cannot declare %s.%s exported; it is already declared public",
                      jl_symbol_name(from->name), jl_symbol_name(s));
    }
    jl_atomic_fetch_or_relaxed(&b->flags, BINDING_FLAG_PUBLICP);
    if (was_exported != exported) {
        jl_set_binding_exported(b, bpart, 1, new_world);
        return 1;
    }
    return 0;
}

// Declare `symbols` in module `from` public or public+exported
JL_DLLEXPORT void jl_module_public(jl_module_t *from, jl_value_t **symbols, size_t nsymbols, int exported)
{
    volatile int any_new = 0;
    JL_LOCK(&world_counter_lock);
    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;
    JL_TRY {
        for (size_t i = 0; i < nsymbols; i++) {
            jl_sym_t *name = (jl_sym_t*)symbols[i];
            JL_TYPECHK(jl_module_public, symbol, (jl_value_t*)name);
            if (jl_module_public_(from, name, exported, new_world))
                any_new = 1;
        }
    }
    JL_CATCH {
        if (any_new)
            jl_atomic_store_release(&jl_world_counter, new_world);
        JL_UNLOCK(&world_counter_lock);
        jl_rethrow();
    }
    if (any_new)
        jl_atomic_store_release(&jl_world_counter, new_world);
    JL_UNLOCK(&world_counter_lock);
}

JL_DLLEXPORT int jl_boundp(jl_module_t *m, jl_sym_t *var, int allow_import) // unlike most queries here, this is currently seq_cst
{
    jl_binding_t *b = jl_get_module_binding(m, var, allow_import);
    if (!b)
        return 0;
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    if (!bpart)
        return 0;
    if (!allow_import) {
        if (!bpart || jl_bkind_is_some_import(jl_binding_kind(bpart)))
            return 0;
    } else {
        jl_walk_binding_inplace(&b, &bpart, jl_current_task->world_age);
    }
    return binding_leaf_boundp(b, bpart);
}

#ifndef __clang_gcanalyzer__ // this method is unsound due to mutating behavior of jl_get_binding_partition
JL_DLLEXPORT int jl_module_exports_p(jl_module_t *m, jl_sym_t *var) JL_NO_SAFEPOINT_ANALYSIS
{
    // A reexported name only has a binding once it was looked up
    jl_binding_t *b = jl_get_module_binding(m, var, jl_atomic_load_relaxed(&m->has_reexports));
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    return b && jl_bpart_is_exported(bpart->kind);
}
#endif

JL_DLLEXPORT int jl_module_public_p(jl_module_t *m, jl_sym_t *var) JL_CANSAFEPOINT
{
    jl_binding_t *b = jl_get_module_binding(m, var, 0);
    return b && (jl_atomic_load_relaxed(&b->flags) & BINDING_FLAG_PUBLICP);
}

uint_t bindingkey_hash(size_t idx, jl_value_t *data)
{
    jl_binding_t *b = (jl_binding_t*)jl_svecref(data, idx); // This must always happen inside the lock
    jl_sym_t *var = b->globalref->name;
    return var->hash;
}

static int bindingkey_eq(size_t idx, const void *var, jl_value_t *data, uint_t hv)
{
    if (idx >= jl_svec_len(data))
        return 0; // We got a OOB access, probably due to a data race
    jl_binding_t *b = (jl_binding_t*)jl_svecref(data, idx);
    if (b == NULL || (jl_value_t*)b == jl_nothing)
        return 0; // slot not yet published, probably due to a data race
    jl_sym_t *name = b->globalref->name;
    return var == name;
}

JL_DLLEXPORT jl_binding_t *jl_get_module_binding(jl_module_t *m, jl_sym_t *var, int alloc)
{
    uint_t hv = var->hash;
    for (int locked = 0; ; locked++) {
        jl_genericmemory_t *bindingkeyset = jl_atomic_load_acquire(&m->bindingkeyset);
        jl_svec_t *bindings = jl_atomic_load_relaxed(&m->bindings);
        ssize_t idx = jl_smallintset_lookup(bindingkeyset, bindingkey_eq, var, (jl_value_t*)bindings, hv, 0); // acquire
        if (idx != -1) {
            jl_binding_t *b = (jl_binding_t*)jl_svecref(bindings, idx); // relaxed
            JL_GC_PROMISE_ROOTED(b);
            if (locked)
                JL_UNLOCK(&m->lock);
            return b;
        }
        if (!alloc) {
            return NULL;
        }
        else if (!locked) {
            JL_LOCK(&m->lock);
        }
        else {
            size_t i, cl = jl_svec_len(bindings);
            for (i = cl; i > 0; i--) {
                jl_value_t *b = jl_svecref(bindings, i - 1);
                if (b != jl_nothing)
                    break;
            }
            if (i == cl) {
                size_t ncl = cl < 8 ? 8 : (cl*3)>>1; // grow 50%
                jl_svec_t *nc = jl_alloc_svec_uninit(ncl);
                if (i > 0)
                    memcpy((char*)jl_svec_data(nc), jl_svec_data(bindings), sizeof(void*) * i);
                for (size_t j = i; j < ncl; j++)
                    jl_svec_data(nc)[j] = jl_nothing;
                jl_gc_write_atomic(m, m->bindings, jl_svec_t, nc, release);
                bindings = nc;
            }
            jl_binding_t *b = new_binding(m, var);
            assert(jl_svecref(bindings, i) == jl_nothing);
            jl_svecset(bindings, i, b); // relaxed
            jl_smallintset_insert(&m->bindingkeyset, (jl_value_t*)m, bindingkey_hash, i, (jl_value_t*)bindings); // release
            JL_UNLOCK(&m->lock);
            return b;
        }
    }
}


// get the value (or null) in the world
jl_value_t *jl_get_globalref_value(jl_globalref_t *gr, size_t world)
{
    jl_binding_t *b = gr->binding;
    assert(b);
    return jl_get_binding_value_depwarn(b, world);
}

// get the value (or null) in the world
jl_value_t *jl_get_global_value(jl_module_t *m, jl_sym_t *var, size_t world)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    return jl_get_binding_value_depwarn(b, world);
}

// get the global (or null) in the latest world
JL_DLLEXPORT jl_value_t *jl_get_global(jl_module_t *m, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    return jl_get_binding_value_depwarn(b, jl_atomic_load_acquire(&jl_world_counter));
}

JL_DLLEXPORT void jl_set_global(jl_module_t *m, jl_sym_t *var, jl_value_t *val JL_ROOTED_BY_ARG(0))
{
    jl_binding_t *bp = jl_get_binding_wr(m, var);
    jl_checked_assignment(bp, NULL, m, var, val);
}

void jl_set_initial_const(jl_module_t *m, jl_sym_t *var, jl_value_t *val JL_ROOTED_BY_ARG(0), int exported)
{
    // this function is only valid during initialization, so there is no risk of data races
    int kind = PARTITION_KIND_CONST | (exported ? PARTITION_FLAG_EXPORTED : 0);
    // jl_declare_constant_val3(NULL, m, var, (jl_value_t*)jl_any_type, kind, 0);
    jl_binding_t *bp = jl_get_module_binding(m, var, 1);
    jl_binding_partition_t *bpart = jl_get_binding_partition(bp, 0);
    assert(jl_atomic_load_relaxed(&bpart->min_world) == 0);
    jl_atomic_store_relaxed(&bpart->max_world, ~(size_t)0); // jl_check_new_binding_implicit likely incorrectly truncated it
    if (exported)
        jl_atomic_fetch_or_relaxed(&bp->flags, BINDING_FLAG_PUBLICP);
    bpart->kind = kind | (bpart->kind & PARTITION_MASK_FLAG);
    jl_gc_write(bpart, bpart->restriction, jl_value_t, val);
}

JL_DLLEXPORT void jl_set_const(jl_module_t *m, jl_sym_t *var, jl_value_t *val JL_ROOTED_BY_ARG(0))
{
    // this function is dangerous and unsound. do not use.
    jl_binding_t *bp = jl_get_module_binding(m, var, 1);
    jl_binding_partition_t *bpart = jl_get_binding_partition(bp, jl_current_task->world_age);
    jl_atomic_store_relaxed(&bpart->min_world, 0);
    jl_atomic_store_release(&bpart->max_world, ~(size_t)0);
    bpart->kind = PARTITION_KIND_CONST | (bpart->kind & PARTITION_MASK_FLAG);
    jl_gc_write(bpart, bpart->restriction, jl_value_t, val);
}

static void jl_invalidate_binding_refs(jl_globalref_t *ref, jl_binding_partition_t *invalidated_bpart, jl_binding_partition_t *new_bpart, size_t new_world) JL_CANSAFEPOINT
{
    jl_value_t *invalidate_code_for_globalref = NULL;
    if (jl_base_module != NULL)
        invalidate_code_for_globalref = jl_get_global(jl_base_module, jl_symbol("invalidate_code_for_globalref!"));
    if (!invalidate_code_for_globalref)
        jl_error("Binding invalidation is not permitted during bootstrap.");
    jl_value_t **fargs;
    JL_GC_PUSHARGS(fargs, 5);
    fargs[0] = (jl_value_t*)invalidate_code_for_globalref;
    fargs[1] = (jl_value_t*)ref;
    fargs[2] = (jl_value_t*)invalidated_bpart;
    fargs[3] = (jl_value_t*)new_bpart;
    fargs[4] = jl_box_ulong(new_world);
    jl_apply(fargs, 5);
    JL_GC_POP();
}

JL_DLLEXPORT void jl_add_binding_backedge(jl_binding_t *b, jl_value_t *edge)
{
    JL_LOCK(&b->globalref->mod->lock);
    if (!b->backedges) {
        jl_gc_write(b, b->backedges, jl_array_t, jl_alloc_vec_any(0));
    } else if (jl_array_len(b->backedges) > 0 &&
               jl_array_ptr_ref(b->backedges, jl_array_len(b->backedges)-1) == edge) {
        // Optimization: Deduplicate repeated insertion of the same edge (e.g. during
        // definition of a method that contains many references to the same global)
        JL_UNLOCK(&b->globalref->mod->lock);
        return;
    }
    jl_array_ptr_1d_push(b->backedges, edge);
    JL_UNLOCK(&b->globalref->mod->lock);
}

// Called for all GlobalRefs found in lowered code. Adds backedges for cross-module
// GlobalRefs.
JL_DLLEXPORT int jl_maybe_add_binding_backedge(jl_binding_t *b, jl_value_t *edge, jl_method_t *for_method)
{
    if (!edge)
        return 0;
    jl_module_t *defining_module = for_method->module;
    // N.B.: The logic for evaluating whether a backedge is required must
    // match the invalidation logic.
    if (b->globalref->mod == defining_module) {
        // No backedge required - invalidation will forward scan
        jl_atomic_fetch_or(&b->flags, BINDING_FLAG_ANY_IMPLICIT_EDGES);
        if (!(jl_atomic_fetch_or(&for_method->did_scan_source, 0x2) & 0x2))
            jl_add_scanned_method(for_method->module, for_method);
        return 1;
    }
    jl_add_binding_backedge(b, (jl_value_t*)edge);
    return 0;
}

static int jl_is_primordial_module(jl_module_t *m) JL_NOTSAFEPOINT
{
    return m == jl_core_module || (m->parent == jl_core_module && strcmp(jl_symbol_name(m->name), "Intrinsics") == 0);
}

JL_DLLEXPORT jl_value_t *jl_binding_primordial_const(jl_binding_t *b)
{
    if (!jl_is_primordial_module(b->globalref->mod))
        return NULL;
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, 1);
    if (jl_binding_kind(bpart) != PARTITION_KIND_CONST)
        return NULL;
    return bpart->restriction;
}

JL_DLLEXPORT jl_binding_partition_t *jl_replace_binding_locked(jl_binding_t *b,
    jl_binding_partition_t *old_bpart, jl_value_t *restriction_val, enum jl_partition_kind kind, size_t new_world)
{
    // Copy flags from old bpart
    return jl_replace_binding_locked2(b, old_bpart, restriction_val, (size_t)kind | jl_carried_binding_flags(old_bpart),
        new_world);
}

JL_DLLEXPORT jl_binding_partition_t *jl_replace_binding_locked2(jl_binding_t *b,
    jl_binding_partition_t *old_bpart, jl_value_t *restriction_val, size_t kind, size_t new_world)
{
    check_safe_newbinding(b->globalref->mod, b->globalref->name);

    // A primordial constant (a builtin, intrinsic, or core type: a constant binding of `Core`
    // or `Core.Intrinsics` covering world age 1) is assumed immutable by the compiler, which
    // embeds its value directly with no invalidation edge (`world1_const` in the optimizer,
    // `binding_const_world1` in codegen). Flag-only repartitioning (e.g. `export`, depwarn)
    // keeps the kind and value and is permitted; any replacement or deletion that changes
    // them must error here rather than let stale values be embedded.
    // n.b. an implicit import that is resolved again is never primordial.
    if (!jl_bkind_is_some_implicit(jl_binding_kind(old_bpart)) &&
        (((kind ^ old_bpart->kind) & PARTITION_MASK_KIND) != 0 ||
         restriction_val != old_bpart->restriction)) {
        if (jl_binding_primordial_const(b))
            jl_errorf("invalid binding replacement for `%s.%s`: a builtin constant is immutable and cannot be replaced or deleted",
                      jl_symbol_name(b->globalref->mod->name), jl_symbol_name(b->globalref->name));
    }

    // Record binding replacements in system and package images so dependent images
    // use full validation. Exclude `Main`, which check_safe_import_from handles separately.
    if (b->globalref->mod != jl_main_module && jl_image_binding_replaced(b->globalref->mod, new_world)) {
        // During incremental compilation replacement of image bindings is forbidden;
        // We use this to avoid inserting backedges while loading pkgimages.
        // This also follows from check_safe_newbinding's check on `b->globalref->mod`.
        assert(!(jl_options.incremental && jl_generating_output()));
    }

    assert(jl_atomic_load_relaxed(&b->partitions) == old_bpart);
    jl_binding_partition_t *new_bpart = new_binding_partition(b);
    JL_GC_PUSH1(&new_bpart);
    jl_atomic_store_relaxed(&new_bpart->min_world, new_world);
    if ((kind & PARTITION_MASK_KIND) == PARTITION_FAKE_KIND_IMPLICIT_RECOMPUTE) {
        assert(!restriction_val);
        struct implicit_search_resolution resolution = jl_resolve_implicit_import(b, kind, new_world, new_world, 0);
        // Deprecation and reexports come fresh from the resolution (see `jl_implicit_import_resolved`),
        // so mask any prior ones out of the carried flags before OR-ing the new ones in.
        new_bpart->kind = resolution.ultimate_kind | ((kind & PARTITION_MASK_FLAG) & ~IMPLICIT_FLAGS) | resolution.deprecation_flags;
        // If the resolution indicates this should be reexported, add the implicit export flag
        if (resolution.should_be_reexported) {
            new_bpart->kind |= PARTITION_FLAG_IMPLICITLY_EXPORTED;
        }
        jl_gc_write(new_bpart, new_bpart->restriction, jl_value_t, resolution.binding_or_const);
        assert(resolution.min_world <= new_world && resolution.max_world == ~(size_t)0);
        if (new_bpart->kind == old_bpart->kind && new_bpart->restriction == old_bpart->restriction) {
            JL_GC_POP();
            return old_bpart;
        }
    }
    else {
        new_bpart->kind = kind;
        jl_gc_write_fresh(new_bpart, new_bpart->restriction, jl_value_t, restriction_val);
    }
    jl_atomic_store_release(&old_bpart->max_world, new_world-1);
    jl_gc_write_atomic(new_bpart, new_bpart->next, jl_binding_partition_t, old_bpart, relaxed);

    jl_gc_write_atomic(b, b->partitions, jl_binding_partition_t, new_bpart, release);
    JL_GC_POP();

    if (jl_typeinf_world != 1) {
        jl_task_t *ct = jl_current_task;
        size_t last_world = ct->world_age;
        ct->world_age = jl_typeinf_world;
        jl_invalidate_binding_refs(b->globalref, old_bpart, new_bpart, new_world-1);
        ct->world_age = last_world;
    }

    return new_bpart;
}

JL_DLLEXPORT jl_binding_partition_t *jl_replace_binding(jl_binding_t *b,
        jl_binding_partition_t *old_bpart, jl_value_t *restriction_val, enum jl_partition_kind kind) JL_CANSAFEPOINT {

    JL_LOCK(&world_counter_lock);

    if (jl_atomic_load_relaxed(&b->partitions) != old_bpart) {
        JL_UNLOCK(&world_counter_lock);
        return NULL;
    }

    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;
    jl_binding_partition_t *bpart = jl_replace_binding_locked(b, old_bpart, restriction_val, kind, new_world);
    if (bpart && jl_atomic_load_relaxed(&bpart->min_world) == new_world)
        jl_atomic_store_release(&jl_world_counter, new_world);

    JL_UNLOCK(&world_counter_lock);
    return bpart;
}

JL_DLLEXPORT int jl_globalref_is_const(jl_globalref_t *gr)
{
    jl_binding_t *b = gr->binding;
    assert(b);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    jl_walk_binding_inplace(&b, &bpart, jl_current_task->world_age);
    return jl_bkind_is_real_constant(jl_binding_kind(bpart));
}

JL_DLLEXPORT void jl_disable_binding(jl_globalref_t *gr) JL_CANSAFEPOINT
{
    jl_binding_t *b = gr->binding;
    assert(b);

    JL_LOCK(&world_counter_lock);
    size_t new_world = jl_atomic_load_relaxed(&jl_world_counter) + 1;
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, new_world);

    if (jl_bkind_is_some_implicit(jl_binding_kind(bpart))) {
        // Nothing to delete: the module neither defines nor explicitly imports this name
        JL_UNLOCK(&world_counter_lock);
        return;
    }

    // Without the definition, the name is again whatever the module's `using`s provide. If the definition was
    // deprecated, that does not apply anymore.
    jl_replace_binding_locked2(b, bpart, NULL,
        PARTITION_FAKE_KIND_IMPLICIT_RECOMPUTE | (jl_carried_binding_flags(bpart) & ~DEPWARN_FLAGS), new_world);
    jl_atomic_store_release(&jl_world_counter, new_world);
    JL_UNLOCK(&world_counter_lock);
}

JL_DLLEXPORT int jl_is_const(jl_module_t *m, jl_sym_t *var)
{
    jl_binding_t *b = jl_get_binding(m, var);
    assert(b);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    jl_walk_binding_inplace(&b, &bpart, jl_current_task->world_age);
    return jl_bkind_is_real_constant(jl_binding_kind(bpart));
}

// set the deprecated flag for a binding:
//   0=not deprecated, 1=renamed, 2=moved to another package
JL_DLLEXPORT void jl_deprecate_binding(jl_module_t *m, jl_sym_t *var, int flag) JL_CANSAFEPOINT
{
    jl_binding_t *b = jl_get_binding(m, var);
    size_t new_flags = flag == 1 ? PARTITION_FLAG_DEPRECATED | PARTITION_FLAG_DEPWARN :
                       flag == 2 ? PARTITION_FLAG_DEPRECATED :
                                   0;
    JL_LOCK(&world_counter_lock);
    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;
    jl_binding_partition_t *old_bpart = jl_get_binding_partition(b, new_world);
    // To remove the deprecation that an implicit import gets from what it resolves to, that has to be recorded
    if (new_flags == 0 && (old_bpart->kind & PARTITION_FLAG_DEPRECATED) && jl_bkind_is_some_implicit(jl_binding_kind(old_bpart)))
        new_flags = PARTITION_FLAG_IMPLICITLY_DEPRECATED;
    if ((old_bpart->kind & DEPWARN_FLAGS) == new_flags ||
        (new_flags == 0 && !(old_bpart->kind & PARTITION_FLAG_DEPRECATED))) {
        JL_UNLOCK(&world_counter_lock);
        return;
    }
    jl_replace_binding_flags(b, old_bpart, (old_bpart->kind & PARTITION_MASK_FLAG & ~DEPWARN_FLAGS) | new_flags, new_world);
    jl_atomic_store_release(&jl_world_counter, new_world);
    JL_UNLOCK(&world_counter_lock);
}

// Select the declared visibility of a binding:
//   0=none (neither), 1=public, 2=export
// The exported flag is world-versioned (it lives in the binding partition and
// gates implicit resolution through `using`), so clearing it creates a new
// partition and invalidates dependent code. The public flag is world-agnostic
// (it lives on the binding). Unlike the `export`/`public` keyword path
// (jl_module_public_), this both raises and lowers the state, so it does not
// enforce the public-vs-exported conflict.
JL_DLLEXPORT void jl_module_set_visibility(jl_module_t *m, jl_sym_t *var, int state)
{
    int want_exported = state == 2;
    int want_public = state >= 1;
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    JL_LOCK(&world_counter_lock);
    size_t new_world = jl_atomic_load_acquire(&jl_world_counter)+1;
    jl_binding_partition_t *old_bpart = jl_get_binding_partition(b, new_world);
    int was_exported = (old_bpart->kind & PARTITION_FLAG_EXPORTED) != 0;
    if (was_exported != want_exported) {
        jl_set_binding_exported(b, old_bpart, want_exported, new_world);
        jl_atomic_store_release(&jl_world_counter, new_world);
    }
    JL_UNLOCK(&world_counter_lock);
    if (want_public)
        jl_atomic_fetch_or_relaxed(&b->flags, BINDING_FLAG_PUBLICP);
    else
        jl_atomic_fetch_and_relaxed(&b->flags, (uint8_t)~BINDING_FLAG_PUBLICP);
}

JL_DLLEXPORT void jl_binding_depwarn(jl_binding_t *b) JL_CANSAFEPOINT
{
    if (jl_options.depwarn)
        jl_binding_deprecation_warning(b);
}

// Whether an access to `b` at the current world is deprecated, for reflection (`isdeprecated`).
JL_DLLEXPORT int jl_is_binding_deprecated(jl_module_t *m, jl_sym_t *var) JL_CANSAFEPOINT
{
    jl_binding_t *b = jl_get_module_binding(m, var, 1);
    jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    return (bpart->kind & PARTITION_FLAG_DEPRECATED) != 0;
}

void jl_binding_deprecation_warning(jl_binding_t *b)
{
    if (jl_options.depwarn != JL_OPTIONS_DEPWARN_ERROR)
        jl_printf(JL_STDERR, "WARNING: ");
    jl_printf(JL_STDERR, "Use of ");

    jl_printf(JL_STDERR, "%s.%s is deprecated",
                jl_symbol_name(b->globalref->mod->name), jl_symbol_name(b->globalref->name));
    jl_binding_dep_message(b, jl_current_task->world_age);

    if (jl_options.depwarn != JL_OPTIONS_DEPWARN_ERROR) {
        if (jl_atomic_load_relaxed(&jl_lineno) != 0) {
            jl_printf(JL_STDERR, "  likely near %s:%d\n", jl_atomic_load_relaxed(&jl_filename), jl_atomic_load_relaxed(&jl_lineno));
        }
    }

    if (jl_options.depwarn == JL_OPTIONS_DEPWARN_ERROR) {
        jl_errorf("use of deprecated variable: %s.%s",
                    jl_symbol_name(b->globalref->mod->name),
                    jl_symbol_name(b->globalref->name));
    }
}

// For a generally writable binding (checked using jl_check_binding_currently_writable in this world age), check whether
// we can actually write the value `rhs` to it.
jl_value_t *jl_check_binding_assign_value(jl_binding_t *b JL_PROPAGATES_ROOT, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *rhs, const char *msg)
{
    if (bpart == NULL)
        bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    enum jl_partition_kind kind = jl_binding_kind(bpart);
    assert(jl_bkind_is_some_global(kind));
    jl_value_t *old_ty = kind == PARTITION_KIND_DECLARED ? (jl_value_t*)jl_any_type : bpart->restriction;
    JL_GC_PROMISE_ROOTED(old_ty);
    if (old_ty != (jl_value_t*)jl_any_type && jl_typeof(rhs) != old_ty && !jl_isa(rhs, old_ty)) {
        jl_type_error_global(msg, mod, var, old_ty, rhs);
    }
    return old_ty;
}

JL_DLLEXPORT void jl_checked_assignment(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *rhs)
{
    if (jl_check_binding_assign_value(b, bpart, mod, var, rhs, "setglobal!") != NULL) {
        jl_gc_write_atomic(b, b->value, jl_value_t, rhs, release);
    }
}

JL_DLLEXPORT jl_value_t *jl_checked_swap(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *rhs)
{
    jl_check_binding_assign_value(b, bpart, mod, var, rhs, "swapglobal!");
    jl_gc_wb(b, (void*)&b->value, rhs);
    jl_value_t *old = jl_atomic_exchange(&b->value, rhs);
    if (__unlikely(old == NULL))
        jl_undefined_var_error(var, (jl_value_t*)mod);
    return old;
}

JL_DLLEXPORT jl_value_t *jl_checked_replace(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *expected, jl_value_t *rhs)
{
    jl_value_t *ty = jl_check_binding_assign_value(b, bpart, mod, var, rhs, "replaceglobal!");
    jl_value_t *r = expected;
    JL_GC_PUSH1(&r);
    int success;
    while (1) {
        jl_gc_wb(b, (void*)&b->value, rhs);
        success = jl_atomic_cmpswap(&b->value, &r, rhs);
        if (__unlikely(r == NULL))
            jl_undefined_var_error(var, (jl_value_t*)mod);
        if (success || !jl_egal(r, expected))
            break;
    }
    jl_datatype_t *rettyp = jl_apply_cmpswap_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    r = jl_new_struct(rettyp, r, success ? jl_true : jl_false);
    JL_GC_POP();
    return r;
}

JL_DLLEXPORT jl_value_t *jl_checked_modify(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *op, jl_value_t *rhs, jl_value_t *op_target)
{
    jl_binding_partition_t *cur_bpart = bpart;
    if (cur_bpart == NULL)
        cur_bpart = jl_get_binding_partition(b, jl_current_task->world_age);
    enum jl_partition_kind kind = jl_binding_kind(cur_bpart);
    assert(!jl_bkind_is_some_guard(kind) && !jl_bkind_is_some_import(kind));
    if (jl_bkind_is_some_constant(kind))
        jl_errorf("invalid assignment to constant %s.%s",
                  jl_symbol_name(mod->name), jl_symbol_name(var));
    jl_value_t *ty = NULL;
    jl_value_t *r = jl_atomic_load(&b->value);
    if (__unlikely(r == NULL))
        jl_undefined_var_error(var, (jl_value_t*)mod);
    jl_value_t **args;
    JL_GC_PUSHARGS(args, 2);
    args[0] = r;
    while (1) {
        args[1] = rhs;
        jl_value_t *y = jl_apply_modifyop(op, args, op_target);
        args[1] = y;
        ty = jl_check_binding_assign_value(b, cur_bpart, mod, var, y, "modifyglobal!");
        jl_gc_wb(b, (void*)&b->value, y);
        if (jl_atomic_cmpswap(&b->value, &r, y))
            break;
        args[0] = r;
        jl_gc_safepoint();
    }
    // args[0] == r (old), args[1] == y (new)
    JL_GC_PROMISE_ROOTED(ty);
    jl_datatype_t *rettyp = jl_apply_modify_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    args[0] = jl_new_struct(rettyp, args[0], args[1]);
    JL_GC_POP();
    return args[0];
}

JL_DLLEXPORT jl_value_t *jl_checked_assignonce(jl_binding_t *b, jl_binding_partition_t *bpart, jl_module_t *mod, jl_sym_t *var, jl_value_t *rhs)
{
    jl_check_binding_assign_value(b, bpart, mod, var, rhs, "setglobalonce!");
    jl_value_t *old = NULL;
    jl_gc_wb(b, (void*)&b->value, rhs);
    jl_atomic_cmpswap(&b->value, &old, rhs);
    return old;
}

JL_DLLEXPORT jl_value_t *jl_module_usings(jl_module_t *m) JL_CANSAFEPOINT
{
    JL_LOCK(&m->lock);
    int j = module_usings_length(m);
    jl_array_t *a = jl_alloc_array_1d(jl_array_any_type, j);
    JL_GC_PUSH1(&a);
    for (int i = 0; j > 0; i++) {
        j--;
        jl_module_t *imp = module_usings_getmod(m, i);
        jl_array_ptr_set(a, j, (jl_value_t*)imp);
    }
    JL_UNLOCK(&m->lock); // may gc
    JL_GC_POP();
    return (jl_value_t*)a;
}

static void _append_symbol_to_bindings_array(jl_array_t* a, jl_sym_t *name) JL_CANSAFEPOINT {
    jl_array_grow_end(a, 1);
    //XXX: change to jl_arrayset if array storage allocation for Array{Symbols,1} changes:
    jl_array_ptr_set(a, jl_array_dim0(a)-1, (jl_value_t*)name);
}

static void _materialize_reexported_bindings(jl_module_t *m, size_t world, jl_array_t *visited_modules) JL_CANSAFEPOINT
{
    size_t len = jl_array_len(visited_modules);
    for (size_t i = 0; i < len; i++) {
        if (jl_array_ptr_ref(visited_modules, i) == (jl_value_t*)m)
            return;
    }
    jl_array_ptr_1d_push(visited_modules, (jl_value_t*)m);

    JL_LOCK(&m->lock);
    size_t usings_len = module_usings_length(m);
    JL_UNLOCK(&m->lock);

    for (size_t i = 0; i < usings_len; i++) {
        JL_LOCK(&m->lock);
        struct _jl_module_using data = *module_usings_getidx(m, i);
        JL_UNLOCK(&m->lock);

        if (data.min_world > world || data.max_world < world)
            continue;

        if (data.flags & JL_MODULE_USING_REEXPORT) {
            jl_module_t *from = data.mod;
            JL_GC_PROMISE_ROOTED(from);

            _materialize_reexported_bindings(from, world, visited_modules);

            jl_svec_t *table = jl_atomic_load_relaxed(&from->bindings);
            for (size_t j = 0; j < jl_svec_len(table); j++) {
                jl_binding_t *b = (jl_binding_t*)jl_svecref(table, j);
                if ((void*)b == jl_nothing)
                    break;

                jl_binding_partition_t *frombpart = jl_get_binding_partition(b, world);
                if (jl_bpart_is_exported(frombpart->kind)) {
                    jl_sym_t *var = b->globalref->name;
                    jl_binding_t *tob = jl_get_module_binding(m, var, 1);
                    jl_get_binding_partition(tob, world);  // Force implicit resolution
                }
                table = jl_atomic_load_relaxed(&from->bindings);
            }
        }
    }
}

static void append_module_names(jl_array_t* a, jl_module_t *m, int all, int imported, int usings, size_t world) JL_CANSAFEPOINT
{
    // Materialize reexported bindings first
    jl_array_t *visited_modules = jl_alloc_vec_any(0);
    JL_GC_PUSH1(&visited_modules);
    _materialize_reexported_bindings(m, world, visited_modules);
    JL_GC_POP();

    jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
    for (size_t i = 0; i < jl_svec_len(table); i++) {
        jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
        if ((void*)b == jl_nothing)
            break;
        jl_sym_t *asname = b->globalref->name;
        int hidden = jl_symbol_name(asname)[0]=='#';
        int main_public = (m == jl_main_module && !(asname == jl_eval_sym || asname == jl_include_sym));
        // Use non-materializing read to avoid creating binding partitions as a
        // side effect. Only fall back to materializing for `usings`, since
        // using'd bindings may not have partitions yet. Non-using'd bindings
        // (imported, global, const, etc.) will already have been materialized
        // by their definition.
        struct implicit_search_gap gap;
        jl_binding_partition_t *bpart = jl_get_binding_partition_if_present(b, world, &gap);
        if (!bpart && usings)
            bpart = jl_get_binding_partition(b, world);
        if (!bpart) {
            // No partition — check public flag on the binding and exported
            // flag from adjacent partitions.
            if (!(jl_atomic_load_relaxed(&b->flags) & BINDING_FLAG_PUBLICP) &&
                !jl_bpart_is_exported(gap.inherited_flags))
                continue;
            if (!all && ((gap.inherited_flags & PARTITION_FLAG_DEPRECATED) || hidden))
                continue;
        } else {
            enum jl_partition_kind kind = jl_binding_kind(bpart);
            if (!(jl_atomic_load_relaxed(&b->flags) & BINDING_FLAG_PUBLICP) &&
                !jl_bpart_is_exported(bpart->kind) &&
                !(imported && (kind == PARTITION_KIND_CONST_IMPORT || kind == PARTITION_KIND_IMPORTED)) &&
                !(usings && kind == PARTITION_KIND_EXPLICIT) &&
                !((kind == PARTITION_KIND_GLOBAL || kind == PARTITION_KIND_CONST || kind == PARTITION_KIND_DECLARED) && (all || main_public)))
                continue;
            if (!all && ((bpart->kind & PARTITION_FLAG_DEPRECATED) || hidden))
                continue;
        }
        _append_symbol_to_bindings_array(a, asname);
    }
}

static void append_exported_names(jl_array_t* a, jl_module_t *m, int all, size_t world) JL_CANSAFEPOINT
{
    // First, materialize all reexported bindings
    jl_array_t *visited_modules = jl_alloc_vec_any(0);
    JL_GC_PUSH1(&visited_modules);
    _materialize_reexported_bindings(m, world, visited_modules);
    JL_GC_POP();

    // Now collect all exported bindings
    jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
    for (size_t i = 0; i < jl_svec_len(table); i++) {
        jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
        if ((void*)b == jl_nothing)
            break;
        struct implicit_search_gap gap;
        jl_binding_partition_t *bpart = jl_get_binding_partition_if_present(b, world, &gap);
        if (!bpart) {
            if (jl_bpart_is_exported(gap.inherited_flags) && (all || !(gap.inherited_flags & PARTITION_FLAG_DEPRECATED)))
                _append_symbol_to_bindings_array(a, b->globalref->name);
            continue;
        }
        if (jl_bpart_is_exported(bpart->kind) && (all || !(bpart->kind & PARTITION_FLAG_DEPRECATED)))
            _append_symbol_to_bindings_array(a, b->globalref->name);
    }
}

JL_DLLEXPORT jl_value_t *jl_module_names(jl_module_t *m, int all, int imported, int usings, size_t world) JL_CANSAFEPOINT
{
    jl_array_t *a = jl_alloc_array_1d(jl_array_symbol_type, 0);
    JL_GC_PUSH1(&a);
    append_module_names(a, m, all, imported, usings, world);
    if (usings) {
        // If `usings` is specified, traverse the list of `using`-ed modules and incorporate
        // the names exported by those modules into the list.
        for (int i = module_usings_length(m)-1; i >= 0; i--)
            append_exported_names(a, module_usings_getmod(m, i), all, world);
    }
    JL_GC_POP();
    return (jl_value_t*)a;
}

JL_DLLEXPORT jl_sym_t *jl_module_name(jl_module_t *m) { return m->name; }
JL_DLLEXPORT jl_module_t *jl_module_parent(jl_module_t *m) { return m->parent; }
jl_module_t *jl_module_root(jl_module_t *m)
{
    while (1) {
        if (m->parent == NULL || m->parent == m)
            return m;
        m = m->parent;
    }
}

JL_DLLEXPORT jl_sym_t *jl_module_getloc(jl_module_t *m, int32_t *line)
{
    if (line) {
        *line = m->line;
    }
    return m->file;
}

JL_DLLEXPORT jl_uuid_t jl_module_build_id(jl_module_t *m) { return m->build_id; }
JL_DLLEXPORT jl_uuid_t jl_module_uuid(jl_module_t* m) { return m->uuid; }

// TODO: make this part of the module constructor and read-only?
JL_DLLEXPORT void jl_set_module_uuid(jl_module_t *m, jl_uuid_t uuid) { m->uuid = uuid; }
JL_DLLEXPORT void jl_set_module_parent(jl_module_t *m, jl_module_t *parent) { jl_gc_write(m, m->parent, jl_module_t, parent); }

int jl_is_submodule(jl_module_t *child, jl_module_t *parent) JL_NOTSAFEPOINT
{
    while (1) {
        if (parent == child)
            return 1;
        if (child == NULL || child == child->parent)
            return 0;
        child = child->parent;
    }
}

// Remove implicitly imported identifiers, effectively resetting all the binding
// resolution decisions for a module. This is dangerous, and should only be
// done for modules that are essentially empty anyway. The only use case for this
// is to leave `Main` as empty as possible in the default system image.
JL_DLLEXPORT void jl_clear_implicit_imports(jl_module_t *m) JL_CANSAFEPOINT
{
    JL_LOCK(&m->lock);
    jl_svec_t *table = jl_atomic_load_relaxed(&m->bindings);
    for (size_t i = 0; i < jl_svec_len(table); i++) {
        jl_binding_t *b = (jl_binding_t*)jl_svecref(table, i);
        if ((void*)b == jl_nothing)
            break;
        jl_binding_partition_t *bpart = jl_get_binding_partition(b, jl_current_task->world_age);
        if (jl_bkind_is_some_implicit(jl_binding_kind(bpart))) {
            jl_gc_write_atomic(b, b->partitions, jl_binding_partition_t, NULL, relaxed);
        }
    }
    JL_UNLOCK(&m->lock);
}

JL_DLLEXPORT void jl_add_to_module_init_list(jl_value_t *mod) JL_CANSAFEPOINT
{
    if (jl_module_init_order == NULL)
        jl_module_init_order = jl_alloc_vec_any(0);
    jl_array_ptr_1d_push(jl_module_init_order, mod);
}

JL_DLLEXPORT jl_svec_t *jl_module_get_bindings(jl_module_t *m)
{
    return jl_atomic_load_relaxed(&m->bindings);
}

JL_DLLEXPORT void jl_init_restored_module(jl_value_t *mod) JL_CANSAFEPOINT
{
    if (!jl_generating_output() || jl_options.incremental) {
        jl_module_run_initializer((jl_module_t*)mod);
    }
    else {
        jl_add_to_module_init_list(mod);
    }
}

#ifdef __cplusplus
}
#endif
