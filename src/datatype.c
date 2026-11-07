// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  defining DataTypes
  basic operations on struct and bits values
*/

#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <stdalign.h>
#include <stdint.h>
#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"
#include "julia_gcext.h"

#ifdef __cplusplus
extern "C" {
#endif

// allocating TypeNames -----------------------------------------------------------

static jl_sym_t *jl_demangle_typename(jl_sym_t *s) JL_NOTSAFEPOINT
{
    char *n = jl_symbol_name(s);
    if (n[0] != '#')
        return s;
    char *end = strchr(&n[1], '#');
    // handle `#f...##...#...`
    if (end != NULL && end[1] == '#')
        end = strchr(&end[2], '#');
    int32_t len;
    if (end == NULL || end == n+1)
        len = strlen(n) - 1;
    else
        len = (end-n) - 1;  // extract `f` from `#f#...`
    if (isdigit(n[1]) || is_canonicalized_anonfn_typename(n))
        return _jl_symbol(n, len+1);
    return _jl_symbol(&n[1], len);
}

JL_DLLEXPORT jl_methcache_t *jl_new_method_cache(void)
{
    jl_task_t *ct = jl_current_task;
    jl_methcache_t *mc =
        (jl_methcache_t*)jl_gc_alloc(ct->ptls, sizeof(jl_methcache_t),
                                     jl_methcache_type);
    jl_atomic_store_relaxed(&mc->leafcache, (jl_genericmemory_t*)jl_an_empty_memory_any);
    jl_atomic_store_relaxed(&mc->cache, jl_nothing);
    JL_MUTEX_INIT(&mc->writelock, "methodtable->writelock");
    return mc;
}

JL_DLLEXPORT jl_methtable_t *jl_new_method_table(jl_sym_t *name, jl_module_t *module)
{
    jl_methcache_t *mc = jl_new_method_cache();
    JL_GC_PUSH1(&mc);
    jl_task_t *ct = jl_current_task;
    jl_methtable_t *mt =
        (jl_methtable_t*)jl_gc_alloc(ct->ptls, sizeof(jl_methtable_t), jl_methtable_type);
    jl_atomic_store_relaxed(&mt->defs, jl_nothing);
    mt->cache = mc;
    mt->name = name;
    mt->module = module;
    mt->backedges = (jl_genericmemory_t*)jl_an_empty_memory_any;
    jl_atomic_store_relaxed(&mt->contributors, (jl_genericmemory_t*)jl_an_empty_memory_any);
    JL_GC_POP();
    return mt;
}

JL_DLLEXPORT jl_typename_t *jl_new_typename_in(jl_sym_t *name, jl_module_t *module, int abstract, int mutabl)
{
    jl_task_t *ct = jl_current_task;
    jl_typename_t *tn =
        (jl_typename_t*)jl_gc_alloc(ct->ptls, sizeof(jl_typename_t),
                                    jl_typename_type);
    tn->name = name;
    tn->module = module;
    tn->wrapper = NULL;
    tn->singletonname = jl_demangle_typename(name);
    jl_atomic_store_relaxed(&tn->Typeofwrapper, NULL);
    jl_atomic_store_relaxed(&tn->cache, jl_emptysvec);
    jl_atomic_store_relaxed(&tn->linearcache, jl_emptysvec);
    tn->names = NULL;
    tn->hash = bitmix(bitmix(module ? module->hash : 0, name->hash), 0xa1ada1da);
    tn->_unused = 0;
    tn->abstract = abstract;
    tn->mutabl = mutabl;
    tn->mayinlinealloc = 0;
    tn->hiddenfields = 0;
    tn->partial = NULL;
    tn->atomicfields = NULL;
    tn->constfields = NULL;
    tn->max_methods = 0;
    jl_atomic_store_relaxed(&tn->max_args, 0);
    jl_atomic_store_relaxed(&tn->cache_entry_count, 0);
    tn->constprop_heustic = 0;
    tn->concrete_only = 0;
    return tn;
}

// allocating DataTypes -----------------------------------------------------------

jl_datatype_t *jl_new_abstracttype(jl_value_t *name, jl_module_t *module, jl_datatype_t *super, jl_svec_t *parameters)
{
    return jl_new_datatype((jl_sym_t*)name, module, super, parameters, jl_emptysvec, jl_emptysvec, jl_emptysvec, 1, 0, 0);
}

jl_datatype_t *jl_new_uninitialized_datatype(void)
{
    jl_task_t *ct = jl_current_task;
    jl_datatype_t *t = (jl_datatype_t*)jl_gc_alloc(ct->ptls, sizeof(jl_datatype_t), jl_datatype_type);
    jl_set_typetagof(t, jl_datatype_tag, 0);
    t->hash = 0;
    t->hasfreetypevars = 0;
    t->isdispatchtuple = 0;
    t->isbitstype = 0;
    t->isprimitivetype = 0;
    t->zeroinit = 0;
    t->has_concrete_subtype = 1;
    t->maybe_subtype_of_cache = 1;
    t->ismutationfree = 0;
    t->isidentityfree = 0;
    t->smalltag = 0;
    t->name = NULL;
    jl_atomic_store_relaxed(&t->super, NULL);
    t->parameters = NULL;
    t->layout = NULL;
    t->types = NULL;
    t->instance = NULL;
    return t;
}

#include "support/htable.inc"

static uint32_t _hash_djb2(uint32_t hash, const char *mem, size_t s) JL_NOTSAFEPOINT
{
    for (size_t i = 0; i < s; i++)
        hash = ((hash << 5) + hash) + mem[i];
    return hash;
}

static uint32_t _hash_layout_djb2(uintptr_t _layout, void *unused) JL_NOTSAFEPOINT
{
    (void)unused;
    jl_datatype_layout_t* layout = (jl_datatype_layout_t *)_layout;
    assert(layout);
    size_t own_size = sizeof(jl_datatype_layout_t);
    const char *fields = jl_dt_layout_fields(layout);
    assert(fields);
    size_t fields_size = layout->nfields * jl_fielddesc_size(layout->flags.fielddesc_type);
    const char *pointers = jl_dt_layout_ptrs(layout);
    assert(pointers);
    size_t pointers_size = layout->first_ptr < 0 ? 0 : (layout->npointers * jl_fielddesc_ptr_size(layout->flags.fielddesc_type));

    uint_t hash = 5381;
    hash = _hash_djb2(hash, (char *)layout, own_size);
    hash = _hash_djb2(hash, fields, fields_size);
    hash = _hash_djb2(hash, pointers, pointers_size);
    return hash;
}

static int layout_eq(void *_l1, void *_l2, void *unused) JL_NOTSAFEPOINT
{
    (void)unused;
    jl_datatype_layout_t *l1 = (jl_datatype_layout_t *)_l1;
    jl_datatype_layout_t *l2 = (jl_datatype_layout_t *)_l2;
    if (memcmp(l1, l2, sizeof(jl_datatype_layout_t)))
        return 0;
    const char *f1 = jl_dt_layout_fields(l1);
    const char *f2 = jl_dt_layout_fields(l2);
    size_t fields_size = l1->nfields * jl_fielddesc_size(l1->flags.fielddesc_type);
    if (memcmp(f1, f2, fields_size))
        return 0;
    const char *p1 = jl_dt_layout_ptrs(l1);
    const char *p2 = jl_dt_layout_ptrs(l2);
    size_t pointers_size = l1->first_ptr < 0 ? 0 : (l1->npointers * jl_fielddesc_ptr_size(l1->flags.fielddesc_type));
    if (memcmp(p1, p2, pointers_size))
        return 0;
    return 1;
}

//HTPROT(layoutcache)
static void **layoutcache_lookup_bp_r_impl(htable_t *h, void *key, void *ctx, int key_owned) JL_NOTSAFEPOINT;
static void **layoutcache_lookup_bp_r(htable_t *h, void *key, void *ctx) JL_NOTSAFEPOINT;
static void **layoutcache_peek_bp_r(htable_t *h, void *key, void *ctx) JL_NOTSAFEPOINT;
HTPROT_R(layoutcache, static JL_UNUSED)
HTIMPL_R(layoutcache, _hash_layout_djb2, layout_eq, _HTIMPL_IDENTITY_KEYALLOC, _HTIMPL_NOOP_KEYFREE)
static htable_t layoutcache;
static int layoutcache_initialized = 0;

static jl_datatype_layout_t *jl_get_layout(uint32_t sz,
                                           uint32_t nfields,
                                           uint32_t npointers,
                                           uint32_t ntaggedwords,
                                           uint16_t alignment,
                                           int haspadding,
                                           int isbitsegal,
                                           int arrayelem,
                                           uint8_t unused_bits,
                                           jl_fielddesc32_t desc[],
                                           uint32_t pointers[]) JL_NOTSAFEPOINT
{
    assert(alignment); // should have been verified by caller

    // compute the smallest fielddesc type that can hold the layout description
    int fielddesc_type = JL_FIELDDESC_8;
    uint32_t max_size = 0;
    uint32_t max_offset = 0;
    if (nfields > 0) {
        max_offset = desc[nfields - 1].offset;
        for (size_t i = 0; i < nfields; i++) {
            if (desc[i].size > max_size)
                max_size = desc[i].size;
        }
    }
    if (npointers > 0 && pointers[npointers - 1] > max_offset)
        max_offset = pointers[npointers - 1];
    jl_fielddesc8_t maxdesc8 = { 0, max_size, max_offset };
    jl_fielddesc16_t maxdesc16 = { 0, max_size, max_offset };
    jl_fielddesc32_t maxdesc32 = { 0, max_size, max_offset };
    if (maxdesc8.size != max_size || maxdesc8.offset != max_offset) {
        fielddesc_type = JL_FIELDDESC_16;
        if (maxdesc16.size != max_size || maxdesc16.offset != max_offset) {
            fielddesc_type = JL_FIELDDESC_32;
            if (maxdesc32.size != max_size || maxdesc32.offset != max_offset) {
                assert(0); // should have been verified by caller
            }
        }
    }
    int32_t first_ptr = (npointers > 0 ? (int32_t)pointers[0] : -1);

    // allocate a new descriptor, on the stack if possible.
    size_t fields_size = nfields * jl_fielddesc_size(fielddesc_type);
    size_t pointers_size = first_ptr < 0 ? 0 : (npointers * jl_fielddesc_ptr_size(fielddesc_type));
    size_t flddesc_sz = sizeof(jl_datatype_layout_t) + fields_size + pointers_size;
    int should_malloc = flddesc_sz >= jl_page_size;
    jl_datatype_layout_t *mallocmem = (jl_datatype_layout_t *)(should_malloc ? malloc(flddesc_sz) : NULL);
    jl_datatype_layout_t *allocamem = (jl_datatype_layout_t *)(should_malloc ? NULL : alloca(flddesc_sz));
    jl_datatype_layout_t *flddesc = should_malloc ? mallocmem : allocamem;
    assert(flddesc);
    flddesc->size = sz;
    flddesc->nfields = nfields;
    flddesc->alignment = alignment;
    flddesc->flags.haspadding = haspadding;
    flddesc->flags.isbitsegal = isbitsegal;
    flddesc->flags.fielddesc_type = fielddesc_type;
    flddesc->flags.arrayelem_isboxed = (arrayelem & 1) != 0;
    flddesc->flags.arrayelem_isunion = (arrayelem & 2) != 0;
    flddesc->flags.arrayelem_istagged = (arrayelem & 16) != 0;
    flddesc->flags.arrayelem_isatomic = (arrayelem & 4) != 0;
    flddesc->flags.arrayelem_islocked = (arrayelem & 8) != 0;
    flddesc->flags.unused_bits = unused_bits;
    flddesc->npointers = npointers;
    flddesc->first_ptr = first_ptr;
    flddesc->ntaggedwords = ntaggedwords;

    // fill out the fields of the new descriptor
    jl_fielddesc8_t *desc8 = (jl_fielddesc8_t *)jl_dt_layout_fields(flddesc);
    jl_fielddesc16_t *desc16 = (jl_fielddesc16_t *)jl_dt_layout_fields(flddesc);
    jl_fielddesc32_t *desc32 = (jl_fielddesc32_t *)jl_dt_layout_fields(flddesc);
    for (size_t i = 0; i < nfields; i++) {
        if (fielddesc_type == JL_FIELDDESC_8) {
            desc8[i].offset = desc[i].offset;
            desc8[i].size = desc[i].size;
            desc8[i].isptr = desc[i].isptr;
        }
        else if (fielddesc_type == JL_FIELDDESC_16) {
            desc16[i].offset = desc[i].offset;
            desc16[i].size = desc[i].size;
            desc16[i].isptr = desc[i].isptr;
        }
        else {
            desc32[i].offset = desc[i].offset;
            desc32[i].size = desc[i].size;
            desc32[i].isptr = desc[i].isptr;
        }
    }
    if (first_ptr >= 0) {
        uint8_t *ptrs8 = (uint8_t *)jl_dt_layout_ptrs(flddesc);
        uint16_t *ptrs16 = (uint16_t *)jl_dt_layout_ptrs(flddesc);
        uint32_t *ptrs32 = (uint32_t *)jl_dt_layout_ptrs(flddesc);
        for (size_t i = 0; i < npointers; i++) {
            if (fielddesc_type == JL_FIELDDESC_8) {
                ptrs8[i] = pointers[i];
            }
            else if (fielddesc_type == JL_FIELDDESC_16) {
                ptrs16[i] = pointers[i];
            }
            else {
                ptrs32[i] = pointers[i];
            }
        }
    }

    if (__unlikely(!layoutcache_initialized)) {
        htable_new(&layoutcache, 4096);
        layoutcache_initialized = 1;
    }

    // Check the cache to see if this object already exists.
    // Add to cache if not present, free temp buffer, return.
    jl_datatype_layout_t *ret =
            (jl_datatype_layout_t *)layoutcache_get_r(&layoutcache, flddesc, NULL);
    if ((void*)ret == HT_NOTFOUND) {
        if (!should_malloc) {
            char *perm_mem = (char *)jl_gc_perm_alloc(flddesc_sz, 0, 4, 0);
            assert(perm_mem);
            ret = (jl_datatype_layout_t *)perm_mem;
            memcpy(perm_mem, flddesc, flddesc_sz);
        }
        else {
            ret = mallocmem;
        }
        layoutcache_put_r(&layoutcache, ret, ret, NULL);
        return ret;
    }

    if (should_malloc) free(flddesc);
    return ret;
}

// Determine if homogeneous tuple with fields of type t will have
// a special alignment and vector-ABI beyond normal rules for aggregates.
// Return special alignment if one exists, 0 if normal alignment rules hold.
// A non-zero result *must* match the LLVM rules for a vector type <nfields x t>.
// Matching the compiler's `__attribute__ vector_size` behavior.
// For sake of Ahead-Of-Time (AOT) compilation, this routine has to work
// without LLVM being available.
unsigned jl_special_vector_alignment(size_t nfields, jl_value_t *t)
{
    if (!jl_is_vecelement_type(t))
        return 0;
    assert(jl_datatype_nfields(t) == 1);
    jl_value_t *ty = jl_field_type((jl_datatype_t*)t, 0);
    if (!jl_is_primitivetype(ty))
        // LLVM requires that a vector element be a primitive type.
        // LLVM allows pointer types as vector elements, but until a
        // motivating use case comes up for Julia, we reject pointers.
        return 0;
    size_t elsz = jl_datatype_size(ty);
    if (next_power_of_two(elsz) != elsz)
        // Only handle power-of-two-sized elements (for now), since other
        // lengths may be packed into very complicated arrangements (llvm pads
        // extra bits on most platforms when computing alignment but not when
        // computing type size, but adds no extra bytes for each element, so
        // their effect on offsets are never what you may naturally expect).
        return 0;
    if (jl_datatype_nbits((jl_datatype_t*)ty) != elsz * 8)
        // SIMD operations would include the unused high bits of an odd-bit
        // primitive even though they are not part of the logical value.
        return 0;
    size_t size = nfields * elsz;
    // Use natural alignment for this vector: this matches LLVM and clang.
    return next_power_of_two(size);
}

STATIC_INLINE int jl_is_datatype_make_singleton(jl_datatype_t *d) JL_NOTSAFEPOINT
{
    // Check d->layout first to avoid NULL dereference (can be NULL during typegroup resolution)
    return d->layout && d->isconcretetype && jl_datatype_size(d) == 0 && d->layout->npointers == 0 && !d->name->mutabl; // implies jl_is_layout_opaque
}

STATIC_INLINE void jl_maybe_allocate_singleton_instance(jl_datatype_t *st) JL_NOTSAFEPOINT
{
    // It's possible for st to already have an ->instance if it was redefined
    if (st->instance)
        return;
    if (jl_is_datatype_make_singleton(st)) {
        jl_task_t *ct = jl_current_task;
        jl_gc_write(st, st->instance, jl_value_t, jl_gc_permobj(ct->ptls, 0, st, 0));
    }
}

// return whether all concrete subtypes of this type have the same layout
int jl_struct_try_layout(jl_datatype_t *dt)
{
    if (dt->layout || jl_is_genericmemory_type(dt))
        return 1;
    else if (!jl_has_fixed_layout(dt))
        return 0;
    // jl_has_fixed_layout also ensured that dt->types is assigned now
    jl_compute_field_offsets(dt);
    assert(dt->layout);
    return 1;
}

int jl_datatype_isinlinealloc(jl_datatype_t *ty, int pointerfree)
{
    if (ty->name->mayinlinealloc && jl_struct_try_layout(ty)) {
        if (ty->layout->npointers > 0) {
            if (pointerfree)
                return 0;
            if (ty->name->n_uninitialized != 0)
                return 0;
            jl_fielddesc_type_t fielddesc_type = (jl_fielddesc_type_t)ty->layout->flags.fielddesc_type;
            if (fielddesc_type != JL_FIELDDESC_8 && fielddesc_type != JL_FIELDDESC_16)
                // GC inlinealloc array support only handles compact Julia layouts.
                return 0;
        }
        return 1;
    }
    return 0;
}

static unsigned union_isinlinable(jl_value_t *ty, int pointerfree, size_t *nbytes, size_t *align, int asfield) JL_CANSAFEPOINT
{
    if (jl_is_uniontype(ty)) {
        unsigned na = union_isinlinable(((jl_uniontype_t*)ty)->a, 1, nbytes, align, asfield);
        if (na == 0)
            return 0;
        unsigned nb = union_isinlinable(((jl_uniontype_t*)ty)->b, 1, nbytes, align, asfield);
        if (nb == 0)
            return 0;
        return na + nb;
    }
    ty = normalize_typeofbottom_layout_alias(ty);
    if (jl_is_datatype(ty) && jl_datatype_isinlinealloc((jl_datatype_t*)ty, pointerfree)) {
        size_t sz = jl_datatype_size(ty);
        size_t al = jl_datatype_align(ty);
        // primitive types in struct slots need their sizes aligned. issue #37974
        if (asfield && jl_is_primitivetype(ty))
            sz = LLT_ALIGN(sz, al);
        if (*nbytes < sz)
            *nbytes = sz;
        if (*align < al)
            *align = al;
        return 1;
    }
    return 0;
}

int jl_uniontype_size(jl_value_t *ty, size_t *sz)
{
    size_t al = 0;
    return union_isinlinable(ty, 0, sz, &al, 0) != 0;
}

JL_DLLEXPORT int jl_islayout_inline(jl_value_t *eltype, size_t *fsz, size_t *al)
{
    unsigned countbits = union_isinlinable(eltype, 0, fsz, al, 1);
    return (countbits > 0 && countbits < 127) ? countbits : 0;
}

JL_DLLEXPORT int jl_stored_inline(jl_value_t *eltype)
{
    size_t fsz = 0, al = 0;
    return jl_islayout_inline(eltype, &fsz, &al);
}

// Tagged words: a union mixing reference components with 1..4 small
// primitive ("immediate") components is stored as a single pointer-sized word:
//
//     word == 0                  #undef
//     word != 0, low bits 00     untagged jl_value_t* (component from heap type tag)
//     low bit 1                  immediate; the i-th immediate component (0-based,
//                                in union component order) has tag 2*i + 1 and
//                                word == (zext(value) << k) | tag
//     low bits 10                reserved
//
// with k = 1 for one immediate component, 2 for two, 3 for three or four. Tags
// are odd so that the low two bits answer pointer-vs-immediate without knowing
// the union type, by the same rule the GC applies to JL_GC_PUSH roots; k is
// only needed to decode a payload. Capping k at 3 keeps 61 payload bits (29 on
// 32-bit platforms); a wider tag would fit the encoding. The encoding is
// documented ABI, see doc/src/devdocs/taggedwords.md.

#define TAGGED_WORD_BITS (8 * sizeof(uintptr_t))

// eligible as an immediate component (nbits bound vs. k is checked by the caller)
STATIC_INLINE int can_be_immediate_component(jl_value_t *t) JL_NOTSAFEPOINT
{
    return jl_is_datatype(t) && ((jl_datatype_t*)t)->isprimitivetype &&
           jl_datatype_nbits((jl_datatype_t*)t) < TAGGED_WORD_BITS;
}

// tag width k for the given number of immediate components
STATIC_INLINE unsigned tag_width(unsigned nimmediate) JL_NOTSAFEPOINT
{
    return nimmediate == 1 ? 1 : nimmediate == 2 ? 2 : 3;
}

#define MAX_IMMEDIATE_COMPONENTS 4

// Counts the immediate components of `u`, on top of the `n` before it, and
// stores the first MAX_IMMEDIATE_COMPONENTS to `imm` in component order. This
// walks the union once; indexing it with jl_nth_union_component is quadratic.
static unsigned immediate_components(jl_value_t *u, jl_datatype_t **imm, unsigned n) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(u)) {
        n = immediate_components(((jl_uniontype_t*)u)->a, imm, n);
        u = ((jl_uniontype_t*)u)->b;
    }
    if (can_be_immediate_component(u)) {
        if (n < MAX_IMMEDIATE_COMPONENTS)
            imm[n] = (jl_datatype_t*)u;
        n++;
    }
    return n;
}

// tag width k of a union already known (from layout metadata) to be tagged;
// unlike jl_is_tagged_uniontype this never computes layouts (no safepoints)
JL_DLLEXPORT unsigned jl_tagged_word_tagwidth(jl_value_t *u) JL_NOTSAFEPOINT
{
    jl_datatype_t *imm[MAX_IMMEDIATE_COMPONENTS];
    unsigned nimm = immediate_components(u, imm, 0);
    assert(nimm > 0 && nimm <= MAX_IMMEDIATE_COMPONENTS);
    return tag_width(nimm);
}

static void tagging_free_typevars(jl_value_t *u, int *immediate, int *variable) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(u)) {
        tagging_free_typevars(((jl_uniontype_t*)u)->a, immediate, variable);
        u = ((jl_uniontype_t*)u)->b;
    }
    if (can_be_immediate_component(u))
        *immediate = 1;
    // a struct type can neither equal nor contain a primitive type
    int isstruct = jl_is_datatype(u) && !((jl_datatype_t*)u)->isprimitivetype &&
                   !((jl_datatype_t*)u)->name->abstract;
    if (!isstruct && jl_has_free_typevars(u))
        *variable = 1;
}

// Whether binding the free type variables of union `u` can change if it is
// stored as a tagged word: an immediate component may come to equal another
// component, or to be a subtype of one, and then is no component any more.
int jl_tagging_uses_free_typevars(jl_value_t *u) JL_NOTSAFEPOINT
{
    int immediate = 0, variable = 0;
    tagging_free_typevars(u, &immediate, &variable);
    return immediate && variable;
}

// whether `u` is a union stored as a tagged word (all-or-nothing: a union
// that exceeds the tag budget falls back to the boxed layout).
// May compute component layouts; at access time, prefer the layout metadata
// (jl_field_istagged / arrayelem_istagged), which is the source of truth.
JL_DLLEXPORT int jl_is_tagged_uniontype(jl_value_t *u) JL_CANSAFEPOINT
{
    if (!jl_is_uniontype(u))
        return 0;
    jl_datatype_t *imm[MAX_IMMEDIATE_COMPONENTS];
    unsigned nimm = immediate_components(u, imm, 0);
    if (nimm == 0 || nimm > MAX_IMMEDIATE_COMPONENTS)
        return 0;
    if (nimm == (unsigned)jl_count_union_components(u))
        return 0; // no reference component
    // a union that is storable inline (e.g. mixing bits components with
    // zero-size singletons like Nothing) keeps the selector-byte layout
    size_t fsz = 0, al = 0;
    if (jl_islayout_inline(u, &fsz, &al))
        return 0;
    unsigned k = tag_width(nimm);
    for (unsigned i = 0; i < nimm; i++) {
        if (jl_datatype_nbits(imm[i]) > TAGGED_WORD_BITS - k)
            return 0;
    }
    return 1;
}

// the i-th (0-based) immediate component of union `u`, i.e. the component
// whose values are encoded with tag 2*i + 1
JL_DLLEXPORT jl_datatype_t *jl_nth_immediate_component(jl_value_t *u, unsigned i) JL_NOTSAFEPOINT
{
    jl_datatype_t *imm[MAX_IMMEDIATE_COMPONENTS];
    unsigned nimm = immediate_components(u, imm, 0);
    return i < nimm && i < MAX_IMMEDIATE_COMPONENTS ? imm[i] : NULL;
}

// immediate component index of exactly `t` in union `u` (0 if `t` is a
// reference component)
JL_DLLEXPORT int jl_immediate_component_index(jl_value_t *u, jl_datatype_t *t, unsigned *idx) JL_NOTSAFEPOINT
{
    if (!can_be_immediate_component((jl_value_t*)t))
        return 0;
    jl_datatype_t *imm[MAX_IMMEDIATE_COMPONENTS];
    unsigned nimm = immediate_components(u, imm, 0);
    for (unsigned i = 0; i < nimm && i < MAX_IMMEDIATE_COMPONENTS; i++) {
        if (imm[i] == t) {
            *idx = i;
            return 1;
        }
    }
    return 0;
}

// whether instances of this type can use pointer comparison for `===`
int jl_pointer_egal(jl_value_t *t)
{
    if (t == (jl_value_t*)jl_any_type)
        return 0; // when setting up the initial types, jl_is_typeeq gets confused about this
    if (t == (jl_value_t*)jl_symbol_type)
        return 1;
    if (t == (jl_value_t*)jl_bool_type)
        return 1;
    if (jl_is_mutable_datatype(jl_unwrap_unionall(t)) && // excludes abstract types
        t != (jl_value_t*)jl_string_type && // technically mutable, but compared by contents
        t != (jl_value_t*)jl_simplevector_type &&
        !jl_is_kind(t))
        return 1;
    if ((jl_is_datatype(t) && jl_is_datatype_singleton((jl_datatype_t*)t)) ||
        (jl_is_some_Type(t) && jl_some_Type_T(t) == jl_bottom_type))
        return 1;
    if (jl_is_typeegal(t) && jl_is_datatype(jl_typeegal_T(t))) {
        // The sole inhabitant of `TypeEgal{T}` is `T` itself, so values compare by
        // pointer whenever `T` is pointer-unique. `Type{T}` values do not: distinct
        // copies of an `S == T` rep are `===` at distinct addresses (#61323).
        jl_datatype_t *dt = (jl_datatype_t*)jl_typeegal_T(t);
        // `Core.TypeofBottom` and `Type{Union{}}` are used interchangeably
        // with different pointer values even though `Core.TypeofBottom` is a concrete type.
        // (the same `Union{}` special case appears in `is_uniquerep_Type` in codegen.cpp)
        if (dt != jl_typeofbottom_type &&
            (dt->isconcretetype || jl_svec_len(dt->parameters) == 0)) {
            // Concrete types have unique pointer values
            // If the type has zero type parameters it'll also have only one possible
            // pointer value.
            return 1;
        }
    }
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        return jl_pointer_egal(u->a) && jl_pointer_egal(u->b);
    }
    return 0;
}

static void throw_ovf(int should_malloc, void *desc, jl_datatype_t* st, int offset)
{
    if (should_malloc)
        free(desc);
    jl_errorf("type %s has field offset %d that exceeds the page size", jl_symbol_name(st->name->name), offset);
}

static int is_type_mutationfree(jl_value_t *t)
{
    t = normalize_typeofbottom_layout_alias(jl_unwrap_unionall(t));
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        return is_type_mutationfree(u->a) && is_type_mutationfree(u->b);
    }
    if (jl_is_datatype(t)) {
        return ((jl_datatype_t*)t)->ismutationfree;
    }
    // Free tvars, etc.
    return 0;
}

static int is_type_identityfree(jl_value_t *t)
{
    t = normalize_typeofbottom_layout_alias(jl_unwrap_unionall(t));
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        return is_type_identityfree(u->a) && is_type_identityfree(u->b);
    }
    if (jl_is_datatype(t)) {
        return ((jl_datatype_t*)t)->isidentityfree;
    }
    // Free tvars, etc.
    return 0;
}

// make a copy of the layout of st, but with nfields=0
static void jl_get_genericmemory_layout(jl_datatype_t *st) JL_CANSAFEPOINT
{
    jl_value_t *kind = jl_tparam0(st);
    jl_value_t *eltype = normalize_typeofbottom_layout_alias(jl_tparam1(st));
    jl_value_t *addrspace = jl_tparam2(st);
    if (!st->isconcretetype) {
        // Since parent dt has an opaque layout, we may end up here being asked to copy that layout to subtypes,
        // but we don't actually want to do that unless this object is constructable (or at least has a layout).
        // The real layout is stored only on the wrapper.
        return;
    }
    if (!jl_is_type(eltype)) {
        // this is expected to have a layout, but since it is not constructable, we don't care too much what it is
        static const jl_datatype_layout_t opaque_ptr_layout = {0, 0, 1, -1, 0, sizeof(void*), {0}};
        st->layout = &opaque_ptr_layout;
        st->has_concrete_subtype = 0;
        return;
    }

    size_t elsz = 0, al = 1;
    int isunboxed = jl_islayout_inline(eltype, &elsz, &al) && (kind != (jl_value_t*)jl_atomic_sym || jl_is_datatype(eltype));
    int isunion = isunboxed && jl_is_uniontype(eltype);
    int istagged = !isunboxed && jl_is_tagged_uniontype(eltype);
    int haspadding = 1; // we may want to eventually actually compute this more precisely
    int isbitsegal = 0;
    int nfields = 0; // aka jl_is_layout_opaque
    int npointers = 1;
    int zi;
    uint32_t first_ptr = -1;
    uint32_t *pointers = &first_ptr;
    uint32_t ntaggedwords = 0;
    int needlock = 0;

    const jl_datatype_layout_t *el_layout = NULL;
    if (isunboxed) {
        elsz = LLT_ALIGN(elsz, al);
        if (kind == (jl_value_t*)jl_atomic_sym) {
            if (elsz > MAX_ATOMIC_SIZE)
                needlock = 1;
            else if (elsz > 0)
                al = elsz = next_power_of_two(elsz);
        }
        if (isunion) {
            zi = 1;
        }
        else {
            assert(jl_is_datatype(eltype));
            zi = ((jl_datatype_t*)eltype)->zeroinit;
            el_layout = ((jl_datatype_t*)eltype)->layout;
            if (el_layout->first_ptr >= 0) {
                first_ptr = el_layout->first_ptr;
                npointers = el_layout->npointers;
                if (el_layout->flags.fielddesc_type == JL_FIELDDESC_32 && !needlock) {
                    pointers = (uint32_t*)jl_dt_layout_ptrs(el_layout);
                }
                else {
                    assert(el_layout->flags.fielddesc_type != JL_FIELDDESC_FOREIGN);
                    // Array element layouts need explicit pointer offsets.
                    pointers = (uint32_t*)alloca(npointers * sizeof(uint32_t));
                    for (int j = 0; j < npointers; j++) {
                        pointers[j] = jl_ptr_offset((jl_datatype_t*)eltype, j);
                    }
                }
            }
            ntaggedwords = el_layout->ntaggedwords;
        }
        if (needlock) {
            assert(al <= JL_SMALL_BYTE_ALIGNMENT);
            size_t lock_offset = LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT);
            elsz += lock_offset;
            if (al < sizeof(void*)) {
              al = sizeof(void*);
              elsz = LLT_ALIGN(elsz, al);
            }
            haspadding = 1;
            zi = 1;
            // Adjust pointer offsets to account for the lock at the beginning
            uint32_t lock_offset_words = lock_offset / sizeof(void*);
            if (first_ptr != -1) {
                first_ptr += lock_offset_words;
                for (int j = 0; j < npointers; j++) {
                    pointers[j] += lock_offset_words;
                }
            }
        }
    }
    else if (istagged) {
        // one tagged word per element, which is its only pointer
        elsz = sizeof(void*);
        al = elsz;
        zi = 1;
        first_ptr = 0;
        ntaggedwords = 1;
    }
    else {
        elsz = sizeof(void*);
        al = elsz;
        zi = 1;
    }

    // arrayelem is a bitfield: 1=isboxed, 2=isunion, 4=isatomic, 8=islocked, 16=istagged
    int arrayelem = 0;
    if (!isunboxed && !istagged)
        arrayelem |= 1;  // arrayelem_isboxed
    if (isunion)
        arrayelem |= 2;  // arrayelem_isunion
    if (kind == (jl_value_t*)jl_atomic_sym) {
        arrayelem |= 4;  // arrayelem_isatomic
        if (needlock)
            arrayelem |= 8;  // arrayelem_islocked
    }
    if (istagged)
        arrayelem |= 16;  // arrayelem_istagged
    assert(!st->layout);
    st->layout = jl_get_layout(elsz, nfields, npointers, ntaggedwords, al, haspadding, isbitsegal, arrayelem, 0, NULL, pointers);
    st->zeroinit = zi;
    //st->has_concrete_subtype = 1;
    //st->isbitstype = 0;
    //st->ismutationfree = 0;
    //st->isidentityfree = 0;

    if (jl_is_addrspacecore(addrspace) && jl_unbox_uint8(addrspace) == 0) {
        if (kind == (jl_value_t*)jl_not_atomic_sym || kind == (jl_value_t*)jl_atomic_sym) {
            jl_task_t *ct = jl_current_task;
            jl_genericmemory_t *zeroinst = (jl_genericmemory_t*)jl_gc_permobj(ct->ptls, LLT_ALIGN(sizeof(jl_genericmemory_t), JL_SMALL_BYTE_ALIGNMENT) + (elsz ? elsz : isunion), st, 0);
            zeroinst->length = 0;
            zeroinst->ptr = (char*)zeroinst + JL_SMALL_BYTE_ALIGNMENT;
            memset(zeroinst->ptr, 0, elsz ? elsz : isunion);
            assert(!st->instance);
            jl_gc_write(st, st->instance, jl_value_t, (jl_value_t*)zeroinst);
        }
    }
}

// the size of the C struct of a type whose Julia-visible fields are only a prefix of it,
// so that `sizeof(T)` is the size of its instances (0 for any other type)
static size_t hidden_struct_size(jl_datatype_t *st) JL_NOTSAFEPOINT
{
    if (st == jl_method_type)
        return sizeof(jl_method_t);
    if (st == jl_task_type)
        return sizeof(jl_task_t);
    if (st == jl_unionall_type)
        return sizeof(jl_unionall_t);
    return 0;
}

void jl_compute_field_offsets(jl_datatype_t *st)
{
    const uint64_t max_offset = (((uint64_t)1) << 32) - 1;
    const uint64_t max_size = max_offset >> 1;

    if (st->name->wrapper == NULL)
        return; // we got called too early--we'll be back
    jl_datatype_t *w = (jl_datatype_t*)jl_unwrap_unionall(st->name->wrapper);
    if (st == w && st->layout) {
        // this check allows us to force re-computation of the layout for some types during init
        st->layout = NULL;
        st->zeroinit = 0;
        st->has_concrete_subtype = 1;
    }
    if (st->name == jl_genericmemory_typename) {
        jl_get_genericmemory_layout(st);
        return;
    }
    int isbitstype = st->isconcretetype && st->name->mayinlinealloc;
    // If layout doesn't depend on type parameters, it's stored in st->name->wrapper
    // and reused by all subtypes.
    if (w->layout) {
        st->layout = w->layout;
        st->zeroinit = w->zeroinit;
        st->has_concrete_subtype = w->has_concrete_subtype;
        // `st` may have been made before `w` had its flags
        st->ismutationfree = w->ismutationfree;
        st->isidentityfree = w->isidentityfree;
        if (!jl_is_layout_opaque(st->layout)) { // e.g. jl_simplevector_type
            st->isbitstype = isbitstype && st->layout->npointers == 0;
            jl_maybe_allocate_singleton_instance(st);
        }
        return;
    }
    assert(st->types && w->types);
    int ismutationfree = 1;
    int isidentityfree = !st->name->mutabl;
    size_t i, nfields = jl_svec_len(st->types);
    assert(st->name->n_uninitialized <= nfields);
    if (nfields == 0) {
        // if we have no fields, we can trivially skip the rest
        if (st == jl_symbol_type || st == jl_string_type) {
            // opaque layout - heap-allocated blob
            static const jl_datatype_layout_t opaque_byte_layout = {0, 0, 1, -1, 0, 1, { .isbitsegal=1 }};
            st->layout = &opaque_byte_layout;
            return;
        }
        else if (st == jl_simplevector_type || st == jl_module_type) {
            static const jl_datatype_layout_t opaque_ptr_layout = {0, 0, 1, -1, 0, sizeof(void*), { .isbitsegal=1 }};
            st->layout = &opaque_ptr_layout;
            return;
        }
        else {
            static const jl_datatype_layout_t singleton_layout = {0, 0, 0, -1, 0, 1, { .isbitsegal=1 }};
            st->layout = &singleton_layout;
        }
    }
    else {
        // compute a conservative estimate of whether there could exist an instance of a subtype of this
        for (i = 0; st->has_concrete_subtype && i < nfields - st->name->n_uninitialized; i++) {
            jl_value_t *fld = jl_svecref(st->types, i);
            if (fld == jl_bottom_type)
                st->has_concrete_subtype = 0;
            else
                st->has_concrete_subtype = !jl_is_datatype(fld) || ((jl_datatype_t *)fld)->has_concrete_subtype;
        }
        // compute layout for the wrapper object if the field types have no free variables
        // During typegroup resolution, isconcretetype may be temporarily 0, but we should
        // still compute the layout if the type doesn't actually have free type vars.
        // jl_has_fixed_layout may return 0 due to conservative checks on Tuple fields.
        if (!st->isconcretetype && !jl_has_fixed_layout(st) && jl_has_free_typevars((jl_value_t*)st)) {
            assert(st == w); // otherwise caller should not have requested this layout
            return;
        }
    }

    for (i = 0; (isbitstype || isidentityfree || ismutationfree) && i < nfields; i++) {
        jl_value_t *fld = jl_field_type(st, i);
        if (isbitstype && jl_is_datatype(fld) && ((jl_datatype_t*)fld)->layout == NULL &&
            ((jl_datatype_t*)fld)->name->mayinlinealloc) {
            // The field's layout (and thus its isbitstype flag) may not have
            // been computed yet, e.g. for instantiations deferred during
            // typegroup resolution; compute it now so the flag is accurate.
            // The mayinlinealloc check breaks self-reference cycles: a type
            // whose layout recursion reaches itself is boxed and never isbits.
            jl_struct_try_layout((jl_datatype_t*)fld);
        }
        isbitstype &= jl_isbits(fld);
        ismutationfree &= (!st->name->mutabl || jl_field_isconst(st, i)) && is_type_mutationfree(fld);
        isidentityfree &= is_type_identityfree(fld);
    }

    // if we didn't reuse the layout above, compute it now
    if (st->layout == NULL) {
        size_t descsz = nfields * sizeof(jl_fielddesc32_t);
        jl_fielddesc32_t *desc;
        uint32_t *pointers;
        int should_malloc = descsz >= jl_page_size;
        if (should_malloc)
            desc = (jl_fielddesc32_t*)malloc_s(descsz);
        else
            desc = (jl_fielddesc32_t*)alloca(descsz);
        size_t sz = 0;
        size_t alignm = 1;
        int zeroinit = 0;
        int haspadding = 0;
        int isbitsegal = 1;
        int homogeneous = 1;
        int needlock = 0;
        uint32_t npointers = 0;
        uint32_t ntagged = 0;
        jl_value_t *firstty = jl_field_type(st, 0);
        for (i = 0; i < nfields; i++) {
            jl_value_t *fld = jl_field_type(st, i);
            jl_value_t *layout_fld = normalize_typeofbottom_layout_alias(fld);
            int isatomic = jl_field_isatomic(st, i);
            size_t fsz = 0, al = 1;
            if (jl_islayout_inline(fld, &fsz, &al) && (!isatomic || jl_is_datatype(layout_fld))) { // aka jl_datatype_isinlinealloc
                if (__unlikely(fsz > max_size))
                    // Should never happen
                    throw_ovf(should_malloc, desc, st, fsz);
                desc[i].isptr = 0;

                if (jl_is_uniontype(fld)) {
                    fsz += 1; // selector byte
                    zeroinit = 1;
                    // TODO: Some unions could be bits comparable.
                    isbitsegal = 0;
                }
                else {
                    assert(jl_is_datatype(layout_fld));
                    if (fsz > jl_datatype_size(layout_fld)) {
                        // We have to pad the size to integer size class, but it means this has some padding
                        isbitsegal = 0;
                        haspadding = 1;
                    }
                    uint32_t fld_npointers = ((jl_datatype_t*)layout_fld)->layout->npointers;
                    if (((jl_datatype_t*)layout_fld)->layout->flags.haspadding)
                        haspadding = 1;
                    if (!((jl_datatype_t*)layout_fld)->layout->flags.isbitsegal)
                        isbitsegal = 0;
                    if (i >= nfields - st->name->n_uninitialized && fld_npointers &&
                        fld_npointers * sizeof(void*) != fsz) {
                        // For field types that contain pointers, we allow inlinealloc
                        // as long as the field type itself is always fully initialized.
                        // In such a case, we use the first pointer in the inlined field
                        // as the #undef marker (if it is zero, we treat the whole inline
                        // struct as #undef). However, we do not zero-initialize the whole
                        // struct, so the non-pointer parts of the inline allocation may
                        // be arbitrary, but still need to compare egal (because all #undef)
                        // representations are egal. Because of this, we cannot bitscompare
                        // them.
                        // TODO: Consider zero-initializing the whole struct.
                        isbitsegal = 0;
                    }
                    if (!zeroinit)
                        zeroinit = ((jl_datatype_t*)layout_fld)->zeroinit;
                    npointers += fld_npointers;
                    ntagged += ((jl_datatype_t*)layout_fld)->layout->ntaggedwords;
                }
            }
            else if (jl_is_tagged_uniontype(fld)) {
                // stored as a single tagged word; #undef is the zero word
                fsz = sizeof(void*);
                al = fsz;
                desc[i].isptr = 0;
                zeroinit = 1;
                npointers++;
                ntagged++;
                // TODO: bits-comparable when every reference component is pointer-egal
                isbitsegal = 0;
            }
            else {
                fsz = sizeof(void*);
                al = fsz;
                if (al > MAX_ALIGN)
                    al = MAX_ALIGN;
                desc[i].isptr = 1;
                zeroinit = 1;
                npointers++;
                if (!jl_pointer_egal(fld)) {
                    isbitsegal = 0;
                }
            }
            if (isatomic && fsz > MAX_ATOMIC_SIZE)
                needlock = 1;
            if (isatomic && fsz <= MAX_ATOMIC_SIZE)
                al = fsz = next_power_of_two(fsz);
            if (al != 0) {
                size_t alsz = LLT_ALIGN(sz, al);
                if (alsz != sz)
                    haspadding = 1;
                sz = alsz;
                if (al > alignm)
                    alignm = al;
            }
            homogeneous &= firstty == fld;
            desc[i].offset = sz;
            desc[i].size = fsz;
            if (__unlikely(max_offset - sz < fsz))
                throw_ovf(should_malloc, desc, st, sz);
            sz += fsz;
        }
        if (needlock) {
            size_t offset = LLT_ALIGN(sizeof(jl_mutex_t), alignm);
            for (i = 0; i < nfields; i++) {
                desc[i].offset += offset;
            }
            if (__unlikely(max_offset - sz < offset))
                throw_ovf(should_malloc, desc, st, sz);
            sz += offset;
            haspadding = 1;
        }
        if (homogeneous && jl_is_tuple_type(st)) {
            // Some tuples become LLVM vectors with stronger alignment than what was calculated above.
            unsigned al = jl_special_vector_alignment(nfields, firstty);
            assert(al % alignm == 0);
            if (al > alignm)
                alignm = al;
        }
        if (LLT_ALIGN(sz, alignm) > sz) {
            haspadding = 1;
            sz = LLT_ALIGN(sz, alignm);
        }
        size_t structsz = hidden_struct_size(st);
        if (structsz) {
            // include the C-only fields after the Julia-visible ones
            assert(structsz >= sz && structsz % alignm == 0);
            haspadding |= structsz > sz;
            sz = structsz;
        }

        if (alignm > UINT16_MAX)
            jl_errorf("alignment out of bounds");

        if (should_malloc && npointers)
            pointers = (uint32_t*)malloc_s(npointers * sizeof(uint32_t));
        else
            pointers = (uint32_t*)alloca(npointers * sizeof(uint32_t));
        size_t ptr_i = 0;
        for (i = 0; i < nfields; i++) {
            jl_value_t *fld = jl_field_type(st, i);
            jl_value_t *layout_fld = normalize_typeofbottom_layout_alias(fld);
            uint32_t offset = desc[i].offset / sizeof(jl_value_t**);
            if (desc[i].isptr)
                pointers[ptr_i++] = offset;
            else if (jl_is_datatype(layout_fld)) {
                const jl_datatype_layout_t *fld_layout = ((jl_datatype_t*)layout_fld)->layout;
                uint32_t j;
                for (j = 0; j < fld_layout->npointers; j++) {
                    pointers[ptr_i++] = offset + jl_ptr_offset((jl_datatype_t*)layout_fld, j);
                }
            }
            else if (jl_is_tagged_uniontype(fld)) {
                pointers[ptr_i++] = offset;
            }
        }
        assert(ptr_i == npointers);

        st->layout = jl_get_layout(sz, nfields, npointers, ntagged, alignm, haspadding, isbitsegal, 0, 0, desc, pointers);
        if (should_malloc) {
            free(desc);
            if (npointers)
                free(pointers);
        }
        st->zeroinit = zeroinit;
    }
    // now finish deciding if this instantiation qualifies for special properties
    assert(!isbitstype || st->layout->npointers == 0); // the definition of isbits
    st->isbitstype = isbitstype;
    st->ismutationfree = ismutationfree;
    st->isidentityfree = isidentityfree;
    jl_maybe_allocate_singleton_instance(st);
    return;
}

// Process field attributes (atomic, const) from fattrs svec
// Sets *atomicfields_out and *constfields_out
// If validate is true, performs type checking and bounds validation (may throw)
// All validation that can throw is done before any allocation, so no cleanup is needed
static void jl_process_field_attrs(jl_svec_t *fattrs, jl_svec_t *fnames, int mutabl, int validate,
                                   uint32_t **atomicfields_out, uint32_t **constfields_out)
{
    uint32_t *atomicfields = NULL;
    uint32_t *constfields = NULL;
    size_t nfields = jl_svec_len(fnames);

    if (validate) {
        for (size_t i = 0; i + 1 < jl_svec_len(fattrs); i += 2) {
            jl_value_t *fldi = jl_svecref(fattrs, i);
            jl_value_t *attr = jl_svecref(fattrs, i + 1);
            JL_TYPECHK(typeassert, long, fldi);
            JL_TYPECHK(typeassert, symbol, attr);
            size_t fldn = jl_unbox_long(fldi);
            if (fldn < 1 || fldn > nfields)
                jl_errorf("invalid field attribute %lld", (long long)fldn);
            if ((jl_sym_t*)attr == jl_atomic_sym || (jl_sym_t*)attr == jl_const_sym) {
                if (!mutabl)
                    jl_errorf("invalid field attribute %s for immutable struct", jl_symbol_name((jl_sym_t*)attr));
            }
            else {
                jl_errorf("invalid field attribute %s", jl_symbol_name((jl_sym_t*)attr));
            }
        }
    }

    for (size_t i = 0; i + 1 < jl_svec_len(fattrs); i += 2) {
        size_t fldn = jl_unbox_long(jl_svecref(fattrs, i)) - 1;
        jl_sym_t *attr = (jl_sym_t*)jl_svecref(fattrs, i + 1);

        if (attr == jl_atomic_sym) {
            if (atomicfields == NULL) {
                size_t nb = (nfields + 31) / 32 * sizeof(uint32_t);
                atomicfields = (uint32_t*)malloc_s(nb);
                memset(atomicfields, 0, nb);
            }
            atomicfields[fldn / 32] |= 1 << (fldn % 32);
        }
        else if (attr == jl_const_sym) {
            if (constfields == NULL) {
                size_t nb = (nfields + 31) / 32 * sizeof(uint32_t);
                constfields = (uint32_t*)malloc_s(nb);
                memset(constfields, 0, nb);
            }
            constfields[fldn / 32] |= 1 << (fldn % 32);
        }
    }

    *atomicfields_out = atomicfields;
    *constfields_out = constfields;
}

// Create UnionAll wrapper chain for parametric types
// wrapper should initially point to the DataType, will be updated to final wrapper
// Caller must handle GC rooting of wrapper across this call
static void jl_setup_type_wrapper(jl_typename_t *tn, jl_svec_t *parameters, jl_value_t **wrapper) JL_CANSAFEPOINT
{
    jl_gc_write(tn, tn->wrapper, jl_value_t, *wrapper);
    int np = jl_svec_len(parameters);
    for (int i = np - 1; i >= 0; i--) {
        *wrapper = jl_new_unionall((jl_tvar_t*)jl_svecref(parameters, i), *wrapper);
        jl_gc_write(tn, tn->wrapper, jl_value_t, *wrapper);
    }
}

JL_DLLEXPORT jl_datatype_t *jl_new_datatype(
        jl_sym_t *name,
        jl_module_t *module,
        jl_datatype_t *super,
        jl_svec_t *parameters,
        jl_svec_t *fnames,
        jl_svec_t *ftypes,
        jl_svec_t *fattrs,
        int abstract, int mutabl,
        int ninitialized)
{
    jl_datatype_t *t = NULL;
    jl_typename_t *tn = NULL;
    JL_GC_PUSH2(&t, &tn);

    assert(parameters && fnames);

    // init enough before possibly calling jl_new_typename_in
    t = jl_new_uninitialized_datatype();
    jl_gc_write_atomic(t, t->super, jl_datatype_t, super, relaxed);
    jl_gc_write(t, t->parameters, jl_svec_t, parameters);
    jl_gc_write(t, t->types, jl_svec_t, ftypes);

    t->name = NULL;
    if (jl_is_typename(name)) {
        // This code-path is used by the Serialization module to bypass normal expectations
        tn = (jl_typename_t*)name;
        tn->abstract = abstract;
        tn->mutabl = mutabl;
    }
    else {
        tn = jl_new_typename_in((jl_sym_t*)name, module, abstract, mutabl);
    }
    jl_gc_write(t, t->name, jl_typename_t, tn);
    jl_gc_write(t->name, t->name->names, jl_svec_t, fnames);
    tn->n_uninitialized = jl_svec_len(fnames) - ninitialized;

    uint32_t *atomicfields = NULL;
    uint32_t *constfields = NULL;
    jl_process_field_attrs(fattrs, fnames, mutabl, 1, &atomicfields, &constfields);
    tn->atomicfields = atomicfields;
    tn->constfields = constfields;

    if (t->name->wrapper == NULL) {
        jl_value_t *wrapper = (jl_value_t*)t;
        jl_setup_type_wrapper(tn, parameters, &wrapper);
        if (!mutabl && !abstract && ftypes != NULL)
            tn->mayinlinealloc = 1;
    }
    jl_precompute_memoized_dt(t, 0);

    if (!abstract && t->types != NULL)
        jl_compute_field_offsets(t);

    JL_GC_POP();
    return t;
}

JL_DLLEXPORT jl_datatype_t *jl_new_primitivetype(jl_value_t *name, jl_module_t *module,
                                                 jl_datatype_t *super,
                                                 jl_svec_t *parameters, size_t nbits)
{
    jl_datatype_t *bt = jl_new_datatype((jl_sym_t*)name, module, super, parameters,
                                        jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 0, 0);
    uint32_t nbytes = (nbits + 7) / 8;
    uint32_t alignm = next_power_of_two(nbytes);
# if defined(_CPU_X86_) && !defined(_OS_WINDOWS_)
    // datalayout strings are often weird: on 64-bit they usually follow fairly simple rules,
    // but on x86 32 bit platforms, sometimes 5 to 8 byte types are
    // 32-bit aligned even though the MAX_ALIGN (for types 9+ bytes) is 16
    // (except for f80 which is align 4 on Mingw, Linux, and BSDs--but align 16 on MSVC and Darwin)
    // https://llvm.org/doxygen/ARMTargetMachine_8cpp.html#adb29b487708f0dc2a940345b68649270
    // https://llvm.org/doxygen/AArch64TargetMachine_8cpp.html#a003a58caf135efbf7273c5ed84e700d7
    // https://llvm.org/doxygen/X86TargetMachine_8cpp.html#aefdbcd6131ef195da070cef7fdaf0532
    // 32-bit alignment is weird
    if (alignm == 8)
        alignm = 4;
# endif
    if (alignm > MAX_ALIGN)
        alignm = MAX_ALIGN;
    // memoize isprimitivetype, since it is much easier than checking
    // (dta->name->names == svec() && dta->layout && dta->layout->size != 0)
    // and we easily have a free bit for it in the DataType flags
    bt->isprimitivetype = 1;
    bt->ismutationfree = 1;
    bt->isidentityfree = 1;
    bt->isbitstype = (parameters == jl_emptysvec);
    // Round the value bytes up to a multiple of the alignment, so that `Core.sizeof`
    // is the allocation size; the trailing bytes are padding. Up to 64 bits this is
    // how C lays out `_BitInt(N)`.
    uint32_t size = LLT_ALIGN(nbytes, alignm);
    uint8_t unused_bits = (uint8_t)(size * 8 - nbits);
    bt->layout = jl_get_layout(size, 0, 0, 0, alignm, unused_bits != 0, 1, 0, unused_bits, NULL, NULL);
    bt->instance = NULL;
    return bt;
}

JL_DLLEXPORT jl_datatype_t * jl_new_foreign_type(jl_sym_t *name,
                                                 jl_module_t *module,
                                                 jl_datatype_t *super,
                                                 jl_markfunc_t markfunc,
                                                 jl_sweepfunc_t sweepfunc,
                                                 int haspointers,
                                                 int large)
{
    jl_datatype_t *bt = jl_new_datatype(name, module, super,
      jl_emptysvec, jl_emptysvec, jl_emptysvec, jl_emptysvec, 0, 1, 0);
    jl_datatype_layout_t *layout = (jl_datatype_layout_t *)
      jl_gc_perm_alloc(sizeof(jl_datatype_layout_t) + sizeof(jl_fielddescdyn_t),
        0, 4, 0);
    layout->size = large ? GC_MAX_SZCLASS+1 : 0;
    layout->nfields = 0;
    layout->alignment = sizeof(void *);
    layout->npointers = haspointers;
    layout->ntaggedwords = 0;
    layout->flags.haspadding = 1;
    layout->flags.isbitsegal = 0;
    layout->flags.fielddesc_type = JL_FIELDDESC_FOREIGN;
    layout->flags.unused_bits = 0;
    layout->flags.arrayelem_isboxed = 0;
    layout->flags.arrayelem_isunion = 0;
    layout->flags.arrayelem_istagged = 0;
    layout->flags.arrayelem_isatomic = 0;
    layout->flags.arrayelem_islocked = 0;
    jl_fielddescdyn_t * desc =
      (jl_fielddescdyn_t *) ((char *)layout + sizeof(*layout));
    desc->markfunc = markfunc;
    desc->sweepfunc = sweepfunc;
    bt->layout = layout;
    bt->name->hiddenfields = 1; // allocated by their own code
    jl_gc_write(bt, bt->instance, jl_value_t, NULL);
    return bt;
}

JL_DLLEXPORT int jl_reinit_foreign_type(jl_datatype_t *dt,
                                        jl_markfunc_t markfunc,
                                        jl_sweepfunc_t sweepfunc)
{
    if (!jl_is_foreign_type(dt))
        return 0;
    const jl_datatype_layout_t *layout = dt->layout;
    jl_fielddescdyn_t * desc =
      (jl_fielddescdyn_t *) ((char *)layout + sizeof(*layout));
    if (desc->markfunc != markfunc) {
        assert(!desc->markfunc);
        desc->markfunc = markfunc;
    }
    if (desc->sweepfunc != sweepfunc) {
        assert(!desc->sweepfunc);
        desc->sweepfunc = sweepfunc;
    }
    return 1;
}

JL_DLLEXPORT int jl_is_foreign_type(jl_datatype_t *dt)
{
    return jl_is_datatype(dt) && dt->layout && dt->layout->flags.fielddesc_type == JL_FIELDDESC_FOREIGN;
}

// bits constructors ----------------------------------------------------------

#if MAX_ATOMIC_SIZE > MAX_POINTERATOMIC_SIZE
#error MAX_ATOMIC_SIZE too large
#endif
#if MAX_ATOMIC_SIZE >= 16 && !defined(_P64)
#error 12 byte GC pool size alignment unimplemented for 32-bit
#endif
#if MAX_POINTERATOMIC_SIZE > 16
#error MAX_POINTERATOMIC_SIZE too large
#endif
#if BYTE_ORDER != LITTLE_ENDIAN
#error using masks for atomics (instead of memcpy like nb == 16) assumes little endian
#endif

#if MAX_POINTERATOMIC_SIZE >= 16
typedef struct _jl_uint128_t {
    alignas(16) uint64_t a;
    uint64_t b;
} jl_uint128_t;
#endif

static inline uint32_t zext_read32(const jl_value_t *x, size_t nb) JL_NOTSAFEPOINT
{
    uint32_t y = *(uint32_t*)x;
    if (nb == 4)
        return y;
    else // if (nb == 3)
        return 0xffffffu & y;
}

#if MAX_POINTERATOMIC_SIZE >= 8
static inline uint64_t zext_read64(const jl_value_t *x, size_t nb) JL_NOTSAFEPOINT
{
    uint64_t y = *(uint64_t*)x;
    if (nb == 8)
        return y;
    else if (nb == 7)
        return 0xffffffffffffffu & y;
    else if (nb == 6)
        return 0xffffffffffffu & y;
    else // if (nb == 5)
        return 0xffffffffffu & y;
}
#endif

#if MAX_POINTERATOMIC_SIZE >= 16
static inline jl_uint128_t zext_read128(const jl_value_t *x, size_t nb) JL_NOTSAFEPOINT
{
    jl_uint128_t y = {0};
    if (nb == 16)
        y = *(jl_uint128_t*)x;
    else
        memcpy(&y, x, nb);
    return y;
}
static void assign_uint128(jl_value_t *v, jl_uint128_t x, size_t nb) JL_NOTSAFEPOINT
{
    memcpy(v, &x, nb);
}
#endif

JL_DLLEXPORT jl_value_t *jl_new_bits(jl_value_t *dt, const void *data)
{
    // data may not have the alignment required by the size
    // but will always have the alignment required by the datatype
    assert(jl_is_datatype(dt));
    jl_datatype_t *bt = (jl_datatype_t*)dt;
    // some types have special pools to minimize allocations
    switch(bt->smalltag) {
    case jl_bool_tag: return (1 & *(int8_t*)data) ? jl_true : jl_false;
    case jl_uint8_tag: return jl_box_uint8(*(uint8_t*)data);
    case jl_int64_tag: return jl_box_int64(*(int64_t*)data);
    case jl_int32_tag: return jl_box_int32(*(int32_t*)data);
    case jl_int8_tag: return jl_box_int8(*(int8_t*)data);
    case jl_int16_tag: return jl_box_int16(*(int16_t*)data);
    case jl_uint64_tag: return jl_box_uint64(*(uint64_t*)data);
    case jl_uint32_tag: return jl_box_uint32(*(uint32_t*)data);
    case jl_uint16_tag: return jl_box_uint16(*(uint16_t*)data);
    case jl_char_tag: return jl_box_char(*(uint32_t*)data);
    case jl_ssavalue_tag: return jl_box_ssavalue(*(size_t*)data);
    case jl_slotnumber_tag: return jl_box_slotnumber(*(size_t*)data);
   }

    size_t nb = jl_datatype_size(bt);
    if (nb == 0)
        return jl_new_struct_uninit(bt); // returns bt->instance
    jl_task_t *ct = jl_current_task;
    jl_value_t *v = jl_gc_alloc(ct->ptls, nb, bt);
    if (bt->smalltag)
        jl_set_typetagof(v, bt->smalltag, 0);
    // TODO: make this a memmove_refs if relevant
    memcpy(jl_assume_aligned(v, sizeof(void*)), data, nb);
    return v;
}

JL_DLLEXPORT jl_value_t *jl_atomic_new_bits(jl_value_t *dt, const char *data)
{
    // data must have the required alignment for an atomic of the given size
    assert(jl_is_datatype(dt));
    jl_datatype_t *bt = (jl_datatype_t*)dt;
    // some types have special pools to minimize allocations
    switch(bt->smalltag) {
    case 0: break;
    case jl_bool_tag:           return (1 & jl_atomic_load((_Atomic(int8_t)*)data)) ? jl_true : jl_false;
    case jl_uint8_tag:          return jl_box_uint8(jl_atomic_load((_Atomic(uint8_t)*)data));
    case jl_int64_tag:          return jl_box_int64(jl_atomic_load((_Atomic(int64_t)*)data));
    case jl_int32_tag:          return jl_box_int32(jl_atomic_load((_Atomic(int32_t)*)data));
    case jl_int8_tag:           return jl_box_int8(jl_atomic_load((_Atomic(int8_t)*)data));
    case jl_int16_tag:          return jl_box_int16(jl_atomic_load((_Atomic(int16_t)*)data));
    case jl_uint64_tag:         return jl_box_uint64(jl_atomic_load((_Atomic(uint64_t)*)data));
    case jl_uint32_tag:         return jl_box_uint32(jl_atomic_load((_Atomic(uint32_t)*)data));
    case jl_uint16_tag:         return jl_box_uint16(jl_atomic_load((_Atomic(uint16_t)*)data));
    case jl_char_tag:           return jl_box_char(jl_atomic_load((_Atomic(uint32_t)*)data));
    case jl_ssavalue_tag:       return jl_box_ssavalue(jl_atomic_load((_Atomic(size_t)*)data));
    case jl_slotnumber_tag:     return jl_box_slotnumber(jl_atomic_load((_Atomic(size_t)*)data));
    }

    size_t nb = jl_datatype_size(bt);
    if (nb == 0)
        return jl_new_struct_uninit(bt); // returns bt->instance
    jl_task_t *ct = jl_current_task;
    jl_value_t *v = jl_gc_alloc(ct->ptls, nb, bt);
    if (bt->smalltag)
        jl_set_typetagof(v, bt->smalltag, 0);
    // data is aligned to the power of two,
    // we will write too much of v, but the padding should exist
    if (nb == 1)
        *(uint8_t*) v = jl_atomic_load((_Atomic(uint8_t)*)data);
    else if (nb <= 2)
        *(uint16_t*)v = jl_atomic_load((_Atomic(uint16_t)*)data);
    else if (nb <= 4)
        *(uint32_t*)v = jl_atomic_load((_Atomic(uint32_t)*)data);
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8)
        *(uint64_t*)v = jl_atomic_load((_Atomic(uint64_t)*)data);
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 12)
        assign_uint128(v, jl_atomic_load((_Atomic(jl_uint128_t)*)data), 12);
    else if (nb <= 16)
        *(jl_uint128_t*)v = jl_atomic_load((_Atomic(jl_uint128_t)*)data);
#endif
    else
        abort();
    return v;
}

JL_DLLEXPORT void jl_atomic_store_bits(char *dst, const jl_value_t *src, int nb)
{
    // dst must have the required alignment for an atomic of the given size
    // src must be aligned by the GC
    // we may therefore read too much from src, but will zero the excess bits
    // before the store (so that we can get faster cmpswap later)
    if (nb == 0)
        ;
    else if (nb == 1)
        jl_atomic_store((_Atomic(uint8_t)*)dst, *(uint8_t*)src);
    else if (nb == 2)
        jl_atomic_store((_Atomic(uint16_t)*)dst, *(uint16_t*)src);
    else if (nb <= 4)
        jl_atomic_store((_Atomic(uint32_t)*)dst, zext_read32(src, nb));
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8)
        jl_atomic_store((_Atomic(uint64_t)*)dst, zext_read64(src, nb));
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 16)
        jl_atomic_store((_Atomic(jl_uint128_t)*)dst, zext_read128(src, nb));
#endif
    else
        abort();
}

static void atomic_swap_bits_into(jl_value_t *y, char *dst, const jl_value_t *src, int nb) JL_NOTSAFEPOINT
{
    // dst must have the required alignment for an atomic of the given size
    if (nb == 1)
        *(uint8_t*)y = jl_atomic_exchange((_Atomic(uint8_t)*)dst, *(uint8_t*)src);
    else if (nb == 2)
        *(uint16_t*)y = jl_atomic_exchange((_Atomic(uint16_t)*)dst, *(uint16_t*)src);
    else if (nb <= 4)
        *(uint32_t*)y = jl_atomic_exchange((_Atomic(uint32_t)*)dst, zext_read32(src, nb));
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8)
        *(uint64_t*)y = jl_atomic_exchange((_Atomic(uint64_t)*)dst, zext_read64(src, nb));
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 12)
        assign_uint128(y, jl_atomic_exchange((_Atomic(jl_uint128_t)*)dst, zext_read128(src, nb)), 12);
    else if (nb <= 16)
        *(jl_uint128_t*)y = jl_atomic_exchange((_Atomic(jl_uint128_t)*)dst, zext_read128(src, nb));
#endif
    else
        abort();
}

JL_DLLEXPORT jl_value_t *jl_atomic_swap_bits(jl_value_t *dt, char *dst, const jl_value_t *src, int nb)
{
    // dst must have the required alignment for an atomic of the given size
    assert(jl_is_datatype(dt));
    jl_datatype_t *bt = (jl_datatype_t*)dt;
    if (nb == 0)
        return jl_new_struct_uninit(bt); // returns bt->instance
    // some types have special pools to minimize allocations
    switch(bt->smalltag) {
    case jl_bool_tag:           return (1 & jl_atomic_exchange((_Atomic(int8_t)*)dst, 1 & *(int8_t*)src)) ? jl_true : jl_false;
    case jl_uint8_tag:          return jl_box_uint8(jl_atomic_exchange((_Atomic(uint8_t)*)dst, *(int8_t*)src));
    case jl_int64_tag:          return jl_box_int64(jl_atomic_exchange((_Atomic(int64_t)*)dst, *(int64_t*)src));
    case jl_int32_tag:          return jl_box_int32(jl_atomic_exchange((_Atomic(int32_t)*)dst, *(int32_t*)src));
    case jl_int8_tag:           return jl_box_int8(jl_atomic_exchange((_Atomic(int8_t)*)dst, *(int8_t*)src));
    case jl_int16_tag:          return jl_box_int16(jl_atomic_exchange((_Atomic(int16_t)*)dst, *(int16_t*)src));
    case jl_uint64_tag:         return jl_box_uint64(jl_atomic_exchange((_Atomic(uint64_t)*)dst, *(uint64_t*)src));
    case jl_uint32_tag:         return jl_box_uint32(jl_atomic_exchange((_Atomic(uint32_t)*)dst, *(uint32_t*)src));
    case jl_uint16_tag:         return jl_box_uint16(jl_atomic_exchange((_Atomic(uint16_t)*)dst, *(uint16_t*)src));
    case jl_char_tag:           return jl_box_char(jl_atomic_exchange((_Atomic(uint32_t)*)dst, *(uint32_t*)src));
    case jl_ssavalue_tag:       return jl_box_ssavalue(jl_atomic_exchange((_Atomic(size_t)*)dst, *(size_t*)src));
    case jl_slotnumber_tag:     return jl_box_slotnumber(jl_atomic_exchange((_Atomic(size_t)*)dst, *(size_t*)src));
    }

    jl_task_t *ct = jl_current_task;
    jl_value_t *v = jl_gc_alloc(ct->ptls, jl_datatype_size(bt), bt);
    if (bt->smalltag)
        jl_set_typetagof(v, bt->smalltag, 0);
    atomic_swap_bits_into(v, dst, src, nb);
    return v;
}

JL_DLLEXPORT int jl_atomic_bool_cmpswap_bits(char *dst, const jl_value_t *expected, const jl_value_t *src, int nb)
{
    // dst must have the required alignment for an atomic of the given size
    // n.b.: this can spuriously fail if there are padding bits, the caller should deal with that
    int success;
    if (nb == 0) {
        success = 1;
    }
    else if (nb == 1) {
        uint8_t y = *(uint8_t*)expected;
        success = jl_atomic_cmpswap((_Atomic(uint8_t)*)dst, &y, *(uint8_t*)src);
    }
    else if (nb == 2) {
        uint16_t y = *(uint16_t*)expected;
        success = jl_atomic_cmpswap((_Atomic(uint16_t)*)dst, &y, *(uint16_t*)src);
    }
    else if (nb <= 4) {
        uint32_t y = zext_read32(expected, nb);
        uint32_t z = zext_read32(src, nb);
        success = jl_atomic_cmpswap((_Atomic(uint32_t)*)dst, &y, z);
    }
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8) {
        uint64_t y = zext_read64(expected, nb);
        uint64_t z = zext_read64(src, nb);
        success = jl_atomic_cmpswap((_Atomic(uint64_t)*)dst, &y, z);
    }
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 16) {
        jl_uint128_t y = zext_read128(expected, nb);
        jl_uint128_t z = zext_read128(src, nb);
        success = jl_atomic_cmpswap((_Atomic(jl_uint128_t)*)dst, &y, z);
    }
#endif
    else {
        abort();
    }
    return success;
}

JL_DLLEXPORT int jl_atomic_cmpswap_bits(jl_datatype_t *dt, jl_value_t *y /* NEW pre-allocated output */, char *dst, const jl_value_t *expected, const jl_value_t *src, int nb)
{
    // dst must have the required alignment for an atomic of the given size
    // n.b.: this does not spuriously fail if there are padding bits
    int success;
    jl_datatype_t *et = (jl_datatype_t*)jl_typeof(expected);
    if (nb == 0) {
        success = (dt == et);
    }
    else if (nb == 1) {
        uint8_t *y8 = (uint8_t*)y;
        if (dt == et) {
            *y8 = *(uint8_t*)expected;
            uint8_t z8 = *(uint8_t*)src;
            while (1) {
                success = jl_atomic_cmpswap((_Atomic(uint8_t)*)dst, y8, z8);
                // A failure leaves the current bytes in `y`. If they differ from
                // `expected` only in padding bits, the values are `===`: retry with
                // them, here and for the larger sizes below.
                if (success || (dt->layout->flags.isbitsegal && !dt->layout->flags.haspadding) || !jl_egal__bits(y, expected, dt))
                    break;
            }
        }
        else {
            *y8 = jl_atomic_load((_Atomic(uint8_t)*)dst);
            success = 0;
        }
    }
    else if (nb == 2) {
        uint16_t *y16 = (uint16_t*)y;
        if (dt == et) {
            *y16 = *(uint16_t*)expected;
            uint16_t z16 = *(uint16_t*)src;
            while (1) {
                success = jl_atomic_cmpswap((_Atomic(uint16_t)*)dst, y16, z16);
                if (success || (dt->layout->flags.isbitsegal && !dt->layout->flags.haspadding) || !jl_egal__bits(y, expected, dt))
                    break;
            }
        }
        else {
            *y16 = jl_atomic_load((_Atomic(uint16_t)*)dst);
            success = 0;
        }
    }
    else if (nb <= 4) {
        uint32_t *y32 = (uint32_t*)y;
        if (dt == et) {
            *y32 = zext_read32(expected, nb);
            uint32_t z32 = zext_read32(src, nb);
            while (1) {
                success = jl_atomic_cmpswap((_Atomic(uint32_t)*)dst, y32, z32);
                if (success || (dt->layout->flags.isbitsegal && !dt->layout->flags.haspadding) || !jl_egal__bits(y, expected, dt))
                    break;
            }
        }
        else {
            *y32 = jl_atomic_load((_Atomic(uint32_t)*)dst);
            success = 0;
        }
    }
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8) {
        uint64_t *y64 = (uint64_t*)y;
        if (dt == et) {
            *y64 = zext_read64(expected, nb);
            uint64_t z64 = zext_read64(src, nb);
            while (1) {
                success = jl_atomic_cmpswap((_Atomic(uint64_t)*)dst, y64, z64);
                if (success || (dt->layout->flags.isbitsegal && !dt->layout->flags.haspadding) || !jl_egal__bits(y, expected, dt))
                    break;
            }
        }
        else {
            *y64 = jl_atomic_load((_Atomic(uint64_t)*)dst);
            success = 0;
        }
    }
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 16) {
        if (dt == et) {
            jl_uint128_t y128 = zext_read128(expected, nb);
            jl_uint128_t z128 = zext_read128(src, nb);
            while (1) {
                success = jl_atomic_cmpswap((_Atomic(jl_uint128_t)*)dst, &y128, z128);
                assign_uint128(y, y128, nb);
                if (success || (dt->layout->flags.isbitsegal && !dt->layout->flags.haspadding) || !jl_egal__bits(y, expected, dt)) {
                    break;
                }
            }
        }
        else {
            assign_uint128(y, jl_atomic_load((_Atomic(jl_uint128_t)*)dst), nb);
            success = 0;
        }
    }
#endif
    else {
        abort();
    }
    return success;
}

JL_DLLEXPORT int jl_atomic_storeonce_bits(jl_datatype_t *dt, char *dst, const jl_value_t *src, int nb)
{
    // dst must have the required alignment for an atomic of the given size
    // n.b.: this does not spuriously fail
    // n.b.: hasptr == 1 therefore nb >= sizeof(void*), because ((jl_datatype_t*)ty)->layout->has_ptr >= 0
    int success;
#ifndef _P64
    if (nb <= 4) {
        uint32_t y32 = 0;
        uint32_t z32 = zext_read32(src, nb);
        success = jl_atomic_cmpswap((_Atomic(uint32_t)*)dst, &y32, z32);
    }
#if MAX_POINTERATOMIC_SIZE >= 8
    else if (nb <= 8) {
        uint64_t y64 = 0;
        uint64_t z64 = zext_read64(src, nb);
        while (1) {
            success = jl_atomic_cmpswap((_Atomic(uint64_t)*)dst, &y64, z64);
            if (success || undefref_check(dt, (jl_value_t*)&y64) != NULL)
                break;
        }
    }
#endif
#else
    if (nb <= 8) {
        uint64_t y64 = 0;
        uint64_t z64 = zext_read64(src, nb);
        success = jl_atomic_cmpswap((_Atomic(uint64_t)*)dst, &y64, z64);
    }
#endif
#if MAX_POINTERATOMIC_SIZE >= 16
    else if (nb <= 16) {
        jl_uint128_t y128 = {0};
        jl_uint128_t z128 = zext_read128(src, nb);
        while (1) {
            success = jl_atomic_cmpswap((_Atomic(jl_uint128_t)*)dst, &y128, z128);
            if (success || undefref_check(dt, (jl_value_t*)&y128) != NULL)
                break;
        }
    }
#endif
    else {
        abort();
    }
    return success;
}

#define PERMBOXN_FUNC(nb)                                                  \
    extern jl_value_t *jl_permbox##nb(jl_datatype_t *t, uintptr_t tag, uint##nb##_t x) JL_NOTSAFEPOINT \
    {   /* n.b. t must be a concrete isbits datatype of the right size */               \
        jl_task_t *ct = jl_current_task;                                                \
        jl_value_t *v = jl_gc_permobj(ct->ptls, LLT_ALIGN(sizeof(uint##nb##_t), sizeof(void*)), t, 0); \
        assert(tag);                                                                    \
        jl_set_typetagof(v, tag, GC_PERM_BITS);                                         \
        *(uint##nb##_t*)jl_data_ptr(v) = x;                                             \
        return v;                                                                       \
    }
PERMBOXN_FUNC(8)
PERMBOXN_FUNC(16)
PERMBOXN_FUNC(32)
PERMBOXN_FUNC(64)

#define UNBOX_FUNC(j_type,c_type)                                       \
    JL_DLLEXPORT c_type jl_unbox_##j_type(jl_value_t *v) JL_NOTSAFEPOINT\
    {                                                                   \
        assert(jl_is_primitivetype(jl_typeof(v)));                      \
        assert(jl_datatype_size(jl_typeof(v)) == sizeof(c_type));       \
        return *(c_type*)jl_data_ptr(v);                                \
    }
UNBOX_FUNC(int8,   int8_t)
UNBOX_FUNC(uint8,  uint8_t)
UNBOX_FUNC(int16,  int16_t)
UNBOX_FUNC(uint16, uint16_t)
UNBOX_FUNC(int32,  int32_t)
UNBOX_FUNC(uint32, uint32_t)
UNBOX_FUNC(int64,  int64_t)
UNBOX_FUNC(uint64, uint64_t)
UNBOX_FUNC(bool,   int8_t)
UNBOX_FUNC(float32, float)
UNBOX_FUNC(float64, double)
UNBOX_FUNC(voidpointer, void*)
UNBOX_FUNC(uint8pointer, uint8_t*)

#define BOX_FUNC(typ,c_type,pfx)                                        \
    JL_DLLEXPORT jl_value_t *pfx##_##typ(c_type x)                      \
    {                                                                   \
        jl_task_t *ct = jl_current_task;                                \
        jl_value_t *v = jl_gc_alloc(ct->ptls, LLT_ALIGN(sizeof(x), sizeof(void*)), \
                                    jl_##typ##_type);                   \
        *(c_type*)jl_data_ptr(v) = x;                                   \
        return v;                                                       \
    }
BOX_FUNC(float32, float,  jl_box)
BOX_FUNC(float64, double, jl_box)
BOX_FUNC(voidpointer, void*,  jl_box)
BOX_FUNC(uint8pointer, uint8_t*,  jl_box)

#define NBOX_C 1024


#define SIBOX_FUNC(typ,c_type)                                          \
    static jl_value_t *boxed_##typ##_cache[NBOX_C];                     \
    JL_DLLEXPORT jl_value_t *jl_box_##typ(c_type x)                     \
    {                                                                   \
        jl_task_t *ct = jl_current_task;                                \
        c_type idx = x+NBOX_C/2;                                        \
        if ((u##c_type)idx < (u##c_type)NBOX_C)                         \
            return boxed_##typ##_cache[idx];                            \
        jl_value_t *v = jl_gc_alloc(ct->ptls, LLT_ALIGN(sizeof(x), sizeof(void*)), \
                                    jl_##typ##_type);                   \
        jl_set_typetagof(v, jl_##typ##_tag, 0);                         \
        *(c_type*)jl_data_ptr(v) = x;                                   \
        return v;                                                       \
    }
#define UIBOX_FUNC(typ,c_type)                                          \
    static jl_value_t *boxed_##typ##_cache[NBOX_C];                     \
    JL_DLLEXPORT jl_value_t *jl_box_##typ(c_type x)                     \
    {                                                                   \
        jl_task_t *ct = jl_current_task;                                \
        if (x < NBOX_C)                                                 \
            return boxed_##typ##_cache[x];                              \
        jl_value_t *v = jl_gc_alloc(ct->ptls, LLT_ALIGN(sizeof(x), sizeof(void*)), \
                                    jl_##typ##_type);                   \
        jl_set_typetagof(v, jl_##typ##_tag, 0);                         \
        *(c_type*)jl_data_ptr(v) = x;                                   \
        return v;                                                       \
    }
SIBOX_FUNC(int16,  int16_t)
SIBOX_FUNC(int32,  int32_t)
UIBOX_FUNC(uint16, uint16_t)
UIBOX_FUNC(uint32, uint32_t)
UIBOX_FUNC(ssavalue, size_t)
UIBOX_FUNC(slotnumber, size_t)
SIBOX_FUNC(int64,  int64_t)
UIBOX_FUNC(uint64, uint64_t)

static jl_value_t *boxed_char_cache[128];
JL_DLLEXPORT jl_value_t *jl_box_char(uint32_t x)
{
    jl_task_t *ct = jl_current_task;
    uint32_t u = bswap_32(x);
    if (u < 128)
        return boxed_char_cache[(uint8_t)u];
    jl_value_t *v = jl_gc_alloc(ct->ptls, sizeof(void*), jl_char_type);
    jl_set_typetagof(v, jl_char_tag, 0);
    *(uint32_t*)jl_data_ptr(v) = x;
    return v;
}

JL_DLLEXPORT jl_value_t *jl_boxed_int8_cache[256];
JL_DLLEXPORT jl_value_t *jl_box_int8(int8_t x)
{
    return jl_boxed_int8_cache[(uint8_t)x];
}
JL_DLLEXPORT jl_value_t *jl_boxed_uint8_cache[256];
JL_DLLEXPORT jl_value_t *jl_box_uint8(uint8_t x)
{
    return jl_boxed_uint8_cache[x];
}

void jl_init_box_caches(void)
{
    int64_t i;
    for (i = 0; i < NBOX_C; i++) {
        boxed_int32_cache[i]  = jl_permbox32(jl_int32_type, jl_int32_tag, i-NBOX_C/2);
        boxed_int64_cache[i]  = jl_permbox64(jl_int64_type, jl_int64_tag, i-NBOX_C/2);
        boxed_uint16_cache[i] = jl_permbox16(jl_uint16_type, jl_uint16_tag, i);
        boxed_uint64_cache[i] = jl_permbox64(jl_uint64_type, jl_uint64_tag, i);
        boxed_uint32_cache[i] = jl_permbox32(jl_uint32_type, jl_uint32_tag, i);
        boxed_int16_cache[i]  = jl_permbox16(jl_int16_type, jl_int16_tag, i-NBOX_C/2);
#ifdef _P64
        boxed_ssavalue_cache[i] = jl_permbox64(jl_ssavalue_type, jl_ssavalue_tag, i);
        boxed_slotnumber_cache[i] = jl_permbox64(jl_slotnumber_type, jl_slotnumber_tag, i);
#else
        boxed_ssavalue_cache[i] = jl_permbox32(jl_ssavalue_type, jl_ssavalue_tag, i);
        boxed_slotnumber_cache[i] = jl_permbox32(jl_slotnumber_type, jl_slotnumber_tag, i);
#endif
    }
    for (i = 0; i < 128; i++) {
        boxed_char_cache[i] = jl_permbox32(jl_char_type, jl_char_tag, i << 24);
    }
    for (i = 0; i < 256; i++) {
        jl_boxed_uint8_cache[i] = jl_permbox8(jl_uint8_type, jl_uint8_tag, i);
        jl_boxed_int8_cache[i] = jl_permbox8(jl_int8_type, jl_int8_tag, i);
    }
}

JL_DLLEXPORT jl_value_t *jl_box_bool(int8_t x)
{
    if (x)
        return jl_true;
    return jl_false;
}

// struct constructors --------------------------------------------------------

// can the generic struct constructors (`new`) allocate an instance of `type`?
// (the conditions of `jl_is_generic_new_type`)
static void check_new_struct_type(jl_datatype_t *type)
{
    if (!jl_is_datatype(type) || !type->isconcretetype || type->layout == NULL)
        jl_type_error("new", (jl_value_t*)jl_datatype_type, (jl_value_t*)type);
    // only the runtime can allocate and initialize the data the fields do not describe
    if (type->name->hiddenfields)
        jl_errorf("new: %s has hidden fields and can only be allocated by the runtime",
                  jl_symbol_name(type->name->name));
    assert(!jl_is_layout_opaque(type->layout));
}

JL_DLLEXPORT jl_value_t *jl_new_struct(jl_datatype_t *type, ...) JL_ROOTED_VARARGS
{
    jl_task_t *ct = jl_current_task;
    check_new_struct_type(type);
    if (type->instance != NULL)
        return type->instance;
    va_list args;
    size_t i, nf = jl_datatype_nfields(type);
    va_start(args, type);
    jl_value_t *jv = jl_gc_alloc(ct->ptls, jl_datatype_size(type), type);
    if (type->smalltag) // TODO: move to callers?
        jl_set_typetagof(jv, type->smalltag, 0);
    if (nf > 0 && jl_field_offset(type, 0) != 0) {
        memset(jv, 0, jl_field_offset(type, 0));
    }
    for (i = 0; i < nf; i++) {
        set_nth_field(type, jv, i, va_arg(args, jl_value_t*), 0);
    }
    va_end(args);
    return jv;
}

JL_DLLEXPORT jl_value_t *jl_new_structv(jl_datatype_t *type, jl_value_t **args, uint32_t na)
{
    jl_task_t *ct = jl_current_task;
    check_new_struct_type(type);
    if (!jl_is_generic_new_nargs(type, na))
        jl_error("invalid struct allocation");
    for (size_t i = 0; i < na; i++) {
        jl_value_t *ft = jl_field_type_concrete(type, i);
        if (!jl_isa(args[i], ft))
            jl_type_error("new", ft, args[i]);
    }
    if (type->instance != NULL)
        return type->instance;
    jl_value_t *jv = jl_gc_alloc(ct->ptls, jl_datatype_size(type), type);
    if (type->smalltag) // TODO: do we need this?
        jl_set_typetagof(jv, type->smalltag, 0);
    if (jl_datatype_nfields(type) > 0) {
        if (jl_field_offset(type, 0) != 0) {
            memset(jl_data_ptr(jv), 0, jl_field_offset(type, 0));
        }
        JL_GC_PUSH1(&jv);
        for (size_t i = 0; i < na; i++) {
            set_nth_field(type, jv, i, args[i], 0);
        }
        if (na < jl_datatype_nfields(type)) {
            char *data = (char*)jl_data_ptr(jv);
            size_t offs = jl_field_offset(type, na);
            memset(data + offs, 0, jl_datatype_size(type) - offs);
        }
        JL_GC_POP();
    }
    return jv;
}

JL_DLLEXPORT jl_value_t *jl_new_structt(jl_datatype_t *type, jl_value_t *tup)
{
    jl_task_t *ct = jl_current_task;
    if (!jl_is_tuple(tup))
        jl_type_error("new", (jl_value_t*)jl_tuple_type, tup);
    check_new_struct_type(type);
    size_t nargs = jl_nfields(tup);
    size_t nf = jl_datatype_nfields(type);
    JL_NARGS(new, nf, nf);
    if (type->instance != NULL) {
        jl_datatype_t *tupt = (jl_datatype_t*)jl_typeof(tup);
        for (size_t i = 0; i < nargs; i++) {
            jl_value_t *ft = jl_field_type_concrete(type, i);
            jl_value_t *et = jl_field_type_concrete(tupt, i);
            assert(jl_is_concrete_type(ft) && jl_is_concrete_type(et));
            if (et != ft)
                jl_type_error("new", ft, jl_get_nth_field(tup, i));
        }
        return type->instance;
    }
    size_t size = jl_datatype_size(type);
    jl_value_t *jv = jl_gc_alloc(ct->ptls, size, type);
    if (type->smalltag) // TODO: do we need this?
        jl_set_typetagof(jv, type->smalltag, 0);
    if (nf == 0)
        return jv;
    jl_value_t *fi = NULL;
    if (type->zeroinit) {
        // if there are references, zero the space first to prevent the GC
        // from seeing uninitialized references during jl_get_nth_field and jl_isa,
        // which can allocate.
        memset(jl_data_ptr(jv), 0, size);
    }
    else if (jl_field_offset(type, 0) != 0) {
        memset(jl_data_ptr(jv), 0, jl_field_offset(type, 0));
    }
    JL_GC_PUSH2(&jv, &fi);
    for (size_t i = 0; i < nargs; i++) {
        jl_value_t *ft = jl_field_type_concrete(type, i);
        fi = jl_get_nth_field(tup, i);
        if (!jl_isa(fi, ft))
            jl_type_error("new", ft, fi);
        set_nth_field(type, jv, i, fi, 0);
    }
    JL_GC_POP();
    return jv;
}

JL_DLLEXPORT jl_value_t *jl_new_struct_uninit(jl_datatype_t *type)
{
    jl_task_t *ct = jl_current_task;
    check_new_struct_type(type);
    if (type->instance != NULL)
        return type->instance;
    size_t size = jl_datatype_size(type);
    jl_value_t *jv = jl_gc_alloc(ct->ptls, size, type);
    if (type->smalltag) // TODO: do we need this?
        jl_set_typetagof(jv, type->smalltag, 0);
    if (size > 0)
        memset(jl_data_ptr(jv), 0, size);
    return jv;
}

// field access ---------------------------------------------------------------

// TODO(jwn): these lock/unlock pairs must be full seq-cst fences
JL_DLLEXPORT void jl_lock_value(jl_mutex_t *v)
{
    JL_LOCK_NOGC(v);
}

JL_DLLEXPORT void jl_unlock_value(jl_mutex_t *v)
{
    JL_UNLOCK_NOGC(v);
}

JL_DLLEXPORT void jl_lock_field(jl_mutex_t *v)
{
    JL_LOCK_NOGC(v);
}

JL_DLLEXPORT void jl_unlock_field(jl_mutex_t *v)
{
    JL_UNLOCK_NOGC(v);
}

static inline char *lock(char *p, jl_value_t *parent, int needlock, enum atomic_kind isatomic) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_ENTER JL_NO_SAFEPOINT_ANALYSIS
{
    if (needlock) {
        if (isatomic == isatomic_object) {
            jl_lock_value((jl_mutex_t*)parent);
        }
        else {
            jl_lock_field((jl_mutex_t*)p);
            return p + LLT_ALIGN(sizeof(jl_mutex_t), JL_SMALL_BYTE_ALIGNMENT);
        }
    }
    return p;
}

static inline void unlock(char *p, jl_value_t *parent, int needlock, enum atomic_kind isatomic) JL_NOTSAFEPOINT JL_NOTSAFEPOINT_LEAVE JL_NO_SAFEPOINT_ANALYSIS
{
    if (needlock) {
        if (isatomic == isatomic_object) {
            jl_unlock_value((jl_mutex_t*)parent);
        }
        else {
            jl_unlock_field((jl_mutex_t*)p);
        }
    }
}

JL_DLLEXPORT int jl_field_index(jl_datatype_t *t, jl_sym_t *fld, int err)
{
    if (jl_is_namedtuple_type(t)) {
        jl_value_t *ns = jl_tparam0(t);
        if (jl_is_tuple(ns)) {
            size_t i, n = jl_nfields(ns);
            for (i = 0; i < n; i++) {
                if (jl_get_nth_field(ns, i) == (jl_value_t*)fld) {
                    return (int)i;
                }
            }
        }
    }
    else {
        jl_svec_t *fn = jl_field_names(t);
        size_t i, n = jl_svec_len(fn);
        for (i = 0; i < n; i++) {
            if (jl_svecref(fn, i) == (jl_value_t*)fld) {
                return (int)i;
            }
        }
    }
    if (err)
        jl_has_no_field_error(t, fld);
    return -1;
}

JL_DLLEXPORT jl_value_t *jl_get_nth_field(jl_value_t *v, size_t i)
{
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    if (i >= jl_datatype_nfields(st))
        jl_bounds_error_int(v, i + 1);
    size_t offs = jl_field_offset(st, i);
    if (jl_field_isptr(st, i)) {
        return jl_atomic_load_relaxed((_Atomic(jl_value_t*)*)((char*)v + offs));
    }
    jl_value_t *ty = jl_field_type_concrete(st, i);
    int isatomic = jl_field_isatomic(st, i);
    if (jl_is_uniontype(ty)) {
        if (jl_field_istagged(st, i)) {
            _Atomic(uintptr_t) *slot = (_Atomic(uintptr_t)*)((char*)v + offs);
            uintptr_t w = isatomic ? jl_atomic_load(slot) : jl_atomic_load_relaxed(slot);
            return jl_tagged_word_decode(ty, w); // NULL means #undef, checked by callers
        }
        assert(!isatomic);
        size_t fsz = jl_field_size(st, i);
        uint8_t sel = ((uint8_t*)v)[offs + fsz - 1];
        ty = jl_nth_union_component(ty, sel);
        jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
        if (jl_is_datatype_singleton((jl_datatype_t*)layout_ty))
            return ((jl_datatype_t*)layout_ty)->instance;
    }
    jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
    jl_value_t *r;
    size_t fsz = jl_datatype_size(layout_ty);
    int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
    if (isatomic && !needlock) {
        r = jl_atomic_new_bits(layout_ty, (char*)v + offs);
    }
    else if (needlock) {
        jl_task_t *ct = jl_current_task;
        r = jl_gc_alloc(ct->ptls, fsz, layout_ty);
        jl_lock_value((jl_mutex_t*)v);
        memcpy((char*)r, (char*)v + offs, fsz);
        jl_unlock_value((jl_mutex_t*)v);
    }
    else {
        // TODO: a finalizer here could make the isunion case not quite right
        r = jl_new_bits(layout_ty, (char*)v + offs);
    }
    return undefref_check((jl_datatype_t*)layout_ty, r);
}

JL_DLLEXPORT jl_value_t *jl_get_nth_field_noalloc(jl_value_t *v JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT
{
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    assert(i < jl_datatype_nfields(st));
    size_t offs = jl_field_offset(st,i);
    assert(jl_field_isptr(st,i));
    return jl_atomic_load_relaxed((_Atomic(jl_value_t*)*)((char*)v + offs));
}

JL_DLLEXPORT jl_value_t *jl_get_nth_field_checked(jl_value_t *v, size_t i)
{
    jl_value_t *r = jl_get_nth_field(v, i);
    if (__unlikely(r == NULL))
        jl_throw(jl_undefref_exception);
    return r;
}

inline void set_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic) JL_NOTSAFEPOINT
{
    size_t offs = jl_field_offset(st, i);
    if (rhs == NULL) { // TODO: this should be invalid, but it happens frequently in ircode.c
        // for a pointer field or tagged word, #undef is (already) the zero word
        assert(*(jl_value_t**)((char*)v + offs) == NULL);
        assert(jl_field_isptr(st, i) || jl_field_istagged(st, i));
        return;
    }
    if (jl_field_isptr(st, i)) {
        jl_gc_write_atomic(v, ((_Atomic(jl_value_t*)*)((char*)v + offs))[0], jl_value_t, rhs, release);
    }
    else {
        jl_value_t *ty = jl_field_type_concrete(st, i);
        jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
        jl_value_t *rty = jl_typeof(rhs);
        int hasptr;
        int isunion = jl_is_uniontype(ty);
        if (isunion && jl_field_istagged(st, i)) {
            jl_tagged_word_store(v, (_Atomic(uintptr_t)*)((char*)v + offs), ty, rhs, isatomic);
            return;
        }
        if (isunion) {
            assert(!isatomic);
            size_t fsz = jl_field_size(st, i);
            uint8_t *psel = &((uint8_t*)v)[offs + fsz - 1];
            unsigned nth = 0;
            if (!jl_find_union_component(ty, rty, &nth))
                assert(0 && "invalid field assignment to isbits union");
            *psel = nth;
            if (jl_is_datatype_singleton((jl_datatype_t*)rty))
                return;
            hasptr = 0;
        }
        else {
            hasptr = ((jl_datatype_t*)layout_ty)->layout->first_ptr >= 0;
        }
        size_t fsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the final copy
        assert(!isatomic || jl_typeis(rhs, ty));
        int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
        if (hasptr)
            jl_gc_multi_wb(v, (char*)v + offs, rhs); // rhs is immutable
        if (isatomic && !needlock) {
            jl_atomic_store_bits((char*)v + offs, rhs, fsz);
        }
        else if (needlock) {
            jl_lock_value((jl_mutex_t*)v);
            memcpy((char*)v + offs, (char*)rhs, fsz);
            jl_unlock_value((jl_mutex_t*)v);
        }
        else {
            memassign_safe(hasptr, (char*)v + offs, rhs, fsz);
        }
    }
}

inline jl_value_t *swap_bits(jl_value_t *ty, char *v, uint8_t *psel, jl_value_t *parent, jl_value_t *rhs, enum atomic_kind isatomic)
{
    jl_value_t *rty = jl_typeof(rhs);
    jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
    int hasptr;
    int isunion = psel != NULL;
    if (isunion) {
        assert(!isatomic);
        hasptr = 0;
    }
    else {
        hasptr = ((jl_datatype_t*)layout_ty)->layout->first_ptr >= 0;
    }
    size_t fsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the final copy
    int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
    assert(!isatomic || jl_typeis(rhs, ty));
    jl_value_t *r;
    if (isatomic && !needlock) {
        if (hasptr) {
            jl_task_t *ct = jl_current_task;
            r = jl_gc_alloc(ct->ptls, fsz, rty);
            if (((jl_datatype_t*)rty)->smalltag)
                jl_set_typetagof(r, ((jl_datatype_t*)rty)->smalltag, 0);
            jl_gc_multi_wb(parent, v, rhs); // rhs is immutable
            atomic_swap_bits_into(r, v, rhs, fsz);
        }
        else {
            r = jl_atomic_swap_bits(rty, v, rhs, fsz);
        }
    }
    else {
        if (needlock) {
            jl_task_t *ct = jl_current_task;
            r = jl_gc_alloc(ct->ptls, fsz, ty);
            char *px = lock(v, parent, needlock, isatomic);
            memcpy((char*)r, px, fsz);
            if (hasptr)
                jl_gc_multi_wb(parent, px, rhs); // rhs is immutable
            memcpy(px, (char*)rhs, fsz);
            unlock(v, parent, needlock, isatomic);
        }
        else {
            r = jl_new_bits(isunion ? normalize_typeofbottom_layout_alias(jl_nth_union_component(ty, *psel)) : layout_ty, v);
            if (isunion) {
                unsigned nth = 0;
                if (!jl_find_union_component(ty, rty, &nth))
                    assert(0 && "invalid field assignment to isbits union");
                *psel = nth;
                if (jl_is_datatype_singleton((jl_datatype_t*)rty))
                    return r;
            }
            if (hasptr)
                jl_gc_multi_wb(parent, v, rhs); // rhs is immutable
            memassign_safe(hasptr, v, rhs, fsz);
        }
    }
    if (!isunion)
        r = undefref_check((jl_datatype_t*)layout_ty, r);
    if (__unlikely(r == NULL))
        jl_throw(jl_undefref_exception);
    return r;
}

// store `rhs` into the tagged word at `offset` inside `parent`,
// without any mutability or type checking (used by codegen for both
// `new` initialization and setfield!)
JL_DLLEXPORT void jl_store_tagged_word(jl_value_t *parent, size_t offset, jl_value_t *u, jl_value_t *rhs, int isatomic) JL_NOTSAFEPOINT
{
    jl_tagged_word_store(parent, (_Atomic(uintptr_t)*)((char*)parent + offset), u, rhs, isatomic);
}

// swap/modify/replace/setonce of a tagged word are CAS loops over the
// encoded word
jl_value_t *swap_tagged(jl_value_t *ty, _Atomic(uintptr_t) *p, jl_value_t *parent, jl_value_t *rhs, int isatomic)
{
    uintptr_t w = jl_tagged_word_encode(ty, rhs);
    jl_gc_wb_tagged(parent, p, w);
    uintptr_t r = isatomic ? jl_atomic_exchange(p, w) : jl_atomic_exchange_release(p, w);
    jl_value_t *rv = jl_tagged_word_decode(ty, r);
    if (__unlikely(rv == NULL))
        jl_throw(jl_undefref_exception);
    return rv;
}

jl_value_t *modify_tagged(jl_value_t *ty, _Atomic(uintptr_t) *p, jl_value_t *parent, jl_value_t *op, jl_value_t *rhs, int isatomic, jl_value_t *op_target)
{
    uintptr_t r = isatomic ? jl_atomic_load(p) : jl_atomic_load_relaxed(p);
    jl_value_t **args;
    JL_GC_PUSHARGS(args, 2);
    args[0] = jl_tagged_word_decode(ty, r);
    while (1) {
        if (__unlikely(args[0] == NULL))
            jl_throw(jl_undefref_exception);
        args[1] = rhs;
        jl_value_t *y = jl_apply_modifyop(op, args, op_target);
        args[1] = y;
        if (!jl_isa(y, ty))
            jl_type_error(jl_is_genericmemory(parent) ? "memoryrefmodify!" : "modifyfield!", ty, y);
        uintptr_t w = jl_tagged_word_encode(ty, y);
        jl_gc_wb_tagged(parent, p, w);
        if (isatomic ? jl_atomic_cmpswap(p, &r, w) : jl_atomic_cmpswap_release(p, &r, w))
            break;
        // root the word just observed; decoding allocates only for an
        // immediate, which holds no reference a collection could free
        args[0] = jl_tagged_word_decode(ty, r);
        jl_gc_safepoint();
    }
    // args[0] == old (decoded), args[1] == y (new)
    jl_datatype_t *rettyp = jl_apply_modify_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    args[0] = jl_new_struct(rettyp, args[0], args[1]);
    JL_GC_POP();
    return args[0];
}

jl_value_t *replace_tagged(jl_value_t *ty, _Atomic(uintptr_t) *p, jl_value_t *parent, jl_value_t *expected, jl_value_t *rhs, int isatomic)
{
    jl_datatype_t *rettyp = jl_apply_cmpswap_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    uintptr_t wexp = jl_tagged_word_encode(ty, expected);
    uintptr_t wnew = jl_tagged_word_encode(ty, rhs);
    jl_gc_wb_tagged(parent, p, wnew);
    uintptr_t r = wexp;
    int success;
    while (1) {
        success = isatomic ? jl_atomic_cmpswap(p, &r, wnew) : jl_atomic_cmpswap_release(p, &r, wnew);
        if (__unlikely(r == 0))
            jl_throw(jl_undefref_exception);
        if (success)
            break;
        // immediates are canonical, so distinct words are egal only when both
        // are references whose contents compare egal (e.g. two Strings)
        if (!(jl_tagged_word_isptr(r) && jl_tagged_word_isptr(wexp) &&
              jl_egal((jl_value_t*)r, expected)))
            break;
    }
    jl_value_t *rold = jl_tagged_word_decode(ty, r);
    JL_GC_PUSH1(&rold);
    rold = jl_new_struct(rettyp, rold, success ? jl_true : jl_false);
    JL_GC_POP();
    return rold;
}

int setonce_tagged(jl_value_t *ty, _Atomic(uintptr_t) *p, jl_value_t *parent, jl_value_t *rhs, int isatomic)
{
    uintptr_t w = jl_tagged_word_encode(ty, rhs);
    jl_gc_wb_tagged(parent, p, w);
    uintptr_t r = 0;
    return isatomic ? jl_atomic_cmpswap(p, &r, w) : jl_atomic_cmpswap_release(p, &r, w);
}

jl_value_t *swap_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic)
{
    jl_value_t *ty = jl_field_type_concrete(st, i);
    if (!jl_isa(rhs, ty))
       jl_type_error("swapfield!", ty, rhs);
    size_t offs = jl_field_offset(st, i);
    jl_value_t *r;
    char *p = (char*)v + offs;
    if (jl_field_isptr(st, i)) {
        jl_gc_wb(v, (void*)p, rhs);
        if (isatomic)
            r = jl_atomic_exchange((_Atomic(jl_value_t*)*)p, rhs);
        else
            r = jl_atomic_exchange_release((_Atomic(jl_value_t*)*)p, rhs);
        if (__unlikely(r == NULL))
            jl_throw(jl_undefref_exception);
        return r;
    }
    else if (jl_field_istagged(st, i)) {
        return swap_tagged(ty, (_Atomic(uintptr_t)*)p, v, rhs, isatomic);
    }
    else {
        uint8_t *psel = jl_is_uniontype(ty) ? (uint8_t*)&p[jl_field_size(st, i) - 1] : NULL;
        return swap_bits(ty, p, psel, v, rhs, isatomic ? isatomic_object : isatomic_none);
    }
}

inline jl_value_t *modify_value(jl_value_t *ty, _Atomic(jl_value_t*) *p, jl_value_t *parent, jl_value_t *op, jl_value_t *rhs, int isatomic, jl_value_t *op_target)
{
    jl_value_t *r = isatomic ? jl_atomic_load(p) : jl_atomic_load_relaxed(p);
    if (__unlikely(r == NULL))
        jl_throw(jl_undefref_exception);
    jl_value_t **args;
    JL_GC_PUSHARGS(args, 2);
    args[0] = r;
    while (1) {
        args[1] = rhs;
        jl_value_t *y = jl_apply_modifyop(op, args, op_target);
        args[1] = y;
        if (!jl_isa(y, ty))
            jl_type_error(jl_is_genericmemory(parent) ? "memoryrefmodify!" : "modifyfield!", ty, y);
        jl_gc_wb(parent, (void*)p, y);
        if (isatomic ? jl_atomic_cmpswap(p, &r, y) : jl_atomic_cmpswap_release(p, &r, y)) {
            break;
        }
        args[0] = r;
        jl_gc_safepoint();
    }
    // args[0] == r (old)
    // args[1] == y (new)
    jl_datatype_t *rettyp = jl_apply_modify_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    args[0] = jl_new_struct(rettyp, args[0], args[1]);
    JL_GC_POP();
    return args[0];
}

inline jl_value_t *modify_bits(jl_value_t *ty, char *p, uint8_t *psel, jl_value_t *parent, jl_value_t *op, jl_value_t *rhs, enum atomic_kind isatomic, jl_value_t *op_target)
{
    jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
    int hasptr;
    int isunion = psel != NULL;
    if (isunion) {
        assert(!isatomic);
        hasptr = 0;
    }
    else {
        hasptr = ((jl_datatype_t*)layout_ty)->layout->first_ptr >= 0;
    }
    jl_value_t **args;
    JL_GC_PUSHARGS(args, 2);
    while (1) {
        jl_value_t *r;
        jl_value_t *rty = isunion ? normalize_typeofbottom_layout_alias(jl_nth_union_component(ty, *psel)) : layout_ty;
        size_t fsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the initial copy
        int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
        if (isatomic && !needlock) {
            r = jl_atomic_new_bits(rty, p);
        }
        else if (needlock) {
            jl_task_t *ct = jl_current_task;
            r = jl_gc_alloc(ct->ptls, fsz, rty);
            char *px = lock(p, parent, needlock, isatomic);
            memcpy((char*)r, px, fsz);
            unlock(p, parent, needlock, isatomic);
        }
        else {
            r = jl_new_bits(rty, p);
        }
        r = undefref_check((jl_datatype_t*)rty, r);
        if (__unlikely(r == NULL))
            jl_throw(jl_undefref_exception);
        args[0] = r;
        args[1] = rhs;
        jl_value_t *y = jl_apply_modifyop(op, args, op_target);
        args[1] = y;
        if (!jl_isa(y, ty)) {
            jl_type_error(jl_is_genericmemory(parent) ? "memoryrefmodify!" : "modifyfield!", ty, y);
        }
        jl_value_t *yty = jl_typeof(y);
        if (isatomic && !needlock) {
            assert(yty == rty);
            if (hasptr)
                jl_gc_multi_wb(parent, p, y); // y is immutable
            if (jl_atomic_bool_cmpswap_bits(p, r, y, fsz)) {
                break;
            }
        }
        else {
            char *px = lock(p, parent, needlock, isatomic);
            int success = memcmp(px, (char*)r, fsz) == 0;
            if (!success && (!((jl_datatype_t*)rty)->layout->flags.isbitsegal || ((jl_datatype_t*)rty)->layout->flags.haspadding))
                success = jl_egal__bits((jl_value_t*)px, r, (jl_datatype_t*)rty);
            // `op` may have moved the union to another arm; then retry without writing
            if (success && isunion)
                success = (rty == normalize_typeofbottom_layout_alias(jl_nth_union_component(ty, *psel)));
            if (success) {
                if (isunion) {
                    unsigned nth = 0;
                    if (!jl_find_union_component(ty, yty, &nth))
                        assert(0 && "invalid field assignment to isbits union");
                    *psel = nth;
                    if (jl_is_datatype_singleton((jl_datatype_t*)yty)) {
                        unlock(p, parent, needlock, isatomic);
                        break;
                    }
                    fsz = jl_datatype_size((jl_datatype_t*)yty); // need to shrink-wrap the final copy
                }
                else {
                    assert(jl_typeis(y, ty) && rty == layout_ty);
                }
                if (hasptr)
                    jl_gc_multi_wb(parent, px, y); // y is immutable
                memassign_safe(hasptr, px, y, fsz);
            }
            unlock(p, parent, needlock, isatomic);
            if (success) {
                break;
            }
        }
        jl_gc_safepoint();
    }
    // args[0] == r (old)
    // args[1] == y (new)
    jl_datatype_t *rettyp = jl_apply_modify_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    args[0] = jl_new_struct(rettyp, args[0], args[1]);
    JL_GC_POP();
    return args[0];
}

jl_value_t *modify_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *op, jl_value_t *rhs, int isatomic, jl_value_t *op_target)
{
    size_t offs = jl_field_offset(st, i);
    jl_value_t *ty = jl_field_type_concrete(st, i);
    char *p = (char*)v + offs;
    if (jl_field_isptr(st, i)) {
        return modify_value(ty, (_Atomic(jl_value_t*)*)p, v, op, rhs, isatomic, op_target);
    }
    else if (jl_field_istagged(st, i)) {
        return modify_tagged(ty, (_Atomic(uintptr_t)*)p, v, op, rhs, isatomic, op_target);
    }
    else {
        uint8_t *psel = jl_is_uniontype(ty) ? (uint8_t*)&p[jl_field_size(st, i) - 1] : NULL;
        return modify_bits(ty, p, psel, v, op, rhs, isatomic ? isatomic_object : isatomic_none, op_target);
    }
}

inline jl_value_t *replace_value(jl_value_t *ty, _Atomic(jl_value_t*) *p, jl_value_t *parent, jl_value_t *expected, jl_value_t *rhs, int isatomic)
{
    jl_datatype_t *rettyp = jl_apply_cmpswap_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    jl_value_t *r = expected;
    int success;
    while (1) {
        jl_gc_wb(parent, (void*)p, rhs);
        success = isatomic ? jl_atomic_cmpswap(p, &r, rhs) : jl_atomic_cmpswap_release(p, &r, rhs);
        if (__unlikely(r == NULL))
            jl_throw(jl_undefref_exception);
        if (success || !jl_egal(r, expected))
            break;
    }
    JL_GC_PUSH1(&r);
    r = jl_new_struct(rettyp, r, success ? jl_true : jl_false);
    JL_GC_POP();
    return r;
}

inline jl_value_t *replace_bits(jl_value_t *ty, char *p, uint8_t *psel, jl_value_t *parent, jl_value_t *expected, jl_value_t *rhs, enum atomic_kind isatomic)
{
    jl_datatype_t *rettyp = jl_apply_cmpswap_type(ty);
    JL_GC_PROMISE_ROOTED(rettyp); // (JL_ALWAYS_LEAFTYPE)
    jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
    int hasptr;
    int isunion = psel != NULL;
    size_t fsz = jl_field_size(rettyp, 0);
    int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
    assert(jl_field_offset(rettyp, 1) == fsz);
    jl_value_t *rty = ty;
    if (isunion) {
        assert(!isatomic);
        hasptr = 0;
        isatomic = isatomic_none; // this makes GCC happy
    }
    else {
        rty = layout_ty;
        hasptr = ((jl_datatype_t*)layout_ty)->layout->first_ptr >= 0;
        assert(jl_typeis(rhs, ty));
    }
    int success;
    jl_task_t *ct = jl_current_task;
    assert(!jl_field_isptr(rettyp, 0));
    jl_value_t *r = jl_gc_alloc(ct->ptls, jl_datatype_size(rettyp), rettyp);
    if (isatomic && !needlock) {
        if (hasptr)
            jl_gc_multi_wb(parent, p, rhs); // rhs is immutable
        size_t rsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the compare
        success = jl_atomic_cmpswap_bits((jl_datatype_t*)rty, r, p, expected, rhs, rsz);
        *((uint8_t*)r + fsz) = success ? 1 : 0;
    }
    else {
        char *px = lock(p, parent, needlock, isatomic);
        if (isunion)
            rty = normalize_typeofbottom_layout_alias(jl_nth_union_component(rty, *psel));
        size_t rsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the compare
        memcpy((char*)r, px, rsz); // copy field // TODO: make this a memmove_refs if relevant
        if (isunion)
            *((uint8_t*)r + fsz - 1) = *psel; // copy union bits
        success = (rty == jl_typeof(expected));
        if (success) {
            success = memcmp((char*)r, (char*)expected, rsz) == 0;
            if (!success && (!((jl_datatype_t*)rty)->layout->flags.isbitsegal || ((jl_datatype_t*)rty)->layout->flags.haspadding))
                success = jl_egal__bits(r, expected, (jl_datatype_t*)rty);
        }
        *((uint8_t*)r + fsz) = success ? 1 : 0;
        if (success) {
            jl_value_t *rty = jl_typeof(rhs);
            if (isunion) {
                rsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the final copy
                unsigned nth = 0;
                if (!jl_find_union_component(ty, rty, &nth))
                    assert(0 && "invalid field assignment to isbits union");
                *psel = nth;
                if (jl_is_datatype_singleton((jl_datatype_t*)rty)) {
                    unlock(p, parent, needlock, isatomic);
                    return r;
                }
            }
            if (hasptr)
                jl_gc_multi_wb(parent, px, rhs); // rhs is immutable
            memassign_safe(hasptr, px, rhs, rsz);
        }
        unlock(p, parent, needlock, isatomic);
    }
    if (!isunion) {
        r = undefref_check((jl_datatype_t*)rty, r);
        if (__unlikely(r == NULL))
            jl_throw(jl_undefref_exception);
    }
    return r;
}

jl_value_t *replace_nth_field(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *expected, jl_value_t *rhs, int isatomic)
{
    jl_value_t *ty = jl_field_type_concrete(st, i);
    if (!jl_isa(rhs, ty))
        jl_type_error("replacefield!", ty, rhs);
    size_t offs = jl_field_offset(st, i);
    char *p = (char*)v + offs;
    if (jl_field_isptr(st, i)) {
        return replace_value(ty, (_Atomic(jl_value_t*)*)p, v, expected, rhs, isatomic);
    }
    else if (jl_field_istagged(st, i)) {
        return replace_tagged(ty, (_Atomic(uintptr_t)*)p, v, expected, rhs, isatomic);
    }
    else {
        size_t fsz = jl_field_size(st, i);
        int isunion = jl_is_uniontype(ty);
        uint8_t *psel = isunion ? (uint8_t*)&p[fsz - 1] : NULL;
        return replace_bits(ty, p, psel, v, expected, rhs, isatomic ? isatomic_object : isatomic_none);
    }
}

inline int setonce_bits(jl_datatype_t *rty, char *p, jl_value_t *parent, jl_value_t *rhs, enum atomic_kind isatomic)
{
    size_t fsz = jl_datatype_size((jl_datatype_t*)rty); // need to shrink-wrap the final copy
    assert(rty->layout->first_ptr >= 0);
    int hasptr = 1;
    int needlock = (isatomic && fsz > MAX_ATOMIC_SIZE);
    int success;
    if (isatomic && !needlock) {
        jl_gc_multi_wb(parent, p, rhs); // rhs is immutable
        success = jl_atomic_storeonce_bits(rty, p, rhs, fsz);
    }
    else {
        char *px = lock(p, parent, needlock, isatomic);
        success = undefref_check(rty, (jl_value_t*)px) == NULL;
        if (success) {
            jl_gc_multi_wb(parent, px, rhs); // rhs is immutable
            memassign_safe(hasptr, px, rhs, fsz);
        }
        unlock(p, parent, needlock, isatomic);
    }
    return success;
}

int set_nth_fieldonce(jl_datatype_t *st, jl_value_t *v, size_t i, jl_value_t *rhs, int isatomic)
{
    jl_value_t *ty = jl_field_type_concrete(st, i);
    if (!jl_isa(rhs, ty))
        jl_type_error("setfieldonce!", ty, rhs);
    size_t offs = jl_field_offset(st, i);
    int success;
    char *p = (char*)v + offs;
    if (jl_field_isptr(st, i)) {
        _Atomic(jl_value_t*) *px = (_Atomic(jl_value_t*)*)p;
        jl_value_t *r = NULL;
        jl_gc_wb(v, (void*)px, rhs);
        success = isatomic ? jl_atomic_cmpswap(px, &r, rhs) : jl_atomic_cmpswap_release(px, &r, rhs);
    }
    else {
        int isunion = jl_is_uniontype(ty);
        if (isunion) {
            if (jl_field_istagged(st, i))
                return setonce_tagged(ty, (_Atomic(uintptr_t)*)p, v, rhs, isatomic);
            return 0;
        }
        jl_value_t *layout_ty = normalize_typeofbottom_layout_alias(ty);
        int hasptr = ((jl_datatype_t*)layout_ty)->layout->first_ptr >= 0;
        if (!hasptr)
            return 0;
        assert(ty == jl_typeof(rhs));
        success = setonce_bits((jl_datatype_t*)layout_ty, p, v, rhs, isatomic ? isatomic_object : isatomic_none);
    }
    return success;
}

JL_DLLEXPORT int jl_field_isdefined(jl_value_t *v, size_t i) JL_NOTSAFEPOINT
{
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t offs = jl_field_offset(st, i);
    _Atomic(jl_value_t*) *fld = (_Atomic(jl_value_t*)*)((char*)v + offs);
    if (!jl_field_isptr(st, i)) {
        jl_datatype_t *ft = (jl_datatype_t*)normalize_typeofbottom_layout_alias(jl_field_type_concrete(st, i));
        if (jl_field_istagged(st, i))
            return jl_atomic_load_relaxed((_Atomic(uintptr_t)*)fld) != 0 ? 1 : 0;
        if (!jl_is_datatype(ft) || ft->layout->first_ptr < 0)
            return 2; // isbits are always defined
        fld += ft->layout->first_ptr;
    }
    jl_value_t *fval = jl_atomic_load_relaxed(fld);
    return fval != NULL ? 1 : 0;
}

JL_DLLEXPORT int jl_field_isdefined_checked(jl_value_t *v, size_t i)
{
    if (jl_is_module(v)) {
        jl_type_error("isdefined", (jl_value_t*)jl_symbol_type, jl_box_long(i + 1));
    }
    if (i >= jl_nfields(v))
        return 0;
    return !!jl_field_isdefined(v, i);
}

JL_DLLEXPORT size_t jl_get_field_offset(jl_datatype_t *ty, int field) JL_CANSAFEPOINT
{
    if (!jl_struct_try_layout(ty) || field > jl_datatype_nfields(ty) || field < 1)
        jl_bounds_error_int((jl_value_t*)ty, field);
    return jl_field_offset(ty, field - 1);
}

static uint32_t layout_nth_pointer_offset(const jl_datatype_layout_t *ly, size_t i) JL_NOTSAFEPOINT
{
    const void *ptrs = jl_dt_layout_ptrs(ly);
    if (ly->flags.fielddesc_type == JL_FIELDDESC_8)
        return ((const uint8_t*)ptrs)[i];
    else if (ly->flags.fielddesc_type == JL_FIELDDESC_16)
        return ((const uint16_t*)ptrs)[i];
    else
        return ((const uint32_t*)ptrs)[i];
}

// Pointers are counted in storage order: one per boxed element, or `npointers` per inline element.
static jl_value_t *get_nth_memory_pointer(jl_genericmemory_t *m, const jl_datatype_layout_t *ly, size_t i)
{
    _Atomic(jl_value_t*) *data = (_Atomic(jl_value_t*)*)m->ptr;
    if (ly->flags.arrayelem_isboxed) {
        if (i >= m->length)
            jl_bounds_error_int((jl_value_t*)m, i);
        return jl_atomic_load_relaxed(&data[i]);
    }
    uint32_t np = ly->npointers;
    if (ly->first_ptr < 0 || np == 0 || i / np >= m->length)
        jl_bounds_error_int((jl_value_t*)m, i);
    _Atomic(jl_value_t*) *elem = data + (i / np) * (ly->size / sizeof(jl_value_t*));
    _Atomic(jl_value_t*) *fld = &elem[layout_nth_pointer_offset(ly, i % np)];
    if (!ly->flags.arrayelem_islocked)
        return jl_atomic_load_relaxed(fld);
    // A locked element is written with memcpy while its lock is held.
    jl_lock_field((jl_mutex_t*)elem);
    jl_value_t *r = jl_atomic_load_relaxed(fld);
    jl_unlock_field((jl_mutex_t*)elem);
    return r;
}

// A tagged word holding an immediate reads as NULL, like #undef.
static jl_value_t *tagged_word_ref(jl_value_t *w) JL_NOTSAFEPOINT
{
    return jl_tagged_word_isptr((uintptr_t)w) ? w : NULL;
}

static jl_value_t *get_nth_pointer(jl_value_t *v, size_t i)
{
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(v);
    const jl_datatype_layout_t *ly = dt->layout;
    if (jl_is_genericmemory(v))
        return tagged_word_ref(get_nth_memory_pointer((jl_genericmemory_t*)v, ly, i));
    uint32_t npointers = ly->npointers;
    if (i >= npointers)
        jl_bounds_error_int(v, i);
    if (ly->flags.fielddesc_type == JL_FIELDDESC_FOREIGN) {
        // Foreign types can report that they contain pointers for GC purposes,
        // but they do not expose an inline pointer-offset table to enumerate.
        return NULL;
    }
    uint32_t fld = layout_nth_pointer_offset(ly, i);
    return tagged_word_ref(jl_atomic_load_relaxed((_Atomic(jl_value_t*)*)(&((jl_value_t**)v)[fld])));
}

JL_DLLEXPORT jl_value_t *jl_get_nth_pointer(jl_value_t *v, size_t i)
{
    jl_value_t *ptrf = get_nth_pointer(v, i);
    if (__unlikely(ptrf == NULL))
        jl_throw(jl_undefref_exception);
    return ptrf;
}

JL_DLLEXPORT int jl_nth_pointer_isdefined(jl_value_t *v, size_t i)
{
    return get_nth_pointer(v, i) != NULL;
}

// Reads the pointer once, so it cannot be cleared between a check and the read.
JL_DLLEXPORT jl_value_t *jl_get_nth_pointer_or_nothing(jl_value_t *v, size_t i)
{
    jl_value_t *ptrf = get_nth_pointer(v, i);
    return ptrf == NULL ? jl_nothing : ptrf;
}

// ============================================================================
// Mutually Recursive Types Resolution
// ============================================================================

// Cache for TypeApp DataType (looked up from Core after boot.jl loads)
// jl_typeapp_type is declared via jl_exported_data.inc / sysimg_global

// Check if a typename is reachable from a type through struct fields
// This is used to detect cycles in type definitions for mayinlinealloc
// visited: hash table of already-visited typenames (to avoid infinite loops)
static int is_typename_reachable(jl_value_t *t, jl_typename_t *target, htable_t *visited) JL_NOTSAFEPOINT
{
    if (t == NULL)
        return 0;
    if (jl_is_typevar(t))
        return 0;  // Type variables don't affect this check
    if (jl_is_datatype(t)) {
        jl_datatype_t *dt = (jl_datatype_t*)t;
        // Direct match
        if (dt->name == target)
            return 1;
        // Check type parameters
        jl_svec_t *params = dt->parameters;
        size_t np = jl_svec_len(params);
        for (size_t i = 0; i < np; i++) {
            if (is_typename_reachable(jl_svecref(params, i), target, visited))
                return 1;
        }
        // Follow into struct fields if not already visited
        // For parametric instantiations (like TG_B{T}) that may not have types set yet,
        // fall back to the primary type's fields via the wrapper.
        jl_svec_t *types = dt->types;
        if (types == NULL && dt->name->wrapper != NULL) {
            jl_datatype_t *primary = (jl_datatype_t*)jl_unwrap_unionall(dt->name->wrapper);
            if (jl_is_datatype(primary))
                types = primary->types;
        }
        if (types == NULL)
            return 1; // if types aren't computable, conservatively assume potentially recursive
        if (ptrhash_get(visited, dt) == HT_NOTFOUND) {
            ptrhash_put(visited, dt, dt);
            size_t nf = jl_svec_len(types);
            for (size_t i = 0; i < nf; i++) {
                if (is_typename_reachable(jl_svecref(types, i), target, visited))
                    return 1;
            }
        }
        return 0;
    }
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        return is_typename_reachable(u->a, target, visited) ||
               is_typename_reachable(u->b, target, visited);
    }
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        return is_typename_reachable(ua->body, target, visited);
    }
    return 0;
}

// Forward declaration
static jl_value_t *resolve_type_refs(jl_value_t *t, htable_t *subst_map) JL_CANSAFEPOINT;

// Return the first typegroup placeholder TypeVar referenced by `t`, or NULL.
// Used to reject group-member references in positions where they cannot be
// resolved (type parameter bounds). Type parameter structures are acyclic at
// this point, so no visited set is needed.
static jl_tvar_t *find_typegroup_ref(jl_value_t *t, htable_t *subst_map) JL_NOTSAFEPOINT
{
    if (jl_is_typevar(t)) {
        if (ptrhash_get(subst_map, t) != HT_NOTFOUND)
            return (jl_tvar_t*)t;
        jl_tvar_t *tv = (jl_tvar_t*)t;
        jl_tvar_t *found = find_typegroup_ref(tv->lb, subst_map);
        return found ? found : find_typegroup_ref(tv->ub, subst_map);
    }
    if (jl_is_typeapp(t)) {
        jl_typeapp_t *ta = (jl_typeapp_t*)t;
        jl_tvar_t *found = find_typegroup_ref(ta->head, subst_map);
        return found ? found : find_typegroup_ref(ta->param, subst_map);
    }
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        jl_tvar_t *found = find_typegroup_ref((jl_value_t*)ua->var, subst_map);
        return found ? found : find_typegroup_ref(ua->body, subst_map);
    }
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        jl_tvar_t *found = find_typegroup_ref(u->a, subst_map);
        return found ? found : find_typegroup_ref(u->b, subst_map);
    }
    if (jl_is_vararg(t)) {
        jl_vararg_t *vm = (jl_vararg_t*)t;
        jl_tvar_t *found = vm->T ? find_typegroup_ref(vm->T, subst_map) : NULL;
        if (found)
            return found;
        return vm->N ? find_typegroup_ref(vm->N, subst_map) : NULL;
    }
    if (jl_is_datatype(t)) {
        jl_svec_t *params = ((jl_datatype_t*)t)->parameters;
        size_t n = jl_svec_len(params);
        for (size_t i = 0; i < n; i++) {
            jl_tvar_t *found = find_typegroup_ref(jl_svecref(params, i), subst_map);
            if (found)
                return found;
        }
    }
    return NULL;
}


// Resolve type references, substituting TypeVars/TypeApps with their resolved DataTypes
static jl_value_t *resolve_type_refs(jl_value_t *t, htable_t *subst_map)
{
    // TypeVar -> look up in substitution map
    if (jl_is_typevar(t)) {
        jl_value_t *dt = (jl_value_t*)ptrhash_get(subst_map, t);
        if (dt != HT_NOTFOUND)
            return dt;
        // Not a typegroup placeholder TypeVar, but its bounds may still
        // reference one (e.g. the `S` in `Vector{S} where S<:Name`). Rebuild
        // the TypeVar if so, and record the mapping so that occurrences of
        // the old var (e.g. in a UnionAll body) resolve to the same new var.
        jl_tvar_t *tv = (jl_tvar_t*)t;
        jl_value_t *lb = NULL, *ub = NULL;
        JL_GC_PUSH2(&lb, &ub);
        lb = resolve_type_refs(tv->lb, subst_map);
        ub = resolve_type_refs(tv->ub, subst_map);
        if (lb == tv->lb && ub == tv->ub) {
            JL_GC_POP();
            return t;
        }
        jl_value_t *result = (jl_value_t*)jl_new_typevar(tv->name, lb, ub);
        ptrhash_put(subst_map, t, result);
        JL_GC_POP();
        return result;
    }

    // TypeApp -> collect head and all params from nested chain, resolve, apply
    if (jl_is_typeapp(t)) {
        // Check if already resolved (cached in subst_map)
        jl_value_t *cached = (jl_value_t*)ptrhash_get(subst_map, t);
        if (cached != HT_NOTFOUND)
            return cached;
        // Collect params from the nested TypeApp chain
        // TypeApp(TypeApp(head, p1), p2) => head, [p1, p2]
        jl_value_t *head = t;
        size_t n = 0;
        while (jl_is_typeapp(head)) {
            n++;
            head = ((jl_typeapp_t*)head)->head;
        }
        JL_GC_PUSH1(&head);
        jl_value_t **resolved;
        JL_GC_PUSHARGS(resolved, n);
        // Walk the chain again to collect and resolve params
        jl_value_t *cur = t;
        for (size_t i = n; i > 0; i--) {
            jl_typeapp_t *ta = (jl_typeapp_t*)cur;
            resolved[i - 1] = resolve_type_refs(ta->param, subst_map);
            cur = ta->head;
        }
        jl_value_t *result;
        // Special case: Union is stored as TypeApp with head == Union
        if (head == (jl_value_t*)jl_uniontype_type) {
            result = jl_type_union(resolved, n);
        } else {
            // Resolve the head type
            head = resolve_type_refs(head, subst_map);
            // Applying a TypeVar is invalid, as in jl_f_apply_type
            if (jl_is_typevar(head))
                jl_type_error("Type{...} expression", (jl_value_t*)jl_unionall_type, head);
            // For parametric types, we need the wrapper (UnionAll), not the DataType
            if (jl_is_datatype(head) && ((jl_datatype_t*)head)->name->wrapper != NULL) {
                head = ((jl_datatype_t*)head)->name->wrapper;
            }
            result = jl_apply_type(head, resolved, n);
        }
        // Cache the result
        ptrhash_put(subst_map, t, result);
        JL_GC_POP();  // resolved
        JL_GC_POP();  // head
        return result;
    }

    // Regular UnionAll -> resolve the var's bounds and the body if needed
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        jl_value_t *var = NULL, *body = NULL;
        JL_GC_PUSH2(&var, &body);
        // Resolve the var first so that occurrences of the old var in the
        // body get substituted with the rebuilt one.
        var = resolve_type_refs((jl_value_t*)ua->var, subst_map);
        body = resolve_type_refs(ua->body, subst_map);
        if (var == (jl_value_t*)ua->var && body == ua->body) {
            JL_GC_POP();
            return t;
        }
        assert(jl_is_typevar(var));
        jl_value_t *result = jl_type_unionall((jl_tvar_t*)var, body);
        JL_GC_POP();
        return result;
    }

    // Regular Union -> resolve each member if needed
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        jl_value_t *a = resolve_type_refs(u->a, subst_map);
        JL_GC_PUSH1(&a);
        jl_value_t *b = resolve_type_refs(u->b, subst_map);
        if (a == u->a && b == u->b) {
            JL_GC_POP();
            return t;
        }
        jl_value_t *types[2] = {a, b};
        jl_value_t *result = jl_type_union(types, 2);
        JL_GC_POP();
        return result;
    }

    // Vararg -> resolve T and N if needed
    if (jl_is_vararg(t)) {
        jl_vararg_t *vm = (jl_vararg_t*)t;
        jl_value_t *T = vm->T ? resolve_type_refs(vm->T, subst_map) : NULL;
        jl_value_t *N = NULL;
        JL_GC_PUSH2(&T, &N);
        N = vm->N ? resolve_type_refs(vm->N, subst_map) : NULL;
        if (T == vm->T && N == vm->N) {
            JL_GC_POP();
            return t;
        }
        jl_value_t *result = (jl_value_t*)jl_wrap_vararg(T, N, 1, 0);
        JL_GC_POP();
        return result;
    }

    // DataType with parameters -> resolve parameters if any contain TypeVar/TypeApp refs
    if (jl_is_datatype(t)) {
        jl_datatype_t *dt = (jl_datatype_t*)t;
        jl_svec_t *params = dt->parameters;
        size_t n = jl_svec_len(params);
        if (n == 0)
            return t;
        int changed = 0;
        jl_value_t **resolved;
        JL_GC_PUSHARGS(resolved, n);
        for (size_t i = 0; i < n; i++) {
            jl_value_t *orig = jl_svecref(params, i);
            resolved[i] = resolve_type_refs(orig, subst_map);
            if (resolved[i] != orig)
                changed = 1;
        }
        if (!changed) {
            JL_GC_POP();
            return t;
        }
        jl_value_t *result = jl_apply_type((jl_value_t*)dt->name->wrapper, resolved, n);
        JL_GC_POP();
        return result;
    }

    return t;
}

static int type_references_any_walk(jl_value_t *t, int pos, jl_typeenv_t *binders, void *set) JL_NOTSAFEPOINT;

static int type_references_any_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *set) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(t))
        return ptrhash_get((htable_t*)set, t) != HT_NOTFOUND ||
               ptrhash_get((htable_t*)set, ((jl_datatype_t*)t)->name) != HT_NOTFOUND;
    if (jl_is_typevar(t)) {
        // the walk does not enter the bounds of a typevar itself
        jl_tvar_t *tv = (jl_tvar_t*)t;
        return type_references_any_walk(tv->lb, 0, NULL, set) || type_references_any_walk(tv->ub, 0, NULL, set);
    }
    return 0;
}

JL_TYPE_WALKER(type_references_any_walk, type_references_any_visit)

// Whether `t` (a type, or an svec of them, nested as in `svec(type, types)`)
// references any datatype in `set`, or an instantiation of a type-name in it,
// also through typevar bounds. Used to drop the region's entries (a type, or
// `svec(type, super or types)`) that reference a discarded duplicate type after
// an equivalent redefinition.
static int type_references_any(jl_value_t *t, htable_t *set) JL_NOTSAFEPOINT
{
    if (jl_is_svec(t)) {
        size_t i, l = jl_svec_len(t);
        for (i = 0; i < l; i++) {
            jl_value_t *e = jl_svecref(t, i);
            if (e != NULL && type_references_any(e, set))
                return 1;
        }
        return 0;
    }
    return type_references_any_walk(t, 0, NULL, set);
}

// Helper to unwrap UnionAlls to get the underlying DataType
// For parametric types, results[i] is a UnionAll wrapping the DataType
// For non-parametric types, results[i] IS the DataType
static jl_datatype_t *unwrap_to_datatype(jl_value_t *v) JL_NOTSAFEPOINT
{
    while (jl_is_unionall(v))
        v = ((jl_unionall_t*)v)->body;
    return (jl_datatype_t*)v;
}

// Check if `super` is a valid supertype for subtyping.
// Throws when invalid; returns otherwise.
void jl_check_valid_supertype(jl_value_t *super, const char *type_name)
{
    if (jl_is_unionall(super)) {
        // delegate to the body first for a more accurate error
        // when parameterizing would not salvage the definition
        jl_value_t *body = super;
        while (jl_is_unionall(body))
            body = ((jl_unionall_t*)body)->body;
        jl_check_valid_supertype(body, type_name);
        ios_t buf;
        ios_mem(&buf, 64);
        jl_static_show((JL_STREAM*)&buf, body);
        ios_putc('\0', &buf);
        jl_errorf("invalid subtyping in definition of %s: supertype `%s` has unbound type parameters.",
                  type_name, buf.buf);
    }
    if (jl_is_uniontype(super))
        jl_errorf("invalid subtyping in definition of %s: cannot subtype a Union type.", type_name);
    if (jl_is_typevar(super))
        jl_errorf("invalid subtyping in definition of %s: cannot subtype a type variable.", type_name);
    if (jl_is_some_Type(super))
        jl_errorf("invalid subtyping in definition of %s: cannot add subtypes to Type.", type_name);
    if (!jl_is_datatype(super)) {
        ios_t buf;
        ios_mem(&buf, 64);
        jl_static_show((JL_STREAM*)&buf, jl_typeof(super));
        ios_putc('\0', &buf);
        jl_errorf("invalid subtyping in definition of %s: supertype must be a type, got a value of type `%s`.",
                  type_name, buf.buf);
    }
    if (jl_is_tuple_type(super))
        jl_errorf("invalid subtyping in definition of %s: cannot subtype a tuple type.", type_name);
    if (jl_is_namedtuple_type(super))
        jl_errorf("invalid subtyping in definition of %s: cannot subtype a named tuple type.", type_name);
    if (jl_subtype(super, (jl_value_t*)jl_type_type))
        jl_errorf("invalid subtyping in definition of %s: cannot add subtypes to Type.", type_name);
    if (jl_subtype(super, (jl_value_t*)jl_builtin_type))
        jl_errorf("invalid subtyping in definition of %s: cannot add subtypes to Core.Builtin.", type_name);
    if (!jl_is_abstracttype(super))
        jl_errorf("invalid subtyping in definition of %s: can only subtype abstract types.", type_name);
}

// Check that all elements of `ftypes` are types or typevars.
// Throws a type error if any element is invalid.
void jl_check_field_types(jl_svec_t *ftypes, jl_sym_t *type_name)
{
    size_t nf = jl_svec_len(ftypes);
    for (size_t i = 0; i < nf; i++) {
        jl_value_t *elt = jl_svecref(ftypes, i);
        if (!jl_is_type(elt) && !jl_is_typevar(elt)) {
            jl_type_error_rt(jl_symbol_name(type_name),
                             "type definition",
                             (jl_value_t*)jl_type_type, elt);
        }
    }
}

// Resolve multiple typegroup types atomically into real DataTypes
// Arguments: module, SimpleVector of TypeVars, SimpleVector of struct info SimpleVectors
// Each struct info svec contains:
//   (parameters, fieldnames, fieldattrs, mutabl, min_initialized, super, fieldtypes)
// Returns: tuple of resolved types in the same order
JL_DLLEXPORT jl_value_t *jl_resolve_typegroup(jl_module_t *module, jl_svec_t *typevars, jl_svec_t *struct_infos, jl_svec_t *old_types)
{
    size_t n = jl_svec_len(typevars);
    if (n == 0)
        return jl_f_tuple(NULL, NULL, 0);

    // Allocate arrays for tracking
    jl_datatype_t **datatypes = (jl_datatype_t**)alloca(n * sizeof(jl_datatype_t*));
    jl_value_t **results = (jl_value_t**)alloca(n * sizeof(jl_value_t*));
    memset(datatypes, 0, n * sizeof(jl_datatype_t*));
    memset(results, 0, n * sizeof(jl_value_t*));

    // GC roots for the datatypes we create
    JL_GC_PUSHARGS(results, n);

    // Types instantiated during resolution that reference the group, and
    // lazily computed supertypes and field types that do, are recorded here
    // instead of being published, and are published in step 8 once the group
    // is validated (see jl_deferred_typecache_t). The region holds
    // `typecache_lock` until then, so that every instantiation nested in the
    // resolution, including the lazy ones, finds it.
    jl_deferred_typecache_t dcache;
    jl_typecache_region_begin(&dcache);

    htable_t subst_map;
    htable_new(&subst_map, n);

    // Steps 1-4: Create types, resolve references using subst_map
    { JL_TRY {
        // Step 1: Create empty DataTypes for each type in the typegroup
        for (size_t i = 0; i < n; i++) {
            jl_tvar_t *tv = (jl_tvar_t*)jl_svecref(typevars, i);
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_sym_t *name = tv->name;

            // Read struct info fields:
            // 0: parameters, 1: fieldnames, 2: fieldattrs, 3: mutabl, 4: min_initialized, 5: super, 6: fieldtypes
            jl_svec_t *fieldnames = (jl_svec_t*)jl_svecref(info, 1);
            int mutabl = jl_unbox_bool(jl_svecref(info, 3));
            int min_initialized = (int)jl_unbox_long(jl_svecref(info, 4));
            int abstract = 0;  // typegroup structs are not abstract

            // Root tv, info, fieldnames across allocations
            JL_GC_PUSH3(&tv, &info, &fieldnames);

            datatypes[i] = jl_new_uninitialized_datatype();
            results[i] = (jl_value_t*)datatypes[i];

            // Create typename
            jl_typename_t *tn = jl_new_typename_in(name, module, abstract, mutabl);
            jl_gc_write(datatypes[i], datatypes[i]->name, jl_typename_t, tn);
            jl_gc_write(tn, tn->names, jl_svec_t, fieldnames);
            tn->n_uninitialized = (int32_t)(jl_svec_len(fieldnames) - min_initialized);

            // Set up initial values. `super` stays NULL until step 3 resolves
            // it: meanwhile, that marks the member as being defined
            datatypes[i]->parameters = jl_emptysvec;
            datatypes[i]->types = NULL;

            // Build substitution map: TypeVar -> datatype
            ptrhash_put(&subst_map, tv, datatypes[i]);
            jl_typegroup_region_member(&dcache, datatypes[i]);
            JL_GC_POP();
        }

        // Step 2: Resolve type parameters and set up wrapper UnionAlls
        for (size_t i = 0; i < n; i++) {
            jl_tvar_t *tv = (jl_tvar_t*)jl_svecref(typevars, i);
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_svec_t *params = (jl_svec_t*)jl_svecref(info, 0);

            // Type parameter bounds cannot reference types from the group:
            // the bounds are baked into the wrapper UnionAll before the group
            // types are resolved, so such references cannot be substituted.
            // (This mirrors the old lowering, where the name was simply
            // undefined at this point.)
            for (size_t j = 0; j < jl_svec_len(params); j++) {
                jl_value_t *p = jl_svecref(params, j);
                if (jl_is_typevar(p)) {
                    jl_tvar_t *ref = find_typegroup_ref(p, &subst_map);
                    if (ref != NULL)
                        jl_errorf("invalid type parameter bound in definition of %s: "
                                  "bound of %s references %s, whose definition is not yet complete",
                                  jl_symbol_name(tv->name),
                                  jl_symbol_name(((jl_tvar_t*)p)->name),
                                  jl_symbol_name(ref->name));
                    // Otherwise a TypeApp remains in a bound only where a
                    // TypeVar is applied (e.g. the `F{Int}` in `T<:F{Int}`),
                    // and resolving it raises the error that would have been
                    // raised without the deferral.
                    if (resolve_type_refs(p, &subst_map) != p)
                        jl_errorf("invalid type parameter bound in definition of %s: "
                                  "bound of %s is not a type",
                                  jl_symbol_name(tv->name),
                                  jl_symbol_name(((jl_tvar_t*)p)->name));
                }
            }

            jl_gc_write(datatypes[i], datatypes[i]->parameters, jl_svec_t, params);

            // Create wrapper UnionAll chain
            if (datatypes[i]->name->wrapper == NULL) {
                jl_value_t *wrapper = (jl_value_t*)datatypes[i];
                JL_GC_PUSH3(&tv, &params, &wrapper);
                jl_setup_type_wrapper(datatypes[i]->name, params, &wrapper);
                results[i] = wrapper;
                // Update substitution map to use wrapper (UnionAll) for parametric types
                ptrhash_put(&subst_map, tv, results[i]);
                JL_GC_POP();
            }
            else {
                JL_GC_PUSH1(&tv);
                ptrhash_put(&subst_map, tv, results[i]);
                JL_GC_POP();
            }
        }

        // Step 2.5: Precompute hash values BEFORE resolving supertypes and
        // field types, so that types instantiated during resolution (which
        // may embed the group's types as parameters) compute their own hashes
        // from the final values.
        // Note: we do NOT set isconcretetype=0 here. At this point, dt->types
        // is still NULL (set in step 4), so jl_has_fixed_layout returns false
        // regardless, preventing premature layout computation. Keeping
        // isconcretetype at its correct value ensures that the layout computed
        // in step 6 gets the correct isbitstype flag. Types instantiated
        // during resolution that reference the group are kept out of the
        // global type caches (recorded in the region) and are published in
        // step 8, only once the group is validated.
        for (size_t i = 0; i < n; i++) {
            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            JL_GC_PUSH1(&dt);
            jl_precompute_memoized_dt(dt, 0);
            JL_GC_POP();
        }

        // Step 3: Resolve supertypes (after wrapper UnionAlls are set up).
        // A member without a declared supertype is given `Any` first, so the
        // declarations resolved after see its final supertype.
        for (size_t i = 0; i < n; i++) {
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_value_t *super = jl_svecref(info, 5);
            if (super == jl_nothing || super == NULL || super == (jl_value_t*)jl_any_type)
                jl_atomic_store_relaxed(&datatypes[i]->super, jl_any_type);
        }
        for (size_t i = 0; i < n; i++) {
            jl_tvar_t *tv = (jl_tvar_t*)jl_svecref(typevars, i);
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_value_t *super = jl_svecref(info, 5);
            if (jl_atomic_load_relaxed(&datatypes[i]->super) == NULL) {
                const char *type_name = jl_symbol_name(tv->name);
                jl_value_t *resolved_super = NULL;
                JL_GC_PUSH3(&tv, &super, &resolved_super);
                resolved_super = resolve_type_refs(super, &subst_map);
                // Check self-subtyping before jl_check_valid_supertype, which
                // calls jl_subtype and would crash on types with super == NULL.
                if (jl_is_datatype(resolved_super) &&
                    datatypes[i]->name == ((jl_datatype_t*)resolved_super)->name)
                    jl_errorf("invalid subtyping in definition of %s: a type cannot subtype itself.", type_name);
                jl_check_valid_supertype(resolved_super, type_name);
                jl_gc_write_atomic(datatypes[i], datatypes[i]->super, jl_datatype_t, (jl_datatype_t*)resolved_super, relaxed);
                JL_GC_POP();
            }
        }

        // Note: circular supertype chain checking is not needed here because
        // typegroup only supports struct definitions (not abstract types), so
        // types within the group can never be valid supertypes of each other.
        // Self-subtyping is already caught by the check above.

        // Step 4: Resolve field types
        for (size_t i = 0; i < n; i++) {
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_svec_t *is_types = (jl_svec_t*)jl_svecref(info, 6);
            jl_svec_t *ftypes = NULL;
            JL_GC_PUSH2(&is_types, &ftypes);
            size_t nf = jl_svec_len(is_types);
            ftypes = jl_alloc_svec(nf);
            for (size_t j = 0; j < nf; j++) {
                jl_value_t *ft = jl_svecref(is_types, j);
                jl_value_t *resolved = resolve_type_refs(ft, &subst_map);
                jl_svecset(ftypes, j, resolved);
            }
            jl_tvar_t *tv = (jl_tvar_t*)jl_svecref(typevars, i);
            jl_check_field_types(ftypes, tv->name);
            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            jl_gc_write(dt, dt->types, jl_svec_t, ftypes);
            JL_GC_POP();
        }
    }
    JL_CATCH {
        htable_free(&subst_map);
        jl_typecache_region_end(&dcache, 0);
        JL_GC_POP();
        jl_rethrow();
    } }
    htable_free(&subst_map);

    // Steps 5-6: Compute layouts and finalize types (subst_map no longer needed)
    { JL_TRY {
        // Step 5a: Compute mayinlinealloc for ALL types before computing layouts.
        // jl_compute_field_offsets uses mayinlinealloc from field types (via
        // jl_datatype_isinlinealloc), so all types need correct values first.
        // Mirrors jl_new_datatype: set mayinlinealloc=1 for immutable types,
        // then _typebody! sets it to 0 if self-recursion is detected.
        for (size_t i = 0; i < n; i++) {
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            int mutabl = jl_unbox_bool(jl_svecref(info, 3));
            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            if (!mutabl && dt->types != NULL) {
                size_t nf = jl_svec_len(dt->types);
                int mayinlinealloc = 1;
                if (n == 1) {
                    // Single-struct group (ordinary struct definitions): only
                    // self-references are possible, so mirror the field check
                    // of `_typebody!`. references_name has the precise affects_layout
                    // handling required for e.g. circular type parameters that
                    // do not affect the layout (issue #33954).
                    for (size_t j = 0; j < nf && mayinlinealloc; j++) {
                        jl_value_t *fld = jl_svecref(dt->types, j);
                        if (references_name(fld, dt->name, 1, 1))
                            mayinlinealloc = 0;
                    }
                }
                else {
                    // Mutually recursive group: references_name only follows
                    // type parameters, so it misses cycles that go through the
                    // fields of other group members. Use the conservative
                    // field-following reachability check (cycle-safe via its
                    // visited set) instead.
                    htable_t visited;
                    htable_new(&visited, 8);
                    for (size_t j = 0; j < nf && mayinlinealloc; j++) {
                        jl_value_t *fld = jl_svecref(dt->types, j);
                        if (is_typename_reachable(fld, dt->name, &visited))
                            mayinlinealloc = 0;
                    }
                    htable_free(&visited);
                }
                dt->name->mayinlinealloc = mayinlinealloc;
            }
        }

        // Step 5b: Process field attributes
        for (size_t i = 0; i < n; i++) {
            jl_svec_t *info = (jl_svec_t*)jl_svecref(struct_infos, i);
            jl_svec_t *fattrs = (jl_svec_t*)jl_svecref(info, 2);
            jl_svec_t *fnames = (jl_svec_t*)jl_svecref(info, 1);
            int mutabl = jl_unbox_bool(jl_svecref(info, 3));

            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            JL_GC_PUSH3(&dt, &fattrs, &fnames);

            uint32_t *atomicfields = NULL;
            uint32_t *constfields = NULL;
            jl_process_field_attrs(fattrs, fnames, mutabl, 1, &atomicfields, &constfields);
            dt->name->atomicfields = atomicfields;
            dt->name->constfields = constfields;
            JL_GC_POP();
        }

        // Step 5c: Reinstantiate inner types: the instantiations made while
        // resolving the field types get theirs before any layout is computed,
        // since a layout computes the layouts of its fields
        for (size_t i = 0; i < n; i++) {
            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            JL_GC_PUSH1(&dt);
            JL_TRY {
                jl_reinstantiate_inner_types(dt);
            }
            JL_CATCH {
                jl_gc_write(dt->name, dt->name->partial, jl_array_t, NULL);
                JL_GC_POP();
                jl_rethrow();
            }
            JL_GC_POP();
        }

        // Step 6: Compute layouts
        for (size_t i = 0; i < n; i++) {
            jl_datatype_t *dt = unwrap_to_datatype(results[i]);
            JL_GC_PUSH1(&dt);
            if (dt->types != NULL) {
                jl_compute_field_offsets(dt);
            }
            jl_finish_inner_types(dt);

            jl_precompute_memoized_dt(dt, 0);
            jl_maybe_allocate_singleton_instance(dt);
            JL_GC_POP();
        }
    }
    JL_CATCH {
        jl_typecache_region_end(&dcache, 0);
        JL_GC_POP();
        jl_rethrow();
    } }

    { JL_TRY {
        // Step 7: Check for equivalent type redefinitions.
        // If old_types contains an existing type that is equivalent to the newly created one,
        // reuse the old type (this is the _equiv_typedef optimization for type redefinition).
        // We check both structural equivalence (equiv_type) and field type equivalence,
        // since equiv_type was designed to run before field types are set.
        if (old_types != NULL) {
            for (size_t i = 0; i < n; i++) {
                jl_value_t *old = jl_svecref(old_types, i);
                if (old == jl_nothing)
                    continue;
                if (!equiv_type(old, results[i]))
                    continue;
                // Structural match; now verify field types match too
                jl_datatype_t *old_dt = (jl_datatype_t*)jl_unwrap_unionall(old);
                jl_datatype_t *new_dt = (jl_datatype_t*)jl_unwrap_unionall(results[i]);
                if (old_dt->types == NULL || new_dt->types == NULL) {
                    results[i] = old;
                    continue;
                }
                size_t nf = jl_svec_len(new_dt->types);
                if (jl_svec_len(old_dt->types) != nf)
                    continue;
                // For parametric types, substitute new TypeVars → old TypeVars
                // so field type comparison works correctly
                size_t np = jl_nparams(new_dt);
                int fields_match = 1;
                jl_value_t *new_ft = NULL;
                JL_GC_PUSH1(&new_ft);
                for (size_t j = 0; j < nf; j++) {
                    jl_value_t *old_ft = jl_svecref(old_dt->types, j);
                    new_ft = jl_svecref(new_dt->types, j);
                    // Self-references in the new fields point at the new type; map
                    // them to the old type so an identical redefinition compares
                    // equal (issues #21816, #61789).
                    new_ft = jl_substitute_datatype(new_ft, new_dt, old_dt);
                    for (size_t k = 0; k < np; k++) {
                        new_ft = jl_substitute_var(new_ft,
                            (jl_tvar_t*)jl_svecref(new_dt->parameters, k),
                            jl_svecref(old_dt->parameters, k));
                    }
                    if (jl_has_free_typevars(old_ft)) {
                        if (!jl_has_free_typevars(new_ft) || !jl_types_struct_equiv(old_ft, new_ft)) {
                            fields_match = 0;
                            break;
                        }
                    }
                    else if (jl_has_free_typevars(new_ft) || !jl_types_equal(old_ft, new_ft)) {
                        fields_match = 0;
                        break;
                    }
                }
                JL_GC_POP();
                if (fields_match)
                    results[i] = old;
            }
        }

        // Step 8: Publish what the region deferred: the types that reference the
        // group, and the lazily computed supertypes and field types that do.
        // Drop any that reference a discarded duplicate (equivalent redefinition
        // kept the old type), so no unpublished type ever leaks into the global
        // caches. The layouts of the rest may fail, so they precede publishing any.
        {
            htable_t discarded;
            htable_new(&discarded, 0);
            size_t ndiscarded = 0;
            for (size_t i = 0; i < n; i++) {
                jl_datatype_t *dt = unwrap_to_datatype(results[i]);
                if (dt != datatypes[i]) {
                    ptrhash_put(&discarded, datatypes[i], datatypes[i]);
                    ptrhash_put(&discarded, datatypes[i]->name, datatypes[i]->name);
                    ndiscarded++;
                }
            }
            for (size_t j = 0; ndiscarded != 0 && j < dcache.lows.len; j++) {
                jl_value_t *e = jl_array_ptr_ref(dcache.list, j);
                if (e != NULL && type_references_any(e, &discarded))
                    jl_typegroup_region_drop(&dcache, j);
            }
            htable_free(&discarded);
        }
        jl_typecache_region_layouts(&dcache);
    }
    JL_CATCH {
        jl_typecache_region_end(&dcache, 0);
        JL_GC_POP();
        jl_rethrow();
    } }

    jl_typecache_region_end(&dcache, 1);

    // Build result tuple
    jl_value_t *result = jl_f_tuple(NULL, results, n);
    JL_GC_POP();
    return result;
}

#ifdef __cplusplus
}
#endif
