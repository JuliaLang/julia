// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  implementations of built-in functions
*/
#include "dtypes.h"
#include "julia_atomics.h"
#include "platform.h"

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <stdarg.h>
#include <setjmp.h>
#include <sys/types.h>
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#if defined(_OS_WINDOWS_)
#include <malloc.h>
#else
#include <unistd.h>
#endif
#include <ctype.h>
#include "julia.h"
#include "julia_internal.h"
#include "builtin_proto.h"
#include "intrinsics.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

jl_fptr_args_t const jl_builtin_f_addrs[jl_n_builtins] = {
#define BUILTIN_ADDRS(cname,jlname) &jl_f_##cname,
JL_BUILTIN_FUNCTIONS(BUILTIN_ADDRS)
#undef BUILTIN_ADDRS
};

const char *const jl_builtin_f_names[jl_n_builtins] = {
#define BUILTIN_F_NAMES(cname,jlname) XSTR(jl_f_##cname),
JL_BUILTIN_FUNCTIONS(BUILTIN_F_NAMES)
#undef BUILTIN_F_NAMES
};

jl_value_t *jl_builtin_instances[jl_n_builtins];

static const char *const jl_builtin_names[jl_n_builtins] = {
#define BUILTIN_NAMES(cname,jlname) jlname,
JL_BUILTIN_FUNCTIONS(BUILTIN_NAMES)
#undef BUILTIN_NAMES
};


// egal and object_id ---------------------------------------------------------

static int bits_equal(const void *a, const void *b, int sz) JL_NOTSAFEPOINT
{
    switch (sz) {
    case 1:  return *(uint8_t*)a == *(uint8_t*)b;
        // Let compiler constant folds the following, though we may not know alignment of them
    case 2:  return memcmp(a, b, 2) == 0;
    case 4:  return memcmp(a, b, 4) == 0;
    case 8:  return memcmp(a, b, 8) == 0;
    default: return memcmp(a, b, sz) == 0;
    }
}

// The frequently used jl_egal function deserves special attention when it
// comes to performance which is made challenging by the fact that the
// function has to handle quite a few different cases and because it is
// called recursively.  To optimize performance many special cases are
// handled with separate comparisons which can dramatically reduce the run
// time of the function.  The compiler can translate these simple tests
// with little effort, e.g., few registers are used.
//
// The complex cases require more effort and more registers to be translated
// efficiently.  The affected cases include comparing tuples and fields.  If
// the code to perform these operation would be inlined in the jl_egal
// function then the compiler would generate at the or close to the top of
// the function a prologue which saves all the callee-save registers and at
// the end the respective epilogue.  The result is that even the fast cases
// are slowed down.
//
// The solution is to keep the code in jl_egal simple and split out the
// (more) complex cases into their own functions which are marked with
// NOINLINE.
static int NOINLINE compare_svec(jl_svec_t *a, jl_svec_t *b) JL_NOTSAFEPOINT
{
    size_t i, l = jl_svec_len(a);
    if (l != jl_svec_len(b))
        return 0;
    for (i = 0; i < l; i++) {
        if (!jl_egal(jl_svecref(a, i), jl_svecref(b, i)))
            return 0;
    }
    return 1;
}

// Bytes of a primitive type that hold value bits. The remaining bytes up to
// jl_datatype_size are padding.
static inline size_t used_bytes(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    return (jl_datatype_nbits(dt) + 7) / 8;
}

static inline uint8_t last_byte_mask(jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    return (uint8_t)(0xff >> (used_bytes(dt) * 8 - jl_datatype_nbits(dt)));
}

static inline int primitive_bits_equal(const void *a, const void *b, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    size_t nb = used_bytes(dt);
    if (nb == 0)
        return 1;
    return (nb <= 1 || bits_equal(a, b, nb - 1)) &&
           ((((const uint8_t*)a)[nb - 1] ^ ((const uint8_t*)b)[nb - 1]) & last_byte_mask(dt)) == 0;
}

// See comment above for an explanation of NOINLINE.
// Without `pointers`, this compares only what is not a pointer. The pointers inside of an
// inline immutable are among those of the layout that contains it, so they are compared
// along with the other pointers of the outermost object, once each.
static int NOINLINE compare_fields_(const jl_value_t *a, const jl_value_t *b, jl_datatype_t *dt, int pointers) JL_NOTSAFEPOINT
{
    size_t nf = jl_datatype_nfields(dt);
    // npointers is used at end, but fetched here for locality with nfields.
    int npointers = pointers ? dt->layout->npointers : 0;
    for (size_t f = 0; f < nf; f++) {
        size_t offs = jl_field_offset(dt, f);
        char *ao = (char*)a + offs;
        char *bo = (char*)b + offs;
        if (jl_field_isptr(dt, f)) {
            // Save ptr recursion until the end -- only recurse if otherwise equal
            // Note that we also skip comparing the pointers for null here, because
            // null fields are rare so it can save CPU to delay this read too.
            continue;
        }
        else {
            jl_datatype_t *ft = (jl_datatype_t*)normalize_typeofbottom_layout_alias(jl_field_type_concrete(dt, f));
            if (jl_is_uniontype(ft)) {
                size_t idx = jl_field_size(dt, f) - 1;
                uint8_t asel = ((uint8_t*)ao)[idx];
                uint8_t bsel = ((uint8_t*)bo)[idx];
                if (asel != bsel)
                    return 0;
                ft = (jl_datatype_t*)normalize_typeofbottom_layout_alias(jl_nth_union_component((jl_value_t*)ft, asel));
            }
            else if (ft->layout->first_ptr >= 0) {
                // If the field is a inline immutable that can be undef
                // we need to check for undef first since undef struct
                // may have fields that are different but should still be treated as equal.
                int32_t idx = ft->layout->first_ptr;
                jl_value_t *ptra = ((jl_value_t**)ao)[idx];
                jl_value_t *ptrb = ((jl_value_t**)bo)[idx];
                if ((ptra == NULL) != (ptrb == NULL)) {
                    return 0;
                }
                else if (ptra == NULL) { // implies ptrb == NULL
                    continue; // skip this field (it is #undef)
                }
            }
            if (!ft->layout->flags.haspadding && ft->layout->flags.isbitsegal) {
                if (!bits_equal(ao, bo, ft->layout->size))
                    return 0;
            }
            else {
                if (jl_datatype_nfields(ft) == 0) {
                    // Odd-bit primitives have trailing unused bits, which are
                    // represented as padding even though they have no fields.
                    if (!primitive_bits_equal(ao, bo, ft))
                        return 0;
                }
                else if (!compare_fields_((jl_value_t*)ao, (jl_value_t*)bo, ft, 0))
                    return 0;
            }
        }
    }
    // If we've gotten here, the objects are bitwise equal, besides their pointer fields.
    // Now, we will recurse into jl_egal for the pointed-to elements, which might be
    // arbitrarily expensive.
    for (size_t p = 0; p < npointers; p++) {
        size_t offs = jl_ptr_offset(dt, p);
        jl_value_t *af = ((jl_value_t**)a)[offs];
        jl_value_t *bf = ((jl_value_t**)b)[offs];
        if (af != bf) {
            if (af == NULL || bf == NULL)
                return 0;
            if (!jl_egal(af, bf))
                return 0;
        }
    }
    return 1;
}

STATIC_INLINE int compare_fields(const jl_value_t *a, const jl_value_t *b, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    return compare_fields_(a, b, dt, 1);
}

// Whether two references can be of egal objects without looking into them. If not, sets `*eq` to 0. Returns
// whether they have to be looked into.
static int rc_egal_pending(const jl_value_t *a, const jl_value_t *b, int *eq) JL_NOTSAFEPOINT
{
    if (a == b)
        return 0;
    if (a == NULL || b == NULL || jl_typetagof(a) != jl_typetagof(b)) {
        *eq = 0;
        return 0;
    }
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(a);
    if (jl_isbits(dt)) {
        *eq = jl_egal__bits(a, b, dt);
        return 0;
    }
    return 1;
}

// `a === b` for objects of any depth: the pairs that remain to be compared are kept in a list
// instead of on the C stack. RCJulia mode needs this, since a stack overflow depends on the
// machine and on how much of the stack the caller has used. `pb` points to the data of a
// value of type `dtb`, which may be stored inline in another object. The recursion that
// remains is on types, including that into immutables that are stored inline, which nest as
// deeply as their type does.
int jl_rc_egal_data(const jl_value_t *a, const void *pb, jl_datatype_t *dtb)
{
    const jl_value_t *b = (const jl_value_t*)pb;
    jl_datatype_t *dt = dtb;
    if (a == b)
        return 1;
    if ((jl_datatype_t*)jl_typeof(a) != dt)
        return 0;
    arraylist_t work;
    arraylist_new(&work, 0);
    int eq = 1;
    while (1) {
        // here `a` and `b` are distinct objects of type `dt`
        if (dt == jl_simplevector_type) {
            size_t l = jl_svec_len(a);
            eq = l == jl_svec_len(b);
            for (size_t i = 0; eq && i < l; i++) {
                jl_value_t *ai = jl_svecref((void*)a, i), *bi = jl_svecref((void*)b, i);
                if (rc_egal_pending(ai, bi, &eq)) {
                    arraylist_push(&work, ai);
                    arraylist_push(&work, bi);
                }
            }
        }
        else if (jl_isbits(dt)) {
            // `jl_egal` could decide some of these by the address, but `b` may be stored inline
            eq = jl_egal__bits(a, b, dt);
        }
        else if (dt->name->mutabl || jl_is_kind((jl_value_t*)dt) || jl_datatype_nfields(dt) == 0 ||
                 dt->layout->npointers == 0) {
            // no recursion, or (for types) none into the values that a program builds
            uintptr_t dtag = dt->smalltag ? (uintptr_t)dt->smalltag << 4 : (uintptr_t)dt;
            eq = jl_egal__unboxed_(a, b, dtag);
        }
        else {
            eq = compare_fields_(a, b, dt, 0);
            for (size_t p = 0; eq && p < dt->layout->npointers; p++) {
                // compare what does not refer to something else first: a list usually differs from
                // its tail in the first element
                size_t offs = jl_ptr_offset(dt, p);
                jl_value_t *ap = ((jl_value_t**)a)[offs], *bp = ((jl_value_t**)b)[offs];
                if (rc_egal_pending(ap, bp, &eq)) {
                    arraylist_push(&work, ap);
                    arraylist_push(&work, bp);
                }
            }
        }
        do {
            if (!eq || work.len == 0) {
                arraylist_free(&work);
                return eq;
            }
            b = (const jl_value_t*)arraylist_pop(&work);
            a = (const jl_value_t*)arraylist_pop(&work);
            eq = a == b || (a != NULL && b != NULL && jl_typetagof(a) == jl_typetagof(b));
        } while (!eq || a == b);
        dt = (jl_datatype_t*)jl_typeof(a);
    }
}

int jl_rc_egal(const jl_value_t *a, const jl_value_t *b)
{
    return a == b || (jl_typetagof(a) == jl_typetagof(b) &&
                      jl_rc_egal_data(a, b, (jl_datatype_t*)jl_typeof(b)));
}

static int egal_types(const jl_value_t *a, const jl_value_t *b, jl_typeenv_t *env, int tvar_names) JL_NOTSAFEPOINT
{
    if (a == b)
        return 1;
    uintptr_t dtag = jl_typetagof(a);
    if (dtag != jl_typetagof(b))
        return 0;
    if (dtag == jl_datatype_tag << 4) {
        jl_datatype_t *dta = (jl_datatype_t*)a;
        jl_datatype_t *dtb = (jl_datatype_t*)b;
        if (dta->name != dtb->name)
            return 0;
        size_t i, l = jl_nparams(dta);
        if (jl_nparams(dtb) != l)
            return 0;
        for (i = 0; i < l; i++) {
            if (!egal_types(jl_tparam(dta, i), jl_tparam(dtb, i), env, tvar_names))
                return 0;
        }
        return 1;
    }
    if (dtag == jl_tvar_tag << 4) {
        jl_typeenv_t *pe = env;
        while (pe != NULL) {
            if (pe->var == (jl_tvar_t*)a)
                return pe->val == b;
            pe = pe->prev;
        }
        return 0;
    }
    if (dtag == jl_unionall_tag << 4) {
        jl_unionall_t *ua = (jl_unionall_t*)a;
        jl_unionall_t *ub = (jl_unionall_t*)b;
        if (tvar_names && ua->var->name != ub->var->name)
            return 0;
        if (!(egal_types(ua->var->lb, ub->var->lb, env, tvar_names) && egal_types(ua->var->ub, ub->var->ub, env, tvar_names)))
            return 0;
        jl_typeenv_t e = { ua->var, (jl_value_t*)ub->var, env };
        return egal_types(ua->body, ub->body, &e, tvar_names);
    }
    if (dtag == jl_uniontype_tag << 4) {
        return egal_types(((jl_uniontype_t*)a)->a, ((jl_uniontype_t*)b)->a, env, tvar_names) &&
            egal_types(((jl_uniontype_t*)a)->b, ((jl_uniontype_t*)b)->b, env, tvar_names);
    }
    if (dtag == jl_typeegal_tag << 4) {
        // `TypeEgal` parameters are egality keys: alpha-renamed parameters are
        // `==` but not `===`, so their `TypeEgal`s are distinct types. The
        // name-insensitive mode (tvar_names==0) must therefore still compare
        // the parameter by name.
        return egal_types(((jl_typeeq_t*)a)->T, ((jl_typeeq_t*)b)->T, env, 1);
    }
    if (dtag == jl_typeeq_tag << 4)
        return egal_types(((jl_typeeq_t*)a)->T, ((jl_typeeq_t*)b)->T, env, tvar_names);
    if (dtag == jl_vararg_tag << 4) {
        jl_vararg_t *vma = (jl_vararg_t*)a;
        jl_vararg_t *vmb = (jl_vararg_t*)b;
        // compare `T` as stored, like `jl_egal`: tuple construction turns a
        // bare `Vararg` into `Vararg{Any}`, so no type holds an unset `T`
        if (vma->T && vmb->T) {
            if (!egal_types(vma->T, vmb->T, env, tvar_names))
                return 0;
        }
        else if (vma->T || vmb->T) {
            return 0;
        }
        if (vma->N && vmb->N)
            return egal_types(vma->N, vmb->N, env, tvar_names);
        return !vma->N && !vmb->N;
    }
    assert(dtag == jl_symbol_tag << 4 || dtag == jl_module_tag << 4 || !((jl_datatype_t*)jl_typeof(a))->name->mutabl);
    return jl_egal__bitstag(a, b, dtag);
}

JL_DLLEXPORT int jl_types_struct_equiv(jl_value_t *a, jl_value_t *b)
{
    return egal_types(a, b, NULL, 0);
}

#ifndef JL_LIBRARY_STATIC
// in the static build the public jl_egal is an alias of ijl_egal (julia.h)
JL_DLLEXPORT int (jl_egal)(const jl_value_t *a JL_MAYBE_UNROOTED, const jl_value_t *b JL_MAYBE_UNROOTED) JL_NOTSAFEPOINT
{
    // warning: a,b may NOT have been gc-rooted by the caller
    return jl_egal(a, b);
}
#endif

JL_DLLEXPORT int jl_egal__unboxed(const jl_value_t *a JL_MAYBE_UNROOTED, const jl_value_t *b JL_MAYBE_UNROOTED, uintptr_t dtag) JL_NOTSAFEPOINT
{
    // warning: a,b may NOT have been gc-rooted by the caller
    return jl_egal__unboxed_(a, b, dtag);
}

JL_DLLEXPORT int jl_egal__bitstag(const jl_value_t *a JL_MAYBE_UNROOTED, const jl_value_t *b JL_MAYBE_UNROOTED, uintptr_t dtag) JL_NOTSAFEPOINT
{
    if (dtag < jl_max_tags << 4) {
        switch ((enum jl_small_typeof_tags)(dtag >> 4)) {
        case jl_int8_tag:
        case jl_uint8_tag:
        case jl_addrspacecore_tag:
            return *(uint8_t*)a == *(uint8_t*)b;
        case jl_int16_tag:
        case jl_uint16_tag:
            return *(uint16_t*)a == *(uint16_t*)b;
        case jl_int32_tag:
        case jl_uint32_tag:
        case jl_char_tag:
        case jl_intrinsic_tag:
            return *(uint32_t*)a == *(uint32_t*)b;
        case jl_int64_tag:
        case jl_uint64_tag:
            return *(uint64_t*)a == *(uint64_t*)b;
        case jl_ssavalue_tag:
        case jl_slotnumber_tag:
        case jl_argument_tag:
            return *(size_t*)a == *(size_t*)b;
        case jl_gotoifnot_tag:
            return compare_fields(a, b, jl_gotoifnot_type);
        case jl_returnnode_tag:
            return compare_fields(a, b, jl_returnnode_type);
        case jl_enternode_tag:
            return compare_fields(a, b, jl_enternode_type);
        case jl_pinode_tag:
            return compare_fields(a, b, jl_pinode_type);
        case jl_phinode_tag:
            return compare_fields(a, b, jl_phinode_type);
        case jl_phicnode_tag:
            return compare_fields(a, b, jl_phicnode_type);
        case jl_upsilonnode_tag:
            return compare_fields(a, b, jl_upsilonnode_type);
        case jl_globalref_tag:
            return compare_fields(a, b, jl_globalref_type);
        case jl_gotonode_tag:
            return *(size_t*)a == *(size_t*)b;
        case jl_quotenode_tag:
            return compare_fields(a, b, jl_quotenode_type);
        case jl_unionall_tag:
            return egal_types(a, b, NULL, 1);
        case jl_uniontype_tag:
            return compare_fields(a, b, jl_uniontype_type);
        case jl_typeeq_tag:
        case jl_typeegal_tag:
            return egal_types(a, b, NULL, 1);
        case jl_vararg_tag:
            return compare_fields(a, b, jl_vararg_type);
        case jl_task_tag:
        case jl_tvar_tag:
        case jl_symbol_tag:
        case jl_module_tag:
        case jl_bool_tag:
        case jl_nothing_tag:
        case jl_cancel_source_tag: // mutable: identity (a == b checked above)
        case jl_wait_entry_tag:    // mutable: identity (a == b checked above)
            return 0;
        case jl_simplevector_tag:
            return compare_svec((jl_svec_t*)a, (jl_svec_t*)b);
        case jl_string_tag: {
                size_t l = jl_string_len(a);
                if (jl_string_len(b) != l)
                    return 0;
                return !memcmp(jl_string_data(a), jl_string_data(b), l);
            }
        case jl_datatype_tag: {
                jl_datatype_t *dta = (jl_datatype_t*)a;
                jl_datatype_t *dtb = (jl_datatype_t*)b;
                if (dta->name != dtb->name)
                    return 0;
                if (dta->name != jl_tuple_typename && (dta->isconcretetype || dtb->isconcretetype))
                    return 0;
                return compare_svec(dta->parameters, dtb->parameters);
            }
#ifndef NDEBUG
        default:
#endif
        case jl_max_tags:
        case jl_null_tag:
        case jl_typeofbottom_tag:
        case jl_tags_count:
            abort();
        }
    }
    return jl_egal__bits(a, b, (jl_datatype_t*)dtag);
}

inline int jl_egal__bits(const jl_value_t *a JL_MAYBE_UNROOTED, const jl_value_t *b JL_MAYBE_UNROOTED, jl_datatype_t *dt) JL_NOTSAFEPOINT
{
    size_t sz = jl_datatype_size(dt);
    if (sz == 0)
        return 1;
    size_t nf = jl_datatype_nfields(dt);
    if (nf == 0)
        return dt->layout->flags.haspadding ? primitive_bits_equal(a, b, dt) : bits_equal(a, b, sz);
    if (!dt->layout->flags.haspadding && dt->layout->flags.isbitsegal)
        return bits_equal(a, b, sz);
    return compare_fields(a, b, dt);
}

// object_id ------------------------------------------------------------------

static uintptr_t bits_hash(const void *b, size_t sz) JL_NOTSAFEPOINT
{
    switch (sz) {
    case 1:  return int32hash(*(const int8_t*)b);
    case 2:  return int32hash(jl_load_unaligned_i16(b));
    case 4:  return int32hash(jl_load_unaligned_i32(b));
#ifdef _P64
    case 8:  return int64hash(jl_load_unaligned_i64(b));
#else
    case 8:  return int64to32hash(jl_load_unaligned_i64(b));
#endif
    default:
#ifdef _P64
        return memhash((const char*)b, sz);
#else
        return memhash32((const char*)b, sz);
#endif
    }
}

static uintptr_t NOINLINE hash_svec(jl_svec_t *v) JL_NOTSAFEPOINT
{
    uintptr_t h = 0;
    size_t i, l = jl_svec_len(v);
    for (i = 0; i < l; i++) {
        jl_value_t *x = jl_svecref(v, i);
        uintptr_t u = (x == NULL) ? 0 : jl_object_id(x);
        h = bitmix(h, u);
    }
    return h;
}

static uintptr_t immut_id_(jl_datatype_t *dt, jl_value_t *v, uintptr_t h) JL_NOTSAFEPOINT;

typedef struct _varidx {
    jl_tvar_t *var;
    struct _varidx *prev;
} jl_varidx_t;

static uintptr_t type_object_id_(jl_value_t *v, jl_varidx_t *env) JL_NOTSAFEPOINT
{
    if (v == NULL)
        return 0;
    jl_datatype_t *tv = (jl_datatype_t*)jl_typeof(v);
    if (tv == jl_tvar_type) {
        jl_varidx_t *pe = env;
        int i = 0;
        while (pe != NULL) {
            if (pe->var == (jl_tvar_t*)v)
                return (i<<8) + 42;
            i++;
            pe = pe->prev;
        }
        uintptr_t bits = jl_astaggedvalue(v)->header;
        if (bits & GC_PERM)
            return ((uintptr_t*)v)[-2];
        return inthash((uintptr_t)v);
    }
    if (tv == jl_uniontype_type) {
        return bitmix(bitmix(jl_object_id((jl_value_t*)tv),
                             type_object_id_(((jl_uniontype_t*)v)->a, env)),
                      type_object_id_(((jl_uniontype_t*)v)->b, env));
    }
    if (tv == jl_typeeq_type || tv == jl_typeegal_type) {
        return bitmix(jl_object_id((jl_value_t*)tv),
                      type_object_id_(((jl_typeeq_t*)v)->T, env));
    }
    if (tv == jl_unionall_type) {
        jl_unionall_t *u = (jl_unionall_t*)v;
        uintptr_t h = u->var->name->hash;
        h = bitmix(h, type_object_id_(u->var->lb, env));
        h = bitmix(h, type_object_id_(u->var->ub, env));
        jl_varidx_t e = { u->var, env };
        return bitmix(h, type_object_id_(u->body, &e));
    }
    if (tv == jl_datatype_type) {
        jl_datatype_t *dtv = (jl_datatype_t*)v;
        if (dtv->isconcretetype)
            return dtv->hash;
        uintptr_t h = ~dtv->name->hash;
        size_t i, l = jl_nparams(v);
        for (i = 0; i < l; i++) {
            h = bitmix(h, type_object_id_(jl_tparam(v, i), env));
        }
        return h;
    }
    if (tv == jl_vararg_type) {
        jl_vararg_t *vm = (jl_vararg_t*)v;
        jl_value_t *t = vm->T ? vm->T : (jl_value_t*)jl_any_type;
        jl_value_t *n = vm->N ? vm->N : jl_nothing;
        return bitmix(type_object_id_(t, env),
            type_object_id_(n, env));
    }
    if (tv == jl_symbol_type)
        return ((jl_sym_t*)v)->hash;
    if (tv == jl_module_type)
        return ((jl_module_t*)v)->hash;
    assert(!tv->name->mutabl);
    return immut_id_(tv, v, tv->hash);
}

static uintptr_t immut_id_(jl_datatype_t *dt, jl_value_t *v, uintptr_t h) JL_NOTSAFEPOINT
{
    size_t sz = jl_datatype_size(dt);
    if (sz == 0)
        return ~h;
    size_t f, nf = jl_datatype_nfields(dt);
    if (nf == 0 || (!dt->layout->flags.haspadding && dt->layout->flags.isbitsegal && dt->layout->npointers == 0)) {
        // operate element-wise if there are unused bits inside,
        // otherwise just take the whole data block at once
        // a few select pointers (notably symbol) also have special hash values
        // which may affect the stability of the objectid hash, even though
        // they don't affect egal comparison
        if (nf == 0 && dt->layout->flags.haspadding) {
            // hash only the value bits, so padding cannot perturb the hash
            size_t nb = used_bytes(dt);
            void *buf = alloca(nb);
            memcpy(buf, v, nb);
            ((uint8_t*)buf)[nb - 1] &= last_byte_mask(dt);
            return bits_hash(buf, nb) ^ h;
        }
        return bits_hash(v, sz) ^ h;
    }
    if (dt == jl_unionall_type)
        return type_object_id_(v, NULL);
    for (f = 0; f < nf; f++) {
        size_t offs = jl_field_offset(dt, f);
        char *vo = (char*)v + offs;
        uintptr_t u;
        if (jl_field_isptr(dt, f)) {
            jl_value_t *f = *(jl_value_t**)vo;
            u = (f == NULL) ? 0 : jl_object_id(f);
        }
        else {
            jl_datatype_t *fieldtype = (jl_datatype_t*)normalize_typeofbottom_layout_alias(jl_field_type_concrete(dt, f));
            if (jl_is_uniontype(fieldtype)) {
                uint8_t sel = ((uint8_t*)vo)[jl_field_size(dt, f) - 1];
                fieldtype = (jl_datatype_t*)normalize_typeofbottom_layout_alias(jl_nth_union_component((jl_value_t*)fieldtype, sel));
            }
            assert(jl_is_datatype(fieldtype) && !fieldtype->name->abstract && !fieldtype->name->mutabl);
            int32_t first_ptr = fieldtype->layout->first_ptr;
            if (first_ptr >= 0 && ((jl_value_t**)vo)[first_ptr] == NULL) {
                // If the field is a inline immutable that can be undef
                // we need to check for undef first since undef struct
                // may have fields that are different but should still be treated as equal.
                u = 0;
            }
            else {
                u = immut_id_(fieldtype, (jl_value_t*)vo, 0);
            }
        }
        h = bitmix(h, u);
    }
    return h;
}

static uintptr_t NOINLINE jl_object_id__cold(uintptr_t tv, jl_value_t *v) JL_NOTSAFEPOINT
{
    jl_datatype_t *dt = (jl_datatype_t*)jl_to_typeof(tv);
    if (dt->name->mutabl) {
        if (dt == jl_string_type) {
#ifdef _P64
            return memhash_seed(jl_string_data(v), jl_string_len(v), 0xedc3b677);
#else
            return memhash32_seed(jl_string_data(v), jl_string_len(v), 0xedc3b677);
#endif
        }
        if (dt == jl_simplevector_type)
            return hash_svec((jl_svec_t*)v);
        if (dt == jl_datatype_type) {
            jl_datatype_t *dtv = (jl_datatype_t*)v;
            uintptr_t h = ~dtv->name->hash;
            return bitmix(h, hash_svec(dtv->parameters));
        }
        if (dt == jl_module_type) {
            jl_module_t *m = (jl_module_t*)v;
            return m->hash;
        }
        uintptr_t bits = jl_astaggedvalue(v)->header;
        if (bits & GC_PERM)
            return ((uintptr_t*)v)[-2];
        return inthash((uintptr_t)v);
    }
    return immut_id_(dt, v, dt->hash);
}

JL_DLLEXPORT inline uintptr_t jl_object_id_(uintptr_t tv, jl_value_t *v) JL_NOTSAFEPOINT
{
    if (tv == jl_symbol_tag << 4) {
        return ((jl_sym_t*)v)->hash;
    }
    else if (tv == jl_datatype_tag << 4) {
        jl_datatype_t *dtv = (jl_datatype_t*)v;
        // dt->hash is an egal-consistent object id for any datatype (concrete ones already
        // use it); reuse it for non-concrete ones too rather than rehashing on every call.
        if (dtv->hash)
            return dtv->hash;
    }
    else if (tv == (uintptr_t)jl_typename_type) {
        return ((jl_typename_t*)v)->hash;
    }
    return jl_object_id__cold(tv, v);
}


JL_DLLEXPORT uintptr_t jl_object_id(jl_value_t *v) JL_NOTSAFEPOINT
{
    return jl_object_id_(jl_typetagof(v), v);
}

// eq hash table --------------------------------------------------------------

#include "iddict.c"
#include "idset.c"

// object model and type primitives -------------------------------------------

JL_CALLABLE(jl_f_is)
{
    JL_NARGS(===, 2, 2);
    if (__unlikely(jl_current_task->rcjulia))
        return jl_rc_egal(args[0], args[1]) ? jl_true : jl_false;
    return jl_egal(args[0], args[1]) ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_typeof)
{
    JL_NARGS(typeof, 1, 1);
    return jl_typeof(args[0]);
}

JL_CALLABLE(jl_f_has_free_typevars)
{
    JL_NARGS(has_free_typevars, 1, 1);
    return jl_has_free_typevars(args[0]) ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_sizeof)
{
    JL_NARGS(sizeof, 1, 1);
    jl_value_t *x = args[0];
    if (jl_is_unionall(x) || jl_is_uniontype(x)) {
        x = jl_unwrap_unionall(x);
        size_t elsize = 0;
        int isinline = jl_uniontype_size(x, &elsize);
        if (isinline)
            return jl_box_long(elsize);
        if (!jl_is_datatype(x))
            jl_error("Argument is an abstract type and does not have a definite size.");
    }
    if (jl_is_datatype(x)) {
        jl_datatype_t *dx = (jl_datatype_t*)x;
        if (!jl_struct_try_layout(dx)) {
            if (dx->name->abstract)
                jl_errorf("Abstract type %s does not have a definite size.", jl_symbol_name(dx->name->name));
            else
                jl_errorf("Argument is an incomplete %s type and does not have a definite size.", jl_symbol_name(dx->name->name));
        }
        if (jl_is_genericmemory_type(dx) ||    // non-concrete ones have no layout
            jl_is_layout_opaque(dx->layout) ||
            dx == jl_cancel_source_type ||     // variable-sized (layout covers only the fixed fields)
            dx == jl_wait_entry_type)          // variable-sized likewise
            jl_errorf("Type %s does not have a definite size.", jl_symbol_name(dx->name->name));
        return jl_box_long(jl_datatype_size(x));
    }
    if (jl_is_typeeq(x))
        jl_error("Abstract type Type does not have a definite size.");
    if (x == jl_bottom_type)
        jl_error("The empty type does not have a definite size since it does not have instances.");
    if (jl_is_string(x))
        return jl_box_long(jl_string_len(x));
    if (jl_is_symbol(x))
        return jl_box_long(strlen(jl_symbol_name((jl_sym_t*)x)));
    if (jl_is_svec(x))
        return jl_box_long((1+jl_svec_len(x))*sizeof(void*));
    if (jl_is_cancel_source(x)) {
        // variable-sized: one link entry per parent follows the fixed fields
        jl_cancel_source_t *cs = (jl_cancel_source_t*)x;
        return jl_box_long(sizeof(jl_cancel_source_t) +
                           cs->nparents * sizeof(jl_cancel_parent_link_t));
    }
    if (jl_is_wait_entry(x)) {
        // variable-sized: one wait slot per `nslots` follows the fixed fields
        jl_wait_entry_t *w = (jl_wait_entry_t*)x;
        return jl_box_long(sizeof(jl_wait_entry_t) +
                           w->nslots * sizeof(jl_wait_slot_t));
    }
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(x);
    assert(jl_is_datatype(dt));
    assert(!dt->name->abstract);
    size_t sz = dt->layout->size;
    if (jl_is_genericmemory(x))
        sz = (sz + (dt->layout->flags.arrayelem_isunion ? 1 : 0)) * ((jl_genericmemory_t*)x)->length;
    return jl_box_long(sz);
}

JL_CALLABLE(jl_f_bitsizeof)
{
    JL_NARGS(bitsizeof, 1, 1);
    jl_value_t *x = args[0];
    // Only primitive types have a bit size: for anything else, padding bits could be
    // counted or excluded, and either choice would be hard to revise once relied upon.
    jl_value_t *t = jl_is_type(x) ? x : jl_typeof(x);
    if (!jl_is_datatype(t))
        jl_error("Only a primitive DataType or an instance of one has a bit size.");
    if (!jl_is_primitivetype(t))
        jl_errorf("Type %s is not a primitive type and has no bit size.", jl_typename_str(t));
    return jl_box_long(jl_datatype_nbits((jl_datatype_t*)t));
}

JL_CALLABLE(jl_f_issubtype)
{
    JL_NARGS(<:, 2, 2);
    jl_value_t *a = args[0], *b = args[1];
    JL_TYPECHK(<:, type, a);
    JL_TYPECHK(<:, type, b);
    return (jl_subtype(a,b) ? jl_true : jl_false);
}

JL_CALLABLE(jl_f_isa)
{
    JL_NARGS(isa, 2, 2);
    JL_TYPECHK(isa, type, args[1]);
    return (jl_isa(args[0],args[1]) ? jl_true : jl_false);
}

JL_CALLABLE(jl_f_typeassert)
{
    JL_NARGS(typeassert, 2, 2);
    JL_TYPECHK(typeassert, type, args[1]);
    if (!jl_isa(args[0],args[1]))
        jl_type_error("typeassert", args[1], args[0]);
    return args[0];
}

JL_CALLABLE(jl_f_throw)
{
    JL_NARGS(throw, 1, 1);
    jl_throw(args[0]);
    return jl_nothing;
}

// _rethrow([exc]) - continue the propagation of the exception being handled
JL_CALLABLE(jl_f__rethrow)
{
    JL_NARGS(_rethrow, 0, 1);
    jl_task_t *ct = jl_current_task;
    // Under RCJulia mode only an exception caught since the mode was entered may
    // be observed: what its caller was handling is not among the arguments of
    // the call.
    if (__unlikely(ct->rcjulia) && jl_excstack_state(ct) <= ct->rc_excstack)
        jl_capability_error("_rethrow");
    if (nargs == 1)
        jl_rethrow_other(args[0]);
    jl_rethrow();
    return jl_nothing;
}

JL_CALLABLE(jl_f_throw_methoderror)
{
    JL_NARGSV(throw_methoderror, 1);
    size_t world = jl_get_tls_world_age();
    jl_method_error(args[0], &args[1], nargs, world);
    return jl_nothing;
}

JL_CALLABLE(jl_f_ifelse)
{
    JL_NARGS(ifelse, 3, 3);
    JL_TYPECHK(ifelse, bool, args[0]);
    return (args[0] == jl_false ? args[2] : args[1]);
}

JL_CALLABLE(jl_f_current_scope)
{
    jl_check_rc("current_scope");
    JL_NARGS(current_scope, 0, 0);
    return jl_current_task->scope;
}

JL_CALLABLE(jl_f__new_cancel_source)
{
    jl_check_rc("_new_cancel_source");
    // each argument is a parent CancellationTokenSource (checked, along
    // with distinctness, by jl_new_cancel_source); no arguments makes a
    // root source
    return jl_new_cancel_source(args, nargs);
}

// cancellation_point!(src::Union{Nothing, Core.CancellationTokenSource})::UInt8
// Returns a status byte: 0x00 nothing pending; the (nonzero) severity if
// `src` is cancelled; the 0x40 bit is set if a preempt (cooperative yield)
// request is pending.
// N.B.: this runtime version only *checks* the source. Publishing the source
// into `ct->bound_cancel_token` is done exclusively by the codegen'ed
// lowering: the binding describes the async-interruptible region that the
// CancellationLowering pass produces around the compiled cancellation point
// (reset_ctx), which has no interpreter equivalent.
JL_CALLABLE(jl_f_cancellation_point)
{
    jl_check_rc("cancellation_point!");
    JL_NARGS(cancellation_point!, 1, 1);
    jl_task_t *ct = jl_current_task;
    jl_value_t *src = args[0];
    // A cancellation point is also a GC safepoint (the compiled lowering
    // emits one): keep that for the interpreted/fallback path too, so a
    // polling loop that never reaches the specialized lowering cannot
    // starve a stop-the-world request.
    jl_gc_safepoint();
    uint8_t st = 0;
    if (src != jl_nothing) {
        JL_TYPECHK(cancellation_point!, cancel_source, src);
        st = jl_atomic_load_relaxed(&((jl_cancel_source_t*)src)->state);
    }
    // The 0x40 bit reports a pending cooperative-yield request. The
    // compiled lowering additionally reports a delivered preempt shootdown
    // (the reset point's setjmp returning JL_RESET_CODE_PREEMPT), which has
    // no interpreter equivalent - just as there is no interpreted reset
    // region - but the shootdown also sets preempt_request, so the request
    // is never lost here.
    if (jl_atomic_load_relaxed(&ct->preempt_request))
        st |= 0x40;
    return jl_box_uint8(st);
}

// apply ----------------------------------------------------------------------

static NOINLINE jl_svec_t *_copy_to(size_t newalloc, jl_value_t **oldargs, size_t oldalloc) JL_CANSAFEPOINT
{
    size_t j;
    jl_svec_t *newheap = jl_alloc_svec_uninit(newalloc);
    jl_value_t **newargs = jl_svec_data(newheap);
    for (j = 0; j < oldalloc; j++)
        newargs[j] = oldargs[j];
    for (; j < newalloc; j++)
        newargs[j] = NULL;
    return newheap;
}

STATIC_INLINE void _grow_to(jl_value_t **root, jl_value_t ***oldargs, jl_svec_t **arg_heap, size_t *n_alloc, size_t newalloc, size_t extra) JL_CANSAFEPOINT
{
    size_t oldalloc = *n_alloc;
    if (oldalloc >= newalloc)
        return;
    if (extra)
        // grow by an extra 50% if newalloc is still only a guess
        newalloc += oldalloc / 2 + 16;
    JL_GC_PROMISE_ROOTED(*oldargs);
    jl_svec_t *newheap = _copy_to(newalloc, *oldargs, oldalloc);
    *root = (jl_value_t*)newheap;
    *arg_heap = newheap;
    *oldargs = jl_svec_data(newheap);
    *n_alloc = newalloc;
}


static jl_value_t *jl_arrayref(jl_array_t *a, size_t i) JL_CANSAFEPOINT
{
    return jl_memoryrefget(jl_memoryrefindex(a->ref, i), 0);
}

JL_CALLABLE(jl_f__apply_iterate)
{
    JL_NARGSV(_apply_iterate, 2);
    jl_value_t *iterate = args[0];
    jl_value_t *f = args[1];
    assert(iterate);
    args += 1;
    nargs -= 1;
    // In RCJulia mode only tuple/svec/NamedTuple splatting is
    // permitted (checked in the sizing loop below): splatting Memory/Array
    // reads mutable memory, and the generic path calls `iterate` natively.
    // The fast paths are skipped so the final apply stays checked.
    int pure = jl_current_task->rcjulia != 0;
    if (nargs == 2 && !pure) {
        // some common simple cases
        if (f == BUILTIN(svec)) {
            if (jl_is_svec(args[1]))
                return args[1];
            if (jl_is_genericmemory(args[1])) {
                jl_genericmemory_t *mem = (jl_genericmemory_t*)args[1];
                size_t n = mem->length;
                jl_svec_t *t = jl_alloc_svec(n);
                JL_GC_PUSH1(&t);
                for (size_t i = 0; i < n; i++) {
                    jl_svecset(t, i, jl_genericmemoryref(mem, i));
                }
                JL_GC_POP();
                return (jl_value_t*)t;
            }
            if (jl_is_array(args[1])) {
                size_t n = jl_array_len(args[1]);
                jl_svec_t *t = jl_alloc_svec(n);
                JL_GC_PUSH1(&t);
                for (size_t i = 0; i < n; i++) {
                    jl_svecset(t, i, jl_arrayref((jl_array_t*)args[1], i));
                }
                JL_GC_POP();
                return (jl_value_t*)t;
            }
        }
        else if (f == BUILTIN(tuple)) {
            if (jl_is_tuple(args[1]))
                return args[1];
            if (jl_is_svec(args[1]))
                return jl_f_tuple(NULL, jl_svec_data(args[1]), jl_svec_len(args[1]));
        }
        // optimization for `f(svec...)`
        if (jl_is_svec(args[1]))
            return jl_apply_generic(f, jl_svec_data(args[1]), jl_svec_len(args[1]));
    }
    // estimate how many real arguments we appear to have
    size_t precount = 1;
    size_t extra = 0;
    size_t i;
    for (i = 1; i < nargs; i++) {
        if (jl_is_svec(args[i])) {
            precount += jl_svec_len(args[i]);
        }
        else if (jl_is_tuple(args[i]) || jl_is_namedtuple(args[i])) {
            precount += jl_nfields(args[i]);
        }
        else if (pure) {
            jl_capability_error("_apply_iterate");
        }
        else if (jl_is_genericmemory(args[i])) {
            precount += ((jl_genericmemory_t*)args[i])->length;
        }
        else if (jl_is_array(args[i])) {
            precount += jl_array_len(args[i]);
        }
        else {
            extra += 1;
        }
    }
    // allocate space for the argument array and gc roots for it
    // based on our previous estimates
    // use the stack if we have a good estimate that it is small
    // otherwise, use the heap and grow it incrementally
    // and if there are any extra elements, we'll also need a couple extra roots
    int onstack = (precount + 32 * extra < jl_page_size / sizeof(jl_value_t*));
    size_t stackalloc = onstack ? (precount + 4 * extra + (extra ? 16 : 0)) : 1;
    size_t n_alloc;
    jl_value_t **roots;
    JL_GC_PUSHARGS(roots, stackalloc + (extra ? 2 : 0));
    jl_value_t **newargs;
    jl_svec_t *arg_heap = NULL;
    if (onstack) {
        newargs = roots;
        n_alloc = stackalloc;
    }
    else {
        // put arguments on the heap if there are too many
        newargs = NULL;
        n_alloc = precount;
        if (extra)
            // grow by an extra 50% if newalloc is still only a guess
            n_alloc += n_alloc / 2 + 16;
        arg_heap = jl_alloc_svec(n_alloc);
        roots[0] = (jl_value_t*)arg_heap;
        newargs = jl_svec_data(arg_heap);
    }
    newargs[0] = f;
    precount -= 1;
    size_t n = 1;
    for (i = 1; i < nargs; i++) {
        jl_value_t *ai = args[i];
        if (jl_is_svec(ai)) {
            jl_svec_t *t = (jl_svec_t*)ai;
            size_t j, al = jl_svec_len(t);
            precount = (precount > al) ? precount - al : 0;
            _grow_to(&roots[0], &newargs, &arg_heap, &n_alloc, n + precount + al, extra);
            assert(newargs != NULL); // inform GCChecker that we didn't write a NULL here
            for (j = 0; j < al; j++) {
                jl_value_t *val = jl_svecref(t, j);
                if (arg_heap)
                    jl_gc_write(arg_heap, newargs[n], jl_value_t, val);
                else
                    newargs[n] = val;
                n++;
            }
        }
        else if (jl_is_tuple(ai) || jl_is_namedtuple(ai)) {
            size_t j, al = jl_nfields(ai);
            precount = (precount > al) ? precount - al : 0;
            _grow_to(&roots[0], &newargs, &arg_heap, &n_alloc, n + precount + al, extra);
            assert(newargs != NULL); // inform GCChecker that we didn't write a NULL here
            for (j = 0; j < al; j++) {
                // jl_fieldref may allocate.
                jl_value_t *val = jl_fieldref(ai, j);
                if (arg_heap)
                    jl_gc_write(arg_heap, newargs[n], jl_value_t, val);
                else
                    newargs[n] = val;
                n++;
            }
        }
        else if (jl_is_genericmemory(ai)) {
            jl_genericmemory_t *mem = (jl_genericmemory_t*)ai;
            size_t j, al = mem->length;
            precount = (precount > al) ? precount - al : 0;
            _grow_to(&roots[0], &newargs, &arg_heap, &n_alloc, n + precount + al, extra);
            assert(newargs != NULL); // inform GCChecker that we didn't write a NULL here
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(mem))->layout;
            if (layout->flags.arrayelem_isboxed) {
                for (j = 0; j < al; j++) {
                    jl_value_t *arg = jl_genericmemory_ptr_ref(mem, j);
                    // apply with array splatting may have embedded NULL value (#11772)
                    if (__unlikely(arg == NULL))
                        jl_throw(jl_undefref_exception);
                    if (arg_heap)
                        jl_gc_write(arg_heap, newargs[n], jl_value_t, arg);
                    else
                        newargs[n] = arg;
                    n++;
                }
            }
            else {
                for (j = 0; j < al; j++) {
                    jl_value_t *val = jl_genericmemoryref(mem, j);
                    if (arg_heap)
                        jl_gc_write(arg_heap, newargs[n], jl_value_t, val);
                    else
                        newargs[n] = val;
                    n++;
                }
            }
        }
        else if (jl_is_array(ai)) {
            jl_array_t *aai = (jl_array_t*)ai;
            size_t j, al = jl_array_len(aai);
            precount = (precount > al) ? precount - al : 0;
            _grow_to(&roots[0], &newargs, &arg_heap, &n_alloc, n + precount + al, extra);
            assert(newargs != NULL); // inform GCChecker that we didn't write a NULL here
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(aai->ref.mem))->layout;
            if (layout->flags.arrayelem_isboxed) {
                for (j = 0; j < al; j++) {
                    jl_value_t *arg = jl_array_ptr_ref(aai, j);
                    // apply with array splatting may have embedded NULL value (#11772)
                    if (__unlikely(arg == NULL))
                        jl_throw(jl_undefref_exception);
                    if (arg_heap)
                        jl_gc_write(arg_heap, newargs[n], jl_value_t, arg);
                    else
                        newargs[n] = arg;
                    n++;
                }
            }
            else {
                for (j = 0; j < al; j++) {
                    jl_value_t *val = jl_arrayref(aai, j);
                    if (arg_heap)
                        jl_gc_write(arg_heap, newargs[n], jl_value_t, val);
                    else
                        newargs[n] = val;
                    n++;
                }
            }
        }
        else {
            assert(extra > 0);
            jl_value_t *args[2];
            args[0] = ai;
            jl_value_t *next = jl_apply_generic(iterate, args, 1);
            while (next != jl_nothing) {
                roots[stackalloc] = next;
                jl_value_t *value = jl_get_nth_field_checked(next, 0);
                roots[stackalloc + 1] = value;
                jl_value_t *state = jl_get_nth_field_checked(next, 1);
                roots[stackalloc] = state;
                _grow_to(&roots[0], &newargs, &arg_heap, &n_alloc, n + precount + 1, extra);
                JL_GC_ASSERT_LIVE(value);
                if (arg_heap)
                    jl_gc_wb(arg_heap, (void*)&newargs[n], value);
                newargs[n++] = value;
                roots[stackalloc + 1] = NULL;
                JL_GC_ASSERT_LIVE(state);
                args[1] = state;
                next = jl_apply_generic(iterate, args, 2);
            }
            roots[stackalloc] = NULL;
            extra -= 1;
        }
    }
    if (arg_heap) {
        // optimization: keep only the first root, free the others
#ifndef __clang_gcanalyzer__
        ((void**)roots)[-2] = (void*)JL_GC_ENCODE_PUSHARGS(1);
#endif
    }
    jl_value_t *result = pure ? jl_rc_apply(newargs, n) : jl_apply(newargs, n);
    JL_GC_POP();
    return result;
}

// Every span must be a rooted argument buffer, as for an ordinary call.
JL_DLLEXPORT jl_value_t *jl_apply_generic_spans(jl_value_t *F, size_t nspans, ...)
{
    va_list ap;
    uint32_t n = 0;
    va_start(ap, nspans);
    for (size_t i = 0; i < nspans; i++) {
        (void)va_arg(ap, jl_value_t**);
        if (__builtin_add_overflow(n, va_arg(ap, size_t), &n)) {
            va_end(ap);
            jl_throw(jl_memory_exception);
        }
    }
    va_end(ap);
    int onstack = n < jl_page_size / sizeof(jl_value_t*);
    jl_value_t **roots;
    JL_GC_PUSHARGS(roots, onstack ? n : 1);
    jl_value_t **newargs = roots;
    if (!onstack) {
        jl_svec_t *arg_heap = jl_alloc_svec_uninit(n);
        roots[0] = (jl_value_t*)arg_heap;
        newargs = jl_svec_data(arg_heap);
    }
    size_t k = 0;
    va_start(ap, nspans);
    for (size_t i = 0; i < nspans; i++) {
        jl_value_t **data = va_arg(ap, jl_value_t**);
        size_t len = va_arg(ap, size_t);
        for (size_t j = 0; j < len; j++)
            newargs[k++] = jl_atomic_load_relaxed((_Atomic(jl_value_t*)*)data + j);
    }
    va_end(ap);
    jl_value_t *result = jl_apply_generic(F, newargs, n);
    JL_GC_POP();
    return result;
}

// this is like a regular call, but always runs in the newest world
JL_CALLABLE(jl_f_invokelatest)
{
    jl_check_rc("invokelatest");
    JL_NARGSV(invokelatest, 1);
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    if (!ct->ptls->in_pure_callback)
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
    jl_value_t *ret = jl_apply(args, nargs);
    ct->world_age = last_age;
    return ret;
}

// Like invokelatest, but runs in the specified world.
// If world > jl_atomic_load_acquire(&jl_world_counter), run in the latest world.
JL_CALLABLE(jl_f_invoke_in_world)
{
    jl_check_rc("invoke_in_world");
    JL_NARGSV(invoke_in_world, 2);
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    JL_TYPECHK(invoke_in_world, ulong, args[0]);
    size_t world = jl_unbox_ulong(args[0]);
    if (!ct->ptls->in_pure_callback) {
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
        if (ct->world_age > world)
            ct->world_age = world;
    }
    jl_value_t *ret = jl_apply(&args[1], nargs - 1);
    ct->world_age = last_age;
    return ret;
}

// Enter RCJulia mode: freeze the task's world age to `args[0]` and
// apply `args[1:end]` with every impure primitive operation trapped (throwing
// CapabilityError). Any call that completes under the mode is
// `:foldable` by construction; `:nothrow` is deliberately not implied — a
// consistent throw (including the traps themselves) is a foldable outcome.
static jl_value_t *rcjulia_call(jl_value_t **args, uint32_t nargs) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    uint16_t last_rc = ct->rcjulia;
    jl_value_t *ret = NULL;
    size_t world = jl_unbox_ulong(args[0]);
    // nested entries must not raise the frozen world: the outer mode's
    // execution would otherwise observe state its own world cannot see.
    // Decide this before the world is limited to the newest one, since which
    // one that is depends on when the call is made.
    if (last_rc && world > last_age)
        jl_capability_error("_rcjulia_call");
    size_t max_world = jl_atomic_load_acquire(&jl_world_counter);
    if (world > max_world)
        world = max_world;
    if (last_rc == UINT16_MAX)
        jl_capability_error("depth_limit");
    // A trap is an outcome of the outermost entry: nested entries pass it on. An
    // outermost entry can itself run while another one unwinds (from a finalizer
    // or a generator, which are outside of the mode), so save the state of that.
    jl_sym_t *last_trap = ct->rc_trap;
    size_t last_excstack = ct->rc_excstack;
    // Nor are the rounding mode and the treatment of subnormals that the caller has set among
    // the arguments. Nothing inside changes them, so a nested entry has the default state.
    uint64_t last_fpctrl = 0;
    size_t last_depth = ct->rc_depth;
    uint16_t last_interpret = ct->rc_interpret;
    // what compiled code may assume about the frames below it is only known for its own world
    if (last_rc && world != last_age)
        ct->rc_interpret = 1;
    if (!last_rc) {
        ct->rc_trap = NULL;
        ct->rc_depth = 0; // and `rc_frames` is NULL
        last_fpctrl = jl_fpctrl_enter_default();
    }
    JL_TRY {
        ct->world_age = world;
        ct->rcjulia = last_rc + 1;
        ct->rc_excstack = jl_excstack_state(ct);
        ret = jl_rc_apply(&args[1], nargs - 1);
        ct->world_age = last_age;
        ct->rcjulia = last_rc;
        ct->rc_excstack = last_excstack;
        ct->rc_depth = last_depth;
        ct->rc_interpret = last_interpret;
    }
    JL_CATCH {
        ct->world_age = last_age;
        ct->rcjulia = last_rc;
        ct->rc_excstack = last_excstack;
        ct->rc_depth = last_depth;
        ct->rc_interpret = last_interpret;
        jl_sym_t *trap = ct->rc_trap;
        if (!last_rc) {
            ct->rc_trap = last_trap;
            jl_fpctrl_restore(last_fpctrl);
        }
        // throw the trap itself if a handler in the runtime replaced it
        if (!last_rc && trap && !jl_typetagis(jl_current_exception(ct), jl_capabilityerror_type))
            jl_throw(jl_new_struct(jl_capabilityerror_type, (jl_value_t*)trap));
        jl_rethrow();
    }
    if (!last_rc) {
        jl_sym_t *trap = ct->rc_trap;
        ct->rc_trap = last_trap;
        jl_fpctrl_restore(last_fpctrl);
        // likewise if a handler in the runtime discarded it
        if (__unlikely(trap != NULL))
            jl_throw(jl_new_struct(jl_capabilityerror_type, (jl_value_t*)trap));
    }
    return ret;
}

// For the compiler: call `args[0]` with the other elements of the Vector{Any} `args` in RCJulia mode, in the interpreter.
// Returns `svec(value, height)`, or `nothing` if it does not return, or makes more than
// `maxcalls` calls. `height` is how many frames it took, and their method instances are added to `mis`.
JL_DLLEXPORT jl_value_t *jl_rc_fold(size_t world, size_t maxcalls, jl_array_t *args, jl_array_t *mis) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    // (what the interpreter uses comes on top of what the compiler needs)
    if (ct->rcjulia || !jl_rc_stack_for_compiler(ct))
        return jl_nothing;
    size_t nargs = jl_array_nrows(args);
    jl_rc_log_t log = {maxcalls, 0, mis};
    jl_rc_state_t last;
    jl_value_t *ret = NULL;
    jl_value_t **argv;
    JL_GC_PUSHARGS(argv, nargs + 1);
    argv[0] = jl_box_ulong(world);
    for (size_t i = 0; i < nargs; i++)
        argv[i + 1] = jl_array_ptr_ref(args, i);
    jl_rc_save(ct, &last);
    JL_TRY {
        jl_rc_clear(ct);
        ct->rc_log = &log;
        ct->rc_interpret = 1;
        ret = rcjulia_call(argv, nargs + 1);
        jl_rc_resume(ct, &last);
    }
    JL_CATCH {
        jl_rc_resume(ct, &last);
        ret = NULL;
    }
    if (ret == NULL) {
        ret = jl_nothing;
    }
    else {
        argv[0] = ret;
        argv[1] = jl_box_long(log.height);
        ret = (jl_value_t*)jl_svec2(argv[0], argv[1]);
    }
    JL_GC_POP();
    return ret;
}

JL_CALLABLE(jl_f__rcjulia_call)
{
    JL_NARGSV(_rcjulia_call, 2);
    JL_TYPECHK(_rcjulia_call, ulong, args[0]);
    return rcjulia_call(args, nargs);
}

// What only compiled code of RCJulia mode calls (see "compiled code" in interpreter.c). Programs
// cannot: the mode refuses them, and outside of it there is nothing for them to do.
static void check_compiled_rc(void) JL_CANSAFEPOINT
{
    if (!jl_current_task->rcjulia)
        jl_error("this builtin is only for the code that is compiled for RCJulia mode");
}

// _rc_apply(f, args...): a call that was not resolved, or an operation that has to be checked
JL_CALLABLE(jl_f__rc_apply)
{
    check_compiled_rc();
    JL_NARGSV(_rc_apply, 1);
    return jl_rc_apply(args, nargs);
}

// _rc_descend(rest::Bool, new..., old...): before a method calls itself. See `jl_rc_descends`.
JL_CALLABLE(jl_f__rc_descend)
{
    check_compiled_rc();
    JL_NARGSV(_rc_descend, 1);
    size_t n = nargs / 2;
    if (!jl_rc_descends(args[0] == jl_true, &args[1], &args[1 + n], n))
        jl_capability_error("recursion");
    return jl_nothing;
}

// _rc_new(splat::Bool, T, args...): `Expr(:new)` or `Expr(:splatnew)` that has to be checked
JL_CALLABLE(jl_f__rc_new)
{
    check_compiled_rc();
    JL_NARGSV(_rc_new, 2);
    jl_rc_check_new(args[1]);
    if (args[0] == jl_true)
        return jl_new_structt((jl_datatype_t*)args[1], args[2]);
    return jl_new_structv((jl_datatype_t*)args[1], &args[2], nargs - 2);
}

// _rc_trap(op): the trap of that name.
// _rc_trap(:if, x): the test of a branch whose condition `x` is not a `Bool`
JL_CALLABLE(jl_f__rc_trap)
{
    check_compiled_rc();
    JL_NARGS(_rc_trap, 1, 2);
    JL_TYPECHK(_rc_trap, symbol, args[0]);
    if (nargs == 2)
        jl_type_error(jl_symbol_name((jl_sym_t*)args[0]), (jl_value_t*)jl_bool_type, args[1]);
    jl_capability_error(jl_symbol_name((jl_sym_t*)args[0]));
    return jl_nothing;
}

JL_CALLABLE(jl_f__call_in_world_total)
{
    JL_NARGSV(_call_in_world_total, 2);
    JL_TYPECHK(_call_in_world_total, ulong, args[0]);
    jl_check_rc("_call_in_world_total");
    jl_task_t *ct = jl_current_task;
    int last_in = ct->ptls->in_pure_callback;
    jl_value_t *ret = NULL;
    size_t last_age = ct->world_age;
    JL_TRY {
        ct->ptls->in_pure_callback = 1;
        size_t world = jl_unbox_ulong(args[0]);
        ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
        if (ct->world_age > world)
            ct->world_age = world;
        ret = jl_apply(&args[1], nargs - 1);
        ct->world_age = last_age;
        ct->ptls->in_pure_callback = last_in;
    }
    JL_CATCH {
        ct->ptls->in_pure_callback = last_in;
        jl_rethrow();
    }
    return ret;
}

// tuples ---------------------------------------------------------------------

static jl_value_t *arg_tuple(jl_value_t *a1, jl_value_t **args, size_t nargs) JL_CANSAFEPOINT
{
    size_t i;
    jl_datatype_t *tt = jl_inst_arg_tuple_type(a1, args, nargs, 0);
    JL_GC_PROMISE_ROOTED(tt); // it is a concrete type
    if (tt->instance != NULL)
        return tt->instance;
    jl_task_t *ct = jl_current_task;
    jl_value_t *jv = jl_gc_alloc(ct->ptls, jl_datatype_size(tt), tt);
    for (i = 0; i < nargs; i++)
        set_nth_field(tt, jv, i, i == 0 ? a1 : args[i - 1], 0);
    return jv;
}

JL_CALLABLE(jl_f_tuple)
{
    if (nargs == 0)
        return (jl_value_t*)jl_emptytuple;
    return arg_tuple(args[0], &args[1], nargs);
}

JL_CALLABLE(jl_f_svec)
{
    size_t i;
    if (nargs == 0)
        return (jl_value_t*)jl_emptysvec;
    jl_svec_t *t = jl_alloc_svec_uninit(nargs);
    for (i = 0; i < nargs; i++) {
        jl_gc_write_fresh(t, jl_svec_data(t)[i], jl_value_t, args[i]);
    }
    return (jl_value_t*)t;
}

// struct operations ------------------------------------------------------------

enum jl_memory_order jl_get_atomic_order(jl_sym_t *order, char loading, char storing)
{
    if (order == jl_not_atomic_sym)
        return jl_memory_order_notatomic;
    if (order == jl_unordered_sym && (loading ^ storing))
        return jl_memory_order_unordered;
    if (order == jl_monotonic_sym && (loading || storing))
        return jl_memory_order_monotonic;
    if (order == jl_acquire_sym && loading)
        return jl_memory_order_acquire;
    if (order == jl_release_sym && storing)
        return jl_memory_order_release;
    if (order == jl_acquire_release_sym && loading && storing)
        return jl_memory_order_acq_rel;
    if (order == jl_sequentially_consistent_sym)
        return jl_memory_order_seq_cst;
    return jl_memory_order_invalid;
}

enum jl_memory_order jl_get_atomic_order_checked(jl_sym_t *order, char loading, char storing)
{
    enum jl_memory_order mo = jl_get_atomic_order(order, loading, storing);
    if (mo < 0) // invalid
        jl_atomic_error("invalid atomic ordering");
    return mo;
}

static inline size_t get_checked_fieldindex(const char *name, jl_datatype_t *st, jl_value_t *v, jl_value_t *arg, int mutabl) JL_CANSAFEPOINT
{
    if (mutabl) {
        if (st == jl_module_type)
            jl_error("cannot assign variables in other modules");
        if (!st->name->mutabl)
            jl_errorf("%s: immutable struct of type %s cannot be changed", name, jl_symbol_name(st->name->name));
    }
    size_t idx;
    if (jl_is_long(arg)) {
        idx = jl_unbox_long(arg) - 1;
        if (idx >= jl_datatype_nfields(st))
            jl_bounds_error(v, arg);
    }
    else if (jl_is_symbol(arg)) {
        idx = jl_field_index(st, (jl_sym_t*)arg, 1);
    }
    else {
        jl_value_t *ts[2] = {(jl_value_t*)jl_long_type, (jl_value_t*)jl_symbol_type};
        jl_value_t *t = jl_type_union(ts, 2);
        jl_type_error(name, t, arg);
    }
    if (mutabl && jl_field_isconst(st, idx)) {
        jl_errorf("%s: const field .%s of type %s cannot be changed", name,
                jl_symbol_name((jl_sym_t*)jl_svecref(jl_field_names(st), idx)), jl_symbol_name(st->name->name));
    }
    return idx;
}

// Whether RCJulia mode may read field `idx` of `v`: a field of an immutable object, or one
// that is declared `const`, never changes after construction.
//
// `DataType` memoizes facts that are determined by the type but computed at some point after
// its construction, so its declaration cannot (and does not) make those fields `const`. Reading
// `flags` is consistent once all of it is known to be computed, so make sure of that first:
// most bits of `flags` are set on construction (`jl_precompute_memoized_dt`), but the rest
// (`isbitstype`, `ismutationfree`, `isidentityfree`, `zeroinit`, `has_concrete_subtype`) along
// with the layout. A type without a fixed layout never gets one. This is refused while the
// definition of the type is incomplete. The other fields remain unreadable: `super` and
// `types` may still be unset (and `types` may be computed without being kept), and `layout` is
// a pointer, whose value is not consistent across sessions.
static int rc_field_readable(jl_datatype_t *st, jl_value_t *v, size_t idx) JL_CANSAFEPOINT
{
    if (!st->name->mutabl || jl_field_isconst(st, idx))
        return 1;
    if (st != jl_datatype_type ||
            jl_svecref(jl_field_names(st), idx) != (jl_value_t*)jl_symbol("flags"))
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)v;
    if (dt->name->abstract || dt->isprimitivetype)
        return 1;
    jl_datatype_t *w = (jl_datatype_t*)jl_unwrap_unionall(dt->name->wrapper);
    if (w->types == NULL)
        return 0;
    jl_struct_try_layout(dt);
    return 1;
}

JL_CALLABLE(jl_f_getfield)
{
    enum jl_memory_order order = jl_memory_order_unspecified;
    JL_NARGS(getfield, 2, 4);
    if (nargs == 4) {
        JL_TYPECHK(getfield, symbol, args[2]);
        JL_TYPECHK(getfield, bool, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 0);
    }
    else if (nargs == 3) {
        if (!jl_is_bool(args[2])) {
            JL_TYPECHK(getfield, symbol, args[2]);
            order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 0);
        }
    }
    jl_value_t *v = args[0];
    jl_value_t *vt = jl_typeof(v);
    if (vt == (jl_value_t*)jl_module_type)
        return jl_f_getglobal(NULL, args, 2); // we just ignore the atomic order and boundschecks
    jl_datatype_t *st = (jl_datatype_t*)vt;
    size_t idx = get_checked_fieldindex("getfield", st, v, args[1], 0);
    // RCJulia mode may read `const` fields of mutable objects — the language
    // already guarantees they never change after construction (this is what
    // admits set-once runtime metadata such as `DataType.parameters`)
    if (__unlikely(jl_current_task->rcjulia) && !rc_field_readable(st, v, idx))
        jl_capability_error("getfield");
    int isatomic = jl_field_isatomic(st, idx);
    if (!isatomic && order != jl_memory_order_notatomic && order != jl_memory_order_unspecified)
        jl_atomic_error("getfield: non-atomic field cannot be accessed atomically");
    if (isatomic && order == jl_memory_order_notatomic)
        jl_atomic_error("getfield: atomic field cannot be accessed non-atomically");
    if (order >= jl_memory_order_seq_cst)
        jl_fence();
    v = jl_get_nth_field_checked(v, idx); // `v` already had at least consume ordering
    if (order >= jl_memory_order_acquire)
        jl_fence();
    return v;
}

JL_CALLABLE(jl_f_setfield)
{
    jl_check_rc("setfield!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(setfield!, 3, 4);
    if (nargs == 4) {
        JL_TYPECHK(setfield!, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 0, 1);
    }
    jl_value_t *v = args[0];
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t idx = get_checked_fieldindex("setfield!", st, v, args[1], 1);
    int isatomic = !!jl_field_isatomic(st, idx);
    if (isatomic == (order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "setfield!: atomic field cannot be written non-atomically"
                                 : "setfield!: non-atomic field cannot be written atomically");
    jl_value_t *ft = jl_field_type_concrete(st, idx);
    if (!jl_isa(args[2], ft))
        jl_type_error("setfield!", ft, args[2]);
    if (order >= jl_memory_order_release)
        jl_fence(); // `st->[idx]` will have at least relaxed ordering
    set_nth_field(st, v, idx, args[2], isatomic);
    return args[2];
}

JL_CALLABLE(jl_f_swapfield)
{
    jl_check_rc("swapfield!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(swapfield!, 3, 4);
    if (nargs == 4) {
        JL_TYPECHK(swapfield!, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    jl_value_t *v = args[0];
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t idx = get_checked_fieldindex("swapfield!", st, v, args[1], 1);
    int isatomic = !!jl_field_isatomic(st, idx);
    if (isatomic == (order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "swapfield!: atomic field cannot be written non-atomically"
                                 : "swapfield!: non-atomic field cannot be written atomically");
    v = swap_nth_field(st, v, idx, args[2], isatomic); // always seq_cst, if isatomic needed at all
    return v;
}

static jl_value_t *modifyfield_invoke(jl_value_t **args, uint32_t nargs, jl_value_t *op_target) JL_CANSAFEPOINT
{
    jl_check_rc("modifyfield!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(modifyfield!, 4, 5);
    if (nargs == 5) {
        JL_TYPECHK(modifyfield!, symbol, args[4]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 1);
    }
    jl_value_t *v = args[0];
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t idx = get_checked_fieldindex("modifyfield!", st, v, args[1], 1);
    int isatomic = !!jl_field_isatomic(st, idx);
    if (isatomic == (order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "modifyfield!: atomic field cannot be written non-atomically"
                                 : "modifyfield!: non-atomic field cannot be written atomically");
    v = modify_nth_field(st, v, idx, args[2], args[3], isatomic, op_target); // always seq_cst, if isatomic needed at all
    return v;
}

JL_CALLABLE(jl_f_modifyfield)
{
    return modifyfield_invoke(args, nargs, NULL);
}

JL_CALLABLE(jl_f_replacefield)
{
    jl_check_rc("replacefield!");
    enum jl_memory_order success_order = jl_memory_order_notatomic;
    JL_NARGS(replacefield!, 4, 6);
    if (nargs >= 5) {
        JL_TYPECHK(replacefield!, symbol, args[4]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 6) {
        JL_TYPECHK(replacefield!, symbol, args[5]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[5], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    jl_value_t *v = args[0];
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t idx = get_checked_fieldindex("replacefield!", st, v, args[1], 1);
    int isatomic = !!jl_field_isatomic(st, idx);
    if (isatomic == (success_order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "replacefield!: atomic field cannot be written non-atomically"
                                 : "replacefield!: non-atomic field cannot be written atomically");
    if (isatomic == (failure_order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "replacefield!: atomic field cannot be accessed non-atomically"
                                 : "replacefield!: non-atomic field cannot be accessed atomically");
    v = replace_nth_field(st, v, idx, args[2], args[3], isatomic); // always seq_cst, if isatomic needed at all
    return v;
}

JL_CALLABLE(jl_f_setfieldonce)
{
    jl_check_rc("setfieldonce!");
    enum jl_memory_order success_order = jl_memory_order_notatomic;
    JL_NARGS(setfieldonce!, 3, 5);
    if (nargs >= 4) {
        JL_TYPECHK(setfieldonce!, symbol, args[3]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 5) {
        JL_TYPECHK(setfieldonce!, symbol, args[4]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    jl_value_t *v = args[0];
    jl_datatype_t *st = (jl_datatype_t*)jl_typeof(v);
    size_t idx = get_checked_fieldindex("setfieldonce!", st, v, args[1], 1);
    int isatomic = !!jl_field_isatomic(st, idx);
    if (isatomic == (success_order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "setfieldonce!: atomic field cannot be written non-atomically"
                                 : "setfieldonce!: non-atomic field cannot be written atomically");
    if (isatomic == (failure_order == jl_memory_order_notatomic))
        jl_atomic_error(isatomic ? "setfieldonce!: atomic field cannot be accessed non-atomically"
                                 : "setfieldonce!: non-atomic field cannot be accessed atomically");
    int success = set_nth_fieldonce(st, v, idx, args[2], isatomic); // always seq_cst, if isatomic needed at all
    return success ? jl_true : jl_false;
}

static jl_value_t *get_fieldtype(jl_value_t *t, jl_value_t *f, int dothrow) JL_CANSAFEPOINT
{
    if (jl_is_unionall(t)) {
        jl_value_t *u = t;
        JL_GC_PUSH1(&u);
        u = get_fieldtype(((jl_unionall_t*)t)->body, f, dothrow);
        u = jl_type_unionall(((jl_unionall_t*)t)->var, u);
        JL_GC_POP();
        return u;
    }
    if (jl_is_uniontype(t)) {
        jl_value_t **u;
        jl_value_t *r;
        jl_value_t *a = ((jl_uniontype_t*)t)->a;
        jl_value_t *b = ((jl_uniontype_t*)t)->b;
        JL_GC_PUSHARGS(u, 2);
        u[0] = jl_is_typeeq(a) ? jl_bottom_type : get_fieldtype(a, f, 0);
        u[1] = jl_is_typeeq(b) ? jl_bottom_type : get_fieldtype(b, f, 0);
        if (u[0] == jl_bottom_type && u[1] == jl_bottom_type && dothrow) {
            // error if all types in the union might have
            get_fieldtype(a, f, 1);
            get_fieldtype(b, f, 1);
        }
        r = jl_type_union(u, 2);
        JL_GC_POP();
        return r;
    }
    // the sole instance of `TypeEgal{T}` is `T`, so its fields are those of `typeof(T)`
    if (jl_is_typeegal(t))
        return get_fieldtype(jl_typeof(jl_typeegal_T(t)), f, dothrow);
    if (!jl_is_datatype(t)) {
        jl_type_error("fieldtype", (jl_value_t*)jl_datatype_type, t);
    }
    jl_datatype_t *st = (jl_datatype_t*)t;
    ssize_t field_index;
    if (jl_is_long(f)) {
        field_index = jl_unbox_long(f) - 1;
    }
    else {
        JL_TYPECHK(fieldtype, symbol, f);
        field_index = jl_field_index(st, (jl_sym_t*)f, dothrow);
        if (field_index == -1)
            return jl_bottom_type;
    }
    if (st->name == jl_namedtuple_typename) {
        jl_value_t *nm = jl_tparam0(st);
        if (jl_is_tuple(nm)) {
            int nf = jl_nfields(nm);
            if (field_index < 0 || field_index >= nf) {
                if (dothrow)
                    jl_bounds_error(t, f);
                else
                    return jl_bottom_type;
            }
        }
        jl_value_t *tt = jl_tparam1(st);
        while (jl_is_typevar(tt))
            tt = ((jl_tvar_t*)tt)->ub;
        if (tt == (jl_value_t*)jl_any_type)
            return (jl_value_t*)jl_any_type;
        if (tt == (jl_value_t*)jl_bottom_type)
            return (jl_value_t*)jl_bottom_type;
        JL_GC_PUSH1(&f);
        if (jl_is_symbol(f))
            f = jl_box_long(field_index+1);
        jl_value_t *ft = get_fieldtype(tt, f, dothrow);
        JL_GC_POP();
        return ft;
    }
    jl_svec_t *types = jl_get_fieldtypes(st);
    int nf = jl_svec_len(types);
    if (nf > 0 && field_index >= nf-1 && st->name == jl_tuple_typename) {
        jl_value_t *ft = jl_field_type(st, nf-1);
        if (jl_is_vararg(ft))
            return jl_unwrap_vararg(ft);
    }
    if (field_index < 0 || field_index >= nf) {
        if (dothrow)
            jl_bounds_error(t, f);
        else
            return jl_bottom_type;
    }
    return jl_field_type(st, field_index);
}

JL_CALLABLE(jl_f_fieldtype)
{
    JL_NARGS(fieldtype, 2, 3);
    if (nargs == 3) {
        JL_TYPECHK(fieldtype, bool, args[2]);
    }
    return get_fieldtype(args[0], args[1], 1);
}

JL_CALLABLE(jl_f_nfields)
{
    JL_NARGS(nfields, 1, 1);
    jl_datatype_t *xt = (jl_datatype_t*)jl_typeof(args[0]);
    return jl_box_long(jl_datatype_nfields(xt));
}

JL_CALLABLE(jl_f_isdefined)
{
    jl_module_t *m = NULL;
    jl_sym_t *s = NULL;
    JL_NARGS(isdefined, 2, 3);
    enum jl_memory_order order = jl_memory_order_unspecified;
    if (nargs == 3) {
        JL_TYPECHK(isdefined, symbol, args[2]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 0);
    }
    if (jl_is_module(args[0])) {
        JL_TYPECHK(isdefined, symbol, args[1]);
        m = (jl_module_t*)args[0];
        s = (jl_sym_t*)args[1];
        if (order == jl_memory_order_unspecified)
            order = jl_memory_order_unordered;
        if (order < jl_memory_order_unordered)
            jl_atomic_error("isdefined: module binding cannot be accessed non-atomically");
        if (__unlikely(jl_current_task->rcjulia)) {
            jl_value_t *v = NULL;
            int kind = jl_rc_binding_constant(m, s, jl_current_task->world_age, &v);
            if (kind < 0)
                jl_capability_error("isdefined");
            return kind == 1 ? jl_true : jl_false;
        }
        int bound = jl_boundp(m, s, 1); // seq_cst always
        return bound ? jl_true : jl_false;
    }
    jl_datatype_t *vt = (jl_datatype_t*)jl_typeof(args[0]);
    assert(jl_is_datatype(vt));
    size_t idx;
    if (jl_is_long(args[1])) {
        idx = jl_unbox_long(args[1]) - 1;
        if (idx >= jl_datatype_nfields(vt)) {
            if (order != jl_memory_order_unspecified)
                jl_atomic_error("isdefined: atomic ordering cannot be specified for nonexistent field");
            return jl_false;
        }
    }
    else {
        JL_TYPECHK(isdefined, symbol, args[1]);
        idx = jl_field_index(vt, (jl_sym_t*)args[1], 0);
        if ((int)idx == -1) {
            if (order != jl_memory_order_unspecified)
                jl_atomic_error("isdefined: atomic ordering cannot be specified for nonexistent field");
            return jl_false;
        }
    }
    if (__unlikely(jl_current_task->rcjulia) && !rc_field_readable(vt, args[0], idx))
        jl_capability_error("isdefined");
    int isatomic = jl_field_isatomic(vt, idx);
    if (!isatomic && order != jl_memory_order_notatomic && order != jl_memory_order_unspecified)
        jl_atomic_error("isdefined: non-atomic field cannot be accessed atomically");
    if (isatomic && order == jl_memory_order_notatomic)
        jl_atomic_error("isdefined: atomic field cannot be accessed non-atomically");
    if (order >= jl_memory_order_seq_cst)
        jl_fence();
    int v = jl_field_isdefined(args[0], idx); // relaxed ordering
    if (order >= jl_memory_order_acquire)
        jl_fence();
    return v ? jl_true : jl_false;
}


// module bindings

// Shared implementation of `getglobal` and `getglobal_partition`,
// after the memory order is validated and the target partition resolved.
static jl_value_t *getglobal_value(jl_binding_partition_t *bpart, enum jl_memory_order order) JL_CANSAFEPOINT
{
    if (order >= jl_memory_order_seq_cst)
        jl_fence();
    jl_value_t *v = jl_get_binding_partition_value(bpart); // relaxed load
    if (order >= jl_memory_order_acquire)
        jl_fence();
    return v;
}

// Shared implementation of the store builtins and their `*_partition` counterparts,
// after the memory order is validated and the target binding resolved.
static jl_value_t *setglobal_value(jl_globalref_t *gr, jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *rhs, enum jl_memory_order order) JL_CANSAFEPOINT
{
    if (order >= jl_memory_order_seq_cst)
        jl_fence();
    jl_check_binding_currently_writable(b, bpart, gr->mod, gr->name);
    jl_checked_assignment(b, bpart, gr->mod, gr->name, rhs); // release store
    if (order >= jl_memory_order_seq_cst)
        jl_fence();
    return rhs;
}

// The remaining stores are seq_cst already, so they need no fence of their own.
static jl_value_t *swapglobal_value(jl_globalref_t *gr, jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *rhs) JL_CANSAFEPOINT
{
    jl_check_binding_currently_writable(b, bpart, gr->mod, gr->name);
    return jl_checked_swap(b, bpart, gr->mod, gr->name, rhs);
}

static jl_value_t *replaceglobal_value(jl_globalref_t *gr, jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *expected, jl_value_t *rhs) JL_CANSAFEPOINT
{
    jl_check_binding_currently_writable(b, bpart, gr->mod, gr->name);
    return jl_checked_replace(b, bpart, gr->mod, gr->name, expected, rhs);
}

static jl_value_t *modifyglobal_value(jl_globalref_t *gr, jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *op, jl_value_t *rhs, jl_value_t *op_target) JL_CANSAFEPOINT
{
    jl_check_binding_currently_writable(b, bpart, gr->mod, gr->name);
    return jl_checked_modify(b, bpart, gr->mod, gr->name, op, rhs, op_target);
}

static jl_value_t *setglobalonce_value(jl_globalref_t *gr, jl_binding_t *b, jl_binding_partition_t *bpart, jl_value_t *rhs) JL_CANSAFEPOINT
{
    jl_check_binding_currently_writable(b, bpart, gr->mod, gr->name);
    jl_value_t *old = jl_checked_assignonce(b, bpart, gr->mod, gr->name, rhs);
    return old == NULL ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_getglobal)
{
    enum jl_memory_order order = jl_memory_order_monotonic;
    JL_NARGS(getglobal, 2, 3);
    if (nargs == 3) {
        JL_TYPECHK(getglobal, symbol, args[2]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 0);
    }
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *sym = (jl_sym_t*)args[1];
    JL_TYPECHK(getglobal, module, (jl_value_t*)mod);
    JL_TYPECHK(getglobal, symbol, (jl_value_t*)sym);
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("getglobal: module binding cannot be read non-atomically");
    if (__unlikely(jl_current_task->rcjulia))
        return jl_rc_globalref_value(mod, sym, jl_current_task->world_age);
    // Resolve the leaf partition (issuing `getglobal`'s deprecation warning), then read it.
    jl_binding_t *b = jl_get_module_binding(mod, sym, 1);
    jl_binding_partition_t *bpart = jl_get_binding_leaf_partition_depwarn(b, jl_current_task->world_age);
    jl_value_t *v = getglobal_value(bpart, order);
    if (v == NULL)
        jl_undefined_var_error(sym, (jl_value_t*)mod);
    return v;
}

JL_CALLABLE(jl_f_isdefinedglobal)
{
    jl_module_t *m = NULL;
    jl_sym_t *s = NULL;
    JL_NARGS(isdefined, 2, 4);
    int allow_import = 1;
    enum jl_memory_order order = jl_memory_order_unspecified;
    JL_TYPECHK(isdefined, module, args[0]);
    JL_TYPECHK(isdefined, symbol, args[1]);
    if (nargs >= 3) {
        JL_TYPECHK(isdefined, bool, args[2]);
        allow_import = jl_unbox_bool(args[2]);
    }
    if (nargs == 4) {
        JL_TYPECHK(isdefined, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 0);
    }
    m = (jl_module_t*)args[0];
    s = (jl_sym_t*)args[1];
    if (order == jl_memory_order_unspecified)
        order = jl_memory_order_unordered;
    if (order < jl_memory_order_unordered)
        jl_atomic_error("isdefined: module binding cannot be accessed non-atomically");
    if (__unlikely(jl_current_task->rcjulia)) {
        // in RCJulia mode, definedness may only be observed for
        // bindings whose state is fixed within the frozen world
        size_t world = jl_current_task->world_age;
        if (!allow_import && jl_bkind_is_some_binding_import(jl_binding_kind(
                jl_get_binding_partition(jl_get_module_binding(m, s, 1), world))))
            return jl_false; // (as `is_leaf_partition` in the compiler)
        jl_value_t *v = NULL;
        int kind = jl_rc_binding_constant(m, s, world, &v);
        if (kind < 0)
            jl_capability_error("isdefinedglobal");
        return kind == 1 ? jl_true : jl_false;
    }
    int bound = jl_boundp(m, s, allow_import); // seq_cst always
    return bound ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_setglobal)
{
    jl_check_rc("setglobal!");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(setglobal!, 3, 4);
    if (nargs == 4) {
        JL_TYPECHK(setglobal!, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 0, 1);
    }
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(setglobal!, module, (jl_value_t*)mod);
    JL_TYPECHK(setglobal!, symbol, (jl_value_t*)var);
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("setglobal!: module binding cannot be written non-atomically");
    jl_binding_t *b = jl_get_module_binding(mod, var, 1);
    return setglobal_value(b->globalref, b, NULL, args[2], order);
}

JL_CALLABLE(jl_f_get_binding_type)
{
    JL_NARGS(get_binding_type, 2, 2);
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(get_binding_type, module, (jl_value_t*)mod);
    JL_TYPECHK(get_binding_type, symbol, (jl_value_t*)var);
    jl_value_t *ret = jl_get_binding_type(mod, var);
    if (ret == jl_nothing)
        return (jl_value_t*)jl_any_type;
    return ret;
}

JL_CALLABLE(jl_f_swapglobal)
{
    jl_check_rc("swapglobal!");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(swapglobal!, 3, 4);
    if (nargs == 4) {
        JL_TYPECHK(swapglobal!, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(swapglobal!, module, (jl_value_t*)mod);
    JL_TYPECHK(swapglobal!, symbol, (jl_value_t*)var);
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("swapglobal!: module binding cannot be written non-atomically");
    jl_binding_t *b = jl_get_module_binding(mod, var, 1);
    return swapglobal_value(b->globalref, b, NULL, args[2]);
}

static jl_value_t *modifyglobal_invoke(jl_value_t **args, uint32_t nargs, jl_value_t *op_target) JL_CANSAFEPOINT
{
    jl_check_rc("modifyglobal!");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(modifyglobal!, 4, 5);
    if (nargs == 5) {
        JL_TYPECHK(modifyglobal!, symbol, args[4]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 1);
    }
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(modifyglobal!, module, (jl_value_t*)mod);
    JL_TYPECHK(modifyglobal!, symbol, (jl_value_t*)var);
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("modifyglobal!: module binding cannot be written non-atomically");
    jl_binding_t *b = jl_get_module_binding(mod, var, 1);
    // is seq_cst already, no fence needed
    return modifyglobal_value(b->globalref, b, NULL, args[2], args[3], op_target);
}

JL_CALLABLE(jl_f_modifyglobal)
{
    return modifyglobal_invoke(args, nargs, NULL);
}

JL_CALLABLE(jl_f_replaceglobal)
{
    jl_check_rc("replaceglobal!");
    enum jl_memory_order success_order = jl_memory_order_release;
    JL_NARGS(replaceglobal!, 4, 6);
    if (nargs >= 5) {
        JL_TYPECHK(replaceglobal!, symbol, args[4]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 6) {
        JL_TYPECHK(replaceglobal!, symbol, args[5]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[5], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(replaceglobal!, module, (jl_value_t*)mod);
    JL_TYPECHK(replaceglobal!, symbol, (jl_value_t*)var);
    if (success_order == jl_memory_order_notatomic)
        jl_atomic_error("replaceglobal!: module binding cannot be written non-atomically");
    if (failure_order == jl_memory_order_notatomic)
        jl_atomic_error("replaceglobal!: module binding cannot be accessed non-atomically");
    jl_binding_t *b = jl_get_module_binding(mod, var, 1);
    return replaceglobal_value(b->globalref, b, NULL, args[2], args[3]);
}

JL_CALLABLE(jl_f_setglobalonce)
{
    jl_check_rc("setglobalonce!");
    enum jl_memory_order success_order = jl_memory_order_release;
    JL_NARGS(setglobalonce!, 3, 5);
    if (nargs >= 4) {
        JL_TYPECHK(setglobalonce!, symbol, args[3]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 5) {
        JL_TYPECHK(setglobalonce!, symbol, args[4]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    jl_module_t *mod = (jl_module_t*)args[0];
    jl_sym_t *var = (jl_sym_t*)args[1];
    JL_TYPECHK(setglobalonce!, module, (jl_value_t*)mod);
    JL_TYPECHK(setglobalonce!, symbol, (jl_value_t*)var);
    if (success_order == jl_memory_order_notatomic)
        jl_atomic_error("setglobalonce!: module binding cannot be written non-atomically");
    if (failure_order == jl_memory_order_notatomic)
        jl_atomic_error("setglobalonce!: module binding cannot be accessed non-atomically");
    jl_binding_t *b = jl_get_module_binding(mod, var, 1);
    return setglobalonce_value(b->globalref, b, NULL, args[2]);
}

// Type-check a `*global_partition` read builtin's partition argument. Resolving it to the leaf
// partition of the access it names is deliberately separate: that walk may issue a deprecation
// warning, so it must not run until every argument of the call has been validated.
static jl_binding_partition_t *partition_read_arg(const char *fname, jl_value_t *arg JL_PROPAGATES_ROOT)
{
    if (!jl_is_binding_partition(arg))
        jl_type_error(fname, (jl_value_t*)jl_binding_partition_type, arg);
    return (jl_binding_partition_t*)arg;
}

JL_CALLABLE(jl_f_getglobal_partition)
{
    JL_NARGS(getglobal_partition, 3, 3);
    JL_TYPECHK(getglobal_partition, globalref, args[0]);
    jl_binding_partition_t *argpart = partition_read_arg("getglobal_partition", args[1]);
    JL_TYPECHK(getglobal, symbol, args[2]);
    enum jl_memory_order order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 0);
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("getglobal: module binding cannot be read non-atomically");
    if (__unlikely(jl_current_task->rcjulia)) {
        // args[0] only names the access in the error message
        jl_value_t *v = NULL;
        int kind = jl_rc_partition_constant(argpart, jl_current_task->world_age, &v);
        if (kind < 0)
            jl_capability_error("getglobal_partition");
        if (kind == 0) {
            jl_globalref_t *gr = (jl_globalref_t*)args[0];
            jl_undefined_var_error(gr->name, (jl_value_t*)gr->mod);
        }
        return v;
    }
    jl_binding_partition_t *bpart = jl_get_leaf_binding_partition(argpart, jl_current_task->world_age, 1);
    jl_value_t *v = getglobal_value(bpart, order);
    if (v == NULL) {
        jl_globalref_t *gr = (jl_globalref_t*)args[0];
        jl_undefined_var_error(gr->name, (jl_value_t*)gr->mod);
    }
    return v;
}

// Type-check a `*global_partition` store builtin's partition argument and resolve it to the
// binding the store targets. No import walk, unlike the read path: assigning to a name
// imported from another module is an error rather than a store to the import's target.
static jl_binding_t *partition_write_arg(const char *fname, jl_value_t *arg JL_PROPAGATES_ROOT) JL_CANSAFEPOINT
{
    if (!jl_is_binding_partition(arg))
        jl_type_error(fname, (jl_value_t*)jl_binding_partition_type, arg);
    return jl_binding_partition_owner((jl_binding_partition_t*)arg);
}

JL_CALLABLE(jl_f_setglobal_partition)
{
    jl_check_rc("setglobal_partition");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(setglobal_partition, 2, 3);
    jl_binding_t *b = partition_write_arg("setglobal_partition", args[0]);
    if (nargs == 3) {
        JL_TYPECHK(setglobal!, symbol, args[2]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 0, 1);
    }
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("setglobal!: module binding cannot be written non-atomically");
    return setglobal_value(b->globalref, b, (jl_binding_partition_t*)args[0], args[1], order);
}

JL_CALLABLE(jl_f_swapglobal_partition)
{
    jl_check_rc("swapglobal_partition");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(swapglobal_partition, 2, 3);
    jl_binding_t *b = partition_write_arg("swapglobal_partition", args[0]);
    if (nargs == 3) {
        JL_TYPECHK(swapglobal!, symbol, args[2]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
    }
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("swapglobal!: module binding cannot be written non-atomically");
    return swapglobal_value(b->globalref, b, (jl_binding_partition_t*)args[0], args[1]);
}

static jl_value_t *modifyglobal_partition_invoke(jl_value_t **args, uint32_t nargs, jl_value_t *op_target) JL_CANSAFEPOINT
{
    jl_check_rc("modifyglobal_partition");
    enum jl_memory_order order = jl_memory_order_release;
    JL_NARGS(modifyglobal_partition, 3, 4);
    jl_binding_t *b = partition_write_arg("modifyglobal_partition", args[0]);
    if (nargs == 4) {
        JL_TYPECHK(modifyglobal!, symbol, args[3]);
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    if (order == jl_memory_order_notatomic)
        jl_atomic_error("modifyglobal!: module binding cannot be written non-atomically");
    // is seq_cst already, no fence needed
    return modifyglobal_value(b->globalref, b, (jl_binding_partition_t*)args[0], args[1], args[2], op_target);
}

JL_CALLABLE(jl_f_modifyglobal_partition)
{
    return modifyglobal_partition_invoke(args, nargs, NULL);
}

JL_CALLABLE(jl_f_replaceglobal_partition)
{
    jl_check_rc("replaceglobal_partition");
    enum jl_memory_order success_order = jl_memory_order_release;
    JL_NARGS(replaceglobal_partition, 3, 5);
    jl_binding_t *b = partition_write_arg("replaceglobal_partition", args[0]);
    if (nargs >= 4) {
        JL_TYPECHK(replaceglobal!, symbol, args[3]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 5) {
        JL_TYPECHK(replaceglobal!, symbol, args[4]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    if (success_order == jl_memory_order_notatomic)
        jl_atomic_error("replaceglobal!: module binding cannot be written non-atomically");
    if (failure_order == jl_memory_order_notatomic)
        jl_atomic_error("replaceglobal!: module binding cannot be accessed non-atomically");
    return replaceglobal_value(b->globalref, b, (jl_binding_partition_t*)args[0], args[1], args[2]);
}

JL_CALLABLE(jl_f_setglobalonce_partition)
{
    jl_check_rc("setglobalonce_partition");
    enum jl_memory_order success_order = jl_memory_order_release;
    JL_NARGS(setglobalonce_partition, 2, 4);
    jl_binding_t *b = partition_write_arg("setglobalonce_partition", args[0]);
    if (nargs >= 3) {
        JL_TYPECHK(setglobalonce!, symbol, args[2]);
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
    }
    enum jl_memory_order failure_order = success_order;
    if (nargs == 4) {
        JL_TYPECHK(setglobalonce!, symbol, args[3]);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 0);
    }
    if (failure_order > success_order)
        jl_atomic_error("invalid atomic ordering");
    // TODO: filter more invalid ordering combinations?
    if (success_order == jl_memory_order_notatomic)
        jl_atomic_error("setglobalonce!: module binding cannot be written non-atomically");
    if (failure_order == jl_memory_order_notatomic)
        jl_atomic_error("setglobalonce!: module binding cannot be accessed non-atomically");
    return setglobalonce_value(b->globalref, b, (jl_binding_partition_t*)args[0], args[1]);
}

JL_CALLABLE(jl_f_isdefinedglobal_partition)
{
    JL_NARGS(isdefinedglobal_partition, 2, 2);
    jl_binding_partition_t *argpart = partition_read_arg("isdefinedglobal_partition", args[0]);
    JL_TYPECHK(isdefined, symbol, args[1]);
    enum jl_memory_order order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 1, 0);
    if (order < jl_memory_order_unordered)
        jl_atomic_error("isdefined: module binding cannot be accessed non-atomically");
    if (__unlikely(jl_current_task->rcjulia)) {
        jl_value_t *v = NULL;
        int kind = jl_rc_partition_constant(argpart, jl_current_task->world_age, &v);
        if (kind < 0)
            jl_capability_error("isdefinedglobal_partition");
        return kind == 1 ? jl_true : jl_false;
    }
    jl_binding_partition_t *bpart = jl_get_leaf_binding_partition(argpart, jl_current_task->world_age, 0);
    int bound = jl_get_binding_partition_boundp(bpart); // seq_cst
    return bound ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_depwarn_binding)
{
    jl_check_rc("depwarn_binding"); // prints
    JL_NARGS(depwarn_binding, 1, 1);
    JL_TYPECHK(depwarn_binding, binding, args[0]);
    jl_binding_depwarn((jl_binding_t*)args[0]);
    return jl_nothing;
}

// declare_global(module::Module, name::Symbol, [strong::Bool=false, [ty::Type]])
JL_CALLABLE(jl_f_declare_global)
{
    jl_check_rc("declare_global");
    JL_NARGS(declare_global, 3, 4);
    JL_TYPECHK(declare_global, module, args[0]);
    JL_TYPECHK(declare_global, symbol, args[1]);
    JL_TYPECHK(declare_global, bool, args[2]);
    int strong = args[2] == jl_true;
    jl_value_t *set_type = NULL;
    if (nargs >= 4) {
        JL_TYPECHK(declare_global, type, args[3]);
        set_type = args[3];
    }
    jl_declare_global((jl_module_t *)args[0], args[1], set_type, strong);
    return jl_nothing;
}

JL_CALLABLE(jl_f_declare_const)
{
    jl_check_rc("declare_const");
    JL_NARGS(declare_const, 2, 3);
    JL_TYPECHK(declare_const, module, args[0]);
    if (nargs == 3)
        JL_TYPECHK(declare_const, symbol, args[1]);
    jl_binding_t *b = jl_get_module_binding((jl_module_t *)args[0], (jl_sym_t *)args[1], 1);
    jl_value_t *val = nargs == 3 ? args[2] : NULL;
    jl_declare_constant_val(b, (jl_module_t *)args[0], (jl_sym_t *)args[1], val);
    return nargs > 2 ? args[2] : jl_nothing;
}

// define_method(module::Module, name::Symbol) - declare generic function
// define_method(module::Module, fname_or_mt, argdata, code) - define method
JL_CALLABLE(jl_f_define_method)
{
    jl_check_rc("define_method");
    if (nargs != 2 && nargs != 4)
        jl_error("define_method requires 2 or 4 arguments");
    JL_TYPECHK(define_method, module, args[0]);
    jl_module_t *module = (jl_module_t *)args[0];

    // Generic function declaration: define_method(module, name)
    // No eager top-level-effect check here: declaring an already-existing
    // generic function is a no-op, which must remain legal for closed modules
    // during incremental precompilation. Creating a genuinely new binding is
    // still caught by check_safe_newbinding.
    if (nargs == 2) {
        JL_TYPECHK(define_method, symbol, args[1]);
        jl_sym_t *fname = (jl_sym_t*)args[1];
        return jl_declare_const_gf(module, fname);
    }
    jl_check_top_level_effect(module, "define_method");

    // Method definition: define_method(module, fname_or_mt, argdata, code)
    jl_value_t *fname = args[1];
    JL_TYPECHK(define_method, simplevector, args[2]);
    jl_svec_t *argdata = (jl_svec_t*)args[2];
    if (jl_svec_len(argdata) != 3 ||
            !jl_is_svec(jl_svecref(argdata, 0)) ||
            jl_svec_len((jl_svec_t*)jl_svecref(argdata, 0)) == 0 ||
            !jl_is_svec(jl_svecref(argdata, 1)) ||
            !jl_is_linenode(jl_svecref(argdata, 2)))
        jl_error("define_method: invalid argument data");
    if (!jl_is_code_info(args[3]) && !jl_is_expr(args[3]))
        jl_error("define_method: method body must be a CodeInfo or Expr");
    jl_methtable_t *mt = NULL;
    if (jl_is_mtable(fname))
        mt = (jl_methtable_t*)fname;
    jl_value_t *meth = args[3];
    jl_method_t *ret = jl_method_def(argdata, mt, (jl_code_info_t*)meth, module);
    return (jl_value_t *)ret;
}

// import, using --------------------------------------------------------------

// Import binding `from.sym` as `asname` into `to`:
//     _import(to::Module, from::Module, asname::Symbol, sym::Symbol, imported::Bool)
//
// Create const binding to `mod` in `to` with name `asname`:
//     _import(to::Module, mod::Module, asname::Symbol)
JL_CALLABLE(jl_f__import)
{
    jl_check_rc("_import");
    JL_NARGS(_import, 3, 5);
    JL_TYPECHK(_import, module, args[0]);
    JL_TYPECHK(_import, module, args[1]);
    JL_TYPECHK(_import, symbol, args[2]);
    if (nargs == 3) {
        jl_import_module(jl_current_task, (jl_module_t *)args[0], (jl_module_t *)args[1],
                         (jl_sym_t *)args[2]);
    }
    else if (nargs == 4) {
        jl_too_few_args("_import", 5);
    }
    else if (nargs == 5) {
        JL_TYPECHK(_import, symbol, args[3]);
        JL_TYPECHK(_import, bool, args[4]);
        jl_module_import((jl_module_t *)args[0], (jl_module_t *)args[1],
                         (jl_sym_t *)args[2], (jl_sym_t *)args[3], args[4] == jl_true);
    }
    return jl_nothing;
}

// _using(to::Module, from::Module)
JL_CALLABLE(jl_f__using)
{
    jl_check_rc("_using");
    JL_NARGS(_using, 2, 3);
    JL_TYPECHK(_using, module, args[0]);
    JL_TYPECHK(_using, module, args[1]);
    size_t flags = 0;
    if (nargs == 3) {
        JL_TYPECHK(_using, uint8, args[2]);
        flags = jl_unbox_uint8(args[2]);
    }
    jl_module_using((jl_module_t *)args[0], (jl_module_t *)args[1], flags);
    return jl_nothing;
}

// apply_type -----------------------------------------------------------------

static int is_nestable_type_param(jl_value_t *t)
{
    if (jl_is_namedtuple_type(t))
        t = jl_tparam1(t);
    if (jl_is_tuple_type(t)) {
        // NOTE: tuples of symbols are not currently bits types, but have been
        // allowed as type parameters. this is a bit ugly.
        size_t i, l = jl_nparams(t);
        for (i = 0; i < l; i++) {
            jl_value_t *pi = jl_tparam(t, i);
            if (!(pi == (jl_value_t*)jl_symbol_type || pi == (jl_value_t*)jl_module_type ||
                  jl_isbits(pi) || is_nestable_type_param(pi)))
                return 0;
        }
        return 1;
    }
    return 0;
}

int jl_valid_type_param(jl_value_t *v)
{
    if (jl_is_tuple(v) || jl_is_namedtuple(v))
        return is_nestable_type_param(jl_typeof(v));
    if (jl_is_vararg(v))
        return 0;
    // TODO: maybe more things
    return jl_is_type(v) || jl_is_typevar(v) || jl_is_symbol(v) || jl_isbits(jl_typeof(v)) ||
        jl_is_module(v);
}

JL_CALLABLE(jl_f_apply_type)
{
    JL_NARGSV(apply_type, 1);
    int i;
    if (args[0] == (jl_value_t*)jl_anytuple_type) {
        for(i=1; i < nargs; i++) {
            jl_value_t *pi = args[i];
            // TODO: should possibly only allow Types and TypeVars, but see
            // https://github.com/JuliaLang/julia/commit/85f45974a581ab9af955bac600b90d9ab00f093b#commitcomment-13041922
            if (jl_is_vararg(pi)) {
                if (i != nargs-1)
                    jl_type_error_rt("Tuple", "non-final parameter", (jl_value_t*)jl_type_type, pi);
            }
            else if (!jl_valid_type_param(pi)) {
                jl_type_error_rt("Tuple", "parameter", (jl_value_t*)jl_type_type, pi);
            }
        }
        return jl_apply_tuple_type_v(&args[1], nargs-1);
    }
    else if (args[0] == (jl_value_t*)jl_uniontype_type) {
        // Union{} has extra restrictions, so it needs to be checked after
        // substituting typevars (a valid_type_param check here isn't sufficient).
        return (jl_value_t*)jl_type_union(&args[1], nargs-1);
    }
    else if (args[0] == (jl_value_t*)jl_typeeq_type) {
        JL_NARGS(apply_type, 2, 2);
        jl_value_t *pi = args[1];
        if (!jl_valid_type_param(pi))
            jl_type_error_rt("TypeEq", "parameter", (jl_value_t*)jl_type_type, pi);
        return (jl_value_t*)jl_wrap_Type(pi);
    }
    else if (args[0] == (jl_value_t*)jl_typeegal_type) {
        JL_NARGS(apply_type, 2, 2);
        jl_value_t *pi = args[1];
        return jl_wrap_TypeEgal(pi); // checks that `pi` is a type
    }
    else if (jl_is_vararg(args[0])) {
        jl_vararg_t *vm = (jl_vararg_t*)args[0];
        if (!vm->T) {
            JL_NARGS(apply_type, 2, 3);
            return (jl_value_t*)jl_wrap_vararg(args[1], nargs == 3 ? args[2] : NULL, 1, 0);
        }
        else if (!vm->N) {
            JL_NARGS(apply_type, 2, 2);
            return (jl_value_t*)jl_wrap_vararg(vm->T, args[1], 1, 0);
        }
    }
    else if (jl_is_unionall(args[0])) {
        for(i=1; i < nargs; i++) {
            jl_value_t *pi = args[i];
            if (!jl_valid_type_param(pi)) {
                jl_type_error_rt("Type", "parameter",
                                 jl_isa(pi, (jl_value_t*)jl_number_type) ?
                                 (jl_value_t*)jl_long_type : (jl_value_t*)jl_type_type,
                                 pi);
            }
        }
        return jl_apply_type(args[0], &args[1], nargs-1);
    }
    else if (jl_is_datatype(args[0])) {
        jl_type_error("apply_type", (jl_value_t*)jl_unionall_type, args[0]);
    }
    jl_type_error("Type{...} expression", (jl_value_t*)jl_unionall_type, args[0]);
}

// generic function reflection ------------------------------------------------

JL_CALLABLE(jl_f_applicable)
{
    JL_NARGSV(applicable, 1);
    size_t world = jl_current_task->world_age;
    return jl_apply_lookup(args, nargs, world) != NULL ? jl_true : jl_false;
}

JL_CALLABLE(jl_f_invoke)
{
    jl_check_rc("invoke");
    JL_NARGSV(invoke, 2);
    jl_value_t *argtypes = args[1];
    if (jl_is_method(argtypes)) {
        jl_method_t *m = (jl_method_t*)argtypes;
        if (!jl_tuple1_isa(args[0], &args[2], nargs - 1, (jl_datatype_t*)m->sig))
            jl_type_error("invoke: argument type error", argtypes, arg_tuple(args[0], &args[2], nargs - 1));
        return jl_gf_invoke_by_method(m, args[0], &args[2], nargs - 1);
    } else if (jl_is_code_instance(argtypes)) {
        jl_code_instance_t *codeinst = (jl_code_instance_t*)args[1];
        if (codeinst->owner == (jl_value_t*)jl_rcjulia_sym)
            jl_error("invoke: this CodeInstance can only run in RCJulia mode");
        jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
        jl_callptr_t invoke = jl_atomic_load_acquire(&codeinst->invoke);
        // N.B.: specTypes need not be a subtype of the method signature. We need to check both.
        if (jl_is_abioverride(codeinst->def)) {
            jl_datatype_t *abi = (jl_datatype_t*)((jl_abi_override_t*)(codeinst->def))->abi;
            if (!jl_tuple1_isa(args[0], &args[2], nargs - 1, abi)) {
                jl_type_error("invoke: argument type error (ABI overwrite)", (jl_value_t*)abi, arg_tuple(args[0], &args[2], nargs - 1));
            }
        } else {
            if (!jl_tuple1_isa(args[0], &args[2], nargs - 1, (jl_datatype_t*)mi->specTypes) ||
                (jl_is_method(mi->def.value) && !jl_tuple1_isa(args[0], &args[2], nargs - 1, (jl_datatype_t*)mi->def.method->sig))) {
                jl_type_error("invoke: argument type error", mi->specTypes, arg_tuple(args[0], &args[2], nargs - 1));
            }
        }
        if (jl_atomic_load_relaxed(&codeinst->min_world) > jl_current_task->world_age ||
            jl_current_task->world_age > jl_atomic_load_relaxed(&codeinst->max_world)) {
            jl_error("invoke: CodeInstance not valid for this world");
        }
        if (!invoke) {
            jl_compile_codeinst(codeinst);
            invoke = jl_atomic_load_acquire(&codeinst->invoke);
        }
        if (invoke) {
            return invoke(args[0], &args[2], nargs - 2, codeinst);
        } else {
            if (codeinst->owner != jl_nothing) {
                jl_error("Failed to invoke or compile external codeinst");
            }
            return jl_invoke(args[0], &args[2], nargs - 2, mi);
        }
    }
    if (!jl_is_tuple_type(jl_unwrap_unionall(argtypes)))
        jl_type_error("invoke", (jl_value_t*)jl_anytuple_type_type, argtypes);
    if (!jl_tuple_isa(&args[2], nargs - 2, (jl_datatype_t*)argtypes))
        jl_type_error("invoke: argument type error", argtypes, jl_f_tuple(NULL, &args[2], nargs - 2));
    return jl_gf_invoke(argtypes, args[0], &args[2], nargs - 1);
}

// Expr constructor for internal use ------------------------------------------

jl_expr_t *jl_exprn(jl_sym_t *head, size_t n)
{
    jl_task_t *ct = jl_current_task;
    jl_array_t *ar = jl_alloc_vec_any(n);
    JL_GC_PUSH1(&ar);
    jl_expr_t *ex = (jl_expr_t*)jl_gc_alloc(ct->ptls, sizeof(jl_expr_t),
                                            jl_expr_type);
    ex->head = head;
    ex->args = ar;
    JL_GC_POP();
    return ex;
}

JL_CALLABLE(jl_f__expr)
{
    jl_check_rc("_expr");
    jl_task_t *ct = jl_current_task;
    JL_NARGSV(Expr, 1);
    JL_TYPECHK(Expr, symbol, args[0]);
    jl_array_t *ar = jl_alloc_vec_any(nargs-1);
    JL_GC_PUSH1(&ar);
    for(size_t i=0; i < nargs-1; i++)
        jl_array_ptr_set(ar, i, args[i+1]);
    jl_expr_t *ex = (jl_expr_t*)jl_gc_alloc(ct->ptls, sizeof(jl_expr_t),
                                            jl_expr_type);
    ex->head = (jl_sym_t*)args[0];
    ex->args = ar;
    JL_GC_POP();
    return (jl_value_t*)ex;
}

// Typevar constructor for internal use
// A bound may also be a TypeApp (a type application deferred while a typegroup
// is defined, see jl_resolve_typegroup), which resolve_type_refs rebuilds into
// a TypeVar with real bounds once the group types exist.
JL_DLLEXPORT jl_tvar_t *jl_new_typevar(jl_sym_t *name, jl_value_t *lb, jl_value_t *ub)
{
    if (lb != jl_bottom_type && !jl_is_type(lb) && !jl_is_typevar(lb) && !jl_is_typeapp(lb))
        jl_type_error_rt("TypeVar", "lower bound", (jl_value_t *)jl_type_type, lb);
    if (ub != (jl_value_t *)jl_any_type && !jl_is_type(ub) && !jl_is_typevar(ub) && !jl_is_typeapp(ub))
        jl_type_error_rt("TypeVar", "upper bound", (jl_value_t *)jl_type_type, ub);
    jl_task_t *ct = jl_current_task;
    jl_tvar_t *tv = (jl_tvar_t *)jl_gc_alloc(ct->ptls, sizeof(jl_tvar_t), jl_tvar_type);
    jl_set_typetagof(tv, jl_tvar_tag, 0);
    tv->name = name;
    tv->lb = lb;
    tv->ub = ub;
    return tv;
}

JL_CALLABLE(jl_f__typevar)
{
    JL_NARGS(TypeVar, 3, 3);
    JL_TYPECHK(TypeVar, symbol, args[0]);
    return (jl_value_t *)jl_new_typevar((jl_sym_t*)args[0], args[1], args[2]);
}

// genericmemory ---------------------------------------------------------------------
JL_CALLABLE(jl_f_memorynew)
{
    jl_check_rc("memorynew");
    JL_NARGS(memorynew, 2, 2);
    jl_datatype_t *jl_genericmemory_type_type = jl_datatype_type;
    JL_TYPECHK(memorynew, genericmemory_type, args[0]);
    JL_TYPECHK(memorynew, long, args[1]);
    size_t nel = jl_unbox_long(args[1]);
    return (jl_value_t*)jl_alloc_genericmemory(args[0], nel);
}

JL_CALLABLE(jl_f_memoryrefnew)
{
    JL_NARGS(memoryrefnew, 1, 3);
    if (nargs == 1) {
        JL_TYPECHK(memoryrefnew, genericmemory, args[0]);
        jl_genericmemory_t *m = (jl_genericmemory_t*)args[0];
        jl_value_t *typ = jl_apply_type((jl_value_t*)jl_genericmemoryref_type, jl_svec_data(((jl_datatype_t*)jl_typetagof(m))->parameters), 3);
        JL_GC_PROMISE_ROOTED(typ); // it is a concrete type
        const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(m))->layout;
        if (layout->flags.arrayelem_isunion || layout->size == 0)
            return (jl_value_t*)jl_new_memoryref(typ, m, 0);
        return (jl_value_t*)jl_new_memoryref(typ, m, m->ptr);
    }
    else {
        JL_TYPECHK(memoryrefnew, long, args[1]);
        if (nargs == 3)
            JL_TYPECHK(memoryrefnew, bool, args[2]);
        size_t i = (size_t) jl_unbox_long(args[1]) - 1;
        char *data;
        if (jl_is_genericmemory(args[0])) {
            jl_genericmemory_t *m = (jl_genericmemory_t*)args[0];
            jl_value_t *typ = jl_apply_type((jl_value_t*)jl_genericmemoryref_type, jl_svec_data(((jl_datatype_t*)jl_typetagof(m))->parameters), 3);
            JL_GC_PROMISE_ROOTED(typ); // it is a concrete type
            if (i >= m->length)
                jl_bounds_error((jl_value_t*)m, args[1]);
            const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(m))->layout;
            if (layout->flags.arrayelem_isunion || layout->size == 0)
                return (jl_value_t*)jl_new_memoryref(typ, m, (char*)i);
            else if (layout->flags.arrayelem_isboxed)
                return (jl_value_t*)jl_new_memoryref(typ, m, (char*)m->ptr + sizeof(jl_value_t*)*i);
            return (jl_value_t*)jl_new_memoryref(typ, m, (char*)m->ptr + layout->size*i);
        }
        JL_TYPECHK(memoryrefnew, genericmemoryref, args[0]);
        jl_genericmemoryref_t *m = (jl_genericmemoryref_t*)args[0];
        jl_genericmemory_t *mem = m->mem;
        data = (char*)m->ptr_or_offset;
        const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(mem))->layout;
        if (layout->flags.arrayelem_isboxed) {
            if (((data - (char*)mem->ptr) / sizeof(jl_value_t*)) + i >= mem->length)
                jl_bounds_error((jl_value_t*)m, args[1]);
            data += sizeof(jl_value_t*) * i;
        }
        else if (layout->flags.arrayelem_isunion || layout->size == 0) {
            if ((size_t)data + i >= mem->length)
                jl_bounds_error((jl_value_t*)m, args[1]);
            data += i;
        }
        else {
            if (((data - (char*)mem->ptr) / layout->size) + i >= mem->length)
                jl_bounds_error((jl_value_t*)m, args[1]);
            data += layout->size * i;
        }
        return (jl_value_t*)jl_new_memoryref((jl_value_t*)jl_typetagof(m), mem, data);
    }
}

JL_CALLABLE(jl_f_memoryrefoffset)
{
    JL_NARGS(memoryrefoffset, 1, 1);
    JL_TYPECHK(memoryrefoffest, genericmemoryref, args[0]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    const jl_datatype_layout_t *layout = ((jl_datatype_t*)jl_typetagof(m.mem))->layout;
    size_t offset;
    if (layout->flags.arrayelem_isboxed) {
        offset = (((char*)m.ptr_or_offset - (char*)m.mem->ptr) / sizeof(jl_value_t*));
    }
    else if (layout->flags.arrayelem_isunion || layout->size == 0) {
        offset = (size_t)m.ptr_or_offset;
    }
    else {
        offset = ((char*)m.ptr_or_offset - (char*)m.mem->ptr) / layout->size;
    }
    return (jl_value_t*)jl_box_long(offset + 1);
}

JL_CALLABLE(jl_f_memoryrefget)
{
    jl_check_rc("memoryrefget");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefget, 3, 3);
    JL_TYPECHK(memoryrefget, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefget, symbol, args[1]);
    JL_TYPECHK(memoryrefget, bool, args[2]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[1] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 1, 0);
            jl_atomic_error("memoryrefget: non-atomic memory cannot be accessed atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 1, 0);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefget: atomic memory cannot be accessed non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    return jl_memoryrefget(m, kind == (jl_value_t*)jl_atomic_sym);
}

// same as memoryrefget, but codegen tags the load with the current aliasscope (see Base.Experimental.Const)
JL_CALLABLE(jl_f_const_memoryrefget)
{
    jl_check_rc("const_memoryrefget");
    return jl_f_memoryrefget(F, args, nargs);
}

static char *unsafe_memoryref_ptr(jl_genericmemoryref_t *ref, intptr_t offset,
                                 size_t size, int boundscheck) JL_CANSAFEPOINT
{
    jl_datatype_t *mty = (jl_datatype_t*)jl_typetagof(ref->mem);
    jl_value_t *addrspace = jl_tparam2(mty);
    if (jl_tparam0(mty) != (jl_value_t*)jl_not_atomic_sym ||
        !jl_is_addrspacecore(addrspace) || jl_unbox_uint8(addrspace) != 0 ||
        !jl_isbits(jl_tparam1(mty)) || mty->layout->size == 0)
        jl_error("memoryref byte access requires non-atomic CPU memory with nonzero-size isbits elements");
    if (boundscheck) {
        size_t len = mty->layout->size * ref->mem->length;
        size_t pos = (uintptr_t)ref->ptr_or_offset - (uintptr_t)ref->mem->ptr;
        size_t start = pos + (size_t)offset;
        if (pos > len || size > len || start > len - size)
            jl_bounds_error_int((jl_value_t*)ref, offset);
    }
    return (char*)ref->ptr_or_offset + offset;
}

JL_CALLABLE(jl_f_unsafe_memoryrefload)
{
    jl_check_rc("unsafe_memoryrefload");
    JL_NARGS(unsafe_memoryrefload, 4, 4);
    JL_TYPECHK(unsafe_memoryrefload, genericmemoryref, args[0]);
    JL_TYPECHK(unsafe_memoryrefload, long, args[2]);
    JL_TYPECHK(unsafe_memoryrefload, bool, args[3]);
    jl_genericmemoryref_t *ref = (jl_genericmemoryref_t*)args[0];
    if (!jl_isbits(args[1]))
        jl_error("unsafe_memoryrefload: target type must be an isbits type");
    size_t size = jl_datatype_size((jl_datatype_t*)args[1]);
    char *ptr = unsafe_memoryref_ptr(ref, jl_unbox_long(args[2]), size, args[3] == jl_true);
    if (size <= 16) {
        JL_ALIGNED_ATTR(16) char data[16];
        memcpy(data, ptr, size);
        return jl_new_bits(args[1], data);
    }
    return jl_new_bits(args[1], ptr);
}

JL_CALLABLE(jl_f_unsafe_memoryrefstore)
{
    jl_check_rc("unsafe_memoryrefstore!");
    JL_NARGS(unsafe_memoryrefstore!, 4, 4);
    JL_TYPECHK(unsafe_memoryrefstore!, genericmemoryref, args[0]);
    JL_TYPECHK(unsafe_memoryrefstore!, long, args[2]);
    JL_TYPECHK(unsafe_memoryrefstore!, bool, args[3]);
    jl_genericmemoryref_t *ref = (jl_genericmemoryref_t*)args[0];
    jl_value_t *typ = jl_typeof(args[1]);
    if (!jl_isbits(typ))
        jl_error("unsafe_memoryrefstore!: value must have an isbits type");
    size_t size = jl_datatype_size(typ);
    char *ptr = unsafe_memoryref_ptr(ref, jl_unbox_long(args[2]), size, args[3] == jl_true);
    memcpy(ptr, jl_data_ptr(args[1]), size);
    return args[1];
}

JL_CALLABLE(jl_f_memoryrefset)
{
    jl_check_rc("memoryrefset!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefset!, 4, 4);
    JL_TYPECHK(memoryrefset!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefset!, symbol, args[2]);
    JL_TYPECHK(memoryrefset!, bool, args[3]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[2] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 0, 1);
            jl_atomic_error("memoryrefset!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 0, 1);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefset!: atomic memory cannot be written non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    jl_memoryrefset(m, args[1], kind == (jl_value_t*)jl_atomic_sym);
    return args[1];
}

JL_CALLABLE(jl_f_memoryrefunset)
{
    jl_check_rc("memoryrefunset!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefunset!, 3, 3);
    JL_TYPECHK(memoryrefunset!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefunset!, symbol, args[1]);
    JL_TYPECHK(memoryrefunset!, bool, args[2]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[1] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 0, 1);
            jl_atomic_error("memoryrefunset!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 0, 1);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefunset!: atomic memory cannot be written non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    jl_memoryrefunset(m, kind == (jl_value_t*)jl_atomic_sym);
    return jl_nothing;
}

JL_CALLABLE(jl_f_memoryref_isassigned)
{
    jl_check_rc("memoryref_isassigned");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryref_isassigned, 3, 3);
    JL_TYPECHK(memoryref_isassigned, genericmemoryref, args[0]);
    JL_TYPECHK(memoryref_isassigned, symbol, args[1]);
    JL_TYPECHK(memoryref_isassigned, bool, args[2]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[1] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 1, 0);
            jl_atomic_error("memoryref_isassigned: non-atomic memory cannot be accessed atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[1], 1, 0);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryref_isassigned: atomic memory cannot be accessed non-atomically");
    }
    if (m.mem->length == 0)
        // TODO(jwn): decide on the fences required for ordering here
        return jl_false;
    return jl_memoryref_isassigned(m, kind == (jl_value_t*)jl_atomic_sym);
}

JL_CALLABLE(jl_f_memoryrefswap)
{
    jl_check_rc("memoryrefswap!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefswap!, 4, 4);
    JL_TYPECHK(memoryrefswap!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefswap!, symbol, args[2]);
    JL_TYPECHK(memoryrefswap!, bool, args[3]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[2] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
            jl_atomic_error("memoryrefswap!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefswap!: atomic memory cannot be written non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    return jl_memoryrefswap(m, args[1], kind == (jl_value_t*)jl_atomic_sym);
}

static jl_value_t *memoryrefmodify_invoke(jl_value_t **args, uint32_t nargs, jl_value_t *op_target) JL_CANSAFEPOINT
{
    jl_check_rc("memoryrefmodify!");
    enum jl_memory_order order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefmodify!, 5, 5);
    JL_TYPECHK(memoryrefmodify!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefmodify!, symbol, args[3]);
    JL_TYPECHK(memoryrefmodify!, bool, args[4]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[3] != kind) {
            order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
            jl_atomic_error("memoryrefmodify!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
        if (order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefmodify!: atomic memory cannot be written non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    return jl_memoryrefmodify(m, args[1], args[2], kind == (jl_value_t*)jl_atomic_sym, op_target);
}

JL_CALLABLE(jl_f_memoryrefmodify)
{
    return memoryrefmodify_invoke(args, nargs, NULL);
}

JL_CALLABLE(jl_f_memoryrefreplace)
{
    jl_check_rc("memoryrefreplace!");
    enum jl_memory_order success_order = jl_memory_order_notatomic;
    enum jl_memory_order failure_order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefreplace!, 6, 6);
    JL_TYPECHK(memoryrefreplace!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefreplace!, symbol, args[3]);
    JL_TYPECHK(memoryrefreplace!, symbol, args[4]);
    JL_TYPECHK(memoryrefreplace!, bool, args[5]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[4] != kind)
            jl_atomic_error("invalid atomic ordering"); // because either it is invalid, or failure_order > success_order
        if (args[3] != kind) {
            success_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
            jl_atomic_error("memoryrefreplace!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 1);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[4], 1, 0);
        if (failure_order > success_order)
            jl_atomic_error("invalid atomic ordering"); // because either it is invalid, or failure_order > success_order
        if (success_order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefreplace!: atomic memory cannot be written non-atomically");
        if (failure_order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefreplace!: atomic memory cannot be accessed non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    return jl_memoryrefreplace(m, args[1], args[2], kind == (jl_value_t*)jl_atomic_sym);
}

JL_CALLABLE(jl_f_memoryrefsetonce)
{
    jl_check_rc("memoryrefsetonce!");
    enum jl_memory_order success_order = jl_memory_order_notatomic;
    enum jl_memory_order failure_order = jl_memory_order_notatomic;
    JL_NARGS(memoryrefsetonce!, 5, 5);
    JL_TYPECHK(memoryrefsetonce!, genericmemoryref, args[0]);
    JL_TYPECHK(memoryrefsetonce!, symbol, args[2]);
    JL_TYPECHK(memoryrefsetonce!, symbol, args[3]);
    JL_TYPECHK(memoryrefsetonce!, bool, args[4]);
    jl_genericmemoryref_t m = *(jl_genericmemoryref_t*)args[0];
    jl_value_t *kind = jl_tparam0(jl_typetagof(m.mem));
    if (kind == (jl_value_t*)jl_not_atomic_sym) {
        if (args[3] != kind)
            jl_atomic_error("invalid atomic ordering"); // because either it is invalid, or failure_order > success_order
        if (args[2] != kind) {
            success_order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
            jl_atomic_error("memoryrefsetonce!: non-atomic memory cannot be written atomically");
        }
    }
    else if (kind == (jl_value_t*)jl_atomic_sym) {
        success_order = jl_get_atomic_order_checked((jl_sym_t*)args[2], 1, 1);
        failure_order = jl_get_atomic_order_checked((jl_sym_t*)args[3], 1, 0);
        if (failure_order > success_order)
            jl_atomic_error("invalid atomic ordering"); // because either it is invalid, or failure_order > success_order
        if (success_order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefsetonce!: atomic memory cannot be written non-atomically");
        if (failure_order == jl_memory_order_notatomic)
            jl_atomic_error("memoryrefsetonce!: atomic memory cannot be accessed non-atomically");
    }
    if (m.mem->length == 0)
        jl_bounds_error_int((jl_value_t*)m.mem, 1);
    return jl_memoryrefsetonce(m, args[1], kind == (jl_value_t*)jl_atomic_sym);
}

// type definition ------------------------------------------------------------

JL_CALLABLE(jl_f__structtype)
{
    jl_check_rc("_structtype");
    JL_NARGS(_structtype, 7, 7);
    JL_TYPECHK(_structtype, module, args[0]);
    JL_TYPECHK(_structtype, symbol, args[1]);
    JL_TYPECHK(_structtype, simplevector, args[2]);
    JL_TYPECHK(_structtype, simplevector, args[3]);
    JL_TYPECHK(_structtype, simplevector, args[4]);
    JL_TYPECHK(_structtype, bool, args[5]);
    JL_TYPECHK(_structtype, long, args[6]);
    jl_value_t *fieldnames = args[3];
    jl_value_t *fieldattrs = args[4];
    jl_datatype_t *dt = NULL;
    dt = jl_new_datatype((jl_sym_t*)args[1], (jl_module_t*)args[0], NULL, (jl_svec_t*)args[2],
                         (jl_svec_t*)fieldnames, NULL, (jl_svec_t*)fieldattrs,
                         0, args[5]==jl_true ? 1 : 0, jl_unbox_long(args[6]));
    return dt->name->wrapper;
}

JL_CALLABLE(jl_f__abstracttype)
{
    jl_check_rc("_abstracttype");
    JL_NARGS(_abstracttype, 3, 3);
    JL_TYPECHK(_abstracttype, module, args[0]);
    JL_TYPECHK(_abstracttype, symbol, args[1]);
    JL_TYPECHK(_abstracttype, simplevector, args[2]);
    jl_datatype_t *dt = jl_new_abstracttype(args[1], (jl_module_t*)args[0], NULL, (jl_svec_t*)args[2]);
    return dt->name->wrapper;
}

JL_CALLABLE(jl_f__primitivetype)
{
    jl_check_rc("_primitivetype");
    JL_NARGS(_primitivetype, 4, 4);
    JL_TYPECHK(_primitivetype, module, args[0]);
    JL_TYPECHK(_primitivetype, symbol, args[1]);
    JL_TYPECHK(_primitivetype, simplevector, args[2]);
    jl_sym_t *name = (jl_sym_t*)args[1];
    jl_value_t *vnb = args[3];
    if (!jl_is_long(vnb))
        jl_errorf("invalid declaration of primitive type %s",
                  jl_symbol_name((jl_sym_t*)name));
    ssize_t nb = jl_unbox_long(vnb);
    if (nb < 1 || nb >= (1 << 23))
        jl_errorf("invalid number of bits in primitive type %s",
                  jl_symbol_name((jl_sym_t*)name));
    jl_datatype_t *dt = jl_new_primitivetype(args[1], (jl_module_t*)args[0], NULL, (jl_svec_t*)args[2], nb);
    return dt->name->wrapper;
}

static void jl_set_datatype_super(jl_datatype_t *tt, jl_value_t *super) JL_CANSAFEPOINT
{
    // Check context-specific conditions first, before jl_check_valid_supertype
    // which calls jl_subtype and would crash walking the supertype chain of a
    // type with super == NULL.
    const char *type_name = jl_symbol_name(tt->name->name);
    if (jl_atomic_load_relaxed(&tt->super) != NULL)
        jl_errorf("invalid subtyping in definition of %s: type already has a supertype.", type_name);
    if (jl_is_datatype(super) && tt->name == ((jl_datatype_t*)super)->name)
        jl_errorf("invalid subtyping in definition of %s: a type cannot subtype itself.", type_name);
    jl_check_valid_supertype(super, type_name);
    jl_gc_write_atomic(tt, tt->super, jl_datatype_t, (jl_datatype_t*)super, relaxed);
}

JL_CALLABLE(jl_f__setsuper)
{
    jl_check_rc("_setsuper!");
    JL_NARGS(_setsuper!, 2, 2);
    jl_datatype_t *dt = (jl_datatype_t*)jl_unwrap_unionall(args[0]);
    JL_TYPECHK(_setsuper!, datatype, (jl_value_t*)dt);
    jl_set_datatype_super(dt, args[1]);
    return jl_nothing;
}

JL_CALLABLE(jl_f_donotdelete)
{
    return jl_nothing;
}

JL_CALLABLE(jl_f_compilerbarrier)
{
    JL_NARGS(compilerbarrier, 2, 2);
    JL_TYPECHK(compilerbarrier, symbol, args[0])
    jl_sym_t *setting = (jl_sym_t*)args[0];
    if (!(setting == jl_symbol("type") ||
          setting == jl_symbol("const") ||
          setting == jl_symbol("conditional") ||
          setting == jl_symbol("blackbox")))
        jl_error("The first argument of `compilerbarrier` must be either of `:type`, `:const`, `:conditional` or `:blackbox`.");
    jl_value_t *val = args[1];
    return val;
}

JL_CALLABLE(jl_f_finalizer)
{
    jl_check_rc("finalizer");
    // NOTE the compiler may temporarily insert additional argument for the later inlining pass
    JL_NARGS(finalizer, 2, 4);
    jl_task_t *ct = jl_current_task;
    jl_gc_add_finalizer_(ct->ptls, args[1], args[0]);
    return jl_nothing;
}

JL_CALLABLE(jl_f__compute_sparams)
{
    JL_NARGSV(_compute_sparams, 1);
    jl_method_t *m = (jl_method_t*)args[0];
    JL_TYPECHK(_compute_sparams, method, (jl_value_t*)m);
    jl_datatype_t *tt = jl_inst_arg_tuple_type(args[1], &args[2], nargs-1, 1);
    jl_svec_t *env = jl_emptysvec;
    JL_GC_PUSH2(&env, &tt);
    jl_type_intersection_env((jl_value_t*)tt, m->sig, &env);
    // Consumers read this env as sparam values with SimpleVector as the
    // undefined sentinel; resolve pinned uncertainty markers to their
    // `==`-representative so that only genuinely undefined slots keep it.
    for (size_t i = 0; i < jl_svec_len(env); i++) {
        jl_value_t *sp = jl_svecref(env, i);
        if (jl_is_svec(sp)) {
            jl_value_t *v = jl_sparam_defined_value(sp);
            if (v != NULL)
                jl_svecset(env, i, v);
        }
    }
    JL_GC_POP();
    return (jl_value_t*)env;
}

JL_CALLABLE(jl_f__svec_len)
{
    JL_NARGS(_svec_len, 1, 1);
    jl_svec_t *s = (jl_svec_t*)args[0];
    JL_TYPECHK(_svec_len, simplevector, (jl_value_t*)s);
    return jl_box_long(jl_svec_len(s));
}

JL_CALLABLE(jl_f__svec_ref)
{
    JL_NARGS(_svec_ref, 2, 2);
    jl_svec_t *s = (jl_svec_t*)args[0];
    jl_value_t *i = (jl_value_t*)args[1];
    JL_TYPECHK(_svec_ref, simplevector, (jl_value_t*)s);
    JL_TYPECHK(_svec_ref, long, i);
    size_t len = jl_svec_len(s);
    ssize_t idx = jl_unbox_long(i);
    if (idx < 1 || idx > len) {
        jl_bounds_error_int((jl_value_t*)s, idx);
    }
    return jl_svecref(s, idx-1);
}

JL_CALLABLE(jl_f__task)
{
    jl_check_rc("_task");
    JL_NARGS(_task, 2, 3);
    jl_value_t *start = args[0];
    JL_TYPECHK(_task, long, args[1]);
    size_t ssize = jl_unbox_long(args[1]);
    jl_value_t *invoke_arg = NULL;
    if (nargs >= 3) {
        invoke_arg = args[2];
        if (!jl_is_method(invoke_arg) && !jl_is_code_instance(invoke_arg) &&
            !jl_is_tuple_type(jl_unwrap_unionall(invoke_arg)))
            jl_type_error("_task", (jl_value_t*)jl_anytuple_type_type, invoke_arg);
    }
    jl_task_t *task = jl_new_task(start, jl_nothing, ssize);
    jl_gc_write(task, task->invoked, jl_value_t, invoke_arg);
    return (jl_value_t*)task;
}

JL_CALLABLE(jl_f_task_result_type)
{
    jl_check_rc("task_result_type");
    JL_NARGS(task_result_type, 1, 1);
    JL_TYPECHK(task_result_type, task, args[0]);
    // Without inference, this returns Any, but inference can inject other Types here
    return (jl_value_t*)jl_any_type;
}

// If a field can reference its enclosing type, then the inlining
// recursive depth is not statically bounded for some layouts, so we cannot
// inline it. The only way fields can reference this type (due to
// syntax-enforced restrictions) is via being passed as a type parameter. Thus
// we can conservatively check this by examining only the parameters of the
// dependent types. Additionally, a field might have already observed this
// object for layout purposes before we got around to deciding if inlining
// would be possible, so we cannot change the layout now if so.
// affects_layout is a (conservative) analysis of layout_uses_free_typevars
// freevars is a (conservative) analysis of what calling jl_has_bound_typevars from name->wrapper gives (TODO: just call this instead?)
int references_name(jl_value_t *p, jl_typename_t *name, int affects_layout, int freevars) JL_NOTSAFEPOINT
{
    if (freevars && !jl_has_free_typevars(p))
        freevars = 0;
    while (jl_is_unionall(p)) {
        if (references_name((jl_value_t*)((jl_unionall_t*)p)->var->lb, name, 0, freevars) ||
            references_name((jl_value_t*)((jl_unionall_t*)p)->var->ub, name, 0, freevars))
            return 1;
       p = ((jl_unionall_t*)p)->body;
    }
    if (jl_is_uniontype(p)) {
        return references_name(((jl_uniontype_t*)p)->a, name, affects_layout, freevars) ||
               references_name(((jl_uniontype_t*)p)->b, name, affects_layout, freevars);
    }
    if (jl_is_vararg(p)) {
        jl_value_t *T = ((jl_vararg_t*)p)->T;
        jl_value_t *N = ((jl_vararg_t*)p)->N;
        return (T && references_name(T, name, affects_layout, freevars)) ||
               (N && references_name(N, name, affects_layout, freevars));
    }
    if (jl_is_typevar(p))
        return 0; // already checked by unionall, if applicable
    if (jl_is_datatype(p)) {
        jl_datatype_t *dp = (jl_datatype_t*)p;
        if (affects_layout && dp->name == name)
            return 1;
        affects_layout = jl_is_genericmemory_type(dp) || ((jl_datatype_t*)jl_unwrap_unionall(dp->name->wrapper))->layout == NULL;
        // and even if it has a layout, the fields themselves might trigger layouts if they use tparam i
        // rather than checking this for each field, we just assume it applies
        if (!affects_layout && freevars && jl_field_names(dp) != jl_emptysvec) {
            jl_svec_t *types = ((jl_datatype_t*)jl_unwrap_unionall(dp->name->wrapper))->types;
            size_t i, l = jl_svec_len(types);
            for (i = 0; i < l; i++) {
                jl_value_t *ft = jl_svecref(types, i);
                if (!jl_is_typevar(ft) && jl_has_free_typevars(ft)) {
                    affects_layout = 1;
                    break;
                }
            }
        }
        size_t i, l = jl_nparams(p);
        for (i = 0; i < l; i++) {
            if (references_name(jl_tparam(p, i), name, affects_layout, freevars))
                return 1;
        }
    }
    return 0;
}


JL_CALLABLE(jl_f__typebody)
{
    jl_check_rc("_typebody!");
    JL_NARGS(_typebody!, 1, 2);
    jl_datatype_t *dt = (jl_datatype_t*)jl_unwrap_unionall(args[0]);
    JL_TYPECHK(_typebody!, datatype, (jl_value_t*)dt);
    if (nargs == 2) {
        jl_value_t *ft = args[1];
        JL_TYPECHK(_typebody!, simplevector, ft);
        size_t nf = jl_svec_len(ft);
        jl_check_field_types((jl_svec_t*)ft, dt->name->name);
        if (dt->types != NULL)
            jl_errorf("Internal Error: Expected type fields to be unset");
        jl_gc_write(dt, dt->types, jl_svec_t, (jl_svec_t*)ft);
        // a field that reaches the same type cannot be inlined; outside a
        // typegroup, neither can a supertype that does: the types built from
        // it while it was evaluated already have their layouts
        if (!dt->name->mutabl && (nf == 0 || !references_name((jl_value_t*)jl_atomic_load_relaxed(&dt->super), dt->name, 0, 1))) {
            int mayinlinealloc = 1;
            size_t i;
            for (i = 0; i < nf; i++) {
                jl_value_t *fld = jl_svecref(ft, i);
                if (references_name(fld, dt->name, 1, 1)) {
                    mayinlinealloc = 0;
                    break;
                }
            }
            dt->name->mayinlinealloc = mayinlinealloc;
        }
    }
    {
        JL_TRY {
            jl_reinstantiate_inner_types(dt);
        }
        JL_CATCH {
            jl_gc_write(dt->name, dt->name->partial, jl_array_t, NULL);
            jl_rethrow();
        }
    }
    if (jl_is_structtype(dt))
        jl_compute_field_offsets(dt);
    jl_finish_inner_types(dt);
    return args[0];
}

// Create and declare the type of a closure. Written in C because it needs to
// be available in early bootstrap (so we can't write it in julia) and we'd like
// to avoid writing it out in AST every time.
JL_DLLEXPORT jl_value_t *jl_eval_closure_type(jl_module_t *mod, jl_sym_t *name, jl_svec_t *capt_sp,
                                              jl_svec_t *field_names, jl_svec_t *field_is_box,
                                              jl_value_t *field_is_nospec)
{
    JL_TYPECHK(eval_closure_type, module, (jl_value_t*)mod);
    JL_TYPECHK(eval_closure_type, symbol, (jl_value_t*)name);
    JL_TYPECHK(eval_closure_type, simplevector, (jl_value_t*)capt_sp);
    JL_TYPECHK(eval_closure_type, simplevector, (jl_value_t*)field_names);
    JL_TYPECHK(eval_closure_type, simplevector, (jl_value_t*)field_is_box);
    size_t nsp = jl_svec_len(capt_sp), nf = jl_svec_len(field_names);
    jl_svec_t *nospec = NULL;
    if (field_is_nospec != jl_nothing) {
        JL_TYPECHK(eval_closure_type, simplevector, field_is_nospec);
        nospec = (jl_svec_t*)field_is_nospec;
    }
    if (jl_svec_len(field_is_box) != nf || (nospec != NULL && jl_svec_len(nospec) != nf))
        jl_error("eval_closure_type: inconsistent number of fields");
    jl_value_t *box_type = jl_get_global(jl_core_module, jl_symbol("Box"));
    if (box_type == NULL)
        jl_error("eval_closure_type: Core.Box is not defined yet");
    size_t i, np = nsp;
    for (i = 0; i < nf; i++) {
        if (jl_svecref(field_is_box, i) != jl_true && (nospec == NULL || jl_svecref(nospec, i) != jl_true))
            np++;
    }
    jl_value_t **args; // the arguments of the type definition builtins, then the type
    JL_GC_PUSHARGS(args, 8);
    jl_svec_t *params = jl_alloc_svec(np);
    args[2] = (jl_value_t*)params;
    jl_svec_t *ftypes = jl_alloc_svec(nf);
    args[7] = (jl_value_t*)ftypes;
    size_t ip = 0;
    for (i = 0; i < nsp; i++) {
        jl_value_t *spname = jl_svecref(capt_sp, i);
        JL_TYPECHK(eval_closure_type, symbol, spname);
        jl_svecset(params, ip++, jl_new_typevar((jl_sym_t*)spname, jl_bottom_type, (jl_value_t*)jl_any_type));
    }
    for (i = 0; i < nf; i++) {
        jl_value_t *fname = jl_svecref(field_names, i);
        JL_TYPECHK(eval_closure_type, symbol, fname);
        if (jl_svecref(field_is_box, i) == jl_true) {
            jl_svecset(ftypes, i, box_type);
        }
        else if (nospec != NULL && jl_svecref(nospec, i) == jl_true) {
            jl_svecset(ftypes, i, (jl_value_t*)jl_any_type);
        }
        else {
            const char *fstr = jl_symbol_name((jl_sym_t*)fname);
            size_t len = strlen(fstr);
            char *tvname = (char*)malloc_s(len + sizeof("_type"));
            memcpy(tvname, fstr, len);
            memcpy(tvname + len, "_type", sizeof("_type"));
            jl_sym_t *tvsym = jl_symbol(tvname);
            free(tvname);
            jl_value_t *tv = (jl_value_t*)jl_new_typevar(tvsym, jl_bottom_type, (jl_value_t*)jl_any_type);
            jl_svecset(params, ip++, tv);
            jl_svecset(ftypes, i, tv);
        }
    }
    // _structtype(mod, name, params, field_names, attrs, mutable, ninitialized)
    args[0] = (jl_value_t*)mod;
    args[1] = (jl_value_t*)name;
    args[3] = (jl_value_t*)field_names;
    args[4] = (jl_value_t*)jl_emptysvec;
    args[5] = jl_false;
    args[6] = jl_box_long(nf);
    jl_value_t *ty = jl_f__structtype(NULL, args, 7);
    args[6] = ty;
    // _setsuper!(ty, Function)
    args[4] = ty;
    args[5] = (jl_value_t*)jl_function_type;
    jl_f__setsuper(NULL, &args[4], 2);
    // declare_const(mod, name, ty)
    args[2] = ty;
    jl_f_declare_const(NULL, args, 3);
    // _typebody!(ty, field types)
    jl_f__typebody(NULL, &args[6], 2);
    JL_GC_POP();
    return ty;
}

// this is a heuristic for allowing "redefining" a type to something identical
int equiv_type(jl_value_t *ta, jl_value_t *tb) JL_CANSAFEPOINT
{
    jl_datatype_t *dta = (jl_datatype_t*)jl_unwrap_unionall(ta);
    if (!jl_is_datatype(dta))
        return 0;
    jl_datatype_t *dtb = (jl_datatype_t*)jl_unwrap_unionall(tb);
    if (!(jl_typetagof(dta) == jl_typetagof(dtb) &&
          dta->name->name == dtb->name->name &&
          dta->name->abstract == dtb->name->abstract &&
          dta->name->mutabl == dtb->name->mutabl &&
          dta->name->n_uninitialized == dtb->name->n_uninitialized &&
          dta->isprimitivetype == dtb->isprimitivetype &&
          (!dta->isprimitivetype || jl_datatype_nbits(dta) == jl_datatype_nbits(dtb)) &&
          (dta->name->atomicfields == NULL
           ? dtb->name->atomicfields == NULL
           : (dtb->name->atomicfields != NULL &&
              memcmp(dta->name->atomicfields, dtb->name->atomicfields, (jl_svec_len(dta->name->names) + 31) / 32 * sizeof(uint32_t)) == 0)) &&
          (dta->name->constfields == NULL
           ? dtb->name->constfields == NULL
           : (dtb->name->constfields != NULL &&
              memcmp(dta->name->constfields, dtb->name->constfields, (jl_svec_len(dta->name->names) + 31) / 32 * sizeof(uint32_t)) == 0)) &&
          jl_egal((jl_value_t*)jl_field_names(dta), (jl_value_t*)jl_field_names(dtb)) &&
          jl_nparams(dta) == jl_nparams(dtb)))
        return 0;
    jl_value_t *a=NULL, *b=NULL;
    int ok = 1;
    JL_GC_PUSH2(&a, &b);
    a = jl_rewrap_unionall((jl_value_t*)jl_atomic_load_relaxed(&dta->super), dta->name->wrapper);
    b = jl_rewrap_unionall((jl_value_t*)jl_atomic_load_relaxed(&dtb->super), dtb->name->wrapper);
    // if tb recursively refers to itself in its supertype, assume that it refers to ta
    // before checking whether the supertypes are equal
    b = jl_substitute_datatype(b, dtb, dta);
    if (!jl_types_equal(a, b))
        goto no;
    {
        JL_TRY {
            a = jl_apply_type(dtb->name->wrapper, jl_svec_data(dta->parameters), jl_nparams(dta));
        }
        JL_CATCH {
            ok = 0;
        }
    }
    if (!ok)
        goto no;
    assert(jl_is_datatype(a));
    a = dta->name->wrapper;
    b = dtb->name->wrapper;
    while (jl_is_unionall(a)) {
        jl_unionall_t *ua = (jl_unionall_t*)a;
        jl_unionall_t *ub = (jl_unionall_t*)b;
        if (!jl_types_struct_equiv(ua->var->lb, ub->var->lb) || !jl_types_struct_equiv(ua->var->ub, ub->var->ub) ||
            ua->var->name != ub->var->name)
            goto no;
        a = jl_instantiate_unionall(ua, (jl_value_t*)ub->var);
        b = ub->body;
    }
    JL_GC_POP();
    return 1;
 no:
    JL_GC_POP();
    return 0;
}

JL_CALLABLE(jl_f__equiv_typedef)
{
    jl_check_rc("_equiv_typedef");
    JL_NARGS(_equiv_typedef, 2, 2);
    return equiv_type(args[0], args[1]) ? jl_true : jl_false;
}

// IntrinsicFunctions ---------------------------------------------------------

static void (*runtime_fp[num_intrinsics])(void);
static unsigned intrinsic_nargs[num_intrinsics];

JL_CALLABLE(jl_f_intrinsic_call)
{
    enum intrinsic f = (enum intrinsic)*(uint32_t*)jl_data_ptr(F);
    if (f == cglobal && nargs == 1)
        f = cglobal_auto;
    unsigned fargs = intrinsic_nargs[f];
    if (!fargs) {
        // compiler-required intrinsics (llvmcall) run native code the mode's
        // traps cannot see
        jl_check_rc(jl_intrinsic_name(f));
        jl_errorf("`%s` requires the compiler", jl_intrinsic_name(f));
    }
    JL_NARGS(intrinsic_call, fargs, fargs);

    union {
        void (*fptr)(void);
        jl_value_t *(*call1)(jl_value_t*);
        jl_value_t *(*call2)(jl_value_t*, jl_value_t*);
        jl_value_t *(*call3)(jl_value_t*, jl_value_t*, jl_value_t*);
        jl_value_t *(*call4)(jl_value_t*, jl_value_t*, jl_value_t*, jl_value_t*);
        jl_value_t *(*call5)(jl_value_t*, jl_value_t*, jl_value_t*, jl_value_t*, jl_value_t*);
    } fptr;
    fptr.fptr = runtime_fp[f];
    switch (fargs) {
        case 1:
            return fptr.call1(args[0]);
        case 2:
            return fptr.call2(args[0], args[1]);
        case 3:
            return fptr.call3(args[0], args[1], args[2]);
        case 4:
            return fptr.call4(args[0], args[1], args[2], args[3]);
        case 5:
            return fptr.call5(args[0], args[1], args[2], args[3], args[4]);
        default:
            assert(0 && "unexpected number of arguments to an intrinsic function");
    }
    jl_gc_debug_fprint_critical_error(ios_safe_stderr);
    abort();
}

// Call the modify builtin `F` with the `op_target` encoded in `:invoke_modify` passed along.
jl_value_t *jl_invoke_modify(jl_value_t *F, jl_value_t **args, uint32_t nargs, jl_value_t *op_target)
{
    if (F == BUILTIN(modifyfield))
        return modifyfield_invoke(args, nargs, op_target);
    if (F == BUILTIN(modifyglobal))
        return modifyglobal_invoke(args, nargs, op_target);
    if (F == BUILTIN(modifyglobal_partition))
        return modifyglobal_partition_invoke(args, nargs, op_target);
    if (F == BUILTIN(memoryrefmodify))
        return memoryrefmodify_invoke(args, nargs, op_target);
    if (jl_is_intrinsic(F) && *(uint32_t*)jl_data_ptr(F) == atomic_pointermodify) {
        JL_NARGS(atomic_pointermodify, 4, 4);
        return jl_atomic_pointermodify_invoke(args[0], args[1], args[2], args[3], op_target);
    }
    jl_error("Invalid IR: invoke_modify must specify a modify Builtin.");
}

JL_DLLEXPORT const char *jl_intrinsic_name(int f)
{
    switch ((enum intrinsic)f) {
    default: return "invalid";
#define ADD_I(func, nargs) case func: return #func;
#define ADD_HIDDEN ADD_I
#define ALIAS ADD_I
    INTRINSICS
#undef ADD_I
#undef ADD_HIDDEN
#undef ALIAS
    }
}

unsigned jl_intrinsic_nargs(int f)
{
    return intrinsic_nargs[f];
}

// init -----------------------------------------------------------------------

static void add_intrinsic_properties(enum intrinsic f, unsigned nargs, void (*pfunc)(void))
{
    assert(nargs <= 5 && "jl_f_intrinsic_call only implements up to 5 args");
    intrinsic_nargs[f] = nargs;
    runtime_fp[f] = pfunc;
}

static void add_intrinsic(jl_module_t *inm, const char *name, enum intrinsic f) JL_CANSAFEPOINT JL_GC_DISABLED
{
    jl_value_t *i = jl_permbox32(jl_intrinsic_type, jl_intrinsic_tag, (int32_t)f);
    jl_sym_t *sym = jl_symbol(name);
    jl_set_initial_const(inm, sym, i, 1);
}

void jl_init_intrinsic_properties(void)
{
#define ADD_I(name, nargs) add_intrinsic_properties(name, nargs, (void(*)(void))&jl_##name);
#define ADD_HIDDEN ADD_I
#define ALIAS(alias, base) add_intrinsic_properties(alias, intrinsic_nargs[base], runtime_fp[base]);
    INTRINSICS
#undef ADD_I
#undef ADD_HIDDEN
#undef ALIAS
}

void jl_init_intrinsic_functions(void)
{
    jl_module_t *inm = jl_new_module_(jl_symbol("Intrinsics"), jl_core_module,
                                      jl_get_module_edition(jl_core_module), 0, 1);
    jl_set_initial_const(jl_core_module, jl_symbol("Intrinsics"), (jl_value_t*)inm, 0);
    jl_mk_builtin_func(jl_intrinsic_type, jl_symbol("IntrinsicFunction"), jl_f_intrinsic_call);

    jl_datatype_t *oc = (jl_datatype_t*)jl_unwrap_unionall((jl_value_t*)jl_opaque_closure_type);
    // Save a reference to the just created OpaqueClosure method, so we can provide special
    // codegen for it later.
    jl_opaque_closure_method = jl_mk_builtin_func(oc, jl_symbol("OpaqueClosure"), jl_f_opaque_closure_call); // TODO: awkwardly not actually declared a Builtin, even though it relies on being handled by the special cases for Builtin everywhere else

#define ADD_I(name, nargs) add_intrinsic(inm, #name, name);
#define ADD_HIDDEN(name, nargs)
#define ALIAS ADD_I
    INTRINSICS
#undef ADD_I
#undef ADD_HIDDEN
#undef ALIAS
}

static void add_builtin(const char *name, jl_value_t *v) JL_CANSAFEPOINT
{
    jl_set_initial_const(jl_core_module, jl_symbol(name), v, 0);
}

void jl_init_primitives(void) JL_GC_DISABLED
{
    // Builtins are specially considered available from world 0
    for (int i = 0; i < jl_n_builtins; i++) {
        if (i == jl_builtin_id_intrinsic_call ||
            i == jl_builtin_id_opaque_closure_call)
            continue;
        jl_sym_t *sname = jl_symbol(jl_builtin_names[i]);
        jl_value_t *builtin = jl_new_generic_function_with_supertype(sname, jl_core_module, jl_builtin_type, 0);
        jl_set_initial_const(jl_core_module, sname, builtin, 0);
        jl_mk_builtin_func((jl_datatype_t*)jl_typeof(builtin), sname, jl_builtin_f_addrs[i]);
        jl_builtin_instances[i] = builtin;
    }
    add_builtin("OpaqueClosure", (jl_value_t*)jl_opaque_closure_type);
    add_builtin("IntrinsicFunction", (jl_value_t*)jl_intrinsic_type);

    // builtin types
    add_builtin("Any", (jl_value_t*)jl_any_type);
    add_builtin("AnyType", (jl_value_t*)jl_anytype_type);
    add_builtin("TypeEq", (jl_value_t*)jl_typeeq_type);
    add_builtin("TypeEgal", (jl_value_t*)jl_typeegal_type);
    add_builtin("Type", (jl_value_t*)jl_type_type);
    add_builtin("Nothing", (jl_value_t*)jl_nothing_type);
    add_builtin("nothing", (jl_value_t*)jl_nothing);
    add_builtin("TypeName", (jl_value_t*)jl_typename_type);
    add_builtin("DataType", (jl_value_t*)jl_datatype_type);
    add_builtin("TypeVar", (jl_value_t*)jl_tvar_type);
    add_builtin("UnionAll", (jl_value_t*)jl_unionall_type);
    add_builtin("Union", (jl_value_t*)jl_uniontype_type);
    add_builtin("Intersect", (jl_value_t*)jl_intersect_type);
    add_builtin("TypeofBottom", (jl_value_t*)jl_typeofbottom_type);
    add_builtin("Tuple", (jl_value_t*)jl_anytuple_type);
    add_builtin("TypeofVararg", (jl_value_t*)jl_vararg_type);
    add_builtin("SimpleVector", (jl_value_t*)jl_simplevector_type);
    add_builtin("Vararg", (jl_value_t*)jl_wrap_vararg(NULL, NULL, 0, 0));

    add_builtin("Module", (jl_value_t*)jl_module_type);
    add_builtin("MethodTable", (jl_value_t*)jl_methtable_type);
    add_builtin("methodtable", (jl_value_t*)jl_method_table);
    add_builtin("MethodCache", (jl_value_t*)jl_methcache_type);
    add_builtin("Method", (jl_value_t*)jl_method_type);
    add_builtin("CodeInstance", (jl_value_t*)jl_code_instance_type);
    add_builtin("TypeMapEntry", (jl_value_t*)jl_typemap_entry_type);
    add_builtin("TypeMapLevel", (jl_value_t*)jl_typemap_level_type);
    add_builtin("Symbol", (jl_value_t*)jl_symbol_type);
    add_builtin("SSAValue", (jl_value_t*)jl_ssavalue_type);
    add_builtin("SlotNumber", (jl_value_t*)jl_slotnumber_type);
    add_builtin("Argument", (jl_value_t*)jl_argument_type);
    add_builtin("MethodMatch", (jl_value_t*)jl_method_match_type);
    add_builtin("Function", (jl_value_t*)jl_function_type);
    add_builtin("Builtin", (jl_value_t*)jl_builtin_type);
    add_builtin("MethodInstance", (jl_value_t*)jl_method_instance_type);
    add_builtin("CodeInfo", (jl_value_t*)jl_code_info_type);
    add_builtin("LLVMPtr", (jl_value_t*)jl_llvmpointer_type);
    add_builtin("Task", (jl_value_t*)jl_task_type);
    add_builtin("CancellationTokenSource", (jl_value_t*)jl_cancel_source_type);
    add_builtin("WaitEntryN", (jl_value_t*)jl_wait_entry_type);

    add_builtin("AddrSpace", (jl_value_t*)jl_addrspace_type);
    add_builtin("Ref", (jl_value_t*)jl_ref_type);
    add_builtin("Ptr", (jl_value_t*)jl_pointer_type);
    //add_builtin("GenericPtr", (jl_value_t*)jl_genericpointer_type);
    add_builtin("AbstractArray", (jl_value_t*)jl_abstractarray_type);
    add_builtin("DenseArray", (jl_value_t*)jl_densearray_type);
    add_builtin("Array", (jl_value_t*)jl_array_type);
    add_builtin("GenericMemory", (jl_value_t*)jl_genericmemory_type);
    add_builtin("GenericMemoryRef", (jl_value_t*)jl_genericmemoryref_type);

    add_builtin("Expr", (jl_value_t*)jl_expr_type);
    add_builtin("LineNumberNode", (jl_value_t*)jl_linenumbernode_type);
    add_builtin("LegacyLineInfoNode", (jl_value_t*)jl_lineinfonode_type);
    add_builtin("DebugInfo", (jl_value_t*)jl_debuginfo_type);
    add_builtin("GotoNode", (jl_value_t*)jl_gotonode_type);
    add_builtin("GotoIfNot", (jl_value_t*)jl_gotoifnot_type);
    add_builtin("EnterNode", (jl_value_t*)jl_enternode_type);
    add_builtin("ReturnNode", (jl_value_t*)jl_returnnode_type);
    add_builtin("PiNode", (jl_value_t*)jl_pinode_type);
    add_builtin("PhiNode", (jl_value_t*)jl_phinode_type);
    add_builtin("PhiCNode", (jl_value_t*)jl_phicnode_type);
    add_builtin("UpsilonNode", (jl_value_t*)jl_upsilonnode_type);
    add_builtin("QuoteNode", (jl_value_t*)jl_quotenode_type);
    add_builtin("NewvarNode", (jl_value_t*)jl_newvarnode_type);
    add_builtin("Binding", (jl_value_t*)jl_binding_type);
    add_builtin("BindingPartition", (jl_value_t*)jl_binding_partition_type);
    add_builtin("GlobalRef", (jl_value_t*)jl_globalref_type);
    add_builtin("NamedTuple", (jl_value_t*)jl_namedtuple_type);

    add_builtin("Bool", (jl_value_t*)jl_bool_type);
    add_builtin("UInt8", (jl_value_t*)jl_uint8_type);
    add_builtin("UInt16", (jl_value_t*)jl_uint16_type);
    add_builtin("UInt32", (jl_value_t*)jl_uint32_type);
    add_builtin("UInt64", (jl_value_t*)jl_uint64_type);
    add_builtin("Int32", (jl_value_t*)jl_int32_type);
    add_builtin("Int64", (jl_value_t*)jl_int64_type);
#ifdef _P64
    add_builtin("Int", (jl_value_t*)jl_int64_type);
#else
    add_builtin("Int", (jl_value_t*)jl_int32_type);
#endif

    add_builtin("AbstractString", (jl_value_t*)jl_abstractstring_type);
    add_builtin("String", (jl_value_t*)jl_string_type);

    // ensure that primitive types are fully allocated (since jl_init_types is incomplete)
    assert(jl_atomic_load_relaxed(&jl_world_counter) == 1);
    jl_module_t *core = jl_core_module;
    jl_svec_t *bindings = jl_atomic_load_relaxed(&core->bindings);
    jl_value_t **table = jl_svec_data(bindings);
    for (size_t i = 0; i < jl_svec_len(bindings); i++) {
        if (table[i] != jl_nothing) {
            jl_binding_t *b = (jl_binding_t*)table[i];
            jl_value_t *v = jl_get_binding_value_in_world(b, 1);
            if (v) {
                if (jl_is_unionall(v))
                    v = jl_unwrap_unionall(v);
                if (jl_is_datatype(v)) {
                    jl_datatype_t *tt = (jl_datatype_t*)v;
                    tt->name->module = core;
                }
            }
        }
    }
}

#ifdef __cplusplus
}
#endif
