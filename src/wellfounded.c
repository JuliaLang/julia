// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  wellfounded.c
    a well-founded order on values: nothing has an infinite chain of ever
    smaller values below it
*/

#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

// `jl_state_smaller` compares two states of a loop. Whoever demands that each state is smaller
// than the one before gets a proof that this ends: `Core.check_descent` does so for the rounds
// of a loop. The order is built in, and does not call code of the program, so nobody has to be
// trusted for it. Why it has no infinite descending chain is said at each of its parts:
//  - tuples, as lists of values: `args_smaller`,
//  - values, and what is inside of them: `value_smaller`,
//  - types: `type_smaller`, by their size first,
//  - data without pointers: `bits_cmp`, as unsigned numbers, of which a type has finitely many.
// It answers with a function of the values. That includes the depth of the values: nothing here
// uses the C stack in proportion to it (only to the depth of types).

static size_t type_size(jl_value_t *t) JL_NOTSAFEPOINT;

static size_t term_size(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_type(t) || jl_is_vararg(t))
        return type_size(t);
    return 1; // bits values, symbols and other leaves
}

// number of nodes in the type term, counting non-type parameters as leaves
static size_t type_size(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(t)) {
        size_t sz = 1;
        jl_svec_t *p = ((jl_datatype_t*)t)->parameters;
        for (size_t i = 0; i < jl_svec_len(p); i++)
            sz += term_size(jl_svecref(p, i));
        return sz;
    }
    if (jl_is_uniontype(t))
        return 1 + type_size(((jl_uniontype_t*)t)->a) + type_size(((jl_uniontype_t*)t)->b);
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        return 1 + type_size(ua->var->lb) + type_size(ua->var->ub) + type_size(ua->body);
    }
    if (jl_is_vararg(t)) {
        jl_vararg_t *v = (jl_vararg_t*)t;
        return 1 + (v->T ? term_size(v->T) : 0) + (v->N ? term_size(v->N) : 0);
    }
    return 1; // TypeVar occurrences and other leaves
}

// three-way comparison of two isbits values of the same concrete type:
// primitive types compare their bit pattern as an unsigned (little-endian)
// integer; composite types compare field-lexicographically, which never
// looks at padding bytes. Returns -1/0/1, or 2 for incomparable (inline
// union fields).
static int bits_cmp(jl_datatype_t *dt, const char *pa, const char *pb) JL_NOTSAFEPOINT
{
    if (jl_is_primitivetype(dt)) {
        size_t nb = jl_datatype_size(dt);
        for (size_t i = nb; i-- > 0; ) {
            uint8_t av = ((const uint8_t*)pa)[i], bv = ((const uint8_t*)pb)[i];
            if (av != bv)
                return av < bv ? -1 : 1;
        }
        return 0;
    }
    assert(jl_is_datatype(dt));
    size_t nf = jl_datatype_nfields(dt);
    for (size_t i = 0; i < nf; i++) {
        jl_value_t *ft = jl_field_type_concrete(dt, i);
        if (!jl_is_datatype(ft))
            return 2;
        int c = bits_cmp((jl_datatype_t*)ft, pa + jl_field_offset(dt, i), pb + jl_field_offset(dt, i));
        if (c != 0)
            return c;
    }
    return 0;
}

static int type_smaller(jl_value_t *t, jl_value_t *s) JL_CANSAFEPOINT;

// order on type parameters: types compare as type terms; other parameter
// values (Val payloads, tuple lengths, ...) compare as bits at equal type
static int param_smaller(jl_value_t *p, jl_value_t *q) JL_CANSAFEPOINT
{
    if (jl_is_type(p) && jl_is_type(q))
        return type_smaller(p, q);
    jl_value_t *tp = jl_typeof(p);
    if (tp == jl_typeof(q) && jl_is_datatype(tp) && jl_isbits(tp))
        return bits_cmp((jl_datatype_t*)tp, (const char*)p, (const char*)q) == -1;
    return 0;
}

// structural order on type terms: smaller size is smaller; at equal size,
// the same type constructor may descend lexicographically through its
// parameters (this is what orders `Val{2}` below `Val{3}`)
static int type_smaller(jl_value_t *t, jl_value_t *s)
{
    size_t szt = type_size(t), szs = type_size(s);
    if (szt != szs)
        return szt < szs;
    if (!jl_is_datatype(t) || !jl_is_datatype(s))
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)t, *ds = (jl_datatype_t*)s;
    if (dt->name != ds->name)
        return 0;
    jl_svec_t *pt = dt->parameters, *ps = ds->parameters;
    size_t np = jl_svec_len(pt);
    if (np != jl_svec_len(ps))
        return 0;
    for (size_t i = 0; i < np; i++) {
        jl_value_t *p = jl_svecref(pt, i), *q = jl_svecref(ps, i);
        if (jl_egal_any_depth(p, q))
            continue;
        return param_smaller(p, q);
    }
    return 0; // egal
}

// How many fields `is_part` looks at before it gives up. It looks at them in the order of
// their depth, so this limits how far below `b` the part `a` may be, not how large `b` is.
#define MAX_PARTS 1024

// Whether `a` is egal to a value held, at any depth, by the fields of the immutable struct
// `b`. What a mutable object refers to is not a part of it (it can change, or be cyclic).
// The answer is a function of the values: sharing affects neither it nor what is counted. It
// only makes the usual case fast, where `a` was read from `b` and is found by its address.
// Otherwise this can take `MAX_PARTS` comparisons with `a`, each linear in the size of
// `a`. The steps of these are not limited, because then sharing would affect the answer.
static int is_part(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    // queue of pairs: the data of an object, which can be inline in another, and its type
    arraylist_t queue;
    arraylist_new(&queue, 0);
    arraylist_push(&queue, b);
    arraylist_push(&queue, jl_typeof(b));
    // pairs as well: what may be egal to `a` but is another object, to be compared last
    arraylist_t candidates;
    arraylist_new(&candidates, 0);
    int found = 0;
    size_t nparts = 0;
    for (size_t next = 0; !found && next < queue.len && nparts < MAX_PARTS; next += 2) {
        char *data = (char*)queue.items[next];
        jl_datatype_t *dt = (jl_datatype_t*)queue.items[next + 1];
        if (dt->name->mutabl || jl_is_layout_opaque(dt->layout))
            continue;
        size_t nf = jl_datatype_nfields(dt);
        for (size_t i = 0; !found && i < nf && nparts < MAX_PARTS; i++) {
            char *fld = data + jl_field_offset(dt, i);
            jl_datatype_t *ft;
            nparts++;
            if (jl_field_isptr(dt, i)) {
                fld = *(char**)fld;
                if (fld == NULL)
                    continue; // #undef
                ft = (jl_datatype_t*)jl_typeof(fld);
            }
            else {
                jl_value_t *fty = normalize_typeofbottom_layout_alias(jl_field_type_concrete(dt, i));
                if (jl_is_uniontype(fty)) {
                    uint8_t sel = ((uint8_t*)fld)[jl_field_size(dt, i) - 1];
                    fty = normalize_typeofbottom_layout_alias(jl_nth_union_component(fty, sel));
                }
                ft = (jl_datatype_t*)fty;
                if (ft->layout->first_ptr >= 0 && ((jl_value_t**)fld)[ft->layout->first_ptr] == NULL)
                    continue; // #undef
            }
            if (jl_typeof(a) == (jl_value_t*)ft) {
                if (fld == (char*)a) {
                    found = 1;
                    break;
                }
                arraylist_push(&candidates, fld);
                arraylist_push(&candidates, ft);
            }
            if (!jl_isbits(ft) || jl_isbits(jl_typeof(a))) {
                arraylist_push(&queue, fld);
                arraylist_push(&queue, ft);
            }
        }
    }
    for (size_t i = 0; !found && i < candidates.len; i += 2)
        found = jl_egal_any_depth_data(a, candidates.items[i], (jl_datatype_t*)candidates.items[i + 1]);
    arraylist_free(&candidates);
    arraylist_free(&queue);
    return found;
}

// Order on values. The type decides first; what is left are values of types that
// the order of types does not distinguish, where a part of an immutable struct is
// smaller than the struct.
//
// The parts must not take precedence over the types: a type that is smaller could
// have a field of a larger one, and then each would be smaller than the other.
// To see that this has no infinite descending chain, follow the size of the type
// of the value, which never increases, so from some point on is constant. From
// there on the list of its parameters never increases in the lexicographic order:
// a step to a smaller type of the same name decreases it, and a step to a part, or
// to smaller bits, retains it (this is what `same_params` is for). That order is
// well-founded at a given size, so from some point on the list is constant too, and
// only the other two steps remain. A step to a part starts from a value that is
// not isbits. Such values are finite trees, whose size it decreases. Once at an isbits
// value, all further steps decrease the bits at a fixed type. A part can also be a type.
// All further steps are then in the order of types, or one last step leads to the type
// variable of a `UnionAll`.
static int value_smaller(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    if (jl_is_type(a) && jl_is_type(b))
        return type_smaller(a, b);
    jl_datatype_t *ta = (jl_datatype_t*)jl_typeof(a), *tb = (jl_datatype_t*)jl_typeof(b);
    if (ta != tb && type_smaller((jl_value_t*)ta, (jl_value_t*)tb))
        return 1;
    if (ta == tb && jl_isbits(ta))
        return bits_cmp(ta, (const char*)a, (const char*)b) == -1;
    int same_params = ta == tb ||
        (type_size((jl_value_t*)ta) == type_size((jl_value_t*)tb) &&
         jl_egal((jl_value_t*)ta->parameters, (jl_value_t*)tb->parameters));
    return same_params && !tb->name->mutabl && !jl_isbits(tb) && is_part(a, b);
}

// The order on lists: a shorter one is smaller; of two that are equally long, the first values
// that are not egal decide. Down a chain the length can only go down, so from some point on
// it is constant. From there on the values at the first position never go up, so from some
// point on they are all egal, since `value_smaller` has no infinite descending chain; then
// the same holds for the second position, and so on. A list is never smaller than itself.
static int args_smaller(jl_value_t **newargs, size_t nnew, jl_value_t **oldargs, size_t nold) JL_CANSAFEPOINT
{
    if (nnew != nold)
        return nnew < nold;
    for (size_t i = 0; i < nnew; i++) {
        jl_value_t *a = newargs[i], *b = oldargs[i];
        if (jl_egal_any_depth(a, b))
            continue;
        return value_smaller(a, b);
    }
    return 0;
}

static jl_svec_t *elements(jl_value_t *t) JL_CANSAFEPOINT
{
    size_t n = jl_nfields(t);
    jl_svec_t *list = jl_alloc_svec(n);
    JL_GC_PUSH1(&list);
    for (size_t i = 0; i < n; i++)
        jl_svecset(list, i, jl_get_nth_field(t, i));
    JL_GC_POP();
    return list;
}

// The order on states: a tuple stands for the list of its elements, any other value for the
// list that has only this value.
int jl_state_smaller(jl_value_t *a, jl_value_t *b)
{
    jl_datatype_t *ty = (jl_datatype_t*)jl_typeof(a);
    if ((jl_value_t*)ty == jl_typeof(b) && jl_isbits(ty)) {
        // The usual case, machine numbers and tuples of them. For these the order on lists is
        // that of the bits, unless the type of an element is not the same in both.
        int c = bits_cmp(ty, (const char*)a, (const char*)b);
        if (c != 2)
            return c == -1;
    }
    jl_svec_t *la = NULL, *lb = NULL;
    JL_GC_PUSH2(&la, &lb);
    la = jl_is_tuple(a) ? elements(a) : jl_svec1(a);
    lb = jl_is_tuple(b) ? elements(b) : jl_svec1(b);
    int smaller = args_smaller(jl_svec_data(la), jl_svec_len(la), jl_svec_data(lb), jl_svec_len(lb));
    JL_GC_POP();
    return smaller;
}

#ifdef __cplusplus
}
#endif
