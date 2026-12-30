// This file is a part of Julia. License is MIT: https://julialang.org/license

/*
  subtyping predicate

  Uses the algorithm described in section 4.2.2 of https://github.com/JeffBezanson/phdthesis/
  This code adds the following features to the core algorithm:

  - Type variables can be restricted to range over only concrete types.
    This is done by returning false if such a variable's lower bound is not concrete.
  - Diagonal rule: a type variable is concrete if it occurs more than once in
    covariant position, and never in invariant position. This sounds like a syntactic
    property, but actually isn't since it depends on which occurrences of a type
    variable the algorithm actually uses.
  - Unconstrained type vars (Bottom<:T<:Any) can match non-type values.
  - Vararg types have an int-valued length parameter N (in `Vararg{T,N}`).
  - Type{T}<:S if isa(T,S). Existing code assumes this, but it's not strictly
    correct since a type can equal `T` without having the same representation.
  - Free type variables are tolerated. This can hopefully be removed after a
    deprecation period.
*/
#include <stdlib.h>
#include <string.h>
#ifdef _OS_WINDOWS_
#include <malloc.h>
#endif
#include "julia.h"
#include "julia_internal.h"
#include "julia_assert.h"

#ifdef __cplusplus
extern "C" {
#endif

// stack of bits to keep track of which combination of Union components we are
// looking at (0 for Union.a, 1 for Union.b). forall_exists_subtype and
// exists_subtype loop over all combinations by updating a binary count in
// this structure.
// Union type decision points are discovered while the algorithm works.
// If a new Union decision is encountered, the `more` flag is set to tell
// the forall/exists loop to grow the stack.

typedef struct jl_bits_stack_t {
    uint32_t data[16];
    struct jl_bits_stack_t *next;
} jl_bits_stack_t;

typedef struct {
    int16_t depth;
    int16_t more;
    int16_t used;
    jl_bits_stack_t stack;
} jl_unionstate_t;

typedef struct {
    int16_t depth;
    int16_t more;
    int16_t used;
    uint8_t *stack;
} jl_saved_unionstate_t;

// How certain a lower-bound contribution to an existential variable is, for
// the purposes of the `envout` it computes (#61323). Context transitions only
// ever lower the channel (see `jl_stenv_t.bound_channel`); for the contributions to
// one variable see `record_lb_certainty`.
typedef enum {
    BOUND_NONE  = 0, // no (non-Bottom) lower-bound contribution yet
    BOUND_SKIP  = 1, // made during a match that some calls covered by the query
                     // skip (see `enter_upper_bound`). Not even an invariant occurrence
                     // binds this var for such a call
    BOUND_PROXY = 2, // derives from another variable's declared bounds: a
                     // `==`-equal rep of the query need not bind this var at all
    BOUND_EQ    = 3, // derives from a query value reached through an `==`
                     // equality wrapper (`Type{A}`): every `==`-equal rep of the
                     // query also binds this var, but only to an `==`-equal value
    BOUND_EGAL  = 4, // derives from an egality-pinned position (`TypeEgal`/type
                     // tag): the value is `===`-certain
} jl_bound_certainty_t;

// Linked list storing the type variable environment. A new jl_varbinding_t
// is pushed for each UnionAll type we encounter. `lb` and `ub` are updated
// during the computation.
// Most of the complexity is due to the "diagonal rule", requiring us to
// identify which type vars range over only concrete types.
typedef struct jl_varbinding_t {
    jl_tvar_t *var; // store NULL to "delete" this from env (temporarily)
    jl_value_t *JL_NONNULL lb;
    jl_value_t *JL_NONNULL ub;
    int8_t existential; // whether this variable should be treated as existential
    int8_t occurs;      // occurs in any position
    int8_t occurs_inv;  // occurs in invariant position
    int8_t pinned;      // an invariant occurrence matched a term free of existential vars
    int8_t occurs_cov;  // # of occurrences in covariant position within the
                        // current consistency-check scope (reset on entry to
                        // `subtype_ccheck` / `subtype_in_env` /
                        // `intersect_aside`, restored on exit).
                        // Saturates at 2. Covariant occurrences inside
                        // nested Tuple{} accumulate into this counter as long
                        // as no consistency check is entered.
    int8_t cov_diag;    // max value `occurs_cov` reached in any (already-closed)
                        // consistency-check scope. The diagonal-rule test is
                        // `max(occurs_cov, cov_diag) > 1`, so a variable is
                        // diagonal iff it occurred >= 2 times in some single
                        // scope (the outer scope or any consistency check),
                        // rather than summed across consistency checks.
    int8_t triangular;  // `jl_stenv_t.triangular` when this variable was introduced
    int8_t concrete;    // 1 if another variable has a constraint forcing this one to be concrete
    int8_t lb_not_concrete; // 1 if `lb` is a left-side variable whose scope has ended (so it is
                        // too late to set `concrete` for it), and which can stand for an
                        // abstract type
    int8_t max_offset;  // record the maximum positive offset of the variable (up to 32)
                        // max_offset < 0 if this variable occurs outside VarargNum.
    // constraintkind: in covariant position, we try three different ways to compute var ∩ type:
    // let ub = var.ub ∩ type
    // 0 - var.ub <: type ? var : ub
    // 1 - var.ub = ub; return var
    // 2 - var.lb = lb; return ub
    int8_t constraintkind;
    int8_t constraint_used; // `constraintkind` decided how this variable was intersected
    int8_t intvalued; // intvalued: must be integer-valued; i.e. occurs as N in Vararg{_,N}
    int8_t limited;
    int8_t intersected; // whether this variable has been intersected
    int8_t widened_to_kind;   // Type{X} was widened: 1 to a union of kinds,
                              // 2 to all types in `ub` (see `widen_Type_to_union`)
    int8_t lb_certainty; // certainty (jl_bound_certainty_t) of the lower bound (see
                         // `record_lb_certainty`); a type-valued binding
                         // below BOUND_EGAL is only known up to `==` (#61323) and is
                         // wrapped as an uncertainty marker in `envout`, with the
                         // marker `constrained` (defined for every `==`-equal query
                         // rep) iff the channel is at least BOUND_EQ
    int8_t inv_certainty; // strongest channel through which an invariant occurrence
                          // was matched
    int8_t lb_required;  // a lower-bound contribution came from a covariant tuple
                         // element that is present in every concrete member of
                         // the current left-side branch
    int8_t occurs_always; // 1 if an occurrence isn't only in the element type of a Vararg that can
                         // be empty, so every value of the left type binds this var
    int8_t lb_spell;     // spelling authority (see `spell_authority`) of the
                         // contribution that supplied the current `lb` OBJECT.
                         // Among `==`-equal spellings, the binding takes the first one
                         // with the most authority. So a spelling recorded
                         // through an equality wrapper (a bare argument value,
                         // `==`-authoritative only) does not displace a canonical
                         // one from an invariant position of a type tag: that keeps
                         // the binding agreed between by-type queries and the runtime
                         // MethodInstances they cover (#61323)
    int8_t tainted_inner; // 1 if this var's bounds reference a TypeVar from a vb that
                          // was pushed at depth0 *strictly greater* than this var's
                          // depth0 and has since been popped. Such "inner" tvars
                          // would not be substituted by going to a more concrete LHS
                          // (they live inside Type{...}/etc value positions), so a
                          // value that still has free typevars is leaky regardless of
                          // what `constrained` says.
    int8_t body_occurs_inv; // cached `var_occurs_invariant(u->body, u->var)` — the
                            // static "occurs invariantly" check used by the diagonal
                            // rule (since #34272). Unlike the dynamic `occurs_inv`
                            // counter, this is a pure structural property of the
                            // UnionAll body and does not change during traversal.
                            // -1 until computed from `ua` (see `vb_body_occurs_inv`).
    int16_t depth0;         // # of invariant constructors nested around the UnionAll type for this var
    // array of typevars that our bounds depend on, whose UnionAlls need to be
    // moved outside ours.
    jl_array_t *innervars;
    jl_unionall_t *ua;      // the UnionAll, for computing facts about it on demand
    struct jl_varbinding_t *prev;
} jl_varbinding_t;

typedef struct jl_ivarbinding_t {
    jl_tvar_t **var;
    jl_value_t **lb;
    jl_value_t **ub;
    // NULL if var/lb/ub point to stack slots.  Otherwise, this is the GC object
    // through they are rooted, and we need a write barrier when writing to
    // them.
    jl_value_t *owner;
    jl_varbinding_t *root;
    struct jl_ivarbinding_t *next;
} jl_ivarbinding_t;

static void set_ivar_slot(jl_ivarbinding_t *b, void *slot, jl_value_t *val) JL_NOTSAFEPOINT
{
    if (b->owner)
        jl_gc_wb(b->owner, slot, val);
    *(jl_value_t**)slot = val;
}

// an unfinished check of `x <: y`, or intersection of the var `x` with `y`
typedef struct JL_GC_TRACKED_TYPE jl_ccheck_t {
    jl_value_t *x;
    jl_value_t *y;
    // 0 and 1: a check, 1 if it's local, see `subtype_unless_unfinished`. A local one can start one
    // of kind 0 with the same types, which isn't a repetition.
    // 2: an intersection. 3: `x` or `y` is a ∀ var, and its bound is compared.
    int kind;
    struct jl_ccheck_t *prev;
} jl_ccheck_t;

// subtype algorithm state
typedef struct JL_GC_TRACKED_TYPE jl_stenv_t {
    // N.B.: varbindings are created on the stack and rooted there
    jl_varbinding_t *vars;    // type variable environment
    jl_unionstate_t Lunions;  // union state for unions on the left of A <: B
    jl_unionstate_t Runions;  // union state for unions on the right
    // N.B.: envout is gc-rooted
    jl_value_t **envout;      // for passing caller the computed bounds of right-side variables
    int envsz;                // length of envout
    int envidx;               // current index in envout
    int invdepth;             // current number of invariant constructors we're nested in
    int check_invdepth;       // `invdepth` at the start of the innermost
                              // bounds-consistency check (0 outside of these)
    int bound_channel;        // certainty (jl_bound_certainty_t) of lower-bound
                              // contributions recorded in the current context;
                              // starts at BOUND_EGAL and is only ever lowered:
                              // to BOUND_EQ inside an x-side equality wrapper
                              // (`Type{A}` matched by `==`), or for a parameter with
                              // several spellings of an x-side type that contains
                              // typevars, to BOUND_PROXY inside
                              // a bounds-consistency check on a typevar-containing
                              // x-term (whose bindings derive from another var's
                              // declared bounds rather than from a query value), to
                              // BOUND_SKIP inside the upper bound of a left-side var
                              // that may be `Union{}` (see `enter_upper_bound`)
    int value_descent;        // true inside a parameter of a closed x-side type (of
                              // which there is only one object, see `lookup_type`) or
                              // the `A` of `TypeEgal{A}`: the x-term is then a known
                              // type OBJECT, so structural descent into it
                              // preserves the identity certainty carried by
                              // `bound_channel` and the covariant equality-wrapper
                              // demotion (which encodes that an argument-slot
                              // *spelling* only pins the runtime value up to `==`)
                              // does not apply
    int spell_channel;        // authority (jl_bound_certainty_t) of the *spelling*
                              // a lower-bound contribution carries in the current
                              // context. Mirrors `bound_channel`, but is also
                              // lowered to BOUND_EQ when descending from an
                              // egality-pinned value into an equality wrapper
                              // (`TypeEgal{A} <: Type{B}`): the value `A` is
                              // egal-known, yet `Type{B}` constrains `B` only up
                              // to `==`, so `A`'s spelling must not displace a
                              // canonical (type-tag-derived) spelling of the same
                              // binding (see `spell_authority`)
    int intersection;         // true iff subtype is being called from intersection
    int triangular;           // 1 (2) if the right (left) type has to be below the other one,
                              // like `X` when intersecting Ref{X} with Ref{<:Y}
    int outer_triangular;     // `triangular` when the variable with this bound `Y` was introduced
    int in_bound;             // when intersecting the bound of a variable
    int optional;             // when intersecting types that don't have to match: the bounds of a variable,
                              // which can be `Union{}`, members of a union, which can match others, or
                              // the elements of a `Vararg`, which can be empty
    int ignore_lb_required;   // true while checking a variable's declared bound
    int open_depth;           // `depth0` of the left-side vars that are replaced in a call that the
                              // query covers: 0, or `invdepth` inside the bound of such a var, where
                              // e.g. `Vector{W} where W<:Vector{Int}` may become `Vector{Union{}}`.
                              // A var with a larger `depth0` is part of a type parameter that is the
                              // same in every call (see `enter_upper_bound`)
    int maybe_empty;          // is this within a Vararg on the left that can be empty?
    int closed_inputs;        // true iff the top-level inputs have no free typevars, so a
                              // UnionAll var can only alias one already in `vars`;
                              // -1 until computed from `inputs` (see `may_capture_free_var`)
    jl_value_t *inputs[2];    // the top-level inputs (rooted by the caller)
    jl_typeenv_t *intersecting; // (var, type) pairs whose bound intersection is in progress
    int gave_up;              // has a check led back to itself? Then the intersection returns `y`
    jl_ccheck_t *cchecks;     // unfinished checks, innermost first
    // Used to represent the length difference between 2 vararg.
    // intersect(X, Y) ==> X = Y + Loffset
    int Loffset;
    // Nesting depth of Vararg element intersections, where disjoint types admit empty tuples.
    // Each intersect_all starts a new scope.
    int vararg_elements;
    // Set for an element of two Varargs that can both be empty, also in a nested intersect_all
    int8_t optional_element;
    // Should `x <: Union{A,B}` try both `A` and `B` and merge the bounds that they give? 2: compare a variable with the next union as a whole
    int8_t all_members;
    // Can a check with `<:` have missed something? It only tried a part of the choices for unions, or it has rejected a bound with an inner
    // variable, although a single value could be right for all values of that.
    int8_t other_choices;
    int8_t merge_choices;     // should the checks in this intersection merge the bounds for all choices? See `intersect_outermost`
    unsigned nchoices; // how often a union was intersected, or Varargs were taken as empty
    // Two Varargs in a parameter have elements in common, but were not taken as empty
    int8_t nonempty_varargs;
    // Take them as empty if `<:` doesn't find that their elements can be equal
    int8_t empty_varargs;
    int8_t in_param_union;    // is this within a member of a union that is a parameter, and not in the bound of a variable?
    int8_t disjoint_varargs;  // did the elements of two trailing `Vararg`s have nothing in common?
} jl_stenv_t;

// state manipulation utilities

// look up a type variable in an environment
static int binding_has_innervar(jl_varbinding_t *b, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    if (b->innervars == NULL)
        return 0;
    for (size_t i = 0; i < jl_array_len(b->innervars); i++) {
        if ((jl_tvar_t*)jl_array_ptr_ref(b->innervars, i) == v)
            return 1;
    }
    return 0;
}

static void push_innervar(jl_varbinding_t *b, jl_value_t *v) JL_CANSAFEPOINT
{
    assert(jl_is_typevar(v));
    if (binding_has_innervar(b, (jl_tvar_t*)v))
        return;
    if (b->innervars == NULL)
        b->innervars = jl_alloc_array_1d(jl_array_any_type, 0);
    jl_array_ptr_1d_push(b->innervars, v);
}

#ifndef __clang_gcanalyzer__
static jl_varbinding_t *lookup_binding(jl_stenv_t *e, jl_tvar_t *v, int *innervar) JL_GLOBALLY_ROOTED JL_NOTSAFEPOINT
{
    jl_varbinding_t *b = e->vars;
    while (b != NULL) {
        if (b->var == v) {
            if (innervar)
                *innervar = 0;
            return b;
        }
        b = b->prev;
    }
    if (innervar) {
        b = e->vars;
        while (b != NULL) {
            if (binding_has_innervar(b, v)) {
                *innervar = 1;
                return NULL;
            }
            b = b->prev;
        }
        *innervar = 0;
    }
    return NULL;
}
#else
extern jl_varbinding_t *lookup_binding(jl_stenv_t *e, jl_tvar_t *v, int *innervar) JL_GLOBALLY_ROOTED JL_NOTSAFEPOINT;
#endif
jl_varbinding_t *lookup_binding(jl_stenv_t *e, jl_tvar_t *v, int *innervar) JL_GLOBALLY_ROOTED JL_NOTSAFEPOINT;

static jl_varbinding_t *lookup(jl_stenv_t *e, jl_tvar_t *v) JL_GLOBALLY_ROOTED JL_NOTSAFEPOINT
{
    return lookup_binding(e, v, NULL);
}

// union-stack tools

static int statestack_get(jl_unionstate_t *st, int i) JL_NOTSAFEPOINT
{
    assert(i >= 0 && i < 32767); // limited by the depth bit.
    // get the `i`th bit in an array of 32-bit words
    jl_bits_stack_t *stack = &st->stack;
    while (i >= sizeof(stack->data) * 8) {
        // We should have set this bit.
        assert(stack->next);
        stack = stack->next;
        i -= sizeof(stack->data) * 8;
    }
    return (stack->data[i>>5] & (1u<<(i&31))) != 0;
}

static void statestack_set(jl_unionstate_t *st, int i, int val) JL_NOTSAFEPOINT
{
    assert(i >= 0 && i < 32767); // limited by the depth bit.
    jl_bits_stack_t *stack = &st->stack;
    while (i >= sizeof(stack->data) * 8) {
        if (__unlikely(stack->next == NULL)) {
            stack->next = (jl_bits_stack_t *)malloc(sizeof(jl_bits_stack_t));
            stack->next->next = NULL;
        }
        stack = stack->next;
        i -= sizeof(stack->data) * 8;
    }
    if (val)
        stack->data[i>>5] |= (1u<<(i&31));
    else
        stack->data[i>>5] &= ~(1u<<(i&31));
}

#define has_next_union_state(e, R) ((((R) ? &(e)->Runions : &(e)->Lunions)->more) != 0)

static int next_union_state(jl_stenv_t *e, int8_t R) JL_NOTSAFEPOINT
{
    jl_unionstate_t *state = R ? &e->Runions : &e->Lunions;
    if (state->more == 0)
        return 0;
    // reset `used` and let `pick_union_decision` clean the stack.
    state->used = state->more;
    statestack_set(state, state->used - 1, 1);
    return 1;
}

static int pick_union_decision(jl_stenv_t *e, int8_t R) JL_NOTSAFEPOINT
{
    jl_unionstate_t *state = R ? &e->Runions : &e->Lunions;
    if (state->depth >= state->used) {
        statestack_set(state, state->used, 0);
        state->used++;
    }
    int ui = statestack_get(state, state->depth);
    state->depth++;
    if (ui == 0)
        state->more = state->depth; // memorize that this was the deepest available choice
    return ui;
}

static jl_value_t *pick_union_element(jl_value_t *u JL_PROPAGATES_ROOT, jl_stenv_t *e, int8_t R) JL_NOTSAFEPOINT
{
    do {
        if (pick_union_decision(e, R))
            u = ((jl_uniontype_t*)u)->b;
        else
            u = ((jl_uniontype_t*)u)->a;
    } while (jl_is_uniontype(u));
    return u;
}

#define push_unionstate(saved, src)                                  \
    do {                                                             \
        (saved)->depth = (src)->depth;                               \
        (saved)->more = (src)->more;                                 \
        (saved)->used = (src)->used;                                 \
        jl_bits_stack_t *srcstack = &(src)->stack;                   \
        int pushbits = ((saved)->used+7)/8;                          \
        (saved)->stack = (uint8_t *)alloca(pushbits);                \
        for (int n = 0; n < pushbits; n += sizeof(srcstack->data)) { \
            assert(srcstack != NULL);                                \
            int rest = pushbits - n;                                 \
            if (rest > sizeof(srcstack->data))                       \
                rest = sizeof(srcstack->data);                       \
            memcpy(&(saved)->stack[n], &srcstack->data, rest);       \
            srcstack = srcstack->next;                               \
        }                                                            \
    } while (0);

#define pop_unionstate(dst, saved)                                  \
    do {                                                            \
        (dst)->depth = (saved)->depth;                              \
        (dst)->more = (saved)->more;                                \
        (dst)->used = (saved)->used;                                \
        jl_bits_stack_t *dststack = &(dst)->stack;                  \
        int popbits = ((saved)->used+7)/8;                          \
        for (int n = 0; n < popbits; n += sizeof(dststack->data)) { \
            assert(dststack != NULL);                               \
            int rest = popbits - n;                                 \
            if (rest > sizeof(dststack->data))                      \
                rest = sizeof(dststack->data);                      \
            memcpy(&dststack->data, &(saved)->stack[n], rest);      \
            dststack = dststack->next;                              \
        }                                                           \
    } while (0);

static int current_env_length(jl_stenv_t *e) JL_NOTSAFEPOINT
{
    jl_varbinding_t *v = e->vars;
    int len = 0;
    while (v) {
        len++;
        v = v->prev;
    }
    return len;
}

// Per-var saved env layout:
// [occurs, occurs_inv, occurs_cov, cov_diag, max_offset, lb_certainty, lb_required, lb_spell, pinned, concrete,
//  inv_certainty, lb_not_concrete, occurs_always].
#define JL_SAVEDENV_BYTES_PER_VAR 13

// Combined covariance count used for diagonal-rule decisions: the max of the
// counter for the current consistency-check scope and the largest count
// observed in any already-closed scope. A variable is diagonal iff
// `cov_count(vb) > 1`.
static inline int8_t cov_count(const jl_varbinding_t *vb) JL_NOTSAFEPOINT
{
    return vb->occurs_cov > vb->cov_diag ? vb->occurs_cov : vb->cov_diag;
}

typedef struct {
    int8_t *buf;
    int rdepth;
    int8_t _space[104]; // == 8 * JL_SAVEDENV_BYTES_PER_VAR
    jl_gcframe_t gcframe;
    jl_value_t *roots[24]; // == 8 * 3 (lb, ub, innervars)
} jl_savedenv_t;

// Position of a subtype/intersect call within a type's structure. Determines
// whether (and how) a typevar occurrence at this position counts toward the
// diagonal rule (see record_var_occurrence).
typedef enum {
    PARAM_NONE      = 0,  // not inside a covariant/invariant context (top-level
                          // entry, UnionAll body before any constructor, or
                          // bound consistency recheck) — no occurrence recorded
    PARAM_COVARIANT = 1,  // inside a covariant parameter (Tuple/Vararg element)
    PARAM_INVARIANT = 2,  // inside an invariant parameter (most DataType
                          // parameters, Vararg length)
} jl_param_pos_t;

// When sv is non-NULL, we're writing into a heap svec that needs a barrier.
static void set_env_root(jl_svec_t *sv, jl_value_t **slot, jl_value_t *val) JL_NOTSAFEPOINT
{
    if (sv)
        jl_gc_wb(sv, slot, val);
    *slot = val;
}

// the svec with the saved bounds if there are too many of them for `se->roots`, or NULL
static jl_svec_t *saved_env_svec(jl_savedenv_t *se) JL_NOTSAFEPOINT
{
    if (se->gcframe.nroots != JL_GC_ENCODE_PUSHARGS(1))
        return NULL;
    jl_svec_t *sv = (jl_svec_t*)se->roots[0];
    assert(sv && jl_is_svec(sv));
    return sv;
}

// the saved `lb`, `ub` and `innervars` of each variable
static jl_value_t **saved_env_roots(jl_savedenv_t *se, int *nroots) JL_NOTSAFEPOINT
{
    jl_svec_t *sv = saved_env_svec(se);
    JL_GC_PROMISE_ROOTED(sv); // clang-sagc doesn't know this came from our GC frame
    *nroots = sv ? jl_svec_len(sv) : JL_GC_DECODE_NROOTS(se->gcframe.nroots);
    return sv ? jl_svec_data(sv) : se->roots;
}

static void re_save_env(jl_stenv_t *e, jl_savedenv_t *se, int root)
{
    int nroots = 0;
    jl_svec_t *sv = root ? saved_env_svec(se) : NULL;
    jl_value_t **roots = root ? saved_env_roots(se, &nroots) : NULL;
    jl_varbinding_t *v = e->vars;
    int i = 0, j = 0;
    while (v != NULL) {
        if (root) {
            set_env_root(sv, &roots[i++], v->lb);
            set_env_root(sv, &roots[i++], v->ub);
            set_env_root(sv, &roots[i++], (jl_value_t*)v->innervars);
        }
        se->buf[j++] = v->occurs;
        se->buf[j++] = v->occurs_inv;
        se->buf[j++] = v->occurs_cov;
        se->buf[j++] = v->cov_diag;
        se->buf[j++] = v->max_offset;
        se->buf[j++] = v->lb_certainty;
        se->buf[j++] = v->lb_required;
        se->buf[j++] = v->lb_spell;
        se->buf[j++] = v->pinned;
        se->buf[j++] = v->concrete;
        se->buf[j++] = v->inv_certainty;
        se->buf[j++] = v->lb_not_concrete;
        se->buf[j++] = v->occurs_always;
        v = v->prev;
    }
    assert(i == nroots); (void)nroots;
    se->rdepth = e->Runions.depth;
}

static void alloc_env(jl_stenv_t *e, jl_savedenv_t *se, int root) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    int len = current_env_length(e);
    se->gcframe.nroots = 0;
    se->gcframe.prev = NULL;
    se->roots[0] = NULL;
    if (len > 8) {
        if (root) {
            se->gcframe.nroots = JL_GC_ENCODE_PUSHARGS(1);
            se->gcframe.prev = ct->gcstack;
            ct->gcstack = &se->gcframe;
            jl_svec_t *sv = jl_alloc_svec(len * 3);
            se->roots[0] = (jl_value_t*)sv;
        }
    }
    else {
        if (root && len) {
            for (int i = 0; i < len * 3; i++)
                se->roots[i] = NULL;
            se->gcframe.nroots = JL_GC_ENCODE_PUSHARGS(len * 3);
            se->gcframe.prev = ct->gcstack;
            ct->gcstack = &se->gcframe;
        }
    }
    se->buf = (len > 8 ? (int8_t*)malloc_s(len * JL_SAVEDENV_BYTES_PER_VAR) : se->_space);
#ifdef __clang_gcanalyzer__
    memset(se->buf, 0, len * JL_SAVEDENV_BYTES_PER_VAR);
#endif
}

static void save_env(jl_stenv_t *e, jl_savedenv_t *se, int root) JL_CANSAFEPOINT
{
    alloc_env(e, se, root);
    re_save_env(e, se, root);
}

static void free_env(jl_savedenv_t *se) JL_NOTSAFEPOINT
{
    if (se->gcframe.nroots) {
        assert(jl_current_task->gcstack == &se->gcframe);
#ifndef __clang_gcanalyzer__
        // `alloc_env` pushes this frame by hand rather than with JL_GC_PUSH*,
        // and the GC analyzer models only the macros, so it never sees that
        // push. Hide the matching pop from it as well.
        JL_GC_POP();
#endif
    }
    if (se->buf != se->_space)
        free(se->buf);
    se->buf = NULL;
    se->gcframe.nroots = 0;
}

static void free_stenv(jl_stenv_t *e) JL_NOTSAFEPOINT
{
    for (int R = 0; R < 2; R++) {
        jl_bits_stack_t *temp = R ? e->Runions.stack.next : e->Lunions.stack.next;
        while (temp != NULL) {
            jl_bits_stack_t *next = temp->next;
            free(temp);
            temp = next;
        }
    }
}

static void restore_env(jl_stenv_t *e, jl_savedenv_t *se, int root) JL_NOTSAFEPOINT
{
    int nroots = 0;
    jl_value_t *JL_NONNULL *roots = root ? saved_env_roots(se, &nroots) : NULL;
    jl_varbinding_t *v = e->vars;
    int i = 0, j = 0;
    while (v != NULL) {
        if (root) {
            v->lb = roots[i++];
            v->ub = roots[i++];
            v->innervars = (jl_array_t*)roots[i++];
        }
        v->occurs = se->buf[j++];
        v->occurs_inv = se->buf[j++];
        v->occurs_cov = se->buf[j++];
        v->cov_diag = se->buf[j++];
        v->max_offset = se->buf[j++];
        v->lb_certainty = se->buf[j++];
        v->lb_required = se->buf[j++];
        v->lb_spell = se->buf[j++];
        v->pinned = se->buf[j++];
        v->concrete = se->buf[j++];
        v->inv_certainty = se->buf[j++];
        v->lb_not_concrete = se->buf[j++];
        v->occurs_always = se->buf[j++];
        v = v->prev;
    }
    assert(i == nroots); (void)nroots;
    e->Runions.depth = se->rdepth;
    if (e->envout && e->envidx < e->envsz)
        memset(&e->envout[e->envidx], 0, (e->envsz - e->envidx)*sizeof(void*));
}

#define flip_offset(e) ((e)->Loffset *= -1)

// type utilities

// Return true if `T == Union{}`
static int is_bottom_bound(jl_value_t *T) JL_NOTSAFEPOINT
{
    while (1) {
        if (jl_is_typevar(T)) {
            T = ((jl_tvar_t*)T)->ub;
        }
        else if (jl_is_uniontype(T)) {
            if (!is_bottom_bound(((jl_uniontype_t*)T)->a))
                return 0;
            T = ((jl_uniontype_t*)T)->b;
        }
        else {
            return T == jl_bottom_type;
        }
    }
}

// Return true if `t == TypeofBottom`
static int is_typeofbottom_typealias(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (t == NULL)
        return 0;
    if (jl_typeofbottom_type == NULL)
        return 0;
    if (t == (jl_value_t*)jl_typeofbottom_type)
        return 1;
    return jl_is_typeeq(t) && is_bottom_bound(jl_typeeq_T(t));
}

static jl_value_t *normalize_typeofbottom_typealias(jl_value_t *t) JL_NOTSAFEPOINT
{
    return is_typeofbottom_typealias(t) ? (jl_value_t*)jl_typeofbottom_type : t;
}

// quickly test that two types are identical (egal, `===`)
static int obviously_egal(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (a == b) return 1;
    // NB: do NOT normalize the `Type{Union{}}`/`TypeofBottom` typealias here.
    // Those two are `==` but not `===`, so conflating them is unsound for an
    // egality test — in particular for egality-keyed `TypeEgal{...}` slots,
    // where `TypeEgal{Type{Union{}}}` and `TypeEgal{TypeofBottom}` are distinct
    // types with different subtype behavior (#61323). (`obviously_unequal`
    // keeps the normalization: under `==` the pair is equal, hence not unequal.)
    if (jl_typeof(a) != jl_typeof(b)) return 0;
    if (jl_is_datatype(a)) {
        jl_datatype_t *ad = (jl_datatype_t*)a;
        jl_datatype_t *bd = (jl_datatype_t*)b;
        if (ad->name != bd->name) return 0;
        if (ad->isconcretetype || bd->isconcretetype) return 0;
        size_t i, np = jl_nparams(ad);
        if (np != jl_nparams(bd)) return 0;
        for (i = 0; i < np; i++) {
            if (!obviously_egal(jl_tparam(ad,i), jl_tparam(bd,i)))
                return 0;
        }
        return 1;
    }
    if (jl_is_uniontype(a) || jl_is_intersecttype(a)) {
        return obviously_egal(((jl_uniontype_t*)a)->a, ((jl_uniontype_t*)b)->a) &&
            obviously_egal(((jl_uniontype_t*)a)->b, ((jl_uniontype_t*)b)->b);
    }
    if (jl_is_unionall(a)) {
        return ((jl_unionall_t*)a)->var == ((jl_unionall_t*)b)->var &&
            obviously_egal(((jl_unionall_t*)a)->body, ((jl_unionall_t*)b)->body);
    }
    if (jl_is_vararg(a)) {
        jl_vararg_t *vma = (jl_vararg_t *)a;
        jl_vararg_t *vmb = (jl_vararg_t *)b;
        return obviously_egal(jl_unwrap_vararg(vma), jl_unwrap_vararg(vmb)) &&
            ((!vma->N && !vmb->N) || (vma->N && vmb->N && obviously_egal(vma->N, vmb->N)));
    }
    if (jl_is_some_Type(a))
        return obviously_egal(jl_some_Type_T(a), jl_some_Type_T(b));
    if (jl_is_typevar(a)) return 0;
    return !jl_is_type(a) && jl_egal(a,b);
}

// Whether the type-names show that a component of the union `a` is not a subtype of `b`: no
// component of `b` has its type-name, or one above it. The names above a component are known even
// while its supertype is computed, which may be what this comparison is made for
static int has_unrelated_component(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    a = jl_unwrap_unionall(a);
    if (jl_is_uniontype(a))
        return has_unrelated_component(((jl_uniontype_t*)a)->a, b) ||
               has_unrelated_component(((jl_uniontype_t*)a)->b, b);
    b = jl_unwrap_unionall(b);
    if (jl_is_uniontype(b))
        return has_unrelated_component(a, ((jl_uniontype_t*)b)->a) &&
               has_unrelated_component(a, ((jl_uniontype_t*)b)->b);
    if (!jl_is_datatype(a) || !jl_is_datatype(b))
        return 0;
    jl_datatype_t *ad = (jl_datatype_t*)a;
    while (ad != NULL && ad->name != ((jl_datatype_t*)b)->name) {
        if (ad == jl_any_type)
            return 1;
        ad = jl_typename_super(ad->name);
    }
    return 0;
}

static int obviously_unequal(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (a == b)
        return 0;
    a = normalize_typeofbottom_typealias(a);
    b = normalize_typeofbottom_typealias(b);
    if (a == b)
        return 0;
    if (jl_is_unionall(a))
        a = jl_unwrap_unionall(a);
    if (jl_is_unionall(b))
        b = jl_unwrap_unionall(b);
    if (jl_is_datatype(a)) {
        if (b == jl_bottom_type)
            return 1;
        if (jl_is_datatype(b)) {
            jl_datatype_t *ad = (jl_datatype_t*)a;
            jl_datatype_t *bd = (jl_datatype_t*)b;
            if (ad->name != bd->name)
                return 1;
            int istuple = (ad->name == jl_tuple_typename);
            if (jl_type_equality_is_identity(a, b))
                return 1;
            size_t i, np;
            if (istuple) {
                size_t na = jl_nparams(ad), nb = jl_nparams(bd);
                if (jl_is_va_tuple(ad)) {
                    na -= 1;
                    if (jl_is_va_tuple(bd))
                        nb -= 1;
                }
                else if (jl_is_va_tuple(bd)) {
                    nb -= 1;
                }
                else if (na != nb) {
                    return 1;
                }
                np = na < nb ? na : nb;
            }
            else {
                np = jl_nparams(ad);
                if (np != jl_nparams(bd))
                    return 1;
            }
            for (i = 0; i < np; i++) {
                if (obviously_unequal(jl_tparam(ad, i), jl_tparam(bd, i)))
                    return 1;
            }
        }
    }
    else if (a == jl_bottom_type && jl_is_datatype(b)) {
        return 1;
    }
    if ((jl_is_uniontype(a) || jl_is_uniontype(b)) &&
            (has_unrelated_component(a, b) || has_unrelated_component(b, a)))
        return 1;
    // `Type{X}` is invariant in `X`: its instances are the types `== X`, so
    // `Type{X} == Type{Y}` only if `X == Y`. `Type{Union{}}` was normalized to
    // `TypeofBottom` above: compare that as `Type{Union{}}`.
    if (jl_is_typeeq(a) && jl_is_typeeq(b))
        return obviously_unequal(jl_typeeq_T(a), jl_typeeq_T(b));
    if (a == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(b))
        return obviously_unequal(jl_bottom_type, jl_typeeq_T(b));
    if (jl_is_typeeq(a) && b == (jl_value_t*)jl_typeofbottom_type)
        return obviously_unequal(jl_typeeq_T(a), jl_bottom_type);
    if (jl_is_typeegal(a) && jl_is_typeegal(b))
        return obviously_unequal(jl_typeegal_T(a), jl_typeegal_T(b));
    if (jl_is_typevar(a) && jl_is_typevar(b) && obviously_unequal(((jl_tvar_t*)a)->ub, ((jl_tvar_t*)b)->ub))
        return 1;
    if (jl_is_long(a)) {
        if (jl_is_long(b) && jl_unbox_long(a) != jl_unbox_long(b))
            return 1;
    }
    else if (jl_is_long(b)) {
        return 1;
    }
    if ((jl_is_symbol(a) || jl_is_symbol(b)) && a != b)
        return 1;
    return 0;
}

JL_DLLEXPORT int jl_obviously_unequal(jl_value_t *a, jl_value_t *b)
{
    return obviously_unequal(a, b);
}

// Whether one of `x` and `y` is a `Union` and the other one is a value that is not a type, like
// the parameter of `Val{2}`. As a `Union` is a type, they can't be equal, which an invariant
// parameter requires. Comparing the members one by one would miss that: a typevar in the `Union`
// can match the value.
static int is_union_and_value(jl_value_t *x, jl_value_t *y) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(x))
        return !jl_is_type(y) && !jl_is_typevar(y);
    return jl_is_uniontype(y) && !jl_is_type(x) && !jl_is_typevar(x);
}

// `obviously_egal(a, b)`, with its cheapest rejections inline
STATIC_INLINE int obviously_egal_quick(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (a == b)
        return 1;
    if (jl_typeof(a) != jl_typeof(b))
        return 0;
    if (jl_is_datatype(a) && ((jl_datatype_t*)a)->name != ((jl_datatype_t*)b)->name)
        return 0;
    return obviously_egal(a, b);
}

// whether `x`, not a union, is obviously egal to some member of `u`
static int obviously_member_of_union(jl_value_t *u, jl_value_t *x) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(u)) {
        jl_value_t *a = ((jl_uniontype_t*)u)->a;
        if (jl_is_uniontype(a) ? obviously_member_of_union(a, x) : obviously_egal_quick(a, x))
            return 1;
        u = ((jl_uniontype_t*)u)->b;
    }
    return obviously_egal_quick(u, x);
}

// whether every member of `x` is obviously egal to some member of `u`
static int obviously_in_union(jl_value_t *u, jl_value_t *x) JL_NOTSAFEPOINT
{
    while (jl_is_uniontype(x)) {
        if (!obviously_in_union(u, ((jl_uniontype_t*)x)->a))
            return 0;
        x = ((jl_uniontype_t*)x)->b;
    }
    return obviously_member_of_union(u, x);
}

// the types whose instances are all themselves types: the concrete kinds plus the
// abstract kind `AnyType` (`== Type`, though not `===`)
STATIC_INLINE int is_kind_or_anytype(jl_value_t *t) JL_NOTSAFEPOINT
{
    return jl_is_kind(t) || t == (jl_value_t*)jl_anytype_type;
}

// whether instances of `d` may be type objects, i.e. `d` is `Any` or at or below `AnyType`
static int datatype_may_contain_types(jl_datatype_t *d) JL_NOTSAFEPOINT
{
    if (d == jl_any_type)
        return 1;
    while (d != jl_any_type) {
        if (d == jl_anytype_type)
            return 1;
        d = jl_typename_super(d->name);
        if (d == NULL)
            return 1; // definition in progress
    }
    return 0;
}

// the supertype of `dt` named `name`, or `Any`; NULL if a definition is in
// progress. A lazy supertype is computed, so the answer does not depend on
// which supertypes have been demanded already, unless only the type-names
// are needed (`names`)
static jl_datatype_t *super_named(jl_datatype_t *dt JL_PROPAGATES_ROOT, jl_typename_t *name, int names) JL_CANSAFEPOINT
{
    while (dt != jl_any_type && dt->name != name) {
        dt = names ? jl_typename_super(dt->name) : jl_get_super(dt);
        if (dt == NULL)
            return NULL;
    }
    return dt;
}

// Whether `t` can't be below `ub`, whatever values their typevars have. Every member of a
// union `t` has to be below `ub`. If there are typevars, only typenames are compared: `t` or
// one of its supertypes needs the name of a type in `ub`.
static int never_below(jl_value_t *t, jl_value_t *ub, int member) JL_CANSAFEPOINT
{
    while (jl_is_typevar(ub))
        ub = ((jl_tvar_t*)ub)->ub;
    // without typevars, a `t` that isn't in a union is left to the intersection
    if (member && !jl_is_uniontype(t) && !jl_has_free_typevars(t) && !jl_has_free_typevars(ub))
        return !jl_subtype(t, ub);
    t = jl_unwrap_unionall(t);
    ub = jl_unwrap_unionall(ub);
    if (jl_is_uniontype(t))
        return never_below(((jl_uniontype_t*)t)->a, ub, 1) || never_below(((jl_uniontype_t*)t)->b, ub, 1);
    if (jl_is_uniontype(ub))
        return never_below(t, ((jl_uniontype_t*)ub)->a, 0) && never_below(t, ((jl_uniontype_t*)ub)->b, 0);
    // a `Type` has no name, and `DataType <: Type`
    if (!jl_is_datatype(t) || !jl_is_datatype(ub) || t == (jl_value_t*)jl_any_type || ub == (jl_value_t*)jl_any_type)
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)t, *du = (jl_datatype_t*)ub;
    return dt->name != du->name && super_named(dt, du->name, 1) == jl_any_type;
}

// Whether the type parameters `x` and `y` (in the same invariant position) can never be
// equal, as their bounds (a typevar's upper bound) have unrelated typenames. If `inputs`
// is set, they are parts of the types that an intersection starts with, and a type equal to
// a typevar must be below its bound. That doesn't hold for the types that an intersection
// has in its environment: they can have the bound `Integer` in place of a `T<:Integer`.
static int params_never_equal(jl_value_t *x, jl_value_t *y, int inputs) JL_CANSAFEPOINT
{
    int tvx = jl_is_typevar(x), tvy = jl_is_typevar(y);
    if (tvx && tvy)
        return 0;
    if (tvx || tvy) {
        if (!jl_is_type(tvx ? y : x))
            return 0; // a typevar may stand for a value
        if (inputs)
            return tvx ? never_below(y, ((jl_tvar_t*)x)->ub, 0) : never_below(x, ((jl_tvar_t*)y)->ub, 0);
        if (tvx)
            x = ((jl_tvar_t*)x)->ub;
        else
            y = ((jl_tvar_t*)y)->ub;
    }
    x = jl_unwrap_unionall(x);
    y = jl_unwrap_unionall(y);
    if (!jl_is_datatype(x) || !jl_is_datatype(y) || x == (jl_value_t*)jl_any_type || y == (jl_value_t*)jl_any_type)
        return 0;
    jl_datatype_t *dx = (jl_datatype_t*)x, *dy = (jl_datatype_t*)y;
    return dx->name != dy->name && super_named(dx, dy->name, 1) == jl_any_type &&
           super_named(dy, dx->name, 1) == jl_any_type;
}

// Whether the type parameter `t` may be `Union{}`, as `Union{T,S}` may.
static int may_be_bottom(jl_value_t *t) JL_NOTSAFEPOINT
{
    t = jl_unwrap_unionall(t);
    if (jl_is_typevar(t))
        return may_be_bottom(((jl_tvar_t*)t)->lb);
    if (jl_is_uniontype(t))
        return may_be_bottom(((jl_uniontype_t*)t)->a) && may_be_bottom(((jl_uniontype_t*)t)->b);
    return t == jl_bottom_type;
}

// `covariant`: `a` and `b` are compared as sets of values (not as invariant parameters),
// so a typevar admits only the values of its upper bound
static int obviously_disjoint_(jl_value_t *a, jl_value_t *b, int specificity, int covariant, int inputs) JL_CANSAFEPOINT
{
    if (covariant) {
        while (jl_is_typevar(a))
            a = ((jl_tvar_t*)a)->ub;
        while (jl_is_typevar(b))
            b = ((jl_tvar_t*)b)->ub;
    }
    if (a == b || a == (jl_value_t*)jl_any_type || b == (jl_value_t*)jl_any_type)
        return 0;
    if (specificity && a == (jl_value_t*)jl_typeofbottom_type)
        return 0;
    if (jl_is_concrete_type(a) && jl_is_concrete_type(b) && jl_type_equality_is_identity(a, b))
        return 1;
    if (jl_is_unionall(a)) a = jl_unwrap_unionall(a);
    if (jl_is_unionall(b)) b = jl_unwrap_unionall(b);
    if (jl_is_uniontype(a))
        return obviously_disjoint_(((jl_uniontype_t *)a)->a, b, specificity, covariant, inputs) &&
               obviously_disjoint_(((jl_uniontype_t *)a)->b, b, specificity, covariant, inputs);
    if (jl_is_uniontype(b))
        return obviously_disjoint_(a, ((jl_uniontype_t *)b)->a, specificity, covariant, inputs) &&
               obviously_disjoint_(a, ((jl_uniontype_t *)b)->b, specificity, covariant, inputs);
    if (!specificity && (jl_is_some_Type(a) || jl_is_some_Type(b))) {
        if (jl_is_some_Type(a) && jl_is_some_Type(b)) {
            // the members are the types `==` to each parameter; a concrete type is never
            // `==` to a type it is disjoint from
            jl_value_t *ta = jl_some_Type_T(a), *tb = jl_some_Type_T(b);
            if (jl_has_free_typevars(ta) || jl_has_free_typevars(tb))
                return params_never_equal(ta, tb, inputs);
            return ((jl_is_concrete_type(ta) || jl_is_concrete_type(tb)) && obviously_disjoint_(ta, tb, 0, 0, inputs)) ||
                   params_never_equal(ta, tb, inputs);
        }
        // the members are type objects, which only a supertype of some kind can hold
        jl_value_t *d = jl_is_some_Type(a) ? b : a;
        return jl_is_datatype(d) && !datatype_may_contain_types((jl_datatype_t*)d);
    }
    if (jl_is_datatype(a) && jl_is_datatype(b)) {
        jl_datatype_t *ad = (jl_datatype_t*)a, *bd = (jl_datatype_t*)b;
        if (ad->name != bd->name) {
            // specificity only needs the names: declared subtypes take priority
            // (issue #21710)
            jl_datatype_t *temp = super_named(ad, bd->name, specificity);
            if (temp == NULL)
                return 0; // definition in progress
            if (temp == jl_any_type) {
                temp = super_named(bd, ad->name, specificity);
                if (temp == NULL)
                    return 0; // definition in progress
                if (temp == jl_any_type)
                    return 1;
                bd = temp;
            }
            else {
                ad = temp;
            }
            if (specificity)
                return 0;
        }
        int istuple = (ad->name == jl_tuple_typename);
        size_t np;
        if (istuple) {
            size_t na = jl_nparams(ad), nb = jl_nparams(bd);
            if (jl_is_va_tuple(ad)) {
                na -= 1;
                if (jl_is_va_tuple(bd))
                    nb -= 1;
            }
            else if (jl_is_va_tuple(bd)) {
                nb -= 1;
            }
            else if (!specificity && na != nb) {
                // note: some disjoint types (e.g. tuples of different lengths) can be more specific
                return 1;
            }
            np = na < nb ? na : nb;
        }
        else {
            np = jl_nparams(ad);
        }
        size_t i;
        for (i = 0; i < np; i++) {
            jl_value_t *ai = jl_tparam(ad, i);
            jl_value_t *bi = jl_tparam(bd, i);
            if (istuple && covariant) {
                while (jl_is_typevar(ai))
                    ai = ((jl_tvar_t*)ai)->ub;
                while (jl_is_typevar(bi))
                    bi = ((jl_tvar_t*)bi)->ub;
            }
            if (jl_is_typevar(ai) || jl_is_typevar(bi)) {
                // it's possible that Union{} is in this intersection
                if (!specificity && !istuple && params_never_equal(ai, bi, inputs))
                    return 1;
                continue;
            }
            if (jl_is_type(ai)) {
                if (jl_is_type(bi)) {
                    if (istuple && (ai == jl_bottom_type || bi == jl_bottom_type))
                        ; // TODO: this can return 1 if and when Tuple{Union{}} === Union{}
                    else if ((ai == jl_bottom_type && may_be_bottom(bi)) || (bi == jl_bottom_type && may_be_bottom(ai)))
                        ; // comparing one member of a union at a time would miss this
                    else if (obviously_disjoint_(ai, bi, specificity, istuple && covariant, inputs))
                        return 1;
                }
                else if (ai != (jl_value_t*)jl_any_type) {
                    return 1;
                }
            }
            else if (jl_is_type(bi)) {
                if (bi != (jl_value_t*)jl_any_type)
                    return 1;
            }
            else if (!jl_egal(ai, bi)) {
                return 1;
            }
        }
    }
    else if (a == jl_bottom_type || b == jl_bottom_type) {
        return 1;
    }
    return 0;
}

int obviously_disjoint(jl_value_t *a, jl_value_t *b, int specificity) JL_CANSAFEPOINT
{
    return obviously_disjoint_(a, b, specificity, !specificity, 0);
}

// The same for the types that an intersection starts with (see `params_never_equal`), also if it's a
// separate one that is needed during another, as in `simple_intersect`
static int inputs_obviously_disjoint(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    return obviously_disjoint_(a, b, 0, 1, 1);
}

// compute a least upper bound of `a` and `b`
static jl_value_t *simple_join(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    if (a == jl_bottom_type || b == (jl_value_t*)jl_any_type || obviously_egal(a, b))
        return b;
    if (b == jl_bottom_type || a == (jl_value_t*)jl_any_type)
        return a;
    if (!(jl_is_type(a) || jl_is_typevar(a)) || !(jl_is_type(b) || jl_is_typevar(b)))
        return (jl_value_t*)jl_any_type;
    // a kind absorbs a `TypeEgal{T}` with that tag (its sole member is `T`
    // itself) and `Type{Union{}}` (`== TypeofBottom`); it does not absorb other
    // `Type{T}`s, whose members straddle several kinds (#33136)
    if (jl_is_kind(a) && jl_is_typeegal(b) && jl_typeof(jl_typeegal_T(b)) == a)
        return a;
    if (jl_is_kind(b) && jl_is_typeegal(a) && jl_typeof(jl_typeegal_T(a)) == b)
        return b;
    if (a == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(b) && jl_typeeq_T(b) == jl_bottom_type)
        return a;
    if (b == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(a) && jl_typeeq_T(a) == jl_bottom_type)
        return b;
    if (jl_is_typevar(a) && obviously_egal(b, ((jl_tvar_t*)a)->lb))
        return a;
    if (jl_is_typevar(b) && obviously_egal(a, ((jl_tvar_t*)b)->lb))
        return b;
    return simple_union(a, b);
}

// Compute a greatest lower bound of `a` and `b`
// For the subtype path, we need to over-estimate this by returning `b` in many cases.
// But for `merge_env`, we'd better under-estimate and return a `Union{}`
static jl_value_t *simple_meet(jl_value_t *a, jl_value_t *b, int overesi) JL_CANSAFEPOINT
{
    if (a == (jl_value_t*)jl_any_type || b == jl_bottom_type || obviously_egal(a,b))
        return b;
    if (b == (jl_value_t*)jl_any_type || a == jl_bottom_type)
        return a;
    if (!jl_is_type(b) && !jl_is_typevar(b) && jl_is_intersecttype(a) &&
        obviously_egal(((jl_intersecttype_t*)a)->b, b))
        return a; // the value `b` is already in the meet
    if (overesi == 1 && (jl_is_intersecttype(a) || jl_is_intersecttype(b)))
        // one operand is already an internal `Intersect` meet node.
        // Represent the combined meet exactly by nesting.
        return jl_new_struct(jl_intersect_type, a, b);
    if (!(jl_is_type(a) || jl_is_typevar(a)) || !(jl_is_type(b) || jl_is_typevar(b)))
        // One is a value, like a length. If the other one has a variable, this could allow the value.
        return overesi == 1 ? jl_new_struct(jl_intersect_type, a, b) : jl_bottom_type;
    // as in `simple_join`: a kind contains a `TypeEgal{T}` with that tag and
    // `Type{Union{}}` (`== TypeofBottom`), but not other `Type{T}`s (#33136)
    if (jl_is_kind(a) && jl_is_typeegal(b) && jl_typeof(jl_typeegal_T(b)) == a)
        return b;
    if (jl_is_kind(b) && jl_is_typeegal(a) && jl_typeof(jl_typeegal_T(a)) == b)
        return a;
    if (a == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(b) && jl_typeeq_T(b) == jl_bottom_type)
        return b;
    if (b == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(a) && jl_typeeq_T(a) == jl_bottom_type)
        return a;
    if (jl_is_typevar(a) && obviously_egal(b, ((jl_tvar_t*)a)->ub))
        return a;
    if (jl_is_typevar(b) && obviously_egal(a, ((jl_tvar_t*)b)->ub))
        return b;
    return simple_intersect(a, b, overesi);
}

// Over-approximate an internal `Intersect` meet node (see #61917) by a real
// type, so it cannot escape subtyping into a result type or static parameter.
// An `Intersect` only ever occurs as the top layer of a varbinding's `ub`
// (possibly as a spine of nested `Intersect`s, but never under another type
// constructor), so it suffices to peel that spine here. `Intersect{a, b}`
// denotes `a ∩ b`, which `simple_meet` with `overesi==2` over-approximates by a
// real supertype. `typeintersect` may over-approximate, so this is sound.
static jl_value_t *widen_intersect(jl_value_t *t) JL_CANSAFEPOINT
{
    if (t == NULL || !jl_is_intersecttype(t))
        return t;
    jl_value_t *a = NULL, *b = NULL, *res = NULL;
    JL_GC_PUSH2(&a, &b);
    a = widen_intersect(((jl_intersecttype_t*)t)->a);
    b = widen_intersect(((jl_intersecttype_t*)t)->b);
    res = simple_meet(a, b, 2);
    JL_GC_POP();
    return res;
}

// main subtyping algorithm

static int subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT;
static int subtype_all_members(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT;
static int merge_env(jl_stenv_t *e, jl_savedenv_t *me, jl_savedenv_t *se, int count) JL_CANSAFEPOINT;

static int local_forall_exists_subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param, int limit_slow) JL_CANSAFEPOINT;
static int forall_exists_subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT;

static int is_leaf_typevar(jl_tvar_t *v) JL_NOTSAFEPOINT;

// Check whether env (variable bounds & diagonality) changed compared to saved env.
static int vb_body_occurs_inv(jl_varbinding_t *vb) JL_NOTSAFEPOINT;

static int env_unchanged(jl_stenv_t *e, jl_savedenv_t *se) JL_NOTSAFEPOINT
{
    int nroots = 0;
    jl_value_t **roots = saved_env_roots(se, &nroots);
    jl_varbinding_t *v = e->vars;
    int i = 0, j = 2;
    while (v != NULL) {
        assert(i < nroots);
        if (v->concrete != se->buf[j+7])
            return 0; // check if a variable became concrete
        if (v->existential) {
            // the lower bound can be the same type as before, but another object (see `lb_spell`)
            if (!jl_egal(v->lb, roots[i]) || !jl_egal(v->ub, roots[i + 1]))
                return 0; // check if bounds changed
            int8_t saved_cov = se->buf[j];     // saved occurs_cov
            int8_t saved_diag = se->buf[j+1];  // saved cov_diag
            int8_t saved_max = saved_cov > saved_diag ? saved_cov : saved_diag;
            if (is_leaf_typevar(v->var) && cov_count(v) > 1 && saved_max <= 1 && !vb_body_occurs_inv(v))
                return 0; // check if a variable became diagonal from non-diagonal
            if (v->lb_required != se->buf[j+4])
                return 0; // check if envout constrainedness changed
        }
        i += 3; // lb, ub, innervars
        j += JL_SAVEDENV_BYTES_PER_VAR;
        v = v->prev;
    }
    return 1;
}

static int push_consistency_scope(jl_stenv_t *e, int8_t *saved) JL_NOTSAFEPOINT;
static void pop_consistency_scope(jl_stenv_t *e, const int8_t *saved, int nsaved) JL_NOTSAFEPOINT;

// Whether `a` and `b` are the same if vars from equal `where`s count as the same one. When a check
// leads back to itself, it can open a `where` again, which gets a new var, and the bounds can have
// new copies of a `where`. `binders` has the pairs of vars of the `where`s around `a` and `b`; the
// other ones have to be in the env.
static int same_except_reopened_vars(jl_value_t *a, jl_value_t *b, jl_typeenv_t *binders,
                                     jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (a == b)
        return 1;
    // A `Vararg` without a length has NULL there
    if (a == NULL || b == NULL || jl_typeof(a) != jl_typeof(b))
        return 0;
    if (jl_is_typevar(a)) {
        for (; binders != NULL; binders = binders->prev) {
            if (binders->var == (jl_tvar_t*)a || binders->val == b)
                return binders->var == (jl_tvar_t*)a && binders->val == b;
        }
        jl_varbinding_t *va = lookup(e, (jl_tvar_t*)a), *vb = lookup(e, (jl_tvar_t*)b);
        if (va == NULL || vb == NULL || va == vb)
            return va == vb && va != NULL;
        return same_except_reopened_vars((jl_value_t*)va->ua, (jl_value_t*)vb->ua, NULL, e);
    }
    if (jl_is_unionall(a)) {
        jl_tvar_t *va = ((jl_unionall_t*)a)->var, *vb = ((jl_unionall_t*)b)->var;
        jl_typeenv_t inner = { va, (jl_value_t*)vb, binders };
        return same_except_reopened_vars(va->lb, vb->lb, binders, e) &&
            same_except_reopened_vars(va->ub, vb->ub, binders, e) &&
            same_except_reopened_vars(((jl_unionall_t*)a)->body, ((jl_unionall_t*)b)->body, &inner, e);
    }
    if (jl_is_uniontype(a))
        return same_except_reopened_vars(((jl_uniontype_t*)a)->a, ((jl_uniontype_t*)b)->a, binders, e) &&
            same_except_reopened_vars(((jl_uniontype_t*)a)->b, ((jl_uniontype_t*)b)->b, binders, e);
    if (jl_is_vararg(a))
        return same_except_reopened_vars(((jl_vararg_t*)a)->T, ((jl_vararg_t*)b)->T, binders, e) &&
            same_except_reopened_vars(((jl_vararg_t*)a)->N, ((jl_vararg_t*)b)->N, binders, e);
    if (jl_is_some_Type(a))
        return same_except_reopened_vars(jl_some_Type_T(a), jl_some_Type_T(b), binders, e);
    if (!jl_is_datatype(a) || !((jl_datatype_t*)a)->hasfreetypevars || !((jl_datatype_t*)b)->hasfreetypevars ||
        ((jl_datatype_t*)a)->name != ((jl_datatype_t*)b)->name || jl_nparams(a) != jl_nparams(b))
        return obviously_egal(a, b);
    for (size_t i = 0; i < jl_nparams(a); i++) {
        if (!same_except_reopened_vars(jl_tparam(a, i), jl_tparam(b, i), binders, e))
            return 0;
    }
    return 1;
}

static int same_check(jl_ccheck_t *c, jl_value_t *x, jl_value_t *y, int kind, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    return c->kind == kind && same_except_reopened_vars(c->x, x, NULL, e) &&
        same_except_reopened_vars(c->y, y, NULL, e);
}

// `last` is the same as the check that starts now, except for reopened vars. That isn't enough to
// go on forever: if a check since then only has vars that stay the same, it's identical in the next
// round, and ends the loop there, e.g. in `intersect_var`. So were all checks since then the same
// as in the round before `last`, too? Then the next one is most likely the same again. If not, the
// result is only too large.
static int is_repeated_round(jl_ccheck_t *last, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    jl_ccheck_t *before = last->prev;
    for (jl_ccheck_t *c = e->cchecks; before != NULL; c = c->prev, before = before->prev) {
        if (!same_check(before, c->x, c->y, c->kind, e))
            return 0;
        if (c == last)
            return 1;
    }
    return 0;
}

// Vars can be bounds of each other, so a check can lead back to itself, and go on forever. So give
// up the whole intersection, even if a bound has changed since then and this could end. The result
// can be too large then, but it never misses a type.
static int give_up_if_unfinished(jl_value_t *x, jl_value_t *y, int kind, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    for (jl_ccheck_t *c = e->cchecks; c != NULL; c = c->prev) {
        if (same_check(c, x, y, kind, e) &&
            ((obviously_egal(c->x, x) && obviously_egal(c->y, y)) || is_repeated_round(c, e))) {
            e->gave_up = 1;
            return 1;
        }
    }
    return 0;
}

// Check `x <: y` with `local_forall_exists_subtype` if `local`, otherwise with
// `forall_exists_subtype`. In an intersection, give up if the same check is still unfinished.
static int subtype_unless_unfinished(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param, int local) JL_CANSAFEPOINT
{
    // `<:` alone can't give up, since neither yes nor no is always safe
    if (!e->intersection)
        return local ? local_forall_exists_subtype(x, y, e, param, 1) : forall_exists_subtype(x, y, e, param);
    // After giving up, all answers are yes, to get to the end soon
    if (e->gave_up || give_up_if_unfinished(x, y, local, e))
        return 1;
    jl_ccheck_t check = { x, y, local, e->cchecks };
    e->cchecks = &check;
    int sub = local ? local_forall_exists_subtype(x, y, e, param, 1) : forall_exists_subtype(x, y, e, param);
    e->cchecks = check.prev;
    return sub;
}

// subtype for variable bounds consistency check. needs its own forall/exists environment.
static int subtype_ccheck(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (jl_is_long(x) && jl_is_long(y))
        return jl_unbox_long(x) == jl_unbox_long(y) + e->Loffset;
    if (x == y)
        return 1;
    if (x == jl_bottom_type && jl_is_type(y))
        return 1;
    if (y == (jl_value_t*)jl_any_type && jl_is_type(x))
        return 1;
    if (jl_is_uniontype(x) && jl_egal(x, y))
        return 1;
    if (x == (jl_value_t*)jl_any_type && jl_is_datatype(y))
        return 0;
    if (obviously_in_union(y, x))
        return 1;
    // Consistency check for a typevar bound: covariant occurrences inside this
    // call should not accumulate into the surrounding scope's diagonality
    // counter. Save & reset the counters, then fold the local max into
    // cov_diag on exit.
    int8_t *saved_cov = (int8_t*)alloca(current_env_length(e));
    int nsaved_cov = push_consistency_scope(e, saved_cov);
    // A check on a closed x-term checks an actual value of the query, so bounds
    // recorded inside keep the current certainty channel. A typevar-containing x
    // checks a typevar bound proxy, whose bindings need not exist for every call,
    // unless it is a part of a known object, such as the bound of `S` in `Matrix{<:Real}`.
    // NOTE: tuple-prefix `lb_required` marking stays active here on purpose — a var
    // reached only through another var's declared tuple bound (e.g. `E` via
    // `S <: Tuple{Vararg{E}}`) is pinned by every member exactly when the
    // x-term supplies a fixed prefix element (see `mark_required_tuple_element`).
    int saved_channel = e->bound_channel;
    int saved_spell = e->spell_channel;
    int saved_depth = e->check_invdepth;
    e->check_invdepth = e->invdepth;
    if (jl_has_free_typevars(x)) {
        if (e->bound_channel > BOUND_PROXY && !e->value_descent)
            e->bound_channel = BOUND_PROXY;
        if (e->spell_channel > BOUND_PROXY)
            e->spell_channel = BOUND_PROXY;
    }
    int sub = subtype_unless_unfinished(x, y, e, PARAM_COVARIANT, 1);
    e->bound_channel = saved_channel;
    e->spell_channel = saved_spell;
    e->check_invdepth = saved_depth;
    pop_consistency_scope(e, saved_cov, nsaved_cov);
    return sub;
}

static int subtype_left_var(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    if (jl_is_long(x) && jl_is_long(y))
        return jl_unbox_long(x) == jl_unbox_long(y) + e->Loffset;
    if (x == y && !(jl_is_unionall(y)))
        return 1;
    if (x == jl_bottom_type && jl_is_type(y))
        return 1;
    if (y == (jl_value_t*)jl_any_type && jl_is_type(x))
        return 1;
    if (jl_is_uniontype(x) && jl_egal(x, y))
        return 1;
    if (x == (jl_value_t*)jl_any_type && jl_is_datatype(y))
        return 0;
    return subtype(x, y, e, param);
}

// use the current context to record where a variable occurred, for the purpose
// of determining whether the variable is concrete.
static int has_existential_typevar(jl_value_t *x, jl_stenv_t *e) JL_NOTSAFEPOINT;

static void record_var_pin(jl_varbinding_t *vb, jl_value_t *a, jl_stenv_t *e, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    if (e->envsz > 0 && param == PARAM_INVARIANT && e->invdepth > vb->depth0 && !vb->pinned &&
        (!jl_has_free_typevars(a) || !has_existential_typevar(a, e)))
        vb->pinned = 1;
}

// Record how certain the lower bound `a` is that the current context gives `vb`. If occurrences
// pin `vb`, the others don't matter, unless some calls skip all that do (BOUND_SKIP). Of those
// that pin it, one in the type of an argument supplies the object (`spell_channel` is
// BOUND_EGAL), if there is any, and else the first `Type{A}` (BOUND_EQ), see `spell_authority`.
static void record_lb_certainty(jl_varbinding_t *vb, jl_value_t *a, jl_stenv_t *e, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    int was_pinned = vb->pinned;
    record_var_pin(vb, a, e, param);
    if (a == jl_bottom_type)
        return;
    int8_t certainty = e->bound_channel;
    if (!vb->pinned || vb->inv_certainty <= BOUND_SKIP || vb->lb_certainty == BOUND_NONE) {
        if (vb->lb_certainty < certainty)
            vb->lb_certainty = certainty;
    }
    else if (param == PARAM_INVARIANT && e->invdepth > vb->depth0) {
        if (!was_pinned) {
            vb->lb_certainty = certainty;
        }
        else if (a == vb->lb && !jl_param_has_spellings(a)) {
            // All argument types have this object, so one certain occurrence is enough, unless
            // an earlier `Type{A}` supplies the object.
            if (vb->lb_certainty < certainty &&
                (e->spell_channel == BOUND_EGAL || vb->lb_certainty <= BOUND_PROXY))
                vb->lb_certainty = certainty;
        }
        else if (e->spell_channel != BOUND_EQ || vb->lb_spell < BOUND_EGAL + BOUND_EQ) {
            // Any of the occurrences may supply the object, so the least certain one counts.
            // Only a later `Type{A}` does not.
            if (vb->lb_certainty > certainty)
                vb->lb_certainty = certainty;
        }
    }
}

static void record_var_occurrence(jl_varbinding_t *vb, jl_stenv_t *e, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    if (vb != NULL) {
        // saturate counters at 2; we don't need values bigger than that
        if (vb->occurs < 2)
            vb->occurs++;
        if (!e->maybe_empty)
            vb->occurs_always = 1;
        if (param == PARAM_INVARIANT && e->invdepth > vb->depth0) {
            if (vb->occurs_inv < 2)
                vb->occurs_inv++;
            if (vb->inv_certainty < e->bound_channel)
                vb->inv_certainty = e->bound_channel;
        }
        else if (param != PARAM_NONE) {
            // an invariant position no deeper than the var's binder is
            // covariant for the var (`Ref{Tuple{T,T} where T}`)
            if (vb->occurs_cov < 2)
                vb->occurs_cov++;
        }
        // Always set `max_offset` to `-1` during the 1st round intersection.
        // Would be recovered in `intersect_varargs`/`subtype_tuple_varargs` if needed.
        if (!vb->intersected)
            vb->max_offset = -1;
    }
}

// Scope the diagonal-rule's covariance counter to the surrounding
// covariant-position context, so that occurrences inside a consistency check
// (`subtype_ccheck` / `subtype_in_env` / `intersect_aside`) of a typevar's bound do not
// contaminate the outer covariance count. Covariant positions in covariant
// position tuples within the same scope still accumulate as before.
//
// `push_consistency_scope` saves the current `occurs_cov` of every live var
// into `saved` and resets it to 0; `pop_consistency_scope` folds the in-scope
// value into `cov_diag` (via max) and restores `occurs_cov` from `saved`.
// The diagonal-rule test then becomes `max(occurs_cov, cov_diag) > 1`: a
// variable is diagonal iff it occurred >= 2 times in some single scope (the
// outer scope or any consistency check), rather than summed across all
// consistency checks.
static int push_consistency_scope(jl_stenv_t *e, int8_t *saved) JL_NOTSAFEPOINT
{
    jl_varbinding_t *v = e->vars;
    int i = 0;
    while (v != NULL) {
        saved[i++] = v->occurs_cov;
        v->occurs_cov = 0;
        v = v->prev;
    }
    return i;
}

static void pop_consistency_scope(jl_stenv_t *e, const int8_t *saved, int nsaved) JL_NOTSAFEPOINT
{
    jl_varbinding_t *v = e->vars;
    int i = 0;
    while (v != NULL && i < nsaved) {
        if (v->occurs_cov > v->cov_diag)
            v->cov_diag = v->occurs_cov;
        v->occurs_cov = saved[i++];
        v = v->prev;
    }
}

// When expanding a universal variable's declared upper/lower bound during
// `var_lt` / `var_gt`, occurrences of forall-side vars contributed by the
// expanded bound must not combine with occurrences in the enclosing tuple
// body. We push a separate evidence frame for forall vars only: their counts
// are reset before the recursive subtype call and folded into `cov_diag`
// afterward, while exists-side vars continue accumulating in the current
// scope (their occurrences in the call's right-hand structure are still part
// of the surrounding pattern).
static int push_forall_bound_scope(jl_stenv_t *e, int8_t *saved) JL_NOTSAFEPOINT
{
    jl_varbinding_t *v = e->vars;
    int i = 0;
    while (v != NULL) {
        saved[i++] = v->occurs_cov;
        if (!v->existential)
            v->occurs_cov = 0;
        v = v->prev;
    }
    return i;
}

static void pop_forall_bound_scope(jl_stenv_t *e, const int8_t *saved, int nsaved) JL_NOTSAFEPOINT
{
    jl_varbinding_t *v = e->vars;
    int i = 0;
    while (v != NULL && i < nsaved) {
        if (!v->existential) {
            if (v->occurs_cov > v->cov_diag)
                v->cov_diag = v->occurs_cov;
            v->occurs_cov = saved[i];
        }
        i++;
        v = v->prev;
    }
}

static void get_occurs_cov(jl_stenv_t *e, int8_t *buf) JL_NOTSAFEPOINT
{
    int i = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev)
        buf[i++] = v->occurs_cov;
}

static void set_occurs_cov(jl_stenv_t *e, const int8_t *buf) JL_NOTSAFEPOINT
{
    int i = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev)
        v->occurs_cov = buf[i++];
}

static void max_occurs_cov(jl_stenv_t *e, int8_t *buf) JL_NOTSAFEPOINT
{
    int i = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev, i++) {
        if (v->occurs_cov > buf[i])
            buf[i] = v->occurs_cov;
    }
}

// is var x's quantifier outside y's in nesting order
static int var_outside(jl_stenv_t *e, jl_tvar_t *x, jl_tvar_t *y)
{
    jl_varbinding_t *btemp = e->vars;
    while (btemp != NULL) {
        if (btemp->var == x) return 0;
        if (btemp->var == y) return 1;
        btemp = btemp->prev;
    }
    return 0;
}

static jl_value_t *intersect_aside(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int depth) JL_CANSAFEPOINT;

static int reachable_var(jl_value_t *x, jl_tvar_t *y, jl_stenv_t *e) JL_NOTSAFEPOINT;

static int singleton_typevar_subtype(jl_tvar_t *v, jl_value_t *a) JL_NOTSAFEPOINT
{
    if (a == (jl_value_t*)v || a == (jl_value_t*)jl_any_type)
        return 1;
    if (jl_is_uniontype(a))
        return singleton_typevar_subtype(v, ((jl_uniontype_t*)a)->a) ||
               singleton_typevar_subtype(v, ((jl_uniontype_t*)a)->b);
    return 0;
}

static int subtype_singleton_typevar(jl_value_t *a, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    if (a == (jl_value_t*)v || a == jl_bottom_type)
        return 1;
    if (jl_is_uniontype(a))
        return subtype_singleton_typevar(((jl_uniontype_t*)a)->a, v) &&
               subtype_singleton_typevar(((jl_uniontype_t*)a)->b, v);
    return 0;
}

// Is it known that every instance of `t` contains an instance of `v`, like `Some{v}`?
static int contains_instance_static(jl_tvar_t *v, jl_value_t *t) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)v)
        return 1;
    if (!jl_is_datatype(t))
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)t;
    jl_datatype_t *w = (jl_datatype_t*)jl_unwrap_unionall(dt->name->wrapper);
    size_t nf = w->types ? jl_svec_len(w->types) - dt->name->n_uninitialized : 0;
    for (size_t i = 0; i < jl_nparams(dt); i++) {
        int isfield = jl_is_tuple_type(t);
        for (size_t j = 0; j < nf && !isfield; j++)
            isfield = jl_svecref(w->types, j) == jl_tparam(w, i);
        if (isfield && contains_instance_static(v, jl_tparam(dt, i)))
            return 1;
    }
    return 0;
}

// Prepare to match the upper bound of the left-side var `vb`. Unless that is part of a type
// parameter that all calls covered by the query have in common, each call has a subtype of the bound
// in its place. If this can be `Union{}`, some calls skip the match (see `BOUND_SKIP`).
static void enter_upper_bound(jl_varbinding_t *vb, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (e->envsz == 0 || e->intersection || vb->depth0 > e->open_depth)
        return;
    e->open_depth = e->invdepth;
    // An argument of type `Some{V}` has a field of type `V`, so `V` isn't `Union{}`.
    // For an argument of type `Type{V}` or `Type{Some{V}}`, assuming the same is an exception for
    // precision: it's wrong if the argument is `Union{}` or `Some{Union{}}`. But inference also has
    // such a type for `typeof(x)`, and without the exception, it would find that `eltype(x)` can be
    // `Any` for an `x::AbstractVector{Int}`.
    jl_value_t *t = jl_unwrap_unionall(vb->ua->body);
    if (!contains_instance_static(vb->var, jl_is_some_Type(t) ? jl_some_Type_T(t) : t))
        e->bound_channel = BOUND_SKIP;
}

// check that type var `b` is <: `a`, and update b's upper bound.
static int var_lt(jl_tvar_t *b, jl_value_t *a, jl_stenv_t *e, jl_param_pos_t param, jl_varbinding_t *bb, int innervar) JL_CANSAFEPOINT
{
    if (bb == NULL) {
        if (innervar && e->intersection)
            return 1;
        if (innervar)
            return subtype_left_var(b->ub, a, e, param);
        return singleton_typevar_subtype(b, a);
    }
    record_var_occurrence(bb, e, param);
    assert(!jl_is_long(a) || e->Loffset == 0);
    if (e->Loffset != 0 && !jl_is_typevar(a) &&
        a != jl_bottom_type && a != (jl_value_t *)jl_any_type)
        return 0;
    if (!bb->existential) {  // check ∀b . b<:a
        // Without vars in the bound, this can't lead back here
        int record = e->intersection && jl_has_free_typevars(bb->ub);
        if (record && give_up_if_unfinished((jl_value_t*)b, a, 3, e))
            return 1;
        // The expanded bound `bb->ub` lives in the forall-side context;
        // its covariant typevar occurrences must not combine with the
        // surrounding tuple body's occurrences.
        int8_t *saved_fb = (int8_t*)alloca(current_env_length(e));
        int nsaved_fb = push_forall_bound_scope(e, saved_fb);
        int saved_channel = e->bound_channel;
        int saved_depth = e->open_depth;
        enter_upper_bound(bb, e);
        jl_ccheck_t check = { (jl_value_t*)b, a, 3, e->cchecks };
        if (record)
            e->cchecks = &check;
        int sub = subtype_left_var(bb->ub, a, e, param);
        if (record)
            e->cchecks = check.prev;
        e->bound_channel = saved_channel;
        e->open_depth = saved_depth;
        pop_forall_bound_scope(e, saved_fb, nsaved_fb);
        return sub;
    }
    record_var_pin(bb, a, e, param);
    if (bb->ub == a)
        return 1;
    if (!((bb->lb == jl_bottom_type && !jl_is_type(a) && !jl_is_typevar(a)) || subtype_ccheck(bb->lb, a, e)))
        return 0;
    // for this to work we need to compute issub(left,right) before issub(right,left),
    // since otherwise the issub(a, bb.ub) check in var_gt becomes vacuous.
    if (e->intersection) {
        jl_value_t *ub = intersect_aside(a, bb->ub, e, bb->depth0);
        JL_GC_PUSH1(&ub);
        if (ub != (jl_value_t*)b && !reachable_var(ub, b, e))
            bb->ub = ub;
        JL_GC_POP();
    }
    else {
        // `simple_meet` resolves the greatest-lower-bound of `bb->ub` and `a`
        // precisely when one operand subsumes the other (or they are disjoint);
        // otherwise it now returns an exact `Intersect{bb->ub, a}` meet node
        // rather than over-approximating to one side, which would let `b` escape
        // its declared range (e.g. equating `∃b<:Foo` with an outer `∀a<:Bar`
        // even though `Bar ⊄ Foo`). See #61917.
        bb->ub = simple_meet(bb->ub, a, 1);
    }
    assert(bb->ub != (jl_value_t*)b);
    return 1;
}

// Given `a <: b`, are these two spellings of the same (closed) type?
static int is_respelling(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    return a != jl_bottom_type && jl_is_type(a) && jl_is_type(b) &&
        !jl_has_free_typevars(a) && !jl_has_free_typevars(b) && jl_subtype(b, a);
}

// The authority of the spelling of a lower-bound contribution in the current context (see
// `jl_varbinding_t.lb_spell`). An occurrence that determines the variable has more than one
// that only bounds it, such as `x::T` or `Vector{<:T}`. The former is matched to the same type
// in a by-type query and in every call that it covers, but the latter possibly to a smaller one.
static int spell_authority(jl_stenv_t *e, int determines) JL_NOTSAFEPOINT
{
    return determines ? BOUND_EGAL + e->spell_channel : e->spell_channel;
}

// Set the lower bound of `vb` to `lb`, after a contribution `a` whose spelling has the authority
// `spell`. `lb` is the old bound, `a`, or their join.
static void update_lb(jl_varbinding_t *vb, jl_value_t *lb, jl_value_t *a, int spell) JL_NOTSAFEPOINT
{
    // which of them supplied the object `lb`?
    int from_a = lb != vb->lb;
    int from_old = lb != a;
    if (vb->lb == a) {
        // as for `==` spellings, the first one with the most authority
        from_a = spell > vb->lb_spell;
        from_old = !from_a;
    }
    // a join is only as authoritative as its weaker part (a declared bound is BOUND_NONE)
    if (from_a && !(from_old && vb->lb_spell != BOUND_NONE && vb->lb_spell < spell))
        vb->lb_spell = spell;
    vb->lb = lb;
}

// check that type var `b` is >: `a`, and update b's lower bound.
static int var_gt(jl_tvar_t *b, jl_value_t *a, jl_stenv_t *e, jl_param_pos_t param, jl_varbinding_t *bb, int innervar) JL_CANSAFEPOINT
{
    if (bb == NULL) {
        if (innervar && e->intersection)
            return 1;
        if (innervar)
            return subtype_left_var(a, b->lb, e, param);
        return subtype_singleton_typevar(a, b);
    }
    record_var_occurrence(bb, e, param);
    assert(!jl_is_long(a) || e->Loffset == 0);
    if (e->Loffset != 0 && !jl_is_typevar(a) &&
        a != jl_bottom_type && a != (jl_value_t *)jl_any_type)
        return 0;
    if (!bb->existential) {  // check ∀b . b>:a
        int record = e->intersection && jl_has_free_typevars(bb->lb);
        if (record && give_up_if_unfinished(a, (jl_value_t*)b, 3, e))
            return 1;
        // Symmetric to var_lt: scope forall-side occurrences from the expanded
        // lower bound away from the enclosing tuple body.
        int8_t *saved_fb = (int8_t*)alloca(current_env_length(e));
        int nsaved_fb = push_forall_bound_scope(e, saved_fb);
        jl_ccheck_t check = { a, (jl_value_t*)b, 3, e->cchecks };
        if (record)
            e->cchecks = &check;
        int sub = subtype_left_var(a, bb->lb, e, param);
        if (record)
            e->cchecks = check.prev;
        pop_forall_bound_scope(e, saved_fb, nsaved_fb);
        return sub;
    }
    record_lb_certainty(bb, a, e, param);
    // below the variable's scope or a check of its bounds, `a` is (a part of) a type parameter
    int spell = spell_authority(e, e->invdepth > bb->depth0 && e->invdepth > e->check_invdepth);
    if (bb->lb == a) {
        update_lb(bb, a, a, spell);
        return 1;
    }
    // If `a` is the lower bound in another spelling, it has been compared with the upper bound before.
    // Doing it again can fail, since that bound can now contain an inner variable whose scope has ended.
    if (!(bb->ub == (jl_value_t*)jl_any_type && !jl_is_type(a) && !jl_is_typevar(a)) &&
        !(is_respelling(bb->lb, a) && jl_subtype(bb->lb, a))) {
        int saved = e->ignore_lb_required;
        e->ignore_lb_required = 1;
        int ub_ok = subtype_ccheck(a, bb->ub, e);
        e->ignore_lb_required = saved;
        if (!ub_ok)
            return 0;
    }
    // when the var is pinned (`lb === ub`), `a <= ub` was just checked and a
    // join picking `a` proves `lb <= a`, i.e. `a` respells the same type
    int pinned = (bb->lb == bb->ub && bb->lb != jl_bottom_type);
    jl_value_t *lb;
    if (!jl_is_type(a) && !jl_is_typevar(a) && jl_has_free_typevars(bb->lb)) {
        // `a` is a value, like a length, and a variable in the lower bound could allow it.
        if (param == PARAM_INVARIANT) { // `b` is equal to `a`
            if (!subtype_ccheck(bb->lb, a, e))
                return 0;
            lb = a;
        }
        else {
            // `b` can be `a` or `Any`. No lower bound says that, but an intersection may be too large.
            lb = e->intersection ? bb->lb : (jl_value_t*)jl_any_type;
        }
    }
    else {
        lb = simple_join(bb->lb, a);
    }
    JL_GC_PUSH1(&lb);
    // keep the existing spelling unless `a`'s is more authoritative (see `lb_spell`)
    if (lb == a && spell <= bb->lb_spell && (pinned || is_respelling(bb->lb, a)))
        lb = bb->lb;
    else if (lb == bb->lb && spell > bb->lb_spell && is_respelling(a, lb))
        lb = a;
    if (!e->intersection || !jl_is_typevar(lb) || !reachable_var(lb, b, e)) {
        if (pinned && lb == a)
            bb->ub = lb;
        update_lb(bb, lb, a, spell);
    }
    JL_GC_POP();
    // this bound should not be directly circular
    assert(bb->lb != (jl_value_t*)b);
    return 1;
}

static int subtype_var(jl_tvar_t *b, jl_value_t *a, jl_stenv_t *e, int R, jl_param_pos_t param, jl_varbinding_t *bb, int innervar) JL_CANSAFEPOINT
{
    if (e->intersection) {
        jl_value_t *bub = bb ? bb->ub : innervar ? ((jl_tvar_t*)b)->ub : (jl_value_t*)b;
        jl_value_t *blb = bb ? bb->lb : innervar ? ((jl_tvar_t*)b)->lb : (jl_value_t*)b;
        if (bub == blb && jl_is_typevar(bub) && bub != (jl_value_t*)b) {
            int bubinner = 0;
            jl_varbinding_t *bubb = lookup_binding(e, (jl_tvar_t*)bub, &bubinner);
            int sub = subtype_var((jl_tvar_t *)bub, a, e, R, param, bubb, bubinner);
            return sub;
        }
    }
    if (e->Loffset != 0 && jl_is_long(a)) {
        int old_offset = R ? -e->Loffset : e->Loffset;
        jl_value_t *na = jl_box_long(jl_unbox_long(a) + old_offset);
        JL_GC_PUSH1(&na);
        e->Loffset = 0;
        int sub = R ? var_gt(b, na, e, param, bb, innervar) : var_lt(b, na, e, param, bb, innervar);
        e->Loffset = R ? -old_offset : old_offset;
        JL_GC_POP();
        return sub;
    }
    return R ? var_gt(b, a, e, param, bb, innervar) : var_lt(b, a, e, param, bb, innervar);
}

// check that a type is concrete or quasi-concrete (Type{T}).
// this is used to check concrete typevars:
// issubtype is false if the lower bound of a concrete type var is not concrete.
int is_leaf_bound(jl_value_t *v) JL_NOTSAFEPOINT
{
    if (v == jl_bottom_type)
        return 1;
    if (jl_is_intersecttype(v)) // internal meet node (see #61917), not a concrete leaf
        return 0;
    if (jl_is_some_Type(v))
        return 1;
    if (jl_is_datatype(v)) {
        if (((jl_datatype_t*)v)->name->abstract) {
            return 0;
        }
        return ((jl_datatype_t*)v)->isconcretetype;
    }
    return !jl_is_type(v) && !jl_is_typevar(v);
}

static int is_leaf_typevar(jl_tvar_t *v) JL_NOTSAFEPOINT
{
    return is_leaf_bound(v->lb);
}

typedef struct _typeeq_varctx_t {
    jl_tvar_t *var;
    int pinned; // lb === ub: occurrences behave like that closed bound
    struct _typeeq_varctx_t *prev;
} typeeq_varctx_t;

static typeeq_varctx_t *typeeq_lookup_var(typeeq_varctx_t *env, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    while (env != NULL) {
        if (env->var == v)
            return env;
        env = env->prev;
    }
    return NULL;
}

static int typeeq_vars_bound_in_env(jl_value_t *t, jl_stenv_t *e, typeeq_varctx_t *wenv) JL_NOTSAFEPOINT;
static int typeeq_kind_mask(jl_value_t *t) JL_NOTSAFEPOINT;
static int typeeq_mask_le(int mask, jl_value_t *y) JL_NOTSAFEPOINT;

// The concrete tag containing `t` when `t` pins one object: `typeof(T)` for a
// `TypeEgal{T}` (sole member `T`), for `Type{Union{}}` (`== TypeofBottom`),
// and for a dangling-var dispatch key (see `typeeq_vars_bound_in_env`). Any
// other `Type{T}` has members of several tags and no concrete supertype, so
// there is nothing to widen to (#33136).
static jl_value_t *widen_pinned_Type(jl_value_t *t JL_PROPAGATES_ROOT, jl_stenv_t *e, typeeq_varctx_t *wenv) JL_NOTSAFEPOINT
{
    if (jl_is_typeegal(t))
        return jl_typeof(jl_typeegal_T(t));
    if (jl_is_typeeq(t) && !jl_is_typevar(jl_typeeq_T(t))) {
        jl_value_t *T = jl_typeeq_T(t);
        if (T == jl_bottom_type)
            return (jl_value_t*)jl_typeofbottom_type;
        if (jl_has_free_typevars(T) && !typeeq_vars_bound_in_env(T, e, wenv))
            return jl_typeof(T);
    }
    return NULL;
}

// Widen a `Type{X}` lower bound to a type tag for the diagonal-concreteness
// check. In the universal (subtype) direction this is only valid when the tag
// really contains all of `Type{X}` -- a pinned single object, or a class whose
// whole kind cover is that one tag (`Type{Vector} <: UnionAll`). In the
// existential (intersection) direction the tag instead selects the (nonempty)
// tag-homogeneous slice of the members as the witness for the diagonal
// variable, so the unconditional tag is a valid choice there.
static jl_value_t *widen_Type_if_concrete(jl_value_t *t JL_PROPAGATES_ROOT, jl_stenv_t *e, typeeq_varctx_t *wenv, int existential) JL_NOTSAFEPOINT
{
    jl_value_t *w = widen_pinned_Type(t, e, wenv);
    if (w == NULL && jl_is_typeeq(t) && !jl_is_typevar(jl_typeeq_T(t))) {
        jl_value_t *tag = jl_typeof(jl_typeeq_T(t));
        if (existential || typeeq_mask_le(typeeq_kind_mask(jl_typeeq_T(t)), tag))
            w = tag;
    }
    if (w != NULL)
        return w;
    if (jl_is_uniontype(t)) {
        jl_value_t *a = widen_Type_if_concrete(((jl_uniontype_t*)t)->a, e, wenv, existential);
        jl_value_t *b = widen_Type_if_concrete(((jl_uniontype_t*)t)->b, e, wenv, existential);
        if (a == b)
            return a;
    }
    if (jl_is_unionall(t)) {
        // vars bound by binders we walk past are not dangling
        jl_unionall_t *u = (jl_unionall_t*)t;
        typeeq_varctx_t ctx = { u->var, 0, wenv };
        jl_value_t *body = widen_Type_if_concrete(u->body, e, &ctx, existential);
        if (body != u->body && !jl_has_typevar(body, u->var))
            return body;
    }
    return t;
}

static int try_subtype_in_env_existential(jl_value_t *a, jl_value_t *b, jl_stenv_t *e) JL_CANSAFEPOINT;
static jl_value_t *intersect_aside(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int depth) JL_CANSAFEPOINT;
static int occurs_in_other_bound(jl_varbinding_t *vb) JL_NOTSAFEPOINT;

// Map Type{X} to kind type (DataType, UnionAll, Union, TypeofBottom) over union
// if `X` isn't a variable or a union with one, and the kind satisfies `bb->ub`.
// Otherwise map it to all types in `bb->ub`. If another variable has `bb->var` in
// a bound, do that for a kind, too: `bb->var` can also be `Type{X}`, and that
// bound may only hold for `Type{X}`, not for its kind (`Type{Union{}}` is `==`
// to its kind).
static jl_value_t *widen_Type_to_union(jl_value_t *t, jl_varbinding_t *bb, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (jl_is_some_Type(t) || jl_is_kind(t)) {
        // This runs in the existential (intersection) direction only, where
        // the tag selects the (nonempty) tag-homogeneous slice of `Type{X}`'s
        // members as the witness for the variable, so widening the bound to
        // the tag remains a valid choice under `==`-class semantics (#33136);
        // the result may then under-represent members of other tags, as
        // intersection always could for diagonal variables.
        if (is_typeofbottom_typealias(t) || !occurs_in_other_bound(bb)) {
            if (jl_is_kind(t))
                return t;
            jl_value_t *X = jl_some_Type_T(t);
            // `Union{Int,S}` is the DataType `Int` for `S == Int`
            if (!jl_is_typevar(X) && !(jl_is_uniontype(X) && jl_has_free_typevars(X)) &&
                try_subtype_in_env_existential(jl_typeof(X), bb->ub, e))
                return jl_typeof(X);
        }
        bb->widened_to_kind = 2;
        if (bb->lb != jl_bottom_type && !jl_is_some_Type(bb->lb) && !is_kind_or_anytype(bb->lb))
            return bb->ub; // `bb->lb` may have values that are not types
        jl_value_t *w = intersect_aside(bb->ub, (jl_value_t*)jl_anytype_type, e, bb->depth0);
        return w == jl_bottom_type ? t : w;
    }
    if (jl_is_uniontype(t)) {
        jl_value_t *wa = NULL, *wb = NULL;
        JL_GC_PUSH2(&wa, &wb);
        wa = widen_Type_to_union(((jl_uniontype_t*)t)->a, bb, e);
        wb = widen_Type_to_union(((jl_uniontype_t*)t)->b, bb, e);
        if (wa != ((jl_uniontype_t*)t)->a || wb != ((jl_uniontype_t*)t)->b)
            wa = simple_join(wa, wb);
        else
            wa = t;
        JL_GC_POP();
        return wa;
    }
    if (jl_is_unionall(t)) {
        jl_unionall_t *u = (jl_unionall_t*)t;
        jl_value_t *body = NULL;
        JL_GC_PUSH1(&body);
        body = widen_Type_to_union(u->body, bb, e);
        if (body != u->body && !jl_has_typevar(body, u->var)) {
            JL_GC_POP();
            return body;
        }
        JL_GC_POP();
    }
    return t;
}

static int var_occurs_inside(jl_value_t *v, jl_tvar_t *var, int want_inv) JL_NOTSAFEPOINT;

// wrap a TypeVar env entry as svec(tvar, constrained): preserves TypeVar
// identity while carrying the "constrained by any concrete subtype" bit.
// `tvar` is the uncertain value (something with has_free_typevars)
// `constrained` is 1 if all concrete subtypes of the LHS will pin this var to a definite value.
static jl_value_t *wrap_tvar_env(jl_value_t *tvar, int constrained) JL_CANSAFEPOINT
{
    return (jl_value_t*)jl_svec2(tvar, constrained ? jl_true : jl_false);
}

// See `Core.Compiler.pin_grade`: is `v` pinned to a `typeof`-produced argument
// type (concrete, in particular not `Union{}`) by every call matching `t`?
// True for a required covariant argument slot (directly, under nested
// `Tuple`s, or in all arms of a `Union`), or as the sole upper bound of
// another variable in such a slot. A false return is always conservative.
static int pins_typeof_static(jl_tvar_t *v, jl_value_t *t) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)v)
        return 1;
    while (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        if (ua->var->ub == (jl_value_t*)v && ua->var->lb == jl_bottom_type &&
            pins_typeof_static(ua->var, ua->body))
            // the least solution for `v` is the other variable's value
            return 1;
        if (ua->var == v)
            return 0; // `v` is rebound
        t = ua->body;
    }
    if (jl_is_uniontype(t)) {
        return pins_typeof_static(v, ((jl_uniontype_t*)t)->a) &&
               pins_typeof_static(v, ((jl_uniontype_t*)t)->b);
    }
    if (!jl_is_datatype(t) || jl_is_abstracttype(t))
        return 0;
    jl_datatype_t *dt = (jl_datatype_t*)t;
    if (dt->name == jl_tuple_typename) {
        size_t fc = jl_nparams(dt);
        for (size_t i = 0; i < fc; i++) {
            jl_value_t *p = jl_tparam(dt, i);
            // a `Vararg` tail may match zero arguments
            if (!jl_is_vararg(p) && pins_typeof_static(v, p))
                return 1;
        }
    }
    return 0;
}

// Static check mirroring a conservative subset of
// Core.Compiler.constrains_var: is `var` guaranteed to be pinned by any
// concrete leaftype subtype of `typ`? A false return is always safe; a true
// return must also hold under `constrains_var`. Used where a path-independent
// answer is wanted: the env-copy fast paths in `jl_subtype_env`/`intersect`,
// which have no dynamic varbinding state to draw from, and
// `mark_required_tuple_element`, whose answer must not depend on the
// in-progress dynamic bounds even though `e->vars` is available there.
static int constrains_param_static(jl_tvar_t *var, jl_value_t *typ, int covariant) JL_NOTSAFEPOINT
{
    if (typ == (jl_value_t*)var)
        // a covariant occurrence contributes `typeof` of an argument as a
        // lower bound, which determines the least solution only when the
        // declared lower bound does not also union into it
        return !covariant || var->lb == jl_bottom_type;
    while (jl_is_unionall(typ)) {
        jl_unionall_t *ua = (jl_unionall_t*)typ;
        // occurrences in the inner variable's declared bound pin `var` only
        // when every call pins that variable to a `typeof`-produced argument
        // type, satisfying its bounds without constraining them.
        if (covariant && ua->var->lb == jl_bottom_type &&
            jl_has_typevar(ua->var->ub, var) &&
            pins_typeof_static(ua->var, ua->body) &&
            constrains_param_static(var, ua->var->ub, 1))
            return 1;
        if (ua->var == var) // `var` is rebound
            return 0;
        typ = ua->body;
    }
    if (jl_is_uniontype(typ)) {
        // conservatively, both alternatives must constrain var
        return constrains_param_static(var, ((jl_uniontype_t*)typ)->a, covariant) &&
               constrains_param_static(var, ((jl_uniontype_t*)typ)->b, covariant);
    }
    else if (jl_is_typeeq(typ)) {
        return constrains_param_static(var, jl_typeeq_T(typ), 0);
    }
    else if (jl_is_datatype(typ)) {
        jl_datatype_t *dt = (jl_datatype_t*)typ;
        size_t fc = jl_nparams(dt);
        if (fc > 0) {
            if (dt->name == jl_tuple_typename) {
                for (size_t i = 0; i < fc - 1; i++) {
                    if (constrains_param_static(var, jl_tparam(dt, i), covariant))
                        return 1;
                }
                jl_value_t *lastp = jl_tparam(dt, fc - 1);
                jl_value_t *vararg = jl_unwrap_unionall(lastp);
                if (jl_is_vararg(vararg)) {
                    jl_value_t *vN = jl_unwrap_vararg_num(vararg);
                    if (vN) {
                        if (constrains_param_static(var, vN, covariant))
                            return 1;
                    }
                    else if (constrains_param_static(var, lastp, covariant)) {
                        return 1;
                    }
                }
                else if (constrains_param_static(var, lastp, covariant)) {
                    return 1;
                }
            }
            else {
                for (size_t i = 0; i < fc; i++) {
                    if (constrains_param_static(var, jl_tparam(dt, i), 0))
                        return 1;
                }
            }
        }
    }
    return 0;
}

static void mark_required_tuple_element(jl_stenv_t *e, jl_value_t *rhs) JL_NOTSAFEPOINT
{
    if (e->ignore_lb_required)
        return;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev) {
        if (v->existential && v->lb != jl_bottom_type && !v->lb_required &&
            constrains_param_static(v->var, rhs, 1))
            v->lb_required = 1;
    }
}

typedef int (*tvar_callback)(void*, int8_t, jl_stenv_t *, int);

static int var_occurs_invariant(jl_value_t *v, jl_tvar_t *var) JL_NOTSAFEPOINT
{
    return var_occurs_inside(v, var, 1);
}

// `var_occurs_invariant(u->body, u->var)`, memoized in `u->flags`
static int unionall_body_occurs_inv(jl_unionall_t *u) JL_NOTSAFEPOINT
{
    int r = jl_unionall_flag(u, JL_UNIONALL_OCCURSINV_KNOWN, JL_UNIONALL_OCCURSINV);
    if (r >= 0)
        return r;
    return jl_unionall_set_flag(u, JL_UNIONALL_OCCURSINV_KNOWN, JL_UNIONALL_OCCURSINV,
                                var_occurs_invariant(u->body, u->var));
}

static int vb_body_occurs_inv(jl_varbinding_t *vb) JL_NOTSAFEPOINT
{
    if (vb->body_occurs_inv < 0)
        vb->body_occurs_inv = unionall_body_occurs_inv(vb->ua);
    return vb->body_occurs_inv;
}

static jl_unionall_t *unalias_unionall(jl_unionall_t *u, jl_stenv_t *e) JL_CANSAFEPOINT
{
    jl_varbinding_t *btemp = e->vars;
    // if the var for this unionall (based on identity) already appears somewhere
    // in the environment, rename to get a fresh var.
    JL_GC_PUSH1(&u);
    while (btemp != NULL) {
        int aliased = btemp->var == u->var ||
            // outer var can only refer to inner var if bounds changed (mainly for subtyping path)
            (btemp->lb != btemp->var->lb && jl_has_typevar(btemp->lb, u->var)) ||
            (btemp->ub != btemp->var->ub && jl_has_typevar(btemp->ub, u->var));
        if (!aliased && btemp->innervars != NULL) {
            for (size_t i = 0; i < jl_array_len(btemp->innervars); i++) {
                jl_tvar_t *ivar = (jl_tvar_t*)jl_array_ptr_ref(btemp->innervars, i);
                if (ivar == u->var) {
                    aliased = 1;
                    break;
                }
            }
        }
        if (aliased) {
            u = jl_rename_unionall(u);
            break;
        }
        btemp = btemp->prev;
    }
    JL_GC_POP();
    return u;
}

static int has_existential_typevar(jl_value_t *x, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    jl_typeenv_t *env = NULL;
    jl_varbinding_t *v = e->vars;
    while (v != NULL) {
        if (v->existential) {
            jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            newenv->var = v->var;
            newenv->val = NULL;
            newenv->prev = env;
            env = newenv;
        }
        v = v->prev;
    }
    return env != NULL && jl_has_bound_typevars(x, env);
}

static int has_universal_typevar(jl_value_t *x, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    jl_typeenv_t *env = NULL;
    jl_varbinding_t *v = e->vars;
    while (v != NULL) {
        if (!v->existential) {
            jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            newenv->var = v->var;
            newenv->val = NULL;
            newenv->prev = env;
            env = newenv;
        }
        if (v->innervars != NULL) {
            for (size_t i = 0; i < jl_array_len(v->innervars); i++) {
                jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
                newenv->var = (jl_tvar_t*)jl_array_ptr_ref(v->innervars, i);
                newenv->val = NULL;
                newenv->prev = env;
                env = newenv;
            }
        }
        v = v->prev;
    }
    return env != NULL && jl_has_bound_typevars(x, env);
}

static int has_env_typevar(jl_value_t *x, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    return jl_has_free_typevars(x) &&
        (has_universal_typevar(x, e) || has_existential_typevar(x, e));
}

// Helper for the hoisted union-split of a `∀` variable's upper bound in
// `subtype_unionall` below.
typedef struct {
    jl_tvar_t *var;
    int count;    // covariant occurrences; one in a `Vararg` element counts as two
    int in_inner; // whether one of them is in the body of an inner UnionAll
} var_occurs_covariant_ctx_t;

// Stop at an occurrence of the variable that is not covariant, and count the
// others, where covariant means reachable purely through Tuple parameters,
// Union components, Vararg element types, and UnionAll bodies. An occurrence
// under a non-Tuple datatype parameter, in a Vararg length, or in a bound of an
// inner variable is not covariant.
static int var_occurs_noncovariant_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    var_occurs_covariant_ctx_t *ctx = (var_occurs_covariant_ctx_t*)ctx_;
    if (t == (jl_value_t*)ctx->var) {
        ctx->count += (pos & JL_WALK_VARARG) ? 2 : 1;
        ctx->in_inner |= (pos & JL_WALK_UNIONALL) != 0;
        return (pos & (JL_WALK_INVARIANT | JL_WALK_LB | JL_WALK_UB)) != 0;
    }
    if (jl_is_unionall(t) && ((jl_unionall_t*)t)->var == ctx->var)
        return -1; // shadowed
    // conservative for internal nodes (TypeApp, Intersect)
    if (jl_is_typeapp(t) || jl_is_intersecttype(t))
        return jl_has_typevar(t, ctx->var) ? 1 : -1;
    if (jl_is_known_closed(t))
        return -1;
    return 0;
}

JL_TYPE_WALKER(var_occurs_noncovariant, var_occurs_noncovariant_visit)

// Test whether `t where var` may be split over the arms of a union upper bound
// of `var`: every occurrence of `var` in `t` has to be covariant.
static int var_ub_splits(jl_value_t *t, jl_tvar_t *var) JL_NOTSAFEPOINT
{
    var_occurs_covariant_ctx_t ctx = { var, 0, 0 };
    if (var_occurs_noncovariant(t, 0, NULL, &ctx))
        return 0;
    // Each split multiplies the number of cases to check, and a signature may
    // have many variables with a union bound that occur only once (such as that
    // of a constructor for a struct with many parameters). So don't split those
    // if they are used inside an inner UnionAll: they are not diagonal, and
    // comparing one with a type splits its bound as needed.
    return !ctx.in_inner || ctx.count > 1;
}

// A (closed) type value bound only through equality (`Type{X}`) positions is
// only known up to `==` (#61323); record it as a pinned (lb == ub) typevar
// marker. A BOUND_EQ channel still marks it defined (constrained) for every
// `==`-equal call. Returns NULL for other values: free-typevar values keep the
// legacy plain binding (#61242), egality-certain values stay unwrapped.
static jl_value_t *eq_pinned_envout_marker(jl_unionall_t *u, jl_varbinding_t *vb, jl_value_t *lb,
                                           jl_value_t **new_tvar JL_REQUIRE_ROOTED_SLOT,
                                           int constrained) JL_CANSAFEPOINT
{
    if (jl_is_type(lb) && lb != jl_bottom_type && vb->lb_certainty < BOUND_EGAL &&
        !jl_has_free_typevars(lb)) {
        *new_tvar = (jl_value_t*)jl_new_typevar(u->var->name, lb, lb);
        return wrap_tvar_env(*new_tvar, constrained || (vb->lb_certainty == BOUND_EQ && vb->occurs_always));
    }
    return NULL;
}

// Whether a call leaves no type for `u->var` but the declared lower bound: `Vector{Int} <:
// (Vector{>:T} where T>:Int)` needs `T = Int`. A `t` that isn't a single call can include
// one that leaves more, as `Type{<:Ref{Int}}` includes `Type{Union{}}` for `Type{<:Ref{>:T}}`.
// With `tainted_inner`, `vb->ub` can be too small.
static int only_declared_lb(jl_value_t *t, jl_unionall_t *u, jl_varbinding_t *vb) JL_CANSAFEPOINT
{
    jl_value_t *lb = u->var->lb;
    return lb != jl_bottom_type && !vb->tainted_inner && jl_is_dispatch_tupletype(t) &&
        !jl_has_free_typevars(lb) && !jl_has_free_typevars(vb->ub) && jl_subtype(vb->ub, lb);
}

static jl_value_t *subtype_unionall_envout_value(jl_value_t *t, jl_unionall_t *u, jl_stenv_t *e,
                                                 jl_varbinding_t *vb, jl_value_t *lb,
                                                 jl_value_t **new_tvar JL_REQUIRE_ROOTED_SLOT,
                                                 int constrained) JL_CANSAFEPOINT
{
    // `tainted_inner` says that a bound has had a free typevar of an inner UnionAll.
    // The branches below that check it return `lb`, which can't leak one if it is closed.
    if (!jl_has_free_typevars(lb))
        vb->tainted_inner = 0;
    if (vb->intvalued && lb == (jl_value_t*)jl_any_type)
        return (jl_value_t*)jl_wrap_vararg(NULL, NULL, 0, 0); // special token result that represents N::Int in the envout
    if (!vb->pinned && lb != jl_bottom_type) {
        if (vb->occurs_inv && (vb->tainted_inner || has_env_typevar(lb, e)))
            return wrap_tvar_env(lb, constrained && !has_existential_typevar(lb, e));
        if (is_leaf_bound(lb) && !has_env_typevar(lb, e)) {
            jl_value_t *marker = eq_pinned_envout_marker(u, vb, lb, new_tvar, constrained);
            if (marker)
                return marker;
            return lb;
        }
        if (constrained && !jl_has_free_typevars(t) && !jl_has_free_typevars(lb) &&
            (jl_is_concrete_type(t) ||
             (jl_is_datatype(t) && ((jl_datatype_t*)t)->isdispatchtuple))) {
            // If the LHS is concrete, e.g. Type{Tuple{Ref}} vs Type{Tuple{S}} where {S<:T}, we'd like to still
            // choose the least solution like below, so that our `constrained` logic below is correct.
            // Also accept dispatchtuples, which cover singleton-like LHSes such as
            // `Tuple{typeof(f), Type{X}}` where the Type{} parameter pins to one runtime value.
            // Refuse when `lb` references universally-quantified vars from the
            // current subtype environment: exposing it directly would leak sibling
            // `where`-bound typevars (e.g. `where {S, T>:S}` would expose `S`).
            return lb;
        }
        if (jl_is_typevar(lb)) {
            // The path below would produce `T_new <: T`. This is redundant for bounds purposes,
            // although it could affect diagonality in downstream uses. However, it is problematic
            // to introduce a new tvar for safety here, because intersection can blow up on that
            // pattern.
            return wrap_tvar_env(lb, constrained);
        }
        *new_tvar = (jl_value_t*)jl_new_typevar(u->var->name, jl_bottom_type, lb);
        return wrap_tvar_env(*new_tvar, constrained);
    }
    if (lb == vb->ub || lb != jl_bottom_type) {
        // TODO (lb != jl_bottom_type): for now return the least solution, which is what
        // method parameters expect.
        jl_value_t *marker = eq_pinned_envout_marker(u, vb, lb, new_tvar, constrained);
        if (marker)
            return marker;
        if (vb->tainted_inner || has_env_typevar(lb, e))
            return wrap_tvar_env(lb, constrained && !has_existential_typevar(lb, e));
        return lb;
    }
    // `lb` is `Union{}` and `vb->ub` is not, so these bounds allow several values, and the runtime
    // takes the var as undefined (see `jl_sparam_defined_value`). They can come from an invariant
    // position, too: `Int == Union{Int,T}` holds for every `T<:Int`.
    if (lb == u->var->lb && vb->ub == u->var->ub && !*new_tvar)
        return wrap_tvar_env((jl_value_t*)u->var, 0);
    if (!*new_tvar)
        *new_tvar = (jl_value_t*)jl_new_typevar(u->var->name, vb->lb, vb->ub);
    return wrap_tvar_env(*new_tvar, 0);
}

// Whether binding `v` to compare its UnionAll with `t` may capture a free input typevar,
// which is not in `e->vars` and so is invisible to `unalias_unionall`. It can occur in
// `t`, but also in the bounds of the variables in `e->vars`, so look for it in the inputs.
// Closed inputs have no such occurrences; that is only computed if it matters.
static int may_capture_free_var(jl_value_t *t, jl_tvar_t *v, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (e->vars == NULL && jl_is_known_closed(t))
        return 0;
    if (e->closed_inputs < 0)
        e->closed_inputs = !jl_has_free_typevars(e->inputs[0]) && !jl_has_free_typevars(e->inputs[1]);
    return !e->closed_inputs &&
        (jl_has_typevar(e->inputs[0], v) || jl_has_typevar(e->inputs[1], v));
}

// Replace `var` in the bound `t` by `*val`. If that makes an invalid type, `*val` becomes a new variable.
static jl_value_t *substitute_bound(jl_value_t *t, jl_tvar_t *var, jl_value_t **val JL_REQUIRE_ROOTED_SLOT,
                                    jl_varbinding_t *outermost) JL_CANSAFEPOINT
{
    jl_value_t *res = NULL;
    JL_TRY {
        res = jl_substitute_var(t, var, *val);
    }
    JL_CATCH {
        *val = (jl_value_t*)jl_new_typevar(var->name, *val, *val);
        push_innervar(outermost, *val);
        res = jl_substitute_var(t, var, *val);
    }
    return res;
}

// Remove the members of the union `t` that have `var`. The other ones stay as they are, in the same order. Return NULL if there are none.
static jl_value_t *without_members(jl_value_t *t, jl_tvar_t *var) JL_CANSAFEPOINT
{
    if (!jl_is_uniontype(t))
        return jl_has_typevar(t, var) ? NULL : t;
    jl_value_t *a = without_members(((jl_uniontype_t*)t)->a, var), *b = NULL;
    JL_GC_PUSH2(&a, &b);
    b = without_members(((jl_uniontype_t*)t)->b, var);
    if (a == NULL)
        t = b;
    else if (b == NULL)
        t = a;
    else if (a != ((jl_uniontype_t*)t)->a || b != ((jl_uniontype_t*)t)->b)
        t = jl_new_struct(jl_uniontype_type, a, b);
    JL_GC_POP();
    return t;
}

// Whether `t` is a single concrete type for given values of its variables, like `Int` or `Vector{T}`.
static int is_single_type(jl_value_t *t) JL_NOTSAFEPOINT
{
    return is_leaf_bound(t) ||
        (jl_is_datatype(t) && !((jl_datatype_t*)t)->name->abstract && !jl_is_tuple_type(t));
}

static int subtype_unionall(jl_value_t *t, jl_unionall_t *u, jl_stenv_t *e, int8_t R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    u = unalias_unionall(u, e);
    jl_value_t *new_tvar = NULL;
    jl_varbinding_t vb;
    memset(&vb, 0, sizeof(vb));
    vb.existential = R;
    vb.depth0 = e->invdepth;
    vb.prev = e->vars;
    JL_GC_PUSH5(&u, &vb.lb, &vb.ub, &vb.innervars, &new_tvar);
    // a free input typevar sharing `u->var`'s identity is not in `e->vars`, so
    // `unalias_unionall` cannot see it; closed inputs have no such occurrences
    if (may_capture_free_var(t, u->var, e))
        u = jl_rename_unionall(u);
    vb.var = u->var;
    vb.lb = u->var->lb;
    vb.ub = u->var->ub;
    vb.body_occurs_inv = -1;
    vb.ua = u;
    e->vars = &vb;
    int ans;
    if (R) {
        e->envidx++;
        ans = subtype(t, u->body, e, param);
        e->envidx--;
    }
    else {
        // ∀ path: a variable with a trivial lower bound, a union upper bound,
        // and only covariant occurrences in the body ranges over each arm of
        // its upper bound independently, i.e. the UnionAll distributes over
        // the arms:
        //   (Tuple{T,T} where T<:Union{A,B}) ==
        //       Union{Tuple{T,T} where T<:A, Tuple{T,T} where T<:B}
        // (diagonality, if any, is preserved: each value of the variable is
        // concrete and therefore lies entirely within a single arm).
        // Split the bound here by registering one ordinary left-union decision
        // per Union node, so that the enclosing ∀∃ loop enumerates all arms.
        if (!e->intersection && vb.lb == jl_bottom_type && jl_is_uniontype(vb.ub) &&
            !vb_body_occurs_inv(&vb) && var_ub_splits(u->body, u->var))
            vb.ub = pick_union_element(vb.ub, e, 0);
        ans = subtype(u->body, t, e, param);
    }

    // handle the "diagonal dispatch" rule, which says that a type var occurring more
    // than once, and only in covariant position, is constrained to concrete types. E.g.
    //  ( Tuple{Int, Int}    <: Tuple{T, T} where T) but
    // !( Tuple{Int, String} <: Tuple{T, T} where T)
    // Then check concreteness by checking that the lower bound is not an abstract type.
    int diagonal = cov_count(&vb) > 1 && !vb_body_occurs_inv(&vb);
    // Widen Type{x} to typeof(x) for ordinary argument-slot occurrences and
    // diagonal constraints, but not invariant matches. This is only a local
    // view for checks and envout; keep `vb.lb` structurally precise.
    int widen_lb = !vb.occurs_inv && (diagonal || (vb.occurs_cov == 1 && vb.cov_diag == 0));
    jl_value_t *widened_lb = widen_lb ? widen_Type_if_concrete(vb.lb, e, NULL, e->intersection) : vb.lb;
    if (ans && (vb.concrete || (diagonal && is_leaf_typevar(u->var)))) {
        jl_value_t *concrete_lb = diagonal ? widened_lb : vb.lb;
        if (vb.concrete && !diagonal && !is_leaf_bound(vb.ub)) {
            // a non-diagonal var can only be a subtype of a diagonal var if its
            // upper bound is concrete.
            ans = 0;
        }
        else if (jl_is_typevar(vb.lb)) {
            jl_tvar_t *v = (jl_tvar_t*)vb.lb;
            jl_varbinding_t *vlb = lookup(e, v);
            if (vlb && !e->intersection && !vlb->existential && vb_body_occurs_inv(vlb) && !is_leaf_bound(vlb->ub))
                ans = 0;
            else if (vlb)
                vlb->concrete = 1;
            else if (vb.lb_not_concrete)
                ans = 0;
        }
        else if (!is_leaf_bound(concrete_lb)) {
            ans = 0;
        }
    }
    e->vars = vb.prev;

    if (!ans) {
        JL_GC_POP();
        return 0;
    }

    // An internal `Intersect` meet node (see #61917) is exact for subtyping but
    // must not appear in a result type or static parameter (it is not a real
    // type). It only ever occurs as the top layer of `vb.ub`; over-approximate
    // it now, before `vb.ub` is used to build any result typevar below.
    vb.ub = widen_intersect(vb.ub);

    // If this variable was resolved to something concrete, just use that value for the
    // substitution below.
    if (vb.lb == vb.ub) {
        new_tvar = vb.lb;
    }
    else if (!jl_is_typevar_bound(vb.ub)) {
        // A value that isn't a type can't be a bound of a result typevar, either.
        vb.ub = (jl_value_t*)jl_any_type;
    }

    // It is possible for bounds of outer existential vars to refer to universally qualified
    // inner vars. In this case, we should treat this variable as universally qualified over
    // the bounds at this point in future subtype queries. However, we need to do some work
    // to keep track that this situation happened to distinguish it from the case where
    // we have a free typevar in the input.
    jl_varbinding_t *outermost = NULL;
    for (jl_varbinding_t *btemp = vb.prev; btemp; btemp = btemp->prev)
        outermost = btemp;
    for (jl_varbinding_t *btemp = vb.prev; btemp; btemp = btemp->prev) {
        if (!btemp->existential)
            continue;

        // TODO: This takes significant time
        int ub_has_var = jl_has_typevar(btemp->ub, vb.var);
        int lb_has_var = jl_has_typevar(btemp->lb, vb.var);

        jl_tvar_t *old_tvar = vb.var;
        // Rooted by `u` in `vb`'s frame
        JL_GC_PROMISE_ROOTED(old_tvar);
        if (ub_has_var || lb_has_var) {
            if (btemp->depth0 != vb.depth0) {
                // If we've passed through an invariant constructor, the bounds of the outer var can never
                // be satisfied. Consider (ignoring normalization) Ref{T where T} <: Ref{S} where S. This ends
                // up as T<:S<:T. Since `T` is universally qualified over its bounds, this would require `S` to
                // take the full range. However, the `∃` qualifier needs a single value, so unless `T` is similarly
                // constrained, this is unsatisfiable.
                if (vb.lb != vb.ub) {
                    // But a single value can be right for all `T`, like `Ref{T} where T` for `S>:Ref{T}`. An intersection must not
                    // miss that, so leave out this bound when it's repeated with wider bounds.
                    if (!e->all_members) {
                        e->other_choices |= e->intersection;
                        JL_GC_POP();
                        return 0;
                    }
                    if (lb_has_var) {
                        btemp->lb = without_members(btemp->lb, old_tvar);
                        if (btemp->lb == NULL)
                            btemp->lb = jl_bottom_type;
                    }
                    if (ub_has_var)
                        btemp->ub = (jl_value_t*)jl_any_type;
                    continue;
                }
            }
            btemp->tainted_inner = 1;

            // We need to rename the typevar to prevent confusion. Ordinarily typevar identity conflicts
            // are taken care of by jl_rename_unionall, but of course if the tvar is not in the environment
            // anymore, that code path does not know that it needs to do any renaming.
            if (!new_tvar) {
                new_tvar = (jl_value_t*)jl_new_typevar(vb.var->name, vb.lb, vb.ub);
                if (outermost != NULL)
                    push_innervar(outermost, new_tvar);
            }
            if (ub_has_var)
                btemp->ub = substitute_bound(btemp->ub, old_tvar, &new_tvar, outermost);
            if (lb_has_var) {
                btemp->lb = substitute_bound(btemp->lb, old_tvar, &new_tvar, outermost);
                // If `btemp` turns out to be diagonal, its lower bound has to be concrete.
                // `lookup` won't find this variable then, so apply the rule for
                // `vb.concrete` (see above) now, and remember the result.
                btemp->lb_not_concrete = !R && btemp->lb == new_tvar &&
                    !(diagonal && is_leaf_typevar(u->var)) && !is_single_type(vb.ub);
            }
        }

        if (new_tvar && btemp->innervars != NULL) {
            jl_array_t *innervars = btemp->innervars;
            JL_GC_PUSH1(&innervars);
            for (size_t i = 0; i < jl_array_nrows(innervars); i++) {
                jl_tvar_t *ivar = (jl_tvar_t*)jl_array_ptr_ref(innervars, i);
                jl_value_t *lb = NULL;
                jl_value_t *ub = NULL;
                JL_GC_PUSH2(&lb, &ub);
                if (jl_has_typevar(ivar->lb, old_tvar)) {
                    lb = ivar->lb;
                    lb = substitute_bound(lb, old_tvar, &new_tvar, outermost);
                    jl_gc_write((jl_value_t*)ivar, ivar->lb, jl_value_t, lb);
                }
                if (jl_has_typevar(ivar->ub, old_tvar)) {
                    ub = ivar->ub;
                    ub = substitute_bound(ub, old_tvar, &new_tvar, outermost);
                    jl_gc_write((jl_value_t*)ivar, ivar->ub, jl_value_t, ub);
                }
                JL_GC_POP();
            }
            JL_GC_POP();
        }
    }

    // fill variable values into `envout` up to `envsz`
    if (R && ans && e->envidx < e->envsz) {
        jl_value_t *lb = widened_lb;
        JL_GC_PUSH1(&lb);
        if (jl_has_free_typevars(lb) && !e->intersection && (jl_is_concrete_type(t) ||
             (jl_is_datatype(t) && ((jl_datatype_t*)t)->isdispatchtuple))) {
            // The declared lower bound can have other parameters. Replace those that can only be one type.
            // Leave out other values: `NTuple{N,Int}` can be too large to be created.
            for (jl_varbinding_t *v = vb.prev; v != NULL; v = v->prev) {
                if (!jl_has_typevar(lb, v->var) || !jl_is_type(v->lb) || !jl_is_type(v->ub) ||
                    jl_has_free_typevars(v->lb) || jl_has_free_typevars(v->ub) || !jl_types_equal(v->lb, v->ub))
                    continue;
                jl_value_t *lb1 = jl_substitute_var_nothrow(lb, v->var, v->lb, 1);
                if (lb1 == NULL)
                    break; // not a valid type, for example `Complex{String}`
                lb = lb1;
            }
            // With `A = Union{}`, `Union{A,Type{Int}}` is just the type of an argument, to be widened as above.
            if (widen_lb)
                lb = widen_Type_if_concrete(lb, e, NULL, 0);
        }
        if (vb.pinned && has_existential_typevar(vb.lb, e) && !has_env_typevar(vb.ub, e))
            lb = vb.ub;
        // A var bound only through another variable's declared bounds (BOUND_PROXY)
        // need not be pinned by every call: matching `Type{<:Tuple{Vararg{E}}}`
        // against `Type{S} where S<:NInt` reaches `E` through `S`'s bound, but the
        // `S = Tuple{}` member leaves `E` unbound. So its retained covariant
        // occurrence count must not mark it defined. A fixed prefix on the left,
        // however, is present in every concrete member even when the tuple tail
        // length is free, so a statically constraining right-side element at that
        // position records `lb_required` while matching that tuple element.
        // An invariant occurrence that some calls skip (BOUND_SKIP) doesn't pin the var either.
        // An element of a Vararg isn't in every member, either, if the length isn't known.
        int inv_skipped = vb.inv_certainty == BOUND_SKIP;
        int eff_constrained = vb.occurs_always && (vb.inv_certainty > BOUND_SKIP ||
            (cov_count(&vb) && u->var->lb == jl_bottom_type &&
             (vb.lb_certainty > BOUND_PROXY || vb.lb_required)));
        jl_value_t *val;
        if (!eff_constrained && only_declared_lb(t, u, &vb)) {
            val = u->var->lb;
        }
        else { // if `eff_constrained`, this returns the type as spelled in `t`
            val = subtype_unionall_envout_value(t, u, e, &vb, lb, &new_tvar, eff_constrained);
            // Such a call may bind the var to a smaller type at another occurrence. Without one, only a
            // value that isn't marked as uncertain is wrong.
            if (inv_skipped && (cov_count(&vb) || !jl_is_svec(val)))
                val = wrap_tvar_env((jl_value_t*)u->var, eff_constrained);
        }
        JL_GC_POP();
        jl_value_t *oldval = e->envout[e->envidx];
        // if we try to assign different variable values (due to checking
        // multiple union members), consider the value unknown. Use AND
        // semantics on the `constrained` flag across iterations: the var is
        // constrained only if every iteration (i.e., every LHS union branch)
        // pinned it.
        if (oldval && !jl_egal(oldval, val)) {
            // Distinct spellings may still pin the same value: a plain value in
            // one branch, a pinned uncertainty marker (with its own fresh
            // typevar) in another. When both branches pin egal values, keep
            // the weaker (`==`-pinned marker) spelling rather than degrading
            // the variable to unbound.
            jl_value_t *oldrep = jl_sparam_defined_value(oldval);
            jl_value_t *newrep = jl_sparam_defined_value(val);
            if (oldrep != NULL && newrep != NULL && jl_egal(oldrep, newrep)) {
                if (!jl_is_svec(oldval))
                    e->envout[e->envidx] = val;
                // else keep oldval, which is already the marker spelling
            }
            else {
                int old_iter_constrained;
                if (jl_is_svec(oldval) && jl_svec_len((jl_svec_t*)oldval) == 2)
                    old_iter_constrained = jl_svecref(oldval, 1) == jl_true;
                else
                    old_iter_constrained = 1; // oldval is a concrete value: iter pinned var
                int new_iter_constrained;
                if (jl_is_svec(val) && jl_svec_len((jl_svec_t*)val) == 2)
                    new_iter_constrained = jl_svecref(val, 1) == jl_true;
                else
                    new_iter_constrained = 1;
                e->envout[e->envidx] = wrap_tvar_env((jl_value_t*)u->var,
                                                     old_iter_constrained && new_iter_constrained);
            }
        }
        else
            e->envout[e->envidx] = val;
        // TODO: substitute the value (if any) of this variable into previous envout entries
    }

    JL_GC_POP();
    return ans;
}

// check n <: (length of vararg type v)
static int check_vararg_length(jl_value_t *v, ssize_t n, jl_stenv_t *e) JL_CANSAFEPOINT
{
    jl_value_t *N = jl_unwrap_vararg_num(v);
    // only do the check if N is free in the tuple type's last parameter
    if (N) {
        jl_value_t *nn = jl_box_long(n);
        JL_GC_PUSH1(&nn);
        e->invdepth++;
        int ans = subtype(nn, N, e, PARAM_INVARIANT) && subtype(N, nn, e, PARAM_NONE);
        e->invdepth--;
        JL_GC_POP();
        if (!ans)
            return 0;
    }
    return 1;
}

static int forall_exists_equal(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT;

static int subtype_tuple_varargs(
    jl_vararg_t *vtx, jl_vararg_t *vty,
    jl_value_t *lastx, jl_value_t *lasty,
    size_t vx, size_t vy, size_t x_reps,
    jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    jl_value_t *xp0 = jl_unwrap_vararg(vtx); jl_value_t *xp1 = jl_unwrap_vararg_num(vtx);
    jl_value_t *yp0 = jl_unwrap_vararg(vty); jl_value_t *yp1 = jl_unwrap_vararg_num(vty);

    jl_varbinding_t *xlv = NULL, *ylv = NULL;
    if (xp1 && jl_is_typevar(xp1))
        xlv = lookup(e, (jl_tvar_t*)xp1);
    if (yp1 && jl_is_typevar(yp1))
        ylv = lookup(e, (jl_tvar_t*)yp1);

    int8_t max_offsetx = xlv ? xlv->max_offset : 0;
    int8_t max_offsety = ylv ? ylv->max_offset : 0;

    jl_value_t *xl = xlv ? xlv->lb : xp1;
    jl_value_t *yl = ylv ? ylv->lb : yp1;

    if (!xp1) {
        // Unconstrained on the left, constrained on the right
        if (yl && jl_is_long(yl))
            return 0;
    }
    else {
        if (jl_is_long(xl)) {
            if (jl_unbox_long(xl) + 1 == vx) {
                // LHS is exhausted. We're a subtype if the RHS is either
                // exhausted as well or unbounded (in which case we need to
                // set it to 0).
                if (yl) {
                    if (jl_is_long(yl)) {
                        return jl_unbox_long(yl) + 1 == vy;
                    }
                } else {
                    // We can skip the subtype check, but we still
                    // need to make sure to constrain the length of y
                    // to 0.
                    goto constrain_length;
                }
            }
        }
    }
    {
        int x_same = vx > 1 || (lastx && obviously_egal(xp0, lastx));
        int y_same = vy > 1 || (lasty && obviously_egal(yp0, lasty));
        // keep track of number of consecutive identical subtyping
        x_reps = y_same && x_same ? x_reps + 1 : 1;
        // If the length isn't limited, there can be an argument for each component of a union on the
        // left. If a member of a union on the right was picked, it has to fit for all of them.
        int all = e->Runions.depth > 0 && (!xp1 || (xlv && !xlv->existential)) &&
            !jl_has_free_typevars(xp0) && !jl_has_free_typevars(yp0);
        if (x_reps > 2 && !all) {
            // an identical type on the left doesn't need to be compared to the same
            // element type on the right more than twice.
        }
        else if (x_same && e->Runions.depth == 0 && y_same &&
            !jl_has_free_typevars(xp0) && !jl_has_free_typevars(yp0)) {
            // fast path for repeated elements
        }
        else if (all ||
            ((e->Runions.depth == 0 ? !jl_has_free_typevars(xp0) : jl_is_concrete_type(xp0)) && !jl_has_free_typevars(yp0))) {
            // fast path for separable sub-formulas
            if (!jl_subtype(xp0, yp0))
                return 0;
        }
        else {
            // in Vararg{T1} <: Vararg{T2}, need to check subtype twice to
            // simulate the possibility of multiple arguments, which is needed
            // to implement the diagonal rule correctly.
            int maybe_empty = e->maybe_empty;
            if (xp1 ? !jl_is_long(xl) : e->invdepth == 0)
                e->maybe_empty = 1;
            int sub = subtype(xp0, yp0, e, param) && (x_reps >= 2 || subtype(xp0, yp0, e, PARAM_COVARIANT));
            e->maybe_empty = maybe_empty;
            if (!sub)
                return 0;
        }
    }
constrain_length:
    if (!yp1) {
        return 1;
    }
    if (!xp1) {
        jl_value_t *yl = yp1;
        jl_varbinding_t *ylv = NULL;
        if (jl_is_typevar(yl)) {
            ylv = lookup(e, (jl_tvar_t*)yl);
            if (ylv)
                yl = ylv->lb;
        }
        if (jl_is_long(yl)) {
            // The length of the x tuple is unconstrained, but the
            // length of the y tuple is now fixed (this could have happened
            // as a result of the subtype call above).
            return 0;
        }

        if (ylv) {
            if (ylv->depth0 != e->invdepth ||
                ylv->lb != jl_bottom_type ||
                ylv->ub != (jl_value_t *)jl_any_type)
                return 0;
            ylv->intvalued = 1;
        }
        // set lb to Any. Since `intvalued` is set, we'll interpret that
        // appropriately.
        e->invdepth++;
        int ans = subtype((jl_value_t*)jl_any_type, yp1, e, PARAM_INVARIANT);
        if (ylv && !ylv->intersected)
            ylv->max_offset = max_offsety;
        e->invdepth--;
        return ans;
    }

    // Vararg{T,N} <: Vararg{T2,N2}; equate N and N2
    e->invdepth++;
    JL_GC_PUSH2(&xp1, &yp1);
    int ans;
    jl_varbinding_t *bxp1 = jl_is_typevar(xp1) ? lookup(e, (jl_tvar_t *)xp1) : NULL;
    jl_varbinding_t *byp1 = jl_is_typevar(yp1) ? lookup(e, (jl_tvar_t *)yp1) : NULL;
    if (bxp1) {
        if (bxp1->intvalued == 0)
            bxp1->intvalued = 1;
        assert(bxp1->lb); // make static analyzer happy
        if (jl_is_long(bxp1->lb))
            xp1 = bxp1->lb;
    }
    if (byp1) {
        if (byp1->intvalued == 0)
            byp1->intvalued = 1;
        assert(byp1->lb); // make static analyzer happy
        if (jl_is_long(byp1->lb))
            yp1 = byp1->lb;
    }
    if (jl_is_long(xp1) && jl_is_long(yp1))
        ans = jl_unbox_long(xp1) - vx == jl_unbox_long(yp1) - vy;
    else {
        if (jl_is_long(xp1) && vx != vy) {
            xp1 = jl_box_long(jl_unbox_long(xp1) + vy - vx);
            vx = vy;
        }
        if (jl_is_long(yp1) && vy != vx) {
            yp1 = jl_box_long(jl_unbox_long(yp1) + vx - vy);
            vy = vx;
        }
        assert(e->Loffset == 0);
        e->Loffset = vx - vy;
        ans = forall_exists_equal(xp1, yp1, e);
        assert(e->Loffset == vx - vy);
        e->Loffset = 0;
    }
    JL_GC_POP();
    if (ylv && !ylv->intersected)
        ylv->max_offset = max_offsety;
    if (xlv && !xlv->intersected)
        xlv->max_offset = max_offsetx;
    e->invdepth--;
    return ans;
}

static int subtype_tuple_tail(jl_datatype_t *xd, jl_datatype_t *yd, int8_t R, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    size_t lx = jl_nparams(xd);
    size_t ly = jl_nparams(yd);
    size_t i = 0, j = 0, vx = 0, vy = 0, x_reps = 1;
    jl_value_t *lastx = NULL, *lasty = NULL;
    jl_value_t *xi = NULL, *yi = NULL;

    for (;;) {
        if (i < lx) {
            xi = jl_tparam(xd, i);
            if (i == lx-1 && (vx || jl_is_vararg(xi))) {
                vx += 1;
            }
        }

        if (j < ly) {
            yi = jl_tparam(yd, j);
            if (j == ly-1 && (vy || jl_is_vararg(yi))) {
                vy += 1;
            }
        }

        if (i >= lx)
            break;

        int all_varargs = vx && vy;
        if (!all_varargs && vy == 1) {
            if (jl_unwrap_vararg(yi) == (jl_value_t*)jl_any_type) {
                // Tuple{...} <: Tuple{..., Vararg{Any, _}}
                // fast path all the type checks away
                xi = jl_tparam(xd, lx-1);
                if (jl_is_vararg(xi)) {
                    all_varargs = 1;
                    // count up to lx-2 rather than lx-1.
                    vy += lx - i - 1;
                    vx = 1;
                } else {
                    break;
                }
            }
        }

        if (all_varargs) {
            // Tuple{..., Vararg{xi, _}} <: Tuple{..., Vararg{yi, _}}
            return subtype_tuple_varargs(
                (jl_vararg_t*)xi,
                (jl_vararg_t*)yi,
                lastx, lasty,
                vx, vy, x_reps, e, param);
        }

        if (j >= ly)
            return !!vx;

        xi = vx ? jl_unwrap_vararg(xi) : xi;
        yi = vy ? jl_unwrap_vararg(yi) : yi;
        int required_lhs_element = !vx && param == PARAM_COVARIANT;
        int x_same = vx > 1 || (lastx && obviously_egal(xi, lastx));
        int y_same = vy > 1 || (lasty && obviously_egal(yi, lasty));
        // keep track of number of consecutive identical subtyping
        x_reps = y_same && x_same ? x_reps + 1 : 1;
        if (x_reps > 2) {
            // an identical type on the left doesn't need to be compared to the same
            // element type on the right more than twice.
        }
        else if (x_same && e->Runions.depth == 0 &&
            ((y_same && !jl_has_free_typevars(xi) && !jl_has_free_typevars(yi)) ||
             (yi == lastx && !vx && vy && jl_is_concrete_type(xi)))) {
            // fast path for repeated elements
        }
        else if ((e->Runions.depth == 0 ? !jl_has_free_typevars(xi) : jl_is_concrete_type(xi)) && !jl_has_free_typevars(yi)) {
            // fast path for separable sub-formulas
            int sub = jl_subtype(xi, yi);
            if (!sub)
                return 0;
        }
        else {
            int sub = subtype(xi, yi, e, param);
            if (!sub)
                return 0;
        }
        if (required_lhs_element)
            mark_required_tuple_element(e, yi);
        lastx = xi; lasty = yi;
        if (i < lx-1 || !vx)
            i++;
        if (j < ly-1 || !vy)
            j++;
    }

    if (vy && !vx && lx+1 >= ly) {
        // in Tuple{...,tn} <: Tuple{...,Vararg{T,N}}, check (lx+1-ly) <: N
        if (!check_vararg_length(yi, lx+1-ly, e))
            return 0;
    }
    assert((lx + vx == ly + vy) || (vy && (lx >= (vx ? ly : (ly-1)))));
    return 1;
}

static int subtype_tuple(jl_datatype_t *xd, jl_datatype_t *yd, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    // Check tuple compatibility based on tuple length only (fastpath)
    size_t lx = jl_nparams(xd);
    size_t ly = jl_nparams(yd);

    if (lx == 0 && ly == 0)
        return 1;

    jl_vararg_kind_t vvx = JL_VARARG_NONE;
    jl_vararg_kind_t vvy = JL_VARARG_NONE;
    jl_varbinding_t *xbb = NULL;
    jl_value_t *xva = NULL, *yva = NULL;
    if (lx > 0) {
        xva = jl_tparam(xd, lx-1);
        vvx = jl_vararg_kind(xva);
        if (vvx == JL_VARARG_BOUND)
            xbb = lookup(e, (jl_tvar_t *)jl_unwrap_vararg_num(xva));
    }
    if (ly > 0) {
        yva = jl_tparam(yd, ly-1);
        vvy = jl_vararg_kind(yva);
    }
    if (vvx != JL_VARARG_NONE && vvx != JL_VARARG_INT &&
        (!xbb || !jl_is_long(xbb->lb))) {
        if (vvx == JL_VARARG_UNBOUND || (xbb && !xbb->existential)) {
            // Unbounded on the LHS, bounded on the RHS
            if (vvy == JL_VARARG_NONE || vvy == JL_VARARG_INT)
                return 0;
            else if (lx < ly) // Unbounded includes N == 0
                return 0;
        }
        else if (vvy == JL_VARARG_NONE && !check_vararg_length(xva, ly+1-lx, e)) {
            return 0;
        }
    }
    else {
        size_t nx = lx;
        if (vvx == JL_VARARG_INT)
            nx += jl_vararg_length(xva) - 1;
        else if (xbb && jl_is_long(xbb->lb))
            nx += jl_unbox_long(xbb->lb) - 1;
        else
            assert(vvx == JL_VARARG_NONE);
        size_t ny = ly;
        if (vvy == JL_VARARG_INT)
            ny += jl_vararg_length(yva) - 1;
        else if (vvy != JL_VARARG_NONE)
            ny -= 1;
        if (vvy == JL_VARARG_NONE || vvy == JL_VARARG_INT) {
            if (nx != ny)
                return 0;
        }
        else {
            if (ny > nx)
                return 0;
        }
    }

    if (param == PARAM_NONE) param = PARAM_COVARIANT;
    int ans = subtype_tuple_tail(xd, yd, 0, e, param);
    return ans;
}

static int try_subtype_by_bounds(jl_value_t *a, jl_value_t *b, jl_stenv_t *e);

// --- kind cover of a `Type{T}` (`TypeEq`) parameter -------------------------
//
// `Type{T}` denotes every type `U` with `U == T` (mutual subtyping), lifted
// into the type domain, so `Type{T} <: S` iff `isa(U, S)` for every such `U`
// (#33136, #62141). Distinct representatives of the same `==`-class generally
// carry different type tags: `Tuple{S} where S<:Int == Tuple{Int}` is a
// `UnionAll`, `Union{Tuple{Int},Tuple{String}} == Tuple{Union{Int,String}}` is
// a `Union`, and bound-pinned spellings like `Vector{S} where Int<:S<:Int`
// exist for every class (whether a particular constructor normalizes them away
// is incidental, so we treat `UnionAll` representatives as present in every
// class). `typeeq_kind_mask` computes a superset of the type tags of the
// members of `T`'s `==`-class; `Type{T} <: y` then requires every kind in the
// mask to be a subtype of `y`.
//
// The one exemption is `Union{}` itself: the runtime globally normalizes every
// spelling of the empty bottom type to the unique bottom object (`Tuple` types
// with `Union{}` parameters collapse, `T where T<:S` returns its bound, union
// components absorb), so `{U : U == Union{}}` is `{Union{}}` exactly and
// `Type{Union{}} == TypeofBottom` remains true. Consequently `TypeofBottom`
// and `Type{Union{}}` are two spellings of one class, and each one's tag
// appears in the mask of the other.
//
// The mask over-approximates: a spurious kind only makes `Type{T} <: y`
// (soundly) fail more often. For exotic spellings this can reject subtypings
// that hold for the canonical spelling of the same class; subtyping was
// already incomplete for such spellings.

#define TYPEEQ_KIND_BOTTOM   1  // TypeofBottom
#define TYPEEQ_KIND_DATATYPE 2
#define TYPEEQ_KIND_UNION    4
#define TYPEEQ_KIND_UNIONALL 8
#define TYPEEQ_KIND_TYPEEQ   16
#define TYPEEQ_KIND_TYPEEGAL 32
#define TYPEEQ_KIND_ALL      63

static int count_occurs(jl_value_t *t, jl_tvar_t *v) JL_NOTSAFEPOINT;

// typevars bound by unionalls inside the parameter itself, as opposed to free
// typevars from the outer environment (which range over instantiations)
// may a value of covariant position `p` be `==` to a union of multiple
// incomparable components, so that a `Tuple` around it splits into a `Union`
// (`Tuple{Union{Int,String}} == Union{Tuple{Int},Tuple{String}}`)?
static int typeeq_splittable(jl_value_t *p, typeeq_varctx_t *env) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(p))
        return 1;
    if (jl_is_vararg(p))
        // `Tuple{Vararg{T}} == Union{Tuple{}, Tuple{T, Vararg{T}}}` (a length
        // split); fixed-length varargs were expanded at construction time
        return 1;
    if (jl_is_typevar(p)) {
        typeeq_varctx_t *ctx = typeeq_lookup_var(env, (jl_tvar_t*)p);
        if (ctx != NULL && ctx->pinned)
            return typeeq_splittable(((jl_tvar_t*)p)->lb, env);
        jl_value_t *ub = ((jl_tvar_t*)p)->ub;
        // a var can range over (or instantiate to) union values unless its
        // upper bound is concrete
        if (jl_has_free_typevars(ub) || !jl_is_concrete_type(ub))
            return 1;
        return typeeq_splittable(ub, env);
    }
    if (jl_is_unionall(p)) {
        jl_unionall_t *u = (jl_unionall_t*)p;
        typeeq_varctx_t ctx = { u->var, u->var->lb == u->var->ub, env };
        return typeeq_splittable(u->body, &ctx);
    }
    if (jl_is_datatype(p)) {
        if (((jl_datatype_t*)p)->name == jl_tuple_typename) {
            size_t i, np = jl_nparams(p);
            for (i = 0; i < np; i++) {
                if (typeeq_splittable(jl_tparam(p, i), env))
                    return 1;
            }
        }
        return 0;
    }
    // `TypeEq`/`TypeEgal` wrappers are invariant in their parameter; remaining
    // values (numbers, symbols) are not types
    return 0;
}

// may some instantiation of `p` be the empty bottom type? Only typevars from
// the outer environment can cause this: a `Union{}` instantiation of a
// parameter-local existential var contributes an empty piece to a fixed type
// rather than changing which type it is.
static int typeeq_bottomable(jl_value_t *p, typeeq_varctx_t *env) JL_NOTSAFEPOINT
{
    if (p == jl_bottom_type)
        return 1;
    if (jl_is_typevar(p)) {
        typeeq_varctx_t *ctx = typeeq_lookup_var(env, (jl_tvar_t*)p);
        if (ctx != NULL)
            return ctx->pinned ? typeeq_bottomable(((jl_tvar_t*)p)->lb, env) : 0;
        jl_value_t *lb = ((jl_tvar_t*)p)->lb;
        return lb == jl_bottom_type || jl_is_typevar(lb);
    }
    if (jl_is_uniontype(p)) {
        return typeeq_bottomable(((jl_uniontype_t*)p)->a, env) &&
               typeeq_bottomable(((jl_uniontype_t*)p)->b, env);
    }
    if (jl_is_unionall(p)) {
        jl_unionall_t *u = (jl_unionall_t*)p;
        typeeq_varctx_t ctx = { u->var, u->var->lb == u->var->ub, env };
        return typeeq_bottomable(u->body, &ctx);
    }
    if (jl_is_datatype(p) && ((jl_datatype_t*)p)->name == jl_tuple_typename) {
        size_t i, np = jl_nparams(p);
        for (i = 0; i < np; i++) {
            jl_value_t *pi = jl_tparam(p, i);
            // a `Union{}` instantiation of a `Vararg` element admits length 0
            // instead of collapsing the tuple
            if (!jl_is_vararg(pi) && typeeq_bottomable(pi, env))
                return 1;
        }
    }
    return 0;
}

// are all components of `t` (a union) datatypes or `Type` wrappers? A typevar
// or unionall component absorbs differently per instantiation, making the
// class of the union too unstable to bound (e.g. `Union{Int,String,T}` is
// `==` to the DataType `Any` when `T == Any`).
static int typeeq_union_arms_stable(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(t))
        return typeeq_union_arms_stable(((jl_uniontype_t*)t)->a) &&
               typeeq_union_arms_stable(((jl_uniontype_t*)t)->b);
    return jl_is_datatype(t) || jl_is_typeeq(t) || jl_is_typeegal(t);
}

// do all components of `t` (a union) unwrap to `Tuple` datatypes? Unions of
// tuples may refold into a single `Tuple` DataType representative
// (`Union{Tuple{Int},Tuple{String}} == Tuple{Union{Int,String}}`).
static int typeeq_all_tuplish(jl_value_t *t) JL_NOTSAFEPOINT
{
    while (jl_is_unionall(t))
        t = ((jl_unionall_t*)t)->body;
    if (jl_is_uniontype(t))
        return typeeq_all_tuplish(((jl_uniontype_t*)t)->a) &&
               typeeq_all_tuplish(((jl_uniontype_t*)t)->b);
    return jl_is_datatype(t) && ((jl_datatype_t*)t)->name == jl_tuple_typename;
}

static int typeeq_kind_mask1(jl_value_t *t, typeeq_varctx_t *env) JL_NOTSAFEPOINT
{
    if (t == jl_bottom_type)
        return TYPEEQ_KIND_BOTTOM;
    if (jl_is_typevar(t)) {
        typeeq_varctx_t *ctx = typeeq_lookup_var(env, (jl_tvar_t*)t);
        if (ctx != NULL) {
            if (ctx->pinned)
                return typeeq_kind_mask1(((jl_tvar_t*)t)->lb, env);
            // a parameter-local `S where lb<:S<:ub` with a bare-var body
            // denotes the class of `ub`
            return typeeq_kind_mask1(((jl_tvar_t*)t)->ub, env);
        }
        // a bare environment var is handled by the typevar rules instead
        return TYPEEQ_KIND_ALL;
    }
    if (jl_is_typeeq(t)) {
        // members are `Type{X}` objects; if the parameter can instantiate to
        // `Union{}`, the class also contains the `TypeofBottom` DataType
        // (`Type{Union{}} == TypeofBottom`, the bottom object being unique).
        // A typevar parameter additionally admits the nominal `AnyType`
        // DataType: `(Type{S} where S) == AnyType` when `S` spans all types.
        int mask = TYPEEQ_KIND_TYPEEQ;
        jl_value_t *tp = jl_typeeq_T(t);
        if (jl_is_typevar(tp) || typeeq_bottomable(tp, env))
            mask |= TYPEEQ_KIND_DATATYPE;
        return mask;
    }
    if (jl_is_typeegal(t))
        return TYPEEQ_KIND_TYPEEGAL;
    if (jl_is_datatype(t)) {
        jl_datatype_t *dt = (jl_datatype_t*)t;
        if (dt == jl_typeofbottom_type)
            // `TypeofBottom == Type{Union{}}`, whose object is `TypeEq`-kinded
            return TYPEEQ_KIND_DATATYPE | TYPEEQ_KIND_TYPEEQ;
        int mask = TYPEEQ_KIND_DATATYPE;
        if (dt->name == jl_tuple_typename) {
            size_t i, np = jl_nparams(t);
            for (i = 0; i < np; i++) {
                jl_value_t *pi = jl_tparam(t, i);
                if (typeeq_splittable(pi, env))
                    mask |= TYPEEQ_KIND_UNION;
                if (!jl_is_vararg(pi) && typeeq_bottomable(pi, env))
                    mask |= TYPEEQ_KIND_BOTTOM;
            }
        }
        return mask;
    }
    if (jl_is_uniontype(t)) {
        jl_uniontype_t *u = (jl_uniontype_t*)t;
        if (!typeeq_union_arms_stable(t))
            return TYPEEQ_KIND_ALL;
        int mask = TYPEEQ_KIND_UNION;
        if (typeeq_all_tuplish(t))
            mask |= TYPEEQ_KIND_DATATYPE;
        // instantiating a free var can collapse the union: a component may
        // become empty or absorb into another (`Union{Ref{T},Ref{Int}}` is the
        // DataType `Ref{Int}` when `T == Int`), leaving the class of any
        // subset of the components (of `Union{}` itself if all become empty)
        int collapse = jl_has_free_typevars(t);
        int abot = typeeq_bottomable(u->a, env);
        int bbot = typeeq_bottomable(u->b, env);
        if (abot || collapse)
            mask |= typeeq_kind_mask1(u->b, env);
        if (bbot || collapse)
            mask |= typeeq_kind_mask1(u->a, env);
        if (abot && bbot)
            mask |= TYPEEQ_KIND_BOTTOM;
        return mask;
    }
    if (jl_is_unionall(t)) {
        jl_unionall_t *u = (jl_unionall_t*)t;
        if (u->var->lb == u->var->ub) {
            // a pinned var is equivalent to substituting its bound
            typeeq_varctx_t ctx = { u->var, 1, env };
            return typeeq_kind_mask1(u->body, &ctx);
        }
        // Try the "wrapper-like" shape: every non-pinned var has `lb === Union{}`
        // and closed bounds and occurs exactly once, directly as a parameter of
        // a nominal (non-Tuple) core -- e.g. `Vector` = `Array{T,1} where T`.
        // No `DataType` or `Union` can be `==` to such a type: a mutual-subtype
        // candidate would have to match that invariant parameter for every
        // instantiation of a var that ranges over at least two distinct
        // classes. Its class then consists of `UnionAll` representatives only.
        jl_value_t *core = t;
        int wrapperlike = 1;
        while (jl_is_unionall(core)) {
            jl_tvar_t *v = ((jl_unionall_t*)core)->var;
            jl_value_t *body = ((jl_unionall_t*)core)->body;
            if (v->lb != v->ub &&
                (v->lb != jl_bottom_type || jl_has_free_typevars(v->ub) ||
                 count_occurs(body, v) != 1)) {
                wrapperlike = 0;
                break;
            }
            core = body;
        }
        if (wrapperlike && jl_is_datatype(core) &&
            ((jl_datatype_t*)core)->name != jl_tuple_typename &&
            (jl_datatype_t*)core != jl_typeofbottom_type) {
            // each non-pinned var must appear directly as a parameter of the core
            jl_value_t *w = t;
            size_t i, np = jl_nparams(core);
            while (jl_is_unionall(w)) {
                jl_tvar_t *v = ((jl_unionall_t*)w)->var;
                if (v->lb != v->ub) {
                    for (i = 0; i < np; i++) {
                        if (jl_tparam(core, i) == (jl_value_t*)v)
                            break;
                    }
                    if (i == np) {
                        wrapperlike = 0;
                        break;
                    }
                }
                w = ((jl_unionall_t*)w)->body;
            }
            if (wrapperlike)
                return 0; // `UnionAll` representatives only
        }
        // conservative: analyze the body with the var ranging over its bounds
        typeeq_varctx_t ctx = { u->var, 0, env };
        return typeeq_kind_mask1(u->body, &ctx);
    }
    return TYPEEQ_KIND_ALL; // non-type (defensive)
}

// superset of the type tags (kinds) of the members of the `==`-class of `t`,
// the parameter of a `Type{t}`; free typevars of `t` range over their
// instantiations, but `t` itself must not be a bare typevar
static int typeeq_kind_mask(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (t == jl_bottom_type)
        return TYPEEQ_KIND_BOTTOM; // the bottom object is unique (see above)
    return TYPEEQ_KIND_UNIONALL | typeeq_kind_mask1(t, NULL);
}

// is the kind datatype `k` (whose supertype chain is `k <: AnyType <: Any` and
// which has no parameters or subtypes) a subtype of the datatype `y`?
static int typeeq_kind_le(jl_datatype_t *k, jl_value_t *y) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(y))
        return 0;
    jl_datatype_t *yd = (jl_datatype_t*)y;
    while (k != jl_any_type) {
        if (k == yd)
            return 1;
        k = jl_atomic_load_relaxed(&k->super);
    }
    return yd == jl_any_type;
}

static const int typeeq_kind_bits[6] = {
    TYPEEQ_KIND_BOTTOM, TYPEEQ_KIND_DATATYPE, TYPEEQ_KIND_UNION,
    TYPEEQ_KIND_UNIONALL, TYPEEQ_KIND_TYPEEQ, TYPEEQ_KIND_TYPEEGAL
};

static jl_datatype_t *typeeq_kind_datatype(int bit) JL_NOTSAFEPOINT
{
    switch (bit) {
    case TYPEEQ_KIND_BOTTOM:   return jl_typeofbottom_type;
    case TYPEEQ_KIND_DATATYPE: return jl_datatype_type;
    case TYPEEQ_KIND_UNION:    return jl_uniontype_type;
    case TYPEEQ_KIND_UNIONALL: return jl_unionall_type;
    case TYPEEQ_KIND_TYPEEQ:   return jl_typeeq_type;
    default:                   assert(bit == TYPEEQ_KIND_TYPEEGAL);
                               return jl_typeegal_type;
    }
}

// Resolve a `Type{T}` typevar parameter whose bounds pin it to a single
// `==`-class: `T where lb<:T<:ub` with `lb == ub` ranges over exactly the
// class of `lb`, so `Type{T} where DataType<:T<:DataType` answers like
// `Type{DataType}` (the pair from #33136). Bounds equal only up to `==` (not
// `===`) pin just the same. A genuinely non-collapsing range instead admits
// `Union` values strictly between the bounds, so nothing sharper than the
// conservative all-kinds answer is sound for it.
static jl_value_t *typeeq_unpin_tvar(jl_value_t *tp0 JL_PROPAGATES_ROOT) JL_CANSAFEPOINT
{
    while (jl_is_typevar(tp0)) {
        jl_value_t *lb = ((jl_tvar_t*)tp0)->lb;
        jl_value_t *ub = ((jl_tvar_t*)tp0)->ub;
        if (lb != ub) {
            if (jl_has_free_typevars(lb) || jl_has_free_typevars(ub) ||
                !jl_types_equal(lb, ub))
                break;
        }
        tp0 = lb;
    }
    return tp0;
}

// do all kinds in `mask` lie in the datatype `y`? (the `Type{T} <: y` rule)
static int typeeq_mask_le(int mask, jl_value_t *y) JL_NOTSAFEPOINT
{
    int i;
    for (i = 0; i < 6; i++) {
        if ((mask & typeeq_kind_bits[i]) &&
            !typeeq_kind_le(typeeq_kind_datatype(typeeq_kind_bits[i]), y))
            return 0;
    }
    return 1;
}

// does some kind in `mask` lie in `y`? (`Type{T} ∩ y` nonemptiness)
static int typeeq_mask_meets(int mask, jl_value_t *y) JL_NOTSAFEPOINT
{
    int i;
    for (i = 0; i < 6; i++) {
        if ((mask & typeeq_kind_bits[i]) &&
            typeeq_kind_le(typeeq_kind_datatype(typeeq_kind_bits[i]), y))
            return 1;
    }
    return 0;
}

// collect the components of the union `y` that have no free typevars;
// components beyond `cap` are dropped (making the caller's check conservative)
static void typeeq_collect_closed_components(jl_value_t *y, jl_value_t **out, size_t *n, size_t cap) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(y)) {
        typeeq_collect_closed_components(((jl_uniontype_t*)y)->a, out, n, cap);
        typeeq_collect_closed_components(((jl_uniontype_t*)y)->b, out, n, cap);
        return;
    }
    if (*n < cap && !jl_has_free_typevars(y))
        out[(*n)++] = y;
}

// `Type{tp0} <: y` for a union `y`: check the kind cover against the union of
// the closed components of `y`. The members of a `Type{T}` straddle several
// kinds, so a subtyping like `Type{Int} <: Union{DataType,UnionAll}` can hold
// without holding for any single branch. Components with free typevars are
// left out: the cover holding over the closed components alone proves the
// subtyping without constraining any variable, just as the per-branch
// decomposition proves it by choosing a var-free branch.
static int typeeq_subtype_kind_cover(jl_value_t *tp0, jl_value_t *y) JL_CANSAFEPOINT
{
    int mask = typeeq_kind_mask(tp0);
    jl_value_t *kinds[6];
    size_t n = 0;
    int i;
    for (i = 0; i < 6; i++) {
        if (mask & typeeq_kind_bits[i])
            kinds[n++] = (jl_value_t*)typeeq_kind_datatype(typeeq_kind_bits[i]);
    }
    jl_value_t *closed[32];
    size_t nc = 0;
    typeeq_collect_closed_components(y, closed, &nc, sizeof(closed) / sizeof(closed[0]));
    if (nc == 0)
        return 0;
    jl_value_t *cover = NULL, *target = NULL;
    JL_GC_PUSH2(&cover, &target);
    cover = jl_type_union(kinds, n);
    target = jl_type_union(closed, nc);
    int ans = jl_subtype(cover, target);
    JL_GC_POP();
    return ans;
}

// quick scan: does the union `y` contain a kind (or `AnyType`) component, so
// that the kind-cover check above can possibly succeed?
static int union_has_kind_component(jl_value_t *y) JL_NOTSAFEPOINT
{
    if (jl_is_uniontype(y))
        return union_has_kind_component(((jl_uniontype_t*)y)->a) ||
               union_has_kind_component(((jl_uniontype_t*)y)->b);
    return is_kind_or_anytype(y);
}

// Does `t` contain a typevar with a binding in the environment `e` (i.e. one
// introduced by a `where` enclosing this query)? A `Type{T}` parameter whose
// free typevars are all dangling instead is a dispatch key for one specific
// (open) type object (`jl_inst_arg_tuple_type` keys type values by egality
// these days, but such a key can still be spelled directly) and is matched
// like that value: pinned to its type tag, `==`-compared as a `Type` (the same
// hybrid `typekeyvalue_eq` uses). Method signatures always bind their vars, so
// they still get the sound `==`-class semantics.
typedef struct {
    jl_stenv_t *e;
    typeeq_varctx_t *wenv;
} typeeq_vars_bound_ctx_t;

static int typeeq_var_bound_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    typeeq_vars_bound_ctx_t *ctx = (typeeq_vars_bound_ctx_t*)ctx_;
    if (jl_is_typevar(t)) {
        int inner = 0;
        return lookup_binding(ctx->e, (jl_tvar_t*)t, &inner) != NULL || inner ||
               typeeq_lookup_var(ctx->wenv, (jl_tvar_t*)t) != NULL;
    }
    // not `jl_is_known_closed`: inner binders count here, so skipping a closed
    // UnionAll would make the answer depend on whether its memo is set
    if (jl_is_datatype(t) && !((jl_datatype_t*)t)->hasfreetypevars)
        return -1;
    return 0;
}

JL_TYPE_WALKER(typeeq_vars_bound_walk, typeeq_var_bound_visit)

static int typeeq_vars_bound_in_env(jl_value_t *t, jl_stenv_t *e, typeeq_varctx_t *wenv) JL_NOTSAFEPOINT
{
    typeeq_vars_bound_ctx_t ctx = { e, wenv };
    return typeeq_vars_bound_walk(t, 0, NULL, &ctx);
}

// is `t` an internal single-object dispatch key: an open type whose free
// typevars are all dangling in this query (see `typeeq_vars_bound_in_env`)?
static int typeeq_is_dangling_key(jl_value_t *t, jl_stenv_t *e, typeeq_varctx_t *wenv) JL_NOTSAFEPOINT
{
    return jl_has_free_typevars(t) && !typeeq_vars_bound_in_env(t, e, wenv);
}

// Whether `a` and `b` have different type-names at the same place in invariant parameters, so that
// they stay different whatever stands for their free typevars
static int names_differ(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(a) || !jl_is_datatype(b))
        return 0;
    if (((jl_datatype_t*)a)->name != ((jl_datatype_t*)b)->name)
        return 1;
    if (jl_is_tuple_type(a))
        return 0;
    for (size_t i = 0; i < jl_nparams(a); i++) {
        if (names_differ(jl_tparam(a, i), jl_tparam(b, i)))
            return 1;
    }
    return 0;
}

// Check `x <: y`. If it fails, undo its changes to the bounds of existential variables, so that the
// caller can try an alternative. Not inlined, to keep the stack frame of the recursive `subtype` small.
static NOINLINE int subtype_or_restore(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int sub = subtype(x, y, e, param);
    if (!sub) {
        // Keep the depth, so that the alternative makes its own union decisions. With the old depth, it
        // would take over the ones made here. If a loop in this check is already done with them, their
        // other choices would not be tried for the alternative.
        se.rdepth = e->Runions.depth;
        restore_env(e, &se, 1);
    }
    free_env(&se);
    return sub;
}

// Is `x` a subtype of a member of the union `y`? Try each member with the same bounds of variables, and then merge the bounds of those that
// are possible: the common part of the lower ones and the union of the upper ones. So there is no need to come back for another choice.
static int subtype_all_members(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    jl_savedenv_t se, me;
    save_env(e, &se, 1);
    jl_varbinding_t *xb = jl_is_typevar(x) ? lookup(e, (jl_tvar_t*)x) : NULL;
    int16_t depth = e->Lunions.depth, more = e->Lunions.more, maxdepth = depth, maxmore = more;
    int count = 0, envidx = e->envidx;
    // `Q` isn't diagonal in `Tuple{Union{P,Q},Q}` if the first element can be in `P`, so only count the occurrences that all choices have
    int8_t *cov = (int8_t*)alloca(2 * current_env_length(e));
    int whole = jl_is_typevar(x); // first compare a variable with the whole union
    while (y != NULL) {
        jl_value_t *yi = y;
        if (whole) {
            e->all_members = 2;
        }
        else if (jl_is_uniontype(y)) {
            yi = ((jl_uniontype_t*)y)->a;
            y = ((jl_uniontype_t*)y)->b;
        }
        else {
            y = NULL;
        }
        int sub = subtype(x, yi, e, param);
        e->all_members = 1;
        if (sub) {
            if (maxdepth < e->Lunions.depth)
                maxdepth = e->Lunions.depth;
            if (maxmore < e->Lunions.more)
                maxmore = e->Lunions.more;
            int i = 0;
            for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev, i += 2) {
                if (count == 0 || cov[i] > v->occurs_cov)
                    cov[i] = v->occurs_cov;
                if (count == 0 || cov[i+1] > v->cov_diag)
                    cov[i+1] = v->cov_diag;
            }
            count = merge_env(e, &me, &se, count);
            // The bound `x <: y` allows everything that `x <: yi` does
            if (whole && xb != NULL && xb->existential)
                y = NULL;
        }
        whole = 0;
        e->envidx = e->envsz; // keep `envout`
        restore_env(e, &se, 1);
        e->envidx = envidx;
        e->Lunions.depth = depth;
        e->Lunions.more = more;
    }
    if (count > 0) {
        e->envidx = e->envsz;
        restore_env(e, &me, 1);
        e->envidx = envidx;
        free_env(&me);
        for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev) {
            v->occurs_cov = *cov++;
            v->cov_diag = *cov++;
        }
        e->Lunions.depth = maxdepth;
        e->Lunions.more = maxmore;
    }
    free_env(&se);
    return count > 0;
}

static int subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param)
{
    if (param == PARAM_INVARIANT && is_union_and_value(x, y))
        return 0;
    if (jl_is_uniontype(x)) {
        if (obviously_egal(x, y))
            return 1;
        if (e->Runions.depth == 0 && jl_is_typevar(y) && !jl_has_free_typevars(x)) {
            // Similar to fast path for repeated elements: if there have been no outer
            // unions on the right, and the right side is a typevar, then we can handle the
            // typevar first before picking a union element, under the theory that it may
            // be easy to match or reject this whole union in comparing and setting the lb
            // and ub of the variable binding, without needing to examine each element.
            // However, if x contains any free typevars, then each element with a free
            // typevar must be handled separately from the union of all elements without
            // free typevars, since the typevars presence might lead to those elements
            // getting eliminated (omit_bad_union) or degenerate (Union{Ptr{T}, Ptr}) or
            // combined (Union{T, S} where {T, S <: T}).
            jl_tvar_t *yvar = (jl_tvar_t *)y;
            int yinner = 0;
            jl_varbinding_t *yb = lookup_binding(e, yvar, &yinner);
            while (e->intersection && yb != NULL && yb->lb == yb->ub && jl_is_typevar(yb->lb)) {
                yvar = (jl_tvar_t *)yb->lb;
                yb = lookup_binding(e, yvar, &yinner);
            }
            // Note: `x <: ∃y` performs a local ∀-∃ check between `x` and `yb->ub`.
            // We need to ensure that there's no ∃ typevar as otherwise that check
            // might cause false alarm due to the accumulated env change.
            if (yb == NULL || !yb->existential || !has_existential_typevar(yb->ub, e))
                return subtype_var(yvar, x, e, 1, param, yb, yinner);
        }
        x = pick_union_element(x, e, 0);
    }
    if (jl_is_uniontype(y)) {
        if (obviously_in_union(y, x))
            return 1;
        // The members of a `Type{T}` straddle several kinds, so e.g.
        // `Type{Int} <: Union{DataType,UnionAll}` holds without holding for
        // either branch alone; check the kind cover against the whole union
        // first. This is a closed side query (the cover and `y` have no free
        // vars), so no bindings are recorded and free vars of `T` are not
        // descended into -- matching the kind leaf rule below; a `Type{T'}`
        // branch with `T' == T` -- which covers all of `Type{T}` or nothing --
        // is still found by the per-branch decomposition below.
        if (jl_is_typeeq(x) && union_has_kind_component(y)) {
            jl_value_t *xp0 = typeeq_unpin_tvar(jl_typeeq_T(x));
            // a dangling-var dispatch key has a single tag, found by the
            // per-branch decomposition instead
            if (!jl_is_typevar(xp0) && !typeeq_is_dangling_key(xp0, e, NULL) &&
                typeeq_subtype_kind_cover(xp0, y))
                return 1;
        }
        if (jl_is_unionall(x))
            return subtype_unionall(y, (jl_unionall_t*)x, e, 0, param);
        int ui = 1;
        if (jl_is_typevar(x)) {
            // The `convert(Type{T},T)` pattern, where T is a Union, required changing priority
            // of unions and vars: if matching `typevar <: union`, first try to match the whole
            // union against the variable before trying to take it apart to see if there are any
            // variables lurking inside.
            // note: for forall var, there's no need to split y if it has no free typevars.
            jl_varbinding_t *xx = lookup(e, (jl_tvar_t *)x);
            ui = (xx && xx->existential) || jl_has_free_typevars(y);
            if (e->all_members == 2) {
                e->all_members = 1; // only for this union
                ui = 0;
            }
            else if (!e->all_members) {
                ui = ui && pick_union_decision(e, 1);
            }
        }
        if (ui == 1 && e->all_members)
            return subtype_all_members(x, y, e, param);
        if (ui == 1)
            y = pick_union_element(y, e, 1);
    }
    // An internal `Intersect` meet node is only ever produced as an existential
    // upper bound, so it can appear on the right (`x <: a ∩ b`) but never on the
    // left. Handling the left case (`a ∩ b <: y`) precisely needs the
    // intersection machinery, so for now we assert it does not arise.
    assert(!jl_is_intersecttype(x));
    if (jl_is_intersecttype(y)) {
        // `x <: a ∩ b`  iff  `x <: a` and `x <: b` (dual to `Union` on the left).
        jl_intersecttype_t *iy = (jl_intersecttype_t*)y;
        return subtype(x, iy->a, e, param) && subtype(x, iy->b, e, param);
    }
    if (jl_is_typevar(x)) {
        if (jl_is_typevar(y)) {
            if (x == y) return 1;
            int xinner = 0, yinner = 0;
            jl_varbinding_t *xx = lookup_binding(e, (jl_tvar_t*)x, &xinner);
            jl_varbinding_t *yy = lookup_binding(e, (jl_tvar_t*)y, &yinner);
            int xfree_singleton = xx == NULL && !xinner;
            int yfree_singleton = yy == NULL && !yinner;
            if (xfree_singleton && yfree_singleton)
                return 0;
            jl_value_t *xub = xx ? xx->ub : xinner ? ((jl_tvar_t*)x)->ub : x;
            jl_value_t *ylb = yy ? yy->lb : yinner ? ((jl_tvar_t*)y)->lb : y;
            if (e->intersection) {
                jl_value_t *xlb = xx ? xx->lb : xinner ? ((jl_tvar_t*)x)->lb : x;
                jl_value_t *yub = yy ? yy->ub : yinner ? ((jl_tvar_t*)y)->ub : y;
                // find equivalence class for typevars during intersection
                if (xub != x && ((jl_is_typevar(xub) && xub == xlb) ||
                                  (!jl_is_type(xub) && !jl_is_typevar(xub))))
                    return subtype(xub, y, e, param);
                if (yub != y && ((jl_is_typevar(yub) && yub == ylb) ||
                                  (!jl_is_type(yub) && !jl_is_typevar(yub))))
                    return subtype(x, yub, e, param);
            }
            int xr = xx && xx->existential;  // treat free variables as "forall" (left)
            int yr = yy && yy->existential;
            if (xr) {
                if (yr) {
                    // TODO: Why is this sound?
                    if (e->intersection && try_subtype_by_bounds(xx->lb, yy->ub, e))
                        return 1;

                    // Both variables are existential. We need to annotate the constraint
                    // on the inner-most variable, so check which one that is.
                    if (var_outside(e, (jl_tvar_t*)x, (jl_tvar_t*)y)) {
                        record_var_occurrence(xx, e, param);
                        return var_gt((jl_tvar_t*)y, x, e, param, yy, yinner);
                    }
                }
                if (yy) {
                    record_var_occurrence(yy, e, param);
                    // An outer existential var below an inner forall var must lie below
                    // every value of it, so it is bounded by its lower bound.
                    if (!yr && xx->depth0 < yy->depth0)
                        return var_lt((jl_tvar_t*)x, yy->lb, e, param, xx, xinner);
                }
                return var_lt((jl_tvar_t*)x, y, e, param, xx, xinner);
            }
            else if (yr) {
                if (xx) {
                    record_var_occurrence(xx, e, param);
                    // This encodes the following:
                    //
                    // When we have `∀A ∃B, A <: B`, then the existence of
                    // `B` depends on every particular choice of `A`
                    // (in particular each choice of `A` may have a different
                    // choice of `B`. We encode this as `B->lb = A`.
                    //
                    // However, `∃B ∀A` is different: This requires a single `B`
                    // that works for all `A`. We encode this as `B->lb = A->ub`
                    // (note that A's ub cannot change during the course of the
                    // algorithm). Semantically, at each invariant depth, we push
                    // all universal quantifiers before all existential qualifiers,
                    // so asking which of these cases we're in is equivalent to
                    // asking whether `B`'s depth is greater than `A`'s depth.
                    if (yy && yy->depth0 < xx->depth0) {
                        int saved_channel = e->bound_channel;
                        int saved_depth = e->open_depth;
                        enter_upper_bound(xx, e);
                        // `A->ub` can be `B` itself, or a union with `B` as a member, e.g. in `S<:Union{T,Int}`.
                        // `B` can't be its own lower bound, so compare `A->ub` with it like any other type, which
                        // only adds the other members. `B` can still get in through one like `Vector{<:B}`.
                        int sub = jl_has_typevar(xx->ub, (jl_tvar_t*)y) ? subtype(xx->ub, y, e, param) :
                            var_gt((jl_tvar_t*)y, xx->ub, e, param, yy, yinner);
                        e->bound_channel = saved_channel;
                        e->open_depth = saved_depth;
                        return sub;
                    }
                }
                return var_gt((jl_tvar_t*)y, x, e, param, yy, yinner);
            }
            // check ∀x,y . x<:y
            if (xfree_singleton)
                return singleton_typevar_subtype((jl_tvar_t*)x, y);
            if (yfree_singleton)
                return subtype_singleton_typevar(xub, (jl_tvar_t*)y);
            // skip <: check during intersection if we meet 2 inner vars,
            // just like var_lt/var_gt.
            if (xinner && yinner && e->intersection)
                return 1;
            // `xub` and `ylb` can lead to existential variables: a `where` inside the right-hand type is
            // universal in the reverse check of an invariant parameter, but its bounds can refer to
            // existential variables from further out.
            return subtype_or_restore(xub, y, e, param) || subtype(x, ylb, e, param);
        }
        int xinner = 0;
        jl_varbinding_t *xb = lookup_binding(e, (jl_tvar_t*)x, &xinner);
        if (jl_is_unionall(y)) {
            jl_value_t *xub = xb == NULL ? (xinner ? ((jl_tvar_t *)x)->ub : x) : xb->ub;
            if ((xb == NULL ? !xinner || !e->intersection : !xb->existential) && xub != y) {
                // We'd better unwrap `y::UnionAll` eagerly if `x` isa ∀-var.
                // This makes sure the following cases work correct:
                // 1) `∀T <: Union{∃S, SomeType{P}} where {P}`: `S == Any` ==> `S >: T`
                // 2) `∀T <: Union{∀T, SomeType{P}} where {P}`:
                // note: if xub == y we'd better try `subtype_var` as `subtype_left_var`
                // hit `==` based fast path.
                return subtype_unionall(x, (jl_unionall_t*)y, e, 1, param);
            }
        }
        return subtype_var((jl_tvar_t*)x, y, e, 0, param, xb, xinner);
    }
    if (jl_is_typevar(y)) {
        int yinner = 0;
        jl_varbinding_t *yb = lookup_binding(e, (jl_tvar_t*)y, &yinner);
        return subtype_var((jl_tvar_t*)y, x, e, 1, param, yb, yinner);
    }
    if (y == (jl_value_t*)jl_any_type && !jl_has_free_typevars(x))
        return 1;
    if (x == jl_bottom_type && !jl_has_free_typevars(y))
        return 1;
    jl_value_t *ux = jl_unwrap_unionall(x);
    jl_value_t *uy = jl_unwrap_unionall(y);
    if ((x != ux || y != uy) && y != (jl_value_t*)jl_any_type && jl_is_datatype(ux) && jl_is_datatype(uy) &&
        !jl_is_typeeq(ux)) {
        assert(ux);
        if (uy == (jl_value_t*)jl_any_type)
            return 1;
        jl_datatype_t *xd = (jl_datatype_t*)ux, *yd = (jl_datatype_t*)uy;
        while (xd != NULL && xd != jl_any_type && xd->name != yd->name) {
            xd = jl_get_super(xd);
        }
        if (xd == jl_any_type)
            return 0;
    }
    // handle forall ("left") vars first
    if (jl_is_unionall(x)) {
        if (x == y && !(e->envidx < e->envsz))
            return 1;
        return subtype_unionall(y, (jl_unionall_t*)x, e, 0, param);
    }
    // fast path: every member of a closed `Type{T}`/`TypeEgal{T}` is a type,
    // so bare `Type` (`Type{T} where T`) on the right always holds -- without
    // opening `Type`'s var. Only when no envout slot remains to be filled
    // (`Type` as the top-level RHS of `jl_subtype_env` must still bind its
    // var into the environment) and `x` is closed (nothing to record).
    if (y == (jl_value_t*)jl_type_type && !(e->envidx < e->envsz) &&
        jl_is_some_Type(x) && !jl_has_free_typevars((jl_value_t*)x))
        return 1;
    if (jl_is_unionall(y))
        return subtype_unionall(x, (jl_unionall_t*)y, e, 1, param);
    if (jl_is_typeegal(x)) {
        // the sole (closed) instance `A` lies in `y` iff `A === B` for `TypeEgal{B}`,
        // iff `A == B` for `Type{B}` (egal implies equal), and otherwise iff the
        // singleton `typeof(A)` is a subtype of `y`
        jl_value_t *A = jl_typeegal_T(x);
        if (jl_is_typeegal(y))
            return jl_egal(A, jl_typeegal_T(y));
        if (jl_is_typeeq(y)) {
            // `A` is egal-known, but `Type{B}` constrains `B` only up to `==`:
            // bindings keep their certainty (the descent of the one object `A`
            // is deterministic), while `A`'s spelling is only `==`-authoritative
            int saved_spell = e->spell_channel;
            if (e->spell_channel > BOUND_EQ)
                e->spell_channel = BOUND_EQ;
            int saved_descent = e->value_descent;
            e->value_descent = 1;
            e->invdepth++;
            int ans = forall_exists_equal(A, jl_typeeq_T(y), e);
            e->invdepth--;
            e->value_descent = saved_descent;
            e->spell_channel = saved_spell;
            return ans;
        }
        return subtype(jl_typeof(A), y, e, param);
    }
    if (jl_is_typeegal(y)) {
        // nothing else (besides `Union{}`, already handled) is a subset of `{B}`
        return 0;
    }
    if (x == (jl_value_t*)jl_typeofbottom_type && jl_is_typeeq(y)) {
        jl_value_t *tp0 = jl_typeeq_T(y);
        e->invdepth++;
        int ans = forall_exists_equal(jl_bottom_type, tp0, e);
        e->invdepth--;
        return ans;
    }
    if (jl_is_typeeq(x) && jl_is_typeeq(y)) {
        // Bounds recorded under a covariant (argument-slot) x-side equality wrapper
        // only pin variables up to `==` (an egality-pinned slot arrives as `TypeEgal`
        // above instead). An invariant occurrence is a parameter of a type tag, whose
        // identity pins its parameters exactly, and inside a known type object
        // (`value_descent`) the x-side is not an argument-slot spelling, so descent
        // keeps the incoming certainty.
        int saved_channel = e->bound_channel;
        int saved_spell = e->spell_channel;
        if (param != PARAM_INVARIANT && !e->value_descent && e->bound_channel > BOUND_EQ)
            e->bound_channel = BOUND_EQ;
        if (param != PARAM_INVARIANT && !e->value_descent && e->spell_channel > BOUND_EQ)
            e->spell_channel = BOUND_EQ;
        e->invdepth++;
        int ans = forall_exists_equal(jl_typeeq_T(x), jl_typeeq_T(y), e);
        e->invdepth--;
        e->bound_channel = saved_channel;
        e->spell_channel = saved_spell;
        return ans;
    }
    if (jl_is_typeeq(x) && jl_is_datatype(y)) {
        // fast path: every member of a `Type{T}` is a type, so `AnyType` (and
        // `Any`, reachable here when `T` has free vars) need no classification
        if (y == (jl_value_t*)jl_anytype_type || y == (jl_value_t*)jl_any_type)
            return 1;
        jl_value_t *tp0 = typeeq_unpin_tvar(jl_typeeq_T(x));
        if (!jl_is_typevar(tp0)) {
            // a dispatch key for one specific open type object (dangling free
            // typevars, see `typeeq_vars_bound_in_env`) is pinned to that
            // object's type tag
            if (typeeq_is_dangling_key(tp0, e, NULL))
                return subtype(jl_typeof(tp0), y, e, param);
            // `Type{T} <: y` iff `isa(U, y)` for every `U == T`, i.e. iff every
            // possible type tag of such members lies in `y` (#33136, #62141).
            // For example `Type{Int} <: Union{DataType,UnionAll}` but
            // `Type{Int} <: DataType` does not hold: spellings like
            // `Union{Int,S} where Int<:S<:Int` are `==` to `Int` but are not
            // `DataType`s.
            return typeeq_mask_le(typeeq_kind_mask(tp0), y);
        }
        // `TypeEq(T)` for a free typevar `T` is the kind of all types matching
        // `T`'s bounds; every such instance is itself a type, i.e. a `Kind`. So
        // `Type{T} <: y` reduces to `Kind <: y` (in particular `Type === Kind`).
        return subtype((jl_value_t*)jl_anytype_type, y, e, param);
    }
    if (jl_is_datatype(x) && jl_is_typeeq(y) && x != (jl_value_t*)jl_typeofbottom_type) {
        jl_value_t *tp0 = jl_typeeq_T(y);
        if (jl_is_typevar(tp0)) {
            // kinds and `AnyType` are subtypes of `Type` but of no narrower `Type{T'}`,
            // and no `TypeEq` appears in their supertype chains to derive this from; so
            // answer as for `Type <: Type{T}`, at the depth where `Type{T}` occurs (the
            // depth of `x` doesn't matter: it doesn't contain the variable)
            if (!is_kind_or_anytype(x))
                return 0;
            return subtype((jl_value_t*)jl_type_type, y, e, param);
        }
        // `Type{Type{T}}` with an unbounded existential `T` contains every `Type{X}` value
        // (among others), so a kind contained in `TypeEq` is a subtype. A free or
        // forall-bound `T` stands for one type, so `Type{Type{T}}` then holds one value.
        if (jl_is_typeeq(tp0)) {
            jl_value_t *inner = jl_typeeq_T(tp0);
            jl_varbinding_t *vb = jl_is_typevar(inner) ? lookup(e, (jl_tvar_t*)inner) : NULL;
            if (vb && vb->existential && vb->lb == jl_bottom_type &&
                    vb->ub == (jl_value_t*)jl_any_type)
                return subtype(x, (jl_value_t*)jl_typeeq_type, e, param);
        }
        return 0;
    }
    if (jl_is_datatype(x) && jl_is_datatype(y)) {
        if (x == y) return 1;
        if (y == (jl_value_t*)jl_any_type) return 1;
        jl_datatype_t *xd = (jl_datatype_t*)x, *yd = (jl_datatype_t*)y;
        while (xd != jl_any_type && xd->name != yd->name) {
            jl_datatype_t *xsuper = jl_get_super(xd);
            if (xsuper == NULL) {
                // not known yet (being defined or computed): the names differ
                // and every supertype is abstract, so a concrete `yd` is not one
                if (!yd->name->abstract)
                    return 0;
                // a lazy supertype bears the type-names declared for the wrapper: a chain that
                // reaches `Any` without `yd->name`, or where it has other type-names in its
                // parameters than `yd`, needs nothing more
                jl_datatype_t *nsuper = jl_typename_super(xd->name);
                while (nsuper != NULL && nsuper != jl_any_type && nsuper->name != yd->name)
                    nsuper = jl_typename_super(nsuper->name);
                if (nsuper == jl_any_type || (nsuper != NULL && names_differ((jl_value_t*)nsuper, y)))
                    return 0;
                assert(xd->parameters && jl_is_typename(xd->name));
                jl_errorf("circular type parameter constraint in definition of %s", jl_symbol_name(xd->name->name));
            }
            xd = xsuper;
        }
        if (xd == jl_any_type) return 0;
        if (xd->name == jl_tuple_typename)
            return subtype_tuple(xd, yd, e, param);
        size_t i, np = jl_nparams(xd);
        int ans = 1;
        // A closed type is the only object with its parameters, so those are certain. But
        // `Pair{B,Vector}` stands for types with other objects `==` to `Vector` if `B` is a
        // typevar, unless it is itself a part of a known object.
        int saved_descent = e->value_descent;
        int saved_channel = e->bound_channel;
        int open = !saved_descent && xd->hasfreetypevars && e->envsz > 0;
        if (!xd->hasfreetypevars)
            e->value_descent = 1;
        e->invdepth++;
        for (i=0; i < np; i++) {
            jl_value_t *xi = jl_tparam(xd, i), *yi = jl_tparam(yd, i);
            if (xi == yi)
                continue;
            if (open && saved_channel > BOUND_EQ)
                e->bound_channel = jl_param_has_spellings(xi) ? BOUND_EQ : saved_channel;
            if (!forall_exists_equal(xi, yi, e)) {
                ans = 0; break;
            }
        }
        e->invdepth--;
        e->bound_channel = saved_channel;
        e->value_descent = saved_descent;
        return ans;
    }
    if (jl_is_type(y))
        return x == jl_bottom_type;
    if (jl_is_long(x) && jl_is_long(y))
        return jl_unbox_long(x) == jl_unbox_long(y) + e->Loffset;
    return jl_egal(x, y);
}

static int is_indefinite_length_tuple_type(jl_value_t *x)
{
    x = jl_unwrap_unionall(x);
    if (!jl_is_tuple_type(x))
        return 0;
    size_t n = jl_nparams(x);
    return n > 0 && jl_vararg_kind(jl_tparam(x, n-1)) == JL_VARARG_UNBOUND;
}

static int is_definite_length_tuple_type(jl_value_t *x)
{
    if (jl_is_typevar(x))
        x = ((jl_tvar_t*)x)->ub;
    x = jl_unwrap_unionall(x);
    if (!jl_is_tuple_type(x))
        return 0;
    size_t n = jl_nparams(x);
    if (n == 0)
        return 1;
    jl_vararg_kind_t k = jl_vararg_kind(jl_tparam(x, n-1));
    return k == JL_VARARG_NONE || k == JL_VARARG_INT;
}

static int is_existential_typevar(jl_value_t *x, jl_stenv_t *e)
{
    if (!jl_is_typevar(x))
        return 0;
    jl_varbinding_t *vb = lookup(e, (jl_tvar_t *)x);
    return vb && vb->existential;
}

static int local_forall_exists_subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param, int limit_slow)
{
    int16_t oldRmore = e->Runions.more;
    int sub;
    // fast-path for #49857
    if (obviously_in_union(y, x))
        return 1;
    int kindx = !jl_has_free_typevars(x);
    int kindy = !jl_has_free_typevars(y);
    if (kindx && kindy)
        return jl_subtype(x, y);
    int has_exists = (!kindx && has_existential_typevar(x, e)) ||
                     (!kindy && has_existential_typevar(y, e));
    jl_saved_unionstate_t oldLunions; push_unionstate(&oldLunions, &e->Lunions);
    if (!has_exists) {
        // We can use ∀_∃_subtype safely for ∃ free inputs.
        // This helps to save some bits in union stack.
        jl_saved_unionstate_t oldRunions; push_unionstate(&oldRunions, &e->Runions);
        e->Lunions.used = e->Runions.used = 0;
        e->Lunions.depth = e->Runions.depth = 0;
        e->Lunions.more = e->Runions.more = 0;
        sub = subtype_unless_unfinished(x, y, e, param, 0);
        pop_unionstate(&e->Runions, &oldRunions);
        pop_unionstate(&e->Lunions, &oldLunions);
        return sub;
    }
    if (is_existential_typevar(x, e) != is_existential_typevar(y, e)) {
        int nvars = current_env_length(e);
        int8_t *cov_entry = (int8_t*)alloca(2 * nvars);
        int8_t *cov_max = cov_entry + nvars;
        get_occurs_cov(e, cov_entry);
        memcpy(cov_max, cov_entry, nvars);
        e->Lunions.used = 0;
        while (1) {
            e->Lunions.more = 0;
            e->Lunions.depth = 0;
            set_occurs_cov(e, cov_entry);
            sub = subtype(x, y, e, param);
            max_occurs_cov(e, cov_max);
            if (!sub || !next_union_state(e, 0))
                break;
        }
        if (sub)
            set_occurs_cov(e, cov_max);
        pop_unionstate(&e->Lunions, &oldLunions);
        return sub;
    }
    if (limit_slow == -1)
        limit_slow = kindx || kindy;
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int nvars = current_env_length(e);
    int8_t *cov_entry = (int8_t*)alloca(2 * nvars);
    int8_t *cov_max = cov_entry + nvars;
    get_occurs_cov(e, cov_entry);
    int count, limited = 0, ini_count = 0;
    jl_saved_unionstate_t latestLunions = {0, 0, 0, NULL};
    while (1) {
        count = ini_count;
        get_occurs_cov(e, cov_max);
        if (ini_count == 0)
            e->Lunions.used = 0;
        else
            pop_unionstate(&e->Lunions, &latestLunions);
        while (1) {
            e->Lunions.more = 0;
            e->Lunions.depth = 0;
            if (count < 4) count++;
            set_occurs_cov(e, cov_entry);
            sub = subtype(x, y, e, param);
            max_occurs_cov(e, cov_max);
            if (limit_slow && count == 4)
                limited = 1;
            if (!sub || !next_union_state(e, 0))
                break;
            if (limited || e->Runions.more == oldRmore) {
                if (e->Runions.more > oldRmore)
                    e->other_choices = 1;
                // re-save env and freeze the ∃decision for previous ∀Union
                ini_count = count;
                push_unionstate(&latestLunions, &e->Lunions);
                set_occurs_cov(e, cov_max);
                re_save_env(e, &se, 1);
                e->Runions.more = oldRmore;
            }
        }
        if (sub || e->Runions.more == oldRmore)
            break;
        assert(e->Runions.more > oldRmore);
        next_union_state(e, 1);
        restore_env(e, &se, 1); // also restore Rdepth here
        e->Runions.more = oldRmore;
    }
    if (sub)
        set_occurs_cov(e, cov_max);
    if (!sub)
        assert(e->Runions.more == oldRmore);
    else if (e->Runions.more > oldRmore && (limited || env_unchanged(e, &se))) {
        if (limited)
            e->other_choices = 1;
        // Ignore the rest ∃Union decisions if env is unchanged/limited.
        // As otherwise it might cause combinatorial explosion without making any difference to the result.
        e->Runions.more = oldRmore;
    }
    free_env(&se);
    pop_unionstate(&e->Lunions, &oldLunions);
    return sub;
}

static int equal_var(jl_tvar_t *v, jl_value_t *x, jl_stenv_t *e) JL_CANSAFEPOINT
{
    assert(e->Loffset == 0);
    assert(jl_is_typevar(x) || jl_is_type(x));
    // Theoretically bounds change would be merged for union inputs.
    // But intersection is not happy as splitting helps to avoid circular env.
    assert(!e->intersection || !jl_is_uniontype(x));
    if ((jl_value_t*)v == x)
        return 1;
    int innervar = 0;
    jl_varbinding_t *vb = lookup_binding(e, v, &innervar);
    if (e->intersection && vb != NULL && vb->lb == vb->ub && jl_is_typevar(vb->lb))
        return equal_var((jl_tvar_t *)vb->lb, x, e);
    record_var_occurrence(vb, e, PARAM_INVARIANT);
    if (vb == NULL) {
        if (innervar && e->intersection)
            return 1;
        if (innervar)
            return local_forall_exists_subtype(x, v->lb, e, PARAM_INVARIANT, !jl_has_free_typevars(x)) &&
                   local_forall_exists_subtype(v->ub, x, e, PARAM_NONE, 0);
        return x == (jl_value_t*)v;
    }
    if (!vb->existential)
        return local_forall_exists_subtype(x, vb->lb, e, PARAM_INVARIANT, !jl_has_free_typevars(x)) &&
               local_forall_exists_subtype(vb->ub, x, e, PARAM_NONE, 0);
    record_lb_certainty(vb, x, e, PARAM_INVARIANT);
    int spell = spell_authority(e, 1);
    if (vb->lb == x) {
        update_lb(vb, x, x, spell);
        return var_lt(v, x, e, PARAM_NONE, vb, innervar);
    }
    int saved_ignore = e->ignore_lb_required;
    if (jl_is_typevar(x))
        e->ignore_lb_required = 1;
    int ub_ok = subtype_ccheck(x, vb->ub, e);
    e->ignore_lb_required = saved_ignore;
    if (!ub_ok)
        return 0;
    if (vb->ub != x && !subtype_ccheck(vb->lb, x, e))
        return 0;
    int pinned = (vb->lb == vb->ub && vb->lb != jl_bottom_type);
    jl_value_t *lb = vb->ub == x ? simple_join(vb->lb, x) : x;
    JL_GC_PUSH1(&lb);
    // as in `var_gt`, keep the existing spelling unless `x`'s is more authoritative
    int keep = lb == x && spell <= vb->lb_spell && (pinned || is_respelling(vb->lb, x));
    if (keep)
        lb = vb->lb;
    else if (lb == vb->lb && spell > vb->lb_spell && is_respelling(x, lb))
        lb = x;
    if (!e->intersection || !jl_is_typevar(lb) || !reachable_var(lb, v, e))
        update_lb(vb, lb, x, spell);
    JL_GC_POP();
    if (keep)
        vb->ub = vb->lb;
    else if (!e->intersection || !reachable_var(x, v, e))
        vb->ub = x;
    assert((vb->lb != (jl_value_t*)v) && (vb->ub != (jl_value_t*)v));
    return 1;
}

static int forall_exists_equal(jl_value_t *x, jl_value_t *y, jl_stenv_t *e)
{
    if (obviously_egal(x, y)) return 1;

    if ((is_indefinite_length_tuple_type(x) && is_definite_length_tuple_type(y)) ||
        (is_definite_length_tuple_type(x) && is_indefinite_length_tuple_type(y)))
        return 0;

    if (jl_is_datatype(x) && jl_is_datatype(y)) {
        // Fastpath for nested constructor. Skip the unneeded `>:` check.
        // Note: since there is no changes to the environment or union stack implied by `x` or `y`, this will simply forward to calling
        // `forall_exists_equal(xi, yi, e)` on each parameter `(xi, yi)` of `(x, y)`,
        // which means this subtype call will give the same result for `subtype(x, y)` and `subtype(y, x)`.
        jl_datatype_t *xd = (jl_datatype_t*)x, *yd = (jl_datatype_t*)y;
        if (xd->name != yd->name)
            return 0;
        if (xd->name != jl_tuple_typename)
            return subtype(x, y, e, PARAM_INVARIANT);
    }

    if ((jl_is_uniontype(x) && jl_is_uniontype(y))) {
        // For 2 unions, first try a more efficient greedy algorithm that compares the unions
        // componentwise. If failed, `exists_subtype` would memorize that this branch should be skipped.
        // Note: this is valid because the normal path checks `>:` locally.
        if (!e->all_members && pick_union_decision(e, 1) == 0) {
            return forall_exists_equal(((jl_uniontype_t *)x)->a, ((jl_uniontype_t *)y)->a, e) &&
                   forall_exists_equal(((jl_uniontype_t *)x)->b, ((jl_uniontype_t *)y)->b, e);
        }
    }

    if (e->Loffset == 0 && jl_is_typevar(y) && jl_is_type(x) && (!e->intersection || !jl_is_uniontype(x))) {
        // Fastpath for Type == TypeVar.
        // Avoid duplicated `<:` check between adjacent `var_gt` and `var_lt`
        return equal_var((jl_tvar_t *)y, x, e);
    }

    if (e->Loffset == 0 && jl_is_typevar(x) && jl_is_typevar(y)) {
        int xinner = 0, yinner = 0;
        jl_varbinding_t *xx = lookup_binding(e, (jl_tvar_t*)x, &xinner);
        jl_varbinding_t *yy = lookup_binding(e, (jl_tvar_t*)y, &yinner);
        if (xx && !xx->existential && yy && yy->existential && yy->depth0 >= xx->depth0) {
            record_var_occurrence(xx, e, PARAM_INVARIANT);
            record_var_occurrence(xx, e, PARAM_NONE);
            return equal_var((jl_tvar_t *)y, x, e);
        }
    }

    int sub = local_forall_exists_subtype(x, y, e, PARAM_INVARIANT, -1);
    if (sub) {
        flip_offset(e);
        sub = local_forall_exists_subtype(y, x, e, PARAM_NONE, 0);
        flip_offset(e);
    }
    return sub;
}

static int exists_subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_savedenv_t *se, jl_param_pos_t param) JL_CANSAFEPOINT
{
    e->Runions.used = 0;
    while (1) {
        e->Runions.depth = 0;
        e->Runions.more = 0;
        e->Lunions.depth = 0;
        e->Lunions.more = 0;
        if (subtype(x, y, e, param)) {
            if (has_next_union_state(e, 1))
                e->other_choices = 1;
            return 1;
        }
        if (next_union_state(e, 1)) {
            // Preserve `envout` here: `subtype_unionall` needs the values assigned for earlier
            // members of a `Union` in `x`, and a choice that failed for `x` may still match some
            // of the calls that `x` stands for. But if `x` is the signature of a single call,
            // only the choice that matches counts, so forget the values from this one.
            int oldidx = e->envidx;
            if (!jl_is_dispatch_tupletype(x))
                e->envidx = e->envsz;
            restore_env(e, se, 1);
            e->envidx = oldidx;
        }
        else {
            restore_env(e, se, 1);
            return 0;
        }
    }
}

static int forall_exists_subtype(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param)
{
    // The depth recursion has the following shape, after simplification:
    // ∀₁
    //   ∃₁
    assert(e->Runions.depth == 0);
    assert(e->Lunions.depth == 0);
    jl_savedenv_t se;
    save_env(e, &se, 1);
    // In an intersection, an occurrence of a variable in `y` counts once for all members of a union
    // in `x`, as in `local_forall_exists_subtype`. `<:` also checks some bounds here, and can lose
    // a match by that.
    int nvars = current_env_length(e);
    int8_t *cov_entry = (int8_t*)alloca(2 * nvars);
    int8_t *cov_max = cov_entry + nvars;
    get_occurs_cov(e, cov_entry);
    memcpy(cov_max, cov_entry, nvars);

    e->Lunions.used = 0;
    int sub;
    while (1) {
        sub = exists_subtype(x, y, e, &se, param);
        max_occurs_cov(e, cov_max);
        if (!sub || !next_union_state(e, 0))
            break;
        if (e->intersection)
            set_occurs_cov(e, cov_entry);
        re_save_env(e, &se, 1);
    }
    if (sub && e->intersection)
        set_occurs_cov(e, cov_max);

    free_env(&se);
    return sub;
}

static void init_stenv(jl_stenv_t *e, jl_value_t *x, jl_value_t *y, jl_value_t **env, int envsz)
{
    e->vars = NULL;
    e->envsz = envsz;
    e->envout = env;
    if (envsz) {
        assert(env != NULL);
        memset(env, 0, envsz*sizeof(void*));
    }
    e->all_members = 0;
    e->other_choices = 0;
    e->merge_choices = 0;
    e->envidx = 0;
    e->invdepth = 0;
    e->check_invdepth = 0;
    e->bound_channel = BOUND_EGAL;
    e->spell_channel = BOUND_EGAL;
    e->value_descent = 0;
    e->intersection = 0;
    e->triangular = 0;
    e->outer_triangular = 0;
    e->in_bound = 0;
    e->optional = 0;
    e->ignore_lb_required = 0;
    e->maybe_empty = 0;
    e->open_depth = 0;
    e->closed_inputs = -1;
    e->inputs[0] = x;
    e->inputs[1] = y;
    e->intersecting = NULL;
    e->gave_up = 0;
    e->cchecks = NULL;
    e->Loffset = 0;
    e->vararg_elements = 0;
    e->in_param_union = 0;
    e->disjoint_varargs = 0;
    e->optional_element = 0;
    e->nchoices = 0;
    e->nonempty_varargs = e->empty_varargs = 0;
    e->Lunions.depth = 0;      e->Runions.depth = 0;
    e->Lunions.more = 0;       e->Runions.more = 0;
    e->Lunions.used = 0;       e->Runions.used = 0;
    e->Lunions.stack.next = NULL;
    e->Runions.stack.next = NULL;
}

// subtyping entry points

JL_DLLEXPORT int jl_subtype_env_size(jl_value_t *t)
{
    int sz = 0;
    while (jl_is_unionall(t)) {
        sz++;
        t = ((jl_unionall_t*)t)->body;
    }
    return sz;
}

// compute the minimum bound on the number of concrete types that are subtypes of `t`
// returns 0, 1, or many (2+)
static int concrete_min(jl_value_t *t)
{
    if (jl_is_unionall(t))
        t = jl_unwrap_unionall(t);
    if (t == (jl_value_t*)jl_bottom_type)
        return 1;
    if (jl_is_some_Type(t))
        return 0; // Type{T}/TypeEgal{T} may have the concrete supertype `typeof(T)`, so don't try to handle them here
    if (jl_is_datatype(t)) {
        if (jl_is_concrete_type(t))
            return 1;
        if (jl_is_tuple_type(t)) {
            // covariant, so an element with a concrete supertype may give the tuple one
            int count = 1;
            size_t i, np = jl_nparams(t);
            for (i = 0; i < np; i++) {
                int n = concrete_min(jl_tparam(t, i));
                if (n > 1)
                    return n;
                if (n == 0)
                    count = 0;
            }
            return count;
        }
        return 2;
    }
    if (jl_is_vararg(t))
        return 0;
    if (jl_is_typevar(t))
        return 0; // could be 0 or more, since we didn't track if it was unbound
    if (jl_is_uniontype(t)) {
        int count = concrete_min(((jl_uniontype_t*)t)->a);
        if (count > 1)
            return count;
        return count + concrete_min(((jl_uniontype_t*)t)->b);
    }
    assert(!jl_is_kind(t));
    return 1; // a non-Type is also considered concrete
}

// the innermost leading `where` of `t` that binds `v`, or NULL
static jl_unionall_t *find_var_unionall(jl_value_t *t, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    jl_unionall_t *ua = NULL;
    for (; jl_is_unionall(t); t = ((jl_unionall_t*)t)->body) {
        if (((jl_unionall_t*)t)->var == v)
            ua = (jl_unionall_t*)t;
    }
    return ua;
}

// quickly compute if x seems like a possible subtype of y
// especially optimized for x isa concrete type
// returns true if it could be easily determined, with the result in subtype
// the approximation widens typevar bounds under the assumption they are bound
// in the immediate caller--the caller must be conservative in handling the result
static int obvious_subtype(jl_value_t *x, jl_value_t *y, int *subtype) JL_CANSAFEPOINT
{
    jl_value_t *y0 = y;
    if (x == y || y == (jl_value_t*)jl_any_type) {
        *subtype = 1;
        return 1;
    }
    if (jl_is_unionall(x)) {
        x = jl_unwrap_unionall(x);
        if (!obvious_subtype(x, y, subtype))
            return 0;
        // the `where`s of `x` and `y` can bind the variables of a term that is in both
        // differently, so don't trust a yes if there are any
        return !*subtype || !jl_has_free_typevars(x);
    }
    if (jl_is_unionall(y))
        y = jl_unwrap_unionall(y);
    if (is_typeofbottom_typealias(x))
        x = (jl_value_t*)jl_typeofbottom_type;
    if (is_typeofbottom_typealias(y))
        y = (jl_value_t*)jl_typeofbottom_type;
    if (x == y || y == (jl_value_t*)jl_any_type) {
        *subtype = 1;
        return 1;
    }
    if (jl_is_typevar(x)) {
        return 0;
    }
    if (jl_is_typevar(y)) {
        return 0;
    }
    if (x == (jl_value_t*)jl_bottom_type) {
        *subtype = 1;
        return 1;
    }
    if (y == (jl_value_t*)jl_bottom_type) {
        *subtype = 0;
        return 1;
    }
    if (jl_is_vararg(x)) {
        if (!jl_is_vararg(y)) {
            *subtype = 0;
            return 1;
        }
        return 0;
    }
    // `Intersect` is an internal meet node, not a real type tag. Handle it
    // before the non-type fallback, which would otherwise treat it as egal-only.
    if (jl_is_intersecttype(y)) {
        jl_intersecttype_t *iy = (jl_intersecttype_t*)y;
        int sub_a, sub_b;
        int known_a = obvious_subtype(x, iy->a, &sub_a);
        if (known_a && !sub_a) {
            *subtype = 0;
            return 1;
        }
        int known_b = obvious_subtype(x, iy->b, &sub_b);
        if (known_b && !sub_b) {
            *subtype = 0;
            return 1;
        }
        if (known_a && sub_a && known_b && sub_b) {
            *subtype = 1;
            return 1;
        }
        return 0;
    }
    if (jl_is_intersecttype(x))
        return 0;
    // a value that is not a type matches only itself or, handled below, a typevar in a `Union`
    if (!jl_is_type(y) || (!jl_is_type(x) && !jl_is_uniontype(y))) {
        *subtype = jl_egal(x, y);
        return 1;
    }
    if (jl_is_typeegal(x)) {
        jl_value_t *A = jl_typeegal_T(x);
        if (jl_is_typeegal(y)) {
            *subtype = jl_egal(A, jl_typeegal_T(y)); // `TypeEgal{A} <: TypeEgal{B}` iff `A === B`
            return 1;
        }
        // `Type{B}` (equality) and unions are left for the full subtype check
        if (jl_is_datatype(y))
            return obvious_subtype(jl_typeof(A), y, subtype);
        return 0;
    }
    if (jl_is_typeegal(y)) {
        // nothing but `Union{}` (handled above) and egal `TypeEgal`s is a subtype
        *subtype = 0;
        return 1;
    }
    if (jl_is_uniontype(x)) {
        // TODO: consider handling more LHS unions, being wary of covariance
        jl_value_t *xa = ((jl_uniontype_t*)x)->a;
        jl_value_t *xb = ((jl_uniontype_t*)x)->b;
        if (obvious_subtype(xa, y, subtype) && *subtype) {
            if (obvious_subtype(xb, y, subtype) && *subtype)
                return 1;
        }
        //if (obvious_subtype(((jl_uniontype_t*)x)->a, y, subtype)) {
        //    if (!*subtype)
        //        return 1;
        //    if (obvious_subtype(((jl_uniontype_t*)x)->b, y, subtype))
        //        return 1;
        //}
        //else if (obvious_subtype(((jl_uniontype_t*)x)->b, y, subtype)) {
        //    if (!*subtype)
        //        return 1;
        //}
        return 0;
    }
    if (jl_is_uniontype(y)) {
        jl_value_t *ya = ((jl_uniontype_t*)y)->a;
        jl_value_t *yb = ((jl_uniontype_t*)y)->b;
        if (obvious_subtype(x, ya, subtype)) {
            if (*subtype)
                return 1;
            if (obvious_subtype(x, yb, subtype))
                return 1;
        }
        else if (obvious_subtype(x, yb, subtype)) {
            if (*subtype)
                return 1;
        }
        return 0;
    }
    if (x == (jl_value_t*)jl_any_type) {
        *subtype = 0;
        return 1;
    }
    // `Type{T}` is a `TypeEq`, not a `DataType`, so the `jl_is_datatype` cases
    // below miss it; decide the obvious `X <: Type{T}` rejections here.
    if (jl_is_typeeq(y) && !jl_is_typeeq(x) && jl_is_datatype(x) &&
            x != (jl_value_t*)jl_typeofbottom_type) {
        jl_value_t *t0 = jl_typeeq_T(y);
        if (jl_is_typevar(t0)) {
            if (!is_kind_or_anytype(x)) {
                *subtype = 0;    // an ordinary type value is never a subtype of `Type{T}`
                return 1;
            }
            return 0;            // a kind may be: `Type <: Type{T}` is handled by `subtype`
        }
        if (!jl_is_typeeq(t0)) {
            *subtype = 0;        // `X <: Type{ConcreteType}` (X not a `Type{}`) is never true
            return 1;
        }
        // `Type{Type{...}}`: leave to `subtype`
    }
    if (jl_is_datatype(y)) {
        int istuple = (((jl_datatype_t*)y)->name == jl_tuple_typename);
        int iscov = istuple;
        // TODO: this would be a nice fast-path to have, unfortunately,
        //       datatype allocation fails to correctly hash-cons them
        //       and the subtyping tests include tests for this case
        //if (!iscov && ((jl_datatype_t*)y)->isconcretetype && !jl_is_typeeq(x)) {
        //    *subtype = 0;
        //    return 1;
        //}
        if (jl_is_datatype(x)) {
            // Weaker version of above, but runs into the same problem
            //if (((jl_datatype_t*)x)->isconcretetype && ((jl_datatype_t*)y)->isconcretetype && (!istuple || !istuple_x)) {
            //    *subtype = 0;
            //    return 1;
            //}
            int uncertain = 0;
            if (((jl_datatype_t*)x)->name != ((jl_datatype_t*)y)->name) {
                jl_datatype_t *temp = (jl_datatype_t*)x;
                while (temp->name != ((jl_datatype_t*)y)->name) {
                    temp = jl_get_super(temp);
                    if (temp == NULL)
                        return 0; // definition in progress
                    if (temp == jl_any_type) {
                        *subtype = 0;
                        return 1;
                    }
                }
                if (obvious_subtype((jl_value_t*)temp, y, subtype) && *subtype)
                    return 1;
                return 0;
            }
            if (!iscov && !((jl_datatype_t*)x)->hasfreetypevars) {
                // by transitivity, if `wrapper <: y`, then `x <: y` if x is a leaf type of its name
                jl_value_t *wrapper = ((jl_datatype_t*)x)->name->wrapper;
                int wrapper_sub = 0;
                JL_GC_PUSH1(&wrapper);
                wrapper_sub = obvious_subtype(wrapper, y, subtype);
                JL_GC_POP();
                if (wrapper_sub && *subtype)
                    return 1;
            }
            int i, npx = jl_nparams(x), npy = jl_nparams(y);
            jl_vararg_kind_t vx = JL_VARARG_NONE;
            jl_vararg_kind_t vy = JL_VARARG_NONE;
            jl_value_t *vxt = NULL;
            int nparams_expanded_x = npx;
            int nparams_expanded_y = npy;
            if (istuple) {
                if (npx > 0) {
                    jl_value_t *xva = jl_tparam(x, npx - 1);
                    vx = jl_vararg_kind(xva);
                    if (vx != JL_VARARG_NONE) {
                        vxt = jl_unwrap_vararg(xva);
                        nparams_expanded_x -= 1;
                        if (vx == JL_VARARG_INT)
                            nparams_expanded_x += jl_vararg_length(xva);
                    }
                }
                if (npy > 0) {
                    jl_value_t *yva = jl_tparam(y, npy - 1);
                    vy = jl_vararg_kind(yva);
                    if (vy != JL_VARARG_NONE) {
                        nparams_expanded_y -= 1;
                        if (vy == JL_VARARG_INT)
                            nparams_expanded_y += jl_vararg_length(yva);
                    }
                }
                // if the nparams aren't equal, or at least one of them is a typevar (uncertain), they may be obviously disjoint
                if (nparams_expanded_x != nparams_expanded_y || (vx != JL_VARARG_NONE && vx != JL_VARARG_INT) || (vy != JL_VARARG_NONE && vy != JL_VARARG_INT)) {
                    // we have a stronger bound on x if:
                    if (vy == JL_VARARG_NONE || vy == JL_VARARG_INT) { // the bound on y is certain
                        if (vx == JL_VARARG_NONE || vx == JL_VARARG_INT || vx == JL_VARARG_UNBOUND || // and the bound on x is also certain
                            nparams_expanded_x > nparams_expanded_y || npx > nparams_expanded_y) { // or x is unknown, but definitely longer than y
                            *subtype = 0;
                            return 1; // number of fixed parameters in x are more than declared in y
                        }
                    }
                    if (nparams_expanded_x < nparams_expanded_y) {
                        *subtype = 0;
                        return 1; // number of fixed parameters in x could be fewer than in y
                    }
                    uncertain = 1;
                }
            }
            else if (npx != npy) {
                *subtype = 0;
                return 1;
            }

            // inspect the fixed parameters in y against x
            for (i = 0; i < npy - (vy == JL_VARARG_NONE ? 0 : 1); i++) {
                jl_value_t *a;
                if (i >= (npx - (vx == JL_VARARG_NONE ? 0 : 1))) {
                    a = vxt;
                    assert(a != NULL);
                }
                else {
                    a = jl_tparam(x, i);
                }
                jl_value_t *b = jl_tparam(y, i);
                if (iscov || jl_is_typevar(b)) {
                    if (obvious_subtype(a, b, subtype)) {
                        if (!*subtype)
                            return 1;
                        if (jl_has_free_typevars(b)) // b is actually more constrained that this
                            uncertain = 1;
                    }
                    else {
                        uncertain = 1;
                    }
                }
                else {
                    if (!obviously_egal(a, b)) {
                        if (obvious_subtype(a, b, subtype)) {
                            if (!*subtype)
                                return 1;
                            if (jl_has_free_typevars(b)) // b is actually more constrained that this
                                uncertain = 1;
                        }
                        else {
                            uncertain = 1;
                        }
                        if (!jl_has_free_typevars(b) && obvious_subtype(b, a, subtype)) {
                            if (!*subtype)
                                return 1;
                            if (jl_has_free_typevars(a)) // a is actually more constrained that this
                                uncertain = 1;
                        }
                        else {
                            uncertain = 1;
                        }
                    }
                }
            }
            if (i < nparams_expanded_x) {
                // there are elements left in x (possibly just a Vararg), check them against the Vararg tail of y too
                assert(vy != JL_VARARG_NONE && istuple && iscov);
                jl_value_t *a1 = (vx != JL_VARARG_NONE && i >= npx - 1) ? vxt : jl_tparam(x, i);
                jl_value_t *b = jl_unwrap_vararg(jl_tparam(y, i));
                if (jl_is_typevar(b)) {
                    jl_unionall_t *ub = find_var_unionall(y0, (jl_tvar_t*)b);
                    if (ub == NULL || unionall_body_occurs_inv(ub))
                        return 0;
                }
                if (nparams_expanded_x > npy && jl_is_typevar(b) && is_leaf_typevar((jl_tvar_t *)b) && concrete_min(a1) > 1) {
                    // diagonal rule for 2 or more elements: they must all be concrete on the LHS
                    *subtype = 0;
                    return 1;
                }
                jl_value_t *a1u = jl_unwrap_unionall(a1);
                // `typeof(T)` is the one concrete supertype of a `TypeEgal{T}` (a
                // tag-exact singleton) or `Type{Union{}}` (`== TypeofBottom`) element
                if (jl_is_typeegal(a1u) ||
                    (jl_is_typeeq(a1u) && jl_typeeq_T(a1u) == jl_bottom_type)) {
                    a1 = jl_typeof(jl_some_Type_T(a1u));
                }
                for (; i < nparams_expanded_x; i++) {
                    jl_value_t *a = (vx != JL_VARARG_NONE && i >= npx - 1) ? vxt : jl_tparam(x, i);
                    if (i > npy && jl_is_typevar(b) && is_leaf_typevar((jl_tvar_t *)b)) { // i == npy implies a == a1
                        // diagonal rule: a concrete element is the type of the var, so all
                        // others are subtypes of it; two that are not concrete (`Type{T}`,
                        // a `Union` of `TypeEgal`s) can share one without being related
                        jl_value_t *a2 = a;
                        jl_value_t *au = jl_unwrap_unionall(a);
                        if (jl_is_typeegal(au) ||
                            (jl_is_typeeq(au) && jl_typeeq_T(au) == jl_bottom_type)) {
                            a2 = jl_typeof(jl_some_Type_T(au));
                        }
                        if (!obviously_egal(a1, a2)) {
                            if ((jl_is_concrete_type(a1) && obvious_subtype(a2, a1, subtype) && !*subtype) ||
                                (jl_is_concrete_type(a2) && obvious_subtype(a1, a2, subtype) && !*subtype))
                                return 1;
                            uncertain = 1;
                        }
                    }
                    if (obvious_subtype(a, b, subtype)) {
                        if (!*subtype)
                            return 1;
                        if (jl_has_free_typevars(b)) // b is actually more constrained that this
                            uncertain = 1;
                    }
                    else {
                        uncertain = 1;
                    }
                }
            }
            if (uncertain)
                return 0;
            *subtype = 1;
            return 1;
        }
    }
    return 0;
}

JL_DLLEXPORT int jl_obvious_subtype(jl_value_t *x, jl_value_t *y, int *subtype) JL_CANSAFEPOINT
{
    return obvious_subtype(x, y, subtype);
}

// `env` is NULL if no typevar information is requested, or otherwise
// points to a rooted array of length `jl_subtype_env_size(y)`.
// This will be populated with the values of variables from unionall
// types at the outer level of `y`.
JL_DLLEXPORT int jl_subtype_env(jl_value_t *x, jl_value_t *y, jl_value_t **env, int envsz)
{
    jl_stenv_t e;
    if (y == (jl_value_t*)jl_any_type || x == jl_bottom_type)
        return 1;
    if (x == y ||
        (jl_typeof(x) == jl_typeof(y) &&
         (jl_is_unionall(y) || jl_is_uniontype(y) || jl_is_some_Type(y)) &&
         jl_types_struct_equiv(x, y))) {
        if (envsz != 0) { // quickly copy env from x
            jl_unionall_t *ua = (jl_unionall_t*)x;
            int i;
            for (i = 0; i < envsz; i++) {
                assert(jl_is_unionall(ua));
                int constrained = constrains_param_static(ua->var, ua->body, 1);
                env[i] = wrap_tvar_env((jl_value_t*)ua->var, constrained);
                ua = (jl_unionall_t*)ua->body;
            }
        }
        return 1;
    }
    if (jl_is_typeapp(x) || jl_is_typeapp(y))
        jl_error("internal error: TypeApp in subtyping");
    int obvious_subtype = 2;
    if (jl_obvious_subtype(x, y, &obvious_subtype)) {
#ifdef NDEBUG
        if (obvious_subtype == 0)
            return obvious_subtype;
        else if (envsz == 0)
            return obvious_subtype;
#endif
    }
    else {
        obvious_subtype = 3;
    }
    init_stenv(&e, x, y, env, envsz);
    int subtype = forall_exists_subtype(x, y, &e, PARAM_NONE);
    free_stenv(&e);
    assert(obvious_subtype == 3 || obvious_subtype == subtype || jl_has_free_typevars(x) || jl_has_free_typevars(y));
#ifndef NDEBUG
    if (obvious_subtype == 0 || (obvious_subtype == 1 && envsz == 0))
        subtype = obvious_subtype; // this ensures that running in a debugger doesn't change the result
#endif
    return subtype;
}

static int subtype_in_env_(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int all_members, int8_t *other_choices) JL_CANSAFEPOINT
{
    jl_stenv_t e2;
    init_stenv(&e2, x, y, NULL, 0);
    e2.vars = e->vars;
    e2.intersection = e->intersection;
    e2.invdepth = e->invdepth;
    e2.check_invdepth = e->check_invdepth;
    e2.envsz = e->envsz;
    e2.envout = e->envout;
    e2.envidx = e->envidx;
    e2.ignore_lb_required = e->ignore_lb_required;
    e2.maybe_empty = e->maybe_empty;
    e2.closed_inputs = e->closed_inputs;
    e2.inputs[0] = e->inputs[0];
    e2.inputs[1] = e->inputs[1];
    e2.Loffset = e->Loffset;
    e2.cchecks = e->cchecks;
    e2.gave_up = e->gave_up;
    e2.all_members = all_members;
    // As in `subtype_ccheck`, covariant occurrences in here don't count for the surrounding scope
    int8_t *saved_cov = (int8_t*)alloca(current_env_length(e));
    int nsaved_cov = push_consistency_scope(e, saved_cov);
    int sub = subtype_unless_unfinished(x, y, &e2, PARAM_NONE, 0);
    pop_consistency_scope(e, saved_cov, nsaved_cov);
    e->gave_up = e2.gave_up;
    if (other_choices != NULL)
        *other_choices = e2.other_choices;
    return sub;
}

static int subtype_in_env(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    int8_t other_choices = 0;
    if (!e->merge_choices) {
        int sub = subtype_in_env_(x, y, e, 0, &other_choices);
        e->other_choices |= !sub && other_choices;
        return sub;
    }
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int sub = subtype_in_env_(x, y, e, 0, &other_choices);
    if (!sub && other_choices) {
        restore_env(e, &se, 1);
        sub = subtype_in_env_(x, y, e, 1, NULL);
    }
    free_env(&se);
    return sub;
}

// Like `subtype_in_env`, for a check in an intersection that keeps the bounds. A later part of the intersection can need another choice for
// a union: with `Ref{<:Union{P,Q}}` and `Ref{Union{Int,Char}}`, each of `Int` and `Char` can be in `P` or in `Q`. So if there are other
// choices, `intersect_outermost` starts again, and then only what they have in common is used.
static int subtype_in_env_all(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    int8_t other_choices = 0;
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int sub = subtype_in_env_(x, y, e, 0, &other_choices);
    // For the next member of a union in `x`, `<:` doesn't go back to the choice for the previous one, so `sub` can be 0 because of that
    if (other_choices && (!sub || !env_unchanged(e, &se))) {
        if (e->merge_choices) {
            restore_env(e, &se, 1);
            sub = subtype_in_env_(x, y, e, 1, NULL);
        }
        else {
            e->other_choices = 1;
        }
    }
    free_env(&se);
    return sub;
}

JL_DLLEXPORT int jl_subtype(jl_value_t *x, jl_value_t *y)
{
    return jl_subtype_env(x, y, NULL, 0);
}

JL_DLLEXPORT int jl_types_equal(jl_value_t *a, jl_value_t *b)
{
    if (a == b)
        return 1;
    if (jl_typeof(a) == jl_typeof(b) && jl_types_struct_equiv(a, b))
        return 1;
    if (obviously_unequal(a, b))
        return 0;
    // the following is an interleaved version of:
    //   return jl_subtype(a, b) && jl_subtype(b, a)
    // where we try to do the fast checks before the expensive ones
    if (jl_is_datatype(a) && !jl_is_concrete_type(b)) {
        // if one type looks simpler, check it on the right
        // first in order to reject more quickly.
        jl_value_t *temp = a;
        a = b;
        b = temp;
    }
    // first check if a <: b has an obvious answer
    int subtype_ab = 2;
    if (b == (jl_value_t*)jl_any_type || a == jl_bottom_type) {
        subtype_ab = 1;
    }
    else if (jl_obvious_subtype(a, b, &subtype_ab)) {
#ifdef NDEBUG
        if (subtype_ab == 0)
            return 0;
#endif
    }
    else {
        subtype_ab = 3;
    }
    // next check if b <: a has an obvious answer
    int subtype_ba = 2;
    if (a == (jl_value_t*)jl_any_type || b == jl_bottom_type) {
        subtype_ba = 1;
    }
    else if (jl_obvious_subtype(b, a, &subtype_ba)) {
#ifdef NDEBUG
        if (subtype_ba == 0)
            return 0;
#endif
    }
    else {
        subtype_ba = 3;
    }
    // finally, do full subtyping for any inconclusive test
    // with assertions, every obvious answer is still checked, but a test whose answer
    // is not needed is skipped: a lazy supertype in progress may leave it unanswerable
    jl_stenv_t e;
#ifdef NDEBUG
    if (subtype_ab != 1)
#else
    if (subtype_ab != 3 || subtype_ba != 0)
#endif
    {
        init_stenv(&e, a, b, NULL, 0);
        int subtype = forall_exists_subtype(a, b, &e, PARAM_NONE);
        free_stenv(&e);
        assert(subtype_ab == 3 || subtype_ab == subtype || jl_has_free_typevars(a) || jl_has_free_typevars(b));
#ifndef NDEBUG
        if (subtype_ab != 0 && subtype_ab != 1) // ensures that running in a debugger doesn't change the result
#endif
        subtype_ab = subtype;
#ifdef NDEBUG
        if (subtype_ab == 0)
            return 0;
#endif
    }
#ifdef NDEBUG
    if (subtype_ba != 1)
#else
    if (subtype_ba != 3 || subtype_ab != 0)
#endif
    {
        init_stenv(&e, b, a, NULL, 0);
        int subtype = forall_exists_subtype(b, a, &e, PARAM_NONE);
        free_stenv(&e);
        assert(subtype_ba == 3 || subtype_ba == subtype || jl_has_free_typevars(a) || jl_has_free_typevars(b));
#ifndef NDEBUG
        if (subtype_ba != 0 && subtype_ba != 1) // ensures that running in a debugger doesn't change the result
#endif
        subtype_ba = subtype;
    }
    // all tests successful
    return subtype_ab && subtype_ba;
}

JL_DLLEXPORT int jl_is_not_broken_subtype(jl_value_t *a, jl_value_t *b)
{
    // TODO: the final commented out check here isn't correct; it should be closer to the
    // `issingletype` check used by `isnotbrokensubtype` in `base/compiler/typeutils.jl`
    return !jl_is_kind(b) || !jl_is_some_Type(a); // || jl_is_datatype_singleton((jl_datatype_t*)jl_tparam0(a));
}

int jl_tuple1_isa(jl_value_t *child1, jl_value_t **child, size_t cl, jl_datatype_t *pdt)
{
    if (jl_is_tuple_type(pdt) && !jl_is_va_tuple(pdt)) {
        if (cl != jl_nparams(pdt))
            return 0;
        size_t i;
        if (!jl_isa(child1, jl_tparam(pdt, 0)))
            return 0;
        for (i = 1; i < cl; i++) {
            if (!jl_isa(child[i - 1], jl_tparam(pdt, i)))
                return 0;
        }
        return 1;
    }
    jl_value_t *tu = (jl_value_t*)arg_type_tuple(child1, child, cl);
    int ans;
    JL_GC_PUSH1(&tu);
    ans = jl_subtype(tu, (jl_value_t*)pdt);
    JL_GC_POP();
    return ans;
}

int jl_tuple_isa(jl_value_t **child, size_t cl, jl_datatype_t *pdt)
{
    if (cl == 0) {
        if (pdt == jl_emptytuple_type)
            return 1;
        if (jl_is_tuple_type(pdt) && (jl_nparams(pdt) != 1 || !jl_is_va_tuple(pdt)))
            return 0;
        return jl_isa(jl_emptytuple, (jl_value_t*)pdt);
    }
    return jl_tuple1_isa(child[0], &child[1], cl, pdt);
}

// Return true if `t` may meet a type object by its identity (a `TypeEq{...}` or
// `TypeEgal{...}` component), rather than only through a kind it contains in full;
// if false, `isa(x, t)` can instead simply check for `typeof(x) <: t`
int jl_has_intersect_type_not_kind(jl_value_t *t)
{
    t = jl_unwrap_unionall(t);
    if (t == (jl_value_t*)jl_any_type)
        return 1;
    assert(!jl_is_vararg(t));
    if (jl_is_uniontype(t))
        return jl_has_intersect_type_not_kind(((jl_uniontype_t*)t)->a) ||
               jl_has_intersect_type_not_kind(((jl_uniontype_t*)t)->b);
    if (jl_is_some_Type(t))
        return 1;
    if (jl_is_typevar(t))
        return jl_has_intersect_type_not_kind(((jl_tvar_t*)t)->ub);
    return 0;
}


JL_DLLEXPORT int jl_isa(jl_value_t *x, jl_value_t *t)
{
    if (t == (jl_value_t*)jl_any_type || jl_typetagis(x,t))
        return 1;
    if (jl_typetagof(x) < (jl_max_tags << 4) && jl_is_datatype(t) && jl_typetagis(x,((jl_datatype_t*)t)->smalltag << 4))
        return 1;
    // every instance of a type is an instance of its wrapper
    if (jl_is_unionall(t) && !jl_is_type(x) && ((jl_datatype_t*)jl_typeof(x))->name->wrapper == t)
        return 1;
    if (jl_is_typeapp(t))
        jl_error("internal error: TypeApp in jl_isa");
    if (t == (jl_value_t*)jl_anytype_type) // its subtypes are the kinds and `Intersect`
        return jl_is_type(x) || jl_is_intersecttype(x);
    if (jl_is_type(x)) {
        if (t == (jl_value_t*)jl_type_type)
            return 1;
        // a type value (open or closed) is an instance of `TypeEgal{x}` (its
        // `Core.Typeof`), of `Type{B}` iff it equals `B`, and otherwise of
        // whatever `TypeEgal{x}` is a subtype of, the same question dispatch
        // answers for its `jl_inst_arg_tuple_type` key
        if (jl_is_concrete_type(t))
            return 0;
        if (jl_is_typeeq(t))
            return jl_types_equal(x, jl_typeeq_T(t));
        if (jl_is_typeegal(t))
            return jl_egal(x, jl_typeegal_T(t));
        jl_value_t *t2 = jl_unwrap_unionall(t);
        if (jl_is_typeeq(t2)) {
            jl_value_t *tp = jl_typeeq_T(t2);
            if (jl_is_typevar(tp)) {
                if (((jl_tvar_t*)tp)->lb == jl_bottom_type) {
                    while (jl_is_typevar(tp))
                        tp = ((jl_tvar_t*)tp)->ub;
                    if (!jl_has_free_typevars(tp))
                        return jl_subtype(x, tp);
                }
                else if (((jl_tvar_t*)tp)->ub == (jl_value_t*)jl_any_type) {
                    while (jl_is_typevar(tp))
                        tp = ((jl_tvar_t*)tp)->lb;
                    if (!jl_has_free_typevars(tp))
                        return jl_subtype(tp, x);
                }
            }
        }
        else if (jl_is_datatype(t2)) {
            return jl_subtype(jl_typeof(x), t);
        }
        if (jl_subtype(jl_typeof(x), t))
            return 1;
        if (jl_has_intersect_type_not_kind(t2)) {
            // wrap as the egality kind: `TypeEgal{x} <: Type{B}` also holds
            // whenever `x == B`, so this covers both wrapper kinds in `t`
            jl_value_t *wrapped = jl_wrap_TypeEgal(x);  // TODO jb/subtype avoid jl_wrap_TypeEgal
            JL_GC_PUSH1(&wrapped);
            int ans = jl_subtype(wrapped, t);
            JL_GC_POP();
            return ans;
        }
        return 0;
    }
    if (jl_is_concrete_type(t))
        return 0;
    return jl_subtype(jl_typeof(x), t);
}

// type intersection

static jl_value_t *intersect(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT;

static jl_value_t *intersect_all(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int emptiness_only) JL_CANSAFEPOINT;

// intersect in nested union environment, similar to subtype_ccheck
static jl_value_t *intersect_aside(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int depth)
{
    // band-aid for #30335
    if (x == (jl_value_t*)jl_any_type && !jl_is_typevar(y))
        return y;
    if (y == (jl_value_t*)jl_any_type && !jl_is_typevar(x))
        return x;
    // band-aid for #46736 #56040
    if (obviously_in_union(x, y))
        return y;
    if (obviously_in_union(y, x))
        return x;

    // Consistency check for a typevar bound: covariant occurrences inside this
    // call should not accumulate into the surrounding scope's diagonality
    // counter. Save & reset the counters before any env truncation so all
    // vars are captured, and restore after the env is put back.
    int8_t *saved_cov = (int8_t*)alloca(current_env_length(e));
    int nsaved_cov = push_consistency_scope(e, saved_cov);

    jl_varbinding_t *vars = NULL;
    jl_varbinding_t *bbprev = NULL;
    int xinner = 0, yinner = 0;
    jl_varbinding_t *xb = jl_is_typevar(x) ? lookup_binding(e, (jl_tvar_t *)x, &xinner) : NULL;
    jl_varbinding_t *yb = jl_is_typevar(y) ? lookup_binding(e, (jl_tvar_t *)y, &yinner) : NULL;
    int simple_x = jl_is_typevar(x) ? (xb ? !jl_has_free_typevars(xb->ub) : !xinner) : !jl_has_free_typevars(x);
    int simple_y = jl_is_typevar(y) ? (yb ? !jl_has_free_typevars(yb->ub) : !yinner) : !jl_has_free_typevars(y);
    if (simple_x && simple_y && !(xb && yb)) {
        vars = e->vars;
        e->vars = xb ? xb : yb;
        if (e->vars != NULL) {
            bbprev = e->vars->prev;
            e->vars->prev = NULL;
        }
    }
    jl_saved_unionstate_t oldRunions; push_unionstate(&oldRunions, &e->Runions);
    int savedepth = e->invdepth, save_in_bound = e->in_bound, save_optional = e->optional;
    int8_t in_param_union = e->in_param_union;
    e->invdepth = depth;
    e->in_bound = 1;
    e->optional = 1;
    e->in_param_union = 0;
    jl_value_t *res = intersect_all(x, y, e, 0);
    e->optional = save_optional;
    e->in_param_union = in_param_union;
    e->invdepth = savedepth;
    e->in_bound = save_in_bound;
    pop_unionstate(&e->Runions, &oldRunions);
    if (bbprev) e->vars->prev = bbprev;
    if (vars) e->vars = vars;

    pop_consistency_scope(e, saved_cov, nsaved_cov);
    return res;
}

static jl_value_t *intersect_union(jl_value_t *x, jl_uniontype_t *u, jl_stenv_t *e, int8_t R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    e->nchoices++;
    int no_free = !jl_has_free_typevars(x) && !jl_has_free_typevars((jl_value_t*)u);
    if (param == PARAM_INVARIANT || no_free) {
        jl_value_t *a=NULL, *b=NULL;
        JL_GC_PUSH2(&a, &b);
        jl_varbinding_t *vars = NULL;
        if (no_free) {
            vars = e->vars;
            e->vars = NULL;
        }
        jl_saved_unionstate_t oldRunions; push_unionstate(&oldRunions, &e->Runions);
        int save_optional = e->optional;
        e->optional = 1;
        int8_t in_param_union = e->in_param_union;
        e->in_param_union |= param == PARAM_INVARIANT;
        a = R ? intersect_all(x, u->a, e, 0) : intersect_all(u->a, x, e, 0);
        b = R ? intersect_all(x, u->b, e, 0) : intersect_all(u->b, x, e, 0);
        e->optional = save_optional;
        e->in_param_union = in_param_union;
        pop_unionstate(&e->Runions, &oldRunions);
        if (vars) e->vars = vars;
        jl_value_t *i = simple_join(a,b);
        JL_GC_POP();
        return i;
    }
    jl_value_t *choice;
    if (e->vararg_elements) {
        choice = pick_union_element((jl_value_t*)u, e, 1);
    }
    else {
        // Disjoint branches empty this intersect_all iteration. Skip them without recording
        // choices that would repeat the surrounding work. Decisions depend only on x and u.
        if (obviously_disjoint(x, (jl_value_t*)u, 0))
            return jl_bottom_type;
        // Every subtree walked into is known to overlap x, so a disjoint arm implies the
        // other one overlaps.
        choice = (jl_value_t*)u;
        do {
            jl_uniontype_t *uc = (jl_uniontype_t*)choice;
            if (obviously_disjoint(x, uc->a, 0))
                choice = uc->b;
            else if (obviously_disjoint(x, uc->b, 0))
                choice = uc->a;
            else
                choice = pick_union_decision(e, 1) ? uc->b : uc->a;
        } while (jl_is_uniontype(choice));
    }
    // try all possible choices in covariant position; union them all together at the top level
    return R ? intersect(x, choice, e, param) : intersect(choice, x, e, param);
}

static int subtype_in_env_existential(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT;

// Whether the variables in the lower bound of `bb` allow the value `v`. This doesn't give them `v` as an
// upper bound, since a variable in the result can't have such a bound.
static int lb_allows_const(jl_varbinding_t *bb, jl_value_t *v JL_MAYBE_UNROOTED, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (!jl_has_free_typevars(bb->lb))
        return 1;
    jl_savedenv_t se;
    JL_GC_PUSH1(&v);
    save_env(e, &se, 1);
    int issub = subtype_in_env_existential(bb->lb, v, e);
    restore_env(e, &se, 1);
    free_env(&se);
    JL_GC_POP();
    return issub;
}

// set a variable to a non-type constant
static jl_value_t *set_var_to_const(jl_varbinding_t *bb, jl_value_t *v JL_MAYBE_UNROOTED, jl_stenv_t *e, int R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    int offset = R ? -e->Loffset : e->Loffset;
    if (offset == 0 && param != PARAM_NONE) {
        JL_GC_PUSH1(&v);
        int allowed = lb_allows_const(bb, v, e);
        JL_GC_POP();
        if (!allowed)
            return jl_bottom_type;
    }
    if (offset == 0 && (param == PARAM_NONE || (e->optional_element &&
            (jl_has_free_typevars(bb->var->ub) || jl_has_free_typevars(bb->ub) || jl_has_free_typevars(bb->lb))))) {
        // Only check that `v` fits, but don't set the variable. With PARAM_NONE, `v` is only the
        // bound of another variable, or a member of a union. And what holds for an element that may
        // not exist must not be required of the other arguments (this is only done for a variable
        // that is below another one, or was declared so).
        jl_savedenv_t se;
        JL_GC_PUSH1(&v);
        save_env(e, &se, 1);
        int issub = subtype_in_env_existential(v, bb->ub, e);
        restore_env(e, &se, 1);
        free_env(&se);
        JL_GC_POP();
        return issub ? v : jl_bottom_type;
    }
    if (bb->lb == jl_bottom_type && bb->ub == (jl_value_t*)jl_any_type) {
        if (offset == 0)
            bb->lb = bb->ub = v;
        else if (jl_is_long(v)) {
            size_t iv = jl_unbox_long(v);
            v = jl_box_long(iv + offset);
            bb->lb = bb->ub = v;
            // Here we always return the shorter `Vararg`'s length.
            if (offset > 0)
                return jl_box_long(iv);
        }
        else
            return jl_bottom_type;
    }
    else if ((bb->lb == jl_bottom_type || jl_has_free_typevars(bb->lb)) && offset == 0) {
        // The upper bound can be another variable `S`. The check then joins `v` into the lower
        // bound of `S`, which can still be `v` or `Any` (only `v` if `S` is a length).
        JL_GC_PUSH1(&v);
        int issub = subtype_in_env_existential(v, bb->ub, e);
        if (issub)
            bb->lb = bb->ub = v;
        JL_GC_POP();
        if (!issub)
            return jl_bottom_type;
    }
    else if (jl_is_long(v) && jl_is_long(bb->lb)) {
        if (jl_unbox_long(v) + offset != jl_unbox_long(bb->lb))
            return jl_bottom_type;
        // Here we always return the shorter `Vararg`'s length.
        if (offset < 0) return bb->lb;
    }
    else if (!jl_egal(v, bb->lb)) {
        return jl_bottom_type;
    }
    // `v` can have been only the lower bound. An element that may not exist doesn't change that.
    if (offset == 0 && !e->optional_element)
        bb->ub = v;
    return v;
}

static jl_value_t *bound_var_below(jl_tvar_t *tv, jl_varbinding_t *bb, jl_stenv_t *e, int R) JL_CANSAFEPOINT {
    if (!bb)
        return (jl_value_t*)tv;
    if (bb->depth0 != e->invdepth)
        return jl_bottom_type;
    e->invdepth++;
    record_var_occurrence(bb, e, PARAM_INVARIANT);
    e->invdepth--;
    int offset = R ? -e->Loffset : e->Loffset;
    if (jl_is_long(bb->lb)) {
        ssize_t blb = jl_unbox_long(bb->lb);
        if (blb < offset || blb < 0)
            return jl_bottom_type;
        // Here we always return the shorter `Vararg`'s length.
        if (offset <= 0)
            return bb->lb;
        return jl_box_long(blb - offset);
    }
    if (offset > 0) {
        if (bb->innervars == NULL)
            bb->innervars = jl_alloc_array_1d(jl_array_any_type, 0);
        jl_value_t *ntv = NULL;
        JL_GC_PUSH1(&ntv);
        ntv = (jl_value_t *)jl_new_typevar(tv->name, jl_bottom_type, (jl_value_t *)jl_any_type);
        jl_array_ptr_1d_push(bb->innervars, ntv);
        JL_GC_POP();
        return ntv;
    }
    return (jl_value_t*)tv;
}

static int subtype_by_bounds(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_NOTSAFEPOINT;

// similar to `subtype_by_bounds`, used to avoid stack-overflow caused by circular constraints.
static int try_subtype_by_bounds(jl_value_t *a, jl_value_t *b, jl_stenv_t *e)
{
    if (jl_is_uniontype(a))
        return try_subtype_by_bounds(((jl_uniontype_t *)a)->a, b, e) &&
               try_subtype_by_bounds(((jl_uniontype_t *)a)->b, b, e);
    else if (jl_is_uniontype(b))
        return try_subtype_by_bounds(a, ((jl_uniontype_t *)b)->a, e) ||
               try_subtype_by_bounds(a, ((jl_uniontype_t *)b)->b, e);
    else if (a == jl_bottom_type || b == (jl_value_t *)jl_any_type || obviously_egal(a, b))
        return 1;
    else if (!jl_is_typevar(b))
        return 0;
    else if (jl_is_typevar(a) && subtype_by_bounds(a, b, e))
        return 1;
    // check if `Union{a, ...} <: b`.
    int innervar = 0;
    jl_varbinding_t *vb = lookup_binding(e, (jl_tvar_t *)b, &innervar);
    if (vb == NULL && !innervar)
        return subtype_singleton_typevar(a, (jl_tvar_t*)b);
    jl_value_t *blb = vb ? vb->lb : ((jl_tvar_t *)b)->lb;
    return obviously_in_union(a, blb);
}

static int try_subtype_in_env_existential(jl_value_t *a, jl_value_t *b, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (try_subtype_by_bounds(a, b, e))
        return 1;
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int ret = subtype_in_env_existential(a, b, e);
    restore_env(e, &se, 1);
    free_env(&se);
    return ret;
}

static int subtype_in_env_nonexistential(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT;

static int try_subtype_in_env_nonexistential(jl_value_t *a, jl_value_t *b, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (try_subtype_by_bounds(a, b, e))
        return 1;
    jl_savedenv_t se;
    save_env(e, &se, 0); // Set root=0 as this is a nonexistential subtype check (no bounds change in env)
    int ret = subtype_in_env_nonexistential(a, b, e);
    restore_env(e, &se, 0);
    free_env(&se);
    return ret;
}

static void set_bound(jl_value_t **bound, jl_value_t *val, jl_tvar_t *v, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (reachable_var(val, v, e))
        return;
    *bound = val;
}

// subtype, treating all vars as existential
static int subtype_in_env_existential(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (x == jl_bottom_type || y == (jl_value_t*)jl_any_type || obviously_in_union(y, x))
        return 1;
    int8_t *rs = (int8_t*)alloca(current_env_length(e));
    jl_varbinding_t *v = e->vars;
    int n = 0;
    while (v != NULL) {
        rs[n++] = v->existential;
        v->existential = 1;
        v = v->prev;
    }
    int issub = subtype_in_env(x, y, e);
    n = 0; v = e->vars;
    while (v != NULL) {
        v->existential = rs[n++];
        v = v->prev;
    }
    return issub;
}

// subtype, treating all vars as nonexistential
static int subtype_in_env_nonexistential(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (x == jl_bottom_type || y == (jl_value_t*)jl_any_type || obviously_in_union(y, x))
        return 1;
    int8_t *rs = (int8_t*)alloca(current_env_length(e));
    jl_varbinding_t *v = e->vars;
    int n = 0;
    while (v != NULL) {
        rs[n++] = v->existential;
        v->existential = 0;
        v = v->prev;
    }
    int issub = subtype_in_env(x, y, e);
    n = 0; v = e->vars;
    while (v != NULL) {
        v->existential = rs[n++];
        v = v->prev;
    }
    return issub;
}

// See if var y is reachable from x via bounds; used to avoid cycles.
// `binders` has the vars of the `where`s entered in x. Such a var is neither y nor one in the env, even if it is
// the same object.
static int _reachable_var(jl_value_t *x, jl_tvar_t *y, jl_stenv_t *e, jl_typeenv_t *log, jl_typeenv_t *binders) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(x)) {
        jl_typeenv_t newbinders = { ((jl_unionall_t*)x)->var, NULL, binders };
        return _reachable_var(((jl_unionall_t*)x)->body, y, e, log, &newbinders);
    }
    if (jl_is_uniontype(x) || jl_is_intersecttype(x))
        return _reachable_var(((jl_uniontype_t *)x)->a, y, e, log, binders) ||
               _reachable_var(((jl_uniontype_t *)x)->b, y, e, log, binders);
    if (!jl_is_typevar(x))
        return 0;
    for (jl_typeenv_t *t = binders; t != NULL; t = t->prev) {
        if (x == (jl_value_t *)t->var)
            return 0;
    }
    if (x == (jl_value_t*)y)
        return 1;
    jl_typeenv_t *t = log;
    while (t != NULL) {
        if (x == (jl_value_t *)t->var)
            return 0;
        t = t->prev;
    }
    int innervar = 0;
    jl_varbinding_t *xv = lookup_binding(e, (jl_tvar_t*)x, &innervar);
    if (xv == NULL && !innervar)
        return 0;
    jl_value_t *lb = xv == NULL ? ((jl_tvar_t*)x)->lb : xv->lb;
    jl_value_t *ub = xv == NULL ? ((jl_tvar_t*)x)->ub : xv->ub;
    jl_typeenv_t newlog = { (jl_tvar_t*)x, NULL, log };
    return _reachable_var(ub, y, e, &newlog, NULL) || _reachable_var(lb, y, e, &newlog, NULL);
}

static int reachable_var(jl_value_t *x, jl_tvar_t *y, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    return _reachable_var(x, y, e, NULL, NULL);
}

// check whether setting v == t implies v == SomeType{v}, which is unsatisfiable.
static int check_unsat_bound(jl_value_t *t, jl_tvar_t *v, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (var_occurs_inside(t, v, 0))
        return 1;
    jl_varbinding_t *btemp = e->vars;
    while (btemp != NULL) {
        if (btemp->lb == (jl_value_t*)v && btemp->ub == (jl_value_t*)v &&
            var_occurs_inside(t, btemp->var, 0))
            return 1;
        btemp = btemp->prev;
    }
    return 0;
}


static int intersect_var_ccheck_in_env(jl_value_t *xlb, jl_value_t *xub, jl_value_t *ylb, jl_value_t *yub, jl_stenv_t *e, int flip) JL_CANSAFEPOINT;

// Before the bound of `vb` is intersected. `vb` is a variable in a type that has to be below a bound,
// like `Vector{T}` for `Vector{<:Int}`. For `Vector{<:S}`, this has to hold for all types below `S`, so
// `S<:Int`. But if the `where` of `T<:S` is outside, only `T<:Int` is known, and nothing about `S`.
// So clear the flag, unless `vb` was introduced while the same types were compared, or together with
// the variable that has the bound: if that one stands for all its types, `vb` does, too.
static void leave_triangular(jl_varbinding_t *vb, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (vb && (!vb->triangular ||
               (vb->triangular != e->triangular && vb->triangular != e->outer_triangular)))
        e->triangular = 0;
}

// Does `t` contain a variable whose `where` is in the type that has to be below a bound, or a
// variable of the bound that could become equal to such a variable?
static int has_triangular_var(jl_value_t *t, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    int inside = 0, found = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev) {
        if (v->triangular && (v->triangular - 1) != v->existential)
            inside = 1;
        if (v->triangular && jl_has_typevar(t, v->var))
            found = 1;
    }
    return inside && found;
}

static jl_value_t *intersect_var(jl_tvar_t *b, jl_value_t *a, jl_stenv_t *e, int8_t R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    int innervar = 0;
    jl_varbinding_t *bb = lookup_binding(e, b, &innervar);
    if (bb == NULL) {
        if (innervar)
            return R ? intersect_aside(a, b->ub, e, 0) : intersect_aside(b->ub, a, e, 0);
        if (singleton_typevar_subtype(b, a))
            return (jl_value_t*)b;
        if (subtype_singleton_typevar(a, b))
            return a;
        return jl_bottom_type;
    }
    if (reachable_var(bb->lb, b, e) || reachable_var(bb->ub, b, e))
        return a;
    for (jl_typeenv_t *f = e->intersecting; f != NULL; f = f->prev) {
        if (f->var == b && obviously_egal(f->val, a))
            return a;
    }
    // If this isn't only for an upper bound, `a` could be too large
    if (give_up_if_unfinished((jl_value_t*)b, a, 2, e))
        return a;
    if (bb->lb == bb->ub && jl_is_typevar(bb->lb))
        return R ? intersect(a, bb->lb, e, param) : intersect(bb->lb, a, e, param);
    if (!jl_is_type(a) && !jl_is_typevar(a))
        return set_var_to_const(bb, a, e, R, param);
    if (param == PARAM_INVARIANT) {
        jl_value_t *ub = NULL;
        JL_GC_PUSH1(&ub);
        if (!jl_has_free_typevars(a)) {
            if (R) flip_offset(e);
            int ccheck = intersect_var_ccheck_in_env(bb->lb, bb->ub, a, a, e, !R);
            if (R) flip_offset(e);
            if (!ccheck) {
                JL_GC_POP();
                return jl_bottom_type;
            }
            ub = a;
        }
        else {
            if (jl_subtype(a, bb->ub)) {
                ub = a;
            }
            else {
                int old_triangular = e->triangular;
                // Memorize the side we meet the triangular intersection on.
                e->triangular = R + 1;
                int old_outer_triangular = e->outer_triangular;
                e->outer_triangular = bb->triangular;
                jl_ccheck_t check = { (jl_value_t*)b, a, 2, e->cchecks };
                e->cchecks = &check;
                ub = R ? intersect_aside(a, bb->ub, e, bb->depth0) : intersect_aside(bb->ub, a, e, bb->depth0);
                e->cchecks = check.prev;
                e->triangular = old_triangular;
                e->outer_triangular = old_outer_triangular;
            }
            jl_savedenv_t se;
            save_env(e, &se, 1);
            int issub = subtype_in_env_existential(bb->lb, ub, e);
            restore_env(e, &se, 1);
            free_env(&se);
            if (!issub) {
                JL_GC_POP();
                return jl_bottom_type;
            }
        }
        if (ub != (jl_value_t*)b) {
            if (jl_has_free_typevars(ub)) {
                if (check_unsat_bound(ub, b, e)) {
                    JL_GC_POP();
                    return jl_bottom_type;
                }
                if (reachable_var(ub, b, e)) {
                    JL_GC_POP();
                    return a;
                }
            }
            bb->ub = ub;
            if ((jl_is_uniontype(ub) && !jl_is_uniontype(a)) ||
                (jl_is_unionall(ub) && !jl_is_unionall(a)))
                ub = (jl_value_t*)b;
            else
                bb->lb = ub;
        }
        JL_GC_POP();
        return ub;
    }
    // Whether `b` is in a type that has to be below a bound (see above). Then `b` has to be below `a`.
    // But keep the flag if `a` depends on a `where` in that type. Otherwise, this `where` can end up
    // outside of the type.
    int old_triangular = e->triangular;
    int triangular = old_triangular && (old_triangular - 1) != R;
    if (triangular && !has_triangular_var(a, e))
        leave_triangular(bb, e);
    // This intersection is for an upper bound. But `subtype_in_env` can also lead back here, and it
    // only knows `cchecks`.
    jl_typeenv_t frame = { b, a, e->intersecting };
    e->intersecting = &frame;
    jl_ccheck_t check = { (jl_value_t*)b, a, 2, e->cchecks };
    e->cchecks = &check;
    jl_value_t *ub = R ? intersect_aside(a, bb->ub, e, bb->depth0) : intersect_aside(bb->ub, a, e, bb->depth0);
    e->cchecks = check.prev;
    e->intersecting = frame.prev;
    e->triangular = old_triangular;
    if (ub == jl_bottom_type)
        return jl_bottom_type;
    if (triangular) {
        if (check_unsat_bound(ub, b, e))
            return jl_bottom_type;
        set_bound(&bb->ub, ub, b, e);
        return (jl_value_t*)b;
    }
    bb->constraint_used = 1;
    if (bb->constraintkind == 1) {
        if (!jl_is_some_Type(ub) && !jl_is_kind(ub) && !jl_is_uniontype(ub) && !jl_is_unionall(ub)) {
            // this branch is a fast path if there are no `Type`s and not needed for correctness
            set_bound(&bb->ub, ub, b, e);
            return (jl_value_t*)b;
        }
        jl_value_t *ub2 = NULL;
        JL_GC_PUSH2(&ub, &ub2);
        ub2 = widen_Type_to_union(ub, bb, e);
        if (ub2 != ub) {
            set_bound(&bb->ub, ub2, b, e);
            if (jl_is_concrete_type(ub2) || bb->widened_to_kind == 2) {
                // all members widened to the same concrete kind, or `b` would
                // lose which types they are
                JL_GC_POP();
                return ub;
            }
            bb->widened_to_kind = 1;
            JL_GC_POP();
            return (jl_value_t*)b;
        }
        set_bound(&bb->ub, ub, b, e);
        JL_GC_POP();
        return (jl_value_t*)b;
    }
    else if (bb->constraintkind == 0) {
        JL_GC_PUSH1(&ub);
        if (!jl_is_typevar(a) && try_subtype_in_env_nonexistential(bb->ub, a, e)) {
            JL_GC_POP();
            return (jl_value_t*)b;
        }
        JL_GC_POP();
        return ub;
    }
    assert(bb->constraintkind == 2);
    if (ub == a && bb->lb != jl_bottom_type)
        return ub;
    if (jl_egal(bb->ub, bb->lb))
        return ub;
    if (is_leaf_bound(ub))
        set_bound(&bb->lb, ub, b, e);
    // TODO: can we improve this bound by pushing a new variable into the environment
    // and adding that to the lower bound of our variable?
    //jl_value_t *ntv = NULL;
    //JL_GC_PUSH2(&ntv, &ub);
    //if (bb->innervars == NULL)
    //    bb->innervars = jl_alloc_array_1d(jl_array_any_type, 0);
    //ntv = (jl_value_t*)jl_new_typevar(b->name, bb->lb, ub);
    //jl_array_ptr_1d_push(bb->innervars, ntv);
    //jl_value_t *lb = simple_join(b->lb, ntv);
    //JL_GC_POP();
    //bb->lb = lb;
    return ub;
}

typedef struct {
    jl_tvar_t *var;
    int want_inv;
} var_occurs_inside_ctx_t;

static int var_occurs_inside_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    var_occurs_inside_ctx_t *ctx = (var_occurs_inside_ctx_t*)ctx_;
    if (v == (jl_value_t*)ctx->var)
        return (pos & (ctx->want_inv ? JL_WALK_INVARIANT : JL_WALK_PARAM)) != 0;
    if (jl_is_unionall(v) && ((jl_unionall_t*)v)->var == ctx->var)
        return -1; // shadowed
    if (jl_is_known_closed(v))
        return -1;
    return 0;
}

JL_TYPE_WALKER(var_occurs_inside_walk, var_occurs_inside_visit)

// test whether `var` occurs inside constructors. `want_inv` tests only inside
// invariant constructors.
static int var_occurs_inside(jl_value_t *v, jl_tvar_t *var, int want_inv) JL_NOTSAFEPOINT
{
    var_occurs_inside_ctx_t ctx = { var, want_inv };
    return var_occurs_inside_walk(v, 0, NULL, &ctx);
}

typedef struct {
    jl_tvar_t *var;
    int count;
} count_covariant_ctx_t;

static int count_covariant_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *ctx_) JL_NOTSAFEPOINT
{
    count_covariant_ctx_t *ctx = (count_covariant_ctx_t*)ctx_;
    if (v == (jl_value_t*)ctx->var) {
        if (pos & JL_WALK_INVARIANT)
            return 1;
        // the element type of a `Vararg` can match many times
        ctx->count += (pos & JL_WALK_VARARG) ? 2 : 1;
        return 0;
    }
    if (jl_is_unionall(v) && ((jl_unionall_t*)v)->var == ctx->var)
        return -1; // shadowed
    if (jl_is_known_closed(v))
        return -1;
    return 0;
}

JL_TYPE_WALKER(count_covariant_walk, count_covariant_visit)

// the number of times that `var` occurs in covariant position in `v`, or -1 if
// it also occurs in invariant position
static int count_covariant(jl_value_t *v, jl_tvar_t *var) JL_NOTSAFEPOINT
{
    count_covariant_ctx_t ctx = { var, 0 };
    return count_covariant_walk(v, 0, NULL, &ctx) ? -1 : ctx.count;
}

// Can `var` be diagonal if a component of the union `t` is wrapped in it alone?
// `count` is the number of its occurrences in the bounds of the variables between
// `var` and `t`. This is conservative: not all of the occurrences need to be used
// together, and the component may not use the variables in between.
static int maybe_diagonal_in_component(jl_value_t *t, jl_tvar_t *var, int count) JL_NOTSAFEPOINT
{
    while (1) {
        if (jl_is_uniontype(t)) {
            if (maybe_diagonal_in_component(((jl_uniontype_t*)t)->a, var, count))
                return 1;
            t = ((jl_uniontype_t*)t)->b;
        }
        else if (jl_is_unionall(t) && jl_is_uniontype(jl_unwrap_unionall(t))) {
            jl_unionall_t *ua = (jl_unionall_t*)t;
            int nlb = count_covariant(ua->var->lb, var);
            int nub = count_covariant(ua->var->ub, var);
            count += (nlb > 0 ? nlb : 0) + (nub > 0 ? nub : 0);
            if (ua->var == var)
                return count > 1; // shadowed
            t = ua->body;
        }
        else {
            int n = count_covariant(t, var);
            return n >= 0 && count + n > 1;
        }
    }
}

// Is `Union{A, B} where T` the same type as `Union{A where T, B where T}`? Not
// if `T` occurs more than once in `A`, and in invariant position only in `B`:
// then it is diagonal in `A where T`, but not in the former (see
// `subtype_unionall`). The answer 0 is conservative.
int jl_unionall_distributes(jl_unionall_t *u) JL_NOTSAFEPOINT
{
    while (1) {
        if (unionall_body_occurs_inv(u) && maybe_diagonal_in_component(u->body, u->var, 0))
            return 0;
        if (!jl_is_unionall(u->body))
            return 1;
        u = (jl_unionall_t*)u->body;
    }
}

static jl_value_t *omit_bad_union(jl_value_t *u, jl_tvar_t *t) JL_CANSAFEPOINT
{
    if (!jl_has_typevar(u, t))
        return u; // return u if possible as many checks use `==`.
    jl_value_t *res = NULL;
    if (jl_is_unionall(u)) {
        jl_tvar_t *var = ((jl_unionall_t *)u)->var;
        jl_value_t *ub = var->ub, *body = ((jl_unionall_t *)u)->body;
        assert(var != t);
        JL_GC_PUSH3(&ub, &body, &var);
        body = omit_bad_union(body, t);
        if (!jl_has_typevar(body, var)) {
            res = body;
        }
        else if (jl_has_typevar(var->lb, t)) {
            res = jl_bottom_type;
        }
        else {
            ub = omit_bad_union(ub, t);
            if (ub == jl_bottom_type && var->lb != ub) {
                res = jl_bottom_type;
            }
            else if (obviously_egal(var->lb, ub)) {
                res = jl_substitute_var_nothrow(body, var, ub, 2);
                if (res == NULL)
                    res = jl_bottom_type;
            }
            else {
                if (ub != var->ub) {
                    var = jl_new_typevar(var->name, var->lb, ub);
                    body = jl_substitute_var(body, ((jl_unionall_t *)u)->var, (jl_value_t *)var);
                }
                res = jl_new_unionall(var, body);
            }
        }
        JL_GC_POP();
    }
    else if (jl_is_uniontype(u)) {
        jl_value_t *a = ((jl_uniontype_t *)u)->a;
        jl_value_t *b = ((jl_uniontype_t *)u)->b;
        JL_GC_PUSH2(&a, &b);
        a = omit_bad_union(a, t);
        b = omit_bad_union(b, t);
        res = simple_join(a, b);
        JL_GC_POP();
    }
    else {
        res = jl_bottom_type;
    }
    assert(res != NULL);
    return res;
}

// Whether `t` is a variable that was declared to be `Union{}`
static int is_bottom_var(jl_value_t *t) JL_NOTSAFEPOINT
{
    return jl_is_typevar(t) && ((jl_tvar_t*)t)->ub == jl_bottom_type;
}

// TODO: fuse with reachable_var?
static int has_typevar_via_flatten_env(jl_value_t *x, jl_tvar_t *t, jl_ivarbinding_t *allvars, int8_t *checked) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(x)) {
        jl_tvar_t *var = ((jl_unionall_t *)x)->var;
        if (has_typevar_via_flatten_env(var->lb, t, allvars, checked) ||
            has_typevar_via_flatten_env(var->ub, t, allvars, checked))
            return 1;
        return has_typevar_via_flatten_env(((jl_unionall_t *)x)->body, t, allvars, checked);
    }
    else if (jl_is_uniontype(x)) {
        return has_typevar_via_flatten_env(((jl_uniontype_t *)x)->a, t, allvars, checked) ||
            has_typevar_via_flatten_env(((jl_uniontype_t *)x)->b, t, allvars, checked);
    }
    else if (jl_is_vararg(x)) {
        jl_vararg_t *v = (jl_vararg_t *)x;
        return (v->T && has_typevar_via_flatten_env(v->T, t, allvars, checked)) ||
            (v->N && has_typevar_via_flatten_env(v->N, t, allvars, checked));
    }
    else if (jl_is_some_Type(x)) {
        return has_typevar_via_flatten_env(jl_some_Type_T(x), t, allvars, checked);
    }
    else if (jl_is_datatype(x)) {
        for (size_t i = 0; i < jl_nparams(x); i++) {
            if (has_typevar_via_flatten_env(jl_tparam(x, i), t, allvars, checked))
                return 1;
        }
        return 0;
    }
    else if (jl_is_typevar(x)) {
        if (t == (jl_tvar_t *)x)
            return 1;
        size_t ind = 0;
        jl_ivarbinding_t *itemp = allvars;
        while (itemp && *itemp->var != (jl_tvar_t *)x)
        {
            ind++;
            itemp = itemp->next;
        }
        if (itemp == NULL || checked[ind])
            return 0;
        checked[ind] = 1;
        return has_typevar_via_flatten_env(*itemp->lb, t, allvars, checked) ||
            has_typevar_via_flatten_env(*itemp->ub, t, allvars, checked);
    }
    return 0;
}

// Whether a length can be between these bounds: they are Bottom and Any, or contain other variables
static int is_length_bounds(jl_value_t *lb, jl_value_t *ub) JL_NOTSAFEPOINT
{
    return (lb == jl_bottom_type || jl_has_free_typevars(lb)) &&
           (ub == (jl_value_t*)jl_any_type || jl_has_free_typevars(ub));
}

// Return `var`, or a new variable if the bounds in `vb` are different. `finish_unionall` doesn't
// allow a length with bounds, so they are left out, which makes the result wider.
static jl_tvar_t *var_for_result(jl_tvar_t *var, jl_varbinding_t *vb) JL_CANSAFEPOINT
{
    jl_value_t *lb = vb->intvalued ? jl_bottom_type : vb->lb;
    jl_value_t *ub = vb->intvalued ? (jl_value_t*)jl_any_type : vb->ub;
    return lb == var->lb && ub == var->ub ? var : jl_new_typevar(var->name, lb, ub);
}

// Go through the inner variables that the bounds of `ib` lead to. If they lead back to a variable,
// no order of the `UnionAll`s is right. Take that variable out of the bound that closes the circle
// then, so that the bound allows more types. `state` is 1 for the variables on the way to `ib`, and
// 2 for those that are done. `ind` is the position of `ib` in `allvars`.
static void break_circular_bounds(jl_ivarbinding_t *ib, size_t ind, jl_ivarbinding_t *allvars, int8_t *state) JL_CANSAFEPOINT
{
    if (!jl_has_free_typevars(*ib->lb) && !jl_has_free_typevars(*ib->ub)) {
        // not part of a circle; there can be hundreds of such variables
        state[ind] = 2;
        return;
    }
    state[ind] = 1;
    size_t i = 0;
    for (jl_ivarbinding_t *b = allvars; b != NULL; b = b->next, i++) {
        jl_tvar_t *var = *b->var;
        if (b->root->var == var || state[i] == 2)
            continue;
        int inlb = jl_has_typevar(*ib->lb, var), inub = jl_has_typevar(*ib->ub, var);
        if (state[i] == 0) {
            if (inlb || inub)
                break_circular_bounds(b, i, allvars, state);
            continue;
        }
        if (inlb)
            set_ivar_slot(ib, ib->lb, omit_bad_union(*ib->lb, var));
        if (inub) {
            jl_value_t *any = NULL, *ub = (jl_value_t*)jl_any_type;
            JL_GC_PUSH2(&any, &ub);
            // Let a new variable stand for any type. If it only occurred in covariant positions of
            // a tuple, it could be diagonal, so use `Any` as the bound then.
            if (!var_occurs_inside(*ib->ub, var, 0) || var_occurs_invariant(*ib->ub, var)) {
                any = (jl_value_t*)jl_new_typevar(var->name, jl_bottom_type, (jl_value_t*)jl_any_type);
                ub = jl_substitute_var(*ib->ub, var, any);
                ub = jl_type_unionall((jl_tvar_t*)any, ub);
            }
            set_ivar_slot(ib, ib->ub, ub);
            JL_GC_POP();
        }
    }
    state[ind] = 2;
}

// Do the bounds of a variable leave it only one value (up to `==`)? They may be the same type
// in two spellings, such as `Matrix` and `Array{S,2} where S`.
static int bounds_pin_var(jl_value_t *lb, jl_value_t *ub) JL_CANSAFEPOINT
{
    if (obviously_egal(lb, ub))
        return 1;
    return lb != jl_bottom_type && ub != (jl_value_t*)jl_any_type &&
        jl_is_type(lb) && jl_is_type(ub) &&
        !jl_has_free_typevars(lb) && !jl_has_free_typevars(ub) &&
        jl_types_equal(lb, ub);
}

// Is `ib` an inner variable that would depend on itself if `bound` became one of its bounds?
// A variable of the environment may do so until it is finished, but inner variables only get
// sorted and wrapped around the result, which is impossible if they depend on each other.
static int is_circular_innervar(jl_ivarbinding_t *ib, jl_value_t *bound, jl_ivarbinding_t *allvars, int8_t *checked, int vcount) JL_NOTSAFEPOINT
{
    if (ib->root->var == *ib->var)
        return 0;
    memset(checked, 0, vcount);
    return has_typevar_via_flatten_env(bound, *ib->var, allvars, checked);
}

// `t where v`, but without the bounds of `v` that refer to `other`
static jl_value_t *wrap_without_bounds_on(jl_value_t *t, jl_tvar_t *v, jl_tvar_t *other) JL_CANSAFEPOINT
{
    int inlb = jl_has_typevar(v->lb, other), inub = jl_has_typevar(v->ub, other);
    if (!inlb && !inub)
        return jl_new_unionall(v, t);
    jl_tvar_t *newv = NULL;
    JL_GC_PUSH2(&t, &newv);
    newv = jl_new_typevar(v->name, inlb ? jl_bottom_type : v->lb,
                          inub ? (jl_value_t*)jl_any_type : v->ub);
    t = jl_substitute_var(t, v, (jl_value_t*)newv);
    t = jl_new_unionall(newv, t);
    JL_GC_POP();
    return t;
}

// Caller might not have rooted `res`
static jl_value_t *finish_unionall(jl_value_t *res JL_MAYBE_UNROOTED, jl_varbinding_t *vb, jl_unionall_t *u, jl_stenv_t *e) JL_CANSAFEPOINT
{
    jl_value_t *varval = NULL, *ilb = NULL, *iub = NULL, *nivar = NULL;
    jl_tvar_t *newvar = vb->var, *ivar = NULL;
    JL_GC_PUSH6(&res, &newvar, &ivar, &nivar, &ilb, &iub);
    // Note: `Intersect` is subtype accounting only and is widened away before
    // it leaves the subtype path (see `subtype_unionall`), so the intersection
    // result here never contains one.
    assert(!jl_is_intersecttype(vb->ub));
    // try to reduce var to a single value
    if (jl_is_long(vb->ub) && (jl_is_typevar(vb->lb) || (vb->intvalued && vb->lb == jl_bottom_type))) {
        // the only length below the upper bound `3` is `3`
        varval = vb->ub;
    }
    else if (bounds_pin_var(vb->lb, vb->ub)) {
        // given x<:T<:x, substitute x for T. If `T` stayed, static parameters could be
        // undetermined for a signature that is equal to the one with `x` (#63928).
        varval = vb->lb;
    }
    // TODO: `vb.occurs_cov == 1`, we could also substitute Tuple{<:X} => Tuple{X},
    // but it may change some ambiguity errors so we don't need to do it yet.
    else if (cov_count(vb) && is_leaf_bound(vb->ub) && !jl_has_free_typevars(vb->ub) &&
             !(jl_is_kind(vb->ub) && !is_typeofbottom_typealias(vb->ub) && occurs_in_other_bound(vb))) {
        // replace T<:x with x in covariant position when possible (not for a kind
        // if `T` is in a bound of another variable, see `widen_Type_to_union`)
        varval = vb->ub;
    }
    else if (vb->intvalued && jl_is_long(vb->lb)) {
        // the only length above the lower bound `3` is `3`
        varval = vb->lb;
    }

    if (vb->intvalued) {
        if ((varval && jl_is_long(varval)) ||
            is_length_bounds(vb->lb, vb->ub)) {
            // int-valued typevar must either be an Int, or have Bottom-Any bounds or other typevars
            // as bounds.
        }
        else {
            JL_GC_POP();
            return jl_bottom_type;
        }
    }

    if (!varval) {
        // A bound can be a value that isn't a type, such as 1 for `T<:N` with `N = 1`, but not in a
        // type variable. Leave it out, also for the variables that take over the bounds of this
        // one.
        if (!jl_is_typevar_bound(vb->lb))
            vb->lb = jl_bottom_type;
        if (!jl_is_typevar_bound(vb->ub))
            vb->ub = (jl_value_t*)jl_any_type;
    }

    // TODO: this can prevent us from matching typevar identities later
    if (!varval)
        newvar = var_for_result(vb->var, vb);

    // flatten all innervar into a (reversed) list
    size_t icount = 0;
    if (vb->innervars)
        icount += jl_array_nrows(vb->innervars);
    for (jl_varbinding_t *btemp = e->vars; btemp != NULL; btemp = btemp->prev) {
        if (btemp->innervars != NULL)
            icount += jl_array_nrows(btemp->innervars);
    }
    jl_svec_t *p = NULL;
    jl_value_t **iparams;
    jl_value_t **roots;
    JL_GC_PUSHARGS(roots, icount < 22 ? 3*icount : 1);
    if (icount < 22) {
        iparams = roots;
    }
    else {
        p = jl_alloc_svec(3*icount);
        roots[0] = (jl_value_t*)p;
        iparams = jl_svec_data(p);
    }
    jl_ivarbinding_t *allvars = NULL;
    size_t niparams = 0;
    if (vb->innervars) {
        for (size_t i = 0; i < jl_array_nrows(vb->innervars); i++) {
            jl_tvar_t *ivar = (jl_tvar_t *)jl_array_ptr_ref(vb->innervars, i);
            jl_ivarbinding_t *inew = (jl_ivarbinding_t *)alloca(sizeof(jl_ivarbinding_t));
            inew->var = (jl_tvar_t **)&iparams[niparams++]; *inew->var = ivar;
            inew->lb = &iparams[niparams++]; *inew->lb = ivar->lb;
            inew->ub = &iparams[niparams++]; *inew->ub = ivar->ub;
            inew->owner = (jl_value_t*)p;
            inew->root = vb;
            inew->next = allvars;
            allvars = inew;
        }
    }
    for (jl_varbinding_t *btemp = e->vars; btemp != NULL; btemp = btemp->prev) {
        jl_ivarbinding_t *inew = (jl_ivarbinding_t *)alloca(sizeof(jl_ivarbinding_t));
        inew->var = &btemp->var;
        inew->lb = &btemp->lb;
        inew->ub = &btemp->ub;
        inew->owner = NULL;
        inew->root = btemp;
        inew->next = allvars;
        allvars = inew;
        if (btemp->innervars) {
            for (size_t i = 0; i < jl_array_nrows(btemp->innervars); i++) {
                jl_tvar_t *ivar = (jl_tvar_t *)jl_array_ptr_ref(btemp->innervars, i);
                jl_ivarbinding_t *inew = (jl_ivarbinding_t *)alloca(sizeof(jl_ivarbinding_t));
                inew->var = (jl_tvar_t **)&iparams[niparams++]; *inew->var = ivar;
                inew->lb = &iparams[niparams++]; *inew->lb = ivar->lb;
                inew->ub = &iparams[niparams++]; *inew->ub = ivar->ub;
                inew->owner = (jl_value_t*)p;
                inew->root = btemp;
                inew->next = allvars;
                allvars = inew;
            }
        }
    }

    // remove/replace/rewrap free occurrences of this var in the environment
    int wrapped = 0;
    jl_ivarbinding_t *pwrap = NULL;
    int vcount = icount + current_env_length(e);
    int8_t *checked = (int8_t *)alloca(vcount);
    for (jl_ivarbinding_t *btemp = allvars, *pbtemp = NULL; btemp != NULL; btemp = btemp->next) {
        int bdepth0 = btemp->root->depth0;
        int innerflag = 0, substitute = 0;
        ivar = *btemp->var;
        ilb = *btemp->lb;
        iub = *btemp->ub;
        if (jl_has_typevar(ilb, vb->var)) {
            assert(btemp->root->var == ivar || bdepth0 == vb->depth0);
            if (vb->lb == (jl_value_t*)ivar) {
                JL_GC_POP();
                JL_GC_POP();
                return jl_bottom_type;
            }
            if ((varval || ilb == (jl_value_t*)vb->var) &&
                is_circular_innervar(btemp, vb->lb, allvars, checked, vcount)) {
                ilb = jl_bottom_type;
                set_ivar_slot(btemp, btemp->lb, ilb);
            }
            else if (varval) {
                substitute = 1;
            }
            else if (ilb == (jl_value_t*)vb->var) {
                set_ivar_slot(btemp, btemp->lb, vb->lb);
            }
            else {
                innerflag |= 1;
            }
        }
        if (jl_has_typevar(iub, vb->var)) {
            assert(btemp->root->var == ivar || bdepth0 == vb->depth0);
            if (vb->ub == (jl_value_t*)ivar) {
                set_ivar_slot(btemp, btemp->ub, omit_bad_union(iub, vb->var));
                if (*btemp->ub == jl_bottom_type && *btemp->ub != *btemp->lb) {
                    JL_GC_POP();
                    JL_GC_POP();
                    return jl_bottom_type;
                }
            }
            if ((varval || iub == (jl_value_t*)vb->var) &&
                is_circular_innervar(btemp, vb->ub, allvars, checked, vcount)) {
                // widen `ivar <: Ref{T}` to `ivar <: (Ref{T} where T)`
                iub = jl_type_unionall(vb->var, iub);
                set_ivar_slot(btemp, btemp->ub, iub);
            }
            else if (varval) {
                substitute = 1;
            }
            else if (iub == (jl_value_t*)vb->var) {
                // TODO: this loses some constraints, such as in this test, where we replace T4<:S3 (e.g. T4==S3 since T4 only appears covariantly once) with T4<:Any
                // a = Tuple{Float64,T3,T4} where T4 where T3
                // b = Tuple{S2,Tuple{S3},S3} where S2 where S3
                // Tuple{Float64, T3, T4} where {S3, T3<:Tuple{S3}, T4<:S3}
                set_ivar_slot(btemp, btemp->ub, vb->ub);
            }
            else {
                innerflag |= 2;
            }
        }
        if (substitute && is_bottom_var((jl_value_t*)vb->var)) {
            // There is no `Tuple{Union{}}`, but `Tuple{T} where T<:Union{}` is a type. So keep the variable
            // there, as in `res` below.
            ilb = jl_substitute_var_nothrow(ilb, vb->var, varval, 1);
            set_ivar_slot(btemp, btemp->lb, ilb ? ilb : jl_type_unionall(vb->var, *btemp->lb));
            iub = jl_substitute_var_nothrow(iub, vb->var, varval, 2);
            set_ivar_slot(btemp, btemp->ub, iub ? iub : jl_type_unionall(vb->var, *btemp->ub));
        }
        else if (substitute) {
            if (jl_substitute_var_in_bounds(&ilb, &iub, vb->var, varval)) {
                set_ivar_slot(btemp, btemp->lb, ilb);
                set_ivar_slot(btemp, btemp->ub, iub);
            }
            else {
                res = jl_bottom_type;
            }
        }
        if (innerflag) {
            memset(checked, 0, vcount);
            if (bdepth0 != vb->depth0) {
                if (innerflag & 1)
                    set_ivar_slot(btemp, btemp->lb, jl_new_unionall(vb->var, ilb));
                if (innerflag & 2)
                    set_ivar_slot(btemp, btemp->ub, jl_new_unionall(vb->var, iub));
            }
            else if (btemp->root == vb ||
                     has_typevar_via_flatten_env(vb->lb, ivar, allvars, checked) ||
                     has_typevar_via_flatten_env(vb->ub, ivar, allvars, checked)) {
                // The two variables depend on each other. The upper bound can be widened to
                // `Ref{T} where T`, but `ivar >: Ref{T}` for some `T` does not imply
                // `ivar >: (Ref{T} where T)`, so the lower bound has to be dropped.
                // If it was equal to the upper bound, that one must not refer to `ivar`
                // through the bounds of `T` either, or intersection may not terminate.
                if (innerflag & 1)
                    set_ivar_slot(btemp, btemp->lb, jl_bottom_type);
                if (innerflag == 3)
                    set_ivar_slot(btemp, btemp->ub, wrap_without_bounds_on(iub, vb->var, ivar));
                else if (innerflag & 2)
                    set_ivar_slot(btemp, btemp->ub, jl_new_unionall(vb->var, iub));
            }
            else {
                assert(btemp->root != vb);
                // if our variable is T, and some outer variable has constraint S = Ref{T},
                // move the `where T` outside `where S` instead of putting it here. issue #21243.
                if (newvar != vb->var) {
                    if (innerflag & 1)
                        set_ivar_slot(btemp, btemp->lb, jl_substitute_var(ilb, vb->var, (jl_value_t*)newvar));
                    if (innerflag & 2)
                        set_ivar_slot(btemp, btemp->ub, jl_substitute_var(iub, vb->var, (jl_value_t*)newvar));
                }
                if (!wrapped)
                    pwrap = pbtemp;
                wrapped = 1;
            }
            assert((jl_value_t*)ivar != *btemp->lb);
            assert((jl_value_t*)ivar != *btemp->ub);
        }
        pbtemp = btemp;
    }

    // Insert the newvar into the (reversed) var list if needed.
    if (wrapped) {
        jl_ivarbinding_t *wrap = pwrap == NULL ? allvars : pwrap->next;
        jl_ivarbinding_t *inew = (jl_ivarbinding_t *)alloca(sizeof(jl_ivarbinding_t));
        inew->var = &newvar;
        inew->lb = &newvar->lb;
        inew->ub = &newvar->ub;
        inew->owner = (jl_value_t*)newvar;
        inew->root = wrap->root;
        inew->next = wrap;
        if (pwrap != NULL)
            pwrap->next = inew;
        else
            allvars = inew;
        vcount++;
    }

    if (icount > 0) {
        int8_t *state = (int8_t*)alloca(vcount);
        memset(state, 0, vcount);
        size_t i = 0;
        for (jl_ivarbinding_t *btemp = allvars; btemp != NULL; btemp = btemp->next, i++) {
            if (btemp->root->var != *btemp->var && state[i] == 0)
                break_circular_bounds(btemp, i, allvars, state);
        }
    }

    // Re-sort the innervar inside the (reversed) var list.
    // `jl_has_typevar` is used as the partial-ordering predicate.
    // If this is slow, we could possibly switch to a simpler graph sort, such as Tarjan's SCC.
    if (icount > 0) {
        jl_ivarbinding_t *pib1 = NULL;
#ifndef NDEBUG
        size_t sort_count = 0;
#endif
        while (1) {
            jl_ivarbinding_t *ib1 = pib1 == NULL ? allvars : pib1->next;
            if (ib1 == NULL) break;
            assert((++sort_count) <= (vcount * (vcount + 1)) >> 1);
            int lbfree = jl_has_free_typevars(*ib1->lb);
            int ubfree = jl_has_free_typevars(*ib1->ub);
            if (lbfree || ubfree) {
                int changed = 0;
                jl_ivarbinding_t *pib2 = ib1, *ib2 = ib1->next;
                while (ib2 != NULL) {
                    int isinnervar = ib2->root->var != *ib2->var;
                    if (isinnervar && ib1->root->depth0 == ib2->root->depth0 &&
                        ((lbfree && jl_has_typevar(*ib1->lb, *ib2->var)) ||
                         (ubfree && jl_has_typevar(*ib1->ub, *ib2->var)))) {
                        pib2->next = ib2->next;
                        ib2->next = ib1;
                        ib2->root = ib1->root;
                        if (pib1)
                            pib1->next = ib2;
                        else
                            allvars = ib2;
                        changed = 1;
                        break;
                    }
                    pib2 = ib2;
                    ib2 = ib2->next;
                }
                if (changed) continue;
            }
            pib1 = ib1;
        }
    }

    // Freeze the innervars' lb/ub and perform substitution if needed.
    for (jl_ivarbinding_t *btemp1 = allvars; btemp1 != NULL; btemp1 = btemp1->next) {
        ivar = *btemp1->var;
        ilb = *btemp1->lb;
        iub = *btemp1->ub;
        int isinnervar = btemp1->root->var != ivar;
        if (isinnervar && (ivar->lb != ilb || ivar->ub != iub)) {
            nivar = (jl_value_t *)jl_new_typevar(ivar->name, ilb, iub);
            if (jl_has_typevar(res, ivar))
                res = jl_substitute_var(res, ivar, nivar);
            for (jl_ivarbinding_t *btemp2 = btemp1->next; btemp2 != NULL; btemp2 = btemp2->next) {
                ilb = *btemp2->lb;
                iub = *btemp2->ub;
                if (jl_has_typevar(ilb, ivar))
                    set_ivar_slot(btemp2, btemp2->lb, jl_substitute_var(ilb, ivar, nivar));
                if (jl_has_typevar(iub, ivar))
                    set_ivar_slot(btemp2, btemp2->ub, jl_substitute_var(iub, ivar, nivar));
            }
            if (!wrapped) {
                // newvar and varval also need bounds substitution.
                int is_lb = varval == vb->lb;
                if (jl_has_typevar(vb->lb, ivar))
                    vb->lb = jl_substitute_var(vb->lb, ivar, nivar);
                if (jl_has_typevar(vb->ub, ivar))
                    vb->ub = jl_substitute_var(vb->ub, ivar, nivar);
                if (varval)
                    varval = is_lb ? vb->lb : vb->ub;
            }
            set_ivar_slot(btemp1, btemp1->var, (jl_value_t*)nivar);
        }
    }

    // Switch back the innervars' storage.
    while (1) {
        jl_ivarbinding_t *btemp = allvars;
        jl_varbinding_t *root = btemp ? btemp->root : vb;
        size_t icount = 0;
        while (btemp && btemp->root == root) {
            btemp = btemp->next;
            icount++;
        }
        if (root != vb) icount--;
        if (root->innervars != NULL) {
            jl_array_t *rinnervars = root->innervars;
            JL_GC_PROMISE_ROOTED(rinnervars);
            size_t len = jl_array_nrows(rinnervars);
            if (icount > len)
                jl_array_grow_end(rinnervars, icount - len);
            if (icount < len)
                jl_array_del_end(rinnervars, len - icount);
        }
        else if (icount > 0) {
            root->innervars = jl_alloc_array_1d(jl_array_any_type, icount);
        }
        btemp = allvars;
        for (size_t i = icount; i > 0; i--) {
            jl_array_ptr_set(root->innervars, i - 1, (jl_value_t*)*btemp->var);
            btemp = btemp->next;
        }
        if (root == vb) break;
        assert(*btemp->var == root->var);
        allvars = btemp->next;
        assert(allvars == NULL || allvars->root != root);
    }
    JL_GC_POP();

    // if `v` still occurs, re-wrap body in `UnionAll v` or eliminate the UnionAll
    if (jl_has_typevar(res, vb->var)) {
        if (varval) {
            // you can construct `T{x} where x` even if T's parameter is actually
            // limited. in that case we might get an invalid instantiation here.
            iub = res;
            res = jl_substitute_var_nothrow(res, vb->var, varval, 2);
            // simplify chains of UnionAlls where bounds become equal
            while (res != NULL && jl_is_unionall(res) && bounds_pin_var(((jl_unionall_t*)res)->var->lb,
                                                         ((jl_unionall_t*)res)->var->ub)) {
                jl_unionall_t * ures = (jl_unionall_t *)res;
                res = jl_substitute_var_nothrow(ures->body, ures->var, ures->var->lb, 2);
            }
            // There is no `Tuple{Union{}}`, but `Tuple{T} where T<:Union{}` is a type. So keep the
            // variable if it was declared like this.
            if (res == NULL)
                res = is_bottom_var((jl_value_t*)vb->var) ? jl_type_unionall(vb->var, iub) : jl_bottom_type;
        }
        else {
            // re-fresh newvar if bounds changed. If wrapped, this was done with the other
            // innervars.
            if (!wrapped)
                newvar = var_for_result(newvar, vb);
            if (newvar != vb->var)
                res = jl_substitute_var(res, vb->var, (jl_value_t*)newvar);
            varval = (jl_value_t*)newvar;
            if (!wrapped)
                res = jl_type_unionall((jl_tvar_t*)newvar, res);
        }
    }

    if (vb->innervars != NULL) {
        for (size_t i = 0; i < jl_array_nrows(vb->innervars); i++) {
            jl_tvar_t *var = (jl_tvar_t*)jl_array_ptr_ref(vb->innervars, i);
            res = jl_type_unionall(var, res);
        }
    }

    JL_GC_POP();
    return res;
}

// If the closed type `t` is another spelling of a concrete type, return that one, else NULL.
// In that case `t` is equal to its instance with all variables at their upper bounds.
static jl_value_t *concrete_spelling(jl_value_t *t) JL_CANSAFEPOINT
{
    if (!jl_is_unionall(t) || jl_has_free_typevars(t))
        return NULL;
    jl_value_t *c = t;
    JL_GC_PUSH1(&c);
    while (c != NULL && jl_is_unionall(c)) {
        jl_unionall_t *u = (jl_unionall_t*)c;
        c = jl_substitute_var_nothrow(u->body, u->var, u->var->ub, 2);
    }
    if (c != NULL && !(is_leaf_bound(c) && jl_types_equal(c, t)))
        c = NULL;
    JL_GC_POP();
    return c;
}

static jl_value_t *intersect_unionall_(jl_value_t *t, jl_unionall_t *u, jl_stenv_t *e, int8_t R, jl_param_pos_t param, jl_varbinding_t *vb) JL_CANSAFEPOINT
{
    if (e->gave_up)
        return t;
    jl_varbinding_t *btemp = e->vars;
    int envsize = 0;
    while (btemp != NULL) {
        envsize++;
        if (envsize > 120) {
            vb->limited = 1;
            return t;
        }
        btemp = btemp->prev;
    }
    u = unalias_unionall(u, e);
    JL_GC_PUSH1(&u);
    if (may_capture_free_var(t, u->var, e))
        u = jl_rename_unionall(u);
    vb->var = u->var;
    vb->ua = u;
    e->vars = vb;
    jl_value_t *res;
    if (R) {
        e->envidx++;
        res = intersect(t, u->body, e, param);
        e->envidx--;
    }
    else {
        res = intersect(u->body, t, e, param);
    }
    vb->concrete |= (cov_count(vb) > 1 && is_leaf_typevar(u->var) &&
                     !vb->body_occurs_inv);

    // handle the "diagonal dispatch" rule, which says that a type var occurring more
    // than once, and only in covariant position, is constrained to concrete types. E.g.
    //  ( Tuple{Int, Int}    <: Tuple{T, T} where T) but
    // !( Tuple{Int, String} <: Tuple{T, T} where T)
    // Then check concreteness by checking that the lower bound is not an abstract type.
    if (res != jl_bottom_type && vb->concrete) {
        if (jl_is_typevar(vb->lb)) {
        }
        else if (!is_leaf_bound(vb->lb)) {
            // in the existential direction a `Type{X}` member of the bound
            // stands for its (nonempty) tag-homogeneous slice, so check the
            // tag-widened bound before rejecting (see `widen_Type_if_concrete`)
            jl_value_t *wlb = widen_Type_if_concrete(vb->lb, e, NULL, 1);
            if (!is_leaf_bound(wlb)) {
                // the bound can come from `Type{<:T}` in another spelling than from `x::T`
                JL_GC_PUSH1(&res);
                jl_value_t *c = concrete_spelling(vb->lb);
                JL_GC_POP();
                if (c == NULL) {
                    res = jl_bottom_type;
                }
                else {
                    if (vb->ub == vb->lb)
                        vb->ub = c;
                    vb->lb = c;
                }
            }
        }
    }

    // Propagate "deeper-popped tvar leaks into outer bounds" taint upward.
    // See the matching block in `subtype_unionall`.
    for (jl_varbinding_t *btemp = vb->prev; btemp; btemp = btemp->prev) {
        if ((vb->depth0 > btemp->depth0 || vb->tainted_inner) &&
            (jl_has_typevar(btemp->lb, vb->var) || jl_has_typevar(btemp->ub, vb->var))) {
            btemp->tainted_inner = 1;
        }
    }

    e->vars = vb->prev;

    if (res != jl_bottom_type) {
        if (jl_has_typevar(vb->lb, u->var)) {
            // fail on circular constraints
            res = jl_bottom_type;
        }
        else {
            JL_GC_PUSH1(&res);
            vb->ub = omit_bad_union(vb->ub, u->var);
            if (vb->ub == jl_bottom_type) {
                // `T` can still be `Union{}` if its lower bound can, such as `S` in `S<:T`.
                // `cov_count` would include the bounds of other vars. But `B<:Tuple{A}` doesn't need a value of type `A`.
                if (vb->occurs_cov || !subtype_in_env_existential(vb->lb, jl_bottom_type, e))
                    res = jl_bottom_type;
                else
                    vb->lb = jl_bottom_type;
            }
            JL_GC_POP();
        }
    }
    if (res != jl_bottom_type)
        // res is rooted by callee
        res = finish_unionall(res, vb, u, e);
    JL_GC_POP();
    return res;
}

static int always_occurs_cov(jl_value_t *v, jl_tvar_t *var, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    if (param == PARAM_INVARIANT) {
        return 0;
    }
    else if (v == (jl_value_t*)var) {
        return param == PARAM_COVARIANT;
    }
    else if (jl_is_uniontype(v)) {
        return always_occurs_cov(((jl_uniontype_t*)v)->a, var, param) &&
               always_occurs_cov(((jl_uniontype_t*)v)->b, var, param);
    }
    else if (jl_is_unionall(v)) {
        jl_unionall_t *ua = (jl_unionall_t*)v;
        return ua->var != var && always_occurs_cov(ua->body, var, param);
    }
    else if (jl_is_vararg(v)) {
        jl_vararg_t *vm = (jl_vararg_t*)v;
        return vm->T && always_occurs_cov(vm->T, var, param);
    }
    else if (jl_is_some_Type(v)) {
        return always_occurs_cov(jl_some_Type_T(v), var, PARAM_INVARIANT);
    }
    else if (jl_is_datatype(v)) {
        jl_param_pos_t nparam = jl_is_tuple_type(v) ? PARAM_COVARIANT : param;
        for (size_t i = 0; i < jl_nparams(v); i++) {
            if (always_occurs_cov(jl_tparam(v, i), var, nparam))
                return 1;
        }
    }
    return 0;
}

// does `var` occur in the upper bound of a binder nested in `v`?
static int var_occurs_in_inner_ub_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *var) JL_NOTSAFEPOINT
{
    if (v == (jl_value_t*)var)
        return (pos & JL_WALK_UB) != 0;
    if (jl_is_unionall(v) && ((jl_unionall_t*)v)->var == (jl_tvar_t*)var)
        return -1; // shadowed
    // conservative for internal nodes (TypeApp, Intersect)
    if (jl_is_typeapp(v) || jl_is_intersecttype(v))
        return jl_has_typevar(v, (jl_tvar_t*)var) ? 1 : -1;
    if (jl_is_known_closed(v))
        return -1;
    return 0;
}

JL_TYPE_WALKER(var_occurs_in_inner_ub, var_occurs_in_inner_ub_visit)

static int var_occurs_in_inner_bound_visit(jl_value_t *v, int pos, jl_typeenv_t *binders, void *var) JL_NOTSAFEPOINT
{
    if (v == (jl_value_t*)var)
        return (pos & (JL_WALK_UB | JL_WALK_LB)) != 0;
    return var_occurs_in_inner_ub_visit(v, pos, binders, var);
}

JL_TYPE_WALKER(var_occurs_in_inner_bound, var_occurs_in_inner_bound_visit)

// does another variable have `vb->var` in one of its bounds?
static int occurs_in_other_bound(jl_varbinding_t *vb) JL_NOTSAFEPOINT
{
    return var_occurs_in_inner_bound(vb->ua->body, 0, NULL, vb->ua->var);
}

static int never_occurs_in_inside_ub(jl_value_t *v, jl_tvar_t *var) JL_NOTSAFEPOINT
{
    return !var_occurs_in_inner_ub(v, 0, NULL, var);
}

// Setting constraintkind=1 for a covariant var is valid when it always occurs
// covariantly and never in a triangular position (inside an inner binder's
// upper bound); memoized in `u->flags` for the common covariant context
static int unionall_always_cov(jl_unionall_t *u, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    if (param != PARAM_COVARIANT)
        return always_occurs_cov(u->body, u->var, param) && never_occurs_in_inside_ub(u->body, u->var);
    int r = jl_unionall_flag(u, JL_UNIONALL_ALWAYSCOV_KNOWN, JL_UNIONALL_ALWAYSCOV);
    if (r >= 0)
        return r;
    return jl_unionall_set_flag(u, JL_UNIONALL_ALWAYSCOV_KNOWN, JL_UNIONALL_ALWAYSCOV,
                                always_occurs_cov(u->body, u->var, PARAM_COVARIANT) &&
                                never_occurs_in_inside_ub(u->body, u->var));
}

// Record what `restore_env` does not reset: how many inner variables each variable has.
static void snapshot_env_extra(jl_stenv_t *e, size_t *ninner) JL_NOTSAFEPOINT
{
    int i = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev, i++)
        ninner[i] = v->innervars ? jl_array_nrows(v->innervars) : 0;
}

// Whether every variable in `e` still has the bounds and `concrete` that `se` saved, and
// the inner variables that `snapshot_env_extra` counted.
static int env_unchanged_since(jl_stenv_t *e, jl_savedenv_t *se, const size_t *ninner) JL_NOTSAFEPOINT
{
    int nroots = 0;
    jl_value_t **roots = saved_env_roots(se, &nroots);
    if (nroots == 0)
        return e->vars == NULL;
    int i = 0;
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev, i++) {
        if (v->lb != roots[3*i] || v->ub != roots[3*i + 1] || (jl_value_t*)v->innervars != roots[3*i + 2] ||
            v->concrete != se->buf[JL_SAVEDENV_BYTES_PER_VAR*i + 9] ||
            (v->innervars ? jl_array_nrows(v->innervars) : 0) != ninner[i])
            return 0;
    }
    return 1;
}

static jl_value_t *intersect_unionall(jl_value_t *t, jl_unionall_t *u, jl_stenv_t *e, int8_t R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    jl_value_t *res = NULL;
    jl_savedenv_t se;
    int body_occurs_inv = unionall_body_occurs_inv(u);
    jl_varbinding_t vb;
    memset(&vb, 0, sizeof(vb));
    vb.var = u->var;
    vb.lb = u->var->lb;
    vb.ub = u->var->ub;
    vb.existential = R;
    vb.ua = u;
    vb.body_occurs_inv = body_occurs_inv;
    vb.depth0 = e->invdepth;
    vb.triangular = e->triangular;
    vb.prev = e->vars;
    JL_GC_PUSH4(&res, &vb.lb, &vb.ub, &vb.innervars);
    save_env(e, &se, 1);
    size_t *outer_ninner = (size_t*)alloca(current_env_length(e) * sizeof(size_t));
    snapshot_env_extra(e, outer_ninner);
    int narrowed = 0;
    int noinv = !body_occurs_inv;
    if (is_leaf_typevar(u->var) && noinv && unionall_always_cov(u, param))
        vb.constraintkind = 1;
    res = intersect_unionall_(t, u, e, R, param, &vb);
    vb.intersected = 1;
    if (vb.limited) {
        // if the environment got too big, avoid tree recursion and propagate the flag
        if (e->vars)
            e->vars->limited = 1;
    }
    else if (res != jl_bottom_type) {
        int constraint1 = vb.constraintkind;
        if (vb.concrete || vb.occurs_inv>1 || (vb.occurs_inv && cov_count(&vb)))
            vb.constraintkind = vb.concrete ? 1 : 2;
        else if (u->var->lb != jl_bottom_type)
            vb.constraintkind = 2;
        else if (cov_count(&vb) && vb.occurs < 2 && noinv && never_occurs_in_inside_ub(u->body, u->var))
            vb.constraintkind = 1;
        int reintersection = constraint1 != vb.constraintkind || vb.concrete || (vb.occurs_inv == 1 && vb.occurs > 1);
        // If only `constraintkind` changed but the first pass never consulted it and left
        // every bound as it found it, the second pass would start from the same state and
        // repeat the first. Skipping it keeps nested variables from doubling the work each (#65566).
        if (reintersection && constraint1 != vb.constraintkind && !vb.concrete &&
            !(vb.occurs_inv == 1 && vb.occurs > 1) && !vb.constraint_used && !vb.intvalued &&
            vb.max_offset == -1 && vb.innervars == NULL && !vb.pinned && !vb.widened_to_kind &&
            !vb.lb_certainty && !vb.lb_required && !vb.lb_spell &&
            vb.lb == u->var->lb && vb.ub == u->var->ub &&
            env_unchanged_since(e, &se, outer_ninner))
            reintersection = 0;
        if (reintersection) {
            if (constraint1 == 1) {
                // start with the concrete type that all positions share, if there is one
                narrowed = vb.widened_to_kind && is_leaf_bound(vb.ub);
                vb.lb = vb.var->lb;
                if (!narrowed)
                    vb.ub = vb.var->ub;
            }
            if (vb.max_offset > 0 && vb.lb == vb.ub && jl_is_typevar(vb.lb) &&
                u->var->lb == jl_bottom_type && u->var->ub == (jl_value_t*)jl_any_type) {
                // The second intersection takes the variable as the length without the first `max_offset`
                // elements. But if the first one equated it with a variable that has a value, this is the
                // whole length, so start without it. (With other bounds, `intersect` can't use an offset.)
                jl_varbinding_t *eq = lookup(e, (jl_tvar_t*)vb.lb);
                while (eq != NULL && eq->lb == eq->ub && jl_is_typevar(eq->lb))
                    eq = lookup(e, (jl_tvar_t*)eq->lb);
                if (eq != NULL && jl_is_long(eq->lb)) {
                    vb.lb = u->var->lb;
                    vb.ub = u->var->ub;
                }
            }
            restore_env(e, &se, vb.constraintkind == 1 ? 1 : 0);
            vb.occurs = vb.occurs_cov = vb.occurs_inv = vb.cov_diag = 0;
            res = intersect_unionall_(t, u, e, R, param, &vb);
        }
    }
    if (res != jl_bottom_type && vb.constraintkind == 1 && vb.widened_to_kind) {
        // a `Type` was widened to a non-concrete type during intersection
        if (cov_count(&vb) > 1) {
            // diagonal: reintersect if able to narrow across positions to a leaf bound
            // otherwise use original (possibly non-precise) bound
            if (!narrowed && is_leaf_bound(vb.ub)) {
                restore_env(e, &se, 1);
                vb.lb = vb.var->lb;
                vb.occurs = vb.occurs_cov = vb.occurs_inv = vb.cov_diag = 0;
                res = intersect_unionall_(t, u, e, R, param, &vb);
            }
        }
        else if (vb.widened_to_kind == 1) {
            // actually non-diagonal: reintersect without widening or constraint
            restore_env(e, &se, 1);
            vb.lb = vb.var->lb;
            vb.ub = vb.var->ub;
            vb.constraintkind = 0;
            vb.widened_to_kind = 0;
            vb.occurs = vb.occurs_cov = vb.occurs_inv = vb.cov_diag = 0;
            res = intersect_unionall_(t, u, e, R, param, &vb);
        }
    }
    free_env(&se);
    JL_GC_POP();
    return res;
}

static jl_value_t *intersect_invariant(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT;

// check n = (length of vararg type v)
static int intersect_vararg_length(jl_value_t *v, ssize_t n, jl_stenv_t *e, int8_t R) JL_CANSAFEPOINT
{
    jl_value_t *N = jl_unwrap_vararg_num(v);
    // only do the check if N is free in the tuple type's last parameter
    if (N && jl_is_typevar(N)) {
        jl_value_t *len = jl_box_long(n);
        JL_GC_PUSH1(&len);
        jl_value_t *il = R ? intersect_invariant(len, N, e) : intersect_invariant(N, len, e);
        JL_GC_POP();
        if (il == NULL || il == jl_bottom_type)
            return 0;
    }
    return 1;
}

// Set the length `N` of a Vararg to `n`. Return 0 if `N` already has another value.
static int set_vararg_length(jl_varbinding_t *N, ssize_t n, jl_stenv_t *e) JL_CANSAFEPOINT
{
    assert(e->Loffset == 0);
    // Leave a length open if its bound is another variable: a variable below the length would get the
    // value as its own bound. The result is wider then.
    if (!jl_has_free_typevars(N->ub) &&
        set_var_to_const(N, jl_box_long(n), e, 0, PARAM_INVARIANT) != jl_bottom_type)
        return 1;
    // `N` can also be equal to another variable, or have one as a bound, as in `N<:S`
    while (N != NULL && N->lb == N->ub && jl_is_typevar(N->lb))
        N = lookup(e, (jl_tvar_t*)N->lb);
    return N == NULL || !jl_is_long(N->lb) || jl_unbox_long(N->lb) == n;
}

static int equal_in_env_existential(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    jl_savedenv_t se;
    save_env(e, &se, 1);
    int eq = subtype_in_env_existential(x, y, e);
    if (eq) {
        restore_env(e, &se, 1);
        flip_offset(e);
        eq = subtype_in_env_existential(y, x, e);
        flip_offset(e);
    }
    restore_env(e, &se, 1);
    free_env(&se);
    return eq;
}

static jl_value_t *intersect_varargs(jl_vararg_t *vmx, jl_vararg_t *vmy, ssize_t offset, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    // Vararg: covariant in first parameter, invariant in second
    jl_value_t *xp1=jl_unwrap_vararg(vmx), *xp2=jl_unwrap_vararg_num(vmx),
                *yp1=jl_unwrap_vararg(vmy), *yp2=jl_unwrap_vararg_num(vmy);
    unsigned nchoices = e->nchoices;
    jl_value_t *i2=NULL, *ii = intersect(xp1, yp1, e, param == PARAM_NONE ? PARAM_COVARIANT : param);
    // in Vararg{T1} <: Vararg{T2}, need to check subtype twice to
    // simulate the possibility of multiple arguments, which is needed
    // to implement the diagonal rule correctly. This includes the Varargs
    // in T1 and T2, so doing it again for them would only take exponential time,
    // unless there was a choice: two arguments of the same inner Vararg can be of
    // different members of a union, and each of the two calls only takes one. If
    // Varargs were taken as empty, their lengths are known the second time.
    if (ii != jl_bottom_type && (e->vararg_elements == 1 || e->nchoices != nchoices)) {
        int i = 0;
        int8_t *occurs = (int8_t*)alloca(2 * current_env_length(e));
        for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev) {
            occurs[i++] = v->occurs;
            occurs[i++] = v->occurs_inv;
        }
        ii = intersect(xp1, yp1, e, PARAM_COVARIANT);
        // Without a choice, the lengths in T1 and T2 are the same ones as before. If they were
        // counted twice, `intersect_unionall` would repeat the intersection for each of them.
        i = 0;
        for (jl_varbinding_t *v = e->vars; v != NULL && e->nchoices == nchoices; v = v->prev, i += 2) {
            if (v->intvalued) {
                v->occurs = occurs[i];
                v->occurs_inv = occurs[i + 1];
            }
        }
    }
    if (ii == jl_bottom_type)
        return jl_bottom_type;
    // In an invariant parameter, both tuples have to be the same type. If the element types can't be
    // equal, the Varargs have to be empty. As in `subtype`, `Tuple{Vararg{T}}` is not taken as the
    // type `Tuple{}` there, so a Vararg without a length is not empty.
    if (param == PARAM_INVARIANT && xp2 && yp2) {
        e->nonempty_varargs = 1;
        if (e->empty_varargs) {
            JL_GC_PUSH1(&ii);
            if (!equal_in_env_existential(xp1, yp1, e))
                ii = jl_bottom_type;
            JL_GC_POP();
            if (ii == jl_bottom_type)
                return jl_bottom_type;
        }
    }
    if (!xp2 && !yp2) {
        if (obviously_egal(xp1, ii))
            ii = (jl_value_t*)vmx;
        else if (obviously_egal(yp1, ii))
            ii = (jl_value_t*)vmy;
        else {
            JL_GC_PUSH1(&ii);
            ii = (jl_value_t*)jl_wrap_vararg(ii, NULL, 1, 0);
            JL_GC_POP();
        }
        return ii;
    }
    JL_GC_PUSH2(&ii, &i2);
    assert(e->Loffset == 0);
    e->Loffset = offset;
    jl_varbinding_t *xb = NULL, *yb = NULL;
    int8_t max_offsetx = 0, max_offsety = 0;
    if (xp2) {
        assert(jl_is_typevar(xp2));
        xb = lookup(e, (jl_tvar_t*)xp2);
        if (xb) xb->intvalued = 1;
        if (xb) max_offsetx = xb->max_offset;
        if (!yp2)
            i2 = bound_var_below((jl_tvar_t*)xp2, xb, e, 0);
    }
    if (yp2) {
        assert(jl_is_typevar(yp2));
        yb = lookup(e, (jl_tvar_t*)yp2);
        if (yb) yb->intvalued = 1;
        if (yb) max_offsety = yb->max_offset;
        if (!xp2)
            i2 = bound_var_below((jl_tvar_t*)yp2, yb, e, 1);
    }
    if (xp2 && yp2) {
        // Vararg{T,N} <: Vararg{T2,N2}; equate N and N2
        i2 = intersect_invariant(xp2, yp2, e);
        if (i2 == NULL || i2 == jl_bottom_type || (jl_is_long(i2) && jl_unbox_long(i2) < 0) ||
            !((jl_is_typevar(i2) && is_length_bounds(((jl_tvar_t*)i2)->lb, ((jl_tvar_t*)i2)->ub)) ||
              jl_is_long(i2))) {
            i2 = jl_bottom_type;
        }
    }
    assert(e->Loffset == offset);
    e->Loffset = 0;
    if (i2 == jl_bottom_type) {
        ii = (jl_value_t*)jl_bottom_type;
    }
    else {
        if (xb && !xb->intersected) {
            xb->max_offset = max_offsetx;
            if (offset > xb->max_offset && xb->max_offset >= 0)
                xb->max_offset = offset > 32 ? 32 : offset;
        }
        if (yb && !yb->intersected) {
            yb->max_offset = max_offsety;
            if (-offset > yb->max_offset && yb->max_offset >= 0)
                yb->max_offset = -offset > 32 ? 32 : -offset;
        }
        if (xp2 && obviously_egal(xp1, ii) && obviously_egal(xp2, i2))
            ii = (jl_value_t*)vmx;
        else if (yp2 && obviously_egal(yp1, ii) && obviously_egal(yp2, i2))
            ii = (jl_value_t*)vmy;
        else
            ii = (jl_value_t*)jl_wrap_vararg(ii, i2, 1, 0);
    }
    JL_GC_POP();
    return ii;
}


typedef struct {
    jl_tvar_t *var;
    jl_value_t *x, *y; // two `Vararg`s
    int seen;          // how many of them were found
} var_beyond_varargs_t;

static int var_occurs_beyond_varargs_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *ctx) JL_NOTSAFEPOINT
{
    var_beyond_varargs_t *c = (var_beyond_varargs_t*)ctx;
    if (t == (jl_value_t*)c->var)
        return 1;
    if (t == c->x || t == c->y)
        return c->seen++ ? 0 : -1; // the same object can also be in another tuple
    return jl_is_known_closed(t) ? -1 : 0;
}

JL_TYPE_WALKER(var_occurs_beyond_varargs, var_occurs_beyond_varargs_visit)

// Did the elements of the `Vararg`s `x` and `y` change a bound of a variable that also occurs in another place? `se` is
// the environment from before. Lengths don't count, since they also have to match if there are no elements.
static int elements_restrict_var(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_savedenv_t *se) JL_NOTSAFEPOINT
{
    int nroots = 0;
    jl_value_t **roots = saved_env_roots(se, &nroots);
    for (jl_varbinding_t *v = e->vars; v != NULL; v = v->prev, roots += 3) { // lb, ub, innervars
        var_beyond_varargs_t c = { v->var, x, y, 0 };
        if (!v->intvalued && !(obviously_egal(v->lb, roots[0]) && obviously_egal(v->ub, roots[1])) &&
            var_occurs_beyond_varargs(v->ua->body, 0, NULL, &c))
            return 1;
    }
    return 0;
}

static jl_value_t *intersect_tuple(jl_datatype_t *xd, jl_datatype_t *yd, jl_stenv_t *e, jl_param_pos_t param) JL_CANSAFEPOINT
{
    size_t lx = jl_nparams(xd), ly = jl_nparams(yd);
    size_t llx = lx, lly = ly;
    if (lx == 0 && ly == 0)
        return (jl_value_t*)yd;
    int vx=0, vy=0;
    jl_vararg_kind_t vvx = lx > 0 ? jl_vararg_kind(jl_tparam(xd, lx-1)) : JL_VARARG_NONE;
    jl_vararg_kind_t vvy = ly > 0 ? jl_vararg_kind(jl_tparam(yd, ly-1)) : JL_VARARG_NONE;
    if (vvx == JL_VARARG_INT)
        llx += jl_unbox_long(jl_unwrap_vararg_num((jl_vararg_t *)jl_tparam(xd, lx-1))) - 1;
    if (vvy == JL_VARARG_INT)
        lly += jl_unbox_long(jl_unwrap_vararg_num((jl_vararg_t *)jl_tparam(yd, ly-1))) - 1;
    if (vvx == JL_VARARG_BOUND && (vvy == JL_VARARG_BOUND || vvy == JL_VARARG_UNBOUND)) {
        jl_value_t *xlen = jl_unwrap_vararg_num((jl_vararg_t*)jl_tparam(xd, lx-1));
        assert(xlen && jl_is_typevar(xlen));
        jl_varbinding_t *xb = lookup(e, (jl_tvar_t*)xlen);
        if (xb && xb->intersected && xb->max_offset > 0) {
            assert(xb->max_offset <= 32);
            llx += xb->max_offset;
        }
    }
    if (vvy == JL_VARARG_BOUND && (vvx == JL_VARARG_BOUND || vvx == JL_VARARG_UNBOUND)) {
        jl_value_t *ylen = jl_unwrap_vararg_num((jl_vararg_t*)jl_tparam(yd, ly-1));
        assert(ylen && jl_is_typevar(ylen));
        jl_varbinding_t *yb = lookup(e, (jl_tvar_t*)ylen);
        if (yb && yb->intersected && yb->max_offset > 0) {
            assert(yb->max_offset <= 32);
            lly += yb->max_offset;
        }
    }

    if ((vvx == JL_VARARG_NONE || vvx == JL_VARARG_INT) &&
        (vvy == JL_VARARG_NONE || vvy == JL_VARARG_INT)) {
        if (llx != lly)
            return jl_bottom_type;
    }

    size_t np = llx > lly ? llx : lly;
    jl_value_t *res = NULL;
    jl_svec_t *p = NULL;
    jl_value_t **params;
    jl_value_t **roots;
    JL_GC_PUSHARGS(roots, np < 64 ? np : 1);
    if (np < 64) {
        params = roots;
    }
    else {
        p = jl_alloc_svec(np);
        roots[0] = (jl_value_t*)p;
        params = jl_svec_data(p);
    }
    size_t i=0, j=0;
    jl_value_t *xi, *yi;
    int isx = 1, isy = 1; // try to reuse the object x or y as res whenever we can (e.g. when it is the supertype) instead of allocating a copy
    while (1) {
        vx = vy = 0;
        xi = i < llx ? jl_tparam(xd, i < lx ? i : lx - 1) : NULL;
        yi = j < lly ? jl_tparam(yd, j < ly ? j : ly - 1) : NULL;
        if (xi == NULL && yi == NULL) {
            assert(i == j && i == np);
            break;
        }
        if (xi && jl_is_vararg(xi)) vx = vvx == JL_VARARG_UNBOUND || (vvx == JL_VARARG_BOUND && i == llx - 1);
        if (yi && jl_is_vararg(yi)) vy = vvy == JL_VARARG_UNBOUND || (vvy == JL_VARARG_BOUND && j == lly - 1);
        if (xi == NULL || yi == NULL) {
            if (vx && intersect_vararg_length(xi, lly+1-llx, e, 0)) {
                np = j;
                p = NULL;
            }
            else if (vy && intersect_vararg_length(yi, llx+1-lly, e, 1)) {
                np = i;
                p = NULL;
            }
            else {
                res = jl_bottom_type;
            }
            break;
        }
        jl_value_t *ii = NULL;
        if (vx && vy) {
            jl_savedenv_t se;
            save_env(e, &se, 1);
            int8_t optional = e->optional_element;
            // In an invariant parameter, both tuples have to be equal. If neither Vararg has a length,
            // they aren't `Tuple{}` then (except for elements of type `Union{}`).
            if (param != PARAM_INVARIANT || vvx == JL_VARARG_BOUND || vvy == JL_VARARG_BOUND)
                e->optional_element = 1;
            e->vararg_elements++;
            int save_optional = e->optional;
            e->optional = 1;
            ii = intersect_varargs((jl_vararg_t*)xi,
                                   (jl_vararg_t*)yi,
                                   lly - llx, // xi's offset: {A^n...,Vararg{T,N}} ∩ {Vararg{S,M}}
                                            // {(A∩S)^n...,Vararg{T∩S,N}} plus N = M-n
                                   e,
                                   param);
            e->vararg_elements--;
            e->optional = save_optional;
            e->optional_element = optional;
            // There can also be no elements, and then they don't restrict any variable. That's another choice, like the member of
            // a union. As a parameter, both tuple types have to be equal, so this is only possible if both have a length. Within a
            // union that is a parameter, both results would end up in the same type.
            if (ii == jl_bottom_type) {
                e->disjoint_varargs |= param == PARAM_NONE;
            }
            else if (!e->in_param_union && (param != PARAM_INVARIANT || (vvx == JL_VARARG_BOUND && vvy == JL_VARARG_BOUND)) &&
                     elements_restrict_var(xi, yi, e, &se)) {
                e->nchoices++; // see `intersect_varargs`
                if (pick_union_decision(e, 1))
                    ii = jl_bottom_type;
            }
            if (ii == jl_bottom_type) {
                // Drop the bounds, but not the choices of union members: the next parameter would
                // use the same ones again, and some combinations would never be tried.
                int16_t rdepth = e->Runions.depth;
                restore_env(e, &se, 1);
                e->Runions.depth = rdepth;
            }
            free_env(&se);
        }
        else {
            ii = intersect(jl_is_vararg(xi) ? jl_unwrap_vararg(xi) : xi,
                           jl_is_vararg(yi) ? jl_unwrap_vararg(yi) : yi,
                           e,
                           param == PARAM_NONE ? PARAM_COVARIANT : param);
        }
        if (ii == jl_bottom_type) {
            if (vx && vy) {
                jl_varbinding_t *xb=NULL, *yb=NULL;
                jl_value_t *xlen = jl_unwrap_vararg_num(xi);
                assert(xlen == NULL || jl_is_typevar(xlen));
                if (xlen) xb = lookup(e, (jl_tvar_t*)xlen);
                jl_value_t *ylen = jl_unwrap_vararg_num(yi);
                assert(ylen == NULL || jl_is_typevar(ylen));
                if (ylen) yb = lookup(e, (jl_tvar_t*)ylen);
                int len = i > j ? i : j;
                if ((xb && !set_vararg_length(xb, len-llx+1, e)) ||
                    (yb && !set_vararg_length(yb, len-lly+1, e))) {
                    res = jl_bottom_type;
                }
                else {
                    e->nchoices++;
                    np = len;
                    p = NULL;
                }
            }
            else {
                res = jl_bottom_type;
            }
            break;
        }
        isx = isx && ii == xi;
        isy = isy && ii == yi;
        if (p)
            jl_svecset(p, (i > j ? i : j), ii);
        else
            params[i > j ? i : j] = ii;
        if (vx && vy)
            break;
        if (!vx) i++;
        if (!vy) j++;
    }
    // TODO: handle Vararg with explicit integer length parameter
    if (res == NULL) {
        assert(!p || np == jl_svec_len(p));
        isx = isx && lx == np;
        isy = isy && ly == np;
        if (!isx && !isy) {
            // do a more careful check now for equivalence
            if (lx == np) {
                isx = 1;
                for (i = 0; i < np; i++)
                    isx = isx && obviously_egal(params[i], jl_tparam(xd, i));
            }
            if (!isx && ly == np) {
                isy = 1;
                for (i = 0; i < np; i++)
                    isy = isy && obviously_egal(params[i], jl_tparam(yd, i));
            }
        }
        if (isx)
            res = (jl_value_t*)xd;
        else if (isy)
            res = (jl_value_t*)yd;
        else if (p)
            res = jl_apply_tuple_type(p, 1);
        else
            res = jl_apply_tuple_type_v(params, np);
    }
    JL_GC_POP();
    return res;
}

static void flip_vars(jl_stenv_t *e)
{
    jl_varbinding_t *btemp = e->vars;
    while (btemp != NULL) {
        btemp->existential = !btemp->existential;
        btemp = btemp->prev;
    }
}

// intersection where xd nominally inherits from yd
static jl_value_t *intersect_sub_datatype(jl_datatype_t *xd, jl_datatype_t *yd, jl_stenv_t *e, int R, jl_param_pos_t param) JL_CANSAFEPOINT
{
    // attempt to populate additional constraints into `e`
    // if that attempt fails, then return bottom
    // otherwise return xd (finish_unionall will later handle propagating those constraints)
    assert(e->Loffset == 0);
    jl_datatype_t *xdsuper = jl_get_super(xd);
    if (xdsuper == NULL)
        return jl_bottom_type; // definition in progress
    jl_value_t *isuper = R ? intersect((jl_value_t*)yd, (jl_value_t*)xdsuper, e, param) :
                             intersect((jl_value_t*)xdsuper, (jl_value_t*)yd, e, param);
    if (isuper == jl_bottom_type)
        return jl_bottom_type;
    return (jl_value_t*)xd;
}

static jl_value_t *intersect_invariant_(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_CANSAFEPOINT
{
    if (e->Loffset == 0 && !jl_has_free_typevars(x) && !jl_has_free_typevars(y)) {
        return (jl_subtype(x,y) && jl_subtype(y,x)) ? y : NULL;
    }
    e->invdepth++;
    jl_value_t *ii = intersect(x, y, e, PARAM_INVARIANT);
    e->invdepth--;
    if (jl_is_typevar(x) && jl_is_typevar(y) && jl_is_typevar(ii))
        return ii; // skip the following check due to possible circular constraints.
    if (ii == jl_bottom_type) {
        if (!subtype_in_env(x, jl_bottom_type, e))
            return NULL;
        flip_vars(e); flip_offset(e);
        if (!subtype_in_env(y, jl_bottom_type, e)) {
            flip_vars(e); flip_offset(e);
            return NULL;
        }
        flip_vars(e); flip_offset(e);
        return jl_bottom_type;
    }
    JL_GC_PUSH1(&ii);
    if (!equal_in_env_existential(x, y, e))
        ii = NULL;
    if (ii != NULL && e->Loffset == 0 && !e->in_bound && !jl_has_free_typevars(ii)) {
        // `x` and `y` can be equal, so if one of them has no free variables, the intersection can
        // only be that type. Keep an `ii` with free variables: this could be the only invariant
        // occurrence of one of them, without which the diagonal rule could apply to it. The bound of
        // a variable can be narrower than it should be after an earlier intersection. Then `x` or `y`
        // isn't the only type that is possible.
        if (!jl_has_free_typevars(x))
            ii = x;
        else if (!jl_has_free_typevars(y))
            ii = y;
    }
    JL_GC_POP();
    return ii;
}

// Return NULL if `x` and `y` can't be equal
static jl_value_t *intersect_invariant(jl_value_t *x, jl_value_t *y, jl_stenv_t *e)
{
    if (e->empty_varargs || !jl_is_tuple_type(jl_unwrap_unionall(x)) || !jl_is_tuple_type(jl_unwrap_unionall(y)))
        return intersect_invariant_(x, y, e);
    int8_t nonempty = e->nonempty_varargs;
    jl_savedenv_t se;
    save_env(e, &se, 1);
    e->nonempty_varargs = 0;
    jl_value_t *ii = intersect_invariant_(x, y, e);
    if (ii == NULL && e->nonempty_varargs) {
        // Only do this now, since `<:` can also miss that the elements of Varargs can be equal
        restore_env(e, &se, 1);
        e->empty_varargs = 1;
        ii = intersect_invariant_(x, y, e);
        e->empty_varargs = 0;
    }
    e->nonempty_varargs |= nonempty;
    free_env(&se);
    return ii;
}

// intersection where x == Type{...} and y is not
static jl_value_t *intersect_type_type(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int8_t R) JL_CANSAFEPOINT
{
    assert(e->Loffset == 0);
    // fast path: every member of a `Type{T}` is a type
    if (y == (jl_value_t*)jl_anytype_type || y == (jl_value_t*)jl_any_type)
        return x;
    jl_value_t *p0 = typeeq_unpin_tvar(jl_typeeq_T(x));
    if (!jl_is_typevar(p0)) {
        // a dispatch key for one specific open type object (dangling free
        // typevars, see `typeeq_vars_bound_in_env`) is pinned to its type tag
        if (typeeq_is_dangling_key(p0, e, NULL))
            return (jl_typeof(p0) == y) ? x : jl_bottom_type;
        // `Type{T}`'s members can carry any type tag in the kind mask, so the
        // intersection with `y` (a kind or a kind's supertype) is nonempty
        // whenever some kind in the mask lies in `y`. `Type{T}` itself is the
        // best expressible bound for the members with that tag (e.g. the
        // `Vector{S} where Int<:S<:Int` member of `Type{Vector{Int}} ∩ UnionAll`).
        return typeeq_mask_meets(typeeq_kind_mask(p0), y) ? x : jl_bottom_type;
    }
    if (!is_kind_or_anytype(y)) return jl_bottom_type;
    if (y == (jl_value_t*)jl_typeofbottom_type && ((jl_tvar_t*)p0)->lb == jl_bottom_type)
        return (jl_value_t*)jl_wrap_Type(jl_bottom_type);
    if (((jl_tvar_t*)p0)->ub == (jl_value_t*)jl_any_type)
        return y;
    return x;
    /*
    jl_value_t *ii = R ? intersect_invariant(y, jl_tparam0(x), e) : intersect_invariant(jl_tparam0(x), y, e);
    // NOTE: we cannot express e.g. DataType ∩ (UnionAll T<:Integer Type{T}), so returning `x`
    // here is a conservative over-estimate.
    if (ii == NULL || ii == jl_bottom_type) return x;
    if (ii == y) return ii;
    return (jl_value_t*)jl_wrap_Type(ii);
    */
}

// cmp <= 0: is x already <= y in this environment
// cmp >= 0: is x already >= y in this environment
static int compareto_var(jl_value_t *x, jl_tvar_t *y, jl_stenv_t *e, int cmp) JL_NOTSAFEPOINT
{
    if (x == (jl_value_t*)y)
        return 1;
    if (!jl_is_typevar(x))
        return 0;
    int innervar = 0;
    jl_varbinding_t *xv = lookup_binding(e, (jl_tvar_t*)x, &innervar);
    if (xv == NULL && !innervar)
        return 0;
    int ans = 1;
    if (cmp <= 0)
        ans &= compareto_var(xv ? xv->ub : ((jl_tvar_t*)x)->ub, y, e, cmp);
    if (cmp >= 0)
        ans &= compareto_var(xv ? xv->lb : ((jl_tvar_t*)x)->lb, y, e, cmp);
    return ans;
}

// Check whether the environment already asserts x <: y via recorded bounds.
// This is used to avoid adding redundant constraints that lead to cycles.
// Note this is a semi-predicate: 1 => is a subtype, 0 => unknown
static int subtype_by_bounds(jl_value_t *x, jl_value_t *y, jl_stenv_t *e) JL_NOTSAFEPOINT
{
    if (!jl_is_typevar(x) || !jl_is_typevar(y))
        return 0;
    return compareto_var(x, (jl_tvar_t*)y, e, -1) || compareto_var(y, (jl_tvar_t*)x, e, 1);
}

static int intersect_var_ccheck_in_env(jl_value_t *xlb, jl_value_t *xub, jl_value_t *ylb, jl_value_t *yub, jl_stenv_t *e, int flip)
{
    int easy_check1 = xlb == jl_bottom_type ||
                      yub == (jl_value_t *)jl_any_type ||
                      (e->Loffset == 0 && obviously_in_union(yub, xlb));
    int easy_check2 = ylb == jl_bottom_type ||
                      xub == (jl_value_t *)jl_any_type ||
                      (e->Loffset == 0 && obviously_in_union(xub, ylb));
    int nofree1 = 0, nofree2 = 0;
    if (!easy_check1) {
        nofree1 = !jl_has_free_typevars(xlb) && !jl_has_free_typevars(yub);
        if (nofree1 && e->Loffset == 0) {
            easy_check1 = jl_subtype(xlb, yub);
            if (!easy_check1)
                return 0;
        }
    }
    if (!easy_check2) {
        nofree2 = !jl_has_free_typevars(ylb) && !jl_has_free_typevars(xub);
        if (nofree2 && e->Loffset == 0) {
            easy_check2 = jl_subtype(ylb, xub);
            if (!easy_check2)
                return 0;
        }
    }
    if (easy_check1 && easy_check2)
        return 1;
    int ccheck = 0;
    if ((easy_check1 || nofree1) && (easy_check2 || nofree2)) {
        jl_varbinding_t *vars = e->vars;
        e->vars = NULL;
        ccheck = easy_check1 || subtype_in_env(xlb, yub, e);
        if (ccheck && !easy_check2) {
            flip_offset(e);
            ccheck = subtype_in_env(ylb, xub, e);
            flip_offset(e);
        }
        e->vars = vars;
        return ccheck;
    }
    jl_savedenv_t se;
    save_env(e, &se, 1);
    // first try normal flip.
    if (flip) flip_vars(e);
    ccheck = easy_check1 || subtype_in_env_all(xlb, yub, e);
    if (ccheck && !easy_check2) {
        flip_offset(e);
        ccheck = subtype_in_env_all(ylb, xub, e);
        flip_offset(e);
    }
    if (flip) flip_vars(e);
    if (!ccheck) {
        // then try reverse flip.
        restore_env(e, &se, 1);
        if (!flip) flip_vars(e);
        ccheck = easy_check1 || subtype_in_env_all(xlb, yub, e);
        if (ccheck && !easy_check2) {
            flip_offset(e);
            ccheck = subtype_in_env_all(ylb, xub, e);
            flip_offset(e);
        }
        if (!flip) flip_vars(e);
    }
    if (!ccheck) {
        // then try existential.
        restore_env(e, &se, 1);
        if (easy_check1)
            ccheck = 1;
        else {
            ccheck = subtype_in_env_existential(xlb, yub, e);
            restore_env(e, &se, 1);
        }
        if (ccheck && !easy_check2) {
            flip_offset(e);
            ccheck = subtype_in_env_existential(ylb, xub, e);
            flip_offset(e);
            restore_env(e, &se, 1);
        }
    }
    if (ccheck && ((!easy_check1 && jl_has_free_typevars(xlb)) || (!easy_check2 && jl_has_free_typevars(ylb))))
        restore_env(e, &se, 1);
    free_env(&se);
    return ccheck;
}

static int has_typevar_via_env(jl_value_t *x, jl_tvar_t *t, jl_stenv_t *e)
{
    if (e->Loffset == 0) {
        jl_varbinding_t *temp = e->vars;
        while (temp != NULL) {
            if (temp->var == t)
                break;
            if (temp->lb == temp->ub &&
                temp->lb == (jl_value_t *)t &&
                jl_has_typevar(x, temp->var))
                return 1;
            temp = temp->prev;
        }
    }
    return jl_has_typevar(x, t);
}

// Check if a type variable always occurs as a parameter in a datatype. (e.g. Set{x}, Union{Set{x},Val{x}}, ...)
// `param` is 1 for an element of a tuple, and 2 inside of a parameter. With `exact`, only return 1 if a
// subtype of `t` that is equal to `var` would have to contain itself. That isn't so for a `Vararg` that can
// be empty, or for an abstract type like `Ref{x}`: `struct S <: Ref{S} end`.
static int var_always_occurs_as_parameter(jl_value_t *t, jl_tvar_t *var, int param, int exact) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)var)
        return param != 0;
    else if (jl_is_uniontype(t)) {
        return var_always_occurs_as_parameter(((jl_uniontype_t*)t)->a, var, 0, exact) &&
               var_always_occurs_as_parameter(((jl_uniontype_t*)t)->b, var, 0, exact);
    }
    else if (jl_is_unionall(t)) {
        if (((jl_unionall_t*)t)->var == var)
            return 0;
        return var_always_occurs_as_parameter(((jl_unionall_t*)t)->body, var, param, exact);
    }
    else if (jl_is_vararg(t)) {
        jl_vararg_t *vm = (jl_vararg_t*)t;
        // Inside of a parameter, `Tuple{Vararg{x}}` always contains `x`, but `NTuple{N,x}` doesn't if `N` is 0
        if (exact && (param != 2 || vm->N != NULL))
            return 0;
        return (vm->T != NULL && var_always_occurs_as_parameter(vm->T, var, param, exact)) ||
               (vm->N != NULL && var_always_occurs_as_parameter(vm->N, var, param, exact)) ;
    }
    else if (jl_is_datatype(t)) {
        int tuple = param != 2 && jl_is_tuple_type(t);
        if (exact && param != 2 && !tuple && jl_is_abstracttype(t))
            return 0;
        for (size_t i = 0; i < jl_nparams(t); i++) {
            if (var_always_occurs_as_parameter(jl_tparam(t, i), var, tuple ? 1 : 2, exact))
                return 1;
        }
        return 0;
    }
    return 0;
}

// does `t` have a free variable that isn't one of an inner `where`?
static int outer_var_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *e) JL_NOTSAFEPOINT
{
    if (!jl_is_typevar(t))
        return jl_is_known_closed(t) ? -1 : 0;
    for (; binders != NULL; binders = binders->prev) {
        if (binders->var == (jl_tvar_t*)t)
            return -1;
    }
    jl_varbinding_t *vb = lookup((jl_stenv_t*)e, (jl_tvar_t*)t);
    return vb == NULL || !vb->triangular;
}

JL_TYPE_WALKER(has_outer_var, outer_var_visit)

// `x` and `y` are unions. If `y` has to be below `x`, split `y` first if exactly one member has variables and is
// itself a variable of an outer `where`, unless the bound `x` has such a variable, too. Then all of `x` is the
// variable's new bound, not one member of `x` at a time. What would go wrong without each condition:
// - in other than invariant positions, a `Vararg` of a union would become a union of `Vararg`s
// - with variables in several members, as in `Union{S,T}` or `Union{Ref{T},S}`, a variable could be equal to the
//   wrong member of `x`, since other arguments can decide which one it is
// - the variable of an inner `where` stands for all its values, but it would get a new bound
// - a variable of `x` would become part of the new bound. If it's in another argument, too, its own upper bound
//   can take its place there, even in an invariant parameter. If it's from an earlier round, before
//   `intersect_unionall_` renamed it, every round would add another variable to the result
static int split_lower_union_first(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param) JL_NOTSAFEPOINT
{
    if (param != PARAM_INVARIANT || e->triangular != 1)
        return 0;
    jl_value_t *var = NULL;
    while (y != NULL) {
        jl_value_t *member = jl_is_uniontype(y) ? ((jl_uniontype_t*)y)->a : y;
        if (jl_has_free_typevars(member)) {
            if (var != NULL || !jl_is_typevar(member))
                return 0;
            var = member;
        }
        y = member == y ? NULL : ((jl_uniontype_t*)y)->b;
    }
    jl_varbinding_t *vb = var == NULL ? NULL : lookup(e, (jl_tvar_t*)var);
    return vb != NULL && !vb->triangular && !has_outer_var(x, 0, NULL, e);
}

static jl_value_t *intersect(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, jl_param_pos_t param)
{
    if (x == y) return y;
    if (param == PARAM_INVARIANT && is_union_and_value(x, y))
        return jl_bottom_type;
    if (param != PARAM_INVARIANT) {
        // `Union{}` is below every type, so keep such a variable instead of returning its bound, which
        // means that there is no intersection. `Tuple{T} where T<:Union{}` has no instances, but it can
        // be a parameter.
        if (is_bottom_var(x) && (jl_is_type(y) || jl_is_typevar(y)))
            return x;
        if (is_bottom_var(y) && (jl_is_type(x) || jl_is_typevar(x)))
            return y;
    }
    if (jl_is_typevar(x)) {
        if (jl_is_typevar(y)) {
            int xinner = 0, yinner = 0;
            jl_varbinding_t *xx = lookup_binding(e, (jl_tvar_t*)x, &xinner);
            jl_varbinding_t *yy = lookup_binding(e, (jl_tvar_t*)y, &yinner);
            int xfree_singleton = xx == NULL && !xinner;
            int yfree_singleton = yy == NULL && !yinner;
            if (xfree_singleton && yfree_singleton)
                return jl_bottom_type;
            int R = 0;
            if (xx && yy && var_outside(e, (jl_tvar_t*)x, (jl_tvar_t*)y)) {
                // to preserve variable identities correctly, always accumulate bounds
                // on the outer variable, return the outer variable, and set the inner
                // variable equal to the outer variable.
                jl_value_t *temp; jl_varbinding_t *tvb;
                temp = x; x = y; y = temp;
                tvb = xx; xx = yy; yy = tvb;
                R = 1;
            }
            if (param == PARAM_INVARIANT) {
                jl_value_t *xlb = xx ? xx->lb : xinner ? ((jl_tvar_t*)x)->lb : x;
                jl_value_t *xub = xx ? xx->ub : xinner ? ((jl_tvar_t*)x)->ub : x;
                jl_value_t *ylb = yy ? yy->lb : yinner ? ((jl_tvar_t*)y)->lb : y;
                jl_value_t *yub = yy ? yy->ub : yinner ? ((jl_tvar_t*)y)->ub : y;
                if (xx && yy && xx->depth0 != yy->depth0) {
                    record_var_occurrence(xx, e, param);
                    record_var_occurrence(yy, e, param);
                    // The outer variable cannot depend on the inner variable.
                    // If the inner variable's declared bounds fix a closed type,
                    // match that type against the outer variable directly.
                    jl_value_t *lb = xx->var->lb, *ub = xx->var->ub;
                    if (!jl_has_free_typevars(lb) && !jl_has_free_typevars(ub) && jl_types_equal(lb, ub))
                        return intersect_var((jl_tvar_t*)y, lb, e, !R, param);
                    // If the inner variable occurs covariantly here, the enclosing tuples can only be
                    // equal if `y` contains all of its values. Then both are equal to its declared
                    // upper bound. (`xx->ub` can already depend on `y`.) This isn't so if it may be
                    // diagonal, since then it only has concrete values. And `y` can be anything if it
                    // may not occur at all, in an element of a Vararg.
                    if (!e->optional_element && xx->depth0 == e->invdepth && !jl_has_free_typevars(ub) &&
                        (!is_leaf_typevar(xx->var) || vb_body_occurs_inv(xx))) {
                        xx->lb = xx->ub = ub;
                        return intersect_var((jl_tvar_t*)y, ub, e, !R, param);
                    }
                    return subtype_in_env(yy->ub, yy->lb, e) ? y : jl_bottom_type;
                }
                if (xub == xlb && jl_is_typevar(xub) && xub != x) {
                    record_var_occurrence(xx, e, param);
                    if (y == xub) {
                        record_var_occurrence(yy, e, param);
                        return y;
                    }
                    if (R) flip_offset(e);
                    jl_value_t *res = intersect(xub, y, e, param);
                    if (R) flip_offset(e);
                    return res;
                }
                if (yub == ylb && jl_is_typevar(yub) && yub != y) {
                    record_var_occurrence(yy, e, param);
                    if (R) flip_offset(e);
                    jl_value_t *res = intersect(x, yub, e, param);
                    if (R) flip_offset(e);
                    return res;
                }
                record_var_occurrence(xx, e, param);
                record_var_occurrence(yy, e, param);
                int xoffset = R ? -e->Loffset : e->Loffset;
                // a variable with only the lower bound `:q` can still be `:q` or `Any`
                // (`finish_unionall` handles a length, which can't be `Any`)
                if (!jl_is_type(ylb) && !jl_is_typevar(ylb) && jl_egal(ylb, yub)) {
                    if (xx)
                        return set_var_to_const(xx, ylb, e, R, param);
                    if ((xlb == jl_bottom_type && xub == (jl_value_t*)jl_any_type) || jl_egal(xlb, ylb)) {
                        if (xoffset == 0)
                            return ylb;
                        else if (jl_is_long(ylb)) {
                            if (xoffset > 0)
                                return ylb;
                            else
                                return jl_box_long(jl_unbox_long(ylb) + xoffset);
                        }
                    }
                    return jl_bottom_type;
                }
                if (!jl_is_type(xlb) && !jl_is_typevar(xlb) && jl_egal(xlb, xub)) {
                    if (yy)
                        return set_var_to_const(yy, xlb, e, !R, param);
                    if (ylb == jl_bottom_type && yub == (jl_value_t*)jl_any_type) {
                        if (xoffset == 0)
                            return xlb;
                        else if (jl_is_long(xlb)) {
                            if (xoffset < 0)
                                return xlb;
                            else
                                return jl_box_long(jl_unbox_long(xlb) - xoffset);
                        }
                    }
                    return jl_bottom_type;
                }
                int ccheck;
                int equal = !e->optional; // do the two vars have to be equal?
                if (R) flip_offset(e);
                if (xlb == xub && ylb == yub &&
                    jl_has_typevar(xlb, (jl_tvar_t *)y) &&
                    jl_has_typevar(ylb, (jl_tvar_t *)x)) {
                    // special case for e.g.
                    // 1) Val{Y}<:X<:Val{Y} && Val{X}<:Y<:Val{X}
                    // 2) Y<:X<:Y && Val{X}<:Y<:Val{X} => Val{Y}<:Y<:Val{Y}
                    ccheck = 0;
                }
                else if (var_always_occurs_as_parameter(xub, (jl_tvar_t*)y, 0, equal && xlb != xub) ||
                         var_always_occurs_as_parameter(yub, (jl_tvar_t*)x, 0, equal && ylb != yub)) {
                    // special case for X<:Val{Y} ∩ Y. Both can only be `Union{}`, so make it the upper bound of
                    // both, unless they don't have to be equal. If X is equal to a type with Y as a parameter,
                    // there is no solution, even if that type is abstract.
                    ccheck = 0;
                    if (equal && xoffset == 0 && subtype_in_env_existential(x, jl_bottom_type, e))
                        (void)subtype_in_env_existential(y, jl_bottom_type, e);
                }
                else if (yub == xub ||
                    (subtype_by_bounds(xlb, yub, e) && subtype_by_bounds(ylb, xub, e))) {
                    ccheck = 1;
                }
                else {
                    // try many subtype check to avoid false `Union{}`
                    ccheck = intersect_var_ccheck_in_env(xlb, xub, ylb, yub, e, R);
                }
                if (R) flip_offset(e);
                if (!ccheck)
                    return jl_bottom_type;
                if ((has_typevar_via_env(xub, (jl_tvar_t*)y, e) || has_typevar_via_env(xub, (jl_tvar_t*)x, e)) &&
                    (has_typevar_via_env(yub, (jl_tvar_t*)x, e) || has_typevar_via_env(yub, (jl_tvar_t*)y, e))) {
                    // TODO: This doesn't make much sense.
                    // circular constraint. the result will be Bottom, but in the meantime
                    // we need to avoid computing intersect(xub, yub) since it won't terminate.
                    return y;
                }
                // Here we always return the shorter `Vararg`'s length.
                if (xoffset != 0)
                    return xoffset < 0 ? x : y;
                jl_value_t *ub=NULL, *lb=NULL;
                JL_GC_PUSH2(&lb, &ub);
                int d = xx ? xx->depth0 : yy ? yy->depth0 : 0;
                int old_triangular = e->triangular;
                leave_triangular(old_triangular - 1 == R ? yy : xx, e);
                ub = R ? intersect_aside(yub, xub, e, d) : intersect_aside(xub, yub, e, d);
                e->triangular = old_triangular;
                if (reachable_var(xlb, (jl_tvar_t*)y, e))
                    lb = ylb;
                else
                    lb = simple_join(xlb, ylb);
                if (yy) {
                    yy->lb = lb;
                    if (!reachable_var(ub, (jl_tvar_t*)y, e))
                        yy->ub = ub;
                    assert(yy->ub != y);
                    assert(yy->lb != y);
                }
                if (xx && !reachable_var(y, (jl_tvar_t*)x, e)) {
                    xx->lb = y;
                    xx->ub = y;
                    assert(xx->ub != x);
                }
                JL_GC_POP();
                return y;
            }
            assert(e->Loffset == 0);
            record_var_occurrence(xx, e, param);
            record_var_occurrence(yy, e, param);
            if (xx && yy && ((xx->concrete && !yy->concrete) || (xx->lb == xx->ub && xx->lb == y))) {
                return intersect_var((jl_tvar_t*)x, y, e, R, param);
            }
            return intersect_var((jl_tvar_t*)y, x, e, !R, param);
        }
        record_var_occurrence(lookup(e, (jl_tvar_t*)x), e, param);
        return intersect_var((jl_tvar_t*)x, y, e, 0, param);
    }
    if (jl_is_typevar(y)) {
        record_var_occurrence(lookup(e, (jl_tvar_t*)y), e, param);
        return intersect_var((jl_tvar_t*)y, x, e, 1, param);
    }
    if (e->Loffset == 0 && !jl_has_free_typevars(x) && !jl_has_free_typevars(y)) {
        if (jl_subtype(x, y)) return x;
        if (jl_subtype(y, x)) return y;
    }
    if (jl_is_uniontype(x)) {
        if (obviously_in_union(x, y))
            return y;
        if (jl_is_uniontype(y) && obviously_in_union(y, x))
            return x;
        if (jl_is_uniontype(y) && split_lower_union_first(x, y, e, param))
            return intersect_union(x, (jl_uniontype_t*)y, e, 1, param);
        return intersect_union(y, (jl_uniontype_t*)x, e, 0, param);
    }
    if (jl_is_uniontype(y)) {
        if (obviously_in_union(y, x))
            return x;
        if (jl_is_unionall(x) && (jl_has_free_typevars(x) || jl_has_free_typevars(y)))
            return intersect_unionall(y, (jl_unionall_t*)x, e, 0, param);
        return intersect_union(x, (jl_uniontype_t*)y, e, 1, param);
    }
    if (y == (jl_value_t*)jl_any_type) return x;
    if (x == (jl_value_t*)jl_any_type) return y;
    if (jl_is_unionall(x)) {
        if (jl_is_unionall(y)) {
            jl_value_t *a=NULL, *b=jl_bottom_type, *res=NULL;
            JL_GC_PUSH2(&a, &b);
            jl_savedenv_t se;
            save_env(e, &se, 0);
            a = intersect_unionall(y, (jl_unionall_t*)x, e, 0, param);
            if (jl_is_unionall(a)) {
                jl_unionall_t *ua = (jl_unionall_t*)a;
                if (jl_is_unionall(ua->body)) {
                    jl_unionall_t *ub = (jl_unionall_t*)ua->body;
                    if (jl_has_typevar(ub->var->ub, ua->var) ||
                        jl_has_typevar(ub->var->lb, ua->var)) {
                        restore_env(e, &se, 0); // restore counts
                        b = intersect_unionall(x, (jl_unionall_t*)y, e, 1, param);
                    }
                }
            }
            free_env(&se);
            if (!jl_has_free_typevars(a) && !jl_has_free_typevars(b)) {
                if (jl_subtype(a, b))
                    res = b;
                else if (jl_subtype(b, a))
                    res = a;
            }
            if (!res) res = simple_join(a, b);
            JL_GC_POP();
            return res;
        }
        return intersect_unionall(y, (jl_unionall_t*)x, e, 0, param);
    }
    if (jl_is_unionall(y))
        return intersect_unionall(x, (jl_unionall_t*)y, e, 1, param);
    if (jl_is_typeegal(x) || jl_is_typeegal(y)) {
        // the intersection is `TypeEgal{A}` itself when `A` lies in the other
        // operand (binding its typevars), else `Bottom`
        int8_t R = 0;
        if (!jl_is_typeegal(x)) { jl_value_t *t = x; x = y; y = t; R = 1; }
        jl_value_t *A = jl_typeegal_T(x);
        if (jl_is_typeegal(y))
            return jl_egal(A, jl_typeegal_T(y)) ? x : jl_bottom_type; // intersection is nonempty iff `A === B`
        if (jl_is_typeeq(y)) {
            jl_value_t *yp = jl_typeeq_T(y);
            // as in the subtype rule: `A` is egal-known, but `Type{B}` pins `B`
            // only up to `==`, so `A`'s spelling is only `==`-authoritative
            int saved_spell = e->spell_channel;
            if (e->spell_channel > BOUND_EQ)
                e->spell_channel = BOUND_EQ;
            jl_value_t *ii = R ? intersect_invariant(yp, A, e) : intersect_invariant(A, yp, e);
            e->spell_channel = saved_spell;
            return (ii == NULL || ii == jl_bottom_type) ? jl_bottom_type : x;
        }
        // `A` lies in `y` iff the singleton `typeof(A)` does; `jl_subtype` also
        // covers abstract supertypes (e.g. `AnyType`) when the closed-types
        // fast path above was skipped
        if (param != PARAM_INVARIANT && !jl_has_free_typevars(y) &&
            jl_subtype(jl_typeof(A), y))
            return x;
        return jl_bottom_type;
    }
    if (jl_is_typeeq(x) && jl_is_typeeq(y)) {
        jl_value_t *xp = jl_typeeq_T(x);
        jl_value_t *yp = jl_typeeq_T(y);
        jl_value_t *ii = intersect_invariant(xp, yp, e);
        if (ii == NULL)
            return jl_bottom_type;
        JL_GC_PUSH1(&ii);
        jl_value_t *ans = (jl_value_t*)jl_wrap_Type(ii);
        JL_GC_POP();
        return ans;
    }
    if (param != PARAM_INVARIANT) {
        if (jl_is_typeeq(x))
            return intersect_type_type(x, y, e, 0);
        if (jl_is_typeeq(y))
            return intersect_type_type(y, x, e, 1);
    }
    if (jl_is_datatype(x) && jl_is_datatype(y)) {
        jl_datatype_t *xd = (jl_datatype_t*)x, *yd = (jl_datatype_t*)y;
        if (param != PARAM_INVARIANT) {
            if (jl_is_typeeq(x)) {
                if (!jl_is_typeeq(y))
                    return intersect_type_type(x, y, e, 0);
            }
            else if (jl_is_typeeq(y)) {
                return intersect_type_type(y, x, e, 1);
            }
        }
        if (xd->name == yd->name) {
            if (jl_is_tuple_type(xd))
                return intersect_tuple(xd, yd, e, param);
            size_t i, np = jl_nparams(xd);
            jl_value_t **newparams;
            JL_GC_PUSHARGS(newparams, np);
            int isx = 1, isy = 1; // try to reuse the object x or y as res whenever we can (e.g. when it is the supertype) instead of allocating a copy
            for (i = 0; i < np; i++) {
                jl_value_t *xi = jl_tparam(xd, i), *yi = jl_tparam(yd, i);
                jl_value_t *ii = intersect_invariant(xi, yi, e);
                if (ii == NULL)
                    break;
                isx = isx && ii == xi;
                isy = isy && ii == yi;
                newparams[i] = ii;
            }
            jl_value_t *res = jl_bottom_type;
            if (i == np) {
                if (!isx && !isy) {
                    // do a more careful check now for equivalence
                    isx = 1;
                    for (i = 0; i < np; i++)
                        isx = isx && obviously_egal(newparams[i], jl_tparam(xd, i));
                    if (!isx) {
                        isy = 1;
                        for (i = 0; i < np; i++)
                            isy = isy && obviously_egal(newparams[i], jl_tparam(yd, i));
                    }
                }
                if (isx)
                    res = x;
                else if (isy)
                    res = y;
                else {
                    JL_TRY {
                        res = jl_apply_type(xd->name->wrapper, newparams, np);
                    }
                    JL_CATCH {
                        res = jl_bottom_type;
                    }
                }
            }
            JL_GC_POP();
            return res;
        }
        if (param == PARAM_INVARIANT) return jl_bottom_type;
        while (xd != NULL && xd != jl_any_type && xd->name != yd->name)
            xd = jl_get_super(xd);
        if (xd == NULL || xd == jl_any_type) {
            xd = (jl_datatype_t*)x;
            while (yd != NULL && yd != jl_any_type && yd->name != xd->name)
                yd = jl_get_super(yd);
            if (yd == NULL || yd == jl_any_type)
                return jl_bottom_type;
            return intersect_sub_datatype((jl_datatype_t*)y, xd, e, 1, param);
        }
        return intersect_sub_datatype((jl_datatype_t*)x, yd, e, 0, param);
    }
    if (jl_egal(x, y)) return y;
    return jl_bottom_type;
}

static int merge_env(jl_stenv_t *e, jl_savedenv_t *me, jl_savedenv_t *se, int count) JL_CANSAFEPOINT
{
    if (count == 0) {
        save_env(e, me, 1);
        return 1;
    }
    int nroots = 0, nmerged = 0;
    jl_value_t **saved = saved_env_roots(se, &nroots);
    jl_value_t **merged = saved_env_roots(me, &nmerged);
    jl_svec_t *msv = saved_env_svec(me);
    JL_GC_PROMISE_ROOTED(msv); // clang-sagc doesn't know this came from our GC frame
    assert(nroots == nmerged);
    assert(nroots == current_env_length(e) * 3);
    assert(nroots % 3 == 0);
    int m = 0, n = 0;
    jl_varbinding_t *v = e->vars;
    while (v != NULL) {
        jl_value_t *b0, *b1, *b2;
        // merge `lb`
        b0 = saved[n];
        b1 = merged[n];
        JL_GC_PROMISE_ROOTED(b1); // clang-sagc doesn't know this came from our GC frame
        b2 = v->lb;
        JL_GC_PROMISE_ROOTED(b2); // clang-sagc doesn't know the fields of this are stack GC roots
        set_env_root(msv, &merged[n], (b1 == b0 || b2 == b0) ? b0 : simple_meet(b1, b2, 0));
        // merge `ub`
        b0 = saved[n+1];
        b1 = merged[n+1];
        JL_GC_PROMISE_ROOTED(b1); // clang-sagc doesn't know this came from our GC frame
        b2 = v->ub;
        JL_GC_PROMISE_ROOTED(b2); // clang-sagc doesn't know the fields of this are stack GC roots
        set_env_root(msv, &merged[n+1], (b1 == b0 || b2 == b0) ? b0 : simple_join(b1, b2));
        // merge `innervars`
        b1 = merged[n+2];
        JL_GC_PROMISE_ROOTED(b1); // clang-sagc doesn't know this came from our GC frame
        b2 = (jl_value_t*)v->innervars;
        JL_GC_PROMISE_ROOTED(b2); // clang-sagc doesn't know the fields of this are stack GC roots
        if (b2 && b1 != b2) {
            if (b1)
                jl_array_ptr_1d_append((jl_array_t*)b1, (jl_array_t*)b2);
            else
                set_env_root(msv, &merged[n+2], b2);
        }
        // merge occurs/occurs_inv/occurs_cov/cov_diag by max (never decrease)
        if (v->occurs > me->buf[m])
            me->buf[m] = v->occurs;
        if (v->occurs_inv > me->buf[m+1])
            me->buf[m+1] = v->occurs_inv;
        if (v->occurs_cov > me->buf[m+2])
            me->buf[m+2] = v->occurs_cov;
        if (v->cov_diag > me->buf[m+3])
            me->buf[m+3] = v->cov_diag;
        // merge max_offset by min
        if (!v->intersected && v->max_offset < me->buf[m+4])
            me->buf[m+4] = v->max_offset;
        // required lower-bound evidence must hold for every merged branch
        if (!v->lb_required)
            me->buf[m+6] = 0;
        if (!v->occurs_always)
            me->buf[m+12] = 0;
        // the merged binding's spelling is only as authoritative as its
        // weakest contributor
        if (v->lb_spell < me->buf[m+7])
            me->buf[m+7] = v->lb_spell;
        if (!v->pinned)
            me->buf[m+8] = 0;
        if (!v->concrete)
            me->buf[m+9] = 0;
        if (!v->lb_not_concrete)
            me->buf[m+11] = 0;
        m = m + JL_SAVEDENV_BYTES_PER_VAR;
        n = n + 3;
        v = v->prev;
    }
    assert(n == nroots); (void)nroots;
    return count + 1;
}

// Whether `v` can be a member of a `Union`
static int is_type_or_typevar(jl_value_t *v) JL_NOTSAFEPOINT
{
    return jl_is_type(v) || jl_is_typevar(v);
}

static jl_value_t *intersect_all(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int emptiness_only)
{
    e->Runions.depth = 0;
    e->Runions.more = 0;
    e->Runions.used = 0;
    int vararg_elements = e->vararg_elements;
    e->vararg_elements = 0;
    jl_value_t **is;
    JL_GC_PUSHARGS(is, 2);
    jl_savedenv_t se, me;
    save_env(e, &se, 1);
    int niter = 0, total_iter = 0;
    is[0] = intersect(x, y, e, PARAM_NONE); // root
    if (is[0] == jl_bottom_type) {
        restore_env(e, &se, 1);
    }
    else if (!emptiness_only && has_next_union_state(e, 1)) {
        niter = merge_env(e, &me, &se, niter);
        restore_env(e, &se, 1);
    }
    while (next_union_state(e, 1)) {
        if (e->gave_up || (emptiness_only && is[0] != jl_bottom_type))
            break;
        e->Runions.depth = 0;
        e->Runions.more = 0;

        is[1] = intersect(x, y, e, PARAM_NONE);
        if (is[1] == jl_bottom_type) {
            restore_env(e, &se, 1);
        }
        else if (niter > 0 || (!emptiness_only && has_next_union_state(e, 1))) {
            niter = merge_env(e, &me, &se, niter);
            restore_env(e, &se, 1);
        }
        else {
            assert(is[0] == jl_bottom_type);
        }
        if (is[0] == jl_bottom_type)
            is[0] = is[1];
        else if (is[1] != jl_bottom_type) {
            // TODO: the repeated subtype checks in here can get expensive
            if (is_type_or_typevar(is[0]) && is_type_or_typevar(is[1]))
                is[0] = jl_type_union(is, 2);
            else
                is[0] = y; // contains the intersection, too
        }
        total_iter++;
        if (has_next_union_state(e, 1) && (niter > 4 || total_iter > 400000)) {
            is[0] = y;
            // we give up precise intersection here, just restore the saved env
            restore_env(e, &se, 1);
            if (niter > 0) {
                free_env(&me);
                niter = 0;
            }
            break;
        }
    }
    if (niter) {
        restore_env(e, &me, 1);
        free_env(&me);
    }
    free_env(&se);
    e->vararg_elements = vararg_elements;
    // An upper bound for the whole intersection. If this is a nested call, its result can be
    // anything, since `gave_up` stays set.
    if (e->gave_up)
        is[0] = y;
    JL_GC_POP();
    return is[0];
}

// type intersection entry points

// The intersection of the types that the caller has asked for. If a check with `<:` had other choices for unions, the result can lack the types
// that need these. Then intersect again with bounds that hold for all choices. That gives a result that can be wider than necessary.
static jl_value_t *intersect_outermost(jl_value_t *x, jl_value_t *y, jl_stenv_t *e, int emptiness_only) JL_CANSAFEPOINT
{
    jl_value_t *res = intersect_all(x, y, e, emptiness_only);
    if (!e->other_choices || (emptiness_only && res != jl_bottom_type))
        return res;
    jl_value_t **is;
    JL_GC_PUSHARGS(is, 2);
    is[0] = res;
    e->merge_choices = 1;
    is[1] = intersect_all(x, y, e, emptiness_only);
    if (!jl_subtype(is[1], is[0])) // otherwise, keep the first result
        res = jl_subtype(is[0], is[1]) ? is[1] : jl_type_union(is, 2);
    JL_GC_POP();
    return res;
}

static jl_value_t *intersect_types(jl_value_t *x, jl_value_t *y, int emptiness_only) JL_CANSAFEPOINT
{
    jl_stenv_t e;
    if (inputs_obviously_disjoint(x, y))
        return jl_bottom_type;
    if (jl_is_dispatch_tupletype(x) || jl_is_dispatch_tupletype(y)) {
        if (jl_subtype(x, y))
            return x;
        else if (jl_subtype(y, x))
            return y;
        else
            return jl_bottom_type;
    }
    init_stenv(&e, x, y, NULL, 0);
    e.intersection = 1;
    jl_value_t *ans = intersect_outermost(x, y, &e, emptiness_only);
    free_stenv(&e);
    return ans;
}

JL_DLLEXPORT jl_value_t *jl_intersect_types(jl_value_t *x, jl_value_t *y) JL_CANSAFEPOINT
{
    return intersect_types(x, y, 0);
}

// TODO: this can probably be done more efficiently
JL_DLLEXPORT int jl_has_empty_intersection(jl_value_t *x, jl_value_t *y)
{
    return intersect_types(x, y, 1) == jl_bottom_type;
}

// return a SimpleVector of all vars from UnionAlls wrapping a given type
jl_svec_t *jl_outer_unionall_vars(jl_value_t *u)
{
    int ntvars = jl_subtype_env_size((jl_value_t*)u);
    jl_svec_t *vec = jl_alloc_svec_uninit(ntvars);
    jl_unionall_t *ua = (jl_unionall_t*)u;
    int i;
    for (i = 0; i < ntvars; i++) {
        assert(jl_is_unionall(ua));
        jl_gc_write_fresh(vec, jl_svec_data(vec)[i], jl_value_t, (jl_value_t*)ua->var);
        ua = (jl_unionall_t*)ua->body;
    }
    return vec;
}

static int var_is_length_visit(jl_value_t *t, int pos, jl_typeenv_t *binders, void *var) JL_NOTSAFEPOINT
{
    return jl_is_vararg(t) && ((jl_vararg_t*)t)->N == (jl_value_t*)var;
}

JL_TYPE_WALKER(var_is_length, var_is_length_visit)

// For (possibly unions or unionalls of) tuples `a` and `b`, return the tuple of
// pointwise unions. Note that this may in general be wider than `Union{a,b}`.
// If one of them is known to have no instances (`has_concrete_subtype` is not set),
// return the other one. One of them can also have a trailing `Vararg`. Otherwise, if
// `a` and `b` are not tuples with the same number of other elements (or unions or
// unionalls of such), return NULL.
static jl_value_t *switch_union_tuple(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    if (jl_is_unionall(a)) {
        jl_unionall_t *ua = (jl_unionall_t*)a;
        if (jl_is_unionall(b)) {
            jl_unionall_t *ub = (jl_unionall_t*)b;
            // A length can't be the same variable as a type
            if (ub->var->lb == ua->var->lb && ub->var->ub == ua->var->ub &&
                var_is_length(ub->body, 0, NULL, ub->var) == var_is_length(ua->body, 0, NULL, ua->var)) {
                jl_value_t *ub2 = jl_instantiate_unionall(ub, (jl_value_t*)ua->var);
                jl_value_t *ans = NULL;
                JL_GC_PUSH2(&ub2, &ans);
                ans = switch_union_tuple(ua->body, ub2);
                if (ans != NULL)
                    ans = jl_type_unionall(ua->var, ans);
                JL_GC_POP();
                return ans;
            }
        }
        jl_value_t *ans = switch_union_tuple(ua->body, b);
        if (ans == NULL)
            return NULL;
        JL_GC_PUSH1(&ans);
        ans = jl_type_unionall(ua->var, ans);
        JL_GC_POP();
        return ans;
    }
    if (jl_is_unionall(b)) {
        jl_value_t *ans = switch_union_tuple(a, ((jl_unionall_t*)b)->body);
        if (ans == NULL)
            return NULL;
        JL_GC_PUSH1(&ans);
        ans = jl_type_unionall(((jl_unionall_t*)b)->var, ans);
        JL_GC_POP();
        return ans;
    }
    if (jl_is_uniontype(a)) {
        a = switch_union_tuple(((jl_uniontype_t*)a)->a, ((jl_uniontype_t*)a)->b);
        if (a == NULL)
            return NULL;
        JL_GC_PUSH1(&a);
        jl_value_t *ans = switch_union_tuple(a, b);
        JL_GC_POP();
        return ans;
    }
    if (jl_is_uniontype(b)) {
        b = switch_union_tuple(((jl_uniontype_t*)b)->a, ((jl_uniontype_t*)b)->b);
        if (b == NULL)
            return NULL;
        JL_GC_PUSH1(&b);
        jl_value_t *ans = switch_union_tuple(a, b);
        JL_GC_POP();
        return ans;
    }
    // `Tuple{:q}` has no instances, and `:q` can't be in a `Union` below
    if (jl_is_datatype(a) && !((jl_datatype_t*)a)->has_concrete_subtype)
        return b;
    if (jl_is_datatype(b) && !((jl_datatype_t*)b)->has_concrete_subtype)
        return a;
    if (!jl_is_tuple_type(a) || !jl_is_tuple_type(b)) {
        return NULL;
    }
    int va = jl_is_va_tuple((jl_datatype_t*)a), vb = jl_is_va_tuple((jl_datatype_t*)b);
    int n = jl_nparams(a) - va;
    if (n != jl_nparams(b) - vb || (va && vb))
        return NULL;
    jl_svec_t *vec = jl_alloc_svec(n + (va || vb));
    JL_GC_PUSH1(&vec);
    if (va || vb)
        jl_svecset(vec, n, jl_tparam(va ? a : b, n));
    for (int i = 0; i < n; i++) {
        jl_value_t *ts[2];
        ts[0] = jl_tparam(a, i);
        ts[1] = jl_tparam(b, i);
        jl_svecset(vec, i, jl_type_union(ts, 2));
    }
    jl_value_t *ans = jl_apply_tuple_type(vec, 1);
    JL_GC_POP();
    return ans;
}

// `a` might have a non-empty intersection with some concrete type b even if !(a<:b) and !(b<:a)
// For example a=`Tuple{Type{<:Vector}}` and b=`Tuple{DataType}`
// TODO: this query is partly available memoized as jl_type_equality_is_identity
static int might_intersect_concrete(jl_value_t *a) JL_NOTSAFEPOINT
{
    if (jl_is_unionall(a))
        a = jl_unwrap_unionall(a);
    if (jl_is_typevar(a))
        return 1; // (maybe)
    if (jl_is_uniontype(a))
        return might_intersect_concrete(((jl_uniontype_t*)a)->a) ||
               might_intersect_concrete(((jl_uniontype_t*)a)->b);
    if (jl_is_vararg(a))
        return might_intersect_concrete(jl_unwrap_vararg(a));
    if (jl_is_some_Type(a))
        return 1;
    if (jl_is_datatype(a)) {
        int tpl = jl_is_tuple_type(a);
        int i, n = jl_nparams(a);
        for (i = 0; i < n; i++) {
            jl_value_t *p = jl_tparam(a, i);
            if (jl_is_typevar(p))
                return 1;
            if (tpl && p == jl_bottom_type)
                return 1;
            if (tpl && might_intersect_concrete(p))
                return 1;
        }
    }
    return 0;
}

// An argument `x::T` can be a type that satisfies the bound `ub` of `T`, while the value
// of `T` is the kind of `x`. Can it be outside of `ub`, as `DataType` is for `Type{<:Real}`?
static int kind_violates_bound(jl_value_t *ub) JL_CANSAFEPOINT
{
    jl_value_t *t = jl_unwrap_unionall(ub);
    if (jl_is_typevar(t))
        return kind_violates_bound(((jl_tvar_t*)t)->ub);
    if (jl_is_uniontype(t)) {
        jl_value_t *member = jl_rewrap_unionall(((jl_uniontype_t*)t)->a, ub);
        JL_GC_PUSH1(&member);
        int violates = kind_violates_bound(member);
        if (!violates) {
            member = jl_rewrap_unionall(((jl_uniontype_t*)t)->b, ub);
            violates = kind_violates_bound(member);
        }
        JL_GC_POP();
        return violates;
    }
    return jl_is_some_Type(t) && !jl_types_equal(ub, (jl_value_t*)jl_type_type);
}

// Whether an argument with the declared type `t` determines `var` up to `==`, whatever the
// other arguments are. That takes an occurrence of `var` in invariant position or as the
// length of a `Vararg`. Occurrences inside a `Union` or in the element type of a `Vararg`
// don't count, since a call may match without them. A false return is always safe.
static int determines_param_static(jl_tvar_t *var, jl_value_t *t, int covariant) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)var)
        return !covariant;
    if (jl_is_vararg(t))
        return jl_unwrap_vararg_num(t) == (jl_value_t*)var;
    while (jl_is_unionall(t)) {
        if (((jl_unionall_t*)t)->var == var) // `var` is rebound
            return 0;
        t = ((jl_unionall_t*)t)->body;
    }
    if (jl_is_typeeq(t))
        return determines_param_static(var, jl_typeeq_T(t), 0);
    if (!jl_is_datatype(t))
        return 0;
    covariant = covariant && jl_is_tuple_type(t);
    for (size_t i = 0, n = jl_nparams(t); i < n; i++) {
        if (determines_param_static(var, jl_tparam(t, i), covariant))
            return 1;
    }
    return 0;
}

// Whether `var`, a variable of the method signature `sig`, occurs in an argument other than
// the `j`th or in the bounds of another variable.
static int param_occurs_elsewhere(jl_tvar_t *var, jl_value_t *sig, size_t j) JL_NOTSAFEPOINT
{
    for (; jl_is_unionall(sig); sig = ((jl_unionall_t*)sig)->body) {
        jl_tvar_t *v = ((jl_unionall_t*)sig)->var;
        if (v != var && (jl_has_typevar(v->lb, var) || jl_has_typevar(v->ub, var)))
            return 1;
    }
    for (size_t i = 0, n = jl_nparams(sig); i < n; i++) {
        if (i != j && jl_has_typevar(jl_tparam(sig, i), var))
            return 1;
    }
    return 0;
}

// Fill in `env` for the intersection `ti` of a call with the method signature `sig` when
// `ti` is not a subtype of `sig`, which happens when it can't express how the arguments
// depend on each other. One argument can still determine a variable by itself, so compare
// `ti` with `sig` one argument at a time, ignoring the others. Entries for variables that no
// argument determines are set to NULL.
static void subtype_env_by_arg(jl_value_t *ti, jl_value_t *sig, jl_value_t **env, int envsz) JL_CANSAFEPOINT
{
    memset(env, 0, envsz*sizeof(void*));
    jl_value_t *usig = jl_unwrap_unionall(sig);
    if (!jl_is_tuple_type(usig) || !jl_is_tuple_type(jl_unwrap_unionall(ti)))
        return;
    jl_value_t **argenv, **argsig;
    JL_GC_PUSHARGS(argenv, envsz + 1);
    argsig = &argenv[envsz];
    for (size_t j = 0, n = jl_nparams(usig); j < n; j++) {
        jl_value_t *t = jl_tparam(usig, j);
        int queried = 0;
        jl_unionall_t *ua = (jl_unionall_t*)sig;
        for (int i = 0; i < envsz; i++, ua = (jl_unionall_t*)ua->body) {
            jl_tvar_t *var = ua->var;
            if (env[i])
                continue;
            // `x::T` determines `T` if nothing else constrains it and the type of the
            // argument is known exactly (checked below)
            int is_argtype = t == (jl_value_t*)var && var->lb == jl_bottom_type &&
                             !param_occurs_elsewhere(var, sig, j);
            if (!is_argtype && !determines_param_static(var, t, 1))
                continue;
            if (!queried) {
                jl_svec_t *params = jl_svec_copy(((jl_datatype_t*)usig)->parameters);
                *argsig = (jl_value_t*)params;
                for (size_t k = 0; k < n; k++) {
                    if (k != j)
                        jl_svecset(params, k, jl_is_vararg(jl_tparam(usig, k)) ?
                                              jl_tparam0(jl_anytuple_type) : (jl_value_t*)jl_any_type);
                }
                *argsig = jl_apply_tuple_type(params, 1);
                *argsig = jl_rewrap_unionall_(*argsig, sig);
                if (!jl_subtype_env(ti, *argsig, argenv, envsz))
                    break;
                queried = 1;
            }
            // skip values that are not the same for all calls after all
            jl_value_t *val = argenv[i];
            if (val == NULL || (is_argtype && !jl_is_concrete_type(val)) ||
                (jl_is_svec(val) && jl_svecref(val, 1) != jl_true))
                continue;
            if (!is_argtype && jl_is_type(val) && val != jl_bottom_type && !jl_has_free_typevars(val)) {
                // A call may bind `var` to another spelling of this type, for example from
                // one of the other arguments, so the value is only certain up to `==`.
                argenv[i] = (jl_value_t*)jl_new_typevar(var->name, val, val);
                argenv[i] = wrap_tvar_env(argenv[i], 1);
            }
            env[i] = argenv[i];
        }
    }
    JL_GC_POP();
}

// sets *issubty to 1 iff `a` is a subtype of `b`
jl_value_t *jl_type_intersection_env_s(jl_value_t *a, jl_value_t *b, jl_svec_t **penv, int *issubty)
{
    if (issubty) *issubty = 0;
    if (inputs_obviously_disjoint(a, b)) {
        if (issubty && a == jl_bottom_type) *issubty = 1;
        return jl_bottom_type;
    }
    if (jl_is_typeapp(a) || jl_is_typeapp(b))
        jl_error("internal error: TypeApp in type intersection");
    int szb = penv ? jl_subtype_env_size(b) : 0;
    int i;
    jl_value_t **env, **ans;
    JL_GC_PUSHARGS(env, szb+1);
    ans = &env[szb];
    *ans = jl_bottom_type;
    int lta = jl_is_concrete_type(a);
    int ltb = jl_is_concrete_type(b);
    if (jl_subtype_env(a, b, env, szb)) {
        *ans = a;
        if (issubty) *issubty = 1;
    }
    // else if (lta && ltb) { // !jl_type_equality_is_identity known in this case because obviously_disjoint returned false
    //     goto bot;
    // }
    else if (jl_subtype(b, a)) {
        *ans = b;
        if (szb)
            memset(env, 0, szb*sizeof(void*));
    }
    else {
        // TODO: these tests could probably be ordered better with above
        if (lta && !might_intersect_concrete(b))
            goto bot;
        if (ltb && !might_intersect_concrete(a))
            goto bot;
        // A dispatch tuple is a concrete leaf type, so its intersection with any other
        // type is just itself (when it is a subtype) or empty. The subtype checks above
        // having failed, the intersection must be empty.
        if (jl_is_dispatch_tupletype(a) || jl_is_dispatch_tupletype(b))
            goto bot;
        jl_stenv_t e;
        init_stenv(&e, a, b, NULL, 0);
        e.intersection = 1;
        e.envout = env;
        if (szb)
            memset(env, 0, szb*sizeof(void*));
        e.envsz = szb;
        *ans = intersect_outermost(a, b, &e, 0);
        free_stenv(&e);
        if (*ans == jl_bottom_type) goto bot;
        // TODO: code dealing with method signatures is not able to handle unions, so if
        // `a` and `b` are both tuples, we need to be careful and may not return a union,
        // even if `intersect` produced one
        if (jl_is_tuple_type(jl_unwrap_unionall(a)) && jl_is_tuple_type(jl_unwrap_unionall(b)) &&
            !jl_is_datatype(jl_unwrap_unionall(*ans))) {
            jl_value_t *ans_unwrapped = jl_unwrap_unionall(*ans);
            JL_GC_PUSH1(&ans_unwrapped);
            if (jl_is_uniontype(ans_unwrapped)) {
                ans_unwrapped = switch_union_tuple(((jl_uniontype_t*)ans_unwrapped)->a, ((jl_uniontype_t*)ans_unwrapped)->b);
                // If the elements had nothing in common for one member of a union, the results for the other members can be too
                // small. So don't join results of different lengths then, but take `b`, which has all types.
                if (ans_unwrapped != NULL && !(e.disjoint_varargs && jl_is_va_tuple((jl_datatype_t*)jl_unwrap_unionall(ans_unwrapped)))) {
                    *ans = jl_rewrap_unionall_(ans_unwrapped, *ans);
                }
            }
            JL_GC_POP();
            if (!jl_is_datatype(jl_unwrap_unionall(*ans))) {
                // Bail: caller can't handle a non-datatype here. The env computed
                // by `intersect` is meaningless after this assignment, but the
                // subtype call below recovers a usable env via the `x == y` fast
                // path in `jl_subtype_env` (typevars from `b`).
                *ans = b;
            }
        }
        // TODO: compute better `env` directly during intersection.
        // for now, we attempt to compute env by using subtype on the intersection result
        if (szb > 0 && !jl_types_equal(b, (jl_value_t*)jl_type_type)) {
            if (!jl_subtype_env(*ans, b, env, szb))
                subtype_env_by_arg(*ans, b, env, szb);
        }
    }
    if (szb > 0) {
        // the variables that are still unknown stand for themselves
        jl_unionall_t *ub = (jl_unionall_t*)b;
        for (i = 0; i < szb; i++, ub = (jl_unionall_t*)ub->body) {
            if (!env[i]) {
                int constrained = constrains_param_static(ub->var, ub->body, 1);
                // if the value can violate the bound, use a variable without one
                jl_tvar_t *v = !unionall_body_occurs_inv(ub) && kind_violates_bound(ub->var->ub) ?
                               ((jl_unionall_t*)jl_type_type)->var : ub->var;
                env[i] = wrap_tvar_env((jl_value_t*)v, constrained);
            }
        }
    }
    if (penv) {
        jl_svec_t *e = jl_alloc_svec(szb);
        for (i = 0; i < szb; i++) {
            assert(env[i]);
            jl_svecset(e, i, env[i]);
        }
        *penv = e;
    }
 bot:
    JL_GC_POP();
    return *ans;
}

jl_value_t *jl_type_intersection_env(jl_value_t *a, jl_value_t *b, jl_svec_t **penv)
{
    return jl_type_intersection_env_s(a, b, penv, NULL);
}

JL_DLLEXPORT jl_value_t *jl_type_intersection(jl_value_t *a, jl_value_t *b)
{
    return jl_type_intersection_env(a, b, NULL);
}

JL_DLLEXPORT jl_svec_t *jl_type_intersection_with_env(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    jl_svec_t *env = jl_emptysvec;
    jl_value_t *ti = NULL;
    JL_GC_PUSH2(&env, &ti);
    ti = jl_type_intersection_env(a, b, &env);
    jl_svec_t *pair = jl_svec2(ti, env);
    JL_GC_POP();
    return pair;
}

int jl_subtype_matching(jl_value_t *a, jl_value_t *b, jl_svec_t **penv)
{
    int szb = penv ? jl_subtype_env_size(b) : 0;
    if (szb == 0)
        return jl_subtype_env(a, b, NULL, szb);

    jl_value_t **env;
    JL_GC_PUSHARGS(env, szb);
    int sub = jl_subtype_env(a, b, env, szb);
    if (sub) {
        // copy env to svec for return
        int i = 0;
        jl_svec_t *e = jl_alloc_svec(szb);
        for (i = 0; i < szb; i++) {
            assert(env[i]);
            jl_svecset(e, i, env[i]);
        }
        *penv = e;
    }
    JL_GC_POP();
    return sub;
}

// type utils
static void check_diagonal(jl_value_t *t, jl_varbinding_t *troot, jl_param_pos_t param)
{
    if (jl_is_uniontype(t)) {
        int i, len = 0;
        jl_varbinding_t *v;
        for (v = troot; v != NULL; v = v->prev)
            len++;
        // 3 bytes per var: [occurs_inv, occurs_cov, cov_diag].
        int8_t *occurs = (int8_t *)alloca(len * 3);
        for (v = troot, i = 0; v != NULL; v = v->prev, i++) {
            occurs[i*3]   = v->occurs_inv;
            occurs[i*3+1] = v->occurs_cov;
            occurs[i*3+2] = v->cov_diag;
        }
        jl_value_t *a = ((jl_uniontype_t *)t)->a;
        check_diagonal(a, troot, param);
        for (v = troot, i = 0; v != NULL; v = v->prev, i++) {
            int8_t a_inv = v->occurs_inv;
            int8_t a_cov = v->occurs_cov;
            int8_t a_diag = v->cov_diag;
            v->occurs_inv = occurs[i*3];
            v->occurs_cov = occurs[i*3+1];
            v->cov_diag   = occurs[i*3+2];
            occurs[i*3]   = a_inv;
            occurs[i*3+1] = a_cov;
            occurs[i*3+2] = a_diag;
        }
        jl_value_t *b = ((jl_uniontype_t *)t)->b;
        check_diagonal(b, troot, param);
        for (v = troot, i = 0; v != NULL; v = v->prev, i++) {
            if (v->occurs_inv < occurs[i*3])
                v->occurs_inv = occurs[i*3];
            if (v->occurs_cov < occurs[i*3+1])
                v->occurs_cov = occurs[i*3+1];
            if (v->cov_diag  < occurs[i*3+2])
                v->cov_diag  = occurs[i*3+2];
        }
    }
    else if (jl_is_unionall(t)) {
        assert(troot != NULL);
        jl_varbinding_t *v1 = troot, *v2 = troot->prev;
        while (v2 != NULL) {
            if (v2->var == ((jl_unionall_t *)t)->var) {
                v1->prev = v2->prev;
                break;
            }
            v1 = v2;
            v2 = v2->prev;
        }
        jl_value_t *body = ((jl_unionall_t *)t)->body;
        check_diagonal(body, troot, param);
        v1->prev = v2;
    }
    else if (jl_is_some_Type(t)) {
        jl_value_t *T = jl_some_Type_T(t);
        check_diagonal(T, troot, PARAM_INVARIANT);
    }
    else if (jl_is_datatype(t)) {
        jl_param_pos_t nparam = jl_is_tuple_type(t) ? PARAM_COVARIANT : PARAM_INVARIANT;
        if (nparam < param) nparam = param;
        for (size_t i = 0; i < jl_nparams(t); i++) {
            jl_value_t *p = jl_tparam(t, i);
            check_diagonal(p, troot, nparam);
        }
    }
    else if (jl_is_vararg(t)) {
        jl_value_t *T = jl_unwrap_vararg(t);
        jl_value_t *N = jl_unwrap_vararg_num(t);
        int n = (N && jl_is_long(N)) ? jl_unbox_long(N) : 2;
        if (T && n > 0) check_diagonal(T, troot, param);
        if (T && n > 1) check_diagonal(T, troot, param);
        if (N)          check_diagonal(N, troot, PARAM_INVARIANT);
    }
    else if (jl_is_typevar(t)) {
        jl_varbinding_t *v = troot;
        for (; v != NULL; v = v->prev) {
            if (v->var == (jl_tvar_t *)t) {
                if (param == PARAM_COVARIANT && v->occurs_cov < 2) v->occurs_cov++;
                if (param == PARAM_INVARIANT && v->occurs_inv < 2) v->occurs_inv++;
                break;
            }
        }
        if (v == NULL) {
            jl_value_t *ub = ((jl_tvar_t *)t)->ub;
            check_diagonal(ub, troot, PARAM_NONE);
        }
    }
}

static jl_value_t *insert_nondiagonal(jl_value_t *type, jl_varbinding_t *troot, int widen2ub) JL_CANSAFEPOINT
{
    if (jl_is_typevar(type)) {
        int concretekind = widen2ub > 1 ? 0 : 1;
        jl_varbinding_t *v = troot;
        for (; v != NULL; v = v->prev) {
            if (v->occurs_inv == 0 &&
                cov_count(v) > concretekind &&
                v->var == (jl_tvar_t *)type)
                break;
        }
        if (v != NULL) {
            if (widen2ub) {
                jl_value_t *ub = ((jl_tvar_t *)type)->ub;
                type = insert_nondiagonal(ub, troot, 2);
            }
            else {
                // we must replace each covariant occurrence of newvar with a different newvar2<:newvar (diagonal rule)
                if (v->innervars == NULL)
                    v->innervars = jl_alloc_array_1d(jl_array_any_type, 0);
                jl_value_t *newvar = NULL, *lb = v->var->lb, *ub = (jl_value_t *)v->var;
                jl_array_t *innervars = v->innervars;
                JL_GC_PUSH4(&newvar, &lb, &ub, &innervars);
                newvar = (jl_value_t *)jl_new_typevar(v->var->name, lb, ub);
                jl_array_ptr_1d_push(innervars, newvar);
                JL_GC_POP();
                type = newvar;
            }
        }
    }
    else if (jl_is_unionall(type)) {
        jl_value_t *body = ((jl_unionall_t*)type)->body;
        jl_tvar_t *var = ((jl_unionall_t*)type)->var;
        jl_varbinding_t *v = troot;
        for (; v != NULL; v = v->prev) {
            if (v->var == var)
                break;
        }
        if (v) v->var = NULL; // Temporarily remove `type->var` from binding list.
        jl_value_t *newbody = insert_nondiagonal(body, troot, widen2ub);
        if (v) v->var = var; // And restore it after inner insertation.
        jl_value_t *newvar = NULL;
        JL_GC_PUSH3(&newbody, &newvar, &type);
        if (body == newbody || jl_has_typevar(newbody, var)) {
            if (body != newbody)
                type = jl_new_unionall(var, newbody);
            // n.b. we do not widen lb, since that would be the wrong direction
            jl_value_t *ub = var->ub;
            newvar = insert_nondiagonal(ub, troot, widen2ub);
            if (newvar != ub) {
                jl_value_t *lb = var->lb;
                newvar = (jl_value_t*)jl_new_typevar(var->name, lb, newvar);
                newbody = jl_apply_type1(type, newvar);
                type = jl_type_unionall((jl_tvar_t*)newvar, newbody);
            }
        }
        JL_GC_POP();
    }
    else if (jl_is_uniontype(type)) {
        jl_value_t *a = ((jl_uniontype_t*)type)->a;
        jl_value_t *b = ((jl_uniontype_t*)type)->b;
        jl_value_t *newa = NULL;
        jl_value_t *newb = NULL;
        JL_GC_PUSH2(&newa, &newb);
        newa = insert_nondiagonal(a, troot, widen2ub);
        newb = insert_nondiagonal(b, troot, widen2ub);
        if (newa != a || newb != b)
            type = simple_union(newa, newb);
        JL_GC_POP();
    }
    else if (jl_is_vararg(type)) {
        // As for Vararg we'd better widen its var to ub as otherwise they are still diagonal
        jl_value_t *t = jl_unwrap_vararg(type);
        jl_value_t *n = jl_unwrap_vararg_num(type);
        if (widen2ub == 0)
            widen2ub = !(n && jl_is_long(n)) || jl_unbox_long(n) > 1;
        jl_value_t *newt = insert_nondiagonal(t, troot, widen2ub);
        if (t != newt) {
            JL_GC_PUSH1(&newt);
            type = (jl_value_t *)jl_wrap_vararg(newt, n, 0, 0);
            JL_GC_POP();
        }
    }
    else if (jl_is_typeeq(type)) {
        jl_value_t *T = jl_typeeq_T(type);
        jl_value_t *newT = insert_nondiagonal(T, troot, 1);
        if (T != newT) {
            JL_GC_PUSH1(&newT);
            type = (jl_value_t*)jl_wrap_Type(newT);
            JL_GC_POP();
        }
    }
    else if (jl_is_typeegal(type)) {
        // a no-op for closed `T`; kept parallel to the `TypeEq` case
        jl_value_t *T = jl_typeegal_T(type);
        jl_value_t *newT = insert_nondiagonal(T, troot, 1);
        if (T != newT) {
            JL_GC_PUSH1(&newT);
            type = jl_wrap_TypeEgal(newT);
            JL_GC_POP();
        }
    }
    else if (jl_is_datatype(type)) {
        if (jl_is_tuple_type(type)) {
            jl_svec_t *newparams = NULL;
            jl_value_t *newelt = NULL;
            JL_GC_PUSH2(&newparams, &newelt);
            for (size_t i = 0; i < jl_nparams(type); i++) {
                jl_value_t *elt = jl_tparam(type, i);
                newelt = insert_nondiagonal(elt, troot, widen2ub);
                if (elt != newelt) {
                    if (!newparams)
                        newparams = jl_svec_copy(((jl_datatype_t*)type)->parameters);
                    jl_svecset(newparams, i, newelt);
                }
            }
            if (newparams)
                type = (jl_value_t*)jl_apply_tuple_type(newparams, 1);
            JL_GC_POP();
        }
    }
    return type;
}

static jl_value_t *_widen_diagonal(jl_value_t *t, jl_varbinding_t *troot) JL_CANSAFEPOINT {
    check_diagonal(t, troot, PARAM_NONE);
    int any_concrete = 0;
    for (jl_varbinding_t *v = troot; v != NULL; v = v->prev)
        any_concrete |= cov_count(v) > 1 && v->occurs_inv == 0;
    if (!any_concrete)
        return t; // no diagonal
    return insert_nondiagonal(t, troot, 0);
}

static jl_value_t *widen_diagonal(jl_value_t *t, jl_unionall_t *u, jl_varbinding_t *troot) JL_CANSAFEPOINT
{
    jl_varbinding_t vb;
    memset(&vb, 0, sizeof(vb));
    vb.var = u->var;
    vb.existential = 1;
    vb.prev = troot;
    jl_value_t *nt = NULL;
    JL_GC_PUSH2(&vb.innervars, &nt);
    if (jl_is_unionall(u->body))
        nt = widen_diagonal(t, (jl_unionall_t *)u->body, &vb);
    else
        nt = _widen_diagonal(t, &vb);
    if (vb.innervars != NULL) {
        for (size_t i = 0; i < jl_array_nrows(vb.innervars); i++) {
            jl_tvar_t *var = (jl_tvar_t*)jl_array_ptr_ref(vb.innervars, i);
            nt = jl_type_unionall(var, nt);
        }
    }
    JL_GC_POP();
    return nt;
}

JL_DLLEXPORT jl_value_t *jl_widen_diagonal(jl_value_t *t, jl_unionall_t *ua) JL_CANSAFEPOINT
{
    return widen_diagonal(t, ua, NULL);
}

// specificity comparison
static int count_missing_wrap(jl_value_t *x, jl_typeenv_t *env)
{
    if (!jl_has_free_typevars(x))
        return 0;
    jl_typeenv_t *wrapped = NULL;
    int count = 0;
    for (jl_typeenv_t *env2 = env; env2 != NULL; env2 = env2->prev) {
        int need_wrap = 0;
        for (jl_typeenv_t *env3 = wrapped; env3 != NULL && need_wrap == 0; env3 = env3->prev) {
            if (jl_has_typevar(env3->var->lb, env2->var) || jl_has_typevar(env3->var->ub, env2->var))
                need_wrap = 1;
        }
        if (need_wrap || jl_has_typevar(x, env2->var)) {
            count++;
            jl_typeenv_t *newenv = (jl_typeenv_t*)alloca(sizeof(jl_typeenv_t));
            newenv->var = env2->var;
            newenv->val = NULL;
            newenv->prev = wrapped;
            wrapped = newenv;
        }
    }
    return count;
}

static int obvious_subtype_msp(jl_value_t *x, jl_value_t *y, int *subtype, int wrapx, int wrapy) JL_CANSAFEPOINT
{
    if (wrapx != 0 || wrapy != 0) {
        int wrap_count = wrapx - wrapy;
        while (wrap_count > 0 && jl_is_unionall(y))
        {
            y = ((jl_unionall_t*)y)->body;
            wrap_count--;
        }
        while (wrap_count < 0 && jl_is_unionall(x))
        {
            x = ((jl_unionall_t*)x)->body;
            wrap_count++;
        }
        if (wrap_count > 0) {
            if (obvious_subtype(jl_unwrap_unionall(x), y, subtype) && !*subtype)
                return 1;
            return 0;
        }
    }
    if (!obvious_subtype(x, y, subtype))
        return 0;
    // as in `obvious_subtype`, for the `where`s that are missing here
    return !*subtype || !jl_has_free_typevars(x);
}

static int eq_msp(jl_value_t *a, jl_value_t *b, jl_typeenv_t *env) JL_CANSAFEPOINT
{
    if (!(jl_is_type(a) || jl_is_typevar(a)) ||
        !(jl_is_type(b) || jl_is_typevar(b)))
        return jl_egal(a, b);
    if (a == b) // assume the TypeVar env is the same??
        return 1;
    if (jl_typeof(a) == jl_typeof(b) && jl_types_struct_equiv(a, b))
        return 1;
    if (obviously_unequal(a, b))
        return 0;
    // the following is an interleaved version of:
    //   return jl_type_equal(a, b)
    // where we try to do the fast checks before the expensive ones
    if (jl_is_datatype(a) && !jl_is_concrete_type(b)) {
        // if one type looks simpler, check it on the right
        // first in order to reject more quickly.
        jl_value_t *temp = a;
        a = b;
        b = temp;
    }
    int wrapa = count_missing_wrap(a, env);
    int wrapb = count_missing_wrap(b, env);
    // first check if a <: b has an obvious answer
    int subtype_ab = 2;
    if (b == (jl_value_t*)jl_any_type || a == jl_bottom_type) {
        subtype_ab = 1;
    }
    else if (obvious_subtype_msp(a, b, &subtype_ab, wrapa, wrapb)) {
#ifdef NDEBUG
        if (subtype_ab == 0)
            return 0;
#endif
    }
    else {
        subtype_ab = 3;
    }
    // next check if b <: a has an obvious answer
    int subtype_ba = 2;
    if (a == (jl_value_t*)jl_any_type || b == jl_bottom_type) {
        subtype_ba = 1;
    }
    else if (obvious_subtype_msp(b, a, &subtype_ba, wrapb, wrapa)) {
#ifdef NDEBUG
        if (subtype_ba == 0)
            return 0;
#endif
    }
    else {
        subtype_ba = 3;
    }
    // finally, do full subtyping for any inconclusive test
    JL_GC_PUSH2(&a, &b);
    jl_typeenv_t *env2 = env;
    while (env2 != NULL) {
        a = jl_type_unionall(env2->var, a);
        b = jl_type_unionall(env2->var, b);
        env2 = env2->prev;
    }
    // with assertions, every obvious answer is still checked, but a test whose answer
    // is not needed is skipped: a lazy supertype in progress may leave it unanswerable
    jl_stenv_t e;
#ifdef NDEBUG
    if (subtype_ab != 1)
#else
    if (subtype_ab != 3 || subtype_ba != 0)
#endif
    {
        init_stenv(&e, a, b, NULL, 0);
        int subtype = forall_exists_subtype(a, b, &e, PARAM_NONE);
        assert(subtype_ab == 3 || subtype_ab == subtype || jl_has_free_typevars(a) || jl_has_free_typevars(b));
#ifndef NDEBUG
        if (subtype_ab != 0 && subtype_ab != 1) // ensures that running in a debugger doesn't change the result
#endif
        subtype_ab = subtype;
#ifdef NDEBUG
        if (subtype_ab == 0) {
            JL_GC_POP();
            return 0;
        }
#endif
    }
#ifdef NDEBUG
    if (subtype_ba != 1)
#else
    if (subtype_ba != 3 || subtype_ab != 0)
#endif
    {
        init_stenv(&e, b, a, NULL, 0);
        int subtype = forall_exists_subtype(b, a, &e, PARAM_NONE);
        assert(subtype_ba == 3 || subtype_ba == subtype || jl_has_free_typevars(a) || jl_has_free_typevars(b));
#ifndef NDEBUG
        if (subtype_ba != 0 && subtype_ba != 1) // ensures that running in a debugger doesn't change the result
#endif
        subtype_ba = subtype;
    }
    JL_GC_POP();
    // all tests successful
    return subtype_ab && subtype_ba;
}

static int sub_msp(jl_value_t *x, jl_value_t *y, jl_typeenv_t *env) JL_CANSAFEPOINT
{
    jl_stenv_t e;
    if (y == (jl_value_t*)jl_any_type || x == jl_bottom_type)
        return 1;
    if (x == y ||
        (jl_typeof(x) == jl_typeof(y) &&
         (jl_is_unionall(y) || jl_is_uniontype(y)) &&
         jl_types_struct_equiv(x, y))) {
        return 1;
    }
    int obvious_sub = 2;
    int wrapx = count_missing_wrap(x, env);
    int wrapy = count_missing_wrap(y, env);
    if (obvious_subtype_msp(x, y, &obvious_sub, wrapx, wrapy)) {
#ifdef NDEBUG
        return obvious_sub;
#endif
    }
    else {
        obvious_sub = 3;
    }
    JL_GC_PUSH2(&x, &y);
    while (env != NULL) {
        if (jl_is_type(x) || jl_is_typevar(x))
            x = jl_type_unionall(env->var, x);
        if (jl_is_type(y) || jl_is_typevar(y))
            y = jl_type_unionall(env->var, y);
        env = env->prev;
    }
    init_stenv(&e, x, y, NULL, 0);
    int subtype = forall_exists_subtype(x, y, &e, PARAM_NONE);
    assert(obvious_sub == 3 || obvious_sub == subtype || jl_has_free_typevars(x) || jl_has_free_typevars(y));
#ifndef NDEBUG
    if (obvious_sub == 0 || obvious_sub == 1)
        subtype = obvious_sub; // this ensures that running in a debugger doesn't change the result
#endif
    JL_GC_POP();
    return subtype;
}

static int type_morespecific_(jl_value_t *a, jl_value_t *b, int invariant, jl_typeenv_t *env) JL_CANSAFEPOINT;

static int num_occurs(jl_tvar_t *v, jl_typeenv_t *env);

static jl_value_t *nth_tuple_elt(jl_datatype_t *t JL_PROPAGATES_ROOT, size_t i) JL_NOTSAFEPOINT
{
    size_t len = jl_nparams(t);
    if (len == 0)
        return NULL;
    if (i < len-1)
        return jl_tparam(t, i);
    jl_value_t *last = jl_unwrap_unionall(jl_tparam(t, len-1));
    if (jl_is_vararg(last)) {
        jl_value_t *n = jl_unwrap_vararg_num(last);
        if (n && jl_is_long(n) && i >= len-1+jl_unbox_long(n))
            return NULL;
        return jl_unwrap_vararg(last);
    }
    if (i == len-1)
        return jl_tparam(t, i);
    return NULL;
}

static int tuple_morespecific(jl_datatype_t *cdt, jl_datatype_t *pdt, int invariant, jl_typeenv_t *env) JL_CANSAFEPOINT
{
    size_t plen = jl_nparams(pdt);
    if (plen == 0) return 0;
    size_t clen = jl_nparams(cdt);
    if (clen == 0) return 1;
    int i = 0;
    jl_value_t *clast = jl_tparam(cdt,clen-1);
    jl_vararg_kind_t ckind = jl_vararg_kind(clast);
    int cva = ckind > JL_VARARG_INT;
    int pva = jl_vararg_kind(jl_tparam(pdt,plen-1)) > JL_VARARG_INT;
    int cdiag = 0, pdiag = 0;
    int some_morespecific = 0;
    while (1) {
        if (cva && pva && i >= clen && i >= plen)
            break;

        jl_value_t *ce = nth_tuple_elt(cdt, i);
        jl_value_t *pe = nth_tuple_elt(pdt, i);

        if (ce == NULL) {
            if (pe == NULL) break;
            return 1;
        }
        if (pe == NULL) {
            if (!cva && !some_morespecific)
                return 0;
            break;
        }

        if (type_morespecific_(pe, ce, invariant, env)) {
            assert(!type_morespecific_(ce, pe, invariant, env));
            return 0;
        }

        if (!cdiag && jl_is_typevar(ce) && num_occurs((jl_tvar_t*)ce,env) > 1)
            cdiag = 1;
        if (!pdiag && jl_is_typevar(pe) && num_occurs((jl_tvar_t*)pe,env) > 1)
            pdiag = 1;

        // in Tuple{a,b...} and Tuple{c,d...} allow b and d to be disjoint
        if (cva && pva && i >= clen-1 && i >= plen-1 && (some_morespecific || (cdiag && !pdiag)))
            return 1;

        int cms = type_morespecific_(ce, pe, invariant, env);

        if (!cms && !sub_msp(ce, pe, env)) {
            /*
              A bound vararg tuple can be more specific despite disjoint elements in order to
              preserve transitivity. For example in
              A = Tuple{Array{T,N}, Vararg{Int,N}} where {T,N}
              B = Tuple{Array, Int}
              C = Tuple{AbstractArray, Int, Array}
              we need A < B < C and A < C.
            */
            return some_morespecific && cva && ckind == JL_VARARG_BOUND && num_occurs((jl_tvar_t*)jl_unwrap_vararg_num(clast), env) > 1;
        }

        // Tuple{..., T} not more specific than Tuple{..., Vararg{S}} if S is diagonal
        if (!cms && i == clen-1 && clen == plen && !cva && pva && eq_msp(ce, pe, env) &&
            jl_is_typevar(ce) && jl_is_typevar(pe) && !cdiag && pdiag)
            return 0;

        if (cms) some_morespecific = 1;
        i++;
    }
    if (cva && pva && clen > plen && (!pdiag || cdiag))
        return 1;
    if (cva && !pva && !some_morespecific)
        return 0;
    return some_morespecific || (cdiag && !pdiag);
}

static size_t tuple_full_length(jl_value_t *t)
{
    size_t n = jl_nparams(t);
    if (n == 0) return 0;
    jl_value_t *last = jl_unwrap_unionall(jl_tparam(t,n-1));
    if (jl_is_vararg(last)) {
        jl_value_t *N = jl_unwrap_vararg_num(last);
        if (jl_is_long(N))
            n += jl_unbox_long(N)-1;
    }
    return n;
}

// Called when a is a bound-vararg and b is not a vararg. Sets the vararg length
// in a to match b, as long as this makes some earlier argument more specific.
static int args_morespecific_fix1(jl_value_t *a, jl_value_t *b, int swap, jl_typeenv_t *env) JL_CANSAFEPOINT
{
    size_t n = jl_nparams(a);
    int taillen = tuple_full_length(b)-n+1;
    if (taillen <= 0)
        return -1;
    assert(jl_is_va_tuple((jl_datatype_t*)a));
    jl_datatype_t *new_a = NULL;
    jl_value_t *e[2] = { jl_unwrap_vararg_num(jl_unwrap_unionall(jl_tparam(a, n-1))), jl_box_long(taillen) };
    JL_GC_PUSH2(&new_a, &e[1]);
    new_a = (jl_datatype_t*)jl_instantiate_type_with((jl_value_t*)a, e, 1);
    int changed = 0;
    for (size_t i = 0; i < n-1; i++) {
        if (jl_tparam(a, i) != jl_tparam(new_a, i)) {
            changed = 1;
            break;
        }
    }
    int ret = -1;
    if (changed) {
        if (eq_msp(b, (jl_value_t*)new_a, env))
            ret = swap;
        else if (swap)
            ret = type_morespecific_(b, (jl_value_t*)new_a, 0, env);
        else
            ret = type_morespecific_((jl_value_t*)new_a, b, 0, env);
    }
    JL_GC_POP();
    return ret;
}

static int count_occurs(jl_value_t *t, jl_tvar_t *v) JL_NOTSAFEPOINT
{
    if (t == (jl_value_t*)v)
        return 1;
    if (jl_is_uniontype(t)) {
        int a = count_occurs(((jl_uniontype_t*)t)->a, v);
        int b = count_occurs(((jl_uniontype_t*)t)->b, v);
        return a > b ? a : b;
    }
    if (jl_is_unionall(t)) {
        if (((jl_unionall_t*)t)->var == v)
            return 0;
        return count_occurs(((jl_unionall_t*)t)->body, v);
    }
    if (jl_is_vararg(t)) {
        jl_vararg_t *vm = (jl_vararg_t*)t;
        if (vm->T) {
            return count_occurs(vm->T, v) + (vm->N ? count_occurs(vm->N, v) : 0);
        }
    }
    if (jl_is_some_Type(t))
        return count_occurs(jl_some_Type_T(t), v);
    if (jl_is_datatype(t)) {
        int i, c=0;
        for(i=0; i < jl_nparams(t); i++)
            c += count_occurs(jl_tparam(t,i), v);
        return c;
    }
    return 0;
}

static int num_occurs(jl_tvar_t *v, jl_typeenv_t *env)
{
    while (env != NULL) {
        if (env->var == v)
            return (int)(ssize_t)env->val;
        env = env->prev;
    }
    return 0;
}

// Return true if `t == Type{Union{}}`, so that `morespecific` ranks `t` above any other
// parameter. This must accept every `t` that subtyping proves `<: Type{Union{}}`, since the
// typemap's `Union{}` pruning relies on that ranking. The rule is sound because `Union{}`
// cannot appear covariantly in a tuple, so such a parameter admits exactly the `Union{}` calls.
int jl_is_typeofbottom_param(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (t == NULL)
        return 0;
    while (1) {
        t = jl_unwrap_unionall(t);
        if (jl_is_typevar(t)) {
            t = ((jl_tvar_t*)t)->ub;
        }
        else if (jl_is_uniontype(t)) {
            if (!jl_is_typeofbottom_param(((jl_uniontype_t*)t)->a))
                return 0;
            t = ((jl_uniontype_t*)t)->b;
        }
        else {
            return is_typeofbottom_typealias(t);
        }
    }
}

static int tuple_cmp_typeofbottom(jl_datatype_t *a, jl_datatype_t *b)
{
    size_t i, la = jl_nparams(a), lb = jl_nparams(b);
    for (i = 0; i < la || i < lb; i++) {
        jl_value_t *pa = i < la ? jl_tparam(a, i) : NULL;
        jl_value_t *pb = i < lb ? jl_tparam(b, i) : NULL;
        assert(jl_typeofbottom_type); // for clang-sa
        int xa = jl_is_typeofbottom_param(pa);
        int xb = jl_is_typeofbottom_param(pb);
        if (xa != xb)
            return xa - xb;
    }
    return 0;
}


#define HANDLE_UNIONALL_A                                               \
    jl_unionall_t *ua = (jl_unionall_t*)a;                              \
    JL_GC_PUSH1(&ua);                                                   \
    if (jl_has_bound_typevars((jl_value_t*)ua->var, env))               \
        ua = jl_rename_unionall(ua);                                    \
    jl_typeenv_t newenv = { ua->var, 0x0, env };                        \
    newenv.val = (jl_value_t*)(intptr_t)count_occurs(ua->body, ua->var); \
    int ans = type_morespecific_(ua->body, b, invariant, &newenv);      \
    JL_GC_POP();                                                        \
    return ans

#define HANDLE_UNIONALL_B                                               \
    jl_unionall_t *ub = (jl_unionall_t*)b;                              \
    JL_GC_PUSH1(&ub);                                                   \
    if (jl_has_bound_typevars((jl_value_t*)ub->var, env))               \
        ub = jl_rename_unionall(ub);                                    \
    jl_typeenv_t newenv = { ub->var, 0x0, env };                        \
    newenv.val = (jl_value_t*)(intptr_t)count_occurs(ub->body, ub->var); \
    int ans = type_morespecific_(a, ub->body, invariant, &newenv);      \
    JL_GC_POP();                                                        \
    return ans

static int type_morespecific_(jl_value_t *a, jl_value_t *b, int invariant, jl_typeenv_t *env)
{
    if (a == b)
        return 0;

    if (jl_is_tuple_type(a) && jl_is_tuple_type(b)) {
        // compare whether a and b have Type{Union{}} included,
        // which makes them instantly the most specific, regardless of all else,
        // for whichever is left most (the left-to-right behavior here ensures
        // we do not need to keep track of conflicts with multiple methods).
        int msp = tuple_cmp_typeofbottom((jl_datatype_t*)a, (jl_datatype_t*)b);
        if (msp)
            return msp > 0;
        // When one is JL_VARARG_BOUND and the other has fixed length,
        // allow the argument length to fix the tvar
        jl_vararg_kind_t akind = jl_va_tuple_kind((jl_datatype_t*)a);
        jl_vararg_kind_t bkind = jl_va_tuple_kind((jl_datatype_t*)b);
        int ans = -1;
        if (akind == JL_VARARG_BOUND && bkind < JL_VARARG_BOUND) {
            ans = args_morespecific_fix1(a, b, 0, env);
            if (ans == 1) return 1;
        }
        if (bkind == JL_VARARG_BOUND && akind < JL_VARARG_BOUND) {
            ans = args_morespecific_fix1(b, a, 1, env);
            if (ans == 0) return 0;
        }
        return tuple_morespecific((jl_datatype_t*)a, (jl_datatype_t*)b, invariant, env);
    }

    if (!invariant) {
        if ((jl_datatype_t*)a == jl_any_type) return 0;
        if ((jl_datatype_t*)b == jl_any_type && !jl_is_typevar(a)) return 1;
    }

    if (jl_is_uniontype(a)) {
        if (jl_is_unionall(b)) {
            HANDLE_UNIONALL_B;
        }
        if (is_union_and_value(a, b))
            return 0;
        // Union a is more specific than b if some element of a is more specific than b, but
        // not vice-versa.
        if (sub_msp(b, a, env))
            return 0;
        jl_uniontype_t *u = (jl_uniontype_t*)a;
        if (type_morespecific_(u->a, b, invariant, env) || type_morespecific_(u->b, b, invariant, env)) {
            if (jl_is_uniontype(b)) {
                jl_uniontype_t *v = (jl_uniontype_t*)b;
                if (type_morespecific_(v->a, a, invariant, env) || type_morespecific_(v->b, a, invariant, env))
                    return 0;
            }
            return 1;
        }
        return 0;
    }

    if (jl_is_some_Type(a) && !invariant) {
        if (b == (jl_value_t*)jl_typeofbottom_type)
            return 0;
        jl_value_t *tp0a = jl_some_Type_T(a);
        if (jl_is_typevar(tp0a)) {
            jl_value_t *ub = ((jl_tvar_t*)tp0a)->ub;
            if (jl_is_kind(b) && !sub_msp((jl_value_t*)jl_any_type, ub, env))
                return 1;
        }
        else if (tp0a == jl_bottom_type) {
            if (sub_msp(b, (jl_value_t*)jl_type_type, env))
                return 1;
        }
        else if (jl_is_kind(b)) {
            return 1;
        }
    }

    if (jl_is_uniontype(b)) {
        if (jl_is_unionall(a)) {
            HANDLE_UNIONALL_A;
        }
        jl_uniontype_t *u = (jl_uniontype_t*)b;
        if (type_morespecific_(a, u->a, invariant, env) || type_morespecific_(a, u->b, invariant, env))
            return !type_morespecific_(b, a, invariant, env);
        return 0;
    }

    if (jl_is_some_Type(a) && jl_is_some_Type(b)) {
        jl_value_t *apara = jl_some_Type_T(a);
        jl_value_t *bpara = jl_some_Type_T(b);
        int afree = jl_has_free_typevars(apara);
        int bfree = jl_has_free_typevars(bpara);
        if (!afree && !bfree && !jl_types_equal(apara, bpara))
            return 0;
        if (type_morespecific_(apara, bpara, 1, env) && (jl_is_typevar(apara) || !afree || bfree))
            return 1;
        if (type_morespecific_(bpara, apara, 1, env) && (jl_is_typevar(bpara) || !bfree || afree))
            return 0;
        if (eq_msp(apara, bpara, env))
            return !afree && bfree;
        return 0;
    }

    if (jl_is_kind(a) && jl_is_typeeq(b) && !invariant) {
        // a kind (e.g. `DataType`) is more specific than an unbounded `Type{T}`
        jl_value_t *tp0b = jl_typeeq_T(b);
        if (jl_is_typevar(tp0b) && sub_msp((jl_value_t*)jl_any_type, ((jl_tvar_t*)tp0b)->ub, env))
            return 1;
    }

    if (jl_is_datatype(a) && jl_is_datatype(b)) {
        jl_datatype_t *tta = (jl_datatype_t*)a, *ttb = (jl_datatype_t*)b;
        // Type{Union{}} is more specific than other types, so TypeofBottom must be too
        if (tta == jl_typeofbottom_type && (is_kind_or_anytype(b) || jl_is_typeeq(b)))
            return 1;
        int super = 0;
        while (tta != jl_any_type) {
            if (tta->name == ttb->name) {
                if (super) {
                    if (!jl_is_typeeq(b)) return 1;
                    jl_value_t *tp0 = jl_typeeq_T(b);
                    if (jl_is_typevar(tp0)) {
                        if (sub_msp((jl_value_t*)jl_any_type, ((jl_tvar_t*)tp0)->ub, env))
                            return 1;
                    }
                }
                assert(jl_nparams(tta) == jl_nparams(ttb));
                int ascore=0, bscore=0, ascore1=0, bscore1=0, adiag=0, bdiag=0;
                for(size_t i=0; i < jl_nparams(tta); i++) {
                    jl_value_t *apara = jl_tparam(tta,i);
                    jl_value_t *bpara = jl_tparam(ttb,i);
                    int afree = jl_has_free_typevars(apara);
                    int bfree = jl_has_free_typevars(bpara);
                    if (!afree && !bfree && !jl_types_equal(apara, bpara))
                        return 0;
                    if (type_morespecific_(apara, bpara, 1, env) && (jl_is_typevar(apara) || !afree || bfree))
                        ascore += 1;
                    else if (type_morespecific_(bpara, apara, 1, env) && (jl_is_typevar(bpara) || !bfree || afree))
                        bscore += 1;
                    else if (eq_msp(apara, bpara, env)) {
                        if (!afree && bfree)
                            ascore += 1;
                        else if (afree && !bfree)
                            bscore += 1;
                    }
                    if (jl_is_typevar(bpara) && !jl_is_typevar(apara) && !jl_is_type(apara))
                        ascore1 = 1;
                    else if (jl_is_typevar(apara) && !jl_is_typevar(bpara) && !jl_is_type(bpara))
                        bscore1 = 1;
                    if (!adiag && jl_is_typevar(apara)) {
                        for(int j=i+1; j < jl_nparams(tta); j++) {
                            if (jl_has_typevar(jl_tparam(tta,j), (jl_tvar_t*)apara)) {
                                adiag = 1; break;
                            }
                        }
                    }
                    if (!bdiag && jl_is_typevar(bpara)) {
                        for(int j=i+1; j < jl_nparams(ttb); j++) {
                            if (jl_has_typevar(jl_tparam(ttb,j), (jl_tvar_t*)bpara)) {
                                bdiag = 1; break;
                            }
                        }
                    }
                }
                if (ascore1 > bscore1)
                    return 1;
                if (bscore1 > ascore1 || bscore > ascore || bdiag > adiag)
                    return 0;
                return ascore > bscore || adiag > bdiag;
            }
            tta = jl_get_super(tta); super = 1;
            if (tta == NULL)
                return 0; // definition in progress
        }
        return 0;
    }

    if (jl_is_typevar(a)) {
        if (jl_is_typevar(b)) {
            return (( type_morespecific_((jl_value_t*)((jl_tvar_t*)a)->ub,
                                         (jl_value_t*)((jl_tvar_t*)b)->ub, 0, env) &&
                     !type_morespecific_((jl_value_t*)((jl_tvar_t*)a)->lb,
                                         (jl_value_t*)((jl_tvar_t*)b)->lb, 0, env)) ||
                    ( type_morespecific_((jl_value_t*)((jl_tvar_t*)b)->lb,
                                         (jl_value_t*)((jl_tvar_t*)a)->lb, 0, env) &&
                     !type_morespecific_((jl_value_t*)((jl_tvar_t*)b)->ub,
                                         (jl_value_t*)((jl_tvar_t*)a)->ub, 0, env)));
        }
        if (!jl_is_type(b))
            return 0;
        if (invariant) {
            if (((jl_tvar_t*)a)->ub == jl_bottom_type)
                return 1;
            if (!jl_has_free_typevars(b))
                return 0;
            if (eq_msp(((jl_tvar_t*)a)->ub, b, env))
                return num_occurs((jl_tvar_t*)a, env) >= 2;
        }
        else {
            // need `{T,T} where T` more specific than `{Any, Any}`
            if (b == (jl_value_t*)jl_any_type && ((jl_tvar_t*)a)->ub == (jl_value_t*)jl_any_type &&
                num_occurs((jl_tvar_t*)a, env) >= 2)
                return 1;
        }
        return type_morespecific_(((jl_tvar_t*)a)->ub, b, 0, env);
    }
    if (jl_is_typevar(b)) {
        if (!jl_is_type(a))
            return 1;
        if (invariant) {
            if (((jl_tvar_t*)b)->ub == jl_bottom_type)
                return 0;
            if (jl_has_free_typevars(a)) {
                if (type_morespecific_(a, ((jl_tvar_t*)b)->ub, 0, env))
                    return 1;
                if (eq_msp(a, ((jl_tvar_t*)b)->ub, env))
                    return num_occurs((jl_tvar_t*)b, env) < 2;
                return 0;
            }
            else {
                if (obviously_disjoint(a, ((jl_tvar_t*)b)->ub, 1))
                    return 0;
                if (type_morespecific_(((jl_tvar_t*)b)->ub, a, 0, env))
                    return 0;
                return 1;
            }
        }
        return type_morespecific_(a, ((jl_tvar_t*)b)->ub, 0, env);
    }

    if (jl_is_unionall(a)) {
        HANDLE_UNIONALL_A;
    }
    if (jl_is_unionall(b)) {
        HANDLE_UNIONALL_B;
    }

    return 0;
}

JL_DLLEXPORT int jl_type_morespecific(jl_value_t *a, jl_value_t *b)
{
    if (obviously_disjoint(a, b, 1))
        return 0;
    if (jl_has_free_typevars(a) || jl_has_free_typevars(b))
        return 0;
    if (jl_subtype(b, a))
        return 0;
    if (jl_subtype(a, b))
        return 1;
    return type_morespecific_(a, b, 0, NULL);
}

JL_DLLEXPORT int jl_type_morespecific_no_subtype(jl_value_t *a, jl_value_t *b)
{
    return type_morespecific_(a, b, 0, NULL);
}

// Equivalent to `jl_type_morespecific` of the signatures, except that more recent
// methods are more specific, iff the methods signatures are type-equal
JL_DLLEXPORT int jl_method_morespecific(jl_method_t *ma, jl_method_t *mb)
{
    jl_value_t *a = (jl_value_t*)ma->sig;
    jl_value_t *b = (jl_value_t*)mb->sig;
    if (obviously_disjoint(a, b, 1))
        return 0;
    if (jl_has_free_typevars(a) || jl_has_free_typevars(b))
        return 0;
    if (jl_subtype(b, a)) {
        if (jl_types_equal(a, b))
            return jl_atomic_load_relaxed(&ma->primary_world) > jl_atomic_load_relaxed(&mb->primary_world);
        return 0;
    }
    if (jl_subtype(a, b))
        return 1;
    return type_morespecific_(a, b, 0, NULL);
}

#ifdef __cplusplus
}
#endif
