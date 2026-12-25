// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <stdlib.h>
#include <setjmp.h>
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

typedef struct JL_GC_TRACKED_TYPE {
    jl_code_info_t *src; // contains the names and number of slots
    jl_method_instance_t *mi; // MethodInstance we're executing, or NULL if toplevel
    jl_code_instance_t *ci; // CodeInstance we're executing (for generated functions)
    jl_module_t *module; // context for globals
    jl_value_t **locals; // slots for holding local slots and ssavalues
    jl_svec_t *sparam_vals; // method static parameters, if eval-ing a method body
    size_t ip; // Leak the currently-evaluating statement index to backtrace capture
    int preevaluation; // use special rules for pre-evaluating expressions (deprecated--only for ccall handling)
    int continue_at; // statement index to jump to after leaving exception handler (0 if none)
    jl_genericmemory_t *sites; // each statement's dispatch cache (see call_sites), or NULL
    const int32_t *dead; // when each SSA value dies, for the GC (see dead_values), or NULL
    size_t nslots, nssa; // the slots and SSA values of src (see frame_set_src)
    size_t world; // the world the frame runs in, which a method body cannot change, or 0
                  // for a top-level thunk, which moves to the latest world as it goes
} interpreter_state;

STATIC_INLINE size_t frame_world(interpreter_state *s) JL_NOTSAFEPOINT
{
    return s->world ? s->world : jl_current_task->world_age;
}


// general alloca rules are incompatible on C and C++, so define a macro that deals with the difference
#ifdef __cplusplus
#define JL_CPPALLOCA(var,n)                                                         \
  var = (decltype(var))alloca((n))
#else
#define JL_CPPALLOCA(var,n)                                                         \
  JL_CC_IGNORE_START("-Wc++-compat")                                               \
  var = alloca((n));                                                                \
  JL_CC_IGNORE_STOP
#endif

#ifdef __clang_gcanalyzer__

extern void JL_GC_ENABLEFRAME(interpreter_state*) JL_NOTSAFEPOINT;

// This is necessary, because otherwise the analyzer considers this undefined
// behavior and terminates the exploration
#define JL_GC_PUSHFRAME(frame,locals,n)     \
  JL_CPPALLOCA(frame, sizeof(*frame)+((n) * sizeof(jl_value_t*)));  \
  memset(&frame[1], 0, sizeof(void*) * n); \
  _JL_GC_PUSHARGS((jl_value_t**)&frame[1], n); \
  locals = (jl_value_t**)&frame[1];

#else

#define JL_GC_ENCODE_PUSHFRAME(n)  ((((size_t)(n))<<2)|JL_GCFRAME_INTERP)

#define JL_GC_PUSHFRAME(frame,locals,n)                                             \
  JL_CPPALLOCA(frame, sizeof(*frame)+(((n)+3)*sizeof(jl_value_t*)));                \
  ((void**)&frame[1])[0] = NULL;                                                    \
  ((void**)&frame[1])[1] = (void*)JL_GC_ENCODE_PUSHFRAME(n);                        \
  ((void**)&frame[1])[2] = jl_pgcstack;                                             \
  memset(&((void**)&frame[1])[3], 0, (n)*sizeof(jl_value_t*));                      \
  jl_pgcstack = (jl_gcframe_t*)&(((void**)&frame[1])[1]);                           \
  locals = &((jl_value_t**)&frame[1])[3];

// we define this separately so that we can populate the frame before we add it to the backtrace
// it's recommended to mark the containing function with NOINLINE, though not essential
#define JL_GC_ENABLEFRAME(frame) \
    jl_signal_fence(); \
    ((void**)&frame[1])[0] = __builtin_frame_address(0);

#endif


static jl_value_t *eval_value_full(jl_value_t *e, interpreter_state *s) JL_CANSAFEPOINT;

// Evaluate the leaves that most expressions are made of here, without the frame of
// eval_value_full, which evaluates everything else (and reports these when they are invalid).
STATIC_INLINE jl_value_t *eval_value(jl_value_t *e, interpreter_state *s) JL_CANSAFEPOINT
{
    if (jl_is_ssavalue(e)) {
        size_t id = ((jl_ssavalue_t*)e)->id - 1;
        if (id < s->nssa && s->locals != NULL)
            return s->locals[s->nslots + id];
    }
    else if (jl_is_slotnumber(e) || jl_is_argument(e)) {
        size_t n = jl_slot_number(e) - 1;
        if (n < s->nslots && s->locals != NULL) {
            jl_value_t *v = s->locals[n];
            if (v != NULL)
                return v;
        }
    }
    else if (jl_is_quotenode(e)) {
        return jl_quotenode_value(e);
    }
    return eval_value_full(e, s);
}
static jl_value_t *eval_body(jl_array_t *stmts, interpreter_state *s, size_t ip, int toplevel) JL_CANSAFEPOINT;

// method definition form

static jl_value_t *eval_methoddef(jl_expr_t *ex, interpreter_state *s) JL_CANSAFEPOINT
{
    jl_value_t **args = jl_array_ptr_data(ex->args);

    // generic function definition
    if (jl_expr_nargs(ex) == 1) {
        jl_value_t **args = jl_array_ptr_data(ex->args);
        jl_sym_t *fname = (jl_sym_t*)args[0];
        jl_module_t *modu = s->module;
        if (jl_is_globalref(fname)) {
            modu = jl_globalref_mod(fname);
            fname = jl_globalref_name(fname);
        }
        if (!jl_is_symbol(fname)) {
            jl_error("method: invalid declaration");
        }
        return jl_declare_const_gf(modu, fname);
    }

    jl_value_t *atypes = NULL, *meth = NULL, *fname = NULL;
    JL_GC_PUSH3(&atypes, &meth, &fname);

    fname = eval_value(args[0], s);
    jl_methtable_t *mt = NULL;
    if (jl_is_mtable(fname))
        mt = (jl_methtable_t*)fname;
    atypes = eval_value(args[1], s);
    meth = eval_value(args[2], s);
    jl_method_t *ret = jl_method_def((jl_svec_t*)atypes, mt, (jl_code_info_t*)meth, s->module);
    JL_GC_POP();
    return (jl_value_t *)ret;
}

// expression evaluator

// Core.apply_type at a statement whose dispatch cache (see call_sites) remembers its last
// application instead: svec(apply_type, arguments..., result). The type cache gives the
// same type for the same arguments, so arguments identical to those make a hit, as in a
// keyword call's NamedTuple{names}, which applies the same constant names every time.
static jl_value_t *apply_type_cached(jl_value_t **argv, size_t nargs, jl_genericmemory_t *sites, size_t i) JL_CANSAFEPOINT
{
    _Atomic(jl_value_t*) *slot = &((_Atomic(jl_value_t*)*)jl_genericmemory_ptr_data(sites))[i];
    jl_svec_t *site = (jl_svec_t*)jl_atomic_load_acquire(slot);
    if (site != NULL && jl_svec_len(site) == nargs + 1 && jl_svecref(site, 0) == argv[0]) {
        size_t j;
        for (j = 1; j < nargs; j++) {
            if (jl_svecref(site, j) != argv[j])
                break;
        }
        if (j == nargs)
            return jl_svecref(site, nargs);
    }
    jl_value_t *result = jl_f_apply_type(NULL, &argv[1], nargs - 1);
    site = NULL;
    JL_GC_PUSH2(&result, &site);
    site = jl_alloc_svec(nargs + 1);
    for (size_t j = 0; j < nargs; j++)
        jl_svecset(site, j, argv[j]);
    jl_svecset(site, nargs, result);
    jl_atomic_store_release(slot, (jl_value_t*)site);
    jl_gc_wb(sites, slot, site);
    JL_GC_POP();
    return result;
}

static jl_value_t *do_call(jl_value_t **args, size_t nargs, interpreter_state *s) JL_CANSAFEPOINT
{
    jl_value_t **argv;
    assert(nargs >= 1);
    JL_GC_PUSHARGS(argv, nargs);
    size_t i;
    for (i = 0; i < nargs; i++)
        argv[i] = eval_value(args[i], s);
    // the call expression's arguments identify the call site
    uint32_t callsite = jl_int32hash_fast((uint32_t)((uintptr_t)args >> 3));
    jl_value_t *result;
    if (s->sites == NULL || s->ip + 2 >= s->sites->length)
        result = jl_apply_generic_site(argv[0], &argv[1], nargs - 1, callsite);
    else if (argv[0] == BUILTIN(apply_type) && nargs > 1)
        result = apply_type_cached(argv, nargs, s->sites, s->ip);
    else
        result = jl_apply_generic_cached(argv[0], &argv[1], nargs - 1, s->sites, s->ip, callsite, frame_world(s));
    JL_GC_POP();
    return result;
}

static jl_value_t *do_invoke(jl_value_t **args, size_t nargs, interpreter_state *s) JL_CANSAFEPOINT
{
    jl_value_t **argv;
    assert(nargs >= 2);
    JL_GC_PUSHARGS(argv, nargs - 1);
    size_t i;
    for (i = 1; i < nargs; i++)
        argv[i-1] = eval_value(args[i], s);
    jl_value_t *result = jl_invoke_target(argv[0], nargs == 2 ? NULL : &argv[1], nargs - 2, args[0]);
    JL_GC_POP();
    return result;
}

// `:invoke_modify`: a modify builtin call whose reduce function the compiler resolved to
// the `CodeInstance` or `MethodInstance` in `args[0]`.
static jl_value_t *do_invoke_modify(jl_value_t **args, size_t nargs, interpreter_state *s) JL_CANSAFEPOINT
{
    jl_value_t **argv;
    assert(nargs >= 2);
    JL_GC_PUSHARGS(argv, nargs - 1);
    size_t i;
    for (i = 1; i < nargs; i++)
        argv[i-1] = eval_value(args[i], s);
    jl_value_t *result = jl_invoke_modify(argv[0], nargs == 2 ? NULL : &argv[1], nargs - 2, args[0]);
    JL_GC_POP();
    return result;
}

// get the global (throwing if null) in the current world
jl_value_t *jl_eval_global_var(jl_module_t *m, jl_sym_t *e, size_t world)
{
    jl_value_t *v = jl_get_global_value(m, e, world);
    if (v == NULL)
        jl_undefined_var_error(e, (jl_value_t*)m);
    return v;
}

// get the global (throwing if null) in the current world, optimized
jl_value_t *jl_eval_globalref(jl_globalref_t *g, size_t world)
{
    jl_value_t *v = jl_get_globalref_value(g, world);
    if (v == NULL)
        jl_undefined_var_error(g->name, (jl_value_t*)g->mod);
    return v;
}

static int jl_source_nslots(jl_code_info_t *src) JL_NOTSAFEPOINT
{
    return jl_array_nrows(src->slotflags);
}

static int jl_source_nssavalues(jl_code_info_t *src) JL_NOTSAFEPOINT
{
    return jl_is_long(src->ssavaluetypes) ? jl_unbox_long(src->ssavaluetypes) : jl_array_nrows(src->ssavaluetypes);
}

static void frame_set_src(interpreter_state *s, jl_code_info_t *src) JL_NOTSAFEPOINT
{
    s->src = src;
    s->nslots = src ? jl_source_nslots(src) : 0;
    s->nssa = src ? jl_source_nssavalues(src) : 0;
}

static void eval_stmt_value(jl_value_t *stmt, interpreter_state *s) JL_CANSAFEPOINT
{
    jl_value_t *res = eval_value(stmt, s);
    s->locals[s->nslots + s->ip] = res;
}

static jl_value_t *eval_expr_tuple(jl_expr_t *ex, interpreter_state *s) JL_CANSAFEPOINT
{
    // evaluate Expr(:tuple, ...)
    // only appears in post-lowered IR in foreignglobal / foreigncall
    assert(ex->head == jl_tuple_sym);
    jl_value_t **argv;
    jl_value_t **args = jl_array_ptr_data(ex->args);
    size_t nargs = jl_expr_nargs(ex);
    JL_GC_PUSHARGS(argv, nargs);
    for (size_t i = 0; i < nargs; i++)
        argv[i] = eval_value(args[i], s);
    jl_value_t *v = jl_f_tuple(NULL, argv, nargs);
    JL_GC_POP();
    return v;
}

static NOINLINE jl_value_t *eval_value_full(jl_value_t *e, interpreter_state *s)
{
    jl_code_info_t *src = s->src;
    if (jl_is_ssavalue(e)) {
        ssize_t id = ((jl_ssavalue_t*)e)->id - 1;
        if (src == NULL || id >= s->nssa || id < 0 || s->locals == NULL)
            jl_error("access to invalid SSAValue");
        else
            return s->locals[s->nslots + id];
    }
    if (jl_is_slotnumber(e) || jl_is_argument(e)) {
        ssize_t n = jl_slot_number(e);
        if (src == NULL || n > s->nslots || n < 1 || s->locals == NULL)
            jl_error("access to invalid slot number");
        jl_value_t *v = s->locals[n - 1];
        if (v == NULL)
            jl_undefined_var_error((jl_sym_t*)jl_array_ptr_ref(src->slotnames, n - 1), (jl_value_t*)jl_local_sym);
        return v;
    }
    if (jl_is_quotenode(e)) {
        return jl_quotenode_value(e);
    }
    if (jl_is_globalref(e)) {
        size_t world = frame_world(s);
        jl_value_t *v = jl_get_binding_value_if_newest(((jl_globalref_t*)e)->binding, world, 0);
        return v ? v : jl_eval_globalref((jl_globalref_t*)e, world);
    }
    if (jl_is_symbol(e)) {  // bare symbols appear in toplevel exprs not wrapped in `thunk`
        return jl_eval_global_var(s->module, (jl_sym_t*)e, jl_current_task->world_age);
    }
    if (jl_is_pinode(e)) {
        jl_value_t *val = eval_value(jl_fieldref_noalloc(e, 0), s);
#ifndef JL_NDEBUG
        JL_GC_PUSH1(&val);
        jl_typeassert(val, jl_fieldref_noalloc(e, 1));
        JL_GC_POP();
#endif
        return val;
    }
    if (jl_is_binding_partition(e)) {
        jl_binding_partition_t *bpart = (jl_binding_partition_t*)e;
        jl_value_t *v = jl_get_binding_partition_leaf_value(bpart);
        if (v == NULL) {
            jl_binding_t *bnd = jl_binding_partition_owner(bpart);
            jl_undefined_var_error(bnd->globalref->name, (jl_value_t*)bnd->globalref->mod);
        }
        return v;
    }
    assert(!jl_is_phinode(e) && !jl_is_phicnode(e) && !jl_is_upsilonnode(e) && "malformed IR");
    if (!jl_is_expr(e))
        return e;
    jl_expr_t *ex = (jl_expr_t*)e;
    jl_value_t **args = jl_array_ptr_data(ex->args);
    size_t nargs = jl_array_nrows(ex->args);
    jl_sym_t *head = ex->head;
    if (head == jl_call_sym) {
        return do_call(args, nargs, s);
    }
    else if (head == jl_invoke_sym) {
        return do_invoke(args, nargs, s);
    }
    else if (head == jl_invoke_modify_sym) {
        return do_invoke_modify(args, nargs, s);
    }
    else if (head == jl_isdefined_sym) {
        jl_value_t *sym = args[0];
        int defined = 0;
        assert(nargs == 1 && "malformed IR");
        if (jl_is_slotnumber(sym) || jl_is_argument(sym)) {
            ssize_t n = jl_slot_number(sym);
            if (src == NULL || n > s->nslots || n < 1 || s->locals == NULL)
                jl_error("access to invalid slot number");
            defined = s->locals[n - 1] != NULL;
        }
        else if (jl_is_globalref(sym) || jl_is_symbol(sym)) {
            jl_error("[Internal Error]: :isdefined on globalref should use `isdefinedglobal`");
        }
        else if (jl_is_expr(sym) && ((jl_expr_t*)sym)->head == jl_static_parameter_sym) {
            ssize_t n = jl_unbox_long(jl_exprarg(sym, 0));
            assert(n > 0);
            if (s->sparam_vals && n <= jl_svec_len(s->sparam_vals)) {
                jl_value_t *sp = jl_svecref(s->sparam_vals, n - 1);
                defined = jl_sparam_defined_value(sp) != NULL;
            }
            else {
                // static parameter val unknown needs to be an error for ccall
                jl_error("could not determine static parameter value");
            }
        }
        else {
            assert(0 && "malformed isdefined expression");
        }
        return defined ? jl_true : jl_false;
    }
    else if (head == jl_throw_undef_if_not_sym) {
        jl_value_t *cond = eval_value(args[1], s);
        assert(jl_is_bool(cond));
        if (cond == jl_false) {
            jl_sym_t *var = (jl_sym_t*)args[0];
            if (var == jl_getfield_undefref_sym)
                jl_throw(jl_undefref_exception);
            else
                jl_undefined_var_error(var, (jl_value_t*)jl_local_sym);
        }
        return jl_nothing;
    }
    else if (head == jl_new_sym) {
        jl_value_t **argv;
        JL_GC_PUSHARGS(argv, nargs);
        for (size_t i = 0; i < nargs; i++)
            argv[i] = eval_value(args[i], s);
        jl_value_t *v = jl_new_structv((jl_datatype_t*)argv[0], &argv[1], nargs - 1);
        JL_GC_POP();
        return v;
    }
    else if (head == jl_splatnew_sym) {
        jl_value_t **argv;
        JL_GC_PUSHARGS(argv, 2);
        argv[0] = eval_value(args[0], s);
        argv[1] = eval_value(args[1], s);
        jl_value_t *v = jl_new_structt((jl_datatype_t*)argv[0], argv[1]);
        JL_GC_POP();
        return v;
    }
    else if (head == jl_new_opaque_closure_sym) {
        jl_value_t **argv;
        JL_GC_PUSHARGS(argv, nargs);
        for (size_t i = 0; i < nargs; i++)
            argv[i] = eval_value(args[i], s);
        JL_NARGSV(new_opaque_closure, 4);
        jl_value_t *ret = (jl_value_t*)jl_new_opaque_closure((jl_tupletype_t*)argv[0], argv[1], argv[2],
            argv[4], argv+5, nargs-5, 1);
        JL_GC_POP();
        return ret;
    }
    else if (head == jl_static_parameter_sym) {
        ssize_t n = jl_unbox_long(args[0]);
        assert(n > 0);
        if (s->sparam_vals && n <= jl_svec_len(s->sparam_vals)) {
            jl_value_t *sp = jl_svecref(s->sparam_vals, n - 1);
            jl_value_t *defval = jl_sparam_defined_value(sp);
            if (defval != NULL)
                return defval;
            if (!s->preevaluation) {
                // look up the parameter name from the method's signature
                jl_unionall_t *sig = (jl_unionall_t*)s->mi->def.method->sig;
                jl_tvar_t *var = NULL;
                for (ssize_t i = n; i > 0; i--) {
                    if (jl_is_unionall(sig)) {
                        var = sig->var;
                        sig = (jl_unionall_t*)sig->body;
                    }
                    else {
                        jl_error("malformed method signature");
                    }
                }
                jl_undefined_var_error(var->name, (jl_value_t*)jl_static_parameter_sym);
            }
            return sp;
        }
        // static parameter val unknown needs to be an error for ccall
        jl_error("could not determine static parameter value");
    }
    else if (head == jl_copyast_sym) {
        return jl_copy_ast(eval_value(args[0], s));
    }
    else if (head == jl_exc_sym) {
        return jl_current_exception(jl_current_task);
    }
    else if (head == jl_boundscheck_sym) {
        return jl_true;
    }
    else if (head == jl_meta_sym || head == jl_coverageeffect_sym || head == jl_inbounds_sym || head == jl_loopinfo_sym ||
             head == jl_aliasscope_sym || head == jl_popaliasscope_sym || head == jl_inline_sym || head == jl_noinline_sym) {
        return jl_nothing;
    }
    else if (head == jl_gc_preserve_begin_sym || head == jl_gc_preserve_end_sym) {
        // Slots stay rooted until reassigned, and dead_values keeps the SSA values a
        // gc_preserve_begin names alive until its gc_preserve_end.
        return jl_nothing;
    }
    else if (head == jl_method_sym && nargs == 1) {
        return eval_methoddef(ex, s);
    }
    else if (head == jl_foreigncall_sym) {
        jl_error("`ccall` requires the compiler");
    }
    else if (head == jl_foreignglobal_sym) {
        assert(nargs == 1 || nargs == 2); // (target[, id])
        jl_value_t *fptr = jl_exprarg(ex, 0);
        if (jl_is_quotenode(fptr)) {
            if (jl_is_string(jl_quotenode_value(fptr)) ||
                jl_is_tuple(jl_quotenode_value(fptr)))
                fptr = jl_quotenode_value(fptr);
        }
        if (jl_is_expr(fptr)) {
            jl_expr_t *fptr_ex = (jl_expr_t*)fptr;
            if (fptr_ex->head == jl_tuple_sym) {
                jl_value_t *v = eval_expr_tuple(fptr_ex, s);
                JL_GC_PUSH1(&v);
                jl_value_t *r = jl_lookup_foreignsymbol(v);
                JL_GC_POP();
                return r;
            }
        } else if (jl_is_tuple(fptr)) {
            return jl_lookup_foreignsymbol(fptr);
        } else if (jl_is_string(fptr)) {
            return jl_lookup_foreignsymbol(fptr);
        } else if (jl_is_quotenode(fptr) && jl_is_symbol(jl_quotenode_value(fptr))) {
            return jl_lookup_foreignsymbol(jl_quotenode_value(fptr));
        }

        jl_value_t *v = eval_value(fptr, s);
        JL_TYPECHK(cglobal, pointer, v);

        JL_GC_PUSH1(&v);
        jl_value_t *r = jl_bitcast((jl_value_t*)jl_voidpointer_type, v);
        JL_GC_POP();

        return r;
    }
    else if (head == jl_cfunction_sym) {
        jl_error("`cfunction` requires the compiler");
    }
    jl_errorf("unsupported or misplaced expression %s", jl_symbol_name(head));
    abort();
}

// whether a statement cannot be part of a phi block, so the block ends before it
STATIC_INLINE int ends_phi_block(jl_value_t *e) JL_NOTSAFEPOINT
{
    return jl_is_expr(e) || jl_is_returnnode(e) || jl_is_gotoifnot(e) ||
           jl_is_gotonode(e) || jl_is_phicnode(e) || jl_is_upsilonnode(e) ||
           jl_is_ssavalue(e);
}

// SSA value lifetimes. An interpreted frame keeps its SSA values in its GC frame, so
// without help a value would stay alive until the frame returns, long after compiled code
// would have let it die. Instead the GC, scanning the frame, leaves out the values that
// are dead at the statement it is running (see jl_gc_clear_dead_interp_slots).
// dead_values computes, once per code object, for each SSA value the last statement at
// which it can be live (by liveness over the control flow graph, with an edge from every
// block of a `try` to its `catch`), and returns them as a table `t`: ns + 1 offsets into
// `t` followed by the indices of the values' slots in the frame's locals, where the values
// whose last live statement is p are those at t[i] for t[p] <= i < t[p + 1]. A value
// whose last live statement is before statement k is dead at k, and stays dead until its
// statement runs again; in particular, the statement being run reads no such value.

typedef struct {
    int32_t *v;
    size_t n, cap;
} dv_vec;

static void dv_push(dv_vec *a, int32_t x) JL_NOTSAFEPOINT
{
    if (a->n == a->cap) {
        a->cap = a->cap ? 2 * a->cap : 16;
        a->v = (int32_t*)realloc_s(a->v, a->cap * sizeof(int32_t));
    }
    a->v[a->n++] = x;
}

// record (SSA index, statement, -1) for each SSA value `e` evaluates
static void dv_scan(jl_value_t *e, int32_t pos, size_t nssa, dv_vec *uses) JL_NOTSAFEPOINT
{
    if (jl_is_ssavalue(e)) {
        size_t id = ((jl_ssavalue_t*)e)->id - 1;
        if (id < nssa) {
            dv_push(uses, (int32_t)id);
            dv_push(uses, pos);
            dv_push(uses, -1);
        }
    }
    else if (jl_is_expr(e)) {
        jl_array_t *args = ((jl_expr_t*)e)->args;
        for (size_t i = 0; i < jl_array_nrows(args); i++)
            dv_scan(jl_array_ptr_ref(args, i), pos, nssa, uses);
    }
    else if (jl_is_pinode(e)) {
        dv_scan(jl_fieldref_noalloc(e, 0), pos, nssa, uses);
    }
}

// Whether to clear the SSA value of statement `st`: only values the statement computes or
// copies from another variable, and not constants, globals or code literals, which stay
// rooted anyway (a global may be reassigned, leaving its old value to this slot until the
// statement runs again). An Upsilon's slot holds its PhiC, and a PhiC's value is set by
// Upsilons, so neither is cleared.
static int dv_defines(jl_value_t *st) JL_NOTSAFEPOINT
{
    if (!jl_is_expr(st))
        return jl_is_ssavalue(st) || jl_is_slotnumber(st) || jl_is_argument(st) ||
               jl_is_pinode(st) || jl_is_enternode(st);
    jl_expr_t *ex = (jl_expr_t*)st;
    jl_sym_t *head = ex->head;
    if (head == jl_assign_sym)
        return !jl_is_slotnumber(jl_exprarg(ex, 0));
    return !(head == jl_leave_sym || head == jl_pop_exception_sym || head == jl_boundscheck_sym ||
             head == jl_meta_sym || head == jl_static_parameter_sym || head == jl_isdefined_sym);
}

static jl_value_t *dead_values(jl_code_info_t *src) JL_CANSAFEPOINT
{
    jl_array_t *stmts = src->code;
    size_t ns = jl_array_nrows(stmts);
    if (ns == 0 || ns + jl_source_nslots(src) >= INT32_MAX / 2 || (size_t)jl_source_nssavalues(src) != ns)
        return jl_nothing;
    // at most ns values are cleared; the table is allocated first so that nothing below
    // can throw while holding the scratch memory
    jl_array_t *table = jl_alloc_array_1d(jl_array_int32_type, 2 * ns + 1);
    int32_t *t = jl_array_data(table, int32_t);
    jl_value_t **code = jl_array_ptr_data(stmts);
    int ok = 1;
    // basic blocks: 1 marks the first statement of a block until they are numbered
    int32_t *blk = (int32_t*)calloc_s(ns * sizeof(int32_t));
    blk[0] = 1;
    for (size_t i = 0; i < ns && ok; i++) {
        jl_value_t *st = code[i];
        intptr_t target = 0; // 1-based, or 0 for none
        if (jl_is_gotonode(st))
            target = jl_gotonode_label(st);
        else if (jl_is_gotoifnot(st))
            target = jl_gotoifnot_label(st);
        else if (jl_is_enternode(st))
            target = jl_enternode_catch_dest(st);
        else if (!jl_is_returnnode(st))
            continue;
        if (target < 0 || (size_t)target > ns || (target == 0 && !jl_is_returnnode(st) && !jl_is_enternode(st)))
            ok = 0;
        else if (target != 0)
            blk[target - 1] = 1;
        if (i + 1 < ns)
            blk[i + 1] = 1;
    }
    if (!ok) {
        free(blk);
        return jl_nothing;
    }
    int32_t nb = 0;
    for (size_t i = 0; i < ns; i++) {
        nb += blk[i];
        blk[i] = nb - 1;
    }
    int32_t *bend = (int32_t*)malloc_s(nb * sizeof(int32_t)); // last statement of each block
    for (size_t i = 0; i < ns; i++)
        bend[blk[i]] = (int32_t)i;
    // control flow edges (from, to), normal ones first
    dv_vec edges = {NULL, 0, 0};
    for (int32_t b = 0; b < nb; b++) {
        jl_value_t *st = code[bend[b]];
        if (jl_is_gotonode(st)) {
            dv_push(&edges, b);
            dv_push(&edges, blk[jl_gotonode_label(st) - 1]);
            continue;
        }
        if (jl_is_returnnode(st))
            continue;
        if (jl_is_gotoifnot(st)) {
            dv_push(&edges, b);
            dv_push(&edges, blk[jl_gotoifnot_label(st) - 1]);
        }
        if (b + 1 < nb) {
            dv_push(&edges, b);
            dv_push(&edges, b + 1);
        }
    }
    size_t nnormal = edges.n / 2;
    // successors over normal edges and into catch blocks, for finding `try` regions
    int32_t *soff = (int32_t*)calloc_s((nb + 1) * sizeof(int32_t));
    int32_t *succ = (int32_t*)malloc_s((nnormal + nb + 1) * sizeof(int32_t));
    for (size_t k = 0; k < nnormal; k++)
        soff[edges.v[2 * k] + 1]++;
    for (int32_t b = 0; b < nb; b++)
        soff[b + 1] += soff[b] + (jl_is_enternode(code[bend[b]]) && jl_enternode_catch_dest(code[bend[b]]) != 0);
    {
        int32_t *fill = (int32_t*)malloc_s(nb * sizeof(int32_t));
        memcpy(fill, soff, nb * sizeof(int32_t));
        for (size_t k = 0; k < nnormal; k++)
            succ[fill[edges.v[2 * k]]++] = edges.v[2 * k + 1];
        for (int32_t b = 0; b < nb; b++) {
            jl_value_t *st = code[bend[b]];
            if (jl_is_enternode(st) && jl_enternode_catch_dest(st) != 0)
                succ[fill[b]++] = blk[jl_enternode_catch_dest(st) - 1];
        }
        free(fill);
    }
    // an exception anywhere in a `try` region reaches its catch block: the region is
    // what control reaches from the `enter` without passing a `leave` of it
    int32_t *mark = (int32_t*)malloc_s(nb * sizeof(int32_t));
    int32_t *mark2 = (int32_t*)malloc_s(nb * sizeof(int32_t));
    int32_t *stack = (int32_t*)malloc_s(nb * sizeof(int32_t));
    for (int32_t b = 0; b < nb; b++)
        mark[b] = mark2[b] = -1;
    for (int32_t e = 0; e < (int32_t)ns; e++) {
        jl_value_t *st = code[e];
        if (!jl_is_enternode(st) || jl_enternode_catch_dest(st) == 0 || (size_t)e + 1 >= ns)
            continue;
        int32_t cb = blk[jl_enternode_catch_dest(st) - 1];
        size_t sp = 0;
        mark[blk[e + 1]] = e;
        stack[sp++] = blk[e + 1];
        while (sp > 0) {
            int32_t r = stack[--sp];
            dv_push(&edges, r);
            dv_push(&edges, cb);
            int left = 0;
            for (int32_t i = r == 0 ? 0 : bend[r - 1] + 1; i <= bend[r] && !left; i++) {
                jl_value_t *li = code[i];
                if (jl_is_expr(li) && ((jl_expr_t*)li)->head == jl_leave_sym) {
                    for (size_t j = 0; j < jl_expr_nargs(li); j++) {
                        jl_value_t *a = jl_exprarg(li, j);
                        if (jl_is_ssavalue(a) && ((jl_ssavalue_t*)a)->id == e + 1)
                            left = 1;
                    }
                }
            }
            if (left)
                continue;
            for (int32_t k = soff[r]; k < soff[r + 1]; k++) {
                if (mark[succ[k]] != e) {
                    mark[succ[k]] = e;
                    stack[sp++] = succ[k];
                }
            }
        }
    }
    for (int32_t b = 0; b < nb; b++)
        mark[b] = -1;
    // predecessors over all edges
    size_t nedges = edges.n / 2;
    int32_t *poff = (int32_t*)calloc_s((nb + 1) * sizeof(int32_t));
    int32_t *pred = (int32_t*)malloc_s((nedges + 1) * sizeof(int32_t));
    for (size_t k = 0; k < nedges; k++)
        poff[edges.v[2 * k + 1] + 1]++;
    for (int32_t b = 0; b < nb; b++)
        poff[b + 1] += poff[b];
    {
        int32_t *fill = (int32_t*)malloc_s(nb * sizeof(int32_t));
        memcpy(fill, poff, nb * sizeof(int32_t));
        for (size_t k = 0; k < nedges; k++)
            pred[fill[edges.v[2 * k + 1]]++] = edges.v[2 * k];
        free(fill);
    }
    // uses: (SSA index, statement, block at whose exit a phi uses it or -1)
    dv_vec uses = {NULL, 0, 0};
    for (size_t i = 0; i < ns && ok; i++) {
        jl_value_t *st = code[i];
        if (jl_is_gotoifnot(st)) {
            dv_scan(jl_gotoifnot_cond(st), i, ns, &uses);
        }
        else if (jl_is_returnnode(st)) {
            if (jl_returnnode_value(st))
                dv_scan(jl_returnnode_value(st), i, ns, &uses);
        }
        else if (jl_is_upsilonnode(st)) {
            if (jl_fieldref_noalloc(st, 0))
                dv_scan(jl_fieldref_noalloc(st, 0), i, ns, &uses);
        }
        else if (jl_is_enternode(st)) {
            if (jl_enternode_scope(st))
                dv_scan(jl_enternode_scope(st), i, ns, &uses);
        }
        else if (jl_is_phinode(st)) {
            // a phi reads its value for an edge on the way from that edge's statement
            jl_array_t *pedges = (jl_array_t*)jl_fieldref_noalloc(st, 0);
            jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(st, 1);
            for (size_t j = 0; j < jl_array_nrows(pedges) && j < jl_array_nrows(values); j++) {
                jl_value_t *v = jl_array_ptr_ref(values, j);
                int32_t from = jl_array_data(pedges, int32_t)[j];
                if (from < 1 || (size_t)from > ns) {
                    ok = 0;
                    break;
                }
                if (v && jl_is_ssavalue(v) && (size_t)(((jl_ssavalue_t*)v)->id - 1) < ns) {
                    dv_push(&uses, ((jl_ssavalue_t*)v)->id - 1);
                    dv_push(&uses, from - 1);
                    dv_push(&uses, blk[from - 1]);
                }
            }
        }
        else if (jl_is_phicnode(st)) {
            // its values name Upsilons, whose slots are never cleared
        }
        else {
            dv_scan(st, i, ns, &uses);
            if (jl_is_expr(st) && ((jl_expr_t*)st)->head == jl_gc_preserve_end_sym) {
                // the values preserved by the matching gc_preserve_begin live until here
                for (size_t j = 0; j < jl_expr_nargs(st); j++) {
                    jl_value_t *tok = jl_exprarg(st, j);
                    if (!jl_is_ssavalue(tok) || (size_t)(((jl_ssavalue_t*)tok)->id - 1) >= ns)
                        continue;
                    jl_value_t *begin = code[((jl_ssavalue_t*)tok)->id - 1];
                    if (jl_is_expr(begin) && ((jl_expr_t*)begin)->head == jl_gc_preserve_begin_sym)
                        dv_scan(begin, i, ns, &uses);
                }
            }
        }
    }
    // the last live statement of each value, from its uses (grouped by value)
    int32_t *last = (int32_t*)malloc_s(ns * sizeof(int32_t));
    size_t nuses = uses.n / 3;
    int32_t *uoff = (int32_t*)calloc_s((ns + 1) * sizeof(int32_t));
    int32_t *uidx = (int32_t*)malloc_s((nuses + 1) * sizeof(int32_t));
    for (size_t k = 0; k < nuses; k++)
        uoff[uses.v[3 * k] + 1]++;
    for (size_t v = 0; v < ns; v++)
        uoff[v + 1] += uoff[v];
    {
        int32_t *fill = (int32_t*)malloc_s(ns * sizeof(int32_t));
        memcpy(fill, uoff, ns * sizeof(int32_t));
        for (size_t k = 0; k < nuses; k++)
            uidx[fill[uses.v[3 * k]]++] = (int32_t)k;
        free(fill);
    }
    // eval_phi_slow stores the values of a phi block (its phis and what lies between them) while
    // the frame's statement is still the one it came from, so those are never cleared
    int in_phis = 0;
    for (size_t i = ns; i-- > 0; ) {
        jl_value_t *st = code[i];
        if (jl_is_phinode(st))
            in_phis = 1;
        else if (ends_phi_block(st))
            in_phis = 0;
        last[i] = in_phis ? -1 : 0;
    }
    size_t nclear = 0;
    for (int32_t v = 0; v < (int32_t)ns && ok; v++) {
        if (last[v] < 0 || !dv_defines(code[v])) {
            last[v] = -1;
            continue;
        }
        int32_t L = v, dblk = blk[v];
        size_t sp = 0;
        // mark: live into the block for v; mark2: live out of the block for v
#define DV_LIVEOUT(P) do { int32_t p_ = (P); \
            if (mark2[p_] != v) { mark2[p_] = v; \
                if (bend[p_] > L) L = bend[p_]; \
                if (p_ != dblk && mark[p_] != v) { mark[p_] = v; stack[sp++] = p_; } } } while (0)
        for (int32_t k = uoff[v]; k < uoff[v + 1]; k++) {
            int32_t pos = uses.v[3 * uidx[k] + 1], ob = uses.v[3 * uidx[k] + 2];
            if (ob >= 0) {
                DV_LIVEOUT(ob);
            }
            else {
                if (pos > L)
                    L = pos;
                if ((blk[pos] != dblk || pos <= v) && mark[blk[pos]] != v) {
                    mark[blk[pos]] = v;
                    stack[sp++] = blk[pos];
                }
            }
        }
        while (sp > 0) {
            int32_t b = stack[--sp];
            for (int32_t k = poff[b]; k < poff[b + 1]; k++)
                DV_LIVEOUT(pred[k]);
        }
#undef DV_LIVEOUT
        last[v] = L;
        nclear++;
    }
    if (ok && nclear > 0) {
        // bucket the values by their last live statement
        memset(t, 0, (ns + 1) * sizeof(int32_t));
        for (size_t v = 0; v < ns; v++)
            if (last[v] >= 0)
                t[last[v] + 1]++;
        t[0] = ns + 1;
        for (size_t p = 0; p < ns; p++)
            t[p + 1] += t[p];
        memcpy(uoff, t, ns * sizeof(int32_t));
        int32_t nslots = jl_source_nslots(src);
        for (size_t v = 0; v < ns; v++)
            if (last[v] >= 0)
                t[uoff[last[v]]++] = nslots + (int32_t)v;
    }
    free(blk); free(bend); free(edges.v); free(soff); free(succ); free(mark); free(mark2);
    free(stack); free(poff); free(pred); free(uses.v); free(uoff); free(uidx); free(last);
    return ok && nclear > 0 ? (jl_value_t*)table : jl_nothing;
}

// phi nodes don't behave like proper instructions, so we require a special interpreter to handle them
static NOINLINE size_t eval_phi_slow(jl_array_t *stmts, interpreter_state *s, size_t ns, size_t to) JL_CANSAFEPOINT
{
    size_t from = s->ip;
    size_t ip = to;
    unsigned nphiblockstmts = 0;
    unsigned last_phi = 0;
    for (ip = to; ip < ns; ip++) {
        jl_value_t *e = jl_array_ptr_ref(stmts, ip);
        if (!jl_is_phinode(e)) {
            if (ends_phi_block(e))
                break;
            // Everything else is allowed in the phi-block for implementation
            // convenience - fall through.
        } else {
            last_phi = nphiblockstmts + 1;
        }
        nphiblockstmts += 1;
    }
    // Cut off the phi block at the last phi node. For global refs that are not
    // actually in the phi block, we want to evaluate them in the regular interpreter
    // loop instead to make sure exception state is set up properly in case they throw.
    nphiblockstmts = last_phi;
    ip = to + last_phi;
    if (nphiblockstmts) {
        jl_value_t **dest = &s->locals[s->nslots + to];
        jl_value_t **phis; // = (jl_value_t**)alloca(sizeof(jl_value_t*) * nphiblockstmts);
        JL_GC_PUSHARGS(phis, nphiblockstmts);
        for (unsigned i = 0; i < nphiblockstmts; i++) {
            jl_value_t *e = jl_array_ptr_ref(stmts, to + i);
            if (!jl_is_phinode(e)) {
                // IR verification guarantees that the only thing that gets
                // evaluated here are constants, so it doesn't matter if we
                // update the locals or the phis, but let's be consistent
                // for simplicity.
                phis[i] = eval_value(e, s);
                continue;
            }
            jl_array_t *edges = (jl_array_t*)jl_fieldref_noalloc(e, 0);
            ssize_t edge = -1;
            size_t closest = to; // implicit edge has `to <= edge - 1 < to + i`
            // this is because we could see the following IR (all 1-indexed):
            //   goto %3 unless %cond
            //   %2 = phi ...
            //   %3 = phi (1)[1 => %a], (2)[2 => %b]
            // from = 1, to = closest = 2, i = 1 --> edge = 2, edge_from = 2, from = 2
            for (unsigned j = 0; j < jl_array_nrows(edges); ++j) {
                size_t edge_from = jl_array_data(edges, int32_t)[j]; // 1-indexed
                if (edge_from == from + 1) {
                    if (edge == -1)
                        edge = j;
                }
                else if (closest < edge_from && edge_from < (to + i + 1)) {
                    // if we found a nearer implicit branch from fall-through,
                    // that occurred since the last explicit branch,
                    // we should use the value from that edge instead
                    edge = j;
                    closest = edge_from;
                }
            }
            jl_value_t *val = NULL;
            unsigned n_oldphi = closest - to;
            if (n_oldphi) {
                // promote this implicit branch to a basic block start
                // and move all phi values to their position in edges
                // note that we might have already processed some phi nodes
                // in this basic block, so we need to be extra careful here
                // to ignore those
                for (unsigned j = 0; j < n_oldphi; j++) {
                    dest[j] = phis[j];
                }
                for (unsigned j = n_oldphi; j < i; j++) {
                    // move the rest to the start of phis
                    phis[j - n_oldphi] = phis[j];
                    phis[j] = NULL;
                }
                from = closest - 1;
                i -= n_oldphi;
                dest += n_oldphi;
                to += n_oldphi;
                nphiblockstmts -= n_oldphi;
            }
            if (edge != -1) {
                // if edges list doesn't contain last branch, or the value is explicitly undefined
                // then this value should be unused.
                jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(e, 1);
                val = jl_array_ptr_ref(values, edge);
                if (val)
                    val = eval_value(val, s);
            }
            phis[i] = val;
        }
        // now move all phi values to their position in edges
        for (unsigned j = 0; j < nphiblockstmts; j++) {
            dest[j] = phis[j];
        }
        JL_GC_POP();
    }
    return ip;
}

// Opportunistic unroll of the first iteration of eval_phi_slow's scan, a performance
// micro-optimization: the next statement almost never starts a phi block, so the call is
// usually skipped.
STATIC_INLINE size_t eval_phi(jl_array_t *stmts, interpreter_state *s, size_t ns, size_t to) JL_CANSAFEPOINT
{
    if (to >= ns || ends_phi_block(jl_array_ptr_ref(stmts, to)))
        return to;
    return eval_phi_slow(stmts, s, ns, to);
}

// Resolve interpreter coverage frames like codegen's append_lineinfo and
// coverageVisitStmt. Deeply nested expansions may lose innermost frames.
#define COVERAGE_MAX_FRAMES 12
typedef struct {
    const char *file[COVERAGE_MAX_FRAMES];
    int32_t line[COVERAGE_MAX_FRAMES];
    int32_t edgeid[COVERAGE_MAX_FRAMES];
    int tracked[COVERAGE_MAX_FRAMES];
    int n;
} coverage_frames_t;

// On failure, `out` may contain a partial frame list and must be discarded.
static int coverage_collect(jl_debuginfo_t *debuginfo, jl_value_t *func,
                            jl_module_t *enclosing, int32_t to, size_t pc,
                            coverage_frames_t *out) JL_NOTSAFEPOINT
{
    while (1) {
        if (!jl_is_symbol(debuginfo->def))
            func = debuginfo->def;
        struct jl_codeloc_t lineidx = jl_uncompress1_codeloc(debuginfo, pc);
        int32_t i = lineidx.loc;
        if (i < 0)
            return 0;
        if (i == 0 && lineidx.to == 0)
            return 0;
        if (pc > 0 && jl_is_debuginfo(debuginfo->linetable)) {
            if (!coverage_collect((jl_debuginfo_t*)debuginfo->linetable, func, enclosing, to, i, out))
                return 0;
        }
        else if (i > 0 && out->n < COVERAGE_MAX_FRAMES) {
            const char *file = jl_cdi_file(debuginfo);
            jl_module_t *modu = func ? jl_debuginfo_module1(func) : NULL;
            // Sysimage source paths are relative; other source paths are absolute.
            if (modu == NULL && jl_isabspath(file))
                modu = enclosing;
            int n = out->n++;
            out->file[n] = file;
            out->line[n] = i;
            if (pc > 0 && jl_is_string(debuginfo->linetable))
                out->line[n] = jl_cdi_firstxy(debuginfo, pc).first;
            out->edgeid[n] = to;
            out->tracked[n] = jl_coverage_enabled_for(modu, file);
        }
        to = lineidx.to;
        if (to == 0)
            return 1;
        pc = lineidx.pc;
        debuginfo = (jl_debuginfo_t*)jl_svecref(debuginfo->edges, to - 1);
        func = NULL;
    }
}

static int coverage_visit_stmt(jl_code_info_t *src, jl_module_t *module,
                               jl_method_instance_t *mi, size_t pc,
                               coverage_frames_t *prev,
                               coverage_frames_t *cur) JL_CANSAFEPOINT
{
    cur->n = 0;
    if (!coverage_collect(src->debuginfo, mi ? (jl_value_t*)mi : NULL, module, 0, pc, cur))
        return 0;
    int d = 0;
    // Keep this in sync with codegen's DebugLineTable::sameframe.
    while (d < cur->n && d < prev->n &&
           cur->line[d] == prev->line[d] && cur->edgeid[d] == prev->edgeid[d])
        d++;
    for (int k = d; k < cur->n; k++)
        if (cur->tracked[k])
            jl_coverage_visit_line(cur->file[k], strlen(cur->file[k]), cur->line[k]);
    return 1;
}

static jl_value_t *eval_body(jl_array_t *stmts, interpreter_state *s, size_t ip, int toplevel)
{
    jl_handler_t __eh;
    size_t ns = jl_array_nrows(stmts);
    jl_task_t *ct = jl_current_task;
    // Top-level coverage is recorded in jl_toplevel_eval_flex.
    int track_coverage = !toplevel && jl_options.code_coverage != JL_LOG_NONE &&
                         !jl_generating_output() && s->src->debuginfo != NULL;
    coverage_frames_t coverage_frames[2];
    coverage_frames_t *prev_coverage = &coverage_frames[0];
    coverage_frames_t *cur_coverage = &coverage_frames[1];
    prev_coverage->n = 0;

    while (1) {
        s->ip = ip;
        if (track_coverage && ip < ns &&
                coverage_visit_stmt(s->src, s->module, s->mi, ip + 1,
                                    prev_coverage, cur_coverage)) {
            coverage_frames_t *tmp = prev_coverage;
            prev_coverage = cur_coverage;
            cur_coverage = tmp;
        }
        if (ip >= ns)
            jl_error("`body` expression must terminate in `return`. Use `block` instead.");
        jl_value_t *stmt = jl_array_ptr_ref(stmts, ip);
        assert(!jl_is_phinode(stmt));
        size_t next_ip = ip + 1;
        assert(!jl_is_phinode(stmt) && !jl_is_phicnode(stmt) && "malformed IR");
        if (jl_is_gotonode(stmt)) {
            next_ip = jl_gotonode_label(stmt) - 1;
        }
        else if (jl_is_gotoifnot(stmt)) {
            jl_value_t *cond = eval_value(jl_gotoifnot_cond(stmt), s);
            if (cond == jl_false) {
                next_ip = jl_gotoifnot_label(stmt) - 1;
            }
            else if (cond != jl_true) {
                jl_type_error("if", (jl_value_t*)jl_bool_type, cond);
            }
        }
        else if (jl_is_returnnode(stmt)) {
            return eval_value(jl_returnnode_value(stmt), s);
        }
        else if (jl_is_upsilonnode(stmt)) {
            jl_value_t *val = jl_fieldref_noalloc(stmt, 0);
            if (val)
                val = eval_value(val, s);
            jl_value_t *phic = s->locals[s->nslots + ip];
            assert(jl_is_ssavalue(phic));
            ssize_t id = ((jl_ssavalue_t*)phic)->id - 1;
            s->locals[s->nslots + id] = val;
        }
        else if (jl_is_enternode(stmt)) {
            jl_enter_handler(ct, &__eh);
            // This is a bit tricky, but supports the implementation of PhiC nodes.
            // They are conceptually slots, but the slot to store to doesn't get explicitly
            // mentioned in the store (aka the "UpsilonNode") (this makes them integrate more
            // nicely with the rest of the SSA representation). In a compiler, we would figure
            // out which slot to store to at compile time when we encounter the statement. We
            // can't quite do that here, but we do something similar: We scan the catch entry
            // block (the only place where PhiC nodes may occur) to find all the Upsilons we
            // can possibly encounter. Then, we remember which slot they store to (we abuse the
            // SSA value result array for this purpose). TODO: We could do this only the first
            // time we encounter a given enter.
            size_t catch_ip = jl_enternode_catch_dest(stmt);
            if (catch_ip) {
                catch_ip -= 1;
                while (catch_ip < ns) {
                    jl_value_t *phicnode = jl_array_ptr_ref(stmts, catch_ip);
                    if (!jl_is_phicnode(phicnode))
                        break;
                    jl_array_t *values = (jl_array_t*)jl_fieldref_noalloc(phicnode, 0);
                    for (size_t i = 0; i < jl_array_nrows(values); ++i) {
                        jl_value_t *val = jl_array_ptr_ref(values, i);
                        assert(jl_is_ssavalue(val));
                        size_t upsilon = ((jl_ssavalue_t*)val)->id - 1;
                        assert(jl_is_upsilonnode(jl_array_ptr_ref(stmts, upsilon)));
                        s->locals[s->nslots + upsilon] = jl_box_ssavalue(catch_ip + 1);
                    }
                    s->locals[s->nslots + catch_ip] = NULL;
                    catch_ip += 1;
                }
                // store current top of exception stack for restore in pop_exception.
            }
            s->locals[s->nslots + ip] = jl_box_ulong(jl_excstack_state(ct));
            if (jl_enternode_scope(stmt)) {
                jl_value_t *old_scope = ct->scope; // Identical to __eh.scope
                // GC preserve the old_scope, since it is not rooted in the `jl_handler_t *`,
                // the newly entered scope is preserved through the current_task.
                JL_GC_PUSH1(&old_scope);
                jl_value_t *new_scope = eval_value(jl_enternode_scope(stmt), s);
                jl_gc_wb_current_task(ct, &ct->scope, new_scope);
                ct->scope = new_scope;
                // Installing a new scope invalidates the cached scoped-default
                // cancellation token (see bound_cancel_default); the handler
                // restore brackets bring the flag back with the scope.
                ct->bound_cancel_default = 0;
                if (!jl_setjmp(__eh.eh_ctx, 0)) {
                    ct->eh = &__eh;
                    eval_body(stmts, s, next_ip, toplevel);
                    jl_unreachable();
                }
                JL_GC_POP();
            }
            else {
                if (!jl_setjmp(__eh.eh_ctx, 0)) {
                    ct->eh = &__eh;
                    eval_body(stmts, s, next_ip, toplevel);
                    jl_unreachable();
                }
            }

            if (s->continue_at) { // means we reached a :leave expression
                jl_eh_restore_state_noexcept(ct, &__eh);
                ip = s->continue_at;
                s->continue_at = 0;
                continue;
            }
            else { // a real exception
                jl_eh_restore_state(ct, &__eh);
                ip = catch_ip;
                assert(jl_enternode_catch_dest(stmt) != 0);
                continue;
            }
        }
        else if (jl_is_expr(stmt)) {
            // Most exprs are allowed to end a BB by fall through
            jl_sym_t *head = ((jl_expr_t*)stmt)->head;
            if (head == jl_assign_sym) {
                jl_value_t *lhs = jl_exprarg(stmt, 0);
                jl_value_t *rhs = eval_value(jl_exprarg(stmt, 1), s);
                if (jl_is_slotnumber(lhs)) {
                    ssize_t n = jl_slot_number(lhs);
                    assert(n <= s->nslots && n > 0);
                    s->locals[n - 1] = rhs;
                }
                else if (jl_is_binding_partition(lhs)) {
                    jl_binding_partition_t *bpart = (jl_binding_partition_t*)lhs;
                    jl_binding_t *bnd = jl_binding_partition_owner(bpart);
                    jl_module_t *mod = bnd->globalref->mod;
                    jl_sym_t *name = bnd->globalref->name;
                    s->locals[s->nslots + s->ip] = rhs;
                    jl_check_binding_currently_writable(bnd, bpart, mod, name);
                    jl_checked_assignment(bnd, bpart, mod, name, rhs);
                }
                else {
                    // This is an unmodeled error. Our frontend only generates
                    // legal `=` expressions, but since GlobalRef used to be legal
                    // here, give a loud error in case any package is modifying
                    // internals.
                    jl_error("Invalid IR: Assignment LHS not a Slot");
                }
            }
            else if (head == jl_leave_sym) {
                int hand_n_leave = 0;
                for (int i = 0; i < jl_expr_nargs(stmt); ++i) {
                    jl_value_t *arg = jl_exprarg(stmt, i);
                    if (arg == jl_nothing)
                        continue;
                    assert(jl_is_ssavalue(arg));
                    jl_value_t *enter_stmt = jl_array_ptr_ref(stmts, ((jl_ssavalue_t*)arg)->id - 1);
                    if (enter_stmt == jl_nothing)
                        continue;
                    hand_n_leave += 1;
                }
                if (hand_n_leave > 0) {
                    assert(hand_n_leave > 0);
                    // equivalent to jl_pop_handler(hand_n_leave), longjmping
                    // to the :enter code above instead, which handles cleanup
                    jl_handler_t *eh = ct->eh;
                    while (--hand_n_leave > 0) {
                        // pop GC frames for any skipped handlers
                        ct->gcstack = eh->gcstack;
                        eh = eh->prev;
                    }
                    // leave happens during normal control flow, but we must
                    // longjmp to pop the eval_body call for each enter.
                    s->continue_at = next_ip;
                    asan_unpoison_task_stack(ct, &eh->eh_ctx);
                    jl_longjmp(eh->eh_ctx, 1);
                }
            }
            else if (head == jl_pop_exception_sym) {
                size_t prev_state = jl_unbox_ulong(eval_value(jl_exprarg(stmt, 0), s));
                jl_restore_excstack(ct, prev_state);
            }
            else if (toplevel) {
                if (head == jl_method_sym && jl_expr_nargs(stmt) > 1) {
                    jl_value_t *res = eval_methoddef((jl_expr_t*)stmt, s);
                    s->locals[s->nslots + s->ip] = res;
                }
                else if (head == jl_toplevel_sym) {
                    jl_value_t *res = jl_toplevel_eval(s->module, stmt);
                    s->locals[s->nslots + s->ip] = res;
                }
                else if (head == jl_latestworld_sym) {
                    ct->world_age = jl_atomic_load_acquire(&jl_world_counter);
                }
                else if (jl_is_toplevel_only_expr(stmt)) {
                    jl_toplevel_eval(s->module, stmt);
                }
                else if (head == jl_meta_sym) {
                    if (jl_expr_nargs(stmt) == 1 && jl_exprarg(stmt, 0) == (jl_value_t*)jl_nospecialize_sym) {
                        jl_set_module_nospecialize(s->module, 1);
                    }
                    if (jl_expr_nargs(stmt) == 1 && jl_exprarg(stmt, 0) == (jl_value_t*)jl_specialize_sym) {
                        jl_set_module_nospecialize(s->module, 0);
                    }
                    if (jl_expr_nargs(stmt) == 2) {
                        if (jl_exprarg(stmt, 0) == (jl_value_t*)jl_optlevel_sym) {
                            if (jl_is_long(jl_exprarg(stmt, 1))) {
                                int n = jl_unbox_long(jl_exprarg(stmt, 1));
                                jl_set_module_optlevel(s->module, n);
                            }
                        }
                        else if (jl_exprarg(stmt, 0) == (jl_value_t*)jl_compile_sym) {
                            if (jl_is_long(jl_exprarg(stmt, 1))) {
                                jl_set_module_compile(s->module, jl_unbox_long(jl_exprarg(stmt, 1)));
                            }
                        }
                        else if (jl_exprarg(stmt, 0) == (jl_value_t*)jl_infer_sym) {
                            if (jl_is_long(jl_exprarg(stmt, 1))) {
                                jl_set_module_infer(s->module, jl_unbox_long(jl_exprarg(stmt, 1)));
                            }
                        }
                        else if (jl_exprarg(stmt, 0) == (jl_value_t*)jl_max_methods_sym) {
                            if (jl_is_long(jl_exprarg(stmt, 1))) {
                                jl_set_module_max_methods(s->module, jl_unbox_long(jl_exprarg(stmt, 1)));
                            }
                        }
                    }
                }
                else {
                    eval_stmt_value(stmt, s);
                }
            }
            else {
                eval_stmt_value(stmt, s);
            }
        }
        else if (jl_is_newvarnode(stmt)) {
            jl_value_t *var = jl_fieldref(stmt, 0);
            assert(jl_is_slotnumber(var));
            ssize_t n = jl_slot_number(var);
            assert(n <= s->nslots && n > 0);
            s->locals[n - 1] = NULL;
        }
        else if (toplevel && jl_is_linenode(stmt)) {
            jl_atomic_store_relaxed(&jl_lineno, jl_linenode_line(stmt));
        }
        else {
            eval_stmt_value(stmt, s);
        }
        ip = eval_phi(stmts, s, ns, next_ip);
    }
    abort();
}

// preparing method IR for interpreter

jl_value_t *jl_code_or_ci_for_interpreter(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world)
{
    jl_value_t *ret = NULL;
    jl_code_info_t *src = NULL;
    if (jl_is_method(mi->def.value)) {
        if (mi->def.method->source) {
            jl_method_t *m = mi->def.method;
            // Acquire pairs with the release publish below: a reader that sees
            // the uncompressed CodeInfo pointer must also see its contents.
            src = (jl_code_info_t*)jl_atomic_load_acquire((_Atomic(jl_value_t*)*)&m->source);
            if (!jl_is_code_info(src)) {
                // Root the compressed blob across the (allocating) decode:
                // another thread interpreting the same method concurrently can
                // win the publish below first, at which point m->source no
                // longer keeps the blob alive while this thread is still
                // reading it.
                jl_value_t *compressed = (jl_value_t*)src;
                JL_GC_PUSH1(&compressed);
                src = jl_uncompress_ir(m, NULL, compressed);
                JL_GC_POP();
                // Replace the method source by the uncompressed version,
                // under the assumption that the interpreter may need to
                // access it frequently. TODO: Have some sort of usage-based
                // cache here. (Concurrent publishes store equivalent copies;
                // last one wins.)
                jl_gc_write_atomic(m, *(_Atomic(jl_value_t*)*)&m->source, jl_value_t,
                                   (jl_value_t*)src, release);
            }
            ret = (jl_value_t*)src;
        }
        else {
            jl_code_instance_t *cache = jl_atomic_load_relaxed(&mi->cache);
            jl_code_instance_t *uninferred = jl_cached_uninferred(cache, world);
            if (!uninferred) {
                assert(mi->def.method->generator);
                src = jl_code_for_staged(mi, world, &uninferred);
            }
            ret = (jl_value_t*)uninferred;
            src = (jl_code_info_t*)jl_atomic_load_relaxed(&uninferred->inferred);
        }
    }
    else {
        jl_code_instance_t *uninferred = jl_cached_uninferred(jl_atomic_load_relaxed(&mi->cache), world);
        ret = (jl_value_t*)uninferred;
        if (ret) {
            src = (jl_code_info_t*)jl_atomic_load_relaxed(&uninferred->inferred);
        }
    }
    if (!src || !jl_is_code_info(src)) {
        jl_throw(jl_new_struct(jl_missingcodeerror_type, (jl_value_t*)mi));
    }
    return ret;
}

jl_code_info_t *jl_code_for_interpreter(jl_method_instance_t *mi, size_t world)
{
    jl_value_t *code_or_ci = jl_code_or_ci_for_interpreter(mi, world);
    if (jl_is_code_instance(code_or_ci))
        return (jl_code_info_t*)jl_atomic_load_relaxed(&((jl_code_instance_t*)code_or_ci)->inferred);
    return (jl_code_info_t*)code_or_ci;
}

// Each method body's cache of the dispatch at each of its statements (see
// jl_apply_generic_cached), a Memory{Any} by statement index followed by the code's
// dead-value table (see frame_dead_values) and the code itself, found by that code. The
// method remembers the caches it last used, which a frame running the same code finds
// without the lock. Top-level thunks, which mostly run once, have none.
jl_genericmemory_t *jl_interp_call_sites JL_GLOBALLY_ROOTED = NULL;
jl_mutex_t jl_interp_call_sites_lock;

static jl_genericmemory_t *call_sites(jl_method_t *m, jl_code_info_t *src, size_t nstmts) JL_CANSAFEPOINT
{
    jl_genericmemory_t *last = m ? jl_atomic_load_acquire(&m->interp_sites) : NULL;
    if (last != NULL && jl_genericmemory_ptr_ref(last, last->length - 1) == (jl_value_t*)src)
        return last;
    JL_LOCK(&jl_interp_call_sites_lock);
    if (jl_interp_call_sites == NULL)
        jl_interp_call_sites = (jl_genericmemory_t*)jl_an_empty_memory_any;
    jl_genericmemory_t *sites = (jl_genericmemory_t*)jl_eqtable_get(jl_interp_call_sites, (jl_value_t*)src, NULL);
    if (sites == NULL) {
        JL_GC_PUSH1(&sites);
        sites = jl_alloc_memory_any(nstmts + 2);
        jl_genericmemory_ptr_set(sites, nstmts + 1, (jl_value_t*)src);
        jl_interp_call_sites = jl_eqtable_put(jl_interp_call_sites, (jl_value_t*)src, (jl_value_t*)sites, NULL);
        JL_GC_POP();
    }
    JL_UNLOCK(&jl_interp_call_sites_lock);
    if (m)
        jl_atomic_store_release(&m->interp_sites, sites);
    return sites;
}

// The dead-value table (see dead_values) of the code that `sites` belongs to, kept after
// its dispatch caches, or NULL if the GC can leave out none of its values.
static const int32_t *frame_dead_values(jl_genericmemory_t *sites, jl_code_info_t *src) JL_CANSAFEPOINT
{
    _Atomic(jl_value_t*) *slot = &((_Atomic(jl_value_t*)*)jl_genericmemory_ptr_data(sites))[sites->length - 2];
    jl_value_t *t = jl_atomic_load_acquire(slot);
    if (t == NULL) {
        jl_value_t *expected = NULL;
        t = dead_values(src);
        // the first table published stays, so the frames using it keep it alive
        if (jl_atomic_cmpswap(slot, &expected, t))
            jl_gc_wb(sites, slot, t);
        else
            t = expected;
    }
    return t == NULL || t == jl_nothing ? NULL : jl_array_data(t, int32_t);
}

// interpreter entry points

jl_value_t *NOINLINE jl_fptr_interpret_call(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *codeinst)
{
    interpreter_state *s;
    jl_method_instance_t *mi = jl_get_ci_mi(codeinst);
    jl_task_t *ct = jl_current_task;
    size_t world = ct->world_age;
    jl_code_info_t *src = NULL;
    // NOTE: from here until `code`/`src` are stored into the GC frame below,
    // they may be reachable only through these locals (a concurrent thread
    // can republish m->source); this stretch must stay free of safepoints.
    jl_value_t *code = jl_code_or_ci_for_interpreter(mi, world);
    jl_code_instance_t *ci = NULL;
    if (jl_is_code_instance(code)) {
        ci = (jl_code_instance_t*)code;
        src = (jl_code_info_t*)jl_atomic_load_relaxed(&ci->inferred);
    } else {
        src = (jl_code_info_t*)code;
    }
    jl_array_t *stmts = src->code;
    assert(jl_typetagis(stmts, jl_array_any_type));
    unsigned nroots = jl_source_nslots(src) + jl_source_nssavalues(src) + 3;
    jl_value_t **locals = NULL;
    JL_GC_PUSHFRAME(s, locals, nroots);
    locals[0] = (jl_value_t*)src;
    locals[1] = (jl_value_t*)stmts;
    s->locals = locals + 3;
    frame_set_src(s, src);
    if (jl_is_module(mi->def.value)) {
        s->module = mi->def.module;
    }
    else {
        s->module = mi->def.method->module;
        size_t defargs = src->nargs;
        int isva = src->isva;
        size_t i;
        s->locals[0] = f;
        assert(isva ? nargs + 2 >= defargs : nargs + 1 == defargs);
        for (i = 1; i < defargs - isva; i++)
            s->locals[i] = args[i - 1];
        if (isva) {
            assert(defargs >= 2);
            s->locals[defargs - 1] = jl_f_tuple(NULL, &args[defargs - 2], nargs + 2 - defargs);
        }
    }
    s->sparam_vals = mi->sparam_vals;
    s->preevaluation = 0;
    s->continue_at = 0;
    s->mi = mi;
    s->ci = ci;
    s->world = world;
    s->sites = call_sites(jl_is_method(mi->def.value) ? mi->def.method : NULL, src, jl_array_nrows(stmts));
    locals[2] = (jl_value_t*)s->sites;
    s->dead = frame_dead_values(s->sites, src);
    s->ip = 0;
    JL_GC_ENABLEFRAME(s);
    jl_value_t *r = eval_body(stmts, s, 0, 0);
    JL_GC_POP();
    return r;
}

JL_DLLEXPORT const jl_callptr_t jl_fptr_interpret_call_addr = &jl_fptr_interpret_call;

jl_value_t *jl_interpret_opaque_closure(jl_opaque_closure_t *oc, jl_value_t **args, size_t nargs)
{
    jl_method_t *source = oc->source;
    jl_code_info_t *code = NULL;
    if (source->source) {
        code = jl_uncompress_ir(source, NULL, (jl_value_t*)source->source);
    }
    else {
        // OC constructed from optimized IR. It'll have a single specialization with optimized code
        // in it that we'll try to interpret.
        jl_svec_t *specializations = (jl_svec_t*)jl_atomic_load_relaxed(&source->specializations);
        assert(jl_is_method_instance(specializations));
        jl_method_instance_t *mi = (jl_method_instance_t *)specializations;
        jl_code_instance_t *ci = jl_atomic_load_relaxed(&mi->cache);
        jl_value_t *src = jl_atomic_load_relaxed(&ci->inferred);
        if (!src) {
            // This can happen if somebody did :new_opaque_closure with broken IR. This is definitely bad
            // and UB, but let's try to be slightly nicer than segfaulting here for people debugging.
            jl_error("Internal Error: Opaque closure with no source at all");
        }
        code = jl_uncompress_ir(source, ci, src);
    }
    interpreter_state *s;
    unsigned nroots = jl_source_nslots(code) + jl_source_nssavalues(code) + 2;
    jl_task_t *ct = jl_current_task;
    size_t last_age = ct->world_age;
    ct->world_age = oc->world;
    jl_value_t **locals = NULL;
    JL_GC_PUSHFRAME(s, locals, nroots);
    locals[0] = (jl_value_t*)oc;
    // The analyzer has some trouble with this
    locals[1] = (jl_value_t*)code;
    JL_GC_PROMISE_ROOTED(code);
    locals[2] = (jl_value_t*)oc->captures;
    s->locals = locals + 2;
    frame_set_src(s, code);
    s->module = source->module;
    s->sparam_vals = NULL;
    s->preevaluation = 0;
    s->continue_at = 0;
    s->mi = NULL;
    s->ci = NULL;
    s->sites = NULL;
    s->dead = NULL;
    s->world = 0;
    size_t defargs = source->nargs;
    int isva = source->isva;
    assert(isva ? nargs + 2 >= defargs : nargs + 1 == defargs);
    for (size_t i = 1; i < defargs - isva; i++)
        s->locals[i] = args[i - 1];
    if (isva) {
        assert(defargs >= 2);
        s->locals[defargs - 1] = jl_f_tuple(NULL, &args[defargs - 2], nargs + 2 - defargs);
    }
    s->ip = 0;
    JL_GC_ENABLEFRAME(s);
    jl_value_t *r = eval_body(code->code, s, 0, 0);
    locals[0] = r; // GC root
    JL_GC_PROMISE_ROOTED(r);
    ct->world_age = last_age;
    jl_typeassert(r, jl_tparam1(jl_typeof(oc)));
    JL_GC_POP();
    return r;
}

jl_value_t *NOINLINE jl_interpret_toplevel_thunk(jl_module_t *m, jl_code_info_t *src)
{
    interpreter_state *s;
    unsigned nroots = jl_source_nslots(src) + jl_source_nssavalues(src);
    JL_GC_PUSHFRAME(s, s->locals, nroots);
    jl_array_t *stmts = src->code;
    assert(jl_typetagis(stmts, jl_array_any_type));
    frame_set_src(s, src);
    s->module = m;
    s->sparam_vals = jl_emptysvec;
    s->continue_at = 0;
    s->mi = NULL;
    s->ci = NULL;
    s->sites = NULL;
    s->dead = NULL;
    s->world = 0;
    s->ip = 0;
    JL_GC_ENABLEFRAME(s);
    jl_value_t *r = eval_body(stmts, s, 0, 1);
    JL_GC_POP();
    return r;
}

// deprecated: do not use this method in new code
// it uses special scoping / evaluation / error rules
// which should instead be handled in lowering
jl_value_t *NOINLINE jl_interpret_toplevel_expr_in(jl_module_t *m, jl_value_t *e, jl_code_info_t *src, jl_svec_t *sparam_vals)
{
    interpreter_state *s;
    jl_value_t **locals;
    JL_GC_PUSHFRAME(s, locals, 0);
    (void)locals;
    s->locals = NULL;
    frame_set_src(s, src);
    s->module = m;
    s->sparam_vals = sparam_vals;
    s->preevaluation = (sparam_vals != NULL);
    s->continue_at = 0;
    s->mi = NULL;
    s->ci = NULL;
    s->sites = NULL;
    s->dead = NULL;
    s->world = 0;
    s->ip = 0;
    JL_GC_ENABLEFRAME(s);
    jl_value_t *v = eval_value(e, s);
    assert(v);
    JL_GC_POP();
    return v;
}

// For the GC, with the frame's thread stopped: clear the SSA slots of the interpreter frame
// whose GC frame is `gcframe` that hold values dead at the statement the frame is running
// (see dead_values). The GC then does not mark them, and as the slots are cleared it does
// not find them again later, after the frame has gone back to an earlier statement, when
// they would point to freed objects. A stack copied out of [lb, ub) is read `offset` away.
JL_DLLEXPORT void jl_gc_clear_dead_interp_slots(jl_gcframe_t *gcframe, uintptr_t offset, uintptr_t lb, uintptr_t ub) JL_NOTSAFEPOINT
{
#define STACK_ADDR(p) ((uintptr_t)(p) >= lb && (uintptr_t)(p) < ub ? (void*)((uintptr_t)(p) + offset) : (void*)(p))
    void **frame = (void**)gcframe - 1; // see JL_GC_PUSHFRAME
    if (*(void**)STACK_ADDR(frame) == NULL)
        return; // not enabled yet (see JL_GC_ENABLEFRAME), so its state may not be set
    interpreter_state *s = (interpreter_state*)STACK_ADDR((interpreter_state*)frame - 1);
    const int32_t *dead = s->dead;
    if (dead == NULL)
        return;
    size_t ip = s->ip < s->nssa ? s->ip : s->nssa;
    jl_value_t **locals = (jl_value_t**)STACK_ADDR(s->locals);
    for (const int32_t *p = dead + dead[0], *end = dead + dead[ip]; p < end; p++)
        locals[*p] = NULL;
#undef STACK_ADDR
}

JL_DLLEXPORT size_t jl_capture_interp_frame(jl_bt_element_t *bt_entry,
        void *stateend, size_t space_remaining)
{
    interpreter_state *s = &((interpreter_state*)stateend)[-1];
    int need_module = !s->mi;
    int required_space = need_module ? 4 : 3;
    if (space_remaining < required_space)
        return 0; // Should not happen
    size_t njlvalues = need_module ? 2 : 1;
    uintptr_t entry_tags = jl_bt_entry_descriptor(njlvalues, 0, JL_BT_INTERP_FRAME_TAG, s->ip);
    bt_entry[0].uintptr = JL_BT_NON_PTR_ENTRY;
    bt_entry[1].uintptr = entry_tags;
    bt_entry[2].jlvalue = s->ci  ? (jl_value_t*)s->ci  :
                          s->mi  ? (jl_value_t*)s->mi  :
                          s->src ? (jl_value_t*)s->src : (jl_value_t*)jl_nothing;
    if (need_module) {
        // If we only have a CodeInfo (s->src), we are in a top level thunk and
        // need to record the module separately.
        bt_entry[3].jlvalue = (jl_value_t*)s->module;
    }
    return required_space;
}


#ifdef __cplusplus
}
#endif
