// This file is a part of Julia. License is MIT: https://julialang.org/license

#include <stdlib.h>
#include <setjmp.h>
#ifdef _OS_WINDOWS_
#include <malloc.h>
#endif
#include "julia.h"
#include "julia_internal.h"
#include "julia_gcext.h" // for `jl_active_task_stack`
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

static jl_value_t *interpret_call(jl_method_instance_t *mi, jl_value_t *f, jl_value_t **args, uint32_t nargs) JL_CANSAFEPOINT;

// An interpreted frame of RCJulia mode is about to make a call: say how many frames are below that
static void rc_set_call_depth(jl_task_t *ct) JL_NOTSAFEPOINT
{
    ct->rc_depth = ct->rc_frames ? ct->rc_frames->depth : 0;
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
    if (__unlikely(jl_current_task->rcjulia)) {
        rc_set_call_depth(jl_current_task);
        result = jl_rc_apply(argv, nargs);
    }
    else if (s->sites == NULL || s->ip + 1 >= s->sites->length)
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
    if (__unlikely(jl_current_task->rcjulia)) {
        // RCJulia mode never runs native code (v1): re-route the
        // invoke target through the interpreter so its operations stay
        // checked. (Only reachable from generated-function-produced IR;
        // uninferred lowered source contains no :invoke.)
        jl_value_t *c = args[0];
        assert(jl_is_code_instance(c) || jl_is_method_instance(c));
        jl_method_instance_t *mi = jl_is_code_instance(c) ?
            jl_get_ci_mi((jl_code_instance_t*)c) : (jl_method_instance_t*)c;
        rc_set_call_depth(jl_current_task);
        jl_value_t *rcresult = interpret_call(mi, argv[0], &argv[1], nargs - 2);
        JL_GC_POP();
        return rcresult;
    }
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
        if (__unlikely(jl_current_task->rcjulia))
            return jl_rc_globalref_value(jl_globalref_mod(e), jl_globalref_name(e), world);
        jl_value_t *v = jl_get_binding_value_if_newest(((jl_globalref_t*)e)->binding, world, 0);
        return v ? v : jl_eval_globalref((jl_globalref_t*)e, world);
    }
    if (jl_is_symbol(e)) {  // bare symbols appear in toplevel exprs not wrapped in `thunk`
        jl_task_t *ct = jl_current_task;
        if (__unlikely(ct->rcjulia))
            return jl_rc_globalref_value(s->module, (jl_sym_t*)e, ct->world_age);
        return jl_eval_global_var(s->module, (jl_sym_t*)e, ct->world_age);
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
        if (__unlikely(jl_current_task->rcjulia)) {
            jl_value_t *v = NULL;
            int kind = jl_rc_partition_constant(bpart, jl_current_task->world_age, &v);
            if (kind < 0)
                jl_capability_error("getglobal");
            if (kind == 0) {
                jl_binding_t *bnd = jl_binding_partition_owner(bpart);
                jl_undefined_var_error(bnd->globalref->name, (jl_value_t*)bnd->globalref->mod);
            }
            return v;
        }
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
        if (__unlikely(jl_current_task->rcjulia))
            jl_rc_check_new(argv[0]);
        jl_value_t *v = jl_new_structv((jl_datatype_t*)argv[0], &argv[1], nargs - 1);
        JL_GC_POP();
        return v;
    }
    else if (head == jl_splatnew_sym) {
        jl_value_t **argv;
        JL_GC_PUSHARGS(argv, 2);
        argv[0] = eval_value(args[0], s);
        argv[1] = eval_value(args[1], s);
        if (__unlikely(jl_current_task->rcjulia))
            jl_rc_check_new(argv[0]);
        jl_value_t *v = jl_new_structt((jl_datatype_t*)argv[0], argv[1]);
        JL_GC_POP();
        return v;
    }
    else if (head == jl_new_opaque_closure_sym) {
        jl_check_rc("new_opaque_closure");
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
        // quoted `Expr` literals materialize a fresh mutable AST copy per
        // evaluation: both a mutable allocation and an egal-unstable result
        jl_check_rc("copyast");
        return jl_copy_ast(eval_value(args[0], s));
    }
    else if (head == jl_exc_sym) {
        return jl_rc_the_exception();
    }
    else if (head == jl_boundscheck_sym) {
        return jl_true;
    }
    else if (head == jl_meta_sym || head == jl_coverageeffect_sym || head == jl_inbounds_sym || head == jl_loopinfo_sym ||
             head == jl_aliasscope_sym || head == jl_popaliasscope_sym || head == jl_inline_sym || head == jl_noinline_sym) {
        return jl_nothing;
    }
    else if (head == jl_gc_preserve_begin_sym || head == jl_gc_preserve_end_sym) {
        // The interpreter generally keeps values that were assigned in this scope
        // rooted. If the interpreter learns to be more aggressive here, we may
        // want to explicitly root these values.
        return jl_nothing;
    }
    else if (head == jl_method_sym && nargs == 1) {
        jl_check_rc("method");
        return eval_methoddef(ex, s);
    }
    else if (head == jl_foreigncall_sym) {
        jl_check_rc("foreigncall");
        jl_error("`ccall` requires the compiler");
    }
    else if (head == jl_foreignglobal_sym) {
        jl_check_rc("foreignglobal");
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
        jl_check_rc("cfunction");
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
                // A trap of RCJulia mode leaves through every handler, `finally`
                // blocks included, without running any of their code: that code
                // could replace or discard it, and has no permitted side effect
                // that anyone could miss.
                if (__unlikely(ct->rcjulia) && jl_rc_uncatchable(ct))
                    jl_rethrow();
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
                    jl_check_rc("setglobal!");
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
        // For dual-body (`if @generated`) methods the interpreter normally
        // runs the fallback source, but under RCJulia mode we prefer
        // the generated expansion: it is what compiled execution uses, and
        // fallback bodies are commonly impure in ways the expansion is not
        // (e.g. `ntuple`'s fallback consults `Base._return_type`). The choice
        // is a fixed function of the mode, so it stays consistent.
        int prefer_expansion = jl_current_task->rcjulia && mi->def.method->generator != NULL;
        if (mi->def.method->source && !prefer_expansion) {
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
// jl_apply_generic_cached), a Memory{Any} by statement index followed by the code itself,
// found by that code. The method remembers the caches it last used, which a frame running
// the same code finds without the lock. Top-level thunks, which mostly run once, have none.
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
        sites = jl_alloc_memory_any(nstmts + 1);
        jl_genericmemory_ptr_set(sites, nstmts, (jl_value_t*)src);
        jl_interp_call_sites = jl_eqtable_put(jl_interp_call_sites, (jl_value_t*)src, (jl_value_t*)sites, NULL);
        JL_GC_POP();
    }
    JL_UNLOCK(&jl_interp_call_sites_lock);
    if (m)
        jl_atomic_store_release(&m->interp_sites, sites);
    return sites;
}

// RCJulia mode (`Core._rcjulia_call`)

// Reject any control flow that could re-execute a statement: termination of
// RCJulia code is structural, not proven. Statement `i` (0-based) is branch
// label `i + 1` (1-based), so a legal (forward) branch target must be
// strictly greater than `i + 1`. `EnterNode` catch destinations are forward
// in front-end-lowered IR, but are checked too since generated functions may
// return arbitrary IR.
static void rc_check_no_backedges(jl_code_info_t *src) JL_CANSAFEPOINT
{
    jl_array_t *stmts = src->code;
    size_t ns = jl_array_nrows(stmts);
    for (size_t i = 0; i < ns; i++) {
        jl_value_t *stmt = jl_array_ptr_ref(stmts, i);
        size_t target = 0;
        if (jl_is_gotonode(stmt))
            target = jl_gotonode_label(stmt);
        else if (jl_is_gotoifnot(stmt))
            target = jl_gotoifnot_label(stmt);
        else if (jl_is_enternode(stmt))
            target = jl_enternode_catch_dest(stmt); // 0 if no catch
        if (target && target <= i + 1)
            jl_capability_error("backedge");
    }
}

// --- well-founded recursion order ---
//
// Re-entering a method that already has an active RCJulia frame is permitted
// only if the arguments strictly decrease in the order defined here:
// structurally smaller types are smaller, and at equal types, smaller values
// interpreted as bitstypes are smaller. The order is well-founded (no
// infinite strictly-decreasing chains), and the method table is frozen
// inside the mode, so an infinite call chain would require infinitely many
// occurrences of some single method — impossible when each successive
// occurrence must decrease. Every call chain is therefore finite by
// construction; the depth cap below is only a physical stack backstop.
//
// TODO: allow methods to supply a custom well-founded relation (cf.
// `Method.recursion_relation` used by inference), checked/trusted per the
// mode's rules.

static size_t rc_type_size(jl_value_t *t) JL_NOTSAFEPOINT;

static size_t rc_term_size(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_type(t) || jl_is_vararg(t))
        return rc_type_size(t);
    return 1; // bits values, symbols and other leaves
}

// number of nodes in the type term, counting non-type parameters as leaves
static size_t rc_type_size(jl_value_t *t) JL_NOTSAFEPOINT
{
    if (jl_is_datatype(t)) {
        size_t sz = 1;
        jl_svec_t *p = ((jl_datatype_t*)t)->parameters;
        for (size_t i = 0; i < jl_svec_len(p); i++)
            sz += rc_term_size(jl_svecref(p, i));
        return sz;
    }
    if (jl_is_uniontype(t))
        return 1 + rc_type_size(((jl_uniontype_t*)t)->a) + rc_type_size(((jl_uniontype_t*)t)->b);
    if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        return 1 + rc_type_size(ua->var->lb) + rc_type_size(ua->var->ub) + rc_type_size(ua->body);
    }
    if (jl_is_vararg(t)) {
        jl_vararg_t *v = (jl_vararg_t*)t;
        return 1 + (v->T ? rc_term_size(v->T) : 0) + (v->N ? rc_term_size(v->N) : 0);
    }
    return 1; // TypeVar occurrences and other leaves
}

// three-way comparison of two isbits values of the same concrete type:
// primitive types compare their bit pattern as an unsigned (little-endian)
// integer; composite types compare field-lexicographically, which never
// looks at padding bytes. Returns -1/0/1, or 2 for incomparable (inline
// union fields, kept out of scope for now).
static int rc_bits_cmp(jl_datatype_t *dt, const char *pa, const char *pb) JL_NOTSAFEPOINT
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
        int c = rc_bits_cmp((jl_datatype_t*)ft, pa + jl_field_offset(dt, i), pb + jl_field_offset(dt, i));
        if (c != 0)
            return c;
    }
    return 0;
}

static int rc_type_smaller(jl_value_t *t, jl_value_t *s) JL_CANSAFEPOINT;

// order on type parameters: types compare as type terms; other parameter
// values (Val payloads, tuple lengths, ...) compare as bits at equal type
static int rc_param_smaller(jl_value_t *p, jl_value_t *q) JL_CANSAFEPOINT
{
    if (jl_is_type(p) && jl_is_type(q))
        return rc_type_smaller(p, q);
    jl_value_t *tp = jl_typeof(p);
    if (tp == jl_typeof(q) && jl_is_datatype(tp) && jl_isbits(tp))
        return rc_bits_cmp((jl_datatype_t*)tp, (const char*)p, (const char*)q) == -1;
    return 0;
}

// structural order on type terms: smaller size is smaller; at equal size,
// the same type constructor may descend lexicographically through its
// parameters (this is what orders `Val{2}` below `Val{3}`)
static int rc_type_smaller(jl_value_t *t, jl_value_t *s)
{
    size_t szt = rc_type_size(t), szs = rc_type_size(s);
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
        if (jl_rc_egal(p, q))
            continue;
        return rc_param_smaller(p, q);
    }
    return 0; // egal
}

// How many fields `rc_is_part` looks at before it gives up. It looks at them in the order of
// their depth, so this limits how far below `b` the part `a` may be, not how large `b` is.
#define JL_RC_MAX_PARTS 1024

// Whether `a` is egal to a value held, at any depth, by the fields of the immutable struct
// `b`. What a mutable object refers to is not a part of it (it can change, or be cyclic).
// The answer is a function of the values: sharing affects neither it nor what is counted. It
// only makes the usual case fast, where `a` was read from `b` and is found by its address.
// Otherwise this can take `JL_RC_MAX_PARTS` comparisons with `a`, each linear in the size of
// `a`. The steps of these are not limited, because then sharing would affect the answer.
static int rc_is_part(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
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
    for (size_t next = 0; !found && next < queue.len && nparts < JL_RC_MAX_PARTS; next += 2) {
        char *data = (char*)queue.items[next];
        jl_datatype_t *dt = (jl_datatype_t*)queue.items[next + 1];
        if (dt->name->mutabl || jl_is_layout_opaque(dt->layout))
            continue;
        size_t nf = jl_datatype_nfields(dt);
        for (size_t i = 0; !found && i < nf && nparts < JL_RC_MAX_PARTS; i++) {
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
        found = jl_rc_egal_data(a, candidates.items[i], (jl_datatype_t*)candidates.items[i + 1]);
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
static int rc_value_smaller(jl_value_t *a, jl_value_t *b) JL_CANSAFEPOINT
{
    if (jl_is_type(a) && jl_is_type(b))
        return rc_type_smaller(a, b);
    jl_datatype_t *ta = (jl_datatype_t*)jl_typeof(a), *tb = (jl_datatype_t*)jl_typeof(b);
    if (ta != tb && rc_type_smaller((jl_value_t*)ta, (jl_value_t*)tb))
        return 1;
    if (ta == tb && jl_isbits(ta))
        return rc_bits_cmp(ta, (const char*)a, (const char*)b) == -1;
    int same_params = ta == tb ||
        (rc_type_size((jl_value_t*)ta) == rc_type_size((jl_value_t*)tb) &&
         jl_egal((jl_value_t*)ta->parameters, (jl_value_t*)tb->parameters));
    return same_params && !tb->name->mutabl && !jl_isbits(tb) && rc_is_part(a, b);
}

// Argument `i` of a frame, or its callable for `i == 0`
static jl_value_t *rc_frame_arg(jl_rc_frame_t *frame, uint32_t i) JL_CANSAFEPOINT
{
    if (frame->f != NULL)
        return i == 0 ? frame->f : frame->args[i - 1];
    uintptr_t p = (uintptr_t)frame->args[i];
    return p & 1 ? jl_new_bits(jl_tparam(frame->mi->specTypes, i), (void*)(p - 1)) : (jl_value_t*)p;
}

// Whether `a` is an object that `b`, of the same type, refers to directly. This is a quick
// answer to the usual case: then `a` and `b` are not egal, and `rc_value_smaller(a, b)`.
static int rc_is_field(jl_value_t *a, jl_value_t *b) JL_NOTSAFEPOINT
{
    jl_datatype_t *dt = (jl_datatype_t*)jl_typeof(a);
    if (dt != (jl_datatype_t*)jl_typeof(b) || dt->name->mutabl || jl_is_layout_opaque(dt->layout) ||
            jl_datatype_nfields(dt) > JL_RC_MAX_PARTS)
        return 0;
    size_t nf = jl_datatype_nfields(dt);
    for (size_t i = 0; i < nf; i++) {
        if (jl_field_isptr(dt, i) && *(jl_value_t**)((char*)b + jl_field_offset(dt, i)) == a)
            return 1;
    }
    return 0;
}

// shortlex over the argument list: fewer arguments is smaller (tuple
// peeling through Vararg methods); at equal length, the first non-egal
// position must decrease. An egal re-entry is never smaller — and under
// the mode's consistency it is guaranteed to diverge, so rejecting it
// loses no terminating program.
static int rc_args_smaller(jl_value_t *newf, jl_value_t **newargs, uint32_t nnew, jl_rc_frame_t *old) JL_CANSAFEPOINT
{
    if (nnew != old->nargs)
        return nnew < old->nargs;
    jl_value_t *b = NULL;
    JL_GC_PUSH1(&b);
    int smaller = 0;
    for (uint32_t i = 0; i <= nnew; i++) {
        jl_value_t *a = i == 0 ? newf : newargs[i - 1];
        b = rc_frame_arg(old, i);
        if (rc_is_field(a, b)) {
            smaller = 1;
            break;
        }
        if (!jl_rc_egal(a, b)) {
            smaller = rc_value_smaller(a, b);
            break;
        }
    }
    JL_GC_POP();
    return smaller;
}

// --- re-entry at other types ---
//
// Generic code re-enters a method for an unrelated purpose: `convert(Int, 3.0)`
// converts a `0` to `Float64` on the way, and the function given to `map` or any
// other higher-order function may call that same function again. Such a call need
// not decrease, but it happens at other types than the calls it is nested in, and
// that can be repeated only so often. So, if the arguments do not decrease, the
// re-entry is still permitted provided that
//  (1) no active frame of the method has the same key, where the key of a call
//      consists of the types of the callable and of the arguments (or for those that
//      are types, the types themselves), and
//  (2) the key is not larger than that of the outermost active frame of the method.
//
// This preserves termination: suppose that infinitely many frames of a method nest.
// Their outermost frame is fixed, and so is the bound of (2). `rc_key_term_size` is
// such that there are only finitely many keys up to any size, since a program cannot
// create type names or symbols under the mode. By (1) each of them justifies at most one
// frame, so from some frame on all are justified by the well-founded order, which has
// no infinite descending chain.

#define RC_KEY_INFINITE (SIZE_MAX / 4)

static size_t rc_key_add(size_t a, size_t b) JL_NOTSAFEPOINT
{
    return a >= RC_KEY_INFINITE || b >= RC_KEY_INFINITE - a ? RC_KEY_INFINITE : a + b;
}

// Like `rc_type_size`, but of a value among the parameters, count the type as well (there are
// infinitely many `Val{x}` with a tuple `x`), and give up on what has no useful bound.
static size_t rc_key_term_size(jl_value_t *t) JL_NOTSAFEPOINT
{
    size_t sz = 1;
    if (jl_is_datatype(t)) {
        jl_svec_t *p = ((jl_datatype_t*)t)->parameters;
        for (size_t i = 0; i < jl_svec_len(p) && sz < RC_KEY_INFINITE; i++)
            sz = rc_key_add(sz, rc_key_term_size(jl_svecref(p, i)));
    }
    else if (jl_is_uniontype(t)) {
        sz = rc_key_add(sz, rc_key_term_size(((jl_uniontype_t*)t)->a));
        sz = rc_key_add(sz, rc_key_term_size(((jl_uniontype_t*)t)->b));
    }
    else if (jl_is_unionall(t)) {
        jl_unionall_t *ua = (jl_unionall_t*)t;
        sz = rc_key_add(sz, rc_key_term_size(ua->var->lb));
        sz = rc_key_add(sz, rc_key_term_size(ua->var->ub));
        sz = rc_key_add(sz, rc_key_term_size(ua->body));
    }
    else if (jl_is_vararg(t)) {
        jl_vararg_t *v = (jl_vararg_t*)t;
        if (v->T)
            sz = rc_key_add(sz, rc_key_term_size(v->T));
        if (v->N)
            sz = rc_key_add(sz, rc_key_term_size(v->N));
    }
    else if (jl_is_some_Type(t)) {
        sz = rc_key_add(sz, rc_key_term_size(jl_some_Type_T(t)));
    }
    else if (jl_is_typevar(t) || jl_is_symbol(t) || t == jl_bottom_type) {
        // a bound type variable (types with free ones are excluded below)
    }
    else if (jl_isbits(jl_typeof(t))) {
        sz = rc_key_add(sz, rc_key_term_size(jl_typeof(t)));
    }
    else if (jl_is_tuple(t)) { // of symbols among others, as in `NamedTuple{(:a, :b)}`
        jl_svec_t *p = ((jl_datatype_t*)jl_typeof(t))->parameters;
        for (size_t i = 0; i < jl_svec_len(p); i++) {
            jl_value_t *pt = jl_svecref(p, i);
            if (pt != (jl_value_t*)jl_symbol_type && !jl_isbits(pt))
                return RC_KEY_INFINITE;
            sz = rc_key_add(sz, rc_key_term_size(pt));
        }
    }
    else {
        return RC_KEY_INFINITE;
    }
    return sz;
}

static jl_value_t *rc_key_of(jl_value_t *a) JL_NOTSAFEPOINT
{
    return jl_is_type(a) ? a : jl_typeof(a);
}

static size_t rc_key_size(jl_value_t *f, jl_value_t **args, uint32_t nargs) JL_NOTSAFEPOINT
{
    size_t sz = 0;
    for (uint32_t i = 0; i <= nargs && sz < RC_KEY_INFINITE; i++) {
        jl_value_t *k = rc_key_of(i == 0 ? f : args[i - 1]);
        // type variables have identity, so there is no end of types with free ones
        sz = rc_key_add(sz, jl_has_free_typevars(k) ? RC_KEY_INFINITE : rc_key_term_size(k));
    }
    return sz;
}

// The same for argument `i` of a frame. `*istype` says whether the argument is a type.
static jl_value_t *rc_frame_key(jl_rc_frame_t *frame, uint32_t i, int *istype) JL_NOTSAFEPOINT
{
    jl_value_t *a = frame->f != NULL ? (i == 0 ? frame->f : frame->args[i - 1]) : frame->args[i];
    *istype = 0;
    if (frame->f == NULL && ((uintptr_t)a & 1))
        return jl_tparam(frame->mi->specTypes, i);
    *istype = !!jl_is_type(a);
    return rc_key_of(a);
}

static size_t rc_frame_key_size(jl_rc_frame_t *frame) JL_NOTSAFEPOINT
{
    size_t sz = 0;
    int istype;
    for (uint32_t i = 0; i <= frame->nargs && sz < RC_KEY_INFINITE; i++) {
        jl_value_t *k = rc_frame_key(frame, i, &istype);
        sz = rc_key_add(sz, jl_has_free_typevars(k) ? RC_KEY_INFINITE : rc_key_term_size(k));
    }
    return sz;
}

static int rc_key_is_new(jl_method_t *method, jl_value_t *f, jl_value_t **args, uint32_t nargs,
                         jl_rc_frame_t *frames) JL_NOTSAFEPOINT
{
    jl_rc_frame_t *outermost = NULL;
    for (jl_rc_frame_t *pf = frames; pf != NULL; pf = pf->prev) {
        if (pf->method != method)
            continue;
        outermost = pf;
        int same = pf->nargs == nargs;
        for (uint32_t i = 0; same && i <= nargs; i++) {
            int istype;
            jl_value_t *a = i == 0 ? f : args[i - 1], *k = rc_frame_key(pf, i, &istype);
            same = !!jl_is_type(a) == istype && jl_egal(rc_key_of(a), k);
        }
        if (same)
            return 0;
    }
    size_t sz = rc_key_size(f, args, nargs);
    return sz < RC_KEY_INFINITE && sz <= rc_frame_key_size(outermost);
}

// `Expr(:new)` may only make immutable objects. It is also possible for a primitive type, without arguments, but then the
// object is memory that nobody has written. Nor for a reference to an element of a `Memory`: one that was not made by
// `memoryrefnew` can point anywhere, and tells where an object is.
void jl_rc_check_new(jl_value_t *t)
{
    if (jl_is_datatype(t) && (jl_is_mutable_datatype(t) || jl_is_primitivetype(t) || jl_is_genericmemoryref_type(t)))
        jl_capability_error("new");
}

// The value of `Expr(:the_exception)`
JL_DLLEXPORT jl_value_t *jl_rc_the_exception(void)
{
    jl_task_t *ct = jl_current_task;
    // front-end-lowered IR only has this in a `catch` block, generated IR may not
    if (__unlikely(ct->rcjulia) && jl_excstack_state(ct) <= ct->rc_excstack)
        jl_capability_error("the_exception");
    return jl_current_exception(ct);
}

// --- compiled code ---
//
// The interpreter defines what a call does under the mode. Compiled code has to have the same
// outcome: the value, the exception, or which operation traps. It is cached like ordinary code,
// but as CodeInstances whose owner is the symbol `rcjulia`, and Compiler/src/restricted.jl says how
// it is made. Every operation that may trap has become a call of the C function that checks it.
// What needs the runtime are the frames, since inlining hides some of them:
//
// A body stands for its own frame and for the frames of the calls inlined into it. If one of these still
// makes calls, the compiler knows that nothing below them comes back to its method, so that nothing would
// be compared with the hidden frame. At its entry
// the body has a guard: there has to be room for all of these frames below the cap,
// and no active frame may be one of a method that it hides (or of its own). Then none of the
// calls that were inlined could have trapped, except if they are nested in one another, which
// the compiler has checked. For the second condition `rc_mask` has a bit for
// each method with an active frame; different methods can share a bit, which makes the guard fail
// more often than needed, but never less.
//
// If the guard does not hold, `jl_rc_invoke_slow` looks at the frames themselves, and either
// finds that all the calls are permitted, or runs this one call in the interpreter. What that calls
// can run compiled again.
//
// A nested entry of the mode at an older world is interpreted (see `rcjulia_call`), so all frames that
// compiled code finds below it are of the same world as its own.
//
// The frames of compiled code are not in `rc_frames` unless something looks for them there: only the code
// for a method that may be called again by what it calls makes a record, right behind the
// guard. Any call whose method has a record already is entered through `jl_rc_invoke_slow`, which compares the
// arguments, and makes the record in any case. If a method only
// calls itself directly, its code compares the arguments itself (`Core._rc_descend`).

// what the compiler says about a CodeInstance: see `RestrictedInfo` in Compiler/src/restricted.jl
#define RC_INFO_RECORD 0x1  // its frame needs a record
#define RC_INFO_REFUSED 0x2 // it can only be interpreted
#define RC_INFO_PRIMITIVE 0x4 // no code of this method ever calls a function, so none is below its frames
static jl_svec_t *rc_code_info(jl_code_instance_t *ci JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT
{
    // `svec(:rcjulia, hidden::SimpleVector, height::Int, flags::Int, reach)` is the first of the `AnalysisResults`
    jl_value_t *r = ci->analysis_results;
    if (r == NULL || jl_datatype_nfields(jl_typeof(r)) != 2)
        return NULL;
    r = *(jl_value_t**)r;
    if (r == NULL || !jl_is_svec(r) || jl_svec_len(r) != 5 || jl_svecref(r, 0) != (jl_value_t*)jl_rcjulia_sym)
        return NULL;
    return (jl_svec_t*)r;
}
static jl_svec_t *rc_info_hidden(jl_svec_t *info JL_PROPAGATES_ROOT) JL_NOTSAFEPOINT { return (jl_svec_t*)jl_svecref(info, 1); }
static size_t rc_info_height(jl_svec_t *info) JL_NOTSAFEPOINT { return jl_unbox_long(jl_svecref(info, 2)); }
static long rc_info_flags(jl_svec_t *info) JL_NOTSAFEPOINT { return jl_unbox_long(jl_svecref(info, 3)); }

// Whether the same is said about the frames of both. If not, they cannot stand for each other, although all
// other facts are the same: what one inference of a method instance in a cycle inlines, another may call.
int jl_rc_same_info(jl_code_instance_t *a, jl_code_instance_t *b)
{
    jl_svec_t *ia = rc_code_info(a), *ib = rc_code_info(b);
    return ia == ib || (ia != NULL && ib != NULL && jl_egal((jl_value_t*)ia, (jl_value_t*)ib));
}

// The guard at the entry of the code of `ci`: at most `maxdepth` frames below, and none of a method with a
// bit in `mask`.
JL_DLLEXPORT enum jl_rc_guard_kind jl_rc_guard(jl_code_instance_t *ci, size_t *maxdepth, uint64_t *mask)
{
    jl_svec_t *info = rc_code_info(ci);
    *maxdepth = 0;
    *mask = 0;
    if (info == NULL || (rc_info_flags(info) & RC_INFO_REFUSED) || rc_info_height(info) > JL_RC_MAX_DEPTH)
        return JL_RC_GUARD_NONE;
    *maxdepth = JL_RC_MAX_DEPTH - rc_info_height(info);
    if (!(rc_info_flags(info) & RC_INFO_PRIMITIVE))
        *mask |= jl_rc_method_bit(jl_get_ci_mi(ci)->def.method);
    jl_svec_t *hidden = rc_info_hidden(info);
    for (size_t i = 0; i < jl_svec_len(hidden); i++)
        *mask |= jl_rc_method_bit(((jl_method_instance_t*)jl_svecref(hidden, i))->def.method);
    return rc_info_flags(info) & RC_INFO_RECORD ? JL_RC_GUARD_RECORD : JL_RC_GUARD_ENTER;
}

// The key (see `rc_key_of`) of argument `i` in all calls of a method instance with the signature
// `types`, or NULL if the signature does not determine it
static jl_value_t *rc_static_key(jl_value_t *types JL_PROPAGATES_ROOT, size_t i, int *istype) JL_NOTSAFEPOINT
{
    jl_value_t *t = jl_tparam(types, i);
    *istype = 0;
    if (jl_is_some_Type(t)) {
        // `TypeEgal{T}` has the one instance `T`. A `TypeEq` has all types that are equal to `T`, which
        // can be other objects also if `T` is a DataType: `Tuple{Union{Int,Float64}}` is equal to a `Union`.
        *istype = 1;
        if (!jl_is_typeegal(t))
            return NULL;
        t = jl_typeegal_T(t);
        return jl_has_free_typevars(t) ? NULL : t;
    }
    return jl_is_concrete_type(t) && !jl_is_kind(t) ? t : NULL;
}

// The size of the key of all calls with the signature `types`, or RC_KEY_INFINITE if that is not known
static size_t rc_static_key_size(jl_value_t *types) JL_NOTSAFEPOINT
{
    if (!jl_is_datatype(types) || jl_is_va_tuple((jl_datatype_t*)types))
        return RC_KEY_INFINITE;
    size_t sz = 0;
    int istype;
    for (size_t i = 0; i < jl_nparams(types); i++) {
        jl_value_t *k = rc_static_key(types, i, &istype);
        sz = rc_key_add(sz, k == NULL ? RC_KEY_INFINITE : rc_key_term_size(k));
    }
    return sz;
}

// What follows from the types alone about a call of `newmi` that is made directly by a frame of
// `oldmi`, of the same method: 1 if the arguments are smaller for all values, plus 2 if
// the key of the call is another one, and not larger.
JL_DLLEXPORT int jl_rc_types_permit(jl_method_instance_t *newmi, jl_method_instance_t *oldmi)
{
    jl_value_t *a = newmi->specTypes, *b = oldmi->specTypes;
    if (!jl_is_datatype(a) || !jl_is_datatype(b) ||
            jl_is_va_tuple((jl_datatype_t*)a) || jl_is_va_tuple((jl_datatype_t*)b))
        return 0;
    size_t na = jl_nparams(a), nb = jl_nparams(b);
    int smaller = na < nb, decided = na != nb, other = na != nb;
    for (size_t i = 0; na == nb && i < na; i++) {
        int ta, tb;
        jl_value_t *ka = rc_static_key(a, i, &ta), *kb = rc_static_key(b, i, &tb);
        int same = ka != NULL && kb != NULL && ta == tb && jl_egal(ka, kb);
        if (ka != NULL && kb != NULL && !same)
            other = 1;
        if (!decided && !(same && (ta || (jl_is_datatype(ka) && jl_is_datatype_singleton((jl_datatype_t*)ka))))) {
            // the first arguments that can differ
            decided = 1;
            smaller = !same && ka != NULL && kb != NULL && ta == tb && rc_type_smaller(ka, kb);
        }
    }
    // (if the size of the old key is not known, nothing is known to be not larger)
    size_t sza = rc_static_key_size(a), szb = rc_static_key_size(b);
    return smaller | (other && sza <= szb && szb < RC_KEY_INFINITE) << 1;
}

// Whether a call of `mi` is permitted by its types (see "re-entry at other types") for all
// values, while the frames of its method in the list that starts with `frames` are active
static int rc_permitted_by_types(jl_method_instance_t *mi, jl_rc_frame_t *frames) JL_NOTSAFEPOINT
{
    jl_value_t *types = mi->specTypes;
    size_t sz = rc_static_key_size(types);
    if (sz >= RC_KEY_INFINITE)
        return 0;
    jl_rc_frame_t *outermost = NULL;
    size_t n = jl_nparams(types);
    for (jl_rc_frame_t *pf = frames; pf != NULL; pf = pf->prev) {
        if (pf->method != mi->def.method)
            continue;
        outermost = pf;
        int same = pf->nargs + 1 == n;
        for (size_t i = 0; same && i < n; i++) {
            int istype, istype2;
            jl_value_t *k = rc_static_key(types, i, &istype), *k2 = rc_frame_key(pf, i, &istype2);
            same = istype == istype2 && jl_egal(k, k2);
        }
        if (same)
            return 0;
    }
    return outermost == NULL || sz <= rc_frame_key_size(outermost);
}

// Whether the interpreter would permit this call, with `depth` frames below it, and all those
// that the code of `mi` hides
static int rc_admit(jl_task_t *ct, jl_svec_t *info, jl_method_instance_t *mi, size_t depth,
                    jl_value_t *f, jl_value_t **args, uint32_t nargs) JL_CANSAFEPOINT
{
    if ((rc_info_flags(info) & RC_INFO_REFUSED) || depth + rc_info_height(info) > JL_RC_MAX_DEPTH)
        return 0;
    jl_method_t *method = mi->def.method;
    if (ct->rc_mask & jl_rc_method_bit(method)) {
        for (jl_rc_frame_t *pf = ct->rc_frames; pf != NULL; pf = pf->prev) {
            if (pf->method == method) {
                if (!rc_args_smaller(f, args, nargs, pf) && !rc_key_is_new(method, f, args, nargs, pf))
                    return 0;
                break;
            }
        }
    }
    jl_svec_t *hidden = rc_info_hidden(info);
    for (size_t i = 0; i < jl_svec_len(hidden); i++) {
        jl_method_instance_t *h = (jl_method_instance_t*)jl_svecref(hidden, i);
        if ((ct->rc_mask & jl_rc_method_bit(h->def.method)) && !rc_permitted_by_types(h, ct->rc_frames))
            return 0;
    }
    return 1;
}

// Note a frame of `mi`, with the given number of frames up to this one
static void rc_log_frame(jl_rc_log_t *log, jl_method_instance_t *mi, size_t depth) JL_CANSAFEPOINT
{
    if (log->calls-- == 0)
        jl_capability_error("fold"); // takes too long
    if (depth > log->height)
        log->height = depth;
    for (size_t i = jl_array_nrows(log->mis); i-- > 0; ) {
        if (jl_array_ptr_ref(log->mis, i) == (jl_value_t*)mi)
            return;
    }
    jl_array_ptr_1d_push(log->mis, (jl_value_t*)mi);
}

static void rc_push_frame(jl_task_t *ct, jl_rc_frame_t *frame, jl_method_t *method, size_t depth,
                          jl_value_t *f, jl_value_t **args, uint32_t nargs) JL_NOTSAFEPOINT
{
    frame->method = method;
    frame->f = f;
    frame->args = args; // rooted by the calling frame for this frame's extent
    frame->nargs = nargs;
    frame->depth = depth;
    frame->mask = ct->rc_mask | (method ? jl_rc_method_bit(method) : 0);
    frame->prev = ct->rc_frames;
    frame->mi = NULL;
    ct->rc_frames = frame;
    ct->rc_mask = frame->mask;
    // exceptional exits restore both via the handler chain (see jl_eh_restore_state)
}
static void rc_pop_frame(jl_task_t *ct, jl_rc_frame_t *frame) JL_NOTSAFEPOINT
{
    ct->rc_frames = frame->prev;
    ct->rc_mask = frame->prev ? frame->prev->mask : 0;
}

// A call whose guard does not hold, or whose frame needs a record
JL_DLLEXPORT jl_value_t *jl_rc_invoke_slow(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *ci)
{
    jl_task_t *ct = jl_current_task;
    jl_method_instance_t *mi = jl_get_ci_mi(ci);
    jl_callptr_t invoke = jl_atomic_load_acquire(&ci->invoke);
    jl_svec_t *info = rc_code_info(ci);
    size_t depth = ct->rc_depth;
    assert(ct->rcjulia && !(depth & JL_RC_ADMITTED));
    if (invoke == NULL || info == NULL || !rc_admit(ct, info, mi, depth, f, args, nargs))
        return interpret_call(mi, f, args, nargs);
    jl_rc_frame_t rcframe;
    rc_push_frame(ct, &rcframe, mi->def.method, depth + 1, f, args, nargs);
    ct->rc_depth = depth | JL_RC_ADMITTED;
    jl_value_t *r = invoke(f, args, nargs, ci);
    rc_pop_frame(ct, &rcframe);
    return r;
}

// Whether `newargs` precede `oldargs` in the order of recursion, where all arguments in front of
// these are egal, and `rest` is the answer if all of these are, too
int jl_rc_descends(int rest, jl_value_t **newargs, jl_value_t **oldargs, size_t n)
{
    for (size_t i = 0; i < n; i++) {
        if (rc_is_field(newargs[i], oldargs[i]))
            return 1;
        if (!jl_rc_egal(newargs[i], oldargs[i]))
            return rc_value_smaller(newargs[i], oldargs[i]);
    }
    return rest;
}

// at the start of each `catch` block of compiled code (compare `eval_body`)
JL_DLLEXPORT void jl_rc_catch(void)
{
    if (jl_rc_uncatchable(jl_current_task))
        jl_rethrow();
}

// --- for tests: which engine runs, and whether it did

static _Atomic(int) rc_compile = 1;
static _Atomic(int) rc_count_calls = 0;
static _Atomic(uint64_t) rc_compiled_calls = 0;
static _Atomic(uint64_t) rc_compiler_errors = 0;

// With 0, everything is interpreted from now on. Returns the last setting.
JL_DLLEXPORT int jl_rc_set_compile(int compile)
{
    return jl_atomic_exchange(&rc_compile, compile);
}

// The number of outermost calls that ran compiled code. They are only counted once somebody has asked, because all
// threads would write to this at each entry of the mode.
JL_DLLEXPORT uint64_t jl_rc_compiled_calls(void)
{
    jl_atomic_store_relaxed(&rc_count_calls, 1);
    return jl_atomic_load_relaxed(&rc_compiled_calls);
}

// How often the compiler failed with an error, after which the interpreter runs the method. So the outcome is still
// right, but this is a mistake in the compiler.
JL_DLLEXPORT uint64_t jl_rc_compiler_errors(void)
{
    return jl_atomic_load_relaxed(&rc_compiler_errors);
}

// The compiler needs a lot of stack. An overflow would be reported as an error of its own, so
// what is called with less than this left is interpreted.
#define RC_COMPILE_STACK ((size_t)2 << 20)

int jl_rc_stack_for_compiler(jl_task_t *ct)
{
    char *active_start, *active_end, *total_start, *total_end;
    jl_active_task_stack(ct, &active_start, &active_end, &total_start, &total_end);
    // (for the task that runs, `active_start` is the end of what is used)
    return total_start == NULL || active_start < total_start || (size_t)(active_start - total_start) >= RC_COMPILE_STACK;
}

// `invoke` of a CodeInstance that stands for the code of another method instance, which is its edge
static jl_value_t *rc_fptr_other(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *ci) JL_CANSAFEPOINT
{
    jl_code_instance_t *other = (jl_code_instance_t*)jl_svecref(jl_atomic_load_relaxed(&ci->edges), 0);
    return jl_atomic_load_acquire(&other->invoke)(f, args, nargs, other);
}

// Note that the calls of `mi` at `world` run the code `other` of another method instance, or are interpreted if that is
// NULL, in the latter case for good if `forever`.
static jl_code_instance_t *rc_note_code(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world, jl_code_instance_t *other,
                                        int forever) JL_CANSAFEPOINT
{
    jl_code_instance_t *ci = NULL;
    if (other == NULL) {
        size_t max_world = forever ? ~(size_t)0 : world;
        // One such note is enough: the interpreter has the right outcome in every world, so its range may contain
        // worlds in which nobody has asked.
        JL_LOCK(&mi->def.method->writelock);
        for (ci = jl_atomic_load_relaxed(&mi->cache); ci; ci = jl_atomic_load_relaxed(&ci->next)) {
            if (ci->owner == (jl_value_t*)jl_rcjulia_sym && jl_atomic_load_relaxed(&ci->invoke) == jl_fptr_interpret_call &&
                rc_code_info(ci) == NULL) {
                if (world < jl_atomic_load_relaxed(&ci->min_world))
                    jl_atomic_store_relaxed(&ci->min_world, world);
                if (max_world > jl_atomic_load_relaxed(&ci->max_world))
                    jl_atomic_store_relaxed(&ci->max_world, max_world);
                break;
            }
        }
        JL_UNLOCK(&mi->def.method->writelock);
        if (ci == NULL) {
            ci = jl_new_codeinst(mi, (jl_value_t*)jl_rcjulia_sym, (jl_value_t*)jl_any_type, (jl_value_t*)jl_any_type,
                                 NULL, NULL, 0, world, max_world, 0, jl_nothing, NULL, jl_emptysvec);
            jl_atomic_store_release(&ci->invoke, jl_fptr_interpret_call);
            jl_mi_cache_insert(mi, ci);
        }
        return ci;
    }
    // This is valid as long as `other` is, so it is among the backedges of that.
    jl_svec_t *edges = jl_svec1(other);
    JL_GC_PUSH2(&ci, &edges);
    size_t max_world = jl_atomic_load_relaxed(&other->max_world);
    ci = jl_new_codeinst(mi, (jl_value_t*)jl_rcjulia_sym, (jl_value_t*)jl_any_type, (jl_value_t*)jl_any_type,
                         NULL, NULL, 0, jl_atomic_load_relaxed(&other->min_world), max_world == ~(size_t)0 ? world : max_world,
                         0, other->analysis_results, NULL, edges);
    jl_atomic_store_release(&ci->invoke, rc_fptr_other);
    jl_mi_cache_insert(mi, ci);
    if (max_world == ~(size_t)0) {
        JL_LOCK(&world_counter_lock);
        if (jl_atomic_load_relaxed(&other->max_world) == ~(size_t)0) {
            jl_method_instance_add_backedge(jl_get_ci_mi(other), NULL, ci);
            jl_atomic_store_relaxed(&ci->max_world, ~(size_t)0);
        }
        JL_UNLOCK(&world_counter_lock);
    }
    JL_GC_POP();
    return ci;
}

// The code that calls of `mi` run at `world`, or NULL to interpret this one
static jl_code_instance_t *rc_code_for(jl_method_instance_t *mi JL_PROPAGATES_ROOT, size_t world) JL_CANSAFEPOINT
{
    jl_task_t *ct = jl_current_task;
    if (ct->rc_interpret || !jl_atomic_load_relaxed(&rc_compile))
        return NULL;
    jl_code_instance_t *ci = jl_atomic_load_relaxed(&mi->cache);
    for (; ci; ci = jl_atomic_load_relaxed(&ci->next)) {
        if (ci->owner == (jl_value_t*)jl_rcjulia_sym && jl_atomic_load_relaxed(&ci->min_world) <= world &&
            world <= jl_atomic_load_relaxed(&ci->max_world) && jl_atomic_load_acquire(&ci->invoke) != NULL)
            return ci;
    }
    if (jl_options.compile_enabled == JL_OPTIONS_COMPILE_OFF || jl_options.compile_enabled == JL_OPTIONS_COMPILE_MIN ||
            !jl_is_method(mi->def.value) || jl_typeinf_func == NULL || jl_get_module_infer(mi->def.method->module) == 0)
        return NULL;
    // Not from inside of the compiler (a finalizer can get here), and this task may
    // be compiling this very method already.
    if ((ct->reentrant_timing & 0b1111) >= 0b10 || !jl_rc_stack_for_compiler(ct) ||
            jl_engine_hasreserved(mi, (jl_value_t*)jl_rcjulia_sym))
        return NULL;
    int failed = 0; // changed inside of `jl_rc_type_infer` only
    jl_rc_state_t last_rc;
    jl_rc_save(ct, &last_rc);
    JL_TRY {
        jl_rc_clear(ct);
        ci = jl_rc_type_infer(mi, world, &failed);
        jl_rc_resume(ct, &last_rc);
    }
    JL_CATCH {
        jl_rc_resume(ct, &last_rc); // an interruption
        jl_rethrow();
    }
    if (failed)
        jl_atomic_fetch_add_relaxed(&rc_compiler_errors, 1);
    if (ci != NULL && jl_atomic_load_acquire(&ci->invoke) != NULL) {
        jl_method_instance_t *other = jl_get_ci_mi(ci);
        if (other == mi)
            return ci;
        // It was compiled for the more general signature that all calls like this one share. (That code
        // cannot be used if it does not know the static parameters of this call.)
        if (!jl_egal((jl_value_t*)mi->sparam_vals, (jl_value_t*)other->sparam_vals))
            ci = NULL;
    }
    else {
        ci = NULL;
    }
    return rc_note_code(mi, world, ci, failed);
}

// Apply `args` (with args[0] the callable) under RCJulia mode.
// Builtins and intrinsics carry their traps in their C implementations, so
// they may run their (native) fptrs; generic methods run the code that was compiled for
// the mode, or in the interpreter, so that every primitive operation they perform stays checked.
JL_DLLEXPORT jl_value_t *jl_rc_apply(jl_value_t **args, size_t nargs)
{
    jl_task_t *ct = jl_current_task;
    assert(ct->rcjulia);
    assert(nargs >= 1);
    jl_value_t *f = args[0];
    if (jl_isa(f, (jl_value_t*)jl_builtin_type) || jl_typeof(f) == (jl_value_t*)jl_intrinsic_type) {
        // only compiled code may use these, and that calls them directly
        if (__unlikely(f == BUILTIN(_rc_apply) || f == BUILTIN(_rc_descend) ||
                       f == BUILTIN(_rc_new) || f == BUILTIN(_rc_trap)))
            jl_capability_error(jl_symbol_name(((jl_datatype_t*)jl_typeof(f))->name->singletonname));
        return jl_apply(args, nargs);
    }
    if (jl_is_opaque_closure(f))
        jl_capability_error("opaque_closure");
    size_t world = ct->world_age;
    jl_method_instance_t *mi = jl_method_lookup(args, nargs, world);
    if (mi == NULL)
        jl_method_error(f, &args[1], nargs, world);
    JL_GC_PROMISE_ROOTED(mi); // rooted through the method's specialization cache
    jl_code_instance_t *ci = rc_code_for(mi, world);
    if (ci == NULL)
        return interpret_call(mi, f, &args[1], nargs - 1);
    jl_svec_t *info = rc_code_info(ci);
    if (info == NULL || (rc_info_flags(info) & RC_INFO_REFUSED))
        return interpret_call(mi, f, &args[1], nargs - 1); // (there may be a function that does only this)
    if (__unlikely(jl_atomic_load_relaxed(&rc_count_calls)) && ct->rc_depth == 0)
        jl_atomic_fetch_add_relaxed(&rc_compiled_calls, 1);
    if (ct->rc_mask & jl_rc_method_bit(mi->def.method))
        return jl_rc_invoke_slow(f, &args[1], nargs - 1, ci); // the guard would not hold
    return jl_atomic_load_acquire(&ci->invoke)(f, &args[1], nargs - 1, ci);
}

// interpreter entry points

static jl_value_t *NOINLINE interpret_call(jl_method_instance_t *mi, jl_value_t *f, jl_value_t **args, uint32_t nargs)
{
    interpreter_state *s;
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
    // The RCJulia checks below may throw before eval_body ever assigns
    // s->ip; leaving it uninitialized would put stack garbage into any
    // captured backtrace frame.
    s->ip = 0;
    s->mi = mi;
    s->ci = ci;
    s->world = world;
    s->sites = call_sites(jl_is_method(mi->def.value) ? mi->def.method : NULL, src, jl_array_nrows(stmts));
    locals[2] = (jl_value_t*)s->sites;
    JL_GC_ENABLEFRAME(s);
    jl_rc_frame_t rcframe;
    int rc = ct->rcjulia != 0;
    if (__unlikely(rc)) {
        rc_check_no_backedges(src);
        size_t depth = ct->rc_depth + 1;
        if (depth > JL_RC_MAX_DEPTH)
            jl_capability_error("depth_limit");
        jl_method_t *method = jl_is_method(mi->def.value) ? mi->def.method : NULL;
        if (method != NULL) {
            // well-founded recursion: compare against the innermost active
            // frame of the same method (adjacent decreases suffice for
            // well-foundedness; no transitivity needed), unless this is an
            // unrelated use of the method at other types
            for (jl_rc_frame_t *pf = ct->rc_frames; pf != NULL; pf = pf->prev) {
                if (pf->method == method) {
                    if (!rc_args_smaller(f, args, nargs, pf) &&
                        !rc_key_is_new(method, f, args, nargs, pf))
                        jl_capability_error("recursion");
                    break;
                }
            }
        }
        if (__unlikely(ct->rc_log != NULL))
            rc_log_frame(ct->rc_log, mi, depth);
        rc_push_frame(ct, &rcframe, method, depth, f, args, nargs);
    }
    jl_value_t *r = eval_body(stmts, s, 0, 0);
    if (__unlikely(rc))
        rc_pop_frame(ct, &rcframe);
    JL_GC_POP();
    return r;
}

jl_value_t *NOINLINE jl_fptr_interpret_call(jl_value_t *f, jl_value_t **args, uint32_t nargs, jl_code_instance_t *codeinst)
{
    return interpret_call(jl_get_ci_mi(codeinst), f, args, nargs);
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
    s->world = 0;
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
    s->world = 0;
    JL_GC_ENABLEFRAME(s);
    jl_value_t *v = eval_value(e, s);
    assert(v);
    JL_GC_POP();
    return v;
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
