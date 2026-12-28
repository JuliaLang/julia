struct ValidationDiagnostic
    sts::Vector{SyntaxTree}
    msgs::Vector{String}
    loc::LineNumberNode # for noting where failures come from in this file
end
ValidationDiagnostic(st::SyntaxTree, msg, loc) =
    ValidationDiagnostic(SyntaxList(st), String[msg], loc)

struct ValidationUnknown end

"""
The type returned by all `vst` functions.  There are three answers this can
represent:
  - valid `nothing`
  - known-invalid `[errors...]`
  - don't know/not my job `ValidationUnknown()`
"""
struct ValidationResult
    # Putting this in one field is somewhat of a hack to reduce stack size.
    data::Union{Nothing, ValidationUnknown, Vector{ValidationDiagnostic}}
end

is_known(vr::ValidationResult) = !(vr.data isa ValidationUnknown)
validation_ok(vr::ValidationResult) = vr.data === nothing
validation_errors(vr::ValidationResult) =
    vr.data isa Vector{ValidationDiagnostic} ? vr.data : nothing
pass() = ValidationResult(nothing)
unknown() = ValidationResult(ValidationUnknown())
@noinline fail(st::SyntaxTree, msg="invalid syntax", loc=nothing) =
    ValidationResult([ValidationDiagnostic(
        st, msg, something(loc, LineNumberNode(0)))])
macro fail(st, msg)
    esc(:($fail($st, $msg, $(QuoteNode(__source__)))))
end


@inline function Base.var"&"(vr1::ValidationResult, vr2::ValidationResult)
    e1 = validation_errors(vr1)
    e2 = validation_errors(vr2)
    !isnothing(e1) && !isnothing(e2) ? ValidationResult(union(e1, e2)) :
        !isnothing(e1) ? vr1 :
        !isnothing(e2) ? vr2 :
        validation_ok(vr1) && validation_ok(vr2) ? pass() : unknown()
end

# Note that this, unlike `&`, is only a true `|` in the case that at least one
# argument is `ok` or at most one argument produces errors.  If both sides are
# `!ok` with errors, use the first argument's errors.
@inline function Base.var"|"(vr1::ValidationResult, vr2::ValidationResult)
    (validation_ok(vr1) || validation_ok(vr2)) ? pass() :
        is_known(vr1) ? vr1 :
        is_known(vr2) ? vr2 : unknown()
end

abstract type ValidationContext end

# `allv` recurses through the validators, so every frame must see the same `itr`
# type, or recursion limiting widens it to an abstract `SubArray`.
@inline function allv(f::T, vcx::ValidationContext, itr::SyntaxView) where {T<:Function}
    ok = pass()
    for i in itr
        ok &= f(vcx, i)
    end
    return ok
end
allv(f::T, vcx::ValidationContext, itr::Vector{SyntaxTree}) where {T<:Function} =
    allv(f, vcx, view(itr, 1:length(itr)))

#-------------------------------------------------------------------------------
# Post-macro-expansion (st1)

"""
This context contains recursive flags that would otherwise require keyword
arguments to all validation functions, usually to remember the kinds of
structures we're in.

By default, assume we are validating a usual lowering input (top-level) that has
been macroexpanded.
"""
Base.@kwdef struct Validation1Context <: ValidationContext
    toplevel::Bool=true     # not in any lambda body
    in_gscope::Bool=true    # not in any scope; implies toplevel
    in_loop::Bool=false     # any break/continue allowed
    in_symblock::Bool=false # labeled break allowed
    inner_cond::Bool=false  # methods not allowed in control flow in an outer
                            # function.  true in if (args 2-3), &&, || (arg 2+)
    return_ok::Bool=true    # yes usually (even outside of functions), no in
                            # comprehensions/generators
                            # syntax TODO: no return in finally? type decls?
    # assign_ok::Bool=true    # no in vect, curly, [typed_]h/v/ncat

    # fixme: flisp happens to allow reading of underscore sparam names if they
    # are used in function signature types or other sparam bounds.  See #60626.
    #
    # Mod._ is also readable
    readable_underscore::Bool=false

    # vst0 shares this context type since macro expansion doesn't recurse
    # into some forms, and most parts of the AST are the same.
    unexpanded::Bool=false
end

function with(vcx::Validation1Context;
              toplevel     =vcx.toplevel,
              in_gscope    =vcx.in_gscope,
              in_loop      =vcx.in_loop,
              in_symblock  =vcx.in_symblock,
              inner_cond   =vcx.inner_cond,
              return_ok    =vcx.return_ok,
              readable_underscore=vcx.readable_underscore,
              unexpanded   =vcx.unexpanded)
    Validation1Context(
        toplevel, in_gscope, in_loop, in_symblock, inner_cond, return_ok,
        readable_underscore, unexpanded)
end

"""
Executable grammar of the input language to lowering (post-macro-expansion).

This should serve three purposes:
(1) A readable reference for the julia AST structure (for e.g. macro authors).
(2) A set of assumptions we can use in lowering (a guard against many forms of
    invalid input).  If `valid_st1(st)` returns true, lowering is expected to
    produce correct output given `st` (possibly by throwing a LoweringError).
(3) The place we throw helpful user-facing errors given malformed ASTs.

Only AST structure is checked.  Roughly, this means node kinds and child counts
given this node's parents (to a finite depth) and the current
Validation1Context.

We don't check some other things:
- This pass assumes that required attributes exist, that leaf-only (or not)
  kinds are leaves (or not).  See `assert_syntax`.
- Scope issues are caught later in lowering, e.g. declaring something local and
  global.
- Checking that certain forms don't appear in value position is also handled
  later in lowering.
"""
function valid_st1(st::SyntaxTree)
    DEBUG && assert_syntax(st)
    vr = vst1(Validation1Context(), st)
    @jl_assert is_known(vr) st
    return vr
end

vst1(vcx::Validation1Context, st::SyntaxTree)::ValidationResult = @stm st begin
    (_, when=lowers_to_too_large(st)) ->
        @fail(without_children(st), "expression too large")
    [:identifier] -> vst1_ident(vcx, st)
    [:value] -> pass()
    [:block xs...] -> allv(vst1, vcx, xs)
    [:let [:block decls...] body] ->
        allv(vst1_symdecl_or_assign, vcx, decls) &
        vst1(with(vcx; in_gscope=false), body)
    [:let decl body] ->
        vst1_symdecl_or_assign(vcx, decl) &
        vst1(with(vcx; in_gscope=false), body)
    [:if _...] -> let
        inner_vcx = vcx.toplevel ? with(vcx; inner_cond=true) : vcx
        @stm st begin
            [:if [:generated] t f] ->
                vst1(inner_vcx, t) & vst1(inner_vcx, f)
            [:if [:generated] _...] ->
                @fail(st, "if-generated requires both true and false cases")
            [:if cond t] ->
                vst1(vcx, cond) & vst1(inner_vcx, t)
            [:if cond t f] ->
                vst1(vcx, cond) & vst1(inner_vcx, t) & vst1(inner_vcx, f)
            _ -> @fail(st, "expected (if cond body) or (if cond body else)")
        end
    end
    [:elseif cond t] -> vst1(vcx, cond) & vst1(vcx, t)
    [:elseif cond t f] -> vst1(vcx, cond) & vst1(vcx, t) & vst1(vcx, f)
    [:try _...] -> vst1_try(vcx, st)
    [:function _...] -> vst1_function(vcx, st)
    [:call _...] -> vst1_call(vcx, st)
    [:var"'" x] -> vst1(vcx, x)
    [:. f [:tuple _...]] -> vst1_dotcall(vcx, st)
    [:. l r] -> vst1(vcx, l) & vst1_dot_getproperty_rhs(vcx, r)
    [:. x] -> vst1(vcx, x) # BroadcastFunction(x)
    [:do call lam] ->
        (vst1_call(vcx, call) | vst1_dotcall(vcx, call) | vst0_macrocall(vcx, call)) &
        vst1_lam(vcx, lam)
    [:(=) _...] -> vst1_assign(vcx, st)
    [:return val] -> vcx.return_ok || true ?
        vst1(vcx, val) : # TODO: checked in desugaring (buggy in flisp)
        @fail(st, "`return` not allowed inside comprehension or generator")
    ([:continue], when=vcx.in_loop) -> pass()
    ([:continue lab], when=vcx.in_loop) -> vst1_jump_label(vcx, lab)
    # An unlabeled break is also allowed inside anonymous `@label` blocks;
    # breaking through a named block is rejected with a precise error during
    # linearization.
    ([:break], when=vcx.in_loop||vcx.in_symblock) -> pass()
    ([:break lab], when=vcx.in_loop||vcx.in_symblock) ->
        vst1_jump_label(vcx, lab)
    ([:break lab x], when=vcx.in_loop||vcx.in_symblock) ->
        vst1_jump_label(vcx, lab) & vst1(vcx, x)
    # `break` in an iterator exits this loop, but `continue` needs an outer one.  The
    # last iteration variable is assigned inside of the innermost loop.
    [:for [:block is... i] body] ->
        allv(vst1_iter, with(vcx; in_symblock=true), is) &
        vst1_iter(with(vcx; in_symblock=true), i; lhs_vcx=with(vcx; in_loop=true)) &
        vst1(with(vcx; in_loop=true, in_gscope=false), body)
    [:for [:block] body] ->
        vst1(with(vcx; in_loop=true, in_gscope=false), body)
    [:for iter1 body] ->
        vst1_iter(with(vcx; in_symblock=true), iter1; lhs_vcx=with(vcx; in_loop=true)) &
        vst1(with(vcx; in_loop=true, in_gscope=false), body)
    [:while cond body] ->
        vst1(with(vcx; in_loop=true), cond) &
        vst1(with(vcx; in_loop=true, in_gscope=false), body)
    [:tuple _...] ->
        vst1_tuple(vcx, st)
    [:curly t tvs...] ->
        vst1(vcx, t) & no_assignment(tvs, "type parameter list") &
        allv(vst1_curly_typevar, vcx, tvs)
    [:where t tds...] ->
        vst1(vcx, t) & allv(vst1_typevar_decl, vcx, tds)
    [:string xs...] ->
        allv(vst1_splat_or_val, vcx, xs)
    [:-> _...] ->
        vst1_lam(vcx, st)
    [:flatten g] -> vst1_generator(vcx, g)
    [:generator _...] -> vst1_generator(vcx, st)
    [:comprehension [:flatten g]] -> vst1(vcx, g)
    [:comprehension g] -> vst1(vcx, g)
    [:comprehension xs...] ->
        # HACK: We shouldn't be creating trees here, but this is extremely rare
        # (deprecated even in 2016)
        vst1_generator(vcx, @ast _ st [:generator xs...])
    [:typed_comprehension t [:flatten g]] ->
        vst1(vcx, t) & vst1(vcx, g)
    [:typed_comprehension t g] ->
        vst1(vcx, t) & vst1(vcx, g)
    [:comparison xs...] ->
        length(xs) < 3 || iseven(length(xs)) ?
        @fail(st, "`comparison` expects n>=3 args and odd n") :
        # TODO: can we restrict xs[2:2:end] to identifier or .identifier?
        allv(vst1, vcx, xs[2:2:end]) &
        # The outer operands are arguments of one call each.  An inner operand is
        # evaluated once and used in two calls, so it must be a single value.
        vst1_call_arg(vcx, xs[1]) &
        allv(vst1, vcx, xs[3:2:end-2]) &
        vst1_call_arg(vcx, xs[end])
    [:<: xs...] -> allv(vst1_call_arg, vcx, xs)
    [:>: xs...] -> allv(vst1_call_arg, vcx, xs)
    [:--> xs...] -> allv(vst1_call_arg, vcx, xs)
    [:(::) x y] -> vst1(vcx, x) & vst1(vcx, y)
    # TODO: inner_cond on args[2:end]
    [:&& xs...] -> allv(vst1, vcx, xs)
    [:|| xs...] -> allv(vst1, vcx, xs)
    [:.&& x y] -> vst1(vcx, x) & vst1(vcx, y)
    [:.|| x y] -> vst1(vcx, x) & vst1(vcx, y)
    (_, when=(vr=vst1_arraylike(vcx, st); is_known(vr))) -> vr
    # syntax TODO: disallow pre-desugared const, broken with complex rhs
    [:const l r] -> vst1_ident(vcx, l; lhs=true) & vst1(vcx, r)
    [:const [:global [:identifier]]] ->
        @fail(st, "expected assignment after `const`")
    [:const [:global x]] -> !vcx.toplevel ?
        @fail(st, "unsupported `const` inside function") :
        vst1_const_assign(vcx, x)
    [:const x] ->  !vcx.toplevel ?
        @fail(st, "unsupported `const` inside function") :
        vst1_const_assign(vcx, x)
    [:global xs...] -> minlen(st, xs, 1) & allv(vst1_global_arg, vcx, xs)
    [:local xs...] -> minlen(st, xs, 1) & allv(vst1_local_arg, vcx, xs)
    (_, when=(vr=vst1_dotted_or_op_assign(vcx, st); is_known(vr))) -> vr
    [:macrocall _...] -> vst0_macrocall(vcx, st)
    [:quote x] -> vcx.unexpanded ? vst0_quoted(vcx, x; quote_level=1) :
        @fail(st, "interpolating quote not valid syntax after macro expansion")

    #---------------------------------------------------------------------------
    # Forms not produced by the parser
    [:ssavalue [:value]] -> pass()
    [:static_parameter [:value]] -> pass()
    [:inert _] -> pass()
    [:syntaxinert _] -> pass()
    [:core [:identifier]] -> pass()
    [:top [:identifier]] -> pass()
    [:meta _...] -> vst1_non_arg_meta(vcx, st)
    [:toplevel xs...] -> vcx.toplevel ? pass() : # validated when we lower it
        @fail(st, "`toplevel` can't be used inside a function")
    [:symboliclabel lab] -> vst1_ident(vcx, lab; lhs=true)
    [:symbolicgoto lab] -> vst1_ident(vcx, lab)
    [:symbolicblock lab body] ->
        vst1_ident(vcx, lab; lhs=true) & vst1(with(vcx; in_symblock=true), body)
    [:gc_preserve x ids...] -> vst1(vcx, x) & allv(vst1_ident, vcx, ids)
    # lowering TODO: 0 args segfaults
    [:gc_preserve_begin ids...] -> allv(vst1_ident, vcx, ids)
    [:gc_preserve_end ids...] -> allv(vst1_ident, vcx, ids)
    [:isdefined [:identifier]] -> pass()
    [:isdefined [:static_parameter [:value]]] -> pass()
    [:lambda _...] -> vst1_raw_lambda(vcx, st)
    [:generated_lambda _...] -> vst1_generated_lambda(vcx, st)
    [:var"with-static-parameters" lam sps...] ->
        vst1_raw_lambda(vcx, lam) & allv(vst1_ident_lhs, vcx, sps)
    [:toplevel_pure lam] -> @stm lam begin
        [:var"with-static-parameters" _...] -> vst1(vcx, lam)
        lam -> vst1_raw_lambda(vcx, lam)
    end
    [:softscope _] -> pass()
    [:softscope] -> pass()
    [:generated] -> pass()
    [:foreigncall fname rt at cconv roots_args...] ->
        # TODO: could be stricter
        vst1(vcx, fname) &
        vst1(vcx, rt) &
        vst1(vcx, at) &
        vst1(vcx, cconv) &
        allv(vst1, vcx, roots_args)
    [:foreignglobal fname] -> vst1(vcx, fname) # TODO: could be stricter
    [:foreignglobal fname [:inert _]] -> vst1(vcx, fname)
    [:cfunction [:value] f rt at [:inert [:identifier]]] ->
        vst1(vcx, f) & vst1(vcx, rt) & vst1(vcx, at)
    [:cconv tup nreq] -> (tup.value isa Tuple && nreq.value isa Int) ? pass() :
        @fail(st, "expected (cconv convention_tuple n_req_args)")
    [:tryfinally t f] -> vst1(vcx, t) & vst1(vcx, f)
    [:tryfinally t f scope] -> vst1(vcx, t) & vst1(vcx, f) & vst1(vcx, scope)
    [:loopinfo _...] -> pass() # TODO
    [:boundscheck] -> pass() # optional bool arg does nothing
    ([:boundscheck [:value]], when=(st[1].value isa Bool)) -> pass()
    ([:inbounds [:value]], when=(st[1].value isa Bool)) -> pass()
    ([:inbounds [:identifier]], when=(syntax_name(st[1]) == "pop")) -> pass()
    ([:inline [:value]], when=(st[1].value isa Bool)) -> pass()
    ([:noinline [:value]], when=(st[1].value isa Bool)) -> pass()
    [:purity] -> pass()
    [:purity _ _...] -> numchildren(st) == fieldcount(Base.EffectsOverride) ?
        pass() : @fail(st, "wrong number of args to `purity` expression")
    [:locals] -> pass()
    [:islocal _] -> pass()
    [:isglobal _] -> pass()
    [:copyast [:inert _]] -> pass()
    [:new t args...] -> vst1(vcx, t) & allv(vst1, vcx, args)
    [:splatnew t arg] -> vst1(vcx, t) & vst1(vcx, arg)
    [:thisfunction] -> vcx.toplevel ?
        @fail(st, "@__FUNCTION__ can only be used inside a function") :
        !vcx.return_ok ?
        @fail(st, "current function not defined in comprehension or generator") : pass()
    [:var"latestworld-if-toplevel"] -> pass()
    [:var"scope-block" xs...] -> minlen(st, xs, 1) & maxlen(st, xs, 1) &
        allv(vst1, with(vcx; in_gscope=false), xs)
    [:aliasscope] -> pass()
    [:popaliasscope] -> pass()
    # The exception being handled inside a catch block
    [:the_exception] -> pass()
    # (throw_undef_if_not var_name cond)
    [:throw_undef_if_not [:identifier] cond] -> vst1(vcx, cond)
    ([:opaque_closure argt lb ub bool [:function sig _]],
     when=!is_eventually_call(sig)) ->
        allv(vst1, vcx, [argt, lb, ub, bool]) & vst1_function(vcx, st[end])
    [:opaque_closure argt lb ub bool [:-> _ _]] ->
        allv(vst1, vcx, [argt, lb, ub, bool]) & vst1_lam(vcx, st[end])
    [:opaque_closure _ _ _ _ lam] ->
        @fail(lam, "expected `->` expression or anonymous `function`")
    # huge mess: pre-lowered OC
    [:new_opaque_closure argt lb ub bool
     [:opaque_closure_method _ [:value] [:value] [:value] [:value]] idk...] ->
         allv(vst1, vcx, Syntax[argt, lb, ub, bool]) & allv(vst1, vcx, idk) &
         (st[5][5].value isa Core.CodeInfo ? pass() :
         @fail(st[5][5], "expected CodeInfo"))

    #---------------------------------------------------------------------------
    # Invalid forms for which we want to produce detailed errors
    [:... _...] ->
        @fail(st, "unexpected `...`\nsplatting can only be done into a `call`, `tuple`, `curly`, or array-like expression")
    [:parameters _...] ->
        @fail(st, "unexpected semicolon or `parameters` form")
    [:braces _...] ->
        @fail(st, "`{ }` outside of `where` is reserved for future use")
    [:bracescat _...] ->
        @fail(st, "`{ }` outside of `where` is reserved for future use")
    [:atomic _...] ->
        @fail(st, "unimplemented or unsupported `atomic` declaration")
    [:(::) x] ->
        @fail(st, "`::` must be written `value::type` outside function argument lists")
    # internal
    [:symbol] ->
        @fail(st, "`Symbol` kind not valid until desugaring")
    [:placeholder] ->
        @fail(st, "`Placeholder` kind not valid until desugaring")
    [:$ x] -> @fail(st, raw"`$` expression outside string or quote")
    [:continue _...] ->
        @fail(st, "`continue` outside of a `while` or `for` loop")
    [:break] ->
        @fail(st, "unlabeled `break` outside of a `while` or `for` loop")
    [:break _...] ->
        @fail(st, "labeled `break` outside of loop or symbolic block")
    _ -> let top_vr = vst1_toplevel_only(vcx, st)
        if vcx.toplevel
            top_vr
        else
            !validation_ok(top_vr) ? unknown() :
                @fail(st, "this syntax is only allowed at top level")
        end
    end | @fail(st, string(
        "invalid syntax: unknown form `", head(st),
        "` or number of arguments ", numchildren(st)))
end

vst1_toplevel_only(vcx, st) = @stm st begin
    # body will be validated when lowered
    [:module [:value] [:identifier] [:block xs...]] ->
        !(st[1].value isa Bool) ? @fail(st[1], "expected boolean bare flag") :
        pass()
    [:macro _...] ->
        vst1_macro(vcx, st)
    [:struct [:value] sig [:block body...]] ->
        vst1_typesig(vcx, sig) & (
            !(st[1].value isa Bool) ? @fail(st[1], "expected mutable flag") :
                _struct_noassign(vcx, body) & allv(vst1_struct_arg, vcx, body))
    [:abstract sig] ->
        vst1_typesig(vcx, sig)
    [:primitive sig n] ->
        vst1_typesig(vcx, sig) & vst1(vcx, n)
    [:import [:(:) p1 ps...]] ->
        (vst1_importpath(vcx, p1; dots_ok=true) &
        allv(vst1_importpath_nodots, vcx, ps))
    [:using  [:(:) p1 ps...]] ->
        (vst1_importpath(vcx, p1; dots_ok=true) &
        allv(vst1_importpath_nodots, vcx, ps))
    [:import ps...] ->
        minlen(st, ps, 1) & allv(vst1_importpath_dots, vcx, ps)
    [:using  ps...] ->
        minlen(st, ps, 1) & allv(vst1_importpath_dots, vcx, ps)
    [:public xs...] -> allv(vst1_ident, vcx, xs)
    [:export xs...] -> allv(vst1_ident, vcx, xs)
    [:latestworld] -> pass()
    [:typegroup [:block xs...]] -> allv(vst1, vcx, xs) &
        # mostly to catch compiler bugs; semantically it would be fine to allow.
        (edition(st) >= JL_OLD_EDITION ?
            pass() : @fail(st, "typegroup not supported in this edition"))
    _ -> unknown()
end

#-------------------------------------------------------------------------------

vst1_local_arg(vcx, st) = @stm st begin
    [:function _...] -> vst1_function(vcx, st)
    _ -> vst1_symdecl_or_assign(vcx, st) | vst1_dotted_or_op_assign(vcx, st) |
        @fail(st, "invalid local declaration: expected identifier or assignment")
end

vst1_global_arg(vcx, st) = @stm st begin
    [:function _...] -> vcx.toplevel ?
        vst1_function(vcx, st) :
        @fail(st, "global function needs to be placed at top level, or use eval")
    _ -> vst1_symdecl_or_assign(vcx, st) | vst1_dotted_or_op_assign(vcx, st) |
        @fail(st, "invalid global declaration: expected identifier or assignment")
end

# @stm doesn't work so well with n dots and m identifiers
# one of:
# (as (importpath . . . x y z) ident)
#     (importpath . . . x y z)
# where y, z may be quoted (syntax TODO: require var"" for odd identifiers?)
vst1_importpath_dots(vcx, st) = vst1_importpath(vcx, st; dots_ok=true)
vst1_importpath_nodots(vcx, st) = vst1_importpath(vcx, st; dots_ok=false)
function vst1_importpath(vcx, st; dots_ok)
    ok = pass()
    path_components = @stm st begin
        [:as [:. xs...] [:identifier]] -> xs
        [:as [:. xs...] x] -> (ok &= @fail(x, "expected identifier"); xs)
        [:. xs...] -> xs
        _ -> return @fail(st, "malformed import path")
    end
    seen_first = false
    for c in path_components
        if head(c) === :identifier && syntax_name(c) === "."
            if !dots_ok || seen_first
                ok &= @fail(c, "unexpected `.` in import path")
            end
            continue
        end
        if head(c) === :inert && numchildren(c) == 1
            c = c[1]
        end
        # syntax todo: lhs should probably not be true here
        ok = ok & (validation_ok(vst1_ident(vcx, c)) ?
            pass() : vst1_ident(vcx, c; lhs=true))
        seen_first = true
    end
    return !seen_first ? @fail(st, "expected identifier in `importpath`") : ok
end

vst1_tuple(vcx, st) = @stm st begin
    [:tuple [:parameters kws...]] -> allv(vst1_call_kwarg, vcx, kws)
    [:tuple [:parameters _ _...] _ _...] -> @fail(
        st[1], "cannot mix tuple `(a,b,c)` and named tuple `(;a,b,c)` syntax")
    ([:tuple args...], when=any(x->head(x)===:(=), args)) ->
        allv(vst1_call_arg, vcx, args)
    [:tuple xs...] -> allv(vst1_splat_or_val, vcx, xs)
    _ -> @fail(st, "malformed tuple")
end

# TODO: disallow (has-unmatched-symbolic-goto? tryb)
vst1_try(vcx, st) = @stm st begin
    [:try _] -> @fail(st, "try without catch or finally")
    [:try tryb cvar catchb] ->
        vst1(vcx, tryb) &
        vst1_try_catchvar(vcx, cvar) &
        vst1(vcx, catchb)
    [:try tryb cvar catchb finallyb] ->
        vst1(vcx, tryb) &
        vst1_try_catchvar(vcx, cvar) &
        vst1(vcx, catchb) &
        vst1(vcx, finallyb)
    [:try tryb cvar catchb finallyb elseb] ->
        vst1(vcx, tryb) &
        vst1_try_catchvar(vcx, cvar) &
        vst1(vcx, catchb) &
        vst1(vcx, finallyb) &
        vst1(vcx, elseb)
    _ -> @fail(st, "malformed `try` expression")
end

vst1_try_catchvar(vcx, st) = @stm st begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    ([:value], when=st.value===false) -> pass()
end

# syntax TODO:
# - const is inoperative in the function case
# - single-arg const with no value (presumably to poison this name) was likely
#   not intended to work, and can only be produced by macros
vst1_const_assign(vcx, st) = @stm st begin
    [:(=) _ _] -> vst1_assign(vcx, st; in_const=true)
    [:identifier] -> pass()
    [:local _...] -> @fail(st, "unsupported `const local` declaration")
    _ -> @fail(st, "expected assignment after `const`")
end

# syntax TODO: all-underscore variables may be read from with dot syntax
vst1_dot_getproperty_rhs(vcx, st) = @stm st begin
    [:inert x] -> pass()
    [:syntaxinert x] -> pass()
    [:identifier] -> pass()
    [:value] -> pass()
    _ -> @fail(st, "invalid `.` syntax")
end

# We can't validate A.B in general (usually lowers to getproperty), but it shows
# up in a number of syntax special cases where we can. (flisp: sym-ref?)
vst1_calldecl_dot_name(vcx, st) = @stm st begin
    [:. l r] ->
        vst1_calldecl_dot_name(vcx, l) &
        vst1_calldecl_dot_name_rhs(vcx, r) |
        @fail(st, "invalid `.` form")
    [:value] -> pass()
    i -> vst1_ident(vcx, i)
end

vst1_calldecl_dot_name_rhs(vcx, st) = @stm st begin
    [:inert x] -> vst1_calldecl_dot_name_rhs(vcx, x)
    [:syntaxinert x] ->  vst1_calldecl_dot_name_rhs(vcx, x)
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    ([:value], when=st.value isa String) -> _ident_str(vcx, st, st.value; lhs=true)
    [:tuple _...] -> @fail(st, "dotcall syntax not valid in function declaration")
    _ -> @fail(st, "invalid `.` syntax")
end

vst1_symdecl_or_assign(vcx, st) = head(st) === :identifier ?
    vst1_ident(vcx, st; lhs=true) :
    @fail(st, "expected identifier or assignment") |
    vst1_symdecl(vcx, st) | vst1_assign(vcx, st)

vst1_symdecl(vcx, st) = @stm st begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    [:(::) [:identifier] t] -> vst1_ident(vcx, st[1]; lhs=true) & vst1(vcx, t)
    _ -> @fail(st, "expected identifier or `identifier::type`")
end

# TODO: globalref (identifier with .mod) might not be valid everywhere; check
# usage of this function
vst1_ident(vcx, st; lhs=false) = @stm st begin
    [:identifier] -> _ident_str(vcx, st, syntax_name(st); lhs)
    _ -> @fail(st, "expected identifier")
end
vst1_ident_lhs(vcx, st) = vst1_ident(vcx, st; lhs=true)
function _ident_str(vcx, st, s::String; lhs=false)
    if !lhs && (!vcx.readable_underscore || !is_flisp_compat(st)) &&
        is_writeonly_est_name(s)
        @fail(st, "all-underscore identifiers are write-only and their values cannot be used in expressions")
    elseif lhs && s in ("ccall", "cglobal")
        @fail(st, string(s, " is a reserved identifier"))
    else
        pass()
    end
end

"N.B. this shouldn't be used after `est_to_dst`, as JuliaLowering uses the
Placeholder kind when we have write-only identifiers"
function is_writeonly_est_name(s::String)
    (all(==('_'), s) || s == UNUSED) && length(s) > 0
end

# `break _`, `continue _` are allowed but `break __` isn't
vst1_jump_label(vcx, st) = @stm st begin
    [:identifier] -> let s = syntax_name(st)
        s === "_" ? pass() : is_writeonly_est_name(s) ?
            @fail(st, "all-underscore identifiers are write-only and their values cannot be used in expressions") :
            vst1_ident(vcx, st; lhs=true)
    end
    _ -> @fail(st, "expected identifier")
end

vst1_call(vcx, st) = @stm st begin
    ([:call [:identifier] args...], when=syntax_name(st[1])==="cglobal") ->
        (1 <= length(args) <= 2 ? pass() :
            @fail(st, "cglobal must have one or two arguments")) &
        allv(vst1_call_arg, vcx, args)
    [:call f [:parameters kwargs...] args...] ->
        vst1(vcx, f) &
        allv(vst1_call_arg, vcx, args) &
        allv(vst1_call_kwarg, vcx, kwargs)
    [:call f args...] ->
        vst1(vcx, f) &
        allv(vst1_call_arg, vcx, args)
    [:call _...] -> @fail(st, "malformed `call`")
    _ -> unknown()
end

vst1_dotcall(vcx, st) = @stm st begin
    [:. f [:tuple [:parameters kwargs...] args...]] ->
        vst1(vcx, f) & allv(vst1_call_kwarg, vcx, kwargs) &
        allv(vst1_call_arg, vcx, args)
    [:. f [:tuple args...]] ->
        vst1(vcx, f) & allv(vst1_call_arg, vcx, args)
    _ -> unknown()
end

# Arg to call (not function decl), pre-semicolon.  This can be anything, but
# additionally allow `kw` and `...` forms.
vst1_call_arg(vcx, st) = @stm st begin
    [:kw id val] -> vst1_ident(vcx, id; lhs=true) & vst1(vcx, val)
    _ -> vst1_splat_or_val(vcx, st)
end

# Arg to `parameters` (post-semicolon) in a call (not function decl).  Stricter
# than `vst1_call_arg`.  `=` desugars to `kw`.
vst1_call_kwarg(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:kw id val] -> vst1_ident(vcx, id; lhs=true) & vst1(vcx, val)
    [:(=) id val] -> vst1_ident(vcx, id; lhs=true) & vst1(vcx, val)
    [:... x] -> vst1(vcx, x)
    [:. x [:inert id]] -> vst1(vcx, x) & vst1_ident(vcx, id; lhs=true)
    [:. x [:syntaxinert id]] -> vst1(vcx, x) & vst1_ident(vcx, id; lhs=true)
    ([:call [:identifier] symval v], when=(syntax_name(st[1])==="=>")) ->
        vst1(vcx, symval) & vst1(vcx, v)
    _ -> @fail(st, "expected identifier, `=`, or `...` after semicolon")
end

vst1_lam(vcx, st) = let
    f_vcx = with(vcx; return_ok=true, toplevel=false, in_gscope=false)
    @stm st begin
        [:-> l r] ->
            vst1_lam_lhs(with(f_vcx; return_ok=false), l) & vst1(f_vcx, r)
        _ -> @fail(st, "expected `->` expression")
    end
end

vst1_lam_lhs(vcx, st) = @stm st begin
    [:tuple [:parameters _...] ps...] ->
        _calldecl_positionals(vcx, ps, true) & vst1_calldecl_kws(vcx, st[1])
    [:tuple ps...] ->
        _calldecl_positionals(vcx, ps, true)
    [:where ps tds...] ->
        vst1_lam_lhs(vcx, ps) &
        allv(vst1_typevar_decl, with(vcx; readable_underscore=true), tds)
    # syntax TODO: This is handled badly in the parser
    [:block] -> pass()
    [:block x] -> _calldecl_positionals(vcx, SyntaxList(x), true)
    [:block x p] -> _calldecl_positionals(vcx, SyntaxList(x), true) &
        @stm (p=strip_arg_meta(p)) begin
            [:(=) kw v] -> vst1_param(vcx, kw) & vst1(default_vcx(vcx), v)
            [:kw kw v] -> vst1_param(vcx, kw) & vst1(default_vcx(vcx), v)
            [:... kw] -> vst1_param_varkw(vcx, kw)
            _ -> vst1_param(vcx, p)
        end
    [:block _ _ _ _...] -> @fail(st, "more than one semicolon in signature")
    # unwrapped single arg
    _ -> let ps = SyntaxList(st)
        _calldecl_positionals(vcx, ps, true)
    end
end

vst1_function(vcx, st) = let
    f_vcx = with(vcx; return_ok=true, toplevel=false, in_gscope=false)
    # lowering TODO: conditional nested function definitions are known to be
    # broken, but are not disallowed, and can be found in stdlibs.
    # vcx.inner_cond && @fail(st, "conditional inner method definitions\
    #     are not supported; use `()->()` syntax instead")
    @stm st begin
        [:function name] -> vst1_ident(vcx, name)
        [:function callex body] ->
            vst1_function_calldecl(with(vcx; return_ok=false), callex) &
            vst1(f_vcx, body)
        [:(=) callex body] ->
            vst1_function_calldecl(with(vcx; return_ok=false), callex) &
            vst1(f_vcx, body)
        _ -> @fail(st, "malformed `function`")
    end
end

# Note that we consistently refer to children of a declaring call as
# "parameters" rather than arguments (and children of a :parameters block as
# "keyword args/params") so we don't mix them up with children to a real call,
# whose valid forms are subtly different.

vst1_function_calldecl(vcx, st) = @stm st begin
    [:where callex tds...] ->
        vst1_function_calldecl(vcx, callex) &
        allv(vst1_typevar_decl, with(vcx; readable_underscore=true), tds)
    [:(::) callex rt] ->
        vst1_simple_calldecl(vcx, st[1]) &
        vst1(with(vcx; return_ok=true, toplevel=false, in_gscope=false), rt)
    # anonymous function syntax `function (x); end` or `function (x...); end` is
    # subject to bad-arglist rules (block, etc.).  Unlike in `x -> x`, a single
    # argument must be wrapped in one of these (flisp: just-arglist?)
    (_, when=(head(st) in (:tuple, :block, :...))) -> vst1_lam_lhs(vcx, st)
    _ -> vst1_simple_calldecl(vcx, st)
end

vst1_simple_calldecl(vcx, st) = @stm st begin
    [:call f [:parameters _...] ps...] ->
        vst1_calldecl_name(vcx, f) &
        _calldecl_positionals(vcx, ps, false) &
        vst1_calldecl_kws(vcx, st[2])
    [:call f ps...] -> vst1_calldecl_name(vcx, f) &
        _calldecl_positionals(vcx, ps, false)
    # not reachable from the parser alone, but `function @m() end` gets here if
    # the macro returns a symbol
    [:identifier] -> @fail(st, "expected an argument list after the function name \
        (if a macro gives the name, write `(@m)()`, not `@m()`)")
    _ -> @fail(st, "expected `call` expression")
end

vst1_macro(vcx, st) = @stm st begin
    [:macro m] -> vst1_ident(vcx, m; lhs=true) | vst1_ident(vcx, m; lhs=false)
    [:macro [:call _ [:parameters _...] _...] _...] ->
        @fail(st[1][end], "macros cannot accept keyword arguments")
    [:macro [:call m ps...] body] ->
        let vcx = with(vcx; return_ok=false, toplevel=false, in_gscope=false)
            vst1_macro_calldecl_name(vcx, m) &
                _calldecl_positionals(vcx, ps, false) &
                vst1(with(vcx; return_ok=true), body)
        end
    [:macro [:where _...] _...] ->
        @fail(st[1], "`where` not allowed in macro signatures")
    [:macro _...] -> @fail(st, "malformed `macro`")
    _ -> unknown()
end

# Macros may have either underscore or reserved (ccall, cglobal) names
vst1_macro_calldecl_name(vcx, st) = @stm st begin
    [:. _ _] -> vst1_calldecl_dot_name(vcx, st)
    m -> @fail(st, "invalid macro name") |
        vst1_ident(vcx, m; lhs=true) | vst1_ident(vcx, m; lhs=false)
end

vst1_calldecl_name(vcx, st) = @stm (st=strip_arg_meta(st)) begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true) &
        (!is_dotted_operator(syntax_name(st)) ? pass() :
        @fail(st, "dotted operator is not a valid function name"))
    [:. _ _] -> vcx.toplevel ? vst1_calldecl_dot_name(vcx, st) :
        @fail(st, "global method definition must be placed at top level, or use eval")
    [:curly [:value] tvs...] -> allv(vst1, vcx, tvs)
    [:curly t tvs...] -> vst1_calldecl_name(vcx, t) & allv(vst1, vcx, tvs)
    ([:(::) _...], when=!vcx.toplevel) ->
        @fail(st, "adding methods to callable type only allowed at top level")
    [:(::) t] -> vst1(vcx, t)
    [:(::) x t] -> vst1_pparam_simple_tuple(vcx, x) & vst1(vcx, t)
    # TODO: @overlay broken in many cases, should be stricter
    [:overlay mt x] ->
        vst1(vcx, mt) & vst1_calldecl_name(vcx, x)
    [:where t tds...] ->
        vst1_calldecl_name(vcx, t) & allv(vst1_typevar_decl, vcx, tds)
    _ -> @fail(st, "invalid function name")
end

strip_arg_meta(st) = @stm st begin
    [:meta s arg] -> let meta_s = est_syntax_name(s, "")
        meta_s isa String || return st
        head(arg) === :meta ? st :
            !(meta_s in ("specialize", "nospecialize")) ? st : arg
    end
    _ -> st
end

# Check mandatory and optional positional params:
# `[pparam* pparam_and_default* pparam_and_splatdefault? pparam_va?]`
# TODO: add list matching to @stm
function _calldecl_positionals(vcx, params_meta, eq_is_kw)
    isempty(params_meta) && return pass()
    ok = Ref(pass())
    params = map(strip_arg_meta, params_meta)
    va_ok = vst1_pparam_va(vcx, params[end]; eq_is_kw)
    # a vararg with a default is itself the final optional param
    va_has_default = is_known(va_ok) && head(params[end]) !== :...
    if is_known(va_ok)
        params = params[1:end-1]
        ok[] &= va_ok
    end
    require_assign = false
    for (i, p) in enumerate(params)
        if head(p) === :kw || head(p) === :(=) && eq_is_kw
            require_assign = true
            allow_val_splat = i == lastindex(params) && !va_has_default
            ok[] &= vst1_pparam_and_default(vcx, p; eq_is_kw, allow_val_splat)
        elseif head(p) === :...
            ok[] &= @fail(p, "`...` may only be used on the final parameter")
        elseif require_assign # TODO: multi-syntaxtree error
            ok[] &= @fail(p, "all function parameters after an optional parameter must also be optional")
        else
            ok[] &= vst1_pparam_typed_tuple(vcx, p)
        end
    end
    return ok[]
end

# Default values are evaluated in a method body, unlike the argument types
default_vcx(vcx) = with(vcx; return_ok=true, toplevel=false, in_gscope=false)

# TODO: flisp optional-positional-defs counts a wrapped `...` as an optional
# arg, not a vararg, but it appears to work the same
vst1_pparam_va(vcx, st; eq_is_kw) = @stm st begin
    [:kw [:... va] val] ->
        vst1_pparam_typed_tuple(vcx, va) & vst1_splat_or_val(default_vcx(vcx), val)
    ([:(=) [:... va] val], when=eq_is_kw) ->
        vst1_pparam_typed_tuple(vcx, va) & vst1_splat_or_val(default_vcx(vcx), val)
    [:... va] -> vst1_pparam_typed_tuple(vcx, va)
    _ -> unknown()
end

# destructuring args: function f(a, (x, y)) ...  TODO: the strip_arg_meta call
# here corresponds to no-op nospecialize, and should ideally be removed.
vst1_pparam_typed_tuple(vcx, st) = @stm (st=strip_arg_meta(st)) begin
    [:(::) [:tuple _...] t] ->
        vst1_pparam_simple_tuple(vcx, st[1]) &
        vst1(with(vcx; readable_underscore=true), t)
    [:tuple _...] -> vst1_pparam_simple_tuple(vcx, st)
    _ -> vst1_param(vcx, st)
end
vst1_pparam_simple_tuple_or_splat(vcx, st) = @stm st begin
    [:... t] -> vst1_pparam_simple_tuple(vcx, t)
    t -> vst1_pparam_simple_tuple(vcx, t)
end
# Similar to an assignment to a tuple LHS, but does not allow `::`.  Also should
# not allow ref, curly, or call, but flisp does, so we may need to change this.
vst1_pparam_simple_tuple(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:tuple [:parameters _ _...] _ _...] -> @fail(
        st[1], "cannot mix tuple `(a,b,c)` and named tuple `(;a,b,c)` syntax")
    [:tuple [:parameters kws...]] -> allv(vst1_ident_lhs, vcx, kws)
    [:tuple xs...] ->
        allv(vst1_pparam_simple_tuple_or_splat, vcx, xs) &
        (count(head(x)===:... for x in xs) <= 1 ? pass() :
        @fail(st, "multiple `...` in destructured parameter is ambiguous"))
    [:(::) _...] -> @fail(st, "cannot have type in destructured argument")
    _ -> @fail(st, "expected identifier or tuple")
end

vst1_param(vcx, st) = @stm st begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    [:(::) id t] -> vst1_ident(vcx, id; lhs=true) &
        vst1(with(vcx; readable_underscore=true), t)
    [:(::) t] -> vst1(with(vcx; readable_underscore=true), t)
    _ -> @fail(st, "expected identifier or `identifier::type`")
end

# allow_val_splat=true when this is the final optional param (even if there are
# varargs after it).  See #50563
vst1_pparam_and_default(vcx, st; eq_is_kw, allow_val_splat) = @stm st begin
    [:kw id val] ->
        vst1_pparam_typed_tuple(vcx, id) & @stm val begin
            [:... v] -> allow_val_splat ? vst1(default_vcx(vcx), v) :
                @fail(val, "splat only allowed on final positional default arg")
            _ -> vst1(default_vcx(vcx), val)
        end
    ([:(=) id val], when=eq_is_kw) ->
        vst1_pparam_typed_tuple(vcx, id) & @stm val begin
            [:... v] -> allow_val_splat ? vst1(default_vcx(vcx), v) :
                @fail(val, "splat only allowed on final positional default arg")
            _ -> vst1(default_vcx(vcx), val)
        end
    _ -> @fail(st, "malformed optional positional parameter; expected `=`")
end

vst1_calldecl_kws(vcx, st) = @stm st begin
    ([:parameters kws... last],
     when=(varkw = strip_arg_meta(last);
           head(varkw) === :... && numchildren(varkw) == 1)) ->
         allv(vst1_param_kw, vcx, kws) & vst1_param_varkw(vcx, varkw[1])
    [:parameters kws...] -> allv(vst1_param_kw, vcx, kws)
    _ -> @fail(st, "malformed keyword parameters")
end

vst1_param_varkw(vcx, st) = @stm st begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    [:(::) _...] ->
        @fail(st, "keyword parameter with `...` may not be given a type")
    _ -> @fail(st, "expected identifier")
end

vst1_param_kw(vcx, st) = @stm (st=strip_arg_meta(st)) begin
    [:kw id val] ->
        vst1_param(vcx, id) & vst1(default_vcx(vcx), val)
    [:... _...] ->
        @fail(st, "`...` may only be used for the final keyword parameter")
    _ -> vst1_param(vcx, st) |
        @fail(st, "malformed keyword parameter; expected identifier, `=`, or `::`")
end

vst1_typevar_decl(vcx, st) = @stm st begin
    [:identifier] -> vst1_ident(vcx, st; lhs=true)
    [:<: t old] ->
        vst1_ident(vcx, t; lhs=true) & vst1(vcx, old)
    [:>: t old] ->
        vst1_ident(vcx, t; lhs=true) & vst1(vcx, old)
    ([:comparison val_l [:identifier] t [:identifier] val_r],
     when=(syntax_name(st[2])===syntax_name(st[4]) && syntax_name(st[2]) in ("<:", ">:"))) ->
         vst1(vcx, val_l) &
         vst1_ident(vcx, t; lhs=true) &
         vst1(vcx, val_r)
    [:<: x _] ->
        @fail(x, "expected type name")
    [:>: x _] ->
        @fail(x, "expected type name")
    [:comparison _...] ->
        @fail(st, "expected `lb <: type_name <: ub` or `ub >: type_name >: lb`")
    _ -> @fail(st, "expected type name or type bounds")
end

vst1_typesig(vcx, st) = @stm st begin
    [:identifier] ->
        vst1_ident(vcx, st)
    [:curly t tvs...] ->
        vst1_ident(vcx, t) & allv(vst1_typevar_decl, vcx, tvs)
    [:<: [:curly t tvs...] super] ->
        vst1_ident(vcx, t) & vst1(vcx, super) &
        allv(vst1_typevar_decl, vcx, tvs)
    [:<: t super] ->
        vst1_ident(vcx, t) & vst1(vcx, super)
    _ -> @fail(st, "invalid type signature")
end

# normal, non-lhs curly may have implicit `(<: t)`
vst1_curly_typevar(vcx, st) = @stm st begin
    [:<: t] -> vst1_splat_or_val(vcx, t)
    [:>: t] -> vst1_splat_or_val(vcx, t)
    _ -> vst1_splat_or_val(vcx, st)
end

# assignment should never be allowed, but flisp fails to check inside blocks or
# after anything that isn't a field.  See #62075.
function _struct_noassign(vcx, body)
    for st in body
        if head(st) === :(=) && validation_ok(vst1_struct_field(vcx, st[1]))
            return @fail(st, "assignment syntax in structure fields is reserved")
        elseif !validation_ok(vst1_struct_field(vcx, st))
            return pass()
        end
    end
    return pass()
end

vst1_struct_arg(vcx, st) = @stm st begin
    [:block xs...] -> allv(vst1_struct_arg, vcx, xs)
    _ -> vst1_struct_field(vcx, st) | vst1(vcx, st)
end

vst1_struct_field(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:(::) x t] -> vst1_struct_field(vcx, x) & vst1(vcx, t)
    [:const x] -> vst1_struct_field(vcx, x)
    [:atomic x] -> vst1_struct_field(vcx, x)
    _ -> unknown()
end

vst1_dotted_or_op_assign(vcx, st) = let
    @stm st begin
        [:.= l r] -> vst1_dotassign_lhs(vcx, l) & vst1(vcx, r)
        (_, when=(s = opeq_op(st); s !== nothing)) ->
            s[1] === '.' ?
            (vst1_dotassign_lhs(vcx, st[1]) & vst1(vcx, st[2])) :
            (vst1_assign_lhs(vcx, st[1]) & vst1(vcx, st[2]))
        _ -> unknown()
    end
end

vst1_assign(vcx, st; in_const = false) = @stm st begin
    # This case handles a proper function declaration (= (call ...) ...) form.
    # `vst1_assign_lhs_nontuple` also accepts call forms, but that is a lowering
    # bug where the "function body" is evaluated immediately
    ([:(=) l r], when=is_eventually_call(l)) -> vst1_function(vcx, st)
    # This may not create the tuple on the right, so don't limit its size here
    [:(=) [:tuple _...] [:tuple _...]] ->
        vst1_assign_lhs(vcx, st[1]; in_const) & vst1_tuple(vcx, st[2])
    [:(=) l r] -> vst1_assign_lhs(vcx, l; in_const) & vst1(vcx, r)
    [:(=) _...] -> @fail(st, "malformed assignment")
    _ -> unknown()
end

# TODO: We could do some destructuring checks here (e.g. fail `(a,b,c) = (1,2)`)
#
# syntax TODO:
# - call (only within a tuple using JuliaSyntax) can declare a function with
#   arguments, but can't use them on the rhs if in a tuple
# - in curly, typevars are checked for structure, but not used.
# - (local/global (= lhs rhs)) forms should probably reject the same
#   lhss as const (ref and .)
vst1_assign_lhs_in_tuple(vcx, st) = vst1_assign_lhs(vcx, st; in_tuple=true)
vst1_assign_lhs_const_in_tuple(vcx, st) = vst1_assign_lhs(vcx, st; in_const=true, in_tuple=true)
vst1_assign_lhs(vcx, st; in_const=false, in_tuple=false) = @stm st begin
    [:tuple [:parameters xs...]] -> allv(vst1_symdecl, vcx, xs)
    [:tuple xs...] ->
        (in_const ? allv(vst1_assign_lhs_const_in_tuple, vcx, xs) :
                    allv(vst1_assign_lhs_in_tuple, vcx, xs)) &
        (count(head(x)===:... for x in xs) <= 1 ? pass() :
        @fail(st, "multiple `...` in destructuring assignment are ambiguous"))
    # type-annotated tuple segfaults, haha
    # [:(::) [:tuple _...] t] -> ???
    [:... x] -> !in_tuple ?
        @fail(st, "splat on left side of assignment must be in a tuple") :
        vst1_assign_lhs(vcx, x; in_const)
    ([:parameters _...], when=in_tuple) -> @fail(st, """
        property destructuring must use a single `;` before the property \
        names, e.g. `(; a, b) = rhs`""")
    _ -> vst1_assign_lhs_nontuple(vcx, st; in_const)
end
vst1_assign_lhs_nontuple(vcx, st; in_const=false, in_tuple=false) = @stm st begin
    [:ssavalue [:value]] -> in_const ? @fail(st, "cannot declare ssavalue const") : pass()
    (_, when=(is_eventually_call(st))) ->
        vst1_function_calldecl(vcx, st)
    [:(::) x t] ->
        vst1_assign_lhs(vcx, x; in_const, in_tuple) & vst1(vcx, t)
    [:. x y] ->
        in_const ? @fail(st, "cannot declare dotted form constant") :
        head(y) === :tuple ? @fail(st, "cannot assign to dotcall syntax") :
        vst1(vcx, x) & vst1(vcx, y)
    [:ref x is...] ->
        in_const ? @fail(st, "cannot declare `ref[]` form constant") :
        vst1(vcx, x) & allv(vst1_call_arg, vcx, is)
    [:curly x tvs...] ->
        vst1_ident(vcx, x; lhs=true) & allv(vst1_typevar_decl, vcx, tvs)

    [:typed_hcat _...] ->
        @fail(st, "invalid spacing in left side of indexed assignment")
    [:typed_vcat _...] ->
        @fail(st, "unexpected `;` in left side of indexed assignment")
    [:typed_ncat _...] ->
        @fail(st, "unexpected `;` in left side of indexed assignment")
    (_, when=(head(st) in (:vect, :hcat, :vcat, :ncat))) ->
        @fail(st, "use `(a, b) = ...` to assign multiple values")
    _ -> @fail(st, "invalid syntax in left-hand side of assignment") |
        vst1_ident(vcx, st; lhs=true)
end

# The left side of `.=` is evaluated like any other expression, so if it is
# invalid, prefer the errors from `vst1` to those for an assignment target.
vst1_dotassign_lhs(vcx, st) = vst1(vcx, st) | vst1_assign_lhs(vcx, st)

# TODO: more validation is possible here, e.g. when row/nrow can show up in ncat
vst1_arraylike(vcx, st) = @stm st begin
    [:vect xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:hcat xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:vcat xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:ncat [:value] xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:ref x is...] -> vst1(vcx, x) & allv(vst1_call_arg, vcx, is)
    [:row xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:nrow [:value] xs...] ->
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:typed_hcat t xs...] -> vst1(vcx, t) &
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:typed_vcat t xs...] -> vst1(vcx, t) &
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    [:typed_ncat t xs...] -> vst1(vcx, t) &
        no_assignment(xs, "array expression") & allv(vst1_splat_or_val, vcx, xs)
    _ -> unknown()
end

function no_assignment(sl, hint="this expression")
    for st in sl
        if head(st) === :(=)
            return @fail(st, string(
                "assignment is not allowed in ", hint))
        end
    end
    return pass()
end

# If there is both a min and a max, prefer a finite number of match cases
function minlen(err_st::SyntaxTree, sl, n::Int)
    length(sl) >= n ? pass() :
        @fail(err_st, string(
            "expected at least ", n, " argument", (n === 1 ? "" : "s")))
end
function maxlen(err_st::SyntaxTree, sl, n::Int)
    length(sl) <= n ? pass() :
        @fail(err_st, string(
            "expected at most ", n, " argument", (n === 1 ? "" : "s")))
end

# hack: protect the interpreter on 32-bit, where the arguments of a call can
# overflow the stack.  `_to_lowered_expr` applies this limit to all lowered code.
const MAX_LOWERED_ARGS = 520000

# Whether `st` is sure to exceed the limit once it is lowered.  Checked early,
# because lowering something this large takes long.  Splats and keyword arguments
# are moved to calls of their own, so with those we can't be sure.  (This also
# rejects what lowering would only drop, such as the arguments of `new` if there
# are more than fields, or the type of a local that is never assigned.)
lowers_to_too_large(st) = numchildren(st) > MAX_LOWERED_ARGS &&
    head(st) in (:call, :new, :tuple, :curly, :string, :ref,
                 :vect, :hcat, :vcat, :typed_hcat, :typed_vcat) &&
    !any(c->head(c) in (:..., :kw, :(=), :parameters), children(st))

# The original form of `st` without its children, for errors about its size.
# This also drops the provenance, or else `showerror` would print all of it.
function without_children(st)
    st = prov_end(st)
    is_leaf(st) && return st
    return @mknode(st; source=first_linenode(st), children=SyntaxList())
end

vst1_splat_or_val(vcx, st) = @stm st begin
    [:... x] -> vst1_splat_or_val(vcx, x)
    [:... _...] -> @fail(st, "expected one argument to `...`")
    _ -> vst1(vcx, st)
end

vst1_generator(vcx, st) = let
    vcx = with(vcx; return_ok=false, toplevel=false, in_gscope=false)
    f_vcx = with(vcx; in_loop=false, in_symblock=false)
    @stm st begin
        [:generator _] -> @fail(st, "`generator` requires >=2 args")
        [:generator val [:filter cond is...]] ->
            vst1(f_vcx, val) &
            vst1(f_vcx, cond) &
            allv(vst1_generator_iter, vcx, is)
        [:generator val is...] ->
            vst1(with(f_vcx; readable_underscore=true), val) &
            allv(vst1_generator_iter, vcx, is)
        [:generator _...] -> @fail(st, "malformed `generator`")
        _ -> @fail(st, "expected `generator`")
    end
end

# The iterated value is evaluated outside of the generator's functions, so `break`
# and `continue` there belong to the surrounding code.  The iteration variable is
# assigned inside of them.
vst1_generator_iter(vcx, st) =
    vst1_iter(vcx, st; lhs_vcx=with(vcx; in_loop=false, in_symblock=false))

vst1_iter(vcx, st; lhs_vcx=vcx) = @stm st begin
    [:(=) [:outer i] v] -> vst1_assign_lhs(lhs_vcx, i) & vst1(vcx, v)
    # rare, malformed, happens to work in desugaring
    [:(=) i [:... v]] -> vst1_assign_lhs(lhs_vcx, i) & vst1(vcx, v)
    [:(=) i v] -> vst1_assign_lhs(lhs_vcx, i) & vst1(vcx, v)
    # The parser produces `=` for all three, but `i in v` quoted on its own is a call
    ([:call f i v], when=(est_syntax_name(f, "") in ("in", "∈") && isnothing(f.mod))) ->
        vst1_iter(vcx, @ast _ st [:(=) i v]; lhs_vcx)
    _ -> @fail(st, "expected one of `=`, `in`, `∈`")
end

vst1_raw_lambda(vcx, st) = @stm st begin
    [:lambda [:value] body] -> let args = st[1].value
        (args isa Vector && all(a->a isa Symbol, args) ? pass() :
        @fail(st[1], "expected Vector of Symbol")) &
        vst1(with(vcx; return_ok=true, toplevel=false, in_gscope=false), body)
    end
    [:lambda _...] -> @fail(st, "malformed `lambda`")
    _ -> @fail(st, "expected `lambda`")
end

vst1_generated_lambda(vcx, st) = @stm st begin
    [:generated_lambda [:block args...] [:block sps...] body] ->
        allv(vst1_ident_lhs, vcx, args) &
        allv(vst1_ident_lhs, vcx, sps) &
        vst1(with(vcx; return_ok=true, toplevel=false, in_gscope=false), body)
    _ -> @fail(st, "malformed `generated_lambda`")
end

# TODO: identifiers are only meaningful directly in a function body
vst1_non_arg_meta(vcx, st) = @stm st begin
    [:meta [:identifier]] -> pass()
    [:meta [:identifier] xs...] -> let m = syntax_name(st[1])
        if m === "nospecialize" || m === "specialize"
            ok = pass()
            for x in xs
                ok &= @stm x begin
                    [:tuple _...] -> pass() # TODO: disallow or rearrange in compat.jl
                    [:function _...] -> @fail(x, "`$m` cannot wrap a function definition; apply it to individual arguments, e.g. `function f(@nospecialize(x)); end`")
                    _ -> vst1_ident(vcx, x)
                end
            end
            ok
        elseif m === "generated"
            minlen(st, xs, 1) & maxlen(st, xs, 1) & vst1(vcx, xs[1])
        else
            allv(vst1_non_arg_meta_arg, vcx, xs)
        end
    end
    [:meta xs...] -> allv(vst1_non_arg_meta_arg, vcx, xs)
end
vst1_non_arg_meta_arg(vcx, st) = @stm st begin
    [:purity _...] -> vst1(vcx, st)
    # [:optlevel [:value]] -> pass()
    # [:compile [:value]] -> pass()
    # [:infer [:value]] -> pass()
    [:identifier] -> pass()
    [:value] -> pass()
    _ -> @fail(st, "unsupported `meta` argument")
end

#-------------------------------------------------------------------------------
# Pre-macro-expansion (st0) is mostly a subset of st1, except with `macrocall`
# and `quote`.

"""
Assumes `st` is parsed from surface syntax, and not a partially-expanded tree.
"""
function valid_st0(st::SyntaxTree)
    DEBUG && assert_syntax(st)
    vr = vst1(with(Validation1Context(), unexpanded=true), st)
    # hack: A macrocall can show up almost anywhere, so filter errors pointing
    # at macrocalls instead of adding cases to every function above.
    errors = validation_errors(vr)
    isnothing(errors) && return validation_ok(vr)
    vr2_errors = filter(errors) do err
        isempty(err.sts) || !(head(err.sts[1]) === :macrocall)
    end
    return isempty(vr2_errors)
end

vst0(_, st) = vst1(with(Validation1Context(), unexpanded=true), st)

"""
TODO: While we can't validate any arguments to a macrocall in general, it would
make sense to check usage for things like @ccall and @doc.
"""
vst0_macrocall(vcx, st) = @stm st begin
    (_, when=!vcx.unexpanded) ->
        @fail(st, "macrocall not valid in AST after macro expansion")
    [:macrocall name args...] -> pass()
    [:macrocall _...] ->
        @fail(st, "expected (macrocall name args...)")
    _ -> @fail(st, "invalid macrocall syntax")
end

vst0_quoted(vcx, st; quote_level) = @stm st begin
    ([:$ x], when=quote_level===1) ->
        vst1_splat_or_val(vcx, x)
    [:$ x] ->
        vst0_quoted(vcx, x; quote_level=quote_level-1)
    [:quote x] ->
        vst0_quoted(vcx, x; quote_level=quote_level+1)
    _ -> let ok = pass()
        for c in children(st)
            ok &= vst0_quoted(vcx, c; quote_level)
        end
        ok
    end
end

#-------------------------------------------------------------------------------
# The post-desugaring tree "st2".  Failure shouldn't be reachable by user code;
# this is just for internal documentation and debugging purposes.

Base.@kwdef struct Validation2Context <: ValidationContext
    in_method_defs::Bool=false
end

function with(vcx::Validation2Context;
              in_method_defs = vcx.in_method_defs)
    Validation2Context(in_method_defs)
end

function valid_st2(st::SyntaxTree)
    assert_syntax(st)
    vr = vst2(Validation2Context(), st)
    @jl_assert is_known(vr) st
    return vr
end

vst2(vcx::Validation2Context, st::SyntaxTree) = @stm st begin
    (_, when=is_leaf(st)) -> head(st) in (
        :identifier, :bindingid, :placeholder, :nothing, :static_parameter,
        :sourcelocation, :symbol, :value, :core, :top,
        :latestworld, :latestworld_if_toplevel, :symbolicgoto, :symboliclabel,
        :tombstone) ? pass() : @fail(st, "unrecognized leaf kind $(head(st))")

    [:call [:static_eval cg] xs...] -> est_syntax_name(cg, "") === "cglobal" ?
        allv(vst2, vcx, xs) : @fail(st, "expected (call (static_eval cglobal) _...)")
    [:call xs...] -> allv(vst2, vcx, xs)
    [:block xs...] -> allv(vst2, vcx, xs)
    [:scope_block [:neutral_scope] xs...] -> allv(vst2, vcx, xs)
    [:scope_block [:hard_scope] xs...] -> allv(vst2, vcx, xs)
    [:(=) l r] -> vst2_ident_lhs(vcx, l) & vst2(vcx, r)
    [:assign_or_constdecl_if_global l r] -> vst2_ident_lhs(vcx, l) & vst2(vcx, r)
    [:global_if_global x] -> vst2_ident_lhs(vcx, x)
    # declare undefined constant
    [:constdecl l] -> vst2_ident_lhs(vcx, l)
    # declare and assign constant
    [:constdecl l r] -> vst2_ident_lhs(vcx, l) & vst2(vcx, r)
    [:global x] -> vst2_ident_lhs(vcx, x)
    [:local x] -> vst2_ident_lhs(vcx, x)
    [:decl x t] -> vst2_ident(vcx, x) & vst2(vcx, t)
    [:if cond t] -> vst2(vcx, cond) & vst2(vcx, t)
    [:if cond t f] -> vst2(vcx, cond) & vst2(vcx, t) & vst2(vcx, f)
    [:elseif cond t] -> vst2(vcx, cond) & vst2(vcx, t)
    [:elseif cond t f] -> vst2(vcx, cond) & vst2(vcx, t) & vst2(vcx, f)
    [:&& xs...] -> allv(vst2, vcx, xs)
    [:|| xs...] -> allv(vst2, vcx, xs)
    [:symbolicblock [:symboliclabel] body] -> vst2(vcx, body)
    # The symbol `loop` tells a loop from an anonymous `@label` block
    [:symbolicblock [:symboliclabel] body [:symbol]] -> vst2(vcx, body)
    [:break [:symboliclabel]] -> pass()
    [:break [:symboliclabel] x] -> vst2(vcx, x)
    [:return x] -> vst2(vcx, x)
    [:trycatchelse t c] -> vst2(vcx, t) & vst2(vcx, c)
    [:trycatchelse t c e] -> vst2(vcx, t) & vst2(vcx, c) & vst2(vcx, e)
    [:tryfinally t f] -> vst2(vcx, t) & vst2(vcx, f)
    [:tryfinally t f scope] -> vst2(vcx, t) & vst2(vcx, f) & vst2(vcx, scope)
    [:_opaque_closure id argt lb ub partial nargs isva src lam] ->
        vst2_ident(vcx, id) &
        allv(vst2, vcx, children(st)[2:end-1]) &
        vst2_lam(vcx, lam)
    [:new_opaque_closure argt lb ub bool [:opaque_closure_method _...] idk...] ->
         allv(vst2, vcx, Syntax[argt, lb, ub, bool]) & allv(vst2, vcx, idk)
    [:_do_while body cond] -> vst2(vcx, body) & vst2(vcx, cond)
    [:_while cond body] -> vst2(vcx, cond) & vst2(vcx, body)
    [:inert _] -> pass()
    [:syntaxinert _] -> pass()
    [:copyast [:inert _]] -> pass()
    [:lambda _...] -> vst2_lam(vcx, st)
    [:generated_lambda _...] -> vst2_lam(vcx, st)
    # Declare a zero-method generic function with global `name` or creates a
    # closure object and assigns it to the local `name`.
    [:function_decl x] -> vst2_ident(vcx, x)
    # As above for the keyword body function `x` of a function.  `is_global` (an
    # `:isglobal` form or a Bool) tells if that function is global.
    [:function_decl x is_global] -> vst2_ident(vcx, x) & vst2(vcx, is_global)
    # Evaluates to the type of the function or closure with given `name`
    [:function_type x] -> vst2(vcx, x)
    [:method mtable argtypes lam] -> !vcx.in_method_defs ?
        @fail(st, "method outside of method_defs") :
        (head(mtable) === :nothing ? pass() : vst2(vcx, mtable)) &
        vst2(vcx, argtypes) & vst2_lam(vcx, lam)
    # The code in `body` defines methods for generic function `name`.  If
    # non-toplevel, all contained methods share a closure type.  `tvs` are
    # assigned-once top-level locals only referenced inside `:method`, but
    # outside of `:lambda`, since any reference inside a lambda should resolve
    # to the lambda's sparam shadowing it.
    [:method_defs id [:block tvs...] body] ->
        (head(id) === :nothing ? pass() : vst2_ident_val(vcx, id)) &
        allv(vst2_typevar, vcx, tvs) & vst2(with(vcx; in_method_defs=true), body)
    # from `function f end`, tells closure conversion to give f its value
    # (usually done with method_defs)
    [:no_method_defs id] -> vst2_ident_val(vcx, id)
    [:new t args...] -> vst2(vcx, t) & allv(vst2, vcx, args)
    [:splatnew t arg] -> vst2(vcx, t) & vst2(vcx, arg)
    [:softscope] -> pass()
    [:softscope _] -> pass()
    [:thisfunction] -> pass()
    [:gc_preserve_begin xs...] -> allv(vst2_ident, vcx, xs)
    [:gc_preserve_end xs...] -> minlen(st, xs, 1) & allv(vst2_ident, vcx, xs)

    [:meta xs...] -> allv(vst2, vcx, xs) # TODO
    [:loopinfo xs...] -> allv(vst2, vcx, xs) # TODO
    [:boundscheck] -> pass()
    [:inbounds_pop] -> pass()
    ([:inbounds [:value]], when=(st[1].value isa Bool)) -> pass()
    ([:inline [:value]], when=(st[1].value isa Bool)) -> pass()
    ([:noinline [:value]], when=(st[1].value isa Bool)) -> pass()
    [:purity] -> pass()
    [:purity _ _...] -> numchildren(st) == fieldcount(Base.EffectsOverride) ?
        pass() : @fail(st, "wrong number of args to `purity` expression")
    [:aliasscope] -> pass()
    [:popaliasscope] -> pass()
    [:the_exception] -> pass()
    [:throw_undef_if_not [:symbol] cond] -> vst2(vcx, cond)

    # Note to variable analysis that x is always defined before use
    [:always_defined x] -> vst2_ident(vcx, x)
    # Lowering-internal assertion
    [:assert [:symbol] xs...] -> minlen(st, xs, 1) & allv(vst2, vcx, xs)
    # The contained block of code causes no side effects and can be removed by a
    # later lowering pass if its value isn't used
    [:removable x] -> vst2(vcx, x)
    # `(relayered_global old::identifier)` is used to tell scope
    # resolution that any declaration conflicting with `(global old)`
    # should fail, even though `old` was never actually declared
    [:relayered_global [:identifier]] -> pass()

    # Could be made stricter
    [:foreigncall _ [:static_eval rt] [:static_eval at] cconv roots_args...] ->
         vst2(vcx, rt) &
         vst2(vcx, at) &
         vst2(vcx, cconv) &
         allv(vst2, vcx, roots_args)
    [:foreignglobal _] -> pass()
    [:foreignglobal _ [:inert _]] -> pass()
    [:cfunction [:value] [:static_eval fptr] [:static_eval rt] [:static_eval at] [:symbol]] ->
         vst2(vcx, fptr) & vst2(vcx, rt) & vst2(vcx, at)
    [:cfunction [:value] fptr [:static_eval rt] [:static_eval at] [:symbol]] ->
         vst2(vcx, fptr) & vst2(vcx, rt) & vst2(vcx, at)

    [:isdefined x] -> vst2_ident_val(vcx, x)
    [:isglobal [:placeholder]] -> pass()
    [:islocal [:placeholder]] -> pass()
    [:isglobal x] -> vst2_ident_val(vcx, x)
    [:islocal x] -> vst2_ident_val(vcx, x)
    [:locals] -> pass()
    _ -> @fail(st, "unrecognized form out of desugaring")
end

vst2_ident_lhs(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:bindingid] -> pass()
    [:placeholder] -> pass()
    _ -> @fail(st, "expected identifier (lhs)")
end

vst2_ident(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:bindingid] -> pass()
    _ -> @fail(st, "expected identifier or BindingId")
end

vst2_ident_val(vcx, st) = @stm st begin
    [:identifier] -> pass()
    [:bindingid] -> pass()
    [:core] -> pass()
    [:top] -> pass()
    [:thisfunction] -> pass()
    [:static_parameter] -> pass()
    _ -> @fail(st, "expected identifier (val)")
end

vst2_lam(vcx, st) = @stm st begin
    [:lambda [:block args...] [:block sps...] body] ->
        allv(vst2_ident_lhs, vcx, args) &
        allv(vst2_ident_lhs, vcx, sps) &
        vst2(vcx, body)
    [:lambda [:block args...] [:block sps...] body rett] ->
        allv(vst2_ident_lhs, vcx, args) &
        allv(vst2_ident_lhs, vcx, sps) &
        vst2(vcx, body) &
        vst2(vcx, rett)
    [:generated_lambda [:block args...] [:block sps...] body] ->
        allv(vst2_ident_lhs, vcx, args) &
        allv(vst2_ident_lhs, vcx, sps) &
        vst2(vcx, body)
    _ -> @fail(st, "malformed lambda")
end

vst2_typevar(vcx, st) = @stm st begin
    [:typevar tv val] -> vst2_ident_lhs(vcx, tv) & vst2(vcx, val)
    _ -> @fail(st, "malformed sparam")
end
