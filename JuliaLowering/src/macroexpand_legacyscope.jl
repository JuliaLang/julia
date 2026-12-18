# Legacy macro scope expansion: a port of flisp's `jl-expand-macroscope`
# (`julia-expand-macroscope` in src/macroexpand.scm) from `Expr` to `Syntax`.
#
# Known differences from flisp:
# - flisp has one environment for each `hygienic-scope` form.  Here a
#   `hygienic-scope` only says what layer the names in it are in (that of its
#   `SyntaxContext`, or a new one for a module), `escape` goes back to the layer
#   around it, and a name is bound or not by the forms around it, whatever
#   layer those are in.  So a name bound through an `escape` is bound in its
#   own layer, and the pieces of one layer can be anywhere in the tree.  What
#   flisp finds bound from the top of a `hygienic-scope` is bound in all of the
#   tree here, which is the same thing unless a layer is in pieces.
# - An escaped argument name does not keep the same name, unescaped, from being
#   renamed in the body of its function.  A keyword argument keeps its name
#   when its function assigns to it.
# - The name of a function is a global of the macro's module (#32026) only when
#   its definition is all of a `hygienic-scope`, not when another macro there
#   escapes it, as `@doc` does.
# - Labels are renamed in `break` and `continue` as they are elsewhere.
# - An `escape` is also removed in the forms whose names are left alone (`meta`,
#   `inbounds`, `loopinfo`, ...), where flisp leaves it in.
# - `x -> y`, `let x = y` and `for x = y` keep their shape: the argument of the
#   first is not put in a `tuple`, nor the binding of the others in a `block`.
#   `f(; x)` is only made `f(; x = x)` if `x` is a name of a macro expansion.
# - The catch variable of `try` with `else` is renamed.
# - A `module` in a macro expansion is left as it is.
# - A form that is not an alist entry does not become one when it is in a
#   varlist: `for (a, b) in x` does not rename `tuple`.
# - Not every form with too few arguments is an error, and one outside of a
#   macro expansion can be.  `...` on a non-final argument is no error here.
# - `keywords-introduced-by` also runs its patterns over the sub-expressions of
#   a definition whose signature under `where` is not a call.  That can only
#   raise an error for a nested definition a little earlier, and is left out.
# - `(var-bounds ...)` is not known as a type variable.
# - Quotes are expanded by `expand_exprquote`, not by a port of
#   `julia-bq-expand`.
# - Gensym numbers differ.

module MacroexpandLegacyscope

using ..JuliaLowering: SyntaxTree, SyntaxList, SyntaxView, LoweringError, ScopeLayer,
    SyntaxContext, @ast, @stm, @mknode, @jl_assert, head, children, numchildren,
    is_leaf, mapchildren, syntax_name, expand_exprquote, base_layer, getmeta, setmeta

"An error flisp raises.  `jl-expand-macroscope` returns these as `(error msg)`."
struct LegacyScopeError <: Exception
    msg::String
end

ls_malformed() = throw(LegacyScopeError("malformed expression"))

mutable struct LegacyGensyCounter
    @atomic n::Int
end
const ls_gensy_counter = LegacyGensyCounter(0)

ls_named_gensy(name::String) =
    string("#", (@atomic ls_gensy_counter.n += 1), "#", name)

const LegacyName = Tuple{String, ScopeLayer}
const LegacyEnv = Base.ImmutableDict{LegacyName, String}

struct LegacyScope
    layer::ScopeLayer
    lno::SyntaxView
    parent::Union{Nothing, LegacyScope}
end

struct LegacyVarlist
    pairs::Vector{LegacyName}
    names::Vector{LegacyName}
end
LegacyVarlist(names::Vector{LegacyName}=LegacyName[]) =
    LegacyVarlist(LegacyName[], names)

"""
    macroexpand_legacyscope(st::Syntax)

Resolve the `hygienic-scope` and `escape` forms of the macro-expanded `st` by
renaming, much as flisp does: the names a macro expansion binds become gensyms,
and its other names become globals of the macro's module.  A `hygienic-scope`
is `(hygienic-scope ex sc::SyntaxContext [lno])` as `expand_expr_hygiene` makes
them, or has a module for `sc` as flisp's do.  `st` must have one
`SyntaxContext` throughout, and the result has that context too.

Where flisp reports an error, this returns `(error msg)` like it does.
"""
function macroexpand_legacyscope(st::SyntaxTree)
    mixed = Base.find_mixed_context(st, st.context)
    @jl_assert isnothing(mixed) (
        mixed, "expected uniform context; use `expand_expr_hygiene` first")
    sc = st.context
    top = sc.layer === nothing ? Base : Base._topmod(base_layer(sc).mod)
    try
        ls_scm_to_julia(ls_julia_expand_macroscopes_(ls_julia_expand_quotes(st)), top)
    catch exc
        exc isa LegacyScopeError || rethrow()
        @ast _ st [:error exc.msg::value]
    end
end

function ls_julia_expand_macroscopes_(st::SyntaxTree)
    env = Ref(LegacyEnv())
    st2 = ls_assign_layers(st, nothing, Dict{LegacyName, String}(), env)
    env[] = ls_new_expansion_env_for(st2, env[], true)
    ls_resolve_expansion_vars_(st2, env[], false)
end

ls_symbol(st::SyntaxTree) = head(st) === :identifier && st.mod === nothing

ls_layer(st::SyntaxTree) =
    getmeta(st, :legacy_layer, nothing)::Union{Nothing, ScopeLayer}

function ls_push_name!(out::Vector{LegacyName}, st::SyntaxTree)
    l = ls_layer(st)
    l === nothing || push!(out, (syntax_name(st), l))
    out
end

ls_cdr(st::SyntaxTree) = is_leaf(st) ? ls_malformed() : children(st)

function ls_nth(st::SyntaxTree, i::Int)
    xs = ls_cdr(st)
    length(xs) >= i ? xs[i] : ls_malformed()
end
ls_cadr(st::SyntaxTree) = ls_nth(st, 1)
ls_caddr(st::SyntaxTree) = ls_nth(st, 2)
ls_cadddr(st::SyntaxTree) = ls_nth(st, 3)

ls_opaque(st::SyntaxTree) = is_leaf(st) || head(st) in (
    :quote, :top, :core, :globalref, :line, :inert, :meta, :inbounds, :inline,
    :noinline, :loopinfo, :toplevel, :module, :macrocall)

ls_underscore_symbol(name::String) = !isempty(name) && all(==('_'), name)

ls_vararg(st::SyntaxTree) = head(st) === :(...) && numchildren(st) == 1

function ls_eventually_call(st::SyntaxTree)
    while true
        h = head(st)
        h === :call && return true
        (h === :where || h === :(::)) || return false
        st = ls_cadr(st)
    end
end

function ls_function_def(st::SyntaxTree)
    h = head(st)
    h === :function || h === :-> ||
        (h === :(=) && numchildren(st) == 2 && ls_eventually_call(st[1]))
end

# decl-var that also identifies f in f()=...
function ls_decl_var_star(st::SyntaxTree)
    while !is_leaf(st)
        h = head(st)
        if h in (:call, :(=), :curly, :where) ||
                (h === :(::) && numchildren(st) != 1)
            st = ls_cadr(st)
        elseif h === :(::)
            return nothing
        else
            return st
        end
    end
    st
end

function ls_decl_vars_star(out::Vector{LegacyName}, st::SyntaxTree)
    if head(st) === :tuple
        for a in children(st)
            ls_decl_vars_star(out, a)
        end
    else
        v = ls_decl_var_star(st)
        v !== nothing && ls_symbol(v) && ls_push_name!(out, v)
    end
    out
end

function ls_let_decl_var(st::SyntaxTree)
    while head(st) === :(::)
        numchildren(st) == 1 && return nothing
        st = ls_cadr(st)
    end
    st
end

function ls_map1(f1, f, st::SyntaxTree)
    cs = SyntaxList(f1(ls_cadr(st)))
    for x in st[2:end]
        push!(cs, f(x))
    end
    @mknode(st; children=cs)
end

function ls_julia_expand_quotes(st::SyntaxTree)
    is_leaf(st) && return st
    h = head(st)
    if h === :inert || h === :module
        st
    elseif h === :quote
        ls_julia_expand_quotes(expand_exprquote(nothing, ls_cadr(st)))
    else
        mapchildren(ls_julia_expand_quotes, st)
    end
end

# `loop-exit` is the default break scope, `loop-cont` is the default continue scope.
ls_default_scope_label(st::SyntaxTree) =
    ls_symbol(st) && syntax_name(st) in ("loop-exit", "loop-cont")

function ls_assign_layers(st::SyntaxTree, s::Union{Nothing, LegacyScope},
                          labels::Dict{LegacyName, String},
                          env::Base.RefValue{LegacyEnv})
    ls_symbol(st) && return s === nothing ? st : setmeta(st, :legacy_layer, s.layer)
    recur = x -> ls_assign_layers(x, s, labels, env)
    @stm st begin
        (_, when=is_leaf(st)) -> st
        [:var"hygienic-scope" _...] -> let body = ls_cadr(st), sc = ls_caddr(st)
            v = head(sc) === :value ? sc.value : nothing
            layer = v isa SyntaxContext ? v.layer :
                v isa Module ? ScopeLayer(v, nothing) : nothing
            layer === nothing && throw(LoweringError(
                st, "`hygienic-scope` requires a `SyntaxContext` or a module"))
            body2 = ls_global_function_name(ls_assign_layers(
                body, LegacyScope(layer, st[3:end], s), labels, env), layer)
            env[] = ls_new_expansion_env_for(body2, env[], true)
            body2
        end
        ([:escape _...], when=s !== nothing) ->
            ls_assign_layers(ls_cadr(st), s.parent, labels, env)
        ([:toplevel _...], when=s !== nothing) ->
            mapchildren(x->ls_rewrap_toplevel(x, s), st)
        (_, when=head(st) in (:symboliclabel, :symbolicgoto, :symbolicblock,
                              :break, :continue)) ->
            ls_rename_label(mapchildren(recur, st), labels)
        (_, when=head(st) in (:inert, :module, :toplevel)) -> st
        (_, when=s === nothing && ls_opaque(st)) ->
            mapchildren(ls_julia_expand_macroscopes_, st)
        [:macrocall _...] -> st
        _ -> mapchildren(recur, st)
    end
end

function ls_rename_label(st::SyntaxTree, labels::Dict{LegacyName, String})
    numchildren(st) >= 1 || return st
    lab = st[1]
    l = ls_layer(lab)
    (ls_symbol(lab) && l !== nothing) || return st
    name = syntax_name(lab)
    name2 = ls_default_scope_label(lab) ? name :
        get!(()->ls_named_gensy(name), labels, (name, l))
    ls_map1(_->@mknode(lab; value=name2, meta=nothing), identity, st)
end

function ls_rewrap_toplevel(arg::SyntaxTree, s::LegacyScope)
    # Minor optimization: A lot of toplevel exprs have just bare line numbers in them.
    # don't bother with the full rewrapping in that case (even though
    # this would be semantically legal) - lowering won't touch them anyways.
    head(arg) === :value && arg.value isa LineNumberNode && return arg
    sc = s
    while sc !== nothing
        arg = @ast _ arg [:var"hygienic-scope" arg sc.layer.mod::value sc.lno...]
        sc = sc.parent
    end
    arg
end

function ls_global_function_name(st::SyntaxTree, layer::ScopeLayer)
    h = head(st)
    (h === :function || (h === :(=) && ls_function_def(st))) || return st
    ls_map1(x->ls_function_name(x, layer), identity, st)
end

function ls_function_name(st::SyntaxTree, layer::ScopeLayer)
    h = head(st)
    if ls_symbol(st)
        ls_layer(st) === layer ? @mknode(st; mod=layer.mod, meta=nothing) : st
    elseif numchildren(st) >= 1 && (h === :curly || h === :where ||
            (h === :call && head(st[1]) !== :(::)) ||
            (h === :(::) && numchildren(st) == 2))
        ls_map1(x->ls_function_name(x, layer), identity, st)
    else
        st
    end
end

# get the name from a function formal argument expression
function ls_try_arg_name(out::Vector{LegacyName}, v::SyntaxTree)
    @stm v begin
        (_, when=ls_symbol(v)) -> ls_push_name!(out, v)
        [:(::) _] -> nothing
        (_, when=head(v) in (:(::), :(...), :kw, :(=))) ->
            ls_try_arg_name(out, ls_cadr(v))
        [:tuple xs...] -> for x in xs
            ls_try_arg_name(out, x)
        end
        # allow certain per-argument annotations
        ([:meta k x], when=(ls_symbol(k) &&
                            syntax_name(k) in ("nospecialize", "specialize"))) ->
            ls_try_arg_name(out, x)
        _ -> nothing
    end
    out
end

# arg names, looking only at positional args
function ls_safe_llist_positional_args(out::Vector{LegacyName}, lst)
    for a in lst
        head(a) === :parameters || ls_try_arg_name(out, a)
    end
    # rest keywords name is not a keyword
    for a in lst
        head(a) === :parameters || continue
        for x in children(a)
            ls_vararg(x) && ls_try_arg_name(out, x)
        end
    end
    out
end

# arg names from keyword arguments
function ls_safe_llist_keyword_args(lst)
    out = LegacyName[]
    for a in lst
        head(a) === :parameters || continue
        for x in children(a)
            # rest keywords name is not a keyword
            ls_vararg(x) || ls_try_arg_name(out, x)
        end
    end
    out
end

ls_arglist_vars(argl) = LegacyVarlist(ls_safe_llist_positional_args(LegacyName[], argl))

# get the list of names from a list of `where` variable expressions
function ls_typevar_names(out::Vector{LegacyName}, lst)
    for v in lst
        name = @stm v begin
            (_, when=is_leaf(v)) -> v
            ([:comparison _ rel1 t rel2 _],
             when=(ls_symbol(rel1) && ls_symbol(rel2) &&
                   syntax_name(rel1) == syntax_name(rel2) &&
                   syntax_name(rel1) in ("<:", ">:"))) -> t
            [:<: t _ _...] -> t
            [:>: t _ _...] -> t
            _ -> nothing
        end
        name !== nothing && ls_symbol(name) && ls_push_name!(out, name)
    end
    out
end

ls_function_vars(sig::SyntaxTree) = @stm sig begin
    # function with static parameters
    [:call [:curly _ sparams...] argl...] -> let vl = ls_arglist_vars(argl)
        ls_typevar_names(vl.names, sparams)
        vl
    end
    # function definition
    [:call name argl...] -> ls_arglist_vars(ls_with_self_arg(name, argl))
    [:(::) [:call name argl...] _] ->
        ls_arglist_vars(ls_with_self_arg(name, argl))
    [:where callspec wheres...] -> let vl = ls_function_vars(callspec)
        vl === nothing && (vl = LegacyVarlist())
        ls_typevar_names(vl.names, wheres)
        vl
    end
    [:tuple args...] -> ls_arglist_vars(args)
    _ -> nothing
end

ls_with_self_arg(name::SyntaxTree, argl) =
    head(name) === :(::) && numchildren(name) == 2 ?
        SyntaxTree[name[1], argl...] : argl

function ls_let_vars(binds::SyntaxTree)
    vl = LegacyVarlist()
    for b in (head(binds) === :block ? children(binds) : SyntaxList(binds))
        v = ls_let_decl_var(b)
        v !== nothing && ls_symbol(v) && ls_push_name!(vl.names, v)
    end
    vl
end

function ls_names_in(out::Vector{LegacyName}, st::SyntaxTree, name::String)
    if ls_symbol(st)
        syntax_name(st) == name && ls_push_name!(out, st)
    else
        for a in children(st)
            ls_names_in(out, a, name)
        end
    end
    out
end

function ls_typedef_vars(spec::SyntaxTree, body::Union{Nothing, SyntaxTree})
    tn = spec
    while head(tn) === :curly || head(tn) === :<:
        tn = ls_cadr(tn)
    end
    tv = spec
    while head(tv) === :<:
        tv = ls_cadr(tv)
    end
    vl = LegacyVarlist()
    ls_symbol(tn) && ls_push_name!(vl.pairs, tn)
    body === nothing || ls_names_in(vl.pairs, body, "new")
    head(tv) === :curly && ls_typevar_names(vl.names, tv[2:end])
    vl
end

# return the names of vars introduced by forms, instead of their transformations.
ls_vars_introduced_by_patterns(x::SyntaxTree) = @stm x begin
    [:function sig _] -> ls_function_vars(sig)
    # expression form function definition
    [:(=) [:curly _ vars...] _] ->
        LegacyVarlist(ls_typevar_names(LegacyName[], vars))
    [:(=) sig _] -> head(sig) === :tuple ? nothing : ls_function_vars(sig)
    # anonymous function
    [:-> a _] -> ls_arglist_vars(
        head(a) === :tuple ? children(a) : SyntaxList(a))
    [:where _ vars...] -> LegacyVarlist(ls_typevar_names(LegacyName[], vars))
    [:let binds _] -> ls_let_vars(binds)
    [:for _ _] -> LegacyVarlist()
    [:generator _ _...] -> LegacyVarlist()
    # macro definition
    [:macro [:call _ argl...] _] -> ls_arglist_vars(argl)
    [:try _ catchvar _...] -> let vl = LegacyVarlist()
        ls_symbol(catchvar) && ls_push_name!(vl.names, catchvar)
        vl
    end
    [:struct _ spec body] -> ls_typedef_vars(spec, body)
    [:abstract spec] -> ls_typedef_vars(spec, nothing)
    [:primitive spec _] -> ls_typedef_vars(spec, nothing)
    _ -> nothing
end

ls_function_keywords(sig::SyntaxTree) = @stm sig begin
    [:call _ argl...] -> ls_safe_llist_keyword_args(argl)
    [:(::) [:call _ argl...] _] -> ls_safe_llist_keyword_args(argl)
    [:where callspec _...] -> ls_function_keywords(callspec)
    _ -> LegacyName[]
end

ls_keywords_introduced_by(x::SyntaxTree) = @stm x begin
    [:function sig _] -> ls_function_keywords(sig)
    [:(=) sig _] -> ls_function_keywords(sig)
    _ -> LegacyName[]
end

function ls_find_declared_vars_in_expansion(out::Vector{LegacyName}, st::SyntaxTree,
                                            decl::Symbol, outer::Bool)
    ls_opaque(st) && return out
    if head(st) === decl
        for a in children(st)
            v = ls_decl_var_star(a)
            v !== nothing && ls_symbol(v) && ls_push_name!(out, v)
        end
    elseif !outer && ls_function_def(st)
    else
        for a in children(st)
            ls_find_declared_vars_in_expansion(out, a, decl, false)
        end
    end
    out
end

function ls_find_assigned_vars_in_expansion(out::Vector{LegacyName}, st::SyntaxTree,
                                            outer::Bool)
    ls_opaque(st) && return out
    h = head(st)
    if !outer && ls_function_def(st)
        # N.B. the `!outer` check means function defs not nested in any
        # (non-hygienic-scope) expression are missed, and resolved to the
        # macro-definition-module global (#32026).
        # pick up only function name
        fname = if h === :(=)
            ls_decl_var_star(ls_cadr(st))
        elseif h === :function && head(ls_cadr(st)) !== :tuple
            ls_decl_var_star(ls_cadr(st))
        end
        fname !== nothing && ls_symbol(fname) && ls_push_name!(out, fname)
    elseif h === :(=) && !ls_function_def(st)
        ls_decl_vars_star(out, ls_cadr(st))
        ls_find_assigned_vars_in_expansion(out, ls_caddr(st), false)
    elseif h === :tuple
        for x in children(st)
            ls_find_assigned_vars_in_expansion(
                out, head(x) === :(=) ? ls_caddr(x) : x, false)
        end
    else
        for x in children(st)
            ls_find_assigned_vars_in_expansion(out, x, false)
        end
    end
    out
end

function ls_new_expansion_env_for(x::SyntaxTree, env::LegacyEnv, outermost::Bool=false)
    is_leaf(x) && return env
    vl = ls_vars_introduced_by_patterns(x)
    (outermost || vl !== nothing) || return env
    globals = ls_find_declared_vars_in_expansion(LegacyName[], x, :global, true)
    v = ls_find_declared_vars_in_expansion(LegacyName[], x, :local, true)
    ls_find_assigned_vars_in_expansion(v, x, true)
    vl === nothing || append!(v, vl.names)

    for n in unique!(v)
        n in globals || haskey(env, n) || (env = LegacyEnv(env, n, ls_named_gensy(n[1])))
    end
    for k in ls_keywords_introduced_by(x)
        env = LegacyEnv(env, k, k[1])
    end
    if vl !== nothing
        for k in vl.pairs
            env = LegacyEnv(env, k, k[1])
        end
    end
    env
end

function ls_scm_to_julia(st::SyntaxTree, top::Module)
    is_leaf(st) && return ls_layer(st) === nothing ? st : @mknode(st; meta=nothing)
    h = head(st)
    if h === :core && numchildren(st) >= 1 && ls_symbol(st[1])
        @mknode(st[1]; mod=Core)
    elseif h === :top && numchildren(st) >= 1 && ls_symbol(st[1])
        @mknode(st[1]; mod=top)
    elseif h === :globalref && numchildren(st) >= 2 && ls_symbol(st[2]) &&
            head(st[1]) === :value && st[1].value isa Module
        @mknode(st[2]; mod=st[1].value)
    else
        mapchildren(x->ls_scm_to_julia(x, top), st)
    end
end

# resolve a `(call ccall name cconv ...)` with `resolve`, keeping the calling
# convention as a bare keyword; `nothing` if `st` is not such a call
function ls_resolve_ccall_cconv(st::SyntaxTree, resolve)
    numchildren(st) >= 3 || return nothing
    f, cconv = st[1], st[3]
    (ls_symbol(f) && syntax_name(f) == "ccall") || return nothing
    (ls_symbol(cconv) && syntax_name(cconv) in (
        "cdecl", "stdcall", "fastcall", "thiscall", "llvmcall")) ||
            return nothing
    cs = SyntaxList(f, resolve(st[2]), cconv)
    for x in st[4:end]
        push!(cs, resolve(x))
    end
    @mknode(st; children=cs)
end

function ls_resolve_expansion_vars_with_new_env(x::SyntaxTree, env::LegacyEnv,
                                                inarg::Bool)
    # let is strange in that it needs both old and new envs within the same
    # expression
    head(x) === :let || (env = ls_new_expansion_env_for(x, env))
    ls_resolve_expansion_vars_(x, env, inarg)
end

function ls_resolve_sym(st::SyntaxTree, env::LegacyEnv)
    l = ls_layer(st)
    l === nothing && return st
    name = syntax_name(st)
    (name in ("begin", "end", "ccall", "cglobal") || ls_underscore_symbol(name)) &&
        return st
    a = get(env, (name, l), nothing)
    a === nothing ? @mknode(st; mod=l.mod, meta=nothing) :
        a == name ? st : @mknode(st; value=a, meta=nothing)
end

# keep track of environment, rename locals to gensyms
# and wrap globals in (globalref module var) for macro's home module
function ls_resolve_expansion_vars_(st::SyntaxTree, env::LegacyEnv, inarg::Bool)
    ls_symbol(st) && return ls_resolve_sym(st, env)
    ls_opaque(st) && return st
    resolve = x -> ls_resolve_expansion_vars_with_new_env(x, env, inarg)
    @stm st begin
        [:global _...] -> mapchildren(x->ls_resolve_global_arg(x, env, inarg), st)
        (_, when=head(st) in (:using, :import, :export, :public, :boundscheck,
                              :purity, :ssavalue, :symboliclabel, :symbolicgoto)) -> st
        # recursively expand the body of a symbolic block
        [:symbolicblock _...] -> let lab = ls_cadr(st), body = ls_caddr(st)
            @ast _ st [:symbolicblock lab ls_resolve_expansion_vars_(body, env, inarg)]
        end
        [:struct _...] -> let mut = ls_cadr(st)
            spec = ls_resolve_expansion_vars_(ls_caddr(st), env, inarg)
            body = mapchildren(
                x->ls_resolve_struct_field_expansion(x, env, inarg), ls_cadddr(st))
            @ast _ st [:struct mut spec body]
        end
        [:parameters _...] -> mapchildren(st) do x
            # `x` by itself after ; means `x=x`
            x2 = !inarg && ls_symbol(x) && ls_layer(x) !== nothing ?
                (@ast _ x [:kw x x]) : x
            ls_resolve_expansion_vars_(x2, env, false)
        end
        [:-> _...] -> let
            sig = ls_resolve_arrow_sig(ls_cadr(st), env, inarg)
            body = ls_resolve_expansion_vars_with_new_env(ls_caddr(st), env, inarg)
            @ast _ st [:-> sig body]
        end
        (_, when=head(st) in (:(=), :function)) ->
            ls_map1(x->ls_resolve_in_lhs(x, env, inarg), resolve, st)
        [:kw name dflt _...] -> let
            # in keyword arg A=B, don't transform "A"
            kwname = x -> inarg ? ls_resolve_expansion_vars_(x, env, inarg) : x
            name2 = @stm name begin
                [:(::)] -> ls_malformed()
                [:(::) t] -> @ast _ name [:(::) ls_resolve_expansion_vars_(t, env, inarg)]
                [:(::) a t _...] ->
                    @ast _ name [:(::) kwname(a) ls_resolve_expansion_vars_(t, env, inarg)]
                _ -> kwname(name)
            end
            @ast _ st [:kw name2 ls_resolve_expansion_vars_with_new_env(dflt, env, inarg)]
        end
        [:kw _...] -> st
        (_, when=head(st) in (:let, :for)) -> let
            newenv = ls_new_expansion_env_for(st, env)
            body = ls_resolve_expansion_vars_(ls_caddr(st), newenv, inarg)
            letlike = x -> ls_resolve_letlike_assign(x, env, newenv, inarg)
            binds = ls_cadr(st)
            binds2 = head(binds) === :block ? mapchildren(letlike, binds) : letlike(binds)
            @mknode(st; children=SyntaxList(binds2, body))
        end
        [:generator _...] -> let
            newenv = ls_new_expansion_env_for(st, env)
            body = ls_resolve_expansion_vars_(ls_cadr(st), newenv, inarg)
            letlike = x -> ls_resolve_letlike_assign(x, env, newenv, inarg)
            flt = ls_caddr(st)
            if head(flt) === :filter
                cond = ls_resolve_expansion_vars_(ls_cadr(flt), newenv, inarg)
                rs = SyntaxTree[letlike(r) for r in flt[2:end]]
                @ast _ st [:generator body [:filter(flt) cond rs...]]
            else
                rs = SyntaxTree[letlike(r) for r in st[2:end]]
                @ast _ st [:generator body rs...]
            end
        end
        [:tuple _...] -> mapchildren(st) do x
            head(x) === :(=) ||
                return ls_resolve_expansion_vars_with_new_env(x, env, inarg)
            k = ls_cadr(x)
            v = ls_resolve_expansion_vars_with_new_env(ls_caddr(x), env, inarg)
            @ast _ x [:(=) k v]
        end
        [:call _...] -> let r = ls_resolve_ccall_cconv(st, resolve)
            r === nothing ? mapchildren(resolve, st) : r
        end
        # todo: trycatch
        _ -> mapchildren(resolve, st)
    end
end

function ls_resolve_global_arg(arg::SyntaxTree, env::LegacyEnv, inarg::Bool)
    head(arg) === :(=) || return ls_unescape_global_lhs(arg, env, inarg)
    l = ls_unescape_global_lhs(ls_cadr(arg), env, inarg)
    r = ls_resolve_expansion_vars_with_new_env(ls_caddr(arg), env, inarg)
    @ast _ arg [:(=) l r]
end

function ls_unescape_global_lhs(st::SyntaxTree, env::LegacyEnv, inarg::Bool)
    @stm st begin
        (_, when=is_leaf(st)) -> st
        (_, when=head(st) in (:parameters, :tuple)) ->
            mapchildren(x->ls_unescape_global_lhs(x, env, inarg), st)
        [:(::) x t] -> @ast _ st [:(::)
            ls_unescape_global_lhs(x, env, inarg)
            ls_resolve_expansion_vars_with_new_env(t, env, inarg)]
        [:kw x t] -> @ast _ st [:kw
            ls_unescape_global_lhs(x, env, inarg)
            ls_resolve_expansion_vars_with_new_env(t, env, inarg)]
        _ -> ls_resolve_expansion_vars_with_new_env(st, env, inarg)
    end
end

# type has special behavior: identifiers inside are
# field names, not expressions.
function ls_resolve_struct_field_expansion(x::SyntaxTree, env::LegacyEnv, inarg::Bool)
    @stm x begin
        (_, when=is_leaf(x)) -> x
        [:(::) _...] -> let name = ls_cadr(x)
            t = ls_resolve_expansion_vars_(ls_caddr(x), env, inarg)
            @ast _ x [:(::) name t]
        end
        (_, when=head(x) in (:const, :atomic)) ->
            @mknode(x; children=SyntaxList(
                ls_resolve_struct_field_expansion(ls_cadr(x), env, inarg)))
        _ -> ls_resolve_expansion_vars_with_new_env(x, env, inarg)
    end
end

function ls_resolve_letlike_assign(bind::SyntaxTree, env::LegacyEnv,
                                   newenv::LegacyEnv, inarg::Bool)
    # Just expand everything else that's not an assignment. N.B.: This
    # includes assignments inside escapes, which probably need special
    # handling (TODO).
    head(bind) === :(=) || return ls_resolve_expansion_vars_(bind, newenv, inarg)
    # expand binds in newenv, and initial values in old env
    lhs = ls_resolve_in_lhs(ls_cadr(bind), newenv, inarg)
    rhs = ls_resolve_expansion_vars_(ls_caddr(bind), env, inarg)
    @ast _ bind [:(=) lhs rhs]
end

# `ls_resolve_expansion_vars_with_new_env`, but turn on `inarg` if we get inside
# a formal argument list. `st` in general might be e.g. `(f{T}(x)::T) where T`,
# and we want `inarg` to be true for the `(x)` part.
function ls_resolve_in_lhs(st::SyntaxTree, env::LegacyEnv, inarg::Bool)
    recur = x -> ls_resolve_in_lhs(x, env, inarg)
    other = x -> ls_resolve_expansion_vars_with_new_env(x, env, inarg)
    arg = x -> ls_resolve_expansion_vars_with_new_env(x, env, true)
    @stm st begin
        [:where _...] -> ls_map1(recur, other, st)
        [:(::) _...] -> let x = recur(ls_cadr(st))
            @ast _ st [:(::) x other(ls_caddr(st))]
        end
        [:call _...] -> ls_map1(other, arg, st)
        [:tuple _...] -> mapchildren(arg, st)
        _ -> other(st)
    end
end

function ls_resolve_arrow_sig(st::SyntaxTree, env::LegacyEnv, inarg::Bool)
    h = head(st)
    h === :tuple ? ls_resolve_in_lhs(st, env, inarg) :
    h === :where ? ls_map1(
        x->ls_resolve_arrow_sig(x, env, inarg),
        x->ls_resolve_expansion_vars_with_new_env(x, env, inarg), st) :
    ls_resolve_expansion_vars_with_new_env(st, env, true)
end

end

function _macroexpand_legacyscope(mod::Module, st::SyntaxTree, world::UInt)
    if st.context.layer === nothing
        st1 = rebase_layers(st, mod)
    else
        sc = is_base_layer(st.context) ? st.context : escape_layer(st.context, true)
        st1 = expand_expr_hygiene(st, sc)
    end
    MacroexpandLegacyscope.macroexpand_legacyscope(st1)
end

"""
    macroexpand_legacyscope(mod, x, world)

The second step of `macroexpand(mod, x; legacyscope=true)`: resolve the hygiene
of the macro-expanded `x` by renaming.  `x` is `Syntax` with its hygiene in its
contexts, or an `Expr` (or `Syntax` with no layers) with `hygienic-scope` and
`escape` forms.
"""
function macroexpand_legacyscope(mod::Module, st::SyntaxTree, world::UInt)
    __script_exit_invoke_in_lowering_world(
        _macroexpand_legacyscope, mod, st, world)::SyntaxTree
end
function macroexpand_legacyscope(mod::Module, @nospecialize(ex), world::UInt)
    ex isa Expr || return ex
    syntax_to_expr(macroexpand_legacyscope(mod, expr_to_syntax(ex), world))
end
