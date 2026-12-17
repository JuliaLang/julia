# Legacy macro scope expansion: a port of flisp's `jl-expand-macroscope`
# (`julia-expand-macroscope` in src/macroexpand.scm) from `Expr` to `Syntax`.
#
# Known differences from flisp:
# - `Syntax` has no line number nodes in `block` and `toplevel`, where flisp
#   has them as arguments like any other.
# - `safe-llist-keyword-args` joins the `parameters` of a signature with
#   `nconc`, so that flisp changes its input when there are two of them.
# - `keywords-introduced-by` also runs its patterns over the sub-expressions of
#   a definition whose signature under `where` is not a call.  That can only
#   raise an error for a nested definition a little earlier, and is left out.
# - `(var-bounds ...)` is not known as a type variable.
# - Quotes are expanded by `expand_exprquote`, not by a port of
#   `julia-bq-expand`.
# - A junk entry (see `ls_push_var!`) is an error when it is used and what
#   replaces the name has a head that `Syntax` keeps for leaves, like `value`.
# - The scope of a `hygienic-scope` must be a module.
# - Gensym numbers differ.

module MacroexpandLegacyscope

using ..JuliaLowering: SyntaxTree, SyntaxList, SyntaxView, LoweringError, UNUSED,
    @ast, @stm, @mknode, @jl_assert, head, children, numchildren, is_leaf,
    mapchildren, syntax_name, syntax_to_expr, expand_exprquote, base_layer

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

const LegacyEnvVal = Union{String, SyntaxTree}
const LegacyEnv = Base.ImmutableDict{String, LegacyEnvVal}

struct LegacyScope
    env::LegacyEnv
    mod::Module
    lno::SyntaxView
    parent::Union{Nothing, LegacyScope}
end

ls_with_env(s::LegacyScope, env::LegacyEnv) =
    LegacyScope(env, s.mod, s.lno, s.parent)

struct LegacyVarlist
    pairs::Vector{Pair{String, LegacyEnvVal}}
    names::Vector{String}
end
LegacyVarlist(names::Vector{String}=String[]) =
    LegacyVarlist(Pair{String, LegacyEnvVal}[], names)

struct LegacyLabels
    names::Dict{String, String}
    parent::Union{Nothing, LegacyLabels}
end

"""
    macroexpand_legacyscope(st::Syntax)

Resolve the `hygienic-scope` and `escape` forms of the macro-expanded `st` the
way flisp does: by renaming the locals of each macro expansion and making its
other names globals of the macro's module.  `st` must have one `SyntaxContext`
throughout (see `expand_expr_hygiene`), and the result has that context too.

Where flisp reports an error, this returns `(error msg)` like it does.
"""
function macroexpand_legacyscope(st::SyntaxTree)
    mixed = Base.find_mixed_context(st, st.context)
    @jl_assert isnothing(mixed) (
        mixed, "expected uniform context; use `expand_expr_hygiene` first")
    sc = st.context
    top = sc.layer === nothing ? Base : Base._topmod(base_layer(sc).mod)
    try
        st1 = ls_julia_expand_quotes(st)
        st2 = ls_rename_symbolic_labels_(
            st1, LegacyLabels(Dict{String, String}(), nothing))
        ls_scm_to_julia(ls_julia_expand_macroscopes_(st2), top)
    catch exc
        exc isa LegacyScopeError || rethrow()
        @ast _ st [:error exc.msg::value]
    end
end

ls_symbol(st::SyntaxTree) = head(st) === :identifier && st.mod === nothing

ls_leaf_list(st::SyntaxTree) = is_leaf(st) && (
    head(st) === :identifier ? st.mod !== nothing :
    head(st) === :value && st.value isa Union{Bool, Nothing, LineNumberNode})

ls_pair(st::SyntaxTree) = !is_leaf(st) || ls_leaf_list(st)

function ls_car(st::SyntaxTree)
    is_leaf(st) || return head(st)
    ls_leaf_list(st) || ls_malformed()
    v = st.value
    head(st) === :identifier ? (st.mod === Core ? :core : :globalref) :
        v === true ? Symbol("true") : v === false ? Symbol("false") :
        v === nothing ? :null : :line
end

function ls_cdr(st::SyntaxTree)
    is_leaf(st) || return children(st)
    ls_leaf_list(st) || ls_malformed()
    v = st.value
    if head(st) === :identifier
        name = @mknode(st; mod=nothing)
        st.mod === Core ? SyntaxList(name) :
            SyntaxList(@mknode(st; head=:value, value=st.mod, mod=nothing), name)
    elseif v isa LineNumberNode
        file = v.file
        SyntaxList(@mknode(st; value=v.line), file isa Symbol ?
            @mknode(st; head=:identifier, value=String(file)) : @mknode(st; value=file))
    else
        SyntaxList()
    end
end

function ls_nth(st::SyntaxTree, i::Int)
    xs = ls_cdr(st)
    length(xs) >= i ? xs[i] : ls_malformed()
end
ls_cadr(st::SyntaxTree) = ls_nth(st, 1)
ls_caddr(st::SyntaxTree) = ls_nth(st, 2)
ls_cadddr(st::SyntaxTree) = ls_nth(st, 3)

ls_opaque(st::SyntaxTree) = is_leaf(st) || head(st) in (
    :quote, :top, :core, :globalref, :line, :break, :inert, :meta,
    :inbounds, :inline, :noinline, :loopinfo)

ls_underscore_symbol(name::String) = !isempty(name) && all(==('_'), name)
ls_underscore_symbol(st::SyntaxTree) =
    ls_symbol(st) && ls_underscore_symbol(syntax_name(st))

ls_vararg(st::SyntaxTree) = head(st) === :(...) && numchildren(st) == 1

function ls_unescape(st::SyntaxTree)
    while head(st) === :escape
        st = ls_cadr(st)
    end
    st
end

# strip the escapes and nested-macro scopes around a keyword symbol
function ls_unescape_keyword(st::SyntaxTree)
    while head(st) === :escape || head(st) === :var"hygienic-scope"
        st = ls_cadr(st)
    end
    st
end

function ls_reescape(ux::SyntaxTree, x::SyntaxTree)
    while head(x) === :escape
        ux = @ast _ x [:escape ux]
        x = ls_cadr(x)
    end
    ux
end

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

function ls_assigned_name(st::SyntaxTree)
    while head(st) in (:call, :curly, :where) ||
            (head(st) === :(::) && ls_eventually_call(st))
        st = ls_cadr(st)
    end
    st
end

# decl-var that also identifies f in f()=...
function ls_decl_var_star(st::SyntaxTree)
    while !is_leaf(st)
        h = head(st)
        if h in (:call, :(=), :curly, :where) ||
                (h === :(::) && numchildren(st) != 1)
            st = ls_cadr(st)
        elseif h in (:escape, :var"hygienic-scope", :(::))
            return nothing
        else
            return st
        end
    end
    st
end

function ls_decl_vars_star(out::Vector{String}, st::SyntaxTree)
    if head(st) === :tuple
        for a in children(st)
            ls_decl_vars_star(out, a)
        end
    else
        v = ls_decl_var_star(st)
        v !== nothing && ls_symbol(v) && push!(out, syntax_name(v))
    end
    out
end

# decl-var that can sort of handle scope hygiene, but very badly
function ls_let_decl_var(st::SyntaxTree)
    while !is_leaf(st)
        h = head(st)
        if h in (:escape, :var"hygienic-scope") ||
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

function ls_lhs_decls(out::Vector{SyntaxTree}, st::SyntaxTree)
    if ls_symbol(st) || head(st) === :(::)
        push!(out, st)
    elseif head(st) === :tuple || head(st) === :parameters
        for a in children(st)
            ls_lhs_decls(out, a)
        end
    end
    out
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

function ls_relabel!(lab::SyntaxTree, l::LegacyLabels)
    (l.parent === nothing || !ls_symbol(lab)) && return lab
    name = syntax_name(lab)
    @mknode(lab; value=get!(()->ls_named_gensy(name), l.names, name))
end

function ls_rename_symbolic_labels_(st::SyntaxTree, l::LegacyLabels)
    ls_opaque(st) && return st
    outer = l.parent
    in_macro = outer !== nothing
    @stm st begin
        [:var"hygienic-scope" body m lno...] -> let
            body2 = ls_rename_symbolic_labels_(
                body, LegacyLabels(Dict{String, String}(), l))
            @ast _ st [:var"hygienic-scope" body2 m lno...]
        end
        [:var"hygienic-scope" _...] -> ls_malformed()
        ([:escape _...], when=in_macro) ->
            @ast _ st [:escape ls_rename_symbolic_labels_(ls_cadr(st), outer)]
        [:symbolicgoto _...] ->
            @ast _ st [:symbolicgoto ls_relabel!(ls_cadr(st), l)]
        [:symboliclabel _...] ->
            @ast _ st [:symboliclabel ls_relabel!(ls_cadr(st), l)]
        [:symbolicblock _...] -> let lab = ls_cadr(st)
            lab2 = ls_default_scope_label(lab) ? lab : ls_relabel!(lab, l)
            @ast _ st [:symbolicblock lab2 ls_rename_symbolic_labels_(ls_caddr(st), l)]
        end
        ([:continue lab _...], when=ls_symbol(lab)) -> let
            name = syntax_name(lab)
            name2 = in_macro ? get(l.names, name, name) : name
            lab2 = name2 == name ? lab : @mknode(lab; value=name2)
            @ast _ st [:continue lab2]
        end
        _ -> mapchildren(x->ls_rename_symbolic_labels_(x, l), st)
    end
end

function ls_push_var!(vl::LegacyVarlist, x::SyntaxTree)
    if ls_symbol(x)
        push!(vl.names, syntax_name(x))
    elseif ls_pair(x)
        push!(vl.pairs, String(ls_car(x)) => x)
    end
    vl
end

function ls_varlist(elems)
    vl = LegacyVarlist()
    for x in elems
        ls_push_var!(vl, x)
    end
    vl
end

function ls_cdr_expr(a::SyntaxTree)
    xs = ls_cdr(a)
    if !isempty(xs) && ls_symbol(xs[1])
        @mknode(a; head=Symbol(syntax_name(xs[1])), children=xs[2:end])
    else
        @mknode(a; head=:value, children=nothing,
                value=Any[syntax_to_expr(x) for x in xs])
    end
end

# get the name from a function formal argument expression, allowing `(escape x)`
function ls_try_arg_name(out::Vector{String}, v::SyntaxTree, escaped::Bool)
    @stm v begin
        (_, when=ls_symbol(v)) -> escaped || push!(out, syntax_name(v))
        [:(::) _] -> nothing
        (_, when=head(v) in (:(::), :(...), :kw, :(=), :var"hygienic-scope")) ->
            ls_try_arg_name(out, ls_cadr(v), escaped)
        [:escape _...] -> escaped && let x = ls_cadr(v)
            ls_symbol(x) && push!(out, syntax_name(x))
        end
        [:tuple xs...] -> for x in xs
            ls_try_arg_name(out, x, escaped)
        end
        # allow certain per-argument annotations
        ([:meta k x], when=(ls_symbol(k) &&
                            syntax_name(k) in ("nospecialize", "specialize"))) ->
            ls_try_arg_name(out, x, escaped)
        _ -> nothing
    end
    out
end

# arg names, looking only at positional args
function ls_safe_llist_positional_args(out::Vector{String}, lst, escaped::Bool)
    for a in lst
        head(a) === :parameters || ls_try_arg_name(out, a, escaped)
    end
    # rest keywords name is not a keyword
    for a in lst
        head(a) === :parameters || continue
        for x in children(a)
            ls_vararg(x) && ls_try_arg_name(out, x, escaped)
        end
    end
    out
end

# arg names from keyword arguments, and positional arguments with escaped names
function ls_safe_llist_keyword_args(lst)
    out = String[]
    kwargs = SyntaxTree[]
    for a in lst
        head(a) === :parameters || continue
        for x in children(a)
            # rest keywords name is not a keyword
            ls_vararg(x) || push!(kwargs, x)
        end
    end
    for x in kwargs
        ls_try_arg_name(out, x, false)
    end
    for x in kwargs
        ls_try_arg_name(out, x, true)
    end
    # count escaped argument names as "keywords" to prevent renaming
    ls_safe_llist_positional_args(out, lst, true)
end

ls_fill_missing_argname(a::SyntaxTree) = @stm a begin
    [:(::)] -> ls_malformed()
    [:(::) t] -> @ast _ a [:(::) UNUSED::identifier t]
    [:(::) n t] ->
        ls_underscore_symbol(n) ? (@ast _ a [:(::) UNUSED::identifier(n) t]) : a
    _ -> ls_underscore_symbol(a) ? (@ast _ a UNUSED::identifier) : a
end

ls_fix_arg(a::SyntaxTree) = @stm a begin
    [:kw x d _...] -> @ast _ a [:kw ls_fill_missing_argname(x) d]
    [:kw _...] -> ls_malformed()
    [:(...) _...] -> @ast _ a [:(...) ls_fill_missing_argname(ls_cadr(a))]
    _ -> ls_fill_missing_argname(a)
end

function ls_fix_arglist(l)
    for i in 1:length(l)-1
        ls_vararg(l[i]) && throw(LegacyScopeError(
            "invalid \"...\" on non-final argument"))
    end
    SyntaxTree[ls_fix_arg(a) for a in l]
end

ls_arglist_vars(argl) = LegacyVarlist(
    ls_safe_llist_positional_args(String[], ls_fix_arglist(argl), false))

# get the list of names from a list of `where` variable expressions
function ls_typevar_names(out::Vector{String}, lst)
    for v in lst
        try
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
            name === nothing && continue
            name = ls_unescape(name)
            ls_symbol(name) && push!(out, syntax_name(name))
        catch exc
            exc isa LegacyScopeError || rethrow()
        end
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
    elems = SyntaxTree[]
    cons! = v -> v === nothing || pushfirst!(elems, v)
    symdecl = x -> ls_symbol(x) || head(x) === :(::)
    for b in (head(binds) === :block ? children(binds) : SyntaxList(binds))
        ux = ls_unescape(b)
        if symdecl(ux)
            # just symbol -> add local
            cons!(ls_let_decl_var(ux))
        elseif head(b) === :(=) && numchildren(b) == 2
            # some kind of assignment
            lhs = b[1]
            ux = ls_unescape(lhs)
            if symdecl(ux)
                # a=b -> add argument
                cons!(ls_let_decl_var(ux))
            elseif ls_eventually_call(lhs)
                # f()=c
                cons!(ls_assigned_name(lhs))
            elseif head(lhs) === :tuple
                vars = SyntaxTree[]
                for d in ls_lhs_decls(SyntaxTree[], lhs)
                    head(d) === :(::) && (d = ls_cadr(d))
                    v = ls_let_decl_var(d)
                    v === nothing || push!(vars, v)
                end
                prepend!(elems, vars)
            else
                return nothing
            end
        else
            return nothing
        end
    end
    ls_varlist(elems)
end

function ls_for_vars(assgn::SyntaxTree)
    ls_car(assgn) === :block && return ls_varlist(map(ls_cadr, ls_cdr(assgn)))
    lhs = ls_cadr(assgn)
    vl = LegacyVarlist()
    ls_pair(lhs) || return vl
    push!(vl.names, String(ls_car(lhs)))
    for x in ls_cdr(lhs)
        ls_push_var!(vl, x)
    end
    vl
end

function ls_typedef_vars(spec::SyntaxTree, has_new::Bool)
    tn = spec
    while head(tn) === :curly || head(tn) === :<:
        tn = ls_cadr(tn)
    end
    tv = spec
    while head(tv) === :<:
        tv = ls_cadr(tv)
    end
    vl = LegacyVarlist()
    tn = ls_unescape(tn)
    ls_symbol(tn) && push!(vl.pairs, syntax_name(tn) => syntax_name(tn))
    has_new && push!(vl.pairs, "new" => "new")
    head(tv) === :curly && ls_typevar_names(vl.names, tv[2:end])
    vl
end

# return the names of vars introduced by forms, instead of their transformations.
ls_vars_introduced_by_patterns(x::SyntaxTree) = @stm x begin
    [:function sig _] -> ls_function_vars(sig)
    # expression form function definition
    [:(=) [:curly _ vars...] _] ->
        LegacyVarlist(ls_typevar_names(String[], vars))
    [:(=) sig _] -> head(sig) === :tuple ? nothing : ls_function_vars(sig)
    # anonymous function
    [:-> a _] -> ls_arglist_vars(
        head(a) === :tuple ? children(a) : SyntaxList(a))
    [:where _ vars...] -> LegacyVarlist(ls_typevar_names(String[], vars))
    [:let binds _] -> ls_let_vars(binds)
    [:for assgn _] -> ls_for_vars(assgn)
    [:generator _ [:filter _ assgn...]] -> ls_varlist(map(ls_cadr, assgn))
    [:generator _ assgn...] -> ls_varlist(map(ls_cadr, assgn))
    # macro definition
    [:macro [:call _ argl...] _] -> ls_arglist_vars(argl)
    [:try _ catchvar _] -> ls_varlist(SyntaxList(catchvar))
    [:try _ catchvar _ _] -> ls_varlist(SyntaxList(catchvar))
    [:struct _ spec _] -> ls_typedef_vars(spec, true)
    [:abstract spec] -> ls_typedef_vars(spec, false)
    [:primitive spec _] -> ls_typedef_vars(spec, false)
    _ -> nothing
end

ls_function_keywords(sig::SyntaxTree) = @stm sig begin
    [:call _ argl...] -> ls_safe_llist_keyword_args(ls_fix_arglist(argl))
    [:(::) [:call _ argl...] _] -> ls_safe_llist_keyword_args(ls_fix_arglist(argl))
    [:where callspec _...] -> ls_function_keywords(callspec)
    _ -> String[]
end

ls_keywords_introduced_by(x::SyntaxTree) = @stm x begin
    [:function sig _] -> ls_function_keywords(sig)
    [:(=) sig _] -> ls_function_keywords(sig)
    _ -> String[]
end

# count hygienic / escape pairs
# and call `lam` on any block at the same hygienic scope
function ls_resume_on_escape(lam, st::SyntaxTree, nblocks::Int)
    ls_opaque(st) && return nothing
    h = head(st)
    if h === :lambda || h === :module || h === :toplevel
    elseif h === :var"hygienic-scope"
        ls_resume_on_escape(lam, ls_cadr(st), nblocks + 1)
    elseif h === :escape
        x = ls_cadr(st)
        nblocks == 0 ? lam(x) : ls_resume_on_escape(lam, x, nblocks - 1)
    else
        for a in children(st)
            ls_resume_on_escape(lam, a, nblocks)
        end
    end
    nothing
end

function ls_find_declared_vars_in_expansion(out::Vector{SyntaxTree}, st::SyntaxTree,
                                            decl::Symbol, outer::Bool)
    ls_opaque(st) && return out
    h = head(st)
    if h === :escape
    elseif h === :var"hygienic-scope"
        ls_resume_on_escape(
            x->ls_find_declared_vars_in_expansion(out, x, decl, outer), ls_cadr(st), 0)
    elseif h === decl
        for a in children(st)
            v = ls_decl_var_star(a)
            v === nothing || push!(out, v)
        end
    elseif !outer && ls_function_def(st)
    else
        for a in children(st)
            ls_find_declared_vars_in_expansion(out, a, decl, false)
        end
    end
    out
end

function ls_find_assigned_vars_in_expansion(out::Vector{String}, st::SyntaxTree,
                                            outer::Bool)
    ls_opaque(st) && return out
    h = head(st)
    if h === :escape
    elseif h === :var"hygienic-scope"
        ls_resume_on_escape(
            x->ls_find_assigned_vars_in_expansion(out, x, outer), ls_cadr(st), 0)
    elseif !outer && ls_function_def(st)
        # N.B. the `!outer` check means function defs not nested in any
        # (non-hygienic-scope) expression are missed, and resolved to the
        # macro-definition-module global (#32026).
        # pick up only function name
        fname = if h === :(=)
            ls_decl_var_star(ls_cadr(st))
        elseif h === :function && head(ls_cadr(st)) !== :tuple
            ls_decl_var_star(ls_cadr(st))
        end
        fname !== nothing && ls_symbol(fname) && push!(out, syntax_name(fname))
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

    seen = Set{String}()
    for g in ls_find_declared_vars_in_expansion(SyntaxTree[], x, :global, true)
        ls_symbol(g) && push!(seen, syntax_name(g))
    end
    v = LegacyEnvVal[]
    for d in ls_find_declared_vars_in_expansion(SyntaxTree[], x, :local, true)
        ls_symbol(d) ? push!(v, syntax_name(d)) : ls_pair(d) && push!(v, d)
    end
    append!(v, ls_find_assigned_vars_in_expansion(String[], x, true))
    vl === nothing || append!(v, vl.names)

    keep = trues(length(v))
    for i in length(v):-1:1
        n = v[i]
        n isa String || continue
        n in seen ? (keep[i] = false) : push!(seen, n)
    end

    entries = Pair{String, LegacyEnvVal}[]
    for n in v[keep]
        if n isa String
            g = ls_named_gensy(n)
            haskey(env, n) || push!(entries, n => g)
        else
            k = String(ls_car(n))
            haskey(env, k) || push!(entries, k => n)
        end
    end

    for k in Iterators.reverse(ls_keywords_introduced_by(x))
        env = LegacyEnv(env, k, k)
    end
    for (k, val) in Iterators.reverse(entries)
        env = LegacyEnv(env, k, val)
    end
    if vl !== nothing
        for (k, val) in Iterators.reverse(vl.pairs)
            env = LegacyEnv(env, k, val)
        end
    end
    env
end

function ls_scm_to_julia(st::SyntaxTree, top::Module)
    is_leaf(st) && return st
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

function ls_julia_expand_macroscopes_(st::SyntaxTree)
    is_leaf(st) && return st
    h = head(st)
    if h === :inert || h === :module || h === :toplevel
        st
    elseif h === :var"hygienic-scope"
        ls_resolve_scope(st, nothing, false)
    elseif h === :call
        r = ls_resolve_ccall_cconv(st, ls_julia_expand_macroscopes_)
        r === nothing ? mapchildren(ls_julia_expand_macroscopes_, st) : r
    else
        mapchildren(ls_julia_expand_macroscopes_, st)
    end
end

function ls_resolve_scope(st::SyntaxTree, parent::Union{Nothing, LegacyScope},
                          inarg::Bool)
    body, m = ls_cadr(st), ls_caddr(st)
    mod = head(m) === :value ? m.value : nothing
    mod isa Module || throw(LoweringError(
        st, "legacy scope expansion requires a module in `hygienic-scope`"))
    s = LegacyScope(LegacyEnv(), mod, st[3:end], parent)
    ls_resolve_expansion_vars_with_new_env(body, s, inarg, true)
end

# resolve a `(call ccall name cconv ...)` with `resolve`, keeping the calling
# convention as a bare keyword; `nothing` if `st` is not such a call
function ls_resolve_ccall_cconv(st::SyntaxTree, resolve)
    numchildren(st) >= 3 || return nothing
    f = ls_unescape_keyword(st[1])
    (ls_symbol(f) && syntax_name(f) == "ccall") || return nothing
    cconv = ls_unescape_keyword(st[3])
    (ls_symbol(cconv) && syntax_name(cconv) in (
        "cdecl", "stdcall", "fastcall", "thiscall", "llvmcall")) ||
            return nothing
    cs = SyntaxList(f, resolve(st[2]), cconv)
    for x in st[4:end]
        push!(cs, resolve(x))
    end
    @mknode(st; children=cs)
end

function ls_resolve_expansion_vars_with_new_env(x::SyntaxTree, s::LegacyScope,
                                                inarg::Bool, outermost::Bool=false)
    # let is strange in that it needs both old and new envs within the same
    # expression
    if head(x) !== :let
        env = ls_new_expansion_env_for(x, s.env, outermost)
        env === s.env || (s = ls_with_env(s, env))
    end
    ls_resolve_expansion_vars_(x, s, inarg)
end

function ls_resolve_sym(st::SyntaxTree, s::LegacyScope)
    name = syntax_name(st)
    (name in ("begin", "end", "ccall", "cglobal") || ls_underscore_symbol(name)) &&
        return st
    a = get(s.env, name, nothing)
    if a === nothing
        @mknode(st; mod=s.mod)
    elseif a isa String
        a == name ? st : @mknode(st; value=a)
    else
        ls_cdr_expr(a)
    end
end

# keep track of environment, rename locals to gensyms
# and wrap globals in (globalref module var) for macro's home module
function ls_resolve_expansion_vars_(st::SyntaxTree, s::LegacyScope, inarg::Bool)
    ls_symbol(st) && return ls_resolve_sym(st, s)
    ls_opaque(st) && return st
    resolve = x -> ls_resolve_expansion_vars_with_new_env(x, s, inarg)
    @stm st begin
        [:escape _...] -> let x = ls_cadr(st), p = s.parent
            p === nothing ? ls_julia_expand_macroscopes_(x) :
                ls_resolve_expansion_vars_with_new_env(
                    x, LegacyScope(p.env, p.mod, s.lno, p.parent), inarg)
        end
        [:global _...] -> mapchildren(x->ls_resolve_global_arg(x, s, inarg), st)
        # re-wrap Expr(:toplevel) in the current hygienic-scope(s)
        [:toplevel _...] -> mapchildren(x->ls_rewrap_toplevel(x, s), st)
        (_, when=head(st) in (:using, :import, :export, :boundscheck, :purity)) ->
            mapchildren(ls_unescape, st)
        # macrocall is invalid syntax anyways, so just act like it's quoted
        (_, when=head(st) in (:ssavalue, :macrocall, :symboliclabel,
                              :symbolicgoto)) -> st
        # recursively expand the body of a symbolic block
        [:symbolicblock _...] -> let lab = ls_cadr(st), body = ls_caddr(st)
            @ast _ st [:symbolicblock lab ls_resolve_expansion_vars_(body, s, inarg)]
        end
        [:struct _...] -> let mut = ls_cadr(st)
            spec2 = ls_resolve_expansion_vars_(ls_caddr(st), s, inarg)
            body = ls_cadddr(st)
            body2 = !ls_pair(body) ? @mknode(body; head=:value, value=Any[], mod=nothing) :
                mapchildren(x->ls_resolve_struct_field_expansion(x, s, inarg), body)
            @ast _ st [:struct mut spec2 body2]
        end
        [:parameters _...] -> mapchildren(st) do x
            # `x` by itself after ; means `x=x`
            ux = ls_unescape(x)
            x2 = !inarg && ls_symbol(ux) ? (@ast _ x [:kw ux x]) : x
            ls_resolve_expansion_vars_(x2, s, false)
        end
        [:-> _...] -> let
            sig2 = ls_resolve_in_lhs(ls_tuple_wrap_arrow_sig(ls_cadr(st)), s, inarg)
            body2 = ls_resolve_expansion_vars_with_new_env(ls_caddr(st), s, inarg)
            @ast _ st [:-> sig2 body2]
        end
        (_, when=head(st) in (:(=), :function)) ->
            ls_map1(x->ls_resolve_in_lhs(x, s, inarg), resolve, st)
        [:kw name dflt _...] -> let
            # in keyword arg A=B, don't transform "A"
            kwname = x -> inarg ? ls_resolve_expansion_vars_(x, s, inarg) : ls_unescape(x)
            name2 = @stm name begin
                [:(::)] -> ls_malformed()
                [:(::) t] -> @ast _ name [:(::) ls_resolve_expansion_vars_(t, s, inarg)]
                [:(::) a t _...] ->
                    @ast _ name [:(::) kwname(a) ls_resolve_expansion_vars_(t, s, inarg)]
                _ -> kwname(name)
            end
            @ast _ st [:kw name2 ls_resolve_expansion_vars_with_new_env(dflt, s, inarg)]
        end
        [:kw _...] -> st
        [:let _...] -> let
            snew = ls_with_env(s, ls_new_expansion_env_for(st, s.env))
            body2 = ls_resolve_expansion_vars_(ls_caddr(st), snew, inarg)
            binds = ls_cadr(st)
            bs = head(binds) === :block ? children(binds) : SyntaxList(binds)
            bs2 = SyntaxTree[ls_resolve_letlike_assign(b, s, snew, inarg) for b in bs]
            @ast _ st [:let [:block(binds) bs2...] body2]
        end
        [:for _...] -> let
            snew = ls_with_env(s, ls_new_expansion_env_for(st, s.env))
            body2 = ls_resolve_expansion_vars_(ls_caddr(st), snew, inarg)
            ranges = ls_cadr(st)
            rs = SyntaxTree[ls_resolve_letlike_assign(r, s, snew, inarg)
                            for r in ls_for_ranges_list(ranges)]
            @ast _ st [:for [:block(ranges) rs...] body2]
        end
        [:generator _...] -> let
            snew = ls_with_env(s, ls_new_expansion_env_for(st, s.env))
            body2 = ls_resolve_expansion_vars_(ls_cadr(st), snew, inarg)
            flt = ls_caddr(st)
            if ls_car(flt) === :filter
                cond = ls_resolve_expansion_vars_(ls_cadr(flt), snew, inarg)
                rs = SyntaxTree[ls_resolve_letlike_assign(r, s, snew, inarg)
                                for r in flt[2:end]]
                @ast _ st [:generator body2 [:filter(flt) cond rs...]]
            else
                rs = SyntaxTree[ls_resolve_letlike_assign(r, s, snew, inarg)
                                for r in st[2:end]]
                @ast _ st [:generator body2 rs...]
            end
        end
        [:var"hygienic-scope" _...] -> ls_resolve_scope(st, s, inarg)
        [:tuple _...] -> mapchildren(st) do x
            head(x) === :(=) ||
                return ls_resolve_expansion_vars_with_new_env(x, s, inarg)
            k = ls_unescape(ls_cadr(x))
            v = ls_resolve_expansion_vars_with_new_env(ls_caddr(x), s, inarg)
            @ast _ x [:(=) k v]
        end
        [:call _...] -> let r = ls_resolve_ccall_cconv(st, resolve)
            r === nothing ? mapchildren(resolve, st) : r
        end
        # todo: trycatch
        _ -> mapchildren(resolve, st)
    end
end

function ls_resolve_global_arg(arg::SyntaxTree, s::LegacyScope, inarg::Bool)
    head(arg) === :(=) || return ls_unescape_global_lhs(arg, s, inarg)
    l = ls_unescape_global_lhs(ls_cadr(arg), s, inarg)
    r = ls_resolve_expansion_vars_with_new_env(ls_caddr(arg), s, inarg)
    @ast _ arg [:(=) l r]
end

function ls_unescape_global_lhs(st::SyntaxTree, s::LegacyScope, inarg::Bool)
    @stm st begin
        (_, when=is_leaf(st)) -> st
        [:escape _...] -> ls_unescape_global_lhs(ls_cadr(st), s, inarg)
        (_, when=head(st) in (:parameters, :tuple)) ->
            mapchildren(x->ls_unescape_global_lhs(x, s, inarg), st)
        [:(::) x t] -> @ast _ st [:(::)
            ls_unescape_global_lhs(x, s, inarg)
            ls_resolve_expansion_vars_with_new_env(t, s, inarg)]
        [:kw x t] -> @ast _ st [:kw
            ls_unescape_global_lhs(x, s, inarg)
            ls_resolve_expansion_vars_with_new_env(t, s, inarg)]
        _ -> ls_resolve_expansion_vars_with_new_env(st, s, inarg)
    end
end

function ls_rewrap_toplevel(arg::SyntaxTree, s::LegacyScope)
    # Minor optimization: A lot of toplevel exprs have just bare line numbers in them.
    # don't bother with the full rewrapping in that case (even though
    # this would be semantically legal) - lowering won't touch them anyways.
    head(arg) === :value && arg.value isa LineNumberNode && return arg
    sc = s
    while sc !== nothing
        arg = @ast _ arg [:var"hygienic-scope" arg sc.mod::value sc.lno...]
        sc = sc.parent
    end
    arg
end

# type has special behavior: identifiers inside are
# field names, not expressions.
function ls_resolve_struct_field_expansion(x::SyntaxTree, s::LegacyScope, inarg::Bool)
    ux = ls_unescape(x)
    @stm ux begin
        (_, when=is_leaf(ux)) -> ux
        [:(::) _...] -> let name = ls_unescape(ls_cadr(ux))
            t = ls_resolve_expansion_vars_(ls_reescape(ls_caddr(ux), x), s, inarg)
            @ast _ ux [:(::) name t]
        end
        (_, when=head(ux) in (:const, :atomic)) ->
            @mknode(ux; children=SyntaxList(ls_resolve_struct_field_expansion(
                ls_reescape(ls_cadr(ux), x), s, inarg)))
        _ -> ls_resolve_expansion_vars_with_new_env(x, s, inarg)
    end
end

function ls_resolve_letlike_assign(bind::SyntaxTree, s::LegacyScope,
                                   snew::LegacyScope, inarg::Bool)
    # Just expand everything else that's not an assignment. N.B.: This
    # includes assignments inside escapes, which probably need special
    # handling (TODO).
    head(bind) === :(=) || return ls_resolve_expansion_vars_(bind, snew, inarg)
    # expand binds in newenv, and initial values in old env
    lhs = ls_resolve_in_lhs(ls_cadr(bind), snew, inarg)
    rhs = ls_resolve_expansion_vars_(ls_caddr(bind), s, inarg)
    @ast _ bind [:(=) lhs rhs]
end

function ls_for_ranges_list(ranges::SyntaxTree)
    h = ls_car(ranges)
    if h === :escape
        SyntaxTree[(@ast _ ranges [:escape r])
                   for r in ls_for_ranges_list(ls_cadr(ranges))]
    elseif h === :block
        ls_cdr(ranges)
    else
        SyntaxList(ranges)
    end
end

# `ls_resolve_expansion_vars_with_new_env`, but turn on `inarg` if we get inside
# a formal argument list. `st` in general might be e.g. `(f{T}(x)::T) where T`,
# and we want `inarg` to be true for the `(x)` part.
function ls_resolve_in_lhs(st::SyntaxTree, s::LegacyScope, inarg::Bool)
    recur = x -> ls_resolve_in_lhs(x, s, inarg)
    other = x -> ls_resolve_expansion_vars_with_new_env(x, s, inarg)
    arg = x -> ls_resolve_expansion_vars_with_new_env(x, s, true)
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

# given the LHS of e.g. `x::Int -> y`, wrap the signature in `tuple` to normalize
ls_tuple_wrap_arrow_sig(st::SyntaxTree) = @stm st begin
    [:where _...] -> ls_map1(ls_tuple_wrap_arrow_sig, identity, st)
    [:tuple _...] -> st
    [:escape _...] -> @ast _ st [:escape ls_tuple_wrap_arrow_sig(ls_cadr(st))]
    _ -> @ast _ st [:tuple st]
end

end
