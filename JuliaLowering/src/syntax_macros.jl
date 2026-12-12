# Experimental "new macros" mostly for testing.  These should soon be
# deleted and replaced with normal-looking macros lowered by JL.
#
# TODO: @inbounds, @simd, @ccall, @assume_effects
#
# Note that `@ast __context__ __context__.macrocall [:foo ...]` is unhygienic,
# since `@ast` is meant for internal lowering use (it requires an explicit
# provenance argument, and then copies any syntax context from the provenance to
# any created syntax).  A real user-facing macro to replace it should use the
# provenance of the literal :foo expression in the file instead, and should
# not copy context (this is not hard to implement, but the provenance requires
# it and callers to be JL-lowered, which this file currently isn't.)

# These methods extend macros of `Base`, so only the copy of JuliaLowering in
# `Base` defines them; a package copy would overwrite them.

"""
Build a `Syntax` object with the provenance and hygiene information of the call
itself.  Like `Expr(head, args...)`, quoting code is often an easier method of
doing this, but `@syntax` is not limited to surface syntax.

Every node in a `Syntax` tree must have the same type, unlike Expr.  For
convenience, two kinds of non-syntax in `args` are converted automatically:
- quoted identifiers (e.g. `:x`)
- values (e.g. `1`, `true`)
All other arguments are expected to evaluate to `Syntax`.

"""
function var"@syntax"(__context__::MacroContext, head, args...)
    mc = __context__.macrocall
    args_out = map(args) do a
        @stm a begin
            [:inert [:identifier]] -> @mknode(a; head=:syntaxinert)
            [:value] -> @ast _ a [:call Syntax::value
                [:inert "value"::identifier] nothing::value a.value::value
                [:syntaxinert a] mc.context::value
            ]
            _ -> a
        end
    end
    # TODO: enforce scope layer has same base? I suppose we can wait until
    # macro expansion fixes or rejects it...
    # TODO: throw a nice error for non-syntax? (although typeerror will
    # eventually get equivalent provenance)
    @ast _ mc [:call Base._debug_check_attrs::value
               [:call Syntax::value
                head [:ref Syntax::value args_out...] nothing::value
                [:syntaxinert mc] mc.context::value]]
end

if parentmodule(JuliaLowering) === Base

function Base.var"@nospecialize"(__context__::MacroContext, exs::SyntaxTree...)
    if length(exs) == 0
        @ast __context__ __context__.macrocall [:meta
            "nospecialize"::identifier]
    elseif length(exs) == 1 && head(exs[1]) === :(=)
        eq = exs[1]
        @ast __context__ __context__.macrocall [:meta
            "nospecialize"::identifier [:kw(eq) children(eq)...]]
    else
        @ast __context__ __context__.macrocall [:meta
            "nospecialize"::identifier exs...]
    end
end

# TODO: support all forms that the original supports
# function Base.var"@atomic"(__context__::MacroContext, ex)
#     @jl_assert head(ex) == :identifier || head(ex) == :(::) (ex, "Expected identifier or declaration")
#     @ast __context__ __context__.macrocall [:atomic ex]
# end

function Base.var"@label"(__context__::MacroContext, ex::SyntaxTree)
    if head(ex) !== :identifier
        return @ast __context__ __context__.macrocall [
            :symbolicblock "loop-exit"::identifier ex]
    end
    syntax_name(ex) == "_" &&
        error("use `@label expr` for anonymous blocks; `@label _` is not allowed")
    @ast __context__ ex [:symboliclabel ex]
end

function Base.var"@label"(__context__::MacroContext, name::SyntaxTree, body::SyntaxTree)
    head(name) === :identifier ||
        throw(LoweringError(name, "expected a label name"))
    syntax_name(name) == "_" &&
        error("use `@label expr` for anonymous blocks; `@label _ expr` is not allowed")
    k = head(body)
    if k === :for || k === :while
        cont = @ast __context__ name string(syntax_name(name), "#cont")::identifier
        body = @ast __context__ body [k body[1] [:symbolicblock cont body[2]]]
    end
    @ast __context__ __context__.macrocall [:symbolicblock name body]
end

function Base.var"@goto"(__context__::MacroContext, ex::SyntaxTree)
    @jl_assert head(ex) == :identifier ex
    @ast __context__ ex [:symbolicgoto ex]
end

function Base.var"@locals"(__context__::MacroContext)
    @ast __context__ __context__.macrocall [:locals]
end

@static if isdefined(Base, Symbol("@__FUNCTION__"))
function Base.var"@__FUNCTION__"(__context__::MacroContext)
    @ast __context__ __context__.macrocall [:thisfunction]
end
end

function Base.var"@isdefined"(__context__::MacroContext, ex::SyntaxTree)
    @ast __context__ __context__.macrocall [:isdefined ex]
end

function Base.var"@generated"(__context__::MacroContext)
    @ast __context__ __context__.macrocall [:generated]
end
function Base.var"@generated"(__context__::MacroContext, ex::SyntaxTree)
    if !(head(ex) === :function ||
        head(ex) === :(=) && is_eventually_call(ex[1]))
        throw(LoweringError(ex, "expected a function argument to `@generated`"))
    end
    k = head(ex)
    # Base's `@generated` copies the body's first statement by accident thinking
    # it's a line node, but when it's a meta, there are performance
    # implications...
    body = ex[2]
    metas = head(body) === :block ?
        collect(Iterators.takewhile(c -> head(c) === :meta, children(body))) : ()
    @ast __context__ __context__.macrocall [k
        ex[1]
        [:block
            metas...
            [:if [:generated]
                ex[2]
                [:block
                    [:meta "generated_only"::identifier]
                    [:return nothing::value]
                ]
            ]
        ]
    ]
end

function Base.var"@cfunction"(__context__::MacroContext, callable::SyntaxTree,
                              return_type::SyntaxTree, arg_types::SyntaxTree)
    if head(arg_types) != :tuple
        throw(LoweringError(arg_types, "@cfunction argument types must be a literal tuple"))
    end
    arg_types_svec = @ast __context__ arg_types [:call
        [:core "svec"::identifier]
        children(arg_types)...
    ]
    if head(callable) == :$
        fptr = callable[1]
        typ = Base.CFunction
    else
        # Kinda weird semantics here - without `$`, the callable is a top level
        # expression evaluated within the module where the `@cfunction` is
        # expanded into.
        fptr = @ast __context__ callable [:inert
            callable
        ]
        typ = Ptr{Cvoid}
    end
    @ast __context__ __context__.macrocall [:cfunction
        typ::value
        fptr
        return_type
        arg_types_svec
        [:inert "ccall"::identifier]
    ]
end

function ccall_macro_parse(ctx::MacroContext, exs::Tuple{Vararg{SyntaxTree}})
    gc_safe = false
    cancel = nothing
    opts = exs[1:end-1]
    ex = exs[end]
    for opt in opts
        @stm opt begin
            [:(=) [:identifier] val] -> if syntax_name(opt[1]) == "gc_safe"
                if head(val) !== :value || !(val.value isa Bool)
                    throw(LoweringError(val, "gc_safe must be true or false"))
                else
                    gc_safe = val.value
                end
            elseif syntax_name(opt[1]) == "cancel_handler"
                @stm val begin
                    [:tuple x y] -> cancel = (x, y)
                    _ -> throw(LoweringError(val, "bad cancel handler"))
                end
            else
                throw(LoweringError(opt[1], "unknown option name for ccall"))
            end
            _ -> throw(LoweringError(opt, "bad option to ccall"))
        end
    end
    if length(opts) >= 2
        throw(LoweringError(opts[2], "too many options provided to @ccall"))
    end

    (func, argts, rettype) = @stm ex begin
        [:(::) [:call f as...] r] -> let f_expanded = @stm f begin
            [:. lib sym] -> @ast ctx f [:tuple sym lib]
            [:inert [:identifier]] -> @ast ctx f [:tuple f]
            [:identifier] -> @ast ctx f [:tuple [:inert f]]
            [:$ x] -> let kx = head(x)
                if kx === :tuple || kx === :string ||
                        (kx === :value && (x.value isa Tuple || x.value isa String)) ||
                        kx == :inert && !(head(x[1]) == :value && x[1].value isa Ptr)
                    throw(LoweringError(
                        f, "interpolated value should be a variable or expression, not a literal name or tuple"))
                end
                x
            end
            _ -> throw(LoweringError(
                f, "@ccall function name must be a symbol, a `.` node (e.g. `libc.printf`) or an interpolated function pointer (with `\$`)"))
        end
            (f_expanded, as, r)
        end
        [:call _...] -> throw(LoweringError(
            ex, "expected a return type annotation `::SomeType`"))
        _ -> throw(LoweringError(
            ex, "expected call expression with return type"))
    end

    # detect varargs
    varargs = nothing
    argstart = 1
    if length(argts) > 0 && head(argts[1]) == :parameters
        varargs = children(argts[1])
        argstart = 2
    end

    # collect args and types
    args = SyntaxList()
    types = SyntaxList()
    function pusharg!(at::SyntaxTree)
        @stm at begin
            [:(::) a t] -> (push!(args, a); push!(types, t))
            _ -> throw(LoweringError(
                at, "argument needs a type annotation"))
        end
    end

    for e in argts[argstart:end]
        pusharg!(e)
    end

    if !isnothing(varargs)
        num_required_args = length(args)
        if num_required_args == 0
            throw(LoweringError(
                argts[1],
                "C ABI prohibits varargs without one required argument"))
        end
        for e in varargs
            pusharg!(e)
        end
    else
        num_required_args = 0 # Non-vararg call
    end

    return func, rettype, types, args, gc_safe, cancel, num_required_args
end

function ccall_macro_lower(ctx::MacroContext, ex::SyntaxTree,
                           convention::Union{Symbol, Tuple{Symbol, UInt16}},
                           func::SyntaxTree, rettype::SyntaxTree,
                           types::Vector{SyntaxTree}, args::Vector{SyntaxTree}, gc_safe::Bool,
                           cancel::Union{Nothing, Tuple{SyntaxTree, SyntaxTree}},
                           num_required_args::Int)
    # TODO deal with cancel
    if convention isa Tuple
        cconv_tuple = (convention..., gc_safe)
    else
        cconv_tuple = (convention, UInt16(0), gc_safe)
    end
    return @ast ctx ex [:call
        "ccall"::identifier
        func
        [:cconv cconv_tuple::value num_required_args::value]
        rettype
        [:tuple types...]
        args...
    ]
end

function Base.var"@ccall"(ctx::MacroContext)
    throw(ArgumentError("@ccall needs a function signature with a return type"))
end

function Base.var"@ccall"(ctx::MacroContext, exs::SyntaxTree...)
    ccall_macro_lower(ctx, exs[end], :ccall, ccall_macro_parse(ctx, exs)...)
end

function Base.GC.var"@preserve"(__context__::MacroContext, exs::SyntaxTree...)
    idents = exs[1:end-1]
    for e in idents
        if head(e) != :identifier
            throw(LoweringError(e, "preserved variable must be a symbol"))
        end
    end
    @ast __context__ __context__.macrocall [:gc_preserve exs[end] exs[1:end-1]...]
end

function Base.Experimental.var"@opaque"(__context__::MacroContext, ex::SyntaxTree)
    @ast __context__ __context__.macrocall [:opaque_closure
        nothing::value
        nothing::value
        nothing::value
        true::value
        ex
    ]
end

Base.@constprop :none function _eval_fill_context(st, sc)
    fill_context(st, sc)::Syntax
end

# @eval should mostly ignore hygiene against our system's best wishes.  Still
# attempt to preserve provenance.
function _at_eval_code(mc::MacroContext, mod_st::SyntaxTree, ex::SyntaxTree)
    sc = mc.macrocall.context
    val = remove_scope(@ast mc mc.macrocall ("eval_result"::identifier))
    q = _legacy_quote_to_syntax((@ast mc mc.macrocall [:quote ex]), 0, true)
    new_sc = SyntaxContext(base_layer(sc).mod, sc.edition)
    @ast mc mc.macrocall [:block
        [:local
            [:(=)
                val
                [:call at_eval_hook::value
                    mod_st
                    [:call _eval_fill_context::value
                        trim_provenance(q, true) new_sc::value]
                ]
            ]
        ]
        [:var"latestworld-if-toplevel"]
        val
    ]
end
function Base.var"@eval"(__context__::MacroContext, ex::SyntaxTree)
    sc = __context__.macrocall.context
    mod = @ast __context__ __context__.macrocall base_layer(sc).mod::value
    _at_eval_code(__context__, mod, ex)
end

function Base.var"@eval"(__context__::MacroContext, mod::SyntaxTree, ex::SyntaxTree)
    head(mod) === :parameters && throw(LoweringError(
        mod, "`@eval` does not accept keyword arguments"))
    _at_eval_code(__context__, mod, ex)
end

function annotate_meta_fbody(st::Syntax, meta::Symbol)
    @stm st begin
        [:block args...] ->
            @ast _ st [:block [:meta String(meta)::identifier] args...]
        _ -> @ast _ st [:block [:meta String(meta)::identifier] st]
    end
end
function annotate_meta(st::Syntax, meta::Symbol)
    st = macroexpand(st)
    @stm st begin
        [:function call body] ->
            @ast _ st [:function call annotate_meta_fbody(body, meta)]
        ([:(=) call body], when=is_eventually_call(call)) ->
            @ast _ st [:(=) call annotate_meta_fbody(body, meta)]
        [:-> call body] ->
            @ast _ st [:-> call annotate_meta_fbody(body, meta)]
        st -> let val = remove_scope(@mknode(
            st; head=:identifier, value="val", children=nothing))
            @ast _ st [:block [meta true::value]
                [:local [:(=) val st]]
                [meta false::value]
                val]
        end
    end
end

function Base.var"@noinline"(::MacroContext, st::SyntaxTree)
    annotate_meta(st, :noinline)
end
function Base.var"@inline"(::MacroContext, st::SyntaxTree)
    annotate_meta(st, :inline)
end

end # parentmodule(JuliaLowering) === Base

#--------------------------------------------------------------------------------
# The following `@islocal` and `@inert` are macros for special syntax known to
# lowering which don't exist in Base but arguably should.
#
# For now we have our own versions
function var"@islocal"(__context__::MacroContext, ex::SyntaxTree)
    @jl_assert head(ex) == :identifier ex
    @ast __context__ __context__.macrocall [:islocal ex]
end

"""
A non-interpolating quoted expression.

For example,

```julia
@inert quote
    \$x
end
```

does not take `x` from the surrounding scope - instead it leaves the
interpolation `\$x` intact as part of the expression tree.

TODO: What is the correct way for `@inert` to work? ie which of the following
should work?

```julia
@inert quote
   body
end

@inert begin
   body
end

@inert x

@inert \$x
```

The especially tricky cases involve nested interpolation ...
```julia
quote
    @inert \$x
end

@inert quote
    quote
        \$x
    end
end

@inert quote
    quote
        \$\$x
    end
end
```

etc. Needs careful thought - we should probably just copy what lisp does with
quote+quasiquote 😅
"""
function var"@inert"(__context__::MacroContext, ex::SyntaxTree)
    @jl_assert head(ex) == :quote ex
    @ast __context__ __context__.macrocall [:inert ex]
end

# `quote`/`inert` for syntaxtree
function var"@syntaxinert"(__context__::MacroContext, st::SyntaxTree)
    @ast __context__ __context__.macrocall [:syntaxinert st]
end
function var"@syntaxquote"(__context__::MacroContext, st::SyntaxTree)
    @ast __context__ __context__.macrocall [:syntaxquote st]
end
# not particularly good or useful, as @syntaxquote must expand first
function var"@syntaxunquote"(__context__::MacroContext, st::SyntaxTree)
    @ast __context__ __context__.macrocall [:syntaxunquote st]
end

# If the edition allows, convert quote/$ to syntaxquote/syntaxunquote.
# This is just a convenient way to create SyntaxTree with full provenance
# without dedicated surface syntax, mainly for testing metaprogramming in JL.
# It is insufficient in many ways, e.g. not all forms can be expressed (need
# surface syntax)
function var"@legacy_quote_to_syntax"(__context__::MacroContext, st::SyntaxTree)
    @jl_assert head(st) === :quote || head(st) === :inert st
    if is_flisp_compat(__context__.macrocall)
        st
    elseif head(st) === :inert
        @mknode(st; head=:syntaxinert) # parser simplifies quote to inert
    else
        _legacy_quote_to_syntax(st, 0, false)
    end
end
function _legacy_quote_to_syntax(st::SyntaxTree, depth::Int, force::Bool)
    k = head(st)
    if k === :quote && depth == 0 && (force || !is_flisp_compat(st))
        @jl_assert numchildren(st) == 1 st
        @mknode(st; head=:syntaxquote, children=
            mapsyntax(c->_legacy_quote_to_syntax(c, depth+1, force), children(st)))
    elseif k === :$ && depth == 1 && (force || !is_flisp_compat(st))
        @jl_assert numchildren(st) == 1 (st, "bad multi-syntaxunquote")
        @mknode(st; head=:syntaxunquote)
    else
        depth2 = k === :quote ? depth + 1 : k === :$ ? depth - 1 : depth
        cs = SyntaxList()
        for c in children(st)
            # Convert multi-unquote to single unquote
            if depth2 == 1 && head(c) === :$ && numchildren(c) > 1
                for c2 in children(c)
                    push!(cs, @ast _ c [:$ c2])
                end
            else
                push!(cs, c)
            end
        end
        cs_out = mapsyntax(c->_legacy_quote_to_syntax(c, depth2, force), cs)
        cs_out == children(st) ? st : @mknode(st; children=cs_out)
    end
end
macro legacy_quote_to_syntax(x)
    esc(x)
end

"""
Retrieve the edition of the macrocall
"""
function var"@edition"(__context__::MacroContext)
    @ast __context__ __context__.macrocall __context__.macrocall.context.edition::value
end
macro edition()
    JL_OLD_EDITION
end

"""
Set the edition for some syntax.  This can be used to define macros with older
signatures in newer editions.
"""
function var"@edition"(__context__::MacroContext, ver_st::SyntaxTree, st::SyntaxTree)
    head(st) === :macro || throw(LoweringError(
        st, "`@edition edition macro` only supports macro definitions"))
    ver = JuliaLowering.eval(syntax_module(ver_st), ver_st)
    en = ver isa Tuple{Int, Int} ? ver :
        ver isa VersionNumber ? (Int(ver.major), Int(ver.minor)) : throw(LoweringError(
            ver_st, "expected version `v\"...\"`"))
    _ensure_edition(st, en)
end
macro edition(_, x)
    throw(ArgumentError("@edition requires JuliaLowering"))
end

function _ensure_edition(st::SyntaxTree, en::Tuple{Int, Int},
                         scmap::Dict{SyntaxContext, SyntaxContext}=Dict{SyntaxContext, SyntaxContext}())
    sc = st.context
    sc2 = get(scmap, sc, nothing)
    if isnothing(sc2)
        sc2 = scmap[sc] = sc.edition == en ? sc :
            SyntaxContext(sc.layer, sc.unexpanded, en, sc.internal)
    end
    if is_leaf(st) || numchildren(st) == 0
        sc2 == sc ? st : @mknode(st; context=sc2)
    else
        out = mapchildren(c->_ensure_edition(c, en, scmap), st)
        sc2 == sc ? out : @mknode(out; context=sc2)
    end
end
