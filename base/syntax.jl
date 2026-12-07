# Data structures used by macro-expansion and lowering

mutable struct ScopeLayer
    const mod::Module
    const escaped::Union{Nothing, ScopeLayer}
end

"""
Each node has a SyntaxContext describing its macro expansion and edition.
`SyntaxContext` is shared between all nodes of a single macro expansion, and is
one-to-one with ScopeLayer, with a few exceptions (contexts sharing same layer):
- `escape` and adopt_scope
- Desugaring creates internal contexts in its better version of `gensym`

We may want to move layer out of this struct for easier adopt_scope and
rebase_layer operations, but assuming mostly hygienic macros and few
scope-changing functions, this is most compact.
"""
mutable struct SyntaxContext
    const layer::Union{Nothing, ScopeLayer}
    # For provenance; is not affected by escaping
    const unexpanded::Any # Union{Syntax, Nothing}
    const edition::Tuple{Int, Int}
    const internal::Bool
end

# Similar to JuliaSyntax.SourceFile
mutable struct SourceCode
    const text::SubString{String}
    const byte_offset::Int
    const filename::Symbol
    const first_line::Int
    const line_starts::Vector{Int}
end

# Reference to bytes within a source file
struct SourceRef
    code::SourceCode
    first_byte::UInt32
    last_byte::UInt32
end

mutable struct Syntax
    const head::Symbol
    # Should be considered immutable
    const children::Union{Nothing, Vector{Syntax}}
    const value::Any
    const source::Union{Syntax,SourceRef,LineNumberNode}
    const context::SyntaxContext
    const jl_source::Union{Nothing, LineNumberNode}
    meta::Union{Nothing, Base.ImmutableDict{Symbol,Any}}
    # TODO: this is rarely used, and should just be part of context
    const mod::Union{Nothing, Module}
    # TODO: this is almost never populated and semantically irrelevant after
    # parsing
    const syntax_flags::UInt16
    function Syntax(head, children, @nospecialize(value), source, context, jl_source, meta, mod, syntax_flags)
        new(head, children, value, source, context, jl_source, meta, mod, syntax_flags)
    end
end
const SourceAttrType = Union{Syntax,SourceRef,LineNumberNode}

# Passed to the user as an implicit new-macro argument, like __module__ in old
# macros
struct MacroContext
    macrocall::Syntax
end

# A default context corresponding to no expansion
function SyntaxContext(mod::Module, edition::Tuple{Int, Int})
    SyntaxContext(ScopeLayer(mod, nothing), nothing, edition, false)
end

function Syntax(head::Symbol, children, @nospecialize(value), source, context)
    Syntax(head, children, value, source, context,
               nothing, nothing, nothing, UInt16(0))
end

head(ex::Syntax) = ex.head

is_leaf(ex::Syntax) = ex.children === nothing

function numchildren(ex::Syntax)
    cs = ex.children
    isnothing(cs) ? 0 : length(cs)
end

# TODO: Better to make this an error, since it can cause nodes that were
# intended to be leaves `Syntax(head, children(old), ...)` to be non-leaves
const NO_CHILDREN = Syntax[]

function children(ex::Syntax)
    cs = ex.children
    cs === nothing ? NO_CHILDREN : cs
end

function Base.getindex(ex::Syntax, i::Integer)
    ex.children[i]
end

function Base.getindex(ex::Syntax, r::UnitRange)
    @view ex.children[r]
end

Base.firstindex(::Syntax) = 1
Base.lastindex(ex::Syntax) = numchildren(ex)

#-------------------------------------------------------------------------------
# AST creation utilities

# fallback printing.  `invokelatest` so new `show` methods don't invalidate callers
function node_string(ex::Syntax, depth=2)
    out = "(head="*string(head(ex))
    for n in sort!(collect(fieldnames(typeof(ex))))
        val = getproperty(ex, n)
        if !isnothing(val) && n !== :head
            val_str = if val isa Syntax && depth > 1
                node_string(val, depth-1)
            elseif isbits(val) || val isa
                Union{AbstractString, Symbol, Module, LineNumberNode}
                invokelatest(repr, val)::String
            else
                invokelatest(repr, typeof(val))::String
            end
            out *= ", "*string(n)*"="*val_str
        end
    end
    if is_leaf(ex)
        out *= ", leaf"
    elseif depth > 1
        out *= ", children=["
        for c in children(ex)
            out *= "\n"*node_string(c, depth-1)
        end
        out *= "]"
    end
    out *= ")"
    return out
end

# Tree invariants assumed everywhere, including `show`, so fallback printing
# should be used on failure.  (These checks really belong in the type system.)
# Failure should only be possible working on internals.
function assert_syntax(st::Syntax, recursive=true)
    vr = recursive ? _assert_syntax(st, Syntax[]) :
        _assert_syntax_node(st)
    if vr !== nothing
        err_st, err = vr
        msg = string("assert_syntax failed: ", node_string(st),
                     "\n  failing node: ", node_string(err_st),
                     "\n  reason: ", err)
        error(msg)
    end
    nothing
end

function _assert_syntax_node(st::Syntax)
    h = head(st)
    if is_leaf(st)
        if h === :globalref && st.mod === nothing
            return (st, "leaf globalref requires module in .mod")
        end
        (needs_val, valtype) =
            h === :identifier ? (true, String) :
            h === :value ? (true, Any) :
            h === :core ? (true, String) :
            h === :top ? (true, String) :
            h === :symbol ? (true, String) :
            h === :globalref ? (true, String) :
            h === :placeholder ? (false, Any) :
            h === :bindingid ? (true, Int) :
            h === :label ? (true, Int) :
            h === :symboliclabel ? (true, String) :
            h === :symbolicgoto ? (true, String) :
            h === :slot ? (true, Int) :
            h === :static_parameter ? (true, Int) :
            h === :ssavalue ? (true, Int) :
            h === :nothing ? (false, Any) :
            h === :tombstone ? (false, Any) :
            h === :error ? (false, Any) :
            h === :sourcelocation ? (false, Any) :
            h === :latestworld ? (false, Any) :
            h === :latestworld_if_toplevel ? (false, Any) :
            h === :strmacroname ? (true, String) :
            h === :cmdmacroname ? (true, String) :
            h === :lambdabindings ? (true, Any) : # JL.LambdaBindings
            h === :slots ? (true, Vector) : # Vector{JL.Slot}
            # too lenient, but the green tree includes unspecified leaf nodes.
            # we hit this when JuliaSyntax.is_trivia(node) with some operators.
            st.source isa SourceRef ? (false, Any) :
                (return (st, "unrecognized leaf $(h)"))
        if needs_val && !(st.value isa valtype)
            return (st, LazyString("needs value ::", valtype))
        end
    else
        # Note some kinds can show up as non-leaves too (mostly from Expr)
        if h in (:identifier, :value, :placeholder, :bindingid, :label, :symbol,
                 :nothing, :tombstone, :sourcelocation,
                 :lambdabindings, :slots)
            return (st, "Found leaf-only kind with children")
        end
    end
    nothing
end

# Cyclic references are still possible with children (as they are stored in a
# mutable vector), but other cycles (e.g. source) should be impossible by
# construction
function _assert_syntax(st::Syntax, parents::Vector{Syntax})
    if st in parents
        err = "cycle detected: ["
        for p in parents
            err *= "\n" * node_string(p)
        end
        return (st, err*"]")
    end
    vr = _assert_syntax_node(st)
    isnothing(vr) || return vr

    push!(parents, st)
    is_leaf(st) || for c in children(st)
        vr = _assert_syntax(c, parents)
        isnothing(vr) || return vr
    end
    pop!(parents)
    nothing
end

const _DEFAULT_NODE = Syntax(
    :none, nothing, nothing, LineNumberNode(0), SyntaxContext(Core, (0, 0)))

const DEBUG_LOWERING = true

"""
    @mknode(old; attr=val...)

Create a node `new` that is an immutable update of `old`, but setting `old` as
its provenance, and setting jl_source to macrocall's location.  `attrs` may
override `old`'s fields (so if `old` is not provided, some attrs are required.)

This is the main operation used by syntax transformations in lowering.
"""
macro mknode(attrs, old)
    Base.remove_linenums!(old)
    Base.remove_linenums!(attrs)
    old_gs = gensym()
    if !(isnothing(attrs) || attrs isa Expr && Meta.isexpr(attrs, :parameters))
        throw(ArgumentError("usage: @mknode(old; attr=val...)"))
    end
    out_args = Vector(undef, fieldcount(Syntax))
    for (i, n) in enumerate(fieldnames(Syntax))
        out_args[i] = (DEBUG_LOWERING && n === :jl_source) ? __source__ :
            n === :source ? old_gs :
            Expr(:(.), old_gs, QuoteNode(n))
    end
    seen_attrs = Set{Symbol}()
    attrs isa Expr && for a in attrs.args
        (aname, aval) = if Meta.isexpr(a, :(kw), 2) && a.args[1] isa Symbol
            (a.args[1]::Symbol, a.args[2])
        elseif a isa Symbol
            (a, a)
        else
            throw(ArgumentError("usage: @mknode(old; attr=val...)"))
        end
        aname in seen_attrs && throw(ArgumentError("duplicate attr provided $__source__"))
        push!(seen_attrs, aname)
        out_args[Base.fieldindex(Syntax, aname)] = aval
    end
    old === _DEFAULT_NODE && !((:head, :source, :context) ⊆ seen_attrs) &&
        throw(ArgumentError("brand-new node from @mknode requires more attrs $__source__"))

    out = Expr(:let,
               Expr(:block, Expr(:(=), old_gs, old)),
               Expr(:block, Expr(:call, Syntax, out_args...)))
    DEBUG_LOWERING && (out.args[end] = Expr(:call, _debug_check_attrs, out.args[end]))
    esc(out)
end
macro mknode(x)
    (old, attrs) = Meta.isexpr(x, :parameters) ? (_DEFAULT_NODE, x) : (x, nothing)
    esc(Expr(:macrocall, var"@mknode", __source__, attrs, old))
end

function _debug_check_attrs(x)
    assert_syntax(x, false)
    x
end

Base.setproperty!(ex::Syntax, name::Symbol, @nospecialize(val)) =
    error("Syntax: this can't be mutated")

# This function should be allocation-free if no children were changed
function mapchildren(f::Function, ex::Syntax)
    if is_leaf(ex)
        return ex
    end
    orig_children = children(ex)
    cs = nothing
    for (i,e) in enumerate(orig_children)
        newchild = f(e)::Syntax
        if isnothing(cs)
            if newchild == e
                continue
            else
                cs = Vector{Syntax}(undef, length(orig_children))
                copyto!(cs, orig_children[1:i-1])
            end
        end
        cs[i] = newchild
    end
    if isnothing(cs)
        return ex
    end
    cs::Vector{Syntax}
    ex2 = @mknode(ex; children=cs)
    return ex2
end

#-------------------------------------------------------------------------------
# Context and layers

is_base_layer(sc::SyntaxContext) = (sc.layer::ScopeLayer).escaped === nothing

# The scope corresponding to no macro expansion.  Use with caution: macros may
# expand to top-level forms, so "base layer" !== "this top-level thunk's
# pre-expansion context" (usually ctx.syntax_context).  Throws with no layer.
function base_layer(sc::SyntaxContext)
    l = sc.layer::ScopeLayer
    while l.escaped !== nothing
        l = l.escaped
    end
    return l
end

function escape_layer(sc::SyntaxContext, recursive::Bool)
    l2 = recursive ? base_layer(sc) : (sc.layer::ScopeLayer).escaped
    SyntaxContext(l2, sc.unexpanded, sc.edition, sc.internal)
end

syntax_module(sc::SyntaxContext) = (sc.layer::ScopeLayer).mod
function syntax_module(st::Syntax)
    st_mod = st.mod
    st_mod === nothing || return st_mod::Module
    syntax_module(st.context)
end
syntax_name(s::Syntax) = s.value::String

edition(st::Syntax) = st.context.edition
edition(@nospecialize(st)) = FLISP_EDITION

_with_context(st, sc) =
    @mknode(st; context=sc, source=st.source, jl_source=st.jl_source)

# Unconditional; tramples existing scope, and includes quoted forms.  Only
# changes layer where it needs changing.
function adopt_scope(sc_in::SyntaxContext, st::Syntax, unexpanded_in, scmap)
    st_sc = st.context
    sc2 = get(scmap, st_sc, nothing)
    if isnothing(sc2)
        sc2 = scmap[st_sc] = st_sc.layer === sc_in.layer ? st_sc :
            SyntaxContext(
                sc_in.layer,
                # If the layer is foreign, update macro provenance
                (st_sc.layer === nothing || base_layer(st_sc) !== base_layer(sc_in) ?
                    unexpanded_in : st_sc.unexpanded),
                st_sc.edition, st_sc.internal)
    end
    if is_leaf(st) || numchildren(st) == 0
        sc2 === st_sc ? st : _with_context(st, sc2)
    else
        mapchildren(c->adopt_scope(sc_in, c, unexpanded_in, scmap),
                    sc2 === st_sc ? st : _with_context(st, sc2))
    end
end
adopt_scope(reference::Syntax, st::Syntax) =
    adopt_scope(reference.context, st, st.context.unexpanded,
                Dict{SyntaxContext, SyntaxContext}())
# MacroContext methods are for use in new-macro bodies.  These extend the
# provenance tree as JuliaLowering expects.
adopt_scope(ctx::MacroContext, st::Syntax) =
    adopt_scope(ctx.macrocall.context, st, ctx.macrocall,
                Dict{SyntaxContext, SyntaxContext}())
adopt_scope(ctx::MacroContext, reference::Syntax, st::Syntax) =
    adopt_scope(reference.context, st, ctx.macrocall,
                Dict{SyntaxContext, SyntaxContext}())

function fill_context(st::Syntax, sc::SyntaxContext)
    mapchildren(c->fill_context(c, sc),
                sc === st.context ? st : _with_context(st, sc))
end

function remove_scope(st::Syntax, scmap)
    st_sc = st.context
    sc2 = get(scmap, st.context, nothing)
    if isnothing(sc2)
        sc2 = scmap[st_sc] = st_sc.layer === nothing ? st_sc :
            SyntaxContext(nothing, st_sc.unexpanded, st_sc.edition, st_sc.internal)
    end
    if is_leaf(st) || numchildren(st) == 0
        sc2 === st_sc ? st : _with_context(st, sc2)
    else
        mapchildren(c->remove_scope(c, scmap),
                    sc2 === st_sc ? st : _with_context(st, sc2))
    end
end
remove_scope(st::Syntax) =
    remove_scope(st, Dict{SyntaxContext, SyntaxContext}())

# premature optimization: If a large piece of parsed code contains macrocalls
# that embed syntax into IR, size (of the source text, but mostly the green
# tree) becomes an issue.  Ideally we would store the big stuff in a known place
# once and refer to it from all lowered code, but for now haphazardly delete
# information.  Keep sourceref, and sourceref of unexpanded if !trim_unexpanded
function _trim_provenance(st::Syntax, trim_unexpanded, scmap)
    st_sc = st.context
    sc2 = get(scmap, st_sc, nothing)
    if isnothing(sc2)
        ux = st_sc.unexpanded === nothing || trim_unexpanded ?
            nothing : _trim_provenance(st_sc.unexpanded, false, scmap)
        sc2 = scmap[st_sc] = st_sc.unexpanded === ux ? st_sc :
            SyntaxContext(st_sc.layer, ux, st_sc.edition, st_sc.internal)
    end
    if is_leaf(st) || numchildren(st) == 0
        source = sourceref(st)
        sc2 === st_sc && !(st.source isa Syntax) ? st :
            @mknode(st; context=sc2, source, jl_source=st.jl_source)
    else
        @mknode(st; context=sc2, source=sourceref(st), jl_source=st.jl_source,
                children=Syntax[_trim_provenance(
                    c, trim_unexpanded, scmap) for c in children(st)])
    end
end
trim_provenance(st::Syntax, trim_unexpanded) =
    _trim_provenance(st, trim_unexpanded, Dict{SyntaxContext, SyntaxContext}())

function Base.show(io::IO, ::MIME"text/plain", sl::ScopeLayer)
    color = isnothing(sl.escaped) ? :normal : :cyan
    printstyled(io, "SL("; color)
    print(io, string(sl.mod))
    print(io, ",")
    !isnothing(sl.escaped) && print(io, sl.escaped)
    print(io, ",")
    printstyled(io, string(objectid(sl);base=62); color)
    printstyled(io, ")"; color)
end
Base.show(io::IO, sl::ScopeLayer) = Base.show(io::IO, MIME"text/plain"(), sl)

function Base.show(io::IO, ::MIME"text/plain", sc::SyntaxContext)
    color = sc.internal ? :light_black : :normal
    printstyled(io, "["; color)
    if sc.edition != EXPERIMENTAL_EDITION
        printstyled(io, "$(sc.edition[1]).$(sc.edition[2]),"; color)
    end
    if sc.internal
        printstyled(io, "internal,"; color)
    end
    print(io, sc.layer)
    print(io, ",")
    if sc.unexpanded isa Syntax
        k = head(sc.unexpanded)
        k === :macrocall ? print(io, sc.unexpanded[1]) : print(io, k)
    end
    printstyled(io, "]"; color)
end
Base.show(io::IO, sc::SyntaxContext) = Base.show(io::IO, MIME"text/plain"(), sc)

#-------------------------------------------------------------------------------
# Provenance

"""
Provenance notes: A Syntax `st` has `.source` equal to one of:
- Syntax (of the Syntax `st` was transformed from)
- a reference to source text (either SourceRef or LineNumberNode).

Let "textref" refer to a Syntax with non-Syntax `.source`.  Every Syntax
is either a textref or has one at the end of its `.source` chain.

All invariants noted in this section are awaiting the design of the "new macro"
API.  As of writing this, the user has more freedom than they should have.
"""

"""
Returns [st.source, st.source.source, ..., textref]
"""
function provenance(st::Syntax)
    prov = Syntax[]
    s = st.source
    while s isa Syntax
        push!(prov, s)
        s = s.source
    end
    return prov
end

"`provenance(st)[1]`, or `st` if that's empty"
function prov(st::Syntax)
    source = st.source
    source isa Syntax ? source : st
end

"textref of st (possibly == st)"
function prov_end(st::Syntax)
    out = st
    while out.source isa Syntax
        out = prov(out)
    end
    return out
end

"`st`'s textref's `.source`, ignoring all expansions"
function sourceref(st::Syntax)
    src = prov_end(st)
    src.source::Union{LineNumberNode, SourceRef}
end

"The last macro expansion `st` was involved in, or nothing"
function macro_prov(st::Syntax)
    msrc = st.context.unexpanded
    isnothing(msrc) ? nothing : msrc::typeof(st)
end

"The first macro expansion `st` was involved in (chronologically), or nothing"
function macro_prov_end(st::Syntax)
    lastmp = mp = macro_prov(st)
    while !isnothing(mp)
        lastmp, mp = mp, macro_prov(mp)
    end
    return lastmp
end

"The top-level location of `st`"
function unexpanded_sourceref(st::Syntax)
    mp = macro_prov_end(st)
    isnothing(mp) ? sourceref(st) : sourceref(mp)
end

"""
A list of textrefs associated with `st`.  The number of returned trees should
equal one plus the number of macro expansions `st` "went through":

- For new macros, this is the number of macro expansions `st` was both an input
  and output of, so if `st` was created in a macro body, `flattened_provenance`
  returns a list of length 1.

- For old macros, we can't determine whether expanded syntax is from the
  macrocall args or macro body (it will have LineNumberNode .source), so all
  expanded syntax counts as having "went through" the macrocall.

The resulting list should be in the order
`[outermost_macrocall, innermost_macrocall, ..., expression_textref]`.
"""
function flattened_provenance(st::Syntax)
    _flattened_provenance(st, Syntax[])
end

# Only recurse on the first macro source in any source chain
function _flattened_provenance(st::Syntax, out)
    msrc = macro_prov(st)
    # macro source === source means `st` is from the `msrc` macro body
    !isnothing(msrc) && msrc != prov(st) &&
        _flattened_provenance(msrc, out)
    push!(out, prov_end(st))
    out
end

# TODO: We want a bigger API (probably like Compiler.source_location),
# but avoid duplication with JuliaSyntax for now
function filename(s::Syntax)
    sr = sourceref(s)
    n = sr isa LineNumberNode ? sr.file : sr.code.filename
    n === nothing ? :var"" : n
end
function source_line(src::SourceCode, b)
    src.first_line - 1 +
        searchsortedlast(src.line_starts, b - src.byte_offset)
end
first_linenode(s::Syntax) = first_linenode(sourceref(s))
first_linenode(sr::SourceRef) =
    LineNumberNode(source_line(sr.code, sr.first_byte), sr.code.filename)
first_linenode(lnn::LineNumberNode) = lnn

#-------------------------------------------------------------------------------
# Expr <-> Syntax
#
# Adding more cases to these functions is almost certainly wrong, since these
# operates on arbitrary heads and arguments throughout macro expansion, not
# well-formed syntax after expansion is done.  Most of the complexity here is
# LineNumberNode absorption logic: linenodes are always considered provenance if
# unquoted, then removed in certain forms.  If `src` is not a linenode, it is
# assumed to be a better provenance source, so linenodes in `e` are not used for
# provenance, but still removed (exception: macrocall's linenode takes priority).

function _first_linenode(e::Expr)
    if e.head === :macrocall
        loc = length(e.args) >= 2 ? e.args[2] : nothing
        return loc isa LineNumberNode ? loc : nothing
    end
    e.head in (:quote, :inert) || for a in e.args
        a isa LineNumberNode && return a
        if a isa Expr
            a_out = _first_linenode(a)
            a_out isa LineNumberNode && return a_out
        end
    end
    return nothing
end
first_linenode(e::Expr) = something(_first_linenode(e), LineNumberNode(0, :var""))

_unescape_lnn(@nospecialize(e)) =
    e isa LineNumberNode ? e :
    (e isa Expr &&
    (e.head === :escape || e.head === Symbol("hygienic-scope")) &&
    length(e.args) > 0) ? _unescape_lnn(e.args[1]) : nothing

# Linenodes usually apply to the following form, but some forms contain the
# relevant line node as an argument.
function _get_inner_lnn(e::Expr, default::LineNumberNode)
    if e.head === :struct || e.head === :macrocall
        something(_first_linenode(e), default)
    elseif (e.head === :quote || e.head === :inert) &&
            length(e.args) > 0 && e.args[1] isa Expr
        something(_first_linenode(e.args[1]), default)
    elseif e.head in (:function, :macro, :module, :(=), :->)
        length(e.args) >= 2 || return default
        b = e.args[end]
        b isa Expr || return default
        b.head === :block || return default
        length(b.args) >= 1 || return default
        b_lnn = _unescape_lnn(b.args[1])
        return b_lnn isa LineNumberNode ? b_lnn : default
    else
        default
    end
end

# List of Expr-AST forms that are always converted to some Syntax form and
# never inserted as an opaque `:value`. Note no LineNumberNode, which appears
# unwrapped in a macrocall (possibly generated functions too, TODO check)
isa_lowering_ast_node(@nospecialize(e)) =
    e isa Symbol || e isa QuoteNode || e isa Expr || e isa GlobalRef

# `expr_to_syntax` records the linenodes of a `block` or `toplevel`, which are
# provenance in `Syntax`, on it (`:linenodes`, those before each child and after
# the last), so that macro expansion (by way of `syntax_to_hygienic_expr` or
# `syntax_to_legacy_expr`) can put them back where they were in the `Expr`s that
# it was given and that macros return. (On the block rather than the children,
# which macro expansion replaces.)
_addmeta!(s::Syntax, k::Symbol, @nospecialize(v)) =
    (setfield!(s, :meta, s.meta === nothing ? Base.ImmutableDict{Symbol,Any}(k, v) :
                         Base.ImmutableDict(s.meta, k => v)); s)
_getmeta(s::Syntax, k::Symbol) = s.meta === nothing ? nothing : get(s.meta, k, nothing)

function expr_to_syntax(@nospecialize(e),
                        src::Union{LineNumberNode, SourceRef}=LineNumberNode(0, :var""),
                        context=SyntaxContext(nothing, nothing, FLISP_EDITION, false))
    if e isa Expr && src isa LineNumberNode && (src.line == 0 || src.file === :none)
        src = something(_first_linenode(e), src)
    end
    _expr_to_syntax(e, context, src, false)[1]
end
function expr_to_syntax(@nospecialize(e), src::Syntax)
    _expr_to_syntax(e, src.context, src, false)[1]
end
function _expr_to_syntax(@nospecialize(e), context::SyntaxContext,
                         src::SourceAttrType, quoted::Bool)
    s = if e isa Symbol
        @mknode(;head=:identifier, value=String(e), source=src, context)
    elseif e isa QuoteNode
        v = e.value
        src = src isa LineNumberNode && v isa Expr ?
            something(first_linenode(v), src) : src
        cid, _ = _expr_to_syntax(v, context, src, true)
        @mknode(;head=:inert, source=src, children=Syntax[cid], context)
    elseif e isa Expr
        h = e.head
        if h === :value || h === :identifier
            error("expr heads :value and :identifier are reserved")
        end
        src = old_src = src isa LineNumberNode ? _get_inner_lnn(e, src) : src
        cs = Syntax[]
        rm_linenodes = h in (:block, :toplevel)
        quoted |= h in (:quote, :inert)
        # the linenodes before each child, and after the last
        lnns = rm_linenodes ? Vector{LineNumberNode}[LineNumberNode[]] : nothing
        for arg in e.args
            if rm_linenodes && (lnn = quoted ? arg : _unescape_lnn(arg);
                                lnn isa LineNumberNode)
                src isa LineNumberNode && (src = lnn)
                push!(lnns[end], lnn)
            else
                cid, src = _expr_to_syntax(arg, context, src, quoted)
                push!(cs, cid)
                rm_linenodes && push!(lnns, LineNumberNode[])
            end
        end
        if h === :macrocall
            length(cs) >= 2 || error("macrocall Expr requires a name and location around $(_first_linenode(e))")
            @mknode(;head=h, source=something(_first_linenode(e), old_src),
                    children=deleteat!(cs, 2), context)
        else
            node = @mknode(;head=h, source=old_src, children=cs, context)
            lnns === nothing || all(isempty, lnns) ? node : _addmeta!(node, :linenodes, lnns)
        end
    elseif (e isa Core.SSAValue || e isa Core.SlotNumber) && !quoted
        error("SSAValue and SlotNumber objects should not occur in an AST")
    elseif e isa GlobalRef
        # Represent globalref as :identifier with :mod attribute
        @mknode(;head=:identifier, source=src, value=string(e.name),
                mod=e.mod, context)
    else
        # We may want additional special cases for other types where
        # `Base.isa_ast_node(e)`, but `:value` should be fine for most, since
        # most are produced in or after lowering
        if e isa LineNumberNode && src isa LineNumberNode
            # linenode outside of block or toplevel
            src = e
        end
        @mknode(;head=:value, value=e, source=src, context)
    end
    @assert isa_lowering_ast_node(e) || head(s) === :value s

    return s, src
end

# @__doc__ is brittle
function _is_meta_doc_block(s::Syntax)
    head(s) === :block && numchildren(s) == 2 && let s1 = s[1]
        head(s1) === :meta && numchildren(s1) == 1 && let s11 = s1[1]
            head(s11) === :identifier && s11.value === "doc"
        end
    end
end

function is_eventually_call(e)
    return e isa Expr && (e.head === :call ||
        e.head in (:escape, :where, :(::)) && is_eventually_call(e.args[1]))
end

# `suppress_linenodes` is true if `st`'s parent knows `st` is an exception to
# normal linenode rules.  It only applies to `st`, and not transitively to its
# children.
syntax_to_expr(s::Syntax, suppress_linenodes=false) = _syntax_to_expr(s, suppress_linenodes, nothing, nothing, false)

"""
    syntax_to_hygienic_expr(s::Syntax)

Like `syntax_to_expr`, but keeping the hygiene of the macro expansions in `s`:
where the scope layer of a part of `s` differs from that of its parent, the
`Expr` has `hygienic-scope` (for entering a macro expansion's layer) and
`escape` (for leaving it) forms, as macro expansion without legacy scope
resolution produced for `Expr`s.
"""
# n.b. relative to the base layer: the root of `s` may itself be from a macro
# expansion, whose result needs the `hygienic-scope` wrapper too
syntax_to_hygienic_expr(s::Syntax, base::ScopeLayer=base_layer(s.context::SyntaxContext)) =
    _syntax_to_expr(s, false, base, nothing, true, _hoisted_layers(s))

# The layers of the macro expansions whose parts are not in one subtree (as of
# JuliaLowering's `@inline f(x)`, which puts a variable of its own into the
# caller's code), each for the smallest subtree with all of them, so that they
# are in one `hygienic-scope`, which is one expansion (with the caller's parts of
# that subtree `escape`d), as with flisp
function _hoisted_layers(s::Syntax)
    counts = IdDict{Syntax,Dict{ScopeLayer,Int}}()
    total = _count_layers!(counts, s)
    hoisted = IdDict{Syntax,ScopeLayer}()
    _hoist_layers!(hoisted, counts, total, s, (s.context::SyntaxContext).layer)
    return hoisted
end

# (not in quoted code, which has no hygiene)
_is_quoting(s::Syntax) = head(s) === :quote || head(s) === :syntaxinert || head(s) === :inert

function _count_layers!(counts, s::Syntax)
    d = Dict{ScopeLayer,Int}()
    l = (s.context::SyntaxContext).layer
    l === nothing || (d[l] = 1)
    if !is_leaf(s) && !_is_quoting(s)
        for c in children(s), (k, v) in _count_layers!(counts, c)
            d[k] = get(d, k, 0) + v
        end
    end
    counts[s] = d
    return d
end

function _hoist_layers!(hoisted, counts, total, s::Syntax, layer)
    (is_leaf(s) || _is_quoting(s)) && return
    own = (s.context::SyntaxContext).layer
    # within such a subtree, the caller's parts that have parts of the expansion
    # are in its layer too, and those that do not are `escape`d
    if layer !== nothing && own !== nothing && own !== layer && get(counts[s], layer, 0) > 0 &&
       something(_escape_depth(layer, own), 0) > 0
        hoisted[s] = layer
    end
    for (l, n) in counts[s]
        # `s` is the smallest subtree with all of the parts of a layer within the
        # one that it is in, and not one of them
        (n >= 2 && n == total[l] && l !== own && layer !== nothing && !haskey(hoisted, s)) || continue
        d = _escape_depth(l, own === nothing ? layer : own)
        (d !== nothing && d > 0) || continue
        any(c -> get(counts[c], l, 0) == n, children(s)) && continue
        hoisted[s] = l
    end
    inner = get(hoisted, s, own)
    for c in children(s)
        _hoist_layers!(hoisted, counts, total, c, inner)
    end
end

"""
    syntax_to_legacy_expr(s::Syntax)

Like `syntax_to_expr`, but resolving the hygiene of the macro expansions in `s`
as macro expansion with legacy scope resolution did for `Expr`s: the variables
that an expansion binds are renamed apart, and its other names refer to
globals of the macro's module.
"""
syntax_to_legacy_expr(s::Syntax, base::ScopeLayer=base_layer(s.context::SyntaxContext)) =
    _resolve_macroscope(_syntax_to_expr(s, false, nothing, base, true))

# Legacy scope resolution for `syntax_to_legacy_expr`. Its input is an `Expr`
# in which the identifiers from macro expansions are marked with their scope
# layer, as `Expr(:macro_identifier, name, layer)`. The variables that some
# form binds (by assignment, as an argument, etc.) are renamed apart per layer;
# the other marked names refer to globals of the module of their layer's macro.
function _resolve_macroscope(@nospecialize(ex))
    vars = Set{Tuple{ScopeLayer,Symbol}}()
    globals = Set{Tuple{ScopeLayer,Symbol}}()
    plain = Set{Tuple{ScopeLayer,Symbol}}()
    _expansion_locals!(vars, globals, plain, ex)
    renames = Dict{Tuple{ScopeLayer,Symbol},Symbol}()
    for v in setdiff!(vars, globals)
        renames[v] = gensym(v[2])
    end
    # Some names are neither renamed nor globals of the macro's module, as with
    # flisp: those of the types that an expansion defines (and `new` in their
    # definitions), which are defined where the expansion is evaluated, and the
    # keyword arguments of the methods that it defines, which callers name
    for v in plain
        renames[v] = v[2]
    end
    return _resolve_macroscope(ex, renames)
end

_is_marked(@nospecialize(x)) = isexpr(x, :macro_identifier, 2)
_unmark(@nospecialize(x)) = _is_marked(x) ? x.args[1]::Symbol : x
# names that are not variables wherever they appear
const _MACROSCOPE_PLAIN = (:end, :begin, :ccall, :cglobal, :_, :nothing, Symbol("#self#"))

# `signature`: in a function signature, where keyword argument names are
# variables (rather than the names of keywords passed in a call)
function _resolve_macroscope(@nospecialize(ex), renames::Dict{Tuple{ScopeLayer,Symbol},Symbol},
                             signature::Bool=false)
    ex isa Expr || return ex
    rec(x) = _resolve_macroscope(x, renames, signature)
    h = ex.head
    args = ex.args
    if h === :macro_identifier
        name = args[1]::Symbol
        layer = args[2]::ScopeLayer
        name in _MACROSCOPE_PLAIN && return name
        r = get(renames, (layer, name), nothing)
        return r === nothing ? GlobalRef(layer.mod, name) : r
    elseif h === :quote
        return _resolve_quote(ex, 0, renames)
    elseif h === Symbol("hygienic-scope") || h === :escape
        return ex # from the arguments of `toplevel`, kept for their expansion
    elseif h === :module && length(args) == 3
        # the body of a module that an expansion defines refers to the globals of
        # the macro's module, as with flisp (and its name is plain)
        return Expr(:module, args[1], _unmark_all(args[2]), rec(args[3]))
    elseif h in (:inert, :syntaxinert, :meta, :line, :symboliclabel, :symbolicgoto, :module, :import,
                 :using, :export, :public, :inbounds, :boundscheck, :loopinfo,
                 :foreigncall, :cfunction)
        return _unmark_all(ex)
    elseif h === :global
        # the names of the module's globals (but not their types or values)
        return Expr(h, Any[_resolve_global_decl(a, renames) for a in args]...)
    elseif h === :call && length(args) >= 3 && _unmark(args[1]) === :ccall &&
           _unmark(args[3]) in _CALLING_CONVENTIONS
        return Expr(h, :ccall, rec(args[2]), _unmark(args[3]), Any[rec(a) for a in args[4:end]]...)
    elseif h === :macrocall && length(args) >= 2
        return Expr(h, _unmark_all(args[1]), args[2], Any[rec(a) for a in args[3:end]]...)
    elseif h === :. && length(args) == 2 && args[2] isa QuoteNode
        return Expr(h, rec(args[1]), args[2])
    elseif (h === :(=) || h === :function) && length(args) >= 1 &&
           (h === :function || _is_function_signature(args[1]))
        return Expr(h, _resolve_macroscope(args[1], renames, true),
                    Any[_resolve_macroscope(a, renames) for a in args[2:end]]...)
    elseif h === :-> && length(args) == 2
        return Expr(h, _resolve_macroscope(args[1], renames, true),
                    _resolve_macroscope(args[2], renames))
    elseif h === :kw && length(args) == 2 && !signature
        return Expr(h, _unmark(args[1]), rec(args[2]))  # the name of a keyword passed in a call
    elseif h === :tuple && !signature
        # the field names of named tuples
        return Expr(h, Any[(isexpr(a, :(=), 2) || isexpr(a, :kw, 2)) &&
                           (a.args[1] isa Symbol || _is_marked(a.args[1])) ?
                           Expr(a.head, _unmark(a.args[1]), rec(a.args[2])) : rec(a)
                           for a in args]...)
    elseif h === :struct && length(args) == 3
        return Expr(h, args[1], rec(args[2]), _resolve_struct_body(args[3], renames))
    end
    return Expr(h, Any[rec(a) for a in args]...)
end

const _CALLING_CONVENTIONS = (:cdecl, :stdcall, :fastcall, :thiscall, :llvmcall)

function _resolve_global_decl(@nospecialize(ex), renames)
    (ex isa Symbol || _is_marked(ex)) && return _unmark(ex)
    if isexpr(ex, :(::), 2)
        return Expr(:(::), _resolve_global_decl(ex.args[1], renames),
                    _resolve_macroscope(ex.args[2], renames))
    elseif isexpr(ex, :(=), 2)
        return Expr(:(=), _resolve_global_decl(ex.args[1], renames),
                    _resolve_macroscope(ex.args[2], renames))
    elseif isexpr(ex, :tuple) || isexpr(ex, :parameters)
        return Expr(ex.head, Any[_resolve_global_decl(a, renames) for a in ex.args]...)
    end
    return _resolve_macroscope(ex, renames)
end

_unmark_all(@nospecialize(ex)) = _is_marked(ex) ? ex.args[1]::Symbol :
    ex isa Expr ? Expr(ex.head, Any[_unmark_all(a) for a in ex.args]...) : ex

# in quoted code, only what is interpolated at the quote's own level is code
function _resolve_quote(@nospecialize(ex), depth::Int, renames)
    ex isa Expr || return ex
    _is_marked(ex) && return _unmark(ex)
    if ex.head === :$
        depth == 1 && return Expr(:$, Any[_resolve_macroscope(a, renames) for a in ex.args]...)
        return Expr(:$, Any[_resolve_quote(a, depth - 1, renames) for a in ex.args]...)
    end
    d = ex.head === :quote ? depth + 1 : depth
    return Expr(ex.head, Any[_resolve_quote(a, d, renames) for a in ex.args]...)
end

# field names are not variables
function _resolve_struct_body(@nospecialize(body), renames)
    isexpr(body, :block) || return _resolve_macroscope(body, renames)
    return Expr(:block, Any[_resolve_field(a, renames) for a in body.args]...)
end
function _resolve_field(@nospecialize(a), renames)
    (a isa Symbol || _is_marked(a)) && return _unmark(a)
    if isexpr(a, :(::), 2) && (a.args[1] isa Symbol || _is_marked(a.args[1]))
        return Expr(:(::), _unmark(a.args[1]), _resolve_macroscope(a.args[2], renames))
    elseif isexpr(a, :const, 1) || isexpr(a, :atomic, 1)
        return Expr(a.head, _resolve_field(a.args[1], renames))
    end
    return _resolve_macroscope(a, renames)
end

# The marked variables that the forms in `ex` bind (`vars`), or declare global
function _expansion_locals!(vars, globals, plain, @nospecialize(ex))
    ex isa Expr || return
    h = ex.head
    args = ex.args
    (h === :quote || h === :inert || h === :syntaxinert || h === :meta ||
     h === :macro_identifier || h === Symbol("hygienic-scope") || h === :escape) && return
    if h === :module
        length(args) == 3 && _module_locals!(vars, globals, plain, args[3])
        return
    end
    if h === :global
        for a in args
            _lhs_vars!(globals, a)
            _global_decl_values!(vars, globals, plain, a)
        end
        return
    elseif h === :local
        for a in args
            _lhs_vars!(vars, a)
        end
    elseif (h === :(=) || h === :function) && length(args) >= 1
        lhs = args[1]
        if _is_function_signature(lhs) || h === :function
            _signature_vars!(vars, plain, lhs)
        else
            _lhs_vars!(vars, lhs)
        end
    elseif h === :-> && length(args) == 2
        _args_vars!(vars, isexpr(args[1], :tuple) ? args[1].args : Any[args[1]])
    elseif h === :macro && length(args) >= 1 && isexpr(args[1], :call)
        _args_vars!(vars, args[1].args[2:end])
    elseif (h === :for || h === :let) && length(args) >= 1
        _binding_vars!(vars, args[1])
    elseif (h === :generator || h === :filter) && length(args) >= 2
        for a in args[2:end]
            _binding_vars!(vars, a)
        end
    elseif h === :try && length(args) >= 2
        _push_var!(vars, args[2])
    elseif h === :where
        for a in args[2:end]
            _typevar_name!(vars, a)
        end
    elseif h === :struct && length(args) == 3
        layer = _typedef_name!(vars, plain, args[2])
        layer === nothing || push!(plain, (layer, :new))
        _expansion_locals!(vars, globals, plain, args[3])
        return
    elseif (h === :abstract || h === :primitive) && length(args) >= 1
        _typedef_name!(vars, plain, args[1])
        return
    end
    for a in args
        _expansion_locals!(vars, globals, plain, a)
    end
end

# In the body of a module that an expansion defines, the assignments at its top
# level are to globals of that module: only the variables of the local scopes in
# it are renamed (and the names of types and keyword arguments are `plain`)
function _module_locals!(vars, globals, plain, @nospecialize(ex))
    ex isa Expr || return
    h = ex.head
    if h === :block || h === :toplevel || h === :const
        foreach(a -> _module_locals!(vars, globals, plain, a), ex.args)
    elseif h === :(=) && length(ex.args) == 2 && !_is_function_signature(ex.args[1])
        _expansion_locals!(vars, globals, plain, ex.args[2])
    else
        _expansion_locals!(vars, globals, plain, ex)
    end
end

# the values and types in `global` declarations (`global x::T = value`), which
# may bind variables of their own (an expansion assigned to a global)
function _global_decl_values!(vars, globals, plain, @nospecialize(a))
    if isexpr(a, :(=), 2)
        _global_decl_values!(vars, globals, plain, a.args[1])
        _expansion_locals!(vars, globals, plain, a.args[2])
    elseif isexpr(a, :(::), 2)
        _expansion_locals!(vars, globals, plain, a.args[2])
    elseif isexpr(a, :const, 1)
        _global_decl_values!(vars, globals, plain, a.args[1])
    elseif isexpr(a, :tuple)
        foreach(x -> _global_decl_values!(vars, globals, plain, x), a.args)
    end
end

_push_var!(vars, @nospecialize(x)) =
    _is_marked(x) && push!(vars, (x.args[2]::ScopeLayer, x.args[1]::Symbol))

_is_function_signature(@nospecialize(ex)) =
    isexpr(ex, :call) && !isempty(ex.args) ||
    isexpr(ex, :where) && !isempty(ex.args) && _is_function_signature(ex.args[1]) ||
    isexpr(ex, :(::), 2) && _is_function_signature(ex.args[1])

# The variables of a method definition, as with flisp: its positional arguments
# (and `self` in the definition of a callable) and static parameters, but not
# the name of the function (a global), nor its keyword arguments (`plain`)
function _signature_vars!(vars, plain, @nospecialize(sig))
    if isexpr(sig, :where) && !isempty(sig.args)
        for a in sig.args[2:end]
            _typevar_name!(vars, a)
        end
        _signature_vars!(vars, plain, sig.args[1])
    elseif isexpr(sig, :(::), 2) && isexpr(sig.args[1], :call)
        _signature_vars!(vars, plain, sig.args[1])
    elseif isexpr(sig, :call) && !isempty(sig.args)
        f = sig.args[1]
        if isexpr(f, :curly)
            for a in f.args[2:end]
                _typevar_name!(vars, a)
            end
        end
        isexpr(f, :(::), 2) && _push_var!(vars, f.args[1])
        for a in sig.args[2:end]
            isexpr(a, :parameters) ? _keyword_names!(plain, a.args) : _args_vars!(vars, Any[a])
        end
    elseif isexpr(sig, :tuple)
        _args_vars!(vars, sig.args)
    end
end

function _keyword_names!(plain, args)
    for a in args
        if _is_marked(a)
            push!(plain, (a.args[2]::ScopeLayer, a.args[1]::Symbol))
        elseif isexpr(a, :(::), 2) || isexpr(a, :kw, 2) || isexpr(a, :(=), 2) || isexpr(a, :..., 1)
            _keyword_names!(plain, Any[a.args[1]])
        end
    end
end

function _args_vars!(vars, args)
    for a in args
        if _is_marked(a)
            _push_var!(vars, a)
        elseif isexpr(a, :(::)) && length(a.args) == 2
            _args_vars!(vars, Any[a.args[1]])
        elseif isexpr(a, :kw, 2) || isexpr(a, :(=), 2) || isexpr(a, :..., 1)
            _args_vars!(vars, Any[a.args[1]])
        elseif isexpr(a, :parameters) || isexpr(a, :tuple)
            _args_vars!(vars, a.args)
        end
    end
end

function _lhs_vars!(vars, @nospecialize(lhs))
    if _is_marked(lhs)
        _push_var!(vars, lhs)
    elseif isexpr(lhs, :(::), 2) || isexpr(lhs, :..., 1) || isexpr(lhs, :(=), 2) ||
           isexpr(lhs, :const, 1)
        _lhs_vars!(vars, lhs.args[1])
    elseif isexpr(lhs, :tuple) || isexpr(lhs, :parameters)
        for a in lhs.args
            _lhs_vars!(vars, a)
        end
    end
end

function _binding_vars!(vars, @nospecialize(b))
    if isexpr(b, :block)
        for a in b.args
            _binding_vars!(vars, a)
        end
    elseif isexpr(b, :(=), 2) || isexpr(b, :in, 2) || isexpr(b, :∈, 2)
        _lhs_vars!(vars, b.args[1])
    else
        _lhs_vars!(vars, b)
    end
end

function _typevar_name!(vars, @nospecialize(tv))
    if _is_marked(tv)
        _push_var!(vars, tv)
    elseif isexpr(tv, :<:) || isexpr(tv, :>:) || isexpr(tv, :comparison)
        for a in tv.args
            _is_marked(a) && (_push_var!(vars, a); break)
        end
    end
end

# The name of the type is one of `plain`, and its parameters are `vars`.
# Returns the scope layer of the name, if it is from an expansion.
function _typedef_name!(vars, plain, @nospecialize(spec))
    if _is_marked(spec)
        layer = spec.args[2]::ScopeLayer
        push!(plain, (layer, spec.args[1]::Symbol))
        return layer
    elseif isexpr(spec, :curly) && !isempty(spec.args)
        layer = _typedef_name!(vars, plain, spec.args[1])
        for a in spec.args[2:end]
            _typevar_name!(vars, a)
        end
        return layer
    elseif isexpr(spec, :<:, 2)
        return _typedef_name!(vars, plain, spec.args[1])
    end
    return nothing
end

# `parent_layer` is the scope layer of the parent of `s`, or `nothing` when not
# keeping hygiene. With `legacy_base`, the base layer, identifiers from macro
# expansions are marked with their layer instead (see _resolve_macroscope).
# `for_macroexpand`: for macro expansion, whose `Syntax` comes from `Expr`s: the
# linenodes of blocks are those that `expr_to_syntax` recorded, rather than ones
# for the provenance of each child, and `(core name)` is `Core.name`, as flisp has
# it. With `legacy_base`, the parts in a layer out of it (which `escape`s in
# macro expansion's input go to) are `escape`s, and are not resolved.
function _syntax_to_expr(s::Syntax, suppress_linenodes::Bool, parent_layer::Union{Nothing,ScopeLayer},
                         legacy_base::Union{Nothing,ScopeLayer}, for_macroexpand::Bool,
                         hoisted::Union{Nothing,IdDict{Syntax,ScopeLayer}}=nothing)
    if legacy_base !== nothing
        layer = (s.context::SyntaxContext).layer
        n = layer === nothing ? nothing : _escape_depth(legacy_base, layer)
        if n !== nothing && n > 0
            ex = _syntax_to_expr(s, suppress_linenodes, nothing, layer, for_macroexpand, hoisted)
            for _ in 1:n
                ex = Expr(:escape, ex)
            end
            return ex
        end
    end
    ex = _syntax_to_expr_(s, suppress_linenodes, parent_layer, legacy_base, for_macroexpand, hoisted)
    parent_layer === nothing && return ex
    is_leaf(s) && head(s) !== :identifier && return ex # nothing to resolve
    return _rescope_expr(ex, s, parent_layer, _layer_of(s, hoisted))
end

_layer_of(s::Syntax, hoisted) =
    hoisted === nothing ? (s.context::SyntaxContext).layer : get(hoisted, s, (s.context::SyntaxContext).layer)

_layer_index(layers::Vector{ScopeLayer}, l::ScopeLayer) = findfirst(x -> x === l, layers)

# How many `escape`s out of `base` it takes to get to `layer`, if any do
function _escape_depth(base::ScopeLayer, layer::ScopeLayer)
    n = 0
    l = base
    while l !== nothing
        l === layer && return n
        l = l.escaped
        n += 1
    end
    return nothing
end

function _rescope_expr(@nospecialize(ex), s::Syntax, parent::ScopeLayer, layer=(s.context::SyntaxContext).layer)
    (layer === nothing || layer === parent) && return ex
    # escape out of the layers of `parent` back to their common ancestor with
    # `layer`, then enter the layers from there to `layer`
    outer = ScopeLayer[]
    l = parent
    while l !== nothing
        push!(outer, l)
        l = l.escaped
    end
    inner = ScopeLayer[]
    l = layer
    while l !== nothing && _layer_index(outer, l) === nothing
        push!(inner, l)
        l = l.escaped
    end
    nescape = l === nothing ? length(outer) : _layer_index(outer, l)::Int - 1
    for il in inner
        ex = Expr(Symbol("hygienic-scope"), ex, il.mod, first_linenode(s))
    end
    for _ in 1:nescape
        ex = Expr(:escape, ex)
    end
    return ex
end

function _syntax_to_expr_(s::Syntax, suppress_linenodes::Bool, parent_layer::Union{Nothing,ScopeLayer},
                          legacy_base::Union{Nothing,ScopeLayer}, for_macroexpand::Bool,
                          hoisted::Union{Nothing,IdDict{Syntax,ScopeLayer}}=nothing)
    push_lno!(ex::Expr, lno::LineNumberNode, first::Bool=false) =
        if lno.file !== :var"" || lno.line != 0
            first ? pushfirst!(ex.args, lno) : push!(ex.args, lno)
        end
    h = head(s)
    # the parent layer of children, if keeping hygiene (not inside quoted code,
    # which is data)
    child_layer = parent_layer === nothing || h === :quote || h === :syntaxinert ? nothing :
        _layer_of(s, hoisted)
    if h === :identifier
        # @assert scope layer is base
        n = Symbol(s.value::String)
        mod = s.mod
        layer = (s.context::SyntaxContext).layer
        !isnothing(mod) ? GlobalRef(mod, n) :
            legacy_base !== nothing && layer !== nothing && layer !== legacy_base ?
            Expr(:macro_identifier, n, layer) : n
    elseif h === :value
        v = s.value
        # Let `s.value isa Symbol` (or other AST node).  Since we enforce that
        # this is never produced by the reverse Expr->Syntax transformation,
        # there is no lonely Expr for which `s` is the only Syntax
        # representation.  This means we can pick some other expr this
        # represents, namely Expr(`(inert ,s.value)) rather than
        # Expr(s.value).
        isa_lowering_ast_node(v) ? QuoteNode(v) : v
    elseif h === :inert
        QuoteNode(_syntax_to_expr(s[1], false, nothing, nothing, for_macroexpand, hoisted))
    else
        # TODO: should handle post-lowering forms as well
        @assert !is_leaf(s) (s, "syntax_to_expr should only be used pre-desugaring")
        out = Expr(h)

        # (Move the following assumptions to the docs if they turn out accurate)
        # The only mandatory LineNumberNode is the second macrocall argument.
        # Other than that, optional linenodes may show up anywhere within:
        # - `block`, unless the block is the first child of `for` or `let`
        # - `toplevel`
        # Macro authors are responsible for handling any linenodes that follow
        # the rules above (but the presence of optional linenodes can't be
        # counted upon).
        need_lnns = h in (:block, :toplevel) && !suppress_linenodes &&
            !_is_meta_doc_block(s)
        lnns = for_macroexpand ? _getmeta(s, :linenodes) : nothing
        if lnns !== nothing && length(lnns::Vector{Vector{LineNumberNode}}) != numchildren(s) + 1
            lnns = nothing # (not the children that they were recorded for)
        end
        for (i, c) in enumerate(children(s))
            if for_macroexpand
                lnns === nothing || append!(out.args, lnns[i])
            else
                need_lnns && push_lno!(out, first_linenode(c))
            end
            let suppress_c = i == 1 && (h == :for || h == :let) || i == 2 && h == :do
                # Macro expansion leaves the arguments of `toplevel` unexpanded (they
                # are expanded as they are evaluated), so they may contain `escape`s:
                # keep their hygiene as forms, which macro expansion understands.
                push!(out.args, h === :toplevel && legacy_base !== nothing ?
                      _syntax_to_expr(c, suppress_c, legacy_base, nothing, for_macroexpand,
                                      something(hoisted, _hoisted_layers(c))) :
                      _syntax_to_expr(c, suppress_c, child_layer,
                                      h === :syntaxinert ? nothing : legacy_base, for_macroexpand, hoisted))
            end
        end
        lnns === nothing || append!(out.args, lnns[end])
        # Add extra linenodes to some blocks for better provenance
        if h === :macrocall && length(out.args) > 0
            insert!(out.args, 2, first_linenode(s))
        elseif h === :core && for_macroexpand && length(out.args) == 1 && out.args[1] isa Symbol
            return GlobalRef(Core, out.args[1])
        elseif for_macroexpand
            # (only those that were there)
        elseif !suppress_linenodes && h === :block && length(out.args) == 0
            push_lno!(out, first_linenode(s))
        elseif h in (:module, :function, :macro) && length(out.args) > 0
            let b = out.args[end]
                b isa Expr && b.head === :block &&
                    push_lno!(b, first_linenode(s), true)
            end
        elseif length(out.args) == 2 && ((h === :-> && !suppress_linenodes) ||
            (h === :(=) && is_eventually_call(out.args[1])))
            let b = out.args[end]
                b isa Expr && b.head === :block && !isempty(b.args) &&
                    let b1 = b.args[1]
                        b1 isa LineNumberNode && first_linenode(s) != b1
                    end && push_lno!(b, first_linenode(s), true)
            end
        elseif h in (:for, :while) && length(out.args) > 0
            let b = out.args[end]
                b isa Expr && b.head === :block && let sr = sourceref(s)
                    last_lno = sr isa LineNumberNode ? sr :
                        LineNumberNode(source_line(sr.code, sr.last_byte),
                                       filename(s))
                    push_lno!(b, last_lno)
                end
            end
        end
        out
    end
end

#-------------------------------------------------------------------------------
# Printing

attrsummary(name, _value) = string(name)
attrsummary(name, value::Number) = "$name=$value"
attrsummary(name, value::LineNumberNode) = "$name=L$(value.line)"
attrsummary(name, value::Module) = "$name=$value"

function subscript_str(i)
     replace(string(i),
             "0"=>"₀", "1"=>"₁", "2"=>"₂", "3"=>"₃", "4"=>"₄",
             "5"=>"₅", "6"=>"₆", "7"=>"₇", "8"=>"₈", "9"=>"₉")
end

function _value_string(ex)
    k = head(ex)
    str = k == :identifier  ? syntax_name(ex)           :
          k == :placeholder ? syntax_name(ex)           :
          k == :ssavalue    ? "%"                   :
          k == :bindingid   ? "#"                   :
          k == :label       ? "label"               :
          k == :nothing     ? "core.nothing"        :
          k == :core        ? "core.$(syntax_name(ex))" :
          k == :top         ? "top.$(syntax_name(ex))"  :
          k == :symbol      ? ":$(syntax_name(ex))" :
          k == :globalref   ? "$(ex.mod).$(syntax_name(ex))" :
          k == :slot        ? "slot" :
          k == :slots       ? "Slots" :
          k == :lambdabindings ? "LambdaBindings" :
          k == :latestworld ? "latestworld" :
          k == :static_parameter ? "static_parameter" :
          k == :symboliclabel ? "label:$(syntax_name(ex))" :
          k == :symbolicgoto ? "goto:$(syntax_name(ex))" :
          k == :sourcelocation ?
              "SourceLocation:$(first_linenode(ex).line)" :
              k == :value ?
              (ex.value isa SourceRef ?
              "SourceRef:$(first_linenode(ex).line)" :
              ex.value isa SyntaxContext ? "SyntaxContext(#=omitted=#)" : repr(ex.value)) :
              ex.value !== nothing ? repr(ex.value) : "::$k"

    if head(ex) in (:bindingid, :slot, :ssavalue, :static_parameter, :label)
        idstr = subscript_str(ex.value::Int)
        str = "$(str)$idstr"
    end
    if k == :slot || k == :bindingid
        for p in provenance(ex)
            if head(p) == :identifier
                str = "$(str)/$(syntax_name(p))"
                break
            end
        end
    end
    return str
end

function _show_syntax_tree(io, ex, indent, show_kinds, @nospecialize(parent_sc))
    nodestr = !is_leaf(ex) ? "[$(string(head(ex)))]" : _value_string(ex)

    treestr = rpad(string(indent, nodestr), 40)
    if show_kinds && is_leaf(ex)
        treestr = treestr*" :: "*string(head(ex))
    end

    std_attrs = Set([:value,:head,:syntax_flags,:source,:context])
    attrstr = join([attrsummary(n, getproperty(ex, n))
                    for n in fieldnames(typeof(ex)) if n ∉ std_attrs &&
                        getproperty(ex, n) !== nothing], ",")
    print(io, rpad(treestr, 60))
    print(io, " | ")
    sc = ex.context
    if sc !== parent_sc
        print(io, sc)
        print(io, ",")
    end
    print(io, attrstr)
    println(io)

    if !is_leaf(ex)
        new_indent = indent*"  "
        for n in children(ex)
            _show_syntax_tree(io, n, new_indent, show_kinds, sc)
        end
    end
end

function Base.show(io::IO, ::MIME"text/plain", ex::Syntax, show_kinds=true)
    assert_syntax(ex)
    _show_syntax_tree(io, ex, "", show_kinds, nothing)
end
function _show_syntax_tree_sexpr(io, ex)
    if is_leaf(ex)
        print(io, _value_string(ex))
    else
        print(io, "(", string(head(ex)))
        for n in children(ex)
            print(io, ' ')
            _show_syntax_tree_sexpr(io, n)
        end
        print(io, ')')
    end
end

function Base.show(io::IO, ::MIME"text/x.sexpression", node::Syntax)
    assert_syntax(node)
    _show_syntax_tree_sexpr(io, node)
end

function Base.show(io::IO, node::Syntax)
    assert_syntax(node)
    _show_syntax_tree_sexpr(io, node)
end

#-------------------------------------------------------------------------------
# generated functions produced by JuliaLowering.  TODO: consolidate with
# GeneratedFunctionStub

struct SyntaxGeneratedFunctionStub
    syntax_context::SyntaxContext
    gen::Function
    srcref::Union{LineNumberNode,SourceRef}
    argnames::Core.SimpleVector
    spnames::Core.SimpleVector
end

function (g::SyntaxGeneratedFunctionStub)(world::UInt, source::Method, @nospecialize args...)
    Base.JuliaLowering.lower_generated_code(g, world, source, args...)
end
