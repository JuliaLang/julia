# Post-expansion renaming pass used for `macroexpand(;legacyscope=true)`.  The
# intent of this pass is to encode hygiene information into the names of
# identifiers (renaming locals and GlobalRef-ifying globals).  This pass is
# fully LLM-written as of writing this comment, and is meant to be deprecated in
# some julia version along with the legacyscope parameter to `macroexpand`.

mutable struct LegacyScopeIdent
    const bindings::Vector{IdTag}
    is_name::Bool
    is_label::Bool
end

struct LegacyScopeContext
    renames::IdDict{SyntaxTree, Union{Bool, Module}}
    layer_tags::Dict{ScopeLayer, String}
    scmap::Dict{SyntaxContext, SyntaxContext}
end

_legacyscope_opaque(h::Symbol) =
    h === :macrocall || h === :quote || h === :toplevel || h === :module ||
    h === :syntaxinert

function _legacyscope_analysis_tree(idents, st::SyntaxTree)
    h = head(st)
    if h === :identifier
        if st.mod === nothing && !is_base_layer(st.context)
            idents[st] = LegacyScopeIdent(IdTag[], false, false)
        end
        st
    elseif is_leaf(st) || h === :inert
        st
    elseif _legacyscope_opaque(h)
        newleaf(st, :value, nothing)
    elseif h === :escape && numchildren(st) == 1
        # Only `escape`s beyond the base layer are left
        _legacyscope_analysis_tree(idents, st[1])
    else
        mapchildren(c->_legacyscope_analysis_tree(idents, c), st)
    end
end

function _legacyscope_resolved!(idents, ctx, st::SyntaxTree)
    if !is_leaf(st)
        # A type variable is not tied to the name it is created with
        typevar = head(st) === :call && numchildren(st) >= 2 &&
            head(st[1]) === :core && st[1].value == "TypeVar"
        for (i, c) in enumerate(children(st))
            typevar && i == 2 || _legacyscope_resolved!(idents, ctx, c)
        end
        return
    end
    h = head(st)
    src = st
    while true
        id = get(idents, src, nothing)
        if id !== nothing
            # Desugaring moves some names to the base layer
            unhygienic = st.context.layer === ctx.layer
            if h === :bindingid
                bid = syntax_id(st)
                if get_binding(ctx, bid).name != syntax_name(src)
                    # internal, e.g. `#self#`
                elseif unhygienic
                    id.is_name = true
                elseif !(bid in id.bindings)
                    push!(id.bindings, bid)
                end
            elseif h === :symboliclabel || h === :symbolicgoto
                id.is_label = !unhygienic
            elseif h === :identifier ||
                    h === :symbol && syntax_name(st) == syntax_name(src)
                id.is_name = true
            end
            return
        end
        src = src.source
        src isa SyntaxTree || return
    end
end

function _legacyscope_rename(ctx::LegacyScopeContext, st::SyntaxTree)
    h = head(st)
    sc = get!(ctx.scmap, st.context) do
        is_base_layer(st.context) ? st.context : escape_layer(st.context, true)
    end
    # Each argument of a `toplevel` is expanded on its own later, so each
    # keeps its own scope
    h === :toplevel && return st.context === sc ? st : @mknode(st; context=sc)
    _legacyscope_opaque(h) && return st
    if h === :identifier
        r = get(ctx.renames, st, false)
        if r isa Module
            @mknode(st; context=sc, mod=r)
        elseif r
            tag = get!(ctx.layer_tags, st.context.layer::ScopeLayer) do
                module_unique_name(syntax_module(sc))
            end
            @mknode(st; context=sc, value=string("#", tag, "#", syntax_name(st)))
        else
            st.context === sc ? st : @mknode(st; context=sc)
        end
    elseif is_leaf(st)
        st.context === sc ? st : @mknode(st; context=sc)
    elseif h === :inert
        fill_context(st, sc)
    else
        cs = mapsyntax(c->_legacyscope_rename(ctx, c), children(st))
        if h === :parameters
            # `f(; x)` with a global `x` is `f(; x=M.x)`
            for (i, c) in enumerate(children(st))
                if get(ctx.renames, c, false) isa Module
                    cs[i] = @ast _ cs[i] [:kw @mknode(c; context=cs[i].context) cs[i]]
                end
            end
        end
        st.context === sc && cs == children(st) ? st :
            @mknode(st; context=sc, children=cs)
    end
end

function macroexpand_legacyscope_hygiene(st::SyntaxTree, world::UInt)
    ctx = LegacyScopeContext(
        IdDict{SyntaxTree, Union{Bool, Module}}(), Dict{ScopeLayer, String}(),
        Dict{SyntaxContext, SyntaxContext}())
    idents = IdDict{SyntaxTree, LegacyScopeIdent}()
    st_a = _legacyscope_analysis_tree(idents, st)
    isempty(idents) && return _legacyscope_rename(ctx, st)

    sc = SyntaxContext(base_layer(st.context), nothing, st.context.edition, false)
    ctx3, st3 = try
        ctx2, st2 = expand_forms_2(
            @mknode(st_a; head=Symbol("scope-block"), context=sc,
                    children=SyntaxList(st_a)), world)
        resolve_scopes(ctx2, st2, false, false; fragment=true)
    catch exc
        # Code that only means something where it is used (`break`, a keyword
        # argument) can't be analysed.  Its hygiene is left as it is.
        exc isa LoweringError && !exc.internal || rethrow()
        return st
    end
    _legacyscope_resolved!(idents, ctx3, st3)

    # An identifier may be several bindings (`T` in `f(::T) where T` is a
    # typevar and a static parameter)
    group = collect(1:length(ctx3.bindings.info))
    rep = i -> (while group[i] != i; i = group[i]; end; i)
    for id in values(idents), b in id.bindings
        group[rep(b)] = rep(id.bindings[1])
    end
    globals = Dict{IdTag, Module}()
    named = Set{IdTag}()
    for id in values(idents), b in id.bindings
        binfo = get_binding(ctx3, b)
        if binfo.kind === :global
            globals[rep(b)] = binfo.mod::Module
        elseif id.is_name && binfo.kind !== :typevar &&
                binfo.kind !== :static_parameter
            push!(named, rep(b))
        end
    end
    for (st_id, id) in idents
        r = isempty(id.bindings) ? 0 : rep(id.bindings[1])
        if haskey(globals, r)
            ctx.renames[st_id] = globals[r]
        elseif id.is_label || (r != 0 && !(r in named))
            ctx.renames[st_id] = true
        end
    end
    _legacyscope_rename(ctx, st)
end

# The definition a `hygienic-scope` form is made of names a global of that
# scope (#32026).  Macro expansion notes this, but an `Expr` can't hold the note.
function _legacyscope_note_32026(st::SyntaxTree)
    is_leaf(st) && return
    head(st) === Symbol("hygienic-scope") && numchildren(st) >= 1 &&
        _note_32026_hack!(st[1], st[1].context)
    foreach(_legacyscope_note_32026, children(st))
end

function _macroexpand_legacyscope(mod::Module, st::SyntaxTree, world::UInt)
    st.context.layer === nothing || return macroexpand_legacyscope_hygiene(st, world)
    st0 = rebase_layers(st, mod)
    _legacyscope_note_32026(st0)
    macroexpand_legacyscope_hygiene(collapse_expr_hygiene(st0), world)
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
    out = macroexpand_legacyscope(mod, expr_to_syntax(ex), world)
    sc = is_base_layer(out.context) ? out.context : escape_layer(out.context, true)
    syntax_to_expr(expand_expr_hygiene(out, sc))
end
