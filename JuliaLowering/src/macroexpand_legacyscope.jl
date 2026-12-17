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
        foreach(c->_legacyscope_resolved!(idents, ctx, c), children(st))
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
    _legacyscope_opaque(h) && return st
    sc = get!(ctx.scmap, st.context) do
        is_base_layer(st.context) ? st.context : escape_layer(st.context, true)
    end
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
    ctx2, st2 = expand_forms_2(
        @mknode(st_a; head=Symbol("scope-block"), context=sc,
                children=SyntaxList(st_a)), world)
    ctx3, st3 = resolve_scopes(ctx2, st2, false, false; fragment=true)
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
