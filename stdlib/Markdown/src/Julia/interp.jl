# This file is a part of Julia. License is MIT: https://julialang.org/license

function _parse(stream::IO; greedy::Bool = true, raise::Bool = true)
    pos = position(stream)
    ex, Δ = Meta.parse(read(stream, String), 1, greedy = greedy, raise = raise)
    seek(stream, pos + Δ - 1)
    return ex
end

function interpinner(stream::IO, greedy = false)
    startswith(stream, '$') || return
    (eof(stream) || peek(stream, Char) in whitespace) && return
    try
        return _parse(stream, greedy = greedy)
    catch e
        if isa(e, Meta.ParseError)
            return nothing
        else
            rethrow()
        end
    end
end

@trigger '$' ->
function interp(stream::IO, md::MD)
    withstream(stream) do
        ex = interpinner(stream)
        return ex
    end
end

"""
Return true if the flavor of `md` supports interpolation.
"""
interpolates(md::MD) = any(f -> f === interp, get(Vector{Function}, config(md).inner, '$'))

"""
Skip an interpolated expression in brackets, such as `\$(x * y)`. Returns false
(leaving `stream` where it was) if there is none.

A name is not skipped, since the delimiter that ends the text around it can be
parsed as a part of it: `_\$x_` is an emphasised `x`, not `_` and the value of `x_`.
"""
function skip_bracketed_interp(stream::IO)
    withstream(stream) do
        startswith(stream, "\$(", eat = false) || startswith(stream, "\$[", eat = false) ||
            return false
        ex = interpinner(stream)
        return ex !== nothing && !isexpr(ex, :incomplete)
    end
end

function blockinterp(stream::IO, md::MD)
    withstream(stream) do
        # `$...$` math that `blocktex` left to the paragraph isn't an interpolation
        tex(stream, md) ≡ nothing || return false
        start = position(stream)
        ex = interpinner(stream)
        # An expression with text after it belongs to a paragraph. One that spans several
        # lines is a block nonetheless, since a paragraph could end in the middle of it.
        if ex ≡ nothing || textfollows(stream, start)
            return false
        else
            push!(md, ex)
            return true
        end
    end
end

toexpr(x) = x

toexpr(xs::Union{Vector{Any},Vector{Vector{Any}}}) =
    Expr(:call, GlobalRef(Base,:getindex), Any, mapany(toexpr, xs)...)

for T in Any[MD, Paragraph, Header, Link, Bold, Italic, Strikethrough, Footnote, Admonition, BlockQuote]
    @eval function toexpr(md::$T)
        Expr(:call, typeof(md), $(map(x->:(toexpr(md.$x)), fieldnames(Base.unwrap_unionall(T)))...))
    end
end

function toexpr(md::Table)
    Expr(:call, Table, toexpr(md.rows), md.align)
end

function toexpr(md::List)
    Expr(:call, List, toexpr(md.items), md.ordered, md.loose)
end
