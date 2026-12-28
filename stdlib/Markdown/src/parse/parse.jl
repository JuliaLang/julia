# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    MD

`MD` represents a Markdown document. Note that the `MD` constructor should not generally be
used directly, since it constructs the internal data structures. Instead, you can construct
`MD` objects using the exported macros [`@md_str`](@ref) and [`@doc_str`](@ref).
"""
mutable struct MD
    content::Vector{Any}
    meta::Dict{Symbol, Any}

    MD(content::AbstractVector, meta::Dict = Dict()) =
        new(content, meta)
end

MD(xs...) = MD(vcat(xs...))

function MD(cfg::Config, xs...)
    md = MD(xs...)
    md.meta[:config] = cfg
    return md
end

config(md::MD) = md.meta[:config]::Config

# Forward some array methods

Base.push!(md::MD, x) = push!(md.content, x)
Base.getindex(md::MD, args...) = md.content[args...]
Base.setindex!(md::MD, args...) = setindex!(md.content, args...)
Base.lastindex(md::MD) = lastindex(md.content)
Base.firstindex(md::MD) = firstindex(md.content)
Base.length(md::MD) = length(md.content)
Base.isempty(md::MD) = isempty(md.content)
Base.copy(md::MD) = MD(copy(md.content), copy(md.meta))
Base.iterate(md::MD) = iterate(md.content)
Base.iterate(md::MD, state) = iterate(md.content, state)

==(a::MD, b::MD) = (html(a) == html(b))

# Parser functions:
#   md – should be modified appropriately
#   return – basically, true if parse was successful
#     false uses the next parser in the queue, true
#     goes back to the beginning
#
# Inner parsers:
#   return – element to use or nothing

# Inner parsing

function parseinline(stream::IO, md::MD, parsers::Vector{Function})
    for parser in parsers
        inner = parser(stream, md)
        inner ≡ nothing || return inner
    end
end

function parseinline(stream::IO, md::MD, config::Config)
    content = []
    buffer = IOBuffer()
    while !eof(stream)
        char = peek(stream, Char)
        if haskey(config.inner, char) &&
                (inner = parseinline(stream, md, config.inner[char])) !== nothing
            c = takestring!(buffer)
            !isempty(c) && push!(content, c)
            buffer = IOBuffer()
            push!(content, inner)
        else
            write(buffer, read(stream, Char))
        end
    end
    c = takestring!(buffer)
    !isempty(c) && push!(content, c)
    return content
end

parseinline(s::AbstractString, md::MD, c::Config) =
    parseinline(IOBuffer(s), md, c)

parseinline(s, md::MD) = parseinline(s, md, config(md))

# Block parsing

function _parse(stream::IO, block::MD, config::Config; breaking = false)
    skipblank(stream)
    eof(stream) && return false
    for parser in (breaking ? config.breaking : [config.breaking; config.regular])
        parser(stream, block) && return true
    end
    return false
end

_parse(stream::IO, block::MD; breaking = false) =
    _parse(stream, block, config(block), breaking = breaking)

"""
    parse(stream::IO)::MD

Parse the content of `stream` as Julia-flavored Markdown text and return the corresponding `MD` object.
"""
parse(stream::IO; flavor = julia) = parse(read(stream, String), flavor = flavor)

function parse(text::String; flavor = julia)
    isa(flavor, Symbol) && (flavor = flavors[flavor])
    # CommonMark requires that NUL is replaced (section "Insecure characters")
    stream = IOBuffer(replace(text, '\0' => '\ufffd'))
    markdown = MD(flavor)
    while _parse(stream, markdown, flavor) end
    return markdown
end

# Containers
#
# List items and block quotes have an indentation or a marker on each of their lines. These
# prefixes are removed, and what remains is parsed on its own.
#
# CommonMark allows a line that continues a paragraph to be "lazy" and lack the prefix:
#
#     - this is one
#     paragraph
#
# Only the parser of the content knows whether there is a paragraph to continue. The content
# therefore has just the lines with a prefix at first, and a paragraph that reaches the end of
# it asks for more with `addlazyline!`.

# Subtypes have the fields `stream` and `block`, for the text around the container and the
# document it is added to, and a method `addlines!(content::IO, container)`, which moves the
# next lines to `content` as long as they have the prefix and sets the field `blank` to whether
# the last of them was blank.
abstract type Container end

function parsecontent(container::Container, flavor::Config, line = readline(container.stream, keep = true))
    md = MD(flavor)
    md.meta[:container] = container
    content = IOBuffer()
    write(content, line) # its marker has been read
    addlines!(content, container)
    seekstart(content)
    while _parse(content, md, flavor) end
    return md.content
end

"""
Add a lazy continuation line to `content`, which ends in a paragraph, and the lines of the
container that follow it. The position of `content` is unchanged. Returns false if the next line
does not continue the paragraph; if another block starts there, it may have been parsed already.
"""
function addlazyline!(content::IO, md::MD)
    container = get(md.meta, :container, nothing)::Union{Nothing, Container}
    return container !== nothing && addlazyline!(content, container)
end

# Leaving these to `_parse` would work, but nest the calls for a long sequence of such blocks.
const CONTAINER_MARKER = r"^ {0,3}(>|([*+-]|[0-9]{1,9}[.)])([ \t]|$))"

function addlazyline!(content::IO, container::Container)
    # A blank line after a backslash does not end a paragraph, but no lazy line can follow it.
    container.blank && return false
    stream, block = container.stream, container.block
    if eof(stream)
        # an enclosing container may end here as well, and have a lazy line for this one
        addlazyline!(stream, block) || return false
    elseif blankline(stream) || startswith(stream, CONTAINER_MARKER, eat = false) ||
            _parse(stream, block, breaking = true)
        return false
    end
    pos = position(content)
    seekend(content)
    write(content, readline(stream, keep = true))
    addlines!(content, container)
    seek(content, pos)
    return true
end
