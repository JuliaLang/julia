# This file is a part of Julia. License is MIT: https://julialang.org/license

# ––––––––––
# Paragraphs
# ––––––––––

mutable struct Paragraph <: MarkdownElement
    content
end

Paragraph() = Paragraph([])

function paragraph(stream::IO, md::MD)
    buffer = IOBuffer()
    p = Paragraph()
    push!(md, p)
    skipwhitespace(stream)
    prev_char = '\n'
    for char in readeach(stream, Char)
        if char == '\n' || char == '\r'
            char == '\r' && !eof(stream) && peek(stream, Char) == '\n' && read(stream, Char)
            if prev_char == '\\'
                write(buffer, '\n')
                eof(stream) && addlazyline!(stream, md)
            elseif eof(stream) ? !addlazyline!(stream, md) :
                    blankline(stream) || _parse(stream, md, breaking = true)
                break
            else
                write(buffer, '\n')
            end
        else
            write(buffer, char)
        end
        prev_char = char
    end
    p.content = parseinline(seek(buffer, 0), md)
    return true
end

# –––––––
# Headers
# –––––––

mutable struct Header{level} <: MarkdownElement
    text
end

Header(s, level::Int) = Header{level}(s)
Header(s) = Header(s, 1)

@breaking true ->
function hashheader(stream::IO, md::MD)
    withstream(stream) do
        eatindent(stream) || return false
        level = 0
        while startswith(stream, '#') level += 1 end
        (level < 1 || level > 6) && return false

        c = ' '
        # Allow empty headers, but require a space
        !eof(stream) && (c = read(stream, Char); !(c in " \t\n\r")) &&
            return false

        # handle Windows line ends
        if c == '\r'
            !eof(stream) && peek(stream, Char) == '\n' && read(stream, Char)
            c = '\n'
        end

        if c != '\n' # Non-empty header
            h = strip(readline(stream))
            h = replace(h, r" +#+$" => "") # remove the closing sequence
            buffer = IOBuffer()
            print(buffer, h)
            push!(md.content, Header(parseinline(seek(buffer, 0), md), level))
        else
            push!(md.content, Header("", level))
        end
        return true
    end
end

function setextheader(stream::IO, md::MD)
    withstream(stream) do
        eatindent(stream) || return false
        header = strip(readline(stream))
        isempty(header) && return false

        eatindent(stream) || return false
        underline = strip(readline(stream))
        length(underline) < 3 && return false
        u = underline[1]
        u in "-=" || return false
        all(c -> c == u, underline) || return false
        level = (u == '=') ? 1 : 2

        push!(md.content, Header(parseinline(header, md), level))
        return true
    end
end

# ––––
# Code
# ––––

mutable struct Code <: MarkdownElement
    language::String
    code::String
end

Code(code) = Code("", code)

function indentcode(stream::IO, block::MD)
    withstream(stream) do
        buffer = IOBuffer()
        while !eof(stream)
            if startswith(stream, "    ") || startswith(stream, "\t")
                write(buffer, readline(stream))
                write(buffer, '\n')
            elseif blankline(stream)
                write(buffer, '\n')
            else
                break
            end
        end
        code = takestring!(buffer)
        !isempty(code) && (push!(block, Code(rstrip(code))); return true)
        return false
    end
end

@breaking true ->
function fencedcode(stream::IO, block::MD)
    withstream(stream) do
        start = position(stream)
        eatindent(stream) || return false
        indent = position(stream) - start
        startswith(stream, "~~~") || startswith(stream, "```") || return false
        skip(stream, -1)
        ch = read(stream, Char)
        trailing = strip(readline(stream))
        flavor = lstrip(trailing, ch)
        n = 3 + length(trailing) - length(flavor)

        # inline code block
        ch in flavor && return false

        # according to the CommonMark specification, entities and escapes
        # should be resolved inside of the "flavor" of a fenced code block;
        # but in Julia, esp. in Documenter docstrings, we can't do that
        # because additional parameters are placed in there which would clash.
        # E.g. this kind of real-world docstring line would be mangled:
        #
        # ```jldoctest; setup = :(using Random; Random.seed!(1234)), filter = r"[0-9\.]+ seconds \(.*?\)"
        #
        # Thus the following line is deliberately disabled.
        #flavor = replace_escapes_and_entities(flavor)

        buffer = IOBuffer()
        while !eof(stream)
            if closingfence(stream, ch, n)
                if flavor == "math"
                    push!(block, LaTeX(takestring!(buffer) |> chomp))
                else
                    push!(block, Code(flavor, takestring!(buffer) |> chomp))
                end
                return true
            end
            # the indentation of the opening fence is not part of the code
            for _ in 1:indent
                startswith(stream, ' ') || break
            end
            write(buffer, readline(stream))
            write(buffer, '\n')
        end
        return false
    end
end

"""
Consume the closing fence of a code block that was opened with `n` characters `ch`. It may be
indented like any other block, but then has to be alone on its line, since an indented fence
with a language is more likely to be a part of the code.
"""
function closingfence(stream::IO, ch::Char, n::Int)
    withstream(stream) do
        start = position(stream)
        eatindent(stream) || return false
        indented = position(stream) > start
        startswith(stream, ch^n) && !startswith(stream, ch) || return false
        return !indented || blankline(stream)
    end
end

# --------
# Footnote
# --------

mutable struct Footnote <: MarkdownElement
    id::String
    text
end

@breaking true ->
function footnote(stream::IO, block::MD)
    withstream(stream) do
        regex = r"^\[\^(\w+)\]:"
        m = matchstart(stream, regex)
        if m === nothing
            return false
        else
            ref = something(m.captures[1])
            buffer = IOBuffer()
            write(buffer, readline(stream, keep=true))
            while !eof(stream)
                if startswith(stream, "    ") || startswith(stream, "\t")
                    write(buffer, readline(stream, keep=true))
                elseif blankline(stream)
                    write(buffer, '\n')
                else
                    break
                end
            end
            content = parse(seekstart(buffer), flavor = config(block)).content
            push!(block, Footnote(ref, content))
            return true
        end
    end
end

# ––––––
# Quotes
# ––––––

mutable struct BlockQuote <: MarkdownElement
    content
end

BlockQuote() = BlockQuote([])

mutable struct QuoteContainer{T<:IO} <: Container
    const stream::T
    const block::MD
    blank::Bool
end

@breaking true ->
function blockquote(stream::IO, block::MD)
    eatquotemarker(stream) || return false
    quoted = BlockQuote()
    push!(block, quoted)
    quoted.content = parsecontent(QuoteContainer(stream, block, false), config(block))
    return true
end

function eatquotemarker(stream::IO)
    withstream(stream) do
        eatindent(stream) && startswith(stream, '>') || return false
        startswith(stream, ' ')
        return true
    end
end

function addlines!(content::IO, container::QuoteContainer)
    container.blank = false
    while eatquotemarker(container.stream)
        line = readline(container.stream, keep=true)
        container.blank = all(in(whitespace), chomp(line))
        write(content, line)
    end
end

# -----------
# Admonitions
# -----------

mutable struct Admonition <: MarkdownElement
    category::String
    title::String
    content::Vector
end

@breaking true ->
function admonition(stream::IO, block::MD)
    withstream(stream) do
        # Admonition syntax:
        #
        # !!! category "optional explicit title within double quotes"
        #     Any number of other indented markdown elements.
        #
        #     This is the second paragraph.
        #
        startswith(stream, "!!! ") || return false
        # Extract the category of admonition and its title:
        category, title =
            let untitled = r"^([a-z]+)$",          # !!! <CATEGORY_NAME>
                titled   = r"^([a-z]+) \"(.*)\"$", # !!! <CATEGORY_NAME> "<TITLE>"
                line     = strip(readline(stream))
                if occursin(untitled, line)
                    m = match(untitled, line)::AbstractMatch
                    # When no title is provided we use CATEGORY_NAME, capitalising it.
                    category = something(m.captures[1])
                    category, uppercasefirst(category)
                elseif occursin(titled, line)
                    m = match(titled, line)::AbstractMatch
                    # To have a blank TITLE provide an explicit empty string as TITLE.
                    something(m.captures[1]), something(m.captures[2])
                else
                    # Admonition header is invalid so we give up parsing here and move
                    # on to the next parser.
                    return false
                end
            end
        # Consume the following indented (4 spaces or tab) block.
        buffer = IOBuffer()
        while !eof(stream)
            if startswith(stream, "    ") || startswith(stream, "\t")
                write(buffer, readline(stream, keep=true))
            elseif blankline(stream)
                write(buffer, '\n')
            else
                break
            end
        end
        # Parse the nested block as markdown and create a new Admonition block.
        nested = parse(takestring!(buffer), flavor = config(block))
        push!(block, Admonition(category, title, nested.content))
        return true
    end
end

# –––––
# Lists
# –––––

mutable struct List <: MarkdownElement
    items::Vector{Any}
    ordered::Int # `-1` is unordered, `>= 0` is ordered and indicates the start index.
    loose::Bool # TODO: Renderers should use this field
end
List(x::AbstractVector, b::Integer) = List(x, b, false)
List(x::AbstractVector) = List(x, -1)
List(b::Integer) = List(Any[], b)
List(xs...) = List(vcat(xs...))

isordered(list::List) = list.ordered >= 0

const BULLETS = r"^ {0,3}(\*|\+|-)([ \t]|$)"
const NUM_OR_BULLETS = r"^ {0,3}(\*|\+|-|([0-9]{1,9})(\.|\)))([ \t]|$)"

mutable struct ItemContainer{T<:IO} <: Container
    const stream::T
    const block::MD
    const list::List
    indent::Int
    blank::Bool
end

function addlines!(content::IO, item::ItemContainer)
    stream, list = item.stream, item.list
    item.blank = false
    while !eof(stream)
        if blankline(stream)
            println(content)
            item.blank = true
        elseif (line = readindented(stream, item.indent)) !== nothing
            list.loose |= item.blank
            item.blank = false
            write(content, line)
        else
            break
        end
    end
end

@breaking true ->
function list(stream::IO, block::MD)
    withstream(stream) do
        m = matchstart(stream, NUM_OR_BULLETS; eat = false)
        isnothing(m) && return false
        # Calculate the starting number and regex to use for bullet matching.
        initial, regex =
            if m.captures[3] === nothing
                # An unordered list. Use `-1` to flag the list as unordered.
                -1, BULLETS
            elseif m.captures[3] == "."
                # An ordered list with `1. ` style numbering.
                Base.parse(Int, something(m.captures[2])), r"^ {0,3}([0-9]{1,9})\.([ \t]|$)"
            elseif m.captures[3] == ")"
                # An ordered list with `1) ` style numbering.
                Base.parse(Int, something(m.captures[2])), r"^ {0,3}([0-9]{1,9})\)([ \t]|$)"
            else
                # Failed to match any list marker. This branch shouldn't actually be needed
                # since the `NUM_OR_BULLETS` regex should cover this, but we include it
                # simply for thoroughness.
                return false
            end

        # Initialise the empty list object: either ordered or unordered.
        list = List(initial)
        push!(block, list)

        item = ItemContainer(stream, block, list, 0, false)
        while block[end] === list # Else a block that ends the list has been parsed as well.
            matched = matchstart(stream, regex; eat = false)
            if matched === nothing || (initial < 0 && matched.captures[1] != m.captures[1])
                # Unindented text, or a different bullet character, meaning we have
                # left the current list.
                break
            end
            marker = rstrip(matched.match)
            skip(stream, ncodeunits(marker)) # list markers are ASCII-only
            list.loose |= item.blank
            # The text starts one space after the marker, also if it starts in the next line.
            item.indent = ncodeunits(marker) + 1
            line = readindented(stream, 1; column = ncodeunits(marker))
            # There may be nothing after the marker of an empty item.
            push!(list.items, parsecontent(item, config(block), line === nothing ? readline(stream, keep=true) : line))
        end
        return true
    end
end

# ––––––––––––––
# HorizontalRule
# ––––––––––––––

mutable struct HorizontalRule <: MarkdownElement
end

@breaking true ->
function horizontalrule(stream::IO, block::MD)
   withstream(stream) do
       eatindent(stream) || return false
       eof(stream) && return false
       rule = read(stream, Char)
       rule in "*-_" || return false
       n = 1
       for char in readeach(stream, Char)
           char == '\n' && break
           char in whitespace && continue
           char == rule || return false
           n += 1
       end
       is_hr = n ≥ 3
       is_hr && push!(block, HorizontalRule())
       return is_hr
   end
end


# ––––––––––
# HTML
# ––––––––––

mutable struct HTMLBlock <: MarkdownElement
    content::Vector{String}
end

HTMLBlock() = HTMLBlock(String[])

# spaces, tabs, and up to one line ending
const SPACES = "(?:[ \t]*(?:[ \t\n])[ \t]*)"

# An unquoted attribute value is a nonempty string of characters not including
# spaces, tabs, line endings, ", ', =, <, >, or `.
const UNQUOTED_ATTRIBUTE_VALUE = "[^ \t\n\"'=<>`]+"

# A single-quoted attribute value consists of ', zero or more characters not
# including ', and a final '.
const SINGLE_QUOTED_ATTRIBUTE_VALUE = "'[^']*'"

# A double-quoted attribute value consists of ", zero or more characters not
# including ", and a final ".
const DOUBLE_QUOTED_ATTRIBUTE_VALUE = "\"[^\"]*\""

# An attribute value consists of an unquoted attribute value, a single-quoted
# attribute value, or a double-quoted attribute value.
const ATTRIBUTE_VALUE = "(?:(?:$UNQUOTED_ATTRIBUTE_VALUE)|(?:$SINGLE_QUOTED_ATTRIBUTE_VALUE)|(?:$DOUBLE_QUOTED_ATTRIBUTE_VALUE))"
const ATTRIBUTE_VALUE_REGEX = Regex("^$ATTRIBUTE_VALUE")

# An attribute value specification consists of optional spaces, tabs, and up
# to one line ending, a = character, optional spaces, tabs, and up to one line
# ending, and an attribute value.
const ATTRIBUTE_VALUE_SPEC = "$SPACES?=$SPACES?$ATTRIBUTE_VALUE"

# An attribute name consists of an ASCII letter, _, or :, followed by zero or
# more ASCII letters, digits, _, ., :, or -. (Note: This is the XML
# specification restricted to ASCII. HTML5 is laxer.)
const ATTRIBUTE_NAME = "[a-zA-Z_:][a-zA-Z0-9_.:-]*"
const ATTRIBUTE_NAME_REGEX = Regex("^$ATTRIBUTE_NAME")

# An attribute consists of spaces, tabs, and up to one line ending, an
# attribute name, and an optional attribute value specification.
const ATTRIBUTE = "$SPACES$ATTRIBUTE_NAME(?:$ATTRIBUTE_VALUE_SPEC)?"

# A tag name consists of an ASCII letter followed by zero or more ASCII
# letters, digits, or hyphens (-).
const TAG_NAME = "[a-zA-Z][a-zA-Z0-9-]*"
const TAG_NAME_REGEX = Regex("^$TAG_NAME")

# An open tag consists of a < character, a tag name, zero or more attributes,
# optional spaces, tabs, and up to one line ending, an optional / character,
# and a > character.
const OPEN_TAG = "<($TAG_NAME)((?:$ATTRIBUTE)*)$SPACES?/?>"

# A closing tag consists of the string </, a tag name, optional spaces, tabs,
# and up to one line ending, and the character >.
const CLOSING_TAG = "</$TAG_NAME$SPACES?>"

# Regex for the HTML block start condition of type 7
const TYPE_7_REGEX = Regex("^(?:(?:$OPEN_TAG)|(?:$CLOSING_TAG))[ \t]*\$")

# Tag names allowed as tag names for type 6 HTML blocks
const TYPE_6_TAGNAMES = "address|article|aside|base|basefont|blockquote|body|caption|center|col|colgroup|dd|details|dialog|dir|div|dl|dt|fieldset|figcaption|figure|footer|form|frame|frameset|h1|h2|h3|h4|h5|h6|head|header|hr|html|iframe|legend|li|link|main|menu|menuitem|nav|noframes|ol|optgroup|option|p|param|search|section|summary|table|tbody|td|tfoot|th|thead|title|tr|track|ul"

# Regex for the HTML block start condition of type 6
const TYPE_6_REGEX = Regex("^<(?:$TYPE_6_TAGNAMES)(?:[ \t>]|/>|\$)", "i")

# Regex for a the HTML block start condition of type 1
const TYPE_1_REGEX = r"^<(?:pre|script|style|textarea)(?:[ \t>]|$)"i


# All types of HTML blocks except type 7 may interrupt a paragraph.
@breaking true ->
function html_block(stream::IO, block::MD)
    withstream(stream) do
        pos = position(stream)

        eatindent(stream) || return false
        startswith(stream, "<"; eat=false) || return false

        # CommonMark defines seven start/end conditions, we handle type 1-6 here
        if startswith(stream, TYPE_1_REGEX)
            endcond = r"</(?:pre|script|style|textarea)>"i
        elseif startswith(stream, "<!--")
            endcond = "-->"
        elseif startswith(stream, "<?")
            endcond = "?>"
        elseif startswith(stream, r"^<![a-zA-Z]")
            endcond = ">"
        elseif startswith(stream, "<![CDATA[")
            endcond = "]]>"
        elseif startswith(stream, TYPE_6_REGEX)
            # line is followed by a blank line
            endcond = nothing
        else
            return false
        end

        html = HTMLBlock()

        # return to start, and read line by line
        seek(stream, pos)
        if endcond === nothing
            while !eof(stream)
                line = readline(stream)
                all(in(whitespace), line) && break
                push!(html.content, line)
            end
        else
            while !eof(stream)
                line = readline(stream)
                push!(html.content, line)
                contains(line, endcond) && break
            end
        end
        push!(block, html)
        return true
    end
end

# Blocks of type 7 may not interrupt a paragraph.
function html_block_type7(stream::IO, block::MD)
    withstream(stream) do
        pos = position(stream)

        eatindent(stream) || return false
        startswith(stream, TYPE_7_REGEX) || return false

        html = HTMLBlock()

        # return to start, and read line by line
        seek(stream, pos)
        while !eof(stream)
            line = readline(stream)
            all(in(whitespace), line) && break
            push!(html.content, line)
        end
        push!(block, html)
        return true
    end
end
