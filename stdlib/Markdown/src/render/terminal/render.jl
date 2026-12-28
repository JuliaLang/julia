# This file is a part of Julia. License is MIT: https://julialang.org/license

include("formatting.jl")

cols(io) = displaysize(io)[2]

function term(io::IO, content::Vector, cols)
    isempty(content) && return
    for i in firstindex(content):lastindex(content)-1
        term(io, content[i], cols)
        print(io, '\n', '\n')
    end
    term(io, content[end], cols)
end

function term(io::IO, md::MD, columns = cols(io))
    md = insert_hlines(md)
    return term(io, md.content, columns)
end

function term(io::IO, md::Paragraph, columns)
    lines = wraplines(annotprint(terminline, md.content), columns-2margin)
    for (i, line) in enumerate(lines)
        print(io, ' '^margin, line)
        i < length(lines) && println(io)
    end
end

function term(io::IO, md::HTMLBlock, _)
    for line in md.content[1:end-1]
        println(io, line)
    end
    print(io, md.content[end])
end

function term(io::IO, md::BlockQuote, columns)
    content = annotprint(term, md.content, columns - 10)
    lines = wraplines(rstrip(content), columns - 10)
    for (i, line) in enumerate(lines)
        print(io, ' '^margin, '│', line)
        i < length(lines) && println(io)
    end
end

function term(io::IO, md::Admonition, columns)
    accent = if md.category == "danger"
        :error
    elseif md.category in ("info", "note")
        :info
    elseif md.category in ("warning", "tip")
        Symbol(md.category)
    elseif md.category == "compat"
        :bright_cyan
    elseif md.category == "todo"
        :magenta
    else
        :default
    end
    title = if isempty(md.title) md.category else md.title end
    print(io, ' '^margin, styled"{$accent,markdown_admonition:│ $title}",
          '\n', ' '^margin, styled"{$accent,markdown_admonition:│}", '\n')
    content = annotprint(term, md.content, columns - 10)
    lines = split(rstrip(content), '\n')
    for (i, line) in enumerate(lines)
        print(io, ' '^margin, styled"{$accent,markdown_admonition:│}", line)
        i < length(lines) && println(io)
    end
end

function term(io::IO, f::Footnote, columns)
    print(io, ' '^margin, "│ ")
    print(io, styled"{markdown_footnote:[^$(f.id)]}")
    println(io, '\n', ' '^margin, '│')
    content = annotprint(term, f.text, columns - 10)
    lines = split(rstrip(content), '\n')
    for (i, line) in enumerate(lines)
        print(io, ' '^margin, '│', line)
        i < length(lines) && println(io)
    end
end

const _bullets = ("• ", "– ", "▪ ")

function term(io::IO, md::List, columns, depth::Int = 1)
    dterm(io, md, columns, _depth)      = term(io, md, columns)
    dterm(io, md::List, columns, depth) = term(io, md, columns, depth)

    function make_list_marker(i::Int)
        if isordered(md)
            string(lpad(i + md.ordered - 1, ndigits(length(md.items) + md.ordered - 1)), ". ")
        elseif depth == 1
            first(_bullets)
        else
            _bullets[2 + mod(depth, length(_bullets) - 1)]
        end
    end

    # adjust column count to ensure word wrap works correctly; the last
    # label will be the widest (for ordered lists; for unordered lists they
    # are all the same anyway)
    columns -= length(make_list_marker(length(md.items)))

    for (i, point) in enumerate(md.items)
        list_marker = make_list_marker(i)
        print(io, ' '^margin, styled"{markdown_list:$list_marker}")
        buf = AnnotatedIOBuffer()
        if point isa Vector && !isempty(point)
            for i in firstindex(point):lastindex(point)-1
                dterm(buf, point[i], columns, depth + 1)
                println(buf)
                (!(point[i+1] isa List) || point[i+1].loose) && println(buf)
            end
            dterm(buf, point[end], columns, depth + 1)
        else
            dterm(buf, point, columns, depth + 1)
        end
        content = read(seekstart(buf), AnnotatedString)
        lines = split(rstrip(content), '\n')
        # Other Unicode spaces, such as U+00A0, belong to the text and not to its indentation
        common_indent = minimum(
            (sum((1 for _ in Iterators.takewhile(in(whitespace), line)), init=0)
             for line in Iterators.filter(!isempty, lines)),
            init=if isempty(lines) 0 else length(first(lines)) end)
        for (l, line) in enumerate(lines)
            l > 1 && print(io, ' '^(margin + length(list_marker)))
            !isempty(line) && print(io, line[common_indent+1:end])
            l < length(lines) && println(io)
        end
        i < length(md.items) && print(io, '\n'^(1 + md.loose))
    end
end

const _header_underlines = collect("≡=–-⋅ ")
# TODO settle on another option with unicode e.g. "≡=≃–∼⋅" ?

function term(io::AnnotIO, md::Header{l}, columns) where l
    face = Symbol("markdown_h$l")
    underline = _header_underlines[l]
    pre = ' '^margin
    line_width = with_output_annotations(io, :face => face) do io
        headline = annotprint(terminline, md.text)
        lines = wraplines(headline, columns - 4margin)
        for (i, line) in enumerate(lines)
            print(io, pre, line)
            i < length(lines) && println(io)
        end
        if length(lines) == 1
            return min(textwidth(lines[end]), columns)
        elseif length(lines) > 1
            return max(textwidth(lines[end]), div(columns, 3)+length(pre))
        else
            return 0
        end
    end
    header_width = max(0, line_width)
    if underline != ' ' && header_width > 0
        print(io, '\n', ' '^(margin))
        with_output_annotations(io -> print(io, underline^header_width), io, :face => face)
    end
end

function term(io::IO, md::Code, _)
    code = if md.language == "julia"
        hl = AnnotatedString(md.code)
        StyledStrings.face!(hl, :markdown_code)
        highlight!(hl)
    elseif md.language == "julia-repl" || Base.startswith(md.language, "jldoctest")
        hl = AnnotatedString(md.code)
        StyledStrings.face!(hl, :markdown_code)
        for (; match) in eachmatch(r"(?:^|\n)julia>", hl)
            StyledStrings.face!(match, :markdown_julia_prompt)
            afterprompt = match.offset + ncodeunits(match) + 1
            _, exprend = Meta.parse(md.code, afterprompt, raise = false)
            highlight!(hl[afterprompt:prevind(md.code, exprend)])
            if (nextspace = findnext(' ', md.code, exprend)) |> !isnothing
                nextword = hl[exprend:prevind(hl, nextspace)]
                if String(nextword) == "ERROR:"
                    StyledStrings.face!(nextword, :error)
                end
            end
        end
        hl
    elseif md.language == "styled"
        styled(md.code)::AnnotatedString{String}
    else
        styled"{markdown_code:$(md.code)}"
    end
    lines = split(code, '\n')
    for (i, line) in enumerate(lines)
        print(io, ' '^margin, line)
        i < length(lines) && println(io)
    end
end

function term(io::IO, tex::LaTeX, _)
    print(io, ' '^margin, styled"{markdown_latex:$(tex.formula)}")
end

term(::IO, ::LineBreak, _) = nothing # line breaks already printed between subsequent elements

function term(io::IO, ::HorizontalRule, columns)
    print(io, ' '^margin, styled"{markdown_hrule:$('─'^(columns - 2margin))}")
end

# Some elements only have a method for an `AnnotIO`. An element without any method, such as an
# inline element that stands alone, is shown like other objects.
function term(io::IO, md::MarkdownElement, columns)
    io isa AnnotIO && return show(io, MIME"text/plain"(), md)
    a = IOContext(AnnotatedIOBuffer(), io)
    term(a, md, columns)
    print(io, read(seekstart(a.io), AnnotatedString))
end

term(io::IO, x, _) = show(io, MIME"text/plain"(), x)

# Inline Content

terminline(io::IO, content...) = terminline(io, collect(content))

function terminline(io::IO, content::Vector)
    for md in content
        terminline(io, md)
    end
end

function terminline(io::IO, md::AbstractString)
    print(io, replace(md, r"[ \t\n]+" => ' '))
end

function terminline(io::AnnotIO, md::Bold)
    with_output_annotations(io -> terminline(io, md.text), io, :face => :bold)
end

function terminline(io::AnnotIO, md::Italic)
    with_output_annotations(io -> terminline(io, md.text), io, :face => :italic)
end

function terminline(io::AnnotIO, md::Strikethrough)
    with_output_annotations(io -> terminline(io, md.text), io, :face => :strikethrough)
end

function terminline(io::IO, ::LineBreak)
    println(io)
end

function terminline(io::IO, md::Image)
    terminline(io, "(Image: $(md.alt))")
end

function terminline(io::IO, f::Footnote)
    print(io, styled"{markdown_footnote:[^$(f.id)]}")
end

function terminline(io::AnnotIO, md::Link)
    if occursin(r"^(https?|file)://", md.url)
        with_output_annotations(io -> terminline(io, md.text), io,
                                :face => :markdown_link, :link => md.url)
    else
        # Nothing to click on (a cross-reference such as `@ref`, a relative path, ...),
        # so the text should not look like a link.
        terminline(io, md.text)
        # There is no hyperlink that leads to the target, so print it
        _has_hidden_target(md) && terminline(io, " ($(md.url))")
    end
end

# Whether the text of a link does not tell its target. Documenter's `@ref`, `@id` etc. are not
# targets, and the text of an autolink, such as `<me@example.org>`, is the target.
function _has_hidden_target(md::Link)
    (isempty(md.url) || Base.startswith(md.url, '@')) && return false
    length(md.text) == 1 || return true
    text = md.text[1]
    return !(text isa String && (text == md.url || "mailto:" * text == md.url))
end

function terminline(io::IO, code::Code)
    body = if code.language == "styled"
        styled(code.code)
    else
        code.code
    end
    print(io, styled"{markdown_inlinecode:$body}")
end

function terminline(io::IO, tex::LaTeX)
    print(io, styled"{markdown_latex:$(tex.formula)}")
end

terminline(io::IO, md::HTMLInline) = print(io, md.content)

# As for `term`; here, most block elements have no method
function terminline(io::IO, md::MarkdownElement)
    io isa AnnotIO && return show(io, MIME"text/plain"(), md)
    a = IOContext(AnnotatedIOBuffer(), io)
    terminline(a, md)
    print(io, read(seekstart(a.io), AnnotatedString))
end

terminline(io::IO, x) = show(io, MIME"text/plain"(), x)

# Show in terminal
Base.show(io::IO, ::MIME"text/plain", md::MD) = (term(io, md); nothing)
