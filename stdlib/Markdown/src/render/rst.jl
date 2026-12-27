# This file is a part of Julia. License is MIT: https://julialang.org/license

rst(x) = sprint(rst, x)

function rst(io::IO, content::Vector)
    isempty(content) && return
    for md in content[1:end-1]
        rst(io, md)
        println(io)
    end
    rst(io, content[end])
end

rst(io::IO, md::MD) = rst(io, md.content)

function rst(io::IO, header::Header{l}) where l
    s = sprint(rstinline, header.text; context=io)
    println(io, s)
    println(io, string("*=-~:.^"[l])^length(s))
    println(io)
end

function rst(io::IO, code::Code)
    if code.language == "jldoctest"
        println(io, ".. doctest::\n")
    elseif code.language in ("", "julia", "julia-repl")
        println(io, ".. code-block:: julia\n")
    elseif code.language == "rst"
    elseif code.language == "styled"
        code = Code("", String(styled(code.code)))
        println(io, "::\n")
    else
        println(io, "::\n")
    end
    for l in eachsplit(code.code, '\n')
        println(io, "    ", l)
    end
end

function rst(io::IO, p::Paragraph)
    rstinline(io, p.content)
    println(io)
end

function rst(io::IO, list::List)
    for (i, item) in enumerate(list.items)
        list_marker = isordered(list) ? "$(i + list.ordered - 1). " : "* "
        print(io, list_marker)
        lines = split(rstrip(sprint(rst, item; context=io)), '\n')
        for (n, line) in enumerate(lines)
            print(io, (n == 1 || isempty(line)) ? "" : " "^length(list_marker), line)
            n < length(lines) && println(io)
        end
        println(io)
    end
end

function rst(io::IO, q::BlockQuote)
    s = sprint(rst, q.content; context=io)
    for line in split(rstrip(s), "\n")
        println(io, "    ", line)
    end
    println(io)
end

function rst(io::IO, f::Footnote)
    print(io, ".. [", f.id, "]")
    s = sprint(rst, f.text; context=io)
    lines = split(rstrip(s), "\n")
    # Single line footnotes are printed on the same line as their label
    # rather than taking up an additional line.
    if length(lines) == 1
        println(io, " ", lines[1])
    else
        println(io)
        for line in lines
            println(io, isempty(line) ? "" : "   ", rstrip(line))
        end
        println(io)
    end
end

function rst(io::IO, md::Admonition)
    s = sprint(rst, md.content; context=io)
    title = md.title == uppercasefirst(md.category) ? "" : md.title
    println(io, ".. ", md.category, "::", isempty(title) ? "" : " $title")
    for line in split(rstrip(s), "\n")
        println(io, isempty(line) ? "" : "   ", line)
    end
    println(io)
end

function rst(io::IO, md::HTMLBlock)
    for line in md.content
        println(io, line)
    end
end

function rst(io::IO, ::HorizontalRule)
    println(io, "-" ^ 5)
end

function rst(io::IO, l::LaTeX)
    println(io, ".. math::\n")
    for line in eachsplit(l.formula, '\n')
        println(io, "    ", line)
    end
end

function rst(io::IO, x)
    m = MIME"text/rst"()
    showable(m, x) && return show(io, m, x)
    s = sprint(show, MIME"text/plain"(), x; context=io)
    # a literal block keeps the lines
    rst(io, '\n' in s ? Code("text", s) : Paragraph(Any[x]))
end

# Inline elements

rstinline(x) = sprint(rstinline, x)

function rstinline(io::IO, md...)
    wasCode = false
    for el in md
        wasCode && isa(el, AbstractString) && !Base.startswith(el, " ") && print(io, "\\ ")
        wasCode = isa(el, Code) || isa(el, LaTeX) || isa(el, Link)
        rstinline(io, el)
    end
end

rstinline(io::IO, md::Vector) = !isempty(md) && rstinline(io, md...)

function rstinline(io::IO, md::Link)
    if occursin(r":(func|obj|ref|exc|class|const|data):`\.*", md.url)
        rstinline(io, md.url)
    else
        rstinline(io, "`", md.text, " <", md.url, ">`_")
    end
end

rstinline(io::IO, f::Footnote) = print(io, "[", f.id, "]_")

rstescape(s) = replace(s, "\\" => "\\\\")

rstinline(io::IO, s::AbstractString) = print(io, rstescape(s))

rstinline(io::IO, md::Bold) = rstinline(io, "**", md.text, "**")

rstinline(io::IO, md::Italic) = rstinline(io, "*", md.text, "*")

# reStructuredText has no built-in strikethrough markup, so approximate it with literal
# `~~`, using escaped spaces so that any markup nested directly inside is still recognized
function rstinline(io::IO, md::Strikethrough)
    print(io, "~~\\ ")
    rstinline(io, md.text)
    print(io, "\\ ~~")
end

rstinline(io::IO, md::Code) = print(io, "``", md.code, "``")

rstinline(io::IO, ::LineBreak) = println(io)

rstinline(io::IO, md::HTMLInline) = print(io, md.content)

rstinline(io::IO, l::LaTeX) = print(io, ":math:`", l.formula, "`")

rstinline(io::IO, ::Image) = throw(ArgumentError("images are not supported in rst output"))

function rstinline(io::IO, x)
    m = MIME"text/rst"()
    showable(m, x) && return show(io, m, x)
    s = strip(sprint(show, MIME"text/plain"(), x; context=io))
    s = replace(s, r"\s*\n\s*" => " ")
    # also escape the start of a comment, list or other block, and a final `::`
    print(io, replace(s, r"^[^\w\s]|^\w+[.)](?=\s|$)|[\\*`|_]|(?<=:):$" => s"\\\0"))
end

# show

Base.show(io::IO, ::MIME"text/rst", md::MD) = rst(io, md)
