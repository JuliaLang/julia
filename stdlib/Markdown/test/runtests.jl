# This file is a part of Julia. License is MIT: https://julialang.org/license

using Markdown, StyledStrings, Test
import Markdown: Bold, Code, Footnote, Header, Italic, LaTeX, LineBreak, MD, Paragraph,
    Strikethrough, Table
import Base: show

# Some tests compare the escape sequences of the default faces, so undo the user's
# customisations. They would otherwise be loaded at the first styled output.
StyledStrings.load_customisations!()
StyledStrings.resetfaces!()

@test isempty(Test.detect_closure_boxes(Markdown))

# Basics
# Equality is checked by making sure the HTML output is
# the same – the structure itself may be different.
@testset "basics" begin
    @test md"foo" == MD(Paragraph("foo"))
    @test md"foo *bar* baz" == MD(Paragraph(["foo ", Italic("bar"), " baz"]))
    @test md"foo _bar_ baz" == MD(Paragraph(["foo ", Italic("bar"), " baz"]))
    @test md"foo **bar** baz" == MD(Paragraph(["foo ", Bold("bar"), " baz"]))
    @test md"foo __bar__ baz" == MD(Paragraph(["foo ", Bold("bar"), " baz"]))
    @test md"foo ~bar~ baz" == MD(Paragraph(["foo ", Strikethrough("bar"), " baz"]))
    @test md"foo ~~bar~~ baz" == MD(Paragraph(["foo ", Strikethrough("bar"), " baz"]))
    @test md"""foo
    bar""" == MD(Paragraph(["foo\nbar"]))
    @test md"""foo\
    bar""" == MD(Paragraph(["foo", LineBreak(), "bar"]))

    @test md"#no title" == MD(Paragraph(["#no title"]))
    @test md"# title" == MD(Header{1}("title"))
    @test md"""
      #
      empty
      """ == MD(Header{1}(""), Paragraph("empty"))
    @test md"## section" == MD(Header{2}("section"))
    @test md"# title *foo* `bar` **baz** ~~qux~~" ==
        MD(Header{1}(["title ", Italic("foo")," ",Code("bar")," ",Bold("baz")," ",Strikethrough("qux")]))
    @test md"""
    h1
    ===""" == md"# h1"
    @test md"""
    h2
       ---""" == md"## h2"

    @test md"**foo *bar* baz**" == MD(Paragraph(Bold(["foo ", Italic("bar"), " baz"])))
    @test md"*foo **bar** baz*" == MD(Paragraph(Italic(["foo ", Bold("bar"), " baz"])))

    @test MD(Header("x")) == md"# x"
    @test MD(Markdown.BlockQuote()) == md"> "
    let l = Markdown.List("a", "b")
        @test l.items == ["a", "b"]
        @test l.ordered == -1
    end
    mktemp() do path, io
        write(io, "# title")
        close(io)
        @test Markdown.parse_file(path) == md"# title"
    end
end

@testset "intraword emphasis" begin
    # `_` may not open or close emphasis from inside a word, so `snake_case`
    # names written in prose survive intact (CommonMark rules 2 and 6).
    @test md"call deliver_result and connect_to_peer here" ==
        MD(Paragraph("call deliver_result and connect_to_peer here"))
    @test md"foo_bar_" == MD(Paragraph("foo_bar_"))
    @test md"_foo_bar" == MD(Paragraph("_foo_bar"))
    @test md"5_6_78" == MD(Paragraph("5_6_78"))
    @test md"foo__bar__" == MD(Paragraph("foo__bar__"))
    @test md"__foo__bar" == MD(Paragraph("__foo__bar"))
    @test Markdown.parse("a_\"foo\"_") == MD(Paragraph("a_\"foo\"_"))
    # the character before the delimiter may be multi-byte
    @test md"пристаням_стремятся_" == MD(Paragraph("пристаням_стремятся_"))
    @test md"пристаням__стремятся__" == MD(Paragraph("пристаням__стремятся__"))

    # a run that cannot close is skipped rather than abandoning the scan
    @test md"_foo_bar_baz_" == MD(Paragraph(Italic("foo_bar_baz")))
    @test md"__foo__bar__baz__" == MD(Paragraph(Bold("foo__bar__baz")))

    # `*` has no such restriction
    @test md"foo*bar*" == MD(Paragraph(["foo", Italic("bar")]))
    @test md"foo**bar**" == MD(Paragraph(["foo", Bold("bar")]))

    # and the delimiters still pair when they aren't inside a word
    @test md"a _foo_ b" == MD(Paragraph(["a ", Italic("foo"), " b"]))
    @test md"a __foo__ b" == MD(Paragraph(["a ", Bold("foo"), " b"]))
end

@testset "fenced code blocks" begin

    @test md"""```julia
    foo
    ```
    """ == MD(Code("julia", "foo"))

    @test md"foo ``bar`` baz" == MD(Paragraph(["foo ", LaTeX("bar"), " baz"]))

    @test md"""
    ```math
    ...
    ```
    """ == MD(LaTeX("..."))

    code_in_code = md"""
    ````
    ```
    ````
    """
    @test code_in_code == MD(Code("```"))
    @test Markdown.plain(code_in_code) == "````\n```\n````\n"

    text = "Foo ```bar` ``baz`` ```\n"
    md = Markdown.parse(text)
    @test text == Markdown.plain(md)

    md = Markdown.parse("a ` ` b")
    @test md == MD(Paragraph(["a ", Code(""), " b"]))
    @test Markdown.parse(Markdown.plain(md)) == md

    @test md"""
    ````julia
    foo()
    ````""" == md"""
    ```julia
    foo()
    ```"""

    # both fences can be indented by up to three spaces, independently of each other
    for i in 0:3, j in 0:3, fence in ("```", "~~~~")
        text = """
            $(" "^i)$(fence)julia
            $(" "^i)a
            $(" "^i)  b
            $(" "^j)$fence
            """
        code = Code("julia", "a\n  b")
        @test Markdown.parse(text) == MD(code)
        @test Markdown.parse(chomp(text)) == MD(code)
        @test Markdown.parse("x\n" * text * "y\n\n```\nz\n```") ==
            MD([Paragraph("x"), code, Paragraph("y"), Code("z")])
    end
    # lines with less indentation than the opening fence
    @test Markdown.parse("  ```\na\n b\n   c\n  ```") == MD(Code("a\nb\n c"))
    @test Markdown.parse("  ```math\n  x\n  ```") == MD(LaTeX("x"))
    # indented fences that do not close the block
    @test Markdown.parse("```\n  ```julia\n  ````\n    ```\n```") ==
        MD(Code("  ```julia\n  ````\n    ```"))
    # `plain` puts a longer fence around those that would close the block
    for i in 0:4
        text = "a\n$(" "^i)```\nb"
        fence = i < 4 ? "````" : "```"
        @test Markdown.plain(Code(text)) == "$fence\n$text\n$fence\n"
        @test Markdown.parse("$fence\n$text\n$fence\n") == MD(Code(text))
    end
    # four spaces make an indented code block
    @test Markdown.parse("    ```\n    a\n    ```\n\nb\n\n```\nc\n```") ==
        MD([Code("```\na\n```"), Paragraph("b"), Code("c")])
end

@testset "linefeeds" begin
    @test isempty(Markdown.parse("\r"))
    @test Markdown.parse("hello\r") == MD(Paragraph(["hello"]))
    @test Markdown.parse("hello\r*julia*") == MD(Paragraph(Any["hello\n", Italic(Any["julia"])]))
    @test Markdown.parse("hello\r", flavor = :github) == MD(Paragraph(["hello"]))
    @test Markdown.parse("#\r") == MD(Header{1}(""))
end

@testset "whitespace at the end of the input" begin
    # a last line of only spaces and tabs is blank, also if it has no line end
    for blank in (" ", "    ", "\t", " \n  ")
        @test isempty(Markdown.parse(blank))
        for s in ("# a\n", "a\n\n", "```\na\n```\n", "---\n", "    a\n")
            @test Markdown.parse(s * blank) == Markdown.parse(s)
        end
    end
    @test md"""
        # a
          """ == MD(Header{1}("a"))
    # nested content
    @test Markdown.parse("-    ") == Markdown.parse("-")
    @test Markdown.parse("> # a\n>   ") == Markdown.parse("> # a")
    @test Markdown.parse("!!! note\n    # a\n      ") == Markdown.parse("!!! note\n    # a")
    # the indentation of a line with text is kept
    @test Markdown.parse("# a\n \n     b") == MD(Header{1}("a"), Code(" b"))
end

@testset "footnotes" begin
    @test md"A footnote [^foo]." == MD(Paragraph(["A footnote ", Footnote("foo", nothing), "."]))

    @test md"[^foo]: footnote" == MD([Footnote("foo", Any[Paragraph(Any["footnote"])])])

    text =
    """
    A paragraph with some footnotes,[^1] and another.[^note]

    [^1]: Footnote text for the first.

    [^note]: A longer footnote:

        Indented paragraphs are part of the footnote.

            some.code

        And *another* paragraph.

    \tAnd a third paragraph indented with a *tab*.

    This isn't part of the footnote.
    """
    md = Markdown.parse(text)
    @test length(md) == 4
    @test isa(md[1], Markdown.Paragraph)
    @test isa(md[2], Markdown.Footnote)
    @test isa(md[3], Markdown.Footnote)
    @test isa(md[4], Markdown.Paragraph)

    @test md[2].id == "1"
    @test md[3].id == "note"

    @test length(md[3].text) == 5

    expected =
            """
            A paragraph with some footnotes,[^1] and another.[^note]

            [^1]: Footnote text for the first.

            [^note]:
                A longer footnote:

                Indented paragraphs are part of the footnote.

                ```
                some.code
                ```

                And *another* paragraph.

                And a third paragraph indented with a *tab*.


            This isn't part of the footnote.
            """
    @test Markdown.plain(md) == expected

    expected =
            """
            A paragraph with some footnotes,[1]_ and another.[note]_

            .. [1] Footnote text for the first.

            .. [note]
               A longer footnote:

               Indented paragraphs are part of the footnote.

               .. code-block:: julia

                   some.code

               And *another* paragraph.

               And a third paragraph indented with a *tab*.


            This isn't part of the footnote.
            """
    @test Markdown.rst(md) == expected

    html = Markdown.html(md)
    @test occursin(",<a href=\"#footnote-1\" class=\"footnote\">[1]</a>", html)
    @test occursin(".<a href=\"#footnote-note\" class=\"footnote\">[note]</a>", html)
    @test occursin("<div class=\"footnote\" id=\"footnote-1\"><p class=\"footnote-title\">1</p>", html)
    @test occursin("<div class=\"footnote\" id=\"footnote-note\"><p class=\"footnote-title\">note</p>", html)

    latex = Markdown.latex(md)
    @test occursin(",\\footnotemark[1]", latex)
    @test occursin(".\\footnotemark[note]", latex)
    @test occursin("\n\\footnotetext[1]{Footnote text for", latex)
    @test occursin("\n\\footnotetext[note]{A longer footnote:\n", latex)

    # No blank line is needed between a paragraph and a footnote.
    for flavor in (:julia, :github, :common)
        footnotes = [Footnote("1", Any[Paragraph("One.")]),
                     Footnote("2", Any[Paragraph("Two."), Paragraph("Still two.")])]
        text = "Text,[^1] and more.[^2]\n[^1]: One.\n[^2]: Two.\n\n    Still two.\n"
        paragraph = Paragraph(["Text,", Footnote("1", nothing), " and more.", Footnote("2", nothing)])
        @test Markdown.parse(text; flavor) == MD([paragraph; footnotes])
        quoted = replace(text, r"^"m => "> ")
        @test Markdown.parse(quoted; flavor) == MD(Markdown.BlockQuote([paragraph; footnotes]))

        # A line that starts with a footnote reference is still part of the paragraph.
        @test Markdown.parse("Text\n[^1] and more."; flavor) ==
            MD(Paragraph(["Text\n", Footnote("1", nothing), " and more."]))
    end
end

@testset "lists" begin
    doc = md"""
    * one
    * two

    1. pirate
    2. ninja
    3. zombie"""
    @test typeof.(doc) == [Markdown.List, Markdown.List]
    @test doc[1].items[1][1].content[1] == "one"
    @test doc[1].items[2][1].content[1] == "two"
    @test doc[2].items[1][1].content[1] == "pirate"
    @test doc[2].items[2][1].content[1] == "ninja"
    @test doc[2].items[3][1].content[1] == "zombie"

    doc = Markdown.parse(
        """
        A paragraph...
        - one
        - two
           * three
           * four
        ... and more.

        Another paragraph.
        """
    )
    @test typeof.(doc) == [Markdown.Paragraph, Markdown.List, Markdown.Paragraph]

    @test length(doc[2].items) === 2
    @test doc[2].items[1][1].content[1] == "one"
    @test length(doc[2].items[2]) == 2
    @test doc[2].items[2][1].content[1] == "two"

    @test isa(doc[2].items[2][2], Markdown.List)
    @test length(doc[2].items[2][2].items) === 2
    @test doc[2].items[2][2].items[1][1].content[1] == "three"
    @test doc[2].items[2][2].items[2][1].content[1] == "four\n... and more."

    @test Markdown.parse("12345678901234567890. item")[1] isa Markdown.Paragraph
end

@testset "Links" begin
    @test md"Foo [bar]" == MD(Paragraph("Foo [bar]"))
    @test md"Foo [bar](baz)" != MD(Paragraph("Foo [bar](baz)"))
    @test md"Foo \[bar](baz)" == MD(Paragraph("Foo [bar](baz)"))
end

@testset "Basic plain (markdown) output" begin
    @test md"foo" |> Markdown.plain == "foo\n"
    @test md"foo *bar* baz" |> Markdown.plain == "foo *bar* baz\n"
    @test md"# title" |> Markdown.plain == "# title\n"
    @test md"## section" |> Markdown.plain == "## section\n"
    @test md"## section `foo`" |> Markdown.plain == "## section `foo`\n"
    @test md"""Hello

    ---
    World""" |> Markdown.plain == "Hello\n\n---\n\nWorld\n"
    @test md"[*a*](b)" |> Markdown.plain == "[*a*](b)\n"
    @test md"~~a~~" |> Markdown.plain == "~~a~~\n"
    @test md"""
    > foo
    >
    >   * bar
    >
    > ```
    > baz
    > ```""" |> Markdown.plain == """
    > foo
    >
    >   * bar
    >
    > ```
    > baz
    > ```

    """
end

@testset "Terminal (markdown) output" begin
    # multiple whitespace is ignored
    @test sprint(Markdown.term, md"a  b") == "  a b"
    @test sprint(Markdown.term, md"[x](https://julialang.org)") == "  x"
    @test sprint(Markdown.term, md"[x](@ref)") == "  x"
    @test sprint(Markdown.term, md"[x](@ref something)") == "  x"
    @test sprint(Markdown.term, md"![x](https://julialang.org)") == "  (Image: x)"

    # only links that can be clicked are styled as links (#61179)
    ansi(s) = sprint(Markdown.term, Markdown.parse(s); context = :color => true)
    @test occursin("\e]8;;https://julialang.org\e\\", ansi("[x](https://julialang.org)"))
    @test ansi("[x](https://julialang.org)") != ansi("x")
    for (url, shown) in ("@ref" => "", "@ref something" => "", "@id something" => "",
                         "../manual.md" => " (../manual.md)", "#section" => " (#section)")
        @test ansi("[x]($url)") == ansi("x$shown")
        @test ansi("a [`<`]($url) b") == ansi("a `<`$shown b")
        @test ansi("# [x]($url)") == ansi("# x$shown")
    end

    # the URL of a link that is not a terminal hyperlink is printed after its text
    for url in ("docs/notes.md", "#section", "mailto:me@example.org", "ftp://example.org/x")
        @test sprint(Markdown.term, Markdown.parse("a [*x* y]($url).")) == "  a x y ($url)."
        color = sprint(Markdown.term, Markdown.parse("a [x]($url)."); context = :color => true)
        @test endswith(color, " ($url).")
        @test !occursin("\e]8;", color)
    end
    color = sprint(Markdown.term, md"[x](https://julialang.org)"; context = :color => true)
    @test occursin("\e]8;;https://julialang.org\e\\", color)
    @test !occursin("(", color)
    # not if there is no URL, or if the text is the URL
    @test sprint(Markdown.term, md"[x]()") == "  x"
    @test sprint(Markdown.term, md"# [x](@id y)") == "  x\n  ≡"
    @test sprint(Markdown.term, md"<ftp://example.org/x>") == "  ftp://example.org/x"
    @test sprint(Markdown.term, md"<mailto:me@example.org>") == "  mailto:me@example.org"
    @test sprint(Markdown.term, md"<me@example.org>") == "  me@example.org"

    # math (LaTeX)
    @test sprint(Markdown.term, md"""
    ```math
    A = Q R
    ```
    """) == "  A = Q R"

    # enumeration is normalized
    doc = Markdown.parse(
        """
        1. a
        3. b
        """
    )
    @test occursin("1. ", sprint(Markdown.term, doc))
    @test occursin("2. ", sprint(Markdown.term, doc))
    @test !occursin("3. ", sprint(Markdown.term, doc))

    # Testing margin when printing Tables to the terminal.
    @test sprint(Markdown.term, md"""
    | R |
    |---|
    | L |
    """) == "  R\n  –\n  L"

    @test sprint(Markdown.term, md"""
    !!! note "Tables in admonitions"

        | R |
        |---|
        | L |
    """) == "  │ Tables in admonitions\n  │\n  │  R\n  │  –\n  │  L"

    for (input, output) in (
        "<div>\na\n</div>"                    => "<div>\na\n</div>",
        "a[^1]\n\n[^1]: note text\n"          => "  a[^1]\n\n  │ [^1]\n  │\n  │  note\n  │  text",
        "a\n\n---\n\nb"                       => "  a\n\n  ────────────────\n\n  b",
        "a ``x^2`` b"                         => "  a x^2 b",
        "a <span>x</span> b"                  => "  a <span>x</span> b",
        "```styled\n{red:hi}\n```"            => "  hi",
        "# aaaa bbbb cccc dddd eeee ffff"     => "  aaaa bbbb\n  cccc dddd\n  eeee ffff\n  ≡≡≡≡≡≡≡≡≡",
        )
        @test sprint(Markdown.term, Markdown.parse(input), 20) == output
    end
    @test sprint(Markdown.term, MD(Paragraph([Code("styled", "{red:hi}")]))) == "  hi"
    @test sprint(Markdown.terminline, "a", "b") == "ab"
    # each admonition category has its own colour, apart from info and note
    categories = ("danger", "info", "warning", "tip", "compat", "todo", "other")
    outs = map(categories) do c
        out = sprint(Markdown.term, Markdown.parse("!!! $c\n    body\n"); context = :color => true)
        @test endswith(replace(out, r"\e\[[0-9;]*m" => ""), "│ $(titlecase(c))\n  │\n  │  body")
        out
    end
    @test allunique(outs)

    # invalid UTF-8 is laid out like valid text, and its bytes are not changed
    for input in ("- a é", "1. é\n   - é", "> a é", "    é", "```\né\n```",
                  "!!! note\n    a é", "[^1]: a é")
        @test sprint(Markdown.term, Markdown.parse(replace(input, "é" => "\xe9"))) ==
            replace(sprint(Markdown.term, Markdown.parse(input)), "é" => "\xe9")
    end
end

@testset "Issue #38275" begin
    function test_list_wrap(str, lenmin, lenmax)
        strs = rstrip.(split(str, '\n'))
        l = length.(strs)
        for i = 1:length(l)-1
            if l[i] != 0 && l[i+1] != 0    # the next line isn't blank, so this line should be "full"
                lenmin <= l[i] <= lenmax || return false
            else
                l[i] <= lenmax || return false   # this line isn't too long (but there is no min)
            end
        end

        # Check consistent indentation
        # First, locate the list labels ends (position of bullet, or the "." at
        # the end of a numeric label
        labelends = findfirst.((r"[.•–▪] ",), strs)
        # sanity checks: label end locations must be either equal or separated by at least one char
        sorted_labels = unique(sort(filter(!isnothing, labelends)))
        for i in 1:length(sorted_labels)-1
            first(sorted_labels[i]) + 1 < first(sorted_labels[i+1]) || return false
        end

        # next check that after each label / bullet the following lines have the right indent
        k = first(labelends[1])+1
        rex = Regex('^' * " "^k * "\\w")
        for (i, le) in enumerate(labelends)
            if le === nothing
                # every unlabeled line is indented to text in labeled lines
                (isempty(strs[i]) || match(rex, strs[i]) !== nothing) || return false
            else
                # determine indent for following lines
                k = first(le)+1
                rex = Regex('^' * " "^k * "\\w")
            end
        end
        return true
    end

    doc = md"""
    1. a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

       - a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

         - a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

           999. a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

           1000. a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

       - a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij

    2. a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij a bc def ghij
    """
    str = sprint(Markdown.term, doc, 50)
    @test test_list_wrap(str, 40, 50)
    str = sprint(Markdown.term, doc, 60)
    @test test_list_wrap(str, 50, 60)
    str = sprint(Markdown.term, doc, 80)
    @test test_list_wrap(str, 70, 80)
end

@testset "HTML output" begin
    @test md"foo *bar* baz" |> html == "<p>foo <em>bar</em> baz</p>\n"
    @test md"something ***" |> html == "<p>something ***</p>\n"
    @test md"# h1## " |> html == "<h1>h1##</h1>\n"
    @test md"## h2 ### " |> html == "<h2>h2</h2>\n"
    @test md"###### h6" |> html == "<h6>h6</h6>\n"
    @test md"####### h7" |> html == "<p>####### h7</p>\n"
    @test md"   >" |> html == "<blockquote>\n</blockquote>\n"
    @test md"1. Hello" |> html == "<ol>\n<li>Hello</li>\n</ol>\n"
    @test md"* World" |> html == "<ul>\n<li>World</li>\n</ul>\n"
    @test md"# title *blah*" |> html == "<h1>title <em>blah</em></h1>\n"
    @test md"## title *blah*" |> html == "<h2>title <em>blah</em></h2>\n"
    @test md"<https://julialang.org>" |> html == """<p><a href="https://julialang.org">https://julialang.org</a></p>\n"""
    @test md"<mailto://a@example.com>" |> html == """<p><a href="mailto://a@example.com">mailto://a@example.com</a></p>\n"""
    @test md"<https://julialang.org/not a link>" |> html == "<p>&lt;https://julialang.org/not a link&gt;</p>\n"
    @test md"""<https://julialang.org/nota
            link>""" |> html == "<p>&lt;https://julialang.org/nota\nlink&gt;</p>\n"
    @test md"""Hello

    ---
    World""" |> html == "<p>Hello</p>\n<hr />\n<p>World</p>\n"
    @test md"`escape</code>`" |> html == "<p><code>escape&lt;/code&gt;</code></p>\n"

    @test md"""
        code1

        code2
    """ |> html == "<pre><code>code1\n\ncode2\n</code></pre>\n" # single code block

    # @test md"""
    # - Foo
    #  ---
    # - Bar""" |> html == "<ul>\n<li>Foo</li>\n</ul>\n<hr />\n<ul>\n<li>Bar</li>\n</ul>\n"
    @test md"""
    h1
    ===
    h2
    ---
    not
    == =""" |> html ==
    """
    <h1>h1</h1>
    <h2>h2</h2>
    <p>not
    == =</p>
    """

    @test html(Markdown.parse("```styled\n{red:hi}\n```")) == "<pre><code>hi\n</code></pre>\n"
    @test html(Markdown.MD(Markdown.Paragraph([Markdown.Code("styled", "{red:hi}")]))) ==
        "<p><code>hi</code></p>\n"
    @test Markdown.htmlesc(:a_b) == "a_b"
    @test sprint(Markdown.htmlesc, "<", :b) == "&lt;b"
    @test Markdown.encode_uri_component(:a) == "a"
    # existing percent escapes in URLs are kept, other unsafe characters are encoded
    @test md"[a](https://example.com/a%20b)" |> html ==
        "<p><a href=\"https://example.com/a%20b\">a</a></p>\n"
    @test md"![chart](plot%201.png)" |> html ==
        "<p><img src=\"plot%201.png\" alt=\"chart\" /></p>\n"
    @test md"<https://example.com/a%20b>" |> html ==
        "<p><a href=\"https://example.com/a%20b\">https://example.com/a%20b</a></p>\n"
    @test md"[a](https://example.com/ä)" |> html ==
        "<p><a href=\"https://example.com/%C3%A4\">a</a></p>\n"
    @test html(MD(Paragraph([Markdown.Link(["a"], "my url")]))) ==
        "<p><a href=\"my%20url\">a</a></p>\n"
    # line endings are normalised
    @test html(Markdown.parse("a\r\nb\rc")) == "<p>a\nb\nc</p>\n"
    # unterminated HTML comments, processing instructions, declarations and CDATA are text
    for s in ("<!-- b", "<? b", "<!X b", "<![CDATA[ b")
        @test html(Markdown.parse("a $s")) == "<p>a &lt;$(replace(s[2:end], "--" => "–"))</p>\n"
    end
    # objects that only show as PNG are inlined as data URIs
    struct PNGOnly end
    Base.show(io::IO, ::MIME"image/png", ::PNGOnly) = write(io, "png")
    @test html(Markdown.MD([PNGOnly()])) == "<img src=\"data:image/png;base64,cG5n\" />\n"
end

@testset "the 'book' example input" begin
    book = md"""
    # Title

    Some discussion

    > A quote

    ## Section *important*

    Some **bolded**

    - list1
    - list2
    """

    # Latex output
    @test latex(book) == "\\section{Title}\nSome discussion\n\n\\begin{quote}\nA quote\n\n\\end{quote}\n\\subsection{Section \\emph{important}}\nSome \\textbf{bolded}\n\n\\begin{itemize}\n\\item list1\n\n\n\\item list2\n\n\\end{itemize}\n"
    table = md"""
     a | b
    ---|---
     1 | 2
    """
    @test latex(table) ==
        "\\begin{tabular}\n{l | l}\na & b \\\\\n\\hline\n1 & 2 \\\\\n\\end{tabular}\n"
    @test latex(md"### Title") == "\\subsubsection{Title}\n"
    @test latex(md"#### Title") == "\\paragraph{Title}\n"
    @test latex(md"###### Title") == "\\subparagraph{Title}\n"
    @test latex(md"`a_b`") == "\\texttt{a\\_b}\n\n"
    @test latex(md"~~a_b~~") == "\\sout{a\\_b}\n\n"
    @test latex(md"[a_b](https://julialang.org/a_b)") == "\\href{https://julialang.org/a_b}{a\\_b}\n\n"
    @test latex(md"![a_b](c_d.png)") ==
        "\\begin{figure}\n\\centering\n\\includegraphics{c_d.png}\n\\caption{a\\_b}\n\\end{figure}\n\n\n"
    @test latex(Markdown.parse("```styled\n{red:hi}\n```")) == "\\begin{verbatim}\nhi\n\\end{verbatim}\n"
    @test Markdown.latexinline(Bold("a_b")) == "\\textbf{a\\_b}"

    # mime output
    @test sprint(show, "text/plain", book) ==
        """
          Title
          ≡≡≡≡≡

          Some discussion

          │  A quote

          Section important
          =================

          Some bolded

          • list1
          • list2
        """ |> chomp
    @test sprint(show, "text/plain", md"#") == "" # edge case of empty header
    @test sprint(show, "text/markdown", book) ==
        """
        # Title

        Some discussion

        > A quote


        ## Section *important*

        Some **bolded**

          * list1
          * list2
        """

    out =
    """
    <div class="markdown"><h1>Title</h1>
    <p>Some discussion</p>
    <blockquote>
    <p>A quote</p>
    </blockquote>
    <h2>Section <em>important</em></h2>
    <p>Some <strong>bolded</strong></p>
    <ul>
    <li>list1</li>
    <li>list2</li>
    </ul>
    </div>"""
    @test sprint(show, "text/html", book) == out

    out =
    """
    \\section{Title}
    Some discussion

    \\begin{quote}
    A quote

    \\end{quote}
    \\subsection{Section \\emph{important}}
    Some \\textbf{bolded}

    \\begin{itemize}
    \\item list1


    \\item list2

    \\end{itemize}
    """
    @test sprint(show, "text/latex", book) == out

    out =
    """
    Title
    *****


    Some discussion

        A quote


    Section *important*
    ===================


    Some **bolded**

    * list1
    * list2
    """
    @test sprint(show, "text/rst", book) == out
end

@testset "rst rendering" begin
    for (input, output) in (
        md"foo *bar* baz"     => "foo *bar* baz\n",
        md"something ***"     => "something ***\n",
        md"# h1## "           => "h1##\n****\n\n",
        md"## h2 ### "        => "h2\n==\n\n",
        md"###### h6"         => "h6\n..\n\n",
        md"####### h7"        => "####### h7\n",
        md"   >"              => "    \n\n",
        md"1. Hello"          => "1. Hello\n",
        md"* World"           => "* World\n",
        md"``x + y``"         => ":math:`x + y`\n",
        md"# title *blah*"    => "title *blah*\n************\n\n",
        md"## title *blah*"   => "title *blah*\n============\n\n",
        md"[`x`](:func:`x`)"  => ":func:`x`\n",
        md"[`x`](:obj:`x`)"   => ":obj:`x`\n",
        md"[`x`](:ref:`x`)"   => ":ref:`x`\n",
        md"[`x`](:exc:`x`)"   => ":exc:`x`\n",
        md"[`x`](:class:`x`)" => ":class:`x`\n",
        md"[`x`](:const:`x`)" => ":const:`x`\n",
        md"[`x`](:data:`x`)"  => ":data:`x`\n",
        md"[`x`](:???:`x`)"   => "```x`` <:???:`x`>`_\n",
        md"[x](y)"            => "`x <y>`_\n",
        )
        @test Markdown.rst(input) == output
    end
    # RST transitions must use ASCII punctuation
    @test Markdown.rst(Markdown.parse("a\n\n---\n\nb")) == "a\n\n-----\n\nb\n"
    for (input, output) in (
        "```jldoctest\njulia> 1\n1\n```" => ".. doctest::\n\n    julia> 1\n    1\n",
        "```rst\n.. note:: hi\n```"      => "    .. note:: hi\n",
        "```styled\n{red:hi}\n```"       => "::\n\n    hi\n",
        "```python\nx\n```"              => "::\n\n    x\n",
        "a\\\nb"                         => "a\nb\n",
        "| a | b |\n|---|--:|\n| 1 | 22 |\n| x | y |\n" =>
            "+-----+-----+\n| a   |   b |\n+=====+=====+\n| 1   |  22 |\n+-----+-----+\n| x   |   y |\n+-----+-----+\n",
        )
        @test Markdown.rst(Markdown.parse(input)) == output
    end
    @test Markdown.rstinline(md"*x*") == "*x*\n"
    # other objects are shown as text/rst
    struct RSTOnly end
    Base.show(io::IO, ::MIME"text/rst", ::RSTOnly) = print(io, "rst!")
    @test Markdown.rst(Markdown.MD([RSTOnly()])) == "rst!"
    @test Markdown.rst(Markdown.MD(Markdown.Paragraph(["a ", RSTOnly()]))) == "a rst!\n"
end

@testset "Interpolation / Custom types" begin
    mutable struct Reference1
        ref
    end

    Base.show(io::IO, ::MIME"text/plain", r::Reference1) =
        print(io, "$(r.ref) (see Julia docs)")

    sum_ref = md"Behaves like $(Reference1(sum))"
    @test Markdown.plain(sum_ref) == "Behaves like sum (see Julia docs)\n"
    @test Markdown.html(sum_ref) == "<p>Behaves like sum (see Julia docs)</p>\n"

    @testset "JuliaLang/julia#59783 and #53362" begin
        x = 1
        result = md"""
        $x

        [^1]: $x

        !!! note
        $x

        > $x
        """
        expected = """
        1

        [^1]: 1

        !!! note



        1

        > 1

        """
        @test Markdown.plain(result) == expected
    end

    mutable struct Reference2
        ref
    end

    sum_ref = md"Behaves like $(Reference2(sum))"
    Base.show(io::IO, ::MIME"text/plain", r::Reference2) =
        print(io, "$(r.ref) (see Julia docs)")
    Base.show(io::IO, ::MIME"text/html", r::Reference2) =
        Markdown.withtag(io, :a, :href=>"test") do
            Markdown.htmlesc(io, sprint(Markdown.plaininline, r))
        end
    @test Markdown.html(sum_ref) == "<p>Behaves like <a href=\"test\">sum (see Julia docs)</a></p>\n"

    # A block element inside a line, an inline element that stands alone, and an element that
    # the renderer doesn't know are shown with `show`. They used to recurse without end.
    @testset "elements without a terminal method" begin
        for text in ("x", "# x", "- x", "> x", "!!! note\n    x", "---", "<div>", "| a | b |\n|---|---|")
            x = only(Markdown.parse(text).content)
            @test sprint(Markdown.term, md"text $x", 200) == "  text " * repr(x)
            @test sprint(Markdown.term, MD(Paragraph([Bold(Any[x])])), 200) == "  " * repr(x)
        end
        for x in (Bold("x"), Italic("x"), Markdown.Link(Any["x"], "https://julialang.org"), Markdown.Image("x.png", "x"))
            @test sprint(Markdown.term, md"$x", 200) == repr(x)
        end
        struct Reference3 <: Markdown.MarkdownElement end
        Base.show(io::IO, ::MIME"text/plain", ::Reference3) = print(io, "see Julia docs")
        ref = Reference3()
        @test sprint(Markdown.term, md"text $ref") == "  text see Julia docs"
        @test sprint(Markdown.term, md"$ref") == "see Julia docs"
        # methods for an annotated `IO` are still found from another `IO`
        @test sprint(Markdown.terminline, Bold("x")) == "x"
    end
end

@testset "GH tables" begin
    @test md"""
    a  | b
    ---|---
    1  | 2""" == MD(Table(Any[["a","b"],
                              ["1","2"]], [:l, :l]))

    @test md"""
    | a  |  b | c |
    | :-- | --: | --- |
    | d`gh`hg | hgh**jhj**ge | f |""" == MD(Table(Any[["a","b","c"],
                                                      Any[["d",Code("gh"),"hg"],
                                                          ["hgh",Bold("jhj"),"ge"],
                                                          "f"]],
                                                  [:l, :r, :l]))
    @test md"""
    |   | b |
    |:--|--:|
    | 1 |   |""" == MD(Table(Any[[Any[],"b"],
                                 ["1",Any[]]], [:l, :r]))

    @test md"""
    no|table
    no error
    """ == MD([Paragraph(Any["no|table\nno error"])])

    t = """a   |   b
    :-- | --:
    1   |   2
    """
    @test Markdown.parse(t) == MD(Table(Any[Any["a", "b"], Any["1", "2"]], [:l, :r]))

    text =
    """
    | a   |   b |
    |:--- | ---:|
    | 1   |   2 |
    """
    table = Markdown.parse(text)
    @test text == Markdown.plain(table)

    text =
    """
    | Markdown | Table |  Test |
    |:-------- |:-----:| -----:|
    | foo      | `bar` | *baz* |
    | `bar`    |  baz  | *foo* |
    """
    table = Markdown.parse(text)
    @test text == Markdown.plain(table)
    @test Markdown.html(table) == """<table><tr><th align="left">Markdown</th><th align="center">Table</th><th align="right">Test</th></tr><tr><td align="left">foo</td><td align="center"><code>bar</code></td><td align="right"><em>baz</em></td></tr><tr><td align="left"><code>bar</code></td><td align="center">baz</td><td align="right"><em>foo</em></td></tr></table>\n"""

    text =
    """
    | a        |   b |
    |:-------- | ---:|
    | `x \\| y` |   2 |
    """
    table = Markdown.parse(text)
    @test text == Markdown.plain(table)
    @test Markdown.html(table) == """<table><tr><th align="left">a</th><th align="right">b</th></tr><tr><td align="left"><code>x | y</code></td><td align="right">2</td></tr></table>\n"""

    # a delimiter cell with no colon means no alignment, which GFM renders left-aligned
    table = Markdown.parse("|a|b|c|d|\n|---|:--|--:|:-:|\n|1|2|3|4|").content[1]
    @test table.align == [:l, :l, :r, :c]
    @test Markdown.parse(Markdown.plain(table)).content[1].align == table.align
    @test Markdown.html(Markdown.parse("|a|\n|---|\n|1|")) ==
        """<table><tr><th align="left">a</th></tr><tr><td align="left">1</td></tr></table>\n"""
end

@testset "LaTeX extension" begin
    in_dollars =
    """
    We have \$x^2 < x\$ whenever:

    \$|x| < 1\$

    etc.
    """
    in_backticks =
    """
    We have ``x^2 < x`` whenever:

    ```math
    |x| < 1
    ```

    etc.
    """
    out_plain =
    """
    We have \$x^2 < x\$ whenever:

    \$\$
    |x| < 1
    \$\$

    etc.
    """
    out_rst =
    """
    We have :math:`x^2 < x` whenever:

    .. math::

        |x| < 1

    etc.
    """
    out_latex =
    """
    We have \$x^2 < x\$ whenever:

    \$\$|x| < 1\$\$
    etc.

    """
    dollars   = Markdown.parse(in_dollars)
    backticks = Markdown.parse(in_backticks)
    latex_doc = MD(
        Any[Paragraph(Any["We have ", LaTeX("x^2 < x"), " whenever:"]),
            LaTeX("|x| < 1"),
            Paragraph(Any["etc."])
    ])

    @test out_plain == Markdown.plain(dollars)
    @test out_plain == Markdown.plain(backticks)

    @test out_rst   == Markdown.rst(dollars)
    @test out_rst   == Markdown.rst(backticks)

    @test out_latex == Markdown.latex(dollars)
    @test out_latex == Markdown.latex(backticks)

    @test latex_doc == dollars
    @test latex_doc == backticks
end

@testset "Nested backticks for inline code and math" begin
    t_1 = "`code` ``math`` ```code``` ````math```` `````code`````"
    t_2 = "`` `math` `` ``` `code` ``code`` ``` ```` `math` ``math`` ```math``` ````"
    t_3 = "`` ` `` ``` `` ` `` ` ` ```"
    t_4 = """`code
    over several
    lines` ``math
    over several
    lines`` ``math with
    ` some extra ` ` backticks`
    ``"""
    t_5 = "``code at end of string`"
    t_6 = "```math at end of string``"
    @test Markdown.parse(t_1) == MD(Paragraph([
        Code("code"),
        " ",
        LaTeX("math"),
        " ",
        Code("code"),
        " ",
        LaTeX("math"),
        " ",
        Code("code"),
    ]))
    @test Markdown.parse(t_2) == MD(Paragraph([
        LaTeX("`math`"),
        " ",
        Code("`code` ``code``"),
        " ",
        LaTeX("`math` ``math`` ```math```"),
    ]))
    @test Markdown.parse(t_3) == MD(Paragraph([
        LaTeX("`"),
        " ",
        Code("`` ` `` ` `"),
    ]))
    @test Markdown.parse(t_4) == MD(Paragraph([
        Code("code over several lines"),
        " ",
        LaTeX("math over several lines"),
        " ",
        LaTeX("math with ` some extra ` ` backticks`")
    ]))
    @test Markdown.parse(t_5) == MD(Paragraph([
        "`",
        Code("code at end of string"),
    ]))
    @test Markdown.parse(t_6) == MD(Paragraph([
        "`",
        LaTeX("math at end of string"),
    ]))
end

@testset "code spans bind more tightly than emphasis" begin
    # a delimiter inside a code span can't close emphasis (CommonMark 6.4, rule 17)
    @test md"*a `*`*" == MD(Paragraph(Italic(["a ", Code("*")])))
    @test md"*a `abc*` b*" == MD(Paragraph(Italic(["a ", Code("abc*"), " b"])))
    @test md"**x `**` y**" == MD(Paragraph(Bold(["x ", Code("**"), " y"])))
    @test md"_a `_` b_" == MD(Paragraph(Italic(["a ", Code("_"), " b"])))
    @test md"~~a `~~` b~~" == MD(Paragraph(Strikethrough(["a ", Code("~~"), " b"])))
    @test md"*a ``b*`` c*" == MD(Paragraph(Italic(["a ", LaTeX("b*"), " c"])))
    @test md"*foo`*`" == MD(Paragraph(["*foo", Code("*")]))
    # an unclosed backtick run is literal text and doesn't hide a delimiter
    @test md"*a `b* c*" == MD(Paragraph([Italic("a `b"), " c*"]))
    # nor does an escaped backtick, but an escaped backslash leaves it unescaped
    @test Markdown.parse("*a\\`b* c`*") == MD(Paragraph([Italic("a`b"), " c`*"]))
    @test Markdown.parse("*a \\\\`b* c`*") == MD(Paragraph(Italic(["a ", "\\", Code("b* c")])))
    # code spans and emphasis on their own are unchanged
    @test md"`*a*`" == MD(Paragraph(Code("*a*")))
    @test md"*a* `b` *c*" == MD(Paragraph([Italic("a"), " ", Code("b"), " ", Italic("c")]))
end

@testset "interpolations bind more tightly than emphasis" begin
    # issue #43001: a delimiter inside an interpolated expression can't close emphasis
    @test Markdown.parse(raw"a*$(x*y)") == MD(Paragraph(["a*", :(x*y)]))
    @test Markdown.parse(raw"*$(x*y)* b*") == MD(Paragraph([Italic([:(x*y)]), " b*"]))
    @test Markdown.parse(raw"**a $(f(\"**\")) b**") == MD(Paragraph([Bold(["a ", :(f("**")), " b"])]))
    @test Markdown.parse(raw"_$(x_)_") == MD(Paragraph([Italic([:x_])]))
    @test Markdown.parse(raw"~$(~x)~") == MD(Paragraph([Strikethrough([:(~x)])]))
    @test Markdown.parse(raw"~~$(x[~~y])~~") == MD(Paragraph([Strikethrough([:(x[~~y])])]))
    @test Markdown.parse(raw"*$[x*y, z]*") == MD(Paragraph([Italic([:([x*y, z])])]))
    @test Markdown.parse(raw"*$(α*β) γ* δ") == MD(Paragraph([Italic([:(α*β), " γ"]), " δ"]))
    @test Markdown.parse(raw"*$(`*`)*") == MD(Paragraph([Italic([:(`*`)])]))
    @test Markdown.parse(raw"*$(a*b)$*") == MD(Paragraph([Italic([LaTeX("(a*b)")])]))
    # a delimiter that ends an interpolated name still does
    @test Markdown.parse(raw"_$x_ *$x*") == MD(Paragraph([Italic([:x]), " ", Italic([:x])]))
    @test Markdown.parse(raw"*$x$*") == MD(Paragraph([Italic([LaTeX("x")])]))
    # an escaped dollar sign or an invalid expression doesn't hide a delimiter
    @test Markdown.parse(raw"*\$(x*y)") == MD(Paragraph([Italic(["\$", "(x"]), "y)"]))
    @test Markdown.parse(raw"*\\$(x*y)*") == MD(Paragraph([Italic(["\\", :(x*y)])]))
    @test Markdown.parse(raw"*$(x y* z)") == MD(Paragraph([Italic(["\$(x y"]), " z)"]))
    @test Markdown.parse(raw"*$(0, 1]$* (a)") == MD(Paragraph([Italic([LaTeX("(0, 1]")]), " (a)"]))
    # nor does anything in a flavor without interpolation
    @test Markdown.parse(raw"*$(x*y)"; flavor=:common) == MD(Paragraph([Italic(["\$(x"]), "y)"]))
end

@testset "Admonitions" begin
    t_1 =
        """
        # Foo

        !!! note

        !!! warning "custom title"

        ## Bar

        !!! danger ""

        !!!
        """
    t_2 =
        """
        !!! note
            foo bar baz

        \tsecond tab-indented paragraph

        !!! warning "custom title"
            - foo
            - bar
            - baz

            foo bar baz

        !!! danger ""

            ```
            foo
            ```

                bar

            # baz
        """
    m_1 = Markdown.parse(t_1)
    m_2 = Markdown.parse(t_2)

    # Content Tests.

    @test isa(m_1[2], Markdown.Admonition)
    @test m_1[2].category == "note"
    @test m_1[2].title == "Note"
    @test m_1[2].content == []

    @test isa(m_1[3], Markdown.Admonition)
    @test m_1[3].category == "warning"
    @test m_1[3].title == "custom title"
    @test m_1[3].content == []

    @test isa(m_1[5], Markdown.Admonition)
    @test m_1[5].category == "danger"
    @test m_1[5].title == ""
    @test m_1[5].content == []

    @test isa(m_1[6], Markdown.Paragraph)

    @test isa(m_2[1], Markdown.Admonition)
    @test m_2[1].category == "note"
    @test m_2[1].title == "Note"
    @test isa(m_2[1].content[1], Markdown.Paragraph)
    @test isa(m_2[1].content[2], Markdown.Paragraph)

    @test isa(m_2[2], Markdown.Admonition)
    @test m_2[2].category == "warning"
    @test m_2[2].title == "custom title"
    @test isa(m_2[2].content[1], Markdown.List)
    @test isa(m_2[2].content[2], Markdown.Paragraph)

    @test isa(m_2[3], Markdown.Admonition)
    @test m_2[3].category == "danger"
    @test m_2[3].title == ""
    @test isa(m_2[3].content[1], Markdown.Code)
    @test isa(m_2[3].content[2], Markdown.Code)
    @test isa(m_2[3].content[3], Markdown.Header{1})

    # Rendering Tests.
    actual = Markdown.plain(m_1)
    expected =
            """
            # Foo

            !!! note
            \n\n
            !!! warning "custom title"
            \n\n
            ## Bar

            !!! danger ""
            \n\n
            !!!
            """
    @test actual == expected

    actual = Markdown.rst(m_1)
    expected =
            """
            Foo
            ***
            \n
            .. note::
            \n\n
            .. warning:: custom title
            \n\n
            Bar
            ===
            \n
            .. danger::
            \n\n
            !!!
            """
    @test actual == expected

    @test Markdown.latex(Markdown.parse("!!! note \"a_b & c\"\n    Body")) ==
        "\\begin{quote}\n\\textbf{note}\n\na\\_b \\& c\n\nBody\n\n\\end{quote}\n"

    actual = Markdown.latex(m_1)
    expected =
            """
            \\section{Foo}
            \\begin{quote}
            \\textbf{note}

            Note

            \\end{quote}
            \\begin{quote}
            \\textbf{warning}

            custom title

            \\end{quote}
            \\subsection{Bar}
            \\begin{quote}
            \\textbf{danger}
            \n\n
            \\end{quote}
            !!!

            """
    @test actual == expected

    actual = Markdown.html(m_1)
    expected =
            """
            <h1>Foo</h1>
            <div class="admonition note"><p class="admonition-title">Note</p></div>
            <div class="admonition warning"><p class="admonition-title">custom title</p></div>
            <h2>Bar</h2>
            <div class="admonition danger"><p class="admonition-title"></p></div>
            <p>!!!</p>
            """
    @test actual == expected

    actual = Markdown.plain(m_2)
    expected =
            """
            !!! note
                foo bar baz

                second tab-indented paragraph


            !!! warning "custom title"
                  * foo
                  * bar
                  * baz

                foo bar baz


            !!! danger ""
                ```
                foo
                ```

                ```
                bar
                ```

                # baz

            """
    @test actual == expected

    actual = Markdown.rst(m_2)
    expected =
            """
            .. note::
               foo bar baz

               second tab-indented paragraph


            .. warning:: custom title
               * foo
               * bar
               * baz

               foo bar baz


            .. danger::
               .. code-block:: julia

                   foo

               .. code-block:: julia

                   bar

               baz
               ***

            """
    @test actual == expected
end

@testset "Nested Lists" begin
    text =
        """
        1. A paragraph
           with two lines.

               indented code

           > A block quote.

        - one

         two

        - one

          two


        - baz

        + ```
          foo
          ```

        1. foo
        2. bar
        3. baz
        """
    md = Markdown.parse(text)

    # Content and structure tests.

    @test typeof.(md) == [Markdown.List, Markdown.List, Paragraph, Markdown.List, Markdown.List, Markdown.List]
    @test length(md[1].items) == 1
    @test typeof.(md[1].items[1]) == [Markdown.Paragraph, Markdown.Code, Markdown.BlockQuote]
    @test length(md[2].items) == 1
    @test isa(md[2].items[1][1], Markdown.Paragraph)
    @test isa(md[3], Markdown.Paragraph)
    @test length(md[4].items) == 2
    @test typeof.(md[4].items[1]) == [Paragraph, Paragraph]
    @test typeof.(md[4].items[2]) == [Paragraph]
    @test length(md[5].items) == 1
    @test typeof.(md[5].items[1]) == [Code]
    @test length(md[6].items) == 3
    @test md[6].items[1][1].content[1] == "foo"
    @test md[6].items[2][1].content[1] == "bar"
    @test md[6].items[3][1].content[1] == "baz"

    # Rendering tests.
    expected =
            """
            1. A paragraph
               with two lines.

               ```
               indented code
               ```

               > A block quote.

              * one

            two

              * one

                two
              * baz

              * ```
                foo
                ```

            1. foo
            2. bar
            3. baz
            """
    @test expected == Markdown.plain(md)

    expected =
            """
            <ol>
            <li>
            <p>A paragraph
            with two lines.</p>
            <pre><code>indented code
            </code></pre>
            <blockquote>
            <p>A block quote.</p>
            </blockquote>
            </li>
            </ol>
            <ul>
            <li>one</li>
            </ul>
            <p>two</p>
            <ul>
            <li>
            <p>one</p>
            <p>two</p>
            </li>
            <li>
            <p>baz</p>
            </li>
            </ul>
            <ul>
            <li><pre><code>foo
            </code></pre></li>
            </ul>
            <ol>
            <li>foo</li>
            <li>bar</li>
            <li>baz</li>
            </ol>
            """
    @test expected == Markdown.html(md)

    expected =
            """
            1. A paragraph
               with two lines.

               .. code-block:: julia

                   indented code

                   A block quote.

            * one

            two

            * one

              two
            * baz

            * .. code-block:: julia

                  foo

            1. foo
            2. bar
            3. baz
            """
    @test expected == Markdown.rst(md)
end

@testset "Ordered list starting number." begin
    text =
        """
        42. foo
        43. bar


        1. foo
        2. bar


        - foo
        - bar
        """
    md = Markdown.parse(text)

    @test typeof.(md) == [Markdown.List, Markdown.List]
    @test md[1].ordered == 42
    @test md[2].ordered == -1

    expected =
            """
            <ol start="42">
            <li>
            <p>foo</p>
            </li>
            <li>
            <p>bar</p>
            </li>
            <li>
            <p>foo</p>
            </li>
            <li>
            <p>bar</p>
            </li>
            </ol>
            <ul>
            <li>foo</li>
            <li>bar</li>
            </ul>
            """
    @test expected == Markdown.html(md)

    expected =
            raw"""
            \begin{itemize}
            \item[42. ] foo


            \item[43. ] bar


            \item[44. ] foo


            \item[45. ] bar

            \end{itemize}
            \begin{itemize}
            \item foo


            \item bar

            \end{itemize}
            """
    @test expected == Markdown.latex(md)
end

@testset "indentation of list items with markers of different widths" begin
    # The nested blocks line up with the text of their own item, not with that of the first one.
    content = """
        x

        ```julia
        a
          b
        ```

            code

        - c
          - d
        """
    for flavor in (:julia, :github, :common),
        markers in (["9.", "10."], [" 9.", "10."], ["99)", "100)", "101)"], ["1.", "  2.", " 3."],
                    ["-", " -", "  -", "   -"], ["   +", "  +", " +", "+"])
        text = join(m * " " * replace(content, r"\n(?=.)" => "\n" * " "^(length(m) + 1))
                    for m in markers)
        list = only(Markdown.parse(text; flavor))
        @test length(list.items) == length(markers)
        @test all(item -> MD(item) == Markdown.parse(content), list.items)
    end
    # The text of an item can start in the line after the marker.
    list = only(Markdown.parse("- a\n-\n  b\n\n      code\n- c"))
    @test MD(list.items[2]) == MD([Paragraph("b"), Code("code")])
    # Markers that do not line up with the text of the item above are not nested in it.
    list = only(Markdown.parse("- a\n - b\n  - c\n   - d\n  - e\n - f\n- g"))
    @test length(list.items) == 7
    # Text that lines up only with an earlier item is not part of the last one.
    @test length(Markdown.parse("9. a\n10. b\n\n   c")) == 2
    # The plain text output of a long list is parsed as the same list.
    list = MD(Markdown.List([[Paragraph("a"), Code("b\n  c")] for _ in 1:101], 1, true))
    @test Markdown.parse(Markdown.plain(list)) == list
end

@testset "non-ASCII digits are not list markers" begin
    for s in ("۱. item", "１. item", "۱) item")
        @test typeof.(Markdown.parse(s)) == [Markdown.Paragraph]
    end
end

@testset "issue 20225, check this can print" begin
    @test typeof(sprint(Markdown.term, Markdown.parse(" "))) == String

    # different output depending on whether color is requested: +# issue 20225, check this can print
    buf = IOBuffer()
    @test typeof(sprint(Markdown.term, Markdown.parse(" "))) == String
    show(buf, "text/plain", md"*emph*")
    @test String(take!(buf)) == "  emph"
    show(buf, "text/markdown", md"*emph*")
    @test String(take!(buf)) == "*emph*\n"
    show(IOContext(buf, :color=>true), "text/plain", md"*emph*")
    @test String(take!(buf)) in ("  \e[3memph\e[23m", "  \e[4memph\e[24m")

    word = "Markdown" # disable underline when wrapping lines
    buf = IOBuffer()
    ctx = IOContext(buf, :color => true, :displaysize => (displaysize(buf)[1], length(word)))
    long_italic_text = Markdown.parse('_' * join(fill(word, 10), ' ') * '_')
    show(ctx, MIME("text/plain"), long_italic_text)
    lines = split(String(take!(buf)), '\n')
    @test endswith(lines[begin], r"\e\[2[34]m")
    @test startswith(lines[begin+1], Regex(' '^Markdown.margin * "\e\\[[34]m"))

    word = "Markdown" # pre is of size Markdown.margin when wrapping title
    buf = IOBuffer()
    ctx = IOContext(buf, :color => true, :displaysize => (displaysize(buf)[1], length(word)))
    long_title = Markdown.parse("# " * join(fill(word, 3)))
    show(ctx, MIME("text/plain"), long_title)
    lines = split(String(take!(buf)), '\n')
    @test all(l -> startswith(l, ' '^Markdown.margin * StyledStrings.ANSI_STYLE_CODES.bold_weight) ||
                   startswith(l, StyledStrings.ANSI_STYLE_CODES.bold_weight * ' '^Markdown.margin),
              lines)
end

@testset "hard line break before a word wider than the terminal" begin
    # `wraplines` tried to wrap at a space from before the line break. It printed
    # empty lines if that space was next to the break, and never returned otherwise.
    shown(s) = sprint(show, MIME("text/plain"), Markdown.parse(s),
                      context = :displaysize => (24, 24))
    url = "https://docs.julialang.org/"
    @test shown("See the manual: \\\n$url") == "  See the manual: \n  $url"
    @test shown("See the manual:\\\n$url") == "  See the manual:\n  $url"
    @test shown("See the manual:\\\n$url or ask others for help") ==
        "  See the manual:\n  $url\n  or ask others for\n  help"
    @test shown("- a b\\\n  `$url`\\\n  c") == "  • a b\n    $url\n    c"
    @test shown("# a b<br>$url") == "  a b\n  $url\n  $('≡'^27)"
end

@testset "issue 49454, check this can print" begin
    struct Struct49454 end
    Base.show(io::IO, ::Struct49454) =
        print(io, Base.text_colors[:underline], "Struct 49454()", Base.text_colors[:normal])

    buf = IOBuffer()
    ctx = IOContext(buf, :color => true, :displaysize => (displaysize(buf)[1], 10))
    show(ctx, MIME("text/plain"), md"""
    text without $(Struct49454()) underline.
    """)
    lines = split(String(take!(buf)), '\n')
    @test !occursin(Base.text_colors[:underline], lines[end])
end

@testset "code blocks are faced as code #61456" begin
    function codefaces(md)
        buf = Base.AnnotatedIOBuffer()
        show(buf, MIME("text/plain"), md)
        str = read(seekstart(buf), Base.AnnotatedString)
        [(String(str[a.region]), a.value) for a in Base.annotations(str) if a.label === :face]
    end
    # Syntax highlighting is conservative, so a lone identifier picks up no
    # highlighting of its own; it must still be faced as code.
    for lang in ("", "julia", "julia-repl", "jldoctest", "text")
        @test codefaces(Markdown.MD(Markdown.Code(lang, "VERSION"))) ==
            [("VERSION", :markdown_code)]
    end
    # Highlighting is layered over the code face rather than replacing it.
    let faces = codefaces(Markdown.MD(Markdown.Code("julia", "f() = 1 # c")))
        @test ("f() = 1 # c", :markdown_code) ∈ faces
        @test ("# c", :julia_comment) ∈ faces
    end
    @test ("julia>", :markdown_julia_prompt) ∈
        codefaces(Markdown.MD(Markdown.Code("julia-repl", "julia> x")))
    @test ("ERROR:", :error) ∈
        codefaces(Markdown.MD(Markdown.Code("julia-repl", "julia> error(1)\nERROR: 1")))
end

@testset "table rendering with term #25213" begin
    t = """
        a   |   b
        :-- | --:
        1   |   2"""
    @test sprint(Markdown.term, Markdown.parse(t), 0) == "  a b\n  – –\n  1 2"
end

@testset "test Base.copy" begin
    md = doc"test"
    md′ = copy(md)
    @test length(md) == length(md′) == 1
    push!(md, "new")
    @test length(md) == 2
    @test length(md′) == 1

    @test !haskey(md.meta, :foo)
    md.meta[:foo] = 42
    @test !haskey(md′.meta, :foo)
end

@testset "issue #26598: loose lists" begin
    md = Markdown.parse(
            """
            foo

            - 1
            - 2

            - 3


            - 1
            - 2

            bar

            - 1

              2
            - 4

            buz

            - 1
            - 2
              3
            - 4
            """)
    @test typeof.(md) == [Markdown.Paragraph, Markdown.List,
                          Markdown.Paragraph, Markdown.List,
                          Markdown.Paragraph, Markdown.List]
    @test md[2].loose
    @test md[4].loose
    @test !md[6].loose
    md = Markdown.parse("- a\n- b\n\nText")
    @test !md[1].loose
    @test Markdown.html(md) == "<ul>\n<li>a</li>\n<li>b</li>\n</ul>\n<p>Text</p>\n"
end

@testset "issue #40169: tabs in list indentation" begin
    # A tab extends to the next multiple of four columns
    samehtml(a, b) = Markdown.html(Markdown.parse(a)) == Markdown.html(Markdown.parse(b))
    md = Markdown.parse("- a\n\t- b\n\t- c\n- d")
    @test length(md) == 1
    @test Markdown.plain(md) == "  * a\n      * b\n      * c\n  * d\n"
    @test samehtml("- a\n\t- b\n\t\t- c\n\t- d", "- a\n    - b\n        - c\n    - d")
    @test samehtml("- a\n  - b\n\t- c", "- a\n  - b\n    - c")
    @test samehtml("- a\n \t- b", "- a\n    - b")
    @test samehtml("1. a\n\t- b\n2. c", "1. a\n    - b\n2. c")
    @test samehtml("10) a\n\t- b\n\t\t- c", "10) a\n    - b\n        - c")
    @test samehtml("- a\n\n\tb\n\n\t\tcode", "- a\n\n    b\n\n        code")
    # after the list marker
    @test samehtml("-\ta\n-\tb", "-   a\n-   b")
    @test samehtml("1.\ta\n2.\tb\n\n\tc", "1.  a\n2.  b\n\n    c")
    @test samehtml("-\t\tcode", "-       code")
    @test samehtml("-\t\n\ta", "-\n    a")
    # not enough indentation
    @test length(Markdown.parse("1000. a\n\n\tcode")) == 2
    # tabs in a nested code block are preserved
    code = Markdown.parse("- a\n  ```\n  \tb\n  ```")[1].items[1][2]
    @test code.code == "\tb"
end

@testset "issue #29995" begin
    m = Markdown.parse("---")
    io = IOBuffer()
    show(io, "text/latex", m)
    @test String(take!(io)) == "\\rule{\\textwidth}{1pt}\n"
end

@testset "issue #16194: interpolation in md\"...\" strings" begin
    x = "X"
    contains_X(md) = occursin(x, sprint(show, MIME("text/plain"), md))
    @test contains_X(md"# $x") # H1
    @test contains_X(md"## $x") # H2
    @test contains_X(md"### $x") # H3
    @test contains_X(md"x = $x") # Paragraph
    @test contains_X(md"- $x") # List
    @test contains_X(md"[$x](..)") # Link
    @test contains_X(md"**$x**") # Bold
    @test contains_X(md"*$x*") # Italic
    @test contains_X(md"~$x~") # Strikethrough
    @test contains_X(md"*$(x*x)*") # Italic, with its delimiter in the expression (issue #43001)
    @test contains_X( # Table
        md"""
        | name |
        |------|
        |  $x  |
        """)
end

@testset "issues #38229 and #52697: interpolation or math at the start of a block" begin
    x, y = 1, 2
    par(xs...) = Paragraph(Any[xs...])
    # with text after it on the same line, it is a part of the paragraph
    @test md"$x is one, $y is two" == MD(par(1, " is one, ", 2, " is two"))
    @test md"$(x + y), $y" == MD(par(3, ", ", 2))
    @test md"$x - $y" == MD(par(1, " - ", 2))
    @test md"$x # one" == MD(par(1, " # one"))
    @test md"$a$ and $b$" == MD(par(LaTeX("a"), " and ", LaTeX("b")))
    @test md"$|a| < 1$." == MD(par(LaTeX("|a| < 1"), "."))
    @test md"$[a, b[$ is open" == MD(par(LaTeX("[a, b["), " is open"))
    @test Markdown.parse("\$x is\r\none") == MD(par(:x, " is\none"))
    @test md"""
        $x is one
        and $y is two

        $y is two
        """ == MD(par(1, " is one\nand ", 2, " is two"), par(2, " is two"))
    for item in Any[md"- $x is one", md"1. $a$ is math", md"> $x is one"]
        block = only(item.content)
        content = block isa Markdown.List ? only(block.items) : block.content
        @test only(content) isa Paragraph
    end
    @test md"""
        $x is one
        =========
        """ == MD(Header(Any[1, " is one"], 1))
    @test only(md"""
        $x | $y
        ---|---
        3  | 4
        """.content) isa Markdown.Table

    # without, it is a block of its own
    @test md"$x" == MD(1)
    @test md"$a$" == MD(LaTeX("a"))
    @test Markdown.parse("\$x \t\r\n\r\ntext") == MD(:x, par("text"))
    @test md"""
        $a$
        $x
        text
        """ == MD(LaTeX("a"), 1, par("text"))
    # `$$` always starts a display equation
    @test md"$$a$$ is math" == MD(LaTeX("a"), par("is math"))
    # a paragraph would end at the blank line, or at the line that looks like a list
    @test md"""
        $(begin
            x

        end) is one
        """ == MD(1, par("is one"))
    @test md"""
        $a
        + b$ is math
        """ == MD(LaTeX("a\n+ b"), par("is math"))
end

@testset "issue #40080: empty list item breaks display()" begin
    d = TextDisplay(devnull)
    display(d, md"""
               1. hello
               2.
               """)
end

@testset "interpolation with a mismatched bracket is text" begin
    @test Markdown.parse(raw"cost $(0, 1] here") == MD(Paragraph([raw"cost $(0, 1] here"]))
    @test Markdown.parse(raw"$[0, 1) here") == MD(Paragraph([raw"$[0, 1) here"]))
end

@testset "issue #37232: linebreaks" begin
    s = @md_str """
       Misc:\\
       - line\\
         break
       """
    @test sprint(show, MIME("text/plain"), s) == "  Misc:\n  - line\n   break"
end

@testset "linebreaks in lists" begin
    # similar to the preceding test, but unlike that, actually uses a Markdown list
    # (the prior example might look like it uses a list, but it doesn't)
    s = @md_str """
       Misc:\\
       stuff
       - line\\
         break
       """
    @test sprint(show, MIME("text/plain"), s) ==
            raw"""
              Misc:
              stuff

              • line
                break
            """ |> chomp
    @test Markdown.plain(s) ==
            raw"""
            Misc:\
            stuff

              * line\
                break
            """
    @test Markdown.html(s) ==
            raw"""
            <p>Misc:<br />
            stuff</p>
            <ul>
            <li>line<br />
            break</li>
            </ul>
            """
    @test Markdown.latex(s) ==
            raw"""
            Misc:\\
            stuff

            \begin{itemize}
            \item line\\
            break

            \end{itemize}
            """
end

@testset "pullrequest #57664: en_or_em_dash" begin
    # Test that two hyphens (--) is parsed as en dash (–)
    # and three hyphens (---) is parsed as em dash (—)
    hyphen_text = md"foo - bar"
    en_dash_text = md"foo -- bar"
    em_dash_text = md"foo --- bar"

    @test sprint(show, "text/markdown", hyphen_text) == "foo - bar\n"
    @test sprint(show, "text/markdown", en_dash_text) == "foo – bar\n"
    @test sprint(show, "text/markdown", em_dash_text) == "foo — bar\n"

    # Test that parsing works for hyphen-minus (-), en dash (–) and em dash (—)
    hyphen_text = md"foo - bar"
    en_dash_text = md"foo – bar"
    em_dash_text = md"foo — bar"

    @test hyphen_text |> Markdown.plain == "foo - bar\n"
    @test en_dash_text |> Markdown.plain == "foo – bar\n"
    @test em_dash_text |> Markdown.plain == "foo — bar\n"
end

@testset "pullrequest #41552: a code block has \\end{verbatim}" begin
    s1 = md"""
         ```tex
         \begin{document}
         \end{document}
         ```
         """
    s2 = md"""
         ```tex
         \begin{verbatim}
         \end{verbatim}
         ```
         """
    @test Markdown.latex(s1) == """
                                \\begin{verbatim}
                                \\begin{document}
                                \\end{document}
                                \\end{verbatim}
                                """
    @test_throws ErrorException Markdown.latex(s2)
end

@testset "issue #42139: autolink" begin
    # ok
    @test md"<mailto:foo@bar.com>" |> html == """<p><a href="mailto:foo@bar.com">mailto:foo@bar.com</a></p>\n"""
    # not ok
    @test md"<mailto foo@bar.com>" |> html == """<p>&lt;mailto foo@bar.com&gt;</p>\n"""
    # see issue #42139
    @test md"<一轮红日初升>" |> html == """<p>&lt;一轮红日初升&gt;</p>\n"""
end

@testset "Docstrings" begin
    @test isempty(Docs.undocumented_names(Markdown))
end

@testset "Non-Markdown" begin
    # https://github.com/JuliaLang/julia/issues/37765
    @test isa(Markdown.insert_hlines(Text("foo")), Text)
    # https://github.com/JuliaLang/julia/issues/37757
    @test Markdown.insert_hlines(nothing) === nothing
end

@testset "issue #59967: indented code blocks with more than one blank line" begin
    # Test the broken case in issue: indented code block with multiple blank lines
    md = Markdown.parse("""
    - code block inside a list with more than one blank line with indentation works
      ```julia
      domaths(x::Number) = x + 5


      domath(x::Int) = x + 10
      ```
    - another entry, now testing code blocks without fences

          # this is a code block
          x = 1 + 1


          # Two empty lines don't interrupt the code
          y = x * 3

    - a final list entry

    And now to something completely different!
    """)
    expected =
    """
    <ul>
    <li>
    <p>code block inside a list with more than one blank line with indentation works</p>
    <pre><code class="language-julia">domaths(x::Number) = x + 5


    domath(x::Int) = x + 10
    </code></pre>
    </li>
    <li>
    <p>another entry, now testing code blocks without fences</p>
    <pre><code># this is a code block
    x = 1 + 1


    # Two empty lines don't interrupt the code
    y = x * 3
    </code></pre>
    </li>
    <li>
    <p>a final list entry</p>
    </li>
    </ul>
    <p>And now to something completely different!</p>
    """

    @test expected == Markdown.html(md)
end

@testset "issue #30198: lazy continuation lines in lists and block quotes" begin
    # a line that continues a paragraph needs neither the indentation nor the `>`,
    # so both texts must have the same meaning
    for flavor in (:common, :github, :julia), (lazy, full) in (
            "- a\nb"                  => "- a\n  b",
            "- a\n b\nc\n- d"         => "- a\n  b\n  c\n- d",
            "1. a\nb\n  c\n2. d"      => "1. a\n   b\n   c\n2. d",
            "- a\n\n  b\nc"           => "- a\n\n  b\n  c",
            "- a\n  - b\nc\n  d\n- e" => "- a\n  - b\n    c\n    d\n- e",
            "> a\nb\n> c"            => "> a\n> b\n> c",
            ">>> a\n> b\n>>c\nd"     => ">>> a\n>>> b\n>>> c\n>>> d",
            "> - a\nb\n> - c"        => "> - a\n>   b\n> - c",
            "- > a\nb\n  > c\n- d"   => "- > a\n  > b\n  > c\n- d",
            "- *a\nb*"               => "- *a\n  b*",
            "- a\\\nb"               => "- a\\\n  b",
            # would mean something else if they did not have to continue the paragraph
            "- a\n==="               => "- a\n  \\===",
            "> a\n==="               => "> a\n> \\===",
            "- - a\n==="             => "- - a\n    \\===",
            "> a\n    - b"           => "> a\n> \\- b",
            "> - a\n      - b"       => "> - a\n>   \\- b",
            "- a | b\n:-- | :--"     => "- a | b\n  :-- \\| :--",
            # no paragraph to continue
            "> a\n>\nb"              => "> a\n\nb",
            "- > a\n  >\nb"          => "- > a\n\nb",
            "- # a\nb"               => "- # a\n\nb",
            "-\nb"                   => "-\n\nb",
            "-     a\nb"             => "-     a\n\nb",
            "- ```\n  a\n  ```\nb"   => "- ```\n  a\n  ```\n\nb",
            # blocks that interrupt a paragraph
            "- a\n# b\n- c"          => "- a\n\n# b\n\n- c",
            "- a\n---\nb"            => "- a\n\n---\n\nb",
            "- a\n* b\nc"            => "- a\n\n* b\n  c",
            "- a\n1. b"              => "- a\n\n1. b",
            "- a\n> b\n- c"          => "- a\n\n> b\n\n- c",
            "> a\n```\nb\n```\n> c"  => "> a\n\n```\nb\n```\n\n> c",
            "> - a\n!!! note\n    b" => "> - a\n\n!!! note\n    b",
        )
        expected = html(Markdown.parse(full; flavor))
        @test html(Markdown.parse(lazy; flavor)) == expected
        @test html(Markdown.parse(replace(lazy, "\n" => "\r\n"); flavor)) == expected
    end

    # a paragraph can go on after a backslash and a blank line, but not with a lazy line
    for text in ("- a\\\n\nb", "> a\\\n>\nb", "- > a\\\n  >\nb")
        @test length(Markdown.parse(text)) == 2
    end

    # must not overflow the stack
    @test length(Markdown.parse("- a\n> b\n"^10_000)) == 20_000
end

@testset "Lazy Strings" begin
    @test Markdown.parse(lazy"foo") == Markdown.parse("foo")
end

@testset "rendering of nested lists, with hard breaks" begin
    #
    # Test an unordered list.
    #
    m = md"""
    An unordered list:
    - top level\
      with an extra line
      - second level\
        again with an extra line
        - third level\
          yet again with an extra line
          - fourth level\
            and another extra line
            - fifth level\
              final extra line
    - back to top level
    """

    # test HTML rendering
    expected = """
      An unordered list:

      • top level
        with an extra line
        – second level
          again with an extra line
          ▪ third level
            yet again with an extra line
            – fourth level
              and another extra line
              ▪ fifth level
                final extra line
      • back to top level
    """ |> chomp

    actual = sprint(show, MIME("text/plain"), m)
    @test expected == actual

    # test Markdown rendering
    # FIXME: actually the hard breaks are *not* correctly round tripped,
    # but at least the indentation is correct now
    expected = raw"""
    An unordered list:

      * top level\
        with an extra line
          * second level\
            again with an extra line
              * third level\
                yet again with an extra line
                  * fourth level\
                    and another extra line
                      * fifth level\
                        final extra line
      * back to top level
    """

    actual = Markdown.plain(m)
    @test expected == actual

    #
    # Test an ordered list. These behave differently if the number of list
    # entries increases to another power of ten. For example, when going from
    # 9 to 10 list entries. We test this here.
    #
    m = md"""
    An ordered list:
    1. top level\
       with an extra line
       1. second level\
          again with an extra line
           999. third level\
                yet again with an extra line
                1. fourth level\
                   and another extra line
                   1. fifth level\
                      final extra line
          1000. more third level\
                with an extra line
    1. back to top level
    """

    # test HTML rendering
    expected = """
      An ordered list:

      1. top level
         with an extra line
         1. second level
            again with an extra line
             999. third level
                  yet again with an extra line
                  1. fourth level
                     and another extra line
                     1. fifth level
                        final extra line
            1000. more third level
                  with an extra line
      2. back to top level
    """ |> chomp

    actual = sprint(show, MIME("text/plain"), m)
    @test expected == actual

    # test Markdown rendering
    # FIXME: actually the hard breaks are *not* correctly round tripped,
    # but at least the indentation is correct now
    expected = raw"""
    An ordered list:

    1. top level\
       with an extra line
       1. second level\
          again with an extra line
          999. third level\
               yet again with an extra line
               1. fourth level\
                  and another extra line
                  1. fifth level\
                     final extra line
          1000. more third level\
                with an extra line
    2. back to top level
    """

    actual = Markdown.plain(m)
    @test expected == actual
end

@testset "indexing and iterator interface" begin
    md = md"""
    # Headline

    Some text

    - item 1
    - item 2

    ***

    The end.
    """

    hr = Markdown.HorizontalRule()

    @test !isempty(md)
    @test length(md) == 5
    @test firstindex(md) == 1
    @test lastindex(md) == 5
    @test md[4] isa Markdown.HorizontalRule  # getindex!
    md[4] = hr  # setindex!
    @test md[4] === hr
    # broadcast via iteration
    @test typeof.(md) == [Markdown.Header{1}, Markdown.Paragraph, Markdown.List, Markdown.HorizontalRule, Markdown.Paragraph]
    @test Base.IteratorSize(md) == Base.HasLength()
    @test eltype(md) == Any

    push!(md, hr)
    @test !isempty(md)
    @test length(md) == 6
    @test firstindex(md) == 1
    @test lastindex(md) == 6
    @test md[6] === hr
    @test typeof.(md) == [Markdown.Header{1}, Markdown.Paragraph, Markdown.List, Markdown.HorizontalRule, Markdown.Paragraph, Markdown.HorizontalRule]
end

@testset "issue #50992: NUL is replaced with U+FFFD" begin
    text = "a\0b `\0`\n\n    \0\n\n> - \0"
    for flavor in (:common, :github, :julia), input in (text, IOBuffer(text), SubString(text))
        @test Markdown.html(Markdown.parse(input; flavor)) == """
            <p>a\ufffdb <code>\ufffd</code></p>
            <pre><code>\ufffd\n</code></pre>
            <blockquote>
            <ul>
            <li>\ufffd</li>
            </ul>
            </blockquote>
            """
    end
    # like U+FFFD, it counts as punctuation next to a delimiter
    @test Markdown.parse("\0_a_\0") == Markdown.parse("\ufffd_a_\ufffd") == MD(Paragraph(["\ufffd", Italic("a"), "\ufffd"]))
    # other characters stay as they are, also if they are invalid
    @test Markdown.parse("\b\xff\0")[1].content == ["\b\xff\ufffd"]
end

@testset "issue #46991: Preserve non-breaking space" begin
    # reference: normal spaces
    input = "abc\\\n    | def"
    # and now with non-breaking space
    # Julia's CI won't let us use non-breaking spaces in here directly,
    # so we insert them manually
    nbsp = "\u00a0"^4
    input_nbsp = "abc\\\n$nbsp| def"

    md = Markdown.parse(input)
    md_nbsp = Markdown.parse(input_nbsp)

    str = sprint(Markdown.term, md)
    str_nbsp = sprint(Markdown.term, md_nbsp)

    # regular version: four leading spaces got into a single one
    @test str == "  abc\n   | def"
    # non-breaking version: four leading spaces got preserved
    @test str_nbsp == "  abc\n  $nbsp| def"
end

@testset "closing sequence of a header" begin
    @test Markdown.parse("# title ##") == MD(Header{1}("title"))
    @test Markdown.parse("# a ## b#") == MD(Header{1}("a ## b#"))

    # The text of the header does not have to be valid UTF-8
    @test Markdown.parse("# caf\xe9") == MD(Header{1}("caf\xe9"))
    @test Markdown.parse("## caf\xe9 #\xe9 ##") == MD(Header{2}("caf\xe9 #\xe9"))
end

@testset "Hack for handling <br>" begin
    md = Markdown.parse("""
    1<br>
    2<br >
    3<br/>
    4<br />
    5<BR>
    6<BR >
    7<BR/>
    8<BR />
    """)

    @test length(md[1].content) == 16
    @test all(i -> md[1].content[i] isa LineBreak, 2:2:16)
    @test all(i -> md[1].content[i] isa String, 1:2:15)

end

@testset "spaces of more than one byte in the terminal" begin
    shown(s, columns) = sprint(show, MIME("text/plain"), Markdown.parse(s),
                               context = :displaysize => (24, columns))
    for sp in (" ", "\u00a0", "\u3000")
        # wrapping at such a space before and after a long word
        for word in ("x"^20, "字"^10)
            wrapped = "  ab cd\n  $word\n  ef gh"
            @test shown("ab cd$(sp)$(word)$(sp)ef gh", 20) == wrapped
            @test shown("ab cd$(sp)$(word) ef gh", 20) == wrapped
            @test shown("`ab cd$(sp)$(word)$(sp)ef gh`", 20) == wrapped
            @test shown("ab cd$(sp)$(word)", 20) == "  ab cd\n  $word"
            @test shown("ab cd$(sp)$(word)$(sp)", 20) == "  ab cd\n  $word"
        end
    end
    # at the start of a list item
    for sp in ("\u00a0", "\u3000")
        @test shown("- $(sp)a", 80) == "  • $(sp)a"
        @test shown("- $(sp)$(sp)a\\\n  $(sp)b", 80) == "  • $(sp)$(sp)a\n    $(sp)b"
        @test shown("- a\n  1. $(sp)b", 80) == "  • a\n    1. $(sp)b"
    end
    @test shown("- &nbsp;a", 80) == "  • \u00a0a"
end

@testset "rst and LaTeX rendering of strikethrough and raw HTML" begin
    # Strikethrough and raw HTML are parsed into their own nodes, which the rst and
    # LaTeX renderers must handle instead of throwing a MethodError
    for (input, output) in (
        "a ~~b~~ c"                  => "a ~~\\ b\\ ~~ c\n",
        "~~a *b*~~"                  => "~~\\ a *b*\\ ~~\n",
        "a ~s~ b"                    => "a ~~\\ s\\ ~~ b\n",
        "~~a\\\\b~~"             => "~~\\ a\\\\b\\ ~~\n",
        # markup nested directly inside strikethrough is still recognized
        "~~*b*~~"                    => "~~\\ *b*\\ ~~\n",
        "~~**b**~~"                  => "~~\\ **b**\\ ~~\n",
        "~~`c`~~"                    => "~~\\ ``c``\\ ~~\n",
        "~~[l](http://x)~~"           => "~~\\ `l <http://x>`_\\ ~~\n",
        "text <span>x</span> end"    => "text <span>x</span> end\n",
        "<div>\nblock\n</div>"      => "<div>\nblock\n</div>\n",
        "# head ~~s~~ <i>x</i>"      => "head ~~\\ s\\ ~~ <i>x</i>\n***********************\n\n",
        )
        @test Markdown.rst(Markdown.parse(input)) == output
    end
    for (input, output) in (
        "text <span>x</span> end"         => "text <span>x</span> end\n\n",
        "text <b class=\"x_y\">a_b</b>" => "text <b class=\"x\\_y\">a\\_b</b>\n\n",
        "<div>\nblock_1\n</div>"        => "<div>\nblock\\_1\n</div>\n\n",
        "# head ~~s~~ <i>x</i>"           => "\\section{head \\sout{s} <i>x</i>}\n",
        )
        @test Markdown.latex(Markdown.parse(input)) == output
    end
    # nested in other blocks, such as tables
    table = Markdown.parse("| a | b |\n|---|---|\n| ~~s~~ | <b>x</b> |")
    @test Markdown.rst(table) == "+-----------+----------+\n| a         | b        |\n+===========+==========+\n| ~~\\ s\\ ~~ | <b>x</b> |\n+-----------+----------+\n"
    @test Markdown.latex(table) == "\\begin{tabular}\n{l | l}\na & b \\\\\n\\hline\n\\sout{s} & <b>x</b> \\\\\n\\end{tabular}\n"
end

@testset "only spaces and tabs separate thematic breaks and end HTML blocks" begin
    # other Unicode whitespace is ordinary text in block structure, unlike `Base.isspace`
    for sp in (" ", "\t")
        @test only(Markdown.parse("*$(sp)*$(sp)*", flavor=:common).content) isa Markdown.HorizontalRule
    end
    for sp in ("\u00a0", "　", "\v")
        @test only(Markdown.parse("*$(sp)*$(sp)*", flavor=:common).content) isa Markdown.Paragraph
    end
    for tag in ("div", "custom")
        for sp in ("", " \t", "\r")
            md = Markdown.parse("<$tag>\nfoo\n$sp\n*bar*\n</$tag>", flavor=:common)
            @test length(md.content) == 2
        end
        for sp in ("\u00a0", "　")
            md = Markdown.parse("<$tag>\nfoo\n$sp\n*bar*\n</$tag>", flavor=:common)
            @test only(md.content) isa Markdown.HTMLBlock
        end
    end
end

@testset "nested blocks have the flavor of the document" begin
    # the flavors differ in interpolation, math, dashes, strikethrough and tables
    text = "a \$x -- ~~b~~ and \$c\$\n\n| d |\n|---|\n| e |"
    for flavor in (:common, :github, :julia)
        for (first, rest) in ("- " => "  ", "1. " => "   ", "[^1]: " => "    ",
                              "> " => "> ", "!!! note\n    " => "    ")
            nested = first * replace(text, "\n" => "\n" * rest)
            block = only(Markdown.parse(nested; flavor).content)
            content = block isa Markdown.List ? only(block.items) :
                      block isa Footnote ? block.text : block.content
            @test MD(content) == Markdown.parse(text; flavor)
        end
    end
    @test Markdown.html(Markdown.parse("- a\n  - b \$x -- c"; flavor = :common)) ==
        "<ul>\n<li>a<ul>\n<li>b \$x -- c</li>\n</ul></li>\n</ul>\n"
end

# a package adding a broad `similar` method must not invalidate showing a list
let script = """
        using Markdown
        sprint(show, MIME"text/plain"(), md"- a\\n- b\\n\\n  c\\n\\n1. x\\n2. y")
        log = ccall(:jl_debug_method_invalidation, Any, (Cint,), 1)
        struct Num <: Real end
        Base.similar(::Array, ::Type{Num}, ::NTuple{N,Int}) where {N} = error()
        ccall(:jl_debug_method_invalidation, Any, (Cint,), 0)
        print(any(x -> x isa Core.MethodInstance && x.def isa Method && x.def.name === :term, log))
        """
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no -e $script`) == "false"
end

include("test_spec_roundtrip_common.jl")
include("test_spec_roundtrip_github.jl")
include("test_spec_roundtrip_julia.jl")

include("test_spec_html_common.jl")
include("test_spec_html_github.jl")
include("test_spec_html_julia.jl")
