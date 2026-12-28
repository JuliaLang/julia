function diagnostic(str; only_first=false, allow_multiple=false, rule=:all, version=v"1.6")
    stream = ParseStream(str; version=version)
    parse!(stream, rule=rule)
    if allow_multiple
        stream.diagnostics
    else
        if !only_first
            @test length(stream.diagnostics) == 1
        end
        return isempty(stream.diagnostics) ? nothing : stream.diagnostics[1]
    end
end

@testset "token errors" begin
    @test diagnostic("a\xf5b") == Diagnostic(2, 2, :error, "invalid UTF-8 sequence \"\\xf5\"")
    @test diagnostic("# a\xf5b") == Diagnostic(1, 5, :error, "invalid UTF-8 sequence \"# a\\xf5b\"")
    for c in ['\u00ad', '\u200b', '\u200c', '\u200d',
              '\u200e', '\u200f', '\u2060', '\u2061']
        @test diagnostic("a$(c)b") ==
            Diagnostic(2, 1+sizeof(string(c)), :error, "invisible character $(repr(c))")
    end
    @test diagnostic("₁") == Diagnostic(1, 3, :error, "identifier cannot begin with character '₁'")
    @test diagnostic(":⥻") == Diagnostic(2, 4, :error, "unknown unicode character '⥻'")

    @test diagnostic("\"X \u202a X\"") == Diagnostic(2, 8, :error, "unbalanced bidirectional unicode formatting \"X \\u202a X\"")
    @test diagnostic("#= \u202a =#") == Diagnostic(1, 9, :error, "unbalanced bidirectional unicode formatting \"#= \\u202a =#\"")
    @test diagnostic("\"X \u202a \$xx\u202c\"", allow_multiple=true) == [
        Diagnostic(2, 7, :error, "unbalanced bidirectional unicode formatting \"X \\u202a \"")
        Diagnostic(11, 13, :error, "unbalanced bidirectional unicode formatting \"\\u202c\"")
    ]

    @test diagnostic("0x") == Diagnostic(1, 2, :error, "invalid numeric constant")
    @test diagnostic("0x0.1") == Diagnostic(1, 5, :error, "hex float literal must contain `p` or `P`")
end

@testset "parser errors" begin
    @test diagnostic("+ #==# (a,b)") ==
        Diagnostic(2, 7, :error, "whitespace not allowed between prefix function call and argument list")
    @test diagnostic("1 -+ (a=1, b=2)") ==
        Diagnostic(5, 5, :error, "whitespace not allowed between prefix function call and argument list")
    @test diagnostic("\n+ (x, y)") ==
        Diagnostic(3, 3, :error, "whitespace not allowed between prefix function call and argument list")

    @test diagnostic("function (\$f) body end") ==
        Diagnostic(10, 13, :error, "Ambiguous signature. Add a trailing comma if this is a 1-argument anonymous function; remove parentheses if this is a macro call acting as function signature.")

    @test diagnostic("A.@B.x", only_first=true) ==
        Diagnostic(3, 4, :error, "`@` must appear on first or last macro name component")
    @test diagnostic("@M.(x)") ==
        Diagnostic(1, 3, :error, "dot call syntax not supported for macros")
    @test diagnostic("a.[x]") ==
        Diagnostic(1, 5, :error, "brackets are not allowed after `.`")
    @test diagnostic("a.{x}") ==
        Diagnostic(1, 5, :error, "brackets are not allowed after `.`")

    @test diagnostic("try x end") ==
        Diagnostic(1, 9, :error, "try without catch or finally")
    # TODO: better range
    @test diagnostic("@A.\$x a") ==
        Diagnostic(4, 5, :error, "invalid macro name")

    @test diagnostic("a .:= b") ==
        Diagnostic(3, 5, :error, "Operator is invalid for broadcasting")

    @test diagnostic("a, , b") ==
        Diagnostic(4, 4, :error, "unexpected `,`")
    @test diagnostic(")", allow_multiple=true) == [
        Diagnostic(1, 1, :error, "unexpected `)`")
        Diagnostic(1, 1, :error, "extra tokens after end of expression")
    ]

    @test diagnostic("if\nfalse\nend") ==
        Diagnostic(3, 3, :error, "missing condition in `if`")
    @test diagnostic("if false\nelseif\nend") ==
        Diagnostic(16, 16, :error, "missing condition in `elseif`")

    @test diagnostic("f(x::V) where {V) = x", allow_multiple=true) == [
        Diagnostic(17, 16, :error, "Expected `}` or `,`")
        Diagnostic(17, 21, :error, "extra tokens after end of expression")
    ]
    @test diagnostic("[1)", allow_multiple=true) == [
        Diagnostic(3, 2, :error, "Expected `]` or `,`")
        Diagnostic(3, 3, :error, "extra tokens after end of expression")
    ]
    # Array separators: the comma can be the mistake as well as the space (#45520)
    @test diagnostic("[0, -im; im 0]") ==
        Diagnostic(12, 11, :error, "cannot mix comma and space separators in an array expression")
    @test diagnostic("T[a, b c; d e f]") ==
        Diagnostic(7, 6, :error, "cannot mix comma and space separators in an array expression")
    @test diagnostic("[a, b\n c d]") == Diagnostic(6, 5, :error, "Expected `]` or `,`")
    @test diagnostic("[a, b ") == Diagnostic(6, 5, :error, "Expected `]` or `,`")
    @test diagnostic("f(x, y z)") == Diagnostic(7, 6, :error, "Expected `)` or `,`")
    @test diagnostic("f(x, y #=hi=#\ng(z)") == Diagnostic(7, 6, :error, "Expected `)` or `,`")
    @test diagnostic("(x, y \nz") == Diagnostic(6, 5, :error, "Expected `)` or `,`")
    @test diagnostic("function f(x, y \nz end") == Diagnostic(16, 15, :error, "Expected `)` or `,`")
    # No `,` is suggested if the unexpected token is one (JuliaLang/julia#62479)
    @test diagnostic("f(,)") == Diagnostic(3, 2, :error, "Expected `)`")
    @test diagnostic("(,)") == Diagnostic(2, 1, :error, "Expected `)`")
    @test diagnostic("f(;,)") == Diagnostic(4, 3, :error, "Expected `)`")
    @test diagnostic("f(x,\n, y)") == Diagnostic(5, 4, :error, "Expected `)`")
    @test diagnostic("[x,,y]") == Diagnostic(4, 3, :error, "Expected `]`")
    @test diagnostic("T{,}") == Diagnostic(3, 2, :error, "Expected `}`")

    @test diagnostic("sin. (1)") ==
        Diagnostic(5, 5, :error, "whitespace is not allowed here")
    @test diagnostic("x [i]") ==
        Diagnostic(2, 2, :error, "whitespace is not allowed here")
    @test diagnostic("\nf() [i]") ==
        Diagnostic(5, 5, :error, "whitespace is not allowed here")
    @test diagnostic("\nf() (i)") ==
        Diagnostic(5, 5, :error, "whitespace is not allowed here")
    @test diagnostic("\nf() .i") ==
        Diagnostic(5, 5, :error, "whitespace is not allowed here")
    @test diagnostic("\nf() {i}") ==
        Diagnostic(5, 5, :error, "whitespace is not allowed here")
    @test diagnostic("\n@ m") ==
        Diagnostic(3, 3, :error, "whitespace is not allowed here")
    @test diagnostic("\nusing a .b") ==
        Diagnostic(9, 9, :error, "whitespace is not allowed here")

    @test diagnostic("const x") ==
        Diagnostic(1, 7, :error, "expected assignment after `const`")
    @test diagnostic("global const x") ==
        Diagnostic(1, 14, :error, "expected assignment after `const`")

    @test diagnostic("(for i=1; println())", allow_multiple=true) == [
        Diagnostic(20, 19, :error, "Expected `end`")
        Diagnostic(2, 4, :note, "to close this block")
    ]
    @test diagnostic("(try i=1; println())", allow_multiple=true) == [
        Diagnostic(2, 19, :error, "try without catch or finally")
        Diagnostic(20, 19, :error, "Expected `end`")
        Diagnostic(2, 4, :note, "to close this block")
    ]

    let msg = "invalid iteration spec: destructuring requires parentheses, as in `(x, y) in iter`"
        @test diagnostic("[x for x, y in z]") == Diagnostic(7, 11, :error, msg)
        @test diagnostic("for x, y, z = w; end") == Diagnostic(4, 11, :error, msg)
        @test diagnostic("for i, (a, b) in z end") == Diagnostic(4, 13, :error, msg)
    end
    let msg = "invalid iteration spec: expected one of `=` `in` or `∈`"
        @test diagnostic("[x for x in y, 1]") == Diagnostic(17, 16, :error, msg)
        @test diagnostic("[x for x in y, 1, 2]") == Diagnostic(17, 19, :error, msg)
    end

    @test diagnostic("\"\$(x,y)\"") ==
        Diagnostic(3, 7, :error, "invalid interpolation syntax")

    @test diagnostic("", rule=:statement) ==
        Diagnostic(1, 0, :error, "premature end of input")
    @test diagnostic("", rule=:atom) ==
        Diagnostic(1, 0, :error, "premature end of input")

    # `..` immediately followed by another operator must be space-separated, as
    # the lexer no longer glues the dots into a single `..` token (#573)
    @test diagnostic("a..+b") ==
        Diagnostic(4, 3, :error, "`..` here is interpreted as a binary operator. A space is required if followed by another operator.")
    @test diagnostic("a..−b") ==
        Diagnostic(4, 3, :error, "`..` here is interpreted as a binary operator. A space is required if followed by another operator.")
end

# `begin` is an index inside `T[...]`, so it doesn't start a block (#46364, #37058)
@testset "`begin ... end` block inside `T[...]`" begin
    hint = " (inside `T[...]`, `begin` is an index; use `let; ... end` for a block)"
    @test diagnostic("T[begin 1 end]", only_first=true) ==
        Diagnostic(10, 9, :error, "Expected `]`" * hint)
    @test diagnostic("T[begin\n x = 1; x\nend for i in y]", only_first=true) ==
        Diagnostic(19, 18, :error, "Expected `]`" * hint)
    @test diagnostic("T[x->begin; -x end]", only_first=true) ==
        Diagnostic(15, 14, :error, "Expected `]`" * hint)
    @test diagnostic("T[1, begin\n 2\nend]") ==
        Diagnostic(11, 10, :error, "Expected `]` or `,`" * hint)
    @test diagnostic("T[1, begin -2\nend]") ==
        Diagnostic(14, 13, :error, "Expected `]` or `,`" * hint)
    @test diagnostic("T[(1, x->x^2), (2, x->begin x^2 end)]") ==
        Diagnostic(28, 27, :error, "Expected `)` or `,`" * hint)
    @test diagnostic("T[1, begin (2) end]", only_first=true) ==
        Diagnostic(11, 11, :error, "whitespace is not allowed here" * hint)
    @test diagnostic("T[x ? begin 1 end : 2]", only_first=true) ==
        Diagnostic(12, 11, :error, "`:` expected in `?` expression" * hint)
    # What the hint suggests
    @test diagnostic("T[let; 1 end, (2, let; 3 end), x ? let; (4) end : 5]",
                     allow_multiple=true) == []

    # No hint if `begin` is not the problem
    @test diagnostic("a[begin:end-1 end]", only_first=true) ==
        Diagnostic(14, 13, :error, "Expected `]`")
    @test diagnostic("a[begin, 1\nend]") == Diagnostic(11, 10, :error, "Expected `]` or `,`")
    @test diagnostic("a[1, x.begin\nx.end]") == Diagnostic(13, 12, :error, "Expected `]` or `,`")
    @test diagnostic("a[f(begin ), 1\nend]") == Diagnostic(15, 14, :error, "Expected `]` or `,`")
    @test diagnostic("a[1, begin ") == Diagnostic(11, 10, :error, "Expected `]` or `,`")
end

@testset "missing `end`" begin
    # The note points to the keyword which starts the innermost unclosed block
    @testset "$keyword" for (before, keyword, after) in [
            ("x = ",   "begin",      "\n a"),
            ("",       "quote",      "\n a"),
            ("",       "while",      " x\n a"),
            ("",       "for",        " x in y\n a"),
            ("",       "let",        " x = 1\n a"),
            ("",       "if",         " x\n a"),
            ("",       "if",         " x\n a\nelseif y\n b\nelse\n c"),
            ("",       "function",   " f()\n a"),
            ("",       "macro",      " m()\n a"),
            ("",       "abstract",   " type A"),
            ("",       "primitive",  " type A 8"),
            ("",       "struct",     " A\n a"),
            ("",       "mutable",    " struct A\n a"),
            ("",       "typegroup",  "\n struct A end"),
            ("",       "module",     " A\n a"),
            ("",       "baremodule", " A\n a"),
            ("",       "try",        "\n a\ncatch\n b"),
            ("f(x)  ", "do",         " y\n a"),
        ]
        block = before * keyword * after * "\n"
        for outer in ("", "function g()\n")
            str = outer * block
            i = ncodeunits(outer * before) + 1
            n = ncodeunits(str)
            @test diagnostic(str, allow_multiple=true, version=v"1.14")[1:2] == [
                Diagnostic(n+1, n, :error, "Expected `end`")
                Diagnostic(i, i + ncodeunits(keyword) - 1, :note, "to close this block")
            ]
        end
        @test diagnostic(block * "end", allow_multiple=true, version=v"1.14") == []
    end
    # An unexpected token is not a missing `end`
    @test diagnostic("begin\n a b\nend") == Diagnostic(9, 8, :error, "Expected `end`")
    @test diagnostic("if x\n a b\nelse\nend", only_first=true) ==
        Diagnostic(9, 8, :error, "Expected `end`")
    # Notes stay with their error when sorting by position
    @test diagnostic("begin\n a.[x]\n", allow_multiple=true) == [
        Diagnostic(8, 12, :error, "brackets are not allowed after `.`")
        Diagnostic(14, 13, :error, "Expected `end`")
        Diagnostic(1, 5, :note, "to close this block")
    ]
end

@testset "parser warnings" begin
    @test diagnostic("@(A)", only_first=true) ==
        Diagnostic(2, 4, :warning, "parenthesizing macro names is unnecessary")
    @test diagnostic("try finally catch a ; b end") ==
        Diagnostic(13, 23, :warning, "`catch` after `finally` will execute out of order")
    @test diagnostic("import .  .A") ==
        Diagnostic(9, 10, :warning, "space between dots in import path")
    @test diagnostic("import A .==") ==
        Diagnostic(9, 9, :warning, "space between dots in import path")
    @test diagnostic("import A.:+") ==
        Diagnostic(10, 10, :warning, "quoting with `:` is not required here")
    # No warnings for imports of `:` and parenthesized `(..)`
    @test diagnostic("import A.:, :", allow_multiple=true) == []
    @test diagnostic("import A: (..)", allow_multiple=true) == []
    @test diagnostic("import A: ..", allow_multiple=true, version=v"1.15") == []
    @test diagnostic("import A: ..", version=v"1.14") ==
        Diagnostic(11, 12, :error, "importing `..` without parentheses not supported in Julia version 1.14 < 1.15")
    @test diagnostic("import A.(:+)") ==
        Diagnostic(10, 13, :warning, "parentheses are not required here")
    @test diagnostic("export (x)") ==
        Diagnostic(8, 10, :warning, "parentheses are not required here")
    @test diagnostic("import :A") ==
        Diagnostic(8, 9, :error, "expected identifier")
    @test diagnostic("export :x") ==
        Diagnostic(8, 9, :error, "expected identifier")
    @test diagnostic("public = 4", version=v"1.11") ==
        diagnostic("public[7] = 5", version=v"1.11") ==
        diagnostic("public() = 6", version=v"1.11") ==
        Diagnostic(1, 6, :warning, "using public as an identifier is deprecated")

    @test diagnostic("a +% b", version=v"1.13") ==
        Diagnostic(2, 1, :error, "wrapping arithmetic operators `+%`, `-%`, and `*%` not supported in Julia version 1.13 < 1.14")
    @test diagnostic("a +% b", only_first=true, version=v"1.14") === nothing

    @test diagnostic("break +", only_first=true, version=v"1.13") ==
        Diagnostic(6, 7, :error, "unexpected token after break")
    @test diagnostic("break ()", only_first=true, version=v"1.13") ==
        Diagnostic(6, 7, :error, "unexpected token after break")
    @test diagnostic("continue +", only_first=true, version=v"1.13") ==
        Diagnostic(9, 10, :error, "unexpected token after continue")
    @test diagnostic("break label", only_first=true, version=v"1.13") ==
        Diagnostic(1, 11, :error, "labeled `break` and `continue` not supported in Julia version 1.13 < 1.14")

    @test diagnostic("break +", only_first=true, version=v"1.14") ==
        Diagnostic(7, 7, :error, "expected identifier for break label")
    @test diagnostic("continue +", only_first=true, version=v"1.14") ==
        Diagnostic(10, 10, :error, "expected identifier for break label")

    @test diagnostic("break f()", only_first=true, version=v"1.14") ==
        Diagnostic(8, 7, :error, "expected space after break label")

    @test diagnostic("continue f val", only_first=true, version=v"1.14") ==
        Diagnostic(11, 14, :error, "unexpected token after continue")
end

@testset "diagnostics for literal parsing" begin
    # Float overflow/underflow
    @test diagnostic("x = 10.0e1000;") ==
        Diagnostic(5, 13, :error, "overflow in floating point literal")
    @test diagnostic("x = 10.0f1000;") ==
        Diagnostic(5, 13, :error, "overflow in floating point literal")
    @test diagnostic("x = 10.0e-1000;") ==
        Diagnostic(5, 14, :warning, "underflow to zero in floating point literal")
    @test diagnostic("x = 10.0f-1000;") ==
        Diagnostic(5, 14, :warning, "underflow to zero in floating point literal")
    # Underflow boundary
    @test diagnostic("5e-324", allow_multiple=true) == []
    @test diagnostic("2e-324") ==
        Diagnostic(1, 6, :warning, "underflow to zero in floating point literal")

    # Char
    @test diagnostic("x = ''") ==
        Diagnostic(6, 5, :error, "empty character literal")
    @test diagnostic("x = 'abc'") ==
        Diagnostic(6, 8, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("x = '\\xq'") ==
        Diagnostic(6, 7, :error, "invalid hex escape sequence")
    @test diagnostic("x = '\\uq'") ==
        Diagnostic(6, 7, :error, "invalid unicode escape sequence")
    @test diagnostic("x = '\\Uq'") ==
        Diagnostic(6, 7, :error, "invalid unicode escape sequence")
    @test diagnostic("x = '\\777'") ==
        Diagnostic(6, 9, :error, "invalid octal escape sequence")
    @test diagnostic("x = '\\k'") ==
        Diagnostic(6, 7, :error, "invalid escape sequence")
    @test diagnostic("'\\", allow_multiple=true) == [
        Diagnostic(1, 2, :error, "unterminated character literal"),
        Diagnostic(2, 2, :error, "invalid escape sequence")
    ]
    # Missing closing quote (issue #53563)
    @test diagnostic("x = '") ==
        Diagnostic(6, 5, :error, "unterminated character literal")
    @test diagnostic("x = 'a") ==
        Diagnostic(5, 6, :error, "unterminated character literal")
    @test diagnostic("x = 'abc") ==
        Diagnostic(5, 8, :error, "unterminated character literal")
    @test diagnostic("'\n\n") ==
        Diagnostic(1, 3, :error, "unterminated character literal")
    @test diagnostic("x = 'a\ny = 2\n") ==
        Diagnostic(5, 13, :error, "unterminated character literal")
    # Whitespace before the closing quote, due to a tokenization error
    @test diagnostic("x in'cd '") ==
        Diagnostic(6, 7, :error, "character literal contains multiple characters; use double quotes for a string")
    # Various cases from Base
    @test diagnostic("'\\xff\\xff\\xff\\xff'") ==
        Diagnostic(2, 17, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\100\\42'") ==
        Diagnostic(2, 8, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\xff\\xff\\xff\\xff\\xff'") ==
        Diagnostic(2, 21, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'abcd'") ==
        Diagnostic(2, 5, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\uff\\xff'") ==
        Diagnostic(2, 9, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\xffa'") ==
        Diagnostic(2, 6, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\uffffa'") ==
        Diagnostic(2, 8, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\U00002014a'") ==
        Diagnostic(2, 12, :error, "character literal contains multiple characters; use double quotes for a string")
    @test diagnostic("'\\1000'") ==
        Diagnostic(2, 6, :error, "character literal contains multiple characters; use double quotes for a string")

    # String
    @test diagnostic("x = \"abc\\xq\"") ==
        Diagnostic(9, 10, :error, "invalid hex escape sequence")
    @test diagnostic("x = \"abc\\uq\"") ==
        Diagnostic(9, 10, :error, "invalid unicode escape sequence")
    @test diagnostic("x = \"abc\\Uq\"") ==
        Diagnostic(9, 10, :error, "invalid unicode escape sequence")
    @test diagnostic("x = \"abc\\777\"") ==
        Diagnostic(9, 12, :error, "invalid octal escape sequence")
    @test diagnostic("x = \"abc\\k\"") ==
        Diagnostic(9, 10, :error, "invalid escape sequence")
    @test diagnostic("x = \"abc\\k \\k\"", allow_multiple=true) == [
        Diagnostic(9, 10, :error, "invalid escape sequence"),
        Diagnostic(12, 13, :error, "invalid escape sequence")
    ]
    @test diagnostic("\"\$x෴  \"") ==
        Diagnostic(4, 6, :error, "interpolated variable ends with invalid character; use `\$(...)` instead")

    # Missing closing delimiter: start at the opening one
    for (str, fbyte) in [
            "x = \"abc\ny\n"        => 5,
            "x = \"\"\"abc\ny\n"    => 5,
            "x = `abc\ny\n"         => 5,
            "x = r\"abc\ny\n"       => 6,
            "x = \"\$y\n\$(z)\n"    => 5,
            "x = \"\"\"\n  a\n  b"  => 5,
            "x = \""                => 5,
            "\"a\" \"b"             => 5,
        ]
        @test diagnostic(str) ==
            Diagnostic(fbyte, ncodeunits(str), :error, "unterminated string literal")
    end
    @test diagnostic("x = var\"abc\ny\n") ==
        Diagnostic(5, 14, :error, "unterminated `var\"\"` identifier")
    # An error inside of the string comes first
    @test diagnostic("\"\\k \$x\n", allow_multiple=true) == [
        Diagnostic(2, 3, :error, "invalid escape sequence"),
        Diagnostic(8, 7, :error, "unterminated string literal")
    ]
    @test diagnostic("\"\$(f(x)\n", allow_multiple=true) == [
        Diagnostic(8, 7, :error, "Expected `)` or `,`"),
        Diagnostic(8, 7, :error, "unterminated string literal")
    ]
    # Positions after a misplaced `@`, which the parser deletes
    @test diagnostic("@A.@b.c \"abc", allow_multiple=true)[end] ==
        Diagnostic(9, 12, :error, "unterminated string literal")
    @test diagnostic("@A.@b.c \"\\k\"", allow_multiple=true)[end] ==
        Diagnostic(10, 11, :error, "invalid escape sequence")
    # The inner string is unterminated, and the outer one as a consequence
    @test diagnostic("\"\$(\"x\n", allow_multiple=true) == [
        Diagnostic(4, 6, :error, "unterminated string literal"),
        Diagnostic(7, 6, :error, "Expected `)` or `,`"),
        Diagnostic(7, 6, :error, "unterminated string literal")
    ]
end

@testset "diagnostic printing" begin
    stream = JuliaSyntax.ParseStream("a -- b -- c")
    JuliaSyntax.parse!(stream)
    @test sprint(JuliaSyntax.show_diagnostics, stream) == """
        # Error @ line 1:3
        a -- b -- c
        # └┘ ── invalid operator
        # Error @ line 1:8
        a -- b -- c
        #      └┘ ── invalid operator"""

    stream = JuliaSyntax.ParseStream("a -- b")
    JuliaSyntax.parse!(stream)
    fname = "test.jl"
    sf = SourceFile(stream, filename=fname)
    url = JuliaSyntax._file_url(fname)
    @test sprint(JuliaSyntax.show_diagnostics, stream.diagnostics, sf,
                 context=:color=>true) == """
        \e[90m# Error @ \e[0;0m\e]8;;$url#1:3\e\\\e[90mtest.jl:1:3\e[0;0m\e]8;;\e\\
        a \e[48;2;120;70;70m--\e[0;0m b
        \e[90m# └┘ ── \e[0;0m\e[91minvalid operator\e[0;0m"""

    if Sys.isunix()
        tempdirname = mktempdir()
        cd(tempdirname) do
            rm(tempdirname)
            # Test _file_url doesn't fail with nonexistent directories
            @test isnothing(JuliaSyntax._file_url(joinpath("__nonexistent__", "test.jl")))
        end
    end
end
