# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
import REPL, REPL.REPLCompletions
import Markdown

function get_help_io(input, mod=Main)
    buf = IOBuffer()
    eval(REPL.helpmode(buf, input, mod))
    String(take!(buf))
end
get_help_standard(input) = string(eval(REPL.helpmode(IOBuffer(), input)))

@testset "symbol completion" begin
    @test startswith(get_help_io("α"), "\"α\" can be typed by \\alpha<tab>\n")
    @test startswith(get_help_io("🐨"), "\"🐨\" can be typed by \\:koala:<tab>\n")
    @test startswith(get_help_io("ᵞ₁₂₃¹²³α"), "\"ᵞ₁₂₃¹²³α\" can be typed by \\^gamma<tab>\\_123<tab>\\^123<tab>\\alpha<tab>\n")

    # Check that all symbols with several completions have a canonical mapping (#39148)
    symbols = values(REPLCompletions.latex_symbols)
    duplicates = [v for v in unique(symbols) if count(==(v), symbols) > 1]
    @test all(duplicates .∈ Ref(keys(REPLCompletions.symbols_latex_canonical)))
end

@testset "help for comments, broadcast booleans and LaTeX" begin
    @test startswith(get_help_standard("#= text"), "```julia\n#= =#\n```")
    @test startswith(get_help_standard("# text"), "```julia\n#\n```")
    @test get_help_standard("x .|| y") ==
        "`x .|| y` broadcasts the boolean operator `||` to `x` and `y`. See [`broadcast`](@ref).\n"
    @test sprint(REPL.repl_latex, "x̂₂") == "\"x̂₂\" can be typed by x\\hat<tab>\\_2<tab>\n\n"
    @test sprint(io -> Markdown.term(io, REPL.Message("hi"), 80)) == "hi"
    @test first(string.(REPL.doc_completions(:sin))) == "sin"
end

@testset "help for calls with an empty argument" begin # issue #52956
    @test get_help_standard("@NamedTuple{}") == get_help_standard("@NamedTuple")
    for arg in ("{}", "[]", "()", "(;)")
        @test get_help_standard("@time $arg") == get_help_standard("@time")
        @test string(eval(Meta.parse("@doc isempty($arg)"))) == string(@doc isempty(::Any))
    end
end

@testset "docsearch" begin
    @test REPL.docsearch(:abc, "b")
    @test !REPL.docsearch(nothing, "b")
    @test REPL.docsearch(["x", :yb], "b")
    @test !REPL.docsearch(["x"], "b")
    @test (@test_logs (:warn, "Unable to search documentation of type $Int") REPL.docsearch(1, "b")) == false
    # the string is searched for literally, also if it contains `\E`
    @test occursin("Base.println", sprint(REPL.apropos, "PRINTLN("))
    @test isempty(sprint(REPL.apropos, "no such docs\\E|println"))
end

@testset "quoting in doc search" begin
    str = get_help_io("mutable s")
    @test occursin("'mutable struct'", str)
    @test occursin("Couldn't find 'mutable s'", str)
end

# The best match is printed even if it does not fit in the terminal (#47158)
@testset "suggestions that do not fit in the terminal" begin
    for columns in (1, 20)
        buf = IOBuffer()
        io = IOContext(buf, :displaysize => (24, columns))
        eval(REPL.helpmode(io, "mutable s"))
        lines = split(String(take!(buf)), '\n'; keepempty=false)
        @test lines[1] == "search: 'mutable struct'"
        @test lines[2] == "Couldn't find 'mutable s'"
        eval(REPL.helpmode(io, "prinln"))
        lines = split(String(take!(buf)), '\n'; keepempty=false)
        @test occursin(r"^Perhaps you meant \S+$", lines[end])
    end
end

@testset "non-loaded packages in doc search" begin
    temp_package = mktempdir()
    write(joinpath(temp_package, "Project.toml"),
        """
        name = "FooPackage"
        uuid = "2e6e0b2d-0e7f-4b7f-9f3b-6f3f3f3f3f3f"
        """)
    mkpath(joinpath(temp_package, "src"))
    write(joinpath(temp_package, "src", "FooPackage.jl"),
        """
        module FooPackage
        end
        """)
    push!(LOAD_PATH, temp_package)
    str = get_help_io("FooPackage")
    @test occursin("Couldn't find FooPackage, but a loadable package with that name exists.", str)
    @test pop!(LOAD_PATH) == temp_package
end

@testset "Check @var_str also completes to var\"\" in REPL.doc_completions()" begin
    checks = ["var", "raw", "r"]
    symbols = "@" .* checks .* "_str"
    results = checks .* "\"\""
    for (i,r) in zip(symbols,results)
        @test r ∈ string.(REPL.doc_completions(i))
    end
end
@testset "fuzzy score" begin
    # https://github.com/JunoLab/FuzzyCompletions.jl/issues/7
    # shouldn't throw when there is a space in a middle of query
    @test (REPL.matchinds("a ", "a file.txt"); true)
    @test isapprox(REPL.fuzzyscore("abcdef", ""), 0.0; atol=0.001)
    @test 0.8 < REPL.fuzzyscore(
    "supercalifragilisticexpialidocious",
    "bupercalifragilisticexpialidocious"
    ) < 1.0

    # Unicode
    @test 1.0 > REPL.fuzzyscore("αkδψm", "αkδm") > 0.0
    @test 1.0 > REPL.fuzzyscore("αkδψm", "α") > 0.0

    exact_match_export = REPL.fuzzyscore("thing", REPL.AccessibleBinding(:thing))
    exact_match_public = REPL.fuzzyscore("thing", REPL.AccessibleBinding("A", "thing"))
    inexact_match_export = REPL.fuzzyscore("thing", REPL.AccessibleBinding(:thang))
    inexact_match_public = REPL.fuzzyscore("thing", REPL.AccessibleBinding("A", "thang"))
    @test exact_match_export > exact_match_public > inexact_match_export > inexact_match_public
    @test exact_match_export ≈ 1.0
end

@testset "string distance skips a shared prefix" begin
    distance(a, b) = REPL.string_distance(a, length(a), b, length(b))

    @test distance("kitten", "sitting") == 3
    @test distance("abc", "acb") == 1

    # a prefix shared by both strings contributes nothing, so skipping it must not
    # change the distance
    for (a, b) in (("kitten", "sitting"), ("abc", "acb"), ("αkδψm", "αkδm"), ("", "abc")),
        prefix in ("x", "prefix_", "αβ")

        @test distance(prefix * a, prefix * b) == distance(a, b)
    end
end

@testset "Unicode doc lookup (#41589)" begin
    @test REPL.lookup_doc(:(÷=)) isa Markdown.MD
end

@testset "#44009" begin
    R = Complex{<:Integer}
    b = REPL.Binding(@__MODULE__, :R)
    @test REPL.summarize(b, Tuple{}) isa Markdown.MD
end

@testset "Struct field help (#51178)" begin
    struct StructWithNoFields end
    struct StructWithOneField
        field1
    end
    struct StructWithTwoFields
        field1
        field2
    end
    struct StructWithThreeFields
        field1
        field2
        field3
    end

    @test endswith(get_help_standard("StructWithNoFields.not_a_field"), "StructWithNoFields` has no fields.\n")
    @test endswith(get_help_standard("StructWithOneField.not_a_field"), "StructWithOneField` has field `field1`.\n")
    @test endswith(get_help_standard("StructWithTwoFields.not_a_field"), "StructWithTwoFields` has fields `field1`, and `field2`.\n")
    @test endswith(get_help_standard("StructWithThreeFields.not_a_field"), "StructWithThreeFields` has fields `field1`, `field2`, and `field3`.\n")

    # Shouldn't error if the struct doesn't have any field documentations at all.
    @test endswith(get_help_standard("Int.not_a_field"), "`$Int` has no fields.\n")
end

@testset "Parametric struct field help (#59524)" begin
    "NonParametricStruct docstring"
    struct NonParametricStruct
        "field_x docstring"
        field_x::Float64
    end

    "ParametricStruct docstring"
    struct ParametricStruct{T<:Real}
        "field_y docstring"
        field_y::T
    end

    @test occursin("field_x docstring", get_help_standard("NonParametricStruct.field_x"))
    @test occursin("field_y docstring", get_help_standard("ParametricStruct.field_y"))
    @test endswith(get_help_standard("ParametricStruct.not_a_field"), "ParametricStruct` has field `field_y`.\n")
end

module FieldAccessHelp
    using Markdown
    "Documented docstring"
    struct Documented{T}
        "field a docstring"
        a::T
        b
    end
    "callback(::Int) docstring"
    callback(::Int) = 1
    "callback(::String) docstring"
    callback(::String) = 2
    struct CustomDocs
        n
    end
    Base.Docs.getdoc(c::CustomDocs) = Markdown.parse("CustomDocs number $(c.n)")
    struct OwnDocMethod end # like the objects of PyCall
    Base.Docs.doc(::OwnDocMethod) = Markdown.parse("OwnDocMethod docs")
    Base.Docs.getdoc(::OwnDocMethod) = error("no docs")
    mutable struct Undefined
        x
        Undefined() = new()
    end
    struct Properties end
    Base.getproperty(::Properties, name::Symbol) =
        name === :callback ? callback : error("no property $name")
    calls = 0
    documented() = (global calls += 1; Documented{Int}(1, CustomDocs(7)))

    # Packages define methods of `Docs.Binding` for their own objects.
    # GAP.jl: an object with its own help
    struct ManualEntry
        name::Symbol
    end
    Base.Docs.doc(entry::ManualEntry, sig::Type = Union{}) = Text("manual entry for $(entry.name), $sig")
    "Manual docstring"
    struct Manual
        "Size field docstring"
        Size
    end
    Base.Docs.Binding(::Manual, name::Symbol) = ManualEntry(name)
    Base.Docs.getdoc(::Manual) = nothing
    # LazyModules.jl: the name in the module that is behind the object
    module Loaded
        "constant docstring"
        const constant = 1
        "f(::Int) docstring"
        f(::Int) = 1
        "f(::String) docstring"
        f(::String) = 2
    end
    struct Lazy end
    Base.Docs.Binding(::Lazy, name::Symbol) = Base.Docs.Binding(Loaded, name)
    Base.getproperty(::Lazy, name::Symbol) = getglobal(Loaded, name)
    # A type, a property name of any type, and help without a method for signatures
    struct ShortEntry end
    Base.Docs.doc(::ShortEntry) = Text("short entry")
    struct TypeWithBinding{T}
        x::T
    end
    Base.Docs.Binding(::Type{<:TypeWithBinding}, name) = ShortEntry()
end
@testset "help for fields of any type or object (#51180, #29478)" begin
    help(input) = string(Core.eval(FieldAccessHelp, REPL.helpmode(IOBuffer(), input, FieldAccessHelp)))
    helpdoc(input) = string(Core.eval(FieldAccessHelp, :(@doc $(Meta.parse(input)))))
    D = "$FieldAccessHelp.Documented"

    # The type doesn't have to be a plain name
    for T in ("Documented{Int}", "(Documented{T} where T)", "typeof(documented())")
        @test help("$T.a") == "field a docstring\n"
    end
    @test helpdoc("Documented{Int}.a") == "field a docstring\n"
    @test help("Documented{Int}.c") == "`$D{$Int}` has fields `a`, and `b`.\n"
    @test help("@NamedTuple{a::Int}.b") == "`@NamedTuple{a::$Int}` has field `a`.\n"

    # A field of an object: its docstring, or else help for the value
    @test help("Documented(1, 2).a") == "field a docstring\n"
    @test helpdoc("Documented(1, 2).a") == "field a docstring\n"
    @test help("Documented(1, 2).b") == get_help_standard("$Int")
    @test help("Documented(1, callback).b(\"\")") == "callback(::String) docstring\n"
    @test help("Documented(1, Documented).b(1, 2)") == "Documented docstring\n"
    @test help("Documented(1, CustomDocs(3)).b") == "CustomDocs number 3\n"
    @test help("Documented(1, CustomDocs(3)).b(1)") == "CustomDocs number 3\n"
    @test help("Documented(1, OwnDocMethod()).b") == "OwnDocMethod docs\n"
    @test help("Properties().callback(1)") == "callback(::Int) docstring\n"
    @test help("(; x = Documented(1, 2)).x.a") == "field a docstring\n"

    # No such field or property, or no value
    @test help("Documented(1, 2).c") == "`$D{$Int}` has fields `a`, and `b`.\n"
    @test help("Undefined().x") == "`$FieldAccessHelp.Undefined` has field `x`.\n"
    @test help("Properties().x") == "`$FieldAccessHelp.Properties` has no fields.\n"
    @test help("(; x = 1).y") == "`@NamedTuple{x::$Int}` has field `x`.\n"
    @test help("(; x = 1).\"x\"") == "`@NamedTuple{x::$Int}` has field `x`.\n"

    # A method of `Docs.Binding` for the object or type has priority
    @test help("Manual(1).Size") == "manual entry for Size, Union{}"
    @test help("Manual(1).Size(1)") == "manual entry for Size, Tuple{$Int}"
    @test help("Manual(1).Order") == helpdoc("Manual(1).Order") == "manual entry for Order, Union{}"
    @test help("(; x = Manual(1)).x.Size") == "manual entry for Size, Union{}"
    @test help("Lazy().constant") == helpdoc("Lazy().constant") == "constant docstring\n"
    @test help("Lazy().f(\"\")") == "f(::String) docstring\n"
    @test contains(help("Lazy().g"), "Binding `$FieldAccessHelp.Loaded.g` does not exist.")
    @test help("TypeWithBinding{Int}.x") == help("TypeWithBinding.\"x\"") == "short entry"
    @test help("TypeWithBinding(1).x") == get_help_standard("$Int")

    # The object is evaluated only once
    FieldAccessHelp.calls = 0
    @test help("documented().b") == "CustomDocs number 7\n"
    @test FieldAccessHelp.calls == 1
end

module InternalWarningsTests

    module A
        public B, B3
        module B
            public e
            c = 4
            "d is 5"
            d = 5
            "e is 6"
            e = 6
        end

        module B2
            module C
                public e
                d = 1
                "e is 2"
                e = 2
            end
        end

        module B3 end
    end

    using Test, REPL
    @testset "internal warnings" begin
        header = "!!! warning\n    The following bindings may be internal; they may change or be removed in future versions:\n\n"
        prefix(warnings) = header * join("      * `$(@__MODULE__).$w`\n" for w in warnings) * "\n\n"
        docstring(input) = string(eval(REPL.helpmode(IOBuffer(), input, @__MODULE__)))

        @test docstring("A") == "No docstring or readme file found for internal module `$(@__MODULE__).A`.\n\n# Public names\n\n`B`, `B3`\n"
        @test docstring("A.B") == "No docstring or readme file found for public module `$(@__MODULE__).A.B`.\n\n# Public names\n\n`e`\n"
        @test startswith(docstring("A.B.c"), prefix(["A.B.c"]))
        @test startswith(docstring("A.B.d"), prefix(["A.B.d"]))
        @test docstring("A.B.e") == "e is 6\n"
        @test startswith(docstring("A.B2"), prefix(["A.B2"]))
        @test startswith(docstring("A.B2.C"), prefix(["A.B2", "A.B2.C"]))
        @test startswith(docstring("A.B2.C.d"), prefix(["A.B2", "A.B2.C", "A.B2.C.d"]))
        @test startswith(docstring("A.B2.C.e"), prefix(["A.B2", "A.B2.C"]))
        @test docstring("A.B3") == "No docstring or readme file found for public module `$(@__MODULE__).A.B3`.\n\nModule does not have any public names.\n"
        @test startswith(docstring("A.B.c()"), prefix(["A.B.c"]))
    end
end

# Issue #51344, don't print "internal binding" warning for non-existent bindings.
@test string(eval(REPL.helpmode("Base.no_such_symbol"))) == "No documentation found.\n\nBinding `Base.no_such_symbol` does not exist.\n"

module AliasUsingTests
    using Base: sum as sun
end
@testset "alias in using" begin
    docstr = string(eval(REPL.helpmode(IOBuffer(), "sun", AliasUsingTests)))
    @test contains(docstr, "sum")
    @test !contains(docstr, "No documentation found.")
end

# As above, but the renamed name is exported, and visible because of a plain `using`.
module RenamedExportOrigin
    "func docstring"
    func() = 1
    "decoy docstring"
    decoy() = 2
    "constant docstring"
    const constant = 3
    "variable docstring"
    global variable = 4
    "undefined docstring"
    global undefined
    "Param docstring"
    struct Param{T} end
    "mac docstring"
    macro mac() end
end
module RenamedExport
    using ..RenamedExportOrigin: func as decoy, func as func2, constant as constant2,
        variable as variable2, undefined as undefined2, Param as Param2, @mac as @mac2
    export decoy, func2, constant2, variable2, undefined2, Param2, @mac2
end
module RenamedExportUser
    using ..RenamedExport
end
module RenamedExportAgain
    using ..RenamedExport
    export func2
end
module RenamedExportTwice
    using ..RenamedExportAgain: func2 as func3
    export func3
end
module RenamedExportTwiceUser
    using ..RenamedExportTwice
end
@testset "renamed exports resolve docstring" begin
    @testset "$mod.$name" for (mod, name, origin) in (
            (RenamedExportUser, "decoy", "func"),
            (RenamedExportUser, "func2", "func"),
            (RenamedExportUser, "constant2", "constant"),
            (RenamedExportUser, "variable2", "variable"),
            (RenamedExportUser, "undefined2", "undefined"),
            (RenamedExport, "undefined2", "undefined"),
            (RenamedExportUser, "Param2", "Param"),
            (RenamedExportUser, "@mac2", "@mac"),
            (RenamedExportTwiceUser, "func3", "func"))
        @test Base.Docs.Binding(mod, Symbol(name)) === Base.Docs.Binding(RenamedExportOrigin, Symbol(origin))
        @test Base.Docs.hasdoc(mod, Symbol(name))
        docstr = string(eval(REPL.helpmode(IOBuffer(), name, mod)))
        @test docstr == "$(lstrip(origin, '@')) docstring\n"
    end
end

# Regression: by-name re-exports without `as`-rename must keep normalising
# the binding through the full import chain.
module ChainedReexportInner
    """
        target

    chained re-export docstring
    """
    const target = 42
end
module ChainedReexportMid
    import ..ChainedReexportInner: target
end
module ChainedReexportOuter
    import ..ChainedReexportMid: target
end
@testset "chained by-name re-export resolves docstring" begin
    docstr = string(eval(REPL.helpmode(IOBuffer(), "target", ChainedReexportOuter)))
    @test contains(docstr, "chained re-export docstring")
    @test !contains(docstr, "No documentation found")
    # All three modules in the chain must produce the same canonical Binding.
    inner_b = Base.Docs.Binding(ChainedReexportInner, :target)
    outer_b = Base.Docs.Binding(ChainedReexportOuter, :target)
    @test inner_b.mod === outer_b.mod
    @test inner_b.var === outer_b.var
end

# Regression: `as`-rename composed with a plain re-export, in either order.
module RenameOrigin
    """
        renamed_origin

    renamed_origin docstring
    """
    renamed_origin() = 1
end
module RenameThenReexportMid
    using ..RenameOrigin: renamed_origin as renamed_alias
end
module RenameThenReexportOuter
    using ..RenameThenReexportMid: renamed_alias
end
module ReexportThenRenameMid
    using ..RenameOrigin: renamed_origin
end
module ReexportThenRenameOuter
    using ..ReexportThenRenameMid: renamed_origin as renamed_alias
end
@testset "chained renamed re-exports resolve docstring" begin
    origin_b = Base.Docs.Binding(RenameOrigin, :renamed_origin)
    for outr in (RenameThenReexportOuter, ReexportThenRenameOuter)
        b = Base.Docs.Binding(outr, :renamed_alias)
        @test b.mod === origin_b.mod
        @test b.var === origin_b.var
        docstr = string(eval(REPL.helpmode(IOBuffer(), "renamed_alias", outr)))
        @test contains(docstr, "renamed_origin docstring")
        @test !contains(docstr, "No documentation found")
    end
end

# issue #60102: names that are the same constant in several `using`ed modules
module MultiSource60102
    export Inner, func, @mac, Typ, Param
    "Inner docstring 60102"
    module Inner end
    "func docstring 60102"
    func() = 1
    "mac docstring 60102"
    macro mac() end
    "Typ docstring 60102"
    struct Typ end
    "Param docstring 60102"
    struct Param{T} end
end
module MultiSourceAlias60102
    import ..MultiSource60102 as M
    export func, @mac, Typ, Param
    const func = M.func
    const var"@mac" = M.var"@mac"
    const Typ = M.Typ
    const Param = M.Param
end
module MultiSourceUser60102
    using ..MultiSource60102, ..MultiSource60102.Inner, ..MultiSourceAlias60102
end
@testset "help for constants with several sources (#60102)" begin
    @testset "$name" for name in ("Inner", "func", "@mac", "Typ", "Param")
        docstr = string(eval(REPL.helpmode(IOBuffer(), name, MultiSourceUser60102)))
        @test contains(docstr, "$(lstrip(name, '@')) docstring 60102")
        @test Base.Docs.hasdoc(MultiSourceUser60102, Symbol(name))
    end
end

module TestSuggestPublic
    export dingo
    public dango
    dingo(x) = x + 1
    dango(x) = x = 2
end
using .TestSuggestPublic
helplines(s) = map(strip, split(get_help_io(s, @__MODULE__), '\n'; keepempty=false))
@testset "search lists public names" begin
    lines = helplines("dango")
    # Ensure that public names that exactly match the search query are listed first
    # even if they aren't exported, as long as no exact exported/local match exists
    @test startswith(lines[1], "search: TestSuggestPublic.dango dingo")
    @test lines[2] == "Couldn't find dango"  # 🙈🍡
    @test startswith(lines[3], "Perhaps you meant TestSuggestPublic.dango, dingo")
end
dango() = "🍡"
@testset "search prioritizes exported names" begin
    # Prioritize exported/local names if they exactly match
    lines = helplines("dango")
    @test startswith(lines[1], "search: dango TestSuggestPublic.dango dingo")
end
@testset "only similar names are suggested" begin
    candidates = map(REPL.AccessibleBinding, [:pointer, :print, :println, :findmax])
    @test string.(REPL.levsort("prinnln", candidates)) == ["println", "print"]
    @test string.(REPL.levsort("prinnln", candidates[2:3])) == ["println", "print"]
    @test isempty(REPL.levsort("zzqqzzqqxxjj", candidates))
    @test helplines("zzqqzzqqxxjj") == ["search:", "Couldn't find zzqqzzqqxxjj"]
end

module TestSuggestUnresolved
    module A
        export ambiguous_name
        ambiguous_name(x::Int) = x + 1
    end
    module B
        export ambiguous_name, undefined_export
        public undefined_public
        ambiguous_name(x::String) = x
    end
    using .A, .B
    global unassigned_name
end
@testset "names that do not resolve are not suggested as they are (#22155, #36633)" begin
    help_text(s) = string(eval(REPL.helpmode(IOBuffer(), s, TestSuggestUnresolved)))
    help_lines(s) = map(strip, split(get_help_io(s, TestSuggestUnresolved), '\n'; keepempty=false))
    suggestions(line, pre) = split(chopprefix(line, pre), r", | or | "; keepempty=false)

    # An ambiguous name is accessible only when it is qualified
    lines = help_lines("ambiguous_name")
    qualified = ["A.ambiguous_name", "B.ambiguous_name"]
    @test issetequal(first(suggestions(lines[1], "search:"), 2), qualified)
    @test lines[2] == "Couldn't find ambiguous_name"
    @test issetequal(first(suggestions(lines[3], "Perhaps you meant"), 2), qualified)
    @test "ambiguous_name" ∉ [suggestions(lines[1], "search:"); suggestions(lines[3], "Perhaps you meant")]
    @test occursin("ambiguous_name` is ambiguous: two or more modules export", help_text("ambiguous_name"))

    # A name that is exported, public or explicitly imported, but not defined, does not exist
    @test_warn "undeclared at import time" @eval TestSuggestUnresolved import .B: undefined_public
    for name in ("undefined_export", "undefined_public")
        lines = help_lines(name)
        @test lines[2] == "Couldn't find $name"
        @test !any(contains(name), [lines[1]; lines[3:end]])
        @test occursin("$name` does not exist.", help_text(name))
    end

    # A global that was declared, but not assigned, does exist
    lines = help_lines("unassigned_name")
    @test startswith(lines[1], "search: unassigned_name")
    @test !any(contains("Couldn't find"), lines)
    @test occursin("unassigned_name` exists, but has not been assigned a value.", help_text("unassigned_name"))
end

@testset "readme of a module loaded from a bare file" begin
    mktempdir() do dir
        write(joinpath(dir, "BareReadmeMod.jl"), "__precompile__(false); module BareReadmeMod end")
        write(joinpath(dir, "README.md"), "Bare readme")
        pushfirst!(LOAD_PATH, dir)
        try
            m = Base.require(Base.PkgId("BareReadmeMod"))
            @test REPL.find_readme(m) == joinpath(dir, "README.md")
        finally
            popfirst!(LOAD_PATH)
        end
    end
end
