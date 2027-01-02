test_mod = Module()

const JL_DIR = joinpath(@__DIR__, "..")

# copied from JuliaSyntax/test/parse_packages.jl
function find_source_in_path(basedir)
    src_list = String[]
    for (root, _dirs, files) in walkdir(basedir)
        append!(src_list, (joinpath(root, f) for f in files
                               if endswith(f, ".jl") && (p = joinpath(root,f); !islink(p) && isfile(p))))
    end
    src_list
end

function find_diff(e1, e2, loc=Ref(LineNumberNode(0)))
    if expr_equal_forgiving(e1, e2)
        return nothing, nothing
    elseif !(e1 isa Expr && e2 isa Expr) ||
        e1.head !== e2.head ||
        length(e1.args) !== length(e2.args)
        return (e1, e2), (loc[])
    else
        for i in 1:length(e1.args)
            e1.args[i] isa LineNumberNode && (loc[] = e1.args[i])
            (diff, path) = find_diff(e1.args[i], e2.args[i], loc)
            isnothing(diff) || return (diff, (e1.head, i, path))
        end
    end
end

function test_each_in_path(test_f::Function, basedir)
    ran = 0
    for filepath in find_source_in_path(basedir)
        @testset "$(relpath(filepath, basedir))" begin
            str = try
                read(filepath, String)
            catch
                continue
            end
            ran += test_f(str)
        end
    end
    @test ran > 0
    nothing
end

# ignore_linenums=false is good for checking, but too noisy to use much
function expr_equal_forgiving(e1, e2; ignore_linenums=true)
    typeof(e1) == typeof(e2) || return false
    if e1 isa QuoteNode
        return expr_equal_forgiving(e1.value, e2.value; ignore_linenums)
    elseif e1 isa LineNumberNode && !ignore_linenums
        e1.file === nothing && (e1 = LineNumberNode(e1.line, :var""))
        e2.file === nothing && (e2 = LineNumberNode(e2.line, :var""))
    end
    !(e1 isa Expr) && return e1 == e2
    if ignore_linenums
        e1, e2 = let e1b = Expr(e1.head), e2b = Expr(e2.head)
            e1b.args = filter(x->!(x isa LineNumberNode), e1.args)
            e2b.args = filter(x->!(x isa LineNumberNode), e2.args)
            e1b, e2b
        end
    end

    e1.head === e2.head && length(e1.args) === length(e2.args) &&
        all(expr_equal_forgiving(a1, a2; ignore_linenums) for (a1, a2) in
                zip(e1.args, e2.args))
end

@testset "Expr<->EST" begin
    function roundtrip(e)
        JuliaLowering.est_to_expr(JuliaLowering.expr_to_est(e))
    end
    function roundtrip_eq(str)
        e_ref = try
            JuliaSyntax.parseall(Expr, str; filename="filename")
        catch _
            nothing
        end
        isnothing(e_ref) && return 0
        e_test = roundtrip(e_ref)
        pass = expr_equal_forgiving(e_test, e_ref)
        @test pass
        if !pass
            ((e_ref_min, e_test_min), indices) = find_diff(e_ref, e_test)
            @info "diff:" e_ref_min e_test_min indices # e_ref e_test
        end
        return 1
    end

    local expr_syntax = Any[
        LineNumberNode(1)
        :foo
        Expr(:foo, 1)
        GlobalRef(Core, :nothing)
        nothing
    ]

    local expr_wrappers = Function[
        identity
        x->QuoteNode(x)
        x->Expr(:function, x)
        x->Expr(:dummy, x)
    ]

    # TODO: `@ast_` escaping is broken
    unused = JuliaSyntax.parsestmt(SyntaxTree, "foo")
    local st_wrappers = Function[
        x->(@ast _ unused (x::value))
        x->(@ast _ unused [:inert x::value])
        x->(@ast _ unused [:function x::value])
    ]

    @testset "every basic case" begin
        for e in expr_syntax, w1 in expr_wrappers, w2 in expr_wrappers
            e_wrapped = w2(w1(e))
            @test roundtrip(e_wrapped) == e_wrapped
        end

        for e in expr_syntax, st_w in st_wrappers, e_w in expr_wrappers
            e_wrapped = st_w(e_w(e))
            @test roundtrip(e_wrapped) == e_wrapped
            e_wrapped = e_w(st_w(e))
            @test roundtrip(e_wrapped) == e_wrapped
        end
    end

    @testset "special cases: Value implicitly quotes AST nodes" begin
        @test JL.est_to_expr(@ast_ :foo::value) ==
            JL.est_to_expr(@ast_ [:inert "foo"::identifier]) ==
            QuoteNode(:foo)
        @test JL.est_to_expr(@ast_ Expr(:call, 1)::value) ==
            JL.est_to_expr(@ast_ [:inert [:call 1::value]]) ==
            QuoteNode(Expr(:call, 1))
        @test JL.est_to_expr(@ast_ QuoteNode(Expr(:call, 1))::value) ==
            JL.est_to_expr(@ast_ [:inert [:inert [:call 1::value]]]) ==
            QuoteNode(QuoteNode(Expr(:call, 1)))
    end

    @testset "provenance via scavenging for LineNumberNodes" begin
        # Provenance of a node should generally be the last seen
        # LineNumberNode in the depth-first traversal of the Expr, or the
        # initial line given if none have been seen yet.  If none have been seen
        # and no initial line was given, .source should still be defined on all
        # nodes (of unspecified value, but hopefully a helpful value for the
        # user.)

        ex = Expr(:block,
                  LineNumberNode(123),
                  Expr(:block,
                       Expr(:block, LineNumberNode(456)),
                       Expr(:block)),
                  Expr(:block,
                       Expr(:block),
                       Expr(:block)))

        # No initial line provided
        st = JuliaLowering.expr_to_est(ex)
        @test let lnn = st[1].source;    lnn isa LineNumberNode && lnn.line === 123; end
        @test let lnn = st[1][1].source; lnn isa LineNumberNode && lnn.line === 123; end
        @test let lnn = st[1][2].source; lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2].source;    lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2][1].source; lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2][2].source; lnn isa LineNumberNode && lnn.line === 456; end

        # Same tree, but provide an initial line
        st = JuliaLowering.expr_to_est(ex, LineNumberNode(789))
        @test let lnn = st.source;       lnn isa LineNumberNode && lnn.line === 789; end
        @test let lnn = st[1].source;    lnn isa LineNumberNode && lnn.line === 123; end
        @test let lnn = st[1][1].source; lnn isa LineNumberNode && lnn.line === 123; end
        @test let lnn = st[1][2].source; lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2].source;    lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2][1].source; lnn isa LineNumberNode && lnn.line === 456; end
        @test let lnn = st[2][2].source; lnn isa LineNumberNode && lnn.line === 456; end

        ex = parsestmt(Expr, """
        begin
            try
                maybe
                lots
                of
                lines
            catch exc
                y
            end
        end""")
        st = JuliaLowering.expr_to_est(ex, LineNumberNode(1))

        # sanity: ensure we're testing the tree we expect
        @test st ≈ @ast_ [:block
            [:try
                [:block
                    "maybe"::identifier
                    "lots"::identifier
                    "of"::identifier
                    "lines"::identifier
                ]
                "exc"::identifier
                [:block "y"::identifier]
            ]
        ]

        @test let lnn = st.source;             lnn isa LineNumberNode && lnn.line === 1; end
        @test let lnn = st[1].source;          lnn isa LineNumberNode && lnn.line === 2; end
        @test let lnn = st[1][1].source;       lnn isa LineNumberNode && lnn.line === 2; end
        @test let lnn = st[1][1][1].source;    lnn isa LineNumberNode && lnn.line === 3; end
        @test let lnn = st[1][1][2].source;    lnn isa LineNumberNode && lnn.line === 4; end
        @test let lnn = st[1][1][3].source;    lnn isa LineNumberNode && lnn.line === 5; end
        @test let lnn = st[1][1][4].source;    lnn isa LineNumberNode && lnn.line === 6; end
        @test let lnn = st[1][2].source;       lnn isa LineNumberNode && lnn.line === 6; end
        @test let lnn = st[1][3].source;       lnn isa LineNumberNode && lnn.line === 6; end
        @test let lnn = st[1][3][1].source;    lnn isa LineNumberNode && lnn.line === 8; end

        st_shortfunc = JuliaLowering.expr_to_est(
            Expr(:block,
                 LineNumberNode(11),
                 Expr(:(=),
                      Expr(:call, :f),
                      :body))
        )
        @test st_shortfunc ≈ @ast_ [:block
            [:(=)
                [:call "f"::identifier]
                "body"::identifier
            ]
        ]
        @test let lnn = st_shortfunc[1][1].source; lnn isa LineNumberNode && lnn.line === 11; end

        st_shortfunc_2 = JuliaLowering.expr_to_est(
            Expr(:block,
                 LineNumberNode(11),
                 Expr(:(=),
                      Expr(:call, :f),
                      Expr(:block,
                           LineNumberNode(22),
                           :body)))
        )
        @test st_shortfunc_2 ≈ @ast_ [:block
            [:(=)
                [:call "f"::identifier]
                [:block "body"::identifier]
            ]
        ]
        @test let lnn = st_shortfunc_2[1][1].source; lnn isa LineNumberNode && lnn.line === 22; end

        # LineNumberNodes in quoted code don't apply to the code after it
        for quoted in (Expr(:quote, Expr(:block, LineNumberNode(22), :x)),
                       QuoteNode(Expr(:block, LineNumberNode(22), :x)),
                       QuoteNode(Expr(:call, :x)))
            st_quoted = JuliaLowering.expr_to_est(
                Expr(:block, LineNumberNode(11), Expr(:call, :f, quoted, :y)))
            @test st_quoted[1][3].source === LineNumberNode(11)
        end
    end

    @testset "linenodes equal (modules and functions have extra)" begin
        e = JuliaSyntax.parseall(Expr, """
        module M
        function f()
            if x
                j
            elseif y
                let
                    y
                end
            end
        end
        begin
            1
        end
        end
        """; filename="foo")
        @test e == roundtrip(e)
    end

    @testset "bulk parsed code, no linenodes" begin
        test_each_in_path(roundtrip_eq, JL_DIR)
    end

    @testset "SSAValue, SlotNumber" begin
        @test_throws "should not occur in an AST" jl_lower(
            test_mod, Expr(:block, Core.SSAValue(1)))
        @test_throws "should not occur in an AST" jl_lower(
            test_mod, Expr(:block, Core.SlotNumber(1)))
        @test jl_eval(test_mod, Expr(:block, QuoteNode(Core.SSAValue(1)))) ==
            fl_eval(test_mod, Expr(:block, QuoteNode(Core.SSAValue(1))))
        @test jl_eval(test_mod, Expr(:block, QuoteNode(Core.SlotNumber(1)))) ==
            fl_eval(test_mod, Expr(:block, QuoteNode(Core.SlotNumber(1))))
    end

    @testset "macrocall" begin
        local e
        e = Expr(:macrocall, Symbol("@foo"), LineNumberNode(1, :file))
        @test e == roundtrip(e)
        e = Expr(:macrocall, var"@test", LineNumberNode(1, :file), :(1 === 1))
        @test e == roundtrip(e)
    end
end

# taken from JuliaSyntax expr.jl
test_programs = [
    "begin a\nb\n\nc\nend",
    "(a;b;c)",
    "begin end",
    "(;;)",
    "a;b",
    "module A\n\nbody\nend",
    "function f()\na\n\nb\nend",
    "f() = 1",
    "macro f()\na\nend",
    "function f end",
    "macro f end",
    "function (f() where {T}) end",
    "function (f()::S) end",
    "a -> b",
    "(a,) -> b",
    "(a where {T}) -> b",
    "a -> (\nb;c)",
    "a -> begin\nb\nc\nend",
    "(a;b=1) -> c",
    "(a...;b...) -> c",
    "(;) -> c",
    "a::T -> b",
    "let i=is, j=js\nbody\nend",
    "for x=xs\n\nend",
    "for x=xs\ny\nend",
    "while cond\n\nend",
    "while cond\ny\nend",
    "f() = xs",
    "f() =\n(a;b)",
    "f() =\nbegin\na\nb\nend",
    "let f(x) =\ng(x)=1\nend",
    "f() .= xs",
    "for i=is body end",
    "for i=is, j=js\nbody\nend",
    "f(x) do y\n body end",
    "@f(x) do y body end",
    "f(x; a=1) do y body end",
    "g(f(x) do y\n body end)",
    "f(a=1)",
    "f(; b=2)",
    "f(a=1; b=2)",
    "f(a; b; c)",
    "+(a=1,)",
    "(a=1)()",
    "(x=1) != 2",
    "+(a=1)",
    "(a=1)'",
    "f.(a=1; b=2)",
    "(a=1,)",
    "(a=1,; b=2)",
    "(a=1,; b=2; c=3)",
    "x[i=j]",
    "(i=j)[x]",
    "x[a, b; i=j]",
    "(i=j){x}",
    "x{a, b; i=j}",
    "[a=1,; b=2]",
    "{a=1,; b=2}",
    "f(a .= 1)",
    "f(((a = 1)))",
    "(((a = 1)),)",
    "(;((a = 1)),)",
    "(a = 1) |> f",
    "(a = 1)'",
    "a.b",
    "a.@b x",
    "f.(x,y)",
    "f.(x=1)",
    "f.(a=1; b=2)",
    "(a=1).()",
    "x .+ y",
    "(x=1) .+ y",
    "a .< b .< c",
    "a .< (.<) .< c",
    "quote .+ end",
    ".+(x)",
    ".+x",
    "f(.+)",
    "(a, .+)",
    "x += y",
    "x .+= y",
    "x \u2212= y",
    "let x=1\n end",
    "let x=1 ; end",
    "let x ; end",
    "let x::1 ; end",
    "let x=1,y=2 end",
    "let x+=1 ; end",
    "let ; end",
    "let ; body end",
    "let\na\nb\nend",
    "A where {T}",
    "A where {S, T}",
    "A where {X, Y; Z}",
    "@m\n",
    "\n@m",
    "@m(x; a)",
    "@m(a=1; b=2)",
    "@S[a,b]",
    "@S[a b]",
    "@S[a; b]",
    "@S[a ;; b]",
    "@+= x",
    "[x,y ; z]",
    "[a ;;; b ;;;; c]",
    "[a b ; c d]",
    "[a\nb]",
    "[a b]",
    "[a b ; c d]",
    "T[a ;;; b ;;;; c]",
    "T[a b ; c d]",
    "T[a\nb]",
    "T[a b]",
    "T[a b ; c d]",
    "(x for a in as for b in bs)",
    "(x for a in as, b in bs)",
    "(x for a in as, b in bs if z)",
    "(x for a in as, b in bs for c in cs, d in ds)",
    "(x for a in as for b in bs if z)",
    "(x for a in as if z for b in bs)",
    "[x for a = as for b = bs if cond1 for c = cs if cond2]" ,
    "[x for a = as if begin cond2 end]" ,
    "(x for a in as if z)",
    "return x",
    "struct A end",
    "mutable struct A end",
    "struct A <: B \n a::X \n end",
    "struct A \n a \n b \n end",
    "struct A const a end",
    "export a",
    "export +, ==",
    "export \n a",
    "global x",
    "local x",
    "global x,y",
    "const x,y = 1,2",
    "const x = 1",
    "global x ~ 1",
    "global x += 1",
    "(;)",
    "(; a=1)",
    "(; a=1; b=2)",
    "(a; b; c,d)",
    "module A end",
    "baremodule A end",
    "import A",
    "A.x",
    "A.\$x",
    "try x catch e; y end",
    "try x finally y end",
    "try x catch e; y finally z end",
    "try x catch e; y else z end",
    "try x catch e; y else z finally w end",
    "..",
    "a..b",
    "..(a)",
    "..(..,..)",
    "@.",
    "@..",
    "@...",
    "@:= x",
    "@A.:b x"
]
test_toplevel_programs = [
    "\"docstr\"\nthing_to_be_documented",
]

@testset "Test RawGreenNode->EST->Expr against RawGreenNode->Expr" begin
    function test_est(str; rule=:all, test_validator=true)
        parse = rule === :all ? JS.parseall : JS.parsestmt
        e_ref = try
            parse(Expr, str; filename="filename")
        catch _
            nothing
        end
        isnothing(e_ref) && return 0
        est_test = parse(SyntaxTree, str; filename="filename")
        e_test = JL.est_to_expr(est_test)
        pass = expr_equal_forgiving(e_test, e_ref)
        @test pass
        if !pass
            ((e_ref_min, e_test_min), indices) = find_diff(e_ref, e_test)
            @info "diff:" e_ref_min e_test_min indices # e_ref e_test
        end

        # test the validator
        test_validator && @test JL.valid_st0(est_test)
        return 1
    end

    @testset "snippets" begin
        for p in test_programs
            test_est(p; rule=:statement, test_validator=false)
        end
        for p in test_toplevel_programs
            test_est(p; test_validator=false)
        end
    end

    @testset "bulk parsed code, no linenodes" begin
        test_each_in_path(test_est, JL_DIR)

        basedir = joinpath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "base")
        test_each_in_path(test_est, basedir)

        base_testdir = joinpath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "test")
        test_each_in_path(test_est, base_testdir)

        @testset "Parse Julia stdlib at $(Sys.STDLIB)" begin
            for stdlib in readdir(Sys.STDLIB)
                fulldir = joinpath(Sys.STDLIB, stdlib)
                if isfile(joinpath(fulldir, "Project.toml"))
                    test_each_in_path(test_est, fulldir)
                end
            end
        end

    end

    @testset "test exceptions to blocks containing linenodes" begin
        # Macro authors are otherwise expected to handle LineNumberNode in
        # blocks, but since they were never emitted in `let` or `for` assignment
        # blocks, test that we have the same behaviour.
        @testset "linenodes equal in `let`" begin
            s = """
            let a=1, b=2, c=3
                a,b,c
            end
            """
            @test expr_equal_forgiving(
                JL.est_to_expr(JS.parsestmt(SyntaxTree, s)),
                JS.parsestmt(Expr, s); ignore_linenums=false)
        end
        @testset "linenodes equal in `for`" begin
            s = """
            for a in 1:2, b in 3:4, c in 5:6
                a,b,c
            end
            """
            @test expr_equal_forgiving(
                JL.est_to_expr(JS.parsestmt(SyntaxTree, s)),
                JS.parsestmt(Expr, s); ignore_linenums=false)
        end
    end

    # empty let block linenumbernode is accepted by lowering
    @test fl_eval(test_mod, Expr(:let, Expr(:block, LineNumberNode(1)), Expr(:block, 1))) == 1
    @test jl_eval(test_mod, Expr(:let, Expr(:block, LineNumberNode(1)), Expr(:block, 1)); edition=JL_NEW_EDITION) == 1
end

@testset "non-ASCII operator handling" begin
    # regression test for invalid string index
    @test jl_eval(test_mod, raw"""
    @noinline (x = 0xF; x ⊻= 1; x)
    """; edition=JL_OLD_EDITION) == 0xE
end

@testset "Expr(:ssavalue) conversion" begin
    # Expr(:ssavalue, N) should be converted to [:ssavalue N::value]
    st = JuliaLowering.expr_to_est(Expr(:ssavalue, 0))
    @test head(st) === :ssavalue
    @test st[1].value == 0

    st = JuliaLowering.expr_to_est(Expr(:ssavalue, 42))
    @test head(st) === :ssavalue
    @test st[1].value == 42

    # Roundtrip: ssavalue should convert back to Expr(:ssavalue, N)
    @test JL.est_to_expr(JuliaLowering.expr_to_est(Expr(:ssavalue, 5))) ==
        Expr(:ssavalue, 5)

    # ssavalue references inside a lambda body should lower successfully
    @test jl_eval(test_mod, Expr(:lambda, Any[:x],
        Expr(:block,
            Expr(:(=), Expr(:ssavalue, 0), Expr(:call, GlobalRef(Core, :typeof), :x)),
            Expr(:return, Expr(:ssavalue, 0))))) isa Core.CodeInfo
end

@testset "expr compat: #self# becomes `thisfunction`" begin
    @test jl_eval(test_mod, raw"""
    (function var_self()
        var"#self#"
    end)()
    """; edition=JL_OLD_EDITION) isa Function

    @test jl_eval(test_mod, raw"""
    (let
        ()->(var"#self#")
    end)()
    """; edition=JL_OLD_EDITION) isa Function

    @test jl_eval(test_mod, raw"""
    var_self_short() = var"#self#"
    var_self_short()
    """; edition=JL_OLD_EDITION) isa Function

    @test jl_eval(test_mod, raw"""
    macro var_self_macro(); var"#self#"; end
    @var_self_macro
    """; edition=JL_OLD_EDITION) isa Function

    @test jl_eval(test_mod, raw"""
    (function var_self_kw(; k=1)
        var"#self#"
    end)()
    """; edition=JL_OLD_EDITION) isa Function

    @test jl_eval(test_mod, raw"""
    (function var_self_quoted()
        :(var"#self#")
    end)()
    """; edition=JL_OLD_EDITION) === Symbol("#self#")

    @test jl_eval(test_mod, raw"""
    @isdefined(var"#self#") ? var"#self#" : nothing
    """; edition=JL_OLD_EDITION) == nothing
    @test jl_eval(test_mod, raw"""
    (function var_self_isdefined()
        @isdefined(var"#self#") ? var"#self#" : nothing
    end)()
    """; edition=JL_OLD_EDITION) isa Function

    # we don't bother with generators
    @test_broken jl_eval(test_mod, raw"""
    collect(var"#self#" for i in 1:1)[1]
    """; edition=JL_OLD_EDITION) isa Function

    # we assume the user doesn't create vars with this name
    @test_broken jl_eval(test_mod, raw"""
    (function var_self_assign()
        var"#self#" = 1
        var"#self#"
    end)()
    """; edition=JL_OLD_EDITION) == 1
end

@testset "scope-block" begin
    lam = Expr(:lambda, Symbol[Symbol("#self#"), :f],
               Expr(Symbol("scope-block"),
                    Expr(:block,
                         Expr(:return, 1))))
    @test fl_eval(test_mod, lam) isa Core.CodeInfo
    @test jl_eval(test_mod, lam; edition=JL_NEW_EDITION) isa Core.CodeInfo
end

@testset "with-static-parameters" begin
    lam = Expr(Symbol("with-static-parameters"),
               Expr(:lambda, [Symbol("#self#"), :x],
                    Expr(:block, Expr(:return, :T))), :T)
    @test fl_eval(test_mod, lam) isa Core.CodeInfo
    @test jl_eval(test_mod, lam; edition=JL_NEW_EDITION) isa Core.CodeInfo

    # A generator can lower such a lambda with `Base.generated_body_to_codeinfo`
    lam.args[1].args[2] = :(return y -> T)
    @test_throws "`@generated` functions may not contain closures" jl_eval(test_mod, lam)
end

# `x^n` is rewritten to `literal_pow(^, x, Val(n))` if n is an Int
@testset "(AI) literal_pow" begin
    pow_mod = @newmod(:LiteralPowTest)
    Core.eval(pow_mod, quote
        struct P end
        Base.:^(::P, n) = (:call, n)
        Base.literal_pow(::typeof(^), ::P, ::Val{n}) where {n} = (:literal, n)
        Base.Broadcast.broadcastable(x::P) = Ref(x)
        const p = P()
    end)

    cases = [
        "p^2"                                  => (:literal, 2)
        "p^0"                                  => (:literal, 0)
        "p^1"                                  => (:literal, 1)
        "p^-2"                                 => (:literal, -2)
        "p^(2)"                                => (:literal, 2)
        "^(p, 2)"                              => (:literal, 2)
        "p^$(typemax(Int))"                    => (:literal, typemax(Int))
        "p^$(BigInt(typemax(Int)) + 1)"        => (:call, BigInt(typemax(Int)) + 1)
        "p^true"                               => (:call, true)
        "p^0x02"                               => (:call, 0x02)
        "p^0x0002"                             => (:call, 0x0002)
        "p^0x00000002"                         => (:call, 0x00000002)
        "p^0x0000000000000002"                 => (:call, 0x0000000000000002)
        "p^0x00000000000000000000000000000002" => (:call, UInt128(2))
        "p^big\"2\""                           => (:call, big(2))
        "p^(1 + 1)"                            => (:call, 2)
        "Base.:^(p, 2)"                        => (:call, 2)
        "p .^ 2"                               => (:literal, 2)
        "p .^ -1"                              => (:literal, -1)
        "(.^)(p, 2)"                           => (:literal, 2)
        "[p] .^ 2"                             => [(:literal, 2)]
        "identity.([p] .^ 2)"                  => [(:literal, 2)]
        "p .^ 0x02"                            => (:call, 0x02)
        "p .^ true"                            => (:call, true)
        "p .^ 2.0"                             => (:call, 2.0)
        "(.^)(p, 0x02)"                        => (:call, 0x02)
        "[p] .^ 0x02"                          => [(:call, 0x02)]
    ]

    for (str, expected) in cases
        ex = parsestmt(SyntaxTree, str)
        fl = fl_eval(pow_mod, ex)
        jl = jl_eval(pow_mod, ex; edition=JL_OLD_EDITION)
        @test (str, fl) == (str, expected) context=str
        @test (str, jl) == (str, fl) context=str
    end

    let ex = parsestmt(SyntaxTree, "let q = p; q ^= 2; q end")
        @test fl_eval(pow_mod, ex) == (:literal, 2)
        @test jl_eval(pow_mod, ex; edition=JL_OLD_EDITION) == (:literal, 2)
    end
    let ex = parsestmt(SyntaxTree, "let q = Any[p]; q .^= 2; q end")
        @test fl_eval(pow_mod, ex) == [(:literal, 2)]
        @test jl_eval(pow_mod, ex; edition=JL_OLD_EDITION) == [(:literal, 2)]
    end
end

# issue #65711: the operator of a dotted `GlobalRef` is looked up in the module
# of the `GlobalRef`, whatever the operator means where it is used
@testset "dotted operator as a GlobalRef" begin
    bare_mod = Core.eval(test_mod, :(baremodule DottedGlobalRefBare end))
    own_mod = @newmod(:DottedGlobalRefOwn)
    Core.eval(own_mod, quote
        +(xs...) = "own +"
        <(xs...) = "own <"
        <=(xs...) = "own <="
        ^(xs...) = "own ^"
    end)
    gr(op) = GlobalRef(Base, op)
    with_local(op, ex) = Expr(:let, Expr(:(=), op, "local"), ex)

    cases = [
        (:+, Expr(:call, gr(:.+), [1, 2], 3)) => [4, 5]
        (:+, Expr(:call, gr(:.+), Expr(:call, gr(:.+), [1, 2], 3), 4)) => [8, 9]
        (:^, Expr(:call, gr(:.^), [1, 2], 3)) => [1, 8]
        (:<, Expr(:comparison, [1, 2], gr(:.<), 2)) => [true, false]
        (:<, Expr(:comparison, [1, 2], gr(:.<), 2, gr(:.<=), 3)) => [true, false]
        (:<, Expr(:comparison, 1, gr(:<), 2, gr(:.<=), [1, 2])) => [false, true]
    ]
    for ((op, ex), expected) in cases, edition in (JL_OLD_EDITION, JL_NEW_EDITION)
        @test fl_eval(own_mod, ex) == expected
        @test jl_eval(own_mod, ex; edition) == expected
        @test jl_eval(bare_mod, ex; edition) == expected
        @test jl_eval(test_mod, with_local(op, ex); edition) == expected
    end
end

@testset "quoted import path components" begin
    local run(s) = JuliaLowering.include_string(test_mod, s)

    @test run("baremodule M; end; isdefined(M, :+)") == false
    @test run("baremodule M; import Base: Base.:(+); end; getglobal(M,:+) === Base.:+")
    @test run("baremodule M; import Base.:+; end; getglobal(M,:+) === Base.:+")
    @test run("baremodule M; import Base: (+); end; getglobal(M,:+) === Base.:+")
    @test run("baremodule M; import Base.var\"+\"; end; getglobal(M,:+) === Base.:+")
    @test run("baremodule M; import Base: var\"+\"; end; getglobal(M,:+) === Base.:+")
    @test run("baremodule M; import Base.:sin; end; getglobal(M,:sin) === Base.sin")
    @test run("baremodule M; import Base.:(sin); end; getglobal(M,:sin) === Base.sin")
    @test run("baremodule M; import Base.:Iterators; end; getglobal(M,:Iterators) === Base.Iterators")
    @test run("baremodule M; import Base.:Iterators.:take; end; getglobal(M,:take) === Base.Iterators.take")
    @test run("baremodule M; import Base.:Iterators: take; end; getglobal(M,:take) === Base.Iterators.take")
    @test run("baremodule M; import Base.:+ as plus; end; getglobal(M,:plus) === Base.:+")
    @test run("baremodule M; using Base.:Iterators; end; isdefined(M, :take)")
    @test run("module Outer; f() = 1; baremodule In; import ..Outer.:f; end; end; getglobal(Outer.In,:f) === Outer.f")
    @test run("module Outer; f() = 1; baremodule In; import ..Outer: f; end; end; getglobal(Outer.In,:f) === Outer.f")
end

@testset "validation of macro-expansion-specific forms" begin
    @test_throws LoweringError jl_eval(
        test_mod, Expr(:escape); edition=JL_NEW_EDITION)
    @test_throws LoweringError jl_eval(
        test_mod, Expr(Symbol("hygienic-scope"), Expr(:escape), @__MODULE__); edition=JL_NEW_EDITION)
    @test_throws LoweringError jl_eval(
        test_mod, Expr(Symbol("hygienic-scope"), Expr(:escape, :x, :y), @__MODULE__); edition=JL_NEW_EDITION)
    @test_throws LoweringError jl_eval(
        test_mod, Expr(Symbol("hygienic-scope")); edition=JL_NEW_EDITION)
    @test_throws LoweringError jl_eval(
        test_mod, Expr(Symbol("hygienic-scope"), :x); edition=JL_NEW_EDITION)
    @test_throws LoweringError jl_eval(
        test_mod, Expr(Symbol("hygienic-scope"), :x, :y, :z); edition=JL_NEW_EDITION)

    @test_throws "macrocall Expr requires a name and location" jl_eval(
        test_mod, Expr(:macrocall); edition=JL_NEW_EDITION)
    @test_throws "macrocall Expr requires a name and location" jl_eval(
        test_mod, Expr(:macrocall, :foo); edition=JL_NEW_EDITION)
end
