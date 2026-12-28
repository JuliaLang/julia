@testset "hooks" begin
    test_mod = Module()

    @testset "`core_lowering_hook`" begin
        with_lowering(true) do
            # Non-AST types are often sent through lowering
            stuff = Any[LineNumberNode(1), 123, 123.123, true, "foo", test_mod]
            for s in stuff
                @test Meta.lower(test_mod, s) == s
            end

            for ast_type in (Expr, SyntaxTree)
                ex = parsestmt(ast_type, "[1,2,3] .+= 1")
                out = Meta.lower(test_mod, ex)
                @test out isa Expr
                val = Core.eval(test_mod, out)
                @test val == [2,3,4]
            end
        end
    end

    jeval(str) = with_lowering(true) do
        Core.eval(test_mod, parseall(Expr, str))
    end

    # The runtime prints this location in the warning for a deprecated binding and in
    # crash reports
    @testset "current file and line during macro expansion" begin
        m = Module()
        Core.eval(m, quote
            const JL = $JL
            const locs = Any[]
            function loc()
                file = unsafe_load(cglobal(:jl_filename, Ptr{UInt8}))
                line = unsafe_load(cglobal(:jl_lineno, Cint))
                push!(locs, (unsafe_string(file), Int(line)))
                nothing
            end
            macro loc() loc() end
            macro fail() loc(); error() end
        end)
        Base.invokelatest() do
            m.loc()
            JL.include_string(m, """
                @loc
                f() = begin
                    @loc
                end
                module A
                    import ..loc, ..@loc
                    @loc
                    module B
                        import ..@loc
                        @loc
                    end
                    __init__() = loc()
                    const x = 1
                end
                (try JL.include_string(@__MODULE__, "\\n@fail", "inner.jl"); catch; end; loc())
                """, "loc.jl")
            m.loc()
            @test m.locs[2:end-1] == [("loc.jl", 1), ("loc.jl", 2), ("loc.jl", 7),
                ("loc.jl", 10), ("loc.jl", 13), ("inner.jl", 2), ("loc.jl", 15)]
            @test m.locs[end] == m.locs[1]
        end
    end

    @testset "integration: `JuliaLowering.activate!`" begin
        out = jeval("global asdf = 1")
        @test out === 1
        @test isdefined(test_mod, :asdf)

        out = jeval("module M; x = 1; end")
        @test out isa Module
        @test isdefined(test_mod, :M)
        @test isdefined(test_mod.M, :x)

        @test jeval("@ccall jl_value_ptr(nothing::Any)::Ptr{Cvoid}") isa Ptr{Cvoid}

        # Tricky cases with symbols
        out = jeval("""module M2
                Base.@constprop :aggressive function f(x); x; end
                const what = ccall(:jl_value_ptr, Ptr{Cvoid}, (Any,), Core.nothing)
            end""")
        @test out isa Module
        @test isdefined(test_mod, :M2)
        @test isdefined(test_mod.M2, :f)
        @test isdefined(test_mod.M2, :what)

        out = jeval(""" "docstring" module M3 end """)
        @test out isa Module
        @test isdefined(test_mod, :M3)

        # Macros may produce toplevel expressions.  Note that julia handles
        # this case badly (macro expansion replaces M5_inner with a
        # globalref) and we handle esc(:M5_inner) badly
        out = jeval("""module M5
            macro newmod()
                return quote
                    let a = 1
                        $(Expr(:toplevel,
                               Expr(:module, true, :M5_inner,
                                    Expr(:block, :(global asdf = 1)))))
                    end
                end
            end
            @newmod()
            end""")
        @test out isa Module
        @test isdefined(test_mod, :M5)
        @test isdefined(test_mod.M5, :M5_inner)
        @test isdefined(test_mod.M5.M5_inner, :asdf)

        @test jeval("Base.@propagate_inbounds @inline meta_double_quote_issue(x) = x") isa Function

        # Errors use flisp's exception types (although this may change)
        jeval("macro throws_in_expansion(); error(\"in macro\"); end")
        err = try; jeval("@throws_in_expansion"); catch e; e; end
        @test err isa LoadError && err.error == ErrorException("in macro")
        err = try; jeval("function f_dup_arg(x, x) end"); catch e; e; end
        @test err isa ErrorException && startswith(err.msg, "syntax: ")
    end

    @testset "(AI) `include_string` with `mapexpr`" begin
        seen = Any[]
        local test_mod = Module(:MapexprSeen)
        out = JL.include_string(ex -> (push!(seen, ex); ex), test_mod,
                                "aa = 1\n\nbb = aa + 1\nbb*10", "none")
        @test seen == [Meta.parse("aa = 1"; mod=test_mod),
                       Meta.parse("bb = aa + 1"; mod=test_mod),
                       Meta.parse("bb*10"; mod=test_mod)]
        @test out === 20

        local test_mod = Module(:MapexprCmp)
        function mapexpr_sees(code)
            seen = Any[]
            JL.include_string(ex -> (push!(seen, ex); nothing), test_mod,
                              code, "none")
            only(seen)
        end
        for code in ("xx += 1", "for i in 1:2; end", "function g(a); a; end",
                     "@inline h(a) = a", "\"doc\" k(a) = a", "using Base.Threads",
                     "const cc = 1", "a.b = 2", "x[1] = 2", "if p; q; else; r; end",
                     "macro mmm(); end")
            @test mapexpr_sees(code) == Meta.parse(code; mod=test_mod)
        end

        # Three vs four arg module form (may later be deprecated, but macros
        # shouldn't get confused by this while it's here)
        @test mapexpr_sees("module MMM; end") ==
            Meta.parse("module MMM; end"; mod=test_mod)

        out = JL.include_string(ex -> Expr(:module, true, :Renamed, ex.args[end]),
                                Module(:MapexprModule), "module Orig; yy = 1; end", "none")
        @test out isa Module && nameof(out) === :Renamed
        @test Base.invokelatest(() -> isdefined(out, :yy))

        # Statements are mapped and evaluated one at a time (rather than all
        # mapped up front), so `mapexpr` may depend on earlier evaluation
        log = Symbol[]
        logmod = Module(:MapexprOrder)
        Core.eval(logmod, :(const log = $log))
        JL.include_string(ex -> (push!(log, :map); ex), logmod,
                          "push!(log, :eval)\npush!(log, :eval)", "none")
        @test log == [:map, :eval, :map, :eval]

        # return value
        @test JL.include_string(ex -> Expr(:call, :+, ex, 100), Module(:MapexprAdd),
                                "1+1\n2+2", "none") === 104
        # returning `nothing` drops a statement
        @test JL.include_string(ex -> nothing, Module(:MapexprDrop),
                                "error(\"not evaluated\")", "none") === nothing
        @test JL.include_string(ex -> error("never called"), Module(:MapexprEmpty),
                                "# just a comment\n", "none") === nothing

        noop(x) = x
        # Definitions survive the round trip (world age)
        m = Module(:MapexprDefs)
        @test JL.include_string(noop, m, "module Inner; zz = 5; end", "none") isa Module
        @test Base.invokelatest(() -> isdefined(m.Inner, :zz))
        @test JL.include_string(noop, m, "f(x) = x + 1\nf(2)", "none") === 3
        @test JL.include_string(noop, m, "macro mm(); 7; end\n@mm", "none") === 7

        # the module's syntax edition still applies
        let m = Module(:MapexprCompat)
            Base.set_syntax_version(m, JL_OLD_EDITION)
            @test JL.include_string(noop, m,
                                    """
                                    macro plus1(ex)
                                        :(\$(esc(ex)) + 1)
                                    end
                                    qq = 10
                                    @plus1 qq
                                    """, "none") === 11
        end

        # Errors in the included code and in `mapexpr` itself both propagate
        @test_throws "boom" JL.include_string(noop, Module(:MapexprErr),
                                              "error(\"boom\")", "none")
        @test_throws "in mapexpr" JL.include_string(ex -> error("in mapexpr"),
                                                    Module(:MapexprErr2), "1+1", "none")
    end
end
