using JuliaLowering: compress_sbt, uncompress_sbt, SourceByteTable,
    add_debuginfo!

test_mod = Module()

function test_byte_precise(di::Core.DebugInfo, nstmts::Int)
    for i in 1:nstmts
        sl = Base.Compiler.source_location(di, i)
        @test sl.byte > 0      context=di
        @test sl.byte_end > 0  context=di
        @test sl.col > 0       context=di
        @test sl.col_end > 0   context=di
        @test sl.line > 0      context=di
        @test sl.line_end > 0  context=di
    end
end

@testset "Interpolated Exprs with linenodes" begin
    mod = Module()
    # (func, file, line) of the frames from the caller of `error` to `name`
    function thrown_frames(name, args...)
        frames = try
            Base.invokelatest(@invokelatest(getglobal(mod, name)), args...)
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        i = findfirst(x->x.func===name, frames)
        return [(x.func, x.file, x.line) for x in frames[2:i]]
    end
    method_loc(name) = let m = only(methods(@invokelatest(getglobal(mod, name))))
        (m.file, m.line)
    end
    function setvar(name, val)
        Core.eval(mod, Expr(:global, name))
        @invokelatest setglobal!(mod, name, val)
    end
    mexp = Symbol("macro expansion")
    def_jl = Symbol("def.jl")
    ex = setvar(:ex, JuliaSyntax.parseall(Expr, """
        begin
            function whole(x)                 # 2
                y = x
                error(y)
            end
            whole_kw(x; k=1) = error(x)       # 6
            function whole_closure(x)
                map(x) do y
                    error(y)                  # 9
                end
            end
            struct Whole
                Whole(x) = error(x)           # 13
            end
            @generated function whole_gen(x)
                quote
                    error(x)                  # 17
                end
            end
        end
        """; filename="def.jl").args[end])
    setvar(:exs, filter(x->x isa Expr, ex.args))
    setvar(:some_code, JuliaSyntax.parseall(Expr, """
        begin
            y = 1
            z = y
            error(z)                          # 4
        end
        """; filename="def.jl").args[end])
    setvar(:no_linenode, :(error(1)))

    # Methods in the Expr are located there, as with `eval(ex)`
    for code in ("@eval \$ex", "@eval begin; \$(exs...); end", "eval(ex)")
        JuliaLowering.include_string(mod, code, "eval.jl")
        @test method_loc(:whole) == (def_jl, 2)
        @test thrown_frames(:whole, 1) == [(:whole, def_jl, 4)]
        @test method_loc(:whole_kw) == (def_jl, 6)
        @test all(==((def_jl, 6)), [x[2:3] for x in thrown_frames(:whole_kw, 1)])
        @test thrown_frames(:whole_closure, [1])[1][2:3] == (def_jl, 9)
        @test method_loc(:Whole) == (def_jl, 13)
        @test thrown_frames(:Whole, 1) == [(:Whole, def_jl, 13)]
        @test thrown_frames(:whole_gen, 1)[1][2:3] == (def_jl, 17)
    end

    # If it is only a part of a method, both locations are shown, unless they are
    # on the same line
    for file in ("eval.jl", "def.jl")
        JuliaLowering.include_string(mod, """
            @eval function part(x)
                y = x
                \$some_code                    # 3
            end
            @eval part_first(x) =
                \$some_code                    # 6
            @eval function part_no_linenode(x)
                y = x
                \$no_linenode                  # 9
            end
            @eval part_same_line(x) = \$(:(begin; y = x; error(y); end))   # 11
            """, file)
        file = Symbol(file)
        @test method_loc(:part) == (file, 1)
        @test thrown_frames(:part, 1) == [(mexp, def_jl, 4), (:part, file, 3)]
        @test thrown_frames(:part_first, 1) == [(mexp, def_jl, 4), (:part_first, file, 6)]
        @test thrown_frames(:part_no_linenode, 1) == [(:part_no_linenode, file, 9)]
        @test thrown_frames(:part_same_line, 1) == [(:part_same_line, file, 11)]
    end

    # Quoted code keeps its linenodes, or stays without them
    quoted = setvar(:quoted, JuliaSyntax.parseall(Expr, """
        quote
            a
            b
        end
        """; filename="def.jl").args[end])
    quotenode = setvar(:quotenode, QuoteNode(Expr(:block, :a, :b)))
    JuliaLowering.include_string(mod, """
        @eval get_quoted() = \$quoted
        @eval get_quotenode() = \$quotenode
        """, "eval.jl")
    @test @invokelatest(mod.get_quoted()) == quoted.args[1]
    @test @invokelatest(mod.get_quotenode()) == quotenode.value

    # Errors in lowering show the bad code and its linenode
    setvar(:invalid, Expr(:block, LineNumberNode(123, "def.jl"), Expr(:(=), 1, 2)))
    err = try
        JuliaLowering.include_string(mod, "@eval \$invalid", "eval.jl")
    catch e
        e
    end
    @test occursin("def.jl:123", sprint(showerror, err))
    @test occursin("Expression: 1", sprint(showerror, err))
end

@testset "SourceByteTable roundtrip" begin
    st_thunk = jl_lower(test_mod, JuliaSyntax.parsestmt(SyntaxTree, "1 + 2 - \n 3"); edition=JL_NEW_EDITION)
    st = st_thunk[1]
    JuliaLowering.@jl_assert head(st_thunk) === :thunk &&
        head(st) === :code_info (st_thunk, "fix this brittle test")
    add_debuginfo!(st)
    csbt = st.meta[:debuginfo]
    usbt = uncompress_sbt(csbt)
    cusbt = compress_sbt(usbt)
    @test csbt isa Core.DebugInfo
    @test usbt isa SourceByteTable
    @test cusbt isa String
    @test cusbt === csbt.linetable

    @test length(usbt.spans) <= numchildren(st[2]) # lhs is unique locs
    test_byte_precise(csbt, numchildren(st[2]))
end

@testset "Empty span at the start of the source" begin
    # The parser puts an empty error node, with bytes 1:0, before the stray token
    for code in (")", "]", "}", ",", ")\n1")
        @test_throws ["ParseError", "unexpected `$(code[1])`"] JuliaLowering.include_string(test_mod, code)
    end
    frames = try
        JuliaLowering.include_string(test_mod, ")")
        @test false=="expected error"
    catch
        stacktrace(catch_backtrace())
    end
    frame = frames[findfirst(x->x.func===Symbol("top-level scope"), frames)]
    fl = Base.StackTraces.frame_location(frame)
    @test (fl.line, fl.col) == (1, 1)
end

@testset "Attaching DebugInfo to methods" begin
    local f = JuliaLowering.include_string(test_mod, """
    function f_with_debuginfo(x)
        show(x)
        map(a->a+1, x)
    end
    """)
    di = methods(f)[1].debuginfo
    @test di.linetable isa String
    let nstmts = length(Base._uncompressed_ir(methods(f)[1]).code)
        test_byte_precise(di, nstmts)
    end
end

@testset "Generated functions keep the line numbers of an `Expr`" begin
    # The frame that called `error`
    function throwing_frame(f, args...)
        try
            Base.invokelatest(f, args...)
            @test false=="expected error"
        catch
            fr = stacktrace(catch_backtrace())[2]
            return (fr.func, basename(string(fr.file)), fr.line)
        end
    end

    JuliaLowering.include_string(test_mod, raw"""
    @generated function f_gen_lines(x)
        ex = quote
            y = x + 1
            error("line 4")
        end
        ex
    end
    @generated function f_gen_lines_return(x)
        return quote
            y = x + 1
            error("line 11")
        end
    end
    @generated f_gen_no_lines(x) = :(error("line 14"))
    function f_partially_gen_lines((a, b))
        c = a + b
        c == 1 && error("line 17")
        if @generated
            quote
                c == 2 && error("line 20")
                $(:(c == 3 && error("line 21")))
            end
        else
            error("not generated")
        end
        if @generated
            :(c == 4 && error("line 26"))
        else
        end
        error("line 30")
    end
    """, "gen_lines.jl")
    @test throwing_frame(test_mod.f_gen_lines, 1) ==
        (:f_gen_lines, "gen_lines.jl", 4)
    @test throwing_frame(test_mod.f_gen_lines_return, 1) ==
        (:f_gen_lines_return, "gen_lines.jl", 11)
    @test throwing_frame(test_mod.f_gen_no_lines, 1) ==
        (:f_gen_no_lines, "gen_lines.jl", 14)
    @testset "c == $c" for (c, line) in (1=>17, 2=>20, 3=>21, 4=>26, 5=>30)
        @test throwing_frame(test_mod.f_partially_gen_lines, (0, c)) ==
            (:f_partially_gen_lines, "gen_lines.jl", line)
    end
end

@testset "Assignments sunk into blocks are located at their last expressions" begin
    function frames_to(f, name)
        frames = try
            Base.invokelatest(f, 1)
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        return frames[1:findfirst(x->x.func===name, frames)]
    end

    let f = JuliaLowering.include_string(test_mod, """
        function f_assign_block_value(x)
            v = begin
                y = x
                sin(y, "a")
            end
            return v
        end
        """)
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_assign_block_value)))
        @test (fl.line, fl.col) == (4, 9)
    end
    let f = JuliaLowering.include_string(test_mod, raw"""
        macro assign_block(ex)
            quote
                v = $(esc(ex))
                v
            end
        end
        function f_assign_block(x)
            @assign_block begin
                y = x
                sin(y, "a")
            end
        end
        """)
        frames = frames_to(f, :f_assign_block)
        @test frames[end-1].func === Symbol("macro expansion")
        @test Base.StackTraces.frame_location(frames[end-1]).line == 10
    end
    let f = JuliaLowering.eval(test_mod, Meta.parse("""
        function f_assign_block_parsed(x)
            @assign_block begin
                y = x
                sin(y, "a")
            end
        end
        """))
        frames = frames_to(f, :f_assign_block_parsed)
        @test frames[end-1].func === Symbol("macro expansion")
        @test Base.StackTraces.frame_location(frames[end-1]).line == 4
    end
    let f = JuliaLowering.eval(
            test_mod,
            Expr(:function, Expr(:call, :f_assign_block_expr, :x),
                 Expr(:block,
                      LineNumberNode(100, :myfile),
                      Expr(:(=), :v, Expr(:block,
                                          LineNumberNode(200, :myfile),
                                          :(y = x),
                                          LineNumberNode(300, :myfile),
                                          :(sin(y, "a")))),
                      :v)))
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_assign_block_expr)))
        @test fl.line == 300
    end
end

@testset "Undefined captured variables are reported at the function definition" begin
    f = JuliaLowering.include_string(test_mod, """
        function f_undef_capture()
            g() = 1
            let y = 1
                g(x) = y
            end
        end
        """)
    frames = try Base.invokelatest(f) catch; stacktrace(catch_backtrace()) end
    frame = frames[findfirst(x->x.func===:f_undef_capture, frames)]
    @test Base.StackTraces.frame_location(frame).line == 2
end

@testset "Stack traces show each macro call in the user's code" begin
    # (func, file, line) of the frames from the caller of `error` to `f`
    function throwing_frames(f)
        frames = try
            Base.invokelatest(f, 1)
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        i = findfirst(x->x.func===nameof(f), frames)
        return [(x.func, x.file, x.line) for x in frames[2:i]]
    end
    m_exp = Symbol("macro expansion")

    JuliaLowering.include_string(test_mod, raw"""
    macro prov_block(ex)
        quote
            r = $(esc(ex))
            r
        end
    end
    macro prov_indirect(ex)
        :(@prov_block $(esc(ex)))
    end
    """, "macros.jl")

    JuliaLowering.include_string(test_mod, raw"""
    function f_macro_in_macro(x)
        @prov_indirect begin
            y = x
            @prov_indirect error("line 4")
        end
    end
    function f_macro_in_macro2(x)
        @prov_indirect @prov_block begin
            y = x
            @prov_indirect @prov_block error("line 10")
        end
    end
    function f_macro_in_closure(x)
        @prov_block foreach(x) do y
            @prov_block error("line 15")
        end
    end
    """, "user.jl")
    # No frame for the `@prov_block` which is in `@prov_indirect`
    @test throwing_frames(test_mod.f_macro_in_macro) == [
        (m_exp, Symbol("macros.jl"), 3)
        (m_exp, Symbol("user.jl"), 4)
        (:f_macro_in_macro, Symbol("user.jl"), 2)
    ]
    # Only one frame for macro calls on the same line
    @test throwing_frames(test_mod.f_macro_in_macro2) == [
        (m_exp, Symbol("macros.jl"), 3)
        (m_exp, Symbol("user.jl"), 10)
        (:f_macro_in_macro2, Symbol("user.jl"), 8)
    ]
    @test (Symbol("user.jl"), 15) in
        [x[2:3] for x in throwing_frames(test_mod.f_macro_in_closure)]
end

@testset "Lines of functions with interpolated code" begin
    # Evaluate the definition of a function after replacing EX in it, and return
    # the location of its frame when it throws
    function thrown_at(replacement, str)
        replace_ex(st) = !is_leaf(st) ?
            @mknode(st; children=map(replace_ex, children(st))) :
            st.value == "EX" ? replacement(st) : st
        f = JuliaLowering.eval(test_mod, replace_ex(
            JuliaSyntax.parsestmt(SyntaxTree, str; filename="caller.jl")))
        try
            Base.invokelatest(f, 1)
            @test false=="expected error"
        catch
            frames = stacktrace(catch_backtrace())
            fr = frames[findfirst(x->x.func===nameof(f), frames)]
            return (fr.file, fr.line)
        end
    end

    # As in `@eval f(x) = $ex`.  A macro call in `ex` keeps its LineNumberNode,
    # but the function should be shown at the `$ex`.
    ex = Expr(:macrocall, GlobalRef(Base, Symbol("@assert")),
              LineNumberNode(200, "callee.jl"), :(x > 1))
    interpolate_ex(st) = JuliaLowering.expr_to_est(ex, st)
    @test thrown_at(interpolate_ex, "f_interp_first(x) =\n EX") ==
        (Symbol("caller.jl"), 2)
    @test thrown_at(interpolate_ex, "function f_interp(x)\n y = x\n EX\n end") ==
        (Symbol("caller.jl"), 3)

    # If only a location in another file is known, use the statement before, or
    # the location of the function body
    foreign_ex = JuliaLowering.expr_to_est(
        :(error("foo")), LineNumberNode(200, "callee.jl"))
    @test thrown_at(_->foreign_ex, "function f_foreign_first(x)\n EX\n end") ==
        (Symbol("caller.jl"), 1)
    @test thrown_at(_->foreign_ex, "function f_foreign(x)\n y = x\n EX\n end") ==
        (Symbol("caller.jl"), 2)
end

@testset "Stack traces can read our debuginfo" begin
    f_errors = JuliaLowering.eval(
        test_mod,
        Expr(:function, Expr(:call, :func_throws_at_myfile_200),
             Expr(:block,
                  LineNumberNode(100, :myfile),
                  LineNumberNode(200, :myfile),
                  Expr(:call, :error, "foo"),
                  LineNumberNode(300, :myfile),
                  :(return y * 2))))
    frames = try
        f_errors()
        @test false=="expected error"
    catch err
        stacktrace(catch_backtrace())
    end
    myframe_i = findfirst(x->x.func==:func_throws_at_myfile_200, frames)
    @test myframe_i == 2
    # TODO: line field may disappear
    @test frames[myframe_i].line == 200

    # A value that is converted to a declared type (that of a method or a field) is
    # evaluated and converted at its own location, not at that of the type
    for (name, loc, src) in [
            (:f_rettype_last, (3, 5), """
             function f_rettype_last(x)::Int
                 y = x
                 sin(y, "a")
             end
             """),
            (:f_rettype_return, (2, 22), """
             function f_rettype_return(x)::Int
                 x == 1 && return sin(x, "a")
                 return 2
             end
             """),
            (:f_rettype_convert, (3, 12), """
             function f_rettype_convert(x)::Int
                 y = x
                 return "a"
             end
             """),
            (:f_rettype_finally, (3, 16), """
             function f_rettype_finally(x)::Int
                 try
                     return "a"
                 finally
                     x + 1
                 end
             end
             """),
            (:NewArg, (5, 13), """
             struct NewArg
                 a::Int
                 function NewArg(x)
                     y = x
                     new(sin(y, "a"))
                 end
             end
             """),
            (:NewConvert, (5, 16), """
             struct NewConvert
                 a::Int
                 b::Int
                 function NewConvert(x)
                     new(x, "a")
                 end
             end
             """)]
        JuliaLowering.include_string(test_mod, src)
        f = Base.invokelatest(getglobal, test_mod, name)
        frames = try
            Base.invokelatest(f, 1)
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        fl = Base.StackTraces.frame_location(frames[findfirst(x->x.func===name, frames)])
        @test (fl.line, fl.col) == loc
    end
end

@testset "Code interpolated into code from another source" begin
    # (func, file, line) of the frames between `error` and the evaluated thunk
    function thrown_frames(st)
        frames = try
            JuliaLowering.eval(test_mod, st)
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        i = findfirst(x->x.func===Symbol("top-level scope"), frames)
        return [(f.func, f.file, f.line) for f in frames[2:i]]
    end
    parse_at(str, filename, first_line) =
        JuliaSyntax.parsestmt(SyntaxTree, str; filename, first_line)

    # `Expr` into `Syntax`: a macrocall and its arguments have the location of its
    # LineNumberNode.
    JuliaLowering.eval(test_mod, :(interp_x = 1))
    interp_expr(ex) = JuliaLowering.expr_to_est(ex, parse_at("ex", "caller.jl", 100))
    let ex = Expr(:macrocall, GlobalRef(GC, Symbol("@preserve")),
                  LineNumberNode(200, Symbol("callee.jl")), :interp_x, :(error("foo")))
        @test thrown_frames(interp_expr(ex)) ==
            [(Symbol("top-level scope"), Symbol("callee.jl"), 200)]
    end
    let ex = Expr(:macrocall, GlobalRef(Base, Symbol("@generated")),
                  LineNumberNode(200, Symbol("callee.jl")), :(f_interp_gen(x) = :(x)))
        f = JuliaLowering.eval(test_mod, interp_expr(ex))
        @test Base.invokelatest(f, 3) === 3
        m = only(methods(f))
        @test (m.file, m.line) == (Symbol("callee.jl"), 200)
    end

    # `Syntax` into `Syntax`
    let st = parse_at("begin\n    interp_x\nend", "caller.jl", 100),
        callee = parse_at("error(\"foo\")", "callee.jl", 200)
        @test thrown_frames(@ast _ st [:block st[1] callee]) == [
            (Symbol("macro expansion"), Symbol("callee.jl"), 200)
            (Symbol("top-level scope"), Symbol("caller.jl"), 101)
        ]
    end
end

@testset "Methods and modules given to a macro" begin
    # (func, line) of the frames from the caller of `error` to the function whose
    # name matches `last_name`, when `name` is called
    function thrown_frames(mod, name, last_name=Regex("^$name\$"))
        frames = try
            Base.invokelatest(@invokelatest(getglobal(mod, name)), "")
            @test false=="expected error"
        catch
            stacktrace(catch_backtrace())
        end
        i = findfirst(f->occursin(last_name, string(f.func)), frames)
        return [(f.func, f.line) for f in frames[2:i]]
    end
    mexp = Symbol("macro expansion")
    code = """
        macro as_is(ex)
            esc(ex)
        end
        macro in_block(ex)
            quote
                nothing
                \$(esc(ex))
            end
        end
        macro def(name)
            :(\$(esc(name))(x) = error(x))     # 11
        end

        "doc"
        function documented(x)
            y = x
            error(y)                          # 17
        end

        "doc"
        documented_short(x) = error(x)        # 21

        "doc"
        struct Documented
            a
            Documented(x) = error(x)          # 26
        end

        "doc"
        @generated function documented_gen(x)
            error("in the generator")         # 31
        end

        @in_block function surrounded(x)
            error(x)                          # 35
        end

        @as_is @in_block function surrounded_twice(x)
            error(x)                          # 39
        end

        @static if true
            "doc"
            function static_documented(x)
                f = y -> error(y)             # 45
                f(x)                          # 46
            end

            function static_macro(x)
                @in_block begin               # 50
                    error(x)                  # 51
                end
            end

            @def static_defined               # 55
        end

        @def defined                          # 58
        """
    # Locations are byte ranges in the first case, and lines in the second
    @testset "$(typeof(ex))" for ex in (
            JuliaSyntax.parseall(SyntaxTree, code; filename="margs.jl"),
            Meta.parseall(code; filename="margs.jl"))
        mod = Module()
        JuliaLowering.eval(mod, ex)
        @test thrown_frames(mod, :documented) == [(:documented, 17)]
        @test thrown_frames(mod, :documented_short) == [(:documented_short, 21)]
        @test thrown_frames(mod, :Documented) == [(:Documented, 26)]
        @test last.(thrown_frames(mod, :documented_gen, r"documented_gen@generator")) ==
            [31]
        @test thrown_frames(mod, :surrounded) == [(:surrounded, 35)]
        @test thrown_frames(mod, :surrounded_twice) == [(:surrounded_twice, 39)]
        let frames = thrown_frames(mod, :static_documented)
            @test last.(frames) == [45, 46]
            @test mexp ∉ first.(frames)
        end
        # Macros that are used in the method, or define it, still have a frame
        @test thrown_frames(mod, :static_macro) == [(mexp, 51), (:static_macro, 50)]
        @test thrown_frames(mod, :static_defined) == [(mexp, 11), (:static_defined, 55)]
        @test thrown_frames(mod, :defined) == [(mexp, 11), (:defined, 58)]
    end

    let mod = Module()
        JuliaLowering.include_string(mod, """
            "doc"
            module Documented
                f(x) = error(x)               # 3
                const toplevel_frames = try
                    error()                   # 5
                catch
                    stacktrace(catch_backtrace())
                end
            end
            """, "margs.jl")
        mod = @invokelatest mod.Documented
        @test thrown_frames(mod, :f) == [(:f, 3)]
        frame = @invokelatest(mod.toplevel_frames)[2]
        @test (frame.func, frame.line) == (Symbol("top-level scope"), 5)
    end
end
