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
end
