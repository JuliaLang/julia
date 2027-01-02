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

function frames_to(f, name, args...)
    frames = try
        Base.invokelatest(f, args...)
        @test false=="expected error"
    catch
        stacktrace(catch_backtrace())
    end
    return frames[1:findfirst(x->x.func===name, frames)]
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
    let f = JuliaLowering.include_string(test_mod, """
        function f_assign_block_value(x)
            v = begin
                y = x
                sin(y, "a")
            end
            return v
        end
        """)
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_assign_block_value, 1)))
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
        frames = frames_to(f, :f_assign_block, 1)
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
        frames = frames_to(f, :f_assign_block_parsed, 1)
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
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_assign_block_expr, 1)))
        @test fl.line == 300
    end
end

@testset "Assignments are located at the values they compute" begin
    let f = JuliaLowering.include_string(test_mod, """
        function f_assigns_call(x)
            y =
                sin(x)
            return y
        end
        """)
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_assigns_call, "a")))
        @test (fl.line, fl.col) == (3, 9)
    end
    let f = JuliaLowering.include_string(@newmod(provenance_macro_call, Main, JL_NEW_EDITION), raw"""
        macro assign_call(x)
            @legacy_quote_to_syntax quote
                y =
                    sin($x)
                y
            end
        end
        f_assign_call(x) = @assign_call(x)
        """)
        frames = frames_to(f, :f_assign_call, "a")
        @test frames[end-1].func === Symbol("macro expansion")
        fl = Base.StackTraces.frame_location(frames[end-1])
        @test (fl.line, fl.col) == (4, 13)
    end
    let f = JuliaLowering.include_string(@newmod(provenance_macro_arg, Main, JL_NEW_EDITION), raw"""
        macro assign_arg(x)
            @legacy_quote_to_syntax quote
                y = $x
                y
            end
        end
        f_assign_arg(x) = @assign_arg sin(x)
        """)
        frames = frames_to(f, :f_assign_arg, "a")
        @test all(fr -> fr.func !== Symbol("macro expansion"), frames)
        fl = Base.StackTraces.frame_location(last(frames))
        @test (fl.line, fl.col, fl.line_end, fl.col_end) == (7, 31, 7, 36)
    end
end

@testset "Assignments of values generated for enclosing forms keep their locations" begin
    let f = JuliaLowering.include_string(test_mod, """
        function f_iterates(xs, ys)
            for a in xs, b in ys
                nothing
            end
        end
        """)
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_iterates, nothing, 1:1)))
        @test (fl.line, fl.col) == (2, 8)
        fl = Base.StackTraces.frame_location(last(frames_to(f, :f_iterates, 1:1, nothing)))
        @test (fl.line, fl.col) == (2, 17)
    end
    let f = JuliaLowering.include_string(@newmod(provenance_macro_for, Main, JL_NEW_EDITION), raw"""
        macro visit(xs, ys)
            @legacy_quote_to_syntax quote
                for a in $xs, b in $ys
                    nothing
                end
            end
        end
        f_visits(xs, ys) = @visit(xs, ys)
        """)
        frames = frames_to(f, :f_visits, 1:1, nothing)
        @test frames[end-1].func === Symbol("macro expansion")
        fl = Base.StackTraces.frame_location(frames[end-1])
        @test (fl.line, fl.col) == (3, 22)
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
