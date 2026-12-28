test_mod = @newmod()

@test isempty(current_exceptions())

@testset "tail position" begin

    @test JuliaLowering.include_string(test_mod, """
    try
        1
    catch
        2
    end
    """) == 1

    @test JuliaLowering.include_string(test_mod, """
    try
        error("hi")
        1
    catch
        2
    end
    """) == 2

    @test JuliaLowering.include_string(test_mod, """
    try
        error("hi")
    catch exc
        exc
    end
    """) == ErrorException("hi")


    @test JuliaLowering.include_string(test_mod, """
    try
        1
    catch
        2
    else
        3
    end
    """) == 3

    @test JuliaLowering.include_string(test_mod, """
    try
        error("hi")
        1
    catch
        2
    else
        3
    end
    """) == 2

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f()
            try
                return 1
            catch
            end
            return 2
        end
        f()
    end
    """) == 1

    @test JuliaLowering.include_string(test_mod, """
    begin
        function g()
            try
                return 1
            catch
            end
        end
        g()
    end
    """) == 1

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        while true
            try
                error("hi")
            catch
                x = 2
                break
            end
        end
        x
    end
    """) == 2

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        while true
            try
                x = 2
                break
            catch
            end
        end
        x
    end
    """) == 2
end

@testset "value position" begin

    @test JuliaLowering.include_string(test_mod, """
    let
        x = try
            1
        catch
            2
        end
        x
    end
    """) == 1

    @test JuliaLowering.include_string(test_mod, """
    let
        x = try
            error("hi")
            1
        catch
            2
        end
        x
    end
    """) == 2

    @test JuliaLowering.include_string(test_mod, """
    let
        x = try
            error("hi")
        catch exc
            exc
        end
        x
    end
    """) == ErrorException("hi")


    @test JuliaLowering.include_string(test_mod, """
    let
        x = try
            1
        catch
            2
        else
            3
        end
        x
    end
    """) == 3

    @test JuliaLowering.include_string(test_mod, """
    let
        x = try
            error("hi")
            1
        catch
            2
        else
            3
        end
        x
    end
    """) == 2

end

@testset "not value/tail position" begin

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        try
            x = 1
        catch
            x = 2
        end
        x
    end
    """) == 1

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        try
            error("hi")
            x = 1
        catch
            x = 2
        end
        x
    end
    """) == 2

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        try
            x = error("hi")
        catch exc
            x = exc
        end
        x
    end
    """) == ErrorException("hi")


    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        try
            x = 1
        catch
            x = 2
        else
            x = 3
        end
        x
    end
    """) == 3

    @test JuliaLowering.include_string(test_mod, """
    let x = -1
        try
            error("hi")
            x = 1
        catch
            x = 2
        else
            x = 3
        end
        x
    end
    """) == 2

end

@testset "exception stack" begin

    @test JuliaLowering.include_string(test_mod, """
    try
        try
            error("hi")
        catch
            error("ho")
        end
    catch
        a = []
        for x in current_exceptions()
            push!(a, x.exception)
        end
        a
    end
    """) == [ErrorException("hi"), ErrorException("ho")]

end

@test isempty(current_exceptions())

#-------------------------------------------------------------------------------
@testset "try/finally" begin

test_mod = @newmod()

@test JuliaLowering.include_string(test_mod, """
let x = -1
    try
        x = 1
    finally
        x = 2
    end
    x
end
""") == 2

@test JuliaLowering.include_string(test_mod, """
let x = -1
    try
        try
            error("hi")
            x = 1
        finally
            x = 2
        end
    catch
    end
    x
end
""") == 2

JuliaLowering.include_string(test_mod, """
begin
    function nested_finally(a, x, b, c)
        try
            try
                if x
                    return b
                end
                c
            finally
                push!(a, 1)
            end
        finally
            push!(a, 2)
        end
    end
end
""")
@test (a = []; res = test_mod.nested_finally(a, true, 100, 200); (a, res)) == ([1,2], 100)
@test (a = []; res = test_mod.nested_finally(a, false, 100, 200); (a, res)) == ([1,2], 200)

@test JuliaLowering.include_string(test_mod, """
try
    1
catch
    2
finally
    3
end
""") == 1

@test JuliaLowering.include_string(test_mod, """
try
    error("hi")
    1
catch
    2
finally
    3
end
""") == 2

@test JuliaLowering.include_string(test_mod, """
begin
    function f_try_catch_nospecialize(@nospecialize(cond))
        try
            cond && throw(ArgumentError(""))
        catch
            return 1
        end
        return 2
    end
    (
        f_try_catch_nospecialize(true),
        f_try_catch_nospecialize(false),
    )
end
""") == (1,2)

# The code of a `finally` block is repeated, so that there is a copy for exceptions
@testset "labels in finally" for eval_str in (jl_eval, fl_eval)
    @testset "$body" for (body, log1, log2) in [
            ("x == 2 && @goto e; p(1); @label e; p(2)", [1, 2], [2])
            ("p(@label l begin; break l (@label m begin; x == 2 && break m 1; 2; end); end)", [2], [1])
            # labels within the block, and outside of it
            ("""@label l for i in 1:3
                    try
                    finally
                        @label m for j in 1:3
                            j == 2 && continue m
                            p((i, j))
                        end
                        i == x && break l
                        continue
                    end
                end""", [(1, 1), (1, 3)], [(1, 1), (1, 3), (2, 1), (2, 3)])
            # labels of another function
            ("""g = Base.Experimental.@opaque y -> (y == 2 && @goto after; p(1); @label after; p(2))
                g(x)
                x == 2 && @goto after
                p(3)""", [1, 2, 3], [2])
        ]
        # The old lowering doesn't look for labels inside of the value of `break`
        eval_str === fl_eval && contains(body, "break l (@label") && continue
        @test eval_str(@newmod(), """
            function f(x, throws)
                log = []
                p(y) = push!(log, y)
                try
                    try
                        throws && error()
                    finally
                        $body
                    end
                catch
                end
                @label after
                return log
            end
            [f(x, throws) for x in 1:2 for throws in (false, true)]""") == [log1, log1, log2, log2]
    end

    # They can't be jumped to from outside of the block
    @test_throws "attempt to jump into catch or finally block" eval_str(@newmod(), """
        function g(f); @goto l; try; f(); finally; f(); @label l; end; end""")
    # The error is for the first copy, where the label has the name from the source
    eval_str === fl_eval && @test_throws "cannot goto label \"l\"" fl_eval(@newmod(), """
        function g(f); try; f(); finally; @goto l; try; @label l; catch; end; end; end""")

    # The type of a variable is repeated for each assignment
    @test eval_str(@newmod(), """
        let
            x::(@label l begin; break l Int; end) = 1
            x = 2.0
            x
        end""") === 2
end

@testset "continue/break and finally" for maybe_catch in ("", "catch _", "catch _\nelse")
    # break value should be evaluated before finally
    @test JuliaLowering.include_string(test_mod, """
    function f_break_value_finally()
        x = 1
        @label blk begin
            try
                break blk x
            $maybe_catch
            finally
                x = 2
            end
        end
    end
    f_break_value_finally()
    """) == 1
    @test isempty(current_exceptions())

    # continue in try -> finally block -> loop-cont
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
                continue
            $maybe_catch
            finally
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("finally", 1), ("try", 2), ("finally", 2), ("try", 3), ("finally", 3)]
    @test isempty(current_exceptions())

    # break in try -> finally block -> loop-exit
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
                break
            $maybe_catch
            finally
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("finally", 1)]
    @test isempty(current_exceptions())

    # break/continue in loop in try -> loop-cont, loop-exit -> finally
    @test JuliaLowering.include_string(test_mod, """
    let out = [], x = 1
        try
            push!(out, ("try", x))
            for outer x in 1:100
                push!(out, ("loop", x))
                x > 2 && break
                continue
                push!(out, ("bad", x))
            end
        $maybe_catch
        finally
            push!(out, ("finally", x))
        end
        out
    end
    """) == [("try", 1), ("loop", 1), ("loop", 2), ("loop", 3), ("finally", 3)]
    @test isempty(current_exceptions())

    # break/continue in loop in finally -> loop-cont, loop-exit
    @test JuliaLowering.include_string(test_mod, """
    let out = [], x = 1
        try
            push!(out, ("try", x))
        $maybe_catch
        finally
            for outer x in 1:100
                push!(out, ("loop", x))
                x > 2 && break
                continue
                push!(out, ("bad", x))
            end
            push!(out, ("finally", x))
        end
        out
    end
    """) == [("try", 1), ("loop", 1), ("loop", 2), ("loop", 3), ("finally", 3)]
    @test isempty(current_exceptions())

    # continue in finally -> loop-cont
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
            $maybe_catch
            finally
                continue
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("try", 2), ("try", 3)]
    @test isempty(current_exceptions())

    # break in finally -> loop-exit
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
            $maybe_catch
            finally
                break
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1)]
    @test isempty(current_exceptions())

    # error in try -> continue in finally -> loop-cont
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
                error()
            $maybe_catch
            finally
                continue
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("try", 2), ("try", 3)]
    @test isempty(current_exceptions())

    # error in try -> break in finally -> loop-exit
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2,3]
            try
                push!(out, ("try", x))
                error()
            $maybe_catch
            finally
                break
                push!(out, ("finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1)]
    @test isempty(current_exceptions())

    # (nested) continue in try -> finally block -> loop-cont
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2]
            try
                push!(out, ("try", x))
                continue
            $maybe_catch
            finally
                push!(out, ("finally", x))
                try
                    push!(out, ("try2", x))
                    continue
                finally
                    push!(out, ("finally2", x))
                end
                push!(out, ("bad_finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("finally", 1), ("try2", 1), ("finally2", 1),
             ("try", 2), ("finally", 2), ("try2", 2), ("finally2", 2)]
    @test isempty(current_exceptions())

    # (nested) break in try -> finally block -> loop-exit
    @test JuliaLowering.include_string(test_mod, """
    let out = []
        for x in [1,2]
            try
                push!(out, ("try", x))
                break
            $maybe_catch
            finally
                push!(out, ("finally", x))
                try
                    push!(out, ("try2", x))
                    break
                finally
                    push!(out, ("finally2", x))
                end
                push!(out, ("bad_finally", x))
            end
            push!(out, ("bad", x))
        end
        out
    end
    """) == [("try", 1), ("finally", 1), ("try2", 1), ("finally2", 1)]
    @test isempty(current_exceptions())

    @test jl_eval(test_mod, """let r = nothing
        try
            1
        finally
            r = (((x::T) where T) -> 1)
        end
        r(2)
    end""") == 1
end

    @testset "valid uses of @goto" for run in (JuliaLowering.include_string,
                                               fl_eval)
        # no finally block
        @test run(test_mod, """let v = []
            try
                @goto lab
                push!(v, 1)
            catch e
            else
            end
            @label lab
            v
        end
        """) == []
        @test run(test_mod, """let v = []
            try
                error()
            catch e
                @goto lab
                push!(v, 1)
            else
            end
            @label lab
            v, length(current_exceptions())
        end
        """) == ([], 0)
        @test run(test_mod, """let v = []
            try
            catch e
            else
                @goto lab
                push!(v, 1)
            end
            @label lab
            v
        end
        """) == []

        # with finally, but clearly not skipping it
        @test run(test_mod, """let v = []
            try
                @goto lab
                push!(v, 1)
                @label lab
            catch e
            else
            finally
            end
            v
        end
        """) == []
        @test run(test_mod, """let v = []
            try
                error()
            catch e
                @goto lab
                push!(v, 1)
                @label lab
            else
            finally
            end
            v
        end
        """) == []
        @test run(test_mod, """let v = []
            try
            catch e
            else
                @goto lab
                push!(v, 1)
                @label lab
            finally
            end
            v
        end
        """) == []
        @test run(test_mod, """let v = []
            try
            catch e
            else
            finally
                @goto lab
                push!(v, 1)
                @label lab
            end
            v
        end
        """) == []
    end

# The value is kept in a slot, which `T` can't be assigned to directly
@testset "$run: $body" for body in [
        "try; return T; finally; sin(1); end",
        "@label l begin; x == 1 && break l T; T; end",
        # A `break` value that never returns
        "@label l begin; x == 1 && break l (return T); 2; end",
    ], run in (jl_eval, fl_eval)
    f = run(@newmod(), "f(x::T) where {T} = $body; f")
    @test isempty(Base.Compiler.validate_code(only(code_lowered(f))))
    @test f(1) === Int
end

end
