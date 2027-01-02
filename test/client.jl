# This file is a part of Julia. License is MIT: https://julialang.org/license

import Base.StackTraces: StackFrame

nested_error_expr = quote
    try
        __not_a_binding__
    catch
        1 ÷ 0  # Generate error while handling error
    end
end

nested_error_pattern = r"""
    ERROR: DivideError: integer division error
    Stacktrace:.*

    caused by: UndefVarError: `__not_a_binding__` not defined in `Main`
    Stacktrace:.*
    """s

@testset "display_error" begin
    # Display of errors which cause more than one entry on the exception stack
    excs = try
        Core.eval(Main, nested_error_expr)
    catch
        Base.current_exceptions()
    end
    @test typeof.(first.(excs)) == [UndefVarError, DivideError]
    @test occursin(nested_error_pattern, sprint(Base.display_error, excs))

    @test occursin(r"""
        2-element ExceptionStack:
        DivideError: integer division error
        Stacktrace:.*

        caused by: UndefVarError: `__not_a_binding__` not defined in `Main`
        Stacktrace:.*
        """s, sprint(show, excs))
end

@testset "Fallback REPL" begin
    # Fallback REPL should show errors with display_error
    errio = IOBuffer()
    Base.eval_user_input(errio, nested_error_expr, true)
    err_str = String(take!(errio))
    @test occursin(nested_error_pattern, err_str)

    # a trailing `;` hides the value of a statement (#26320)
    input = """
        1
        2;
        3 # ;
        4; # comment
        5; 6
        7; 8 ;; #= ; =#
        string("9;")
        begin
            10;
        end
        begin
            11
        end;
        ans
        """
    output = "1\n3\n6\n\"9;\"\n10\n11\n"
    cmd = `$(Base.julia_cmd()) --startup-file=no --color=no`
    @test read(pipeline(IOBuffer(input), cmd), String) == output
    mktemp() do path, io
        write(io, input)
        close(io)
        @test read(pipeline(path, cmd), String) == output
    end
end

@testset "display_error(io, er, bt) works" begin
    errio = IOBuffer()
    Base.display_error(errio, ErrorException, [])
    err_str = String(take!(errio))
    @test occursin(r"""
        ERROR: ErrorException
        """s, err_str)
end

@testset "defining `ans` and `err`" begin
    @test eval(:(ans = 1)) == 1
    @test eval(:(err = 1)) == 1
end

@testset "scrub REPL-related frames" begin
    repl_bt = [StackFrame(:foo, "foo.jl", 1),
          StackFrame(:__repl_entry_anysuffix, "client.jl", 2),
          StackFrame(:bar, "bar.jl", 3)]
    scrubbed_repl_bt = Base.scrub_repl_backtrace(repl_bt)

    nonrepl_bt = [StackFrame(:foo, "foo.jl", 1),
          StackFrame(:baz, "baz.jl", 2),
          StackFrame(:bar, "bar.jl", 3)]
    scrubbed_nonrepl_bt = Base.scrub_repl_backtrace(nonrepl_bt)

    @test length(scrubbed_repl_bt) == 1
    @test scrubbed_repl_bt[1].func == :foo
    @test length(scrubbed_nonrepl_bt) == 3

    # driver entries (script/-e execution) cut like REPL entries, including
    # the eval/include machinery they run user code through
    script_bt = [StackFrame(:foo, "foo.jl", 1),
          StackFrame(Symbol("top-level scope"), "script.jl", 2),
          StackFrame(:include_string, "loading.jl", 3),
          StackFrame(:_include, "loading.jl", 4),
          StackFrame(:__script_entry_include, "client.jl", 5),
          StackFrame(:exec_options, "client.jl", 6),
          StackFrame(:_start, "client.jl", 7)]
    @test [f.func for f in Base.scrub_repl_backtrace(script_bt)] ==
        [:foo, Symbol("top-level scope")]

    # machinery frames not adjacent to the driver cut belong to user code
    user_eval_bt = [StackFrame(:foo, "foo.jl", 1),
          StackFrame(:eval, "boot.jl", 2),
          StackFrame(Symbol("top-level scope"), "script.jl", 3),
          StackFrame(:eval, "boot.jl", 4),
          StackFrame(:__script_entry_eval, "client.jl", 5)]
    @test [f.func for f in Base.scrub_repl_backtrace(user_eval_bt)] ==
        [:foo, :eval, Symbol("top-level scope")]

    errio = IOBuffer()
    lower_errexpr = :(@bad)
    Base.eval_user_input(errio, lower_errexpr, false)
    outstr = String(take!(errio))
    @test occursin("ERROR: LoadError: UndefVarError: `@bad`", outstr)
    @test !occursin("_repl_entry", outstr)
    @test !occursin(r"\.[/\\]client.jl", outstr)

    errexpr = :(error("fail"))
    Base.eval_user_input(errio, errexpr, false)
    outstr = String(take!(errio))
    @test occursin("ERROR: fail", outstr)
    @test !occursin("_repl_entry", outstr)
    @test !occursin(r"\.[/\\]client.jl", outstr)
end

isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")

# ^C cancels the user code that is running, but the session goes on after it. The code here
# does itself what a ^C does, without a signal: it cancels the source of the current ^C epoch.
@testset "cancelled input" begin
    cancel = "Base.cancel!(Base._sigint_episode[][1]); sleep(0.1); println(\"FAIL: not cancelled\")"
    exe = joinpath(Sys.BINDIR, Base.julia_exename())
    function check_output(output, exitcode; ncancelled)
        @test count("CancellationRequest: Safe Cancellation", output) == ncancelled
        @test !occursin("caused by", output)
        @test !occursin("FAIL", output)
        @test occursin(r"^(julia> )?42$"m, replace(output, "\r" => "", r"\e\[[0-9;]*m" => ""))
        @test exitcode == 0
    end

    mktempdir() do dir
        # the evaluation of the first statement and the display of the value of the fourth are
        # cancelled
        input = """
            $cancel
            struct CancelledShow; end
            @eval (Base.show(io::IO, ::CancelledShow) = ($cancel); nothing)
            CancelledShow()
            6 * 7
            """
        file = joinpath(dir, "input.jl")
        write(file, input)
        @testset "from a $kind, color=$color" for kind in ("file", "pipe"), color in ("no", "yes")
            stdin = kind == "file" ? file : IOBuffer(input)
            out = Pipe()
            p = run(pipeline(`$exe --startup-file=no --color=$color`; stdin, stdout=out, stderr=out), wait=false)
            close(out.in)
            output = read(out, String)
            wait(p)
            check_output(output, p.exitcode, ncancelled=2)
        end

        # in a terminal, which echoes the input
        Sys.isunix() || return
        function run_on_pty(args, input, env...)
            local output, p
            Main.FakePTYs.with_fake_pty() do pts, ptm
                cmd = addenv(`$exe --startup-file=no --banner=no -q $args`, "TERM" => "dumb", env...)
                p = run(detach(cmd), pts, pts, pts, wait=false)
                Base.close_stdio(pts)
                write(ptm, input)
                buf = IOBuffer()
                try
                    while !eof(ptm)
                        write(buf, readavailable(ptm))
                    end
                catch e
                    e isa Base.IOError || rethrow() # EIO, since the process has exited
                end
                output = String(take!(buf))
                wait(p)
            end
            return output, p.exitcode
        end

        @testset "fallback REPL, color=$color" for color in ("no", "yes")
            output, exitcode = run_on_pty(`--color=$color`, "$cancel\n6 * 7\nexit()\n",
                                          "JULIA_FALLBACK_REPL" => "true")
            check_output(replace(output, cancel => ""), exitcode, ncancelled=1)
        end

        # the other hooks still run, and the REPL starts
        @testset "atreplinit hook" begin
            hooks = joinpath(dir, "hooks.jl")
            write(hooks, """
                atreplinit(repl -> println("last hook"))
                atreplinit(repl -> ($cancel))
                """)
            output, exitcode = run_on_pty(`--color=no -i $hooks`, "6 * 7\nexit()\n")
            check_output(output, exitcode, ncancelled=1)
            @test occursin("last hook", output)
        end
    end
end
