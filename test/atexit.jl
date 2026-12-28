# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

@testset "atexit.jl" begin
    function _atexit_tests_gen_cmd_eval(expr::String)
        # We run the atexit tests with 2 threads, for the parallelism tests at the end.
        cmd_eval = ```
        $(Base.julia_cmd()) -t2 -e $(expr)
        ```
        return cmd_eval
    end
    function _atexit_tests_gen_cmd_script(temp_dir::String, expr::String)
        script, io = mktemp(temp_dir)
        println(io, expr)
        close(io)
        # We run the atexit tests with 2 threads, for the parallelism tests at the end.
        cmd_script = ```
        $(Base.julia_cmd()) -t2 $(script)
        ```
        return cmd_script
    end
    atexit_temp_dir = mktempdir()
    atexit(() -> rm(atexit_temp_dir; force = true, recursive = true))
    @testset "these should exit with exit code 0" begin
        julia_expr_list = Dict(
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(0))
            exit(22)
            """ => 0,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(exitcode -> exitcode > 10 && exit(0))
            exit(22)
            """ => 0,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            )
        for julia_expr in keys(julia_expr_list)
            cmd_eval = _atexit_tests_gen_cmd_eval(julia_expr)
            cmd_script = _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr)
            expected_exit_code = julia_expr_list[julia_expr]
            @test success(cmd_eval)
            @test success(cmd_script)
            p_eval = run(cmd_eval; wait = false)
            p_script = run(cmd_script; wait = false)
            wait(p_eval)
            wait(p_script)
            @test p_eval.exitcode == expected_exit_code
            @test p_script.exitcode == expected_exit_code
        end
    end
    @testset "these should exit with exit code 1" begin
        julia_expr_list = Dict(
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(1))
            exit(22)
            """ => 1,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> ("No error"))
            atexit(() -> exit(1))
            exit(22)
            """ => 1,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(1))
            atexit(() -> exit(1))
            exit(22)
            """ => 1,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            )
        for julia_expr in keys(julia_expr_list)
            cmd_eval = _atexit_tests_gen_cmd_eval(julia_expr)
            cmd_script = _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr)
            expected_exit_code = julia_expr_list[julia_expr]
            @test_throws ProcessFailedException run(cmd_eval)
            @test_throws ProcessFailedException run(cmd_script)
            p_eval = run(cmd_eval; wait = false)
            p_script = run(cmd_script; wait = false)
            wait(p_eval)
            wait(p_script)
            @test p_eval.exitcode == expected_exit_code
            @test p_script.exitcode == expected_exit_code
        end
    end
    @testset "the main task ends while another task runs the exit hooks" begin
        # The exit code is that of `exit`, and all hooks run to their end.
        for (spawn, last_line) in (("@async", ""), ("Threads.@spawn", "error()"))
            julia_expr = """
            const hook_waits = Base.Event()
            atexit(() -> print("c"))
            atexit() do
                print("a")
                notify(hook_waits)
                sleep(1) # enough time for the main task to end
                print("b")
            end
            $spawn exit(3)
            wait(hook_waits)
            $last_line
            """
            for cmd in (_atexit_tests_gen_cmd_eval(julia_expr),
                        _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr))
                out = IOBuffer()
                p = run(pipeline(ignorestatus(cmd); stdout = out, stderr = devnull))
                @test p.exitcode == 3
                @test String(take!(out)) == "abc"
            end
        end
    end
    @testset "test exit codes other than 0 or 1" begin
        julia_expr_list = Dict(
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(13))
            exit(22)
            """ => 13,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(exitcode -> exit(exitcode+3))
            exit(22)
            """ => 25,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> ("No error"))
            atexit(() -> exit(5))
            exit(22)
            """ => 5,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(33))
            atexit(() -> exit(33))
            exit(22)
            """ => 33,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(21))
            atexit(() -> exit(21))
            exit(22)
            """ => 21,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            )
        for julia_expr in keys(julia_expr_list)
            cmd_eval = _atexit_tests_gen_cmd_eval(julia_expr)
            cmd_script = _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr)
            expected_exit_code = julia_expr_list[julia_expr]
            @test_throws(ProcessFailedException, run(cmd_eval))
            @test_throws(ProcessFailedException, run(cmd_script))
            p_eval = run(cmd_eval; wait = false)
            p_script = run(cmd_script; wait = false)
            wait(p_eval)
            wait(p_script)
            @test p_eval.exitcode == expected_exit_code
            @test p_script.exitcode == expected_exit_code
        end
    end
    @testset "exit(n) in a finalizer does not skip the remaining finalizers" begin
        # The buffer of `out` is written when its own finalizer closes it, after all others.
        setup = """
        const out = open(ARGS[1], "w")
        named(name, x = Ref(0); f = Returns(nothing)) = finalizer(_ -> (write(out, name); f()), x)
        """
        julia_expr_list = [
            # objects that are alive at exit
            """
            const a = named("a")
            const b = named("b"; f = () -> exit(7))
            const c = named("c")
            """ => (7, "cba"),
            # the last call determines the exit code
            """
            const a = named("a"; f = () -> exit(8))
            const b = named("b"; f = () -> exit(7))
            exit(22)
            """ => (8, "ba"),
            # garbage
            """
            @noinline garbage() = (named("a"); named("b"; f = () -> exit(7)); named("c"); nothing)
            garbage()
            GC.gc()
            sleep(60) # another thread may run the finalizers, so don't end before it exits
            """ => (7, "cba"),
            # a finalizer that runs other finalizers
            """
            const a = named("a")
            const o = Ref(0)
            named("b", o)
            named("c", o; f = () -> exit(7))
            const d = named("d"; f = () -> finalize(o))
            const e = named("e")
            """ => (7, "edcba"),
        ]
        for (julia_expr, (expected_exit_code, expected_out)) in julia_expr_list
            out = tempname(atexit_temp_dir)
            p = run(ignorestatus(`$(_atexit_tests_gen_cmd_eval(setup * julia_expr)) $out`))
            @test p.exitcode == expected_exit_code
            @test read(out, String) == expected_out
        end
    end
    @testset "test what happens if multiple places call exit(n)" begin
        julia_expr_list = Dict(
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(22))
            atexit(() -> exit(11))
            atexit(() -> exit(33))
            """ => 22,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(4))
            atexit(() -> exit(16))
            atexit(() -> exit(7))
            exit(22)
            """ => 4,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(() -> exit(21))
            atexit(exitcode -> exit(exitcode+3))
            exit(22)
            """ => 21,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            """
            atexit(exitcode -> exit(exitcode+3))
            atexit(() -> exit(21))
            exit(22)
            """ => 24,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            )
        for julia_expr in keys(julia_expr_list)
            cmd_eval = _atexit_tests_gen_cmd_eval(julia_expr)
            cmd_script = _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr)
            expected_exit_code = julia_expr_list[julia_expr]
            @test_throws(ProcessFailedException, run(cmd_eval))
            @test_throws(ProcessFailedException, run(cmd_script))
            p_eval = run(cmd_eval; wait = false)
            p_script = run(cmd_script; wait = false)
            wait(p_eval)
            wait(p_script)
            @test p_eval.exitcode == expected_exit_code
            @test p_script.exitcode == expected_exit_code
        end
    end
    # JuliaLang/julia#65667
    @testset "exit() does not wait for a thread of the default pool" begin
        julia_expr = """
        const busy = Threads.Atomic{Bool}(false)
        Threads.@spawn :default (busy[] = true; while busy[]; GC.safepoint(); end)
        while !busy[]; yield(); end
        exit(11)
        """
        p = run(`$(Base.julia_cmd()) -t1,1 -e $(julia_expr)`; wait = false)
        @test timedwait(() -> process_exited(p), 60) === :ok
        kill(p, Base.SIGKILL)
        wait(p)
        @test p.exitcode == 11
    end
    @testset "exit waits for finalizers that other threads are running" begin
        # The spawned task finalizes `garbage`, and is not done with it when the `atexit` hooks have
        # run. The exit finalizes `alive`, but only after that.
        gen_cmd(rest_of_finalizer) = _atexit_tests_gen_cmd_eval("""
            const running = Threads.Atomic{Bool}(false)
            const exiting = Threads.Atomic{Bool}(false)
            print_name(name) = ccall(:jl_safe_printf, Cvoid, (Cstring,), name)
            function finalize_garbage(_)
                @atomic running[] = true
                while !exiting[]; GC.safepoint(); end
                $rest_of_finalizer
                print_name("garbage ")
            end
            @noinline make_garbage() = (finalizer(finalize_garbage, Ref(0)); nothing)
            const alive = finalizer(_ -> print_name("alive"), Ref(0))
            atexit(() -> @atomic exiting[] = true)
            GC.disable_finalizers() # on this thread, which has to get to the exit
            Threads.@spawn while !running[]; make_garbage(); GC.gc(); end
            while !running[]; GC.safepoint(); end
            """)
        err = IOBuffer()
        cmd = gen_cmd("GC.gc(); t = time(); while time() < t + 1; GC.safepoint(); end")
        @test success(pipeline(cmd; stderr = err))
        @test occursin(r"^(garbage )+alive$", String(take!(err)))
        # a signal ends the wait for a finalizer that never returns
        if !Sys.iswindows()
            cmd = gen_cmd("""
                while true
                    Libc.systemsleep(1)
                    ccall(:kill, Cint, (Cint, Cint), getpid(), Base.SIGTERM)
                    GC.safepoint()
                end
                """)
            p = run(pipeline(cmd; stderr = devnull); wait = false)
            @test timedwait(() -> process_exited(p), 60) === :ok
            kill(p, Base.SIGKILL)
            @test p.termsignal == Base.SIGTERM
        end
    end
    @testset "test calling atexit() in parallel with running atexit hooks." begin
        # These tests cover 3 parallelism cases, as described by the following comments.
        julia_expr_list = Dict(
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            # 1. registering a hook from inside a hook
            """
            atexit() do
                atexit() do
                    exit(11)
                end
            end
            # This will attempt to exit 0, but the execution of the atexit hook will
            # register another hook, which will exit 11.
            exit(0)
            """ => 11,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            # 2. registering a hook from another thread while hooks are running
            """
            c = Channel()
            # This hook must execute _last_. (Execution is LIFO.)
            atexit() do
                put!(c, nothing)
                put!(c, nothing)
            end
            atexit() do
                # This will run in a concurrent task, testing that we can register atexit
                # hooks from another task while running atexit hooks.
                Threads.@spawn begin
                    take!(c) # block on c
                    atexit() do
                        exit(11)
                    end
                    take!(c) # keep the _atexit() loop alive until we've added another item.
                end
            end
            exit(0)
            """ => 11,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            # 3. attempting to register a hook after all hooks have finished (disallowed)
            """
            const atexit_has_finished = Threads.Atomic{Int}(0)
            atexit() do
                Threads.@spawn begin
                    # Block until the atexit hooks have all finished. We use a manual "spin
                    # lock" because task switch is disallowed inside the finalizer, below.
                    @atomic atexit_has_finished[] = 1
                    while atexit_has_finished[] == 1; GC.safepoint(); end
                    try
                        # By the time this runs, all the atexit hooks will be done.
                        # So this will throw.
                        atexit() do
                            exit(11)
                        end
                    catch
                        # Meaning we _actually_ exit 22.
                        exit(22)
                    end
                end
                while atexit_has_finished[] == 0; GC.safepoint(); end
            end
            # Finalizers run after the atexit hooks, so this blocks exit until the spawned
            # task above gets a chance to run.
            x = []
            finalizer(x) do x
                # Allow the spawned task to finish
                @atomic atexit_has_finished[] = 2
                # Then spin forever to prevent exit.
                while atexit_has_finished[] == 2; GC.safepoint(); end
            end
            exit(0)
            """ => 22,
            # ++++++++++++++++++++++++++++++++++++++++++++++++++++++++
            )
        for julia_expr in keys(julia_expr_list)
            cmd_eval = _atexit_tests_gen_cmd_eval(julia_expr)
            cmd_script = _atexit_tests_gen_cmd_script(atexit_temp_dir, julia_expr)
            expected_exit_code = julia_expr_list[julia_expr]
            @test_throws(ProcessFailedException, run(cmd_eval))
            @test_throws(ProcessFailedException, run(cmd_script))
            p_eval = run(cmd_eval; wait = false)
            p_script = run(cmd_script; wait = false)
            wait(p_eval)
            wait(p_script)
            @test p_eval.exitcode == expected_exit_code
            @test p_script.exitcode == expected_exit_code
        end
    end
    # a signal ends a process with a busy thread, for which the exit waits
    if !Sys.iswindows()
        # the exit closes this pipe before it waits; an earlier signal would not end the process
        late_kill(sig) = "open(`sh -c \"cat; sleep 1; kill -$sig \$(getpid())\"`, \"w\")"
        @testset "a busy thread, and a signal $name" for (name, code) in (
                # The main thread must be idle by then: a signal can hang the process if it
                # interrupts `malloc`, e.g. while this code is compiled, since the report allocates.
                "starts the exit" =>
                    "run(`sh -c \"sleep 1; kill \$(getpid())\"`; wait = false); sleep(100)",
                "during the exit" => late_kill("INT"),
                "that is intercepted, during the exit on another thread" =>
                    """Base.SignalCondition(Base.SIGTERM; intercept = true)
                       $(late_kill("TERM")); Threads.@spawn exit(); wait(Threads.Event())""")
            cmd = _atexit_tests_gen_cmd_eval("""
                const busy = Threads.Atomic{Bool}(false)
                Threads.@spawn (busy[] = true; while busy[]; end)
                while !busy[]; end
                $code
                """)
            p = run(cmd, devnull, devnull, devnull; wait = false)
            @test timedwait(() -> process_exited(p), 60) === :ok
            kill(p, Base.SIGKILL)
        end
        # an intercepted signal that doesn't ask the process to end, here of a timer, doesn't end the exit
        @test success(_atexit_tests_gen_cmd_eval("""
            Base.SignalCondition(Base.SIGALRM; intercept = true)
            ccall(:setitimer, Cint, (Cint, Ptr{Int}, Ptr{Cvoid}), 0, [0, 1000, 0, 1000], C_NULL)
            """))
    end
    # JuliaLang/julia#65939
    @testset "finalizers run at exit only on the exiting thread" begin
        # The finalizer of `stdout` writes the output to the file. The spawned tasks try to
        # take the finalizers from the exiting thread, and then never finish running them.
        # They win this race only now and then, so repeat it.
        julia_expr = """
        const exiting_thread = Threads.threadid()
        const nstarted = Threads.Atomic{Int}(0)
        for _ in 1:7
            Threads.@spawn begin
                Threads.atomic_add!(nstarted, 1)
                while true
                    GC.disable_finalizers()
                    GC.enable_finalizers() # runs pending finalizers
                    GC.safepoint()
                    t = time_ns() + rand(0:200_000)
                    while time_ns() < t; end
                end
            end
        end
        while nstarted[] < 7; yield(); end
        f(_) = while Threads.threadid() != exiting_thread; GC.safepoint(); end
        const objs = [finalizer(f, Ref(i)) for i in 1:100_000]
        atexit(() -> println("last line"))
        """
        outfile = joinpath(atexit_temp_dir, "stdout.txt")
        outputs = map(1:20) do _
            run(pipeline(`$(Base.julia_cmd()) -t8 -e $(julia_expr)`; stdout = outfile))
            return read(outfile, String)
        end
        @test all(==("last line\n"), outputs)
    end
    rm(atexit_temp_dir; force = true, recursive = true)
end
