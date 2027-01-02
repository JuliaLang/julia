# This file is a part of Julia. License is MIT: https://julialang.org/license

import Libdl

# helper function for passing input to stdin
# and returning the stdout result
function writereadpipeline(input, exename; stderr=nothing)
    p = open(pipeline(exename; stderr), "w+")
    @async begin
        write(p.in, input)
        close(p.in)
    end
    return (read(p.out, String), success(p))
end

# helper function for returning stderr and stdout
# from running a command (ignoring failure status)
function readchomperrors(exename::Cmd)
    out = Base.PipeEndpoint()
    err = Base.PipeEndpoint()
    p = run(exename, devnull, out, err, wait=false)
    o = @async(readchomp(out))
    e = @async(readchomp(err))
    return (success(p), fetch(o), fetch(e))
end

# helper function for tests that expect successful command execution
# logs detailed error information if the command fails
function test_read_success(cmd::Cmd, expected_type::Type=String)
    success, out, err = readchomperrors(cmd)
    if !success
        println("---- Command failed: ")
        show(cmd)
        println("stdout:\n", out)
        println("stderr:\n", err)
        println("----")
    end
    @test success
    return expected_type == String ? out : parse(expected_type, out)
end

function format_filename(s)
    p = ccall(:jl_format_filename, Cstring, (Cstring,), s)
    r = unsafe_string(p)
    ccall(:free, Cvoid, (Cstring,), p)
    return r
end

# Returns true if the given command errors, but doesn't signal
function errors_not_signals(cmd::Cmd)
    p = run(pipeline(ignorestatus(cmd); stdout=devnull, stderr=devnull))
    return errors_not_signals(p)
end
function errors_not_signals(p::Base.Process)
    wait(p)
    return process_exited(p) && !Base.process_signaled(p) && !success(p)
end

let
    fn = format_filename("a%d %p %i %L %l %u z")
    hd = withenv("HOME" => nothing) do
        # get the homedir, as reported by uv_os_get_passwd, as used by jl_format_filename
        try
            homedir()
        catch ex
            (ex isa Base.IOError && ex.code == Base.UV_ENOENT) || rethrow(ex)
            ""
        end
    end
    @test startswith(fn, "a$hd ")
    @test endswith(fn, " z")
    @test !occursin('%', fn)
    @test occursin(" $(getpid()) ", fn)
    @test occursin(" $(Libc.gethostname()) ", fn)
    @test format_filename("%a%%b") == "a%b"
end

if Sys.isunix()
    # with the event loop on another thread, thread 0 sleeps in the scheduler
    @testset "SIGQUIT prints task backtraces (io_thread=$io_thread)" for io_thread in (false, true)
        script = """
            mutable struct RLimit
                cur::Int64
                max::Int64
            end
            const RLIMIT_CORE = 4 # from /usr/include/sys/resource.h
            ccall(:setrlimit, Cint, (Cint, Ref{RLimit}), RLIMIT_CORE, Ref(RLimit(0, 0)))
            $(io_thread ? "Base.Experimental.make_io_thread(); sleep(0.1)" : "")
            write(stdout, "r")
            wait()
        """
        exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
        errp = PipeBuffer()
        # disable coredumps for this process
        p = open(pipeline(`$exename -e $script`, stderr=errp), "r")
        @test read(p, UInt8) == UInt8('r')
        # The process might ignore the first SIGQUIT, since it will try to then run cleanup,
        # which may fail for many reasons.
        # The process will not ignore the second SIGQUIT, but the kernel might ignore it.
        # So keep sending SIGQUIT every few seconds until the kernel delivers the second one
        # and `p` exits.
        # the delay lets the child go idle, so thread 0 parks in the scheduler
        t = Timer(0.5, interval=10) do t; Base.kill(p, Base.SIGQUIT); end
        wait(p)
        close(t)
        err_s = readchomp(errp)
        @test Base.process_signaled(p) && p.termsignal == Base.SIGQUIT
        @test occursin("==== Thread ", err_s)
        @test occursin("==== Done", err_s)
    end

    # The handler of SIGALRM sends the SIGTERM. It likely runs while the main thread waits for a
    # collection, and then keeps it there for another second. This doesn't happen each time, so try
    # it a few times. Nothing may be compiled then, since the exit can't interrupt that safely.
    @testset "SIGTERM while the main thread waits for the GC" begin
        script = """
            const data = [Ref(i) for i in 1:10^6] # so that a collection takes a while
            const ready = Threads.Atomic{Bool}(false)
            function main()
                ready[] = true
                while true
                    GC.safepoint()
                end
            end
            handler = cglobal((:sigterm_and_sleep, "libccalltest"))
            @ccall signal(14::Cint, handler::Ptr{Cvoid})::Ptr{Cvoid} # SIGALRM
            Threads.@spawn begin
                while !ready[]
                    GC.safepoint()
                end
                @ccall alarm(1::Cuint)::Cuint
                while true
                    GC.gc()
                    @ccall gc_safe=true usleep(1000::Cuint)::Cint
                end
            end
            main()
        """
        cmd = `$(Base.julia_cmd()) --startup-file=no --threads=2 -e $script`
        ps = [run(pipeline(cmd, stdout=devnull, stderr=devnull), wait=false) for _ in 1:3]
        t = Timer(_ -> foreach(p -> kill(p, Base.SIGKILL), ps), 60)
        foreach(wait, ps)
        close(t)
        @test all(p -> p.termsignal == Base.SIGTERM, ps)
    end

    # The exit switches to another task, which stops at GC safepoints. These signals use the signal
    # stack, too. Collect only while that task runs, since the exit is slow otherwise.
    # The exit waits five seconds for the handler, and then starts on a new stack.
    @testset "SIGTERM while the main thread is on the signal stack for $seconds s" for seconds in (1, 6)
        script = """
            const ready = Threads.Atomic{Bool}(false)
            const collecting = Threads.Atomic{Bool}(false)
            const ncollections = Threads.Atomic{Int}(0)
            function stop_at_safepoints()
                collecting[] = true
                while ncollections[] < 10
                    GC.safepoint()
                end
                collecting[] = false
            end
            atexit() do
                wait(@async stop_at_safepoints())
                print("done")
            end
            function main()
                ready[] = true
                while true
                    GC.safepoint()
                end
            end
            handler = cglobal((:sigterm_and_sleep, "libccalltest"))
            unsafe_store!(cglobal((:sigterm_sleep_seconds, "libccalltest"), Cint), $seconds)
            @ccall "libccalltest".signal_on_sigstack(14::Cint, handler::Ptr{Cvoid})::Cint # SIGALRM
            Threads.@spawn begin
                while !ready[]
                    GC.safepoint()
                end
                @ccall alarm(1::Cuint)::Cuint
                while !collecting[]
                    GC.safepoint()
                end
                while collecting[]
                    GC.gc(false)
                    Threads.atomic_add!(ncollections, 1)
                end
            end
            main()
        """
        cmd = `$(Base.julia_cmd()) --startup-file=no --threads=2 -e $script`
        out = IOBuffer()
        err = IOBuffer()
        p = run(pipeline(cmd, stdout=out, stderr=err), wait=false)
        t = Timer(_ -> kill(p, Base.SIGKILL), 60)
        wait(p)
        close(t)
        p.termsignal == Base.SIGTERM || print(stderr, String(take!(err))) # the reports of the signals
        @test p.termsignal == Base.SIGTERM
        @test String(take!(out)) == "done"
    end

    # issue #50743
    @testset "abort backtrace reaches Julia" begin
        script = """
            mutable struct RLimit
                cur::Int64
                max::Int64
            end
            const RLIMIT_CORE = 4 # from /usr/include/sys/resource.h
            ccall(:setrlimit, Cint, (Cint, Ref{RLimit}), RLIMIT_CORE, Ref(RLimit(0, 0)))
            GC.enable(false)
            const refs = [Ref(i) for i in 1:100_000]
            @noinline abort_from_julia() = ccall(:abort, Cvoid, ())
            abort_from_julia()
        """
        exename = `$(Base.julia_cmd()) --startup-file=no --color=no --compile=yes -g1`
        errp = PipeBuffer()
        p = run(pipeline(ignorestatus(`$exename -e $script`), stderr=errp))
        err_s = read(errp, String)
        @test Base.process_signaled(p) && p.termsignal == 6 # SIGABRT
        @test occursin("abort_from_julia at none:", err_s)
        # issue #60125: the count includes what was allocated since the last collection
        @test parse(Int, match(r"^Allocations: (\d+) \(Pool: "m, err_s)[1]) >= 100_000
    end
end

@testset "julia_cmd" begin
    julia_basic = Base.julia_cmd()
    function get_julia_cmd(arg)
        io = Base.BufferStream()
        cmd = `$julia_basic $arg -e 'print(repr(Base.julia_cmd()))'`
        try
            run(pipeline(cmd, stdout=io, stderr=io))
        catch
            closewrite(io)
            @error "cmd failed" cmd read(io, String)
            rethrow()
        end
        closewrite(io)
        return read(io, String)
    end

    opts = Base.JLOptions()

    for (arg, default) in (
                            # Use a Cmd to handle space nicely when
                            # interpolating inside another Cmd.
                            (`-C $(unsafe_string(opts.cpu_target))`,  false),

                            ("-J$(unsafe_string(opts.image_file))",  false),

                            ("--depwarn=yes",   false),
                            ("--depwarn=error", false),
                            ("--depwarn=no",    true),

                            ("--check-bounds=yes",  false),
                            ("--check-bounds=no",   false),
                            ("--check-bounds=auto", true),

                            ("--inline=no",         false),
                            ("--inline=yes",        true),

                            ("-O0", false),
                            ("-O1", false),
                            ("-O2", true),
                            ("-O3", false),

                            ("--min-optlevel=0",    true),
                            ("--min-optlevel=1",    false),
                            ("--min-optlevel=2",    false),
                            ("--min-optlevel=3",    false),

                            ("-g0", false),
                            ("-g1", false),
                            ("-g2", false),

                            ("--compile=no",    false),
                            ("--compile=all",   false),
                            ("--compile=min",   false),
                            ("--compile=yes",   true),

                            ("--code-coverage=@",    false),
                            ("--code-coverage=user", false),
                            ("--code-coverage=all",  false),
                            ("--code-coverage=none", true),

                            ("--code-coverage-mode=count", false),
                            ("--code-coverage-mode=hit",   true),

                            ("--track-allocation=@",    false),
                            ("--track-allocation=user", false),
                            ("--track-allocation=all",  false),
                            ("--track-allocation=none", true),

                            ("--color=yes", false),
                            ("--color=no",  false),

                            ("--startup-file=no",   false),
                            ("--startup-file=yes",  true),

                            ("--pkgimages=yes", true),
                            ("--pkgimages=no",  false),
                        )
        @testset "$arg" begin
            str = arg isa Cmd ? join(arg.exec, ' ') : arg
            if default
                @test !occursin(str, get_julia_cmd(arg))
            else
                @test occursin(str, get_julia_cmd(arg))
            end
        end
    end

    # Test empty `cpu_target` gives a helpful error message, issue #52209.
    io = IOBuffer()
    p = run(pipeline(`$(Base.julia_cmd(; cpu_target="")) --startup-file=no -e ''`; stderr=io); wait=false)
    wait(p)
    @test p.exitcode == 1
    @test occursin("empty CPU name", String(take!(io)))

    # Test --cpu-target=help prints available targets and exits cleanly
    let v = readchomperrors(`$(Base.julia_cmd(; cpu_target="help"))`)
        @test v[1] == true  # exits with 0
        @test occursin("Available CPU targets:", v[2])
        @test occursin("Host CPU:", v[2])
        # It also explains the syntax and lists the features, issue #26886.
        @test occursin("<cpu>[,+<feature>][,-<feature>]...", v[2])
        for option in ("clone_all", "base(<n>)", "opt_size", "min_size")
            @test occursin("\n  $option ", v[2])
        end
        if Sys.ARCH in (:x86_64, :i686)
            @test occursin(r"^  avx2 +- "m, v[2])
        elseif Sys.ARCH === :aarch64
            @test occursin(r"^  neon +- "m, v[2])
        end
    end

    # Test an incompatible `cpu_target` names the missing features
    if Sys.ARCH === :x86_64
        let v = readchomperrors(`$(Base.julia_cmd(; cpu_target="native,-sse2")) --startup-file=no -e ''`)
            @test !v[1]
            @test occursin("Unable to find compatible target in cached code image. It was compiled for", v[3])
            @test occursin(r"lacks: [^.]*\bsse2\b", v[3])
        end
    end

    # Test that a `cpu_target` beyond the host is limited to the host's features, issue #65613
    if Sys.ARCH !== :i686 # there, Julia doesn't detect the host's features
        script = "print(first(Base.current_image_targets()).features_en)"
        native, beyond = map(("native", "native," * ccall(:jl_cpu_codegen_features, String, ()))) do cpu_target
            readchomperrors(`$(Base.julia_cmd(; cpu_target)) --startup-file=no -e $script`)
        end
        @test native[1]
        @test beyond[1]
        @test beyond[2] == native[2]
    end
end

let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`,
    pathsep = Sys.iswindows() ? ";" : ":"
    # tests for handling of ENV errors
    mktempdir() do child_cwd
        let
            io = IOBuffer()
            cmd = setenv(
                `$exename -i -E '@assert isempty(LOAD_PATH); push!(LOAD_PATH, "@stdlib"); @isdefined InteractiveUtils'`,
                "JULIA_LOAD_PATH" => "",
                "JULIA_DEPOT_PATH" => pathsep,
                "HOME" => homedir(),
            )
            v = writereadpipeline(
                "println(\"REPL: \", @which(less), @isdefined(InteractiveUtils))",
                Cmd(cmd; dir=child_cwd);
                stderr=io,
            )
            # @which is undefined
            @test_broken v == ("false\nREPL: InteractiveUtilstrue\n", true)
            stderr = String(take!(io))
            @test_broken isempty(stderr)
        end
        let
            cmd = setenv(
                `$exename -i -e 'const InteractiveUtils = 3'`,
                "JULIA_LOAD_PATH" => pathsep^3,
                "JULIA_DEPOT_PATH" => pathsep^3,
                "HOME" => homedir(),
            )
            v = writereadpipeline(
                "println(\"REPL: \", InteractiveUtils)", Cmd(cmd; dir=child_cwd))
            # TODO: ideally, `@which`, etc. would still work, but Julia can't handle `using $InteractiveUtils`
            @test v == ("REPL: 3\n", true)
        end
        @test isempty(readdir(child_cwd))
    end
    @testset let v = readchomperrors(`$exename -i -e '
            empty!(LOAD_PATH)
            @eval Sys STDLIB=mktempdir()
            Base.unreference_module(Base.PkgId(Base.UUID(0xb77e0a4c_d291_57a0_90e8_8db25a27a240), "InteractiveUtils"))
            '`)
        # simulate not having a working version of InteractiveUtils,
        # make sure this is a non-fatal error and the REPL still loads
        @test v[1]
        @test isempty(v[2])
        # Can't load REPL if it's outside the sysimg if we break the load path.
        # Need to rewrite this test nicer
        # ┌ Warning: REPL provider not available: using basic fallback
        # └ @ Base client.jl:459
        @test_broken startswith(v[3], "┌ Warning: Failed to import InteractiveUtils into module Main\n")
    end
    real_threads = string(ccall(:jl_cpu_threads, Int32, ()))
    for nc in ("0", "-2", "x", "2x", " ", "")
        v = readchomperrors(addenv(`$exename -i -E 'Sys.CPU_THREADS'`, "JULIA_CPU_THREADS" => nc))
        @test v == (true, real_threads,
            "WARNING: couldn't parse `JULIA_CPU_THREADS` environment variable. Defaulting Sys.CPU_THREADS to $real_threads.")
    end
    for nc in ("1", " 1 ", " +1 ", " 0x1 ")
        @testset let v = readchomperrors(addenv(`$exename -i -E 'Sys.CPU_THREADS'`, "JULIA_CPU_THREADS" => nc))
            @test v[1]
            @test v[2] == "1"
            @test isempty(v[3])
        end
    end

    @testset let v = readchomperrors(addenv(`$exename -e 0`, "JULIA_LLVM_ARGS" => "-print-options"))
        @test v[1]
        @test contains(v[2], r"print-options + = 1")
        @test contains(v[2], r"combiner-store-merge-dependence-limit + = 4")
        @test contains(v[2], r"enable-tail-merge + = 2")
        @test isempty(v[3])
    end
    @testset let v = readchomperrors(addenv(`$exename -e 0`, "JULIA_LLVM_ARGS" => "-print-options -enable-tail-merge=1 -combiner-store-merge-dependence-limit=6"))
        @test v[1]
        @test contains(v[2], r"print-options + = 1")
        @test contains(v[2], r"combiner-store-merge-dependence-limit + = 6")
        @test contains(v[2], r"enable-tail-merge + = 1")
        @test isempty(v[3])
    end
    @testset "time-trace" begin
        mktempdir() do dir
            tracefile = joinpath(dir, "test_trace.json")
            # Use forward slashes on Windows to avoid LLVM command line parser issues with backslashes
            tracefile_arg = Sys.iswindows() ? replace(tracefile, "\\" => "/") : tracefile
            v = readchomperrors(addenv(`$exename -e "1+1"`, "JULIA_LLVM_ARGS" => "-time-trace -time-trace-file=$tracefile_arg"))
            @test v[1]
            @test isfile(tracefile)
            content = read(tracefile, String)
            @test startswith(content, "{\"traceEvents\":")
        end
    end
end

let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    # --version
    let v = split(read(`$exename -v`, String), "julia version ")[end]
        @test Base.VERSION_STRING == chomp(v)
    end
    @test read(`$exename -v`, String) == read(`$exename --version`, String)

    # --help
    let header = "\n    julia [switches] -- [programfile] [args...]"
        @test startswith(read(`$exename -h`, String), header)
        @test startswith(read(`$exename --help`, String), header)
    end

    # Test to make sure that command line --help and --help-hidden do not return a description which is more than 100 characters wide
    @test isempty(filter(x->length(x) > 100, readlines(`$exename -h`)))
    @test isempty(filter(x->length(x) > 100, readlines(`$exename --help-hidden`)))

    # ~ expansion in --project and JULIA_PROJECT
    if !Sys.iswindows()
        let expanded = abspath(expanduser("~/foo/Project.toml"))
            @test expanded == readchomp(`$exename --project='~/foo' -e 'println(Base.active_project())'`)
            @test expanded == readchomp(`$exename -P '~/foo' -e 'println(Base.active_project())'`)
            @test expanded == readchomp(addenv(`$exename -e 'println(Base.active_project())'`, "JULIA_PROJECT" => "~/foo"))
        end
    end

    # handling of @projectname in --project and JULIA_PROJECT
    let expanded = abspath(Base.load_path_expand("@foo"))
        @test expanded == readchomp(`$exename --project='@foo' -e 'println(Base.active_project())'`)
        @test expanded == readchomp(`$exename -P '@foo' -e 'println(Base.active_project())'`)
        @test expanded == readchomp(addenv(`$exename -e 'println(Base.active_project())'`, "JULIA_PROJECT" => "@foo", "HOME" => homedir()))
    end

    # --project=@script handling
    let expanded = abspath(joinpath(@__DIR__, "project", "ScriptProject"))
        script = joinpath(expanded, "bin", "script.jl")
        # Check running julia with --project=@script both within and outside the script directory
        @testset "--@script from $name" for (name, dir) in [("project", expanded), ("outside", pwd())]
            @test joinpath(expanded, "Project.toml") == readchomp(Cmd(`$exename --project=@script $script`; dir))
            @test joinpath(expanded, "Project.toml") == readchomp(Cmd(`$exename -P @script $script`; dir))
            @test joinpath(expanded, "SubProject", "Project.toml") == readchomp(Cmd(`$exename --project=@script/../SubProject $script`; dir))
        end
    end

    # handling of `@temp` in --project and JULIA_PROJECT
    @test tempdir() == readchomp(`$exename --project=@temp -e 'println(Base.active_project())'`)[1:lastindex(tempdir())]
    @test tempdir() == readchomp(`$exename -P @temp -e 'println(Base.active_project())'`)[1:lastindex(tempdir())]
    @test tempdir() == readchomp(addenv(`$exename -e 'println(Base.active_project())'`, "JULIA_PROJECT" => "@temp", "HOME" => homedir()))[1:lastindex(tempdir())]

    # --quiet, --banner
    # without the `-q` that `julia_cmd()` passes on from a quiet parent
    let p = "print((Base.JLOptions().quiet, Base.JLOptions().banner))",
        exename = `$(filter(!=("-q"), collect(exename)))`
        @test read(`$exename                   -e $p`, String) == "(0, -1)"
        @test read(`$exename -q                -e $p`, String) == "(1, 0)"
        @test read(`$exename --quiet           -e $p`, String) == "(1, 0)"
        @test read(`$exename --banner=no       -e $p`, String) == "(0, 0)"
        @test read(`$exename --banner=yes      -e $p`, String) == "(0, 1)"
        @test read(`$exename --banner=short    -e $p`, String) == "(0, 2)"
        @test read(`$exename -q --banner=no    -e $p`, String) == "(1, 0)"
        @test read(`$exename -q --banner=yes   -e $p`, String) == "(1, 1)"
        @test read(`$exename -q --banner=short -e $p`, String) == "(1, 2)"
        @test read(`$exename --banner=no  -q   -e $p`, String) == "(1, 0)"
        @test read(`$exename --banner=yes -q   -e $p`, String) == "(1, 1)"
        @test read(`$exename --banner=short -q -e $p`, String) == "(1, 2)"
    end

    # --home
    @test "" == test_read_success(`$exename -H $(Sys.BINDIR)`)
    @test "" == test_read_success(`$exename --home=$(Sys.BINDIR)`)

    # --eval
    @test "" == test_read_success(`$exename -e "exit(0)"`)
    @test errors_not_signals(`$exename -e "exit(1)"`)
    @test "" == test_read_success(`$exename --eval="exit(0)"`)
    @test errors_not_signals(`$exename --eval="exit(1)"`)
    @test errors_not_signals(`$exename -e`)
    @test errors_not_signals(`$exename --eval`)
    # --eval --interactive (replaced --post-boot)
    @test "" == test_read_success(`$exename -i -e "exit(0)"`)
    @test errors_not_signals(`$exename -i -e "exit(1)"`)
    # issue #34924
    @test "" == test_read_success(`$exename -e 'const LOAD_PATH=1'`)

    # --print
    @test read(`$exename -E "1+1"`, String) == "2\n"
    @test read(`$exename --print="1+1"`, String) == "2\n"
    @test errors_not_signals(`$exename -E`)
    @test errors_not_signals(`$exename --print`)

    # --load
    let testfile = tempname()
        try
            write(testfile, "testvar = :test\nprintln(\"loaded\")\n")
            @test read(`$exename -i --load=$testfile -e "println(testvar)"`, String) == "loaded\ntest\n"
            @test read(`$exename -i -L $testfile -e "println(testvar)"`, String) == "loaded\ntest\n"
            # multiple, combined
            @test read(```$exename
                -e 'push!(ARGS, "hi")'
                -E "1+1"
                -E "2+2"
                -L $testfile
                -E '3+3'
                -L $testfile
                -E 'pop!(ARGS)'
                -e 'show(ARGS); println()'
                9 10
                ```, String) == """
                2
                4
                loaded
                6
                loaded
                "hi"
                ["9", "10"]
                """
        finally
            rm(testfile)
        end
    end
    # -L, --load requires an argument
    @test errors_not_signals(`$exename -L`)
    @test errors_not_signals(`$exename --load`)

    # --cpu-target (requires LLVM enabled)
    # Strictly test for failed error, not a segfault, since we had a false positive with just `success()` before.
    @test errors_not_signals(`$exename -C invalidtarget`)
    @test errors_not_signals(`$exename --cpu-target=invalidtarget`)
    # Target 2 cannot use another partial target as its base.
    let v = readchomperrors(`$exename --cpu-target='generic;generic,base(0);generic,base(1)' --output-o=$(tempname())`)
        @test !v[1]
        @test contains(v[3], "Invalid base for cpu target 2")
    end
    # Even a `clone_all` target must name an earlier base. Target 5 does not exist.
    let v = readchomperrors(`$exename --cpu-target='generic;generic,clone_all,base(5)' --output-o=$(tempname())`)
        @test !v[1]
        @test contains(v[3], "Invalid base for cpu target 1")
    end

    # -t, --threads
    code = "print(Threads.threadpoolsize())"
    code2 = "print(Threads.maxthreadid())"
    cpu_threads = ccall(:jl_effective_threads, Int32, ())
    @test string(cpu_threads) ==
        read(`$exename --threads auto -e $code`, String) ==
        read(`$exename --threads=auto -e $code`, String) ==
        read(`$exename -tauto -e $code`, String) ==
        read(`$exename -t auto -e $code`, String)
    # `auto` agrees with Sys.EFFECTIVE_CPU_THREADS, which honours JULIA_CPU_THREADS
    let code = "print(Threads.threadpoolsize() == Sys.EFFECTIVE_CPU_THREADS)"
        for nc in ("1", "2")
            cmd = addenv(`$exename -t auto -e $code`, "JULIA_CPU_THREADS" => nc)
            @test read(cmd, String) == "true"
            cmd = addenv(`$exename -e $code`, "JULIA_CPU_THREADS" => nc,
                         "JULIA_NUM_THREADS" => "auto")
            @test read(cmd, String) == "true"
        end
        @test read(addenv(`$exename -t auto -e $code2`, "JULIA_CPU_THREADS" => "1"), String) == "2"
    end
    # the runtime parses JULIA_CPU_THREADS like Base (checked without starting
    # an uncapped `auto` pool)
    let code = "print(ccall(:jl_effective_threads, Int32, ()) == Sys.EFFECTIVE_CPU_THREADS)"
        for nc in ("1", " +1 ", " 0x1 ", "0b10", "010", "0x0x1", "0b0x1", "0b0b1", "0x", "99999", "0", "-1", "+-1", "1x", "invalid", "")
            cmd = addenv(`$exename -t1 -e $code`, "JULIA_CPU_THREADS" => nc)
            @test read(pipeline(cmd; stderr=devnull), String) == "true"
        end
    end
    for nt in (nothing, "1")
        withenv("JULIA_NUM_THREADS" => nt) do
            @test read(`$exename --threads=2 -e $code`, String) ==
                read(`$exename -t 2 -e $code`, String) == "2"
            if nt === nothing
                @test read(`$exename -e $code2`, String) == "2" #default + interactive
            elseif nt == "1"
                @test read(`$exename -e $code2`, String) == "1" #if user asks for 1 give 1
            end
        end
    end
    # We want to test oversubscription, but on manycore machines, this can
    # actually exhaust limited PID spaces
    cpu_threads = max(2*cpu_threads, min(50, 10*cpu_threads))
    if Sys.WORD_SIZE == 32
        cpu_threads = min(cpu_threads, 50)
    end
    @test read(`$exename -t $cpu_threads -e $code`, String) == string(cpu_threads)
    withenv("JULIA_NUM_THREADS" => string(cpu_threads)) do
        @test read(`$exename -e $code`, String) == string(cpu_threads)
    end
    @test errors_not_signals(`$exename -t 0`)
    @test errors_not_signals(`$exename -t -1`)

    # Combining --threads and --procs: --threads does propagate
    withenv("JULIA_NUM_THREADS" => nothing) do
        code = "print(sum(remotecall_fetch(Threads.threadpoolsize, x) for x in procs()))"
        @test read(`$exename -p2 -t2 -e $code`, String) == "6"
    end

    # Combining --threads and invalid -C should yield a decent error
    @test errors_not_signals(`$exename -t 2 -C invalidtarget`)

    # The GC cannot stop other threads without Julia's signal handlers, so
    # `--handle-signals=no` allows only one, and that is its default (#59148)
    let code = "print(Threads.nthreads(:interactive), Threads.nthreads(:default))"
        nosignals = `$exename --handle-signals=no`
        withenv("JULIA_NUM_THREADS" => nothing) do
            @test read(`$nosignals -e $code`, String) == "01"
            # threads that only the GC uses are fine
            @test read(`$nosignals --gcthreads=2,1 -e $code`, String) == "01"
        end
        for nt in ("2", "1,1", "2,0")
            withenv("JULIA_NUM_THREADS" => "1") do
                v = readchomperrors(`$nosignals -t $nt -e $code`)
                @test !v[1]
                @test contains(v[3], "Cannot use `--handle-signals=no` with multiple threads")
            end
            withenv("JULIA_NUM_THREADS" => nt) do
                v = readchomperrors(`$nosignals -e $code`)
                @test !v[1]
                @test contains(v[3], "Cannot use `--handle-signals=no` with multiple threads")
                @test read(`$nosignals -t1 -e $code`, String) == "01"
            end
        end
    end

    # --procs
    @test readchomp(`$exename -q -p 2 -e "println(nworkers())"`) == "2"
    mktemp() do file, io
        print(io, "loaded = myid()")
        close(io)
        code = "print(nprocs(), remotecall_fetch(getglobal, 2, Main, :loaded))"
        @test readchomp(`$exename -q --compiled-modules=no --depwarn=error -p 1 -L $file -e $code`) == "22"
    end
    @test errors_not_signals(`$exename -p 0`)
    let p = run(`$exename --procs=1.0`, wait=false)
        wait(p)
        @test p.exitcode == 1 && p.termsignal == 0
    end

    # FIXME: Issue #57103 --gcthreads does not have the same semantics
    # for Stock GC and MMTk, so the tests below are specific to the Stock GC
    @static if Base.USING_STOCK_GC
        # --gcthreads
        code = "print(Threads.ngcthreads())"
        cpu_threads = ccall(:jl_effective_threads, Int32, ())
        @test string(cpu_threads) ==
            read(`$exename --threads auto -e $code`, String) ==
            read(`$exename --threads=auto -e $code`, String) ==
            read(`$exename -tauto -e $code`, String) ==
            read(`$exename -t auto -e $code`, String)
        withenv("JULIA_NUM_GC_THREADS" => nothing) do
            @test read(addenv(`$exename -t auto -e $code`, "JULIA_CPU_THREADS" => "1"), String) == "1"
        end
        for nt in (nothing, "1")
            withenv("JULIA_NUM_GC_THREADS" => nt) do
                @test test_read_success(`$exename --gcthreads=2 -e $code`) == "2"
            end
            withenv("JULIA_NUM_GC_THREADS" => nt) do
                @test test_read_success(`$exename --gcthreads=2,1 -e $code`) == "3"
            end
        end

        withenv("JULIA_NUM_GC_THREADS" => 2) do
            @test test_read_success(`$exename -e $code`) == "2"
        end

        withenv("JULIA_NUM_GC_THREADS" => "2,1") do
            @test test_read_success(`$exename -e $code`) == "3"
        end

        # invalid JULIA_NUM_GC_THREADS values must be rejected at startup
        # like `--gcthreads`, not crash the GC later (e.g. `=0` used to
        # underflow the mark-thread count and segfault at the first collection)
        for ngc in ("0", "-1", "abc", "32767", "2,2", "2,-1", "2,1x")
            withenv("JULIA_NUM_GC_THREADS" => ngc) do
                @test errors_not_signals(`$exename -e $code`)
            end
        end
    end

    # --machine-file
    # this does not check that machine file works,
    # only that the filename gets correctly passed to the option struct
    let fname = tempname()
        touch(fname)
        fname = realpath(fname)
        try
            @test readchomp(`$exename --machine-file $fname -e
                "println(unsafe_string(Base.JLOptions().machine_file))"`) == fname
        finally
            rm(fname)
        end
    end

    # -i, isinteractive
    @test readchomp(`$exename -E "isinteractive()"`) == "false"
    @test readchomp(`$exename -E "isinteractive()" -i`) == "true"

    # --color
    function color_cmd(; flag, no_color=nothing, force_color=nothing)
        cmd = `$exename --color=$flag -E "Base.have_color"`
        return addenv(cmd, "NO_COLOR" => no_color, "FORCE_COLOR" => force_color)
    end

    @test readchomp(color_cmd(flag="auto")) == "nothing"
    @test readchomp(color_cmd(flag="no")) == "false"
    @test readchomp(color_cmd(flag="yes")) == "true"
    @test errors_not_signals(color_cmd(flag="false"))
    @test errors_not_signals(color_cmd(flag="true"))

    @test readchomp(color_cmd(flag="auto", no_color="")) == "nothing"
    @test readchomp(color_cmd(flag="auto", no_color="1")) == "false"
    @test readchomp(color_cmd(flag="no", no_color="1")) == "false"
    @test readchomp(color_cmd(flag="yes", no_color="1")) == "true"

    @test readchomp(color_cmd(flag="auto", force_color="")) == "nothing"
    @test readchomp(color_cmd(flag="auto", force_color="1")) == "true"
    @test readchomp(color_cmd(flag="no", force_color="1")) == "false"
    @test readchomp(color_cmd(flag="yes", force_color="1")) == "true"

    @test readchomp(color_cmd(flag="auto", no_color="1", force_color="1")) == "true"
    @test readchomp(color_cmd(flag="no", no_color="1", force_color="1")) == "false"
    @test readchomp(color_cmd(flag="yes", no_color="1", force_color="1")) == "true"

    # --history-file
    @test readchomp(`$exename -E "Bool(Base.JLOptions().historyfile)"
        --history-file=yes`) == "true"
    @test readchomp(`$exename -E "Bool(Base.JLOptions().historyfile)"
        --history-file=no`) == "false"
    @test errors_not_signals(`$exename --history-file=false`)

    # --code-coverage
    mktempdir() do dir
        # Do not inherit global coverage settings. The reference file records
        # exact counts, so use count mode for the existing tests.
        cov_exename_hit = `$(Base.julia_cmd()[1]) --startup-file=no --color=no`
        cov_exename = `$cov_exename_hit --code-coverage-mode=count`
        helperdir = joinpath(@__DIR__, "testhelpers")
        inputfile = joinpath(helperdir, "coverage_file.jl")
        expected = replace(read(joinpath(helperdir, "coverage_file.info"), String),
            "<FILENAME>" => realpath(inputfile))
        # In hit mode every executed line reports a count of exactly one.
        expected_hit = replace(expected, r"^(DA:\d+,)[1-9]\d*$"m => s"\g<1>1")
        covfile = replace(joinpath(dir, "coverage.info"), "%" => "%%")
        @test !isfile(covfile)
        # `cov_exename` starts from the bare executable, so the child never
        # inherits this process's coverage settings.
        defaultcov = readchomp(`$cov_exename -E "Base.JLOptions().code_coverage != 0" -L $inputfile`)
        @test !isfile(covfile)
        @test defaultcov == "false"
        @test readchomp(`$cov_exename -E "Base.JLOptions().code_coverage" -L $inputfile
            --code-coverage=$covfile --code-coverage=none`) == "0"
        @test !isfile(covfile)
        @test readchomp(`$cov_exename -E "Base.JLOptions().code_coverage" -L $inputfile
            --code-coverage=$covfile --code-coverage`) == "1"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)
        # Hit mode reports one for every executed line.
        @test readchomp(`$cov_exename_hit -E "Int(Base.JLOptions().code_coverage_mode)" -L $inputfile
            --code-coverage=$covfile --code-coverage`) == "0"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected_hit, got) context=(expected_hit, got)

        # The interpreter may instrument fewer lines because --compile=min does
        # not compile every method, but every recorded hit must be one.
        @test success(`$cov_exename_hit --compile=min -L $inputfile
            --code-coverage=$covfile --code-coverage`)
        record = only(filter(contains("SF:" * realpath(inputfile)),
                             split(read(covfile, String), "end_of_record")))
        rm(covfile)
        counts = [parse(Int, m[1]) for m in eachmatch(r"^DA:\d+,(\d+)$"m, record)]
        @test !isempty(counts)
        @test all(==(1), counts)

        @test readchomp(`$cov_exename -E "Base.JLOptions().code_coverage" -L $inputfile
            --code-coverage=$covfile --code-coverage=user`) == "1"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)
        @test readchomp(`$cov_exename -E "Base.JLOptions().code_coverage" -L $inputfile
            --code-coverage=$covfile --code-coverage=all`) == "2"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in specific file
        tfile = realpath(inputfile)
        @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, unsafe_string(Base.JLOptions().tracked_path))" -L $inputfile
            --code-coverage=$covfile --code-coverage=@$tfile`) == "(3, $(repr(tfile)))"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in directory
        tdir = dirname(realpath(inputfile))
        @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, unsafe_string(Base.JLOptions().tracked_path))" -L $inputfile
            --code-coverage=$covfile --code-coverage=@$tdir`) == "(3, $(repr(tdir)))"
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in current directory
        tdir = dirname(realpath(inputfile))
        cd(tdir) do
            # there may be a trailing separator here so use rstrip
            @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, rstrip(unsafe_string(Base.JLOptions().tracked_path), Base.Filesystem.path_separator[1]))" -L $inputfile
                --code-coverage=$covfile --code-coverage=@`) == "(3, $(repr(tdir)))"
        end
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in relative directory
        tdir = dirname(realpath(inputfile))
        cd(dirname(tdir)) do
            @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, unsafe_string(Base.JLOptions().tracked_path))" -L $inputfile
                --code-coverage=$covfile --code-coverage=@testhelpers`) == "(3, $(repr(tdir)))"
        end
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in relative directory with dot-dot notation
        tdir = dirname(realpath(inputfile))
        cd(tdir) do
            @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, unsafe_string(Base.JLOptions().tracked_path))" -L $inputfile
                --code-coverage=$covfile --code-coverage=@../testhelpers`) == "(3, $(repr(tdir)))"
        end
        @test isfile(covfile)
        got = read(covfile, String)
        rm(covfile)
        @test occursin(expected, got) context=(expected, got)

        # Ask for coverage in a different directory
        tdir = mktempdir() # a dir that contains no code
        @test readchomp(`$cov_exename -E "(Base.JLOptions().code_coverage, unsafe_string(Base.JLOptions().tracked_path))" -L $inputfile
            --code-coverage=$covfile --code-coverage=@$tdir`) == "(3, $(repr(realpath(tdir))))"
        @test isfile(covfile)
        got = read(covfile, String)
        @test isempty(got)
        rm(covfile)

        # option strings must survive `Sys.set_process_title`, which reuses the
        # original argv storage for the title on Linux
        @test readchomp(`$cov_exename -E "(Sys.set_process_title(\"julia0x1\"); unsafe_string(Base.JLOptions().output_code_coverage))"
            --code-coverage=$covfile --code-coverage=none`) == repr(covfile)
        @test !isfile(covfile)

        # a tracked path only matches at a path component boundary
        mktempdir() do parent
            foo = realpath(mkdir(joinpath(parent, "Foo")))
            foobar = realpath(mkdir(joinpath(parent, "Foobar")))
            srcfile = joinpath(foobar, "boundary.jl")
            write(srcfile, "f(x) = x + 1\nf(1)\n")
            outfile = joinpath(dir, "boundary.info")
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@$foo $srcfile`)
            @test !contains(read(outfile, String), realpath(srcfile))
            rm(outfile)
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@$foobar $srcfile`)
            @test contains(read(outfile, String), realpath(srcfile))
            rm(outfile)
            # a path list tracks files under any entry, and entries are resolved separately
            sep = Sys.iswindows() ? ';' : ':'
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@$foo$sep$foobar $srcfile`)
            @test contains(read(outfile, String), realpath(srcfile))
            rm(outfile)
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@$foo$sep$(joinpath(parent, "Foob")) $srcfile`)
            @test !contains(read(outfile, String), realpath(srcfile))
            rm(outfile)
            cd(foo) do
                @test readchomp(`$cov_exename -e 'print(unsafe_string(Base.JLOptions().tracked_path))' --code-coverage=@.$sep../Foobar`) == "$foo$sep$foobar"
                @test readchomp(`$cov_exename -e 'print(unsafe_string(Base.JLOptions().malloc_tracked_path))' --track-allocation=@.$sep../Foobar`) == "$foo$sep$foobar"
            end
            @test contains(readchomp(`$cov_exename --code-coverage=@$foo$sep$foobar -e 'print(Base.julia_cmd())'`),
                           "--code-coverage=@$foo$sep$foobar")
            # code outside the tracked path keeps its effects, and tracked code inlined into it its counters
            libfile = joinpath(foo, "lib.jl")
            write(libfile, """
                pure(x) = x + 1
                @inline apply(f) = f()
                """)
            write(srcfile, """
                include($(repr(libfile)))
                Base.infer_effects(pure, (Int,)) == Base.infer_effects(+, (Int, Int)) || exit(1)
                g() = apply() do
                    x = 1
                    nothing
                end
                g()
                """)
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@$foobar $srcfile`)
            got = read(outfile, String)
            @test !contains(got, realpath(libfile))
            @test contains(got, "DA:4,1\nDA:5,1\n")
            rm(outfile)
            # any entry inside the system image's sources rules out plain caches
            basefile = abspath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "base", "Base.jl")
            @test !Base.tracked_path_overlaps_sysimage("$foo$sep$foobar")
            @test Base.tracked_path_overlaps_sysimage("$foo$sep$basefile")
        end

        # coverage and allocation tracking each keep their own path, in either order
        mktempdir() do parent
            parent = realpath(parent)
            covdir = mkdir(joinpath(parent, "cov"))
            memdir = mkdir(joinpath(parent, "mem"))
            write(joinpath(covdir, "f.jl"), "f(x) = (x, x)\nf(1)\n")
            write(joinpath(memdir, "g.jl"), "g(x) = (x, x)\ng(1)\n")
            srcfile = joinpath(parent, "main.jl")
            write(srcfile, """
                include("cov/f.jl")
                include("mem/g.jl")
                h(x) = (x, x)
                println([Base.Compiler.is_effect_free(Base.infer_effects(fgh, (Int,))) for fgh in (f, g, h)])
                foreach(println, Base.julia_cmd())
                """)
            flags = ["--code-coverage=@$covdir", "--track-allocation=@$memdir"]
            for flags in (flags, reverse(flags))
                effect_free, cmd... = readlines(`$cov_exename $flags $srcfile`)
                @test effect_free == "Bool[0, 0, 1]" # instrumented under either path
                @test flags ⊆ cmd
                for (path, ext) in (joinpath(covdir, "f.jl") => ".cov", joinpath(memdir, "g.jl") => ".mem")
                    reports = filter(!=(path), readdir(dirname(path), join=true))
                    @test last.(splitext.(reports)) == [ext]
                    foreach(rm, reports)
                end
            end
        end

        # excluded files record nothing and are optimized as without coverage
        mktempdir() do parent
            excluded = realpath(mkdir(joinpath(parent, "excluded")))
            other = realpath(mkdir(joinpath(parent, "other")))
            libfile = joinpath(other, "lib.jl")
            write(libfile, "g(x) = x + 1\n")
            srcfile = joinpath(excluded, "main.jl")
            write(srcfile, """
                include($(repr(libfile)))
                h(x) = (x, x)
                g(h(1)[1])
                print(Base.Compiler.is_effect_free(Base.infer_effects(h, (Int,))))
                """)
            outfile = joinpath(parent, "exclude.info")
            @test readchomp(`$cov_exename_hit --code-coverage=$outfile $srcfile`) == "false"
            @test contains(read(outfile, String), "SF:$srcfile")
            rm(outfile)
            # a list ending in `.info` must not be taken for a tracefile
            exclude = join([excluded, joinpath(parent, "missing.info")], Sys.iswindows() ? ';' : ':')
            @test readchomp(`$cov_exename_hit --code-coverage=$outfile --code-coverage=-$exclude $srcfile`) == "true"
            report = read(outfile, String)
            @test !contains(report, "SF:$srcfile")
            @test contains(report, "SF:$libfile")
            rm(outfile)
            # allocation tracking still sees the file as instrumented
            @test readchomp(`$cov_exename_hit --code-coverage=$outfile --code-coverage=-$exclude --track-allocation=@$excluded $srcfile`) == "false"
            pidfile = joinpath(parent, "exclude-%p.info")
            @test contains(readchomp(`$cov_exename_hit --code-coverage=$pidfile --code-coverage=-$excluded -e 'print(Base.julia_cmd())'`),
                           "--code-coverage=-$excluded")
            @test readchomp(`$cov_exename_hit --code-coverage=-$excluded -e 'print(Base.JLOptions().code_coverage)'`) == "2"
            @test !success(pipeline(`$cov_exename_hit --code-coverage=- -e 0`, stderr=devnull))
        end

        # Source and report filenames must support Unicode on Windows as well.
        let unicode_dir = realpath(mkdir(joinpath(dir, "coverage λ space")))
            srcfile = joinpath(unicode_dir, "source λ.jl")
            cp(inputfile, srcfile)
            outfile = joinpath(unicode_dir, "coverage λ.info")
            run(`$cov_exename --code-coverage=$outfile --code-coverage=user $srcfile`)
            @test occursin("SF:$(realpath(srcfile))", read(outfile, String))
            run(`$cov_exename --code-coverage=user $srcfile`)
            covfiles = filter(endswith(".cov"), readdir(unicode_dir; join=true))
            @test length(covfiles) == 1
            @test occursin("code_coverage_test", read(only(covfiles), String))
            run(`$cov_exename --track-allocation=user $srcfile`)
            memfiles = filter(endswith(".mem"), readdir(unicode_dir; join=true))
            @test length(memfiles) == 1
            @test occursin("code_coverage_test", read(only(memfiles), String))
        end

        # constructs that have regressed before; see testhelpers/coverage_constructs.jl
        let constructs = realpath(joinpath(helperdir, "coverage_constructs.jl"))
            outfile = joinpath(dir, "constructs.info")
            function constructs_hits(exename)
                @test success(`$exename --code-coverage=$outfile --code-coverage=@$constructs $constructs`)
                hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                            for m in eachmatch(r"^DA:(\d+),(\d+)$"m, read(outfile, String)))
                rm(outfile)
                return hits
            end
            hits = constructs_hits(cov_exename)
            # (the `local y` and `let z` lines themselves don't run any code)
            covered = [
                9, 10,          # `local` without an assignment (#39307)
                15, 16,         # `let` without an assignment (#39307)
                22, 23,         # lines a macro adds (#41043)
                28,
                33, 35,         # implicit returns (#53557)
                40, 41,         # a :foldable body that is also concrete-evaluated (#61175)
                47,
                54,             # the branch @static keeps (#43237)
                66,             # `finally` after an error
                72,             # the statement after an error that is not thrown
                77,             # a line that `@goto` enters in the middle
                82,             # a line that `&&` in the line before enters in the middle
                89,             # the statement after a loop that ends with `break`
                93,             # a loop that starts with the first statement
            ]
            for ln in covered
                @test get(hits, ln, 0) > 0 context=ln
            end
            # compiled-out branch
            @test !haskey(hits, 56)
            hits = constructs_hits(cov_exename_hit)
            for ln in covered
                @test get(hits, ln, 0) == 1 context=ln
            end
        end

        # Macro expansions retain coverage in untracked callers, including after inlining.
        let macrofile = realpath(joinpath(helperdir, "coverage_macros.jl")),
            usefile = realpath(joinpath(helperdir, "coverage_macrouse.jl"))
            counts = Dict()
            for extra in (``, `--inline=no`, `--compile=min`),
                mode in (`--code-coverage=user`, `--code-coverage=all`, `--code-coverage=@$macrofile`)
                outfile = joinpath(dir, "macro.info")
                @test success(`$cov_exename $extra --code-coverage=$outfile $mode $usefile`)
                record = only(filter(contains("SF:" * macrofile),
                                     split(read(outfile, String), "end_of_record")))
                rm(outfile)
                hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                            for m in eachmatch(r"^DA:(\d+),(\d+)$"m, record))
                for ln in (11, 12)
                    @test get(hits, ln, 0) > 0 context=(extra, mode, ln)
                end
                # Exclude line 9, which is also counted as a top-level statement.
                counts[(string(extra), string(mode))] = [get(hits, ln, 0) for ln in 10:12]
            end
            @test allequal(values(counts)) context=counts
        end

        # A closure inlined into a Base function is user code, including the lines that
        # a macro has from its caller or from its own definition.
        mktempdir() do tdir
            tdir = realpath(tdir)
            macrofile = joinpath(tdir, "macros.jl")
            srcfile = joinpath(tdir, "user.jl")
            write(macrofile, """
                macro in_base(ex)
                    quote
                        Base.call_inlined() do
                            x = \$(esc(ex))
                            x + 1
                        end
                    end
                end
                """)
            write(srcfile, """
                include("macros.jl")
                @eval Base @noinline call_inlined(f) = @inline f()
                function f(c)
                    @in_base begin
                        z = c + 1
                        if c > 1
                            z += 1
                        end
                        z
                    end
                end
                exit((f(1), f(2)) == (3, 5) ? 0 : 1)
                """)
            for mode in (`--code-coverage=user`, `--code-coverage=@$tdir`)
                outfile = joinpath(dir, "closure.info")
                @test success(`$cov_exename --code-coverage=$outfile $mode $srcfile`)
                records = split(read(outfile, String), "end_of_record")
                rm(outfile)
                for (file, lines) in ((macrofile, (4, 5)), (srcfile, (5, 6, 7, 9)))
                    record = only(filter(contains("SF:" * file), records))
                    for ln in lines
                        @test contains(record, Regex("^DA:$ln,[1-9]", "m")) context=(mode, ln, record)
                    end
                end
            end
        end

        # interpreted code is tracked too, including under --compile=min (#37059)
        let topfile = realpath(joinpath(helperdir, "coverage_toplevel.jl"))
            for extra in (``, `--compile=min`)
                outfile = joinpath(dir, "toplevel.info")
                @test success(`$cov_exename $extra --code-coverage=$outfile --code-coverage=@$topfile $topfile`)
                hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                            for m in eachmatch(r"^DA:(\d+),(\d+)$"m, read(outfile, String)))
                rm(outfile)
                for ln in (5, 6, 7, 12) # every top-level statement that runs
                    @test get(hits, ln, 0) > 0 context=(extra, ln)
                end
                # The top-level `if` thunk has no line information for its body.
                @test !haskey(hits, 8)
            end
        end

        # --code-coverage=user excludes inlined Base code (#26573)
        mktempdir() do tdir
            srcfile = joinpath(tdir, "user.jl")
            # `sort` inlines generated `Base.merge` code with no recorded module.
            write(srcfile, "f(v) = sort(v)\nf([3, 1, 2])\n")
            outfile = joinpath(dir, "user.info")
            for exe in (cov_exename, cov_exename_hit)
                run(`$exe --code-coverage=$outfile --code-coverage=user $srcfile`)
                source_files = [l[4:end] for l in eachline(outfile) if startswith(l, "SF:")]
                rm(outfile)
                @test !isempty(source_files)
                # a sysimage records its own Base sources with relative paths
                @test all(isabspath, source_files) context=(exe, source_files)
            end
        end

        # An inlinee whose body folds away entirely is only reached through its
        # caller; its definition line must still be reported in both modes.
        mktempdir() do tdir
            srcfile = joinpath(realpath(tdir), "ident.jl")
            write(srcfile, """
                ident(x) = x
                caller(x) = ident(x) + 1
                caller(1)
                """)
            for exe in (cov_exename, cov_exename_hit)
                outfile = joinpath(dir, "ident.info")
                run(`$exe --code-coverage=$outfile --code-coverage=@$srcfile $srcfile`)
                record = only(filter(contains("SF:" * srcfile),
                                     split(read(outfile, String), "end_of_record")))
                rm(outfile)
                hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                            for m in eachmatch(r"^DA:(\d+),(\d+)$"m, record))
                @test get(hits, 1, 0) > 0 context=record
                @test get(hits, 2, 0) > 0 context=record
            end
        end

        # Lines that never run have a count of 0, also if they are in a macro call,
        # such as that of a docstring, and the optimizer removes them. The top-level code
        # in the same macro call does run, so it must not have a count of 0.
        mktempdir() do tdir
            srcfile = joinpath(realpath(tdir), "unreached.jl")
            for infer in (true, false)
                write(srcfile, """
                    Base.Experimental.@compiler_options infer=$infer
                    macro print_string(ex)
                        quote
                            value = \$(esc(ex))
                            if value isa String
                                println(value)
                            end
                            value
                        end
                    end
                    @static if true
                        const ran = [false]
                        ran[1] = true
                        "A docstring."
                        function f(x)
                            @print_string begin
                                if x isa String
                                    println(x)
                                end
                                x + 1
                            end
                        end
                    end
                    f(1)
                    """)
                outfile = joinpath(dir, "unreached.info")
                run(`$cov_exename --code-coverage=$outfile --code-coverage=@$srcfile $srcfile`)
                hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                            for m in eachmatch(r"^DA:(\d+),(\d+)$"m, read(outfile, String)))
                rm(outfile)
                for ln in (5, 8, 17, 20)
                    @test get(hits, ln, 0) > 0 context=(infer, ln)
                end
                for ln in (6, 18)
                    @test get(hits, ln, nothing) === 0 context=(infer, ln)
                end
                for ln in (12, 13)
                    @test get(hits, ln, nothing) !== 0 context=(infer, ln)
                end
            end
        end

        # Path reports follow source locations through cross-file calls in both
        # native and interpreted execution, without writing other files' reports.
        mktempdir() do tdir
            tdir = realpath(tdir)
            tracked = joinpath(tdir, "tracked.jl")
            caller = joinpath(tdir, "caller.jl")
            write(tracked, "@inline tracked_value() = 42\n")
            write(caller, "include($(repr(tracked)))\ncaller() = tracked_value() + 1\ncaller()\n")
            for mode in ("hit", "count"), compile in ("yes", "min")
                outfile = joinpath(tdir, "filtered.info")
                run(`$cov_exename_hit --compile=$compile --code-coverage-mode=$mode --code-coverage=$outfile --code-coverage=@$tracked $caller`)
                info = read(outfile, String)
                @test occursin("SF:" * tracked * "\n", info)
                @test !occursin("SF:" * caller * "\n", info)
                @test occursin(r"^DA:1,[1-9][0-9]*$"m, info)
                rm(outfile)
                run(`$cov_exename_hit --compile=$compile --code-coverage-mode=$mode --code-coverage=@$tracked $caller`)
                reports = filter(endswith(".cov"), readdir(tdir))
                @test length(reports) == 1
                @test startswith(only(reports), "tracked.jl.")
                rm(joinpath(tdir, only(reports)))
            end
        end

        # Path coverage reuses Base's native code and can report compatible
        # sysimage counters through Base's relative source filenames.
        mktempdir() do tdir
            basepath = realpath(joinpath(Sys.BINDIR, "..", "share", "julia", "base"))
            probe = """
                mi = Base.method_instance(sin, (Float64,))
                ci = mi.cache
                @assert Base.object_build_id(ci) !== nothing
                compatible = ccall(:jl_codeinst_coverage_compatible, Cint, (Any,), ci)
                Base.invokelatest(sin, 1.0)
                @assert mi.cache === ci
                print(compatible)
                """
            for mode in ("hit", "count")
                outfile = joinpath(tdir, "base.info")
                compatible = readchomp(`$cov_exename_hit --code-coverage-mode=$mode --code-coverage=$outfile --code-coverage=@$basepath -e $probe`)
                info = read(outfile, String)
                if compatible == "1"
                    @test occursin(r"^DA:[0-9]+,[1-9][0-9]*$"m, info)
                    @test occursin(r"^SF:special[/\\]trig.jl$"m, info)
                else
                    @test compatible == "0"
                    @test isempty(info)
                end
                rm(outfile)
            end
        end

        # Coverage must preserve code compiled before command-line expressions
        # run, even when the system image cannot serve the requested mode.
        mktempdir() do depot
            mkpath(joinpath(depot, "config"))
            write(joinpath(depot, "config", "startup.jl"), """
                coverage_startup_probe(x::Int) = x + 1
                precompile(coverage_startup_probe, (Int,))
                const coverage_startup_ci = Base.method_instance(coverage_startup_probe, (Int,)).cache
                """)
            for mode in ("hit", "count")
                outfile = joinpath(dir, "startup.info")
                cmd = `$cov_exename_hit --startup-file=yes --code-coverage=$outfile --code-coverage=all --code-coverage-mode=$mode
                       -e 'print(coverage_startup_ci.max_world == typemax(UInt))'`
                @test readchomp(addenv(cmd, "JULIA_DEPOT_PATH" => depot)) == "true"
                rm(outfile; force=true)
            end
        end

        # The unknown-module heuristic requires relative sysimage source paths.
        # Base code inlined into user code is compiled in-process, so this
        # holds whether or not the sysimage itself carries counters.
        mktempdir() do tdir
            srcfile = joinpath(realpath(tdir), "paths.jl")
            write(srcfile, "f(v) = sort(v)\nf([3, 1, 2])\n")
            outfile = joinpath(dir, "paths.info")
            run(`$cov_exename --code-coverage=$outfile --code-coverage=all $srcfile`)
            source_files = [l[4:end] for l in eachline(outfile) if startswith(l, "SF:")]
            rm(outfile)
            @test any(!isabspath, source_files) context=source_files
            @test srcfile in source_files
        end

        # the .cov writer must reproduce source lines of any length
        mktempdir() do tdir
            srcfile = joinpath(realpath(tdir), "longline.jl")
            long = "x" ^ 4000
            write(srcfile, "f(x) = x + 1 # $long\nf(1)\n")
            pid = readchomp(`$cov_exename -E "getpid()" -L $srcfile --code-coverage=@$tdir`)
            covfile = "$srcfile.$pid.cov"
            got = readlines(covfile)
            rm(covfile)
            @test length(got) == 2
            @test endswith(got[1], " f(x) = x + 1 # $long")
            @test endswith(got[2], " f(1)")
        end

        # Root scopes also select relative Base locations through their source paths.
        mktempdir() do tdir
            srcfile = joinpath(realpath(tdir), "root.jl")
            write(srcfile, "f(v) = sort(v)\nf([3, 1, 2])\n")
            outfile = joinpath(dir, "root.info")
            run(`$cov_exename --code-coverage=$outfile --code-coverage=@/ $srcfile`)
            source_files = [l[4:end] for l in eachline(outfile) if startswith(l, "SF:")]
            rm(outfile)
            @test srcfile in source_files
        end

        # is_file_tracked must not read an unset tracked path
        @test readchomp(`$cov_exename -E "Base.is_file_tracked(:foo)"`) == "false"

        function coverage_info_for(src::String)
            mktemp(dir) do srcfile, io
                write(io, src); close(io)
                outfile = tempname(dir, cleanup=false)*".info"
                run(`$cov_exename --code-coverage=$outfile $srcfile`)
                result = read(outfile, String)
                rm(outfile, force=true)
                result
            end
        end
        @test contains(coverage_info_for("""
            function cov_bug(x, p)
                if p > 2
                    print("")  # runs
                end
                if Base.compilerbarrier(:const, false)
                    println("Does not run")
                end
            end
            function do_test()
                cov_bug(5, 3)
            end
            do_test()
            """), """
            DA:1,2
            DA:2,1
            DA:3,1
            DA:5,1
            DA:6,0
            DA:9,2
            DA:10,1
            DA:12,1
            LH:7
            LF:8
            """)
        @test contains(coverage_info_for("""
            function cov_bug()
                if Base.compilerbarrier(:const, true)
                    if Base.compilerbarrier(:const, true)
                        if Base.compilerbarrier(:const, false)
                            println("Does not run")
                        end
                    else
                        print("Does not run either")
                    end
                else
                    print("")
                end
                return nothing
            end
            cov_bug()
            """), """
            DA:1,2
            DA:2,2
            DA:3,2
            DA:4,1
            DA:5,0
            DA:8,0
            DA:11,0
            DA:13,1
            DA:15,1
            LH:6
            LF:9
            """)

        # counters must survive being driven from many threads at once (#59355, #62424)
        let threadfile = realpath(joinpath(helperdir, "coverage_threads.jl"))
            outfile = joinpath(dir, "threads.info")
            @test success(`$cov_exename -t4 --code-coverage=$outfile $threadfile`)
            record = only(filter(contains(threadfile),
                                 split(read(outfile, String), "end_of_record")))
            rm(outfile)
            hits = Dict(parse(Int, m[1]) => parse(Int, m[2])
                        for m in eachmatch(r"^DA:(\d+),(\d+)$"m, record))
            for ln in (5:8..., 10) # (not the loop's `end`, which doesn't run any code)
                @test get(hits, ln, 0) > 0
            end
        end

        # The interpreter holds the lock of the coverage data for a moment for each new line.
        # That must not block the exit if a signal arrives or the task is abandoned just then.
        # With this long file name, the interpreter holds the lock almost all the time.
        let outfile = joinpath(dir, "spin.info")
            spin_exename = `$cov_exename --compile=min --code-coverage=$outfile --code-coverage=user`
            define_spin = """
                include_string(Main, "spin() = while true\\n x = 1\\n end", "/" * "x"^(1 << 20))
                """
            function ends(p)
                ended = timedwait(() -> process_exited(p), 60) === :ok
                ended || kill(p, Base.SIGKILL)
                wait(p)
                return ended
            end
            for _ in (Sys.iswindows() ? () : 1:3)
                code = define_spin * "println(); flush(stdout); spin()"
                p = open(pipeline(`$spin_exename -e $code`, stderr=devnull))
                readline(p)
                sleep(0.1)
                kill(p)
                @test ends(p)
                @test p.termsignal == Base.SIGTERM
                @test filesize(outfile) > 1 << 20 # it contains the file name
                rm(outfile; force=true)
            end
            code = define_spin * """
                t = Threads.@spawn spin()
                while !Base.unsafe_abandon!(t, Task(() -> nothing))
                    sleep(0.01)
                end
                """
            p = run(`$spin_exename -t1,1 -e $code`; wait=false)
            @test ends(p)
            @test success(p)
            @test filesize(outfile) > 1 << 20
        end
    end

    # Coverage-instrumented package images: a process collecting coverage
    # precompiles a variant of each package image with counters compiled in
    # and keeps using that code instead of recompiling it; the variant is keyed
    # on the counter mode, so a plain process keeps its plain image.
    if Base.JLOptions().use_pkgimages != 0
        # A path-produced count image must cover files outside the producer's
        # scope and serve broader scopes and hit mode without rewriting caches.
        mktempdir() do dir
            dir = realpath(dir)
            pkgdir = joinpath(dir, "CovScope", "src")
            mkpath(pkgdir)
            write(joinpath(dirname(pkgdir), "Project.toml"), """
                name = "CovScope"
                uuid = "57b8cd2a-742c-4b64-90e9-1ec5a037ea54"
                version = "0.1.0"
                """)
            entryfile = joinpath(pkgdir, "CovScope.jl")
            bodyfile = joinpath(pkgdir, "body.jl")
            write(entryfile, """
                module CovScope
                include("body.jl")
                precompile(f, (Int,))
                precompile(g, (Int,))
                end
                """)
            write(bodyfile, "f(x) = x + 1\ng(x) = x - 1\n")
            depot = joinpath(dir, "depot")
            exe = addenv(`$(Base.julia_cmd()[1]) --startup-file=no --pkgimages=yes`,
                         "JULIA_DEPOT_PATH" => depot, "JULIA_LOAD_PATH" => dir)
            outfile = joinpath(dir, "scope.info")
            probe = """
                using CovScope
                ci = Base.method_instance(CovScope.f, (Int,)).cache
                @assert ccall(:jl_codeinst_coverage_compatible, Cint, (Any,), ci) == 1
                CovScope.f(1)
                CovScope.f(2)
                """
            run(`$exe --code-coverage=$outfile --code-coverage=@$(joinpath(dir, "unrelated")) --code-coverage-mode=count -e $probe`)
            @test !occursin("SF:" * bodyfile, read(outfile, String))
            rm(outfile)
            cachedir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "CovScope")
            # on macOS, there is also a directory with debug info
            caches() = Dict(f => read(joinpath(cachedir, f)) for f in readdir(cachedir) if isfile(joinpath(cachedir, f)))
            original = caches()
            @test any(endswith(".ji"), keys(original))
            @test any(endswith("." * Libdl.dlext), keys(original))
            for (scope, mode, count) in (("@" * pkgdir, "hit", 1),
                                         ("@" * dir, "count", 2),
                                         ("user", "count", 2), ("all", "hit", 1))
                run(`$exe --compiled-modules=strict --code-coverage=$outfile --code-coverage=$scope --code-coverage-mode=$mode -e $probe`)
                record = only(filter(contains("SF:" * bodyfile),
                                     split(read(outfile, String), "end_of_record")))
                @test occursin("DA:1,$count\n", record)
                @test occursin("DA:2,0\n", record)
                @test caches() == original
                rm(outfile)
            end
        end
        mktempdir() do dir
            dir = realpath(mkdir(joinpath(dir, "coverage ü space")))
            depot = joinpath(dir, "depot")
            pkgdir = joinpath(dir, "CovPkg")
            depdir = joinpath(dir, "CovDep")
            mkpath(joinpath(pkgdir, "src"))
            mkpath(joinpath(depdir, "src"))
            write(joinpath(pkgdir, "Project.toml"), """
                name = "CovPkg"
                uuid = "3b1e5c4e-2f1c-4d1b-9a7a-2b7f0c6c9d10"
                version = "0.1.0"
                [deps]
                CovDep = "7c0d3f52-8a6e-4b3d-b1c2-5e9f8a7d6c21"
                """)
            write(joinpath(pkgdir, "src", "CovPkg.jl"), """
                module CovPkg
                using CovDep
                f(x) = x + 1
                g(x) = x - 1
                precompile(f, (Int,))
                precompile(g, (Int,))
                end
                """)
            write(joinpath(depdir, "Project.toml"), """
                name = "CovDep"
                uuid = "7c0d3f52-8a6e-4b3d-b1c2-5e9f8a7d6c21"
                version = "0.1.0"
                """)
            write(joinpath(depdir, "src", "CovDep.jl"), """
                module CovDep
                h(x) = 2x
                precompile(h, (Int,))
                end
                """)
            pkg_exename = addenv(`$(Base.julia_cmd()[1]) --startup-file=no --color=no --pkgimages=yes`,
                                 "JULIA_DEPOT_PATH" => depot,
                                 "JULIA_LOAD_PATH" => join([dir, "@stdlib"], Sys.iswindows() ? ';' : ':'))
            # the cache configuration, whether the package's image code is
            # compatible with the coverage request, whether its cached effects are
            # untainted, and a call into it
            probe = """
                using CovPkg
                ci = Base.method_instance(CovPkg.f, (Int,)).cache
                compatible = ccall(:jl_codeinst_coverage_compatible, Cint, (Any,), ci)
                depci = Base.method_instance(CovPkg.CovDep.h, (Int,)).cache
                @assert ccall(:jl_codeinst_coverage_compatible, Cint, (Any,), depci) == compatible
                effect_free = Base.Compiler.is_effect_free(Base.Compiler.decode_effects(ci.ipo_purity_bits))
                println(Base.CacheFlags().coverage, " ", compatible, " ", Int(effect_free), " ", CovPkg.f(1))
                """
            covfile = replace(joinpath(dir, "pkg-%p.info"), "%" => "%%")
            infos() = filter(endswith(".info"), readdir(dir))
            cachedir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "CovPkg")
            depcachedir = joinpath(depot, "compiled", "v$(VERSION.major).$(VERSION.minor)", "CovDep")
            njis() = count(endswith(".ji"), readdir(cachedir))
            ndepjis() = count(endswith(".ji"), readdir(depcachedir))

            @test readchomp(`$pkg_exename -e $probe`) == "0 0 1 2"
            @test njis() == 1
            @test ndepjis() == 1
            # `user` precompiles a compatible instrumented variant; only the
            # collecting process writes coverage output, not the worker
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=user -e $probe`) == "1 1 0 2"
            @test njis() == 2
            @test ndepjis() == 2
            @test length(infos()) == 1
            info = read(joinpath(dir, only(infos())), String)
            record = only(filter(contains(r"^SF:.*CovPkg\.jl$"m), split(info, "end_of_record")))
            @test occursin(r"^DA:3,1$"m, record) # f, called
            @test occursin(r"^DA:4,0$"m, record) # g, instrumented but not called
            @test occursin(r"^SF:.*CovDep\.jl$"m, info) # the dependency is user code
            @test !occursin(r"^SF:.*[/\\]base[/\\]"m, info) # Base is not user code
            rm(joinpath(dir, only(infos())))
            # the plain variant is untouched (on a build with an instrumented
            # sysimage the plain process may pick the equally instrumented
            # variant instead, with its cached effects, but does not collect its counters)
            @test occursin(r"^0 0 [01] 2$", readchomp(`$pkg_exename -e $probe`))
            @test njis() == 2
            # allocation tracking always needs fresh instrumentation, so it keeps the plain
            # variant (on a build with an instrumented sysimage the plain process
            # may pick an equally instrumented variant, with its cached effects)
            @test occursin(r"^0 0 [01] 2$", readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=user --track-allocation=user -e $probe`))
            @test njis() == 2
            foreach(f -> rm(joinpath(dir, f)), infos())
            # `@path` reuses the same package and dependency images as `user`,
            # but excludes dependency counters from the report.
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=@$pkgdir -e $probe`) == "1 1 0 2"
            @test njis() == 2
            @test ndepjis() == 2
            info = read(joinpath(dir, only(infos())), String)
            record = only(filter(contains(r"^SF:.*CovPkg\.jl$"m), split(info, "end_of_record")))
            @test occursin(r"^DA:3,1$"m, record) # f, called
            @test !occursin(r"^SF:.*CovDep\.jl$"m, info) # outside the tracked path
            rm(joinpath(dir, only(infos())))
            # Widening the report scope also reports the dependency.
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=@$dir -e $probe`) == "1 1 0 2"
            @test njis() == 2
            @test ndepjis() == 2
            info = read(joinpath(dir, only(infos())), String)
            @test occursin(r"^SF:.*CovDep\.jl$"m, info)
            rm(joinpath(dir, only(infos())))
            # count mode needs its own native image, but the dependency outside the
            # tracked path can use its plain image (unless the sysimage is instrumented)
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=@$pkgdir --code-coverage-mode=count -e $probe`) == "2 1 0 2"
            @test njis() == 3
            instrumented_sysimage = Base.match_cache_coverage(Base.CacheFlags(coverage=0), Base.CacheFlags(coverage=1))
            @test ndepjis() == (instrumented_sysimage ? 3 : 2)
            rm(joinpath(dir, only(infos())))
            # `all` uses the same variants; the sysimage is used as built either way
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=all -e $probe`) == "1 1 0 2"
            @test njis() == 3
            rm(joinpath(dir, only(infos())))
            @test readchomp(`$pkg_exename --code-coverage=$covfile --code-coverage=all --code-coverage-mode=count -e $probe`) == "2 1 0 2"
            @test njis() == 3
            rm(joinpath(dir, only(infos())))
        end
    end

    # --track-allocation
    alloc_exename = `$(Base.julia_cmd()) --startup-file=no --color=no --track-allocation=none`
    # Image code carries no allocation counters, so allocation tracking must
    # never reuse the loaded images without instrumentation (which would keep their code in use).
    image_compatibility = """
        ci = Base.method_instance(Base.get_world_counter, ()).cache
        @assert Base.object_build_id(ci) !== nothing
        print(ccall(:jl_codeinst_coverage_compatible, Cint, (Any,), ci))
        """
    @test readchomp(`$alloc_exename -e $image_compatibility --track-allocation=all`) == "0"
    @test readchomp(`$alloc_exename -e $image_compatibility
        --code-coverage=all --track-allocation=all`) == "0"
    @test readchomp(`$alloc_exename -E "Base.JLOptions().malloc_log != 0"`) == "false"
    @test readchomp(`$alloc_exename -E "Base.JLOptions().malloc_log != 0" --track-allocation=none`) == "false"

    @test readchomp(`$alloc_exename -E "Base.JLOptions().malloc_log != 0" --track-allocation`) == "true"
    @test readchomp(`$alloc_exename -E "Base.JLOptions().malloc_log != 0" --track-allocation=user`) == "true"
    mktempdir() do dir
        helperdir = joinpath(@__DIR__, "testhelpers")
        inputfile = joinpath(dir, "allocation_file.jl")
        cp(joinpath(helperdir,"allocation_file.jl"), inputfile)
        pid = readchomp(`$alloc_exename -E "getpid()" -L $inputfile --track-allocation=user`)
        memfile = "$inputfile.$pid.mem"
        got = readlines(memfile)
        rm(memfile)
        @test popfirst!(got) == "        0 g(x) = x + 123456"
        @test popfirst!(got) == "        - function f(x)"
        # Coverage-image effects can keep this unused allocation in the IR;
        # either way, it contributes no allocated bytes.
        @test popfirst!(got) in ("        -     []", "        0     []")
        if Sys.WORD_SIZE == 64
            # P64 pools with 64 bit tags
            @test popfirst!(got) == "       16     Base.invokelatest(g, 0)"
            @test popfirst!(got) == "       32     Base.invokelatest(g, x)"
        elseif 12 == (() -> @allocated ccall(:jl_gc_allocobj, Ptr{Cvoid}, (Csize_t,), 8))()
            # See if we have a 12-byte pool with 32 bit tags (MAX_ALIGN = 4)
            @test popfirst!(got) == "       12     Base.invokelatest(g, 0)"
            @test popfirst!(got) == "       24     Base.invokelatest(g, x)"
        else # MAX_ALIGN >= 8
            @test popfirst!(got) == "        8     Base.invokelatest(g, 0)"
            @test popfirst!(got) == "       32     Base.invokelatest(g, x)"
        end
        if Sys.WORD_SIZE == 64
            @test popfirst!(got) == "       32     []"
        else
            @test popfirst!(got) == "       16     []"
        end
        @test popfirst!(got) == "        - end"
        @test popfirst!(got) == "        - f(1.23)"
        @test isempty(got) context=got
    end


    # --optimize
    @test readchomp(`$exename -E "Base.JLOptions().opt_level"`) == "2"
    @test readchomp(`$exename -E "Base.JLOptions().opt_level" -O`) == "3"
    @test readchomp(`$exename -E "Base.JLOptions().opt_level" --optimize`) == "3"
    @test readchomp(`$exename -E "Base.JLOptions().opt_level" -O0`) == "0"

    @test readchomp(`$exename -E "Base.JLOptions().opt_level_min"`) == "0"
    @test readchomp(`$exename -E "Base.JLOptions().opt_level_min" --min-optlevel=2`) == "2"

    # -g
    @test readchomp(`$exename -E "Base.JLOptions().debug_level" -g`) == "2"
    # --print-before/--print-after with pass names is broken on Windows due to no-gnu-unique issues
    if !Sys.iswindows()
        withenv("JULIA_LLVM_ARGS" => "--print-before=BeforeOptimization", "JULIA_OBJCACHE" => "0") do
            let code = readchomperrors(`$exename -g0 -E "@eval Int64(1)+Int64(1)"`)
                @test code[1]
                code = code[3]
                @test occursin("llvm.module.flags", code)
                @test !occursin("llvm.dbg.cu", code)
                @test !occursin("int.jl", code)
                @test !occursin("name: \"Int64\"", code)
            end
            let code = readchomperrors(`$exename -g1 -E "@eval Int64(1)+Int64(1)"`)
                @test code[1]
                code = code[3]
                @test occursin("llvm.module.flags", code)
                @test occursin("llvm.dbg.cu", code)
                # TODO: consider moving test to llvmpasses as this fails on some platforms
                # without clear reason
                @test_skip occursin("int.jl", code)
                @test !occursin("name: \"Int64\"", code)
            end
            let code = readchomperrors(`$exename -g2 -E "@eval Int64(1)+Int64(1)"`)
                @test code[1]
                code = code[3]
                @test occursin("llvm.module.flags", code)
                @test occursin("llvm.dbg.cu", code)
                # TODO: consider moving test to llvmpasses as this fails on some platforms
                # without clear reason
                @test_skip occursin("int.jl", code)
                @test occursin("name: \"Int64\"", code)
            end
        end
    end

    # --check-bounds
    let JL_OPTIONS_CHECK_BOUNDS_DEFAULT = 0,
        JL_OPTIONS_CHECK_BOUNDS_ON = 1,
        JL_OPTIONS_CHECK_BOUNDS_OFF = 2
        exename_default_checkbounds = `$exename`
        filter!(a -> !startswith(a, "--check-bounds="), exename_default_checkbounds.exec)
        @test parse(Int, readchomp(`$exename_default_checkbounds -E "Int(Base.JLOptions().check_bounds)"`)) ==
            JL_OPTIONS_CHECK_BOUNDS_DEFAULT
        @test parse(Int, readchomp(`$exename -E "Int(Base.JLOptions().check_bounds)"
            --check-bounds=auto`)) == JL_OPTIONS_CHECK_BOUNDS_DEFAULT
        @test parse(Int, readchomp(`$exename -E "Int(Base.JLOptions().check_bounds)"
            --check-bounds=yes`)) == JL_OPTIONS_CHECK_BOUNDS_ON
        @test parse(Int, readchomp(`$exename -E "Int(Base.JLOptions().check_bounds)"
            --check-bounds=no`)) == JL_OPTIONS_CHECK_BOUNDS_OFF
    end
    # check-bounds takes yes/no as argument
    @test errors_not_signals(`$exename -E "exit(0)" --check-bounds=false`)

    # --depwarn
    @test readchomp(`$exename --depwarn=no  -E "Base.JLOptions().depwarn"`) == "0"
    @test readchomp(`$exename --depwarn=yes -E "Base.JLOptions().depwarn"`) == "1"
    @test errors_not_signals(`$exename --depwarn=false`)
    # test deprecated syntax
    @test errors_not_signals(`$exename -e "foo (x::Int) = x * x" --depwarn=error`)
    # test deprecated method
    @test errors_not_signals(`$exename -e "
        foo() = :foo; bar() = :bar
        @deprecate foo() bar()
        foo()
    " --depwarn=error`)

    # test deprecated bindings, #13269
    let code = """
        module Foo
            import Base: @deprecate_binding

            const NotDeprecated = true
            @deprecate_binding Deprecated NotDeprecated
        end

        Foo.Deprecated
        """

        @test errors_not_signals(`$exename -E "$code" --depwarn=error`)

        @test readchomperrors(`$exename -E "$code" --depwarn=yes`) ==
            (true, "true", "WARNING: Use of Foo.Deprecated is deprecated, use NotDeprecated instead.\n  likely near none:8")

        @test readchomperrors(`$exename -E "$code" --depwarn=no`) ==
            (true, "true", "")
    end

    # a deprecated macro is looked up before the code around it runs
    let code = """
        module Foo
            macro new(x) esc(x) end
            Base.@deprecate_binding var"@old" var"@new"
        end

        f(x) = Foo.@old x
        f(true)
        """

        @test readchomperrors(`$exename -E "$code" --depwarn=yes`) ==
            (true, "true", "WARNING: Use of Foo.@old is deprecated, use @new instead.\n  likely near none:6")
    end

    # --inline
    @test readchomp(`$exename -E "Bool(Base.JLOptions().can_inline)"`) == "true"
    @test readchomp(`$exename --inline=yes -E "Bool(Base.JLOptions().can_inline)"`) == "true"
    @test readchomp(`$exename --inline=no -E "Bool(Base.JLOptions().can_inline)"`) == "false"
    # --inline takes yes/no as argument
    @test errors_not_signals(`$exename --inline=false`)

    # --polly
    @test readchomp(`$exename -E "Bool(Base.JLOptions().polly)"`) == "true"
    @test readchomp(`$exename --polly=yes -E "Bool(Base.JLOptions().polly)"`) == "true"
    @test readchomp(`$exename --polly=no -E "Bool(Base.JLOptions().polly)"`) == "false"
    # --polly takes yes/no as argument
    @test errors_not_signals(`$exename --polly=false`)

    # --fast-math
    let JL_OPTIONS_FAST_MATH_DEFAULT = 0,
        JL_OPTIONS_FAST_MATH_ON = 1,
        JL_OPTIONS_FAST_MATH_OFF = 2
        @test parse(Int,readchomp(`$exename -E
            "Int(Base.JLOptions().fast_math)"`)) == JL_OPTIONS_FAST_MATH_DEFAULT
        @test parse(Int,readchomp(`$exename --math-mode=user -E
            "Int(Base.JLOptions().fast_math)"`)) == JL_OPTIONS_FAST_MATH_DEFAULT
        @test parse(Int,readchomp(`$exename --math-mode=ieee -E
            "Int(Base.JLOptions().fast_math)"`)) == JL_OPTIONS_FAST_MATH_OFF
        @test parse(Int,readchomp(`$exename --math-mode=fast -E
            "Int(Base.JLOptions().fast_math)"`)) == JL_OPTIONS_FAST_MATH_DEFAULT
        # With `ieee`, `@simd` does not allow reordering or fusing, which would make the result
        # depend on the CPU (bounds checks would prevent vectorization, hiding this)
        code = """
            function simd_dot(x)
                s = 0f0
                @simd for i in eachindex(x)
                    @inbounds s += x[i] * x[i]
                end
                return s
            end
            x = Float32[100 * sin(i) for i in 1:1000]
            y = 1 .+ x ./ 1000
            print((simd_dot(x) === foldl((s, v) -> s + v * v, x; init=0f0),
                   sum(x) === foldl(+, x), prod(y) === foldl(*, y)))
            """
        @test readchomp(`$exename --check-bounds=auto --math-mode=ieee -e $code`) == "(true, true, true)"
    end

    let JL_OPTIONS_TASK_METRICS_OFF = 0, JL_OPTIONS_TASK_METRICS_ON = 1
        @test parse(Int,readchomp(`$exename -E
            "Int(Base.JLOptions().task_metrics)"`)) == JL_OPTIONS_TASK_METRICS_OFF
        @test parse(Int, readchomp(`$exename --task-metrics=yes -E
            "Int(Base.JLOptions().task_metrics)"`)) == JL_OPTIONS_TASK_METRICS_ON
        @test !parse(Bool, readchomp(`$exename  -E "current_task().metrics_enabled"`))
        @test parse(Bool, readchomp(`$exename --task-metrics=yes -E "current_task().metrics_enabled"`))
    end

    # --worker takes default / custom as argument (default/custom arguments
    # tested in test/parallel.jl)
    # shorten the worker timeout as this test relies on it timing out
    withenv("JULIA_WORKER_TIMEOUT" => "10") do
        @test errors_not_signals(`$exename --worker=true`)
    end

    # --trace-compile
    let
        io = IOBuffer()
        v = writereadpipeline(
            "foo(x) = begin Base.Experimental.@force_compile; x; end; foo(1)",
            `$exename --trace-compile=stderr -i`,
            stderr=io)
        _stderr = String(take!(io))
        @test occursin("precompile(Tuple{typeof(Main.foo), Int", _stderr)
    end

    # --trace-compile-timing
    let
        io = IOBuffer()
        v = writereadpipeline(
            "foo(x) = begin Base.Experimental.@force_compile; x; end; foo(1)",
            `$exename --trace-compile=stderr --trace-compile-timing -i`,
            stderr=io)
        _stderr = String(take!(io))
        @test occursin(" ms =# precompile(Tuple{typeof(Main.foo), Int", _stderr)
    end

    # Base.@trace_compile (local version of the 2 above args)
    let
        io = IOBuffer()
        v = writereadpipeline(
            """
            f(x::Int) = 1
            applyf(container) = f(container[1])
            Base.@trace_compile @eval applyf([100])
            Base.@trace_compile @eval applyf(Any[100])
            f(::Bool) = 2
            Base.@trace_compile @eval applyf([true])
            Base.@trace_compile @eval applyf(Any[true])
            """,
            `$exename -i`,
            stderr=io)
        _stderr = String(take!(io))
        @test length(findall(r"precompile\(", _stderr)) == 5
        @test length(findall(r" # recompile", _stderr)) == 1
    end

    # --trace-dispatch
    let
        io = IOBuffer()
        v = writereadpipeline(
            "foo(x) = begin Base.Experimental.@force_compile; x; end; foo(1)",
            `$exename --trace-dispatch=stderr -i`,
            stderr=io)
        _stderr = String(take!(io))
        @test occursin("precompile(Tuple{typeof(Main.foo), Int", _stderr)
    end

    # a blocked write to the trace file doesn't block GC on other threads
    if Sys.isunix()
        mktempdir() do dir
            testfile = joinpath(dir, "test.jl")
            write(testfile, raw"""
                warmup() = time_ns()
                traced() = time_ns()
                function test(@nospecialize(f), fd::Cint, fill::Bool)
                    byte = Ref(0x00)
                    while fill && @ccall(write(fd::Cint, byte::Ptr{UInt8}, 1::Csize_t)::Cssize_t) == 1
                    end
                    started = Threads.Atomic{Bool}(false)
                    task = Threads.@spawn begin
                        started[] = true
                        Base.invokelatest(f)
                    end
                    while !started[]
                        Libc.systemsleep(0.001)
                    end
                    for _ in 1:20
                        Libc.systemsleep(0.01)
                        GC.gc(false)
                    end
                    blocked = !istaskdone(task)
                    while !istaskdone(task) # drain the pipe
                        @ccall read(fd::Cint, byte::Ptr{UInt8}, 1::Csize_t)::Cssize_t
                    end
                    return blocked
                end
                const fd = @ccall open(ARGS[1]::Cstring, (Base.JL_O_RDWR | Base.JL_O_NONBLOCK)::Cint)::Cint
                test(warmup, fd, false) # compile everything else before the pipe is full
                exit(test(traced, fd, true) ? 0 : 1)
                """)
            fifo = joinpath(dir, "fifo")
            run(`mkfifo $fifo`)
            @test success(pipeline(`$exename --threads=2,0 --trace-compile=$fifo $testfile $fifo`; stderr))
        end
    end

    # --trace-eval
    let
        # Test --trace-eval=loc (location only)
        mktempdir() do dir
            testfile = joinpath(dir, "test.jl")
            write(testfile, "x = 1 + 1\ny = x * 2")
            success, out, err = readchomperrors(`$exename --trace-eval=loc $testfile`)
            @test success
            @test occursin("eval: #=", err)
            @test !occursin("eval: \$(Expr(:toplevel", err)  # Should not show full expressions
        end
    end

    let
        # Test --trace-eval=full (full expressions)
        mktempdir() do dir
            testfile = joinpath(dir, "test.jl")
            write(testfile, "x = 1 + 1\ny = x * 2")
            success, out, err = readchomperrors(`$exename --trace-eval=full $testfile`)
            @test success
            @test occursin("eval: \$(Expr(:toplevel", err)  # Should show full expressions
            @test occursin("x = 1 + 1", err)
        end
    end

    let
        # Test --trace-eval=no (disabled)
        mktempdir() do dir
            testfile = joinpath(dir, "test.jl")
            write(testfile, "x = 1 + 1\ny = x * 2")
            success, out, err = readchomperrors(`$exename --trace-eval=no $testfile`)
            @test success
            @test !occursin("eval:", err)  # Should not show any eval traces
        end
    end

    let
        # Test Base.TRACE_EVAL global control takes priority
        mktempdir() do dir
            testfile = joinpath(dir, "test.jl")
            write(testfile, """
                Base.TRACE_EVAL = :full
                x = 1 + 1
                Base.TRACE_EVAL = :no
                y = x * 2
                """)
            success, out, err = readchomperrors(`$exename --trace-eval=loc $testfile`)  # Command line says :loc, but code overrides
            @test success
            # Should show full expression for x = 1 + 1 (Base.TRACE_EVAL = :full)
            @test occursin("eval: \$(Expr(:toplevel", err)
            @test occursin("x = 1 + 1", err)
            # Should not show trace for y = x * 2 (Base.TRACE_EVAL = :no)
            lines = split(err, '\n')
            y_lines = filter(line -> occursin("y = x * 2", line), lines)
            @test length(y_lines) == 0  # No eval trace for y assignment
        end
    end

    # CI debug variables enable `--trace-eval=loc` and `JULIA_TEST_VERBOSE`; values that do
    # not parse as booleans are ignored instead of stopping startup
    let cmd = `$exename -e 'print(Base.TRACE_EVAL, " ", get(ENV, "JULIA_TEST_VERBOSE", "unset"))'`
        unset = ("RUNNER_DEBUG" => nothing, "CI_DEBUG_TRACE" => nothing,
                 "SYSTEM_DEBUG" => nothing, "JULIA_TEST_VERBOSE" => nothing)
        @test readchomperrors(addenv(cmd, unset...))[1:2] == (true, "nothing unset")
        for var in ("RUNNER_DEBUG", "CI_DEBUG_TRACE", "SYSTEM_DEBUG")
            @test readchomperrors(addenv(cmd, unset..., var => "true"))[1:2] == (true, "loc true")
            @test readchomperrors(addenv(cmd, unset..., var => "0"))[1:2] == (true, "nothing unset")
            @test readchomperrors(addenv(cmd, unset..., var => "on"))[1:2] == (true, "nothing unset")
        end
    end

    # test passing arguments
    mktempdir() do dir
        testfile, io = mktemp(dir)
        # write a julia source file that just prints ARGS to stdout
        write(io, """
            println(ARGS)
            """)
        close(io)
        mkpath(joinpath(dir, "config"))
        cp(testfile, joinpath(dir, "config", "startup.jl"))

        withenv("JULIA_DEPOT_PATH" => dir) do
            output = "[\"foo\", \"-bar\", \"--baz\"]"
            @test readchomp(`$exename $testfile foo -bar --baz`) == output
            @test readchomp(`$exename -- $testfile foo -bar --baz`) == output
            @test readchomp(`$exename -L $testfile -e 'exit(0)' -- foo -bar --baz`) ==
                output
            @test readchomp(`$exename --startup-file=yes -e 'exit(0)' -- foo -bar --baz`) ==
                output

            output = "[\"foo\", \"--\", \"-bar\", \"--baz\"]"
            @test readchomp(`$exename $testfile foo -- -bar --baz`) == output
            @test readchomp(`$exename -- $testfile foo -- -bar --baz`) == output
            @test readchomp(`$exename -L $testfile -e 'exit(0)' foo -- -bar --baz`) ==
                output
            @test readchomp(`$exename -L $testfile -e 'exit(0)' -- foo -- -bar --baz`) ==
                output
            @test readchomp(`$exename --startup-file=yes -e 'exit(0)' foo -- -bar --baz`) ==
                output

            output = "String[]\nString[]"
            @test readchomp(`$exename -L $testfile $testfile`) == output
            @test readchomp(`$exename --startup-file=yes $testfile`) == output

            @test errors_not_signals(`$exename --foo $testfile`)
        end
    end

    # test the program name remains constant
    mktempdir() do dir
        # dir can be case-incorrect sometimes
        dir = realpath(dir)

        a = joinpath(dir, "a.jl")
        b = joinpath(dir, "b.jl")
        c = joinpath(dir, "config", "startup.jl")

        write(a, """
            println(@__FILE__)
            println(PROGRAM_FILE)
            include(\"$(escape_string(b))\")
            """)
        write(b, """
            println(@__FILE__)
            println(PROGRAM_FILE)
            """)
        mkpath(dirname(c))
        cp(b, c)

        readsplit(cmd) = split(readchomp(cmd), '\n')

        withenv("JULIA_DEPOT_PATH" => dir) do
            @test readsplit(`$exename $a`) ==
                [a, a,
                 b, a]
            @test readsplit(`$exename -L $b -e 'exit(0)'`) ==
                [b, ""]
            @test readsplit(`$exename -L $b $a`) ==
                [b, a,
                 a, a,
                 b, a]
            @test readsplit(`$exename --startup-file=yes -e 'exit(0)'`) ==
                [c, ""]
            @test readsplit(`$exename --startup-file=yes -L $b -e 'exit(0)'`) ==
                [c, "",
                 b, ""]
            @test readsplit(`$exename --startup-file=yes -L $b $a`) ==
                [c, a,
                 b, a,
                 a, a,
                 b, a]
        end
    end

    # issue #10562
    @test readchomp(`$exename -e 'println(ARGS);' ''`) == "[\"\"]"

    # issue #12679
    @test readchomperrors(`$exename --startup-file=no --compile=yes -ioo`) ==
        (false, "", "ERROR: unknown option `-o`")
    @test readchomperrors(`$exename --startup-file=no -p`) ==
        (false, "", "ERROR: option `-p/--procs` is missing an argument")
    @test readchomperrors(`$exename --startup-file=no --inline`) ==
        (false, "", "ERROR: option `--inline` is missing an argument")
    @test readchomperrors(`$exename --startup-file=no -e "@show ARGS" -now -- julia RUN.jl`) ==
        (false, "", "ERROR: unknown option `-n`")
    @test readchomperrors(`$exename --interactive=yes`) ==
        (false, "", "ERROR: option `-i/--interactive` does not accept an argument")

    # --compiled-modules={yes|no}
    @test readchomp(`$exename -E "Bool(Base.JLOptions().use_compiled_modules)"`) == "true"
    @test readchomp(`$exename --compiled-modules=yes -E
        "Bool(Base.JLOptions().use_compiled_modules)"`) == "true"
    @test readchomp(`$exename --compiled-modules=no -E
        "Bool(Base.JLOptions().use_compiled_modules)"`) == "false"
    @test errors_not_signals(`$exename --compiled-modules=foo -e "exit(0)"`)

    # issue #12671, starting from a non-directory
    # rm(dir) fails on windows with Permission denied
    if !Sys.iswindows()
        testdir = mktempdir()
        cd(testdir) do
            rm(testdir)
            @test Base.current_project() === nothing
            @test "" == test_read_success(`$exename -e "exit(0)"`)
            for load_path in ["", "@", "@."]
                withenv("JULIA_LOAD_PATH" => load_path) do
                    @test "" == test_read_success(`$exename -e "exit(!(Base.load_path() == []))"`)
                end
            end
        end
    end
end

# Object file with multiple cpu targets
@testset "Object file for multiple microarchitectures" begin
    julia_path = joinpath(Sys.BINDIR, Base.julia_exename())
    outputo_file = tempname()
    write(outputo_file, "1")
    object_file = tempname() * ".o"

    # This is to test that even with `pkgimages=no`, we can create object file
    # with multiple cpu-targets
    # The cmd is checked for `--object-o` as soon as it is run. So, to avoid long
    # testing times, intentionally don't pass `--sysimage`; when we reach the
    # corresponding error, we know that `check_cmdline` has already passed
    let v = readchomperrors(`$julia_path
        --cpu-target='native;native'
        --output-o=$object_file $outputo_file
        --pkgimages=no`)

        @test v[1] == false
        @test v[2] == ""
        @test !contains(v[3], "More than one command line CPU targets specified")
        @test v[3] == "ERROR: File \"boot.jl\" not found"
    end

    # This is to test that with `pkgimages=yes`, multiple CPU targets are parsed.
    # We intentionally fail fast due to a lack of an `--output-o` flag.
    let v = readchomperrors(`$julia_path --cpu-target='native;native' --pkgimages=yes`)
        @test v[1] == false
        @test v[2] == ""
        @test contains(v[3], "More than one command line CPU targets specified")
    end

    # Testing this more precisely would be very platform and build system dependent and brittle.
    withenv("JULIA_CPU_TARGET" => "sysimage") do
        v = readchomp(`$julia_path -E "Sys.sysimage_target()"`)
        # Local builds will likely be "native" but CI shouldn't be.
        invalid_results = Base.get_bool_env("CI", false) ? ("", "native", "sysimage") : ("", "sysimage",)
        @test !in(v, invalid_results)
    end

    # The clone selected at load time is one of the `;`-separated targets the
    # system image was built with.
    let matched = Sys.matched_sysimage_target()
        @test matched isa String
        @test !isempty(matched)
        @test matched in split(Sys.sysimage_target(), ";")
    end
end

# Find the path of libjulia (or libjulia-debug, as the case may be)
# to use as a dummy shlib to open
libjulia = abspath(Libdl.dlpath(Base.isdebugbuild() ? "libjulia-debug" : "libjulia"))


# test error handling code paths of running --sysimage
let exename = `$(Base.julia_cmd().exec[1]) -t 1`
    sysname = unsafe_string(Base.JLOptions().image_file)
    for nonexist_image in (
            joinpath(@__DIR__, "nonexistent"),
            "$sysname.nonexistent",
            )
        let err = Pipe(),
            p = run(pipeline(`$exename --sysimage=$nonexist_image`, stderr=err), wait=false)
            close(err.in)
            let s = read(err, String)
                @test occursin("ERROR: could not load library \"$nonexist_image\"\n", s)
                @test !occursin("Segmentation fault", s)
                @test !occursin("EXCEPTION_ACCESS_VIOLATION", s)
            end
            @test errors_not_signals(p)
            @test p.exitcode == 1
        end
    end
    let err = Pipe(),
        p = run(pipeline(`$exename --sysimage=$libjulia`, stderr=err), wait=false)
        close(err.in)
        let s = read(err, String)
            @test s == "ERROR: Image file failed consistency check: maybe opened the wrong version?\n"
        end
        @test errors_not_signals(p)
        @test p.exitcode == 1
    end
end

# The loader reads the `libstdc++` that it finds in `LD_LIBRARY_PATH`, and must not crash if that file is incomplete
@testset "truncated system libstdc++: $nbytes bytes" for nbytes in (0, 64, 4096)
    for lib in filter(contains("libstdc++.so"), Libdl.dllist())
        mktempdir() do dir
            write(joinpath(dir, "libstdc++.so.6"), open(io -> read(io, nbytes), lib))
            cmd = addenv(`$(Base.julia_cmd()) --version`, "LD_LIBRARY_PATH" => dir)
            p = run(pipeline(ignorestatus(cmd); stdout=devnull, stderr=devnull))
            @test p.termsignal == 0
        end
    end
end

let exename = Base.julia_cmd()
    # --startup-file
    let JL_OPTIONS_STARTUPFILE_ON = 1,
        JL_OPTIONS_STARTUPFILE_OFF = 2
        # `JULIA_DEPOT_PATH=$tmpdir` to avoid errors in the user startup.jl, which hangs the tests. Issue #17642
        mktempdir() do tmpdir
            withenv("JULIA_DEPOT_PATH"=>tmpdir) do
                @test parse(Int,readchomp(`$exename -E "Base.JLOptions().startupfile" --startup-file=yes`)) == JL_OPTIONS_STARTUPFILE_ON
            end
        end
        @test parse(Int,readchomp(`$exename -E "Base.JLOptions().startupfile"
            --startup-file=no`)) == JL_OPTIONS_STARTUPFILE_OFF
    end
    @test errors_not_signals(`$exename --startup-file=false`)
end

# Make sure `julia --lisp` doesn't break
run(pipeline(devnull, `$(joinpath(Sys.BINDIR, Base.julia_exename())) --lisp`, devnull))

# Test that `julia [some other option] --lisp` is disallowed
@test readchomperrors(`$(joinpath(Sys.BINDIR, Base.julia_exename())) -Cnative --lisp`) ==
    (false, "", "ERROR: --lisp must be specified as the first argument")

# backtrace contains line number info (esp. on windows #17179)
let
    # TODO: Make this safe in the presence of two single-thread threadpools with
    # --sysimage-native-code=no, though that option is deprecated.
    # see https://github.com/JuliaLang/julia/issues/57198
    succ, out, bt = readchomperrors(`$(Base.julia_cmd()) --startup-file=no -E 'sqrt(-2)'`)
    @test !succ
    @test out == ""
    @test occursin(r"\.jl:(\d+)", bt)
end

# PR #23002
let exename = `$(Base.julia_cmd()) --startup-file=no`
    for (mac, flag, pfix, msg) in [("@test_nowarn", ``, "_1", ""),
                                   ("@test_warn",   `--warn-overwrite=yes`, "_2", "\"WARNING: Method definition\"")]
        str = """
        using Test
        try
            # issue #18725
            $mac $msg @eval Main begin
                f18725$(pfix)(x) = 1
                f18725$(pfix)(x) = 2
            end
            @test Main.f18725$(pfix)(0) == 2
            # PR #23030
            $mac $msg @eval Main module Module23030$(pfix)
                f23030$(pfix)(x) = 1
                f23030$(pfix)(x) = 2
            end
        catch
            exit(-1)
        end
        exit(0)
        """
        run(`$exename $flag -e $str`)
    end
end

# issue #6310
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    @test writereadpipeline("2+2", exename) == ("4\n", true)
    @test writereadpipeline("2+2\n3+3\n4+4", exename) == ("4\n6\n8\n", true)
    @test writereadpipeline("", exename) == ("", true)
    @test writereadpipeline("print(2)", exename) == ("2", true)
    @test writereadpipeline("print(2)\nprint(3)", exename) == ("23", true)
    let infile = tempname()
        touch(infile)
        try
            @test read(pipeline(exename, stdin=infile), String) == ""
            write(infile, "(1, 2+3)")
            @test read(pipeline(exename, stdin=infile), String) == "(1, 5)\n"
            write(infile, "1+2\n2+2\n1-2\n")
            @test read(pipeline(exename, stdin=infile), String) == "3\n4\n-1\n"
            write(infile, "print(2)")
            @test read(pipeline(exename, stdin=infile), String) == "2"
            write(infile, "print(2)\nprint(3)")
            @test read(pipeline(exename, stdin=infile), String) == "23"
        finally
            rm(infile)
        end
    end
end

# incomplete inputs to stream REPL
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    in = Pipe(); out = Pipe(); err = Pipe()
    proc = run(pipeline(exename, stdin = in, stdout = out, stderr = err), wait=false)
    write(in, "f(\n")
    close(in)
    close(err.in)
    txt = readline(err)
    @test startswith(txt, r"ERROR: (syntax: incomplete|ParseError:)")
end

# syntax errors in `-e` and `-E` point at the source, also those found in lowering (issue #33735)
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    lowering_error = "print(\"ran\"); 2x = 22"
    parse_error = "print(\"ran\")\nf(x,,y)"
    for flag in ("-e", "-E")
        (success, out, err) = readchomperrors(`$exename $flag $lowering_error`)
        @test !success
        @test out == "ran"
        @test endswith(err, "\nprint(\"ran\"); 2x = 22\n#             ⊔")

        # a parse error keeps the whole argument from being run
        (success, out, err) = readchomperrors(`$exename $flag $parse_error`)
        @test !success
        @test out == ""
        @test endswith(err, "top-level scope\n   @ none:2:5")
    end
end

# uncaught errors in `-e` and script files must not leak driver frames
# (exec_options, _start, eval/include machinery) into the printed backtrace
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    script = tempname() * ".jl"
    write(script, "f() = error(\"boom\")\nf()\n")
    for cmd in (`$exename -e 'f() = error("boom"); f()'`, `$exename $script`)
        (success, out, err) = readchomperrors(cmd)
        @test !success
        @test occursin("boom", err)
        @test occursin("top-level scope", err)
        @test !occursin("exec_options", err)
        @test !occursin("_start", err)
        @test !occursin("__script_entry", err)
    end
    rm(script; force=true)
end

# This must not depend on debug info, which the system image may lack: without it, the frames
# of inlined functions are missing from a backtrace. Also, no way to evaluate code may hide the
# frames of the user (issue #42776).
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    code = """
        @noinline function f()
            bt = filter!(frame -> !frame.inlined, stacktrace(backtrace()))
            names = [String(frame.func) for frame in Base.scrub_repl_backtrace(bt)]
            # closures, and functions that call Julia's evaluation code, are of no interest
            filter!(name -> !startswith(name, "#") && !(name in ("macroexpand", "at_eval_hook")), names)
            println(join(names, ", "))
        end
        f()
        macro m() f() end
        @m
        module M; __init__() = Main.f(); end
        Core.eval(Main, Meta.lower(Main, :(f())))
        Core.eval(Main, Expr(:macrocall, :(f(); var"@m"), nothing))
        @noinline g() = macroexpand(Main, :(@m))
        wait(@async g())
        @noinline h() = @eval f()
        wait(@async h())
        """
    script = tempname() * ".jl"
    write(script, code)
    for cmd in (`$exename -e $code`, `$exename $script`, `$exename -L $script -e 0`,
                pipeline(`$exename -`, stdin=script), pipeline(exename, stdin=script))
        # the last command also prints the value of each expression
        @test filter(startswith("f, "), readlines(cmd)) == [
            "f, top-level scope",
            "f, @m",
            "f, __init__",
            "f, top-level scope, eval, top-level scope",
            "f, top-level scope, eval, top-level scope", # the name of the macro
            "f, @m, eval, top-level scope",
            "f, @m, g",
            "f, top-level scope, h"]
    end
    rm(script; force=true)
end

# Issue #29855
for yn in ("no", "yes")
    exename = `$(Base.julia_cmd()) --inline=no --startup-file=no --color=no --inline=$yn`
    v = writereadpipeline("Base.julia_cmd()", exename)
    if yn == "no"
        @test occursin(r" --inline=no", v[1])
    else
        @test !occursin(" --inline", v[1])
    end
    @test v[2]
end

# issue #39259, shadowing `ARGS`
@test "" == test_read_success(`$(Base.julia_cmd()) --startup-file=no -e 'ARGS=1'`)

if Sys.isunix()
    @testset "program file that is a pipe" begin
        code = "println(PROGRAM_FILE); foreach(println, ARGS)"
        cmd = `$(Base.julia_cmd()) --startup-file=no /dev/stdin foo bar`
        @test readlines(pipeline(cmd, stdin=IOBuffer(code))) == ["/dev/stdin", "foo", "bar"]
    end
end

@testset "- as program file reads from stdin" begin
    for args in (`- foo bar`, `-- - foo bar`)
        cmd = `$(Base.julia_cmd()) --startup-file=no $(args)`
        io = IOBuffer()
        open(cmd, io; write=true) do proc
            write(proc, """
                println(PROGRAM_FILE)
                println(@__FILE__)
                foreach(println, ARGS)
            """)
        end
        lines = collect(eachline(seekstart(io)))
        @test lines[1] == "-"
        @test lines[2] == "stdin"
        @test lines[3] == "foo"
        @test lines[4] == "bar"
    end
end

# if the file given to the driver cannot be read, all stack frames are internal (issue #49876)
let exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
    mktempdir() do dir
        missing_file = joinpath(dir, "missing.jl")
        unreadable = joinpath(dir, "unreadable.jl")
        write(unreadable, "1")
        chmod(unreadable, 0o000)
        cases = [(missing_file, Libc.ENOENT)]
        # root can read all files, and so can everybody on Windows
        if !Sys.iswindows() && Libc.geteuid() != 0
            push!(cases, (unreadable, Libc.EACCES))
        end
        for (file, errno) in cases, cmd in (`$exename $file`, `$exename -L $file -e 1`)
            (success, out, err) = readchomperrors(cmd)
            @test !success
            @test occursin("ERROR: SystemError: opening file $(repr(file)): $(Libc.strerror(errno))", err)
            @test !occursin("Stacktrace", err)
        end

        # but show which code includes a missing file
        script = joinpath(dir, "script.jl")
        write(script, "f() = include(\"missing.jl\")\nf()\n")
        for (cmd, frame) in ((`$exename $script`, "f()"),
                             (`$exename -e "include($(repr(missing_file)))"`, "top-level scope"))
            (success, out, err) = readchomperrors(cmd)
            @test !success
            @test occursin("SystemError: opening file $(repr(missing_file))", err)
            @test occursin(frame, err)
        end
    end
end

# FIXME: Issue #57103: MMTK currently does not use --heap-size-hint since it only
# supports setting up a hard limit unlike the Stock GC
# which takes it as a soft limit. For now, we skip the tests below for MMTk
@static if Base.USING_STOCK_GC
@testset "heap size hint" begin
    #heap-size-hint, we reserve 250 MB for non GC memory (llvm, etc.)
    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --heap-size-hint=500M -e "println(@ccall jl_gc_get_max_memory()::UInt64)"`) == "$((500-250)*1024*1024)"

    mem = ccall(:uv_get_total_memory, UInt64, ())
    cmem = ccall(:uv_get_constrained_memory, UInt64, ())
    if cmem > 0 && cmem < mem
        mem = cmem
    end
    maxmem = parse(UInt64, readchomp(`$(Base.julia_cmd()) --startup-file=no --heap-size-hint=25% -e "println(@ccall jl_gc_get_max_memory()::UInt64)"`))
    hint = max(mem÷4, 251*1024*1024) - 250*1024*1024
    MAX32HEAP = 1536 * 1024 * 1024
    if Int === Int32 && hint > MAX32HEAP
        hint = MAX32HEAP
    end
    @test abs(Float64(maxmem) - hint)/maxmem < 0.05

    @test readchomp(`$(Base.julia_cmd()) --startup-file=no --heap-size-hint=10M -e "println(@ccall jl_gc_get_max_memory()::UInt64)"`) == "$(1*1024*1024)"
end

@testset "hard heap limit" begin
    cmd = `$(Base.julia_cmd()) --hard-heap-limit=30M -E "mutable struct ListNode; v::Int64; next::Union{ListNode, Nothing}; end\n
        l = ListNode(0, nothing); while true; l = ListNode(0, l); end"`
    @test !success(cmd)
end
end

## `Main.main` entrypoint

# Basic usage
@test readchomp(`$(Base.julia_cmd()) -e '(@main)(args) = println("hello")'`) == "hello"

# Test ARGS with -e
@test readchomp(`$(Base.julia_cmd()) -e '(@main)(args) = println(args)' a b`) == repr(["a", "b"])

# Test import from module
@test readchomp(`$(Base.julia_cmd()) -e 'module Hello; export main; (@main)(args) = println("hello"); end; using .Hello'`) == "hello"
@test readchomp(`$(Base.julia_cmd()) -e 'module Hello; export main; (@main)(args) = println("hello"); end; import .Hello'`) == ""
# A `main` with more than one source is not an entry point, but not an error either (#60102)
@test readchomp(`$(Base.julia_cmd()) -e 'module Hello; export main; main(args) = println("hello"); end; module Alias; import ..Hello; export main; const main = Hello.main; end; using .Hello, .Alias'`) == ""

@testset "--heap-size-hint" begin
    exename = `$(Base.julia_cmd())`
    @test errors_not_signals(`$exename --heap-size-hint -e "exit(0)"`)
    @testset "--heap-size-hint=$str" for str in ["asdf","","0","1.2vb","b","GB","2.5GB̂","1.2gb2","42gigabytes","5gig","2GiB","NaNt"]
        @test errors_not_signals(`$exename --heap-size-hint=$str -e "exit(0)"`)
    end
    k = 1024
    m = 1024k
    g = 1024m
    t = 1024g
    @testset "--heap-size-hint=$str" for (str, val) in [("1", 1), ("1e7", 1e7), ("2.5e7", 2.5e7), ("1MB", 1m), ("2.5g", 2.5g), ("1e4kB", 1e4k),
        ("1e100", typemax(UInt64)), ("1e500g", typemax(UInt64)), ("1e-12t", 1), ("500000000b", 500000000)]
        @test parse(UInt64,read(`$exename --heap-size-hint=$str -E "Base.JLOptions().heap_size_hint"`, String)) == val
    end
end

@testset "--hard-heap-limit" begin
    exename = `$(Base.julia_cmd())`
    @test errors_not_signals(`$exename --hard-heap-limit -e "exit(0)"`)
    @testset "--hard-heap-limit=$str" for str in ["asdf","","0","1.2vb","b","GB","2.5GB̂","1.2gb2","42gigabytes","5gig","2GiB","NaNt"]
        @test errors_not_signals(`$exename --hard-heap-limit=$str -e "exit(0)"`)
    end
    k = UInt64(1) << 10
    m = UInt64(1) << 20
    g = UInt64(1) << 30
    t = UInt64(1) << 40
    one_hundred_mb_strs_and_vals = [
        ("100000000", 100000000), ("1e8", 1e8), ("100MB", 100m), ("100m", 100m), ("1e5kB", 1e5k),
    ]
    @testset "--hard-heap-limit=$str" for (str, val) in one_hundred_mb_strs_and_vals
        @test test_read_success(`$exename --hard-heap-limit=$str -E "Base.JLOptions().hard_heap_limit"`, UInt64) == val
    end
    two_and_a_half_gigabytes_strs_and_vals = [
        ("2500000000", 2500000000), ("2.5e9", 2.5e9), ("2.5g", 2.5g), ("2.5GB", 2.5g), ("2.5e6mB", 2.5e6m),
    ]
    @testset "--hard-heap-limit=$str" for (str, val) in two_and_a_half_gigabytes_strs_and_vals
        @test test_read_success(`$exename --hard-heap-limit=$str -E "Base.JLOptions().hard_heap_limit"`, UInt64) == val
    end
    one_terabyte_strs_and_vals = [
        ("1TB", 1t), ("1024GB", 1t),
    ]
    @testset "--hard-heap-limit=$str" for (str, val) in one_terabyte_strs_and_vals
        @test test_read_success(`$exename --hard-heap-limit=$str -E "Base.JLOptions().hard_heap_limit"`, UInt64) == val
    end
end

@testset "--heap-target-increment" begin
    exename = `$(Base.julia_cmd())`
    @test errors_not_signals(`$exename --heap-target-increment -e "exit(0)"`)
    @testset "--heap-target-increment=$str" for str in ["asdf","","0","1.2vb","b","GB","2.5GB̂","1.2gb2","42gigabytes","5gig","2GiB","NaNt"]
        @test errors_not_signals(`$exename --heap-target-increment=$str -e "exit(0)"`)
    end
    k = UInt64(1) << 10
    m = UInt64(1) << 20
    g = UInt64(1) << 30
    t = UInt64(1) << 40
    one_hundred_mb_strs_and_vals = [
        ("100000000", 100000000), ("1e8", 1e8), ("100MB", 100m), ("100m", 100m), ("1e5kB", 1e5k),
    ]
    @testset "--heap-target-increment=$str" for (str, val) in one_hundred_mb_strs_and_vals
        @test test_read_success(`$exename --heap-target-increment=$str -E "Base.JLOptions().heap_target_increment"`, UInt64) == val
    end
    two_and_a_half_gigabytes_strs_and_vals = [
        ("2500000000", 2500000000), ("2.5e9", 2.5e9), ("2.5g", 2.5g), ("2.5GB", 2.5g), ("2.5e6mB", 2.5e6m),
    ]
    @testset "--heap-target-increment=$str" for (str, val) in two_and_a_half_gigabytes_strs_and_vals
        @test test_read_success(`$exename --heap-target-increment=$str -E "Base.JLOptions().heap_target_increment"`, UInt64) == val
    end
    one_terabyte_strs_and_vals = [
        ("1TB", 1t), ("1024GB", 1t),
    ]
    @testset "--heap-target-increment=$str" for (str, val) in one_terabyte_strs_and_vals
        @test test_read_success(`$exename --heap-target-increment=$str -E "Base.JLOptions().heap_target_increment"`, UInt64) == val
    end
end

@testset "--timeout-for-safepoint-straggler" begin
    exename = `$(Base.julia_cmd())`
    timeout = 120
    @test test_read_success(`$exename --timeout-for-safepoint-straggler=$timeout -E "Base.JLOptions().timeout_for_safepoint_straggler_s"`, Int) == timeout
end

@testset "--strip-metadata" begin
    mktempdir() do dir
        # what the build finds out about its terminal must not be saved in the image
        @test "" == test_read_success(`$(Base.julia_cmd()) --strip-metadata -t1,0 --output-o $(dir)/sys.o.a -e 'Base.get_have_truecolor()'`)
        if isfile(joinpath(dir, "sys.o.a"))
            Base.Linking.link_image(joinpath(dir, "sys.o.a"), joinpath(dir, "sys.so"))
            @test readchomp(`$(Base.julia_cmd()) -t1,0 -J $(dir)/sys.so -E 'Base.have_truecolor'`) == "nothing"
            @test readchomp(`$(Base.julia_cmd()) -t1,0 -J $(dir)/sys.so -E 'hasmethod(sort, (Vector{Int},), (:dims,))'`) == "true"
            # the image has no docstrings, but modules can still be documented (#61351)
            code = """
                import Base.Docs
                f() = 1
                g() = 2
                print(Docs.hasdoc(Base, :sort), Docs.hasdoc(@__MODULE__, :f))
                @doc "new docs" f
                @doc (@doc f) g
                Core.eval(Base, :(@doc "new docs" sort))
                print(Docs.hasdoc(Base, :sort), Docs.hasdoc(@__MODULE__, :g))
                """
            @test test_read_success(`$(Base.julia_cmd()) -t1,0 -J $(dir)/sys.so -e $code`) == "falsefalsetruetrue"
        end
    end
end

# A build script chooses the function that writes the requested output, and writes its image
# itself, linking some foreign symbols natively
@testset "write the image from a script" begin
    mktempdir() do dir
        o_file = joinpath(dir, "img.o.a")
        asm_file = joinpath(dir, "img.s")
        result = joinpath(dir, "result.txt")
        script = """
            module ImageScript
            global hname::Symbol = :image_script_h
            const lazylib = Base.Libc.Libdl.LazyLibrary("libimagescript_lazy")
            function answer()
                ccall(:image_script_collect, Cvoid, (Cint,), 0)
                ccall(:image_script_name, Ptr{UInt8}, (Any,), :answer)
                return ccall((:image_script_f, "libimagescript"), Cint, ()) +
                       ccall((hname, "libimagescript_rt"), Cint, ()) +
                       ccall((:image_script_g, "libimagescript_rt"), Cint, ()) +
                       ccall((:image_script_r, "libimagescript_rt"), Cint, ()) +
                       ccall((:image_script_l, lazylib), Cint, ()) +
                       unsafe_load(Ptr{Cint}(cglobal((:image_script_v, "libimagescript"))))
            end
            end
            Base.Experimental.entrypoint(ImageScript.answer, ())
            const asm_file, result = ARGS
            const Compiler = Base.Compiler
            const finalized = Ref(false)
            const holder = Ref{Any}(nothing)
            function build()
            o_file = unsafe_string(Base.JLOptions().outputo)
            Compiler.wait_for_other_tasks()
            GC.gc()
            GC.enable_finalizers(false)
            Compiler.wait_for_other_tasks()
            # finalizers do not run until they are enabled again (the object escapes, so that its
            # finalizer is not called where its lifetime ends)
            holder[] = finalizer(_ -> (finalized[] = true), Ref(0))
            holder[] = nothing
            GC.gc()
            finalized_before = finalized[]
            code = Compiler.collect_and_infer_code(UInt[Base.get_world_counter()]; trim = true,
                                                   compile_all = false)
            Compiler.TrimVerifier.verify_typeinf_trim(devnull, code.codeinfos, true)
            LinkPolicy = Compiler.LinkPolicy
            link_policy = Pair{Compiler.ForeignCallID,LinkPolicy}[]
            libraries = String[]
            for (id, (; symbol, library)) in Compiler.foreign_calls(code)
                library = library isa Core.Const ? library.val : library
                if library isa String
                    push!(libraries, library)
                    if library == "libimagescript"
                        push!(link_policy, id => LinkPolicy(:dynamic))
                    elseif library == "libimagescript_rt" && symbol === nothing
                        push!(link_policy, id => LinkPolicy(:dynamic, :image_script_h2))
                    elseif symbol === :image_script_r
                        push!(link_policy, id => LinkPolicy(:dynamic, :image_script_r2))
                    end
                elseif symbol === :image_script_l
                    push!(link_policy, id => LinkPolicy(:static))
                elseif library === Compiler.JuliaRuntimeLibrary(:default)
                    # Keep the exact linker name even for a runtime alias and a codegen intrinsic.
                    if symbol === :image_script_collect
                        push!(link_policy, id => LinkPolicy(:static, :jl_gc_collect))
                    elseif symbol === :image_script_name
                        push!(link_policy, id => LinkPolicy(:static, :jl_symbol_name))
                    end
                end
            end
            names = join(sort(unique(libraries)), ",")
            native = Compiler.create_native(code; use_method_roots = false, link_policy)
            # native code that reuses method roots, as for an image that keeps its IR
            unstripped = Compiler.create_native(Compiler.ImageCode())
            stripped = try Compiler.serialize_heap(Compiler.ImageCode(), unstripped; strip_ir = true); "serialized" catch e; sprint(showerror, e) end
            # the hooks run before the image is written, and are not stored in it
            hook_ran = Ref(false)
            atexit(() -> (hook_ran[] = true))
            Base.__finish_build()
            hooks = hook_ran[] && isempty(Base.atexit_hooks) ? "hooks ran" : "hooks did not run"
            late = try atexit(() -> nothing); "registered" catch e; sprint(showerror, e) end
            # serializing changes neither the code nor the native code, so it can be repeated
            unwritten = Compiler.serialize_heap(code, native; trim = true, strip_ir = true)
            heap = Compiler.serialize_heap(code, native; trim = true, strip_ir = true,
                                           strip_metadata = true)
            # a heap is written with the native code it was serialized with
            mismatched = try Compiler.write_image!(heap, unstripped; o = o_file); "written" catch e; sprint(showerror, e) end
            Compiler.write_image!(heap, native; o = o_file, asm = asm_file)
            # which frees both
            again = try Compiler.write_image!(heap, native; o = o_file); "written again" catch e; sprint(showerror, e) end
            reused = try Compiler.serialize_heap(code, native; trim = true, strip_ir = true); "serialized" catch e; sprint(showerror, e) end
            GC.enable_finalizers(true)
            GC.gc()
            finalizers = "finalized before writing: \$finalized_before, after: \$(finalized[])"
            write(result, again, "\n", stripped, "\n", names, "\n",
                  hooks, "\n", late, "\n", finalizers, "\n", mismatched, "\n", reused)
            end
            # called in place of the compiler's own function once the program returns
            var"#__write_compiler_output__#" = build
            """
        @test success(`$(Base.julia_cmd()) --startup-file=no -t1,0
                       --strip-ir --strip-metadata --output-o $o_file
                       -e $script $asm_file $result`)
        lines = readlines(result)
        @test lines[1] == "the heap was written already"
        @test endswith(lines[2], "needs its native code generated with `use_method_roots = false`")
        # (the image also calls libraries of Base)
        @test ["libimagescript", "libimagescript_rt"] ⊆ split(lines[3], ",")
        @test lines[4] == "hooks ran"
        @test endswith(lines[5], "cannot register new atexit hook; already exiting.")
        @test lines[6] == "finalized before writing: false, after: true"
        @test lines[7] == "the heap must be written with the native code it was serialized with"
        @test lines[8] == "the native code was written already"
        @test filesize(o_file) > 0
        # the symbols linked natively are referenced directly, the other one is looked up by name
        asm = read(asm_file, String)
        @test occursin(r"\b_?jl_gc_collect\b", asm)
        @test occursin(r"\b_?jl_symbol_name\b", asm)
        for name in ("image_script_f", "image_script_v", "image_script_h2", "image_script_l")
            @test occursin(name, asm) && !occursin(Regex("\"$name(\\\\000)?\""), asm)
        end
        @test occursin(r"\"image_script_g(\\000)?\"", asm)
        # ... but only once its `LazyLibrary` is opened
        @test occursin("jl_lazy_load_and_lookup", asm)
        @test occursin("image_script_r2", asm) && !occursin(r"image_script_r(?!2)", asm)
    end
end

# The image is written once the program returns, so exiting before that is an error
@testset "exit before the image is written" begin
    mktempdir() do dir
        o_file = joinpath(dir, "img.o.a")
        script = "module ImageScript end; atexit(code -> println(\"hook ran with \$code\")); exit()"
        out = IOBuffer()
        p = run(pipeline(ignorestatus(`$(Base.julia_cmd()) --startup-file=no --output-o $o_file
                                       -e $script`); stdout=out, stderr=out))
        output = String(take!(out))
        @test p.exitcode == 1
        @test occursin("exited before writing the image requested by --output", output)
        @test occursin("hook ran with 1", output)
        @test !isfile(o_file)
    end
end

# Build and use a system image, exercising both split (--output-o together with
# --output-ji, heap goes into the .ji) and non-split (--output-o only, heap goes
# into the .so) layouts, with --compress-sysimage on and off in each.
#=
These tests are disabled because they significantly increase CI time.
@testset "system image: split=$split compress=$compress" for split in (true, false), compress in (true, false)
    mktempdir() do dir
        o_file  = joinpath(dir, "sys.o.a")
        ji_file = joinpath(dir, "sys.so.ji")
        so_file = joinpath(dir, "sys.so")
        cmd = `$(Base.julia_cmd()) --strip-metadata -t1,0
               --compress-sysimage=$(compress ? "yes" : "no")
               --output-o=$o_file`
        if split
            cmd = `$cmd --output-ji=$ji_file`
        end
        cmd = `$cmd -e 0`
        success, out, err = readchomperrors(cmd)
        @test success
        @test out == ""
        # Compression on/off must not trigger the non-split .ji warning here:
        # a native output is being produced (and, when split, paired with --output-ji).
        @test !occursin("--compress-sysimage=yes is unsupported", err)
        if isfile(o_file)
            @test isfile(ji_file) == split
            Base.Linking.link_image(o_file, so_file)
            @test readchomp(`$(Base.julia_cmd()) -t1,0 -J $so_file -E 'hasmethod(sort, (Vector{Int},), (:dims,))'`) == "true"
        end
    end
end
=#

# The .ji of a split image has the full name of the library with ".ji" appended.
let so_file = unsafe_string(Base.JLOptions().image_file), ji_file = so_file * ".ji"
    if isfile(ji_file)
        @testset "split system image .ji lookup" begin
            mktempdir() do dir
                dir = realpath(dir)
                so = joinpath(dir, "sys.v1." * Libdl.dlext)
                cp(so_file, so)
                cmd = `$(Base.julia_cmd()) -J $so --startup-file=no -e 'print(1+1)'`
                # the name with the extension replaced is not used
                cp(ji_file, joinpath(dir, "sys.ji"))
                success, out, err = readchomperrors(cmd)
                @test !success
                @test occursin("heap image (.ji) of the system image is missing", err)
                @test occursin(so * ".ji", err)
                cp(ji_file, so * ".ji")
                @test readchomp(cmd) == "2"
                if !Sys.iswindows()
                    # a symlink uses the .ji of the library it points to
                    link = joinpath(mkdir(joinpath(dir, "link")), "sys." * Libdl.dlext)
                    symlink(so, link)
                    @test readchomp(`$(Base.julia_cmd()) -J $link --startup-file=no -e 'print(1+1)'`) == "2"
                end
                # a .ji that was not built with the library is not loaded
                bytes = read(ji_file)
                bytes[fieldoffset(Base.JIHeader, Base.fieldindex(Base.JIHeader, :checksum)) + 1] ⊻= 0x01
                write(so * ".ji", bytes)
                success, out, err = readchomperrors(cmd)
                @test !success
                @test occursin("was not compiled for use with it", err)
            end
        end
    end
end

# Precompile and load a package, exercising the split pkgimage layout
# (--pkgimages=yes: native code goes into the ocachefile, the heap stays in the
# .ji) and the plain serialized .ji (--pkgimages=no), with --compress-sysimage
# (which precompile workers inherit through julia_cmd) on and off in each.
# Compression requires the split layout, so with --pkgimages=no the worker must
# warn and emit an uncompressed heap. A package with no code gets no ocachefile.
@testset "pkgimage: native=$native code=$code compress=$compress" for (native, code) in ((true, true), (true, false), (false, false)), compress in (true, false)
    mktempdir() do dir
        pkgdir = joinpath(dir, "CompressMe")
        mkpath(joinpath(pkgdir, "src"))
        write(joinpath(pkgdir, "Project.toml"),
            """
            name = "CompressMe"
            uuid = "d1cd1848-32b7-4b19-a4d5-11c4de8b4381"
            version = "0.1.0"
            """)
        write(joinpath(pkgdir, "src", "CompressMe.jl"),
            """
            module CompressMe
            f() = 42
            $(code ? "precompile(f, ())" : "")
            end
            """)
        cmd = addenv(`$(Base.julia_cmd()) --pkgimages=$(native ? "yes" : "no")
                      --compress-sysimage=$(compress ? "yes" : "no")
                      --startup-file=no -E 'using CompressMe; CompressMe.f()'`,
                     "JULIA_DEPOT_PATH" => joinpath(dir, "depot"),
                     "JULIA_LOAD_PATH" => join((dir, "@stdlib"), Sys.iswindows() ? ";" : ":"))
        success, out, err = readchomperrors(cmd)
        @test success
        @test out == "42"
        @test occursin("--compress-sysimage=yes is unsupported", err) == (compress && !native)

        compiled = joinpath(dir, "depot", "compiled", "v$(VERSION.major).$(VERSION.minor)", "CompressMe")
        ji_file = only(filter(endswith(".ji"), readdir(compiled; join=true)))
        @test isfile(Base.ocachefile_from_cachefile(ji_file)) == (native && code)

        # The heap payload in the .ji must be zstd-compressed exactly when a
        # compressed split pkgimage with code was requested.
        open(ji_file) do io
            h = Base.read_cache_header(io)
            @test h !== nothing
            @test (h.flags & Base.JI_FLAG_SPLIT != 0) == (native && code)
            # the CPU target is recorded with --pkgimages=yes, even without code
            clone_targets = Base._parse_cache_header(io, ji_file)[6]
            @test isempty(clone_targets) == !native
            seek(io, h.payload_start)
            zstd_magic = UInt8[0x28, 0xb5, 0x2f, 0xfd]
            @test (read(io, 4) == zstd_magic) == (native && code && compress)
        end

        # Load again in a fresh process from the existing cache, without
        # recompiling (which would rewrite the .ji, e.g. with a new build_id).
        cache_bytes = read(ji_file)
        success, out, err = readchomperrors(cmd)
        @test success
        @test out == "42"
        @test read(ji_file) == cache_bytes
    end
end

# https://github.com/JuliaLang/julia/issues/58229 Recursion in jitlinking with inline=no
# Compiling a single entry point whose inferred call graph contains thousands of
# CodeInstances used to overflow the stack in the JIT linker's recursive task
# dispatcher (threshold ~4k with an 8MB stack); `--inline=no` keeps every callee as a
# separately-linked function so they all land in one lookup batch.
let n = 6000
    code = """
    f(x, ::Val{i}) where {i} = x + i
    @eval g(x) = +(\$((:(f(x, Val(\$i))) for i in 1:$n)...))
    print(g(1))
    """
    @test test_read_success(`$(Base.julia_cmd()) --startup-file=no --inline=no -e $code`) == string(sum(1:n) + n)
end

# https://github.com/JuliaLang/julia/issues/59103
@test test_read_success(addenv(`$(Base.julia_cmd()) -g2 -e 'println("done")'`, "ENABLE_GDBLISTENER" => "1")) == "done"

# https://github.com/JuliaLang/julia/issues/33480 The error for a thread that cannot be created
# at startup should give the reason, and startup should not hang.
if Sys.islinux() && Sys.WORD_SIZE == 64 &&
        !haskey(Base.BinaryPlatforms.tags(Base.BinaryPlatforms.HostPlatform()), "sanitize")
    @testset "thread creation fails at startup: $limits" for limits in (
            # a stack of 1 PiB does not fit into the address space
            "ulimit -S -s 1099511627776",
            # room for one stack of 8 GiB, but not for two. The rest has to be enough for the
            # threads that did start, or they may fail first.
            "ulimit -S -s 8388608 && ulimit -S -v 14680064")
        # other GCs may reserve more address space than that
        Base.USING_STOCK_GC || !occursin("-v", limits) || continue
        success(`sh -c $limits`) || continue # over the hard limit
        script = limits * raw""" && exec "$@" """
        cmd = `sh -c $script sh $(Base.julia_cmd()) --startup-file=no --threads=4 -e 0`
        errp = PipeBuffer()
        p = run(pipeline(ignorestatus(cmd), stderr=errp), wait=false)
        t = Timer(_ -> kill(p, Base.SIGKILL), 120)
        wait(p)
        close(t)
        err = read(errp, String)
        @test !Base.process_signaled(p) && p.exitcode == 1
        @test startswith(err, "ERROR: Could not create a thread for ")
        @test occursin("`ulimit -s`, now ", err)
    end
end
