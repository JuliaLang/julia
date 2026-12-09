# This file is a part of Julia. License is MIT: https://julialang.org/license

include("testenv.jl")

# Stdlib pkgimages for `--check-bounds=yes` are not bundled by default. Build any missing
# ones for this process and the workers up front, before loading any stdlib, instead of
# having every process that loads one wait for it to be built.
let project = mktempdir(),
    script = "Base.Precompilation.precompilepkgs(; strict=true)",
    load_path = "JULIA_LOAD_PATH" => join(["@", "@stdlib"], Sys.iswindows() ? ';' : ':')
    stdlibs = [name => Base.parsed_toml(joinpath(Sys.STDLIB, name, "Project.toml"))["uuid"]
               for name in readdir(Sys.STDLIB) if isfile(joinpath(Sys.STDLIB, name, "Project.toml"))]
    write(joinpath(project, "Project.toml"), "[deps]\n",
          (string(name, " = \"", uuid, "\"\n") for (name, uuid) in stdlibs)...)
    run(addenv(`$(Base.julia_cmd()) --startup-file=no --project=$project -e $script`, load_path))
    run(addenv(`$test_exename $test_exeflags --project=$project -e $script`, load_path))
end

using Test
using Distributed
using Dates: Dates
using Printf: @sprintf
using StyledStrings: @styled_str
using Base: Experimental
using Base.ScopedValues

include("choosetests.jl")
include("buildkitetestjson.jl")

const longrunning_delay = parse(Int, get(ENV, "JULIA_TEST_LONGRUNNING_DELAY", "45")) * 60 # minutes
const longrunning_interval = parse(Int, get(ENV, "JULIA_TEST_LONGRUNNING_INTERVAL", "15")) * 60 # minutes

const prefix_name_width = 15
# Width of the widest worker id, set once the worker count is known so that one- and
# two-digit workers line up.
const prefix_id_width = Ref(1)

# Label for a line of test output, e.g. `" LinearAlg…  (3): "`. Names and ids are padded so
# that the output of the different workers lines up.
function output_prefix(name::AbstractString, id::Integer)
    short = textwidth(name) <= prefix_name_width ? name : first(name, prefix_name_width - 1) * "…"
    short = rpad(short, prefix_name_width)
    at = lpad("($id)", prefix_id_width[] + 2)
    return styled"{bright_black: $short $at: }"
end

# Prefix of each worker (worker id => prefix), updated as it picks up tests. Building a
# prefix costs more than printing the line it labels, so it is not done per line; the lock
# guards the map against the per-worker output tasks that read it.
const worker_prefixes = Dict{Int, Base.AnnotatedString{String}}()
const worker_prefixes_lock = ReentrantLock()

# Label each line of worker output with the test it came from; `Distributed` still does the
# printing. This must be installed before any worker is added, as `Distributed` calls it
# from a task it starts per worker, which cannot call a function defined after it started.
Distributed.worker_output_hook[] = (ident, line) -> begin
    id = parse(Int, ident)
    # a worker between tests has no test to name, but its id still identifies it
    prefix = @lock worker_prefixes_lock get!(() -> output_prefix("", id), worker_prefixes, id)
    return Base.annotatedstring(prefix, line)
end

(; tests, net_on, exit_on_error, use_revise, buildroot, seed, shuffle) = choosetests(ARGS)
tests = unique(tests)

if Sys.islinux()
    const SYS_rrcall_check_presence = 1008
    global running_under_rr() = 0 == ccall(:syscall, Int,
        (Int, Int, Int, Int, Int, Int, Int),
        SYS_rrcall_check_presence, 0, 0, 0, 0, 0, 0)
else
    global running_under_rr() = false
end

# Distributed gives a removed worker 15 s to exit before it signals it, and SIGKILLs it
# after 36 s. Wait longer, so that a worker that is slow to exit gets killed instead of
# failing the whole test run.
const rmwait_timeout = running_under_rr() ? 300 : 60

ENV["JULIA_TEST_BUILDROOT"] = buildroot
if use_revise
    # First put this at the top of the DEPOT PATH to install revise if necessary.
    # Once it's loaded, we swizzle it to the end, to avoid confusing any tests.
    pushfirst!(DEPOT_PATH, joinpath(buildroot, "deps", "jlutilities", "depot"))
    using Pkg
    Pkg.activate(joinpath(@__DIR__, "..", "deps", "jlutilities", "revise"))
    Pkg.instantiate()
    using Revise
    push!(DEPOT_PATH, popfirst!(DEPOT_PATH))
    # Remote-eval the following to initialize Revise in workers
    const revise_init_expr = quote
        ENV["JULIA_REVISE_WORKER_ONLY"] = "1"
        using Revise
        const STDLIBS = $STDLIBS
        revise_trackall()
    end
end

if isempty(tests)
    println("No tests selected. Exiting.")
    exit()
end

# Check all test files exist
isfiles = isfile.(test_path.(tests) .* ".jl")
if !all(isfiles)
    error("did not find test files for the following tests: ",
          join(tests[.!(isfiles)], ", "))
end

const node1_tests = String[]
function move_to_node1(t)
    if t in tests
        splice!(tests, findfirst(isequal(t), tests))
        push!(node1_tests, t)
    end
    nothing
end

# These add worker processes, which only node 1 can do
move_to_node1("precompile_distributed")
move_to_node1("SharedArrays")
move_to_node1("Distributed")
if Sys.WORD_SIZE == 32
    # On 32-bit workers that have used a lot of memory, `@threadcall` fails to allocate
    # signal stacks (`ccall`) and allocations fail (`gc`)
    move_to_node1("ccall")
    move_to_node1("gc")
end

# These leave state behind on their worker (`Pkg`: purged temporary files that other
# stdlibs cached the paths of, `precompile`: packages loaded and methods added to Base,
# `threads`: exited adopted threads, `SparseArrays`/`SuiteSparse`: methods added to Base
# functions like `hvcat`), which breaks later tests on the same worker, so the worker is
# replaced once they finish. Without workers they run after all other tests instead, in
# this order (see below)
const recycle_worker_tests = ["Pkg", "precompile", "threads", "SparseArrays", "SuiteSparse"]

# Start the longest tests first, so that they don't end up running alone at the end while
# the other workers sit idle. Roughly in decreasing order of their duration on CI (Linux,
# macOS and Windows, October 2026); tests that are not listed keep their order and run
# after these. A package name also covers its test groups.
const longest_tests = [
    "Pkg", "LinearAlgebra", "SparseArrays", "threads", "cmdlineargs", "subarray",
    "compileall", "Compiler/AbstractInterpreter", "precompile", "jit",
    "loading", "arrayops", "JuliaLowering", "bitarray", "sorting",
    "Random", "abstractarray", "iterators", "core", "ranges", "LibGit2/libgit2",
    "FileWatching", "atomics", "math", "rounding", "apint", "JuliaSyntax",
    "Compiler/inference", "reducedim", "numbers", "misc", "broadcast", "REPL", "Profile",
    "rational", "cancellation", "gc", "InteractiveUtils", "sets", "ccall",
]
# `gc` takes several times longer when julia doesn't use the stock GC
Base.USING_STOCK_GC || pushfirst!(longest_tests, "gc")
function expected_rank(test)
    rank = findfirst(name -> test == name || startswith(test, name * "/"), longest_tests)
    return something(rank, length(longest_tests) + 1)
end
if shuffle === nothing
    sort!(tests; by=expected_rank) # stable, so unlisted tests keep their order
else
    # Run the tests in a random order instead, to find tests that depend on the state
    # other tests leave behind. Only a single worker runs them in exactly this order: with
    # more, which worker picks up which test also depends on timing.
    Random.shuffle!(Random.Xoshiro(shuffle), tests)
    println("Shuffling the tests with `--shuffle=0x$(string(shuffle, base = 16))`.")
end

# `ambiguous` must be the first test on its worker, as methods defined by other tests can
# make Base methods ambiguous
if "ambiguous" in tests
    splice!(tests, findfirst(isequal("ambiguous"), tests))
    pushfirst!(tests, "ambiguous")
end

import LinearAlgebra
cd(@__DIR__) do
    # `net_on` implies that we have access to the loopback interface which is
    # necessary for Distributed multi-processing. There are some test
    # environments that do not allow access to loopback, so we must disable
    # addprocs when `net_on` is false. Note that there exist build environments,
    # including Nix, where `net_on` is false but we still have access to the
    # loopback interface. It would be great to make this check more specific to
    # identify those situations somehow. See
    #   * https://github.com/JuliaLang/julia/issues/6722
    #   * https://github.com/JuliaLang/julia/pull/29384
    #   * https://github.com/JuliaLang/julia/pull/40348
    # If the `JULIA_TEST_USE_MULTIPLE_WORKERS` environment variable is set to `true`, we use
    # worker processes regardless of the value of `net_on`. If it is set to `false`, we do
    # not use them and run all tests in this process, e.g. to run a test under a debugger.
    # Otherwise, we use worker processes if and only if `net_on` is true.
    use_workers = Base.get_bool_env("JULIA_TEST_USE_MULTIPLE_WORKERS", net_on; throw=true)
    # Workers whose RSS exceeds this are replaced. Without workers nothing can replace
    # this process, so there is no limit unless one is requested.
    # The limit is a `UInt64` so that it does not overflow on 32-bit builds.
    MiB = UInt64(2)^20
    max_worker_rss = if haskey(ENV, "JULIA_TEST_MAXRSS_MB")
        parse(UInt64, ENV["JULIA_TEST_MAXRSS_MB"]) * MiB
    elseif !use_workers
        typemax(UInt64)
    else
        MiB * if Sys.WORD_SIZE == 64
            3800
        else # 32-bit builds
            1536
        end
    end
    # Number of workers that run tests. A serial run still uses one worker, so that this
    # process only coordinates and the worker can be replaced (see `max_worker_rss` and
    # `recycle_worker_tests`). If workers are not allowed, or if all tests only run on
    # node 1, no workers are added and the tests run in this process.
    n = 0
    if use_workers
        n = min(Sys.EFFECTIVE_CPU_THREADS, length(tests))
        n > 0 && addprocs_with_testenv(n)
        LinearAlgebra.BLAS.set_num_threads(1)
    else
        # Without workers, nothing can replace the process that the tests in
        # `recycle_worker_tests` leave state behind in, so run them after all other tests
        foreach(move_to_node1, recycle_worker_tests)
    end
    prefix_id_width[] = ndigits(n + 1) # worker ids start at 2, so `n + 1` is the widest
    skipped = 0

    @everywhere include("testdefs.jl")

    if use_revise
        @invokelatest revise_trackall()
        Distributed.remotecall_eval(Main, workers(), revise_init_expr)
    end

    function disk_sizes(path...)
        try
            d = diskstat(path...)
            return Base.format_bytes(d.total), Base.format_bytes(d.available)
        catch err
            err isa Base.IOError || rethrow()
            return "(unavailable)", "(unavailable)"
        end
    end
    disk_total, disk_available = disk_sizes()
    tmp_total, tmp_available = disk_sizes(tempdir())
    println("""
        Running parallel tests with:
          gethostname() = $(Libc.gethostname())
          BUILDKITE_AGENT_NAME = $(get(ENV, "BUILDKITE_AGENT_NAME", "(not set)"))
          getpid() = $(getpid())
          nworkers() = $(nworkers())
          nthreads(:interactive) = $(Threads.threadpoolsize(:interactive))
          nthreads(:default) = $(Threads.threadpoolsize(:default))
          Sys.CPU_THREADS = $(Sys.CPU_THREADS)
          Sys.total_memory() = $(Base.format_bytes(Sys.total_memory()))
          Sys.free_memory() = $(Base.format_bytes(Sys.free_memory()))
          diskstat().total = $disk_total
          diskstat().available = $disk_available
          diskstat(tempdir()).total = $tmp_total
          diskstat(tempdir()).available = $tmp_available
          Sys.uptime() = $(Sys.uptime()) ($(round(Sys.uptime() / (60 * 60), digits=1)) hours)
        """)

    #pretty print the information about gc and mem usage
    testgroupheader = "Test"
    workerheader = "(Worker)"
    name_align    = maximum([textwidth(testgroupheader) + textwidth(" ") + textwidth(workerheader); map(x -> textwidth(x) + 3 + ndigits(nworkers()), tests)])
    elapsed_align = textwidth("Time (s)")
    gc_align      = textwidth("GC (s)")
    percent_align = textwidth("GC %")
    alloc_align   = textwidth("Alloc (MB)")
    rss_align     = textwidth("RSS (MB)")
    printstyled(testgroupheader, color=:white)
    printstyled(lpad(workerheader, name_align - textwidth(testgroupheader) + 1), " | ", color=:white)
    printstyled("Time (s) | GC (s) | GC % | Alloc (MB) | RSS (MB)\n", color=:white)
    results = []
    master_stdout = stdout
    print_lock = stdout isa Base.LibuvStream ? stdout.lock : ReentrantLock()
    if stderr isa Base.LibuvStream
        stderr.lock = print_lock
    end

    function print_testworker_stats(test, wrkr, resp)
        @nospecialize resp
        lock(print_lock)
        try
            printstyled(master_stdout, test, color=:white)
            printstyled(master_stdout, lpad("($wrkr)", name_align - textwidth(test) + 1, " "), " | ", color=:white)
            time_str = @sprintf("%7.2f",resp[2])
            printstyled(master_stdout, lpad(time_str, elapsed_align, " "), " | ", color=:white)
            gc_str = @sprintf("%5.2f", resp[5].total_time / 10^9)
            printstyled(master_stdout, lpad(gc_str, gc_align, " "), " | ", color=:white)

            # since there may be quite a few digits in the percentage,
            # the left-padding here is less to make sure everything fits
            percent_str = @sprintf("%4.1f", 100 * resp[5].total_time / (10^9 * resp[2]))
            printstyled(master_stdout, lpad(percent_str, percent_align, " "), " | ", color=:white)
            alloc_str = @sprintf("%5.2f", resp[3] / 2^20)
            printstyled(master_stdout, lpad(alloc_str, alloc_align, " "), " | ", color=:white)
            rss_str = @sprintf("%5.2f", resp[6] / 2^20)
            printstyled(master_stdout, lpad(rss_str, rss_align, " "), "\n", color=:white)
        finally
            unlock(print_lock)
        end
        nothing
    end

    global print_testworker_started = (name, wrkr)->begin
        pid = running_under_rr() ? remotecall_fetch(getpid, wrkr) : 0
        at = lpad("($wrkr)", name_align - textwidth(name) + 1, " ")
        lock(print_lock)
        try
            printstyled(master_stdout, name, at, " |", " "^elapsed_align, color=:white)
            printstyled(master_stdout, "started at $(Dates.now())",
                    (pid > 0 ? " on pid $pid" : ""),
                    "\n", color=:light_black)
        finally
            unlock(print_lock)
        end
        nothing
    end

    function print_testworker_errored(name, wrkr, @nospecialize(e))
        lock(print_lock)
        try
            printstyled(master_stdout, name, color=:red)
            printstyled(master_stdout, lpad("($wrkr)", name_align - textwidth(name) + 1, " "), " |",
                " "^elapsed_align, " failed at $(Dates.now())\n", color=:red)
            if isa(e, Test.TestSetException)
                for t in e.errors_and_fails
                    show(master_stdout, t)
                    println(master_stdout)
                end
            elseif e !== nothing
                Base.showerror(master_stdout, e)
            end
            println(master_stdout)
        finally
            unlock(print_lock)
        end
    end


    all_tests = [tests; node1_tests]

    local stdin_monitor
    all_tasks = Task[]
    o_ts_duration = 0.0
    try
        # Monitor stdin and kill this task on ^C
        # but don't do this on Windows, because it may deadlock in the kernel
        running_tests = Dict{String, Dates.DateTime}()

        # Track timeout timers for each test
        test_timers = Dict{String, Timer}()

        # Which worker each in-flight test is running on
        running_on = Dict{String, Int}()

        Sys.iswindows() || atexit() do
            # This `atexit()` is a desperate attempt to collect .core dumps from
            # any hung test processes, if the CI test infrastructure decides to
            # tear us down due to a timeout
            isempty(running_on) && return
            stuck = Int[]
            function quit!(pid)
                if ccall(:kill, Cint, (Cint, Cint), pid, Base.SIGQUIT) == 0
                    push!(stuck, pid)
                end
            end
            # Nothing here may yield to the scheduler. `jl_exit_thread0_cb` runs
            # atexit hooks on whichever task the signal interrupted, and that
            # task is usually registered on a wait queue, which makes scheduling
            # it throw (`ConcurrencyViolationError`, see `enq_work`). So signal
            # before reporting, report through `Core.stderr` (a raw write rather
            # than `println`, which can block and yield), and sleep without
            # yielding.
            #
            # Send a `SIGQUIT` to the whole process tree of every stuck test so
            # each process produces a .core file and a stacktrace, deepest
            # first: the subprocess a test is blocked on is usually the real
            # hang, and killing a parent first can take a child down before it
            # dumps.
            for (test, wrkr) in running_on
                # A node 1 test runs in this process: signal its subprocesses,
                # never ourselves, as we still have to finish exiting. The
                # workers are all gone by then, so they cannot be in our subtree.
                ospid = wrkr == 1 ? getpid() : get(worker_ospids, wrkr, nothing)
                if ospid === nothing
                    Core.print(Core.stderr, "Test $test is still running on worker $wrkr at teardown, but no pid was recorded for it; cannot core-dump it.\n")
                    continue
                end
                subtree = reverse!(descendant_pids(ospid))
                if wrkr == 1 && isempty(subtree)
                    # Nothing to signal: a node 1 test runs in this process, and we must
                    # not signal ourselves. Report it rather than bailing silently
                    Core.print(Core.stderr, "Test $test is still running on worker 1 (pid $ospid) at teardown, but it has no live subprocesses; nothing to core-dump.\n")
                    continue
                end
                foreach(quit!, subtree)
                wrkr == 1 || quit!(ospid)
                target = (wrkr == 1 ? "" : "it and ") * "its $(length(subtree)) subprocess(es)"
                Core.print(Core.stderr, "Test $test is still running on worker $wrkr (pid $ospid) at teardown; sending SIGQUIT to $target for core dumps.\n")
            end
            # A signalled process is a zombie until its parent reaps it, and
            # `kill(pid, 0)` still succeeds for a zombie. Reaping cannot happen
            # while we are in here, so check the process state directly: a
            # zombie has finished dumping and must count as done, otherwise this
            # loop always waits out the full deadline below.
            function alive(pid)
                if Sys.islinux()
                    stat = try
                        read("/proc/$pid/stat", String)
                    catch
                        return false    # already gone
                    end
                    # state is the field after the parenthesised comm
                    state = split(stat[something(findlast(')', stat), 0)+1:end])[1]
                    return state != "Z"
                end
                # Elsewhere, signal 0 cannot tell a zombie from a live process,
                # so the loop may wait out its deadline as it did before.
                return ccall(:kill, Cint, (Cint, Cint), pid, 0) == 0
            end
            # This must stay comfortably below the watchdog's post-SIGTERM
            # escalation timeout (JL_KILL_TIMEOUT) so that we exit before it
            # escalates.
            deadline = time() + 300
            # A wedged process can swallow the SIGQUIT above without dumping,
            # so re-signal anything still alive: a repeat SIGQUIT forces a
            # kernel core dump, and SIGABRT covers processes that ignore
            # SIGQUIT entirely.
            SIGABRT = 6 # !windows
            resignal = [(30, Base.SIGQUIT), (60, SIGABRT), (90, SIGABRT)]
            start = time()
            while time() < deadline && any(alive, stuck)
                Libc.systemsleep(1)
                if !isempty(resignal) && time() - start >= resignal[1][1]
                    (after, sig) = popfirst!(resignal)
                    for pid in stuck
                        alive(pid) || continue
                        ccall(:kill, Cint, (Cint, Cint), pid, sig) == 0 || continue
                        Core.print(Core.stderr, "Process $pid has not dumped core $(after)s after SIGQUIT; re-signalling with signal $sig to force a dump.\n")
                    end
                end
            end
        end

        if !Sys.iswindows() && isa(stdin, Base.TTY)
            t = current_task()
            stdin_monitor = @async begin
                trylock(stdin.raw_lock) || return
                term = Base.Terminals.TTYTerminal("xterm", stdin, stdout, stderr)
                try
                    Base.Terminals.raw!(term, true)
                    while true
                        c = read(term, Char)
                        if c == '\x3'
                            Base.throwto(t, InterruptException())
                            break
                        elseif c == '?'
                            println("Currently running: ")
                            tests = sort(collect(running_tests), by=x->x[2])
                            foreach(tests) do (test, date)
                                println(test, " (running for ", round(Dates.now()-date, Dates.Minute), ")")
                            end
                        end
                    end
                catch e
                    isa(e, InterruptException) || rethrow()
                finally
                    Base.Terminals.raw!(term, false)
                    unlock(stdin.raw_lock)
                end
            end
            Base.errormonitor(stdin_monitor)
        end
        o_ts_duration = @elapsed Experimental.@sync begin
            for p in workers()
                @async begin
                    push!(all_tasks, current_task())
                    while length(tests) > 0
                        test = popfirst!(tests)
                        running_tests[test] = Dates.now()
                        wrkr = p
                        running_on[test] = wrkr
                        @lock worker_prefixes_lock (worker_prefixes[wrkr] = output_prefix(test, wrkr))

                        # Create a timer for this test to report long-running status
                        test_timers[test] = Timer(longrunning_delay, interval=longrunning_interval) do timer
                            if haskey(running_tests, test)  # Check test is still running
                                start_time = running_tests[test]
                                elapsed = Dates.now() - start_time
                                elapsed_minutes = elapsed.value ÷ (1000 * 60)

                                elapsed_str = if elapsed_minutes >= 60
                                    hours, mins = divrem(elapsed_minutes, 60)
                                    "$(hours)h $(mins)m"
                                else
                                    "$(elapsed_minutes)m"
                                end

                                @lock print_lock begin
                                    printstyled(master_stdout, test, color=:white)
                                    printstyled(master_stdout, lpad("($(wrkr))", name_align - textwidth(test) + 1, " "), " | ", color=:white)
                                    # Calculate total width of data columns: "Time (s) | GC (s) | GC % | Alloc (MB) | RSS (MB)"
                                    # This is: elapsed_align + 3 + gc_align + 3 + percent_align + 3 + alloc_align + 3 + rss_align
                                    data_width = elapsed_align + gc_align + percent_align + alloc_align + rss_align + 12  # 12 = 4 * " | "
                                    message = "has been running for $(elapsed_str)"
                                    centered_message = lpad(rpad(message, (data_width + textwidth(message)) ÷ 2), data_width)
                                    printstyled(master_stdout, centered_message, "\n", color=:light_black)
                                end
                            end
                        end
                        before = time()
                        resp, duration = try
                                r = remotecall_fetch(@Base.world(runtests, ∞), wrkr, test, test_path(test); seed=seed)
                                r, time() - before
                            catch e
                                isa(e, InterruptException) && return
                                Any[CapturedException(e, catch_backtrace())], time() - before
                            end
                        delete!(running_tests, test)
                        delete!(running_on, test)
                        @lock worker_prefixes_lock delete!(worker_prefixes, wrkr)
                        if haskey(test_timers, test)
                            close(test_timers[test])
                            delete!(test_timers, test)
                        end
                        push!(results, (test, resp, duration))
                        if length(resp) == 1
                            print_testworker_errored(test, wrkr, exit_on_error ? nothing : resp[1])
                            if exit_on_error
                                skipped = length(tests)
                                empty!(tests)
                            elseif n > 0
                                # the worker encountered some failure, recycle it
                                # so future tests get a fresh environment
                                rmprocs_with_testenv(wrkr, waitfor=rmwait_timeout)
                                p = addprocs_with_testenv(1; pool_size=n)[1]
                                remotecall_fetch(include, p, "testdefs.jl")
                                if use_revise
                                    Distributed.remotecall_eval(Main, p, revise_init_expr)
                                end
                            end
                        else
                            print_testworker_stats(test, wrkr, resp)
                            if resp[end] > max_worker_rss || test in recycle_worker_tests
                                # the worker has reached the max-rss limit or holds state
                                # left behind by the test, recycle it so future tests start
                                # with a smaller working set and a fresh environment
                                if n > 0
                                    rmprocs_with_testenv(wrkr, waitfor=rmwait_timeout)
                                    p = addprocs_with_testenv(1; pool_size=n)[1]
                                    remotecall_fetch(include, p, "testdefs.jl")
                                    if use_revise
                                        Distributed.remotecall_eval(Main, p, revise_init_expr)
                                    end
                                elseif resp[end] > max_worker_rss # testing without workers
                                    error("Halting tests. Memory limit reached : $resp > $max_worker_rss")
                                end
                            end
                       end
                    end
                    if p != 1
                        # Free up memory =)
                        rmprocs_with_testenv(p, waitfor=rmwait_timeout)
                    end
                end
            end
        end

        n > 0 && length(node1_tests) > 1 && print("\nExecuting tests that run on node 1 only:\n")
        for t in node1_tests
            # As above, try to run each test
            # which must run on node 1. If
            # the test fails, catch the error,
            # and either way, append the results
            # to the overall aggregator
            isolate = true
            t == "SharedArrays" && (isolate = false)
            running_on[t] = 1
            before = time()
            resp, duration = try
                    r = @invokelatest runtests(t, test_path(t), isolate, seed=seed) # runtests is defined by the include above
                    r, time() - before
                catch e
                    isa(e, InterruptException) && rethrow()
                    Any[CapturedException(e, catch_backtrace())], time() - before
                end
            delete!(running_on, t)
            if length(resp) == 1
                print_testworker_errored(t, 1, resp[1])
            else
                print_testworker_stats(t, 1, resp)
            end
            push!(results, (t, resp, duration))
        end
    catch e
        isa(e, InterruptException) || rethrow()
        # If the test suite was merely interrupted, still print the
        # summary, which can be useful to diagnose what's going on
        foreach(task -> begin
                istaskstarted(task) || return
                istaskdone(task) && return
                try
                    schedule(task, InterruptException(); error=true)
                catch ex
                    @error "InterruptException" exception=ex,catch_backtrace()
                end
            end, all_tasks)
        foreach(wait, all_tasks)
    finally
        if @isdefined stdin_monitor
            istaskdone(stdin_monitor) || schedule(stdin_monitor, InterruptException(); error=true)
        end
        if @isdefined test_timers
            foreach(close, values(test_timers))
        end
        Distributed.worker_output_hook[] = nothing
    end

    #=
    Construct a testset on the master node which will hold results from all the
    test files run on workers and on node1. The loop goes through the results,
    inserting them as children of the overall testset if they are testsets,
    handling errors otherwise.

    Since the workers don't return information about passing/broken tests, only
    errors or failures, those Result types get passed `nothing` for their test
    expressions (and expected/received result in the case of Broken).

    If a test failed, returning a `RemoteException`, the error is displayed and
    the overall testset has a child testset inserted, with the (empty) Passes
    and Brokens from the worker and the full information about all errors and
    failures encountered running the tests. This information will be displayed
    as a summary at the end of the test run.

    If a test failed, returning an `Exception` that is not a `RemoteException`,
    it is likely the julia process running the test has encountered some kind
    of internal error, such as a segfault.  The entire testset is marked as
    Errored, and execution continues until the summary at the end of the test
    run, where the test file is printed out as the "failed expression".
    =#
    @with Test.TESTSET_PRINT_ENABLE=>false begin
        o_ts = Test.DefaultTestSet("Overall")
        @atomic o_ts.time_end = o_ts.time_start + o_ts_duration # manually populate the timing
        BuildkiteTestJSON.write_testset_json_files(@__DIR__, o_ts)
        Test.@with_testset o_ts begin
            completed_tests = Set{String}()
            for (testname, (resp,), duration) in results
                push!(completed_tests, testname)
                if isa(resp, Test.DefaultTestSet)
                    @atomic resp.time_end = resp.time_start + duration
                    Test.@with_testset resp begin
                        Test.record(o_ts, resp)
                    end
                elseif isa(resp, Test.TestSetException)
                    fake = Test.DefaultTestSet(testname)
                    @atomic fake.time_end = fake.time_start + duration
                    for i in 1:resp.pass
                        Test.record(fake, Test.Pass(:test, nothing, nothing, nothing, LineNumberNode(@__LINE__, @__FILE__)))
                    end
                    for i in 1:resp.broken
                        Test.record(fake, Test.Broken(:test, nothing))
                    end
                    for t in resp.errors_and_fails
                        Test.record(fake, t)
                    end
                    Test.@with_testset fake begin
                        Test.record(o_ts, fake)
                    end
                else
                    if !isa(resp, Exception)
                        resp = ErrorException(string("Unknown result type : ", typeof(resp)))
                    end
                    # If this test raised an exception that is not a remote testset exception,
                    # i.e. not a RemoteException capturing a TestSetException that means
                    # the test runner itself had some problem, so we may have hit a segfault,
                    # deserialization errors or something similar.  Record this testset as Errored.
                    fake = Test.DefaultTestSet(testname)
                    @atomic fake.time_end = fake.time_start + duration
                    Test.record(fake, Test.Error(:nontest_error, testname, nothing, Base.ExceptionStack(NamedTuple[(;exception = resp, backtrace = Union{Ptr{Nothing},Base.InterpreterIP}[])]), LineNumberNode(1), nothing))
                    Test.@with_testset fake begin
                        Test.record(o_ts, fake)
                    end
                end
            end
            for test in all_tests
                (test in completed_tests) && continue
                fake = Test.DefaultTestSet(test)
                Test.record(fake, Test.Error(:test_interrupted, test, nothing, Base.ExceptionStack(NamedTuple[(;exception = "skipped", backtrace = Union{Ptr{Nothing},Base.InterpreterIP}[])]), LineNumberNode(1), nothing))
                Test.@with_testset fake begin
                    Test.record(o_ts, fake)
                end
            end
        end
    end

    println()
    # o_ts.verbose = true # set to true to show all timings when successful
    Test.print_test_results(o_ts, 1)
    if !Test.anynonpass(o_ts)
        printstyled("    SUCCESS\n"; bold=true, color=:green)
    else
        printstyled("    FAILURE\n\n"; bold=true, color=:red)
        skipped > 0 &&
            println("$skipped test", skipped > 1 ? "s were" : " was", " skipped due to failure.")
        println("The global RNG seed was 0x$(string(seed, base = 16)).")
        shuffle === nothing || println("The tests were shuffled with `--shuffle=0x$(string(shuffle, base = 16))`; ",
                                       "run with `JULIA_CPU_THREADS=1` to run them in exactly this order",
                                       ", and set a high `JULIA_TEST_MAXRSS_MB` to prevent worker recycling.")
        println()
        Test.print_test_errors(o_ts)
        throw(Test.FallbackTestSetException("Test run finished with errors"))
    end
end
