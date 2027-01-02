# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test, Profile, Serialization, Logging
using Base.StackTraces: StackFrame

function with_output_on_failure(f)
    mktemp() do _, child_stderr
        try
            return f(child_stderr)
        catch
            seekstart(child_stderr)
            write(stderr, read(child_stderr))
            rethrow()
        end
    end
end

@test isempty(Test.detect_closure_boxes(Profile))

@test_throws "The profiling data buffer is not initialized. A profile has not been requested this session." Profile.print()

Profile.clear()
Profile.init()

let iobuf = IOBuffer()
    for fmt in (:tree, :flat)
        Test.@test_logs (:warn, r"^There were no samples collected\.") Profile.print(iobuf, format=fmt, C=true)
        Test.@test_logs (:warn, r"^There were no samples collected\.") Profile.print(iobuf, Profile.add_fake_meta([0x0000000000000001, 0x0000000000000000]), Dict(0x0000000000000001 => [Base.StackTraces.UNKNOWN]), format=fmt, C=false)
    end
end

# Burn CPU time in Julia code rather than in `time_ns`. Most of a tight `time_ns` loop is
# spent inside the kernel's vDSO `clock_gettime`, and on some kernels (e.g. Ubuntu's arm64
# builds) libunwind cannot unwind out of that function. Samples taken there then carry no
# Julia frames at all, and if every sample lands there the printing tests below see an
# empty profile. The iteration count is hidden from inference so the call cannot be
# constant-folded, and the result is kept alive with `donotdelete` so the loop cannot
# be optimized away.
@noinline function spin(n)
    s = zero(UInt)
    for i in 1:n
        s = s ⊻ (UInt(i) + (s << 1))
    end
    return s
end

@noinline function busywait(t, n_tries)
    iter = 0
    init_data = Profile.len_data()
    while iter < n_tries && Profile.len_data() == init_data
        iter += 1
        tend = time_ns() + 1e9 * t
        while time_ns() < tend
            Base.donotdelete(spin(Base.compilerbarrier(:const, 100_000)))
        end
    end
end

@noinline function sleeping_tasks(ch::Channel)
    for _ in 1:100
        Threads.@spawn take!(ch)
    end
    sleep(10)
end

function test_profile()
    let r = Profile.retrieve()
        mktemp() do path, io
            serialize(io, r)
            close(io)
            open(path) do io
                @test isa(deserialize(io), Tuple{Vector{UInt},Dict{UInt64,Vector{Base.StackTraces.StackFrame}}})
            end
        end
    end
end

function test_has_task_profiler_sample_in_buffer()
    let r = Profile.retrieve()
        mktemp() do path, io
            serialize(io, r)
            close(io)
            open(path) do io
                all = deserialize(io)
                data = all[1]
                startframe = length(data)
                for i in startframe:-1:1
                    (startframe - 1) >= i >= (startframe - (Profile.nmeta + 1)) && continue # skip metadata (it's read ahead below) and extra block end NULL IP
                    if Profile.is_block_end(data, i)
                        thread_sleeping_state = data[i - Profile.META_OFFSET_SLEEPSTATE]
                        @test thread_sleeping_state == 0x3
                    end
                end
            end
        end
    end
end

busywait(0, 0) # compile

@profile_walltime busywait(1, 20)
test_profile()

Profile.clear()

ch = Channel(1)
@profile_walltime sleeping_tasks(ch)
test_profile()
close(ch)
test_has_task_profiler_sample_in_buffer()

@testset "Profile.print() groupby options on a task profile" begin
    rawdata, lidict = Profile.retrieve()
    # the task profiler records -1 as the thread id of a task that isn't running on one,
    # which the grouped report has to tolerate. Such a sample isn't guaranteed to occur
    # naturally (#62575), so mark one that way.
    data = copy(rawdata)
    block_end = findfirst(i -> Profile.is_block_end(data, i), eachindex(data))
    @test block_end !== nothing
    data[block_end - Profile.META_OFFSET_THREADID] = reinterpret(UInt, -1)
    iobuf = IOBuffer()
    with_logger(NullLogger()) do
        @testset for format in [:flat, :tree]
            @testset for groupby in Any[:none, :thread, :task, [:thread, :task], [:task, :thread]]
                Profile.print(iobuf, data, lidict; groupby, format)
                @test !isempty(String(take!(iobuf)))
            end
        end
    end
end

@testset "task profiling after an adopted thread exits" begin
    # an exited adopted thread leaves its ptls behind with a NULL root task
    script = """
        using Profile
        function run_foreign_thread()
            tid = Ref{UInt}(0)
            cf = @cfunction(p -> (Threads.threadid(); nothing), Cvoid, (Ptr{Cvoid},))
            err = @ccall uv_thread_create(tid::Ptr{UInt}, cf::Ptr{Cvoid}, C_NULL::Ptr{Cvoid})::Cint
            err == 0 || Base.uv_error("uv_thread_create", err)
            gc_state = @ccall jl_gc_safe_enter()::Int8
            err = @ccall uv_thread_join(tid::Ptr{UInt})::Cint
            @ccall jl_gc_safe_leave(gc_state::Int8)::Cvoid
            err == 0 || Base.uv_error("uv_thread_join", err)
        end
        run_foreign_thread()
        @assert current_task() in @ccall jl_live_tasks()::Vector{Any}
        @profile_walltime sum(sin, 1:10^7)
        print("done")
        """
    @test read(`$(Base.julia_cmd()) --startup-file=no -e $script`, String) == "done"
end

Profile.clear()

@profile busywait(1, 20)
test_profile()

# test printing options
for options in ((format=:tree, C=true),
                (format=:tree, maxdepth=2),
                (format=:flat, C=true),
                (),
                (format=:flat, sortedby=:count),
                (format=:tree, recur=:flat),
               )
    iobuf = IOBuffer()
    Profile.print(iobuf; options...)
    str = String(take!(iobuf))
    @test !isempty(str)
    file, _ = mktemp()
    Profile.print(file; options...)
    @test filesize(file) > 0
end

@testset "Profile.print() groupby options" begin
    iobuf = IOBuffer()
    with_logger(NullLogger()) do
        @testset for format in [:flat, :tree]
            @testset for threads in Any[1:typemax(Int), 1, 1:1, 1:2, [1,2]]
                @testset for groupby in Any[:none, :thread, :task, [:thread, :task], [:task, :thread]]
                    Profile.print(iobuf; groupby, threads, format)
                    @test !isempty(String(take!(iobuf)))
                end
            end
        end
    end
end

@testset "printing and callers regressions" begin
    iobuf = IOBuffer()
    # synthetic single-sample profile on thread 1, so group contents are deterministic
    fake_data = Profile.add_fake_meta(UInt64[1, 0])
    fake_lidict = Dict{UInt64,Vector{StackFrame}}(UInt64(1) => [StackFrame(:f1, :file1, 1, nothing, false, false, 0)])
    if !Sys.iswindows() # avoid the multi-thread-profiling-unsupported warning
        # no "no samples" warning when every group has samples
        @test_logs min_level=Logging.Warn Profile.print(iobuf, fake_data, fake_lidict, groupby = :thread)
    end
    # a threads filter that matches no samples must be honored under groupby=:task
    @test_logs (:warn, r"There were no samples collected in one or more groups") match_mode=:any begin
        Profile.print(iobuf, fake_data, fake_lidict, groupby = :task, threads = 999:1000)
    end
    @test_throws ArgumentError Profile.print(iobuf, groupby = :bogus)
    # callers must accept default (metadata-bearing) profile data
    @test Profile.callers("busywait") isa Vector
    let (data, lidict) = Profile.retrieve()
        @test Profile.callers("busywait", data, lidict) isa Vector
        @test Profile.callers(busywait, data, lidict) isa Vector
    end
    # data saved on a host with a different word size is accepted (`UInt` there may
    # not be `UInt` here), rather than hitting a MethodError
    @test Profile.getdict(UInt32[1, 0]) isa Profile.LineInfoDict
    @test Profile.getdict(UInt64[1, 0]) isa Profile.LineInfoDict
end

@testset "printing a synthetic profile" begin
    sf(func, file, line; from_c = false) = StackFrame(func, Symbol(file), line, nothing, from_c, false, UInt64(0))
    lidict = Dict{UInt64,Vector{StackFrame}}(
        0x1001 => [sf(:f1, "/a/file1.jl", 1)], 0x1002 => [sf(:f2, "/a/file2.jl", 2)],
        0x1003 => [sf(:f3, "/a/file3.jl", 3)], 0x1004 => [sf(:cfun, "libc.c", 0; from_c = true)])
    # Each sample lists its frames innermost first. As call chains they are
    # f3 > f2 > f1, f3 > f2 > f1 > f2 > f1 and f3 > f1 > cfun.
    data = Profile.add_fake_meta(UInt64[0x1001, 0x1002, 0x1003, 0,
                                        0x1001, 0x1002, 0x1001, 0x1002, 0x1003, 0,
                                        0x1004, 0x1001, 0x1003, 0])
    function printed(; kwargs...)
        io = IOBuffer()
        Profile.print(IOContext(io, :displaysize => (50, 120)), data, lidict; kwargs...)
        lines = split(String(take!(io)), '\n')
        return lines[3:something(findfirst(startswith("Total snapshots"), lines)) - 1]
    end
    @test printed(format = :tree, recur = :flat) == [
        " ╎3 /a/file3.jl:3  f3",
        "1╎ 1 /a/file1.jl:1  f1",
        " ╎ 2 /a/file2.jl:2  f2",
        "2╎  2 /a/file1.jl:1  f1"]
    # children are sorted by count, smallest first
    @test printed(format = :tree, sortedby = :count) == [
        " ╎3 /a/file3.jl:3  f3",
        "1╎ 1 /a/file1.jl:1  f1",
        " ╎ 2 /a/file2.jl:2  f2",
        "1╎  2 /a/file1.jl:1  f1",
        " ╎   1 /a/file2.jl:2  f2",
        "1╎    1 /a/file1.jl:1  f1"]
    # f2 has no overhead of its own, so it comes before f1 here
    @test printed(format = :tree, sortedby = :overhead)[[2, end]] ==
        [" ╎ 2 /a/file2.jl:2  f2", "1╎ 1 /a/file1.jl:1  f1"]
    @test printed(format = :tree, sortedby = :flat_count) == printed(format = :tree, sortedby = :count)
    @test printed(format = :flat, sortedby = :overhead) == [
        "     3         0 /a/file3.jl     3 f3",
        "     2         0 /a/file2.jl     2 f2",
        "     3         3 /a/file1.jl     1 f1"]
    @test printed(format = :flat, C = true)[end] == "     1         1 libc.c          ? cfun"
    @test_throws "output format :bogus not recognized" printed(format = :bogus)
    # the function column takes all the width that the other columns leave
    for n in (25, 40)
        io = IOBuffer()
        func = "f"^n
        Profile.print(IOContext(io, :displaysize => (50, 80)), Profile.add_fake_meta(UInt64[1, 0]),
            Dict{UInt64,Vector{StackFrame}}(1 => [sf(Symbol(func), "f.jl", 1)]); format = :flat)
        @test occursin(func, String(take!(io)))
    end

    @test Profile.callers("f1", data, lidict; filename = "/a/file1.jl") == [(3, lidict[0x1002][1]), (1, lidict[0x1003][1])]
    @test Profile.callers("f2", data, lidict; filename = "/a/file2.jl", linerange = 1:5) == [(2, lidict[0x1003][1]), (1, lidict[0x1001][1])]
    @test isempty(Profile.callers("f2", data, lidict; filename = "/a/file2.jl", linerange = 5:9))
end

@testset "source files that cannot be accessed" begin # issue #45658
    function printed(file; format)
        lidict = Dict{UInt64,Vector{StackFrame}}(
            UInt64(1) => [StackFrame(:cfun, Symbol(file), 1, nothing, true, false, UInt64(0))])
        data = Profile.add_fake_meta(UInt64[1, 0])
        io = IOBuffer()
        Profile.print(IOContext(io, :displaysize => (50, 2000)), data, lidict; format, C = true)
        return String(take!(io))
    end
    mktempdir() do dir
        # looking up a name that is too long is an error for every user, root included
        toolong = "x"^300 * ".c"
        # a directory that may not be searched, as /root in the debug info of a C library
        denied = joinpath(mkdir(joinpath(dir, "denied")), "file.c")
        chmod(dirname(denied), 0o000)
        # a file that can be accessed, next to a Project file that may not be read
        project = joinpath(mkdir(joinpath(dir, "unreadable")), "Project.toml")
        write(project, "name = \"Unreadable\"")
        chmod(project, 0o000)
        neighbor = joinpath(dirname(project), "file.c")
        touch(neighbor)
        libname = Base.Filesystem.path_separator * toolong
        @testset for format in [:flat, :tree]
            @test occursin(toolong, printed(toolong; format))
            @test occursin(joinpath(dir, toolong), printed(joinpath(dir, toolong); format))
            @test occursin("@julialib" * libname, printed(abspath(Sys.BINDIR, Base.LIBDIR) * libname; format))
            @test occursin(denied, printed(denied; format))
            # chmod does not stop root from reading the Project file, nor anyone on Windows
            @test occursin(isreadable(project) ? joinpath("@Unreadable", "file.c") : neighbor,
                           printed(neighbor; format))
        end
    end
end

@testset "editor links" begin
    for (editor, link) in ("code" => "vscode://file//a/b%20c.jl:3",
                           "subl" => "subl://open?url=file:///a/b%20c.jl&line=3",
                           "idea" => "idea://open?file=/a/b%20c.jl&line=3",
                           "pycharm" => "pycharm://open?file=/a/b%20c.jl&line=3",
                           "atom" => "atom://core/open/file?filename=/a/b%20c.jl&line=3",
                           "emacs" => "emacs://open?file=/a/b%20c.jl&line=3",
                           "vim" => "vim://open?file=/a/b%20c.jl&line=3")
        withenv("JULIA_EDITOR" => editor) do
            @test Profile.editor_link("/a/b c.jl", 3) == link
        end
    end
    withenv("JULIA_EDITOR" => "ed") do
        @test Profile.editor_link("/a/b c.jl", 3) == Base.Filesystem.uripath("/a/b c.jl")
    end
end

@testset "peek duration" begin
    old = Profile.get_peek_duration()
    try
        Profile.set_peek_duration(2.5)
        @test Profile.get_peek_duration() == 2.5
    finally
        Profile.set_peek_duration(old)
    end
end

@testset "init while profiling errors" begin
    Profile.start_timer()
    try
        @test_throws "profiling is running" Profile.init(n = 10^6, delay = 0.01)
    finally
        Profile.stop_timer()
    end
end

@testset "Profile.fetch() with and without meta" begin
    data_without = Profile.fetch(include_meta = false)
    data_with = Profile.fetch()
    @test data_without[1] == data_with[1]
    @test data_without[end] == data_with[end]
    nblocks = count(Base.Fix1(Profile.is_block_end, data_with), eachindex(data_with))
    @test length(data_without) == length(data_with) - nblocks * (Profile.nmeta + 1)

    data_with_fake = Profile.add_fake_meta(data_without)
    @test_throws "input already has metadata" Profile.add_fake_meta(data_with)
    data_stripped = Profile.strip_meta(data_with_fake)
    @test data_stripped == data_without
    # ideally the test below would be a test for equality, but real sample ips can be nulls, and thus
    # adding metadata back in can convert those ips to new block ends, and the length is then longer
    @test length(data_with_fake) >= length(data_with)

end

Profile.clear()
@test isempty(Profile.fetch())

let
    @test Profile.callers("\\") !== nothing
    @test Profile.callers(\) !== nothing
    # linerange with no filename provided should fail
    @test_throws ArgumentError Profile.callers(\; linerange=10:50)
end

# issue #13229
module I13229
using Test, Profile
global z = 0
@timed @profile for i = 1:5
    function f(x)
        return x + i
    end
    global z = f(i)
end
@test z == 10
end

@testset "@profile no scope" begin
    @profile no_scope_57858_1 = 1
    @test @isdefined no_scope_57858_1
    Profile.clear()

    @profile_walltime no_scope_57858_1 = 1
    @test @isdefined no_scope_57858_1
    Profile.clear()

    Profile.Allocs.@profile no_scope_57858_2 = 1
    @test @isdefined no_scope_57858_2
    Profile.Allocs.clear()
end

@testset "Libc.systemsleep is not cut short by profiling signals" begin
    @test (@elapsed @profile Libc.systemsleep(0.5)) > 0.45
    Profile.clear()
end

@testset "setting sample count and delay in init" begin
    n_, delay_ = Profile.init()
    n_original = n_
    sample_size_bytes = sizeof(Ptr)
    def_n = Sys.iswindows() && Sys.WORD_SIZE == 32 ? 1_000_000 : 10_000_000
    if Sys.WORD_SIZE == 32 && (def_n * sample_size_bytes) > 2^29
        @test n_ * sample_size_bytes <= 2^29
    else
        @test n_ == def_n
    end

    def_delay = Sys.iswindows() && Sys.WORD_SIZE == 32 ? 0.01 : 0.001
    @test delay_ == def_delay
    Profile.init(n=1_000_001, delay=0.0005)
    n_, delay_ = Profile.init()
    if Sys.WORD_SIZE == 32 && (1_000_001 * sample_size_bytes) > 2^29
        @test n_ * sample_size_bytes <= 2^29
    else
        @test n_ == 1_000_001
    end
    @test delay_ == 0.0005
    Profile.init(n=n_original, delay=def_delay)
end

@testset "warning for buffer full" begin
    n_, delay_ = Profile.init()
    Profile.init(n=17)
    @test_logs (:warn, r"The profile data buffer is full") Profile.fetch()
    Profile.init(n=n_, delay=delay_)
end

@testset "random time between samples (#9224)" begin
    n_, delay_ = Profile.init()
    # On FreeBSD in CI, most of the times are the same with a delay of 10 ms, probably because
    # its timer is too coarse
    delay = Sys.isfreebsd() ? 0.1 : 0.01
    Profile.init(; delay)
    Profile.clear()
    t = @elapsed @profile busywait(Sys.isfreebsd() ? 5 : 2, 20)
    data = Profile.fetch()
    task = UInt(pointer_from_objref(current_task()))
    clocks = [data[i - Profile.META_OFFSET_CPUCYCLECLOCK] for i in eachindex(data) if
              Profile.is_block_end(data, i) && data[i - Profile.META_OFFSET_TASKID] == task]
    # `diff` is right even if a 32-bit clock wraps around
    gaps = sort!(Float64.(diff(clocks)))
    gaps .*= t / sum(gaps) # from clock cycles to (approximately) seconds
    # a delay can last longer than requested, but not shorter
    @test gaps[1] < gaps[end ÷ 2 + 1] - delay / 4
    Profile.clear()
    Profile.init(n = n_, delay = delay_)
end

@testset "Line number correction" begin
    @profile busywait(1, 20)
    _, fdict0 = Profile.flatten(Profile.retrieve()...)
    Base.update_stackframes_callback[] = function(list)
        modify((sf, n)) = sf.func === :busywait ? (StackTraces.StackFrame(sf.func, sf.file, sf.line+2, sf.linfo, sf.from_c, sf.inlined, sf.pointer), n) : (sf, n)
        map!(modify, list, list)
    end
    _, fdictc = Profile.flatten(Profile.retrieve()...)
    Base.update_stackframes_callback[] = identity
    # several busywait frames can be sampled, so compare all of them
    getlines(sfs) = sort!(unique!([sf.line for sf in sfs if sf.func === :busywait]))
    lines0 = getlines(values(fdict0))
    @test !isempty(lines0)
    @test getlines(values(fdictc)) == lines0 .+ 2
end

import InteractiveUtils

@generated function compile_takes_1_second(x)
    t = time_ns()
    while time_ns() < t + 1e9
        # busy wait for 1 second
    end
    return :(x)
end
@testset "Module short names" begin
    Profile.clear()
    @profile begin
        @eval compile_takes_1_second(1) # to increase chance of profiling hitting compilation code
        InteractiveUtils.peakflops()
    end
    io = IOBuffer()
    ioc = IOContext(io, :displaysize=>(1000,1000))
    Profile.print(ioc, C=true)
    str = String(take!(io))
    slash = Sys.iswindows() ? "\\" : "/"
    @test occursin("@Compiler" * slash, str)
    @test occursin("@Base" * slash, str)
    @test occursin("@InteractiveUtils" * slash, str)
    @test occursin("@LinearAlgebra" * slash, str)
    @test occursin("@juliasrc" * slash, str)
    @test occursin("@julialib" * slash, str)

    # sources that are included in Base from the data directory (#52656)
    for (f, name) in ((Base.Compiler.construct_ssa!, "@Compiler"),
                      (Base.JuliaSyntax.show_diagnostics, "@JuliaSyntax"),
                      (Base.JuliaLowering.eval_import, "@JuliaLowering"))
        file = first(methods(f)).file
        path, pkgname, short = Profile.short_path(file, Profile.FileNameMap())
        @test isfile(path)
        @test pkgname == name
        @test startswith(short, joinpath(slash, "src", ""))
    end
end

@testset "source file below a Project file: $(repr(project))" for (project, valid) in [
        "name = \"Foo\"" => true,
        "version = \"1.0.0\"" => false,             # no name
        "name = \"Foo\"\n<<<<<<< HEAD" => false,    # not TOML
        "name = \"Foo\"\nuuid = \"123\"" => true,   # malformed uuid, which isn't used here
        "name = 3" => false]                        # not a string
    mktempdir() do dir
        write(joinpath(dir, "Project.toml"), project)
        file = joinpath(dir, "file.jl")
        touch(file)
        data = Profile.add_fake_meta(UInt64[1, 0])
        lidict = Dict{UInt64,Vector{StackFrame}}(
            UInt64(1) => [StackFrame(:f, Symbol(file), 1, nothing, false, false, UInt64(0))])
        @testset for format in [:flat, :tree]
            io = IOBuffer()
            Profile.print(IOContext(io, :displaysize => (50, 2000)), data, lidict; format)
            # the full path, unless there is a name to shorten it
            @test occursin(valid ? joinpath(" @Foo", "file.jl") : " " * file, String(take!(io)))
        end
    end
end

function run_with_watchdog(cmd, timeout=600)
    p = open(cmd)
    t = Timer(timeout) do _
        # should be under 10 seconds normally, so give it 10 minutes then report failure
        # n.b.: it was observed in an interactive CI session that a 2 minute timeout is not
        #       sufficient when the machine is under extremely high load which happens
        #       regularly when executing other tests in parallel with Profile
        println("KILLING debuginfo registration test BY PROFILE TEST WATCHDOG\n")
        println("This should not happen. Please report this at https://github.com/JuliaLang/julia/issues/60306")
        kill(p, Base.SIGQUIT)
        sleep(30)
        kill(p, Base.SIGQUIT)
        sleep(30)
        kill(p, Base.SIGKILL)
    end
    s = read(p, String)
    close(t)
    close(p)
    success(p) ? s : ""
end

# Profile deadlocking in compilation (debuginfo registration)
let cmd = Base.julia_cmd()
    script = """
        using Profile
        f(::Val) = GC.safepoint()
        @profile for i = 1:10^3
            println(i)
            f(Val(i))
        end
        println("done")
        print(Profile.len_data())
        """
    # use multiple threads here to ensure that profiling works with threading
    s = run_with_watchdog(`$cmd -t2 -e $script`)
    @test !isempty(s)
    @test occursin("done", s)
    @test parse(Int, split(s, '\n')[end]) > 100
end

# Thread suspend deadlock - run many times (#60042)
@test_skip let cmd = Base.julia_cmd()
    script = """
        using Profile
        @profile println("done")
        """
    good = true
    for _=1:100
        s = run_with_watchdog(`$cmd -t2 -e $script`, 5)
        good &= occursin("done", s)
    end
    good
end

if Sys.islinux()
    # The first sample must not need the lock of the dynamic linker, since the thread that
    # is being sampled may hold it
    @testset "sampling a thread in `dlsym`" begin
        script = """
            using Profile
            lookup() = while Profile.len_data() == 0
                ccall(:dlsym, Ptr{Cvoid}, (Ptr{Cvoid}, Cstring), C_NULL, "jl_nonexistent_symbol")
            end
            precompile(lookup, ())
            @profile lookup()
            """
        p = run(`$(Base.julia_cmd()) --startup-file=no -e $script`, devnull, stdout, stderr; wait=false)
        # should be under 10 seconds, so give it 2 minutes then report failure
        if timedwait(() -> process_exited(p), 120) !== :ok
            kill(p, Base.SIGKILL) # a deadlocked process doesn't handle SIGQUIT
        end
        @test success(p)
    end
end

if Sys.isbsd() || Sys.islinux()
    @testset "SIGINFO/SIGUSR1 profile triggering" begin
        let cmd = Base.julia_cmd()
            script = """
                print(stderr, "started\n")
                eof(stdin)
                """
            iob = Base.BufferStream() # make an unbounded buffer, so we can just read after waiting for exit
            notify_exit = Base.PipeEndpoint()
            p = run(`$cmd -e $script`, notify_exit, devnull, iob, wait=false)
            eof = @async try # set up a monitor task to set EOF on iob after p exits
                wait(p)
            finally
                closewrite(iob)
            end
            t = Timer(120) do _
                # should be under 10 seconds, so give it 2 minutes then report failure
                println("KILLING siginfo/sigusr1 test BY PROFILE TEST WATCHDOG\n")
                kill(p, Base.SIGQUIT)
                sleep(30)
                kill(p, Base.SIGQUIT)
                sleep(30)
                kill(p, Base.SIGKILL)
                close(notify_exit)
            end
            try
                s = readuntil(iob, "started", keep=true)
                @assert occursin("started", s)
                @assert process_running(p)
                for i in 1:2
                    i > 1 && sleep(5)
                    if Sys.isbsd()
                        kill(p, 29) # SIGINFO
                    elseif Sys.islinux()
                        kill(p, 10) # SIGUSR1
                    end
                    s = readuntil(iob, "Overhead ╎", keep=true)
                    @test process_running(p)
                    readavailable(iob)
                    @test occursin("Overhead ╎", s)
                end
                close(notify_exit) # notify test finished
                wait(eof) # wait for test completion
                read(iob, String) # consume test output from buffer
                close(t)
            catch
                close(notify_exit)
                wait(eof) # wait for test completion
                errs = read(iob, String) # consume test output
                isempty(errs) || println("CHILD STDERR after test failure: ", errs)
                close(t)
                rethrow()
            end
            @test success(p)
        end
    end
end

@testset "FlameGraphs" begin
    # FlameGraphs makes use of some Profile's internals. Detect possible breakage by mimicking some of its tests.
    # Breakage is acceptable since these internals are not part of the stable API, but it's better to know, and ideally
    # should be paired with an issue or PR in FlameGraphs.
    #
    # This also improves the thoroughness of our overall Profile tests.
    stackframe(func, file, line; C=false) = StackFrame(Symbol(func), Symbol(file), line, nothing, C, false, 0)

    backtraces = UInt64[   4, 3, 2, 1,   # order: callees then caller
                        0, 6, 5, 1,
                        0, 8, 7,
                        0, 4, 3, 2, 1,
                        0]
    backtraces = Profile.add_fake_meta(backtraces)
    lidict = Dict{UInt64,StackFrame}(1=>stackframe(:f1, :file1, 1),
                                     2=>stackframe(:f2, :file1, 5),
                                     3=>stackframe(:f3, :file2, 1),
                                     4=>stackframe(:f2, :file1, 15),
                                     5=>stackframe(:f4, :file1, 20),
                                     6=>stackframe(:f5, :file3, 1),
                                     7=>stackframe(:f1, :file1, 2),
                                     8=>stackframe(:f6, :file3, 10))
    root = Profile.StackFrameTree{StackFrame}()
    Profile.tree!(root, backtraces, lidict, #= C =# true, :off)
    @test length(root.down) == 2
    for k in keys(root.down)
        @test k.file === :file1
        @test k.line ∈ (1, 2)
    end
    node = root.down[stackframe(:f1, :file1, 2)]
    @test only(node.down).first == lidict[8]
end

# the elements of the flat `"<key>":[...]` array of a .heapsnapshot. Every field is
# emitted as an unsigned decimal, and e.g. an edge's `name_or_index` can be typemax(UInt).
# Also used by heapsnapshot_reassemble.jl, which runs under MMTk too.
function snapshot_array(sshot::AbstractString, key::AbstractString)
    start = last(findfirst("\"$key\":[", sshot)) + 1
    section = strip(sshot[start:something(findnext(==(']'), sshot, start))-1])
    return isempty(section) ? UInt[] : parse.(UInt, split(section, ','))
end

# FIXME: Issue #57103: heap snapshots are currently not supported in MMTk
@static if Base.USING_STOCK_GC
@testset "HeapSnapshot" begin
    mktempdir() do tmpdir
        # ensure that we can prevent redacting data
        fname = cd(tmpdir) do
            read(`$(Base.julia_cmd()) --startup-file=no -e "using Profile; const x = \"redact_this\"; print(Profile.take_heap_snapshot(; redact_data=false))"`, String)
        end

        @test isfile(fname)

        sshot = read(fname, String)
        @test sshot != ""
        @test contains(sshot, "redact_this")

        rm(fname)

        # ensure that string data is redacted by default
        fname = cd(tmpdir) do
            read(`$(Base.julia_cmd()) --startup-file=no -e "using Profile; const x = \"redact_this\"; print(Profile.take_heap_snapshot())"`, String)
        end

        @test isfile(fname)

        sshot = read(fname, String)
        @test sshot != ""
        @test !contains(sshot, "redact_this")

        rm(fname)
    end

    # a readonly current directory should fall back to saving in tempdir
    # (the readonly bit on a directory doesn't prevent file creation on windows, and root bypasses it)
    @static if !Sys.iswindows()
        if ccall(:geteuid, Cuint, ()) != 0
            @testset "default save when current directory is readonly" begin
                mktempdir() do tmpdir
                    fname = cd(tmpdir) do
                        chmod(tmpdir, 0o555)
                        try
                            cmd = `$(Base.julia_cmd()) --startup-file=no -e "using Profile; print(Profile.take_heap_snapshot())"`
                            with_output_on_failure() do child_stderr
                                read(pipeline(cmd; stderr=child_stderr), String)
                            end
                        finally
                            chmod(tmpdir, 0o777)
                        end
                    end
                    @test !occursin(tmpdir, fname) # should not be in the readonly dir
                    @test isfile(fname)
                    open(fname) do fs
                        @test readline(fs) != ""
                    end
                    rm(fname)
                end
            end
        end
    end

    @testset "save with custom dir" begin
        mktempdir() do tmpdir
            fname = read(`$(Base.julia_cmd()) --startup-file=no -e "using Profile; print(Profile.take_heap_snapshot(dir=ARGS[1]))" $tmpdir`, String)
            @test occursin(tmpdir, fname)
            @test isfile(fname)
            open(fname) do fs
                @test readline(fs) != ""
            end
        end
    end
end

# the documented streaming workflow: stream the parts, assemble offline, clean up
@testset "HeapSnapshot streaming workflow" begin
    mktempdir() do tmpdir
        prefix = joinpath(tmpdir, "streamed")
        run(`$(Base.julia_cmd()) --startup-file=no -e "using Profile; Profile.take_heap_snapshot(ARGS[1]; streaming=true)" $prefix`)
        part_files = [string(prefix, ext) for ext in (".metadata.json", ".nodes", ".edges", ".strings")]
        @test all(isfile, part_files)

        # with data redacted, every name is written to `.strings` only once
        strs = String[]
        let io = IOBuffer(read(string(prefix, ".strings")))
            while !eof(io)
                push!(strs, String(read(io, read(io, UInt))))
            end
        end
        @test allunique(strs)

        out_file = string(prefix, ".heapsnapshot")
        Profile.HeapSnapshot.assemble_snapshot(prefix, out_file)
        sshot = read(out_file, String)
        @test sshot != ""

        # structural check: the node/edge arrays must have the expected number of fields
        node_count = Profile.HeapSnapshot.metadata_count(sshot, "node_count", out_file)
        edge_count = Profile.HeapSnapshot.metadata_count(sshot, "edge_count", out_file)
        @test node_count > 0
        @test edge_count > 0
        @test length(snapshot_array(sshot, "nodes")) == 7 * node_count
        @test length(snapshot_array(sshot, "edges")) == 3 * edge_count

        Profile.HeapSnapshot.cleanup_streamed_files(prefix)
        @test !any(isfile, part_files)
    end
end

# a reference from an array gives one edge, which has the index of the element, or a name with the
# index and the field if the elements are stored inline (#61396, #63443)
@testset "HeapSnapshot edges of arrays" begin
    script = """
        using Profile
        mutable struct Leaf end
        struct One; n::Int; x::Leaf; end
        struct Two; x::Leaf; y::Leaf; end
        struct Nested; a::Leaf; t::Tuple{Int,Leaf}; two::Two; end
        struct Wide; n::NTuple{256,Int}; x::Leaf; y::Leaf; end # needs 16-bit pointer offsets
        two() = Two(Leaf(), Leaf())
        nested() = Nested(Leaf(), (1, Leaf()), two())
        wide() = Wide(ntuple(identity, 256), Leaf(), Leaf())
        const boxed = Memory{Leaf}([Leaf(), Leaf()])
        const ones = Memory{One}([One(1, Leaf()), One(2, Leaf()), One(3, Leaf())])
        const twos = Memory{Two}([two(), two()])
        const nesteds = Memory{Nested}([nested(), nested()])
        const wides = Memory{Wide}([wide(), wide()])
        const locked = AtomicMemory{Nested}(undef, 2)
        for i in 1:2
            @atomic locked[i] = nested()
        end
        const waiter = Core.WaitEntryN(current_task(), 2)
        const source = Base.CancellationTokenSource(Base.CancellationToken(Base.CancellationTokenSource()))
        # The scan of an old array first looks for an object that is not marked yet. That it stops
        # inside of an element must not give a second edge for the fields before.
        const marked_first = Any[twos[1].x, twos[2].x, wides[1].x, wides[2].x]
        for _ in 1:3
            GC.gc()
        end
        Profile.take_heap_snapshot(ARGS[1])
        """
    sshot = mktempdir() do tmpdir
        fname = joinpath(tmpdir, "arrays.heapsnapshot")
        run(`$(Base.julia_cmd()) --startup-file=no -e $script $fname`)
        read(fname, String)
    end
    nodes = reshape(snapshot_array(sshot, "nodes"), 7, :)
    edges = reshape(snapshot_array(sshot, "edges"), 3, :)
    # there is one string per line
    strs = strip.(split(chopsuffix(last(split(sshot, "\"strings\":[\n")), "]}"), ",\n"), '"')
    type_index(key, type) = findfirst(==("\"$type\""), split(match(Regex("\"$key\":\\[\\[([^]]*)\\]"), sshot)[1], ',')) - 1
    element = type_index("edge_types", "element")
    datatype = type_index("node_types", "jl_datatype_t")
    @test maximum(edges[2, edges[1, :] .== element]) < typemax(Int32)

    # the indices or names of the edges from the instances of the type called `name`
    edges_end = cumsum(nodes[5, :])
    function edge_labels(name)
        idx = findall((nodes[1, :] .!= datatype) .& (strs[nodes[2, :] .+ 1] .== name))
        node_edges = reduce(hcat, [edges[:, edges_end[i]-nodes[5, i]+1:edges_end[i]] for i in idx])
        return [type == element ? string(label) : strs[label+1] for (type, label, _) in eachcol(node_edges)]
    end
    nested_fields = ("a", "t.[1]", "two.x", "two.y")
    for (name, labels) in [
            "Memory{Main.Leaf}" => ["0", "1"],
            "Memory{Main.One}" => ["[0].x", "[1].x", "[2].x"],
            "Memory{Main.Two}" => ["[0].x", "[0].y", "[1].x", "[1].y"],
            "Memory{Main.Nested}" => ["[$i].$f" for i in 0:1 for f in nested_fields],
            "Memory{Main.Wide}" => ["[0].x", "[0].y", "[1].x", "[1].y"],
            "GenericMemory{:atomic, Main.Nested, Core.AddrSpace{Core}(0x00)}" => ["[$i].$f" for i in 0:1 for f in nested_fields],
            "WaitEntryN" => ["task", "[0].owner", "[1].owner", "[0].next", "[1].next"]]
        @test edge_labels(name) == labels
    end
    @test issubset(["waiters_head", "walk_lock", "0"], edge_labels("CancellationTokenSource"))
end

@testset "take_heap_snapshot to an IO stream" begin
    mktempdir() do tmpdir
        out_file = joinpath(tmpdir, "io_method.heapsnapshot")
        run(`$(Base.julia_cmd()) --startup-file=no -e "using Profile; open(io -> Profile.take_heap_snapshot(io, true), ARGS[1], \"w\")" $out_file`)
        # the second argument, `all_one`, makes the size of every node one
        self_sizes = snapshot_array(read(out_file, String), "nodes")[4:7:end]
        @test unique(self_sizes) == [1]
    end
end
end

@testset "PageProfile" begin
    fname = "$(getpid())_$(time_ns())"
    fpath = joinpath(tempdir(), fname)
    # one name to escape, and one that fits into 4096 bytes only without its quotes and a comma
    names = ["a\"b\\c", "m"^4094]
    modules = [Module(Symbol(name), false) for name in names]
    GC.@preserve modules Profile.take_page_profile(fpath)
    str = read(fpath, String)
    rm(fpath)
    @test str != ""
    # reading object names from freed memory gives bytes that are not valid UTF-8
    valid = isvalid(str)
    @test valid
    # the names of the modules are elements of a JSON array
    found = [occursin(Regex("[\\[,]\"\\Q$(escape_string(name))\\E\"[],]"), str) for name in names]
    @test found == [true, true] skip=!Base.USING_STOCK_GC
end

include("allocs.jl")

@testset "Docstrings" begin
    undoc = Docs.undocumented_names(Profile)
    @test_broken isempty(undoc)
    @test undoc == [:Allocs]
end
include("heapsnapshot_reassemble.jl")
