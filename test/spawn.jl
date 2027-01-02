# This file is a part of Julia. License is MIT: https://julialang.org/license

###################################
# Cross Platform tests for spawn. #
###################################

using Random, Serialization, Sockets, SHA
using Downloads: Downloads, download
isdefined(Main, :samepath) || @eval Main include("testhelpers/samepath.jl")
using Main: samepath
isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")

valgrind_off = ccall(:jl_running_on_valgrind, Cint, ()) == 0

yescmd = `yes`
echocmd = `echo`
sortcmd = `sort`
printfcmd = `printf`
truecmd = `true`
falsecmd = `false`
catcmd = `cat`
shcmd = `sh`
sleepcmd = `sleep`
lscmd = `ls`
havebb = false

busybox_hash_correct(file) = bytes2hex(open(SHA.sha256, file)) == "ed2f95da9555268e93c7af52feb48e148534ee518b9128f65dda9a2767b61b9e"

function _tryonce_download_from_cache(desired_url::AbstractString)
    cache_url = "https://cache.julialang.org/$(desired_url)"
    cache_output_filename = joinpath(mktempdir(), "busybox" * (Sys.iswindows() ? ".exe" : ""))
    cache_response = Downloads.request(
        cache_url;
        output = cache_output_filename,
        throw = false,
        timeout = 60,
    )
    if cache_response isa Downloads.Response
        if Downloads.status_ok(cache_response.proto, cache_response.status)
            if busybox_hash_correct(cache_output_filename)
                return cache_output_filename
            else
                @warn "The busybox executable downloaded from the cache has an incorrect hash" cache_output_filename bytes2hex(open(SHA.sha256, cache_output_filename))
            end
        end
    end
    @warn "Could not download from cache at $cache_url, falling back to primary source at $desired_url"
    return Downloads.download(desired_url; timeout = 60)
end

function download_from_cache(desired_url::AbstractString)
    f = () -> _tryonce_download_from_cache(desired_url)
    delays = Float64[30, 30, 60, 60, 60]
    g = retry(f; delays)
    return g()
end

if Sys.iswindows()
    # See https://frippery.org/files/busybox/
    # latest as of 2024-09-20 18:08
    busybox = download_from_cache("https://frippery.org/files/busybox/busybox-w32-FRP-5467-g9376eebd8.exe")
    busybox_hash_correct(busybox) || error("The busybox executable downloaded has an incorrect hash")

    havebb = try # use busybox-w32 on windows, if available
        success(`$busybox`)
        true
    catch
        false
    end
    if havebb
        yescmd = `$busybox yes`
        echocmd = `$busybox echo`
        sortcmd = `$busybox sort`
        printfcmd = `$busybox printf`
        truecmd = `$busybox true`
        falsecmd = `$busybox false`
        catcmd = `$busybox cat`
        shcmd = `$busybox sh`
        sleepcmd = `$busybox sleep`
        lscmd = `$busybox ls`
    end
end

# Run a line as REPL shell mode does.
shell_mode_run(line::String; stdout=nothing) =
    eval(Base.shell_mode_expr(line, something(stdout, devnull)))

#### Examples used in the manual ####

@test read(`$echocmd hello \| sort`, String) == "hello | sort\n"
@test read(pipeline(`$echocmd hello`, sortcmd), String) == "hello\n"
@test length(run(pipeline(`$echocmd hello`, sortcmd), wait=false).processes) == 2

out = read(`$echocmd hello` & `$echocmd world`, String)
@test occursin("world", out)
@test occursin("hello", out)
@test read(pipeline(`$echocmd hello` & `$echocmd world`, sortcmd), String) == "hello\nworld\n"

@test_warn r"[stdio passthrough ok]" run(pipeline(`$printfcmd "       \033[34m[stdio passthrough ok]\033[0m\n"`, stdout=stderr, stderr=stderr))

# Test for SIGPIPE being a failure condition
@test_throws ProcessFailedException run(pipeline(yescmd, `head`, devnull))

let p = run(pipeline(yescmd, devnull), wait=false)
    t = @async kill(p)
    @test !success(p)
    wait(t)
end

if valgrind_off
    # If --trace-children=yes is passed to valgrind, valgrind will
    # exit here with an error code, and no IOError will be raised.
    @test_throws Base.IOError run(`foo_is_not_a_valid_command`)
end

if Sys.isunix()
    prefixer(prefix, sleep) = `sh -c "while IFS= read REPLY; do echo '$prefix ' \$REPLY; sleep $sleep; done"`
    @test success(pipeline(`sh -c "for i in 1 2 3 4 5 6 7 8 9 10; do echo \$i; sleep 0.1; done"`,
                       prefixer("A", 0.2) & prefixer("B", 0.2)))
    @test success(pipeline(`sh -c "for i in 1 2 3 4 5 6 7 8 9 10; do echo \$i; sleep 0.1; done"`,
                       prefixer("X", 0.3) & prefixer("Y", 0.3) & prefixer("Z", 0.3),
                       prefixer("A", 0.2) & prefixer("B", 0.2)))
end

@test  success(truecmd)
@test !success(falsecmd)
@test success(pipeline(truecmd, truecmd))
@test_broken  success(ignorestatus(falsecmd))
@test_broken  success(pipeline(ignorestatus(falsecmd), truecmd))
@test !success(pipeline(ignorestatus(falsecmd), falsecmd))
@test !success(ignorestatus(falsecmd) & falsecmd)
@test_broken  success(ignorestatus(pipeline(falsecmd, falsecmd)))
@test_broken  success(ignorestatus(falsecmd & falsecmd))
@test run(ignorestatus(pipeline(falsecmd; stderr=devnull, stdout=devnull))).exitcode != 0

# stdin Redirection
let file = tempname()
    run(pipeline(`$echocmd hello world`, file))
    @test read(pipeline(file, catcmd), String) == "hello world\n"
    @test open(x->read(x,String), pipeline(file, catcmd), "r") == "hello world\n"
    rm(file)
end

# Stream Redirection
if !Sys.iswindows() # WINNT reports operation not supported on socket (ENOTSUP) for this test
    local r = Channel(1)
    local port, server, sock, client, t1, t2
    t1 = @async begin
        port, server = listenany(2326)
        put!(r, port)
        client = accept(server)
        @test read(pipeline(client, catcmd), String) == "hello world\n"
        close(server)
        return true
    end
    t2 = @async begin
        sock = connect(fetch(r))
        run(pipeline(`$echocmd hello world`, sock))
        close(sock)
        return true
    end
    @test fetch(t1)
    @test fetch(t2)
end

@test read(setenv(`$shcmd -c "echo \$TEST"`,["TEST=Hello World"]), String) == "Hello World\n"
@test read(setenv(`$shcmd -c "echo \$TEST"`,Dict("TEST"=>"Hello World")), String) == "Hello World\n"
@test read(setenv(`$shcmd -c "echo \$TEST"`,"TEST"=>"Hello World"), String) == "Hello World\n"
@test (withenv("TEST"=>"Hello World") do
       read(`$shcmd -c "echo \$TEST"`, String); end) == "Hello World\n"
let pathA = readchomp(setenv(`$shcmd -c "pwd -P"`;dir="..")),
    pathB = readchomp(setenv(`$shcmd -c "cd .. && pwd -P"`))
    if Sys.iswindows()
        # on windows, sh returns posix-style paths that are not valid according to ispath
        @test pathA == pathB
    else
        @test Base.samefile(pathA, pathB)
    end
end

let str = "", proc, str2, file
    for i = 1:1000
      str = "$str\n $(randstring(10))"
    end

    # Here we test that if we close a stream with pending writes, we don't lose the writes.
    @sync begin
        proc = open(`$catcmd -`, "r+")
        @async begin
            write(proc, str) # TODO: use Base.uv_write_async to restore the intended functionality of this test
            close(proc.in)
        end
        str2 = read(proc, String)
        @test str2 == str
    end

    # This test hangs if the end-of-run-walk-across-uv-streams calls shutdown on a stream that is shutting down.
    file = tempname()
    open(pipeline(`$catcmd -`, file), "w") do io
        write(io, str)
    end
    rm(file)
end

# issue #3373
# fixing up Conditions after interruptions
let r, t
    r = Channel(1)
    t = @async begin
        try
            wait(r)
            @test false
        catch ex
            @test isa(ex, InterruptException)
        end
        p = run(`$sleepcmd 1`, wait=false)
        wait(p)
        @test p.exitcode == 0
        return true
    end
    yield()
    schedule(t, InterruptException(), error=true)
    yield()
    put!(r, 11)
    yield()
    @test fetch(t)
end

# Test marking of IO
let r, t, sock
    r = Channel(1)
    t = @async begin
        port, server = listenany(2327)
        put!(r, port)
        client = accept(server)
        write(client, "Hello, world!\n")
        write(client, "Goodbye, world...\n")
        close(server)
        return true
    end
    sock = connect(fetch(r))
    mark(sock)
    @test ismarked(sock)
    @test readline(sock) == "Hello, world!"
    @test readline(sock) == "Goodbye, world..."
    @test reset(sock) == 0
    @test !ismarked(sock)
    mark(sock)
    @test ismarked(sock)
    @test readline(sock) == "Hello, world!"
    unmark(sock)
    @test !ismarked(sock)
    @test_throws ArgumentError reset(sock)
    @test !unmark(sock)
    @test readline(sock) == "Goodbye, world..."
    #@test eof(sock) ## doesn't work
    close(sock)
    @test fetch(t)
end

@testset "reads of a LibuvStream keep the mark" begin # issue #24465
    nb = Base.SZ_UNBUFFERED_IO + 100
    data = rand(UInt8, 3nb)
    for readsome in (s -> read(s, 10), s -> read(s, nb), s -> read(s, 4nb),
                     s -> read!(s, Vector{UInt8}(undef, nb)), readavailable, read)
        p = Pipe()
        Base.link_pipe!(p; reader_supports_async=true, writer_supports_async=true)
        writer = @async (write(p, data); closewrite(p))
        mark(p)
        bytes = readsome(p)
        @test !isempty(bytes) && bytes == first(data, length(bytes))
        @test ismarked(p)
        @test reset(p) == 0
        @test read(p) == data
        wait(writer)
        close(p)
    end
end

# issue #4535
exename = `$(Base.julia_cmd()) --startup-file=no --color=no`
if valgrind_off
    # If --trace-children=yes is passed to valgrind, we will get a
    # valgrind banner here, not "Hello World\n".
    @test read(pipeline(`$exename -e 'println(stderr,"Hello World")'`, stderr=catcmd), String) == "Hello World\n"
    out = Pipe()
    proc = run(pipeline(`$exename -e 'println(stderr,"Hello World")'`, stderr = out), wait=false)
    close(out.in)
    @test read(out, String) == "Hello World\n"
    @test success(proc)
end

# setup_stdio for AbstractPipe
let out = Pipe(),
    proc = run(pipeline(`$exename -e 'println(getpid())'`, stdout=IOContext(out, :foo => :bar)), wait=false)
    # < don't block here before getpid call >
    pid = getpid(proc)
    close(out.in)
    @test parse(Int32, read(out, String)) === pid > 1
    @test success(proc)
    @test_throws Base.IOError getpid(proc)
end

@testset "close flushes the send buffer" begin
    function linked_pipe()
        p = Pipe()
        Base.link_pipe!(p; reader_supports_async=true, writer_supports_async=true)
        return p.out, p.in
    end
    function connected_sockets()
        server = listen(ip"127.0.0.1", 0)
        client = connect(ip"127.0.0.1", getsockname(server)[2])
        conn = accept(server)
        close(server)
        return conn, client
    end
    for connected in (linked_pipe, connected_sockets)
        out, in = connected()
        Base.buffer_writes(in, 64)
        write(in, "hello")
        @test bytesavailable(in.sendbuf) == 5
        close(in)
        @test read(out, String) == "hello"
        close(out)

        # more than the operating system takes at once
        out, in = connected()
        data = rand(UInt8, 8_000_000)
        Base.buffer_writes(in, 2 * length(data))
        write(in, data)
        @test bytesavailable(in.sendbuf) == length(data)
        t = @async close(in)
        @test read(out) == data
        wait(t)
        close(out)
    end

    # the data cannot be written: close the stream without an error
    out, in = linked_pipe()
    Base.buffer_writes(in, 64)
    write(in, "hello")
    close(out)
    @test close(in) === nothing
    @test !isopen(in)
    s = Base.buffer_writes(Base.PipeEndpoint(), 64) # not connected to anything
    write(s, "hello")
    @test close(s) === nothing

    p = open(catcmd, "r+")
    Base.buffer_writes(p.in, 64)
    write(p, "hello")
    close(p.in)
    @test read(p, String) == "hello"
    @test success(p)
end

@testset "closing the write end of a pipe" begin
    p = Pipe()
    Base.link_pipe!(p; reader_supports_async=true, writer_supports_async=true)
    write(p.in, "ab")
    @test read(p.out, Char) == 'a'
    # On systems with duplex pipes (e.g. FreeBSD), close the designated
    # writer through Pipe. Only a write-only endpoint can be closed in full.
    if isreadable(p.in)
        closewrite(p)
    else
        @test closewrite(p.in) === nothing
    end
    @test !isopen(p.in)
    # the hangup arrives while nobody is reading, and must not close the reader
    sleep(0.1)
    @test isopen(p.out)
    @test read(p.out, String) == "b"
    @test eof(p.out)
    close(p)
end

@testset "closewrite flushes the send buffer" begin
    server = listen(ip"127.0.0.1", 0)
    client = connect(ip"127.0.0.1", getsockname(server)[2])
    conn = accept(server)
    Base.buffer_writes(client, 64)
    write(client, "hello")
    @test bytesavailable(client.sendbuf) == 5
    closewrite(client)
    @test read(conn, String) == "hello"
    write(conn, "bye")
    close(conn)
    @test read(client, String) == "bye"
    close(client)
    close(server)

    p = Pipe()
    Base.link_pipe!(p; reader_supports_async=true, writer_supports_async=true)
    if !isreadable(p.in) # see the next testset for duplex pipes
        Base.buffer_writes(p.in, 64)
        write(p.in, "hello")
        closewrite(p.in)
        @test read(p.out, String) == "hello"
    end
    close(p)
end

# Unix cannot half-close a stream that is not a socket. When closewrite fails for that
# reason, both directions must stay open.
Sys.iswindows() || @testset "closewrite of duplex streams that are not sockets (#65923)" begin
    function test_closewrite_refused(s)
        @test isreadable(s) && iswritable(s)
        @test_throws Base._UVError("shutdown", Base.UV_ENOTSOCK) closewrite(s)
        @test isopen(s) && isreadable(s) && iswritable(s)
    end

    pts, ptm = Main.FakePTYs.open_fake_pty()
    tty = Base.TTY(pts)
    test_closewrite_refused(tty)
    close(tty)
    Base.close_stdio(pts)
    close(ptm)

    p = Pipe()
    Base.link_pipe!(p; reader_supports_async=true, writer_supports_async=true)
    isreadable(p.in) && test_closewrite_refused(p.in) # e.g. on FreeBSD
    close(p)

    Sys.islinux() && mktempdir() do dir
        path = Libc.mkfifo(joinpath(dir, "fifo"))
        file = Base.Filesystem.open(path, Base.Filesystem.JL_O_RDWR | Base.Filesystem.JL_O_NONBLOCK)
        s = Base.PipeEndpoint(Libc.dup(file.handle))
        close(file)
        test_closewrite_refused(s)
        write(s, "unbuffered\n")
        @test readline(s) == "unbuffered"
        Base.buffer_writes(s, 64)
        write(s, "buffered\n")
        test_closewrite_refused(s)
        @test readline(s) == "buffered"
        close(s)
    end
end

# issue #5904
@test run(pipeline(ignorestatus(falsecmd), truecmd)) isa Base.AbstractPipe

@testset "redirect_*" begin
    let OLD_STDOUT = stdout,
        fname = tempname(),
        f = open(fname,"w")

        redirect_stdout(f)
        println("Hello World")
        redirect_stdout(OLD_STDOUT)
        close(f)
        @test "Hello World\n" == read(fname, String)
        @test OLD_STDOUT === stdout
        rm(fname)

        col = get(stdout, :color, false)
        redirect_stdout(IOContext(stdout, :color=>!col))
        @test get(stdout, :color, col) == !col
        redirect_stdout(OLD_STDOUT)
    end
end

# C code does not expect that its standard streams are non-blocking
Sys.islinux() && @testset "C stdio on inherited pipes" begin
    script = """
        # more than a pipe can hold
        c_print(s) = for _ in 1:2000; @ccall puts((s^99)::Cstring)::Cint; end
        println(stderr, "ready")
        c = @ccall getchar()::Cint # waits for the input
        c_print("a")
        redirect_stdout(() -> nothing, devnull)
        c_print("b") # also after a redirection
        Libc.flush_cstdio()
        println(c)
        """
    in, out, err = Pipe(), Pipe(), Pipe()
    p = run(pipeline(`$(Base.julia_cmd()) --startup-file=no -e $script`,
                     stdin=in, stdout=out, stderr=err), wait=false)
    foreach(close, (in.out, out.in, err.in))
    @test readline(err) == "ready"
    sleep(1)
    write(in, "x")
    close(in)
    sleep(1)
    lines = readlines(out)
    @test count(==("a"^99), lines) == 2000
    @test count(==("b"^99), lines) == 2000
    @test last(lines) == string(Int('x'))
    @test read(err, String) == ""
    @test success(p)
end

@testset "redirect_stdio" begin

    function hello_err_out()
        println(stderr, "hello from stderr")
        println(stdout, "hello from stdout")
    end
    @testset "same path for multiple streams" begin
        @test_throws ArgumentError redirect_stdio(hello_err_out,
                                            stdin="samepath.txt", stdout="samepath.txt")
        @test_throws ArgumentError redirect_stdio(hello_err_out,
                                            stdin="samepath.txt", stderr="samepath.txt")

        @test_throws ArgumentError redirect_stdio(hello_err_out,
                                            stdin=joinpath("tricky", "..", "samepath.txt"),
                                            stderr="samepath.txt")
        mktempdir() do dir
            path = joinpath(dir, "stdouterr.txt")
            redirect_stdio(hello_err_out, stdout=path, stderr=path)
            @test read(path, String) == """
            hello from stderr
            hello from stdout
            """
        end
    end

    mktempdir() do dir
        path_stdout = joinpath(dir, "stdout.txt")
        path_stderr = joinpath(dir, "stderr.txt")
        redirect_stdio(hello_err_out, stderr=devnull, stdout=path_stdout)
        @test read(path_stdout, String) == "hello from stdout\n"

        open(path_stderr, "w") do ioerr
            redirect_stdio(hello_err_out, stderr=ioerr, stdout=devnull)
        end
        @test read(path_stderr, String) == "hello from stderr\n"
    end

    mktempdir() do dir
        path_stderr = joinpath(dir, "stderr.txt")
        path_stdin  = joinpath(dir, "stdin.txt")
        path_stdout = joinpath(dir, "stdout.txt")

        content_stderr = randstring()
        content_stdout = randstring()

        redirect_stdio(stdout=path_stdout, stderr=path_stderr) do
            print(content_stdout)
            print(stderr, content_stderr)
        end

        @test read(path_stderr, String) == content_stderr
        @test read(path_stdout, String) == content_stdout
    end

    # stdin is unavailable on the workers. Run test on master.
    ret = Core.eval(Main,
            quote
                remotecall_fetch(1) do
                    mktempdir() do dir
                        path = joinpath(dir, "stdin.txt")
                        write(path, "hello from stdin\n")
                        redirect_stdio(readline, stdin=path)
                    end
                end
            end)
    @test ret == "hello from stdin"
end

# issue #8765
@testset "redirecting the output of C" begin
    # What C has buffered goes to where stdout pointed when it was printed
    cprint(s) = foreach(c -> @ccall(putchar(c::Cint)::Cint), codeunits(s))
    mktempdir() do dir
        outer = joinpath(dir, "outer.txt")
        inner = joinpath(dir, "inner.txt")
        redirect_stdio(stdout=outer) do
            cprint("before, ")
            redirect_stdio(() -> cprint("inside"), stdout=inner)
            cprint("after")
        end
        @test read(outer, String) == "before, after"
        @test read(inner, String) == "inside"
    end

    # C still line-buffers a terminal if its first output was redirected.
    # `_exit` does not flush, so a line that is still buffered would be lost.
    if !Sys.iswindows()
        isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
        script = """
            redirect_stdout(() -> @ccall(puts("inside"::Cstring)::Cint), devnull)
            @ccall puts("after"::Cstring)::Cint
            @ccall _exit(0::Cint)::Cvoid
            """
        Main.FakePTYs.with_fake_pty() do pts, ptm
            p = run(`$(Base.julia_cmd()) --startup-file=no -e $script`, devnull, pts, stderr; wait=false)
            Base.close_stdio(pts)
            output = UInt8[]
            try
                while !eof(ptm)
                    append!(output, readavailable(ptm))
                end
            catch # EIO once the child has closed its end of the pty
            end
            @test success(p)
            @test chomp(String(output)) == "after"
        end
    end
end

# issue #36136
@testset "redirect to devnull" begin
    @test redirect_stdout(devnull) do; println("Hello") end === nothing
    @test redirect_stderr(devnull) do; println(stderr, "Hello") end === nothing
    # stdin is unavailable on the workers. Run test on master.
    ret = Core.eval(Main, quote
                remotecall_fetch(1) do
                    redirect_stdin(devnull) do; read(stdin, String) end
                end
            end)
    @test ret == ""
end

if Sys.isunix()
    @testset "standard streams that are closed at startup" begin
        # `closed` is shell syntax, since a `Cmd` cannot close a descriptor of the child
        function starts(closed, code)
            script = "exec \"\$@\" $closed"
            return success(pipeline(`$shcmd -c $script sh $(Base.julia_cmd()) --startup-file=no -e $code`;
                                    stdout, stderr))
        end
        # The descriptors of the event loop must not get the numbers 0 to 2
        @test starts("<&-", "redirect_stdin(devnull)")
        @test starts(">&-", "redirect_stdout(devnull)")
        @test starts("2>&-", "redirect_stderr(devnull)")
        @test starts("<&- >&- 2>&-", "print(stdout, 1); print(stderr, 2)")
    end
end

@testset "/dev/null as a redirect target in a command literal" begin
    # A literal `/dev/null` is `devnull` on every system, without a portability warning
    @test `a >/dev/null` == pipeline(`a`, stdout=devnull)
    @test `a >>/dev/null 2>>/dev/null` == pipeline(pipeline(`a`, stderr=devnull), stdout=devnull)
    @test `a <"/dev/null"` == pipeline(`a`, stdin=devnull)
    @test success(@test_logs run(`$echocmd hello >/dev/null`))
    @test read(`$catcmd </dev/null`, String) == ""
    # An interpolated path names a file, as with `pipeline` (which warns about it on Unix)
    let path = "/dev/null"
        @test @test_logs(match_mode=:any, `a >$path`).handle == Base.FileRedirect(path, false)
    end
end

@testset "copying a stream with `N>&M`" begin
    # As in a shell, the redirects of a command are applied in the order they are written.
    oe = `$shcmd -c 'echo out; echo err >&2'`
    function observe(cmd)
        mktempdir() do dir
            log = joinpath(dir, "log")
            err = IOBuffer()
            out = read(pipeline(cmd(log), stderr=err), String)
            return out, String(take!(err)), isfile(log) ? read(log, String) : nothing
        end
    end
    @test observe(log -> `$oe >$log 2>&1`) == ("", "", "out\nerr\n")
    @test observe(log -> `$oe 2>&1 >$log`) == ("err\n", "", "out\n")
    @test observe(log -> `$oe 2>&1`) == ("out\nerr\n", "", nothing)
    @test observe(log -> `$oe 2>& 1`) == ("out\nerr\n", "", nothing)
    @test observe(log -> `$oe 2>&1 >&2`) == ("out\nerr\n", "", nothing)
    @test observe(log -> `$oe >&2 2>&1`) == ("", "out\nerr\n", nothing)
    @test observe(log -> `$oe 1>&2 2>/dev/null`) == ("", "out\n", nothing)
    @test observe(log -> `$oe 2<&1`) == ("out\nerr\n", "", nothing)
    @test observe(log -> `$oe >>$log 2>&1`) == ("", "", "out\nerr\n")
    @test observe(log -> `$oe 2>&1 | $catcmd`) == ("out\nerr\n", "", nothing)
    @test observe(log -> `$oe 2>&1 | $catcmd >$log`) == ("", "", "out\nerr\n")
    @test observe(log -> `$oe 2>$log >&2 | $catcmd`) == ("", "", "out\nerr\n")
    @test observe(log -> pipeline(`$oe 2>&1`, stdout=log)) == ("", "", "out\nerr\n")
    # A target given for both stdout and stderr is opened once and shared.
    @test observe(log -> pipeline(oe, stdout=log, stderr=log)) == ("", "", "out\nerr\n")
    @test observe(log -> pipeline(oe, stdout=log, stderr=log, append=true)) == ("", "", "out\nerr\n")
    @test pipeline(`a`, stdout="log", stderr="log") == `a >log 2>&1`
    @test repr(pipeline(`a`, stdout="log", stderr="log", append=true)) == "`a >> log 2>&1`"
    let out = Base.PipeEndpoint(), log = @async read(out, String)
        @test success(run(pipeline(oe, stdout=out, stderr=out)))
        @test fetch(log) == "out\nerr\n"
    end
    # A copy of stdin is useful when stdin can be written too, like a file opened read-write
    # or, as inetd does it, a socket.
    reply = `$shcmd -c 'read x; echo "got $x"; echo "err $x" >&2'`
    let path = tempname()
        write(path, "abc\ndef\n")
        open(f -> run(pipeline(`$reply 1<&0 2>$devnull`, stdin=f)), path, "r+")
        @test read(path, String) == "abc\ngot abc\n"
        rm(path)
    end
    if !Sys.iswindows() # a socket can't be a child's stdio on Windows
        server = listen(ip"127.0.0.1", 0)
        client = connect(ip"127.0.0.1", getsockname(server)[2])
        conn = accept(server)
        p = run(pipeline(`$reply >&0 2>&1`, stdin=conn), wait=false)
        close(conn)
        write(client, "hello\n")
        closewrite(client)
        @test read(client, String) == "got hello\nerr hello\n"
        @test success(p)
        close(client)
        close(server)
    end
    @test read(pipeline(`$catcmd <&0`, stdin=IOBuffer("input\n")), String) == "input\n"
    @test read(pipeline(`$echocmd piped`, `$catcmd <&0`), String) == "piped\n"
    sp(s) = eval(Base.shell_parse(s; special=Base.shell_special)[1])
    @test_throws "`>&` must be followed by a file descriptor number" sp("cat >&log")
    @test_throws "`>&` must be followed by a file descriptor number" sp("cat >&-")
    @test_throws "`<&` must be followed by a file descriptor number" sp("cat <&\$x")
    @test_throws "unsupported fd 3 in redirection" sp("cat >&3")
    @test_throws "unsupported fd 3 in redirection" sp("cat 3>&1")
    @test_throws "must be quoted" sp("cat >>&2")
    @test_throws "redirect operator without filename" sp("cat 2>&1>log")
    @test_throws "stderr is redirected more than once" sp("cat 2>&1 2>err")
end

# Test that redirecting an IOStream does not crash the process
let fname = tempname(), p
    cmd = """
    # Overwrite libuv memory before freeing it, to make sure that a use after free
    # triggers an assertion.
    function thrash(handle::Ptr{Cvoid})
        # Kill the memory, but write a nice low value in the libuv type field to
        # trigger the right code path
        ccall(:memset, Ptr{Cvoid}, (Ptr{Cvoid}, Cint, Csize_t), handle, 0xee, 3 * sizeof(Ptr{Cvoid}))
        unsafe_store!(convert(Ptr{Cint}, handle + 2 * sizeof(Ptr{Cvoid})), 15)
        nothing
    end
    OLD_STDERR = stderr
    redirect_stderr(open($(repr(fname)), "w"))
    # Usually this would be done by GC. Do it manually, to make the failure
    # case more reliable.
    oldhandle = OLD_STDERR.handle
    OLD_STDERR.status = Base.StatusClosing
    OLD_STDERR.handle = C_NULL
    ccall(:uv_close, Cvoid, (Ptr{Cvoid}, Ptr{Cvoid}), oldhandle, @cfunction(thrash, Cvoid, (Ptr{Cvoid},)))
    sleep(1)
    import Base.zzzInvalidIdentifier
    """
    try
        io = open(pipeline(exename, stderr=stderr), "w")
        write(io, cmd)
        close(io)
        wait(io)
    catch
        error("IOStream redirect failed. Child stderr was \n$(read(fname, String))\n")
    finally
        rm(fname)
    end
end

@testset "position of an IOStream that is passed to a child (#36069)" begin
    mktemp() do path, _
        # the output of the child goes between what is written before and after
        open(path, "w") do io
            write(io, "1\n")
            run(pipeline(`$echocmd 2`, stdout=io))
            write(io, "3\n")
            run(pipeline(`$echocmd 4`, stdout=io))
        end
        @test read(path, String) == "1\n2\n3\n4\n"

        # the stream notices that the child moved the file offset
        open(path, "a") do io
            @test position(io) == 8
            run(pipeline(`$echocmd 5`, stdout=io))
            @test filesize(io) == 10
            @test position(io) == 10
            write(io, "6\n")
        end
        @test read(path, String) == "1\n2\n3\n4\n5\n6\n"

        # the child reads from where the stream is, and not from where its read-ahead ended
        open(path) do io
            @test readline(io) == "1"
            @test success(pipeline(truecmd, stdin=io))
            @test readline(io) == "2"
            @test read(pipeline(catcmd, stdin=io), String) == "3\n4\n5\n6\n"
            @test eof(io)
        end

        # it also writes there, and what was read before it wrote is not used again
        open(path, "r+") do io
            @test readline(io) == "1"
            run(pipeline(`$echocmd X`, stdout=io))
            @test read(io, String) == "3\n4\n5\n6\n"
            run(pipeline(`$echocmd 7`, stdout=io))
            skip(io, -4)
            @test read(io, String) == "6\n7\n"
        end
        @test read(path, String) == "1\nX\n3\n4\n5\n6\n7\n"
    end

    if Sys.isunix()
        # what was read ahead from a pipe can't be given back, but it is not lost
        rd, wr = map(fd -> fdio(Base.cconvert(Cint, fd), true), Base.link_pipe(false, false))
        write(wr, "1\n2\n")
        run(pipeline(`$echocmd 3`, stdout=wr))
        close(wr)
        @test readline(rd) == "1"
        @test success(pipeline(truecmd, stdin=rd))
        @test read(rd, String) == "2\n3\n"
        close(rd)
    end
end

# issue #10994: libuv can't handle strings containing NUL
let bad = "bad\0name"
    @test_throws ArgumentError run(`$bad`)
    @test_throws ArgumentError run(`$echocmd $bad`)
    @test_throws ArgumentError run(setenv(`$echocmd hello`, bad=>"good"))
    @test_throws ArgumentError run(setenv(`$echocmd hello`, "good"=>bad))
end

@testset "redirect to a stream with a null handle" begin
    # Precompilation and serialization make the handle null, which must not be taken for `devnull`
    roundtrip(x) = (io = IOBuffer(); serialize(io, x); deserialize(seekstart(io)))
    err = ArgumentError("stream not initialized")
    p = Pipe()
    Base.link_pipe!(p)
    server = listen(ip"127.0.0.1", 0)
    @testset for orig in (p, p.in, server)
        stream = roundtrip(orig)
        @test_throws err run(pipeline(`$echocmd hello`, stdout=stream))
        @test_throws err run(pipeline(`$echocmd hello`, stderr=stream))
        @test_throws err run(pipeline(catcmd, stdin=stream))
        @test_throws err run(`$echocmd hello`, devnull, devnull, devnull, stream)
    end
    close(server)
    close(p)
end

# issue #12829
let out = Pipe(), echo = `$exename -e 'print(stdout, " 1\t", read(stdin, String))'`, ready = Condition(), t, infd, outfd
    @test_throws ArgumentError write(out, "not open error")
    inread = false
    t = @async begin # spawn writer task
        open(echo, "w", out) do in1
            open(echo, "w", out) do in2
                notify(ready)
                write(in1, 'h')
                write(in2, UInt8['w'])
                println(in1, "ello")
                write(in2, "orld\n")
            end
        end
        infd = Base._fd(out.in)
        outfd = Base._fd(out.out)
        inread || wait(ready)
        show(out, out)
        @test isreadable(out)
        @test iswritable(out)
        close(out.in)
        @test !isopen(out.in)
        @test !iswritable(out)
        if !Sys.iswindows()
            # on UNIX, we expect the pipe buffer is big enough that the write queue was immediately emptied
            # and so we should already be notified of EPIPE on out.out by now
            # and the other task should have already managed to consume all of the output
            # it takes longer to propagate EOF through the Windows event system
            # since it appears to be unwilling to buffer as much data
            @test !isopen(out.out)
            @test !isreadable(out)
        end
        @test_throws Base.IOError write(out, "now closed error")
        if Sys.iswindows()
            # WINNT kernel appears to not provide a fast mechanism for async propagation
            # of EOF for a blocking stream, so just wait for it to catch up.
            # This shouldn't take much more than 32ms more.
            Base.wait_close(out)
        end
        @test !isopen(out)
    end
    wait(ready) # wait for writer task to be ready before using `out`
    @test bytesavailable(out) == 0
    @test endswith(readuntil(out, '1', keep=true), '1')
    @test Char(read(out, UInt8)) == '\t'
    c = UInt8[0]
    @test c == read!(out, c)
    Base.wait_readnb(out, 1)
    @test bytesavailable(out) > 0
    ln1 = readline(out)
    ln2 = readline(out)
    inread = true
    notify(ready)
    desc = read(out, String)
    @test !isreadable(out)
    @test !iswritable(out)
    @test !isopen(out)
    @test infd != Base._fd(out.in) == Base.INVALID_OS_HANDLE
    @test outfd != Base._fd(out.out) == Base.INVALID_OS_HANDLE
    @test bytesavailable(out) == 0
    @test c == UInt8['w']
    @test lstrip(ln2) == "1\thello"
    @test ln1 == "orld"
    @test isempty(read(out))
    @test eof(out)
    @test desc == "Pipe($infd open => $outfd active, 0 bytes waiting)"
    Base.wait(t)
end

# For a `LibuvStream` of unknown type, `isreadable` and `eof` compare `bytesavailable` with
# zero; a package's `>` method for its own number type must not invalidate their code.
# In a new process, so that the methods of the test suite do not interfere.
let script = """
    roots = ((isreadable, (Base.LibuvStream,)), (eof, (Base.LibuvStream,)),
             (Base.start_reading, (Base.LibuvStream,)))
    for (f, tt) in roots
        precompile(f, tt, which(f, tt))
    end
    cis = [Base.specialize_method(which(f, tt), Base.signature_type(f, tt), Core.svec()).cache for (f, tt) in roots]
    struct NotANumber <: Real end
    Base.:(>)(::NotANumber, ::Real) = false
    print(join((ci.max_world == typemax(UInt) for ci in cis), " "))
    """
    @test readchomp(`$exename -e $script`) == "true true true"
end

# issue #8529
let fname = tempname()
    write(fname, "test\n")
    code = """
    $(if havebb
        "cmd = pipeline(`\$$(repr(busybox)) echo asdf`, `\$$(repr(busybox)) cat`)"
    else
        "cmd = pipeline(`echo asdf`, `cat`)"
    end)
    for line in eachline(stdin)
        run(cmd)
    end
    """
    @test success(pipeline(`$catcmd $fname`, `$exename -e $code`))
    rm(fname)
end

# Ensure that quoting works
@test Base.shell_split("foo bar baz") == ["foo", "bar", "baz"]
@test Base.shell_split("foo\\ bar baz") == ["foo bar", "baz"]
@test Base.shell_split("'foo bar' baz") == ["foo bar", "baz"]
@test Base.shell_split("\"foo bar\" baz") == ["foo bar", "baz"]

# "Over quoted"
@test Base.shell_split("'foo\\ bar' baz") == ["foo\\ bar", "baz"]
@test Base.shell_split("\"foo\\ bar\" baz") == ["foo\\ bar", "baz"]

# Ensure that shell_split handles quoted spaces
let cmd = ["/Volumes/External HD/program", "-a"]
    @test Base.shell_split("/Volumes/External\\ HD/program -a") == cmd
    @test Base.shell_split("'/Volumes/External HD/program' -a") == cmd
    @test Base.shell_split("\"/Volumes/External HD/program\" -a") == cmd
end

# Test shell_escape printing quoting
# Backticks should automatically quote where necessary
let cmd = ["foo bar", "baz", "a'b", "a\"b", "a\"b\"c", "-L/usr/+", "a=b", "``", "\$", "&&", "", "z"]
    @test string(`$cmd`) ==
        """`'foo bar' baz "a'b" 'a"b' 'a"b"c' -L/usr/+ a=b \\`\\` '\$' '&&' '' z`"""
    @test Base.shell_escape(`$cmd`) ==
        """'foo bar' baz "a'b" 'a"b' 'a"b"c' -L/usr/+ a=b `` '\$' && '' z"""
    @test Base.shell_escape_posixly(`$cmd`) ==
        """'foo bar' baz a\\'b a\\"b 'a"b"c' -L/usr/+ a=b '``' '\$' '&&' '' z"""
end
let cmd = ["~", "~/x", "~root", "a~", "~'q"]
    @test string(`$cmd`) == """`'~' '~/x' '~root' a~ "~'q"`"""
    @test eval(Meta.parse(string(`$cmd`))) == `$cmd`
end
let cmd = ["foo=bar", "baz"]
    @test string(`$cmd`) == "`foo=bar baz`"
    @test Base.shell_escape(`$cmd`) == "foo=bar baz"
    @test Base.shell_escape_posixly(`$cmd`) == "'foo=bar' baz"
end


@test Base.shell_split("\"\\\\\"") == ["\\"]

# Line continuation after non-ASCII text in a shifted substring
@test Base.shell_split("    é\\\n x") == ["éx"]
let x = "X"
    @test `ls é $x \
     --flag`.exec == ["ls", "é", "X", "--flag"]
end

# Tilde expansion in backtick commands
@test samepath(only(`~`.exec), homedir())
@test samepath(only(`~/foo`.exec), joinpath(homedir(), "foo"))
@test samepath(`foo ~`.exec[2], homedir())
@test samepath(`foo ~/bar`.exec[2], joinpath(homedir(), "bar"))
@test `foo~bar` == Cmd(["foo~bar"])  # ~ mid-word: no expansion
@test `foo~` == Cmd(["foo~"])        # ~ end-word: no expansion
@test `'~'` == Cmd(["~"])            # ~ in single quotes: no expansion
@test `"~"` == Cmd(["~"])            # ~ in double quotes: no expansion
@test `~'root'` == Cmd(["~root"])    # quoted user name: no expansion
@test `~"x"/a` == Cmd(["~x/a"])
@test `~\x` == Cmd(["~x"])
@test `~x'y'` == Cmd(["~xy"])
@test samepath(only(`~/'a b'`.exec), joinpath(homedir(), "a b"))  # quote after the slash
@test samepath(only(`~\
    /a`.exec), joinpath(homedir(), "a"))
@test `~\
    x'y'` == Cmd(["~xy"])
@test Base.shell_split("~/foo") == ["~/foo"]  # shell_split does not expand ~
if !Sys.iswindows()
    me = Sys.username()
    # ~user expansion: use samepath since passwd home may differ from $HOME
    @test samepath(only(`~$me`.exec), homedir(me))
    @test samepath(only(`~$me/foo`.exec), joinpath(homedir(me), "foo"))
    nouser = "nouser_" * randstring(12)
    @test `~$nouser` == Cmd(["~$nouser"])
    name = ""
    @test `~$name` == Cmd(["~"])
end

# Tilde expansion in shell mode
withenv("OLDPWD" => nothing) do
    mktempdir() do dir
        # cd \~ goes to a directory literally named "~", not home
        cd(dir) do
            mkdir("~") # literal tilde directory
            shell_mode_run("cd \\~")
            @test samefile(pwd(), joinpath(dir, "~"))
        end
        # cd ~ goes to home directory
        cd(dir) do
            shell_mode_run("cd ~")
            @test samefile(pwd(), homedir())
        end
    end
end

# Brace expansion in backtick commands
@test `{a,b,c}` == Cmd(["a", "b", "c"])
@test `echo {a,b,c}` == Cmd(["echo", "a", "b", "c"])
@test `{a,b}.txt` == Cmd(["a.txt", "b.txt"])
@test `echo {a,b}.txt` == Cmd(["echo", "a.txt", "b.txt"])
@test `{a,b}.{x,y}` == Cmd(["a.x", "a.y", "b.x", "b.y"])
@test `echo pre{a,b}suf` == Cmd(["echo", "preasuf", "prebsuf"])
@test `{a,b} {c,d}` == Cmd(["a", "b", "c", "d"])
@test `{a,,c}` == Cmd(["a", "", "c"])  # empty alternative
let x = "foo"
    @test `{$x,bar}` == Cmd(["foo", "bar"])
    @test `{$x,bar}.txt` == Cmd(["foo.txt", "bar.txt"])
end
let xs = "a b"
    @test `{$xs,c}` == Cmd(["a b", "c"])  # interpolated value is not word-split
end
@test `{"hello world",bye}` == Cmd(["hello world", "bye"])  # quoted space in braces ok
@test_throws "unquoted space inside braces" eval(:(`{a b,c}`))  # unquoted space is an error
@test `{a\,b,c}` == Cmd(["a,b", "c"])  # escaped comma
@test `'{a,b}'` == Cmd(["{a,b}"])       # braces in single quotes: no expansion
@test `"{a,b}"` == Cmd(["{a,b}"])       # braces in double quotes: no expansion
@test `{a}` == Cmd(["{a}"])             # single item: no expansion (literal)
@test `{}` == Cmd(["{}"])               # empty braces: no expansion (literal)
@test `x{y}z` == Cmd(["x{y}z"])        # no comma: literal
@test `{a,{b,c},d}` == Cmd(["a", "b", "c", "d"])  # nested braces
@test `a{x,b{c,d}}e` == Cmd(["axe", "abce", "abde"])
@test `{a,{1..3}}` == Cmd(["a", "1", "2", "3"])
@test `{a,{b}c}` == Cmd(["a", "{b}c"])  # inner braces without a comma are literal
@test `{a,{b}` == Cmd(["{a,{b}"])       # no matching `}`: literal
# the text inside braces follows the same rules as the rest of the command
@test `{a,$(")")}x` == Cmd(["ax", ")x"])
@test @cmd("{a,b\\\nc}") == Cmd(["a", "bc"])  # line continuation
@test `{~,x}` == Cmd([homedir(), "x"])
let v = ["x", "y"]
    @test `{a,$v}` == Cmd(["a", "x", "y"])  # an interpolated collection is expanded
    @test `{a,pre$v}` == Cmd(["a", "prex", "prey"])
end
@test_throws "unterminated double quote" Base.shell_parse("{a,\"b\$}")
@test_throws "unquoted `|` inside braces" eval(:(`{a,b|c}`))
@test_throws "unquoted `>` inside braces" eval(:(`{a,b>c}`))

# Globbing calls the `glob` function visible where the command appears. This one shows the
# pattern it is given.
module GlobTest
    glob(pattern) = ["<" * pattern * ">"]
    v = "x*"
    vs = ["a", "b"]
    p = "x*/y?"
end
module EmptyGlobTest
    glob(pattern) = String[]
end
module NoGlobTest end
let g(ex) = Core.eval(GlobTest, ex).exec
    @test g(:(`ls *.txt`)) == ["ls", "<*.txt>"]
    @test g(:(`ls a/b?`)) == ["ls", "<a/b?>"]
    @test g(:(`ls [ab]c`)) == ["ls", "<[ab]c>"]
    @test g(:(`ls *.txt x`)) == ["ls", "<*.txt>", "x"]
    @test g(:(`ls /tmp/*`)) == ["ls", "</tmp/*>"]
    @test g(:(`ls ~/*`)) == ["ls", "<" * Base.glob_escape(homedir()) * "/*>"]
    # quoted, escaped and interpolated text is escaped with bracket expressions
    @test g(:(`ls "a*"*`)) == ["ls", "<a[*]*>"]
    @test g(:(`ls 'q?['*`)) == ["ls", "<q[?][[]*>"]
    @test g(:(`ls a\*b*`)) == ["ls", "<a[*]b*>"]
    @test g(:(`ls $v*`)) == ["ls", "<x[*]*>"]
    @test g(:(`ls "$v"/*`)) == ["ls", "<x[*]/*>"]
    @test g(:(`ls $vs*`)) == ["ls", "<a*>", "<b*>"]
    # literal text is escaped in every component
    @test g(:(`ls a*/'b*'/c?`)) == ["ls", "<a*/b[*]/c?>"]
    @test g(:(`ls /tmp/'x*'/*`)) == ["ls", "</tmp/x[*]/*>"]
    @test g(:(`ls $p/*`)) == ["ls", "<x[*]/y[?]/*>"]
    @test g(:(`ls {'a*',b}/*`)) == ["ls", "<a[*]/*>", "<b/*>"]
    @test g(:(@cmd("ls \"a\\b\"*"))) == ["ls", Sys.iswindows() ? "<a\\b*>" : "<a[\\]b*>"]
    # brace expansion comes first
    @test g(:(`ls {a,b}*`)) == ["ls", "<a*>", "<b*>"]
    @test g(:(`ls {a,$v}/*`)) == ["ls", "<a/*>", "<x[*]/*>"]
    @test g(:(`ls {*}`)) == ["ls", "<{*}>"]  # not a brace expansion
    # globs inside braces: each argument is globbed on its own, in order, if it has a glob
    # character, and is used as it is otherwise
    @test g(:(`ls {a*,b?}`)) == ["ls", "<a*>", "<b?>"]
    @test g(:(`ls {b*,a}`)) == ["ls", "<b*>", "a"]
    @test g(:(`ls {a,a*}`)) == ["ls", "a", "<a*>"]
    @test g(:(`ls {a,b*}.c`)) == ["ls", "a.c", "<b*.c>"]
    @test g(:(`ls {*.txt,sub/*}`)) == ["ls", "<*.txt>", "<sub/*>"]
    @test g(:(`ls {a,{b,c*}}`)) == ["ls", "a", "b", "<c*>"]
    @test g(:(`ls {a,{1..2}*}`)) == ["ls", "a", "<1*>", "<2*>"]
    @test g(:(`ls {'a*',b*}`)) == ["ls", "a*", "<b*>"]
    @test g(:(`ls {$v,y*}`)) == ["ls", "x*", "<y*>"]
    @test g(:(`ls {$v*,y}`)) == ["ls", "<x[*]*>", "y"]
    @test g(:(`ls $vs/{c,d*}`)) == ["ls", "a/c", "<a/d*>", "b/c", "<b/d*>"]
    @test g(:(`ls {a,[bc]}`)) == ["ls", "a", "<[bc]>"]
    # a `]` is allowed in a glob word, and is literal in an argument without a glob
    @test g(:(`ls {a],b*}`)) == ["ls", "a]", "<b*>"]
    @test_throws "must be quoted" g(:(`ls {a],b}`))
    @test_throws "brace expansion in a redirection target" g(:(`cat > {a,b*}`))
    # without `*`, `?` or `[`, a word is not a glob
    @test g(:(`ls '*' "?" \[`)) == ["ls", "*", "?", "["]
    @test g(:(`ls $(String[])`)) == ["ls"]
    @test_throws "must be quoted" g(:(`ls a]`))
    @test_throws "glob in a redirection target" g(:(`cat > *.txt`))
    @test Core.eval(GlobTest, :(`ls *.txt | cat`)) == pipeline(`ls '<*.txt>'`, `cat`)
end
@test_throws "no files match the glob `*.txt`" Core.eval(EmptyGlobTest, :(`ls *.txt`))
@test_throws "needs a `glob` function" Core.eval(NoGlobTest, :(`ls *.txt`))
@test_throws "no files match the glob `b*`" Core.eval(EmptyGlobTest, :(`ls {a,b*}`))
@test_throws "needs a `glob` function" Core.eval(NoGlobTest, :(`ls {a,b*}`))
# shell_split and a partial parse, for REPL completion, do not glob
@test Base.shell_split("ls *.txt") == ["ls", "*.txt"]
@test Base.shell_parse("ls *.t"; partial=true)[1] == :((("ls",), ("*.t",)))
# brace expansion works through shell mode path
let echostr = Base.shell_escape(echocmd)
    mktempdir() do dir
        f = joinpath(dir, "out.txt")
        fstr = Base.shell_escape(f)
        shell_mode_run("$echostr {a,b,c} > $fstr")
        @test read(f, String) == "a b c\n"
    end
end

# Brace range expansion
@test `{1..5}` == Cmd(["1", "2", "3", "4", "5"])
@test `{a..e}` == Cmd(["a", "b", "c", "d", "e"])
@test `{1..10..3}` == Cmd(["1", "4", "7", "10"])      # step
@test `{a..z..5}` == Cmd(["a", "f", "k", "p", "u", "z"])
@test `{10..1}` == Cmd(["10", "9", "8", "7", "6", "5", "4", "3", "2", "1"])
@test `{z..a..5}` == Cmd(["z", "u", "p", "k", "f", "a"])
@test `{01..05}` == Cmd(["01", "02", "03", "04", "05"])  # zero-padding
@test `{001..3}` == Cmd(["001", "002", "003"])
@test `{-2..2}` == Cmd(["-2", "-1", "0", "1", "2"])
@test `{-03..3}` == Cmd(["-03", "-02", "-01", "000", "001", "002", "003"])
@test `{-3..03}` == Cmd(["-3", "-2", "-1", "00", "01", "02", "03"])
@test `{03..-3}` == Cmd(["03", "02", "01", "00", "-1", "-2", "-3"])
@test `{-03..-1}` == Cmd(["-03", "-02", "-01"])
@test `{5..1..2}` == Cmd(["5", "3", "1"])
@test `{3..3}` == Cmd(["3"])
@test `{1..10..-3}` == Cmd(["1", "4", "7", "10"])  # step sign is ignored, as in bash
@test `{e..a..-2}` == Cmd(["e", "c", "a"])
@test `file{1..3}.txt` == Cmd(["file1.txt", "file2.txt", "file3.txt"])
@test `{1..3}.{a..c}` == Cmd(["1.a", "1.b", "1.c", "2.a", "2.b", "2.c",
                               "3.a", "3.b", "3.c"])
@test `{a,b}.{1..3}` == Cmd(["a.1", "a.2", "a.3", "b.1", "b.2", "b.3"])
@test_throws "invalid brace range expansion" eval(:(`{a..1}`))
@test_throws "invalid brace range expansion" eval(:(`{a..Z}`))  # cross-case
@test_throws "invalid brace range expansion" eval(:(`{A..z}`))
@test `{A..E}` == Cmd(["A", "B", "C", "D", "E"])
@test `{-2..+3}` == Cmd(["-2", "-1", "+0", "+1", "+2", "+3"])  # plus sign
@test `{+1..+3}` == Cmd(["+1", "+2", "+3"])
@test `{+3..-1}` == Cmd(["+3", "+2", "+1", "+0", "-1"])
@test `{-1..+1}` == Cmd(["-1", "+0", "+1"])
@test `{-02..+3}` == Cmd(["-02", "-01", "+00", "+01", "+02", "+03"])  # plus with padding
@test `{-2..+03}` == Cmd(["-02", "-01", "+00", "+01", "+02", "+03"])
@test `{-2..+4..2}` == Cmd(["-2", "+0", "+2", "+4"])  # plus with step
# range expansion works through shell mode path
let echostr = Base.shell_escape(echocmd)
    mktempdir() do dir
        f = joinpath(dir, "out.txt")
        fstr = Base.shell_escape(f)
        shell_mode_run("$echostr {1..3} > $fstr")
        @test read(f, String) == "1 2 3\n"
    end
end

# Pipeline and redirection operators in backtick command literals
(!Sys.iswindows() || havebb) &&
mktempdir() do dir
    outfile = joinpath(dir, "out.txt")
    infile  = joinpath(dir, "in.txt")

    # Pipe: `cmd1 | cmd2` lowers to pipeline(cmd1, cmd2)
    @test read(`$echocmd hello | $catcmd`, String) == "hello\n"
    @test success(`$echocmd hello | $catcmd`)

    # Three-stage pipe
    @test read(`$echocmd hello | $catcmd | $catcmd`, String) == "hello\n"

    # Stdout redirect: `cmd > file`
    run(`$echocmd hello > $outfile`)
    @test read(outfile, String) == "hello\n"

    # Stdin redirect: `cmd < file`
    @test read(`$catcmd < $outfile`, String) == "hello\n"

    # Append redirect: `cmd >> file`
    run(`$echocmd world >> $outfile`)
    @test read(outfile, String) == "hello\nworld\n"

    # Pipe with stdout redirect: `cmd1 | cmd2 > file`
    run(`$echocmd piped | $catcmd > $outfile`)
    @test read(outfile, String) == "piped\n"

    # Interpolated filename in redirect
    run(`$echocmd interp > $outfile`)
    @test read(outfile, String) == "interp\n"

    buf = IOBuffer()
    run(`$echocmd tobuf > $buf`)
    @test String(take!(buf)) == "tobuf\n"
    @test read(`$catcmd < $(IOBuffer("frombuf"))`, String) == "frombuf"
    open(outfile, "w") do io
        run(`$echocmd tofile > $io`)
    end
    @test read(outfile, String) == "tofile\n"
    @test (`$echocmd hi > $devnull`).handle === devnull
    # `>>` to a stream is the same as `>`
    run(`$echocmd tobuf >> $buf`)
    @test String(take!(buf)) == "tobuf\n"

    # Interpolated arg in pipe
    word = "interp_arg"
    @test read(`$echocmd $word | $catcmd`, String) == "interp_arg\n"

    # Operators inside quotes are literal characters, not pipeline operators
    @test `$echocmd '|'`  == Cmd([echocmd.exec..., "|"])
    @test `$echocmd '>'`  == Cmd([echocmd.exec..., ">"])
    @test `$echocmd '<'`  == Cmd([echocmd.exec..., "<"])
    @test `$echocmd '>>'` == Cmd([echocmd.exec..., ">>"])

    # No spacing around operators: cmd>file, cmd<file
    run(`$echocmd nospace>$outfile`)
    @test read(outfile, String) == "nospace\n"
    write(infile, "nospace_in\n")
    @test read(`$catcmd<$infile`, String) == "nospace_in\n"

    # Explicit fd prefixes: 1> (stdout), 0< (stdin), 2> (stderr)
    run(`$echocmd explicit1 1> $outfile`)
    @test read(outfile, String) == "explicit1\n"
    @test read(`$catcmd 0< $outfile`, String) == "explicit1\n"
    errfile = joinpath(dir, "err.txt")
    run(`$shcmd -c 'echo errout >&2' 2> $errfile`)
    @test read(errfile, String) == "errout\n"
    run(`$shcmd -c 'echo errout2 >&2' 2>> $errfile`)
    @test read(errfile, String) == "errout\nerrout2\n"

    # Quoted integer before > is not an fd specifier (stdout redirect, arg "2")
    run(`$echocmd '2' > $outfile`)
    @test read(outfile, String) == "2\n"

    # Empty quoted word directly before > is still an argument
    @test (`$echocmd ''>$devnull`).cmd == `$echocmd ''`
    @test (`$echocmd ""> $devnull`).cmd == `$echocmd ""`

    # simple commands still return Cmd (not wrapped in pipeline)
    @test `$echocmd hello` isa Cmd
    @test Meta.isexpr(Base.shell_parse("echo hello")[1], :tuple)
    @test_throws "redirect operator without filename" Base.shell_parse("echo a > | cat")

    # Shell mode end-to-end tests
    # Use shell-escaped commands and paths so that shell_parse handles
    # Windows busybox paths and backslash-containing file paths correctly.
    echostr = Base.shell_escape(echocmd)
    catstr = Base.shell_escape(catcmd)
    outstr = Base.shell_escape(outfile)
    # pipe in shell mode
    shell_mode_run("$echostr hello | $catstr > $outstr")
    @test read(outfile, String) == "hello\n"
    # redirect in shell mode
    shell_mode_run("$echostr shell_mode > $outstr")
    @test read(outfile, String) == "shell_mode\n"
    # pipe + redirect in shell mode
    shell_mode_run("$echostr shell_pipe | $catstr > $outstr")
    @test read(outfile, String) == "shell_pipe\n"
    # simple command in shell mode still works
    shell_mode_run("$echostr simple > $outstr")
    @test read(outfile, String) == "simple\n"
    # shell mode preserves a Cmd's env and dir. The redirect is inside the command so that
    # the command is a plain `Cmd`; `global` is needed as shell_mode_run interpolates via eval.
    if !Sys.iswindows()
        global envcmd = Cmd(`$shcmd -c "echo \$HOWLONG > $outstr"`, env=("HOWLONG" => "ever!",))
        shell_mode_run("\$envcmd")
        @test read(outfile, String) == "ever!\n"
        global dircmd = Cmd(`$shcmd -c "pwd > $outstr"`, dir=dir)
        shell_mode_run("\$dircmd")
        @test samefile(strip(read(outfile, String)), dir)
    end
end

@testset "shell mode sequences with `&&`, `||` and `;`" begin
    echostr, truestr, falsestr = Base.shell_escape.((echocmd, truecmd, falsecmd))
    # parsing: each command with the operator before it
    sq(s) = Base.shell_parse_sequence(s)
    @test sq("a b") == [:then => :((("a",), ("b",)))]
    @test sq("a && b || c; d;") == [:then => :((("a",),)), :and => :((("b",),)),
                                    :or => :((("c",),)), :then => :((("d",),))]
    @test sq("a&&b") == sq("a && b")
    @test sq("a;b") == sq("a ; b") == [:then => :((("a",),)), :then => :((("b",),))]
    @test sq("a | b || c") == [:then => sq("a | b")[1].second, :or => :((("c",),))]
    # quoted and escaped operators are part of a word
    let c = sq("echo 'a;b' \"&&\" \\|\\| 'a&b' \\(x\\)")
        @test length(c) == 1 && Base.cmd_gen(eval(c[1].second)).exec == ["echo", "a;b", "&&", "||", "a&b", "(x)"]
    end
    # characters that command literals reject unquoted are rejected in shell mode too
    @test_throws "subshells with `( ... )` are not supported in shell mode" sq("(echo hello; echo world) | sort -r")
    @test_throws "subshells with `( ... )` are not supported" sq("echo (hi)")
    @test_throws "in the background with `&` is not supported" sq("sleep 10 &")
    @test_throws "in the background with `&` is not supported" sq("a & b")
    @test_throws "must be quoted" sq("echo a#b")
    @test_throws "must be quoted" sq("echo a]")
    @test sq("echo *.txt")[1].second isa Expr  # globs still work
    for (s, msg) in ("; a" => "empty command before `;`", "a;; b" => "empty command before `;`",
                     "&& a" => "empty command before `&&`", "a || || b" => "empty command before `||`",
                     "a &&" => "no command after `&&`", "a ||" => "no command after `||`",
                     "a > ; b" => "redirect operator without filename")
        @test_throws msg sq(s)
    end
    @test sq("  ") == [:then => Expr(:tuple, :())]  # as `shell_parse` gives
    # in `shell_parse`, the operators are ordinary text, and backticks reject them
    @test Base.shell_parse("a;b && c")[1] == :((("a;b",), ("&&",), ("c",)))
    # backticks and `shell_parse` say that sequences are only for shell mode
    for op in (";", "&&", "||")
        @test_throws "`$op` between commands is only supported in REPL shell mode" eval(Meta.parse("`a $op b`"))
    end
    @test_throws "`||` between commands" Base.shell_parse("a || b")
    @test_throws "`&&` between commands" Base.shell_parse("a&&b"; special=Base.shell_special)
    @test_throws "must be quoted" Base.shell_parse("a & b"; special=Base.shell_special)
    @test_throws "must be quoted" Base.shell_parse("{a,b;c}"; special=Base.shell_special)
    @test Base.shell_parse("a || b"; partial=true)[1] == :((("b",),))  # completion does not throw
    # running: `&&` and `||` have equal precedence and group to the left
    mktempdir() do dir
        f(name) = Base.shell_escape(joinpath(dir, name))
        ran(name) = isfile(joinpath(dir, name))
        shell_mode_run("$falsestr && $echostr x > $(f("and_false"))")
        shell_mode_run("$truestr && $echostr x > $(f("and_true"))")
        shell_mode_run("$falsestr || $echostr x > $(f("or_false"))")
        shell_mode_run("$truestr || $echostr x > $(f("or_true"))")
        shell_mode_run("$falsestr; $echostr x > $(f("then_false"))")
        shell_mode_run("$truestr && $falsestr || $echostr x > $(f("and_or"))")
        shell_mode_run("$falsestr && $echostr x > $(f("skipped")) || $echostr x > $(f("left"))")
        shell_mode_run("$echostr x | $falsestr && $echostr x > $(f("pipe_status"))")
        @test (ran("and_false"), ran("and_true"), ran("or_false"), ran("or_true")) == (false, true, true, false)
        @test ran("then_false") && ran("and_or") && !ran("skipped") && ran("left")
        @test !ran("pipe_status") # a pipeline's status is its last command's
        # each command is built only when it runs, and a failure building one is a failure
        shell_mode_run("$falsestr && $echostr \$(error(\"not built\")) > $(f("unbuilt"))")
        @test !ran("unbuilt")
        redirect_stderr(devnull) do
            shell_mode_run("$echostr \$(error(\"build failure\")) || $echostr x > $(f("build_failed"))")
        end
        @test ran("build_failed")
        # `cd` affects the commands after it
        mkdir(joinpath(dir, "sub"))
        withenv("OLDPWD" => nothing) do
            old = pwd()
            try
                shell_mode_run("cd $(f("sub")) && $echostr x > in_sub")
            finally
                cd(old)
            end
        end
        @test ran(joinpath("sub", "in_sub"))
    end
end

@testset "shell mode runs commands directly, with `export` and `unset`" begin
    withenv("JL_SHELL_MODE_TEST" => nothing, "JL_SHELL_MODE_TEST2" => "x") do
        shell_mode_run("export JL_SHELL_MODE_TEST='a b' JL_SHELL_MODE_TEST2")
        @test ENV["JL_SHELL_MODE_TEST"] == "a b"
        @test ENV["JL_SHELL_MODE_TEST2"] == "x"  # `export NAME` keeps the value
        if !Sys.iswindows()
            mktempdir() do dir
                out = joinpath(dir, "out.txt")
                # later commands inherit the variable, and no system shell is involved, even
                # for a command without pipes or redirections
                withenv("SHELL" => joinpath(dir, "no-such-shell"), "JULIA_SHELL" => nothing) do
                    shell_mode_run("$(Base.shell_escape(shcmd)) -c 'echo \$JL_SHELL_MODE_TEST > $out'")
                end
                @test read(out, String) == "a b\n"
            end
        end
        shell_mode_run("unset JL_SHELL_MODE_TEST JL_SHELL_MODE_TEST2")
        @test !haskey(ENV, "JL_SHELL_MODE_TEST") && !haskey(ENV, "JL_SHELL_MODE_TEST2")
        @test occursin("PATH=", uppercase(sprint(io -> shell_mode_run("export"; stdout=io))))
        @test_throws "is not a valid environment variable name" shell_mode_run("export 1X=2")
        @test_throws "is not a valid environment variable name" shell_mode_run("export =2")
        @test_throws "is not a valid environment variable name" shell_mode_run("unset A-B")
    end
end

@testset "cancelling a command in shell mode" begin
    echostr = Base.shell_escape(echocmd)
    # a command that cancels the scope of the line, as ^C does, before it runs
    cancelled = "$echostr \$(Base.cancel!(Base.CANCEL_TOKEN[].source))"
    mktempdir() do dir
        after = joinpath(dir, "after")
        rest = "$echostr x > $(Base.shell_escape(after))"
        for line in (cancelled, "$cancelled; $rest", "$cancelled || $rest")
            err = Pipe()
            redirect_stderr(err) do
                tok = Base.CancellationToken(Base.CancellationTokenSource())
                Base.ScopedValues.@with Base.CANCEL_TOKEN => tok shell_mode_run(line)
            end
            close(err.in)
            # the error is displayed once, without a backtrace, and ends the line
            out = read(err, String)
            @test occursin("CancellationRequest", out)
            @test count("\n", out) == 1
            @test !isfile(after)
        end
    end
end

# equality of pipelines and redirections
let a = pipeline(`a`, `b`), b = pipeline(`a`, `b`)
    @test a == b && hash(a) == hash(b)
    @test pipeline(`a`, stdout="f") == pipeline(`a`, stdout="f")
    @test hash(pipeline(`a`, stdout="f")) == hash(pipeline(`a`, stdout="f"))
    @test pipeline(`a`, stdout="f") != pipeline(`a`, stdout="g")
    @test pipeline(`a`, stdout="f") != pipeline(`a`, stderr="f")
    @test pipeline(`a`, stdout="f") != pipeline(`a`, stdout=Base.FileRedirect("f", true))
    @test pipeline(`a`, stdout=`b`) != pipeline(`a`, stderr=`b`)
    @test (`a` & `b`) == (`a` & `b`) != (`a` & `c`)
end

# `append` applies to files and is ignored for streams and commands (issue #45096)
@testset "pipeline with append=true and a target that is not a file" begin
    for target in (stdout, devnull, IOBuffer(), RawFD(1), `b`)
        @test pipeline(`a`, stdout=target, append=true) == pipeline(`a`, stdout=target)
        @test pipeline(`a`, stderr=target, append=true) == pipeline(`a`, stderr=target)
    end
    for append in (false, true)
        target = Base.FileRedirect("f", append)
        @test pipeline(`a`, stdout=target, append=true) == pipeline(`a`, stdout="f", append=true)
        @test pipeline(`a`, stderr=target, append=true) == pipeline(`a`, stderr="f", append=true)
    end
    @test_throws ArgumentError pipeline(`a`, append=true)
    oe = `$shcmd -c 'echo out; echo err >&2'`
    mktempdir() do dir
        log = joinpath(dir, "log")
        write(log, "old\n")
        buf = IOBuffer()
        run(pipeline(oe, stdout=log, stderr=buf, append=true))
        @test read(log, String) == "old\nout\n"
        @test String(take!(buf)) == "err\n"
        run(pipeline(oe, stdout=buf, stderr=log, append=true))
        @test read(log, String) == "old\nout\nerr\n"
        @test String(take!(buf)) == "out\n"
        run(pipeline(oe, stdout=buf, stderr=buf, append=true))
        @test String(take!(buf)) == "out\nerr\n"
    end
end

# Parsing of pipelines and redirections
let sp(s) = eval(Base.shell_parse(s; special=Base.shell_special)[1])
    # a word right before an operator ends like any other word
    @test sp("cat >a<b") == pipeline(pipeline(`cat`, stdin="b"), stdout="a")
    @test sp("cat <b>a") == pipeline(`cat`, stdin="b", stdout="a")
    @test sp("cat \"q\">  x") == pipeline(`cat q`, stdout="x")
    @test sp("cat ''>f") == pipeline(`cat ''`, stdout="f")  # an empty quoted argument is kept
    @test sp("cat <in>out") == pipeline(`cat`, stdin="in", stdout="out")
    @test sp("cat 2>a>b") == pipeline(pipeline(`cat`, stdout="b"), stderr="a")
    @test sp("cat 2>>e") == pipeline(`cat`, stderr=Base.FileRedirect("e", true))
    @test sp("a | b >f | c") == pipeline(`a`, pipeline(`b`, stdout="f"), `c`)
    # an interpolation is not an fd number, and a line continuation is removed
    @test sp("cat \$(\"2\")>f") == pipeline(`cat 2`, stdout="f")
    @test sp("cat 2\\\n>f") == pipeline(`cat`, stderr="f")
    @test sp("cat \\\n>f") == pipeline(`cat`, stdout="f")
    @test_throws "redirect operator without filename" sp("cat > | wc")
    @test_throws "redirect operator without filename" sp("cat >>> f")
    @test_throws "redirect operator without filename" sp("cat < > f")
    @test_throws "redirect operator without filename" sp("cat >")
    @test_throws "redirect operator without filename" sp("cat 2>2>a")  # the second `2` is an fd
    @test_throws "stdout is redirected more than once" sp("cat >a>b")
    @test_throws "stdout is redirected more than once" sp("cat >a 1>>b")
    @test_throws "stderr is redirected more than once" sp("cat 2>a 2>b")
    @test_throws "stdin is redirected more than once" sp("cat <a <b | wc")
    @test_throws "empty command in pipeline" sp("| wc")
    @test_throws "empty command in pipeline" sp("cat |")
    @test_throws "empty command in pipeline" sp("cat | | wc")
    @test_throws "redirection without a command" sp("> f")
    @test_throws "brace expansion in a redirection target" sp("cat > {a,b}")
    # a partial parse, for REPL completion, accepts a command that ends early and returns
    # the words of the last command, including redirection targets
    pp(s) = Base.shell_parse(s; partial=true)[1]
    @test pp("cat |") == Expr(:tuple, Expr(:tuple))
    @test pp("echo hi | gr") == :((("gr",),))
    @test pp("cat 2>> lo") == :((("cat",), ("lo",)))
    @test pp("cat >") == :((("cat",),))
end

let roundtrip(s) = first(Base.shell_split(Base.shell_escape(s))) == s
    @test roundtrip("foo'bar\\\$baz")
    @test roundtrip("foo'bar\\\"baz")
    @test roundtrip("foo'bar\\\\baz")
    @test roundtrip("foo'bar\\\\")
end

# Test failing commands
failing_cmd = `$catcmd _doesnt_exist__111_`
failing_pipeline = pipeline(failing_cmd, stderr=devnull) # make quiet for tests
for testrun in (failing_pipeline, pipeline(failing_pipeline, failing_pipeline))
    try
        run(testrun)
    catch err
        @test err isa ProcessFailedException
        errmsg = sprint(showerror, err)
        @test occursin(string(failing_cmd), errmsg)
    end
end

# issue #13616
@test_throws(ProcessFailedException, collect(eachline(failing_pipeline)))


# make sure windows_verbatim strips quotes
if Sys.iswindows()
    @test read(`cmd.exe /c dir /b spawn.jl`, String) == read(Cmd(`cmd.exe /c dir /b "\"spawn.jl\""`, windows_verbatim=true), String)
end

# make sure Cmd is nestable
@test string(Cmd(Cmd(`ls`, detach=true))) == "Cmd(`ls`; detach=true)"

# equality tests for Cmd
@test Base.Cmd(``) == Base.Cmd(``)
@test Base.Cmd(`lsof -i :9090`) == Base.Cmd(`lsof -i :9090`)
@test Base.Cmd(`$echocmd test`) == Base.Cmd(`$echocmd test`)
@test Base.Cmd(``) != Base.Cmd(`$echocmd test`)
@test Base.Cmd(``, ignorestatus=true) != Base.Cmd(``, ignorestatus=false)
@test Base.Cmd(``, dir="TESTS") != Base.Cmd(``, dir="TEST")
@test Base.Set([``, ``]) == Base.Set([``])
@test Set([``, echocmd]) != Set([``, ``])
@test Set([echocmd, ``, ``, echocmd]) == Set([echocmd, ``])

# env handling (#32454)
@test Cmd(`foo`, env=Dict("A"=>true)).env == ["A=true"]
@test Cmd(`foo`, env=["A=true"]).env      == ["A=true"]
@test Cmd(`foo`, env=("A"=>true,)).env    == ["A=true"]
@test Cmd(`foo`, env=["A"=>true]).env     == ["A=true"]
@test Cmd(`foo`, env=nothing).env         === nothing

# mixed value types in env pairs (#56780)
@test Cmd(`foo`, env=("A"=>1, "B"=>"two")).env == ["A=1", "B=two"]
@test Cmd(`foo`, env=["A"=>1, "B"=>"two"]).env == ["A=1", "B=two"]
@test setenv(`foo`, "A"=>1, "B"=>"two").env    == ["A=1", "B=two"]

# uid/gid - exercise code path with current effective ids (doesn't test privilege change)
if !Sys.iswindows()
    @test success(setuid(setgid(`$(Base.julia_cmd()) -e "exit(0)"`, Libc.getegid()), Libc.geteuid()))
    # test show method for uid/gid
    cmd_gid = setgid(`echo test`, 1000)
    @test string(cmd_gid) == "setgid(`echo test`, 1000)"
    cmd_uid = setuid(`echo test`, 1001)
    @test string(cmd_uid) == "setuid(`echo test`, 1001)"
    cmd_both = setuid(setgid(`echo test`, 1000), 1001)
    @test string(cmd_both) == "setgid(setuid(`echo test`, 1001), 1000)"
    @test string(setuid(setgid(`echo test`, typemax(UInt32)), 0x80000000)) ==
        "setgid(setuid(`echo test`, 2147483648), 4294967295)"
end

@testset "show Cmd process options" begin
    @test repr(Cmd(`echo`; ignorestatus=true)) == "Cmd(`echo`; ignorestatus=true)"
    @test repr(setenv(Cmd(`echo`; detach=true, windows_hide=true); dir="/tmp")) ==
        "setenv(Cmd(`echo`; detach=true, windows_hide=true); dir=\"/tmp\")"
    for ignorestatus in (false, true), detach in (false, true),
            windows_verbatim in (false, true), windows_hide in (false, true)
        cmd = setcpuaffinity(Cmd(`echo 'a b'`; ignorestatus, detach, windows_verbatim, windows_hide), [1])
        @test eval(Meta.parse(repr(cmd))) == cmd
    end
end

# Cmd equality and hashing take CPU affinity into account
let a = setcpuaffinity(`ls`, [1]), b = `ls`
    @test a != b
    @test hash(a) != hash(b)
    @test a == setcpuaffinity(`ls`, [1])
    @test hash(a) == hash(setcpuaffinity(`ls`, [1]))
end

# test redaction of sensitive env vars in Cmd display
@testset "Cmd env display redaction" begin
    cmd = setenv(`echo`, "API_KEY" => "secret123", "PATH" => "/usr/bin",
                 "DATABASE_PASSWORD" => "hunter2", "GITHUB_PAT" => "ghp_abc",
                 "DB_PW" => "pass", "MY_JWT" => "eyJ", "MONKEY" => "banana")

    # default :redact mode — sensitive keys only, non-sensitive with values
    s = repr(cmd)
    @test contains(s, "\"API_KEY\"")
    @test contains(s, "\"DATABASE_PASSWORD\"")
    @test contains(s, "\"GITHUB_PAT\"")
    @test contains(s, "\"DB_PW\"")
    @test contains(s, "\"MY_JWT\"")
    @test !contains(s, "secret123")
    @test !contains(s, "hunter2")
    @test !contains(s, "ghp_abc")
    @test contains(s, "PATH=/usr/bin")
    @test contains(s, "MONKEY=banana")

    # component matching avoids false positives
    @test !Base.is_sensitive_env_name("PATH")
    @test !Base.is_sensitive_env_name("MONKEY")
    @test !Base.is_sensitive_env_name("SPAWN")
    @test Base.is_sensitive_env_name("API_KEY")
    @test Base.is_sensitive_env_name("GITHUB_PAT")
    @test Base.is_sensitive_env_name("DB_PW")
    @test Base.is_sensitive_env_name("AUTH_TOKEN")

    # :all mode — show all values
    s_all = repr(cmd, context=:show_env=>:all)
    @test contains(s_all, "secret123")
    @test contains(s_all, "hunter2")
    @test contains(s_all, "ghp_abc")
    @test contains(s_all, "PATH=/usr/bin")

    # :keys mode — all vars show key only
    s_keys = repr(cmd, context=:show_env=>:keys)
    @test contains(s_keys, "\"API_KEY\"")
    @test contains(s_keys, "\"PATH\"")
    @test !contains(s_keys, "/usr/bin")
    @test !contains(s_keys, "secret123")

    # :none mode — no env block
    s_none = repr(cmd, context=:show_env=>:none)
    @test !contains(s_none, "setenv")
    @test contains(s_none, "`echo`")

    # :none mode with dir still shows dir
    cmd_dir = setenv(`echo`, "API_KEY" => "secret"; dir="/tmp")
    s_none_dir = repr(cmd_dir, context=:show_env=>:none)
    @test contains(s_none_dir, "setenv")
    @test contains(s_none_dir, "dir=")
    @test !contains(s_none_dir, "API_KEY")

    # JULIA_SHOW_ENV env var
    withenv("JULIA_SHOW_ENV" => "all") do
        s = repr(cmd)
        @test contains(s, "secret123")
        @test contains(s, "hunter2")
    end
    withenv("JULIA_SHOW_ENV" => "none") do
        s = repr(cmd)
        @test !contains(s, "setenv")
    end
    withenv("JULIA_SHOW_ENV" => "keys") do
        s = repr(cmd)
        @test !contains(s, "/usr/bin")
        @test contains(s, "\"PATH\"")
    end

    # IOContext overrides env var
    withenv("JULIA_SHOW_ENV" => "all") do
        s = repr(cmd, context=:show_env=>:redact)
        @test !contains(s, "secret123")
        @test contains(s, "PATH=/usr/bin")
    end

    # names starting with a multi-byte character
    @test repr(setenv(`env`, "é" => "1")) == "setenv(`env`,[\"é=1\"])"
    @test repr(setenv(`env`, "é" => "1"), context=:show_env=>:keys) == "setenv(`env`,[\"é\"])"
    # JET.@test_call show(::IOBuffer, ::Cmd)
end

# test for interpolation of Cmd
let c = setenv(`x`, "A"=>true)
    @test (`$c a`).env == String["A=true"]
    @test (`"$c" a`).env == String["A=true"]
    @test_throws ArgumentError `a $c`
    @test (`$(c.exec) a`).env === nothing
    @test_throws ArgumentError `"$c "`
end

# Interaction of cmd parsing with var syntax (#32408)
let var = "x", vars="z"
    @test `ls $var` == Cmd(["ls", "x"])
    @test `ls $vars` == Cmd(["ls", "z"])
    @test `ls $var"y"` == Cmd(["ls", "xy"])
    @test `ls "'$var'"` == Cmd(["ls", "'x'"])
    @test `ls $var "y"` == Cmd(["ls", "x", "y"])
end

# equality tests for AndCmds
@test Base.AndCmds(`$echocmd abc`, `$echocmd def`) == Base.AndCmds(`$echocmd abc`, `$echocmd def`)
@test Base.AndCmds(`$echocmd abc`, `$echocmd def`) != Base.AndCmds(`$echocmd abc`, `$echocmd xyz`)

# test for correct error when an empty command is spawned (Issue 19094)
@test_throws ArgumentError run(Base.Cmd(``))
@test_throws ArgumentError run(Base.AndCmds(``, ``))
@test_throws ArgumentError run(Base.AndCmds(``, `$truecmd`))
@test_throws ArgumentError run(Base.AndCmds(`$truecmd`, ``))

# tests for reducing over collection of Cmd
@test_throws "reducing over an empty collection is not allowed" reduce(&, Base.AbstractCmd[])
@test_throws "reducing over an empty collection is not allowed" reduce(&, Base.Cmd[])
@test reduce(&, [`$echocmd abc`, `$echocmd def`, `$echocmd hij`]) == `$echocmd abc` & `$echocmd def` & `$echocmd hij`

# readlines(::Cmd), accidentally broken in #20203
let str = "foo\nbar"
    @test readlines(`$echocmd $str`) == split(str)
end

# issue #19864 (PR #20497)
let c19864 = readchomp(pipeline(ignorestatus(
        `$exename -e '
            struct Error19864 <: Exception; end
            Base.showerror(io::IO, e::Error19864) = print(io, "correct19864")
            throw(Error19864())'`),
    stderr=catcmd))
    @test occursin("ERROR: correct19864", c19864)
end

# accessing the command elements as an array or iterator:
let c = `ls -l "foo bar"`
    @test collect(c) == ["ls", "-l", "foo bar"]
    @test collect(Iterators.reverse(c)) == reverse!(["ls", "-l", "foo bar"])
    @test first(c) == "ls" == c[1]
    @test last(c) == "foo bar" == c[3] == c[end]
    @test c[1:2] == ["ls", "-l"]
    @test eltype(c) == String
    @test length(c) == 3
    @test eachindex(c) == 1:3
end

## Deadlock in spawning a cmd (#22832)
let out = Pipe(), inpt = Pipe()
    Base.link_pipe!(out, reader_supports_async=true)
    Base.link_pipe!(inpt, writer_supports_async=true)
    p = run(pipeline(catcmd, stdin=inpt, stdout=out, stderr=devnull), wait=false)
    t = @async begin # feed cat with 2 MB of data (zeros)
        write(inpt, zeros(UInt8, 1048576 * 2))
        close(inpt)
    end
    sleep(1) # give cat a chance to fill the write buffer for stdout
    close(inpt.out)
    close(out.in) # make sure we can still close the write end
    @test sizeof(read(out)) == 1048576 * 2 # make sure we get all the data
    @test success(p)
    wait(t)
end

# `kill` error conditions
let p = run(`$sleepcmd 100`, wait=false)
    # Should throw on invalid signals
    @test_throws Base.IOError kill(p, typemax(Cint))
    kill(p)
    wait(p)
    # Should not throw if already dead
    kill(p)
end

@testset "signal numbers and names" begin
    if !Sys.iswindows()
        for name in (:SIGHUP, :SIGINT, :SIGQUIT, :SIGKILL, :SIGUSR1, :SIGUSR2, :SIGPIPE, :SIGALRM,
                     :SIGTERM, :SIGCHLD, :SIGCONT, :SIGWINCH, :SIGINFO)
            name === :SIGINFO && !Sys.isbsd() && continue
            @test Base.signal_name(getglobal(Base, name)) == String(name)
        end
    end
    @test Base.signal_name(0) === nothing
    @test Base.signal_name(typemax(Int)) === nothing
    if Sys.islinux()
        @test 32 < Base.sigrtmin() < Base.sigrtmax()
        @test Base.signal_name(Base.sigrtmin() + 2) == "SIGRTMIN+2"
    elseif Sys.isapple() || Sys.iswindows()
        @test_throws ErrorException Base.sigrtmin()
    end
end

# `kill` by process ID
let p = run(`$sleepcmd 100`, wait=false)
    kill(getpid(p), 0) # only checks that the process exists
    @test_throws Base.IOError kill(getpid(p), typemax(Cint))
    kill(getpid(p))
    wait(p)
    @test !success(p)
    @test_throws Base.IOError kill(getpid(p))
end

# Second return of shell_parse
let s = "   \$abc   "
    @test Base.shell_parse(s)[2] === findfirst('a', s)
    s = "abc def"
    @test Base.shell_parse(s)[2] === findfirst('d', s)
    s = "abc 'de'f\"\"g"
    @test Base.shell_parse(s)[2] === findfirst('\'', s)
    s = "abc \$x'de'f\"\"g"
    @test Base.shell_parse(s)[2] === findfirst('\'', s)
    s = "abc def\$x'g'"
    @test Base.shell_parse(s)[2] === findfirst('\'', s)
    s = "abc def\$x "
    @test Base.shell_parse(s)[2] === findfirst('x', s)
    s = "abc \$(d)ef\$(x "
    @test Base.shell_parse(s)[2] === findfirst('x', s) - 1
end

# Logging macros should not output to finalized streams (#26687)
let
    cmd = `$exename -e 'finalizer(x->@info(x), "Hello")'`
    output = readchomp(pipeline(cmd, stderr=catcmd))
    @test occursin("Info: Hello", output)
end

# Sys.which() testing
psep = if Sys.iswindows() ";" else ":" end
withenv("PATH" => "$(Sys.BINDIR)$(psep)$(ENV["PATH"])") do
    julia_exe = joinpath(Sys.BINDIR, Base.julia_exename())
    @test Sys.which(Base.julia_exename()) == abspath(julia_exe)
    @test Sys.which(julia_exe) == abspath(julia_exe)
end

# Check that which behaves correctly when passed an empty string
@test isnothing(Base.Sys.which(""))


mktempdir() do dir
    withenv("PATH" => "$(dir)$(psep)$(ENV["PATH"])") do
        # Test that files lacking executable permissions fail Sys.which
        # but only on non-Windows systems, as Windows doesn't care...
        foo_path = joinpath(dir, "foo")
        touch(foo_path)
        chmod(foo_path, 0o777)
        if !Sys.iswindows()
            @test Sys.which("foo") == abspath(foo_path)
            @test Sys.which(foo_path) == abspath(foo_path)

            chmod(foo_path, 0o666)
            @test Sys.which("foo") === nothing
            @test Sys.which(foo_path) === nothing
        end

    end

    # Ensure these tests are done only with a PATH of known contents
    withenv("PATH" => "$(dir)") do
        # Test that completely missing files also return nothing
        @test Sys.which("this_is_not_a_command") === nothing

        # Check that which behaves correctly when passed a blank string
        @test isnothing(Base.Sys.which(" "))
    end
end

mktempdir() do dir
    withenv("PATH" => "$(joinpath(dir, "bin1"))$(psep)$(joinpath(dir, "bin2"))$(psep)$(ENV["PATH"])") do
        # Test that we have proper priorities
        mkpath(joinpath(dir, "bin1"))
        mkpath(joinpath(dir, "bin2"))
        foo1_path = joinpath(dir, "bin1", "foo")
        foo2_path = joinpath(dir, "bin2", "foo")

        # On windows, we find things with ".exe" and ".com"
        if Sys.iswindows()
            foo1_path *= ".exe"
            foo2_path *= ".com"
        end

        touch(foo1_path)
        touch(foo2_path)
        chmod(foo1_path, 0o777)
        chmod(foo2_path, 0o777)
        @test Sys.which("foo") == abspath(foo1_path)

        # chmod() doesn't change which() on Windows, so don't bother to test that
        if !Sys.iswindows()
            chmod(foo1_path, 0o666)
            @test Sys.which("foo") == abspath(foo2_path)
            chmod(foo1_path, 0o777)
        end

        if Sys.iswindows()
            # On windows, check that pwd() takes precedence, except when we provide a path
            cd(joinpath(dir, "bin2")) do
                @test Sys.which("foo") == abspath(foo2_path)
                @test Sys.which(foo1_path) == abspath(foo1_path)
            end
        end

        # Check that "bin1/bar" will actually run "bin1/bar"
        bar_path = joinpath(dir, "bin1", "bar")
        if Sys.iswindows()
            bar_path *= ".exe"
        end

        touch(bar_path)
        chmod(bar_path, 0o777)
        cd(dir) do
            p = Sys.which(joinpath("bin1", "bar"))
            @test p == abspath("bin1", basename(bar_path))
            @test Base.samefile(p, bar_path)
        end
    end
end

# Issue #27550: make sure `peek` works when slurping a Char from an AbstractPipe
open(`$catcmd`, "r+") do f
    t = @async begin
        write(f, "δ")
        close(f.in)
    end
    @test read(f, Char) == 'δ'
    wait(t)
end

# issue #32193
mktemp() do path, io
    redirect_stderr(io) do
        @test_throws ProcessFailedException open(identity, `$catcmd _doesnt_exist__111_`, read=true)
    end
end

let text = "input-test-text"
    b = PipeBuffer()
    proc = open(Base.CmdRedirect(Base.CmdRedirect(```$exename -E '
                    in14 = Base.open(RawFD(14))
                    out15 = Base.open(RawFD(15))
                    write(out15, in14)'```,
                IOBuffer(text), 14, true),
            b, 15, false), "r")
    @test read(proc, String) == string(length(text), '\n')
    @test success(proc)
    @test String(take!(b)) == text

    out = Base.BufferStream()
    proc = run(catcmd, IOBuffer(text), out, wait=false)
    @test proc.out === out
    @test success(proc)
    closewrite(out)
    @test read(out, String) == text

    out = PipeBuffer()
    proc = run(catcmd, IOBuffer(SubString(text)), out)
    @test success(proc)
    @test proc.out === proc.err === proc.in === devnull
    @test String(take!(out)) == text
end


@test repr(Base.CmdRedirect(``, devnull, 0, false)) == "pipeline(``, stdin>Base.DevNull())"
@test repr(Base.CmdRedirect(``, devnull, 1, true)) == "pipeline(``, stdout<Base.DevNull())"
@test repr(Base.CmdRedirect(``, devnull, 11, true)) == "pipeline(``, 11<Base.DevNull())"

@testset "show pipelines and redirects in backtick syntax" begin
    @test repr(`echo hello | sort`) == "`echo hello | sort`"
    @test repr(`a | b | c`) == "`a | b | c`"
    @test repr(`cat < in.txt`) == "`cat < in.txt`"
    @test repr(`ls > out.txt`) == "`ls > out.txt`"
    @test repr(`ls >> out.txt`) == "`ls >> out.txt`"
    @test repr(`make 2> errs.txt`) == "`make 2> errs.txt`"
    @test repr(`make 2>> errs.txt`) == "`make 2>> errs.txt`"
    @test repr(`sort 2> e.txt > o.txt < i.txt`) == "`sort 2> e.txt > o.txt < i.txt`"
    @test repr(pipeline(`sort`, stdin="i.txt", stdout="o.txt", stderr="e.txt")) == "`sort < i.txt > o.txt 2> e.txt`"
    @test repr(`sort > o.txt 2>&1`) == "`sort > o.txt 2>&1`"
    @test repr(`sort 2>& 1 > o.txt`) == "`sort 2>&1 > o.txt`"
    @test repr(`sort >&2 <&0 2<&1`) == "`sort >&2 <&0 2<&1`"
    @test repr(`sort 0>&1`) == "`sort 0>&1`"
    @test repr(`a 2>&1 | b`) == "`a 2>&1 | b`"
    @test repr(`a < i.txt | b 2> e.txt | c > o.txt`) == "`a < i.txt | b 2> e.txt | c > o.txt`"
    @test repr(`cat 'a b' > 'c d|e'`) == "`cat 'a b' > 'c d|e'`"
    @test repr(`cat > '~x'`) == "`cat > '~x'`"
    @test repr(pipeline(`a`, "out`s")) == "`a > out\\`s`"
    @test repr(`a 2>/dev/null <'/dev/null' >>/dev/null`) == "`a 2> /dev/null < /dev/null > /dev/null`"
    @test repr(pipeline(`a`, stdout=devnull)) == "`a > /dev/null`"
    # A pipeline's stdin is its first command's, and its stdout its last command's.
    @test repr(pipeline(pipeline(`a`, `b`), stdin="i.txt", stdout="o.txt")) == "`a < i.txt | b > o.txt`"
    # Redirects are shown in the order they are applied, outermost first.
    @test repr(pipeline(`a 2>&1`, stdout="o.txt")) == "`a > o.txt 2>&1`"
    # A stream can be redirected only once in backticks, and `>&` around a pipeline names
    # a stream outside of it, which backticks cannot express.
    @test repr(pipeline(pipeline(`a`, stdout="inner.txt"), stdout="outer.txt")) ==
        "pipeline(`a > inner.txt`, stdout>Base.FileRedirect(\"outer.txt\", false))"
    @test repr(Base.CmdRedirect(`a | b`, Base.DupRedirect(2), 1, false)) ==
        "pipeline(`a | b`, stdout>Base.DupRedirect(2))"
    # Everything else keeps the `pipeline(...)` form.
    @test repr(pipeline(pipeline(`a`, `b`), stderr="e.txt")) == "pipeline(`a | b`, stderr>Base.FileRedirect(\"e.txt\", false))"
    @test repr(pipeline(`a`, stderr=`b`)) == "pipeline(`a`, stderr=`b`)"
    @test repr(pipeline(`a`, stderr="/dev/null")) == "pipeline(`a`, stderr>Base.FileRedirect(\"/dev/null\", false))"
    @test repr(pipeline(`a`, stdout=IOBuffer())) |> startswith("pipeline(`a`, stdout>")
    @test repr(pipeline(Cmd(`a`, dir="/tmp"), `b`)) == "pipeline(setenv(`a`; dir=\"/tmp\"), stdout=`b`)"
    @test repr(pipeline(Cmd(`a`; ignorestatus=true), `b`)) == "pipeline(Cmd(`a`; ignorestatus=true), stdout=`b`)"
    @test repr(pipeline(`a` & `b`, `c`)) == "pipeline(`a` & `b`, stdout=`c`)"
    @test repr(Base.CmdRedirect(`a`, Base.FileRedirect("", false), 1)) |> startswith("pipeline(")
    # Shown commands parse back to themselves.
    for str in ("echo hello | sort", "a < i.txt | b 2>> e.txt | c >> o.txt", "cat '~x' > '~y'",
                "cat '{a,b}' > 'x|y'")
        cmd = eval(Meta.parse("`" * str * "`"))
        @test repr(eval(Meta.parse(repr(cmd)))) == repr(cmd)
    end
end


# Issue #37070
@testset "addenv()" begin
    cmd = Cmd(`$shcmd -c "echo \$FOO \$BAR"`, env=Dict("FOO" => "foo"))
    @test strip(String(read(cmd))) == "foo"
    cmd = addenv(cmd, "BAR" => "bar")
    @test strip(String(read(cmd))) == "foo bar"
    cmd = addenv(cmd, Dict("FOO" => "bar"))
    @test strip(String(read(cmd))) == "bar bar"
    cmd = addenv(cmd, ["FOO=baz"])
    @test strip(String(read(cmd))) == "baz bar"

    # Test that `addenv()` works properly with `inherit`
    withenv("FOO" => "foo", "BAR" => nothing) do
        cmd = Cmd(`$shcmd -c "echo \$FOO \$BAR"`)
        @test strip(String(read(cmd))) == "foo"

        cmd2 = addenv(cmd, "BAR" => "bar"; inherit=false)
        @test strip(String(read(cmd2))) == "bar"

        cmd2 = addenv(cmd, "BAR" => "bar"; inherit=true)
        @test strip(String(read(cmd2))) == "foo bar"

        # Changing the environment doesn't affect the command,
        # because it was baked in at `addenv()` time
        withenv("FOO" => "baz") do
            @test strip(String(read(cmd2))) == "foo bar"
        end

        # Even with inheritance, `addenv()` dominates:
        cmd2 = addenv(cmd, "FOO" => "foo2", "BAR" => "bar"; inherit=true)
        @test strip(String(read(cmd2))) == "foo2 bar"
    end
    # Keys with value === nothing are deleted
    cmd = Cmd(`$shcmd -c "echo \$FOO \$BAR"`, env=Dict("FOO" => "foo", "BAR" => "bar"))
    cmd2 = addenv(cmd, "FOO" => nothing)
    @test strip(String(read(cmd2))) == "bar"
    # addenv keeps the cmd's dir (#42131)
    dir = joinpath(pwd(), "dir")
    cmd = addenv(setenv(`julia`; dir=dir), Dict())
    @test cmd.dir == dir

    @test addenv(``, ["a=b=c"], inherit=false).env == ["a=b=c"]
    cmd = addenv(``, "a"=>"b=c", inherit=false)
    @test cmd.env == ["a=b=c"]
    cmd = addenv(cmd, "b"=>"b")
    @test issetequal(cmd.env, ["b=b", "a=b=c"])
    # names starting with a multi-byte character
    cmd = addenv(setenv(``, "é" => "1"), "A" => "2"; inherit=false)
    @test issetequal(cmd.env, ["é=1", "A=2"])
    @test addenv(``, ["éa=1"], inherit=false).env == ["éa=1"]
end

@testset "setenv with dir (with tests for #42131)" begin
    dir1 = joinpath(pwd(), "dir1")
    dir2 = joinpath(pwd(), "dir2")
    cmd = Cmd(`julia`; dir=dir1)
    @test cmd.dir == dir1
    @test Cmd(cmd).dir == dir1
    @test Cmd(cmd; dir=dir2).dir == dir2
    @test Cmd(cmd; dir="").dir == ""
    @test setenv(cmd).dir == dir1
    @test setenv(cmd; dir=dir2).dir == dir2
    @test setenv(cmd; dir="").dir == ""
    @test setenv(cmd, "FOO"=>"foo").dir == dir1
    @test setenv(cmd, "FOO"=>"foo"; dir=dir2).dir == dir2
    @test setenv(cmd, "FOO"=>"foo"; dir="").dir == ""
    @test setenv(cmd, Dict("FOO"=>"foo")).dir == dir1
    @test setenv(cmd, Dict("FOO"=>"foo"); dir=dir2).dir == dir2
    @test setenv(cmd, Dict("FOO"=>"foo"); dir="").dir == ""
end


# clean up busybox download
if Sys.iswindows()
    rm(busybox, force=true)
end


# test (t)csh escaping if tcsh is installed
cshcmd = "/bin/tcsh"
if isfile(cshcmd)
    csh_echo(s) = chop(read(Cmd([cshcmd, "-c",
                                 "echo " * Base.shell_escape_csh(s)]), String))
    csh_test(s) = csh_echo(s) == s
    @testset "shell_escape_csh" begin
        for s in ["", "-a/b", "'", "'£\"", join(' ':'~') ^ 2,
                  "\t", "\n", "'\n", "\"\n", "'\n\n\""]
            @test csh_test(s)
        end
    end
end

@test Base.shell_escape_csh() == Base.shell_escape_csh(``) == ""

@testset "shell escaping on Windows" begin
    # Note  argument A can be parsed both as A or "A".
    # We do not test that the parsing satisfies either of these conditions.
    # In other words, tests may fail even for valid parsing.
    # This is done to avoid overly verbose tests.

    # input :
    # output: ""
    @test Base.escape_microsoft_c_args("") == "\"\""

    @test Base.escape_microsoft_c_args("A") == "A"

    @test Base.escape_microsoft_c_args(`A`) == "A"

    @test Base.escape_microsoft_c_args() == Base.escape_microsoft_c_args(``) == ""

    # input : hello world
    # output: "hello world"
    @test Base.escape_microsoft_c_args("hello world") == "\"hello world\""

    # input : hello  world
    # output: "hello  world"
    @test Base.escape_microsoft_c_args("hello\tworld") == "\"hello\tworld\""

    # input : hello"world
    # output: "hello\"world" (also valid) hello\"world
    @test Base.escape_microsoft_c_args("hello\"world") == "\"hello\\\"world\""

    # input : hello""world
    # output: "hello\"\"world" (also valid) hello\"\"world
    @test Base.escape_microsoft_c_args("hello\"\"world") == "\"hello\\\"\\\"world\""

    # input : hello\world
    # output: hello\world
    @test Base.escape_microsoft_c_args("hello\\world") == "hello\\world"

    # input : hello\\world
    # output: hello\\world
    @test Base.escape_microsoft_c_args("hello\\\\world") == "hello\\\\world"

    # input : hello\"world
    # output: "hello\"world" (also valid) hello\"world
    @test Base.escape_microsoft_c_args("hello\\\"world") == "\"hello\\\\\\\"world\""

    # input : hello\\"world
    # output: "hello\\\\\"world" (also valid) hello\\\\\"world
    @test Base.escape_microsoft_c_args("hello\\\\\"world")  == "\"hello\\\\\\\\\\\"world\""

    # input : hello world\
    # output: "hello world\\"
    @test Base.escape_microsoft_c_args("hello world\\") == "\"hello world\\\\\""

    # input : A\B
    # output: A\B
    @test Base.escape_microsoft_c_args("A\\B") == "A\\B"

    # input : [A\, B]
    # output: "A\ B"
    @test Base.escape_microsoft_c_args("A\\", "B") == "A\\ B"

    # input : A"B
    # output: "A\"B"
    @test Base.escape_microsoft_c_args("A\"B") ==  "\"A\\\"B\""

    # input : [A B\, C]
    # output: "A B\\" C
    @test Base.escape_microsoft_c_args("A B\\", "C") == "\"A B\\\\\" C"

    # input : [A "B, C]
    # output: "A \"B" C
    @test Base.escape_microsoft_c_args("A \"B", "C") == "\"A \\\"B\" C"

    # input : [A B\, C]
    # output: "A B\\" C
    @test Base.escape_microsoft_c_args("A B\\", "C") == "\"A B\\\\\" C"

    # input :[A\ B\, C]
    # output: "A\ B\\" C
    @test Base.escape_microsoft_c_args("A\\ B\\", "C") == "\"A\\ B\\\\\" C"

    # input : [A\ B\, C, D K]
    # output: "A\ B\\" C "D K"
    @test Base.escape_microsoft_c_args("A\\ B\\", "C", "D K") == "\"A\\ B\\\\\" C \"D K\""

    # shell_escape_wincmd
    @test Base.shell_escape_wincmd("") == ""
    @test Base.shell_escape_wincmd("\"") == "^\""
    @test Base.shell_escape_wincmd("\"\"") == "\"\""
    @test Base.shell_escape_wincmd("\"\"\"") == "\"\"^\""
    @test Base.shell_escape_wincmd("\"\"\"\"") == "\"\"\"\""
    @test Base.shell_escape_wincmd("a^\"^o\"^u\"") == "a^^\"^o\"^^u^\""
    @test Base.shell_escape_wincmd("ä^\"^ö\"^ü\"") == "ä^^\"^ö\"^^ü^\""
    @test Base.shell_escape_wincmd("@@()!^<>&|\"") == "^@@^(^)^!^^^<^>^&^|^\""
    @test_throws ArgumentError Base.shell_escape_wincmd("\0")
    @test_throws ArgumentError Base.shell_escape_wincmd("\r")
    @test_throws ArgumentError Base.shell_escape_wincmd("\n")

    # combined tests of shell_escape_wincmd and escape_microsoft_c_args
    @test Base.shell_escape_wincmd(Base.escape_microsoft_c_args(
        "julia", "-e", "println(ARGS)", raw"He said \"a^2+b^2=c^2\"!" )) ==
            "julia -e println^(ARGS^) \"He said \\\"a^^2+b^^2=c^^2\\\"!\""

    ascii95 = String(range(' ',stop='~')); # all printable ASCII characters
    args = ["ab ^` c", " \" ", "\"", ascii95, ascii95,
            "\"\\\"\\", "", "|", "&&", ";"];
    @test Base.shell_escape_wincmd(Base.escape_microsoft_c_args(args...)) == "\"ab ^` c\" \" \\\" \" \"\\\"\" \" !\\\"#\$%^&'^(^)*+,-./0123456789:;^<=^>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^^_`abcdefghijklmnopqrstuvwxyz{^|}~\" \" ^!\\\"#\$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~\" \"\\\"\\\\\\\"\\\\\" \"\" ^| ^&^& ;"
end

# effects for Cmd construction
for f in (() -> `a b c`, () -> `a a$("bb")a $("c")`)
    effects = Base.infer_effects(f)
    @test Core.Compiler.is_effect_free(effects)
    @test Core.Compiler.is_terminates(effects)
    @test Core.Compiler.is_noub(effects)
    @test !Core.Compiler.is_consistent(effects)
end
let effects = Base.infer_effects(x -> `a $x`, (Any,))
    @test !Core.Compiler.is_effect_free(effects)
    @test !Core.Compiler.is_terminates(effects)
    @test !Core.Compiler.is_noub(effects)
    @test !Core.Compiler.is_consistent(effects)
end

# Test that Cmd accepts various AbstractStrings
@testset "AbstractStrings" begin
    args = split("-l /tmp")
    @assert eltype(args) != String
    @test Cmd(["ls", args...]) == `ls -l /tmp`
end

let buf = IOBuffer()
    run(pipeline(`$(Base.julia_cmd()) -e 'println(Base.PipeEndpoint(RawFD(3)), "Hello")'`, 3=>buf))
    @test String(take!(buf)) == "Hello\n"
end

# Test passing a pipe server as an additional fd
@testset "Pipe server as additional fd" begin
    if !Sys.iswindows()
        # Windows CRT does not support passing server sockets as stdio fds
        mktempdir() do dir
            path = joinpath(dir, "test.sock")
            server = Sockets.PipeServer()
            bind(server, path)
            Base.errormonitor(@async begin
                local client
                while true
                    try
                        client = Sockets.connect(path)
                        break
                    catch e
                        isa(e, Base.IOError) || rethrow(e)
                    end
                    sleep(1)
                end
                println(client, "Hello Socket!")
                closewrite(client)
            end)
            buf = IOBuffer()
            proc = run(`$(Base.julia_cmd()) -e 'using Sockets; s = listen(Sockets.PipeServer(RawFD(3))); c = accept(s); print(read(c, String))'`, devnull, buf, stderr, server)
            close(server)
            @test success(proc)
            @test String(take!(buf)) == "Hello Socket!\n"
        end
    end
end

@testset "copy lines from a stream to another stream" begin
    # `write(stdout, ...)` waits and switches to the other task, so `copyline` must not hold the iolock then
    code = """
    @sync for i in 1:2
        p = Base.link_pipe!(Pipe(); reader_supports_async=true, writer_supports_async=true)
        write(p, "a\\n")
        @async copyline(stdout, p; keep=true)
    end
    """
    buf = IOBuffer()
    p = run(pipeline(`$(Base.julia_cmd()) --startup-file=no -e $code`; stdout=buf, stderr); wait=false)
    timedwait(() -> process_exited(p), 120.0)
    kill(p, Base.SIGKILL) # if it hangs
    @test success(p)
    @test String(take!(buf)) == "a\na\n"
end
