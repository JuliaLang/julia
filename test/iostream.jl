# This file is a part of Julia. License is MIT: https://julialang.org/license

@testset "skipchars for IOStream" begin
    mktemp() do path, file
        function append_to_file(str)
            mark(file)
            print(file, str)
            flush(file)
            reset(file)
        end
        # test it doesn't error on eof
        @test eof(skipchars(isspace, file))

        # test it correctly skips
        append_to_file("    ")
        @test eof(skipchars(isspace, file))

        # test it correctly detects comment lines
        append_to_file("#    \n   ")
        @test eof(skipchars(isspace, file, linecomment='#'))

        # test it stops at the appropriate time
        append_to_file("   not a space")
        @test !eof(skipchars(isspace, file))
        @test read(file, Char) == 'n'

        # test it correctly ignores the contents of comment lines
        append_to_file("  #not a space \n   not a space")
        @test !eof(skipchars(isspace, file, linecomment='#'))
        @test read(file, Char) == 'n'

        # test it correctly handles unicode
        for (byte, char) in zip(1:4, ('@','߷','࿊','𐋺'))
            append_to_file("abcdef$char")
            @test ncodeunits(char) == byte
            @test !eof(skipchars(isletter, file))
            @test read(file, Char) == char
        end
    end
end

@testset "readbytes!" begin
    mktemp() do path, file
        function append_to_file(str)
            mark(file)
            print(file, str)
            flush(file)
            reset(file)
        end
        # Array
        append_to_file("aaaaaaaaaaaaaaaaa")
        # readbytes_some
        b = UInt8[0]
        readbytes!(file, b, all=false)
        @test String(b) == "a"
        # with resizing of b
        b = UInt8[]
        readbytes!(file, b, 2, all=false)
        @test String(b) == "aa"
        # readbytes_all with resizing
        b = UInt8[]
        readbytes!(file, b, 15)
        @test String(b) == "aaaaaaaaaaaaaa"

        # SubArray
        append_to_file("aaaaaaaaaaaaaaaaa")
        # readbytes_some
        b = view(UInt8[0, 0, 0], 2:2)
        readbytes!(file, b, all=false)
        @test String(b) == "a"
        b = view(UInt8[0, 0, 0], 2:3)
        readbytes!(file, b, 2, all=false)
        @test String(b) == "aa"
        b = view(UInt8[0, 0, 0], 1:3)
        readbytes!(file, b, 2, all=false)
        @test b == UInt8['a', 'a', 0]
        @test String(b[1:2]) == "aa"
        # with resizing of b
        b = view(UInt8[0, 0, 0], 1:0)
        @test_throws MethodError readbytes!(file, b, 2, all=false)
        @test isempty(b)
        # readbytes_all
        b = view(UInt8[0, 0, 0], 2:2)
        readbytes!(file, b)
        @test String(b) == "a"
        b = view(UInt8[0, 0, 0], 2:3)
        readbytes!(file, b, 2)
        @test String(b) == "aa"
        b = view(UInt8[0, 0, 0], 1:3)
        readbytes!(file, b, 2)
        @test b == UInt8['a', 'a', 0]
        @test String(b[1:2]) == "aa"
        #  with resizing of b
        b = view(UInt8[0, 0, 0], 1:0)
        @test_throws MethodError readbytes!(file, b, 2)
        @test !islocked(file.lock) # Issue #37218
        @test isempty(b)
    end
end

@testset "issue #18755" begin
    mktemp() do path, io
        write(io, zeros(UInt8, 131073))
        @test position(io) == 131073
        write(io, zeros(UInt8, 131073))
        @test position(io) == 262146
    end
end

if Sys.isunix()
    isdefined(Main, :FakePTYs) || @eval Main include("testhelpers/FakePTYs.jl")
    @testset "read all of a file of unknown size" begin
        # more data in a pipe than fits into the buffer
        mktempdir() do dir
            data = rand(UInt8, 200_000)
            file = joinpath(dir, "file")
            write(file, data)
            fifo = Libc.mkfifo(joinpath(dir, "fifo"))
            writer = run(`sh -c 'cat "$1" > "$2"' sh $file $fifo`, wait=false)
            @test read(fifo) == data
            @test success(writer)
        end
        # a terminal gives one line at a time, and a single empty read at the end (^D)
        Main.FakePTYs.with_fake_pty() do pts, ptm
            terminal = fdio(Base.cconvert(Cint, pts), true)
            write(ptm, "a\nb\n\x04c\n\x04")
            @test read(terminal, String) == "a\nb\n"
            @test read(terminal, String) == "c\n"
            close(terminal)
        end
    end
end

@testset "issue #27951" begin
    a = UInt8[1 3; 2 4]
    s = view(a, [1,2], :)
    mktemp() do path, io
        write(io, s)
        seek(io, 0)
        b = Vector{UInt8}(undef, 4)
        @test readbytes!(io, b) == 4
        @test b == 0x01:0x04
    end
end

@testset "read!/write(::IO, A::StridedArray)" begin
    s1 = reshape(view(rand(UInt8, 16), 1:16), 2, 2, 2, 2)
    s2 = view(s1, 1:2, 1:2, 1:2, 1:2)
    s3 = view(s1, 1:2, 1:2, 1, 1:2)
    mktemp() do path, io
        b = Vector{UInt8}(undef, 17)
        for s::StridedArray in (s3, s1, s2)
            @test write(io, s) == length(s)
            seek(io, 0)
            @test readbytes!(io, b) == length(s)
            seek(io, 0)
            @test view(b, 1:length(s)) == vec(s)
            @test read!(io, fill!(deepcopy(s), 0)) == s
            seek(io, 0)
        end
    end
end

@test Base.open_flags(read=false, write=true, append=false) == (read=false, write=true, create=true, truncate=true, append=false)

@testset "issue #30978" begin
    mktemp() do path, io
        x = rand(UInt8, 100)
        write(path, x)
        # Should not throw OutOfMemoryError
        y = open(f -> read(f, typemax(Int)), path)
        @test x == y

        # Should resize y to right length
        y = zeros(UInt8, 99)
        open(f -> readbytes!(f, y, 101, all=true), path)
        @test x == y
        y = zeros(UInt8, 99)
        open(f -> readbytes!(f, y, 101, all=false), path)
        @test x == y

        # Should never shrink y below original size
        y = zeros(UInt8, 101)
        open(f -> readbytes!(f, y, 102, all=true), path)
        @test y == [x; 0]
        y = zeros(UInt8, 101)
        open(f -> readbytes!(f, y, 102, all=false), path)
        @test y == [x; 0]
    end
end

@testset "peek(::IOStream)" begin
    mktemp() do _, file
        @test_throws EOFError peek(file)
        mark(file)
        write(file, "Lávate las manos")
        flush(file)
        reset(file)
        @test peek(file) == 0x4c
    end
end

@testset "read errors are not the end of the file (#36605)" begin
    errnum(f, args...) = try; f(args...); 0; catch e; e isa SystemError ? e.errnum : rethrow(); end
    out, outio = mktemp()
    reads = [
        eof, peek, read, readavailable, readline, readlines, countlines,
        io -> read(io, String),
        io -> read(io, UInt8),
        io -> read(io, Int32),
        io -> read(io, Char),
        io -> read(io, 10),
        io -> read(io, 10, all=false),
        io -> read(io, 100_000), # more than the size of the buffer
        io -> read(io, 100_000, all=false),
        io -> read!(io, zeros(UInt8, 10)),
        io -> readuntil(io, 0x0a),
        io -> readuntil(io, 'a'),
        io -> readuntil(io, "ab"),
        io -> copyuntil(IOBuffer(), io, 0x0a),
        io -> copyuntil(outio, io, 0x0a),
    ]
    # a file that is not open for reading
    open(tempname(), "w") do io
        for f in reads, _ in 1:2 # trying again does not help
            @test_throws ArgumentError("read failed, IOStream is not readable") f(io)
            @test !islocked(io.lock)
        end
    end
    if Sys.isunix() # elsewhere `open` fails for a directory
        mktempdir() do dir
            for f in reads
                @test errnum(open, f, dir) == Libc.EISDIR
            end
            @test_throws "reading from <file $dir>" read(dir)
            # an error after some data
            for (f, errors) in (
                    (io -> readline(io), [0, Libc.EISDIR]),
                    (io -> read(io, 4), [0, Libc.EISDIR]),
                    (io -> read(io, 4, all=false), [0, 0, Libc.EISDIR]),
                    (io -> read(io, Int32), [0, Libc.EISDIR]),
                    (io -> read(io, UInt8), [0, 0, 0, 0, 0, Libc.EISDIR]),
                    (io -> read(io), [Libc.EISDIR]))
                mktemp() do path, io
                    write(io, "ab\ncd")
                    seekstart(io)
                    peek(io) # read it into the buffer
                    open(d -> Libc.dup(fd(d), fd(io)), dir)
                    @test [errnum(f, io) for _ in errors] == errors
                end
            end
        end
    end
    close(outio)
end

# A socket cannot seek, just like a serial port or a terminal.
Sys.isunix() && @testset "writing after reading without seek (#39727, #50410)" begin
    fds = Vector{Cint}(undef, 2)
    Base.uv_error("socketpair", ccall(:uv_socketpair, Cint,
        (Cint, Cint, Ptr{Cint}, Cint, Cint), 1 #= SOCK_STREAM =#, 0, fds, 0, 0))
    io = fdio(fds[1], true)
    device = open(RawFD(fds[2]))

    # all input was read
    write(device, "hello")
    @test String(read(io, 5)) == "hello"
    write(io, "world")
    flush(io)
    @test String(read(device, 5)) == "world"

    # some input was read ahead, but not used yet
    write(device, "ABCDEFGH")
    @test read(io, Char) == 'A'
    @test write(io, "stop") == 4
    @test write(io, UInt8('!')) == 1
    flush(io)
    @test String(read(device, 5)) == "stop!"
    @test bytesavailable(io) == 7
    write(device, "IJ")
    closewrite(device)
    @test read(io, String) == "BCDEFGHIJ"

    write(io, "end")
    close(io)
    @test read(device, String) == "end"
    close(device)
end

@testset "issue #36004" begin
    f = tempname()
    open(f, "w") do io
        write(io, "test")
    end
    open(f, "r") do io
        @test length(readavailable(io)) > 0
    end
end

@testset "readavailable(::IOStream) refills a buffer that is used up" begin
    mktemp() do path, file
        data = rand(UInt8, 100_000)
        write(file, data)
        close(file)
        for n in (0, 10)
            open(path) do io
                result = read(io, n)
                while true
                    chunk = readavailable(io)
                    isempty(chunk) && break
                    append!(result, chunk)
                end
                @test result == data
                @test eof(io)
            end
        end
        # the buffer can also be full of data that was written
        n = open(length∘readavailable, path)
        @test 0 < n < length(data)
        open(path, "r+") do io
            write(io, zeros(UInt8, n))
            chunk = readavailable(io)
            @test !isempty(chunk)
            @test chunk == data[n .+ eachindex(chunk)]
        end
    end
end

@testset "inference" begin
    @test all(T -> T <: Union{UInt, Int}, Base.return_types(unsafe_write, (IO, Ptr{UInt8}, UInt)))
    @test all(T -> T === Bool, Base.return_types(eof, (IO,)))
end

@testset "access mode of a file descriptor" begin
    mktemp() do path, _
        write(path, "abc")
        for (mode, readable, writable) in (("r", true, false), ("a", false, true), ("r+", true, true))
            open(path, mode) do file
                io = fdio(Base.cconvert(Cint, fd(file)))
                @test isreadable(io) == readable
                @test iswritable(io) == writable
                writable || @test_throws ArgumentError write(io, "x")
                # `fdopen` refuses a mode that the descriptor does not allow
                @test close(Libc.FILE(io)) === nothing
            end
        end
        @test read(path, String) == "abc"
    end
end

@testset "fd" begin
    @test open(fd, tempname(), "w") isa RawFD
end

if Sys.isunix()
    @testset "error of a failed write to a pipe: $f" for (f, name) in ((flush, "flush"), (close, "close"))
        rd, wr = Base.link_pipe(false, false)
        io = fdio(Base.cconvert(Cint, wr), true)
        Base.close_pipe_sync(rd)
        write(io, "x")
        # not `ESPIPE`, from the attempt to move the offset over the unwritten part
        @test_throws SystemError(name, Libc.EPIPE) f(io)
        close(io)
    end
end

@testset "reads from an IOStream that isn't readable (#50584)" begin
    mktempdir() do dir
        path = joinpath(dir, "file")
        write(path, "some text")
        closed = open(path)
        read(closed, UInt8) # puts the rest into the buffer
        close(closed)
        writeonly = open(path, "a")
        write(writeonly, ", and more")
        output = open(joinpath(dir, "output"), "w")
        @test eof(closed)
        for io in (writeonly, closed)
            @test !isreadable(io)
            for f in (read, readavailable, readline, peek,
                      io -> read(io, String),
                      io -> read(io, 3),
                      io -> read(io, 3, all=false),
                      io -> read(io, UInt8),
                      io -> read(io, Int32),
                      io -> read(io, Char),
                      io -> read!(io, zeros(UInt8, 3)),
                      io -> readbytes!(io, zeros(UInt8, 3)),
                      io -> readbytes!(io, zeros(UInt8, 3), all=false),
                      io -> readuntil(io, 0x0a),
                      io -> readuntil(io, 'x'),
                      io -> readuntil(io, 'é'),
                      io -> copyuntil(IOBuffer(), io, 'x'),
                      io -> copyuntil(output, io, 'x'),
                      io -> copyline(IOBuffer(), io))
                @test_throws ArgumentError("read failed, IOStream is not readable") f(io)
                @test !islocked(io.lock)
            end
        end
        close(output)
        # the failed reads leave the stream writable
        write(writeonly, "!")
        close(writeonly)
        @test read(path, String) == "some text, and more!"
    end
end

@testset "closed IOStream (#64218)" begin
    mktemp() do _, file
        close(file)
        @test !iswritable(file)
        @test !isreadable(file)
        @test_throws ArgumentError write(file, "x")
    end
end

@testset "truncate(::IOStream) after reading (#48667)" begin
    # truncating keeps the position, and reading then goes on with what the file contains now
    data = String('a':'z')
    resized(s, n) = first(s, n) * "\0"^max(n - length(s), 0)
    mktemp() do path, file
        for pos in (5, 26), n in (0, 5, 10, 30)
            contents = resized(data, n)
            write(path, data)
            seekstart(file)
            @test read(file, pos) == codeunits(data)[1:pos]
            truncate(file, n)
            @test position(file) == pos
            @test read(file, String) == contents[pos+1:end]

            write(path, data)
            seekstart(file)
            read(file, pos)
            truncate(file, n)
            write(file, "X")
            flush(file)
            @test read(path, String) == resized(contents, pos) * "X" * contents[pos+2:end]

            # with nothing buffered
            write(path, data)
            seek(file, pos)
            truncate(file, n)
            @test bytesavailable(file) == 0
            @test read(file, String) == contents[pos+1:end]
        end
        write(path, data)
        seekend(file)
        truncate(file, 30)
        @test read(file, UInt8) == 0x00
    end

    # a stream that can't seek keeps exactly the data that was read ahead
    if Sys.isunix()
        rd, wr = Base.link_pipe(false, false)
        input = fdio(Base.cconvert(Cint, rd), true)
        output = fdio(Base.cconvert(Cint, wr), true)
        write(output, "abc")
        close(output)
        @test read(input, Char) == 'a'
        @test_throws SystemError truncate(input, 0)
        @test read(input, 2) == b"bc"
        @test_throws SystemError truncate(input, 1024)
        @test bytesavailable(input) == 0
        @test isempty(read(input))
        close(input)
    end
end
