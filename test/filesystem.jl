# This file is a part of Julia. License is MIT: https://julialang.org/license

@testset "open flags of Linux" begin
    if Sys.islinux()
        (; JL_O_DIRECT, JL_O_DIRECTORY, JL_O_NOATIME, JL_O_PATH, JL_O_TMPFILE) = Base.Filesystem
        # not every file system supports these two
        @test JL_O_DIRECT != 0
        @test JL_O_TMPFILE & JL_O_DIRECTORY == JL_O_DIRECTORY != JL_O_TMPFILE
        mktemp() do path, io
            write(path, "abc")
            for flag in (JL_O_NOATIME, JL_O_PATH)
                file = Base.Filesystem.open(path, flag)
                F_GETFL = 3
                flags = ccall(:fcntl, Cint, (RawFD, Cint, Cint...), fd(file), F_GETFL)
                @test flags & flag == flag != 0
                @test filesize(file) == 3
                if flag == JL_O_PATH
                    @test_throws Base.IOError read!(file, zeros(UInt8, 3))
                else
                    @test read!(file, zeros(UInt8, 3)) == b"abc"
                end
                close(file)
            end
        end
    end
end

mktempdir() do dir

    # Create test file
    filename = joinpath(dir, "file.txt")
    text = "123456"
    write(filename, text)

    # test filesystem truncate (shorten)
    file = Base.Filesystem.open(filename, Base.Filesystem.JL_O_RDWR)
    Base.Filesystem.truncate(file, 2)
    text = text[1:2]
    @test length(read(file)) == 2
    close(file)

    # test filesystem truncate (lengthen)
    file = Base.Filesystem.open(filename, Base.Filesystem.JL_O_RDWR)
    Base.Filesystem.truncate(file, 20)
    @test length(read(file)) == 20
    close(file)

    # test filesystem futime
    file = Base.Filesystem.open(filename, Base.Filesystem.JL_O_RDWR)
    Base.Filesystem.futime(file, 1.0, 2.0)
    @test Base.Filesystem.stat(file).mtime == 2.0
    close(file)

    # test filesystem readbytes!
    file = Base.Filesystem.open(filename, Base.Filesystem.JL_O_RDWR)
    res = ones(UInt8, 80)
    Base.Filesystem.readbytes!(file, res)
    @test res == UInt8[text..., (i > 20 for i in (length(text) + 1):length(res))...]
    close(file)

end

@testset "isreadable and iswritable of a `File`" begin
    (; JL_O_RDONLY, JL_O_WRONLY, JL_O_RDWR, JL_O_APPEND) = Base.Filesystem
    mktemp() do path, io
        write(io, "Hello, world!")
        close(io)
        for (flags, readable, writable) in ((JL_O_RDONLY, true, false),
                                            (JL_O_WRONLY, false, true),
                                            (JL_O_WRONLY | JL_O_APPEND, false, true),
                                            (JL_O_RDWR, true, true),
                                            (JL_O_RDWR | JL_O_APPEND, true, true))
            f = Base.Filesystem.open(path, flags)
            @test isreadable(f) == readable
            @test iswritable(f) == writable
            @test isreadonly(f) == (readable && !writable)
            # a `File` made from a handle does not know the flags
            f2 = Base.Filesystem.File(Libc.dup(fd(f)))
            @test isreadable(f2) == readable
            @test iswritable(f2) == writable
            close(f2)
            if !Sys.iswindows() # there, `Libc.FILE` does not support `File`
                file = Libc.FILE(f)
                @test position(file) == 0
                close(file)
            end
            close(f)
            @test !isreadable(f)
            @test !iswritable(f)
        end
    end
end

import Base.Filesystem: S_IRUSR, S_IRGRP, S_IROTH
@testset "types of permission mask constants" begin
    @test S_IRUSR & ~S_IRGRP == S_IRUSR
    @test typeof(S_IRUSR) == typeof(S_IRGRP) == typeof(S_IROTH)
end

@testset "sendfile between `File`s" begin
    mktempdir() do dir
        src, dst = joinpath(dir, "src"), joinpath(dir, "dst")
        write(src, "123456")
        function copy_range(offset, bytes)
            s = Base.Filesystem.open(src, Base.JL_O_RDONLY)
            d = Base.Filesystem.open(dst, Base.JL_O_WRONLY | Base.JL_O_CREAT | Base.JL_O_TRUNC, 0o600)
            try
                Base.Filesystem.sendfile(d, s, Int64(offset), bytes)
            finally
                close(s)
                close(d)
            end
            return read(dst, String)
        end
        @test copy_range(0, 6) == "123456"
        @test copy_range(1, 3) == "234"
        @test copy_range(0, 0) == ""
        # more than libuv accepts at once, and more than there is
        @test copy_range(0, typemax(Int)) == "123456"
        @test copy_range(2, typemax(Int)) == "3456"

        if Sys.isunix()
            # A file size limit stands in for a full disk: the system copies a part of the data
            # and only reports an error for the rest. It is for the whole process, so use another one.
            script = raw"""
                using Base.Filesystem: open, sendfile, JL_O_RDONLY, JL_O_WRONLY, JL_O_CREAT, JL_O_TRUNC
                s = open(ARGS[1], JL_O_RDONLY)
                d = open(ARGS[2], JL_O_WRONLY | JL_O_CREAT | JL_O_TRUNC, 0o600)
                # from /usr/include/sys/resource.h and signal.h
                RLIMIT_FSIZE, SIGXFSZ, SIG_IGN = 1, 25, Ptr{Cvoid}(1)
                ccall(:signal, Ptr{Cvoid}, (Cint, Ptr{Cvoid}), SIGXFSZ, SIG_IGN)
                old = Ref{NTuple{2,Culong}}()
                systemerror("getrlimit", ccall(:getrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, old) != 0)
                new = Ref((Culong(1000), old[][2]))
                systemerror("setrlimit", ccall(:setrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, new) != 0)
                code = try
                    sendfile(d, s, Int64(0), 3000)
                    0
                catch e
                    e.code
                end
                ccall(:setrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, old)
                print(code)
            """
            write(src, rand(UInt8, 3000))
            cmd = `$(Base.julia_cmd()) --startup-file=no -e $script $src $dst`
            # the limit would also apply to the file of the native code cache
            @test read(addenv(cmd, "JULIA_OBJCACHE" => "0"), String) == string(Base.UV_EFBIG)
        end
    end
end

@testset "Base.Filesystem docstrings" begin
    undoc = Docs.undocumented_names(Base.Filesystem)
    @test_broken isempty(undoc)
    @test undoc == [:File, :Filesystem, :cptree, :futime, :sendfile, :unlink]
end

@testset "read all requested data from a `File`" begin
    # A pipe holds less than this, so a single system call can't return all of it
    data = collect(1:2^17)
    rd, wr = Base.link_pipe(false, false)
    f = Base.Filesystem.File(rd)
    cmd = `$(Base.julia_cmd()) --startup-file=no -e "write(stdout, collect(1:2^17))"`
    proc = run(pipeline(cmd; stdout=wr, stderr); wait=false)
    close(Base.Filesystem.File(wr)) # now only the child has the write end
    @test read!(f, zero(data)) == data
    @test_throws EOFError read!(f, UInt8[0])
    close(f)
    @test success(proc)

    # the count may be too large for the `Int32` that a single call returns
    @test Base.return_types(readbytes!, (Base.Filesystem.File, Vector{UInt8})) == [Int]
end

@testset "write return type" begin
    @test Base.return_types(write, (Base.Filesystem.File, UInt8)) == [Int]
end

@testset "write all data to a `File`, or throw" begin
    # A file size limit stands in for a full disk. It is for the whole process, so use another one.
    script = raw"""
        using Test
        using Base.Filesystem: JL_O_WRONLY, JL_O_CREAT, JL_O_TRUNC
        path = ARGS[1]
        newfile() = Base.Filesystem.open(path, JL_O_WRONLY | JL_O_CREAT | JL_O_TRUNC, 0o600)

        function with_file_size_limit(f, limit)
            # from /usr/include/sys/resource.h and signal.h
            RLIMIT_FSIZE, SIGXFSZ, SIG_IGN = 1, 25, Ptr{Cvoid}(1)
            ccall(:signal, Ptr{Cvoid}, (Cint, Ptr{Cvoid}), SIGXFSZ, SIG_IGN)
            old = Ref{NTuple{2,Culong}}()
            systemerror("getrlimit", ccall(:getrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, old) != 0)
            new = Ref((Culong(limit), old[][2]))
            systemerror("setrlimit", ccall(:setrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, new) != 0)
            try
                f()
            finally
                ccall(:setrlimit, Cint, (Cint, Ptr{Cvoid}), RLIMIT_FSIZE, old)
            end
        end

        # the event loop runs on thread 1
        for (tid, pool) in ((1, :interactive), (2, :default))
            on_thread(f) = fetch(Threads.@spawn pool (Threads.threadid(), try f() catch e; e.code end))

            f = newfile()
            @test on_thread(() -> write(f, "abcdef")) == (tid, 6)
            str = "XY"
            @test on_thread(() -> GC.@preserve str unsafe_write(f, pointer(str), UInt(2), Int64(1))) == (tid, 2)
            @test write(f, "g") == 1
            close(f)
            @test read(path, String) == "aXYdefg"

            if Sys.isunix()
                f = newfile()
                data = rand(UInt8, 3000)
                @test on_thread(() -> with_file_size_limit(() -> write(f, data), 1000)) == (tid, Base.UV_EFBIG)
                close(f)
                @test read(path) in (data[1:1000], UInt8[]) # some systems refuse the whole write

                if Sys.WORD_SIZE == 64 # more than the operating system accepts at once
                    f = Base.Filesystem.open("/dev/null", JL_O_WRONLY)
                    data = Vector{UInt8}(undef, 3 * 2^30)
                    @test on_thread(() -> write(f, data)) == (tid, length(data))
                    close(f)
                end
            end
        end
    """
    mktempdir() do dir
        cmd = `$(Base.julia_cmd()) --startup-file=no --threads=1,1 -e $script $(joinpath(dir, "file"))`
        # the limit would also apply to the file of the native code cache
        @test success(pipeline(addenv(cmd, "JULIA_OBJCACHE" => "0"); stdout, stderr))
    end
end
