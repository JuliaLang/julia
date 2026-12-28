# This file is a part of Julia. License is MIT: https://julialang.org/license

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

@testset "Base.Filesystem docstrings" begin
    undoc = Docs.undocumented_names(Base.Filesystem)
    @test_broken isempty(undoc)
    @test undoc == [:File, :Filesystem, :cptree, :futime, :sendfile, :unlink]
end

@testset "write return type" begin
    @test Base.return_types(write, (Base.Filesystem.File, UInt8)) == [Int]
end
