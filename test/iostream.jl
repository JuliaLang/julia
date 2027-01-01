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

@testset "issue #36004" begin
    f = tempname()
    open(f, "w") do io
        write(io, "test")
    end
    open(f, "r") do io
        @test length(readavailable(io)) > 0
    end
end

@testset "inference" begin
    @test all(T -> T <: Union{UInt, Int}, Base.return_types(unsafe_write, (IO, Ptr{UInt8}, UInt)))
    @test all(T -> T === Bool, Base.return_types(eof, (IO,)))
end

@testset "fd" begin
    @test open(fd, tempname(), "w") isa RawFD
end

@testset "closed IOStream (#64218)" begin
    mktemp() do _, file
        close(file)
        @test !iswritable(file)
        @test !isreadable(file)
        @test_throws ArgumentError write(file, "x")
    end
end

# Keep the IOStream position when truncate shortens the file. A later read past
# the new end returns no data, and a later write leaves a zero filled gap.
@testset "truncate IOStream position (#66359)" begin
    payload = UInt8.(1:20)
    nread = 15

    for ntrunc in (5, nread, 18, 24)
        mktemp() do path, _
            write(path, payload)
            open(path, "r+") do io
                @test read(io, nread) == payload[1:nread]
                truncate(io, ntrunc)
                @test position(io) == nread
                @test filesize(io) == ntrunc
                @test bytesavailable(io) == max(0, min(ntrunc, length(payload)) - nread)
                rest = if ntrunc <= nread
                    UInt8[]
                elseif ntrunc <= length(payload)
                    payload[nread+1:ntrunc]
                else
                    vcat(payload[nread+1:end], zeros(UInt8, ntrunc - length(payload)))
                end
                @test eof(io) == (ntrunc <= nread)
                @test read(io) == rest
            end
        end
    end

    mktemp() do path, _
        write(path, payload)
        io = open(path, "r+")
        read(io, nread)
        truncate(io, 5)
        @test position(io) == nread
        @test write(io, b"XYZ") == 3
        close(io)
        @test read(path) == vcat(payload[1:5], zeros(UInt8, 10), b"XYZ")
    end

    mktemp() do path, _
        write(path, payload)
        io = open(path, "r+")
        read(io, nread)
        truncate(io, 18)
        @test position(io) == nread
        @test bytesavailable(io) == 3
        @test write(io, b"XYZ") == 3
        close(io)
        @test read(path) == vcat(payload[1:nread], b"XYZ")
    end

    mktemp() do path, io
        write(io, payload)
        truncate(io, 5)
        @test position(io) == length(payload)
        @test write(io, b"XYZ") == 3
        close(io)
        @test read(path) == vcat(payload[1:5], zeros(UInt8, 15), b"XYZ")
    end

    bufsz = 32768
    big = UInt8[mod(i, 256) for i in 0:(bufsz + 39)]
    mktemp() do path, _
        write(path, big)
        open(path, "r+") do io
            seek(io, bufsz)
            @test read(io, nread) == big[bufsz+1:bufsz+nread]
            truncate(io, bufsz + 5)
            @test position(io) == bufsz + nread
            @test read(io) == UInt8[]
            @test write(io, b"XYZ") == 3
        end
        @test read(path) == vcat(big[1:bufsz+5], zeros(UInt8, 10), b"XYZ")
    end

    mktemp() do path, _
        write(path, big)
        n = bufsz + nread
        open(path, "r+") do io
            @test read(io, n) == big[1:n]
            truncate(io, 5)
            @test position(io) == n
            @test read(io) == UInt8[]
        end
    end

    mktemp() do path, _
        write(path, payload)
        open(path, "r") do io
            @test read(io, nread) == payload[1:nread]
            @test_throws SystemError truncate(io, 5)
            @test position(io) == nread
            @test read(io) == payload[nread+1:end]
        end
    end
end
