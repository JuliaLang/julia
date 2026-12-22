# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

if Sys.iswindows()
    @testset "Terminal Server awareness (#58879)" begin
        open(joinpath(Sys.BINDIR, Base.julia_exename()), "r") do io
            @test read(io, UInt16) == 0x5a4d

            seek(io, 0x3c)
            pe_offset = read(io, UInt32)

            seek(io, pe_offset)
            @test read(io, UInt32) == 0x00004550

            # PE signature (4 bytes) + COFF header (20 bytes)
            optional_header = pe_offset + 24

            seek(io, optional_header)
            @test read(io, UInt16) in (0x010b, 0x020b)

            # DllCharacteristics is at offset 0x46 in PE32 and PE32+.
            seek(io, optional_header + 0x46)
            characteristics = read(io, UInt16)

            # IMAGE_DLLCHARACTERISTICS_TERMINAL_SERVER_AWARE
            @test (characteristics & 0x8000) != 0
        end
    end
end