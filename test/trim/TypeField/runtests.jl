using Test

outdir = ARGS[1]

@testset "TypeField" begin
    exe_suffix = splitext(Base.julia_exename())[2]
    exe = joinpath(outdir, "bin", "typefield" * exe_suffix)
    @test success(`$exe hello`)
    @test success(`$exe ""`)
end
