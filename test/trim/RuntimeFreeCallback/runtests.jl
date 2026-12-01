# Verify that the trimmed `RuntimeFreeCallback` executable has its runtime-free callbacks
using Test

outdir = ARGS[1]

@testset "RuntimeFreeCallback" begin
    exe_suffix = splitext(Base.julia_exename())[2]
    exe = joinpath(outdir, "bin", "runtimefreecallback" * exe_suffix)
    output = readlines(`$exe`)
    @test length(output) == 3
    @test output[1:2] == ["36", "13"]
    # (only the stock GC runs pre-GC callbacks)
    @test output[3] == "true" skip=!Base.USING_STOCK_GC
    # what the compiler said of the callbacks that it refused
    log = read(joinpath(outdir, "build.log"), String)
    refused(name, why) = occursin("WARNING: cfunction: `$name` cannot be a runtime-free callback: $why", log)
    @test refused("keeps", "it keeps a value that the garbage collector tracks alive across a call")
    @test refused("callback", "it is not inferred to return a value of the declared return type")
end
