using Test

@testset "check-whitespace --fix handles CRLF" begin
    mktempdir() do dir
        path = joinpath(dir, "crlf.jl")
        write(path, "x = 1\r\ny = 2 \r\n")
        script = joinpath(@__DIR__, "..", "contrib", "check-whitespace.jl")
        run(`$(Base.julia_cmd()) --startup-file=no $script --fix $path`)
        @test read(path, String) == "x = 1\ny = 2\n"
    end
end
