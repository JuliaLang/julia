using Test

@testset "julia-config shell quoting" begin
    script = joinpath(@__DIR__, "..", "contrib", "julia-config.jl")
    expr = """
        push!(ARGS, \"--cflags\")
        include($(repr(script)))
        path = \"/tmp/o\" * Char(39) * \"brien/include/julia\"
        print(shell_escape(path))
    """
    output = read(`$(Base.julia_cmd()) --startup-file=no -e $expr`, String)
    @test startswith(output, "'/tmp/o'\\''brien/include/julia'")
end
