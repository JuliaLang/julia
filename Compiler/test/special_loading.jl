# This file is a part of Julia. License is MIT: https://julialang.org/license

# Only run when testing Base compiler
if Base.identify_package("Compiler") === nothing
    include(joinpath(Sys.BINDIR, Base.DATAROOTDIR, "julia", "test", "tempdepot.jl"))
    mkdepottempdir() do dir
        withenv("JULIA_DEPOT_PATH" => dir * (Sys.iswindows() ? ";" : ":"), "JULIA_LOAD_PATH" => nothing) do
            cd(joinpath(@__DIR__, "CompilerLoadingTest")) do
                @test success(pipeline(`$(Base.julia_cmd()[1]) --startup-file=no --project=. compiler_loading_test.jl`; stdout, stderr))
            end
        end
    end

    # `Compiler.return_type` must also work in a copy that is not `Base.Compiler`, whose methods
    # are newer than the typeinf world (#56647)
    mkdepottempdir() do dir
        copied_compiler = joinpath(dir, "Compiler")
        cp(realpath(dirname(@__DIR__)), copied_compiler)
        code = """
            using Compiler, Test
            @test Compiler !== Base.Compiler
            f(x) = x + 1
            tt = Tuple{typeof(f), Float64}
            world = Base.get_world_counter()
            @test Compiler.return_type(f, Tuple{Float64}) === Float64
            @test Compiler.return_type(f, Tuple{Float64}, world) === Float64
            @test Compiler.return_type(tt) === Float64
            @test Compiler.return_type(tt, world) === Float64
            @generated g(x) = Compiler.return_type(f, Tuple{x})
            @test g(1.0) === Float64
            """
        withenv("JULIA_DEPOT_PATH" => dir * (Sys.iswindows() ? ";" : ":"), "JULIA_LOAD_PATH" => nothing) do
            # interpret the copy, which is much faster than to compile it for these few calls
            @test success(pipeline(`$(Base.julia_cmd()[1]) --startup-file=no --compile=min --project=$copied_compiler -e $code`; stdout, stderr))
        end
    end
end
