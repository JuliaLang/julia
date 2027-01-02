# Verify the trimmed `Trimmability` executable exercises a range of constructs
using Test

outdir = ARGS[1]

@testset "Trimmability" begin
    exe_suffix = splitext(Base.julia_exename())[2]
    trimmability_exe = joinpath(outdir, "bin", "trimmability" * exe_suffix)
    # Disable codegen so that any silent fallback to the JIT fails loudly.
    cmd = addenv(`$trimmability_exe arg1 arg2`, "JULIA_LOAD_CODEGEN_LIB" => "0")
    stderr_buf = IOBuffer()
    lines = try
        readlines(pipeline(cmd; stderr=stderr_buf))
    catch
        write(stderr, take!(stderr_buf))
        rethrow()
    end
    # release builds can recover from an error during inference, after reporting it
    @test !occursin("Internal error: during type inference", String(take!(stderr_buf)))
    @test lines[1] == "Hello, world!"
    @test lines[2] == trimmability_exe
    @test lines[3] == "arg1"
    @test lines[4] == "arg2"
    @test lines[5] == string(4.0+pi)
    @test parse(Float64, lines[6]) isa Float64
    @test lines[7] == "Version: 1.1.0"
    @test lines[8] == "# preferences: 0"
    @test lines[9] == "finalizers: 91 32"
    @test lines[10] == "collected: 0 kept, 10 dropped"
    @test lines[11] == "got 1:3 vs 1 with 2.5 and sym and c"
    @test lines[12] == "eachindex: 15.0 9.0"
    @test lines[13] == "sparse constructors: 3 5 2 3.0"
    @test lines[14] == "dense constructors: 6.0 5.0 6.0 2.0"
    @test lines[15] == "sparse products: 26.0 26.0 4 16"
    @test lines[16] == "dense products: 26.0 26.0 30.0 100.0"
    @test lines[17] == "sparse structure: 4 6.0 4 4"
    @test lines[18] == "dense structure: 38.0 6.0 9.0 3.0"
    @test lines[19] == "sparse broadcast: 8 19.0 4 16"
    @test lines[20] == "dense broadcast: 40.0 19.0 4 40.0"
    @test lines[21] == "sparse vectors: 40.0 2 6.0 10.0"
    @test lines[22] == "dense vectors: 40.0 2 6.0 0.0"
    @test lines[23] == "sparse reductions: 10.0 5.0 6.0 5.477225575051661"
    @test lines[24] == "dense reductions: 10.0 5.0 6.0 5.477225575051661"
    @test lines[25] == "sparse nested reductions: 7.0 5.0 100.0"
    @test lines[26] == "dense nested reductions: 7.0 5.0 100.0"
    @test lines[27] == "sparse solves: -1.0 -1.0 -1.0"
    @test lines[28] == "dense solves: -1.0 -1.0 -1.0"
    @test lines[29] == "sparse factorizations: 0.666667 0.666667 -1.0"
    @test lines[30] == "dense factorizations: 0.666667 0.666667 -1.0"
    @test lines[31] == "dense decompositions: 6.0 0.666667 4.0"
    # TODO: needs LinearAlgebra to specialize on `sortby` and on the number of `diagm` pairs
    # @test lines[32] == "dense eigen: 4.0 3.0 6.0 3.0 5.0"
    @test lines[32] == "threads: 4160 204"
    @test lines[33] == "custom_library_ccall: $(VERSION.major)"
    @test lines[34] == "lazy_library_ccall: $(VERSION.major) 1"
    @test lines[35] == "symbols: :sym Symbol(\"a b\") :(::)"
    @test lines[36] == "dates: 2026-03-08 2026-03-08T16:00:00.500"
    @test lines[37] == "gmp: 9089550548388247689321329483805318386103845145761114528861229177897852125190 10 110529 18ee90ff6c373e0ee4e3f0ad2"
    @test lines[38] == "mpfr: 1.4142135623730951 2.718281828459045 33333333333333333333"
    @test lines[39] == "regex: 12 beta one,two,three a#b#c# true"
    @test lines[40] == "sigint: 3"
    @test lines[41] == "print matrix: [1 2; 3 4]"
    @test lines[42] == "print matrix: [1.5 2.5]"
    @test lines[43] == "print matrix: [\"a\" \"b\"]"
    @test lines[44] == "print matrix: Float32[1.0 2.0]"
    @test lines[45] == "print matrix: [2; 4;;]"
    @test lines[46] == "print matrix: [1 3; 2 4]"
    @test lines[47] == "print matrix: Array{$Int, 2}(undef, 0, 2)"
    @test lines[48] == "print vector: [1, 2, 3]"
    @test lines[49] == "print vector: [\"a\", \"b\"]"
    @test lines[50] == "print vector: Float32[1.0, 2.0]"
    @test lines[51] == "print vector: [1, 2]"
    @test lines[52] == "print nested: [[1, 2], [3]]"
    @test lines[53] == "print nested: [[1 2], [3 4]]"
    @test lines[54] == "interpolate arrays: [1 2; 3 4] [1, 2, 3]"
    @test lines[55] == "3-element Array{$Int, 1}:"
    @test lines[56] == "  1"
    @test lines[57] == " 20"
    @test lines[58] == "  3"
    @test lines[59] == "2×2 Array{Float64, 2}:"
    @test lines[60] == "  1.5  2.25"
    @test lines[61] == " 10.0  3.0"
    @test lines[62] == "1×2 Array{String, 2}:"
    @test lines[63] == " \"a\"  \"b\""
    @test lines[64] == "20×20 Array{$Int, 2}:"
    @test lines[65] == "  1   2   3  …   20"
    @test lines[66] == "  2   4   6      40"
    @test lines[67] == "  ⋮          ⋱  "
    @test lines[68] == " 19  38  57     380"
    @test lines[69] == " 20  40  60     400"
    @test lines[70] == "summary: 3-element Array{$Int, 1}, 2×2 Array{$Int, 2}"
    @test lines[71] == "summary wrappers: 2-element view(::Array{$Int, 1}, 1:2) with eltype $Int, 1×2 reshape(view(::Array{$Int, 1}, 1:2), 1, 2) with eltype $Int"
end
