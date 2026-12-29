using Test
include("buildkitetestjson.jl")

@testset "Buildkite test JSON strings" begin
    json_string(value) = sprint(io -> BuildkiteTestJSON.json_repr(io, value))
    @test json_string("quote: \" backslash: \\") == "\"quote: \\\" backslash: \\\\\""
    @test json_string("controls: \0\b\t\n\f\r\e\x01") == "\"controls: \\u0000\\b\\t\\n\\f\\r\\u001b\\u0001\""
    @test json_string(String(UInt8[0xff])) == "\"\\ufffd\""
end

@testset "Buildkite test error stacktrace splitting" begin
    shown = "Test Error at file.jl:1\n  message\n  Stacktrace:\n    frame"
    parts = BuildkiteTestJSON.split_error_trace(shown)
    @test length(parts) == 2
    @test parts[2] == "    frame"
end
