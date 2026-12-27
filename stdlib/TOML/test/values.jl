# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
using TOML
using TOML: Internals

# Construct an explicit Parser to test the "cached" version of parsing
const test_parser = TOML.Parser()

function testval(s, v)
    f = "foo = $s"
    # First, test with the standard entrypoint
    parsed = TOML.parse(f)["foo"]
    (!isequal(v, parsed) || typeof(v) != typeof(parsed)) && return false
    parsed = TOML.parse(test_parser, f)["foo"]
    (!isequal(v, parsed) || typeof(v) != typeof(parsed)) && return false
    return true
end

function failval(s, v)
    f = "foo = $s"
    # First, test with the standard entrypoint
    err = TOML.tryparse(f);
    (!isa(err, TOML.Internals.ParserError) || err.type != v) && return false
    err = TOML.tryparse(test_parser, f);
    (!isa(err, TOML.Internals.ParserError) || err.type != v) && return false
    return true
end

@testset "Numbers" begin
    @test failval("00"                   , Internals.ErrLeadingZeroNotAllowedInteger)
    @test failval("-00"                  , Internals.ErrLeadingZeroNotAllowedInteger)
    @test failval("+00"                  , Internals.ErrLeadingZeroNotAllowedInteger)
    @test failval("00.0"                 , Internals.ErrLeadingZeroNotAllowedInteger)
    @test failval("-00.0"                , Internals.ErrLeadingZeroNotAllowedInteger)
    @test failval("+00.0"                , Internals.ErrLeadingZeroNotAllowedInteger)

    @test failval("0."        , Internals.ErrNoTrailingDigitAfterDot)
    @test failval("0.e"       , Internals.ErrNoTrailingDigitAfterDot)
    @test failval("0.E"       , Internals.ErrNoTrailingDigitAfterDot)
    @test failval("0.0E"      , Internals.ErrGenericValueError)
    @test failval("0.0e"      , Internals.ErrGenericValueError)
    @test failval("0.0e-"     , Internals.ErrGenericValueError)
    @test failval("0.0e+"     , Internals.ErrGenericValueError)

    @test testval("0.0e+00"     , 0.0)
    @test testval("1.0"         , 1.0)
    @test testval("1.0e0"       , 1.0)
    @test testval("1.0e+0"      , 1.0)
    @test testval("1.0e-0"      , 1.0)
    @test testval("0e-3"        , 0.0)
    @test testval("1.001e-0"    , 1.001)
    @test testval("2e10"        , 2e10)
    @test testval("2e+10"       , 2e10)
    @test testval("2e-10"       , 2e-10)
    @test testval("2_0.0"       , 20.0)
    @test testval("2_0.0_0e0_0" , 20.0)
    @test testval("2_0.1_0e1_0" , 20.1e10)
    @test testval("6.022_140_76e23", 6.02214076e23)
    @test testval("1_000e3"        , 1e6)

    @test testval("1_0"    , 10    |> Int64)
    @test testval("1_0_0"  , 100   |> Int64)
    @test testval("1_000"  , 1000  |> Int64)
    @test testval("+1_000" , 1000  |> Int64)
    @test testval("-1_000" , -1000 |> Int64)
    # the smallest type that fits is used, whatever the number of digits
    for T in (Int64, Int128), x in (typemin(T), typemax(T))
        @test testval(string(x), x)
    end
    @test testval(string(big(typemin(Int64)) - 1), Int128(typemin(Int64)) - 1)
    @test testval(string(big(typemax(Int64)) + 1), Int128(typemax(Int64)) + 1)
    @test testval(string(big(typemin(Int128)) - 1), big(typemin(Int128)) - 1)
    @test testval(string(big(typemax(Int128)) + 1), big(typemax(Int128)) + 1)

    @test testval("0x6E", 0x6E|> UInt64)
    @test testval("0x8f1e", 0x8f1e|> UInt64)
    @test testval("0x765f3173", 0x765f3173|> UInt64)
    @test testval("0xc13b830a807cc7f4", 0xc13b830a807cc7f4|> UInt64)
    @test testval("0x937efe_0a4241_edb24a04b97bd90ef363", 0x937efe0a4241edb24a04b97bd90ef363 |> UInt128)

    @test testval("0o140", 0o140 |> UInt64) # UInt8
    @test testval("0o46244", 0o46244 |> UInt64) # UInt16
    @test testval("0o32542120656", 0o32542120656 |> UInt64) # UInt32
    @test testval("0o1526535761042630654411", 0o1526535761042630654411 |> UInt64) # UInt64
    @test testval("0o3467204325743773607311464533371572447656531", 0o3467204325743773607311464533371572447656531 |> UInt128) # UInt128
    @test testval("0o34672043257437736073114645333715724476565312", 0o34672043257437736073114645333715724476565312 |> BigInt) # BigInt
    @test testval("0o2000000000000000000000", UInt128(2)^64) # 22 digits, too large for UInt64
    @test testval("0o4000000000000000000000000000000000000000000", big(2)^128) # 43 digits, too large for UInt128

    @test testval("0b10001010",0b10001010 |> UInt64) # UInt8
    @test testval("0b11111010001100",0b11111010001100 |> UInt64) # UInt16
    @test testval("0b11100011110000010101000010101",0b11100011110000010101000010101 |> UInt64) # UInt32
    @test testval("0b10000110100111011010001000000111110110000011111101101110011011",0b10000110100111011010001000000111110110000011111101101110011011 |> UInt64) # UInt64
    @test testval(
        "0b1101101101101100110001010110111011101000111010101110011000011100110100101111110001010001011001000001000001010010011101100100111",
        0b1101101101101100110001010110111011101000111010101110011000011100110100101111110001010001011001000001000001010010011101100100111 |> UInt128) # UInt128
    @test testval(
        "0b110110110110110011000101011011101110100011101010111001100001110011010010111111000101000101100100000100000101001001110110010011111",
        0b110110110110110011000101011011101110100011101010111001100001110011010010111111000101000101100100000100000101001001110110010011111 |> BigInt) # BigInt

    @test failval("0_"     , Internals.ErrUnderscoreNotSurroundedByDigits)
    @test failval("0__0"   , Internals.ErrUnderscoreNotSurroundedByDigits)
    @test failval("__0"    , Internals.ErrUnexpectedStartOfValue)
    @test failval("1_0_"   , Internals.ErrTrailingUnderscoreNumber)
    @test failval("1_0__0" , Internals.ErrUnderscoreNotSurroundedByDigits)

    # A base prefix must be followed by a digit of that base
    for s in ("0o8", "0b2", "0x-1", "0b:00", "0x")
        @test failval(s, Internals.ErrGenericValueError)
    end
    @test failval("0x.5", Internals.ErrGenericValueError) # no hex floats
end


@testset "Booleans" begin
    @test testval("true", true)
    @test testval("false", false)

    @test failval("true2"  , Internals.ErrExpectedNewLineKeyValue)
    @test failval("false2" , Internals.ErrExpectedNewLineKeyValue)
    @test failval("talse"  , Internals.ErrGenericValueError)
    @test failval("frue"   , Internals.ErrGenericValueError)
    @test failval("t1"     , Internals.ErrGenericValueError)
    @test failval("f1"     , Internals.ErrGenericValueError)
end

@testset "Datetime" begin
    @test testval("2016-09-09T09:09:09"     , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09T09:09:09Z"    , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09T09:09:09.0Z"  , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09T09:09:09.012" , DateTime(2016 , 9 , 9 , 9 , 9 , 9  , 12))
    @test testval("2016-09-09T09:09:09.2"   , DateTime(2016 , 9 , 9 , 9 , 9 , 9  , 200))
    @test testval("2016-09-09T09:09:09.20"  , DateTime(2016 , 9 , 9 , 9 , 9 , 9  , 200))
    @test testval("2016-09-09T09:09:09.02"  , DateTime(2016 , 9 , 9 , 9 , 9 , 9  , 20))

    # TOML v1.1: optional seconds in datetime
    @test testval("2016-09-09T09:09"        , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test testval("2016-09-09T09:09Z"       , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test testval("2016-09-09 09:09"        , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test testval("2016-09-09 09:09Z"       , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test testval("1979-05-27T07:32"        , DateTime(1979 , 5 , 27 , 7 , 32 , 0))

    # the "Z" UTC offset is case insensitive, like the "T" separator
    @test testval("2016-09-09T09:09:09z"    , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09t09:09:09z"    , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09 09:09:09z"    , DateTime(2016 , 9 , 9 , 9 , 9 , 9))
    @test testval("2016-09-09T09:09:09.012z", DateTime(2016 , 9 , 9 , 9 , 9 , 9  , 12))
    @test testval("2016-09-09T09:09z"       , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test testval("2016-09-09 09:09z"       , DateTime(2016 , 9 , 9 , 9 , 9 , 0))
    @test TOML.parse("a = [1987-07-05t17:45:00z, 1987-07-05T17:45:00Z]")["a"] ==
        [DateTime(1987, 7, 5, 17, 45), DateTime(1987, 7, 5, 17, 45)]
    @test TOML.parse("a = {b = 1987-07-05t17:45:00z}")["a"]["b"] == DateTime(1987, 7, 5, 17, 45)
    @test Base.TOML.parse(Base.TOML.Parser{nothing}("a = 1987-07-05t17:45:00.5z"))["a"] ==
        Base.TOML.parse(Base.TOML.Parser{nothing}("a = 1987-07-05T17:45:00.5Z"))["a"]

    @test failval("2016-09-09T09:09:09.0+10:00"   , Internals.ErrOffsetDateNotSupported)
    @test failval("2016-09-09T09:09:09.012-02:00" , Internals.ErrOffsetDateNotSupported)
    @test failval("2016-09-09T09:09:09.0+10:00"   , Internals.ErrOffsetDateNotSupported)
    @test failval("2016-09-09T09:09:09.012-02:00" , Internals.ErrOffsetDateNotSupported)

    @test failval("2016-09-09T09:09:09.Z" , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09.z" , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09zz" , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09Zz" , Internals.ErrParsingDateTime)
    @test failval("2016-09-09z09:09:09"   , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09z+01:00", Internals.ErrParsingDateTime)
    @test failval("2016-02-31T09:09:09z"  , Internals.ErrParsingDateTime)
    @test failval("2016-9-09T09:09:09Z"   , Internals.ErrParsingDateTime)
    @test failval("2016-13-09T09:09:09Z"  , Internals.ErrParsingDateTime)
    @test failval("2016-02-31T09:09:09Z"  , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09x"  , Internals.ErrParsingDateTime)
    @test failval("2016-09-09s09:09:09Z"  , Internals.ErrParsingDateTime)
    @test failval("2016-09-09T09:09:09x"  , Internals.ErrParsingDateTime)
    @test failval("-200-01-01"            , Internals.ErrParsingDateTime)
    @test failval("+999-01-01"            , Internals.ErrParsingDateTime)
    @test failval("+2000-01-01"           , Internals.ErrParsingDateTime)
    @test failval("-0001-01-01"           , Internals.ErrParsingDateTime)
end

@testset "Time" begin
    @test testval("09:09:09.99"    , Time(9 , 9 , 9 , 990))
    @test testval("09:09:09.99999" , Time(9 , 9 , 9 , 999))
    @test testval("00:00:00.2"     , Time(0 , 0 , 0 , 200))
    @test testval("00:00:00.20"    , Time(0 , 0 , 0 , 200))
    @test testval("00:00:00.23"    , Time(0 , 0 , 0 , 230))
    @test testval("00:00:00.234"   , Time(0 , 0 , 0 , 234))

    # TOML v1.1: optional seconds in time
    @test testval("09:09"          , Time(9 , 9 , 0))
    @test testval("00:00"          , Time(0 , 0 , 0))
    @test testval("23:59"          , Time(23 , 59 , 0))

    # With optional seconds, "09:09" is a valid time; "x09" triggers newline error
    @test failval("09:09x09", Internals.ErrExpectedNewLineKeyValue)
    @test failval("09:09:0x", Internals.ErrParsingDateTime)
    @test failval("+1:30:00", Internals.ErrParsingDateTime)
    @test failval("-0:30:00", Internals.ErrParsingDateTime)
    @test failval("+01:30:00", Internals.ErrParsingDateTime)
end

# TODO: Add more dedicated value tests

@testset "String" begin
    @test failval("\"foooo", Internals.ErrUnexpectedEndString)

    # TOML v1.1: \e escape sequence (U+001B)
    @test testval("\"hello\\eworld\"", "hello\eworld")
    @test testval("\"\\e[31m\"", "\e[31m")

    # TOML v1.1: \xHH hex escape sequence
    @test testval("\"\\x00\"", "\0")
    @test testval("\"\\x41\"", "A")
    @test testval("\"\\x7f\"", "\x7f")
    @test testval("\"\\xff\"", "\u00ff")
    @test testval("\"\\xFF\"", "\u00ff")
    @test testval("\"\\x0A\"", "\n")
    # \xHH is the code point U+00HH, not a raw byte (#64171)
    @test testval("\"Jos\\xE9\"", "José")
    @test testval("\"\\x80\\xe9\\u00e9\"", "\u0080éé")
    @test testval("\"\\\\xE9\"", "\\xE9")
    @test testval("\"\\\\\\xE9\"", "\\é")

    # \xHH in multiline strings
    @test testval("\"\"\"\\x41\"\"\"", "A")

    # Invalid: \x with invalid hex digits
    @test failval("\"\\xG0\"", Internals.ErrInvalidUnicodeScalar)

    # Line-ending backslash is only valid in multiline basic strings
    @test failval("\"x\\\ny\"", Internals.ErrInvalidEscapeCharacter)
    @test failval("\"x\\\r\ny\"", Internals.ErrInvalidEscapeCharacter)
    @test testval("\"\"\"x\\\ny\"\"\"", "xy")
    # whitespace may follow the backslash
    @test testval("\"\"\"x \\ \t\n  y\"\"\"", "x y")
    @test testval("\"\"\"x \\ \r\n\n  y\"\"\"", "x y")
    @test failval("\"\"\"x \\ y\"\"\"", Internals.ErrInvalidEscapeCharacter)
    @test failval("\"x \\ \ny\"", Internals.ErrInvalidEscapeCharacter)
    # a line does not end with only a carriage return
    @test failval("\"\"\"x\\\ry\"\"\"", Internals.ErrInvalidEscapeCharacter)
    @test failval("\"\"\"x \\ \ry\"\"\"", Internals.ErrInvalidEscapeCharacter)
    @test failval("\"\"\"x \\ \n\ry\"\"\"", Internals.ErrInvalidEscapeCharacter)

    # Up to two quotes right before the closing delimiter of a multiline
    # string are part of its content (#64174)
    @test testval("\"\"\" \"\"\"", " ")
    @test testval("\"\"\" \"\"\"\"", " \"")
    @test testval("\"\"\" \"\"\"\"\"", " \"\"")
    @test failval("\"\"\" \"\"\"\"\"\"", Internals.ErrExpectedNewLineKeyValue)
    @test testval("''' '''", " ")
    @test testval("''' ''''", " '")
    @test testval("''' '''''", " ''")
    @test failval("''' ''''''", Internals.ErrExpectedNewLineKeyValue)

    @test testval("\"\"\"\"\"\"", "")
    @test testval("\"\"\"\" \"\"\"", "\" ")
    @test testval("\"\"\"\"\" \"\"\"", "\"\" ")
    @test failval("\"\"\"\"\"\" \"\"\"", Internals.ErrExpectedNewLineKeyValue)
    @test testval("''''''", "")
    @test testval("'''' '''", "' ")
    @test testval("''''' '''", "'' ")
    @test failval("'''''' '''", Internals.ErrExpectedNewLineKeyValue)

    # 5 quotes at the start and 6 at the end, one of them escaped
    @test testval("\"\"\"\"\"\\\"\"\"\"\"\"", "\"\"\"\"\"")
    @test testval("\"\"\"\"\"\\\"\"\"\\\"\"\"\"\"\"", "\"\"\"\"\"\"\"\"")
end

@testset "Array" begin
    @test testval("[1,2,3]", Int64[1,2,3])
    @test testval("[1.0, 2.0, 3.0]", Float64[1.0, 2.0, 3.0])
    @test testval("[0x1, 0x2]", UInt64[1, 2])
    @test testval("[true, false]", Bool[true, false])
    @test testval("[\"a\", \"b\"]", String["a", "b"])
    @test testval("[1.0, 2.0, 3]", Any[1.0, 2.0, Int64(3)])
    @test testval("[1.0, 2, \"foo\"]", Any[1.0, Int64(2), "foo"])
    # Base's parser stores dates in internal structs
    @test Base.TOML.parse(Base.TOML.Parser{nothing}("a = [1979-05-27, 1979-05-28]"))["a"] ==
          Any[Base.TOML.Date(1979, 5, 27), Base.TOML.Date(1979, 5, 28)]
end

@testset "Inline tables - TOML v1.1" begin
    # Trailing comma allowed
    @test TOML.parse("foo = {a = 1,}")["foo"] == Dict("a" => Int64(1))
    @test TOML.parse("foo = {a = 1, b = 2,}")["foo"] == Dict("a" => Int64(1), "b" => Int64(2))

    # Newlines allowed in inline tables
    @test TOML.parse("""
    foo = {
      a = 1
    }
    """)["foo"] == Dict("a" => Int64(1))

    @test TOML.parse("""
    foo = {
      a = 1,
      b = 2
    }
    """)["foo"] == Dict("a" => Int64(1), "b" => Int64(2))

    @test TOML.parse("""
    foo = {
      a = 1,
      b = 2,
    }
    """)["foo"] == Dict("a" => Int64(1), "b" => Int64(2))

    # Nested inline tables with newlines and trailing commas
    @test TOML.parse("""
    foo = {
      nested = {
        key = 1,
      },
    }
    """)["foo"] == Dict("nested" => Dict("key" => Int64(1)))

    # Empty inline table still works
    @test TOML.parse("foo = {}")["foo"] == Dict{String,Any}()
    @test TOML.parse("""
    foo = {
    }
    """)["foo"] == Dict{String,Any}()

    # Comments in inline tables with newlines
    @test TOML.parse("""
    foo = {
      a = 1, # comment
      b = 2,
    }
    """)["foo"] == Dict("a" => Int64(1), "b" => Int64(2))

    # Real-world example: Cargo.toml style dependency
    @test TOML.parse("""
    serde = {
        version = "1.0",
        features = ["derive"],
    }
    """)["serde"] == Dict("version" => "1.0", "features" => ["derive"])
end
