# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test
import TOML: tryparsefile

# These tests need to be updated if the error strings change

tmp = tempname()

@testset "error printing" begin

# Special printing for invalid bare key character
write(tmp, "fooα = 3")
p = tryparsefile(tmp)
err = sprint(Base.showerror, p)
@test contains(err, """
    $tmp:1:4 error: invalid bare key character: 'α'
      fooα = 3
         ^""")

# Error is at EOF
write(tmp, "foo = [1, 2,")
p = tryparsefile(tmp)
err = sprint(Base.showerror, p)
@test contains(err, """
    $tmp:1:12 error: unexpected end of file, expected a value
      foo = [1, 2,
                  ^""")
# A bit of unicode
write(tmp, "\"fαβ\" = [1.2, 1.2.3]")
p = tryparsefile(tmp)
err = sprint(Base.showerror, p)
@test contains(err, """
        $tmp:1:18 error: failed to parse value
          "fαβ" = [1.2, 1.2.3]
                           ^""")

# The line and column are those of the error, also when its line ends with a newline
for nl in ("\n", "\r\n")
    write(tmp, "[a]$(nl)b = 1$(nl)[a]$(nl)c = 2$(nl)")
    p = tryparsefile(tmp)
    @test (p.line, p.column) == (3, 3)
    err = sprint(Base.showerror, p)
    @test contains(err, "$tmp:3:3 error: key already defined")
    nl == "\n" && @test contains(err, """
        $tmp:3:3 error: key already defined
          [a]
            ^""")

    write(tmp, "\ufeffa = tru$(nl)")
    p = tryparsefile(tmp)
    @test (p.line, p.column) == (1, 7)

    # The column counts characters, not bytes
    write(tmp, "x = 1$(nl)\"α\" = {}$(nl)[\"α\"]$(nl)")
    p = tryparsefile(tmp)
    @test (p.line, p.column) == (3, 5)
end

end # testset
