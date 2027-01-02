@testset "while loops" begin

test_mod = Module()
Base.set_syntax_version(test_mod, JL_OLD_EDITION)

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    i = 0
    while i < 5
        i = i + 1
        push!(a, i)
    end
    a
end
""") == [1,2,3,4,5]

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    i = 0
    while i < 5
        i = i + 1
        if i == 3
            break
        end
        push!(a, i)
    end
    a
end
""") == [1,2]

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    i = 0
    while i < 5
        i = i + 1
        if isodd(i)
            continue
        end
        push!(a, i)
    end
    a
end
""") == [2,4]

end

@testset "for loops" begin

test_mod = Module()
Base.set_syntax_version(test_mod, JL_OLD_EDITION)

# iteration
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:3
        push!(a, i)
    end
    a
end
""") == [1,2,3]

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:0
        push!(a, i)
    end
    a
end
""") == []

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for _ = 1:3
        push!(a, 1)
    end
    a
end
""") == [1, 1, 1]

# break
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:6
        if i == 3
            break
        end
        push!(a, i)
    end
    a
end
""") == [1, 2]
# Break from inner nested loop
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i in 1:2
       for j in 3:4
           push!(a, (i, j))
           j == 6 && break
       end
    end
    a
end
""") == [(1, 3), (1, 4), (2, 3), (2, 4)]

# continue
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:6
        if isodd(i)
            continue
        end
        push!(a, i)
    end
    a
end
""") == [2, 4, 6]

# Loop variable scope
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:3
        push!(a, i)
        i = 100
    end
    a
end
""") == [1,2,3]

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    for i = 1:3
    end
    i
end
""") == 100

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    for outer i = 1:2
        nothing
    end
    i
end
""") == 2

# Fancy for loop left hand side - unpacking and scoping
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    i = 100
    j = 200
    for (i,j) in [('a', 'b'), (1,2)]
        push!(a, (i,j))
    end
    (a, i, j)
end
""") == ([('a', 'b'), (1,2)], 100, 200)

end


@testset "multidimensional for loops" begin

test_mod = Module()
Base.set_syntax_version(test_mod, JL_OLD_EDITION)

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:2, j = 3:4
        push!(a, (i,j))
    end
    a
end
""") == [(1,3), (1,4), (2,3), (2,4)]

@testset "break/continue" begin

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:2, j = 3:4
        push!(a, (i,j))
        break
    end
    a
end
""") == [(1,3)]

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:4, j = 3:4
        if isodd(i)
            continue
        end
        push!(a, (i,j))
    end
    a
end
""") == [(2,3), (2,4), (4,3), (4,4)]

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:2, j = 1:4
        if isodd(j)
            continue
        end
        push!(a, (i,j))
    end
    a
end
""") == [(1,2), (1,4), (2,2), (2,4)]

# Labeled continue skips to next iteration of the named outer loop
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    @label outer for i = 1:3
        for j = 1:3
            if j == 2
                continue outer
            end
            push!(a, (i,j))
        end
    end
    a
end
""") == [(1,1), (2,1), (3,1)]

# An unlabeled break exits an anonymous `@label` block
@test JuliaLowering.include_string(test_mod, """
@label begin
    break
    error("unreached")
end
""") === nothing

# ... but breaking through a named block is still an error
@test_throws LoweringError JuliaLowering.include_string(test_mod, """
@label named begin
    break
end
""")

# Values of labeled breaks are scope-resolved: variables (not just
# literals) work as break values, including from inside nested scopes
@test JuliaLowering.include_string(test_mod, """
@label begin
    let
        local t = 1
        break _ t
    end
    0
end
""") == 1

@test JuliaLowering.include_string(test_mod, """
@label myblock begin
    let v = 21
        break myblock 2v
    end
    0
end
""") == 42

@test JuliaLowering.include_string(test_mod, """
let a = []
    @label outer for i = 1:10
        x = i * 2
        i == 3 && break outer x
        push!(a, i)
    end
end
""") == 6

# `break` in `while` condition
@test jl_eval(test_mod, """
let
    i = 0
    while (i += 1; i > 3 && break; true)
    end
    i
end
""") == 4

@test jl_eval(test_mod, """
let
    a = []
    for j = 1:2
        i = 0
        while (i += 1; i > 2 && break; true)
        end
        push!(a, i)
    end
    a
end
""") == [3, 3]

# `break` without a value gives `nothing`, also after a `break` with one
for run in (jl_eval, fl_eval)
    @test run(test_mod, "@label l begin; try; break l 1; finally; break l; end; end") === nothing
end

end

# JuliaLang/julia#35532: `x in itr` quoted on its own is a call, while the parser makes it
# an assignment in a loop
@testset "iteration specification given as a call to `$op`" for op in (:in, :∈)
    evals = (fl_eval, (mod, ex) -> jl_eval(mod, ex; edition=JL_OLD_EDITION), jl_eval)
    @testset for eval_ in evals
        mod = Module()
        spec(lhs, itr) = Expr(:call, op, lhs, itr)
        loop(specs, val) = :(let a = []; $(Expr(:for, specs, :(push!(a, $val)))); a; end)

        @test eval_(mod, loop(spec(:i, :(1:3)), :i)) == [1, 2, 3]
        @test eval_(mod, loop(spec(:((i, j)), :(zip(1:2, 3:4))), :(i + j))) == [4, 6]
        @test eval_(mod, loop(Expr(:block, spec(:i, :(1:2)), :(j = i:2)), :((i, j)))) ==
            [(1, 1), (1, 2), (2, 2)]
        # Only the specification is special
        @test eval_(mod, loop(spec(:i, :(1:3)), spec(:i, :(2:3)))) == [false, true, true]
    end
end

@testset "iteration specification call in a macro expansion" begin
    mod = @newmod
    Base.set_syntax_version(mod, JL_OLD_EDITION)
    Core.eval(mod, quote
        # `i` must be local to the expansion
        macro hygienic(a)
            Expr(:for, :(i in 1:3), :(push!($(esc(a)), i)))
        end
        # `in` in the unescaped body must still be the function
        macro escaped(spec, a)
            Expr(:for, esc(spec), :(push!($(esc(a)), 2 in 1:3)))
        end
        macro inner(loop) end
        macro outer(loop)
            esc(:(@inner $loop))
        end
    end)
    @testset for (ex, ref) in [
            :(let a = [], i = 10; @hygienic(a); (a, i); end) => ([1, 2, 3], 10),
            :(let a = [], i = 10; @escaped(i in 1:3, a); (a, i); end) => ([true, true, true], 10)]
        @test fl_eval(mod, ex) == ref
        @test jl_eval(mod, ex; edition=JL_OLD_EDITION) == ref
        @test jl_eval(mod, fl_macroexpand(mod, ex); edition=JL_OLD_EDITION) == ref
    end
    # The arguments of a macro that is not expanded yet do not change
    loop = Expr(:for, :(i in 1:3), Expr(:block))
    @test macroexpand(mod, :(@outer $loop); recursive=false).args[end] == loop
end

@testset "Loop variable scope" begin

# Test that `i` is copied in the inner loop
@test JuliaLowering.include_string(test_mod, """
let
    a = []
    for i = 1:2, j = 3:4
        push!(a, (i,j))
        i = 100
    end
    a
end
""") == [(1,3), (1,4), (2,3), (2,4)]

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    j = 200
    for i = 1:2, j = 3:4
        nothing
    end
    (i,j)
end
""") == (100,200)

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    j = 200
    for outer i = 1:2, j = 3:4
        nothing
    end
    (i,j)
end
""") == (2,200)

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    j = 200
    for i = 1:2, outer j = 3:4
        nothing
    end
    (i,j)
end
""") == (100,4)

end

end
