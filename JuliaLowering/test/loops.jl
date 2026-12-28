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

# `outer` with a variable declared `global`
@test JuliaLowering.include_string(test_mod, """
outer_global = 0
function assign_outer_global()
    global outer_global
    for outer outer_global = 1:2
        nothing
    end
end
assign_outer_global()
outer_global
""") == 2

@test JuliaLowering.include_string(test_mod, """
let
    global outer_global
    for i = 3:4, outer outer_global = 1:i
        nothing
    end
end
outer_global
""") == 4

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

@test JuliaLowering.include_string(test_mod, """
let
    a = []
    i = 100
    j = 200
    for (i,j...) in [(1,2,3)]
        push!(a, (i,j))
    end
    (a, i, j)
end
""") == ([(1,(2,3))], 100, 200)

@test JuliaLowering.include_string(test_mod, """
let
    i = 100
    j = 200
    for outer (i,j...) in [(1,2,3)]
    end
    (i, j)
end
""") == (1, (2,3))

@test_throws LoweringError JuliaLowering.include_string(test_mod, """
let
    i = 100
    for outer (i,j...) in [(1,2,3)]
    end
end
""")

# Jumps in the assignment to the loop variable. `continue` skips to the next element,
# so the iteration state must have been assigned before.
@testset "jump in loop variable $lhs" for (lhs, itr) in [
        "i::T" => "1:3"
        "(i, j::T)" => "zip(1:3, 4:6)"
        "(; i, j::T)" => "[(i=1, j=4), (i=2, j=5), (i=3, j=6)]"
        "k in 1:1, i::T" => "1:3"
    ], run in (jl_eval, fl_eval)
    code(jump) = """
    let a = [], n = 0
        for $(replace(lhs, "T" => "((n += 1) == 1 ? $jump : Int)")) in $itr
            push!(a, i)
            @label skip
        end
        a
    end
    """
    @test run(test_mod, code("continue")) == [2, 3]
    @test run(test_mod, code("(@goto skip)")) == [2, 3]
    @test run(test_mod, code("break")) == []
end

@testset "continue in every loop variable" for run in (jl_eval, fl_eval)
    f = run(test_mod, """
    function (T)
        a = []
        for j in 1:2
            for i::@something(T, continue) in 1:2
                push!(a, i)
            end
        end
        a
    end
    """)
    @test Base.invokelatest(f, Int) == [1, 2, 1, 2]
    @test Base.invokelatest(f, nothing) == []
end

# ... which is not possible in a comprehension, or for the variable of an outer loop
@testset "invalid continue in loop variable" for run in (jl_eval, fl_eval)
    @test_throws "continue" run(test_mod, "[i for i::(continue) in 1:3]")
    @test_throws "continue" run(test_mod, "Int[i for i::(continue) in 1:3]")
    @test_throws "continue" run(test_mod, "for i::(continue) in 1:3, j in 1:2; end")
end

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

# `continue` in the iterator or condition of an inner loop belongs to the outer loop
@testset "continue in inner loop head" for run in (jl_eval, fl_eval)
    @test run(test_mod, """
    let a = []
        for i = 1:3
            for j = (i == 2 ? continue : 1:2)
                push!(a, (i, j))
            end
        end
        a
    end
    """) == [(1, 1), (1, 2), (3, 1), (3, 2)]

    @test run(test_mod, """
    let a = []
        for i = 1:3
            for j = 1:2, k = (i == 2 ? continue : j:2)
                push!(a, (i, j, k))
            end
        end
        a
    end
    """) == [(1, 1, 1), (1, 1, 2), (1, 2, 2), (3, 1, 1), (3, 1, 2), (3, 2, 2)]

    @test run(test_mod, """
    let a = []
        for i = 1:3
            while (i == 2 && continue; true)
                push!(a, i)
                break
            end
        end
        a
    end
    """) == [1, 3]

    # but not in an anonymous `@label` block, neither around the inner loop nor in its head
    for code in ("""
        for i = 1:3
            @label begin
                while (i == 2 && continue; true)
                    break
                end
            end
        end
        """, """
        for i = 1:3
            for j = (@label begin; i == 2 && continue; 1:2; end)
            end
        end
        """)
        @test_throws "`continue` inside an anonymous `@label` block is not allowed" run(test_mod, code)
    end
end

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

# A variable can be undefined after a block if a `break` skips its assignment. This only
# tests the flisp lowering, since JuliaLowering needs the fix for issue #37690 to see that.
@testset "flisp: `break` skips an assignment: $body" for (body, result) in [
        "@label l begin; skip && break l; y = 1; end; (y, 2)"       => (1, 2)
        "@label l begin; skip && break l; y = 1; end; (() -> y)()"  => 1
        "@label begin; skip && break; y = 1; end; (() -> y)()"      => 1
        "z = @label l begin; skip && break l 2; y = 1; end; (y, z)" => (1, 1)
        # `break` leaves two blocks
        "@label l begin; @label k begin; skip && break l; end; y = 1; end; (() -> y)()" => 1
        # with a target of `@goto` in the block
        """
        n = 0
        @label l begin
            @label again
            n += 1
            n < 2 && @goto again
            skip && break l
            y = 1
        end
        (() -> y)()""" => 1
        # no `@label`, but the iterator is in the block that `break` leaves
        "for _ in (skip && break; y = 1; y); end; (() -> y)()" => 1
    ]
    mod = @newmod()
    fl_eval(mod, "function f(skip)\n$body\nend")
    @test fl_eval(mod, "f(false)") == result
    @test_throws UndefVarError(:y, :local) fl_eval(mod, "f(true)")
end

# `x` is assigned in each iteration, and `y` is new, so closures get the value of `x` itself
let fs = fl_eval(@newmod(), """
    let fs = []
        for i in 1:3
            x = i
            local y
            @label l begin
                i == 2 && break l
                y = i
            end
            push!(fs, () -> x, () -> @isdefined(y))
        end
        fs
    end
    """)
    @test [f() for f in fs] == [1, true, 2, false, 3, true]
    @test fs[1].x === 1
end

# `break` in the iterator of a `for` loop exits that loop, but `continue` there
# belongs to a loop around it
@testset "break in for iterator" for run in (jl_eval, fl_eval)
    @test run(test_mod, """
    let a = []
        for x in Any[1:2, nothing, 5:6], y in @something(x, break)
            push!(a, y)
        end
        a
    end
    """) == [1, 2]

    @test run(test_mod, "for i in (true ? break : 1:1); error(); end") === nothing
    @test_throws "`continue`" run(test_mod, "for i in (true ? continue : 1:1); end")
end

# The first iterators of a comprehension or generator are evaluated outside of its
# functions, so `break` and `continue` there belong to the surrounding loop
@testset "break and continue in iterator of $ex" for (ex, results) in [
        "[y for y in X]" => [[1, 2], [3]]
        "Int[y for y in X]" => [[1, 2], [3]]
        "sum(y for y in X)" => [3, 3]
        "[y for y in X if y > 1]" => [[2], [3]]
        "Int[y for y in X if y > 1]" => [[2], [3]]
        "[y + z for z in 1:1, y in X]" => [[2 3], [4;;]]
        "Int[y + z for z in 1:1, y in X]" => [[2 3], [4;;]]
        "[z for y in X for z in 1:y]" => [[1, 1, 2], [1, 2, 3]]
        "[y for y in [z for z in X]]" => [[1, 2], [3]]
    ], run in (jl_eval, fl_eval)
    code(jump) = """
    let a = []
        for x in Any[1:2, nothing, 3:3]
            push!(a, $(replace(ex, "X" => "@something(x, $jump)")))
        end
        a
    end
    """
    @test run(test_mod, code("continue")) == results
    @test run(test_mod, code("break")) == results[1:1]
end

# ... unlike the rest of it
@testset "$jump in $ex" for ex in [
        "[X for y in 1:2]"
        "Int[X for y in 1:2]"
        "[y for y in 1:2 if X]"
        "[z for y in 1:2 for z in X]"
        "[[z for z in X] for y in 1:2]"
        "[0 for a[X] in 1:2]"
        "Int[0 for a[X] in 1:2]"
    ], jump in ("continue", "break")
    @test_throws "`$jump` outside of a `while` or `for` loop" jl_eval(test_mod, """
    let a = [0]
        for x in 1:2
            $(replace(ex, "X" => "@something(nothing, $jump)"))
        end
    end
    """)
end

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

# All passes have to look into the value, and must not take the label for a variable
@testset "break value: $body" for (body, result) in [
        "(() -> @label l begin; break l (y = (T, x); y); end)()"                 => (Int, 3)
        "(() -> @label x begin; x > 3 && break x; break x x; end)()"             => 3
        "(g(::(@label S begin; break S Int; end), y::S) where {S} = y; g(1, x))" => 3
    ], run in (jl_eval, fl_eval)
    @test run(@newmod(), "f(x::T) where {T} = $body; f(3)") == result
end

# As above, but JuliaLowering needs the fix for issue #37690 to see that `y` needs a box
@test fl_eval(@newmod(), """
let
    g = @label l begin; break l (() -> y); end
    y = 5
    g()
end
""") == 5

# In a macro, the labels and the variables in the value are hygienic, and a label can be escaped
let mod = @newmod()
    fl_eval(mod, raw"""
    macro exit(l, val)
        :(break $(esc(l)) $(esc(val)))
    end
    macro loop(ex)
        :(@label l for i in 1:3
            i == 1 && continue l
            $(esc(ex))
            @exit(l, (y = i; y))
        end)
    end
    """)
    @test fl_eval(mod, """
    let y = 0
        @label l begin
            z = @loop(y += 1)
            z = @loop(break l (y, z))
        end
    end
    """) == (1, 2)
end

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

# `continue` in the bounds of type parameters and in the indices of assignments
@testset "continue in $ex" for (ex, results) in [
        "Vector{<:X}" => [Vector{<:Int}, Vector{<:Real}]
        "Vector{>:X}" => [Vector{>:Int}, Vector{>:Real}]
        "Vector{T} where T<:X" => [Vector{<:Int}, Vector{<:Real}]
        "Vector{T} where X<:T<:Any" => [Vector{>:Int}, Vector{>:Real}]
        "(struct S{T<:X} end; S.var.ub)" => [Int, Real]
        "(abstract type A{T<:X} end; A.var.ub)" => [Int, Real]
        "(d = Dict(); d[X] = 1; d)" => [Dict(Int=>1), Dict(Real=>1)]
        "(d = Dict(); (d[X], y) = (1, 2); d)" => [Dict(Int=>1), Dict(Real=>1)]
    ]
    @test jl_eval(Module(), """
    let a = []
        for x = Any[Int, nothing, Real]
            push!(a, $(replace(ex, "X" => "@something(x, continue)")))
        end
        a
    end
    """) == results
end

@test jl_eval(test_mod, """
let a = [0, 0]
    @label outer for i = Any[1, nothing, 2]
        a[@something(i, break outer a)] = 1
    end
end
""") == [1, 0]

# ... also if the whole loop is there
@test jl_eval(test_mod, """
let a = [0, 0, 0]
    a[map(x -> (for i = 1:3; i < x && continue; return i; end), 2:3)] = [4, 5]
    a
end
""") == [0, 4, 5]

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
