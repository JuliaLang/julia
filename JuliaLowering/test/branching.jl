# Branching

test_mod = Module()

#-------------------------------------------------------------------------------
@testset "Tail position" begin

@test JuliaLowering.include_string(test_mod, """
let a = true
    if a
        1
    end
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    if a
        1
    end
end
""") === nothing

@test JuliaLowering.include_string(test_mod, """
let a = true
    if a
        1
    else
        2
    end
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    if a
        1
    else
        2
    end
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = true
    if a
        1
    elseif b
        2
    else
        3
    end
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = false
    if a
        1
    elseif b
        2
    else
        3
    end
end
""") === 3

end

#-------------------------------------------------------------------------------
@testset "Value required but not tail position" begin

@test JuliaLowering.include_string(test_mod, """
let a = true
    x = if a
        1
    end
    x
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    x = if a
        1
    end
    x
end
""") === nothing

@test JuliaLowering.include_string(test_mod, """
let a = true
    x = if a
        1
    else
        2
    end
    x
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    x = if a
        1
    else
        2
    end
    x
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = true
    x = if a
        1
    elseif b
        2
    else
        3
    end
    x
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = false
    x = if a
        1
    elseif b
        2
    else
        3
    end
    x
end
""") === 3

end

#-------------------------------------------------------------------------------
@testset "Side effects (not value or tail position)" begin

@test JuliaLowering.include_string(test_mod, """
let a = true
    x = nothing
    if a
        x = 1
    end
    x
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    x = nothing
    if a
        x = 1
    end
    x
end
""") === nothing

@test JuliaLowering.include_string(test_mod, """
let a = true
    x = nothing
    if a
        x = 1
    else
        x = 2
    end
    x
end
""") === 1

@test JuliaLowering.include_string(test_mod, """
let a = false
    x = nothing
    if a
        x = 1
    else
        x = 2
    end
    x
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = true
    x = nothing
    if a
        x = 1
    elseif b
        x = 2
    else
        x = 3
    end
    x
end
""") === 2

@test JuliaLowering.include_string(test_mod, """
let a = false, b = false
    x = nothing
    if a
        x = 1
    elseif b
        x = 2
    else
        x = 3
    end
    x
end
""") === 3

end

@testset "elseif is valid outside of if" begin
    @test jl_eval(test_mod, Expr(:elseif, true, 1); edition=JL_NEW_EDITION) == 1
    @test jl_eval(test_mod, Expr(:elseif, false, 1); edition=JL_NEW_EDITION) == nothing
    @test jl_eval(test_mod, Expr(:elseif, true, 1, 2); edition=JL_NEW_EDITION) == 1
    @test jl_eval(test_mod, Expr(:elseif, false, 1, 2); edition=JL_NEW_EDITION) == 2
end

@testset "comparison" begin
    @test jl_eval(
        test_mod,
        Expr(:comparison, 1, :(Base.FastMath.le_fast), 2,
             :(Base.FastMath.le_fast), 3); edition=JL_NEW_EDITION)

    @test JuliaLowering.include_string(test_mod, """
    let log = []
           f(x) = (push!(log, x); x)
           f(1) < f(2) < f(3)
           log
    end
    """) == [1,2,3]

    @test JuliaLowering.include_string(test_mod, """
    let log = []
           f(x) = (push!(log, x); x)
           f(1) .< f(2) .< f(3)
           log
    end
    """) == [1,2,3]

    @test JuliaLowering.include_string(test_mod, """
    let log = []
           f(x) = (push!(log, x); x)
           f(1) > f(2) < f(3)
           log
    end
    """) == [1,2]

    # https://github.com/JuliaLang/julia/issues/62454
    @test JuliaLowering.include_string(test_mod, """
    let log = []
           f(x) = (push!(log, x); x)
           f(1) < f(0) < f(2) < f(3) .< f(4)
           log
    end
    """) == [3, 1, 0, 4]
end

#-------------------------------------------------------------------------------
# Block condition
@test JuliaLowering.include_string(test_mod, """
let a = true
    if begin; x = 2; a; end
        x
    end
end
""") === 2

@testset "(AI) block conditions" begin
    # An empty block as a condition evaluates to `nothing` and must throw a
    # runtime TypeError (as the flisp lowering does for `if begin end`), not
    # crash lowering.
    @test_throws TypeError jl_eval(test_mod, Expr(:if, Expr(:block), 1, 2); edition=JL_NEW_EDITION)
    @test_throws TypeError jl_eval(test_mod, Expr(:while, Expr(:block), 1); edition=JL_NEW_EDITION)
    @test_throws TypeError JuliaLowering.include_string(test_mod, """
    (begin end) ? 1 : 2
    """)
    # ... including as a term of a `&&` chain
    @test_throws TypeError JuliaLowering.include_string(test_mod, """
    if (begin end) && true
        1
    else
        2
    end
    """)

    # do not ignore block[1:end-1]
    @test JuliaLowering.include_string(test_mod, """
    let a = true
        if (nothing; x = 2; a)
            x
        end
    end
    """) === 2

    # In a `while`, the whole block re-runs on every iteration, including the
    # final iteration that exits the loop.
    @test JuliaLowering.include_string(test_mod, """
    let s = 0, i = 0
        while (i = i + 1; i <= 3)
            s = s + i
        end
        (s, i)
    end
    """) === (6, 4)
    @test JuliaLowering.include_string(test_mod, """
    let log = []
        i = 0
        while (push!(log, :cond); i = i + 1; i <= 2 && true)
            push!(log, :body)
        end
        (i, log)
    end
    """) == (3, [:cond, :body, :cond, :body, :cond])

    # A non-final non-Bool term of a `&&` ending a multi-statement block
    # condition still throws TypeError (whether or not the chain gets the
    # direct-jump lowering).
    fnb = JuliaLowering.include_string(test_mod, """
    function ()
        if (nothing; 1 && true)
            1
        else
            2
        end
    end
    """)
    @test_throws TypeError fnb()

    # A multi-statement block as a *term* of a `&&` chain is not flattened and
    # must stay lazy: its statements run only if earlier terms pass.
    @test JuliaLowering.include_string(test_mod, """
    let log = []
        f(v) = (push!(log, v); v)
        r = if f(true) && (f(:pre); f(false))
            1
        else
            2
        end
        (r, log)
    end
    """) == (2, [true, :pre, false])
    @test JuliaLowering.include_string(test_mod, """
    let log = []
        f(v) = (push!(log, v); v)
        r = if f(false) && (f(:pre); f(true))
            1
        else
            2
        end
        (r, log)
    end
    """) == (2, [false])

    # Degenerate 0-arg `&&`/`||` as the final statement of a multi-statement
    # block condition
    @test jl_eval(test_mod, Expr(:if, Expr(:block, :(1 + 1), Expr(:&&)), 1, 2); edition=JL_NEW_EDITION) === 1
    @test jl_eval(test_mod, Expr(:if, Expr(:block, :(1 + 1), Expr(:||)), 1, 2); edition=JL_NEW_EDITION) === 2

    @test JuliaLowering.include_string(test_mod, """
    if begin begin true end end
        1
    else
        2
    end
    """) === 1
end

#-------------------------------------------------------------------------------
@testset "`&&` and `||` chains" begin

# 0-1 arguments
@test jl_eval(test_mod, Expr(:&&); edition=JL_NEW_EDITION) == true
@test jl_eval(test_mod, Expr(:&&, true); edition=JL_NEW_EDITION) == true
@test jl_eval(test_mod, Expr(:&&, false); edition=JL_NEW_EDITION) == false
@test jl_eval(test_mod, Expr(:||); edition=JL_NEW_EDITION) == false
@test jl_eval(test_mod, Expr(:||, true); edition=JL_NEW_EDITION) == true
@test jl_eval(test_mod, Expr(:||, false); edition=JL_NEW_EDITION) == false

# 0-1 arguments in condition position (`expand_condition`, used by `if`/`while`)
# have their own desugaring path separate from the value-position case above.
@test jl_eval(test_mod, Expr(:if, Expr(:&&), 1, 2); edition=JL_NEW_EDITION) == 1
@test jl_eval(test_mod, Expr(:if, Expr(:&&, true), 1, 2); edition=JL_NEW_EDITION) == 1
@test jl_eval(test_mod, Expr(:if, Expr(:&&, false), 1, 2); edition=JL_NEW_EDITION) == 2
@test jl_eval(test_mod, Expr(:if, Expr(:||), 1, 2); edition=JL_NEW_EDITION) == 2
@test jl_eval(test_mod, Expr(:if, Expr(:||, true), 1, 2); edition=JL_NEW_EDITION) == 1
@test jl_eval(test_mod, Expr(:if, Expr(:||, false), 1, 2); edition=JL_NEW_EDITION) == 2

# Same, but with the condition inside a block (the `isblock` branch of
# `expand_condition`)
@test jl_eval(test_mod, Expr(:if, Expr(:block, Expr(:&&, true)), 1, 2); edition=JL_NEW_EDITION) == 1
@test jl_eval(test_mod, Expr(:if, Expr(:block, Expr(:||, false)), 1, 2); edition=JL_NEW_EDITION) == 2
@test jl_eval(test_mod, Expr(:if, Expr(:block, Expr(:&&)), 1, 2); edition=JL_NEW_EDITION) == 1

# Degenerate arities nested inside another `&&`/`||` (flattened away by
# `expand_cond_children`)
@test jl_eval(test_mod, Expr(:if, Expr(:&&, Expr(:&&)), 1, 2); edition=JL_NEW_EDITION) == 1
@test jl_eval(test_mod, Expr(:if, Expr(:&&, Expr(:&&, false), true), 1, 2); edition=JL_NEW_EDITION) == 2

# `while` conditions share `expand_condition` with `if`
@test jl_eval(test_mod, Expr(:while, Expr(:||), 1); edition=JL_NEW_EDITION) === nothing
@test jl_eval(test_mod, Expr(:while, Expr(:&&), Expr(:break)); edition=JL_NEW_EDITION) === nothing

@test JuliaLowering.include_string(test_mod, """
true && "hi"
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
true && true && "hi"
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
false && "hi"
""") == false

@test JuliaLowering.include_string(test_mod, """
true && false && "hi"
""") == false

@test JuliaLowering.include_string(test_mod, """
begin
    z = true && "hi"
    z
end
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
begin
    z = false && "hi"
    z
end
""") == false


@test JuliaLowering.include_string(test_mod, """
true || "hi"
""") == true

@test JuliaLowering.include_string(test_mod, """
true || true || "hi"
""") == true

@test JuliaLowering.include_string(test_mod, """
false || "hi"
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
false || true || "hi"
""") == true

@test JuliaLowering.include_string(test_mod, """
false || false || "hi"
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
begin
    z = false || "hi"
    z
end
""") == "hi"

@test JuliaLowering.include_string(test_mod, """
begin
    z = true || "hi"
    z
end
""") == true

end

@testset "(AI) nested `&&` and `||` chains" begin
    # Results and evaluation order of nested chains and of `||` values are the
    # flisp lowering's
    for body in [
        "(t(:a, a) || t(:b, b)) && t(:c, c)",
        "(t(:a, a) && t(:b, b)) || t(:c, c)",
        "t(:a, a) && (t(:b, b) || t(:c, c)) && :d",
        "t(:a, a) || (t(:b, b) && t(:c, c)) || :d",
        "if (t(:a, a) || t(:b, b)) && t(:c, c); 1; else; 2; end",
        "if (t(:a, a) && t(:b, b)) || t(:c, c); 1; else; 2; end",
        "if t(:a, a) || (t(:b, b) && t(:c, c)); 1; else; 2; end",
        "if t(:a, a) || (t(:b, b) && return :r) || t(:c, c); 1; else; 2; end",
        "while (t(:a, a) || t(:b, b)) && t(:c, c); a = b = c = false; end",
        "(t(:a, a) || t(:b, b)) && return :r; :fallthrough",
        "(t(:a, a) && t(:b, b)) || return :r; :fallthrough",
        "(t(:a, a) && return :r) || t(:b, b)",
        "(t(:a, a) || return :r) && t(:b, b)",
        "y = t(:a, a) || (t(:b, b) && t(:c, c)) || :d; y",
        "!(t(:a, a) || t(:b, b) || t(:c, c))",
        "identity((t(:x, 0); t(:a, a)) || t(:b, b))",
        "identity(t(:a, a) || return :r)",
        "identity((t(:a, a) && return :r) || t(:b, b))",
        "identity(t(:a, a) || (return :r) || t(:b, b))",
        "identity(t(:a, a) || (t(:b, b) && (t(:c, c) || :d)))",
        "t(:a, a) || t(:b, b) || false",
        "identity(t(:a, a) ? true : t(:b, b))",
        "identity((t(:a, a) ? true : t(:b, b)) || t(:c, c))",
    ]
        src = """
        function (log, a, b, c)
            t(name, v) = (push!(log, name); v)
            $body
        end
        """
        f_jl = JuliaLowering.include_string(test_mod, src)
        f_fl = fl_eval(test_mod, src)
        call(f, args...) = (log = Symbol[]; (Base.invokelatest(f, log, args...), log))
        for a in (true, false), b in (true, false), c in (true, false)
            @test call(f_jl, a, b, c) == call(f_fl, a, b, c)
        end
    end

    # Inference narrows the types of the variables tested in the terms of a chain,
    # including through the value of `||`
    JuliaLowering.include_string(test_mod, """
    begin
        nested_or_guard(x::Union{Nothing,Int}) = ((x === nothing || x < 0) && return 0; x)
        nested_and_guard(x::Union{Nothing,Int}) = ((x !== nothing && x >= 0) || return 0; x)
        negated_or_guard(x) = (!(x isa Symbol || x isa Int) && return 0; x)
        negated_nested_guard(x, c) = (!((c && x isa Symbol) || x isa Int) && return 0; x)
        function is_symbol_or_int(tag, x)
            tag isa Int || return false
            return x isa Symbol || x isa Int
        end
        interprocedural_or_guard(tag, x) = (is_symbol_or_int(tag, x) || return 0; x)
        splatted_or_guard(args) = (x -> (!(x isa Symbol || x isa Int) && return 0; x))(args...)
        ternary_value(r) = identity(r[] ? true : nothing)
        ternary_term_value(r, b) = identity((r[] ? true : b) || nothing)
    end
    """)
    @test Base.infer_return_type(test_mod.nested_or_guard, (Union{Nothing,Int},)) === Int
    @test Base.infer_return_type(test_mod.nested_and_guard, (Union{Nothing,Int},)) === Int
    @test Base.infer_return_type(test_mod.negated_or_guard, (Any,)) == Union{Int,Symbol}
    @test Base.infer_return_type(test_mod.negated_nested_guard, (Any,Bool)) == Union{Int,Symbol}
    @test Base.infer_return_type(test_mod.interprocedural_or_guard, (Any,Any)) == Union{Int,Symbol}
    @test Base.infer_return_type(test_mod.splatted_or_guard, (Tuple{Any},)) == Union{Int,Symbol}
    # ... but a value written as `c ? true : x` is still `true`
    @test Base.infer_return_type(test_mod.ternary_value, (Base.RefValue{Any},)) == Union{Nothing,Bool}
    @test Base.infer_return_type(test_mod.ternary_term_value, (Base.RefValue{Any},Bool)) == Union{Nothing,Bool}

    # An assignment in a nested chain may be skipped, so closures capturing the
    # variable after the chain must share it
    src = """
    function (current, xs)
        cbs = []
        i = 0
        while (i += 1) <= length(xs) && (isnothing(xs[i]) || (current = xs[i]) > 0)
            push!(cbs, () -> current)
        end
        map(f -> f(), cbs)
    end
    """
    @test Base.invokelatest(JuliaLowering.include_string(test_mod, src), 10, Any[nothing, 2, 3]) ==
        Base.invokelatest(fl_eval(test_mod, src), 10, Any[nothing, 2, 3]) == [3, 3, 3]
    # ... including an assignment in the first term, which reruns in a loop
    src = """
    function (io)
        cbs = []
        local ch
        while ((ch = read(io, Char)) == '_' || isletter(ch)) && isascii(ch)
            push!(cbs, () -> ch)
        end
        map(f -> f(), cbs)
    end
    """
    @test Base.invokelatest(JuliaLowering.include_string(test_mod, src), IOBuffer("_a!")) ==
        Base.invokelatest(fl_eval(test_mod, src), IOBuffer("_a!")) == ['!', '!']

    # Every term of a nested chain must be a `Bool`
    @test_throws TypeError JuliaLowering.include_string(test_mod, "(false || 1) && true")
    @test_throws TypeError JuliaLowering.include_string(test_mod, "(true && 1) || true")

    # Degenerate arities of a nested chain
    @test jl_eval(test_mod, Expr(:&&, Expr(:||), true); edition=JL_NEW_EDITION) == false
    @test jl_eval(test_mod, Expr(:||, Expr(:&&), false); edition=JL_NEW_EDITION) == true
    @test jl_eval(test_mod, Expr(:if, Expr(:&&, Expr(:||, false), true), 1, 2); edition=JL_NEW_EDITION) == 2
    # A 1-arg chain wrapping a chain of the outer kind, eg from `Base.Cartesian.@nall 1`
    @test jl_eval(test_mod, Expr(:if, Expr(:||, Expr(:&&, Expr(:||, false, true)), false), 1, 2); edition=JL_NEW_EDITION) == 1
    @test jl_eval(test_mod, Expr(:||, Expr(:&&, Expr(:||, false, false)), false, true); edition=JL_NEW_EDITION) == true
end

@testset "(AI) diverging (`return`) condition terms" begin
    # A `&&`/`||` chain used directly as an `if`/`elseif` test may contain a
    # `return` as a (flattened) operand, eg PSSFSS's `a && b && return true` used as
    # a bare `elseif` test with an empty body. The `return` term compiles to a
    # divergence (no reachable value); `compile_conditional` must skip the gate for
    # it rather than crash. All expected values below are the flisp lowering's.

    # Trailing `return` in a `&&` test with an empty `elseif` body (the MWE)
    fa = JuliaLowering.include_string(test_mod, """
    function (x, y)
        if y == 1
            return 10
        elseif y == 2 && x == 2 && return 20
        elseif y == 3
            return 30
        end
        return 99
    end
    """)
    @test fa(2, 1) === 10   # first branch
    @test fa(2, 2) === 20   # `&&` chain reaches the `return`
    @test fa(3, 2) === 99   # `x == 2` false -> chain false -> fall through
    @test fa(2, 3) === 30   # later branch still reachable
    @test fa(0, 0) === 99

    # Trailing `return` in a `||` test
    fd = JuliaLowering.include_string(test_mod, """
    function (x, y)
        if y == 1
            return 10
        elseif x == 2 || return 20
        elseif y == 3
            return 30
        end
        return 99
    end
    """)
    @test fd(2, 1) === 10
    @test fd(0, 2) === 20   # `x == 2` false -> `return 20`
    @test fd(2, 2) === 99   # `x == 2` true -> empty body -> fall through
    @test fd(0, 3) === 20   # reached before the `y == 3` branch

    # `return` in a non-final position of the flattened chain (via parens): the
    # terms after it are unreachable and must be dropped.
    fh = JuliaLowering.include_string(test_mod, """
    function (a, b)
        if (a && return 20) && b
            return 111
        end
        return 99
    end
    """)
    @test fh(true, false) === 20    # `a` true -> `return 20`; `b` never evaluated
    @test fh(false, true) === 99    # `a` false -> chain false -> skip body

    # `||` with a non-final diverging term
    fj = JuliaLowering.include_string(test_mod, """
    function (a, b)
        if (a || return 20) || b
            return 111
        end
        return 99
    end
    """)
    @test fj(true, false) === 111   # `a` true -> short circuit -> body
    @test fj(false, true) === 20    # `a` false -> `return 20`; `b` unreachable

    # The body of an `if` whose test always diverges when true is unreachable.
    fb = JuliaLowering.include_string(test_mod, """
    function (x, y)
        if y == 2 && x == 2 && return 20
            return 111
        end
        return 99
    end
    """)
    @test fb(2, 2) === 20
    @test fb(3, 2) === 99
    @test fb(2, 3) === 99

    # Diverging test of a ternary (`?:` lowers to `if`)
    ff = JuliaLowering.include_string(test_mod, """
    function (a, y, z)
        (a && return 20) ? y : z
    end
    """)
    @test ff(true, 1, 2) === 20     # diverges before the ternary result
    @test ff(false, 1, 2) === 2     # chain false -> select `z`

    # `return` as a `&&` term in *value* position (already handled via the
    # `if`-desugaring path) must keep working.
    fg = JuliaLowering.include_string(test_mod, """
    function (a)
        x = a && return 1
        x
    end
    """)
    @test fg(true) === 1
    @test fg(false) === false
end

@testset "symbolic goto/label" begin
    @test JuliaLowering.include_string(test_mod, """
    let
        a = []
        i = 1
        @label foo
        push!(a, i)
        i = i + 1
        if i <= 2
            @goto foo
        end
        a
    end
    """) == [1,2]
end
