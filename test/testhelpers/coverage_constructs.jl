# This file is a part of Julia. License is MIT: https://julialang.org/license

# Coverage for constructs that have regressed; expected lines are in test/cmdlineargs.jl.

module CoverageConstructs

function with_local(x)
    local y
    y = x + 1
    return y
end

function with_let(x)
    let z
        z = x
        return z
    end
end

macro adds_lines()
    quote
        a = 1
        a + 1
    end
end

function uses_macro()
    @adds_lines
end

function implicit_return(x)
    if x > 0
        x + 1
    else
        x - 1
    end
end

Base.@assume_effects :foldable function foldable(x)
    y = x + 1
    return y * 2
end

function folds(n)
    s = 0
    for _ in 1:n
        s += foldable(3)
    end
    return s
end

function only_active_branch(x)
    @static if true
        return x + 1
    else
        return x - 1
    end
end

@noinline check(x) = x > 0 ? error() : x

function finally_after_error(v, i)
    try
        check(i)
    finally
        v[i] = 0
    end
end

function return_after_error(x)
    x > 0 &&
        error(); return x
end

function goto_same_line(x)
    x > 0 || @goto done
    check(-x); @label done; return check(x)
end

function and_or(x, y)
    x > 0 &&
        y > 0 || check(0)
    return x
end

function after_break(n)
    for i in 1:n
        if i > 5
            break; end; end; return n
end

function loop_first(r)
    while (r[] -= 1) > 0; end
    return r
end

end # module

const C = CoverageConstructs
ok = C.with_local(1) == 2 &&
     C.with_let(1) == 1 &&
     C.uses_macro() == 2 &&
     C.implicit_return(1) == 2 &&
     C.implicit_return(-1) == -2 &&
     C.folds(3) == 24 &&
     C.only_active_branch(1) == 2 &&
     (v = [1]; try C.finally_after_error(v, 1) catch; v == [0] end) &&
     C.return_after_error(0) == 0 &&
     C.goto_same_line(0) == 0 &&
     C.and_or(0, 1) == 0 &&
     C.after_break(2) == 2 &&
     C.loop_first(Ref(3))[] == 0
exit(ok ? 0 : 1)
