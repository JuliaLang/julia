test_mod = Module()

# Capture assigned before closure
@test JuliaLowering.include_string(test_mod, """
let
    x = 1
    f(y) = x+y
    f(2), f(3)
end
""") == (3,4)

# Capture assigned after closure
@test JuliaLowering.include_string(test_mod, """
let
    f(y) = x+y
    x = 1
    f(2)
end
""") == 3

# Capture assigned inside closure
@test JuliaLowering.include_string(test_mod, """
let
    x = 1
    function f(y)
        x = y
    end
    f(100)
    x
end
""") == 100

Base.eval(test_mod, :(call_it(f, args...) = f(args...)))

# Closure where an argument `x` is captured but not boxed
@test JuliaLowering.include_string(test_mod, """
begin
    function f_unboxed_test(x)
        z = 0
        function g()
            y = x  # x will not be boxed
            (y + 1, z)
        end
        z = 2 # will be boxed
        (x, g())
    end
    f_unboxed_test(10)
end
""") == (10,(11,2))

# Use of isdefined
@test JuliaLowering.include_string(test_mod, """
begin
    function f_isdefined(x)
        local w
        function g()
            z = 3
            (@isdefined(x), # unboxed, always defined capture
             @isdefined(y), # boxed capture
             @isdefined(z), # normal local var
             @isdefined(w)) # boxed undefined var
        end
        y = 2
        (@isdefined(y), @isdefined(w), g())
    end
    f_isdefined(1)
end
""") == (true, false, (true, true, true, false))

# `@isdefined` before the only assignment of a captured variable
@test JuliaLowering.include_string(test_mod, """
begin
    function f_isdefined_before_assign()
        r = @isdefined(x)
        x = 1
        g() = x
        r
    end
    f_isdefined_before_assign()
end
""") === false

# Mutually recursive closures (closure capturing a closure)
@test JuliaLowering.include_string(test_mod, """
let
    function recursive_a(n)
        here = (:a, n)
        n <= 0 ? here  : (here, recursive_b(n-1))
    end
    function recursive_b(n)
        ((:b, n), recursive_a(n-1))
    end
    recursive_a(2)
end
""") == ((:a, 2), ((:b, 1), (:a, 0)))

# Global method capturing local variables
JuliaLowering.include_string(test_mod, """
begin
    local x = 1
    function f_global_method_capturing_local()
        x = x + 1
    end
end
""")
@test test_mod.f_global_method_capturing_local() == 2
@test test_mod.f_global_method_capturing_local() == 3

# quote interpolated AST
@test JuliaLowering.include_string(test_mod, """
let x = Symbol("foo"), xq = QuoteNode(x)
    global function f_global_method_capturing_sym()
        x, xq
    end
    f_global_method_capturing_sym()
end
""") == (:foo, QuoteNode(:foo))
@test JuliaLowering.include_string(test_mod, """
global dont_resolve = 1
let x = GlobalRef(@__MODULE__, :dont_resolve), xq = QuoteNode(x)
    global function f_global_method_capturing_gr()
        x, xq
    end
    f_global_method_capturing_gr()
end
""") == (GlobalRef(test_mod, :dont_resolve), QuoteNode(GlobalRef(test_mod, :dont_resolve)))

# Closure with multiple methods depending on local variables
f_closure_local_var_types = JuliaLowering.include_string(test_mod, """
let T=Int, S=Float64
    function f_closure_local_var_types(::T)
        1
    end
    function f_closure_local_var_types(::S)
        1.0
    end
end
""")
@test f_closure_local_var_types(2) == 1
@test f_closure_local_var_types(2.0) == 1.0
@test_throws MethodError f_closure_local_var_types("hi")

# Multiply nested closures. In this case g_nest needs to capture `x` in order
# to construct an instance of `h_nest()` inside it.
@test JuliaLowering.include_string(test_mod, """
begin
    function f_nest(x)
        function g_nest(y)
            function h_nest(z)
                (x,y,z)
            end
        end
    end

    f_nest(1)(2)(3)
end
""") === (1,2,3)

# Closure with return type must capture the return type
@test JuliaLowering.include_string(test_mod, """
let T = Int
    function f_captured_return_type()::T
        2.0
    end
    f_captured_return_type()
end
""") === 2

# Capturing a typed local
@test JuliaLowering.include_string(test_mod, """
let T = Int
    x::T = 1.0
    function f_captured_typed_local()
        x = 2.0
    end
    f_captured_typed_local()
    x
end
""") === 2

# Capturing a typed local where the type is a nontrivial expression
@test begin
    res = JuliaLowering.include_string(test_mod, """
    let T = Int, V=Vector
        x::V{T} = [1,2]
        function f_captured_typed_local_composite()
            x = [100.0, 200.0]
        end
        f_captured_typed_local_composite()
        x
    end
    """)
    res == [100, 200] && eltype(res) == Int
end

# Evil case where we mutate `T` which is the type of `x`, such that x is
# eventually set to a Float64.
#
# Completely dynamic types for variables should be disallowed somehow?? For
# example, by emitting the expression computing the type of `x` alongside the
# newvar node. However, for now we verify that this potentially evil behavior
# is compatible with the existing implementation :)
@test JuliaLowering.include_string(test_mod, """
let T = Int
    x::T = 1.0
    function f_captured_mutating_typed_local()
        x = 2
    end
    T = Float64
    f_captured_mutating_typed_local()
    x
end
""") === 2.0

# Anon function syntax
@test JuliaLowering.include_string(test_mod, """
begin
    local y = 2
    call_it(x->x+y, 3)
end
""") == 5

# Anon function syntax with `where`
@test JuliaLowering.include_string(test_mod, """
begin
    local y = 2
    call_it((x::T where {T<:Integer})->x+y, 3)
end
""") == 5

# Do block syntax
@test JuliaLowering.include_string(test_mod, """
begin
    local y = 2
    call_it(3) do x
        x + y
    end
end
""") == 5

# Attempt to reference capture which is not assigned
@test_throws UndefVarError(:x, :local) JuliaLowering.include_string(test_mod, """
let
    function f()
        x
    end
    f()
    x = 1
end
""")

# Opaque closure
@test JuliaLowering.include_string(test_mod, """
let y = 1
    oc = Base.Experimental.@opaque x->2x + y
    oc(3)
end
""") == 7

# Opaque closure with `...`
@test JuliaLowering.include_string(test_mod, """
let
    oc = Base.Experimental.@opaque (xs...)->xs
    oc(3,4,5)
end
""") == (3,4,5)

# Opaque closure lambda from a macro expansion
@test JuliaLowering.include_string(test_mod, """
let
    oc = Base.Experimental.@opaque(@noinline x->2x)
    oc(3)
end
""") == 6

# Opaque closure from an anonymous `function` (the signature `(xs...)` is parsed
# as a bare `...` without a `tuple`)
@test JuliaLowering.include_string(test_mod, """
let y = 1
    oc = Base.Experimental.@opaque function (x)
        return 2x + y
    end
    oc(3)
end
""") == 7
@test JuliaLowering.include_string(test_mod, """
let
    oc = Base.Experimental.@opaque function (xs...)
        return xs
    end
    oc(3,4,5)
end
""") == (3,4,5)

# `where` makes the argument type a UnionAll, rejected at runtime as in flisp
@test_throws "must be a tuple type" JuliaLowering.include_string(test_mod, """
Base.Experimental.@opaque ((x::T,y::T) where {T}) -> 123
""")
@test_throws "must be a tuple type" JuliaLowering.include_string(test_mod, """
Base.Experimental.@opaque function (x::T,y::T) where {T}
    123
end
""")
@test_throws LoweringError JuliaLowering.include_string(test_mod, """
Base.Experimental.@opaque Tuple{Int}->_ ((x,) where {T}) -> 123
""")

# Opaque closure inside a closure can capture the enclosing closure's captures
@test JuliaLowering.include_string(test_mod, """
let y = [1]
    outer = () -> begin
        inner = Base.Experimental.@opaque n -> n in y
        inner(1)
    end
    outer()
end
""") === true

# Nested opaque closure capture preserves boxed variable sharing
@test JuliaLowering.include_string(test_mod, """
let y = 1
    outer = () -> begin
        inner = Base.Experimental.@opaque () -> begin
            y = y + 1
        end
        inner()
    end
    outer()
    y
end
""") === 2

# Opaque closure nested in another opaque closure can capture the outer OC environment
@test JuliaLowering.include_string(test_mod, """
let y = [1]
    outer = Base.Experimental.@opaque () -> begin
        inner = Base.Experimental.@opaque n -> n in y
        inner(1)
    end
    outer()
end
""") === true

# Closure in an opaque closure that is a statement, or the right-hand side of one
for (body, result) in [
        "(() -> 1)()" => 1
        "[i for i in 1:3 if i > 1]" => [2, 3]
        "(Base.Experimental.@opaque () -> (() -> 1)())()" => 1
    ], code in [
        "Base.Experimental.@opaque () -> $body"
        "c = Base.Experimental.@opaque () -> $body"
        "global c = Base.Experimental.@opaque () -> $body"
        "const c = Base.Experimental.@opaque () -> $body"
        "c::Any = Base.Experimental.@opaque () -> $body"
        "let c = Base.Experimental.@opaque () -> $body; c; end"
    ]
    @test JuliaLowering.include_string(Module(), code)() == result
end
# It is defined in front of the statement, not of the block
@test JuliaLowering.include_string(test_mod, """
let
    T = Int
    c = Base.Experimental.@opaque () -> begin
        f(x::T) = x
        f(1)
    end
    c()
end
""") === 1

# Opaque closure type-bound expressions can capture enclosing closure captures
@test JuliaLowering.include_string(test_mod, """
let T = Tuple{Int}
    outer = () -> begin
        inner = Base.Experimental.@opaque T -> _ (n) -> n
        inner(1)
    end
    outer()
end
""") === 1
@test JuliaLowering.include_string(test_mod, """
let RT = Float64
    outer = () -> begin
        inner = Base.Experimental.@opaque _ -> RT () -> 1.0
        inner()
    end
    outer()
end
""") === 1.0

# OC in lambda
@test JuliaLowering.include_string(test_mod, """
(x->(y->(z->(Base.Experimental.@opaque ()->"opaque"))('z'))('y'))('x')()
""") == "opaque"
@test JuliaLowering.include_string(test_mod, """
(x->(y->(z->(Base.Experimental.@opaque ()->(x,y,z)))('z'))('y'))('x')()
""") == ('x','y','z')

# Argument reassigned in outer scope - no Box needed
@test JuliaLowering.include_string(test_mod, """
begin
    function f_arg_reassign(x)
        x = 1
        return ()->x
    end
    f_arg_reassign(100)()
end
""") == 1

# Argument reassigned in if-branch before capture - no Box needed (PR #60567 review)
@test JuliaLowering.include_string(test_mod, """
begin
    function f_arg_if_branch(x, cond)
        if cond
            x = 5
            return ()->x
        end
        return x
    end
    # When closure is returned, it captures the reassigned value
    f_arg_if_branch(100, true)()
end
""") == 5

@test JuliaLowering.include_string(test_mod, """
begin
    function f_arg_if_branch2(x, cond)
        if cond
            x = 5
            return ()->x
        end
        return x
    end
    # When original value is returned
    f_arg_if_branch2(100, false)
end
""") == 100

# Variable declared outside loop, assigned inside - needs Box (issue #37690)
@test JuliaLowering.include_string(test_mod, """
begin
    function f_loop_capture()
        local f
        local x
        for k = 1 : 2
            x = k
            if k == 1
                f = () -> x
            end
        end
        f()
    end
    f_loop_capture()
end
""") == 2

# Typed local declared outside loop, assigned inside - needs Box (issue #37690)
@test JuliaLowering.include_string(test_mod, """
begin
    function f_typed_local_loop()
        local f
        local x::Int
        for k = 1:2
            x = k
            if k == 1
                f = () -> x
            end
        end
        f()
    end
    f_typed_local_loop()
end
""") == 2

# Label can be jumped to, bypassing assignment - needs Box
@test JuliaLowering.include_string(test_mod, """
let
    @goto L
    y = 1
    @label L
    f = ()->y
    f.y
end
""") isa Core.Box

@testset "`@goto` into a scope" for run in (jl_eval, fl_eval)
    # The variables are new in each iteration, also if `@goto` enters the loop from outside
    @test run(@newmod(), """
    function f()
        fs = []
        i = 0
        while i < 2
            i += 1
            @goto outside
            let x
                @label inside
                x = i
                push!(fs, () -> x += 1)
            end
        end
        return [f() for f in fs]
        @label outside
        @goto inside
    end
    f()
    """) == [2, 3]

    # not captured
    @testset "$read" for (x, read) in [
            :x => "x + 1", :y => "y + 1", :z => "z + 1", :x => "w = @label out break out x"
        ]
        @test_throws UndefVarError(x, :local) run(@newmod(), """
        for i in 1:2
            i > 1 && @goto inside
            let x = i, y = i
                local z = i
                @label inside
                $read
                y = 0
            end
        end
        """)
    end

    # The code around the scope is only a `let`, or a signature (not fixed in flisp)
    @test run(@newmod(), "let; @goto inside; let x = 1; @label inside; x = 2; (() -> x)(); end; end") == 2
    run === jl_eval && @test run(@newmod(), """
    f(x::(@goto inside; let T = 1; @label inside; T = Int; (() -> T)() end)) = x
    f(2)
    """) == 2

    # Leaving the scope and coming back doesn't make a new variable
    @test run(@newmod(), """
    function f()
        let x = 1
            g = () -> (x += 1)
            @goto outside
            @label back
            return g()
        end
        @label outside
        @goto back
    end
    f()
    """) == 2

    # The jump skips the assignment that comes before the closure
    @testset "$body" for body in [
            "skip && @goto inside; let x = v; @label back; return () -> x; @label inside; @goto back; end"
            "skip && @goto inside; let x = v; while true; return () -> x; @label inside; end; end"
            "skip && @goto inside; x = v; v > 1 && @goto inside; while true; return () -> x; @label inside; end"
            """skip && @goto after; x = v; v > 1 && @goto inside; while true; return () -> x; @label inside; end
               @label after; @goto inside"""
        ]
        @test_throws UndefVarError(:x, :local) run(@newmod(), "(function (skip, v); $body; end)(true, 1)()")
    end

    # Closures get the value itself if it is always assigned before
    @test run(@newmod(), """
    function f()
        fs = []
        i = 0
        z = -1
        i == 0 && @goto inside
        while i < 3
            push!(fs, () -> z)
            let x = 10i
                for j in 1:2
                    j > 1 && @goto next
                    push!(fs, () -> x)
                    @label next
                    x < 0 && push!(fs, () -> x)
                end
                @label inside
                y = (i += 1)
                i > 0 && push!(fs, () -> y)
            end
        end
        return [getfield(f, 1) for f in fs]
    end
    f()
    """) == [1, -1, 10, 2, -1, 20, 3]
end

# Argument reassigned inside loop - needs Box (argument is implicitly declared outside loop) (issue #37690)
@test JuliaLowering.include_string(test_mod, """
begin
    function f_arg_loop(x)
        local f
        for i in 1:2
            x = i
            i == 1 && (f = ()->x;)
        end
        f()
    end
    f_arg_loop(0)
end
""") == 2

# Variable in while-true loop with break - needs Box (issue #37690)
let x = JuliaLowering.include_string(test_mod, """
    begin
        function f_break_loop()
            local f
            local x
            i = 1
            while true
                x = i
                if i == 1
                    f = ()->x
                end
                i >= 3 && break
                i += 1
            end
            f.x
        end
        f_break_loop()
    end
    """)
    @test x isa Core.Box
    @test x.contents == 3
end

# Variable in while-true loop, captured right after the assignment - needs Box,
# because the closures of earlier iterations see the assignment (issue #37690)
let fs = JuliaLowering.include_string(test_mod, """
    begin
        function f_break_loop2()
            fs = []
            local x
            i = 1
            while true
                x = i
                push!(fs, ()->x)
                i >= 3 && break
                i += 1
            end
            fs
        end
        f_break_loop2()
    end
    """)
    @test all(f -> f.x isa Core.Box, fs)
    @test [f() for f in fs] == [3, 3, 3]
end

# Variables assigned in a loop with a label may be undefined after the loop
let ex = quote
        function f_labeled_loop(n)
            local v
            while n > 0
                @label retry
                n -= 1
                n == 5 && @goto retry
                v = n
            end
            (v, 1)
        end
        function f_labeled_loop_captured(n)
            local v
            while n > 0
                @label retry
                n -= 1
                n == 5 && @goto retry
                v = n
            end
            (() -> (v, 1))()
        end
        function f_labeled_loop_repeated(n)
            defined = Bool[]
            for _ in 1:2
                local v
                while n > 0
                    @label retry
                    n -= 1
                    n == 5 && @goto retry
                    v = n
                end
                push!(defined, @isdefined(v))
            end
            defined
        end
    end
    for ev in (jl_eval, fl_eval)
        m = Module()
        ev(m, ex)
        for f in (:f_labeled_loop, :f_labeled_loop_captured)
            @test ev(m, :($f(6))) == (0, 1)
            @test_throws UndefVarError(:v, :local) ev(m, :($f(0)))
        end
        @test ev(m, :(f_labeled_loop_repeated(6))) == [true, false]
    end
end

let keep = JuliaLowering.include_string(test_mod, """
    begin
        function f_for_after_capture(cond)
            if cond
                keep = Set{Base.PkgId}()
                return ()->keep
            end
            for x in 1:3; end
        end
        f_for_after_capture(true).keep
    end
    """)
    @test keep isa Set{Base.PkgId}
    @test keep == Set{Base.PkgId}()
end

# With the flisp lowering, closures share a variable that is assigned again by the next
# iteration of a loop, or after jumping back (issue #37690)
@testset "(AI) flisp: variables assigned in a loop: $code" for (is_boxed, results, code) in [
        (true, [3, 3, 3], """
            let x, fs = []
                for i in 1:3
                    x = i
                    push!(fs, ()->x)
                end
                fs
            end""")
        (true, [3, 3, 3], """
            function f(x, fs=[])
                for i in 1:3
                    x = i
                    push!(fs, ()->x)
                    i == 2 && continue
                end
                fs
            end
            f(0)""")
        (true, [2], """
            let x, fs = []
                for i in 1:2
                    try
                        x = i
                        i == 2 && error()
                        push!(fs, ()->x)
                    catch
                    end
                end
                fs
            end""")
        (true, [3, 3, 3], """
            function f(i, fs=[])
                @label again
                x = (i += 1)
                push!(fs, ()->x)
                i < 3 && @goto again
                fs
            end
            f(0)""")
        # The label is in a loop, but not the assignment
        (true, [2, 2], """
            function f(i, fs=[])
                local x
                for _ in 1:1
                    @label again
                end
                x = (i += 1)
                push!(fs, ()->x)
                i < 2 && @goto again
                fs
            end
            f(0)""")
        # Each iteration has its own variable
        (false, [1, 2, 3], """
            let fs = []
                for i in 1:3
                    x = i
                    push!(fs, ()->x)
                end
                fs
            end""")
        (false, [1, 2, 3], """
            function f(i, fs=[])
                @label again
                let x = (i += 1)
                    push!(fs, ()->x)
                end
                i < 3 && @goto again
                fs
            end
            f(0)""")
        # Nothing jumps back to before the assignment
        (false, [3], """
            function f(i, fs=[])
                @label again
                (i += 1) < 3 && @goto again
                x = i
                push!(fs, ()->x)
                i < 3 && @goto done
                @label done
                fs
            end
            f(0)""")
    ]
    closures = fl_eval(@newmod(), code)
    @test all(f -> (f.x isa Core.Box) == is_boxed, closures)
    @test [f() for f in closures] == results
end

# Function where arguments are captured into closure and assigned (boxed)
@test JuliaLowering.include_string(test_mod, """
begin
    function f_arg_captured_assigned(x)
        function g()
            x = 10
        end
        g()
        x
    end
    f_arg_captured_assigned(1)
end
""") == 10

# Closure declaration with no methods
@test JuliaLowering.include_string(test_mod, """
begin
    local no_method_f
    function no_method_f
    end
    no_method_f
end
""") isa Function

# Closure with keyword arguments
@test JuliaLowering.include_string(test_mod, """
let y = 10
    function f_kw_closure(; x=1)
        x + y
    end
    (f_kw_closure(), f_kw_closure(x=5))
end
""") == (11, 15)

# Adding kw methods to kw let-function
@test JuliaLowering.include_string(test_mod, """
let f(a; kw1 = nothing, kw2 = nothing) = "outer"
    f(::Integer; kwargs...) = "call me"
    f(1; kw1 = 1, kw2 = 2)
end
""") == "call me"

# Currently an error in both lowering implementations (closure-conversion ordering)
@test_broken JuliaLowering.include_string(test_mod, """
let f(a; kw1 = nothing, kw2 = nothing) = "outer"
    let
        f(::Integer; kwargs...) = error("call me")
    end
    f(1; kw1 = 1, kw2 = 2)
end
""") == "outer"

# Self-reference in let-function
@test JuliaLowering.include_string(test_mod, """
let f(x) = x <= 0 ? x : f(x-1)
    f(5)
end
""") == 0
@test_throws UndefVarError JuliaLowering.include_string(test_mod, """
let f(x::typeof(f)) = x
    f(f)
end
""") isa Function # desirable?

# Self-reference in let-function default args
@test JuliaLowering.include_string(test_mod, """
let f(x=f) = x
    f()
end
""") isa Function
@test_throws UndefVarError JuliaLowering.include_string(test_mod, """
let f(x::typeof(f)) = x
    f(f)
end
""") isa Function
@test JuliaLowering.include_string(test_mod, """
let f(;x=f) = x
    f()
end
""") isa Function
@test_throws UndefVarError JuliaLowering.include_string(test_mod, """
let f(;x::typeof(f)) = x
    f(x=f)
end
""") isa Function

# Lambda in the signature of a local function
@test JuliaLowering.include_string(test_mod, """
let
    function f_lambda_in_sig()
        function g(::Val{x->2x}) end
    end
    f_lambda_in_sig()
end
""") isa Function

# Closures in the signature of a local function
@testset "closure in signature: $code" for (code, result) in [
        ("let; c() = (f(x::(T = Int; let; (() -> T)(); end)) = x; f(1)); c(); end", 1),
        ("let; c() = (f(x::(T = Int; (Base.Experimental.@opaque () -> T)())) = x; f(1)); c(); end",
         1),
        # `c` has to capture a variable of the signature if the body of `f` uses it
        ("c() = (f(x::(T = Int; T)) = T; f(1)); c()", Int),
        # `y` is a local variable of the top-level thunk, but not from the signature
        ("let; c() = (f(x::(global g = () -> y; Int)) = x); y = 2; g(); end", 2),
    ]
    @test jl_eval(Module(), code) === result
end

# Anonymous function syntax with `function`
@test JuliaLowering.include_string(test_mod, """
begin
    local y = 2
    call_it(function (x) x + y end, 3)
end
""") == 5

# Closure where static parameter is captured
@test JuliaLowering.include_string(test_mod, """
begin
    function f_static_param_capture(::T) where T
        function g()
            T
        end
        g()
    end
    f_static_param_capture(1)
end
""") == Int

# Closure with static parameter that may be undefined
JuliaLowering.include_string(test_mod, """
function f_undef_static_param(x::Union{T,Nothing}) where T
    function inner()
        return T
    end
    inner
end
""")
@test_throws UndefVarError test_mod.f_undef_static_param(nothing)()
@test test_mod.f_undef_static_param(42)() == Int

@test JuliaLowering.include_string(test_mod, """
begin
    function f_inner_sp(x::T) where T
        function inner(y::U) where U
            (T, U)
        end
        (T, inner("foo"))
    end
    f_inner_sp(1)
end
""") == (Int, (Int, String))

@test JuliaLowering.include_string(test_mod, """
begin
    function f_complex_arg_sp(a)
        function inner(x::(let z = T; Vector{z} end)) where {T <: Integer}
            T, typeof(x), @isdefined(z)
        end
        inner(a)
    end
    f_complex_arg_sp([1,2,3])
end
""") == (Int, Vector{Int}, false)

@test JuliaLowering.include_string(test_mod, """
begin
    function f_inner_rt_sp(a)
        function inner(x::T)::Tuple{T, Vector{T}} where T
            (x,T[x])
        end
        inner(a)
    end
    f_inner_rt_sp(1), f_inner_rt_sp("foo")
end
""") == ((1, [1]), ("foo", ["foo"]))

@test JuliaLowering.include_string(test_mod, """
begin
    function f_many_closure_sp()
        function (); function (); function (x::T) where T; (x, T) end; end; end
    end
    f_many_closure_sp()()()(1)
end
""") == (1, Int)

@test JuliaLowering.include_string(test_mod, """
begin
    function f_many_closure_sp_capt(x::T) where T
        function (); function (); function (); (x, T) end; end; end
    end
    f_many_closure_sp_capt(1)()()()
end
""") == (1, Int)

@test JuliaLowering.include_string(test_mod, """
begin
    function f_argcapt_sp(x::T) where T
        (inner_x::T)->(x, inner_x, T)
    end
    f_argcapt_sp(1)(2)
end
""") == (1, 2, Int)

# Inner method typevar `U` depending on a static parameter `T`: the hoisted
# method def for `inner` captures `T` as a closure type parameter, making
# `inner` parametric on `T`.
@test JuliaLowering.include_string(test_mod, """
begin
    function f_typevarcapt_sp(x::T) where T
        function inner(y::U) where {U<:T}
            (x,y,T,U)
        end
    end
    f_typevarcapt_sp(1)(2)
end
""") == (1,2,Int,Int)

@testset "bound of an inner method's sparam refers to one of the outer method" begin
    for ev in (fl_eval, jl_eval)
        # flisp used the global `T`
        @test ev(Module(), """
        const T = Any
        function f(::Type{T}) where {T}
            g(x::S) where {S<:T} = (S, T)
            g(x) = :other
            (g(1), g('a'))
        end
        f(Int)
        """) === ((Int, Int), :other)
        # Bounds that refer to several sparams, also through a type expression
        @test ev(Module(), """
        function f(::Type{T}, ::Type{U}) where {T,U}
            g(::Type{S}, x::R) where {T<:S<:U, R<:(Vector{V} where V<:S)} = (R, T, U)
            g(_, _) = :other
            (g(Integer, [1]), g(Integer, ['a']), g(String, String[]))
        end
        f(Int, Real)
        """) === ((Vector{Int}, Int, Real), :other, :other)
        # Optional and keyword arguments, and an anonymous function
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g(x::S, y::T=x; k::S=x) where {S<:T} = (S, T, y, k)
            h = function (x::S) where {S<:T}; (S, T); end
            (g(1), g(1, 2; k=3), h(1))
        end
        f(Int)
        """) === ((Int, Int, 1, 1), (Int, Int, 2, 3), (Int, Int))
        # From a function further out, or hidden by one in between
        @test ev(Module(), """
        function f(::Type{T}, ::Type{U}) where {T,U}
            function g(::Type{T}) where {T}
                h(x::S, y::R) where {S<:T, R<:U} = (S, R, T, U)
                h(_, _) = :other
                (h(1, 'a'), h('a', 'a'))
            end
            g(Int)
        end
        f(Char, Char)
        """) === ((Int, Char, Int, Char), :other)
        # The bound refers to the outer `T`, everything after it to the inner one
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g() = T
            g(x::S, y::Type{T}, z::U) where {S<:T, T, U<:T} = (S, T, U)
            g(_, _, _) = :other
            (g(), g(1, Char, 'b'), g('a', Char, 'b'), g(1, Char, 2))
        end
        f(Int)
        """) === (Int, (Int, Char, Char), :other, :other)
    end
end

# https://github.com/JuliaLang/JuliaLowering.jl/issues/134#issuecomment-3739626003
JuliaLowering.include_string(test_mod, """
function f_update_outer_capture()
    local response # declare outside closure
    f = ()->begin
        response = 1
    end
    f()
    return (f, response)
end
""")
let (f, response) = test_mod.f_update_outer_capture()
    @test f.response isa Core.Box
    @test response == 1
end

# https://github.com/JuliaLang/JuliaLowering.jl/issues/147
JuliaLowering.include_string(test_mod, """
function f_box_regression147()
    function foo()
        return true
    end
    return (()->foo, foo)
end
""")
let (f, foo) = test_mod.f_box_regression147()
    @test !(f.foo isa Core.Box)
    @test f.foo === foo
end

# The internal "helper" of an (inner) kwargs function should not be boxed.
JuliaLowering.include_string(test_mod, """
function f_kwbody_box()
    function inner(x; verbose=false)
        return verbose ? x : nothing
    end
    return (inner, inner(1; verbose=true))
end
""")
let (inner, result) = test_mod.f_kwbody_box()
    @test result == 1
    # The kw body closure should be captured directly, not through a Box
    kw_body_field = only(filter(f -> contains(string(f), "#kw_body#"), fieldnames(typeof(inner))))
    @test !(getfield(inner, kw_body_field) isa Core.Box)
end

# Any `let` variables marked always-defined && assigned-once are known to
# dominate their scope, so they should not be boxed even in the presence
# of `@label`
JuliaLowering.include_string(test_mod, """
function f_let_capture_with_label()
    for x in [1,2,3]
        let x = x
            if false
                @goto done
                @label done
            else
                return (() -> x,)
            end
        end
    end
end
""")
let (f,) = test_mod.f_let_capture_with_label()
    @test !(f.x isa Core.Box)
    @test f.x == 1
end

JuliaLowering.include_string(test_mod, """
function f_arg_reassign_with_label(x)
    g() = x
    if false
        @goto done
        @label done
    end
    x = 1
    return (g, x)
end
""")
let (g, x) = test_mod.f_arg_reassign_with_label(42)
    @test g.x isa Core.Box
    @test g() == 1
    @test x == 1
end

# A captured variable doesn't need a box if no closure assigns it, and if it is always
# assigned before the closure is created, and never after that.  Each program returns
# closures which capture `x`.
@testset "(AI) boxes depend on control flow: $code" for (is_boxed, results, code) in [
        (false, [1], """
            function f(x=nothing)
                if x === nothing
                    x = 1
                end
                [()->x]
            end
            f()""")
        (false, [1, 2], """
            f(c) = (c && (x = 1) == 1 || (x = 2); [()->x])
            [f(true); f(false)]""")
        # a new variable in each iteration
        (false, [1, 20, 3], """
            let fs = []
                for i in 1:3
                    x = i
                    i == 2 && (x = 20)
                    push!(fs, ()->x)
                end
                fs
            end""")
        # `break` is the only way out of the loop
        (false, [3], """
            let x, i = 0
                while true
                    x = (i += 1)
                    i == 3 && break
                end
                [()->x]
            end""")
        # what leaves the `try` early doesn't get to the end
        (false, [1, 2], """
            function f(c)
                local x
                try
                    if c
                        x = 1
                        return [()->x]
                    end
                    x = 2
                finally
                    c = false
                end
                [()->x]
            end
            [f(true); f(false)]""")
        (true, [2], """
            let x, g
                try
                    x = 1
                    g = ()->x
                    error()
                catch
                    x = 2
                end
                [g]
            end""")
        # The `break` is for the outer loop, and goes through both `finally` blocks
        (true, [2], """
            let fs = [], x = 1
                while true
                    for i in 1:2; end
                    try
                        try
                            break
                        finally
                            sin(1)
                        end
                    finally
                        push!(fs, ()->x)
                    end
                end
                x = 2
                fs
            end""")
        # The closure is created with its first method.  Closure conversion looks
        # for that in `catch` before `else`.
        (true, [2], """
            function f()
                local g
                x = 1
                try
                    error()
                catch
                    g(::String) = 0
                    x = 2
                else
                    g() = x
                end
                [g]
            end
            f()""")
        # `@isdefined` doesn't evaluate the declared type of `y`, which would return
        (true, [2], """
            function f()
                local y::(return)
                () -> y
                x = 1
                g = ()->x
                @isdefined(y)
                x = 2
                [g]
            end
            f()""")
    ]
    closures = jl_eval(@newmod(), code)
    @test all(g -> (g.x isa Core.Box) == is_boxed, closures)
    @test [g() for g in closures] == results
end

# The analysis is for 64 variables at a time
let vars = ["x$i" for i in 1:100]
    g = jl_eval(@newmod(), """
        let
            $(join(vars, " = ")) = 1
            g = ()->($(join(vars, ", ")))
            $(join(vars[1:2:end], " = ")) = 2
            g
        end""")
    @test [getfield(g, Symbol(x)) isa Core.Box for x in vars] == isodd.(1:100)
end

# A labeled `break` can skip the assignment
jl_eval(test_mod, """
function f_maybe_undef_break(c)
    @label l begin
        c && break l
        x = 1
    end
    ()->x
end
""")
let g = test_mod.f_maybe_undef_break(true)
    @test_throws UndefVarError g()
end

@test JuliaLowering.include_string(test_mod, """
func_in_own_sig(x::typeof(func_in_own_sig)) = (x, 1)
""") isa Function
@test JuliaLowering.include_string(test_mod, """
func_in_own_sig(func_in_own_sig)
""") == (test_mod.func_in_own_sig, 1)
@test JuliaLowering.include_string(test_mod, """
function func_in_own_sp(x::T) where {T<:typeof(func_in_own_sp)}
(x, T)
end
""") isa Function
@test JuliaLowering.include_string(test_mod, """
func_in_own_sp(func_in_own_sp)
""") == (test_mod.func_in_own_sp, typeof(test_mod.func_in_own_sp))

@testset "(AI) Captured static parameters" begin
    # Captured static parameter used in a closure signature: dispatch must pin
    # `T` to the value captured in the closure's type parameter, not re-derive
    # it from the argument.
    JuliaLowering.include_string(test_mod, """
    function f_sigcapt_sp(x::T) where T
        g_sigcapt(y::T) = (y, T)
        g_sigcapt
    end
    """)
    @test test_mod.f_sigcapt_sp(1)(2) == (2, Int)
    @test_throws MethodError test_mod.f_sigcapt_sp(1)(2.5)

    # All methods of a closure share its captured static parameters, even
    # methods that don't reference them.
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_multimeth_sp(x::T) where T
            g() = T
            g(y) = (y, T)
            g
        end
        (f_multimeth_sp(1.5)(), f_multimeth_sp(1.5)(2))
    end
    """) == (Float64, (2, Float64))

    # Static parameter captured by an opaque closure (as a field, since opaque
    # closures have no closure type to parameterize)
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_oc_sp(x::T) where T
            Base.Experimental.@opaque y -> (x, y, T)
        end
        f_oc_sp(1)(2)
    end
    """) == (1, 2, Int)

    # A captured sparam's typevar bound may reference another sparam the closure
    # doesn't mention at all: `S` must be captured transitively or the hoisted
    # method signature contains a free TypeVar.  (flisp instead drops the bound.)
    JuliaLowering.include_string(test_mod, """
    function f_captsp_bound_dep(x::S, y::T) where {S, T<:AbstractVector{S}}
        g_bound_dep(z::T) = (z, T)
        g_bound_dep
    end
    """)
    let g = test_mod.f_captsp_bound_dep(1, [1, 2])
        @test g([3, 4]) == ([3, 4], Vector{Int})
        @test_throws MethodError g("nope")
        @test_throws MethodError g(Any[1, 2]) # T is pinned to Vector{Int}
    end

    # As above, but the dependency `S` is also captured normally by the body
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_captsp_bound_dep2(x::S, y::T) where {S, T<:AbstractVector{S}}
            g_bound_dep2(z::T) = (z, T, S)
            g_bound_dep2
        end
        f_captsp_bound_dep2(1, [1, 2])([3, 4])
    end
    """) == ([3, 4], Vector{Int}, Int)

    # Same, via a lower bound
    JuliaLowering.include_string(test_mod, """
    function f_captsp_lb_dep(x::T, ys::Vector{S}) where {T, S>:T}
        g_lb_dep(z::S) = (z, S)
        g_lb_dep
    end
    """)
    @test test_mod.f_captsp_lb_dep(1, Any[1.0])("anything") == ("anything", Any)

    # (broken in flisp, JL may or may not have the desired behaviour) Typevar
    # bound referencing a static parameter two closure levels up: `g` must
    # capture `T` in passing so its value reaches `h`'s creation site.
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_typevarcapt_sp_deep(::T) where T
            function g_deep()
                h_deep(y::U) where {U<:T} = (y, T, U)
                h_deep
            end
            g_deep
        end
        f_typevarcapt_sp_deep(1.5)()(2.0)
    end
    """) == (2.0, Float64, Float64)

    # Runtime state of enclosing functions can't be used in hoisted method
    # signatures or typevar bounds (flisp errors identically).
    @testset "outer variable in signature: $sig" for sig in [
            "g(y::T) = y"
            "g(y::S) where {S<:T} = y"
            "g(y::T = 1) = y"
            "g(; y::T = 1) = y"
            "(y::T) -> y"
            "g(y::(T = Int)) = y"
            "g(::Val{@isdefined(T)}) = 1"
            "g(y::(() -> T)()) = y"
            "g(y::(() -> (T = Int))()) = y"
            "g(y::(Base.Experimental.@opaque () -> T)()) = y"
            "g(y::(h(z::T) = z; Int)) = y"
            "k = () -> (g(y::T) = y)"
        ]
        msg(var) = "$var `T` cannot be used in the signature of an inner function"
        @test_throws msg("argument") JuliaLowering.include_string(
            test_mod, "function f_outer_in_sig(T); $sig; end")
        @test_throws msg("local variable") JuliaLowering.include_string(
            test_mod, "function f_outer_in_sig(); T = Int; $sig; end")
        # Reassigned in a closure, so boxed
        @test_throws msg("argument") JuliaLowering.include_string(
            test_mod, "function f_outer_in_sig(T); r() = (T = Any); $sig; end")
    end
    # A signature can use its own variables, those of top-level code, and static parameters
    @test JuliaLowering.include_string(test_mod, """
    let T = Int
        global function f_sig_ok(x::S) where S
            g(y::T, z::(U = Int; (() -> U)()), w::S) = y + z + w
            g(1, 2, x)
        end
        f_sig_ok(3)
    end
    """) == 6
    # It can also add a method to an outer function, but not use that function
    @test JuliaLowering.include_string(test_mod, """
    function f_outer_method_in_sig()
        h(x) = x
        g(y::(h() = 1; Int)) = y + h()
        g(h(1))
    end
    f_outer_method_in_sig()
    """) == 2
    @test_throws "local variable `h` cannot be used in the signature" JuliaLowering.include_string(
        test_mod, "function f_outer_in_sig(); h(x) = x; g(y::(h() = 1; typeof(h))) = y; end")

    # Global method definitions can't be nested inside functions (flisp errors
    # identically).
    @test_throws LoweringError JuliaLowering.include_string(test_mod, """
    function f_nested_global_methdef()
        global g_nested_global_methdef
        g_nested_global_methdef(x::T) where T = x
    end
    """)

    #-------------------------------------------------------------------------------
    # Static parameter capture: combinations with other closure features

    # do-block closure capturing a static parameter
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_do_sp(y::T) where T
            call_it(3) do x
                (x, y, T)
            end
        end
        f_do_sp(1.5)
    end
    """) == (3, 1.5, Float64)

    # comprehensions and generators capturing a static parameter
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_generator_sp(::T) where T
            ([T for _ in 1:2], first(T for _ in 1:1))
        end
        f_generator_sp(1)
    end
    """) == ([Int, Int], Int)

    # Closure defined inside an opaque closure, capturing a static parameter
    # through it.  This is broken in flisp ("Found raw symbol T in code returned
    # from lowering").
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_closure_in_oc_sp(x::T) where T
            Base.Experimental.@opaque () -> begin
                g() = (x, T)
                g()
            end
        end
        f_closure_in_oc_sp(1)()
    end
    """) == (1, Int)

    # Opaque closure nested inside a regular closure, capturing a static parameter
    # through it
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_oc_in_closure_sp(x::T) where T
            function mid()
                Base.Experimental.@opaque () -> (x, T)
            end
            mid
        end
        f_oc_in_closure_sp(2)()()
    end
    """) == (2, Int)

    # Local function overloaded with keyword and plain methods; the captured
    # static parameter appears only in a keyword default, which is evaluated in
    # the kwcall method, while the body method's signature mentions the closure's
    # type unparameterized.
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_kw_overload_sp(x::T) where T
            g(y; k=T) = (:kw, y, k)
            g(y::Int) = (:plain, y)
            (g(1), g(1.5), g(1.5; k=2))
        end
        f_kw_overload_sp(1)
    end
    """) == ((:plain, 1), (:kw, 1.5, Int), (:kw, 1.5, 2))

    # Keyword closure with the captured sparam in both signature and kw default:
    # dispatch through the kw sorter still pins `T`.
    JuliaLowering.include_string(test_mod, """
    function f_kwsig_sp(x::T) where T
        g_kwsig(y::T; k=T) = (y, k, T)
        g_kwsig
    end
    """)
    let g = test_mod.f_kwsig_sp(1)
        @test g(2) == (2, Int, Int)
        @test g(2; k=Int8) == (2, Int8, Int)
        @test_throws MethodError g(2.5)
    end

    # Self-recursive closure capturing a static parameter
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_recursive_sp(x::T) where T
            g(n) = n <= 0 ? T : g(n - 1)
            g(3)
        end
        f_recursive_sp(1.5)
    end
    """) == Float64

    # Boxed (assigned) captured local and captured static parameter in one closure
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_box_plus_sp(x::T) where T
            c = 0
            g() = (c += 1; (c, T))
            (g(), g())
        end
        f_box_plus_sp(1im)
    end
    """) == ((1, Complex{Int}), (2, Complex{Int}))

    # @isdefined of a captured static parameter inside a closure; an undefined
    # sparam throws at closure creation (as in flisp), not at the @isdefined
    JuliaLowering.include_string(test_mod, """
    function f_isdefined_sp(x::Union{T,Nothing}) where T
        g_isdefined_sp() = @isdefined(T)
        g_isdefined_sp
    end
    """)
    @test test_mod.f_isdefined_sp(1)()
    @test_throws UndefVarError test_mod.f_isdefined_sp(nothing)

    # Closure with an anonymous static parameter of its own plus a captured one.
    # Only the old edition warns about the unused (mangled) `_` type variable.
    @test_warn r"declares type variable _" @test jl_eval(test_mod, """
    begin
        function f_anon_sp_closure(x::T) where T
            g(y) where _ = (y, T)
            g(2)
        end
        f_anon_sp_closure(1)
    end
    """; edition=JL_OLD_EDITION) == (2, Int)
    @test_nowarn @test jl_eval(test_mod, """
    begin
        function f_anon_sp_closure_new(x::T) where T
            g(y) where _ = (y, T)
            g(2)
        end
        f_anon_sp_closure_new(1)
    end
    """; edition=JL_NEW_EDITION) == (2, Int)

    # `let` inside a closure signature referencing a captured static parameter
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_let_sig_sp(::T) where T
            g(x::(let v = T; Vector{v} end)) = x
            g
        end
        f_let_sig_sp(1)([1, 2])
    end
    """) == [1, 2]

    # Undetermined static parameter throws at closure creation (flisp parity)
    @test_throws UndefVarError JuliaLowering.include_string(test_mod, """
    begin
        function f_undet_sp_creation(x::T, y::S) where {T, S>:T}
            g(z::S) = z
            g
        end
        f_undet_sp_creation(1, 2.5)
    end
    """)

    # Signature capture through four levels of nested closures
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_sig_capture_depth4(x::T) where T
            function a()
                function b()
                    function c()
                        d(y::T) = (y, T)
                        d(x)
                    end
                    c()
                end
                b()
            end
            a()
        end
        f_sig_capture_depth4(42)
    end
    """) == (42, Int)

    # The closure's own sparam shadows the captured one, with the outer as bound
    JuliaLowering.include_string(test_mod, """
    function f_shadow_sp_bound(x::T) where T
        g_shadow(y::T) where {T<:T} = (y, T)
        g_shadow
    end
    """)
    let g = test_mod.f_shadow_sp_bound(1)
        @test g(2) == (2, Int)
        @test_throws MethodError g(2.5) # inner T <: outer T == Int
    end

    # Vararg length pinned by a captured static parameter
    JuliaLowering.include_string(test_mod, """
    function f_vararg_n_sp(::Val{N}) where N
        g_vararg_n(xs::Vararg{Int,N}) = xs
        g_vararg_n
    end
    """)
    let g = test_mod.f_vararg_n_sp(Val(2))
        @test g(1, 2) == (1, 2)
        @test_throws MethodError g(1, 2, 3) # N is pinned to 2
    end

    # Return-type annotation is the only use of the captured static parameter
    JuliaLowering.include_string(test_mod, """
    function f_rett_only_sp(x::T) where T
        g_rett(y)::T = y
        g_rett
    end
    """)
    @test test_mod.f_rett_only_sp(1)(2) === 2
    @test_throws MethodError test_mod.f_rett_only_sp(1)("s") # convert(Int, "s")

    # Two sibling closures capturing the same static parameter (and sharing its
    # typevar object in their hoisted method signatures)
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_two_closures_sp(x::T) where T
            g(y::T) = (y, :g)
            h(y::T) = (y, :h)
            (g(x), h(x))
        end
        f_two_closures_sp(2)
    end
    """) == ((2, :g), (2, :h))

    # A closure which captures nothing must be creatable even when the enclosing
    # method's sparams are undetermined: closures must capture only the sparams
    # they (transitively) reference, not all lexically enclosing ones.
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nocapt_undet_sp(x::Union{T,Nothing}) where T
            g_nocapt() = 1
            g_nocapt
        end
        f_nocapt_undet_sp(nothing)()
    end
    """) == 1

    # The static parameter's owner is itself a nested closure: its hoisted typevar
    # assignments must be emitted before the inner closure's hoisted methods,
    # which reference them (issue found as a segfault from a forward SSA ref).
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nested_owner_body()
            function g(x::T) where T
                () -> T
            end
            g
        end
        f_nested_owner_body()(1)()
    end
    """) == Int

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nested_owner_sig()
            function g(x::T) where T
                h(y::T) = (y, T)
                h(x)
            end
            g
        end
        f_nested_owner_sig()(2.5)
    end
    """) == (2.5, Float64)

    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_nested_owner_bound()
            function g(x::T) where T
                # `() -> U` also captures `T`
                h(y::U) where {U<:T} = (y, T, (() -> U)())
                h(x)
            end
            g
        end
        f_nested_owner_bound()(3)
    end
    """) == (3, Int, Int)

    # Sparams owned by two different nesting levels, captured together
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_two_level_sps(a::A) where A
            function g(x::T) where T
                () -> (A, T)
            end
            g
        end
        f_two_level_sps(1im)(2.5)()
    end
    """) == (Complex{Int}, Float64)

    # method_defs in value position (not a top-level sequence point), with a
    # nested closure capturing the sparam
    @test JuliaLowering.include_string(test_mod, """
    begin
        x_value_pos_sp = (f_value_pos_sp(y::T) where T = () -> T)
        f_value_pos_sp(42)()
    end
    """) == Int

    # CC must not lift typevar T above assignment to x
    @test JuliaLowering.include_string(test_mod, """
    for x in (Int, Float64)
        global f_local_in_tvbounds
        f_local_in_tvbounds(y::T) where {T<:x} = T
    end
    """) == nothing
    @test JuliaLowering.include_string(test_mod, """
    f_local_in_tvbounds(1)
    """) == Int
    @test JuliaLowering.include_string(test_mod, """
    f_local_in_tvbounds(1.0)
    """) == Float64

    @test JuliaLowering.include_string(test_mod, """
    global g_tvbound = Int
    for i in 1:2
        global f_global_in_tvbounds, g_tvbound
        f_global_in_tvbounds(y::T) where {T<:g_tvbound} = (i, T)
        g_tvbound = Float64
    end
    f_global_in_tvbounds(1), f_global_in_tvbounds(1.5)
    """) == ((1, Int), (2, Float64))

    # The methods of the closures are lifted out of the loop, but the typevars of
    # the global methods aren't, and their bounds differ between iterations
    @test JuliaLowering.include_string(test_mod, """
    for F in (Float32, Float64)
        global f_loop_sp(x::S) where {S<:F} = (() -> S)()
        global f_loop_sp_vector(x::Vector{S}) where {S<:F} =
            ([S(2)*y for y in x], sum(S(2)*y for y in x))
        global function f_loop_sp_do(x::S, n) where {S<:F}
            map(1:n) do i
                x + S(i)
            end
        end
        global f_loop_sp_optarg(x::S, y=(() -> S)()) where {S<:F} = y
        # used in the signature only
        global f_loop_sp_sig(x::S) where {S<:F} =
            (g(::S) = 1; g(::Any) = 2; (g(x), g("")))
        # used by two levels of closures and in a bound
        global f_loop_sp_nested(x::V) where {S<:F, V<:AbstractVector{S}} =
            (g(y::U) where {U<:S} = (() -> (S, U, V))(); g(x[1]))
    end
    """) == nothing
    @testset for F in (Float32, Float64)
        @test test_mod.f_loop_sp(F(1)) == F
        @test test_mod.f_loop_sp_vector(F[1, 2]) == (F[2, 4], F(6))
        @test test_mod.f_loop_sp_do(F(1), 2) == F[2, 3]
        @test test_mod.f_loop_sp_optarg(F(1)) == F
        @test test_mod.f_loop_sp_sig(F(1)) == (1, 2)
        @test test_mod.f_loop_sp_nested(F[1]) == (F, F, Vector{F})
    end

    # Also if the bounds don't use the loop variable, and in a struct definition
    @test JuliaLowering.include_string(test_mod, """
    let i = 0
        while (i += 1) <= 2
            global f_while_sp(x::Vararg{Any,N}) where N = ntuple(j -> (x[N-j+1], i), Val(N))
            struct LoopSp{S}
                x::S
                LoopSp{S}(x) where S = new((() -> convert(S, x))())
            end
        end
    end
    """) == nothing
    @test test_mod.f_while_sp(1, 2) == ((2, 3), (1, 3))
    @test length(methods(test_mod.f_while_sp)) == 1
    @test test_mod.LoopSp{Int}(1.0).x === 1
end

# The method goes to the local function, not to `TypeVar`
@testset "local function with the name of its static parameter" begin
    @test JuliaLowering.include_string(test_mod, """
    function f_named_as_sp()
        T(x::T) where T = (x, T)
        T(1)
    end
    f_named_as_sp()
    """) == (1, Int)
    @test !hasmethod(TypeVar(:T), Tuple{Int})

    @test JuliaLowering.include_string(test_mod, """
    let
        function T(::Type{T}) where {T<:Integer}
            T
        end
        T(::Vector{S}) where S = S
        (T(Int), T([1.0]))
    end
    """) == (Int, Float64)

    # with captures, optional arguments and keywords
    @test JuliaLowering.include_string(test_mod, """
    function f_named_as_sp_capt(a::S) where S
        T(x::T, y=x; k=y) where T = (a, x, y, k, () -> (S, T))
        T
    end
    let T = f_named_as_sp_capt(0x1)
        (T(2)[1:4], T(2, 3)[1:4], T(2; k=4)[1:4], T(2)[5]())
    end
    """) == ((0x1, 2, 2, 2), (0x1, 2, 3, 3), (0x1, 2, 2, 4), (UInt8, Int))
end

# questionable test: g_shadowed_by_sparam is not an sparam of the single-arg
# version of `f`, so capture into the single-arg method's body resolves to the
# outer typevar instead of an sparam, which scope resolution re-resolves in
# global scope (typevars are only visible in the same lambda).  However, it
# would probably make more sense to keep the sparam in both methods, and have
# the inner lambda's sig refer to the sparam instead of the global.
@test_warn r"declares type variable g_shadowed_by_sparam but does not use it" @test JuliaLowering.include_string(test_mod, """
global g_shadowed_by_sparam = Int
function f_sp_in_sig_in_lam_in_optarg(
        x, y=((z::g_shadowed_by_sparam)->z)) where g_shadowed_by_sparam
    y
end
f_sp_in_sig_in_lam_in_optarg(1.)(2)
""") == 2

@testset "sparam with the name of one that another method captures" begin
    # The closure's type has a parameter for the outer `T`, so the signatures of all
    # its methods have one as well, in addition to an own `T`.
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g(x) = T(x)
            g(x::Vector{T}, y::Vector{S}) where {T,S} = (zero(T), zero(S))
            g(a::Array{T,N}, ::Nothing) where {T,N} = N + 1
            (g(1.0), g([2.0], [0x3]), g([1.0 2.0], nothing))
        end
        f(Int)
        """) === (1, (0.0, 0x00), 3)
        # `T` is only used in the signature of the other method, which comes last
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g(x::T, y::S) where {T,S} = (T, S)
            g(x::T) = x
            (g(1), g(0x1, 2.0))
        end
        f(Int)
        """) === (1, (UInt8, Float64))
        # Own, hidden and captured ones in the same method
        @test ev(Module(), """
        function f(::Type{A}, ::Type{B}, ::Type{C}) where {A,B,C}
            g() = (A, B, C)
            g(x::B, y::D) where {B,D} = (A, B, C, D)
            g(x::C, y::A, z::B) where {C,A,B} = (A, B, C)
            (g(), g(1, 2.0), g(1, 2.0, 0x3))
        end
        f(Int8, Int16, Int32)
        """) === ((Int8, Int16, Int32), (Int8, Int, Int32, Float64), (Float64, UInt8, Int))
        # Optional and keyword arguments, nested closures, undefined static parameters
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g() = T
            g(x::T, y::S, a=(T, S); k=(S, T)) where {T,S} = (T, S, a, k)
            (g(), g(1.0, 2), g(1.0, 2, 'a'; k=:b))
        end
        f(Int8)
        """) === (Int8, (Float64, Int, (Float64, Int), (Int, Float64)), (Float64, Int, 'a', :b))
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g() = T
            function g(x::T, y::S) where {T,S}
                h() = (T, S)
                h(a::S, b::T) where {S,T} = (S, T)
                (h(), h('a', :b))
            end
            (g(), g(1.0, 2))
        end
        f(Int8)
        """) === (Int8, ((Float64, Int), (Char, Symbol)))
        @test ev(Module(), """
        function f(::Type{T}) where {T}
            g() = T
            g(x::Union{Nothing,Vector{T}}, y::S) where {T,S} = (@isdefined(T), S)
            (g(), g([1.0], 2), g(nothing, 2))
        end
        f(Int8)
        """) === (Int8, (true, Int), (false, Int))
        # The bound of `S` refers to a `T` outside of `g`, but `y` to its own one.
        # flisp uses the global `T` in the bound instead of the one of `f`.
        @test ev(Module(), """
        const T = Integer
        function f(::Type{T}) where {T}
            g(x::S, y::T, z::U) where {S<:T,T,U} = (S, T, U)
            g(1, 2.0, 0x3)
        end
        f(Int)
        """) === (Int, Float64, UInt8)
    end
end

@testset "closure that captures many sparams" begin
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        function f(::Type{Tuple{K,J,I,H,G,F,E,D,C,B,A}}) where {K,J,I,H,G,F,E,D,C,B,A}
            g() = (K, J, I, H, G, F, E, D, C, B, A)
            g()
        end
        f(Tuple{1,2,3,4,5,6,7,8,9,10,11})
        """) === (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11)
    end
end

@testset "sparam captured into static_eval" begin
    @test JuliaLowering.include_string(test_mod, """
    function f_capt_sp_in_ccall_rett(v::Vector{T}) where {T}
        g = () -> ccall(:memset, Ptr{T}, (Ptr{Cvoid}, Cint, Csize_t), v, 0, 0)
        g() isa Ptr
    end
    f_capt_sp_in_ccall_rett([1, 2])
    """) == true
    @test JuliaLowering.include_string(test_mod, """
    function f_capt_sp_in_ccall_argtype(v::Vector{T}) where {T}
        g = () -> ccall(:memset, Ptr{Cvoid}, (Ptr{T}, Cint, Csize_t), v, 0, 0)
        g() isa Ptr
    end
    f_capt_sp_in_ccall_argtype([1, 2])
    """) == true
    @test_throws LoweringError JuliaLowering.include_string(test_mod, """
    function f_local_in_ccall_in_closure(v)
        T = typeof(v)
        g = () -> ccall(:memset, Ptr{T}, (Ptr{Cvoid}, Cint, Csize_t), v, 0, 0)
        g()
    end
    """)
end

@testset "variable assigned in signature: $code" for (code, result) in [
        # At top level, a closure is created before its signatures are evaluated
        ("let; f(x::(T = Int; (() -> T)())) = (T, x); f(1); end", (Int, 1)),
        ("let; g() = (f(x::(T = Int; T)) = (T, x); f(1)); g(); end", (Int, 1)),
        # Signatures in a loop are evaluated in front of it
        ("let; for i in 1:2; f(x::(T = Int; T)) = (T, x); global r = f(1); end; r; end",
         (Int, 1)),
        # `f` is created in the loop, before the second signature is evaluated
        ("let f; for i in 1:2; f() = 0; end; f(x::(T = Int; T)) = (T, x); f(1); end", (Int, 1)),
        # The type of `x` is lowered for each assignment
        ("let x::(global f(y::(T = Int; T)) = T; Int); false && (x = 1); x = 2; f(1); end",
         Int),
    ]
    @test jl_eval(Module(), code) === result
end

# Global methods are not lifted out of control flow.  Local methods also aren't,
# except for in loops
@testset "local and global functions in control flow" begin
    @test JuliaLowering.include_string(@newmod(), """
    begin
        local cltypes = []
        local out = []
        for i in 1:2
            local function f(); 1; end
            push!(cltypes, typeof(f))
            push!(out, f())
        end
        (cltypes[1] == cltypes[2], out)
    end
    """) == (true, [1,1])
    @test JuliaLowering.include_string(@newmod(), """
    begin
        local cltypes = []
        local out = []
        for i in 1:2
            local function f(); i; end # captures `i`
            push!(cltypes, typeof(f))
            push!(out, f())
        end
        (cltypes[1] === cltypes[2], out)
    end
    """) == (true, [1,2])
    # i not defined
    @test_throws UndefVarError JuliaLowering.include_string(@newmod(), """begin
        local cltypes = []
        local out = []
        for i in 1:2
            local function f(x::T) where {T<:typeof(i)}; x; end
            push!(cltypes, typeof(f))
            push!(out, f())
        end
        (cltypes[1] === cltypes[2], out)
    end""")

    # Code that is lifted out of a loop or function can't `break` out of the
    # blocks around it
    @testset "break in lifted code: $code" for code in (
            "for i in 1:2; f(x::Vector{(true ? break : Int)}) = 1; end",
            "for i in 1:2; f(x::T) where {T<:(true ? break : Int)} = 1; end",
            "for i in 1:2; (x::(true ? break : Int)) -> 1; end",
            "for i in 1:2; for j in 1:2; f(x::(true ? break : Int)) = 1; end; end",
            "for i in 1:2; global g() = (f(x::(true ? break : Int)) = 1); end",
            "for i in 1:2; global x::(true ? break : Int); end",
            "@label b for i in 1:2; f(x::(true ? break b : Int)) = 1; end",
            "@label b begin; global g() = (f(x::(true ? break b : Int)) = 1); end",
        )
        mod = Module()
        Base.set_syntax_version(mod, JL_NEW_EDITION)
        @test_throws LoweringError JuliaLowering.include_string(mod, code)
    end
    # ... but out of its own blocks
    @test JuliaLowering.include_string(@newmod(), """
    let out = []
        for i in 1:2
            f(x::(for j in 1:3; j == 2 && break; push!(out, -j); end; Int)) = i
            push!(out, f(1))
            i == 2 && break
        end
        out
    end
    """) == [-1, 1, 2]
    # Signatures of global methods are evaluated in the loop
    @test JuliaLowering.include_string(@newmod(), """
    let out = []
        for i in 1:3
            push!(out, i)
            global f(x::(i == 2 ? break : Int)) = 1
        end
        out
    end
    """) == [1, 2]

    @test JuliaLowering.include_string(@newmod(), """
    if false
        global function f(); 1; end
    end
    (isdefined(@__MODULE__, :f))
    """) == false
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:0
        global function f(); 1; end
    end
    (isdefined(@__MODULE__, :f))
    """) == false # flisp: true but with 0 methods
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:1
        global function f(); 1; end
    end
    (isdefined(@__MODULE__, :f))
    """) == true

    # The body function of a global method with keyword arguments stays in the loop
    # with that method, because its signature has the same types (#36484)
    @test JuliaLowering.include_string(@newmod(), """
    struct S end
    for T in (Int, String)
        (::S)(x::T, y::T=x; k::Vector{T}=[x], kws...) = (T, y, k, (; kws...))
        global f(x::T; k=1) = (T, k)                # `f` is new, too
        global g(x::Vector{U}; k=1) where {U<:T} = (T, U, k)
    end
    (S()(1), S()("a", "b"; k=["c"], z=2), f(1), f("a", k=2), g([1]), g(["a"], k=2))
    """) == ((Int, 1, [1], (;)), (String, "b", ["c"], (; z=2)),
             (Int, 1), (String, 2), (Int, Int, 1), (String, String, 2))
    # types that are defined or assigned in the loop
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:2
        struct A end
        local T = (Int, String)[i]      # captured and assigned twice, so it's boxed
        T = Vector{T}
        global U = (Int, String)[i]
        global f(::A, x::T; k=i) = (T, k)
        global f(::A, x::U; k=i) = k
    end
    (f(A(), [1]), f(A(), ["a"]), f(A(), 1), f(A(), "a"))
    """) == ((Vector{Int}, 1), (Vector{String}, 2), 1, 2)
    # The closures in the body are still lifted, but the typevars aren't
    @test JuliaLowering.include_string(@newmod(), """
    for F in (Float32, Float64)
        global f(x::Vector{S}; k=2) where {S<:F} = [S(k)*y for y in x]
        global g(x::V; k=1) where {S<:F, V<:AbstractVector{S}} =
            (h(y::U; j=k) where {U<:S} = (() -> (F, S, U, V, j))(); h(x[1]))
        global f(x::Vector{S}) where {S<:Complex{F}} = [S(2)*y for y in x]
    end
    (f(Float32[1]), f([1.0], k=3), f([1.0im]), g(Float32[1]), g([1.0], k=2))
    """) == (Float32[2], [3.0], [2.0im],
             (Float32, Float32, Float32, Vector{Float32}, 1),
             (Float64, Float64, Float64, Vector{Float64}, 2))
    @test length(methods(JuliaLowering.include_string(@newmod(), """
    for i in 1:0
        global f(; k=1) = k
    end
    for i in 1:2
        global g(x::T; k=i) where {T} = (() -> (T, k))()
    end
    @assert !isdefined(@__MODULE__, :f)
    @assert g(1) == (Int, 2)
    g
    """))) == 1

    # short-form (broken in flisp)
    @test JuliaLowering.include_string(@newmod(), """
    if false
        global function f end
    end
    (isdefined(@__MODULE__, :f))
    """) == false
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:0
        global function f end
    end
    (isdefined(@__MODULE__, :f))
    """) == false
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:1
        global function f end
    end
    (isdefined(@__MODULE__, :f))
    """) == true

    # The type of `y` is evaluated in front of the loop, and needs `g`.
    @test JuliaLowering.include_string(@newmod(), """
    let i = 0
        while (global g() = i; (i += 1) < 3)
            global f(; k) = k
            global y::typeof(g) = g
        end
    end
    f(k=y())
    """) == 3
    # must not declare the type `A` as a function
    @test JuliaLowering.include_string(@newmod(), """
    for i in 1:1
        struct A; x; end
        A(; x) = A(x)
    end
    A(x=1).x
    """) == 1
end

# A function definition is treated as an assignment to a name
@testset "inner functions sharing names" begin
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_midfunc_redefines_inner(exec_mid)
            function inner(); 1; end
            function mid()
                function inner(); 2; end
            end
            exec_mid && mid()
            inner
        end
    (f_midfunc_redefines_inner(false)(), f_midfunc_redefines_inner(true)())
    end
    """) == (1,2)

    # Inner methods in control flow are known to be buggy/discouraged
    @test_warn r"Method definition \(::.*#inner#.*\)\(\).*overwritten" @test JuliaLowering.include_string(test_mod, """
    begin
        function f_if_redefines_inner(cond)
            function inner(); 1; end
            if cond
                function inner(); 2; end
            end
            inner
        end
    (f_if_redefines_inner(false)(), f_if_redefines_inner(true)())
    end
    """) == (2,2)

    @test_warn r"Method definition \(::.*#inner#.*\)\(\).*overwritten" @test JuliaLowering.include_string(test_mod, """
    begin
        function f_let_redefines_inner()
            local a,b
            a = function inner(); 1; end
            let
                b = function inner(); 2; end
            end
            a(), b(), inner()
        end
    f_let_redefines_inner()
    end
    """) == (2,2,2)

    # like normal locals, reassign doesn't happen if you add a local decl
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_midfunc_redefines_inner(exec_mid)
            function inner(); 1; end
            function mid()
                local inner
                function inner(); 2; end
            end
            exec_mid && mid()
            inner
        end
    (f_midfunc_redefines_inner(false)(), f_midfunc_redefines_inner(true)())
    end
    """) == (1,1)
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_let_local_shadows_inner()
            local a,b
            a = function inner(); 1; end
            let
                local inner
                b = function inner(); 2; end
            end
            a(), b(), inner()
        end
    f_let_local_shadows_inner()
    end
    """) == (1,2,1)

    @test JuliaLowering.include_string(test_mod, """
    begin
        function multimethod_inner(arg)
            function inner(x::Int); x; end
            function inner(x::Float64); x; end
            (length(methods(inner)), inner(arg))
        end
        multimethod_inner(1), multimethod_inner(1.0)
    end
    """) == ((2, 1), (2, 1.0))
    @test JuliaLowering.include_string(test_mod, """
    begin
        function multimethod_let_inner(arg)
            function inner(x::Int); x; end
            let
                function inner(x::Float64); x; end
            end
            (length(methods(inner)), inner(arg))
        end
        multimethod_let_inner(1), multimethod_let_inner(1.0)
    end
    """) == ((2, 1), (2, 1.0))
    # reassign does not add method
    @test JuliaLowering.include_string(test_mod, """
    begin
        function f_mid_does_not_add_method(exec_mid)
            function inner(x::Int); x; end
            function mid()
                function inner(x::Float64); x; end
            end
            exec_mid && mid()
            (length(methods(inner)), inner(exec_mid ? 123.0 : 123))
        end
    (f_mid_does_not_add_method(false), f_mid_does_not_add_method(true))
    end
    """) == ((1, 123), (1, 123.0))

    # Closure info is keyed on pair (binding_id, lambda_id)
    @testset "(AI) inner functions with differing captures across lambdas" begin
        @test JuliaLowering.include_string(test_mod, """
        begin
            function f_diffcap(a, b)
                inner() = a
                v1 = inner
                function mid()
                    inner() = a + b
                end
                mid()
                v2 = inner
                (v1(), v2())
            end
            f_diffcap(1, 10)
        end
        """) == (1, 11)

        @test JuliaLowering.include_string(test_mod, """
        begin
            function f_diffcap_types(a, b)
                inner() = a
                t1 = typeof(inner)
                function mid()
                    inner() = a + b
                end
                mid()
                t1 === typeof(inner)
            end
            f_diffcap_types(1, 10)
        end
        """) == false

        @test JuliaLowering.include_string(test_mod, """
        begin
            function f_sp_redef(::Type{T}) where {T}
                g() = T
                v1 = g
                function mid(::Type{S}) where {S}
                    g() = (T, S)
                end
                mid(Float64)
                (v1(), g())
            end
            f_sp_redef(Int)
        end
        """) == (Int, (Int, Float64))

        @test JuliaLowering.include_string(test_mod, """
        let
            function closure2(::Type{T}) where {T}
                function f()
                    T
                end
                f
            end
            closure2(Int)()

            x2 = 2
            function closure3(a)
                b = "whatever"
                f(c) = (a, b, c)
                b = x2
                return f
            end
            f = closure3(1)
            f(3)
        end
        """) == (1,2,3)
    end

    # A method of a global function doesn't belong to the local one
    @test fl_eval(@newmod(), "let; f() = 0; let x = 1; global f(y) = x; end; f(); end") === 0
end

@testset "local method in the signature of another local method" begin
    for sig in [
            "f(x::(let T = Int; h(y::T) = y; typeof(h(1)) end)) = x"
            "f(x::(let T = Int; h = (y::T) -> y; typeof(h(1)) end)) = x"
            "f(x::(let T = Int; h(y::S) where {S<:T} = S; h(1) end)) = x"
            "f(x::(let T = Int; h() = (q(y::T) = y; q(1)); typeof(h()) end)) = x"
            "f(x::(let T = Int; h(y::(let U = T; q(z::U) = z; typeof(q(1)) end)) = y; typeof(h(1)) end)) = x"
            "f(x::S) where {S<:(let T = Int; h(y::T) = y; typeof(h(1)) end)} = x"
        ], code in [
            "let; $sig; (f(1), applicable(f, \"\")); end"
            "function g(); $sig; (f(1), applicable(f, \"\")); end; g()"
            "let; function g(); $sig; (f(1), applicable(f, \"\")); end; g(); end"
            "function g(); local r; for i in 1:2; $sig; r = (f(1), applicable(f, \"\")); end; r; end; g()"
        ]
        @test JuliaLowering.include_string(Module(), code) === (1, false)
    end
end

@testset "name clashes between closures and declared types" begin
    # The declared type of a variable is copied into the closures that assign or read
    # the variable. The names in it still refer to the variables of the outer function.
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        function largest()
            T = Int
            n::T = 0
            update(T) = (n = max(n, sizeof(T)))
            update(Int8); update(Int16)
            n
        end
        largest()
        """) === 2
        @test ev(Module(), """
        function f(::Type{T}, S) where T
            n::T = 0
            m::S = 0
            foreach(T -> (n += sizeof(T)), (Int8, Int16))
            foreach(S -> (m += S), (1.0, 2.0))
            (n, m, (T -> (n, T))(5.0))
        end
        f(Int, Int)
        """) === (3, 3, (3, 5.0))
        @test ev(Module(), """
        function f()
            T = Int
            x::T = 1
            g(a::T, S) where {T} = (h(T) = (S = x = T; T); (h(2.0), T, S, x))
            k(; T = 3.0, y = T) = (x = T; (T, y, x))
            o = Base.Experimental.@opaque T -> (x = T; (T, x))
            (g(1.0, 1), k(), o(4.0),
             Base.method_argnames(only(methods(g)))[2:end], Base.kwarg_decl(only(methods(k))))
        end
        f()
        """) == ((2.0, Float64, 2.0, 2), (3.0, 3.0, 3), (4.0, 4), [:a, :S], [:T, :y])
        # The type refers to a variable whose own type has the clash
        @test ev(Module(), """
        function f()
            T = Int
            y::T = 0
            (() -> y = 1)()
            x::typeof(y) = 1
            g(T) = (x = T; x)
            g(2.0)
        end
        f()
        """) === 2
        @test ev(Module(), """
        let T = Int, x::T = 1
            global g(T) = (x = T; (T, x))
        end
        g(2.0)
        """) === (2.0, 2)
        # The static parameter `x` has nothing to do with the variable `x`
        @test ev(Module(), """
        function f()
            T = Int
            x::T = 1
            g(::x) where {x} = (h(T) = (x, T); h(2))
            g(3.0)
        end
        f()
        """) === (Float64, 2)
    end

    # TODO: JuliaLowering doesn't support local variables in the declared type of a
    # captured variable yet
    @test fl_eval(Module(), """
    function f(data)
        acc::(Vector{T} where T<:Real) = Int[]
        add(x::T) where {T} = (acc = push!(copy(acc), x); T)
        return [add(d) for d in data], acc
    end
    f([1, 2])
    """) == ([Int, Int], [1, 2])
    @test fl_eval(Module(), """
    function f()
        x::(Vector{T} where T<:Real) = [1]
        y::(let n = Int; Vector{n}; end) = [1]
        g() = (T = 5; n = 6; x = [2.0]; y = [3.0]; (T, n))
        h(T, n) = (x, y, T, n)
        k() = (T(n) = 2n; x = [T(4)]; T(5))
        (g(), h(7, 8), k(), x)
    end
    f()
    """) == ((5, 6), ([2.0], [3], 7, 8), 10, [8])
end

@testset "static parameters and variables of the same name" begin
    for ev in (fl_eval, jl_eval)
        # One method captures `T`, another one has a static parameter `T`
        @test ev(Module(), """
        function f()
            T = 1
            g(x) = (T, x)
            g(x::T, y) where {T} = T
            (g(2), g(2.0, 3))
        end
        f()
        """) === ((1, 2), Float64)
        # An argument hides a static parameter
        @test ev(Module(), """
        function f(::Type{T}) where T
            g(T) = (() -> T)()
            g("a")
        end
        f(Int)
        """) == "a"
        # `g` doesn't capture the last `T`, which isn't defined yet
        @test ev(Module(), """
        function f()
            g() = (h(::T) where {T} = T; h(1))
            r = g()
            let T = 2
                (r, T)
            end
        end
        f()
        """) === (Int, 2)
    end
end

@testset "captured variable with locals in its declared type" begin
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        function f()
            x::(Vector{T} where T<:Real) = [1]
            g() = (x = [2.0])
            g()
            x
        end
        f()
        """)::Vector{Float64} == [2.0]
        @test ev(Module(), """
        let
            x::(let S = Int; Vector{S}; end) = [1]
            g() = (h() = (x = [2.0]); h(); x)
            g()
        end
        """)::Vector{Int} == [2]
    end

    # Each function has its own copy of the local
    @test jl_eval(Module(), """
    function f()
        local x::(Vector{T} where T<:Real)
        g() = (x = [1]; nothing)
        (fieldnames(typeof(g)), g(), x)
    end
    f()
    """) == ((:x,), nothing, [1])
end

@testset "captured type declarations" begin
   JuliaLowering.include_string(test_mod, """
   function f_boxed_typed_capture(v, k)
       if k == -1
           k::Int = maximum(v)
       end
       findall(x -> x >= k, v)
   end
   """)
   @test test_mod.f_boxed_typed_capture([3, 1, 2], -1) == [1]
   @test only(Base.return_types(test_mod.f_boxed_typed_capture, (Vector{Int}, Int))) ===
       Vector{Int}

   # declared types may reference locals in the outer function
   JuliaLowering.include_string(test_mod, """
   function f_boxed_sparam_typed(v::Vector{T}, k) where T
       if k == -1
           k::T = maximum(v)
       end
       findall(x -> x >= k, v)
   end
   function f_boxed_localvar_typed(v, k)
       T = Int
       if k == -1
           k::T = maximum(v)
       end
       findall(x -> x >= k, v)
   end
   """)
   @test test_mod.f_boxed_sparam_typed([3, 1, 2], -1) == [1]
   @test only(Base.return_types(test_mod.f_boxed_sparam_typed, (Vector{Int}, Int))) ===
       Vector{Int}
   @test test_mod.f_boxed_localvar_typed([3, 1, 2], -1) == [1]
   @test only(Base.return_types(test_mod.f_boxed_localvar_typed, (Vector{Int}, Int))) ===
       Vector{Int}

   # declared types may mention the variable itself (issue #37868)
   for ev in (fl_eval, jl_eval)
       @test ev(Module(), """
       function f(a)
           a::typeof(a) = a
           g(b) = (a = b + a)
           g(3.0)
           a
       end
       f(1)
       """) === 4
       @test ev(Module(), """
       function f(a, b)
           a::typeof(b) = a
           b::typeof(a) = b
           g() = (a = 3.0; b = 4.0)
           g()
           (a, b)
       end
       f(1, 2)
       """) === (3, 4)
       @test_throws UndefVarError(:a, :local) ev(Module(), """
       let
           local a::typeof(a) = 1
           g() = (a = 2)
           g()
       end
       """)
       @test ev(Module(), """
       let
           a::(a = Int) = 1.0
           a
       end
       """) === 1
   end

   # an argument with a declared type keeps the passed value until it's assigned
   for ev in (fl_eval, jl_eval)
       @test ev(Module(), """
       function f(s, xs; n=0)
           s::Float64 = s
           n::String = string(n)
           foreach(x -> (s += x; n *= "x"), xs)
           (s, n)
       end
       (f(0, [1, 2]), f(0.5, [1]; n="a"))
       """) === ((3.0, "0xx"), (1.5, "ax"))
       @test ev(Module(), """
       function f(k)
           if k == -1
               k::Int = 4
           end
           g() = (() -> (a = k; k = 5; a))()
           (k, g(), k)
       end
       (f(-1), f(1.5), only(Base.return_types(f, (Int,))))
       """) === ((4, 4, 5), (1.5, 1.5, 5), Tuple{Int, Int, Int})
       @test ev(Module(), """
       function f(s)
           get() = s
           inc = Base.Experimental.@opaque () -> (s += 1)
           a = (get(), inc())
           s::Float64 = s
           (a..., get(), inc(), s)
       end
       f(1)
       """) === (1, 2, 2.0, 3.0, 3.0)
       # the declared type may not be known when reading the passed value
       @test ev(Module(), """
       function f(s)
           T = float(typeof(s))
           s::T = s
           g() = (s += 1)
           (g(), s)
       end
       f(1)
       """) === (2.0, 2.0)
       # the closure type doesn't depend on the type of a `@nospecialize`d argument
       @test ev(Module(), """
       function f(@nospecialize(s))
           s::Float64 = s
           () -> (s += 1)
       end
       (f(1)(), typeof(f(1)) === typeof(f(2.0)))
       """) === (2.0, true)
   end
end

@testset "closures in declared types" begin
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), """
        function f(a)
            x::typeof(map(y -> y + 1.0, a)) = a
            x
        end
        f([1])
        """)::Vector{Float64} == [1.0]
        @test ev(Module(), "x::first(Float64 for _ in 1:1) = 1; x") === 1.0
        # The closure `g` is defined before the declaration of `x`
        @test ev(Module(), """
        function f()
            g() = (x = 2)
            T = Float64
            x::T = 1
            g()
            x
        end
        f()
        """) === 2.0
    end

    # TODO: JuliaLowering doesn't support closures in a type that is evaluated in
    # more than one place yet
    @test fl_eval(Module(), """
    function f(a, c)
        local x::typeof(map(y -> y + c, a))
        g() = (h() = (x = a); h(); x)
        r = g()
        if c == 1
            x = [2]
        else
            x = [3]
        end
        (r, x)
    end
    (f([1], 1), f([1], 1.0), f([1], 2.0))
    """) == (([1], [2]), ([1.0], [2.0]), ([1.0], [3.0]))
    @test fl_eval(Module(), """
    function f(b)
        local x::((T, y = b; k = 1) -> k == y ? T : Any)(Int; k = 2)
        g() = (x = 1.0)
        r = g()
        x = 2.0
        (r, x)
    end
    (f(2), f(3))
    """) === ((1.0, 2), (1.0, 2.0))
    @test fl_eval(Module(), """
    function f(@nospecialize(v))
        v::typeof(map((y::(Union{T, Missing} where T)) -> y + 1.0, [1])) = v
        g() = v
        x::typeof(map((y::(Union{T, Missing} where T)) -> y, v)) = g()
        g2() = (x = [2]; nothing)
        (fieldtypes(typeof(g)), x, g2(), x)
    end
    f([1])
    """) == ((Any,), [1.0], nothing, [2.0])

    # Local variables in the type belong to each function that evaluates it
    @test fl_eval(Module(), """
    function f()
        local x::(let S = Float64; (() -> S)(); end)
        local y::(Vector{T} where T<:Real)
        local z::typeof(y)
        g() = (x = 1; y = [2.0]; (() -> (z = [3]))(); nothing)
        (sort!([fieldnames(typeof(g))...]), g(), x, y, z)
    end
    f()
    """) == ([:x, :y, :z], nothing, 1.0, [2.0], [3.0])

    # Assignments in the type happen each time it's evaluated
    @test fl_eval(Module(), """
    function f()
        n = 0
        x::(n += 1; m = n; Float64) = 1
        g() = (x = 2)
        (m, g(), m, n, x)
    end
    f()
    """) === (1, 2, 2, 2, 2.0)

    # Variables in the type can be undefined or assigned later
    for ev in (fl_eval, jl_eval)
        for c in ("c", "(() -> c)()")
            @test_throws UndefVarError ev(Module(), """
            function f(b, v)
                local c
                if b
                    c = v
                end
                x::typeof($c) = 1
                x
            end
            f(false, "")
            """)
        end
        @test ev(Module(), """
        function f()
            local c, g
            x::(g = () -> c; Any) = 1
            c = 5
            g()
        end
        f()
        """) === 5
    end

    # A type that is never evaluated
    for ev in (fl_eval, jl_eval)
        @test ev(Module(), "let; local x::typeof(() -> 1); 2; end") === 2
    end
end

@testset "variable assigned in `where` bound" begin
    bound = "(T = Any; (() -> T = Int)(); T)"
    for (def, result) in [
            "f(x::S) where {S<:$bound} = S" => Int
            "f(x::S, y=2) where {S<:$bound} = (S, y)" => (Int, 2)
            "f(x::S; k::S=2) where {S<:$bound} = (S, k)" => (Int, 2)
            "f(x::S) where {S<:(T = Any; T = Int; (() -> T)())} = S" => Int
            "f(x::S, y::R=2) where {S<:Integer, R<:$bound} = S" => Int
            "f(x::S, y::T=2) where {S<:(T = Int; T)} = (S, y)" => (Int, 2)
            "f(x::S, y::(() -> T)()=2) where {S<:$bound} = (S, y)" => (Int, 2)
        ], code in [
            "$def; (f(1), applicable(f, \"\"))"
            "let; $def; (f(1), applicable(f, \"\")); end"
            "function g(); $def; (f(1), applicable(f, \"\")); end; g()"
        ]
        @test JuliaLowering.include_string(Module(), code) == (result, false)
    end
end

@testset "(AI) regression tests: inner function gets its value after method def" begin
    ex_local_alias = :(let
        A{T} = Vector{T}
        A(x::A) = 1
        A([2])
    end)
    @test fl_eval(Module(), ex_local_alias) == 1
    @test jl_eval(Module(), ex_local_alias; edition=JL_NEW_EDITION) == 1

    ex_alias_semantics = :(let
        A{T} = Vector{T}
        A(x::A) = 1
        r2 = try; A(2); catch e; nameof(typeof(e)); end
        (A([2]), r2, A isa Function)
    end)
    @test fl_eval(Module(), ex_alias_semantics) == (1, :MethodError, true)
    @test jl_eval(Module(), ex_alias_semantics; edition=JL_NEW_EDITION) == (1, :MethodError, true)

    ex_typeof_value_sig = :(let
        f = 2
        f(x::typeof(f)) = 1
        f(2)
    end)
    @test fl_eval(Module(), ex_typeof_value_sig) == 1
    @test jl_eval(Module(), ex_typeof_value_sig; edition=JL_NEW_EDITION) == 1

    ex_isdefined_sig = :(let
        r = try
            f(x::((@isdefined f) ? Int : String)) = x
            f(1)
        catch e
            nameof(typeof(e))
        end
        r
    end)
    @test fl_eval(Module(), ex_isdefined_sig) == :MethodError
    @test jl_eval(Module(), ex_isdefined_sig; edition=JL_NEW_EDITION) == :MethodError

    ex_where_self = :(let
        r = try
            f(x::T) where {T <: typeof(f)} = 1
            f(f)
        catch e
            nameof(typeof(e))
        end
        r
    end)
    @test fl_eval(Module(), ex_where_self) == :UndefVarError
    @test jl_eval(Module(), ex_where_self; edition=JL_NEW_EDITION) == :UndefVarError

    ex_kwarg_self = :(let
        r = try
            A = Vector
            A(; x::A = [7]) = x
            A(x = [2])
        catch e
            nameof(typeof(e))
        end
        r
    end)
    @test fl_eval(Module(), ex_kwarg_self) == :TypeError
    @test jl_eval(Module(), ex_kwarg_self; edition=JL_NEW_EDITION) == :TypeError

    ex_error_leaves_name = :(let
        A = Vector
        ok = try
            A(x::3) = x
            :defined
        catch e
            nameof(typeof(e))
        end
        (ok, A === Vector, A isa Function)
    end)
    @test fl_eval(Module(), ex_error_leaves_name) == (:ArgumentError, true, false)
    @test jl_eval(Module(), ex_error_leaves_name; edition=JL_NEW_EDITION) == (:ArgumentError, true, false)

    ex_sig_assigns_capture = :(let
        local y
        f(x::(begin; y = 2; Int; end)) = x + y
        f(1)
    end)
    @test fl_eval(Module(), ex_sig_assigns_capture) == 3
    @test jl_eval(Module(), ex_sig_assigns_capture; edition=JL_NEW_EDITION) == 3

    # broken in the same way for both, but shouldn't crash
    ex_undef_inner = :(function f()
        for i in 1:0
            g() = 1
        end
        g() = 2
        g()
    end; f())
    @test_warn r"Method definition \(::.*#g#f.*\)\(\) in module anonymous at" @test_throws UndefVarError fl_eval(Module(), ex_undef_inner)
    @test_warn r"Method definition \(::.*#g#f.*\)\(\) in module anonymous at" @test_throws UndefVarError jl_eval(Module(), ex_undef_inner)

    # `g` is created with its first method, when `y` doesn't exist yet.  There is no useful
    # meaning for that (issue #15602), but it shouldn't crash
    ex_capture_from_inner_scope = :(function f()
        for i in [1]
            i == 1 && (g() = 1)
            let y = i
                g(x) = y += x
            end
        end
    end; f())
    @test_throws UndefVarError(:y, :local) jl_eval(Module(), ex_capture_from_inner_scope)
    @test_throws UndefVarError(:y, :local) fl_eval(Module(), ex_capture_from_inner_scope)

    # `function g end` doesn't create the closure if there are methods
    ex_undef_inner_short = :(function f()
        for i in 1:0
            function g end
        end
        g() = 2
        g()
    end; f())
    @test fl_eval(Module(), ex_undef_inner_short) == 2
    @test jl_eval(Module(), ex_undef_inner_short; edition=JL_NEW_EDITION) == 2
    # so they can be in an inner scope (`@doc` uses the value of the declaration)
    @test jl_eval(Module(), """
    let fs = Any[]
        @doc "g" function g end
        for i in 1:2
            g() = 0
            g(x; k=1) = i
            push!(fs, g)
        end
        (fs[1](0), fs[2](0))
    end
    """) === (1, 2)
    # and a variable that is assigned after it doesn't need a Box
    @test jl_eval(Module(), "let; function g end; y = 1; g() = y; g.y; end") === 1
end

@testset "label with the name of a variable" for run in (jl_eval, fl_eval)
    # captured and boxed
    @test run(@newmod(), """
    function f(x)
        g = () -> x += 1
        @label x
        g() < 6 && @goto x
        return x
    end
    f(3)
    """) == 6
    # `T` is only used in the signature, and `n` only outside of it
    @test run(@newmod(), """
    function f()
        n = 1
        @label T
        g(::(T = Int; T), ::(@label n; Int)) = n
        return g(2, 3)
    end
    f()
    """) == 1
    # The type of `g` doesn't depend on `T`
    @test run(@newmod(), """
    function f(::T) where {T}
        g(::(@label T; Int)) = 1
        return length(typeof(g).parameters)
    end
    f(3)
    """) == 0
end

@testset "keyword methods in an inner scope of a local function" begin
    # `f` is a new closure in each iteration, and has to capture its own internal function
    ex = """
    let fs = Any[], f
        let; global f() = 0; end; let; local f() = 0; end  # other functions
        for i in 1:2
            let; f() = 0; end
            let; f(x; k=1) = i; end
            push!(fs, f)
        end
        (fs[1](0), fs[2](0))
    end
    """
    @test jl_eval(Module(), ex) === (1, 2)
    @test fl_eval(Module(), ex) === (1, 2)
    # In a method signature, where flisp rejects keyword methods of local functions
    @test jl_eval(Module(), "let; g(::(f() = 0; let; f(x; k=1) = x; end; f(Int))) = 1; g(0); end") === 1
end

# The field is `Any` for an argument that the method does not specialize on
@testset "capturing @nospecialize arguments" for eval_ in (fl_eval, jl_eval)
    # The type of the field in the closure that `f(1)` returns, where `f` is
    # defined in a module without and with a `@nospecialize` at top level
    @testset for (def, T, T_nospecialize) in [
        (:(f(x) = () -> x), Int, Any)
        (:(f(@nospecialize(x)) = () -> x), Any, Any)
        (:(f(@specialize(x)) = () -> x), Int, Int)
        (:(f(x) = (@nospecialize; () -> x)), Any, Any)
        (:(f(x) = (@specialize; () -> x)), Int, Int)
        (:(f(x) = (@nospecialize x; () -> x)), Any, Any)
        (:(f(x, y=1) = (@nospecialize x y; () -> y)), Any, Any)
        # annotations apply in order
        (:(f(x) = (@nospecialize; @specialize x; () -> x)), Int, Int)
        (:(f(x) = (@specialize x; @nospecialize; () -> x)), Any, Any)
        (:(f(x) = (@specialize; @nospecialize x; () -> x)), Any, Any)
        # at any depth in the body
        (:(f(x) = (if true; @nospecialize; end; () -> x)), Any, Any)
        (:(f(x) = (let; @specialize; end; () -> x)), Int, Int)
        # default values and keywords
        (:(f(x, y=1) = (@nospecialize; () -> x)), Any, Any)
        (:(f(x, y=() -> x) = (@nospecialize; y)), Any, Any)
        (:(f(x; y=x) = (@nospecialize; () -> y)), Any, Any)
        (:(f(x; y=() -> x) = (@nospecialize; y)), Any, Any)
        # only the arguments of the method itself
        (:(f(x) = (@nospecialize; y = x; () -> y)), Int, Int)
        (:(f(x) = (@nospecialize; (y -> () -> y)(x))), Int, Any)
    ]
        for (nospecialize, FT) in (false => T, true => T_nospecialize)
            mod = Module()
            nospecialize && eval_(mod, :(@nospecialize))
            eval_(mod, def)
            c = @invokelatest mod.f(1)
            @test fieldtypes(typeof(c)) === (FT,)
            @test @invokelatest(c()) === 1
        end
    end

    # methods are always specialized on the function itself
    mod = Module()
    eval_(mod, :(struct S end))
    eval_(mod, :((s::S)(x) = (@nospecialize; () -> (s, x))))
    c = @invokelatest mod.S()(1)
    @test fieldtypes(typeof(c)) === (mod.S, Any)
end

@testset "capturing arguments after a top-level @nospecialize in the same block" begin
    mod = Module()
    jl_eval(mod, :(begin
        @nospecialize
        f(x) = () -> x
        @specialize
        g(x) = () -> x
    end))
    @test fieldtypes(typeof(@invokelatest mod.f(1))) === (Any,)
    @test fieldtypes(typeof(@invokelatest mod.g(1))) === (Int,)
end
