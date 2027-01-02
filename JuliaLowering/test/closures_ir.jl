########################################
# Simple closure - single-assigned capture before control flow doesn't need Box
let
    x = 1
    function f(y)
        x + y
    end
end
#---------------------
1   (= slot₂/x 1)
2   (call core.svec)
3   (call core.svec :x)
4   (call core.svec false)
5   (call core.eval_closure_type TestMod :#f#f##0 %₂ %₃ %₄)
6   latestworld
7   TestMod.#f#f##0
8   (call core._typeof_captured_variable slot₂/x)
9   (call core.apply_type %₇ %₈)
10  (new %₉ slot₂/x)
11  TestMod.#f#f##0
12  (call core.svec %₁₁ core.Any)
13  (call core.svec)
14  SourceLocation:3
15  (call core.svec %₁₂ %₁₃ %₁₄)
16  (call core.define_method TestMod core.nothing %₁₅
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y]
    1   TestMod.+
    2   (call core.getfield slot₁/#self# :x)
    3   (call %₁ %₂ slot₂/y)
    4   (return %₃)
17  latestworld
18  (= slot₁/f %₁₀)
19  slot₁/f
20  (return %₁₉)

########################################
# Closure declaration with no methods
begin
    local no_method_f
    function no_method_f
    end
end
#---------------------
1   (call core.svec)
2   (call core.svec)
3   (call core.svec)
4   (call core.eval_closure_type TestMod :#no_method_f#no_method_f##0 %₁ %₂ %₃)
5   latestworld
6   TestMod.#no_method_f#no_method_f##0
7   (new %₆)
8   (= slot₁/no_method_f %₇)
9   slot₁/no_method_f
10  (return %₉)

########################################
# Closure which sets the value of a captured variable
let
    x = 1
    function f(y)
        x = 2
    end
end
#---------------------
1   (= slot₂/x (call core.Box))
2   1
3   slot₂/x
4   (call core.setfield! %₃ :contents %₂)
5   (call core.svec)
6   (call core.svec :x)
7   (call core.svec true)
8   (call core.eval_closure_type TestMod :#f#f##1 %₅ %₆ %₇)
9   latestworld
10  TestMod.#f#f##1
11  slot₂/x
12  (new %₁₀ %₁₁)
13  TestMod.#f#f##1
14  (call core.svec %₁₃ core.Any)
15  (call core.svec)
16  SourceLocation:3
17  (call core.svec %₁₄ %₁₅ %₁₆)
18  (call core.define_method TestMod core.nothing %₁₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y(!read)]
    1   2
    2   (call core.getfield slot₁/#self# :x)
    3   (call core.setfield! %₂ :contents %₁)
    4   (return %₁)
19  latestworld
20  (= slot₁/f %₁₂)
21  slot₁/f
22  (return %₂₁)

########################################
# Function where arguments are captured into a closure and assigned
function f(x)
    function g()
        x = 10
    end
    g()
    x
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec true)
6   (call core.eval_closure_type TestMod :#g#f##2 %₃ %₄ %₅)
7   latestworld
8   TestMod.#g#f##2
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:2
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   10
    2   (call core.getfield slot₁/#self# :x)
    3   (call core.setfield! %₂ :contents %₁)
    4   (return %₁)
14  latestworld
15  TestMod.f
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(single_assign) slot₃/g(single_assign,called) slot₄/x(!read) slot₅/x(!read)]
    1   (= slot₅/x slot₂/x)
    2   slot₅/x
    3   (= slot₅/x (call core.Box %₂))
    4   TestMod.#g#f##2
    5   slot₅/x
    6   (new %₄ %₅)
    7   (= slot₃/g %₆)
    8   (call slot₃/g)
    9   slot₅/x
    10  (call core.isdefined %₉ :contents)
    11  (gotoifnot %₁₀ label₁₃)
    12  (goto label₁₅)
    13  (newvar slot₄/x)
    14  slot₄/x
    15  (call core.getfield %₉ :contents)
    16  (return %₁₅)
22  latestworld
23  TestMod.f
24  (return %₂₃)

########################################
# Argument reassigned in outer scope then captured - no Box needed
# (from PR #60567 review)
function foo(x)
    if rand(Bool)
        x = 5
        return ()->x
    end
    return x
end
#---------------------
1   (call core.define_method TestMod :foo)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#foo##0#foo##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#foo##0#foo##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:4
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :x)
    2   (return %₁)
14  latestworld
15  TestMod.foo
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.foo %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(single_assign) slot₃/#->#(single_assign) slot₄/x(!read)]
    1   (= slot₄/x slot₂/x)
    2   TestMod.rand
    3   TestMod.Bool
    4   (call %₂ %₃)
    5   (gotoifnot %₄ label₁₆)
    6   (= slot₄/x 5)
    7   TestMod.#foo##0#foo##1
    8   slot₄/x
    9   (call core._typeof_captured_variable %₈)
    10  (call core.apply_type %₇ %₉)
    11  slot₄/x
    12  (new %₁₀ %₁₁)
    13  (= slot₃/#-># %₁₂)
    14  slot₃/#->#
    15  (return %₁₄)
    16  slot₄/x
    17  (return %₁₆)
22  latestworld
23  TestMod.foo
24  (return %₂₃)

########################################
# Closure where a local `x` is captured but not boxed
function f(x)
    function g()
        y = x
    end
    z = x
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#g#f##3 %₃ %₄ %₅)
7   latestworld
8   TestMod.#g#f##3
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:2
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y(!read,single_assign)]
    1   (call core.getfield slot₁/#self# :x)
    2   (= slot₂/y %₁)
    3   (return %₁)
14  latestworld
15  TestMod.f
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/g(single_assign) slot₄/z(!read,single_assign)]
    1   TestMod.#g#f##3
    2   (call core._typeof_captured_variable slot₂/x)
    3   (call core.apply_type %₁ %₂)
    4   (new %₃ slot₂/x)
    5   (= slot₃/g %₄)
    6   slot₂/x
    7   (= slot₄/z %₆)
    8   (return %₆)
22  latestworld
23  TestMod.f
24  (return %₂₃)

########################################
# Closure where a static parameter of an outer function is captured
function f(::T) where T
    function g()
        use(T)
    end
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.TypeVar :T)
4   (call core.svec :T)
5   (call core.svec)
6   (call core.svec)
7   (call core.eval_closure_type TestMod :#g#f##4 %₄ %₅ %₆)
8   latestworld
9   TestMod.#g#f##4
10  (call core.apply_type %₉ %₃)
11  (call core.svec %₁₀)
12  (call core.svec %₃)
13  SourceLocation:2
14  (call core.svec %₁₁ %₁₂ %₁₃)
15  (call core.define_method TestMod core.nothing %₁₄
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   TestMod.use
    2   static_parameter₁
    3   (call %₁ %₂)
    4   (return %₃)
16  latestworld
17  TestMod.f
18  (call core.TypeEqOf %₁₇)
19  (call core.svec %₁₈ %₃)
20  (call core.svec %₃)
21  SourceLocation:1
22  (call core.svec %₁₉ %₂₀ %₂₁)
23  (call core.define_method TestMod TestMod.f %₂₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read) slot₃/g(single_assign)]
    1   TestMod.#g#f##4
    2   static_parameter₁
    3   (call core.apply_type %₁ %₂)
    4   (new %₃)
    5   (= slot₃/g %₄)
    6   slot₃/g
    7   (return %₆)
24  latestworld
25  TestMod.f
26  (return %₂₅)

########################################
# Local function with the name of its static parameter
let
    T(x::T) where T = x
end
#---------------------
1   (call core.svec)
2   (call core.svec)
3   (call core.svec)
4   (call core.eval_closure_type TestMod :#T#T##0 %₁ %₂ %₃)
5   latestworld
6   TestMod.#T#T##0
7   (new %₆)
8   (call core.TypeVar :T)
9   TestMod.#T#T##0
10  (call core.svec %₉ %₈)
11  (call core.svec %₈)
12  SourceLocation:2
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod core.nothing %₁₃
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x]
    1   slot₂/x
    2   (return %₁)
15  latestworld
16  (= slot₁/T %₇)
17  slot₁/T
18  (return %₁₇)

########################################
# Closure captures with `isdefined`
function f(x)
    function g()
        z = 3
        (@isdefined(x), # unboxed, always defined capture
         @isdefined(y), # boxed capture
         @isdefined(z)) # normal local var
    end
    y = 2
    (@isdefined(y), # boxed local
     @isdefined(x)) # always defined local (function arg)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.svec)
4   (call core.svec :x :y)
5   (call core.svec false true)
6   (call core.eval_closure_type TestMod :#g#f##5 %₃ %₄ %₅)
7   latestworld
8   TestMod.#g#f##5
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:2
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/z(single_assign)]
    1   (= slot₂/z 3)
    2   (call core.getfield slot₁/#self# :y)
    3   (call core.isdefined %₂ :contents)
    4   (isdefined slot₂/z)
    5   (call core.tuple true %₃ %₄)
    6   (return %₅)
14  latestworld
15  TestMod.f
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/g(single_assign) slot₄/y(single_assign)]
    1   (= slot₄/y (call core.Box))
    2   TestMod.#g#f##5
    3   (call core._typeof_captured_variable slot₂/x)
    4   (call core.apply_type %₂ %₃)
    5   slot₄/y
    6   (new %₄ slot₂/x %₅)
    7   (= slot₃/g %₆)
    8   2
    9   slot₄/y
    10  (call core.setfield! %₉ :contents %₈)
    11  slot₄/y
    12  (call core.isdefined %₁₁ :contents)
    13  (call core.tuple %₁₂ true)
    14  (return %₁₃)
22  latestworld
23  TestMod.f
24  (return %₂₃)

########################################
# Nested captures - here `g` captures `x` because it is needed to initialize
# the closure `h` which captures both `x` and `y`.
# [method_filter: #g_nest#f_nest##0]
function f_nest(x)
    function g_nest(y)
        function h_nest(z)
            (x,y,z)
        end
    end
end
#---------------------
slots: [slot₁/#self#(!read) slot₂/y slot₃/h_nest(single_assign)]
1   TestMod.#h_nest#f_nest##1
2   (call core.getfield slot₁/#self# :x)
3   (call core._typeof_captured_variable %₂)
4   (call core._typeof_captured_variable slot₂/y)
5   (call core.apply_type %₁ %₃ %₄)
6   (call core.getfield slot₁/#self# :x)
7   (new %₅ %₆ slot₂/y)
8   (= slot₃/h_nest %₇)
9   slot₃/h_nest
10  (return %₉)

########################################
# Global method capturing local variables
begin
    local x = 1
    function f()
        x = x + 1
    end
end
#---------------------
1   (= slot₁/x (call core.Box))
2   1
3   slot₁/x
4   (call core.setfield! %₃ :contents %₂)
5   (call core.define_method TestMod :f)
6   latestworld
7   TestMod.f
8   (call core.TypeEqOf %₇)
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:3
12  (call core.svec %₉ %₁₀ %₁₁)
13  --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read)]
    1   TestMod.+
    2   (captured_local 1)
    3   (call core.isdefined %₂ :contents)
    4   (gotoifnot %₃ label₆)
    5   (goto label₈)
    6   (newvar slot₂/x)
    7   slot₂/x
    8   (call core.getfield %₂ :contents)
    9   (call %₁ %₈ 1)
    10  (captured_local 1)
    11  (call core.setfield! %₁₀ :contents %₉)
    12  (return %₉)
14  slot₁/x
15  (call core.svec %₁₄)
16  (call core.replace_captured_locals %₁₃ %₁₅)
17  (call core.define_method TestMod TestMod.f %₁₂ %₁₆)
18  latestworld
19  TestMod.f
20  (return %₁₉)

########################################
# Anonymous function syntax with ->
x -> x*x
#---------------------
1   (call core.svec)
2   (call core.svec)
3   (call core.svec)
4   (call core.eval_closure_type TestMod :#1#2 %₁ %₂ %₃)
5   latestworld
6   TestMod.#1#2
7   (new %₆)
8   TestMod.#1#2
9   (call core.svec %₈ core.Any)
10  (call core.svec)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x]
    1   TestMod.*
    2   (call %₁ slot₂/x slot₂/x)
    3   (return %₂)
14  latestworld
15  (= slot₁/#-># %₇)
16  slot₁/#->#
17  (return %₁₆)

########################################
# Anonymous function syntax with `function`
function (x)
    x*x
end
#---------------------
1   (call core.svec)
2   (call core.svec)
3   (call core.svec)
4   (call core.eval_closure_type TestMod :#3#4 %₁ %₂ %₃)
5   latestworld
6   TestMod.#3#4
7   (new %₆)
8   TestMod.#3#4
9   (call core.svec %₈ core.Any)
10  (call core.svec)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x]
    1   TestMod.*
    2   (call %₁ slot₂/x slot₂/x)
    3   (return %₂)
14  latestworld
15  (= slot₁/#anon# %₇)
16  slot₁/#anon#
17  (return %₁₆)

########################################
# Error: Anonymous function syntax with `function` and a return type
function (x)::Int
    x*x
end
#---------------------
syntax: expected `call` expression
@ :1
function (x)::Int
#        └─┘
    x*x
end

########################################
# `do` blocks
f(x; a=1) do y
    y + 2
end
#---------------------
1   (call core.svec)
2   (call core.svec)
3   (call core.svec)
4   (call core.eval_closure_type TestMod :#5#6 %₁ %₂ %₃)
5   latestworld
6   TestMod.#5#6
7   (new %₆)
8   TestMod.#5#6
9   (call core.svec %₈ core.Any)
10  (call core.svec)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y]
    1   TestMod.+
    2   (call %₁ slot₂/y 2)
    3   (return %₂)
14  latestworld
15  (= slot₁/#-># %₇)
16  slot₁/#->#
17  (call core.tuple :a)
18  (call core.apply_type core.NamedTuple %₁₇)
19  (call core.tuple 1)
20  (call %₁₈ %₁₉)
21  TestMod.f
22  TestMod.x
23  (call core.kwcall %₂₀ %₂₁ %₁₆ %₂₂)
24  (return %₂₃)

########################################
# Error: Static parameter clashing with closure name
function f(::g) where {g}
    function g()
    end
end
#---------------------
syntax: cannot overwrite a static parameter
@ :2
function f(::g) where {g}
    function g()
#            ⊔
    end
end

########################################
# Error: Local function used as a type in the signature of an inner function
function f()
    Point(x::Int) = Point(Float64(x))
    isindomain(p::Point) = !isinf(p.x)
end
#---------------------
syntax: local variable `Point` cannot be used in the signature of an inner function
@ :3
function f()
    Point(x::Int) = Point(Float64(x))
    isindomain(p::Point) = !isinf(p.x)
#                 └───┘
end

########################################
# Error: Argument captured by a closure in the signature of an inner function
function f(T)
    g(x::Vector{(() -> T)()}) = x
end
#---------------------
syntax: argument `T` cannot be used in the signature of an inner function
@ :2
function f(T)
    g(x::Vector{(() -> T)()}) = x
#                └─────┘
end

########################################
# Opaque closure (y is single-assigned before capture, no Box needed)
let y = 1
    Base.Experimental.@opaque (x, z::T)->2x + y - z
end
#---------------------
1   1
2   (= slot₁/y %₁)
3   TestMod.T
4   (call core.apply_type core.Tuple core.Any %₃)
5   (call core.apply_type core.Union)
6   (new_opaque_closure %₄ %₅ core.Any true (opaque_closure_method core.nothing 2 false SourceLocation:2 (code_info Slots (block TestMod.- TestMod.+ TestMod.* (call %₃ 2 slot₂/x) (call core.getfield slot₁/#self# 1) (call %₂ %₄ %₅) (call %₁ %₆ slot₃/z) (return %₇)))) slot₁/y)
7   (return %₆)

########################################
# Opaque closure with `...`
let
    Base.Experimental.@opaque (x, ys...)->ys
end
#---------------------
1   (call core.apply_type core.Vararg core.Any)
2   (call core.apply_type core.Tuple core.Any %₁)
3   (call core.apply_type core.Union)
4   (new_opaque_closure %₂ %₃ core.Any true (opaque_closure_method core.nothing 2 true SourceLocation:2 (code_info Slots (block slot₃/ys (return %₁)))))
5   (return %₄)

########################################
# Error: Opaque closure with default args
Base.Experimental.@opaque (x=1)->2x
#---------------------
syntax: opaque closure cannot have optional or keyword arguments
@ :1
Base.Experimental.@opaque (x=1)->2x
#                          └─┘

########################################
# Error: Opaque closure with keyword args
Base.Experimental.@opaque (x; y=1)->2x
#---------------------
syntax: opaque closure cannot have optional or keyword arguments
@ :1
Base.Experimental.@opaque (x; y=1)->2x
#                         └──────┘

########################################
# Error: Opaque closure with default args in a `function` with `where`
Base.Experimental.@opaque function (x::T=1) where {T}; 2x; end
#---------------------
syntax: opaque closure cannot have optional or keyword arguments
@ :1
Base.Experimental.@opaque function (x::T=1) where {T}; 2x; end
#                                   └────┘

########################################
# Error: Opaque closure from a named function
Base.Experimental.@opaque function f(x); 2x; end
#---------------------
syntax: expected `->` expression or anonymous `function`
@ :1
Base.Experimental.@opaque function f(x); 2x; end
#                         └────────────────────┘

########################################
# Mutually recursive closures
let
    function recursive_a()
        recursive_b()
    end
    function recursive_b()
        recursive_a()
    end
end
#---------------------
1   (= slot₂/recursive_b (call core.Box))
2   (call core.svec)
3   (call core.svec :recursive_b)
4   (call core.svec true)
5   (call core.eval_closure_type TestMod :#recursive_a#recursive_a##0 %₂ %₃ %₄)
6   latestworld
7   TestMod.#recursive_a#recursive_a##0
8   slot₂/recursive_b
9   (new %₇ %₈)
10  TestMod.#recursive_a#recursive_a##0
11  (call core.svec %₁₀)
12  (call core.svec)
13  SourceLocation:2
14  (call core.svec %₁₁ %₁₂ %₁₃)
15  (call core.define_method TestMod core.nothing %₁₄
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/recursive_b(!read)]
    1   (call core.getfield slot₁/#self# :recursive_b)
    2   (call core.isdefined %₁ :contents)
    3   (gotoifnot %₂ label₅)
    4   (goto label₇)
    5   (newvar slot₂/recursive_b)
    6   slot₂/recursive_b
    7   (call core.getfield %₁ :contents)
    8   (call %₇)
    9   (return %₈)
16  latestworld
17  (= slot₁/recursive_a %₉)
18  (call core.svec)
19  (call core.svec :recursive_a)
20  (call core.svec false)
21  (call core.eval_closure_type TestMod :#recursive_b#recursive_b##0 %₁₈ %₁₉ %₂₀)
22  latestworld
23  TestMod.#recursive_b#recursive_b##0
24  (call core._typeof_captured_variable slot₁/recursive_a)
25  (call core.apply_type %₂₃ %₂₄)
26  (new %₂₅ slot₁/recursive_a)
27  TestMod.#recursive_b#recursive_b##0
28  (call core.svec %₂₇)
29  (call core.svec)
30  SourceLocation:5
31  (call core.svec %₂₈ %₂₉ %₃₀)
32  (call core.define_method TestMod core.nothing %₃₁
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :recursive_a)
    2   (call %₁)
    3   (return %₂)
33  latestworld
34  slot₂/recursive_b
35  (call core.setfield! %₃₄ :contents %₂₆)
36  slot₂/recursive_b
37  (call core.isdefined %₃₆ :contents)
38  (gotoifnot %₃₇ label₄₀)
39  (goto label₄₂)
40  (newvar slot₃/recursive_b)
41  slot₃/recursive_b
42  (call core.getfield %₃₆ :contents)
43  (return %₄₂)

########################################
# Closure with keywords
let y = y_init
    function f_kw_closure(; x::X=x_default)
        x + y
    end
end
#---------------------
1   TestMod.y_init
2   (= slot₁/y %₁)
3   (call core.svec)
4   (call core.svec :y)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_kw_closure#kw_body#7#8 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_kw_closure#kw_body#7#8
9   (call core._typeof_captured_variable slot₁/y)
10  (call core.apply_type %₈ %₉)
11  (new %₁₀ slot₁/y)
12  (= slot₂/#f_kw_closure#kw_body#7 %₁₁)
13  (call core.svec)
14  (call core.svec :#f_kw_closure#kw_body#7)
15  (call core.svec false)
16  (call core.eval_closure_type TestMod :#f_kw_closure#f_kw_closure##0 %₁₃ %₁₄ %₁₅)
17  latestworld
18  TestMod.#f_kw_closure#f_kw_closure##0
19  (call core._typeof_captured_variable slot₂/#f_kw_closure#kw_body#7)
20  (call core.apply_type %₁₈ %₁₉)
21  (new %₂₀ slot₂/#f_kw_closure#kw_body#7)
22  TestMod.#f_kw_closure#kw_body#7#8
23  TestMod.X
24  TestMod.#f_kw_closure#f_kw_closure##0
25  (call core.svec %₂₂ %₂₃ %₂₄)
26  (call core.svec)
27  SourceLocation:2
28  (call core.svec %₂₅ %₂₆ %₂₇)
29  (call core.define_method TestMod core.nothing %₂₈
    --- code_info
    slots: [slot₁/#f_kw_closure#kw_body#7(!read) slot₂/x slot₃/#self#(!read)]
    1   (meta :nkw 1)
    2   TestMod.+
    3   (call core.getfield slot₁/#f_kw_closure#kw_body#7 :y)
    4   (call %₂ slot₂/x %₃)
    5   (return %₄)
30  latestworld
31  TestMod.#f_kw_closure#f_kw_closure##0
32  (call core.svec %₃₁)
33  (call core.svec)
34  SourceLocation:2
35  (call core.svec %₃₂ %₃₃ %₃₄)
36  (call core.define_method TestMod core.nothing %₃₅
    --- code_info
    slots: [slot₁/#self#]
    1   (call core.getfield slot₁/#self# :#f_kw_closure#kw_body#7)
    2   TestMod.x_default
    3   (call %₁ %₂ slot₁/#self#)
    4   (return %₃)
37  latestworld
38  (= slot₃/f_kw_closure %₂₁)
39  (call core.typeof core.kwcall)
40  TestMod.#f_kw_closure#f_kw_closure##0
41  (call core.svec %₃₉ core.NamedTuple %₄₀)
42  (call core.svec)
43  SourceLocation:2
44  (call core.svec %₄₁ %₄₂ %₄₃)
45  (call core.define_method TestMod core.nothing %₄₄
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/x(!read) slot₅/#kwtmp#]
    1   (newvar slot₄/x)
    2   (newvar slot₅/#kwtmp#)
    3   (call core.isdefined slot₂/kws :x)
    4   (gotoifnot %₃ label₁₅)
    5   (call core.getfield slot₂/kws :x)
    6   TestMod.X
    7   (call core.isa %₅ %₆)
    8   (gotoifnot %₇ label₁₀)
    9   (goto label₁₃)
    10  TestMod.X
    11  (new core.TypeError :keyword argument :x %₁₀ %₅)
    12  (call core.throw %₁₁)
    13  (= slot₅/#kwtmp# %₅)
    14  (goto label₁₇)
    15  TestMod.x_default
    16  (= slot₅/#kwtmp# %₁₅)
    17  slot₅/#kwtmp#
    18  (call top.keys slot₂/kws)
    19  (call core.tuple :x)
    20  (call top.diff_names %₁₈ %₁₉)
    21  (call top.isempty %₂₀)
    22  (gotoifnot %₂₁ label₂₄)
    23  (goto label₂₅)
    24  (call top.kwerr slot₂/kws slot₃/#self#)
    25  (call core.getfield slot₃/#self# :#f_kw_closure#kw_body#7)
    26  (call %₂₅ %₁₇ slot₃/#self#)
    27  (return %₂₆)
46  latestworld
47  slot₃/f_kw_closure
48  (return %₄₇)

########################################
# Closure capturing a typed local must also capture the type expression
# [method_filter: #f_captured_typed_local##0]
let T=Blah
    x::T = 1.0
    function f_captured_typed_local()
        x = 2.0
    end
    f_captured_typed_local()
    x
end
#---------------------
slots: [slot₁/#self#(!read) slot₂/tmp(!read)]
1   2.0
2   (call core.getfield slot₁/#self# :x)
3   (call core.getfield slot₁/#self# :T)
4   (= slot₂/tmp %₁)
5   (call core.isa slot₂/tmp %₃)
6   (gotoifnot %₅ label₈)
7   (goto label₁₀)
8   (call top.convert %₃ slot₂/tmp)
9   (= slot₂/tmp (call core.typeassert %₈ %₃))
10  slot₂/tmp
11  (call core.setfield! %₂ :contents %₁₀)
12  (return %₁)

########################################
# Assignment after if statement doesn't need Box (flisp-compatible save/restore)
function f_after_if(cond)
    if cond
        println("hello")
    end
    y = 1
    () -> y
end
#---------------------
1   (call core.define_method TestMod :f_after_if)
2   latestworld
3   (call core.svec)
4   (call core.svec :y)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_after_if##0#f_after_if##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_after_if##0#f_after_if##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:6
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :y)
    2   (return %₁)
14  latestworld
15  TestMod.f_after_if
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_after_if %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/cond slot₃/#->#(single_assign) slot₄/y(single_assign)]
    1   (gotoifnot slot₂/cond label₄)
    2   TestMod.println
    3   (call %₂ "hello")
    4   (= slot₄/y 1)
    5   TestMod.#f_after_if##0#f_after_if##1
    6   (call core._typeof_captured_variable slot₄/y)
    7   (call core.apply_type %₅ %₆)
    8   (new %₇ slot₄/y)
    9   (= slot₃/#-># %₈)
    10  slot₃/#->#
    11  (return %₁₀)
22  latestworld
23  TestMod.f_after_if
24  (return %₂₃)

########################################
# Ternary operator (if expression in value position) doesn't need Box
function f_ternary(x)
    y = x > 0 ? x : 0
    () -> y
end
#---------------------
1   (call core.define_method TestMod :f_ternary)
2   latestworld
3   (call core.svec)
4   (call core.svec :y)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_ternary##0#f_ternary##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_ternary##0#f_ternary##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:3
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :y)
    2   (return %₁)
14  latestworld
15  TestMod.f_ternary
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_ternary %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/#->#(single_assign) slot₄/y(single_assign) slot₅/(!read)]
    1   TestMod.>
    2   (call %₁ slot₂/x 0)
    3   (gotoifnot %₂ label₇)
    4   slot₂/x
    5   (= slot₅/ %₄)
    6   (goto label₈)
    7   (= slot₅/ 0)
    8   slot₅/
    9   (= slot₄/y %₈)
    10  TestMod.#f_ternary##0#f_ternary##1
    11  (call core._typeof_captured_variable slot₄/y)
    12  (call core.apply_type %₁₀ %₁₁)
    13  (new %₁₂ slot₄/y)
    14  (= slot₃/#-># %₁₃)
    15  slot₃/#->#
    16  (return %₁₅)
22  latestworld
23  TestMod.f_ternary
24  (return %₂₃)

########################################
# || guard pattern (value position with early exit) doesn't need Box
function f_or_guard(x)
    (x === nothing || x === missing) && return nothing
    y = x
    () -> y
end
#---------------------
1   (call core.define_method TestMod :f_or_guard)
2   latestworld
3   (call core.svec)
4   (call core.svec :y)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_or_guard##0#f_or_guard##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_or_guard##0#f_or_guard##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:4
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :y)
    2   (return %₁)
14  latestworld
15  TestMod.f_or_guard
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_or_guard %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/#->#(single_assign) slot₄/y(single_assign)]
    1   TestMod.===
    2   TestMod.nothing
    3   (call %₁ slot₂/x %₂)
    4   (gotoifnot %₃ label₆)
    5   (goto label₁₀)
    6   TestMod.===
    7   TestMod.missing
    8   (call %₆ slot₂/x %₇)
    9   (gotoifnot %₈ label₁₃)
    10  TestMod.nothing
    11  (return %₁₀)
    12  (goto label₁₃)
    13  slot₂/x
    14  (= slot₄/y %₁₃)
    15  TestMod.#f_or_guard##0#f_or_guard##1
    16  (call core._typeof_captured_variable slot₄/y)
    17  (call core.apply_type %₁₅ %₁₆)
    18  (new %₁₇ slot₄/y)
    19  (= slot₃/#-># %₁₈)
    20  slot₃/#->#
    21  (return %₂₀)
22  latestworld
23  TestMod.f_or_guard
24  (return %₂₃)

########################################
# Argument reassigned in outer scope - no Box needed
function f_arg_reassign(x)
    x = 1
    return ()->x
end
#---------------------
1   (call core.define_method TestMod :f_arg_reassign)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_arg_reassign##0#f_arg_reassign##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_arg_reassign##0#f_arg_reassign##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:3
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :x)
    2   (return %₁)
14  latestworld
15  TestMod.f_arg_reassign
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_arg_reassign %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(single_assign) slot₃/#->#(single_assign) slot₄/x(!read)]
    1   (= slot₄/x slot₂/x)
    2   (= slot₄/x 1)
    3   TestMod.#f_arg_reassign##0#f_arg_reassign##1
    4   slot₄/x
    5   (call core._typeof_captured_variable %₄)
    6   (call core.apply_type %₃ %₅)
    7   slot₄/x
    8   (new %₆ %₇)
    9   (= slot₃/#-># %₈)
    10  slot₃/#->#
    11  (return %₁₀)
22  latestworld
23  TestMod.f_arg_reassign
24  (return %₂₃)

########################################
# Label can be jumped to, bypassing assignment - needs Box
let
    @goto L
    y = 1
    @label L
    ()->y
end
#---------------------
1   (= slot₂/y (call core.Box))
2   (goto label₆)
3   1
4   slot₂/y
5   (call core.setfield! %₄ :contents %₃)
6   (call core.svec)
7   (call core.svec :y)
8   (call core.svec true)
9   (call core.eval_closure_type TestMod :#9#10 %₆ %₇ %₈)
10  latestworld
11  TestMod.#9#10
12  slot₂/y
13  (new %₁₁ %₁₂)
14  TestMod.#9#10
15  (call core.svec %₁₄)
16  (call core.svec)
17  SourceLocation:5
18  (call core.svec %₁₅ %₁₆ %₁₇)
19  (call core.define_method TestMod core.nothing %₁₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y(!read)]
    1   (call core.getfield slot₁/#self# :y)
    2   (call core.isdefined %₁ :contents)
    3   (gotoifnot %₂ label₅)
    4   (goto label₇)
    5   (newvar slot₂/y)
    6   slot₂/y
    7   (call core.getfield %₁ :contents)
    8   (return %₇)
20  latestworld
21  (= slot₁/#-># %₁₃)
22  slot₁/#->#
23  (return %₂₂)

########################################
# Local single-assigned after declaration - no Box needed
function f_local_no_box()
    local x
    x = 1
    ()->x
end
#---------------------
1   (call core.define_method TestMod :f_local_no_box)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_local_no_box##0#f_local_no_box##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_local_no_box##0#f_local_no_box##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:4
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :x)
    2   (return %₁)
14  latestworld
15  TestMod.f_local_no_box
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_local_no_box %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(single_assign) slot₃/#->#(single_assign)]
    1   (= slot₂/x 1)
    2   TestMod.#f_local_no_box##0#f_local_no_box##1
    3   (call core._typeof_captured_variable slot₂/x)
    4   (call core.apply_type %₂ %₃)
    5   (new %₄ slot₂/x)
    6   (= slot₃/#-># %₅)
    7   slot₃/#->#
    8   (return %₇)
22  latestworld
23  TestMod.f_local_no_box
24  (return %₂₃)

########################################
# Typed local single-assigned after declaration - no Box needed
function f_typed_local_no_box()
    local x::Int
    x = 1
    ()->x
end
#---------------------
1   (call core.define_method TestMod :f_typed_local_no_box)
2   latestworld
3   (call core.svec)
4   (call core.svec :x)
5   (call core.svec false)
6   (call core.eval_closure_type TestMod :#f_typed_local_no_box##0#f_typed_local_no_box##1 %₃ %₄ %₅)
7   latestworld
8   TestMod.#f_typed_local_no_box##0#f_typed_local_no_box##1
9   (call core.svec %₈)
10  (call core.svec)
11  SourceLocation:4
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod core.nothing %₁₂
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (call core.getfield slot₁/#self# :x)
    2   (return %₁)
14  latestworld
15  TestMod.f_typed_local_no_box
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_typed_local_no_box %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(single_assign) slot₃/#->#(single_assign) slot₄/tmp(!read)]
    1   1
    2   TestMod.Int
    3   (= slot₄/tmp %₁)
    4   (call core.isa slot₄/tmp %₂)
    5   (gotoifnot %₄ label₇)
    6   (goto label₉)
    7   (call top.convert %₂ slot₄/tmp)
    8   (= slot₄/tmp (call core.typeassert %₇ %₂))
    9   slot₄/tmp
    10  (= slot₂/x %₉)
    11  TestMod.#f_typed_local_no_box##0#f_typed_local_no_box##1
    12  (call core._typeof_captured_variable slot₂/x)
    13  (call core.apply_type %₁₁ %₁₂)
    14  (new %₁₃ slot₂/x)
    15  (= slot₃/#-># %₁₄)
    16  slot₃/#->#
    17  (return %₁₆)
22  latestworld
23  TestMod.f_typed_local_no_box
24  (return %₂₃)

########################################
# Error: Closure outside any top level context
# (Should only happen in a user-visible way when lowering code emitted
#  from a `@generated` function code generator.)
@ast_ [:generated_lambda
    [:block]
    [:block]
    [:-> [:tuple] [:block]]
]
#---------------------
syntax: `@generated` functions may not contain closures, including `do` syntax and generators/comprehension
@ :1
└───Expression: ::tombstone
