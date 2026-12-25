########################################
# Function declaration with no methods
function f
end
#---------------------
1   (call core.declare_global TestMod :f false)
2   latestworld
3   (call core.define_method TestMod :f)
4   latestworld
5   TestMod.f
6   (return %₅)

########################################
# Functions with placeholder arg
function f(x, _, y)
    x + y
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/#unused#(!read) slot₄/y]
    1   TestMod.+
    2   (call %₁ slot₂/x slot₄/y)
    3   (return %₂)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Functions with argument types only, no name
function f(::T, x)
    x
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.T
6   (call core.svec %₄ %₅ core.Any)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read) slot₃/x]
    1   slot₃/x
    2   (return %₁)
11  latestworld
12  TestMod.f
13  (return %₁₂)

########################################
# Functions argument types
function f(x, y::T)
    body
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.T
6   (call core.svec %₄ core.Any %₅)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/y(!read)]
    1   TestMod.body
    2   (return %₁)
11  latestworld
12  TestMod.f
13  (return %₁₂)

########################################
# Functions with slurp of Any
function f(x, ys...)
    body
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.apply_type core.Vararg core.Any)
6   (call core.svec %₄ core.Any %₅)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/ys(!read)]
    1   TestMod.body
    2   (return %₁)
11  latestworld
12  TestMod.f
13  (return %₁₂)

########################################
# Functions with slurp of T
function f(x, ys::T...)
    body
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.T
6   (call core.apply_type core.Vararg %₅)
7   (call core.svec %₄ core.Any %₆)
8   (call core.svec)
9   SourceLocation:1
10  (call core.svec %₇ %₈ %₉)
11  (call core.define_method TestMod TestMod.f %₁₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/ys(!read)]
    1   TestMod.body
    2   (return %₁)
12  latestworld
13  TestMod.f
14  (return %₁₃)

########################################
# Error: Function with slurp not in last position arg
function f(xs..., y)
    body
end
#---------------------
syntax: `...` may only be used on the final parameter
@ :1
function f(xs..., y)
#          └───┘
    body
end

########################################
# Basic static parameters
function f(::T, ::U, ::V) where T where {U,V}
    (T,U,V)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.TypeVar :U)
4   (call core.TypeVar :V)
5   (call core.TypeVar :T)
6   TestMod.f
7   (call core.TypeEqOf %₆)
8   (call core.svec %₇ %₅ %₃ %₄)
9   (call core.svec %₃ %₄ %₅)
10  SourceLocation:1
11  (call core.svec %₈ %₉ %₁₀)
12  (call core.define_method TestMod TestMod.f %₁₁
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read) slot₃/#unused#(!read) slot₄/#unused#(!read)]
    1   static_parameter₃
    2   static_parameter₁
    3   static_parameter₂
    4   (call core.tuple %₁ %₂ %₃)
    5   (return %₄)
13  latestworld
14  TestMod.f
15  (return %₁₄)

########################################
# Static parameter with bounds and used with apply_type in argument
function f(::S{T}) where X <: T <: Y
    T
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.X
4   TestMod.Y
5   (call core.TypeVar :T %₃ %₄)
6   TestMod.f
7   (call core.TypeEqOf %₆)
8   TestMod.S
9   (call core.apply_type %₈ %₅)
10  (call core.svec %₇ %₉)
11  (call core.svec %₅)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.f %₁₃
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read)]
    1   static_parameter₁
    2   (return %₁)
15  latestworld
16  TestMod.f
17  (return %₁₆)

########################################
# Static parameter with lower bound
function f(::S{T}) where T >: X
    T
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.X
4   (call core.TypeVar :T %₃ core.Any)
5   TestMod.f
6   (call core.TypeEqOf %₅)
7   TestMod.S
8   (call core.apply_type %₇ %₄)
9   (call core.svec %₆ %₈)
10  (call core.svec %₄)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod TestMod.f %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read)]
    1   static_parameter₁
    2   (return %₁)
14  latestworld
15  TestMod.f
16  (return %₁₅)

########################################
# Static parameter which is used only in the bounds of another static parameter
# See https://github.com/JuliaLang/julia/issues/49275
function f(x, y::S) where {T, S<:AbstractVector{T}}
    (T,S)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.TypeVar :T)
4   TestMod.AbstractVector
5   (call core.apply_type %₄ %₃)
6   (call core.TypeVar :S %₅)
7   TestMod.f
8   (call core.TypeEqOf %₇)
9   (call core.svec %₈ core.Any %₆)
10  (call core.svec %₃ %₆)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod TestMod.f %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/y(!read)]
    1   static_parameter₁
    2   static_parameter₂
    3   (call core.tuple %₁ %₂)
    4   (return %₃)
14  latestworld
15  TestMod.f
16  (return %₁₅)

########################################
# Error: underscore sparam is not readable in the function body
function f(x::_) where _
    return _
end
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
function f(x::_) where _
#             ⊔
    return _
end

########################################
# Error: underscore sparam is not readable in a default arg value
f(x::_, y=_) where _ = x
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
f(x::_, y=_) where _ = x
#    ⊔

########################################
# Error: underscore sparam is not readable in a default kwarg value
f(x::_; y=_) where _ = x
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
f(x::_; y=_) where _ = x
#    ⊔

########################################
# Error: underscore sparam is not readable in the return type
(f(x)::_) where _ = x
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
(f(x)::_) where _ = x
#      ⊔

########################################
# Return types
function f(x)::Int
    if x
        42.0
    end
    0xff
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/tmp(!read)]
    1   TestMod.Int
    2   (gotoifnot slot₂/x label₃)
    3   (= slot₃/tmp 0xff)
    4   (call core.isa slot₃/tmp %₁)
    5   (gotoifnot %₄ label₇)
    6   (goto label₉)
    7   (call top.convert %₁ slot₃/tmp)
    8   (= slot₃/tmp (call core.typeassert %₇ %₁))
    9   slot₃/tmp
    10  (return %₉)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Complex return types
function f(c,b1,b2)::Union{Vector{<:Integer}, Int}
    if b1
        return 1
    elseif b2
        2
    else
        3
    end
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/c(!read) slot₃/b1 slot₄/b2 slot₅/tmp(!read) slot₆/tmp(!read) slot₇/tmp(!read)]
    1   TestMod.Union
    2   TestMod.Integer
    3   (call core.TypeVar :#T1 %₂)
    4   TestMod.Vector
    5   (call core.apply_type %₄ %₃)
    6   (call core.UnionAll %₃ %₅)
    7   TestMod.Int
    8   (call core.apply_type %₁ %₆ %₇)
    9   (gotoifnot slot₃/b1 label₁₈)
    10  (= slot₅/tmp 1)
    11  (call core.isa slot₅/tmp %₈)
    12  (gotoifnot %₁₁ label₁₄)
    13  (goto label₁₆)
    14  (call top.convert %₈ slot₅/tmp)
    15  (= slot₅/tmp (call core.typeassert %₁₄ %₈))
    16  slot₅/tmp
    17  (return %₁₆)
    18  (gotoifnot slot₄/b2 label₂₇)
    19  (= slot₆/tmp 2)
    20  (call core.isa slot₆/tmp %₈)
    21  (gotoifnot %₂₀ label₂₃)
    22  (goto label₂₅)
    23  (call top.convert %₈ slot₆/tmp)
    24  (= slot₆/tmp (call core.typeassert %₂₃ %₈))
    25  slot₆/tmp
    26  (return %₂₅)
    27  (= slot₇/tmp 3)
    28  (call core.isa slot₇/tmp %₈)
    29  (gotoifnot %₂₈ label₃₁)
    30  (goto label₃₃)
    31  (call top.convert %₈ slot₇/tmp)
    32  (= slot₇/tmp (call core.typeassert %₃₁ %₈))
    33  slot₇/tmp
    34  (return %₃₃)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Callable type
function (::T)(x)
    x
end
#---------------------
1   TestMod.T
2   (call core.svec %₁ core.Any)
3   (call core.svec)
4   SourceLocation:1
5   (call core.svec %₂ %₃ %₄)
6   (call core.define_method TestMod core.nothing %₅
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x]
    1   slot₂/x
    2   (return %₁)
7   latestworld
8   (return core.nothing)

########################################
# Callable type with instance
function (y::T)(x)
    (y, x)
end
#---------------------
1   TestMod.T
2   (call core.svec %₁ core.Any)
3   (call core.svec)
4   SourceLocation:1
5   (call core.svec %₂ %₃ %₄)
6   (call core.define_method TestMod core.nothing %₅
    --- code_info
    slots: [slot₁/y slot₂/x]
    1   (call core.tuple slot₁/y slot₂/x)
    2   (return %₁)
7   latestworld
8   (return core.nothing)

########################################
# Error: Callable type not at top level
function f(x)
    (::T)(y) = x + y
end
#---------------------
syntax: adding methods to callable type only allowed at top level
@ :2
function f(x)
    (::T)(y) = x + y
#    └─┘
end

########################################
# Callable object method declared global
global (::T)(y) = y
#---------------------
1   TestMod.T
2   (call core.svec %₁ core.Any)
3   (call core.svec)
4   SourceLocation:1
5   (call core.svec %₂ %₃ %₄)
6   (call core.define_method TestMod core.nothing %₅
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/y]
    1   slot₂/y
    2   (return %₁)
7   latestworld
8   (return core.nothing)

########################################
# `where` params used in callable object type
function (x::X1{T})() where T
    T
end
#---------------------
1   (call core.TypeVar :T)
2   TestMod.X1
3   (call core.apply_type %₂ %₁)
4   (call core.svec %₃)
5   (call core.svec %₁)
6   SourceLocation:1
7   (call core.svec %₄ %₅ %₆)
8   (call core.define_method TestMod core.nothing %₇
    --- code_info
    slots: [slot₁/x(!read)]
    1   static_parameter₁
    2   (return %₁)
9   latestworld
10  (return core.nothing)

########################################
# Function with module ref in name
function A.f()
end
#---------------------
1   TestMod.A
2   (call top.getproperty %₁ :f)
3   (call core.TypeEqOf %₂)
4   (call core.svec %₃)
5   (call core.svec)
6   SourceLocation:1
7   (call core.svec %₄ %₅ %₆)
8   (call core.define_method TestMod core.nothing %₇
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (return core.nothing)
9   latestworld
10  (return core.nothing)

########################################
# Error: Function with module ref in name not at top level
function f()
    function A.g()
    end
end
#---------------------
syntax: global method definition must be placed at top level, or use eval
@ :2
function f()
    function A.g()
#            └─┘
    end
end

########################################
# Error: Invalid dotop function name
function (.+)(x,y)
end
#---------------------
syntax: invalid function name
@ :1
function (.+)(x,y)
#         └┘
end

########################################
# Error: Invalid dotop function name
function var".+"(x,y)
end
#---------------------
syntax: dotted operator is not a valid function name
@ :1
function var".+"(x,y)
#            └┘
end

########################################
# dotted normal name is fine
function var".f"(); end
#---------------------
1   (call core.define_method TestMod :.f)
2   latestworld
3   TestMod..f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod..f %₈
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (return core.nothing)
10  latestworld
11  TestMod..f
12  (return %₁₁)

########################################
# Error: Invalid function name
function f[](x,y)
end
#---------------------
syntax: invalid function name
@ :1
function f[](x,y)
#        └─┘
end

########################################
# Error: Underscore function name
function _(x)
end
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
function _(x)
#        ⊔
end

########################################
# Error: Underscore function name, short form
_(x) = x
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
_(x) = x
⊔

########################################
# Error: Underscore function name declared global
global _(x) = x
#---------------------
syntax: all-underscore identifiers are write-only and their values cannot be used in expressions
@ :1
global _(x) = x
#      ⊔

########################################
# Simple positional args with defaults
function f(x::T, y::S=1, z::U=2)
    (x,y)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.T
6   (call core.svec %₄ %₅)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y(single_assign)]
    1   1
    2   (= slot₃/y %₁)
    3   (call slot₁/#self# slot₂/x slot₃/y 2)
    4   (return %₃)
11  latestworld
12  TestMod.f
13  (call core.TypeEqOf %₁₂)
14  TestMod.T
15  TestMod.S
16  (call core.svec %₁₃ %₁₄ %₁₅)
17  (call core.svec)
18  SourceLocation:1
19  (call core.svec %₁₆ %₁₇ %₁₈)
20  (call core.define_method TestMod TestMod.f %₁₉
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y]
    1   (call slot₁/#self# slot₂/x slot₃/y 2)
    2   (return %₁)
21  latestworld
22  TestMod.f
23  (call core.TypeEqOf %₂₂)
24  TestMod.T
25  TestMod.S
26  TestMod.U
27  (call core.svec %₂₃ %₂₄ %₂₅ %₂₆)
28  (call core.svec)
29  SourceLocation:1
30  (call core.svec %₂₇ %₂₈ %₂₉)
31  (call core.define_method TestMod TestMod.f %₃₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/y slot₄/z(!read)]
    1   (call core.tuple slot₂/x slot₃/y)
    2   (return %₁)
32  latestworld
33  TestMod.f
34  (return %₃₃)

########################################
# Default positional args which depend on other args
function f(x=1, y=x)
    (x,y)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x(single_assign)]
    1   1
    2   (= slot₂/x %₁)
    3   (call slot₁/#self# slot₂/x slot₂/x)
    4   (return %₃)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  (call core.svec %₁₂ core.Any)
14  (call core.svec)
15  SourceLocation:1
16  (call core.svec %₁₃ %₁₄ %₁₅)
17  (call core.define_method TestMod TestMod.f %₁₆
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x]
    1   (call slot₁/#self# slot₂/x slot₂/x)
    2   (return %₁)
18  latestworld
19  TestMod.f
20  (call core.TypeEqOf %₁₉)
21  (call core.svec %₂₀ core.Any core.Any)
22  (call core.svec)
23  SourceLocation:1
24  (call core.svec %₂₁ %₂₂ %₂₃)
25  (call core.define_method TestMod TestMod.f %₂₄
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/y]
    1   (call core.tuple slot₂/x slot₃/y)
    2   (return %₁)
26  latestworld
27  TestMod.f
28  (return %₂₇)

########################################
# Default positional args with missing arg names (implicit placeholders)
function f(::Int, y=1, z=2)
    (y, z)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.Int
6   (call core.svec %₄ %₅)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(called) slot₂/#arg# slot₃/y(single_assign)]
    1   1
    2   (= slot₃/y %₁)
    3   (call slot₁/#self# slot₂/#arg# slot₃/y 2)
    4   (return %₃)
11  latestworld
12  TestMod.f
13  (call core.TypeEqOf %₁₂)
14  TestMod.Int
15  (call core.svec %₁₃ %₁₄ core.Any)
16  (call core.svec)
17  SourceLocation:1
18  (call core.svec %₁₅ %₁₆ %₁₇)
19  (call core.define_method TestMod TestMod.f %₁₈
    --- code_info
    slots: [slot₁/#self#(called) slot₂/#arg# slot₃/y]
    1   (call slot₁/#self# slot₂/#arg# slot₃/y 2)
    2   (return %₁)
20  latestworld
21  TestMod.f
22  (call core.TypeEqOf %₂₁)
23  TestMod.Int
24  (call core.svec %₂₂ %₂₃ core.Any core.Any)
25  (call core.svec)
26  SourceLocation:1
27  (call core.svec %₂₄ %₂₅ %₂₆)
28  (call core.define_method TestMod TestMod.f %₂₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#arg#(!read) slot₃/y slot₄/z]
    1   (call core.tuple slot₃/y slot₄/z)
    2   (return %₁)
29  latestworld
30  TestMod.f
31  (return %₃₀)

########################################
# Default positional args with placeholders
function f(_::Int, x=1)
    x
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   TestMod.Int
6   (call core.svec %₄ %₅)
7   (call core.svec)
8   SourceLocation:1
9   (call core.svec %₆ %₇ %₈)
10  (call core.define_method TestMod TestMod.f %₉
    --- code_info
    slots: [slot₁/#self#(called) slot₂/#arg#]
    1   (call slot₁/#self# slot₂/#arg# 1)
    2   (return %₁)
11  latestworld
12  TestMod.f
13  (call core.TypeEqOf %₁₂)
14  TestMod.Int
15  (call core.svec %₁₃ %₁₄ core.Any)
16  (call core.svec)
17  SourceLocation:1
18  (call core.svec %₁₅ %₁₆ %₁₇)
19  (call core.define_method TestMod TestMod.f %₁₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#arg#(!read) slot₃/x]
    1   slot₃/x
    2   (return %₁)
20  latestworld
21  TestMod.f
22  (return %₂₁)

########################################
# Positional args with defaults and `where` clauses
function f(x::T, y::S=1, z::U=2) where {T,S<:T,U<:S}
    (x,y,z)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.TypeVar :T)
4   (call core.TypeVar :S %₃)
5   (call core.TypeVar :U %₄)
6   TestMod.f
7   (call core.TypeEqOf %₆)
8   (call core.svec %₇ %₃)
9   (call core.svec %₃)
10  SourceLocation:1
11  (call core.svec %₈ %₉ %₁₀)
12  (call core.define_method TestMod TestMod.f %₁₁
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y(single_assign)]
    1   1
    2   (= slot₃/y %₁)
    3   (call slot₁/#self# slot₂/x slot₃/y 2)
    4   (return %₃)
13  latestworld
14  TestMod.f
15  (call core.TypeEqOf %₁₄)
16  (call core.svec %₁₅ %₃ %₄)
17  (call core.svec %₃ %₄)
18  SourceLocation:1
19  (call core.svec %₁₆ %₁₇ %₁₈)
20  (call core.define_method TestMod TestMod.f %₁₉
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y]
    1   (call slot₁/#self# slot₂/x slot₃/y 2)
    2   (return %₁)
21  latestworld
22  TestMod.f
23  (call core.TypeEqOf %₂₂)
24  (call core.svec %₂₃ %₃ %₄ %₅)
25  (call core.svec %₃ %₄ %₅)
26  SourceLocation:1
27  (call core.svec %₂₄ %₂₅ %₂₆)
28  (call core.define_method TestMod TestMod.f %₂₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/y slot₄/z]
    1   (call core.tuple slot₂/x slot₃/y slot₄/z)
    2   (return %₁)
29  latestworld
30  TestMod.f
31  (return %₃₀)

########################################
# Positional args and type parameters with transitive dependencies
# See https://github.com/JuliaLang/julia/issues/49275 - the first method
# generated here for only `x` should contain zero type parameters.
function f(x, y::S=[1], z::U=2) where {T, S<:AbstractVector{T}, U}
    (x, y, z, T, S, U)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   (call core.TypeVar :T)
4   TestMod.AbstractVector
5   (call core.apply_type %₄ %₃)
6   (call core.TypeVar :S %₅)
7   (call core.TypeVar :U)
8   TestMod.f
9   (call core.TypeEqOf %₈)
10  (call core.svec %₉ core.Any)
11  (call core.svec)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.f %₁₃
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y(single_assign)]
    1   (call top.vect 1)
    2   (= slot₃/y %₁)
    3   (call slot₁/#self# slot₂/x slot₃/y 2)
    4   (return %₃)
15  latestworld
16  TestMod.f
17  (call core.TypeEqOf %₁₆)
18  (call core.svec %₁₇ core.Any %₆)
19  (call core.svec %₃ %₆)
20  SourceLocation:1
21  (call core.svec %₁₈ %₁₉ %₂₀)
22  (call core.define_method TestMod TestMod.f %₂₁
    --- code_info
    slots: [slot₁/#self#(called) slot₂/x slot₃/y]
    1   (call slot₁/#self# slot₂/x slot₃/y 2)
    2   (return %₁)
23  latestworld
24  TestMod.f
25  (call core.TypeEqOf %₂₄)
26  (call core.svec %₂₅ core.Any %₆ %₇)
27  (call core.svec %₃ %₆ %₇)
28  SourceLocation:1
29  (call core.svec %₂₆ %₂₇ %₂₈)
30  (call core.define_method TestMod TestMod.f %₂₉
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/y slot₄/z]
    1   static_parameter₁
    2   static_parameter₂
    3   static_parameter₃
    4   (call core.tuple slot₂/x slot₃/y slot₄/z %₁ %₂ %₃)
    5   (return %₄)
31  latestworld
32  TestMod.f
33  (return %₃₂)

########################################
# Default positional args are allowed before trailing slurp with no default
function f(x=1, ys...)
    ys
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called)]
    1   (call slot₁/#self# 1)
    2   (return %₁)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  (call core.apply_type core.Vararg core.Any)
14  (call core.svec %₁₂ core.Any %₁₃)
15  (call core.svec)
16  SourceLocation:1
17  (call core.svec %₁₄ %₁₅ %₁₆)
18  (call core.define_method TestMod TestMod.f %₁₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/ys]
    1   slot₃/ys
    2   (return %₁)
19  latestworld
20  TestMod.f
21  (return %₂₀)

########################################
# Error: Default positional args before non-default arg
function f(x=1, ys, z=2)
    ys
end
#---------------------
syntax: all function parameters after an optional parameter must also be optional
@ :1
function f(x=1, ys, z=2)
#               └┘
    ys
end

########################################
# Positional arg with slurp and default
function f(xs...=1)
    xs
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called)]
    1   (call slot₁/#self# 1)
    2   (return %₁)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  (call core.apply_type core.Vararg core.Any)
14  (call core.svec %₁₂ %₁₃)
15  (call core.svec)
16  SourceLocation:1
17  (call core.svec %₁₄ %₁₅ %₁₆)
18  (call core.define_method TestMod TestMod.f %₁₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/xs]
    1   slot₂/xs
    2   (return %₁)
19  latestworld
20  TestMod.f
21  (return %₂₀)

########################################
# Positional arg with slurp and splatted default value
function f(xs...=(1,2)...)
    xs
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called)]
    1   (call core.tuple 1 2)
    2   (call core._apply_iterate top.iterate slot₁/#self# %₁)
    3   (return %₂)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  (call core.apply_type core.Vararg core.Any)
14  (call core.svec %₁₂ %₁₃)
15  (call core.svec)
16  SourceLocation:1
17  (call core.svec %₁₄ %₁₅ %₁₆)
18  (call core.define_method TestMod TestMod.f %₁₇
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/xs]
    1   slot₂/xs
    2   (return %₁)
19  latestworld
20  TestMod.f
21  (return %₂₀)

########################################
# Trivial function argument destructuring
function f(x, (y,z), w)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/#arg#destructured#3 slot₄/w(!read) slot₅/y(!read,single_assign) slot₆/z(!read,single_assign) slot₇/(single_assign)]
    1   (call top.indexed_iterate slot₃/#arg#destructured#3 1)
    2   (= slot₅/y (call core.getfield %₁ 1))
    3   (= slot₇/ (call core.getfield %₁ 2))
    4   (call top.indexed_iterate slot₃/#arg#destructured#3 2 slot₇/)
    5   (= slot₆/z (call core.getfield %₄ 1))
    6   (return core.nothing)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Function argument destructuring combined with splats, types and defaults
function f((x,)::T...=rhs)
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called)]
    1   TestMod.rhs
    2   (call slot₁/#self# %₁)
    3   (return %₂)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  TestMod.T
14  (call core.apply_type core.Vararg %₁₃)
15  (call core.svec %₁₂ %₁₄)
16  (call core.svec)
17  SourceLocation:1
18  (call core.svec %₁₅ %₁₆ %₁₇)
19  (call core.define_method TestMod TestMod.f %₁₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#arg#destructured#2 slot₃/x(!read,single_assign)]
    1   (call top.indexed_iterate slot₂/#arg#destructured#2 1)
    2   (= slot₃/x (call core.getfield %₁ 1))
    3   (return core.nothing)
20  latestworld
21  TestMod.f
22  (return %₂₁)

########################################
# Error: multiple destructuring in destructured arg
function f(_,(x...,y...)); end
#---------------------
syntax: multiple `...` in destructured parameter is ambiguous
@ :1
function f(_,(x...,y...)); end
#            └─────────┘

########################################
# Error: multiple destructuring in var-destructured arg
function f(_,(x...,y...)...); end
#---------------------
syntax: multiple `...` in destructured parameter is ambiguous
@ :1
function f(_,(x...,y...)...); end
#            └─────────┘

########################################
# Error: type in destructured arg
function f(_,(x,y::Int)); end
#---------------------
syntax: cannot have type in destructured argument
@ :1
function f(_,(x,y::Int)); end
#               └────┘

########################################
# Error: type in destructured arg, nested
function f(_,(x,(y,(z::Int,)))...); end
#---------------------
syntax: cannot have type in destructured argument
@ :1
function f(_,(x,(y,(z::Int,)))...); end
#                   └────┘

########################################
# Error: type on splat
function (_,((a,b)...)::Int); end
#---------------------
syntax: expected identifier
@ :1
function (_,((a,b)...)::Int); end
#            └──────┘

########################################
# Error: destructured arg with kw
function f(_,(x,y=1)); end
#---------------------
syntax: expected identifier or tuple
@ :1
function f(_,(x,y=1)); end
#               └─┘

########################################
# Error: destructured arg with ;kw
function f(_,(;x,y=1)); end
#---------------------
syntax: expected identifier
@ :1
function f(_,(;x,y=1)); end
#                └─┘

########################################
# Error: destructured arg with other lhs-likes after ; (call)
function f(_,(;x,y())); end
#---------------------
syntax: expected identifier
@ :1
function f(_,(;x,y())); end
#                └─┘

########################################
# Error: destructured arg with other lhs-likes after ; (ref)
function f(_,(;x,y())); end
#---------------------
syntax: expected identifier
@ :1
function f(_,(;x,y())); end
#                └─┘

########################################
# Error: destructured arg with other lhs-likes after ; (tuple)
function f(_,(;x,(y,z))); end
#---------------------
syntax: expected identifier
@ :1
function f(_,(;x,(y,z))); end
#                └───┘

########################################
# Error: destructured arg with other lhs-likes after ; (...)
function f(_,(;x,y...)); end
#---------------------
syntax: expected identifier
@ :1
function f(_,(;x,y...)); end
#                └──┘

########################################
# Error: destructuring mixed tuple
function f(_,(x,;y=1)); end
#---------------------
syntax: cannot mix tuple `(a,b,c)` and named tuple `(;a,b,c)` syntax
@ :1
function f(_,(x,;y=1)); end
#               └──┘

########################################
# Error: ref in arg tuple (flisp allows this)
function f(_,(_,x[])); end
#---------------------
syntax: expected identifier or tuple
@ :1
function f(_,(_,x[])); end
#               └─┘

########################################
# Error: call in arg tuple (flisp allows this; args ignored)
function f(_,(_,x(y))); end
#---------------------
syntax: expected identifier or tuple
@ :1
function f(_,(_,x(y))); end
#               └──┘

########################################
# Error: curly in arg tuple (flisp allows this)
function f(_,(_,x{y})); end
#---------------------
syntax: expected identifier or tuple
@ :1
function f(_,(_,x{y})); end
#               └──┘

########################################
# Error: splat on non-final default positional arg
function f(x=1...,y=2); end
#---------------------
syntax: splat only allowed on final positional default arg
@ :1
function f(x=1...,y=2); end
#            └──┘

########################################
# Error: splat on non-final default positional arg 2
function f(x=(1,2)...,y=(3,4)...); end
#---------------------
syntax: splat only allowed on final positional default arg
@ :1
function f(x=(1,2)...,y=(3,4)...); end
#            └──────┘

########################################
# Function argument destructuring combined with splats, types and defaults
function f(x=default_x)::T
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(called)]
    1   TestMod.default_x
    2   (call slot₁/#self# %₁)
    3   (return %₂)
10  latestworld
11  TestMod.f
12  (call core.TypeEqOf %₁₁)
13  (call core.svec %₁₂ core.Any)
14  (call core.svec)
15  SourceLocation:1
16  (call core.svec %₁₃ %₁₄ %₁₅)
17  (call core.define_method TestMod TestMod.f %₁₆
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/tmp(!read)]
    1   TestMod.T
    2   (= slot₃/tmp core.nothing)
    3   (call core.isa slot₃/tmp %₁)
    4   (gotoifnot %₃ label₆)
    5   (goto label₈)
    6   (call top.convert %₁ slot₃/tmp)
    7   (= slot₃/tmp (call core.typeassert %₆ %₁))
    8   slot₃/tmp
    9   (return %₈)
18  latestworld
19  TestMod.f
20  (return %₁₉)

########################################
# Duplicate positional placeholders ok
function f(_, _); end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#unused#(!read) slot₃/#unused#(!read)]
    1   (return core.nothing)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Duplicate destructured placeholders ok
function f((_,), (_,))
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/#arg#destructured#2 slot₃/#arg#destructured#3]
    1   (call top.indexed_iterate slot₂/#arg#destructured#2 1)
    2   (call core.getfield %₁ 1)
    3   (call top.indexed_iterate slot₃/#arg#destructured#3 1)
    4   (call core.getfield %₃ 1)
    5   (return core.nothing)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Slot flags
function f(@nospecialize(x), g, y)
    g() + y
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(nospecialize,!read) slot₃/g(called) slot₄/y]
    1   (meta :nospecialize slot₂/x)
    2   TestMod.+
    3   (call slot₃/g)
    4   (call %₂ %₃ slot₄/y)
    5   (return %₄)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# FIXME: Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(@nospecialize(x)=1); end
#---------------------
LoweringError:
function f_bad_nospecialize(@nospecialize(x)=1); end
#                           └──────────────┘ ── expected identifier or `identifier::type`

########################################
# Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(;@nospecialize(x)=1); end
#---------------------
syntax: expected identifier or `identifier::type`
@ :1
function f_bad_nospecialize(;@nospecialize(x)=1); end
#                            └──────────────┘

########################################
# FIXME: Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(@nospecialize(x)...); end
#---------------------
LoweringError:
function f_bad_nospecialize(@nospecialize(x)...); end
#                           └──────────────┘ ── expected identifier or `identifier::type`

########################################
# Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(;@nospecialize(x)...); end
#---------------------
syntax: expected identifier
@ :1
function f_bad_nospecialize(;@nospecialize(x)...); end
#                            └──────────────┘

########################################
# Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(@nospecialize(x)::T); end
#---------------------
syntax: expected identifier
@ :1
function f_bad_nospecialize(@nospecialize(x)::T); end
#                           └──────────────┘

########################################
# Error: nospecialize should be outermost expr in arg
function f_bad_nospecialize(;@nospecialize(x)::T); end
#---------------------
syntax: expected identifier
@ :1
function f_bad_nospecialize(;@nospecialize(x)::T); end
#                            └──────────────┘

########################################
# Error: nospecialize wrapping function is invalid
@nospecialize function f_bad_nospecialize(); end
#---------------------
syntax: `nospecialize` cannot wrap a function definition; apply it to individual arguments, e.g. `function f(@nospecialize(x)); end`
@ :1
@nospecialize function f_bad_nospecialize(); end
#             └────────────────────────────────┘

########################################
# Error: nospecialize wrapping non-arg assignment is invalid
@nospecialize x = 1
#---------------------
syntax: expected identifier
@ :1
@nospecialize x = 1
#            └────┘

########################################
# Function return without arguments
function f()
    return
    after_return # <- distinguish output from implicit return
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (return core.nothing)
    2   TestMod.after_return
    3   (return %₂)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Function return in value position is allowed
function f()
    x = return 1
end
#---------------------
1   (call core.define_method TestMod :f)
2   latestworld
3   TestMod.f
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.f %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read,single_assign)]
    1   (return 1)
    2   (= slot₂/x core.nothing)
10  latestworld
11  TestMod.f
12  (return %₁₁)

########################################
# Binding docs to functions
"""
some docs
"""
function f()
end
#---------------------
1   (newvar slot₁/val)
2   (gotoifnot true label₁₅)
3   (call core.define_method TestMod :f)
4   latestworld
5   TestMod.f
6   (call core.TypeEqOf %₅)
7   (call core.svec %₆)
8   (call core.svec)
9   SourceLocation:4
10  (call core.svec %₇ %₈ %₉)
11  (call core.define_method TestMod TestMod.f %₁₀
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (return core.nothing)
12  latestworld
13  TestMod.f
14  (= slot₁/val %₁₃)
15  (call Base.Docs.Binding TestMod :f)
16  (call Core.svec "some docs\n")
17  (call Dict{Symbol, Any} :path => "" :linenumber => 1 :module => TestMod)
18  (call Base.Docs.docstr %₁₆ %₁₇)
19  TestMod.Union
20  TestMod.Tuple
21  (call core.apply_type %₂₀)
22  (call core.apply_type %₁₉ %₂₁)
23  (call Base.Docs.doc! TestMod %₁₅ %₁₈ %₂₂)
24  (gotoifnot true label₂₇)
25  slot₁/val
26  (return %₂₅)
27  (return core.nothing)

########################################
# Binding docs to callable type
"""
some docs
"""
function (x::T)()
end
#---------------------
1   (newvar slot₁/val)
2   (gotoifnot true label₁₁)
3   TestMod.T
4   (call core.svec %₃)
5   (call core.svec)
6   SourceLocation:4
7   (call core.svec %₄ %₅ %₆)
8   (call core.define_method TestMod core.nothing %₇
    --- code_info
    slots: [slot₁/x(!read)]
    1   (return core.nothing)
9   latestworld
10  (= slot₁/val core.nothing)
11  (call Base.Docs.Binding TestMod :T)
12  (call Core.svec "some docs\n")
13  (call Dict{Symbol, Any} :path => "" :linenumber => 1 :module => TestMod)
14  (call Base.Docs.docstr %₁₂ %₁₃)
15  TestMod.Union
16  TestMod.Tuple
17  (call core.apply_type %₁₆)
18  (call core.apply_type %₁₅ %₁₇)
19  (call Base.Docs.doc! TestMod %₁₁ %₁₄ %₁₈)
20  (gotoifnot true label₂₃)
21  slot₁/val
22  (return %₂₁)
23  (return core.nothing)

########################################
# Keyword function with defaults.
# Order of methods
# 1. #f_kw_simple#0(x, y, ::typeof(f_kw_simple), a, b)  (body)
# 2. Core.kwcall(kws, ::typeof(f_kw_simple))
# 3. Core.kwcall(kws, ::typeof(f_kw_simple), a)
# 4. Core.kwcall(kws, ::typeof(f_kw_simple), a, b)      (kwcall body)
# 5. f_kw_simple()
# 6. f_kw_simple(a)
# 7. f_kw_simple(a, b)
function f_kw_simple(a::Int=1, b::Float64=1.0; x::Char='a', y::Bool=true)
    (a, b, x, y)
end
#---------------------
1   (call core.define_method TestMod :#f_kw_simple#kw_body#1)
2   latestworld
3   (call core.define_method TestMod :f_kw_simple)
4   latestworld
5   TestMod.#f_kw_simple#kw_body#1
6   (call core.TypeEqOf %₅)
7   TestMod.Char
8   TestMod.Bool
9   TestMod.f_kw_simple
10  (call core.TypeEqOf %₉)
11  TestMod.Int
12  TestMod.Float64
13  (call core.svec %₆ %₇ %₈ %₁₀ %₁₁ %₁₂)
14  (call core.svec)
15  SourceLocation:1
16  (call core.svec %₁₃ %₁₄ %₁₅)
17  (call core.define_method TestMod TestMod.#f_kw_simple#kw_body#1 %₁₆
    --- code_info
    slots: [slot₁/#f_kw_simple#kw_body#1(!read) slot₂/x slot₃/y slot₄/#self#(!read) slot₅/a slot₆/b]
    1   (meta :nkw 2)
    2   (call core.tuple slot₅/a slot₆/b slot₂/x slot₃/y)
    3   (return %₂)
18  latestworld
19  TestMod.f_kw_simple
20  (call core.TypeEqOf %₁₉)
21  (call core.svec %₂₀)
22  (call core.svec)
23  SourceLocation:1
24  (call core.svec %₂₁ %₂₂ %₂₃)
25  (call core.define_method TestMod TestMod.f_kw_simple %₂₄
    --- code_info
    slots: [slot₁/#self#(called) slot₂/a(single_assign)]
    1   1
    2   (= slot₂/a %₁)
    3   (call slot₁/#self# slot₂/a 1.0)
    4   (return %₃)
26  latestworld
27  TestMod.f_kw_simple
28  (call core.TypeEqOf %₂₇)
29  TestMod.Int
30  (call core.svec %₂₈ %₂₉)
31  (call core.svec)
32  SourceLocation:1
33  (call core.svec %₃₀ %₃₁ %₃₂)
34  (call core.define_method TestMod TestMod.f_kw_simple %₃₃
    --- code_info
    slots: [slot₁/#self#(called) slot₂/a]
    1   (call slot₁/#self# slot₂/a 1.0)
    2   (return %₁)
35  latestworld
36  TestMod.f_kw_simple
37  (call core.TypeEqOf %₃₆)
38  TestMod.Int
39  TestMod.Float64
40  (call core.svec %₃₇ %₃₈ %₃₉)
41  (call core.svec)
42  SourceLocation:1
43  (call core.svec %₄₀ %₄₁ %₄₂)
44  (call core.define_method TestMod TestMod.f_kw_simple %₄₃
    --- code_info
    slots: [slot₁/#self# slot₂/a slot₃/b]
    1   TestMod.#f_kw_simple#kw_body#1
    2   (call %₁ 'a' true slot₁/#self# slot₂/a slot₃/b)
    3   (return %₂)
45  latestworld
46  (call core.typeof core.kwcall)
47  TestMod.f_kw_simple
48  (call core.TypeEqOf %₄₇)
49  (call core.svec %₄₆ core.NamedTuple %₄₈)
50  (call core.svec)
51  SourceLocation:1
52  (call core.svec %₄₉ %₅₀ %₅₁)
53  (call core.define_method TestMod TestMod.f_kw_simple %₅₂
    --- code_info
    slots: [slot₁/#kwcall_self#(called) slot₂/kws slot₃/#self# slot₄/a(single_assign)]
    1   1
    2   (= slot₄/a %₁)
    3   (call slot₁/#kwcall_self# slot₂/kws slot₃/#self# slot₄/a 1.0)
    4   (return %₃)
54  latestworld
55  (call core.typeof core.kwcall)
56  TestMod.f_kw_simple
57  (call core.TypeEqOf %₅₆)
58  TestMod.Int
59  (call core.svec %₅₅ core.NamedTuple %₅₇ %₅₈)
60  (call core.svec)
61  SourceLocation:1
62  (call core.svec %₅₉ %₆₀ %₆₁)
63  (call core.define_method TestMod TestMod.f_kw_simple %₆₂
    --- code_info
    slots: [slot₁/#kwcall_self#(called) slot₂/kws slot₃/#self# slot₄/a]
    1   (call slot₁/#kwcall_self# slot₂/kws slot₃/#self# slot₄/a 1.0)
    2   (return %₁)
64  latestworld
65  (call core.typeof core.kwcall)
66  TestMod.f_kw_simple
67  (call core.TypeEqOf %₆₆)
68  TestMod.Int
69  TestMod.Float64
70  (call core.svec %₆₅ core.NamedTuple %₆₇ %₆₈ %₆₉)
71  (call core.svec)
72  SourceLocation:1
73  (call core.svec %₇₀ %₇₁ %₇₂)
74  (call core.define_method TestMod TestMod.f_kw_simple %₇₃
    --- code_info
    slots: [slot₁/#kwcall_self#(!read) slot₂/kws slot₃/#self# slot₄/a slot₅/b slot₆/x(!read) slot₇/y(!read) slot₈/#kwtmp#]
    1   (newvar slot₆/x)
    2   (newvar slot₇/y)
    3   (newvar slot₈/#kwtmp#)
    4   (call core.isdefined slot₂/kws :x)
    5   (gotoifnot %₄ label₁₆)
    6   (call core.getfield slot₂/kws :x)
    7   TestMod.Char
    8   (call core.isa %₆ %₇)
    9   (gotoifnot %₈ label₁₁)
    10  (goto label₁₄)
    11  TestMod.Char
    12  (new core.TypeError :keyword argument :x %₁₁ %₆)
    13  (call core.throw %₁₂)
    14  (= slot₈/#kwtmp# %₆)
    15  (goto label₁₇)
    16  (= slot₈/#kwtmp# 'a')
    17  slot₈/#kwtmp#
    18  (call core.isdefined slot₂/kws :y)
    19  (gotoifnot %₁₈ label₃₀)
    20  (call core.getfield slot₂/kws :y)
    21  TestMod.Bool
    22  (call core.isa %₂₀ %₂₁)
    23  (gotoifnot %₂₂ label₂₅)
    24  (goto label₂₈)
    25  TestMod.Bool
    26  (new core.TypeError :keyword argument :y %₂₅ %₂₀)
    27  (call core.throw %₂₆)
    28  (= slot₈/#kwtmp# %₂₀)
    29  (goto label₃₁)
    30  (= slot₈/#kwtmp# true)
    31  slot₈/#kwtmp#
    32  (call top.keys slot₂/kws)
    33  (call core.tuple :x :y)
    34  (call top.diff_names %₃₂ %₃₃)
    35  (call top.isempty %₃₄)
    36  (gotoifnot %₃₅ label₃₈)
    37  (goto label₃₉)
    38  (call top.kwerr slot₂/kws slot₃/#self# slot₄/a slot₅/b)
    39  TestMod.#f_kw_simple#kw_body#1
    40  (call %₃₉ %₁₇ %₃₁ slot₃/#self# slot₄/a slot₅/b)
    41  (return %₄₀)
75  latestworld
76  TestMod.f_kw_simple
77  (return %₇₆)

########################################
# FIXME: Error: Duplicate keyword placeholder name
# underscore kwargs apart from `_...` are probably not intended to work anyway
function f_kw_placeholders(; _=1, _=2); end
#---------------------
1   (method TestMod.#kw_body#f_kw_placeholders#0)
2   latestworld
3   (method TestMod.f_kw_placeholders)
4   latestworld
5   TestMod.#kw_body#f_kw_placeholders#0
6   (call core.TypeEqOf %₅)
7   TestMod.f_kw_placeholders
8   (call core.TypeEqOf %₇)
9   (call core.svec %₆ core.Any core.Any %₈)
10  (call core.svec)
11  SourceLocation::1:10
12  (call core.svec %₉ %₁₀ %₁₁)
13  --- method TestMod.#kw_body#f_kw_placeholders#0 %₁₂
    slots: [slot₁/#kw_body#f_kw_placeholders#0(!read) slot₂/#unused#(!read) slot₃/#unused#(!read) slot₄/#self#(!read)]
    1   (meta :nkw 2)
    2   (return core.nothing)
14  latestworld
15  TestMod.f_kw_placeholders
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆)
18  (call core.svec)
19  SourceLocation::1:10
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  --- method TestMod.f_kw_placeholders %₂₀
    slots: [slot₁/#self#]
    1   TestMod.#kw_body#f_kw_placeholders#0
    2   (call %₁ 1 2 slot₁/#self#)
    3   (return %₂)
22  latestworld
23  (call core.typeof core.kwcall)
24  TestMod.f_kw_placeholders
25  (call core.TypeEqOf %₂₄)
26  (call core.svec %₂₃ core.NamedTuple %₂₅)
27  (call core.svec)
28  SourceLocation::1:10
29  (call core.svec %₂₆ %₂₇ %₂₈)
30  --- method TestMod.f_kw_placeholders %₂₉
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/kwtmp]
    1   (newvar slot₄/kwtmp)
    2   (call core.isdefined slot₂/kws :_)
    3   (gotoifnot %₂ label₆)
    4   (= slot₄/kwtmp (call core.getfield slot₂/kws :_))
    5   (goto label₇)
    6   (= slot₄/kwtmp 1)
    7   slot₄/kwtmp
    8   (call core.isdefined slot₂/kws :_)
    9   (gotoifnot %₈ label₁₂)
    10  (= slot₄/kwtmp (call core.getfield slot₂/kws :_))
    11  (goto label₁₃)
    12  (= slot₄/kwtmp 2)
    13  slot₄/kwtmp
    14  (call top.keys slot₂/kws)
    15  (call core.tuple :_ :_)
    16  (call top.diff_names %₁₄ %₁₅)
    17  (call top.isempty %₁₆)
    18  (gotoifnot %₁₇ label₂₀)
    19  (goto label₂₁)
    20  (call top.kwerr slot₂/kws slot₃/#self#)
    21  TestMod.#kw_body#f_kw_placeholders#0
    22  (call %₂₁ %₇ %₁₃ slot₃/#self#)
    23  (return %₂₂)
31  latestworld
32  TestMod.f_kw_placeholders
33  (return %₃₂)

########################################
# Keyword slurping - simple forwarding of all kws
function f_kw_slurp_simple(; all_kws...)
    all_kws
end
#---------------------
1   (call core.define_method TestMod :#f_kw_slurp_simple#kw_body#2)
2   latestworld
3   (call core.define_method TestMod :f_kw_slurp_simple)
4   latestworld
5   TestMod.#f_kw_slurp_simple#kw_body#2
6   (call core.TypeEqOf %₅)
7   (call top.pairs core.NamedTuple)
8   TestMod.f_kw_slurp_simple
9   (call core.TypeEqOf %₈)
10  (call core.svec %₆ %₇ %₉)
11  (call core.svec)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.#f_kw_slurp_simple#kw_body#2 %₁₃
    --- code_info
    slots: [slot₁/#f_kw_slurp_simple#kw_body#2(!read) slot₂/all_kws slot₃/#self#(!read)]
    1   (meta :nkw 1)
    2   slot₂/all_kws
    3   (return %₂)
15  latestworld
16  TestMod.f_kw_slurp_simple
17  (call core.TypeEqOf %₁₆)
18  (call core.svec %₁₇)
19  (call core.svec)
20  SourceLocation:1
21  (call core.svec %₁₈ %₁₉ %₂₀)
22  (call core.define_method TestMod TestMod.f_kw_slurp_simple %₂₁
    --- code_info
    slots: [slot₁/#self#]
    1   TestMod.#f_kw_slurp_simple#kw_body#2
    2   (call core.NamedTuple)
    3   (call top.pairs %₂)
    4   (call %₁ %₃ slot₁/#self#)
    5   (return %₄)
23  latestworld
24  (call core.typeof core.kwcall)
25  TestMod.f_kw_slurp_simple
26  (call core.TypeEqOf %₂₅)
27  (call core.svec %₂₄ core.NamedTuple %₂₆)
28  (call core.svec)
29  SourceLocation:1
30  (call core.svec %₂₇ %₂₈ %₂₉)
31  (call core.define_method TestMod TestMod.f_kw_slurp_simple %₃₀
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/all_kws...(single_assign)]
    1   (= slot₄/all_kws... (call top.pairs slot₂/kws))
    2   TestMod.#f_kw_slurp_simple#kw_body#2
    3   (call %₂ slot₄/all_kws... slot₃/#self#)
    4   (return %₃)
32  latestworld
33  TestMod.f_kw_slurp_simple
34  (return %₃₃)

########################################
# Keyword slurping
function f_kw_slurp(; x=x_default, non_x_kws...)
    all_kws
end
#---------------------
1   (call core.define_method TestMod :#f_kw_slurp#kw_body#3)
2   latestworld
3   (call core.define_method TestMod :f_kw_slurp)
4   latestworld
5   TestMod.#f_kw_slurp#kw_body#3
6   (call core.TypeEqOf %₅)
7   (call top.pairs core.NamedTuple)
8   TestMod.f_kw_slurp
9   (call core.TypeEqOf %₈)
10  (call core.svec %₆ core.Any %₇ %₉)
11  (call core.svec)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.#f_kw_slurp#kw_body#3 %₁₃
    --- code_info
    slots: [slot₁/#f_kw_slurp#kw_body#3(!read) slot₂/x(!read) slot₃/non_x_kws(!read) slot₄/#self#(!read)]
    1   (meta :nkw 2)
    2   TestMod.all_kws
    3   (return %₂)
15  latestworld
16  TestMod.f_kw_slurp
17  (call core.TypeEqOf %₁₆)
18  (call core.svec %₁₇)
19  (call core.svec)
20  SourceLocation:1
21  (call core.svec %₁₈ %₁₉ %₂₀)
22  (call core.define_method TestMod TestMod.f_kw_slurp %₂₁
    --- code_info
    slots: [slot₁/#self#]
    1   TestMod.#f_kw_slurp#kw_body#3
    2   TestMod.x_default
    3   (call core.NamedTuple)
    4   (call top.pairs %₃)
    5   (call %₁ %₂ %₄ slot₁/#self#)
    6   (return %₅)
23  latestworld
24  (call core.typeof core.kwcall)
25  TestMod.f_kw_slurp
26  (call core.TypeEqOf %₂₅)
27  (call core.svec %₂₄ core.NamedTuple %₂₆)
28  (call core.svec)
29  SourceLocation:1
30  (call core.svec %₂₇ %₂₈ %₂₉)
31  (call core.define_method TestMod TestMod.f_kw_slurp %₃₀
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/x(!read) slot₅/#kwtmp# slot₆/non_x_kws...(single_assign)]
    1   (newvar slot₄/x)
    2   (newvar slot₅/#kwtmp#)
    3   (call core.isdefined slot₂/kws :x)
    4   (gotoifnot %₃ label₇)
    5   (= slot₅/#kwtmp# (call core.getfield slot₂/kws :x))
    6   (goto label₉)
    7   TestMod.x_default
    8   (= slot₅/#kwtmp# %₇)
    9   slot₅/#kwtmp#
    10  (call core.tuple :x)
    11  (call core.apply_type core.NamedTuple %₁₀)
    12  (call top.structdiff slot₂/kws %₁₁)
    13  (= slot₆/non_x_kws... (call top.pairs %₁₂))
    14  TestMod.#f_kw_slurp#kw_body#3
    15  (call %₁₄ %₉ slot₆/non_x_kws... slot₃/#self#)
    16  (return %₁₅)
32  latestworld
33  TestMod.f_kw_slurp
34  (return %₃₃)

########################################
# Keyword slurping with defaults depending on keyword names
# This tests the case where use_ssa_kw_temps=false because a keyword default
# depends on another keyword name. The slurp argument should not be included
# in kw_val_vars to avoid creating an unwanted global binding.
function f_kw_slurp_dep(; a=1, b=a, kws...)
    (a, b, kws)
end
#---------------------
1   (call core.define_method TestMod :#f_kw_slurp_dep#kw_body#4)
2   latestworld
3   (call core.define_method TestMod :f_kw_slurp_dep)
4   latestworld
5   TestMod.#f_kw_slurp_dep#kw_body#4
6   (call core.TypeEqOf %₅)
7   (call top.pairs core.NamedTuple)
8   TestMod.f_kw_slurp_dep
9   (call core.TypeEqOf %₈)
10  (call core.svec %₆ core.Any core.Any %₇ %₉)
11  (call core.svec)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.#f_kw_slurp_dep#kw_body#4 %₁₃
    --- code_info
    slots: [slot₁/#f_kw_slurp_dep#kw_body#4(!read) slot₂/a slot₃/b slot₄/kws slot₅/#self#(!read)]
    1   (meta :nkw 3)
    2   (call core.tuple slot₂/a slot₃/b slot₄/kws)
    3   (return %₂)
15  latestworld
16  TestMod.f_kw_slurp_dep
17  (call core.TypeEqOf %₁₆)
18  (call core.svec %₁₇)
19  (call core.svec)
20  SourceLocation:1
21  (call core.svec %₁₈ %₁₉ %₂₀)
22  (call core.define_method TestMod TestMod.f_kw_slurp_dep %₂₁
    --- code_info
    slots: [slot₁/#self# slot₂/a(single_assign) slot₃/b(single_assign)]
    1   1
    2   (= slot₂/a %₁)
    3   slot₂/a
    4   (= slot₃/b %₃)
    5   TestMod.#f_kw_slurp_dep#kw_body#4
    6   (call core.NamedTuple)
    7   (call top.pairs %₆)
    8   (call %₅ slot₂/a slot₃/b %₇ slot₁/#self#)
    9   (return %₈)
23  latestworld
24  (call core.typeof core.kwcall)
25  TestMod.f_kw_slurp_dep
26  (call core.TypeEqOf %₂₅)
27  (call core.svec %₂₄ core.NamedTuple %₂₆)
28  (call core.svec)
29  SourceLocation:1
30  (call core.svec %₂₇ %₂₈ %₂₉)
31  (call core.define_method TestMod TestMod.f_kw_slurp_dep %₃₀
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/#kwtmp# slot₅/a(single_assign) slot₆/b(single_assign) slot₇/kws...(single_assign)]
    1   (newvar slot₄/#kwtmp#)
    2   (call core.isdefined slot₂/kws :a)
    3   (gotoifnot %₂ label₆)
    4   (= slot₄/#kwtmp# (call core.getfield slot₂/kws :a))
    5   (goto label₇)
    6   (= slot₄/#kwtmp# 1)
    7   slot₄/#kwtmp#
    8   (= slot₅/a %₇)
    9   (call core.isdefined slot₂/kws :b)
    10  (gotoifnot %₉ label₁₃)
    11  (= slot₄/#kwtmp# (call core.getfield slot₂/kws :b))
    12  (goto label₁₅)
    13  slot₅/a
    14  (= slot₄/#kwtmp# %₁₃)
    15  slot₄/#kwtmp#
    16  (= slot₆/b %₁₅)
    17  (call core.tuple :a :b)
    18  (call core.apply_type core.NamedTuple %₁₇)
    19  (call top.structdiff slot₂/kws %₁₈)
    20  (= slot₇/kws... (call top.pairs %₁₉))
    21  TestMod.#f_kw_slurp_dep#kw_body#4
    22  (call %₂₁ slot₅/a slot₆/b slot₇/kws... slot₃/#self#)
    23  (return %₂₂)
32  latestworld
33  TestMod.f_kw_slurp_dep
34  (return %₃₃)

########################################
# Static parameters used in keywords, with and without the static parameter
# being present in positional argument types.
#
# Here the wrong type for `b` will get a `TypeError` but `A` will need to rely
# on a MethodError.
function f_kw_sparams(x::X; a::A=a_def, b::X=b_def) where {X,A}
    (X,A)
end
#---------------------
1   (call core.define_method TestMod :#f_kw_sparams#kw_body#5)
2   latestworld
3   (call core.define_method TestMod :f_kw_sparams)
4   latestworld
5   (call core.TypeVar :X)
6   (call core.TypeVar :A)
7   TestMod.#f_kw_sparams#kw_body#5
8   (call core.TypeEqOf %₇)
9   TestMod.f_kw_sparams
10  (call core.TypeEqOf %₉)
11  (call core.svec %₈ %₆ %₅ %₁₀ %₅)
12  (call core.svec %₅ %₆)
13  SourceLocation:1
14  (call core.svec %₁₁ %₁₂ %₁₃)
15  (call core.define_method TestMod TestMod.#f_kw_sparams#kw_body#5 %₁₄
    --- code_info
    slots: [slot₁/#f_kw_sparams#kw_body#5(!read) slot₂/a(!read) slot₃/b(!read) slot₄/#self#(!read) slot₅/x(!read)]
    1   (meta :nkw 2)
    2   static_parameter₁
    3   static_parameter₂
    4   (call core.tuple %₂ %₃)
    5   (return %₄)
16  latestworld
17  (call core.TypeVar :X)
18  TestMod.f_kw_sparams
19  (call core.TypeEqOf %₁₈)
20  (call core.svec %₁₉ %₁₇)
21  (call core.svec %₁₇)
22  SourceLocation:1
23  (call core.svec %₂₀ %₂₁ %₂₂)
24  (call core.define_method TestMod TestMod.f_kw_sparams %₂₃
    --- code_info
    slots: [slot₁/#self# slot₂/x]
    1   TestMod.#f_kw_sparams#kw_body#5
    2   TestMod.a_def
    3   TestMod.b_def
    4   (call %₁ %₂ %₃ slot₁/#self# slot₂/x)
    5   (return %₄)
25  latestworld
26  (call core.TypeVar :X)
27  (call core.typeof core.kwcall)
28  TestMod.f_kw_sparams
29  (call core.TypeEqOf %₂₈)
30  (call core.svec %₂₇ core.NamedTuple %₂₉ %₂₆)
31  (call core.svec %₂₆)
32  SourceLocation:1
33  (call core.svec %₃₀ %₃₁ %₃₂)
34  (call core.define_method TestMod TestMod.f_kw_sparams %₃₃
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/x slot₅/a(!read) slot₆/b(!read) slot₇/#kwtmp#]
    1   (newvar slot₅/a)
    2   (newvar slot₆/b)
    3   (newvar slot₇/#kwtmp#)
    4   (call core.isdefined slot₂/kws :a)
    5   (gotoifnot %₄ label₈)
    6   (= slot₇/#kwtmp# (call core.getfield slot₂/kws :a))
    7   (goto label₁₀)
    8   TestMod.a_def
    9   (= slot₇/#kwtmp# %₈)
    10  slot₇/#kwtmp#
    11  (call core.isdefined slot₂/kws :b)
    12  (gotoifnot %₁₁ label₂₃)
    13  (call core.getfield slot₂/kws :b)
    14  static_parameter₁
    15  (call core.isa %₁₃ %₁₄)
    16  (gotoifnot %₁₅ label₁₈)
    17  (goto label₂₁)
    18  static_parameter₁
    19  (new core.TypeError :keyword argument :b %₁₈ %₁₃)
    20  (call core.throw %₁₉)
    21  (= slot₇/#kwtmp# %₁₃)
    22  (goto label₂₅)
    23  TestMod.b_def
    24  (= slot₇/#kwtmp# %₂₃)
    25  slot₇/#kwtmp#
    26  (call top.keys slot₂/kws)
    27  (call core.tuple :a :b)
    28  (call top.diff_names %₂₆ %₂₇)
    29  (call top.isempty %₂₈)
    30  (gotoifnot %₂₉ label₃₂)
    31  (goto label₃₃)
    32  (call top.kwerr slot₂/kws slot₃/#self# slot₄/x)
    33  TestMod.#f_kw_sparams#kw_body#5
    34  (call %₃₃ %₁₀ %₂₅ slot₃/#self# slot₄/x)
    35  (return %₃₄)
35  latestworld
36  TestMod.f_kw_sparams
37  (return %₃₆)

########################################
# Keyword @nospecialize
function f_kw_slurp(a,;kw1,kw2=2,restkw...)
    @nospecialize
end
#---------------------
1   (call core.define_method TestMod :#f_kw_slurp#kw_body#6)
2   latestworld
3   (call core.define_method TestMod :f_kw_slurp)
4   latestworld
5   TestMod.#f_kw_slurp#kw_body#6
6   (call core.TypeEqOf %₅)
7   (call top.pairs core.NamedTuple)
8   TestMod.f_kw_slurp
9   (call core.TypeEqOf %₈)
10  (call core.svec %₆ core.Any core.Any %₇ %₉ core.Any)
11  (call core.svec)
12  SourceLocation:1
13  (call core.svec %₁₀ %₁₁ %₁₂)
14  (call core.define_method TestMod TestMod.#f_kw_slurp#kw_body#6 %₁₃
    --- code_info
    slots: [slot₁/#f_kw_slurp#kw_body#6(!read) slot₂/kw1(!read) slot₃/kw2(!read) slot₄/restkw(!read) slot₅/#self#(!read) slot₆/a(!read)]
    1   (meta :nkw 3)
    2   (meta :nospecialize)
    3   (return core.nothing)
15  latestworld
16  TestMod.f_kw_slurp
17  (call core.TypeEqOf %₁₆)
18  (call core.svec %₁₇ core.Any)
19  (call core.svec)
20  SourceLocation:1
21  (call core.svec %₁₈ %₁₉ %₂₀)
22  (call core.define_method TestMod TestMod.f_kw_slurp %₂₁
    --- code_info
    slots: [slot₁/#self# slot₂/a]
    1   (meta :nospecialize)
    2   TestMod.#f_kw_slurp#kw_body#6
    3   (call core.UndefKeywordError :kw1)
    4   (call core.throw %₃)
    5   (call core.NamedTuple)
    6   (call top.pairs %₅)
    7   (call %₂ %₄ 2 %₆ slot₁/#self# slot₂/a)
    8   (return %₇)
23  latestworld
24  (call core.typeof core.kwcall)
25  TestMod.f_kw_slurp
26  (call core.TypeEqOf %₂₅)
27  (call core.svec %₂₄ core.NamedTuple %₂₆ core.Any)
28  (call core.svec)
29  SourceLocation:1
30  (call core.svec %₂₇ %₂₈ %₂₉)
31  (call core.define_method TestMod TestMod.f_kw_slurp %₃₀
    --- code_info
    slots: [slot₁/#unused#(!read) slot₂/kws slot₃/#self# slot₄/a slot₅/kw1(!read) slot₆/kw2(!read) slot₇/#kwtmp# slot₈/restkw...(single_assign)]
    1   (newvar slot₅/kw1)
    2   (newvar slot₆/kw2)
    3   (newvar slot₇/#kwtmp#)
    4   (meta :nospecialize)
    5   (call core.isdefined slot₂/kws :kw1)
    6   (gotoifnot %₅ label₉)
    7   (= slot₇/#kwtmp# (call core.getfield slot₂/kws :kw1))
    8   (goto label₁₁)
    9   (call core.UndefKeywordError :kw1)
    10  (= slot₇/#kwtmp# (call core.throw %₉))
    11  slot₇/#kwtmp#
    12  (call core.isdefined slot₂/kws :kw2)
    13  (gotoifnot %₁₂ label₁₆)
    14  (= slot₇/#kwtmp# (call core.getfield slot₂/kws :kw2))
    15  (goto label₁₇)
    16  (= slot₇/#kwtmp# 2)
    17  slot₇/#kwtmp#
    18  (call core.tuple :kw1 :kw2)
    19  (call core.apply_type core.NamedTuple %₁₈)
    20  (call top.structdiff slot₂/kws %₁₉)
    21  (= slot₈/restkw... (call top.pairs %₂₀))
    22  TestMod.#f_kw_slurp#kw_body#6
    23  (call %₂₂ %₁₁ %₁₇ slot₈/restkw... slot₃/#self# slot₄/a)
    24  (return %₂₃)
32  latestworld
33  TestMod.f_kw_slurp
34  (return %₃₃)

########################################
# Error: argument unpacking in keywords
function f_kw_destruct(; (x,y)=10)
end
#---------------------
syntax: expected identifier or `identifier::type`
@ :1
function f_kw_destruct(; (x,y)=10)
#                        └───┘
end

########################################
# Error: keyword slurping combined with a default
function f_kw_slurp_default(; kws...=def)
end
#---------------------
syntax: expected identifier or `identifier::type`
@ :1
function f_kw_slurp_default(; kws...=def)
#                             └────┘
end

########################################
# Error: keyword slurping combined with type
function f_kw_slurp_type(; kws::T...)
end
#---------------------
syntax: keyword parameter with `...` may not be given a type
@ :1
function f_kw_slurp_type(; kws::T...)
#                          └────┘
end

########################################
# Error: keyword slurping on non-final argument
function f_kw_slurp_not_last(; kws..., x=1)
end
#---------------------
syntax: `...` may only be used for the final keyword parameter
@ :1
function f_kw_slurp_not_last(; kws..., x=1)
#                              └────┘
end

########################################
# Error: if-generated without else
function foo()
    if @generated
        1
    end
end
#---------------------
syntax: if-generated requires both true and false cases
@ :2
function foo()
#   ┌────────────
    if @generated
        1
    end
#─────┘
end

########################################
# Error: if-generated outside of a function
if @generated
    1
else
    2
end
#---------------------
syntax: `@generated` can only be used as an `if` condition inside a function
@ :1
if @generated
#  └────────┘
    1
else

########################################
# Error: `@generated()` as a value
function foo()
    x = @generated()
    x
end
#---------------------
syntax: `@generated` can only be used as an `if` condition inside a function
@ :2
function foo()
    x = @generated()
#       └──────────┘
    x
end

########################################
# Error: `@generated` as an `elseif` condition
function foo(x)
    if x
        1
    elseif @generated
        2
    else
        3
    end
end
#---------------------
syntax: `@generated` can only be used as an `if` condition inside a function
@ :4
    if x
        1
    elseif @generated
#          └────────┘
        2
    else

########################################
# Fully generated function
@generated function f_only_generated(x, y)
    generator_code(x,y)
end
#---------------------
1   (call core.define_method TestMod :f_only_generated)
2   latestworld
3   (call core.declare_global TestMod :#f_only_generated@generator##0 false)
4   latestworld
5   (call core.define_method TestMod :#f_only_generated@generator##0)
6   latestworld
7   TestMod.#f_only_generated@generator##0
8   (call core.TypeEqOf %₇)
9   (call core.svec %₈ SyntaxContext core.Any core.Any core.Any)
10  (call core.svec)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod TestMod.#f_only_generated@generator##0 %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/__context__(!read) slot₃/#self#(nospecialize,!read) slot₄/x(nospecialize) slot₅/y(nospecialize)]
    1   (meta :nospecialize slot₃/#self# slot₄/x slot₅/y)
    2   TestMod.generator_code
    3   (call %₂ slot₄/x slot₅/y)
    4   (call JuliaLowering.generated_assert_syntax %₃)
    5   (call core.svec %₄)
    6   (call core.svec %₅)
    7   (call JuliaLowering.interpolate_syntax (syntaxinert (block (syntaxunquote (call JuliaLowering.generated_assert_syntax (block (call generator_code x y)))))) %₆)
    8   (return %₇)
14  latestworld
15  TestMod.f_only_generated
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_only_generated %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(!read) slot₃/y(!read)]
    1   (meta :generated (new Base.SyntaxGeneratedFunctionStub SyntaxContext(#=omitted=#) #f_only_generated@generator##0 SourceRef:1 (call core.svec :#self# :x :y) (call core.svec)))
    2   (meta :generated_only)
    3   (return core.nothing)
22  latestworld
23  TestMod.f_only_generated
24  (return %₂₃)

########################################
# Partially generated function with `if @generated`
function f_partially_generated(x, y)
    nongen_stuff = bothgen(x, y)
    if @generated
        quote
            maybe_gen_stuff = some_gen_stuff(x, y)
        end
    else
        maybe_gen_stuff = some_nongen_stuff(x, y)
    end
    (nongen_stuff, maybe_gen_stuff)
end
#---------------------
1   (call core.define_method TestMod :f_partially_generated)
2   latestworld
3   (call core.declare_global TestMod :#f_partially_generated@generator##0 false)
4   latestworld
5   (call core.define_method TestMod :#f_partially_generated@generator##0)
6   latestworld
7   TestMod.#f_partially_generated@generator##0
8   (call core.TypeEqOf %₇)
9   (call core.svec %₈ SyntaxContext core.Any core.Any core.Any)
10  (call core.svec)
11  SourceLocation:1
12  (call core.svec %₉ %₁₀ %₁₁)
13  (call core.define_method TestMod TestMod.#f_partially_generated@generator##0 %₁₂
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/__context__(!read) slot₃/#self#(nospecialize,!read) slot₄/x(nospecialize,!read) slot₅/y(nospecialize,!read)]
    1   (meta :nospecialize slot₃/#self# slot₄/x slot₅/y)
    2   (copyast (inert (block (= maybe_gen_stuff (call some_gen_stuff x y)))))
    3   (call JuliaLowering.generated_assert_syntax %₂)
    4   (call core.svec %₃)
    5   (call core.svec %₄)
    6   (call JuliaLowering.interpolate_syntax (syntaxinert (block (= nongen_stuff (call bothgen x y)) (syntaxunquote (call JuliaLowering.generated_assert_syntax (block (copyast (inert (block (= maybe_gen_stuff (call some_gen_stuff x y)))))))) (tuple nongen_stuff maybe_gen_stuff))) %₅)
    7   (return %₆)
14  latestworld
15  TestMod.f_partially_generated
16  (call core.TypeEqOf %₁₅)
17  (call core.svec %₁₆ core.Any core.Any)
18  (call core.svec)
19  SourceLocation:1
20  (call core.svec %₁₇ %₁₈ %₁₉)
21  (call core.define_method TestMod TestMod.f_partially_generated %₂₀
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x slot₃/y slot₄/maybe_gen_stuff(single_assign) slot₅/nongen_stuff(single_assign)]
    1   (meta :generated (new Base.SyntaxGeneratedFunctionStub SyntaxContext(#=omitted=#) #f_partially_generated@generator##0 SourceRef:1 (call core.svec :#self# :x :y) (call core.svec)))
    2   TestMod.bothgen
    3   (= slot₅/nongen_stuff (call %₂ slot₂/x slot₃/y))
    4   TestMod.some_nongen_stuff
    5   (= slot₄/maybe_gen_stuff (call %₄ slot₂/x slot₃/y))
    6   (call core.tuple slot₅/nongen_stuff slot₄/maybe_gen_stuff)
    7   (return %₆)
22  latestworld
23  TestMod.f_partially_generated
24  (return %₂₃)

########################################
# Error: juxtapose-assignment
4a = 1
#---------------------
syntax: expected identifier or `identifier::type`
@ :1
4a = 1
⊔
