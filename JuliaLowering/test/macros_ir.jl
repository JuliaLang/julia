module MacroMethods
    using ..JuliaLowering
    macro some_macro()
        JuliaLowering.@legacy_quote_to_syntax quote
            some_global
        end
    end

    module ExtraMacroMethods
        using ..MacroMethods
        using ..JuliaLowering
        macro MacroMethods.some_macro(ex)
            JuliaLowering.@legacy_quote_to_syntax quote
                some_global
            end
        end
    end
end

macro strmac_str(ex, suff=nothing)
    s = "$(ex.value) from strmac"
    if !isnothing(suff)
        s = "$s with suffix $(suff.value)"
    end
    JuliaLowering.@legacy_quote_to_syntax :($s)
end

macro cmdmac_cmd(ex, suff=nothing)
    s = "$(ex.value) from cmdmac"
    if !isnothing(suff)
        s = "$s with suffix $(suff.value)"
    end
    JuliaLowering.@legacy_quote_to_syntax :($s)
end

JuliaLowering.@edition JuliaLowering.JL_OLD_EDITION macro oldstyle(a, b)
    quote
        x = "x in @oldstyle"
        ($(esc(a)), $(esc(b)), x)
    end
end

macro call_oldstyle_macro(a)
    JuliaLowering.@legacy_quote_to_syntax quote
        x = "x in call_oldstyle_macro"
        @oldstyle $a x
    end
end

macro call_oldstyle_macro_nested(a)
    JuliaLowering.@legacy_quote_to_syntax quote
        @oldstyle x [$a]
    end
end

#*******************************************************************************
########################################
# Simple macro
macro add_one(ex)
    JuliaLowering.@legacy_quote_to_syntax quote
        $ex + 1
    end
end
#---------------------
1   (call core.define_method TestMod :@add_one)
2   latestworld
3   TestMod.@add_one
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ Base.MacroContext core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.@add_one %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/__context__(!read) slot₃/ex]
    1   (call core.svec slot₃/ex)
    2   (call core.svec %₁)
    3   (call JuliaLowering.interpolate_syntax (syntaxinert (block (call + (syntaxunquote ex) 1))) %₂)
    4   (return %₃)
10  latestworld
11  TestMod.@add_one
12  (return %₁₁)

########################################
# Macro using `__context__`
macro foo(ex)
    ctx = __context__
end
#---------------------
1   (call core.define_method TestMod :@foo)
2   latestworld
3   TestMod.@foo
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ Base.MacroContext core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.@foo %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/__context__ slot₃/ex(!read) slot₄/ctx(!read,single_assign)]
    1   slot₂/__context__
    2   (= slot₄/ctx %₁)
    3   (return %₁)
10  latestworld
11  TestMod.@foo
12  (return %₁₁)

########################################
# Scope for symbols emitted by macros is the module where the method was
# defined, thus two different modules in this case, even though `@some_macro`
# belongs to the MacroMethods module.
(MacroMethods.@some_macro(), MacroMethods.@some_macro(unused))
#---------------------
1   TestMod.MacroMethods.some_global
2   TestMod.MacroMethods.ExtraMacroMethods.some_global
3   (call core.tuple %₁ %₂)
4   (return %₃)

########################################
# Error: Macro with kw args
macro mmm(a; b=2)
end
#---------------------
syntax: macros cannot accept keyword arguments
@ :1
macro mmm(a; b=2)
#         ⊔
end

########################################
# Error: Macro with `where`
macro mmm(a::T) where T
end
#---------------------
syntax: `where` not allowed in macro signatures
@ :1
macro mmm(a::T) where T
#     └───────────────┘
end

########################################
# Error: Bad macro name
macro mmm[](ex)
end
#---------------------
syntax: invalid macro name
@ :1
macro mmm[](ex)
#     └───┘
end

########################################
# Error: Bad macro name with a string in a module path
macro A."mmm"(ex)
end
#---------------------
syntax: invalid macro name
@ :1
macro A."mmm"(ex)
#       └───┘
end

########################################
# Error: Macros not allowed in local scope
let
    macro foo(ex)
    end
end
#---------------------
syntax: macro is only allowed in global scope
@ :2
let
#   ┌────────────
    macro foo(ex)
    end
#─────┘
end

########################################
# Error: Macros not allowed in local scope
function f()
    macro foo()
    end
end
#---------------------
syntax: this syntax is only allowed at top level
@ :2
function f()
#   ┌──────────
    macro foo()
    end
#─────┘
end

########################################
# Error: Macros not found
_never_exist = @m_not_exist 42
#---------------------
MacroExpansionError while expanding @m_not_exist in module Main.TestMod:
_never_exist = @m_not_exist 42
#              └──────────┘ ── Macro not found
Caused by: UndefVarError: `@m_not_exist` not defined in `Main.TestMod`
Suggestion: check for spelling errors or missing imports.

########################################
# Error: Syntax downgrade failure through old macro
let x = "x in outer scope"
    @call_oldstyle_macro x
end
#---------------------
syntax: failed to downgrade `Syntax` to bare expression for edition-1.14 macro.  This macro expects `Expr`, but the `Syntax` provided to it contains enhanced hygiene information.  To fix this, do one of the following:
- Remove or overwrite the existing context (if this can be done correctly)
- Upgrade the old macro to accept Syntax so conversion isn't needed

@ string:46
    JuliaLowering.@legacy_quote_to_syntax quote
        x = "x in call_oldstyle_macro"
        @oldstyle $a x
#       └───────┘ ── this macrocall expects `Expr`
    end
end

@ :2
let x = "x in outer scope"
    @call_oldstyle_macro x
#                        ╙ ── this `Syntax` contains hygiene information
end

########################################
# Error: Syntax downgrade failure through old macro, nested
let y = "y in outer scope"
    @call_oldstyle_macro_nested y
end
#---------------------
syntax: failed to downgrade `Syntax` to bare expression for edition-1.14 macro.  This macro expects `Expr`, but the `Syntax` provided to it contains enhanced hygiene information.  To fix this, do one of the following:
- Remove or overwrite the existing context (if this can be done correctly)
- Upgrade the old macro to accept Syntax so conversion isn't needed

@ string:52
macro call_oldstyle_macro_nested(a)
    JuliaLowering.@legacy_quote_to_syntax quote
        @oldstyle x [$a]
#       └───────┘ ── this macrocall expects `Expr`
    end
end

@ string:52
macro call_oldstyle_macro_nested(a)
    JuliaLowering.@legacy_quote_to_syntax quote
        @oldstyle x [$a]
#                   └──┘ ── this macrocall argument couldn't be downgraded
    end
end

@ :2
let y = "y in outer scope"
    @call_oldstyle_macro_nested y
#                               ╙ ── this `Syntax` contains hygiene information
end

########################################
# Simple cmdstring
`echo 1`
#---------------------
1   Base.cmd_gen
2   (call core.tuple "echo")
3   (call core.tuple "1")
4   (call core.tuple %₂ %₃)
5   (call %₁ %₄)
6   (return %₅)

########################################
# Simple string macro
strmac"hello"
#---------------------
1   (return "hello from strmac")

########################################
# String macro with suffix
strmac"hello"blah
#---------------------
1   (return "hello from strmac with suffix blah")

########################################
# Simple cmd macro
cmdmac`hello`
#---------------------
1   (return "hello from cmdmac")

########################################
# Cmd macro with suffix
cmdmac`hello`12345
#---------------------
1   (return "hello from cmdmac with suffix 12345")

########################################
# @nospecialize at top-level
@nospecialize
#---------------------
1   (meta :nospecialize)
2   (return core.nothing)

########################################
# @nospecialize (zero args)
function foo(a)
    @nospecialize
end
#---------------------
1   (call core.define_method TestMod :foo)
2   latestworld
3   TestMod.foo
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.foo %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/a(!read)]
    1   (meta :nospecialize)
    2   (return core.nothing)
10  latestworld
11  TestMod.foo
12  (return %₁₁)

########################################
# @nospecialize (single arg in body)
function foo(a, b)
    @nospecialize a
    a + b
end
#---------------------
1   (call core.define_method TestMod :foo)
2   latestworld
3   TestMod.foo
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.foo %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/a(nospecialize) slot₃/b]
    1   (meta :nospecialize slot₂/a)
    2   TestMod.+
    3   (call %₂ slot₂/a slot₃/b)
    4   (return %₃)
10  latestworld
11  TestMod.foo
12  (return %₁₁)

########################################
# @nospecialize (multi-arg in body)
function foo(x, y, z)
    @nospecialize x z
    x + y + z
end
#---------------------
1   (call core.define_method TestMod :foo)
2   latestworld
3   TestMod.foo
4   (call core.TypeEqOf %₃)
5   (call core.svec %₄ core.Any core.Any core.Any)
6   (call core.svec)
7   SourceLocation:1
8   (call core.svec %₅ %₆ %₇)
9   (call core.define_method TestMod TestMod.foo %₈
    --- code_info
    slots: [slot₁/#self#(!read) slot₂/x(nospecialize) slot₃/y slot₄/z(nospecialize)]
    1   (meta :nospecialize slot₂/x slot₄/z)
    2   TestMod.+
    3   (call %₂ slot₂/x slot₃/y slot₄/z)
    4   (return %₃)
10  latestworld
11  TestMod.foo
12  (return %₁₁)

########################################
# Error: thisfunction disallowed in comprehension/generator
[@__FUNCTION__() for x in 1:2]
#---------------------
syntax: current function not defined in comprehension or generator
@ :1
[@__FUNCTION__() for x in 1:2]
#└─────────────┘

########################################
# Error: thisfunction disallowed in comprehension/generator
f(@__FUNCTION__() for x in 1:2)
#---------------------
syntax: current function not defined in comprehension or generator
@ :1
f(@__FUNCTION__() for x in 1:2)
# └─────────────┘

########################################
# Error: thisfunction disallowed outside of function
let
    @__FUNCTION__()
end
#---------------------
syntax: @__FUNCTION__ can only be used inside a function
@ :2
let
    @__FUNCTION__()
#   └─────────────┘
end

########################################
# @overlay lowering
Base.Experimental.@overlay mt f() = 1
#---------------------
1   TestMod.f
2   (call core.TypeEqOf %₁)
3   (call core.svec %₂)
4   (call core.svec)
5   SourceLocation:1
6   (call core.svec %₃ %₄ %₅)
7   (call core.define_method TestMod TestMod.mt %₆
    --- code_info
    slots: [slot₁/#self#(!read)]
    1   (return 1)
8   latestworld
9   (return %₇)
