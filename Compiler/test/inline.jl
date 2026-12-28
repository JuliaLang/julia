# This file is a part of Julia. License is MIT: https://julialang.org/license

module inline_tests

using Test
using Base.Meta
using Core: ReturnNode

include("setup_Compiler.jl")
include("irutils.jl")
include("newinterp.jl")

# Inlined IR drops coverage effects when the process does not instrument the
# inlinee. Code from file `:none` in this user module is instrumented by the
# `user` and `all` scopes, never by `@path`.
coverage_instrumented = Base.JLOptions().code_coverage in (1, 2)
coverage_strip_callee() = nothing
let mi = Base.method_instance(coverage_strip_callee, ()),
    src = make_codeinfo(Any[Expr(:code_coverage_effect), ReturnNode(nothing)];
                        ssavaluetypes=Any[Nothing, Nothing],
                        slottypes=Any[typeof(coverage_strip_callee)], slotnames=[:self])
    ir, _, _ = Compiler.retrieve_ir_for_inlining(mi, src, true)
    @test Compiler.should_insert_coverage(@__MODULE__, src.debuginfo) == coverage_instrumented
    @test any(stmt -> isexpr(stmt, :code_coverage_effect), ir.stmts.stmt) == coverage_instrumented
    @test isexpr(src.code[1], :code_coverage_effect)
end

# Hit mode omits the inlining entry marker when the inlinee carries its own
# markers; count mode always inserts it. The rule only applies when the process
# instruments the callee.
coverage_entry_callee() = nothing
if coverage_instrumented
    let mi = Base.method_instance(coverage_entry_callee, ())
        for has_marker in (false, true)
            code = has_marker ? Any[Expr(:code_coverage_effect), ReturnNode(nothing)] :
                                Any[ReturnNode(nothing)]
            src = make_codeinfo(code; ssavaluetypes=Any[Nothing for _ in code],
                                slottypes=Any[typeof(coverage_entry_callee)], slotnames=[:self])
            callee_ir, spec_info, di = Compiler.retrieve_ir_for_inlining(mi, src, true)
            @test any(stmt -> isexpr(stmt, :code_coverage_effect), callee_ir.stmts.stmt) == has_marker
            ir = make_ircode(Any[ReturnNode(nothing)])
            Compiler.ir_prepare_inlining!(Compiler.InsertBefore(ir, SSAValue(1)), ir, callee_ir,
                                          spec_info, di, mi, (Int32(1), Int32(0), Int32(0)), Any[])
            inserted = any(stmt -> isexpr(stmt, :code_coverage_effect), ir.new_nodes.stmts.stmt)
            @test inserted == (!has_marker || Base.JLOptions().code_coverage_mode != 0)
        end
    end
end

"""
Helper to walk the AST and call a function on every node.
"""
function walk(func, expr)
    func(expr)
    if isa(expr, Expr)
        func(expr.head)
        for o in expr.args
            walk(func, o)
        end
    end
end

"""
Helper to test that every slot is in range after inlining.
"""
function test_inlined_symbols(func, argtypes)
    src, rettype = code_typed(func, argtypes)[1]
    nl = length(src.slotnames)
    ast = Expr(:block)
    ast.args = src.code
    walk(ast) do e
        if isa(e, Core.SlotNumber)
            @test 1 <= e.id <= nl
        end
        if isa(e, Core.NewvarNode)
            @test 1 <= e.slot.id <= nl
        end
    end
end

# Test case 1:
# Make sure that all symbols are properly escaped after inlining
# https://github.com/JuliaLang/julia/issues/12620
@inline function test_inner(count)
    x = 1
    i = 0
    while i <= count
        y = x
        x = x + y
        i += 1
    end
end
function test_outer(a)
    test_inner(a)
end
test_inlined_symbols(test_outer, Tuple{Int64})

# Test case 2:
# Make sure that an error is thrown for the undeclared
# y in the else branch.
# https://github.com/JuliaLang/julia/issues/12620
@inline function foo_inl(x)
    if x
        y = 2
    else
        return y
    end
end
function bar12620()
    for i = 1:3
        foo_inl(i==1)
    end
end
@test_throws UndefVarError(:y, :local) bar12620()

# issue #16165
@inline f16165(x) = (x = UInt(x) + 1)
g16165(x) = f16165(x)
@test g16165(1) === (UInt(1) + 1)

# issue #18948
f18948() = (local bar::Int64; bar=1.5)
g18948() = (local bar::Int32; bar=0x80000000)
@test_throws InexactError f18948()
@test_throws InexactError g18948()

# issue #21074
struct s21074
    x::Tuple{Int, Int}
end
@inline Base.getindex(v::s21074, i::Integer) = v.x[i]
@eval f21074() = $(s21074((1,2))).x[1]
let (src, _) = code_typed(f21074, ())[1]
    @test src.code[end] == ReturnNode(1)
end
@eval g21074() = $(s21074((1,2)))[1]
let (src, _) = code_typed(g21074, ())[1]
    @test src.code[end] == ReturnNode(1)
end

# issue #21311
counter21311 = Ref(0)
@noinline function update21311!(x)
    counter21311[] += 1
    x[] = counter21311[]
    return x
end
@noinline map21311(t::Tuple{Any}) = (update21311!(t[1]),)
@inline map21311(t::Tuple) = (update21311!(t[1]), map21311(Base.tail(t))...)
function read21311()
    xs = Ref(1), Ref(1)
    map21311(xs)
    return xs[1]
end
let a = read21311()
    @test a[] == 1
end

# issue #29083
f29083(;μ,σ) = μ + σ*randn()
g29083() = f29083(μ=2.0,σ=0.1)
let c = code_typed(g29083, ())[1][1].code
    # make sure no call to kwfunc remains
    @test !any(e->(isa(e,Expr) && (e.head === :invoke && e.args[1].def.def.name === :kwfunc)), c)
end

@testset "issue #19122: [no]inline of short func. def. with return type annotation" begin
    exf19122 = @macroexpand(@inline f19122()::Bool = true)
    exg19122 = @macroexpand(@noinline g19122()::Bool = true)
    @test exf19122.args[2].args[1].args[1] === :inline
    @test exg19122.args[2].args[1].args[1] === :noinline

    @inline f19122()::Bool = true
    @noinline g19122()::Bool = true
    @test f19122()
    @test g19122()
end

@testset "issue #27403: getindex is inlined with Union{Int,Missing}" begin
    function sum27403(X::AbstractArray)
        s = zero(eltype(X)) + zero(eltype(X))
        for x in X
            if !ismissing(x)
                s += x
            end
        end
        s
    end

    (src, _) = only(code_typed(sum27403, Tuple{Vector{Int}}))
    @test !any(src.code) do x
        isexpr(x, :invoke) && !(isinvoke(:throw_boundserror, x) || isinvoke(:_throw_boundserror_indices, x))
    end
end

# check that ismutabletype(type) can be fully eliminated
f_mutable_nothrow(s::String) = Val{typeof(s).name.flags}
@test fully_eliminated(f_mutable_nothrow, (String,))

# check that ifelse can be fully eliminated
function f_ifelse(x)
    a = ifelse(true, false, true)
    b = ifelse(a, true, false)
    return b ? x + 1 : x
end
@test length(code_typed(f_ifelse, (String,))[1][1].code) <= 2

# Test that inlining of _apply_iterate properly hits the inference cache
@noinline cprop_inline_foo1() = (1, 1)
@noinline cprop_inline_foo2() = (2, 2)
function cprop_inline_bar(x...)
    if x === (1, 1, 1, 1)
        return x
    else
        # What you put here doesn't really matter,
        # the point is to prevent inlining when
        # x is not known to be (1, 1, 1, 1)
        println(stdout, "Hello")
        println(stdout, "World")
        println(stdout, "Hello")
        println(stdout, "World")
        println(stdout, "Hello")
        println(stdout, "World")
        println(stdout, "Hello")
        println(stdout, "World")
        println(stdout, "Hello")
        println(stdout, "World")
        println(stdout, "Hello")
        println(stdout, "World")
        return x
    end
    x
end

function cprop_inline_baz1()
    return cprop_inline_bar(cprop_inline_foo1()..., cprop_inline_foo1()...)
end
@test fully_eliminated(cprop_inline_baz1, ())

function cprop_inline_baz2()
    return cprop_inline_bar(cprop_inline_foo2()..., cprop_inline_foo2()...)
end
@test length(code_typed(cprop_inline_baz2, ())[1][1].code) == 2

# Check that apply_type/TypeVar can be fully eliminated
function f_apply_typevar(T)
    NTuple{N, T} where N
    return T
end
@test fully_eliminated(f_apply_typevar, (Type{Any},))

# check that div can be fully eliminated
function f_div(x)
    div(x, 1)
    return x
end
@test fully_eliminated(f_div, (Int,); retval=Core.Argument(2))
# ...unless we div by an unknown amount
function f_div(x, y)
    div(x, y)
    return x
end
@test length(code_typed(f_div, (Int, Int))[1][1].code) > 1

f_identity_splat(t) = (t...,)
@test fully_eliminated(f_identity_splat, (Tuple{Int,Int},))

# splatting one tuple into (,) plus zero or more empties should reduce
# this pattern appears for example in `fill_to_length`
f_splat_with_empties(t) = (()..., t..., ()..., ()...)
@test fully_eliminated(f_splat_with_empties, (NTuple{200,UInt8},))

# check that <: can be fully eliminated
struct SomeArbitraryStruct; end
function f_subtype()
    T = SomeArbitraryStruct
    T <: Bool
end
@test fully_eliminated(f_subtype, Tuple{}; retval=false)

# check that pointerref gets deleted if unused
f_pointerref(T::Type{S}) where S = Val(length(T.parameters))
let code = code_typed(f_pointerref, Tuple{Type{Int}})[1][1].code
    any_ptrref = false
    for i = 1:length(code)
        stmt = code[i]
        isa(stmt, Expr) || continue
        stmt.head === :call || continue
        arg1 = stmt.args[1]
        if arg1 === Base.pointerref || (isa(arg1, GlobalRef) && arg1.name === :pointerref)
            any_ptrref = true
        end
    end
    @test !any_ptrref
end

# Test that inlining can inline _apply_iterate of builtins/_apply_iterate on SimpleVectors
function foo_apply_apply_type_svec()
    A = (Tuple, Float32)
    B = Tuple{Float32, Float32}
    Core.apply_type(A..., B.parameters...)
end
@test fully_eliminated(foo_apply_apply_type_svec, Tuple{}; retval=NTuple{3, Float32})

# Test that inlining doesn't drop ambiguity errors (#30118)
c30118(::Tuple{Ref{<:Type}, Vararg}) = nothing
c30118(::Tuple{Ref, Ref}) = nothing
b30118(x...) = c30118(x)

@test_throws MethodError c30118((Base.RefValue{Type{Int64}}(), Ref(Int64)))
@test_throws MethodError b30118(Base.RefValue{Type{Int64}}(), Ref(Int64))

# Issue #34900
f34900(x::Int, y) = x
f34900(x, y::Int) = y
f34900(x::Int, y::Int) = invoke(f34900, Tuple{Int, Any}, x, y)
@test fully_eliminated(f34900, Tuple{Int, Int}; retval=Core.Argument(2))

using .Compiler: is_declared_inline, is_declared_noinline

@testset "is_declared_[no]inline" begin
    @test is_declared_inline(only(methods(@inline x -> x)))
    @test is_declared_inline(only(methods(x -> (@inline; x))))
    @test is_declared_inline(only(methods(@inline function f(x) x end)))
    @test is_declared_inline(only(methods(function f(x) @inline; x end)))
    @test is_declared_inline(only(methods() do x @inline; x end))
    @test is_declared_noinline(only(methods(@noinline x -> x)))
    @test is_declared_noinline(only(methods(x -> (@noinline; x))))
    @test is_declared_noinline(only(methods(@noinline function f(x) x end)))
    @test is_declared_noinline(only(methods(function f(x) @noinline; x end)))
    @test is_declared_noinline(only(methods() do x @noinline; x end))
    @test !is_declared_inline(only(methods(x -> x)))
    @test !is_declared_noinline(only(methods(x -> x)))
    @test !is_declared_inline(only(methods(function f(x) x end)))
    @test !is_declared_noinline(only(methods(function f(x) x end)))
    @test !is_declared_inline(only(methods() do x x end))
    @test !is_declared_noinline(only(methods() do x x end))
end

using .Compiler: is_inlineable, set_inlineable!

@testset "basic set_inlineable! functionality" begin
    ci = code_typed1() do
        x -> x
    end
    set_inlineable!(ci, true)
    @test is_inlineable(ci)
    set_inlineable!(ci, false)
    @test !is_inlineable(ci)
    @test_throws MethodError set_inlineable!(ci, 5)
end

const _a_global_array = [1]
f_inline_global_getindex() = _a_global_array[1]
let ci = code_typed(f_inline_global_getindex, Tuple{})[1].first
    @test any(iscall((ci, Base.memoryrefget)), ci.code)
end

# Issue #29114 & #36087 - Inlining of non-tuple splats
f_29115(x) = (x...,)
@test @allocated(f_29115(1)) == 0
@test @allocated(f_29115(1=>2)) == 0
let src = code_typed(f_29115, Tuple{Int64}) |> only |> first
    @test iscall((src, tuple), src.code[end-1])
end
let src = code_typed(f_29115, Tuple{Pair{Int64, Int64}}) |> only |> first
    @test iscall((src, tuple), src.code[end-1])
end

# Issue #37182 & #37555 - Inlining of pending nodes
function f37555(x::Int; kwargs...)
    @assert x < 10
    +(x, kwargs...)
end
@test f37555(1) == 1

# Test that we can inline small constants even if they are not isbits
struct NonIsBitsDims
    dims::NTuple{N, Int} where N
end
NonIsBitsDims() = NonIsBitsDims(())
@test fully_eliminated(NonIsBitsDims, (); retval=NonIsBitsDims())

struct NonIsBitsDimsUndef
    dims::NTuple{N, Int} where N
    NonIsBitsDimsUndef() = new()
end
@test Compiler.is_inlineable_constant(NonIsBitsDimsUndef())
@test !Compiler.is_inlineable_constant((("a"^1000, "b"^1000), nothing))

# More nothrow modeling for apply_type
f_apply_type_typeof(x) = (Ref{typeof(x)}; nothing)
@test fully_eliminated(f_apply_type_typeof, Tuple{Any})
@test fully_eliminated(f_apply_type_typeof, Tuple{Vector})
@test fully_eliminated(x->(Val{x}; nothing), Tuple{Int})
@test fully_eliminated(x->(Val{x}; nothing), Tuple{Symbol})
@test fully_eliminated(x->(Val{x}; nothing), Tuple{Tuple{Int, Int}})
@test !fully_eliminated(x->(Val{x}; nothing), Tuple{String})
@test !fully_eliminated(x->(Val{x}; nothing), Tuple{Any})
@test !fully_eliminated(x->(Val{x}; nothing), Tuple{Tuple{Int, String}})

struct RealConstrained{T <: Real}; end
@test !fully_eliminated(x->(RealConstrained{x}; nothing), Tuple{Int})
@test !fully_eliminated(x->(RealConstrained{x}; nothing), Tuple{Type{Vector{T}} where T})

# Union splitting of convert
f_convert_missing(x) = convert(Int64, x)
let ci = code_typed(f_convert_missing, Tuple{Union{Int64, Missing}})[1][1],
    ci_unopt = code_typed(f_convert_missing, Tuple{Union{Int64, Missing}}; optimize=false)[1][1]
    # We want to check that inlining was able to union split this, but we don't
    # want to make the test too specific to the exact structure that inlining
    # generates, so instead, we just check that the compiler made it bigger.
    # There are performance tests that are also sensitive to union splitting
    # here, so a non-obvious regression
    @test length(ci.code) >
        length(ci_unopt.code)
end

# OC getfield elim
using Base.Experimental: @opaque
f_oc_getfield(x) = (@opaque ()->x)()
@test fully_eliminated(f_oc_getfield, Tuple{Int})

@testset "@inline/@noinline annotation before definition" begin
    M = Module()
    @eval M begin
        @inline function _def_inline(x)
            # this call won't be resolved and thus will prevent inlining to happen if we don't
            # annotate `@inline` at the top of this function body
            return unresolved_call(x)
        end
        def_inline(x) = _def_inline(x)
        @noinline _def_noinline(x) = x # obviously will be inlined otherwise
        def_noinline(x) = _def_noinline(x)

        # test that they don't conflict with other "before-definition" macros
        @inline Base.@constprop :aggressive function _def_inline_noconflict(x)
            # this call won't be resolved and thus will prevent inlining to happen if we don't
            # annotate `@inline` at the top of this function body
            return unresolved_call(x)
        end
        def_inline_noconflict(x) = _def_inline_noconflict(x)
        @noinline Base.@constprop :aggressive _def_noinline_noconflict(x) = x # obviously will be inlined otherwise
        def_noinline_noconflict(x) = _def_noinline_noconflict(x)
    end

    let code = get_code(M.def_inline, (Int,))
        @test all(!isinvoke(:_def_inline), code)
    end
    let code = get_code(M.def_noinline, (Int,))
        @test any(isinvoke(:_def_noinline), code)
    end
    # test that they don't conflict with other "before-definition" macros
    let code = get_code(M.def_inline_noconflict, (Int,))
        @test all(!isinvoke(:_def_inline_noconflict), code)
    end
    let code = get_code(M.def_noinline_noconflict, (Int,))
        @test any(isinvoke(:_def_noinline_noconflict), code)
    end
end

@testset "@inline/@noinline annotation within a function body" begin
    M = Module()
    @eval M begin
        function _body_inline(x)
            @inline
            # this call won't be resolved and thus will prevent inlining to happen if we don't
            # annotate `@inline` at the top of this function body
            return unresolved_call(x)
        end
        body_inline(x) = _body_inline(x)
        function _body_noinline(x)
            @noinline
            return x # obviously will be inlined otherwise
        end
        body_noinline(x) = _body_noinline(x)

        # test annotations for `do` blocks
        @inline simple_caller(a) = a()
        function do_inline(x)
            simple_caller() do
                @inline
                # this call won't be resolved and thus will prevent inlining to happen if we don't
                # annotate `@inline` at the top of this anonymous function body
                return unresolved_call(x)
            end
        end
        function do_noinline(x)
            simple_caller() do
                @noinline
                return x # obviously will be inlined otherwise
            end
        end
    end

    let code = get_code(M.body_inline, (Int,))
        @test all(!isinvoke(:_body_inline), code)
    end
    let code = get_code(M.body_noinline, (Int,))
        @test any(isinvoke(:_body_noinline), code)
    end
    # test annotations for `do` blocks
    let code = get_code(M.do_inline, (Int,))
        # what we test here is that both `simple_caller` and the anonymous function that the
        # `do` block creates should inlined away, and as a result there is only the unresolved call
        @test all(code) do @nospecialize x
            !isinvoke(:simple_caller, x) &&
            !isinvoke(x) do mi
                startswith(string(mi.def.name), '#')
            end
        end
    end
    let code = get_code(M.do_noinline, (Int,))
        # the anonymous function that the `do` block created shouldn't be inlined here
        @test any(code) do @nospecialize x
            isinvoke(x) do mi
                startswith(string(mi.def.name), '#')
            end
        end
    end
end

@testset "callsite @inline/@noinline annotations" begin
    M = Module()
    @eval M begin
        # this global variable prevents inference to fold everything as constant, and/or the optimizer to inline the call accessing to this
        g = 0

        @noinline noinlined_explicit(x) = x
        force_inline_explicit(x)        = @inline noinlined_explicit(x)
        force_inline_block_explicit(x)  = @inline noinlined_explicit(x) + noinlined_explicit(x)
        noinlined_implicit(x)          = g
        force_inline_implicit(x)       = @inline noinlined_implicit(x)
        force_inline_block_implicit(x) = @inline noinlined_implicit(x) + noinlined_implicit(x)

        @inline inlined_explicit(x)      = x
        force_noinline_explicit(x)       = @noinline inlined_explicit(x)
        force_noinline_block_explicit(x) = @noinline inlined_explicit(x) + inlined_explicit(x)
        inlined_implicit(x)              = x
        force_noinline_implicit(x)       = @noinline inlined_implicit(x)
        force_noinline_block_implicit(x) = @noinline inlined_implicit(x) + inlined_implicit(x)

        # test callsite annotations for constant-prop'ed calls

        @noinline Base.@constprop :aggressive noinlined_constprop_explicit(a) = a+g
        force_inline_constprop_explicit() = @inline noinlined_constprop_explicit(0)
        Base.@constprop :aggressive noinlined_constprop_implicit(a) = a+g
        force_inline_constprop_implicit() = @inline noinlined_constprop_implicit(0)

        function force_inline_constprop_cached1()
            r1 =         noinlined_constprop_implicit(0)
            r2 = @inline noinlined_constprop_implicit(0)
            return (r1, r2)
        end
        function force_inline_constprop_cached2()
            r1 = @inline noinlined_constprop_implicit(0)
            r2 =         noinlined_constprop_implicit(0)
            return (r1, r2)
        end

        @inline Base.@constprop :aggressive inlined_constprop_explicit(a) = a+g
        force_noinline_constprop_explicit() = @noinline inlined_constprop_explicit(0)
        @inline Base.@constprop :aggressive inlined_constprop_implicit(a) = a+g
        force_noinline_constprop_implicit() = @noinline inlined_constprop_implicit(0)

        @noinline notinlined(a) = a
        function nested(a0, b0)
            @noinline begin
                a = @inline notinlined(a0) # this call should be inlined
                b = notinlined(b0) # this call should NOT be inlined
                return a, b
            end
        end
    end

    let code = get_code(M.force_inline_explicit, (Int,))
        @test all(!isinvoke(:noinlined_explicit), code)
    end
    let code = get_code(M.force_inline_block_explicit, (Int,))
        @test all(code) do @nospecialize x
            !isinvoke(:noinlined_explicit, x) &&
            !isinvoke(:(+), x)
        end
    end
    let code = get_code(M.force_inline_implicit, (Int,))
        @test all(!isinvoke(:noinlined_implicit), code)
    end
    let code = get_code(M.force_inline_block_implicit, (Int,))
        @test all(!isinvoke(:noinlined_explicit), code)
    end

    let code = get_code(M.force_noinline_explicit, (Int,))
        @test any(isinvoke(:inlined_explicit), code)
    end
    let code = get_code(M.force_noinline_block_explicit, (Int,))
        @test count(isinvoke(:inlined_explicit), code) == 2
    end
    let code = get_code(M.force_noinline_implicit, (Int,))
        @test any(isinvoke(:inlined_implicit), code)
    end
    let code = get_code(M.force_noinline_block_implicit, (Int,))
        @test count(isinvoke(:inlined_implicit), code) == 2
    end

    let code = get_code(M.force_inline_constprop_explicit)
        @test all(!isinvoke(:noinlined_constprop_explicit), code)
    end
    let code = get_code(M.force_inline_constprop_implicit)
        @test all(!isinvoke(:noinlined_constprop_implicit), code)
    end
    let code = get_code(M.force_inline_constprop_cached1)
        @test count(isinvoke(:noinlined_constprop_implicit), code) == 1
    end
    let code = get_code(M.force_inline_constprop_cached2)
        @test count(isinvoke(:noinlined_constprop_implicit), code) == 1
    end

    let code = get_code(M.force_noinline_constprop_explicit)
        @test any(isinvoke(:inlined_constprop_explicit), code)
    end
    let code = get_code(M.force_noinline_constprop_implicit)
        @test any(isinvoke(:inlined_constprop_implicit), code)
    end

    let code = get_code(M.nested, (Int,Int))
        @test count(isinvoke(:notinlined), code) == 1
    end
end

@noinline fresh_edge_noinlined(a::Integer) = unresolvable(a)
let src = code_typed1((Integer,)) do x
        @inline fresh_edge_noinlined(x)
    end
    @test count(iscall((src, fresh_edge_noinlined)), src.code) == 0
end
let src = code_typed1((Integer,)) do x
        @inline fresh_edge_noinlined(x)
    end
    @test count(iscall((src, fresh_edge_noinlined)), src.code) == 0 # should be idempotent
end

# a callsite `@inline` applies to every match, also after one of them returned `Any`
# https://github.com/JuliaLang/julia/issues/51270
@noinline callsite_inline_any(x) = Base.inferencebarrier(x)
let src = code_typed1((Union{Int8,Int16,Int32},)) do x
        @inline callsite_inline_any(x)
    end
    @test count(isinvoke(:callsite_inline_any), src.code) == 0
    @test count(iscall((src, callsite_inline_any)), src.code) == 0
end
@noinline callsite_inline_methods(x::Int) = Base.inferencebarrier(x)
@noinline callsite_inline_methods(x::Symbol) = Base.inferencebarrier(x)
@noinline callsite_inline_methods(x::AbstractString) = Base.inferencebarrier(x)
let src = code_typed1((Any,)) do x
        @inline callsite_inline_methods(x)
    end
    @test count(isinvoke(:callsite_inline_methods), src.code) == 0
    @test count(iscall((src, callsite_inline_methods)), src.code) == 0
end

# force constant-prop' for `setproperty!`
# https://github.com/JuliaLang/julia/pull/41882
let code = @eval Module() begin
        # if we don't force constant-prop', `T = fieldtype(Foo, ::Symbol)` will be union-split to
        # `Union{Type{Any},Type{Int}` and it will make `convert(T, nothing)` too costly
        # and it leads to inlining failure
        mutable struct Foo
            val
            _::Int
        end

        function setter(xs)
            for x in xs
                x.val = nothing
            end
        end

        $get_code(setter, (Vector{Foo},))
    end

    @test !any(isinvoke(:setproperty!), code)
end

# Issue #41299 - inlining deletes error check in :>
g41299(f::Tf, args::Vararg{Any,N}) where {Tf,N} = f(args...)
@test_throws TypeError g41299(>:, 1, 2)

# https://github.com/JuliaLang/julia/issues/42078
# idempotency of callsite inlining
function getcacheci(mi::Core.MethodInstance)
    cache = Compiler.code_cache(Compiler.NativeInterpreter())
    codeinst = Compiler.get(cache, mi, nothing)
    codeinst === nothing && return nothing
    return codeinst
end
@noinline f42078(a) = sum(sincos(a))
let
    ninlined = let
        code = get_code((Int,)) do a
            @inline f42078(a)
        end
        @test all(!isinvoke(:f42078), code)
        length(code)
    end

    let # codegen will discard the source because it's not supposed to be inlined in general context
        a = 42
        f42078(a)
    end
    let # make sure to discard the inferred source
        mi = only(methods(f42078)).specializations::Core.MethodInstance
        codeinst = getcacheci(mi)::Core.CodeInstance
        @atomic codeinst.inferred = nothing
    end

    let # inference should re-infer `f42078(::Int)` and we should get the same code
        code = get_code((Int,)) do a
            @inline f42078(a)
        end
        @test all(!isinvoke(:f42078), code)
        @test ninlined == length(code)
    end
end

begin
    # more idempotency of callsite inlining
    # -----------------------------------
    # this test case requires forced constant propagation for callsite inlined function call,
    # particularly, in the following example, the inlinear will look up `+ₚ(::Point, ::Const(Point(2.25, 4.75)))`
    # and the callsite inlining needs the corresponding constant result to exist in the local cache

    struct Point
        x::Float64
        y::Float64
    end
    @noinline a::Point +ₚ b::Point = Point(a.x + b.x, a.y + b.y)

    function compute_idem_n(n)
        a = Point(1.5, 2.5)
        b = Point(2.25, 4.75)
        for i in 0:(n-1)
            a = @inline (a +ₚ b) +ₚ b
        end
        return a.x, a.y
    end
    let src = code_typed1(compute_idem_n, (Int,))
        @test count(isinvoke(:+ₚ), src.code) == 0 # successful inlining
    end

    function compute_idem_n(n)
        a = Point(1.5, 2.5)
        b = Point(2.25, 4.75)
        for i in 0:(n-1)
            a = (a +ₚ b) +ₚ b
        end
        return a.x, a.y
    end
    let src = code_typed1(compute_idem_n, (Int,))
        @test count(isinvoke(:+ₚ), src.code) == 2 # no inlining
    end

    compute_idem_n(42) # this execution should discard the cache of `+ₚ` since it's declared as `@noinline`

    function compute_idem_n(n)
        a = Point(1.5, 2.5)
        b = Point(2.25, 4.75)
        for i in 0:(n-1)
            @inline a = (a +ₚ b) +ₚ b
        end
        return a.x, a.y
    end
    let src = code_typed1(compute_idem_n, (Int,))
        @test count(isinvoke(:+ₚ), src.code) == 0 # no inlining !?
    end
end

# https://github.com/JuliaLang/julia/issues/42246
mktempdir() do dir
    cd(dir) do
        code = """
            issue42246() = @noinline IOBuffer("a")
            let
                ci, rt = only(code_typed(issue42246))
                if any(ci.code) do stmt
                       Meta.isexpr(stmt, :invoke) &&
                       stmt.args[1].def.def.name === nameof(IOBuffer)
                   end
                    exit(0)
                else
                    exit(1)
               end
            end
            """
        cmd = `$(Base.julia_cmd()) --code-coverage=tmp.info -e $code`
        @test success(pipeline(cmd; stdout, stderr))
    end
end

# callsite inlining with cached frames
issue49823_events = @NamedTuple{evid::Int8, base_time::Float64}[
    (evid = 1, base_time = 0.0), (evid = -1, base_time = 0.0)]
issue49823_fl1(t, events) = @inline findlast(x -> x.evid ∈ (1, 4) && x.base_time <= t, events)
issue49823_fl3(t, events) = @inline findlast(x -> any(==(x.evid), (1,4)) && x.base_time <= t, events)
issue49823_fl5(t, events) = begin
    f = let t=t
        x -> x.evid ∈ (1, 4) && x.base_time <= t
    end
    @inline findlast(f, events)
end
let src = @code_typed1 issue49823_fl1(0.0, issue49823_events)
    @test count(isinvoke(:findlast), src.code) == 0 # successful inlining
end
let src = @code_typed1 issue49823_fl3(0.0, issue49823_events)
    @test count(isinvoke(:findlast), src.code) == 0 # successful inlining
end
let src = @code_typed1 issue49823_fl5(0.0, issue49823_events)
    @test count(isinvoke(:findlast), src.code) == 0 # successful inlining
end

# Issue #42264 - crash on certain union splits
let f(x) = (x...,)
    # Test splatting with a Union of non-{Tuple, SimpleVector} types that require creating new `iterate` calls
    # in inlining. For this particular case, we're relying on `iterate(::CartesianIndex)` throwing an error, such
    # that the original apply call is not union-split, but the inserted `iterate` call is.
    @test code_typed(f, Tuple{Union{Int64, CartesianIndex{1}, CartesianIndex{3}}})[1][2] == Tuple{Int64}
end

# https://github.com/JuliaLang/julia/issues/42754
# inline union-split constant-prop'ed results
mutable struct X42754
    # NOTE in order to confuse `fieldtype_tfunc`, we need to have at least two fields with different types
    a::Union{Nothing, Int}
    b::Symbol
end
let src = code_typed1((X42754, Union{Nothing,Int})) do x, a
        # this `setproperty` call would be union-split and constant-prop will happen for
        # each signature: inlining would fail if we don't use constant-prop'ed source
        # since the approximate inlining cost of `convert(fieldtype(X, sym), a)` would
        # end up very high if we don't propagate `sym::Const(:a)`
        x.a = a
        x
    end
    @test all(src.code) do @nospecialize x
        !(isinvoke(:setproperty!, x) || iscall((src, setproperty!), x))
    end
end

import Base: @constprop

# test union-split callsite with successful and unsuccessful constant-prop' results
# (also for https://github.com/JuliaLang/julia/issues/43287)
@constprop :aggressive @inline f42840(cond::Bool, xs::Tuple, a::Int) =  # should be successful, and inlined with constant prop' result
    cond ? xs[a] : @noinline(length(xs))
@constprop :none @noinline f42840(::Bool, xs::AbstractVector, a::Int) = # should be unsuccessful, but still statically resolved
    xs[a]
let src = code_typed((Union{Tuple{Int,Int,Int}, Vector{Int}},)) do xs
             f42840(true, xs, 2)
         end |> only |> first
    # `f43287(true, xs::Tuple{Int,Int,Int}, 2)` => `getfield(xs, 2)`
    # `f43287(true, xs::Vector{Int}, 2)` => `:invoke f43287(true, xs, 2)`
    @test count(iscall((src, getfield)), src.code) == 1
    @test count(isinvoke(:length), src.code) == 0
    @test count(isinvoke(:f42840), src.code) == 1
end
# a bit weird, but should handle this kind of case as well
@constprop :aggressive @noinline g42840(xs, a::Int) = xs[a]         # should be successful, but only statically resolved
@constprop :none @inline g42840(xs::AbstractVector, a::Int) = xs[a] # should be unsuccessful, still inlined
let src = code_typed((Union{Tuple{Int,Int,Int}, Vector{Int}},)) do xs
        g42840(xs, 2)
    end |> only |> first
    # `(xs::Vector{Int})[a::Const(2)]`
    @test count(iscall((src, Base.memoryrefget)), src.code) == 1
    @test count(isinvoke(:g42840), src.code) == 1
end

# test single, non-dispatchtuple callsite inlining

@constprop :none @inline test_single_nondispatchtuple(@nospecialize(t)) =
    isa(t, DataType) && t.name === Core.TypeEq.name
let
    src = code_typed1((Any,)) do x
        test_single_nondispatchtuple(x)
    end
    @test all(src.code) do @nospecialize x
        !(isinvoke(:test_single_nondispatchtuple, x) || iscall((src, test_single_nondispatchtuple), x))
    end
end

@constprop :aggressive @inline test_single_nondispatchtuple(c, @nospecialize(t)) =
    c && isa(t, DataType) && t.name === Core.TypeEq.name
let
    src = code_typed1((Any,)) do x
        test_single_nondispatchtuple(true, x)
    end
    @test all(src.code) do @nospecialize(x)
        !(isinvoke(:test_single_nondispatchtuple, x) || iscall((src, test_single_nondispatchtuple), x))
    end
end

# validate inlining processing

@constprop :none @inline validate_unionsplit_inlining(@nospecialize(t)) = throw("invalid inlining processing detected")
@constprop :none @noinline validate_unionsplit_inlining(i::Integer) = (println(IOBuffer(), "prevent inlining"); false)
let
    invoke(xs) = validate_unionsplit_inlining(xs[1])
    @test invoke(Any[10]) === false
end

@constprop :aggressive @inline validate_unionsplit_inlining(c, @nospecialize(t)) = c && throw("invalid inlining processing detected")
@constprop :aggressive @noinline validate_unionsplit_inlining(c, i::Integer) = c && (println(IOBuffer(), "prevent inlining"); false)
let
    invoke(xs) = validate_unionsplit_inlining(true, xs[1])
    @test invoke(Any[10]) === false
end

# test union-split, non-dispatchtuple callsite inlining

@constprop :none @noinline abstract_unionsplit(@nospecialize x::Any) = Base.inferencebarrier(:Any)
@constprop :none @noinline abstract_unionsplit(@nospecialize x::Number) = Base.inferencebarrier(:Number)
let src = code_typed1((Any,)) do x
        abstract_unionsplit(x)
    end
    @test count(isinvoke(:abstract_unionsplit), src.code) == 2
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end
let src = code_typed1((Union{Type,Number},)) do x
        abstract_unionsplit(x)
    end
    @test count(isinvoke(:abstract_unionsplit), src.code) == 2
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end

@constprop :none @noinline abstract_unionsplit_fallback(@nospecialize x::Type) = Base.inferencebarrier(:Any)
@constprop :none @noinline abstract_unionsplit_fallback(@nospecialize x::Number) = Base.inferencebarrier(:Number)
let src = code_typed1((Any,)) do x
        abstract_unionsplit_fallback(x)
    end
    @test count(isinvoke(:abstract_unionsplit_fallback), src.code) == 2
    @test count(iscall((src, Core.throw_methoderror)), src.code) == 1 # fallback method error
end
let src = code_typed1((Union{Type,Number},)) do x
        abstract_unionsplit_fallback(x)
    end
    @test count(isinvoke(:abstract_unionsplit_fallback), src.code) == 2
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end

@constprop :aggressive @inline abstract_unionsplit(c, @nospecialize x::Any) = (c && println("erase me"); typeof(x))
@constprop :aggressive @inline abstract_unionsplit(c, @nospecialize x::Number) = (c && println("erase me"); typeof(x))
let src = code_typed1((Any,)) do x
        abstract_unionsplit(false, x)
    end
    @test count(iscall((src, typeof)), src.code) == 2
    @test count(isinvoke(:println), src.code) == 0
    @test count(iscall((src, println)), src.code) == 0
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end
let src = code_typed1((Union{Type,Number},)) do x
        abstract_unionsplit(false, x)
    end
    @test count(iscall((src, typeof)), src.code) == 2
    @test count(isinvoke(:println), src.code) == 0
    @test count(iscall((src, println)), src.code) == 0
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end

@constprop :aggressive @inline abstract_unionsplit_fallback(c, @nospecialize x::Type) = (c && println("erase me"); typeof(x))
@constprop :aggressive @inline abstract_unionsplit_fallback(c, @nospecialize x::Number) = (c && println("erase me"); typeof(x))
let src = code_typed1((Any,)) do x
        abstract_unionsplit_fallback(false, x)
    end
    @test count(iscall((src, typeof)), src.code) == 2
    @test count(isinvoke(:println), src.code) == 0
    @test count(iscall((src, println)), src.code) == 0
    @test count(iscall((src, Core.throw_methoderror)), src.code) == 1 # fallback method error
end
let src = code_typed1((Union{Type,Number},)) do x
        abstract_unionsplit_fallback(false, x)
    end
    @test count(iscall((src, typeof)), src.code) == 2
    @test count(isinvoke(:println), src.code) == 0
    @test count(iscall((src, println)), src.code) == 0
    @test count(iscall((src, abstract_unionsplit)), src.code) == 0 # no fallback dispatch
end

abstract_diagonal_dispatch(x::Int, y::Int) = 1
abstract_diagonal_dispatch(x::Real, y::Int) = 2
abstract_diagonal_dispatch(x::Int, y::Real) = 3
function test_abstract_diagonal_dispatch(xs)
    @test abstract_diagonal_dispatch(xs[1], xs[2]) == 1
    @test abstract_diagonal_dispatch(xs[3], xs[4]) == 3
    @test abstract_diagonal_dispatch(xs[5], xs[6]) == 2
    @test_throws MethodError abstract_diagonal_dispatch(xs[7], xs[8])
end
test_abstract_diagonal_dispatch(Any[
    1, 1,    # => 1
    1, 1.0,  # => 3
    1.0, 1,  # => 2
    1.0, 1.0 # => MethodError
])

constrained_dispatch(x::T, y::T) where T<:Real = 0
let src = code_typed1((Real,Real,)) do x, y
        constrained_dispatch(x, y)
    end
    @test any(iscall((src, constrained_dispatch)), src.code) # should account for MethodError
end
@test_throws MethodError let
    x, y = 1.0, 1
    constrained_dispatch(x, y)
end

# issue 43104
_has_free_typevars(t) = ccall(:jl_has_free_typevars, Cint, (Any,), t) != 0
@inline isGoodType(@nospecialize x::Type) =
    x !== Any && !(@noinline _has_free_typevars(x))
let # aggressive inlining of single, abstract method match
    src = code_typed((Type, Any,)) do x, y
        isGoodType(x), isGoodType(y)
    end |> only |> first
    # both callsites should be inlined
    @test count(isinvoke(:_has_free_typevars), src.code) == 2
    # `isGoodType(y::Any)` isn't fully covered, so the fallback is a method error
    @test count(iscall((src, Core.throw_methoderror)), src.code) == 1 # fallback method error
end

@inline isGoodType2(cnd, @nospecialize x::Type) =
    x !== Any && !(@noinline (cnd ? Compiler.isType : _has_free_typevars)(x))
let # aggressive inlining of single, abstract method match (with constant-prop'ed)
    src = code_typed((Type, Any,)) do x, y
        isGoodType2(true, x), isGoodType2(true, y)
    end |> only |> first
    # both callsite should be inlined with constant-prop'ed result
    @test count(isinvoke(:isType), src.code) == 2
    @test count(isinvoke(:_has_free_typevars), src.code) == 0
    # `isGoodType(y::Any)` isn't fully covered, thus a MethodError gets inserted
    @test count(iscall((src, Core.throw_methoderror)), src.code) == 1 # fallback method error
end

@noinline function checkBadType!(@nospecialize x::Type)
    if x === Any || _has_free_typevars(x)
        println(x)
    end
    return nothing
end
let # aggressive static dispatch of single, abstract method match
    src = code_typed((Type, Any,)) do x, y
        checkBadType!(x), checkBadType!(y)
    end |> only |> first
    # both callsites should be resolved statically
    @test count(isinvoke(:checkBadType!), src.code) == 2
    # `checkBadType!(y::Any)` isn't fully covered, thus a MethodError gets inserted
    @test count(iscall((src, Core.throw_methoderror)), src.code) == 1 # fallback method error
end

@testset "late_inline_special_case!" begin
    let src = code_typed((Symbol,Any,Any)) do a, b, c
            TypeVar(a, b, c)
        end |> only |> first
        @test count(iscall((src,TypeVar)), src.code) == 0
        @test count(iscall((src,Core._typevar)), src.code) == 1
    end
    let src = code_typed((TypeVar,Any)) do a, b
            UnionAll(a, b)
        end |> only |> first
        @test count(iscall((src,UnionAll)), src.code) == 0
    end
    # test >:
    let src = code_typed((Any,Any)) do x, y
            x >: y
        end |> only |> first
        idx = findfirst(iscall((src,<:)), src.code)
        @test idx !== nothing
        @test src.code[idx].args[2:3] == Any[#=y=#Argument(3), #=x=#Argument(2)]
    end
end

# have_fma elimination inside ^
f_pow() = ^(2.0, -1.0)
@test fully_eliminated(f_pow, Tuple{})

# bug where Conditional wasn't being properly marked as ConstAPI
let
    @noinline fcond(a, b) = a === b
    ftest(a) = (fcond(a, nothing); a)
    @test fully_eliminated(ftest, Tuple{Bool})
end

# sqrt not considered volatile
f_sqrt() = sqrt(2)
@test fully_eliminated(f_sqrt, Tuple{})

# use constant prop' result even when the return type doesn't get refined
const Gx = Ref{Any}()
Base.@constprop :aggressive function conditional_escape!(cnd, x)
    if cnd
        Gx[] = x
    end
    return nothing
end
@test fully_eliminated((String,)) do x
    @invoke conditional_escape!(false::Any, x::Any)
end

@testset "elimination of `get_binding_type`" begin
    m = Module()
    @eval m begin
        global x::Int
        f() = Core.get_binding_type($m, :x)
        g() = Core.get_binding_type($m, :y)
    end

    @test fully_eliminated(m.f, Tuple{}; retval=Int)
    src = code_typed(m.g, ())[][1]
    @test count(iscall((src, Core.get_binding_type)), src.code) == 1
    @test m.g() === Any
end

# have_fma elimination inside ^
f_pow() = ^(2.0, -1.0)
@test fully_eliminated(f_pow, Tuple{})

# unused total, noinline function
@noinline function f_total_noinline(x)
    return x + 1.0
end
@noinline function f_voltatile_escape(ptr)
    unsafe_store!(ptr, 0)
end
function f_call_total_noinline_unused(x)
    f_total_noinline(x)
    return x
end
function f_call_volatile_escape(ptr)
    f_voltatile_escape(ptr)
    return ptr
end

@test fully_eliminated(f_call_total_noinline_unused, Tuple{Float64})
@test !fully_eliminated(f_call_volatile_escape, Tuple{Ptr{Int}})

let b = Expr(:block, (:(y += sin($x)) for x in randn(10))...)
    @eval function f_sin_perf()
        y = 0.0
        $b
        y
    end
end
@test fully_eliminated(f_sin_perf, Tuple{})

# Test that we inline the constructor of something that is not const-inlineable
const THE_REF_NULL = Ref{Int}()
const THE_REF = Ref{Int}(0)
struct FooTheRef
    x::Ref
    FooTheRef(v) = new(v === nothing ? THE_REF_NULL : THE_REF)
end
@test fully_eliminated() do
    FooTheRef(nothing)
    nothing
end
@test fully_eliminated() do
    FooTheRef(0)
    nothing
end
@test fully_eliminated() do
    @invoke FooTheRef(nothing::Any)
    nothing
end
@test fully_eliminated() do
    @invoke FooTheRef(0::Any)
    nothing
end

# DCE of non-inlined callees
@noinline noninlined_dce_simple(a) = identity(a)
@test fully_eliminated((String,)) do s
    noninlined_dce_simple(s)
    nothing
end
@noinline noninlined_dce_new(a::String) = Some(a)
@test fully_eliminated((String,)) do s
    noninlined_dce_new(s)
    nothing
end
mutable struct SafeRef{T}
    x::T
end
Base.getindex(s::SafeRef) = getfield(s, 1)
Base.setindex!(s::SafeRef, x) = setfield!(s, 1, x)
@noinline noninlined_dce_new(a::Symbol) = SafeRef(a)
@test fully_eliminated((Symbol,)) do s
    noninlined_dce_new(s)
    nothing
end
@test fully_eliminated((Union{Symbol,String},)) do s
    noninlined_dce_new(s)
    nothing
end

# https://github.com/JuliaLang/julia/issues/44732
struct Component44732
    v
end
struct Container44732
    x::Union{Nothing,Component44732}
end

# NOTE make sure to prevent inference bail out
validate44732(::Component44732) = nothing
validate44732(::Any) = error("don't erase this error!")

function issue44732(c::Container44732)
    validate44732(c.x)
    return nothing
end

let src = code_typed1(issue44732, (Container44732,))
    @test any(isinvoke(:validate44732), src.code)
end
@test_throws ErrorException("don't erase this error!") issue44732(Container44732(nothing))

global x44200::Int = 0
function f44200()
    global x44200 = 0
    while x44200 < 10
        x44200 += 1
    end
    x44200
end
let src = code_typed1(f44200)
    @test count(x -> isa(x, Core.PiNode), src.code) == 0
end

# Test that peeling off one case from (::Any) doesn't introduce
# a dynamic dispatch.
@noinline f_peel(x::Int) = Base.inferencebarrier(1)
@noinline f_peel(@nospecialize(x::Any)) = Base.inferencebarrier(2)
g_call_peel(x) = f_peel(x)
let src = code_typed1(g_call_peel, Tuple{Any})
    @test count(isinvoke(:f_peel), src.code) == 2
end

const my_defined_var = 42
@test fully_eliminated(; retval=42) do
    getglobal(@__MODULE__, :my_defined_var, :monotonic)
end
@test !fully_eliminated() do
    getglobal(@__MODULE__, :my_defined_var, :foo)
end

# Test for deletion of value-dependent control flow that is apparent
# at inference time, but hard to delete later.
function maybe_error_int(x::Int)
    if x > 2
        Base.donotdelete(Base.inferencebarrier(x))
        error()
    end
    return 1
end
@test fully_eliminated() do
    return maybe_error_int(1)
end

# Test that inlining doesn't accidentally delete a bad return_type call
f_bad_return_type() = Compiler.return_type(+, 1, 2)
@test_throws MethodError f_bad_return_type()

# Test that inlining doesn't leave useless globalrefs around
f_ret_nothing(x) = (Base.donotdelete(x); return nothing)
let src = code_typed1(Tuple{Int}) do x
        f_ret_nothing(x)
        return 1
    end
    @test count(x -> isa(x, Core.GlobalRef) && x.name === :nothing, src.code) == 0
end

# Test that we can inline a finalizer for a struct that does not otherwise escape
@noinline nothrow_side_effect(x) =
    Base.@assume_effects :total !:effect_free @ccall jl_(x::Any)::Cvoid
@test Compiler.is_finalizer_inlineable(Base.infer_effects(nothrow_side_effect, (Nothing,)))

mutable struct DoAllocNoEscape
    function DoAllocNoEscape()
        finalizer(new()) do this
            nothrow_side_effect(nothing)
        end
    end
end
let src = code_typed1() do
        for i = 1:1000
            DoAllocNoEscape()
        end
    end
    @test count(isnew, src.code) == 0
end

# Test that a case when `Core.finalizer` is registered interprocedurally,
# but still eligible for SROA after inlining
mutable struct DoAllocNoEscapeInter end

let src = code_typed1() do
        for i = 1:1000
            obj = DoAllocNoEscapeInter()
            finalizer(obj) do this
                nothrow_side_effect(nothing)
            end
        end
    end
    @test count(isnew, src.code) == 0
end

function register_finalizer!(obj)
    finalizer(obj) do this
        nothrow_side_effect(nothing)
    end
end
let src = code_typed1() do
        for i = 1:1000
            obj = DoAllocNoEscapeInter()
            register_finalizer!(obj)
        end
    end
    @test count(isnew, src.code) == 0
end

function genfinalizer(val)
    return function (this)
        nothrow_side_effect(val)
    end
end
let src = code_typed1() do
        for i = 1:1000
            obj = DoAllocNoEscapeInter()
            finalizer(genfinalizer(nothing), obj)
        end
    end
    @test count(isnew, src.code) == 0
end

# Test that we can inline a finalizer that just returns a constant value
mutable struct DoAllocConst
    function DoAllocConst()
        finalizer(new()) do this
            return nothing
        end
    end
end
let src = code_typed1() do
        for i = 1:1000
            DoAllocConst()
        end
    end
    @test count(isnew, src.code) == 0
end

# Test that finalizer elision doesn't cause a throw to be inlined into a function
# that shouldn't have it
const finalizer_should_throw = Ref{Bool}(true)
mutable struct DoAllocFinalizerThrows
    function DoAllocFinalizerThrows()
        finalizer(new()) do this
            finalizer_should_throw[] && error("Unexpected finalizer throw")
        end
    end
end

function f_finalizer_throws()
    prev = GC.enable(false)
    for i = 1:100
        DoAllocFinalizerThrows()
    end
    finalizer_should_throw[] = false
    GC.enable(prev)
    GC.gc()
    return true
end

@test f_finalizer_throws()

# The registration of a finalizer must not be removed because of the effects that the finalizer
# seemed to have while it was still being inferred
mutable struct RecursiveFinalizer; n::Int; end
mutable struct RecursiveSplatFinalizer; n::Int; end
const recursive_finalizer_count = Ref(0)
Base.@assume_effects :terminates_globally @noinline function recursive_finalizer(x)
    x.n < 0 && return nothing
    x.n > 0 && register_recursive_finalizer(typeof(x), x.n - 1)
    recursive_finalizer_count[] += 1
    return nothing
end
@noinline function register_recursive_finalizer(::Type{RecursiveFinalizer}, n::Int)
    Core.finalizer(recursive_finalizer, RecursiveFinalizer(n))
    return nothing
end
@noinline function register_recursive_finalizer(::Type{RecursiveSplatFinalizer}, n::Int)
    args = (recursive_finalizer, RecursiveSplatFinalizer(n))
    Core.finalizer(args...)
    return nothing
end
for T in (RecursiveFinalizer, RecursiveSplatFinalizer)
    recursive_finalizer_count[] = 0
    recursive_finalizer(T(1))
    GC.gc()
    @test recursive_finalizer_count[] == 2
end
# the same for a finalizer that registers itself, without another function in the cycle
mutable struct SelfFinalizer; n::Int; end
mutable struct SelfSplatFinalizer; n::Int; end
Base.@assume_effects :terminates_globally @noinline function self_finalizer(x::SelfFinalizer)
    x.n < 0 && return nothing
    x.n > 0 && Core.finalizer(self_finalizer, SelfFinalizer(x.n - 1))
    recursive_finalizer_count[] += 1
    return nothing
end
Base.@assume_effects :terminates_globally @noinline function self_finalizer(x::SelfSplatFinalizer)
    x.n < 0 && return nothing
    x.n > 0 && Core.finalizer((self_finalizer, SelfSplatFinalizer(x.n - 1))...)
    recursive_finalizer_count[] += 1
    return nothing
end
for T in (SelfFinalizer, SelfSplatFinalizer)
    recursive_finalizer_count[] = 0
    self_finalizer(T(1))
    GC.gc()
    @test recursive_finalizer_count[] == 2
end

# Test finalizers with static parameters
mutable struct DoAllocNoEscapeSparam{T}
    x
    @inline function finalizer_sparam(d::DoAllocNoEscapeSparam{T}) where {T}
        nothrow_side_effect(nothing)
        nothrow_side_effect(T)
    end
    @inline function DoAllocNoEscapeSparam(x::T) where {T}
        finalizer(finalizer_sparam, new{T}(x))
    end
end
let src = code_typed1(Tuple{Any}) do x
        for i = 1:1000
            DoAllocNoEscapeSparam(x)
        end
    end
    @test count(x->isexpr(x, :static_parameter), src.code) == 0 # A bad inline might leave left-over :static_parameter
    nnothrow_invokes = count(isinvoke(:nothrow_side_effect), src.code)
    @test count(iscall(f->!isa(singleton_type(argextype(f, src)), Core.Builtin)), src.code) ==
          count(iscall((src, nothrow_side_effect)), src.code) == 2 - nnothrow_invokes
    # TODO: Our effect modeling is not yet strong enough to fully eliminate this
    @test_broken count(isnew, src.code) == 0
end

# Test finalizer varargs
function varargs_finalizer(args...)
    nothrow_side_effect(args[1])
end
mutable struct DoAllocNoEscapeNoVarargs
    function DoAllocNoEscapeNoInline()
        finalizer(noinline_finalizer, new())
    end
end
let src = code_typed1() do
        for i = 1:1000
            DoAllocNoEscapeNoInline()
        end
    end
end

# Test noinline finalizer
@noinline function noinline_finalizer(d)
    nothrow_side_effect(nothing)
end
mutable struct DoAllocNoEscapeNoInline
    function DoAllocNoEscapeNoInline()
        finalizer(noinline_finalizer, new())
    end
end
let src = code_typed1() do
        for i = 1:1000
            DoAllocNoEscapeNoInline()
        end
    end
    @test count(isnew, src.code) == 1
    @test count(isinvoke(:noinline_finalizer), src.code) == 1
end

# Test that we resolve a `finalizer` call that we don't handle currently
mutable struct DoAllocNoEscapeBranch
    val::Int
    function DoAllocNoEscapeBranch(val::Int)
        finalizer(new(val)) do this
            if this.val > 500
                nothrow_side_effect(this.val)
            else
                nothrow_side_effect(nothing)
            end
        end
    end
end
let src = code_typed1() do
        for i = 1:1000
            DoAllocNoEscapeBranch(i)
        end
    end
    @test !any(iscall((src, Core.finalizer)), src.code)
    @test !any(isinvoke(:finalizer), src.code)
end

const FINALIZATION_COUNT = Ref(0)
init_finalization_count!() = FINALIZATION_COUNT[] = 0
get_finalization_count() = FINALIZATION_COUNT[]
@noinline add_finalization_count!(x) = FINALIZATION_COUNT[] += x
@noinline Base.@assume_effects :nothrow safeprint(io::IO, x...) = (@nospecialize; print(io, x...))
@test Compiler.is_finalizer_inlineable(Base.infer_effects(add_finalization_count!, (Int,)))

mutable struct DoAllocWithField
    x::Int
    function DoAllocWithField(x::Int)
        finalizer(new(x)) do this
            add_finalization_count!(this.x)
        end
    end
end
mutable struct DoAllocWithFieldInter
    x::Int
end
function register_finalizer!(obj::DoAllocWithFieldInter)
    finalizer(obj) do this
        add_finalization_count!(this.x)
    end
end

function const_finalization(io)
    for i = 1:1000
        o = DoAllocWithField(1)
        safeprint(io, o.x)
    end
end
let src = code_typed1(const_finalization, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    const_finalization(IOBuffer())
    @test get_finalization_count() == 1000
end

# Test that a finalizer is not inlined if its object is stored in an object that is known
# elsewhere, and that a callee returns
mutable struct FinalizedInKnown; alive::Bool; end
mutable struct KnownContainer; x::Any; end
const known_container = KnownContainer(nothing)
@noinline finalize_in_known!(obj::FinalizedInKnown) = (obj.alive = false; nothing)
@noinline return_container(container::KnownContainer) = container
function store_in_returned()
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    return_container(known_container).x = obj
    nothing
end
# with `store_in_returned` inlined, the argument of `return_container` is the global itself
call_store_in_returned() = (store_in_returned(); nothing)
@eval function store_in_returned_literal()
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    return_container($known_container).x = obj
    nothing
end
let
    call_store_in_returned()
    @test known_container.x.alive
    store_in_returned_literal()
    @test known_container.x.alive
end

# The same if the object that it is stored in is a literal in the code, which nobody returns
@noinline store_in_container!(container::KnownContainer, @nospecialize(x)) = (container.x = x; nothing)
@eval function store_in_literal()
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    store_in_container!($known_container, obj)
end
@eval function store_in_selected_literal(c::Bool)
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    container = c ? $known_container : KnownContainer(nothing)
    container.x = obj
    nothing
end
let
    store_in_literal()
    @test known_container.x.alive
    store_in_selected_literal(true)
    @test known_container.x.alive
end

# The same if the container is taken out of another object, by this function or by a callee
mutable struct MutableOuter; container::KnownContainer; end
struct ImmutableOuter; container::KnownContainer; end
@noinline get_container(outer::ImmutableOuter) = outer.container
@noinline get_container(outer::Tuple{KnownContainer,Int}) = outer[1]
@noinline get_container(outer::Core.SimpleVector) = outer[1]::KnownContainer
@noinline get_known_svec(c::Bool) = c ? Core.svec(known_container) : Core.svec(KnownContainer(nothing))
@eval function store_in_loaded_literal()
    outer = MutableOuter($known_container)
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    outer.container.x = obj
    nothing
end
function store_in_unwrapped()
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    get_container(ImmutableOuter(known_container)).x = obj
    nothing
end
function store_in_tuple_element(i::Int)
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    get_container((known_container, i)).x = obj
    nothing
end
function store_in_svec_element(c::Bool)
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    get_container(get_known_svec(c)).x = obj
    nothing
end
# the callee has no effects, and a `SimpleVector` is identity-free
const known_container_svec = Core.svec(known_container)
@noinline maybe_get_container(outer::Core.SimpleVector, c::Bool) = c ? outer[1] : nothing
@noinline function store_in_known_svec!(@nospecialize(x), c::Bool)
    container = maybe_get_container(known_container_svec, c)
    container isa KnownContainer && (container.x = x)
    nothing
end
function store_in_known_svec_element(c::Bool)
    obj = FinalizedInKnown(true)
    finalizer(finalize_in_known!, obj)
    store_in_known_svec!(obj, c)
    nothing
end
let
    for store in (store_in_loaded_literal, store_in_unwrapped,
                  () -> store_in_tuple_element(1), () -> store_in_svec_element(true),
                  () -> store_in_known_svec_element(true))
        known_container.x = nothing
        store()
        @test known_container.x.alive
    end
end

# Test that finalizers that don't do anything are just erased from the IR
function useless_finalizer()
    x = Ref(1)
    finalizer(x) do x
        nothing
    end
    return x
end
let src = code_typed1(useless_finalizer, ())
    @test count(iscall((src, Core.finalizer)), src.code) == 0
    @test length(src.code) == 2
end

# tests finalizer inlining when def/uses involve control flow
function cfg_finalization1(io)
    for i = -999:1000
        o = DoAllocWithField(i)
        if i == 1000
            safeprint(io, o.x, '\n')
        elseif i > 0
            safeprint(io, o.x)
        end
    end
end
let src = code_typed1(cfg_finalization1, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization1(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization2(io)
    for i = -999:1000
        o = DoAllocWithField(1)
        o.x = i # with `setfield!`
        if i == 1000
            safeprint(io, o.x, '\n')
        elseif i > 0
            safeprint(io, o.x)
        end
    end
end
let src = code_typed1(cfg_finalization2, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization2(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization3(io)
    for i = -999:1000
        o = DoAllocWithFieldInter(i)
        register_finalizer!(o)
        if i == 1000
            safeprint(io, o.x, '\n')
        elseif i > 0
            safeprint(io, o.x)
        end
    end
end
let src = code_typed1(cfg_finalization3, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization3(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization4(io)
    for i = -999:1000
        o = DoAllocWithFieldInter(1)
        o.x = i # with `setfield!`
        register_finalizer!(o)
        if i == 1000
            safeprint(io, o.x, '\n')
        elseif i > 0
            safeprint(io, o.x)
        end
    end
end
let src = code_typed1(cfg_finalization4, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization4(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization5(io)
    for i = -999:1000
        o = DoAllocWithFieldInter(i)
        if i == 1000
            safeprint(io, o.x, '\n')
        elseif i > 0
            safeprint(io, o.x)
        end
        register_finalizer!(o)
    end
end
let src = code_typed1(cfg_finalization5, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization5(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization6(io)
    for i = -999:1000
        o = DoAllocWithField(0)
        if i == 1000
            o.x = i # with `setfield!`
        elseif i > 0
            safeprint(io, o.x, '\n')
        end
    end
end
let src = code_typed1(cfg_finalization6, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization6(IOBuffer())
    @test get_finalization_count() == 1000
end

function cfg_finalization7(io)
    for i = -999:1000
        o = DoAllocWithField(0)
        o.x = 0
        if i == 1000
            o.x = i # with `setfield!`
        end
        o.x = i
        if i == 999
            o.x = i
        end
        o.x = 0
        if i == 1000
            o.x = i
        end
    end
end
let src = code_typed1(cfg_finalization7, (IO,))
    @test count(isinvoke(:add_finalization_count!), src.code) == 1
end
let
    init_finalization_count!()
    cfg_finalization7(IOBuffer())
    @test get_finalization_count() == 1000
end

# Load forwarding with `finalizer` elision
let src = code_typed1((Int,)) do x
        xs = finalizer(Ref(x)) do obj
            @noinline
            Base.@assume_effects :nothrow :notaskstate :terminates_globally
            Core.println("finalizing: ", obj[])
        end
        Base.@assume_effects :nothrow @noinline println("xs[] = ", @inline xs[])
        return xs[]
    end
    @test count(iscall((src, getfield)), src.code) == 0
end
let src = code_typed1((Int,)) do x
        xs = finalizer(Ref(x)) do obj
            @noinline
            Base.@assume_effects :nothrow :notaskstate :terminates_globally
            Core.println("finalizing: ", obj[])
        end
        Base.@assume_effects :nothrow @noinline println("xs[] = ", @inline xs[])
        xs[] += 1
        return xs[]
    end
    @test count(iscall((src, getfield)), src.code) == 0
    @test count(iscall((src, setfield!)), src.code) == 1
end

# An inlined finalizer must run once for each time it is registered, after the last use of the
# object. This doesn't count calls by the GC.
function count_inlined_finalizers(@nospecialize(f), args...)
    Base.code_ircode(f, map(typeof, args)) # throws if the IR is invalid, instead of aborting
    prev = GC.enable(false)
    init_finalization_count!()
    f(args...)
    n = get_finalization_count()
    GC.enable(prev)
    return n
end
# so that an object can be the finalizer of another one
(o::DoAllocWithFieldInter)(::DoAllocWithFieldInter) = add_to_field!(o, 1)
@noinline add_to_field!(o, n) = (o.x += n; nothing)
@testset "insertion point of inlined finalizers" begin
    # the block after the last use is in a loop
    function f1(n)
        o = DoAllocWithField(1)
        n[] > 5 && (o.x = 2)
        while n[] > 0
            n[] -= 1
        end
    end
    @test count_inlined_finalizers(f1, Ref(3)) == 0
    # registered in a loop
    function f2(n)
        o = DoAllocWithFieldInter(1)
        @label again
        register_finalizer!(o)
        (n -= 1) > 0 && @goto again
        return o.x
    end
    @test count_inlined_finalizers(f2, 3) == 0
    # not always registered
    function f3(c)
        o = DoAllocWithFieldInter(1)
        c && register_finalizer!(o)
        return o.x
    end
    @test count_inlined_finalizers(f3, false) == 0
    # read or written after a block that is on all paths
    function f4(use, n)
        s = 0
        while true
            o = DoAllocWithField(1)
            n == 0 && return s
            s += use(o)
            n -= 1
        end
    end
    @test count_inlined_finalizers(f4, o -> o.x, 3) == 0
    @test count_inlined_finalizers(f4, o -> (o.x = 2), 3) == 0
    # registered and used in one block, with a call that may throw in between
    function f5()
        o = DoAllocWithField(1)
        yield()
        return o.x
    end
    @test count_inlined_finalizers(f5) == 0
    # The outer `try` is repeated after an exception. If this loop was written in `f6`, `o` would
    # get φ-nodes, and its finalizer would not be inlined anyway.
    @inline retry(f) = while true; try; return f(); catch; end; end
    function f6()
        o = DoAllocWithFieldInter(1)
        retry() do
            @inline
            try
                register_finalizer!(o)
                o.x = 2
                yield()
            catch
            end
            yield()
        end
    end
    @test count_inlined_finalizers(f6) == 0
    # one loop was left before, and the other one allocates a new object
    function f7()
        while true
            try
                o = DoAllocWithFieldInter(1)
                retry(yield)
                register_finalizer!(o)
                o.x = 2
                yield()
                return
            catch
            end
        end
    end
    @test count_inlined_finalizers(f7) == 2
    # a use in another block than the one that is on all paths (#65809)
    function f8(c1, c2)
        o = DoAllocWithField(1)
        c1 && @goto first
        c2 && @goto first
        @label last
        return o.x
        @label first
        o.x += 1
        @goto last
    end
    @test count_inlined_finalizers(f8, false, false) == 1
    # SROA inserts a φ-node for `y[]`
    function f9(c)
        y = Ref(0)
        o = DoAllocWithField(0)
        c ? (y[] = o.x = 1) : (y[] = o.x = 2)
        return y[]
    end
    @test count_inlined_finalizers(f9, true) == 1
    # The block has only φ-nodes. SROA replaces the one for `t`, and the finalizer needs a tuple.
    function f10(c, n)
        o = DoAllocWithFieldInter(0)
        finalizer((os...) -> add_finalization_count!((@inbounds os[1]).x), o)
        c ? (o.x = y = 1; t = (1, 2.0)) : (o.x = y = n; t = (n, 3.0))
        i = 0
        while i < n
            i += t[1] + y
        end
        return i
    end
    @test count_inlined_finalizers(f10, true, 2) == 1
    # an `r[]` that is never read is not an alias of `o`
    function f11()
        o = DoAllocWithField(1)
        r = Ref{Any}()
        r[] = o
        return
    end
    @test count_inlined_finalizers(f11) == 1
    # `o` is used in the finalizer of `o2`, which is inlined first, and after that. The two
    # finalizers can run in any order.
    function f12()
        o2 = DoAllocWithFieldInter(0)
        o = register_finalizer!(DoAllocWithFieldInter(0))
        finalizer(o, o2)
        add_to_field!(o, 10)
        return
    end
    @test count_inlined_finalizers(f12) in (10, 11)
    # the finalizer of `o2` is inlined in front of a `GotoIfNot`
    function f13(c)
        o2 = DoAllocWithFieldInter(0)
        o = register_finalizer!(DoAllocWithFieldInter(1))
        finalizer(o, o2)
        y = c ? (o2.x = 1; false) : (o2.x = 2; true)
        return y ? 1 : 2
    end
    @test count_inlined_finalizers(f13, true) in (1, 2)
    # `GC.@preserve` that is left early (#65628), unlike the one before it. The function resets the
    # count, so only a call after that counts.
    function f14()
        o = DoAllocWithField(1)
        GC.@preserve o o.x = 1
        GC.@preserve o return init_finalization_count!()
    end
    @test count_inlined_finalizers(f14) == 1
    # left early in the last iteration only
    function f15(n)
        o = DoAllocWithField(1)
        while true
            GC.@preserve o if n == 0
                o.x = 2
                return init_finalization_count!()
            end
            n -= 1
        end
    end
    @test count_inlined_finalizers(f15, 3) == 2
    # entered again from the code behind it
    function f16(n)
        o = DoAllocWithField(1)
        GC.@preserve o if n == 0
            @label inside
            return init_finalization_count!()
        end
        @goto inside
    end
    @test count_inlined_finalizers(f16, 1) == 1
    # `1 ÷ n` is also reached without the `GC.@preserve`
    function f17(n)
        if n > 0
            o = DoAllocWithField(1)
            GC.@preserve o (init_finalization_count!(); @goto out)
        end
        @label out
        return 1 ÷ n
    end
    @test count_inlined_finalizers(f17, 1) == 1
    # never left, so this can't be called
    function f18()
        o = DoAllocWithField(1)
        GC.@preserve o while true end
    end
    let src = code_typed1(f18, ())
        @test count(iscall((src, Core.finalizer)), src.code) == 1
    end
    # `h` still holds the object of the last iteration, before and after the next one is allocated
    function f19(n)
        h = Ref{Any}()
        while true
            GC.@preserve h (n -= 1)
            o = DoAllocWithField(1)
            h[] = o
            n > 0 || return
        end
    end
    @test count_inlined_finalizers(f19, 3) == 0
    function f20(n)
        h = Ref{Any}()
        while true
            o = DoAllocWithField(1)
            v = (h, n)
            GC.@preserve v (n -= 1)
            h[] = o
            n > 0 || return
        end
    end
    @test count_inlined_finalizers(f20, 3) == 0
    # this one is new in each iteration
    function f21(n)
        while true
            o = DoAllocWithField(1)
            h = Ref{Any}(o)
            GC.@preserve h (n -= 1)
            n > 0 || return
        end
    end
    @test count_inlined_finalizers(f21, 3) == 3
    # a `String` can't hold an object
    @noinline use_string(o::DoAllocWithField, s::String) = (o.x = 1; nothing)
    @noinline make_string(n) = Base.inferencebarrier("a")::String
    function f22(n)
        s = make_string(n)
        while true
            o = DoAllocWithField(1)
            use_string(o, s)
            (n -= 1) > 0 || return
        end
    end
    @test count_inlined_finalizers(f22, 3) == 3
end
# A finalizer that may not terminate could wait for what the function does after the last use.
function finalizer_with_loop(n)
    o = DoAllocWithFieldInter(n)
    finalizer(o -> while o.x > 0; o.x -= 1; add_finalization_count!(1); end, o)
    return
end
@test count_inlined_finalizers(finalizer_with_loop, 3) == 0

# optimize `[push!|pushfirst!](::Vector{Any}, x...)`
@testset "optimize `$f(::Vector{Any}, x...)`" for f = Any[push!, pushfirst!]
    @eval begin
        for T in [Int, Any]
            let src = code_typed1((Vector{T}, T)) do xs, x
                    $f(xs, x)
                end
                @test count(iscall((src, $f)), src.code) == 0
            end
            let effects = Base.infer_effects((Vector{T}, T)) do xs, x
                    $f(xs, x)
                end
                @test Compiler.Compiler.is_terminates(effects)
            end
            let src = code_typed1((Vector{T}, T, T)) do xs, x, y
                    $f(xs, x, y)
                end
                @test count(iscall((src, $f)), src.code) == 0
            end
        end
        let xs = Any[]
            $f(xs, :x, "y", 'z')
            @test xs[1] === :x
            @test xs[2] == "y"
            @test xs[3] === 'z'
        end
    end
end

using .Compiler: is_declared_inline, is_declared_noinline

# https://github.com/JuliaLang/julia/issues/45050
@testset "propagate :meta annotations to keyword sorter methods" begin
    # @inline, @noinline, @constprop
    let @inline f(::Any; x::Int=1) = 2x
        @test is_declared_inline(only(methods(f)))
        @test is_declared_inline(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
    end
    let @noinline f(::Any; x::Int=1) = 2x
        @test is_declared_noinline(only(methods(f)))
        @test is_declared_noinline(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
    end
    let Base.@constprop :aggressive f(::Any; x::Int=1) = 2x
        @test Compiler.is_aggressive_constprop(only(methods(f)))
        @test Compiler.is_aggressive_constprop(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
    end
    let Base.@constprop :none f(::Any; x::Int=1) = 2x
        @test Compiler.is_no_constprop(only(methods(f)))
        @test Compiler.is_no_constprop(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
    end
    # @nospecialize
    nospecialized(m::Method, i::Int) = m.nospecialize & (1 << (i-1)) != 0
    nospecialized(m::Method) = [nospecialized(m, i) for i in 1:m.nargs-1]
    let f(@nospecialize(A::Any); x::Int=1) = 2x
        @test nospecialized(only(methods(f))) == [true]
        @test nospecialized(only(methods(Core.kwcall, (Any, typeof(f), Vararg)))) == [false, false, true]
    end
    let f(::Any; x::Int=1) = (@nospecialize; 2x)
        @test nospecialized(only(methods(f))) == [true]
        @test nospecialized(only(methods(Core.kwcall, (Any, typeof(f), Vararg)))) == [true, true, true]
    end
    # Base.@assume_effects
    let Base.@assume_effects :notaskstate f(::Any; x::Int=1) = 2x
        @test Compiler.decode_effects_override(only(methods(f)).purity).notaskstate
        @test Compiler.decode_effects_override(only(methods(Core.kwcall, (Any, typeof(f), Vararg))).purity).notaskstate
    end
    # propagate multiple metadata also
    let @inline Base.@assume_effects :notaskstate Base.@constprop :aggressive f(::Any; x::Int=1) = (@nospecialize; 2x)
        @test is_declared_inline(only(methods(f)))
        @test Compiler.is_aggressive_constprop(only(methods(f)))
        @test is_declared_inline(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
        @test Compiler.is_aggressive_constprop(only(methods(Core.kwcall, (Any, typeof(f), Vararg))))
        @test nospecialized(only(methods(f))) == [true]
        @test nospecialized(only(methods(Core.kwcall, (Any, typeof(f), Vararg)))) == [true, true, true]
        @test Compiler.decode_effects_override(only(methods(f)).purity).notaskstate
        @test Compiler.decode_effects_override(only(methods(Core.kwcall, (Any, typeof(f), Vararg))).purity).notaskstate
    end
end

# Test that one opaque closure capturing another gets inlined properly.
function oc_capture_oc(z)
    oc1 = @opaque x->x
    oc2 = @opaque y->oc1(y)
    return oc2(z)
end
@test fully_eliminated(oc_capture_oc, (Int,))

# inlining with unmatched type parameters
@eval struct OldVal{T}
    (OV::Type{OldVal{T}})() where T = $(Expr(:new, :OV))
end
@test OldVal{0}() === OldVal{0}.instance
function with_unmatched_typeparam()
    f(x::OldVal{i}) where {i} = i
    r = 0
    for i = 1:10000
        r += f(OldVal{i}())
    end
    return r
end
let src = code_typed1(with_unmatched_typeparam)
    found = nothing
    for x in src.code
        if isexpr(x, :call) && length(x.args) == 1
            found = x
            break
        end
    end
    @test isnothing(found) context=(; source=src, statement=found)
end

function twice_sitofp(x::Int, y::Int)
    x = Base.sitofp(Float64, x)
    y = Base.sitofp(Float64, y)
    return (x, y)
end

# Test that semi-concrete eval can inline constant results
let src = code_typed1((Int,)) do x
        twice_sitofp(x, 2)
    end
    @test count(iscall((src, Base.sitofp)), src.code) == 1
end

# `@noinline` annotations with semi-concrete eval
let src = code_typed1((Int,)) do x
        @noinline twice_sitofp(x, 2)
    end
    @test count(isinvoke(:twice_sitofp), src.code) == 1
end

# `Base.@constprop :aggressive` forces semi-concrete eval, but it should still not be inlined
@noinline Base.@constprop :aggressive function twice_sitofp_noinline(x::Int, y::Int)
    x = Base.sitofp(Float64, x)
    y = Base.sitofp(Float64, y)
    return (x, y)
end

let src = code_typed1((Int,)) do x
        twice_sitofp_noinline(x, 2)
    end
    @test count(isinvoke(:twice_sitofp_noinline), src.code) == 1
end

# Test getfield modeling of Type{Ref{_A}} where _A
let getfield_tfunc(@nospecialize xs...) =
        Compiler.getfield_tfunc(Compiler.fallback_lattice, xs...)
    @test getfield_tfunc(Type, Core.Const(:parameters)) !== Union{}
    # the value may also be a `Union` or `UnionAll`, but those have no field `name`
    @test getfield_tfunc(Type{Tuple{Union{Int, Float64}, Int}}, Core.Const(:name)) === Core.Const(Tuple.name)
    @test getfield_tfunc(Type{Tuple{Any}}, Core.Const(:name)) === Core.Const(Tuple.name)
end
@test fully_eliminated(Base.ismutable, Tuple{Base.RefValue})

# TODO: Remove compute sparams for vararg_retrieval
fvarargN_inline(x::Tuple{Vararg{Int, N}}) where {N} = N
fvarargN_inline(args...) = fvarargN_inline(args)
let src = code_typed1(fvarargN_inline, (Tuple{Vararg{Int}},))
    @test_broken count(iscall((src, Core._compute_sparams)), src.code) == 0 &&
                 count(iscall((src, Core._svec_ref)), src.code) == 0 &&
                 count(iscall((src, Core.nfields)), src.code) == 1
end

# Test effect annotation of declined inline unionsplit
f_union_unmatched(x::Union{Nothing, Type{T}}) where {T} = nothing
let src = code_typed1((Any,)) do x
        if isa(x, Union{Nothing, Type})
            f_union_unmatched(x)
        end
        nothing
    end
    @test count(iscall((src, f_union_unmatched)), src.code) == 0
end

# modifyfield! handling
# =====================

isinvokemodify(y) = @nospecialize(x) -> isinvokemodify(y, x)
isinvokemodify(sym::Symbol, @nospecialize(x)) = isinvokemodify(mi->mi.def.name===sym, x)
isinvokemodify(pred::Function, @nospecialize(x)) = isexpr(x, :invoke_modify) && pred((x.args[1]::CodeInstance).def)

mutable struct Atomic{T}
    @atomic x::T
end
let src = code_typed1((Atomic{Int},)) do a
        @atomic a.x + 1
    end
    @test count(isinvokemodify(:+), src.code) == 1
end
let src = code_typed1((Atomic{Int},)) do a
        @atomic a.x += 1
    end
    @test count(isinvokemodify(:+), src.code) == 1
end
let src = code_typed1((Atomic{Int},)) do a
        @atomic a.x max 10
    end
    @test count(isinvokemodify(:max), src.code) == 1
end
# simple union split handling
mymax(x::T, y::T) where T<:Real = max(x, y)
mymax(x::T, y::Real) where T<:Real = convert(T, max(x, y))::T
let src = code_typed1((Atomic{Int},Union{Int,Float64})) do a, b
        @atomic a.x mymax b
    end
    @test count(isinvokemodify(:mymax), src.code) == 2
end
global x_global_inc::Int = 1
let src = code_typed1(()) do
        @atomic (@__MODULE__).x_global_inc += 1
    end
    @test count(isinvokemodify(:+), src.code) == 1
end
let src = code_typed1((Ptr{Int},)) do a
        unsafe_modify!(a, +, 1)
    end
    @test count(isinvokemodify(:+), src.code) == 1
end
let src = code_typed1((AtomicMemoryRef{Int},)) do a
        Core.memoryrefmodify!(a, +, 1, :sequentially_consistent, true)
    end
    @test count(isinvokemodify(:+), src.code) == 1
end
# irinterp must accept an `:invoke_modify` with a constant argument
Base.@assume_effects :foldable function irinterp_invoke_modify(x, y)
    a = Atomic{Int}(x)
    @atomic a.x += y
    return @atomic a.x
end
let f = x -> irinterp_invoke_modify(x, 3)
    @test count(isinvokemodify(:+), code_typed1(f, (Int,)).code) == 1
    @test f(4) == 7
end

# `invokemodify` should run the exact CodeInstance key and not re-dispatch:
# there is no surface syntax for doing a `modify*` builtin with an invoke instead of a call,
# but it could be useful for foreign abstract interpreters, so we build an OpaqueClosure in order to test this.
modify_target_op(a::Integer, b::Int) = a + b
modify_target_op(a::Int, b::Int) = a * b
mutable struct ModifyTargetBox
    x::Int
end
global modify_target_global::Int = 3
function modify_target_oc(@nospecialize(f), @nospecialize(t))
    # rewrite the :invoke_modify call to invoke a different MethodInstance than originally specified semantically
    # (which is constructed here to have the same effects and types)
    ir = only(Base.code_ircode(f, t))[1]
    target = Base.specialize_method(which(modify_target_op, (Integer, Int)),
                                    Tuple{typeof(modify_target_op), Int, Int}, Core.svec())
    stmts = filter(isinvokemodify(:modify_target_op), ir.stmts.stmt)
    @test length(stmts) == 1
    only(stmts).args[1] = target
    ir.argtypes[1] = Tuple{}
    return Core.OpaqueClosure(ir)
end
let b = ModifyTargetBox(3)
    @test modify_target_oc((ModifyTargetBox,)) do b
            modifyfield!(b, :x, modify_target_op, 2)
        end(b) === (3 => 5)
    @test modify_target_oc((ModifyTargetBox, Symbol)) do b, o
            modifyfield!(b, :x, modify_target_op, 2, o)
        end(b, :not_atomic) === (5 => 7)
end
let mem = Memory{Int}(undef, 1)
    mem[1] = 3
    @test modify_target_oc((MemoryRef{Int}, Symbol)) do m, o
            Core.memoryrefmodify!(m, modify_target_op, 2, o, true)
        end(memoryref(mem), :not_atomic) === (3 => 5)
end
let r = Ref(3)
    GC.@preserve r begin
        p = Base.unsafe_convert(Ptr{Int}, r)
        @test modify_target_oc((Ptr{Int},)) do p
                Core.Intrinsics.atomic_pointermodify(p, modify_target_op, 2, :sequentially_consistent)
            end(p) === (3 => 5)
        @test modify_target_oc((Ptr{Int}, Symbol)) do p, o
                Core.Intrinsics.atomic_pointermodify(p, modify_target_op, 2, o)
            end(p, :sequentially_consistent) === (5 => 7)
    end
end
@test modify_target_oc(()) do
        modifyglobal!(@__MODULE__, :modify_target_global, modify_target_op, 2)
    end() === (3 => 5)

# Core._task handling
# ===================
# Test that _task inlines properly with const prop
f_task_invoke() = 42
let src = code_typed1(()) do
        return Task(f_task_invoke)
    end
    m = which(f_task_invoke, ())
    @test count(e -> begin
            if iscall((src, Core._task), e) && e isa Expr && e.head === :call && length(e.args) == 4
                ci = e.args[4]
                if ci isa CodeInstance && ci.def.def === m
                    return true
                end
            end
            return false
        end, src.code) == 1
end

# Test that no invoke target is injected when the single method match does not fully
# cover the argument type: the task must fall back to generic dispatch so that
# non-callable bodies still raise a MethodError when the task runs.
abstract type TaskCallable end
struct TaskCallableImpl <: TaskCallable end
(::TaskCallableImpl)() = 1
let src = code_typed1((TaskCallable,)) do f
        return Task(f)
    end
    @test count(e -> iscall((src, Core._task), e) && length((e::Expr).args) == 3, src.code) == 1
end

# Test that task_result_type gets inlined to its constant value
let src = code_typed1((Task,)) do t; Core.task_result_type(t); end
    # Should be inlined to the `Any` constant, with no call to task_result_type
    @test count(iscall((src, Core.task_result_type)), src.code) == 0
    @test src.code[end] == ReturnNode(Any)
end
let src = code_typed1((Union{Task,Int},)) do t; Core.task_result_type(t); end
    # The Int path throws, so the call cannot be folded away.
    @test count(iscall((src, Core.task_result_type)), src.code) == 1
end
for src in (
        code_typed1((Int,)) do i; Core.task_result_type(i); end,
        code_typed1(()) do; Core.task_result_type(); end,
        code_typed1((Task,Task)) do t, u; Core.task_result_type(t, u); end)
    # Invalid argument types and arities must retain the throwing call.
    @test count(iscall((src, Core.task_result_type)), src.code) == 1
end

# apply `ssa_inlining_pass` multiple times
func_mul_int(a::Int, b::Int) = Core.Intrinsics.mul_int(a, b)
multi_inlining1(a::Int, b::Int) = @noinline func_mul_int(a, b)
let i::Int, continue_::Bool
    interp = Compiler.NativeInterpreter()
    # check if callsite `@noinline` annotation works
    ir, = only(Base.code_ircode(multi_inlining1, (Int,Int); optimize_until="CC: INLINING", interp))
    i = findfirst(isinvoke(:func_mul_int), ir.stmts.stmt)
    @test i !== nothing
    # now delete the callsite flag, and see the second inlining pass can inline the call
    ir.stmts[i][:flag] &= ~Compiler.IR_FLAG_NOINLINE
    inlining = Compiler.InliningState(interp)
    ir = Compiler.ssa_inlining_pass!(ir, inlining, false)
    @test findfirst(isinvoke(:func_mul_int), ir.stmts.stmt) === nothing
    @test (i = findfirst(iscall((ir, Core.Intrinsics.mul_int)), ir.stmts.stmt)) !== nothing
    lins = Compiler.IRShow.buildLineInfoNode(ir.debuginfo, nothing, i)
    @test (continue_ = length(lins) == 2) # :multi_inlining1 -> :func_mul_int
    if continue_
        def1 = lins[1].method
        @test def1 isa Core.MethodInstance && def1.def.name === :multi_inlining1
        def2 = lins[2].method
        @test def2 isa Core.MethodInstance && def2.def.name === :func_mul_int
    end
end

call_func_mul_int(a::Int, b::Int) = @noinline func_mul_int(a, b)
multi_inlining2(a::Int, b::Int) = call_func_mul_int(a, b)
let i::Int, continue_::Bool
    interp = Compiler.NativeInterpreter()
    # check if callsite `@noinline` annotation works
    ir, = only(Base.code_ircode(multi_inlining2, (Int,Int); optimize_until="CC: INLINING", interp))
    i = findfirst(isinvoke(:func_mul_int), ir.stmts.stmt)
    @test i !== nothing
    # now delete the callsite flag, and see the second inlining pass does not inline the call, since inference recorded it should not
    ir.stmts[i][:flag] &= ~Compiler.IR_FLAG_NOINLINE
    inlining = Compiler.InliningState(interp)
    ir = Compiler.ssa_inlining_pass!(ir, inlining, false)
    @test findfirst(isinvoke(:func_mul_int), ir.stmts.stmt) !== nothing
    @test findfirst(iscall((ir, Core.Intrinsics.mul_int)), ir.stmts.stmt) === nothing
end

# Test special purpose inliner for Core.ifelse
f_ifelse_1(a, b) = Core.ifelse(true, a, b)
f_ifelse_2(a, b) = Core.ifelse(false, a, b)
f_ifelse_3(a, b) = Core.ifelse(a, true, b)

@test fully_eliminated(f_ifelse_1, Tuple{Any, Any}; retval=Core.Argument(2))
@test fully_eliminated(f_ifelse_2, Tuple{Any, Any}; retval=Core.Argument(3))
@test !fully_eliminated(f_ifelse_3, Tuple{Any, Any})

# inline_splatnew for abstract `NamedTuple`
@eval construct_splatnew(T, fields) = $(Expr(:splatnew, :T, :fields))
for tt = Any[(Int,Int), (Integer,Integer), (Any,Any)]
    let src = code_typed1(tt) do a, b
            construct_splatnew(NamedTuple{(:a,:b),typeof((a,b))}, (a,b))
        end
        @test count(issplatnew, src.code) == 0
        @test count(isnew, src.code) == 1
    end
end

# optimize away `NamedTuple`s used for handling `@nospecialize`d keyword-argument
# https://github.com/JuliaLang/julia/pull/47059
abstract type TestCallInfo end
struct TestNewInstruction
    stmt::Any
    type::Any
    info::TestCallInfo
    line::Int32
    flag::UInt8
    function TestNewInstruction(@nospecialize(stmt), @nospecialize(type), @nospecialize(info::TestCallInfo),
                            line::Int32, flag::UInt8)
        return new(stmt, type, info, line, flag)
    end
end
@nospecialize
function TestNewInstruction(newinst::TestNewInstruction;
    stmt=newinst.stmt,
    type=newinst.type,
    info::TestCallInfo=newinst.info,
    line::Int32=newinst.line,
    flag::UInt8=newinst.flag)
    return TestNewInstruction(stmt, type, info, line, flag)
end
@specialize
let src = code_typed1((TestNewInstruction,Any,Any,TestCallInfo)) do newinst, stmt, type, info
        TestNewInstruction(newinst; stmt, type, info)
    end
    @test count(issplatnew, src.code) == 0
    @test count(iscall((src,NamedTuple)), src.code) == 0
    @test count(isnew, src.code) == 1
end

# Test that inlining can still use nothrow information from concrete-eval
# even if the result itself is too big to be inlined, and nothrow is not
# known without concrete-eval
const THE_BIG_TUPLE = ntuple(identity, 1024);
function return_the_big_tuple(err::Bool)
    err && error("BAD")
    return THE_BIG_TUPLE
end
@test fully_eliminated() do
    return_the_big_tuple(false)[1]
end
@test fully_eliminated() do
    @inline return_the_big_tuple(false)[1]
end

# inlineable but removable call should be eligible for DCE
Base.@assume_effects :removable @inline function inlineable_effect_free(a::Float64)
    a == Inf && return zero(a)
    return sin(a) + cos(a)
end
@test fully_eliminated((Float64,)) do a
    b = inlineable_effect_free(a)
    c = inlineable_effect_free(b)
    nothing
end

# https://github.com/JuliaLang/julia/issues/47374
function f47374(x)
    [f47374(i, x) for i in 1:1]
end
function f47374(i::Int, x)
    return 1.0
end
@test f47374(rand(1)) == Float64[1.0]

# compiler should recognize effectful :static_parameter
# https://github.com/JuliaLang/julia/issues/45490
issue45490_1(x::Union{T, Nothing}, y::Union{T, Nothing}) where {T} = T
issue45490_2(x::Union{T, Nothing}, y::Union{T, Nothing}) where {T} = (typeof(T); nothing)
for f = (issue45490_1, issue45490_2)
    src = code_typed1(f, (Any,Any))
    @test any(src.code) do @nospecialize x
        isexpr(x, :static_parameter)
    end
    @test_throws UndefVarError f(nothing, nothing)
end

# inline effect-free :static_parameter, required for semi-concrete interpretation accuracy
# https://github.com/JuliaLang/julia/issues/47349
function make_issue47349(::Val{N}) where {N}
    pickargs(::Val{N}) where {N} = (@nospecialize(x::Tuple)) -> x[N]
    return pickargs(Val{N-1}())
end
let src = code_typed1(make_issue47349(Val{4}()), (Any,))
    @test !any(src.code) do @nospecialize x
        isexpr(x, :static_parameter)
    end
    @test Base.return_types((Int,)) do x
        make_issue47349(Val(4))((x,nothing,Int))
    end |> only == Core.TypeEgal{Int}
end

# JIT preparation should keep resolved invoke edges so inlined Type-argument
# calls do not allocate.
struct FastReadBuffer62001
    data::Vector{UInt8}
    position::Base.RefValue{Int}
end
FastReadBuffer62001() = FastReadBuffer62001(UInt8[0x01, 0x02], Ref(0))
@inline function read_byte62001(buf::FastReadBuffer62001, ::Type{UInt8})
    nextpos = buf.position[] + 1
    nextpos > length(buf.data) && throw(EOFError())
    buf.position[] = nextpos
    @inbounds return buf.data[nextpos]
end
let buf = FastReadBuffer62001()
    let src = code_typed1(Base.allocated,
            Tuple{typeof(read_byte62001), FastReadBuffer62001, Core.TypeEgal{UInt8}})
        @test count(src.code) do @nospecialize x
            Meta.isexpr(x, :invoke) &&
            (x.args[1]::Core.CodeInstance).def.specTypes ==
                Tuple{typeof(read_byte62001), FastReadBuffer62001, Core.TypeEgal{UInt8}}
        end == 1
    end
    for _ in 1:5
        buf.position[] = 0
        read_byte62001(buf, UInt8)
    end
    for _ in 1:5
        buf.position[] = 0
        Base.allocated(read_byte62001, buf, UInt8)
    end
    buf.position[] = 0
    @test Base.allocated(read_byte62001, buf, UInt8) == 0
end

# A method that declares a concrete `Type{X}` slot has one compiled specialization,
# shared by runtime dispatch and inferred calls (#63611)
struct SharedCtor63611
    n::Int
end
@noinline SharedCtor63611(s::String) = SharedCtor63611(length(s))
@noinline shared_ctor_caller63611(s::String) = SharedCtor63611(s)
let m = only(methods(SharedCtor63611, (String,)))
    @test Base.invokelatest(SharedCtor63611, "abc").n == 3
    @test Base.invokelatest(shared_ctor_caller63611, "abc").n == 3
    compiled = Any[mi.specTypes for mi in Base.specializations(m)
                   if isdefined(mi, :cache) && mi.cache.invoke != C_NULL]
    @test compiled == Any[Tuple{Core.TypeEgal{SharedCtor63611}, String}]
end

# Non-inlined constructor calls honor `@nospecialize`
struct NoSpecializeCtor63611
    a::Any
end
NoSpecializeCtor63611(@nospecialize(a), i::Int) = (@noinline; NoSpecializeCtor63611(a))
let src = code_typed1((Vector{Float32},)) do v
        NoSpecializeCtor63611(v, 1)
    end
    @test count(src.code) do @nospecialize x
        Meta.isexpr(x, :invoke) &&
        (x.args[1]::Core.CodeInstance).def.specTypes ==
            Tuple{Core.TypeEgal{NoSpecializeCtor63611}, Any, Int}
    end == 1
end

# A callee that takes a type in an unspecialized slot is compiled once
struct TypeArgWrapper63611{S} end
@noinline type_arg_nparams63611(T, w) = length(T.parameters) + w
type_arg_outer63611(::Type{TypeArgWrapper63611{S}}, w) where {S} = type_arg_nparams63611(S, w)
let types = (Tuple{Int}, Tuple{Float64}, Tuple{Int,Int}, Tuple{String})
    for T in types
        @test Base.invokelatest(type_arg_outer63611, TypeArgWrapper63611{T}, 1) == length(T.parameters) + 1
    end
    @test count(Base.specializations(only(methods(type_arg_nparams63611)))) do mi
        isdefined(mi, :cache) && mi.cache.invoke != C_NULL
    end == 1
end

# Test that irinterp can make use of constant results even if they're big
# Check that pure functions with non-inlineable results still get deleted
struct BigSemi
    x::NTuple{1024, Int}
end
@Base.assume_effects :total @noinline make_big_tuple(x::Int) = ntuple(x->x+1, 1024)::NTuple{1024, Int}
BigSemi(y::Int, x::Int) = BigSemi(make_big_tuple(x))
function elim_full_ir(y)
    bs = BigSemi(y, 10)
    return Val{bs.x[1]}()
end

@test fully_eliminated(elim_full_ir, Tuple{Int})

# union splitting should account for uncovered call signature
# https://github.com/JuliaLang/julia/issues/48397
f48397(::Bool) = :ok
f48397(::Tuple{String,String}) = :ok
let src = code_typed1((Union{Bool,Tuple{String,Any}},)) do x
        f48397(x)
    end
    @test any(iscall((src, Core.throw_methoderror)), src.code) # fallback method error)
end
g48397::Union{Bool,Tuple{String,Any}} = ("48397", 48397)
let res = @test_throws MethodError let
        Base.Experimental.@force_compile
        f48397(g48397)
    end
    err = res.value
    @test err.f === f48397 && err.args === (g48397,)
end
let res = @test_throws MethodError let
        Base.Experimental.@force_compile
        convert(Union{Bool,Tuple{String,String}}, g48397)
    end
    err = res.value
    @test err.f === convert && err.args === (Union{Bool,Tuple{String,String}}, g48397)
end

# https://github.com/JuliaLang/julia/issues/49050
abstract type Issue49050AbsTop{T,N} end
abstract type Issue49050Abs1{T, N} <: Issue49050AbsTop{T,N} end
abstract type Issue49050Abs2{T} <: Issue49050Abs1{T,3} end
struct Issue49050Concrete{T} <: Issue49050Abs2{T}
    x::T
end
issue49074(::Type{Issue49050AbsTop{T,N}}) where {T,N} = Issue49050AbsTop{T,N}
Base.@assume_effects :foldable issue49074(::Type{C}) where {C<:Issue49050AbsTop} = issue49074(supertype(C))
let src = code_typed1() do
        issue49074(Issue49050Concrete)
    end
    @test any(isinvoke(:issue49074), src.code)
end
let result = @test_throws MethodError issue49074(Issue49050Concrete)
    @test result.value.f === issue49074
    @test result.value.args === (Any,)
end

# inlining of `TypeName`
@test fully_eliminated() do
    Ref.body.name
end

# Regression for finalizer inlining with more complex control flow
global finalizer_escape::Int = 0
mutable struct FinalizerEscapeTest
    x::Int
    function FinalizerEscapeTest()
        this = new(0)
        finalizer(this) do this
            global finalizer_escape
            finalizer_escape = this.x
        end
        return this
    end
end

function run_finalizer_escape_test1(b1, b2)
    x = FinalizerEscapeTest()
    x.x = 1
    if b1
        x.x = 2
    end
    if b2
        Base.donotdelete(b2)
    end
    x.x = 3
    return nothing
end

function run_finalizer_escape_test2(b1, b2)
    x = FinalizerEscapeTest()
    x.x = 1
    if b1
        x.x = 2
    end
    x.x = 3
    return nothing
end

for run_finalizer_escape_test in (run_finalizer_escape_test1, run_finalizer_escape_test2)
    global finalizer_escape::Int = 0

    let src = code_typed1(run_finalizer_escape_test, Tuple{Bool, Bool})
        # `reformulate_globals_pass!` rewrites the resolved default `setglobal!` store to
        # an `Expr(:(=), ::Core.BindingPartition, value)` form.
        @test any(x -> iscall((src, Core.setglobal!))(x) ||
                       (Meta.isexpr(x, :(=)) && isa(x.args[1], Core.BindingPartition)), src.code)
    end

    let
        run_finalizer_escape_test(true, true)
        @test finalizer_escape == 3
    end
end

# `compilesig_invokes` inlining option
@newinterp NoCompileSigInvokes
Compiler.OptimizationParams(::NoCompileSigInvokes) =
    Compiler.OptimizationParams(; compilesig_invokes=false)
@noinline no_compile_sig_invokes(@nospecialize x) = (x !== Any && !Base.has_free_typevars(x))
# test the single dispatch candidate case
let src = code_typed1((Type,)) do x
        no_compile_sig_invokes(x)
    end
    @test count(src.code) do @nospecialize x
        isinvoke(:no_compile_sig_invokes, x) &&
        (x.args[1]::Core.CodeInstance).def.specTypes == Tuple{typeof(no_compile_sig_invokes),Any}
    end == 1
end
let src = code_typed1((Type,); interp=NoCompileSigInvokes()) do x
        no_compile_sig_invokes(x)
    end
    @test count(src.code) do @nospecialize x
        isinvoke(:no_compile_sig_invokes, x) &&
        (x.args[1]::Core.CodeInstance).def.specTypes == Tuple{typeof(no_compile_sig_invokes),Type}
    end == 1
end
# test the union split case
let src = code_typed1((Union{DataType,UnionAll},)) do x
        no_compile_sig_invokes(x)
    end
    @test count(src.code) do @nospecialize x
        isinvoke(:no_compile_sig_invokes, x) &&
        (x.args[1]::Core.CodeInstance).def.specTypes == Tuple{typeof(no_compile_sig_invokes),Any}
    end == 2
end
let src = code_typed1((Union{DataType,UnionAll},); interp=NoCompileSigInvokes()) do x
        no_compile_sig_invokes(x)
    end
    @test count(src.code) do @nospecialize x
        isinvoke(:no_compile_sig_invokes, x) &&
        (x.args[1]::Core.CodeInstance).def.specTypes == Tuple{typeof(no_compile_sig_invokes),DataType}
    end == 1
    @test count(src.code) do @nospecialize x
        isinvoke(:no_compile_sig_invokes, x) &&
        (x.args[1]::Core.CodeInstance).def.specTypes == Tuple{typeof(no_compile_sig_invokes),UnionAll}
    end == 1
end

# https://github.com/JuliaLang/julia/issues/50612
f50612(x) = UInt32(x)
@test all(!isinvoke(:UInt32),get_code(f50612,Tuple{Char}))

# move inlineable constant values into statement position during `compact!`-ion
# so that we don't inline DCE-eligibile calls
Base.@assume_effects :nothrow function erase_before_inlining(x, y)
    z = sin(y)
    if x
        return "julia"
    end
    return z
end
@test fully_eliminated((Float64,); retval=5) do y
    length(erase_before_inlining(true, y))
end
@test fully_eliminated((Float64,); retval=(5,5)) do y
    z = erase_before_inlining(true, y)
    return length(z), length(z)
end

# continue const-prop' when concrete-eval result is too big
const THE_BIG_TUPLE_2 = ntuple(identity, 1024)
return_the_big_tuple2(a) = (a, THE_BIG_TUPLE_2)
let src = code_typed1() do
        return return_the_big_tuple2(42)[2]
    end
    @test count(isinvoke(:return_the_big_tuple2), src.code) == 0
end
let src = code_typed1() do
        return iterate(("1", '2'), 1)
    end
    @test count(isinvoke(:iterate), src.code) == 0
end

function issue53062(cond)
    x = Ref{Int}(0)
    if cond
        x[] = x
    else
        return -1
    end
end
@test !Compiler.is_nothrow(Base.infer_effects(issue53062, (Bool,)))
@test issue53062(false) == -1
@test_throws MethodError issue53062(true)

struct Issue52644
    tuple::Type{<:Tuple}
end
issue52644(::DataType) = :DataType
issue52644(::UnionAll) = :UnionAll
let ir = Base.code_ircode((Issue52644,); optimize_until="CC: INLINING") do t
        issue52644(t.tuple)
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    irfunc = Core.OpaqueClosure(ir)
    @test irfunc(Issue52644(Tuple{})) === :DataType
    @test irfunc(Issue52644(Tuple{<:Integer})) === :UnionAll
end
issue52644_single(x::DataType) = :DataType
let ir = Base.code_ircode((Issue52644,); optimize_until="CC: INLINING") do t
        issue52644_single(t.tuple)
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    irfunc = Core.OpaqueClosure(ir)
    @test irfunc(Issue52644(Tuple{})) === :DataType
    @test_throws MethodError irfunc(Issue52644(Tuple{<:Integer}))
end

foo_split(x::Float64) = 1
foo_split(x::Int) = 2
bar_inline_error() = foo_split(nothing)
bar_split_error() = foo_split(Core.compilerbarrier(:type,nothing))

let src = code_typed1(bar_inline_error, Tuple{})
    # Should inline method errors
    @test count(iscall((src, foo_split)), src.code) == 0
    @test count(iscall((src, Core.throw_methoderror)), src.code) > 0
end
let src = code_typed1(bar_split_error, Tuple{})
    # Should inline method errors
    @test count(iscall((src, foo_split)), src.code) == 0
    @test count(iscall((src, Core.throw_methoderror)), src.code) > 0
end

# finalizer inlining with EA
mutable struct ForeignBuffer{T}
    const ptr::Ptr{T}
end
mutable struct ForeignBufferChecker
    @atomic finalized::Bool
end
const foreign_buffer_checker = ForeignBufferChecker(false)
function foreign_alloc(::Type{T}, length) where T
    ptr = Libc.malloc(sizeof(T) * length)
    ptr = Base.unsafe_convert(Ptr{T}, ptr)
    obj = ForeignBuffer{T}(ptr)
    return finalizer(obj) do obj
        Base.@assume_effects :notaskstate :nothrow :terminates_globally
        @atomic foreign_buffer_checker.finalized = true
        Libc.free(obj.ptr)
    end
end
function f_EA_finalizer(N::Int)
    workspace = foreign_alloc(Float64, N)
    GC.@preserve workspace begin
        (;ptr) = workspace
        Base.@assume_effects :nothrow @noinline println(devnull, "ptr = ", ptr)
    end
end
let src = code_typed1(foreign_alloc, (Type{Float64},Int,))
    @test count(iscall((src, Core.finalizer)), src.code) == 1
end
let src = code_typed1(f_EA_finalizer, (Int,))
    @test count(iscall((src, Core.finalizer)), src.code) == 0
end
let;Base.Experimental.@force_compile
    f_EA_finalizer(42000)
    @test foreign_buffer_checker.finalized
end

# A number that a callee without effects returns isn't an alias of its argument
@noinline kind_of_buffer(x, c::Bool) = x isa ForeignBuffer ? (c ? 1 : 2) : 3
f_EA_finalizer_number(N::Int, c::Bool) = kind_of_buffer(foreign_alloc(Float64, N), c)
let src = code_typed1(f_EA_finalizer_number, (Int,Bool))
    @test count(iscall((src, Core.finalizer)), src.code) == 0
end

# JuliaLang/julia#56422:
# EA-based finalizer inlining should not result in an invalid IR in the existence of `PhiNode`s
function issue56422(cnd::Bool, N::Int)
    if cnd
        workspace = foreign_alloc(Float64, N)
    else
        workspace = foreign_alloc(Float64, N+1)
    end
    GC.@preserve workspace begin
        (;ptr) = workspace
        Base.@assume_effects :nothrow @noinline println(devnull, "ptr = ", ptr)
    end
end
let src = code_typed1(issue56422, (Bool,Int,))
    @test_broken count(iscall((src, Core.finalizer)), src.code) == 0
end

# Test that inlining doesn't unnecessarily move things to statement position
@noinline f_noinline_invoke(x::Union{Symbol,Nothing}=nothing) = Core.donotdelete(x)
g_noinline_invoke(x) = f_noinline_invoke(x)
let src = code_typed1(g_noinline_invoke, (Union{Symbol,Nothing},))
    @test !any(@nospecialize(x)->isa(x,GlobalRef), src.code)
end

path = Ref{Symbol}(:unknown)
function f59018_generator(x)
    if @generated
        # a runtime-dispatched type-valued argument reaches the generator as the
        # egality kind `Core.TypeEgal{T}`; by-type expansion uses `Type{T}`
        if x isa Core.TypeEq || x isa Core.TypeEgal
            path[] = :generator
            return Core.sizeof(Base.type_parameter(x))
        end
    else
        path[] = :fallback
        return Core.sizeof(x isa Union{Core.TypeEq, Core.TypeEgal} ? Base.type_parameter(x) : x.parameters[1])
    end
end
f59018() = f59018_generator(Base.inferencebarrier(Int64))
let src = code_typed1(f59018, ())
    # We should hit a dynamic dispatch, because not enough information
    # is available to expand the generator during compilation.
    @test iscall((src, f59018_generator), src.code[end - 1])
    @test path[] === :unknown
    @test f59018() === 8
    @test path[] === :generator
end

# https://github.com/JuliaLang/julia/issues/58915
f58915(nt) = @inline Base.setindex(nt, 2, :next)
# This function should fully-inline, i.e. it should have only built-in / intrinsic calls
# and no invokes or dynamic calls of user code
let src = code_typed1(f58915, Tuple{@NamedTuple{next::UInt32,prev::UInt32}})
    # Any calls should be built-in calls
    @test count(iscall(f->!isa(singleton_type(argextype(f, src)), Core.Builtin)), src.code) == 0
    # There should be no invoke at all
    @test count(isinvoke(Returns(true)), src.code) == 0
end

# https://github.com/JuliaLang/julia/issues/58915#issuecomment-3061421895
let src = code_typed1(Base.setindex, (@NamedTuple{next::UInt32,prev::UInt32}, Int, Symbol))
    @test count(isinvoke(:merge_fallback), src.code) == 0
    @test count(iscall((src, Base.merge_fallback)), src.code) == 0
end

# @nospecialize annotation on uunamed arguments
# https://github.com/JuliaLang/julia/issues/44428
@noinline _issue44428_1(@nospecialize _::Any) = println(Base.inferencebarrier(0))
@noinline _issue44428_2(@nospecialize ::Any) = println(Base.inferencebarrier(0))
@noinline _issue44428_3(@nospecialize _) = println(Base.inferencebarrier(0))
function issue44428(x)
    _issue44428_1(x)
    _issue44428_2(x)
    _issue44428_3(x)
end
let src = code_typed1(issue44428, (Any,))
    @test count(isinvoke(:_issue44428_1), src.code) == 1
    @test count(isinvoke(:_issue44428_2), src.code) == 1
    @test count(isinvoke(:_issue44428_3), src.code) == 1
    @test count(x->Meta.isexpr(x,:call), src.code) == 0
end

# issue #61552
let mi = Compiler.specialize_method(only(methods(ndims, (Matrix{Float64},))),
        Tuple{typeof(ndims), Matrix{Float64}}, Core.svec())
    codeinst = getcacheci(mi)::Core.CodeInstance
    @test Compiler.use_const_api(codeinst)
    @test codeinst.inferred === nothing
    interp = Compiler.NativeInterpreter()
    @test Compiler.ci_get_source(interp, codeinst) isa Core.CodeInfo
end


# `statement_cost` prices the reformulated global-access builtin calls via their registered
# tfunc cost: `getglobal_partition` reads are free (matching plain `getglobal`), and the
# `setglobal_partition` store matches the store builtins' tfunc cost, as does the `:(=)` form.
let m = Module()
    Core.eval(m, :(global gcost::Int = 0))
    gr = GlobalRef(m, :gcost)
    b = convert(Core.Binding, gr)
    part = Base.lookup_binding_partition(Base.get_world_counter(), b)
    src = code_typed(() -> nothing, ())[1][1]
    params = Compiler.OptimizationParams()
    sptypes = Compiler.VarState[]
    getcall = Expr(:call, GlobalRef(Core, :getglobal_partition), QuoteNode(gr), QuoteNode(part),
                   QuoteNode(:acquire))
    setcall = Expr(:call, GlobalRef(Core, :setglobal_partition), QuoteNode(part), 0,
                   QuoteNode(:release))
    @test Compiler.statement_cost(getcall, -1, src, sptypes, params) ==
          Compiler.T_FFUNC_COST[Compiler.find_tfunc(Core.getglobal_partition)] == 0
    store_cost = Compiler.statement_cost(setcall, -1, src, sptypes, params)
    assign_cost = Compiler.statement_cost(Expr(:(=), part, 0), -1, src, sptypes, params)
    @test store_cost == Compiler.T_FFUNC_COST[Compiler.find_tfunc(Core.setglobal_partition)]
    @test assign_cost == Compiler.T_FFUNC_COST[Compiler.find_tfunc(Core.setglobal!)]
end

# `muladd` and `fma` must not cost more than the multiplication and addition they replace, or
# `evalpoly` is inlined for fewer coefficients than Horner's rule written out with `*` and `+`
let cost(f) = Compiler.T_IFUNC_COST[Int(reinterpret(Int32, f)) + 1]
    mul_add_cost = cost(Core.Intrinsics.mul_float) + cost(Core.Intrinsics.add_float)
    @test cost(Core.Intrinsics.muladd_float) <= mul_add_cost
    @test cost(Core.Intrinsics.fma_float) <= mul_add_cost
end
let src = code_typed1((x, p) -> evalpoly(x, p), (Float64, NTuple{20,Float64}))
    @test count(isinvoke(:evalpoly), src.code) == 0
    @test count(iscall((src, Core.Intrinsics.muladd_float)), src.code) == 19
end

# `typename` of a non-constant `DataType` is inlined rather than left as a dynamic call,
# and still folds for a constant argument
let src = code_typed1((DataType,)) do x
        Base.typename(x)
    end
    @test count(iscall((src, Core.typename)), src.code) == 0
    @test fully_eliminated(; retval=Int.name) do
        Base.typename(Int)
    end
end

# a concrete result that retains the `:inaccessiblememonly` taint of the call can still be
# inlined as a constant (JuliaLang/julia#64412)
const constant_some_any1 = Some{Any}(1)
const constant_some_any2 = Some{Any}(2)
pick_constant_some_any(::Val{1}, b::Bool) = b ? constant_some_any1 : constant_some_any2
pick_constant_some_any(::Val{2}, b::Bool) = b ? constant_some_any2 : constant_some_any1
let src = code_typed1((Bool,)) do b
        pick_constant_some_any(b ? Val(1) : Val(2), true)
    end
    @test count(isinvoke(:pick_constant_some_any), src.code) == 0
    @test count(iscall((src, pick_constant_some_any)), src.code) == 0
end

@inline splat_sum_prod(t::Tuple) = +(t...) * *(t...)
let src = code_typed1((Base.RefValue{Any},)) do r
        splat_sum_prod(r[]::Tuple)
    end
    @test count(iscall((src, Core._apply_iterate)), src.code) == 0
end

# a callee costing more than the largest encoded finite cost, under a raised threshold
@newinterp HighInlineThreshold
Compiler.OptimizationParams(::HighInlineThreshold) =
    Compiler.OptimizationParams(; inline_cost_threshold=Int(Compiler.MAX_INLINE_COST))
five_dynamic_calls(r) = (r[](1); r[](1); r[](1); r[](1); r[](1); nothing)
let src = code_typed1((Base.RefValue{Any},); interp=HighInlineThreshold()) do r
        five_dynamic_calls(r)
    end
    @test count(isinvoke(:five_dynamic_calls), src.code) == 0
end

# a non-concrete tuple return under the largest possible threshold
@newinterp MaxInlineThreshold
Compiler.OptimizationParams(::MaxInlineThreshold) =
    Compiler.OptimizationParams(; inline_cost_threshold=typemax(Int))
tuple_return_inline(x::Int) = x > 0 ? (x,) : (x, x)
let src = code_typed1((Int,); interp=MaxInlineThreshold()) do x
        tuple_return_inline(x)
    end
    @test count(isinvoke(:tuple_return_inline), src.code) == 0
end

# Inline a callee that starts with a loop into code that only the optimizer finds to be dead,
# because the callee before it never returns
@noinline more() = rand(Bool) || error()
@inline function loop_forever()
    r = Ref(true)
    while r[]
        more()
    end
end
@inline start_with_loop() = while more() end
function start_with_loop_dead(c::Bool)
    if c
        loop_forever()
        start_with_loop()
    end
    return c
end
let ir = only(Base.code_ircode(start_with_loop_dead, (Bool,)))[1]
    @test Compiler.verify_ir(ir) === nothing
end

# inlining does not turn an undefined type parameter into an undefined local variable
undef_sparam_callee(x::Union{Vector{T},Int}) where {T} = T
undef_sparam_caller(r) = undef_sparam_callee(r[])
let r = Ref{Union{Vector{Int},Int}}(1)
    src = code_typed1(undef_sparam_caller, (typeof(r),))
    @test count(isinvoke(:undef_sparam_callee), src.code) == 0
    @test any(x -> isexpr(x, :throw_undef_if_not, 3), src.code)
    @test_throws UndefVarError(:T, :static_parameter) undef_sparam_caller(r)
    r[] = [1]
    @test undef_sparam_caller(r) === Int
end

# a one-argument `typeassert` call, which always throws
one_arg_typeassert(x, c) = c ? Core.typeassert(x) : 1
@test only(code_typed(one_arg_typeassert, (Int, Bool)))[2] === Int

# `llvmcall` takes any number of arguments
llvmcall_add_one(x::Int32) = Base.llvmcall("%r = add i32 %0, 1\nret i32 %r", Int32, Tuple{Int32}, x)
let ir = first(only(Base.code_ircode(llvmcall_add_one, (Int32,))))
    i = findfirst(iscall((ir, Core.Intrinsics.llvmcall)), ir.stmts.stmt)::Int
    cost = Compiler.statement_cost(ir.stmts.stmt[i], i, ir, ir.sptypes, Compiler.OptimizationParams())
    @test cost == Compiler.T_IFUNC_COST[Int(reinterpret(Int32, Core.Intrinsics.llvmcall)) + 1]
end

# A φ-node can refer over the back edge to a statement that turns out to be just an argument
Base.@assume_effects :foldable @inline function late_argument(n, k, c)
    acc = w = 0
    for i in 1:n
        acc += w
        w = c ? k : -acc # semi-concrete evaluation removes the branch
    end
    return acc
end
late_argument_caller(k, n) = late_argument(n, k, true)
let ir = first(only(Base.code_ircode(late_argument_caller, (Int, Int))))
    @test !any(isinvoke(:late_argument), ir.stmts.stmt)
    ir.argtypes[1] = Tuple{}
    @test Core.OpaqueClosure(ir)(100, 3) == 200
end

end # module inline_tests
