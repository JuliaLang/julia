using Test
using InteractiveUtils
using Core: OpaqueClosure
using Base.Experimental: @opaque

const_int() = 1
const_int_barrier() = Base.inferencebarrier(1)::typeof(1)

const lno = LineNumberNode(1, :none)

let ci = @code_lowered const_int()
    @eval function oc_trivial()
        $(Expr(:new_opaque_closure, Tuple{}, Any, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci)))
    end
end
@test isa(oc_trivial(), OpaqueClosure{Tuple{}, Any})
@test oc_trivial()() == 1

let ci = @code_lowered const_int()
    @eval function oc_simple_inf()
        $(Expr(:new_opaque_closure, Tuple{}, Union{}, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci)))
    end
end
@test isa(oc_simple_inf(), OpaqueClosure{Tuple{}, Int})
@test oc_simple_inf()() == 1

struct OcClos2Int
    a::Int
    b::Int
end
(a::OcClos2Int)() = getfield(a, 1) + getfield(a, 2)
let ci = @code_lowered OcClos2Int(1, 2)();
    @eval function oc_trivial_clos()
        $(Expr(:new_opaque_closure, Tuple{}, Int, Int, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci),
            1, 2))
    end
end
@test oc_trivial_clos()() == 3

let ci = @code_lowered OcClos2Int(1, 2)();
    @eval function oc_self_call_clos()
        $(Expr(:new_opaque_closure, Tuple{}, Int, Int, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci),
            1, 2))()
    end
end
@test @inferred(oc_self_call_clos()) == 3
let opt = @code_typed oc_self_call_clos()
    @test length(opt[1].code) == 1
    @test isa(opt[1].code[1], Core.ReturnNode)
end

struct OcClos1Any
    a
end
(a::OcClos1Any)() = getfield(a, 1)
let ci = @code_lowered OcClos1Any(1)()
    @eval function oc_pass_clos(x)
        $(Expr(:new_opaque_closure, Tuple{}, Any, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci),
            :x))
    end
end
@test oc_pass_clos(1)() == 1
@test oc_pass_clos("a")() == "a"

let ci = @code_lowered OcClos1Any(1)()
    @eval function oc_infer_pass_clos(x)
        $(Expr(:new_opaque_closure, Tuple{}, Union{}, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci),
            :x))
    end
end
@test isa(oc_infer_pass_clos(1), OpaqueClosure{Tuple{}, typeof(1)})
@test isa(oc_infer_pass_clos("a"), OpaqueClosure{Tuple{}, typeof("a")})
@test oc_infer_pass_clos(1)() == 1
@test oc_infer_pass_clos("a")() == "a"

let ci = @code_lowered identity(1)
    @eval function oc_infer_pass_id()
        $(Expr(:new_opaque_closure, Tuple{Any}, Any, Any, true,
            Expr(:opaque_closure_method, nothing, 1, false, lno, ci)))
    end
end
function complicated_identity(x)
    oc_infer_pass_id()(x)
end
@test @inferred(complicated_identity(1)) == 1
@test @inferred(complicated_identity("a")) == "a"
let ci = (@code_typed complicated_identity(1))[1]
    @test length(ci.code) == 1
    @test isa(ci.code[1], Core.ReturnNode)
end

struct OcOpt
    A
end

(A::OcOpt)() = ndims(getfield(A, 1))

let ci = @code_lowered OcOpt([1 2])()
    @eval function oc_opt_ndims(A)
        $(Expr(:new_opaque_closure, Tuple{}, Union{}, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci),
            :A))
    end
end
oc_opt_ndims([1 2])

let A = [1 2]
    let Oc = oc_opt_ndims(A)
        @test_broken sizeof(Oc.env) == 0
        @test Oc() == 2
    end
end

@test @opaque(x->2x)(8) == 16
let f = @opaque (x::Int, y::Float64)->(2x, 3y)
    @test_throws TypeError f(1, 1)
    @test f(2, 3.0) === (4, 9.0)
end
function uses_frontend_opaque(x)
    @opaque y->x+y
end
@test uses_frontend_opaque(10)(8) == 18

# `Core.Compiler.return_type` on OpaqueClosure values observes the return type
# declared by the OC type without inspecting the OC source.
let oc = @opaque Tuple{Int}->Real x -> 2x
    @test isa(oc, OpaqueClosure{Tuple{Int}, Real})
    @test Base.Compiler.return_type(oc, Tuple{Int}) == Real
    @test Core.Compiler.return_type(oc, Tuple{String}) == Union{}
end
let oc = @opaque x -> 2x
    @test Base.Compiler.return_type(oc, Tuple{Int}) === typeof(oc).parameters[2]
end
let oc = @opaque x::Int -> 2x
    @test Base.Compiler.return_type(oc, Tuple{Int}) === typeof(oc).parameters[2]
end

# World age mechanism
module test_world_age

using Test
using Core: OpaqueClosure
using Base.Experimental: @opaque

function test_oc_world_age end
mk_oc_world_age() = @opaque ()->test_oc_world_age()
g_world_age = @opaque ()->test_oc_world_age()
h_world_age = mk_oc_world_age()
@test isa(h_world_age, OpaqueClosure{Tuple{}, Union{}})
test_oc_world_age() = 1
@test_throws MethodError g_world_age()
@test_throws MethodError h_world_age()
@test mk_oc_world_age()() == 1
g_world_age = @opaque ()->test_oc_world_age()
@test g_world_age() == 1
@test isa(mk_oc_world_age(), OpaqueClosure{Tuple{}, Int})
end # module test_world_age

function maybe_vararg(isva::Bool)
    T = isva ? Vararg{Int} : Int
    @opaque Tuple{T}->_ (x...)->x
end
@test maybe_vararg(false)(1) == (1,)
@test_throws MethodError maybe_vararg(false)(1,2,3)
@test maybe_vararg(true)(1) == (1,)
@test maybe_vararg(true)(1,2,3) == (1,2,3)
@test (@opaque Tuple{Int, Int}->_ (a, b, x...)->x)(1,2) === ()
@test (@opaque Tuple{Int, Int}->Tuple{} (a, b, x...)->x)(1,2) === ()
@test (@opaque _->Tuple{Vararg{Int}} (a, b, x...)->x)(1,2) === ()
@test (@opaque Tuple{Int, Int}->_ (a, x...)->x)(1,2) === (2,)
@test (@opaque Tuple{Int, Int}->Tuple{Int} (a, x...)->x)(1,2) === (2,)
@test (@opaque _->Tuple{Vararg{Int}} (a, x...)->x)(1,2) === (2,)
@test (@opaque Tuple{Int, Vararg{Int}}->_ (a, x...)->x)(1,2,3,4) === (2,3,4)
@test (@opaque Tuple{Int, Vararg{Int}}->Tuple{Vararg{Int}} (a, x...)->x)(1,2,3,4) === (2,3,4)
@test (@opaque (a::Int, x::Int...)->x)(1,2,3) === (2,3)
@test (@opaque _->Tuple{Vararg{Int}} (a::Int, x::Int...)->x)(1,2,3) === (2,3)
@test (@opaque _->_ (a::Int, x::Int...)->x)(1,2,3) === (2,3)

@test_throws ErrorException (@opaque Tuple{Vararg{Int}}->_ x->x)
@test_throws ErrorException (@opaque Tuple{Int, Vararg{Int}}->_ x->x)
@test_throws ErrorException (@opaque Tuple{Int, Int}->_ x->x)
@test_throws ErrorException (@opaque Tuple{Any}->_ (x,y)->x)
@test_throws ErrorException (@opaque Tuple{Vararg{Int}}->_ (x,y...)->x)
@test_throws ErrorException (@opaque Tuple{Int}->_ (x,y,z...)->x)

# cannot specify types both on arguments and separately
@test_throws "argument type may not be specified both in the method signature and separately" @eval @opaque Tuple{Any}->_ (x::Int)->x

# Vararg in compiled mode
mk_va_opaque() = @opaque (x...)->x
@test mk_va_opaque()(1) == (1,)
@test mk_va_opaque()(1,2) == (1,2)

# OpaqueClosure show method
@test repr(@opaque x->Base.inferencebarrier(1)) == "(::Any)->◌::Any"

# Opaque closure in CodeInfo returned from generated functions
let ci = @code_lowered const_int()
    global function mk_ocg(world::UInt, source, args...)
        @nospecialize
        cig = Meta.lower(@__MODULE__, Expr(:new_opaque_closure, Tuple{}, Any, Any, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci))).args[1]
        cig.slotnames = Symbol[Symbol("#self#")]
        cig.slottypes = Any[Any]
        cig.slotflags = UInt8[0x00]
        cig.nargs = 1
        cig.isva = false
        return cig
    end
end

@eval function oc_trivial_generated()
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, mk_ocg))
end
@test isa(oc_trivial_generated(), OpaqueClosure{Tuple{}, Any})
@test oc_trivial_generated()() == 1

# Constprop through varargs OpaqueClosure
function oc_varargs_constprop()
    oc = @opaque (args...)->args[1]+args[2]+args[3]
    return Val{oc(1,2,3)}()
end
@test Base.return_types(oc_varargs_constprop, Tuple{}) == Any[Val{6}]

# OpaqueClosure ABI
f_oc_noinline(x) = @opaque function (y)
    @noinline
    x + y
end

let oc = Base.inferencebarrier(f_oc_noinline(1))
    @test oc(2) == 3
end

function f_oc_noinline_call(x, y)
    return f_oc_noinline(x)(y)
end
@test f_oc_noinline_call(1, 2) == 3

@test_throws MethodError (@opaque x->x+1)(1, 2)

# https://github.com/JuliaLang/julia/issues/40409
const GLOBAL_OPAQUE_CLOSURE = @opaque () -> 123
call_global_opaque_closure() = GLOBAL_OPAQUE_CLOSURE()
@test call_global_opaque_closure() == 123

let foo::Int = 42
    Base.Experimental.@force_compile
    oc = Base.Experimental.@opaque a::Int->sin(a) + cos(foo)

    @test only(Base.return_types(oc, (Int,))) === Float64
    code, rt = first(code_typed(oc, (Int,)))
    @test rt === Float64
end

let oc = @opaque a->sin(a)
    let opt = code_typed(oc, (Int,))
        @test length(opt) == 1
        @test opt[1][2] === Float64
    end
    let unopt = code_typed(oc, (Int,); optimize=false)
        @test length(unopt) == 1
    end
end

let oc = @opaque (a::Int) -> identity(a)
    buf = IOBuffer()
    code_warntype(buf, oc, (Int,); optimize=true)
    opt = takestring!(buf)
    code_warntype(buf, oc, (Int,); optimize=false)
    unopt = takestring!(buf)
    @test opt != unopt
end

# constructing an opaque closure from IRCode
let src = first(only(code_typed(+, (Int, Int))))
    ir = Core.Compiler.inflate_ir(src, Core.Compiler.VarState[], src.slottypes)
    ir.argtypes[1] = Tuple{}
    @test ir.debuginfo.def === nothing
    ir.debuginfo.def = Symbol(@__FILE__)
    @test OpaqueClosure(src; sig=Tuple{Int, Int}, rettype=Int, nargs=2)(40, 2) == 42
    oc = OpaqueClosure(ir)
    @test oc(40, 2) == 42
    @test isa(oc, OpaqueClosure{Tuple{Int,Int}, Int})
    @test_throws TypeError oc("40", 2)
    @test OpaqueClosure(ir)(40, 2) == 42 # the `OpaqueClosure(::IRCode)` constructor should be non-destructive
    empty!(first(only(code_typed(oc))).code)
    @test !isempty(first(only(code_typed(oc))).code) # `code_typed` should return a copy
end
let ir = first(only(Base.code_ircode(sin, (Int,))))
    ir.argtypes[1] = Tuple{}
    @test OpaqueClosure(ir)(42) == sin(42)
    @test OpaqueClosure(ir)(42) == sin(42) # the `OpaqueClosure(::IRCode)` constructor should be non-destructive
    @test length(code_typed(OpaqueClosure(ir))) == 1
    ir = first(only(Base.code_ircode(sin, (Float64,))))
    ir.argtypes[1] = Tuple{}
    @test OpaqueClosure(ir)(42.) == sin(42.)
    @test OpaqueClosure(ir)(42.) == sin(42.) # the `OpaqueClosure(::IRCode)` constructor should be non-destructive
end

# variadic arguments
let src = code_typed((Int,Int)) do x, y...
        return (x, y)
    end |> only |> first
    src.slottypes[1] = Tuple{}
    let oc = OpaqueClosure(src; rettype=Tuple{Int, Tuple{Int}}, sig=Tuple{Int, Int}, nargs=2, isva=true)
        @test oc(1,2) === (1,(2,))
        @test_throws MethodError oc(1,2,3)
    end
    ir = Core.Compiler.inflate_ir(src, Core.Compiler.VarState[], src.slottypes)
    @test ir.debuginfo.def === nothing
    ir.debuginfo.def = Symbol(@__FILE__)
    let oc = OpaqueClosure(ir; isva=true)
        @test oc(1,2) === (1,(2,))
        @test_throws MethodError oc(1,2,3)
    end

    # with manually constructed IRCode, without round-trip to CodeInfo
    f59222(xs...) = length(xs)
    ir = Base.code_ircode_by_type(Tuple{typeof(f59222), Symbol, Symbol})[1][1]
    ir.argtypes[1] = Tuple{}
    let oc = OpaqueClosure(ir; isva=true)
        @test oc(:a, :b) == 2
    end
    ir = Base.code_ircode_by_type(Tuple{typeof(f59222), Symbol, Vararg{Symbol}})[1][1]
    ir.argtypes[1] = Tuple{}
    let oc = OpaqueClosure(ir; isva=true)
        @test oc(:a) == 1
        @test oc(:a, :b, :c) == 3
    end
end

# Check for correct handling in case of broken return type.
eval_oc_dyn(oc) = Base.inferencebarrier(oc)()
eval_oc_spec(oc) = oc()
for f in (const_int, const_int_barrier)
    ci = code_lowered(f, Tuple{})[1]
    for compiled in (true, false)
        oc_expr = Expr(:new_opaque_closure, Tuple{}, Union{}, Float64, true,
            Expr(:opaque_closure_method, nothing, 0, false, lno, ci))
        oc_mismatch = let ci = code_lowered(f, Tuple{})[1]
            if compiled
                eval(:((()->$oc_expr)()))
            else
                eval(oc_expr)
            end
        end
        @test isa(oc_mismatch, OpaqueClosure{Tuple{}, Union{}})
        @test_throws TypeError eval_oc_dyn(oc_mismatch)
        @test_throws TypeError eval_oc_spec(oc_mismatch)
    end
end
# The intersection of the inferred type and the upper bound isn't a subtype of the bound here.
let oc_expr = Expr(:opaque_closure, Tuple{Int}, Union{}, Tuple{Type{T},T} where T, true, :(x -> (String, x)))
    @test_throws TypeError eval(oc_expr)(1)
    @test_throws TypeError eval(:((() -> $oc_expr)()))(1)
end

# The declared types are also checked by a caller that knows the source of the closure
oc_check_arg(r::Ref{Any}) = (@opaque (x::Int) -> x)(r[])
oc_check_vararg(r::Ref{Any}) = (@opaque (x::Int...) -> x)(1, r[])
oc_check_ret(x) = (@opaque Tuple{Any}->Int y -> y)(x)
oc_check_ret_noinline(x) = (@opaque Tuple{Any}->Int y -> (@noinline; y))(x)
oc_check_ret_captured(x) = (@opaque Tuple{}->Int () -> x)()
oc_check_ret_const() = (@opaque Tuple{Bool}->Int b -> b ? 1 : "a")(true)
# only an upper bound of the declared types is known
oc_check_unknown_arg(T::Ref{Any}, x) = (@opaque Tuple{T[]}->_ y -> y)(x)
oc_check_unknown_args(Ts::Vector{Any}, x) = (@opaque Tuple{Ts...}->_ (ys...) -> ys)(x)
oc_check_unknown_ret(T::Ref{Any}, x) = (@opaque Tuple{Any}->(T[]) y -> y)(x)
@testset "type checks where the closure is created" begin
    @test oc_check_arg(Ref{Any}(1)) === 1
    @test_throws TypeError oc_check_arg(Ref{Any}("a"))
    @test oc_check_vararg(Ref{Any}(2)) === (1, 2)
    @test_throws TypeError oc_check_vararg(Ref{Any}("a"))
    for f in (oc_check_ret, oc_check_ret_noinline, oc_check_ret_captured)
        @test f(1) === 1
        @test_throws TypeError f("a")
        @test Base.infer_return_type(f, (String,)) === Union{}
        @test Base.infer_return_type(f, (Any,)) === Int
    end
    # there is nothing to check in this call, so it is still inlined
    @test oc_check_ret_const() === 1
    @test length(only(code_typed(oc_check_ret_const, ()))[1].code) == 1

    @test oc_check_unknown_arg(Ref{Any}(Int), 1) === 1
    @test_throws TypeError oc_check_unknown_arg(Ref{Any}(Int), "a")
    @test oc_check_unknown_args(Any[Int], 1) === (1,)
    @test_throws TypeError oc_check_unknown_args(Any[Int], "a")
    @test_throws MethodError oc_check_unknown_args(Any[Int, Int], 1)
    @test oc_check_unknown_ret(Ref{Any}(Int), 1) === 1
    @test_throws TypeError oc_check_unknown_ret(Ref{Any}(Int), "a")
end

# These checks are inserted, so the call is still inlined
oc_inline_check_order(log, x, y) = (@opaque Tuple{Int,Int}->Int (a, b) -> (push!(log, a); b > 0 ? log[1] : b))(x, y)
oc_inline_check_small(r, s) = (@opaque (x::Int, y::Int) -> (x, y))(r[], s[])
oc_inline_check_unused(x) = ((@opaque Tuple{Any}->Int y -> y)(x); 1)
oc_inline_check_loop(x) = (@opaque Tuple{Any}->Int y -> (for i = 1:3; y === i && return i; end; y))(x)
oc_inline_check_both(x) = (@opaque Tuple{Union{Int,Float64}}->Int y -> y)(x)
@eval oc_inline_check_range(x) = $(Expr(:opaque_closure, :(Tuple{Any}), :(Union{}), :Int, true, :(y -> y)))(x)
@testset "inlined type checks" begin
    for f in (oc_inline_check_unused, oc_inline_check_loop, oc_inline_check_both, oc_inline_check_range,
              x -> (@opaque (y::Int, z) -> (y, z))(x, x), x -> (@opaque Tuple{Any}->Int y -> y)(x) + 1)
        for argt in (Any, Union{Int,Float64})
            err = try f(Ref{argt}(2.5)[]) catch e; e end
            @test err === TypeError(:typeassert, "", Int, 2.5)
        end
    end
    @test oc_inline_check_unused(2) === 1
    @test oc_inline_check_loop(3) === oc_inline_check_both(3) === oc_inline_check_range(3) === 3
    # the arguments are checked in their order and before the body runs, the result after it
    log = Any[]
    @test (try oc_inline_check_order(log, 'a', 'b') catch e; e.got end) === 'a'
    @test (try oc_inline_check_order(log, 1, 'b') catch e; e.got end) === 'b'
    @test isempty(log)
    @test oc_inline_check_order(log, 1, 2) === 1
    log[1] = "a"
    @test (try oc_inline_check_order(log, 3, 2) catch e; e.got end) === "a"
    @test log == Any["a", 3]
    # the same for a body that is inlined
    refs(x, y) = (Ref{Any}(x), Ref{Any}(y))
    @test oc_inline_check_small(refs(1, 2)...) === (1, 2)
    @test (try oc_inline_check_small(refs('a', 'b')...) catch e; e.got end) === 'a'
    @test (try oc_inline_check_small(refs(1, 'b')...) catch e; e.got end) === 'b'
    let code = only(code_typed(oc_inline_check_small, NTuple{2,Base.RefValue{Any}}))[1].code
        @test !any(stmt -> Meta.isexpr(stmt, (:new_opaque_closure, :invoke)), code)
        @test count(stmt -> Meta.isexpr(stmt, :call) && stmt.args[1] === GlobalRef(Core, :typeassert), code) == 2
    end
    # only the checks that are needed are inserted
    for (f, n) in ((x -> (@opaque (y::Int, z) -> (y, z))(x, x), 1), (x -> (@opaque (y::Int...) -> y)(1, x), 1),
                   (oc_check_ret, 1), (oc_inline_check_unused, 1), (oc_inline_check_loop, 1), (oc_inline_check_both, 2))
        code = only(code_typed(f, (Any,)))[1].code
        @test !any(stmt -> Meta.isexpr(stmt, (:new_opaque_closure, :invoke)), code)
        @test count(stmt -> Meta.isexpr(stmt, :call) && stmt.args[1] === GlobalRef(Core, :typeassert), code) == n
    end
end

@testset "OC stacktraces" begin
    local oc = (@opaque (x::Bool, y::String)->throw(y))
    let buf = IOBuffer()
        try
            oc(true, "foo")
            @test false
        catch e
            @test e == "foo"
            Base.show_backtrace(buf, catch_backtrace())
        end
        s = String(take!(buf))
        @test occursin("(x::Bool, y::String)", s)
    end

    local function calls_oc(); oc(true, "bar"); end
    let buf = IOBuffer()
        try
            calls_oc()
            @test false
        catch e
            @test e == "bar"
            Base.show_backtrace(buf, catch_backtrace())
        end
        s = String(take!(buf))
        @test occursin("(x::Bool, y::String)", s)
    end

    local oc_calls_oc = (@opaque ()->oc(true, "baz"))
    let buf = IOBuffer()
        try
            oc_calls_oc()
            @test false
        catch e
            @test e == "baz"
            Base.show_backtrace(buf, catch_backtrace())
        end
        s = String(take!(buf))
        @test occursin("(x::Bool, y::String)", s)
    end
end

# Attempting to construct an opaque closure backtrace after the oc is GC'ed
f_oc_throws() = error("oops")
@noinline function make_oc_and_collect_bt()
    did_gc = Ref{Bool}(false)
    bt = let ir = first(only(Base.code_ircode(f_oc_throws, ())))
        ir.argtypes[1] = Tuple
        sentinel = Ref{Any}(nothing)
        oc = OpaqueClosure(ir, sentinel)
        finalizer(sentinel) do x
            did_gc[] = true
        end
        try
            oc()
            @test false
        catch e
            bt = catch_backtrace()
            @test isa(e, ErrorException)
            bt
        end
    end
    return bt, did_gc
end
let (bt, did_gc) = make_oc_and_collect_bt()
    GC.gc(true); GC.gc(true); GC.gc(true);
    @test did_gc[]
    @test all(stacktrace(bt)) do frame
        frame.from_c && return true
        li = frame.linfo
        isa(li, Core.CodeInstance) && (li = li.def)
        isa(li, Core.ABIOverride) && (li = li.def)
        isa(li, Core.MethodInstance) && (li = li.def)
        return isa(li, Method) || isa(li, Core.CodeInfo) || li === nothing
    end
end

# Opaque closure with mismatch struct argtype
const op_arg_restrict2 = @opaque (x::Tuple{Int64}, y::Base.RefValue{Int64})->x+y
ccall_op_arg_restrict2_bad_args() = op_arg_restrict2((1.,), 2)

@test_throws TypeError ccall_op_arg_restrict2_bad_args()

# code_llvm for opaque closures
let ir = Base.code_ircode((Int,Int)) do x, y
        @noinline x * y
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    io = IOBuffer()
    code_llvm(io, oc, Tuple{Int,Int})
    @test occursin("j_*_", String(take!(io)))
    code_llvm(io, oc, (Int,Int))
    @test occursin("j_*_", String(take!(io)))
end

foopaque() = Base.Experimental.@opaque(@noinline x::Int->println(x))(1)

code_llvm(devnull,foopaque,()) #shouldn't crash

let ir = first(only(Base.code_ircode(sin, (Int,))))
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    @test (Base.show_method(IOBuffer(), oc.source::Method); true)
end

let ir = first(only(Base.code_ircode(sin, (Int,))))
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir; do_compile=false)
    @test oc(1) == sin(1)
end

# Interpreting optimized IR runs the Upsilons placed before an `:enter`, whose
# values a PhiC in the catch block sees when the `try` throws right away
@noinline maythrow_upsilon(x) = x > 0 ? error("boom") : x
function upsilon_before_enter(x)
    y = 1
    try
        y = maythrow_upsilon(x)
    catch
    end
    return y
end
function upsilon_before_enter_loop(n)
    s = 0
    for i in 1:n
        y = i
        try
            y = maythrow_upsilon(isodd(i) ? 1 : -i)
        catch
            s += 10y
        end
        s += y
    end
    return s
end
for (f, args) in ((upsilon_before_enter, (1, -5)), (upsilon_before_enter_loop, (0, 1, 4)))
    ir = first(only(Base.code_ircode(f, (Int,))))
    @test any(x -> x isa Core.UpsilonNode, ir.stmts.stmt)
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir; do_compile=false)
    for x in args
        @test oc(x) === f(x)
    end
end

global unassigned_global::Int
@testset "interpreted optimized code with `try`" begin
    # The loops start with φ nodes after two ϒ nodes, after a φᶜ node and after `leave`
    function loops(n)
        local y, z
        try
            y = z = 0
            while y < 3
                y += 1
                y > n && error()
            end
        catch
            for i in 1:3
                y += i
            end
        else
            while y < 6
                y += 1
            end
        end
        return y, z
    end
    # φ nodes after `enter`, and a loop back to the φᶜ nodes that swaps two of them. The only use
    # of `b` is in a dead branch, which leaves `nothing` between the ϒ nodes of `a` and `c`
    function swap_loop(n)
        a, b, c = 1, 0, 5
        try
            while true
                a += 1
                a > n && error()
            end
        catch
            while n > 0
                a, c = c, a
                x = 0
                while true
                    Base.donotdelete(x)
                    Ref(true)[] && break
                    x = b
                end
                b = n
                n -= 1
            end
        end
        return a, c
    end
    # The global read between `enter` and the φ node throws
    function global_read(n)
        try
            unassigned_global
            while n > 0
                n -= 1
            end
        catch
            return true
        end
    end
    # The `enter` of a `@with` block that is taken not to throw has no catch block
    function scope_only(n)
        try
            Base.ScopedValues.@with Base.ScopedValues.ScopedValue(0) => n (Base.@assume_effects :nothrow error())
        catch
            return true
        end
    end
    for (f, n, result) in ((loops, 1, (8, 0)), (loops, 3, (6, 0)), (swap_loop, 1, (5, 2)), (global_read, 1, true), (scope_only, 1, true))
        ir = first(only(Base.code_ircode(f, (Int,))))
        ir.argtypes[1] = Tuple{}
        @test Core.OpaqueClosure(ir; do_compile=false)(n) === result
    end
end

function typed_add54236(::Type{T}) where T
    return @opaque (x::Int)->T(x) + T(1)
end
let f = typed_add54236(Float64)
    @test f isa Core.OpaqueClosure
    @test f(32) === 33.0
end

f54357(g, ::Type{AT}) where {AT} = Base.Experimental.@opaque AT->_ (args...) -> g((args::AT)...)
let f = f54357(+, Tuple{Int,Int})
    @test f isa Core.OpaqueClosure
    @test f(32, 34) === 66
    g = f54357(+, Tuple{Float64,Float64})
    @test g isa Core.OpaqueClosure
    @test g(32.0, 34.0) === 66.0
end

# A function that creates a closure must only refer to the compiled code of the closure if it is
# invalidated together with that code
@testset "code of the closure is invalidated after it was compiled" begin
    m = Module()
    oc_expr(allow_partial) =
        Expr(:opaque_closure, Tuple{Int}, Int, Int, allow_partial, :(y -> callee(x)::Int + y))
    Core.eval(m, quote
        callee(::Int) = 1
        # too many methods for an edge from a call with an argument of unknown type
        for T in (Int8, Int16, Int128, UInt8, UInt16) # not `Int`, on any system
            @eval callee(::$(Expr(:$, :T))) = 0
        end
        partial(x, y) = (used(y); $(oc_expr(true)))
        no_partial(x, y) = (used(y); $(oc_expr(false)))
        @inline inlined(x) = $(oc_expr(false))
        no_partial_inlined(x, y) = (used(y); inlined(x))
        # inference only looks at the closure for `x::Any`, but codegen knows the type of `x`
        Base.@nospecializeinfer @inline inlined_nospec(@nospecialize(x)) = $(oc_expr(true))
        partial_inlined_nospec(x, y) = (used(y); inlined_nospec(x))
        creators = (partial, no_partial, no_partial_inlined, partial_inlined_nospec)
        call(oc) = oc(0)
        # `invokelatest` keeps `create` from being inlined and compiled again here
        results(y) = Any[call(invokelatest(create, 1, y)) for create in creators]
        @noinline used(::Int) = nothing
    end)
    # compile the closures, and then other code that creates them
    @test @invokelatest(m.results(1)) == [1, 1, 1, 1]
    Core.eval(m, :(@noinline used(::Float64) = nothing))
    @test @invokelatest(m.results(1.0)) == [1, 1, 1, 1]
    Core.eval(m, :(callee(::Int) = 2))
    @test @invokelatest(m.results(1)) == [2, 2, 2, 2]
    @test @invokelatest(m.results(1.0)) == [2, 2, 2, 2]
    # code that has an edge may still refer to the code of the closure directly
    may_refer(f) = only(stmt.args[4] for stmt in only(code_typed(f, (Int, Int)))[1].code
                        if Meta.isexpr(stmt, :new_opaque_closure))
    @test may_refer.(Core.eval(m, :creators)) == (true, false, false, false)
end

# optimized IR in a module whose code is interpreted
module InterpretedOpaqueClosures
    Base.Experimental.@compiler_options compile=min
end
let ir = first(only(Base.code_ircode(+, (Int, Int))))
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir; mod=InterpretedOpaqueClosures)
    @test oc isa Core.OpaqueClosure{Tuple{Int, Int}, Int}
    @test oc(40, 2) == 42
    @test length(code_typed(oc)) == 1
    # a `ccall` still needs the compiler
    ir = first(only(Base.code_ircode(x -> @ccall(abs(x::Cint)::Cint), (Cint,))))
    ir.argtypes[1] = Tuple{}
    @test Core.OpaqueClosure(ir; mod=InterpretedOpaqueClosures)(Cint(-42)) == 42
end

# 49659: signature-scoped typevar shouldn't fail in lowering
@test_throws "must be a tuple type" @opaque ((x::T,y::T) where {T}) -> 123

@testset "invoke OC" begin
    let oc = @opaque (x::Int) -> x + 1
        @test invoke(oc, Tuple{Int}, 5) == 6
    end
    let oc = @opaque (a::Int, b::Int) -> a * b
        @test invoke(oc, Tuple{Int, Int}, 3, 4) == 12
    end
    let c = 10
        oc = @opaque (x::Int) -> x + c
        @test invoke(oc, Tuple{Int}, 5) == 15
    end
end

# After `:latestworld`, a closure is created in a later world than the one that the top-level
# code was inferred for
@testset "created in a top-level loop after :latestworld" begin
    m = Module()
    results = Core.eval(m, :(using Base.Experimental: @opaque; const results = Any[]))
    # `Int` is unknown after `:latestworld`, and so is the declared argument type
    include_string(m, raw"""
        for i in 1:3
            @eval g() = $i
            oc = @opaque (x::Int) -> x + 1
            push!(results, oc(i))
        end
        """)
    @test results == [2, 3, 4]
    empty!(results)
    include_string(m, raw"""
        f() = 0
        for i in 1:3
            oc = @opaque (x::Int) -> (f(), x)
            push!(results, oc(i))
            @eval f() = $(string(i))
        end
        """)
    @test results == [(0, 1), ("1", 2), ("2", 3)]
    # all declared types, or only the bounds of the return type, are constants
    for argt in (Tuple{Int}, :(Tuple{Int}))
        Core.eval(m, :(f() = 0))
        Core.eval(m, :(redefine(i) = @eval f() = $(Expr(:$, :(string(i))))))
        empty!(results)
        Core.eval(m, quote
            for i in 1:3
                oc = $(Expr(:opaque_closure, argt, Union{}, Any, true, :(x -> (f(), x))))
                push!(results, (oc(0), Base.inferencebarrier(oc)(0), typeof(oc)))
                redefine(i)
                Core.@latestworld
            end
        end)
        @test results == [
            ((0, 0), (0, 0), OpaqueClosure{Tuple{Int}, Tuple{Int, Int}}),
            (("1", 0), ("1", 0), OpaqueClosure{Tuple{Int}, Tuple{String, Int}}),
            (("2", 0), ("2", 0), OpaqueClosure{Tuple{Int}, Tuple{String, Int}})]
    end
    # a declared return type is checked against what the new code returns
    Core.eval(m, :(f() = 0))
    Core.eval(m, :(try_call(oc) = try; oc(0); catch e; typeof(e); end))
    empty!(results)
    Core.eval(m, quote
        for i in 1:3
            oc = $(Expr(:opaque_closure, Tuple{Int}, Int, Int, true, :(x -> f())))
            push!(results, (try; oc(0); catch e; typeof(e); end, Base.inferencebarrier(try_call)(oc)))
            i == 1 ? (@eval f() = 1) : (@eval f() = "a")
            Core.@latestworld
        end
    end)
    @test results == [(0, 0), (1, 1), (TypeError, TypeError)]
end

# The compiled code of a closure whose arguments and return value are all boxed does not use the
# specialized signature that its compiled callers use
@testset "compiled call with only boxed arguments" begin
    R = Base.RefValue{Int}
    @noinline call_oc(oc, x, y) = oc(x, x, y)
    ir = first(only(Base.code_ircode((a, b, c) -> c, (R, R, R))))
    ir.argtypes[1] = Tuple{}
    for do_compile in (true, false)
        oc = Core.OpaqueClosure(ir; do_compile)
        x, y = Ref(1), Ref(2)
        @test call_oc(oc, x, y) === y
        @test invokelatest(oc, x, x, y) === y
        @test invoke(oc, Tuple{R, R, R}, x, x, y) === y
    end
    # created by the interpreter, with a captured variable
    oc = @eval let n = Ref(0)
        @opaque (a::$R, b::$R, c::$R) -> (n[] += c[]; n)
    end
    @test call_oc(oc, Ref(1), Ref(2))[] == 2
    @test call_oc(oc, Ref(1), Ref(3))[] == 5
end

# Compiled code can create a closure that is interpreted when it is called
module OCCompileMin
Base.Experimental.@compiler_options compile=min
using Base.Experimental: @opaque
# `ccall` requires the compiler
create(y) = (ccall(:jl_ver_major, Cint, ()); @opaque (x, r...)->(x + y, r))
end
@testset "interpreted closure created by compiled code" begin
    oc = OCCompileMin.create(3)
    @test oc(1) === (4, ())
    @test oc(1, 2) === (4, (2,))
end

@testset "free typevars in the signature are rejected" begin
    ci = Base.uncompressed_ir(first(methods(identity)))
    tv = TypeVar(:T)
    sig = Tuple{Type{Vector{tv}}}
    @test_throws ErrorException Base.Experimental.generate_opaque_closure(
        sig, Union{}, Any, ci, 1, false; isinferred=false, do_compile=true)
    @test_throws ErrorException Base.Experimental.generate_opaque_closure(
        Tuple{Int}, Union{}, Vector{tv}, ci, 1, false; isinferred=false, do_compile=true)
    # codegen must not bypass these checks of `new_opaque_closure` either
    @eval oc_freetv_va_used() = $(Expr(:opaque_closure, Tuple{Vararg{tv}}, Union{}, Any, true, :((xs...)->1)))
    @eval oc_freetv_va_unused() = ($(Expr(:opaque_closure, Tuple{Vararg{tv}}, Union{}, Any, true, :((xs...)->1))); nothing)
    @eval oc_freetv_ub_used() = $(Expr(:opaque_closure, Tuple{}, Union{}, Vector{tv}, true, :(()->1)))
    @test_throws ErrorException oc_freetv_va_used()
    @test_throws ErrorException oc_freetv_va_unused()
    @test_throws ErrorException oc_freetv_ub_used()
end

# The code that creates a closure is often compiled before the code of the closure, as is a call in a
# branch that might not run. The calls must still not box the arguments once the closure is compiled.
oc_create_add(y) = @opaque (x::Float64) -> x + y
function oc_sum(oc, n)
    s = 0.0
    for i in 1:n
        s += oc(Float64(i))::Float64
    end
    return s
end
function oc_create_sum(y, n)
    oc = @opaque (x::Float64) -> (@noinline; x + y)
    s = 0.0
    if n > 10
        for i in 1:n
            s += oc(Float64(i))
        end
    end
    return s
end
oc_create_vararg(y) = @opaque (x::Int, r::Int...) -> (x + y, r)
oc_call(oc, args...) = oc(args...)
@testset "closure compiled after the code that creates it" begin
    allocated(f, args...) = (f(args...); @allocated f(args...))
    oc = oc_create_add(1.0)
    @test allocated(oc_sum, oc, 1000) < 1000
    @test allocated(oc_create_sum, 1.0, 1000) < 1000
    @test oc_sum(oc, 1000) === oc_create_sum(1.0, 1000) === 501500.0
    @test invokelatest(oc, 2.0) === invokelatest(oc, 2.0) === 3.0
    oc = oc_create_vararg(1)
    @test oc_call(oc, 1, 2, 3) === invokelatest(oc, 1, 2, 3) === (2, (2, 3))
end

# A closure runs in the world it was created in, also if it is only compiled later
oc_world_callee() = 0
oc_create_world() = @opaque (x::Int) -> oc_world_callee() + x
let oc = oc_create_world(), oc2 = oc_create_world()
    @eval oc_world_callee() = 1
    for _ in 1:2
        @test invokelatest(oc_call, oc, 0) === 0
        @test invokelatest(oc2, 0) === 0
    end
    @test invokelatest(oc_create_world)(0) === 1
end
# In top-level code, that can be a new one each time
oc_world_redefine(i) = @eval oc_world_callee() = $i
let results = Int[]
    @eval for i in 1:3
        oc = $(Expr(:opaque_closure, Tuple{Int}, Union{}, Any, true, :(x -> oc_world_callee() + x)))
        push!($results, invokelatest(oc_call, oc, 0))
        oc_world_redefine(i + 1)
        Core.@latestworld
    end
    @test results == 1:3
end
