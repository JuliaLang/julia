# This file is a part of Julia. License is MIT: https://julialang.org/license

# RCJulia mode (`Core._rcjulia_call`) has one outcome for a call, whichever engine runs it:
# the interpreter, compiled code, or a mixture of both. Each program here is run under every
# engine (see `testhelpers/RCJuliaEngines.jl`) and has to have the outcome that is written here,
# which is that of the interpreter. On a Julia that cannot choose the engine, this is one more
# test of the interpreter.

isdefined(Main, :RCJuliaEngines) || @eval Main include("testhelpers/RCJuliaEngines.jl")

module RCJuliaCompiled

using Test
using ..Main.RCJuliaEngines
using ..Main.RCJuliaEngines: outcome_in, matches
using Base.Experimental: @opaque

@info "RCJulia engines compared: $(engine_report())"
const compiled_calls_at_start, compiler_errors_at_start = compiled_calls(), compiler_errors()
world() = Base.get_world_counter()

################################################################################################
# Traps: each operation that the mode refuses, at each place where a compiler could lose it
################################################################################################

mutable struct Mut
    x::Any
end
mutable struct MutInt
    x::Int
    const c::Int
end
mutable struct MutAtomic
    @atomic a::Int
end
mutable struct MutUndef
    x::Any
    MutUndef() = new()
end
struct Imm
    x::Int
end
const a_mut = Mut(1)
const a_mutint = MutInt(1, 2)
const an_atomic = MutAtomic(1)
const an_undef = MutUndef()
const a_memory = fill!(Memory{Int}(undef, 4), 7)
const an_atomic_memory = AtomicMemory{Int}(undef, 4)
const a_ref = memoryref(a_memory)
const an_atomic_ref = memoryref(an_atomic_memory)
const a_vector = [1, 2, 3]
const a_pointer = Ptr{Int}(Libc.calloc(16, sizeof(Int))) # valid, so that a missed trap does not crash
const a_closure = @opaque (x::Int) -> x + 1
const a_task = Task(() -> 1)
const a_cfunction = @cfunction(abs, Int, (Int,))
global a_global::Int = 1
global an_untyped_global = 1
global a_declared_global
const a_const = 42
const a_partition = Base.lookup_binding_partition(world(), GlobalRef(@__MODULE__, :a_global))
const THIS = @__MODULE__

loop_up(n) = (s = 0; for i in 1:n; s += i; end; s)
same_again(x) = same_again(x)
endless(n) = (while n > 0; end; n)
val_down(::Val{0}) = 0
val_down(::Val{N}) where {N} = val_down(Val(N - 1))
get_x(m) = m.x
first_of(a, b) = a
@noinline first_of_noinline(a, b) = a

# Each expression ends in the trap of the operation that is named. All of its operands are
# constants, which tempts to fold it, and most would succeed outside of the mode, which tempts
# to delete it if its result is not used.
const TRAPS = Pair{Symbol,Any}[
    # memory
    :getfield => :(getfield(a_mut, :x)),
    :getfield => :(a_mutint.x),
    :getfield => :(getfield(a_mutint, 1, false)),
    :getfield => :(an_atomic.a),
    :getfield => :(@atomic an_atomic.a),
    :getfield => :(getfield(an_undef, :x)),
    :getfield => :(get_x(a_mutint)),
    :getfield => :(length(a_vector)),
    :getfield => :(a_vector[1]),
    :getfield => :(getfield(Int, :super)),
    :isdefined => :(isdefined(a_mut, :x)),
    :isdefined => :(isdefined(an_undef, :x)),
    :isdefined => :(isdefined(a_mutint, :x)), # always defined, so inference knows the answer
    :setfield! => :(setfield!(a_mutint, :x, 1)),
    :setfield! => :(a_mut.x = 1),
    :setfield! => :(@atomic an_atomic.a = 1),
    :swapfield! => :(swapfield!(a_mutint, :x, 1)),
    :modifyfield! => :(modifyfield!(a_mutint, :x, first_of, 1)),
    :modifyfield! => :(@atomic an_atomic.a += 0),
    :replacefield! => :(replacefield!(a_mutint, :x, 1, 1)),
    :setfieldonce! => :(setfieldonce!(a_mut, :x, 1)),
    :memorynew => :(Core.memorynew(Memory{Int}, 2)),
    :memorynew => :(Memory{Int}(undef, 2)),
    :memorynew => :(Memory{Int}(undef, 0)),
    :memorynew => :(Vector{Int}(undef, 2)),
    :memoryrefget => :(Core.memoryrefget(a_ref, :not_atomic, false)),
    :memoryrefget => :(a_memory[1]),
    :const_memoryrefget => :(Core.const_memoryrefget(a_ref, :not_atomic, false)),
    :memoryrefset! => :(Core.memoryrefset!(a_ref, 7, :not_atomic, false)),
    :memoryrefunset! => :(Core.memoryrefunset!(a_ref, :not_atomic, false)),
    :memoryref_isassigned => :(Core.memoryref_isassigned(a_ref, :not_atomic, false)),
    :memoryrefswap! => :(Core.memoryrefswap!(an_atomic_ref, 7, :monotonic, false)),
    :memoryrefmodify! => :(Core.memoryrefmodify!(an_atomic_ref, first_of, 7, :monotonic, false)),
    :memoryrefreplace! => :(Core.memoryrefreplace!(an_atomic_ref, 7, 7, :monotonic, :monotonic, false)),
    :memoryrefsetonce! => :(Core.memoryrefsetonce!(an_atomic_ref, 7, :monotonic, :monotonic, false)),
    :unsafe_memoryrefload => :(Core.unsafe_memoryrefload(a_ref, Int, 0, false)),
    :unsafe_memoryrefstore! => :(Core.unsafe_memoryrefstore!(a_ref, 7, 0, false)),
    :new => :(Mut(1)),
    :new => :(MutInt(1, 2)),
    :new => :(MutUndef()),
    :new => :(Ref(1)),
    :new => :(Ref(1)[]),
    :new => :($(Expr(:new, Mut, 1))),
    :new => :($(Expr(:splatnew, Mut, :((1,))))),
    :_apply_iterate => :(tuple(a_vector...)),
    :_apply_iterate => :(tuple(a_memory...)),
    :_apply_iterate => :(tuple(1:0...)),
    :_apply_iterate => :(first_of(a_vector..., 1)),
    # globals
    :getglobal => :(a_global),
    :getglobal => :(an_untyped_global),
    :getglobal => :(getglobal(THIS, :a_global)),
    :getglobal => :(getglobal(THIS, :a_global, :acquire)),
    :getglobal => :(getfield(THIS, :a_global)),
    :getglobal => :(THIS.a_global),
    :getglobal => :(a_declared_global),
    :getglobal_partition => :(Core.getglobal_partition($(QuoteNode(GlobalRef(@__MODULE__, :a_global))), a_partition, :monotonic)),
    :isdefined => :(isdefined(THIS, :a_global)),
    :isdefinedglobal => :(isdefinedglobal(THIS, :a_global)),
    :isdefinedglobal_partition => :(Core.isdefinedglobal_partition(a_partition, :monotonic)),
    :setglobal! => :(setglobal!(THIS, :a_global, 1)),
    :setglobal! => :(global a_global = 1),
    :swapglobal! => :(swapglobal!(THIS, :a_global, 1)),
    :modifyglobal! => :(modifyglobal!(THIS, :a_global, first_of, 1)),
    :replaceglobal! => :(replaceglobal!(THIS, :a_global, 1, 1)),
    :setglobalonce! => :(setglobalonce!(THIS, :a_global, 1)),
    :setglobal_partition => :(Core.setglobal_partition(a_partition, 1)),
    :swapglobal_partition => :(Core.swapglobal_partition(a_partition, 1)),
    :modifyglobal_partition => :(Core.modifyglobal_partition(a_partition, first_of, 1)),
    :replaceglobal_partition => :(Core.replaceglobal_partition(a_partition, 1, 1)),
    :setglobalonce_partition => :(Core.setglobalonce_partition(a_partition, 1)),
    # native code, and what depends on the machine
    :foreigncall => :(ccall(:jl_ver_major, Cint, ())),
    :foreigncall => :(ccall(:abs, Cint, (Cint,), 1)),
    :foreigncall => :(ccall(a_cfunction, Int, (Int,), 1)),
    :foreigncall => :(@ccall abs(1::Cint)::Cint),
    :foreigncall => :(time_ns()),
    :foreigncall => :(objectid(1)),
    :cfunction => :(@cfunction(abs, Int, (Int,))),
    :foreignglobal => :(cglobal(:jl_n_threads, Cint)),
    :cglobal => :(Core.Intrinsics.cglobal(:jl_n_threads, Cint)),
    :llvmcall => :(Core.Intrinsics.llvmcall("ret i64 1", Int, Tuple{})),
    :llvmcall => :(Base.llvmcall("ret i64 1", Int, Tuple{})),
    :pointerref => :(Core.Intrinsics.pointerref(a_pointer, 1, 1)),
    :pointerref => :(unsafe_load(a_pointer)),
    :pointerset => :(Core.Intrinsics.pointerset(a_pointer, 1, 1, 1)),
    :atomic_fence => :(Core.Intrinsics.atomic_fence(:seq_cst, :system)),
    :atomic_pointerref => :(Core.Intrinsics.atomic_pointerref(a_pointer, :monotonic)),
    :atomic_pointerset => :(Core.Intrinsics.atomic_pointerset(a_pointer, 1, :monotonic)),
    :atomic_pointerswap => :(Core.Intrinsics.atomic_pointerswap(a_pointer, 1, :monotonic)),
    :atomic_pointermodify => :(Core.Intrinsics.atomic_pointermodify(a_pointer, first_of, 1, :monotonic)),
    :atomic_pointerreplace => :(Core.Intrinsics.atomic_pointerreplace(a_pointer, 1, 1, :monotonic, :monotonic)),
    :have_fma => :(Core.Intrinsics.have_fma(Float64)),
    :have_fma => :(fma(1.0, 2.0, 3.0)),
    :cpu_supports => :(Core.Intrinsics.cpu_supports(:sse2)),
    # calls that leave the mode
    :new_opaque_closure => :(@opaque x -> x),
    :opaque_closure => :(a_closure(1)),
    :invoke => :(invoke(first_of, Tuple{Any,Any}, 1, 2)),
    :invoke => :(@invoke first_of(1::Any, 2::Any)),
    :invokelatest => :(invokelatest(first_of, 1, 2)),
    :invoke_in_world => :(Core.invoke_in_world(Core.typemax_UInt, first_of, 1, 2)),
    :_call_in_world_total => :(Core._call_in_world_total(Core.typemax_UInt, first_of, 1, 2)),
    :current_scope => :(Core.current_scope()),
    :_new_cancel_source => :(Core._new_cancel_source()),
    :cancellation_point! => :(Core.cancellation_point!(nothing)),
    :finalizer => :(Core.finalizer(first_of, a_mut)),
    :finalizer => :(finalizer(identity, a_mut)),
    :_task => :(Core._task(first_of, 0)),
    :task_result_type => :(Core.task_result_type(a_task)),
    :_rethrow => :(rethrow()),
    :_rethrow => :(rethrow(DivideError())),
    # definitions
    :_structtype => :(Core._structtype(THIS, :A, Core.svec(), Core.svec(), Core.svec(), false, 0)),
    :_abstracttype => :(Core._abstracttype(THIS, :A, Core.svec())),
    :_primitivetype => :(Core._primitivetype(THIS, :A, Core.svec(), 8)),
    :_setsuper! => :(Core._setsuper!(Mut, Any)),
    :_typebody! => :(Core._typebody!(Mut, Core.svec(Any))),
    :_equiv_typedef => :(Core._equiv_typedef(Mut, Mut)),
    :declare_global => :(Core.declare_global(THIS, :a_global, false)),
    :declare_const => :(Core.declare_const(THIS, :a_new_const, 1)),
    :define_method => :(Core.define_method(THIS, :a_new_function)),
    :_import => :(Core._import(THIS, Base, :a_new_import)),
    :_using => :(Core._using(THIS, Base)),
    :depwarn_binding => :(Core.depwarn_binding(1)),
    :_expr => :(Expr(:call, :f)),
    :copyast => :(first_of($(Expr(:quote, :(1 + 2))), 1)), # lowering drops one that is not used at all
    :foreigncall => :(Core.eval(THIS, 1)),
    # termination
    :backedge => :(endless(1)), # the one that would not succeed outside of the mode
    :recursion => :(same_again(1)),
    :depth_limit => :(val_down(Val(2000))),
]

# The programs for these are further down: the first two are only possible in generated code, and
# the third takes an older world. The last one only ends evaluations that the compiler tries.
const NOT_IN_TRAPS = Set(["the_exception", "method", "_rcjulia_call", "fold"])

@testset "every trap in the sources has a program" begin
    src = joinpath(@__DIR__, "..", "src")
    if isdir(src)
        ops = Set{String}()
        for file in readdir(src; join=true)
            endswith(file, ".c") || continue
            for m in eachmatch(r"jl_(?:check_rc|capability_error)\(\"([^\"]*)\"\)", read(file, String))
                push!(ops, m[1])
            end
        end
        @test length(ops) > 80
        @test isempty(setdiff(ops, NOT_IN_TRAPS, String[string(op) for (op, _) in TRAPS]))
    end
end

# The places. Each is a function of the trapping expression, and gives the definitions to
# evaluate, the body of a method `f` with the parameters `params`, and pairs of arguments with
# the expected outcomes, where `:trap` stands for the trap.
const THROWS_FIRST = throws(DivideError())
@noinline throw_one() = throw(DomainError(1))
const PLACES = Pair{Symbol,Any}[
    :value => ex -> (nothing, (), ex, [() => :trap]),
    :unused => ex -> (nothing, (), :($ex; 1), [() => :trap]),
    :unused_before_return => ex -> (nothing, (:x,), :(y = x; $ex; return y), [(1,) => :trap]),
    :dead_argument => ex -> (nothing, (), :(first_of(1, $ex)), [() => :trap]),
    :dead_argument_noinline => ex -> (nothing, (), :(first_of_noinline(1, $ex)), [() => :trap]),
    :dead_element => ex -> (nothing, (), :(($ex, 1)[2]), [() => :trap]),
    :branch => ex -> (nothing, (:c,), :(c ? ($ex; 2) : 1), [(false,) => returns(1), (true,) => :trap]),
    :branch_unused => ex -> (nothing, (:c,), :(if c; $ex; end; 3), [(false,) => returns(3), (true,) => :trap]),
    :dead_branch => ex -> (nothing, (), :(false ? $ex : 1), [() => returns(1)]),
    :constant_branch => ex -> (nothing, (), :(a_const == 42 ? ($ex; 1) : 2), [() => :trap]),
    :type_branch => ex -> (nothing, (:x,), :(x isa Int ? ($ex; 1) : 2), [(1,) => :trap, (1.0,) => returns(2)]),
    :and => ex -> (nothing, (:c,), :(c && ($ex; true)), [(false,) => returns(false), (true,) => :trap]),
    :catches => ex -> (nothing, (), :(try $ex; 1 catch; 2 end), [() => :trap]),
    :catches_value => ex -> (nothing, (), :(try $ex catch e; e end), [() => :trap]),
    :catches_else => ex -> (nothing, (), :(try $ex catch; 2 else 1 end), [() => :trap]),
    :finally_return => ex -> (nothing, (), :(try return $ex finally return 1 end), [() => :trap]),
    :finally_throw => ex -> (nothing, (), :(try $ex finally throw_one() end), [() => :trap]),
    :catches_twice => ex -> (nothing, (), :(try; try $ex catch; throw_one() end catch; 2 end), [() => :trap]),
    :in_catch => ex -> (nothing, (), :(try throw_one() catch; $ex; 1 end),
                        [() => ex.args[1] == :(rethrow()) ? throws(DomainError) :
                               ex.args[1] == :(rethrow(DivideError())) ? throws(DivideError()) : :trap]),
    :in_finally => ex -> (nothing, (:x,), :(try x finally $ex end), [(1,) => :trap]),
    :after_throw => ex -> (nothing, (:x,), :(y = div(1, x); $ex; y), [(0,) => THROWS_FIRST, (1,) => :trap]),
    :before_throw => ex -> (nothing, (:x,), :($ex; div(1, x)), [(0,) => :trap, (1,) => :trap]),
    :arguments_before => ex -> (nothing, (:x,), :(tuple($ex, div(1, x))), [(0,) => :trap, (1,) => :trap]),
    :arguments_after => ex -> (nothing, (:x,), :(tuple(div(1, x), $ex)), [(0,) => THROWS_FIRST, (1,) => :trap]),
    :before_unreachable => ex -> (nothing, (), :($ex; throw_one()), [() => :trap]),
    :unreachable => ex -> (nothing, (), :(throw_one(); $ex), [() => throws(DomainError)]),
    :inline_callee => ex -> (:(@inline g() = ($ex; nothing)), (), :(g(); 1), [() => :trap]),
    :noinline_callee => ex -> (:(@noinline g() = ($ex; nothing)), (), :(g(); 1), [() => :trap]),
    # an annotation is a promise about ordinary Julia; it does not say that the mode allows it
    :total_callee => ex -> (:(Base.@assume_effects :total g() = ($ex; nothing)), (), :(g(); 1), [() => :trap]),
    :removable_callee => ex -> (:(Base.@assume_effects :removable :nothrow @noinline g(x) = ($ex; x)), (:x,), :(g(x); 1), [(1,) => :trap]),
    :constant_argument => ex -> (:(@noinline g(c) = c ? ($ex; 1) : 2), (), :((g(false), g(true))), [() => :trap]),
    :constant_argument_dead => ex -> (:(@noinline g(c) = c ? ($ex; 1) : 2), (), :((g(false), g(false))), [() => returns((2, 2))]),
    :higher_order => ex -> (nothing, (), :(map(x -> ($ex; x), (1, 2)); 1), [() => :trap]),
    :higher_order_none => ex -> (nothing, (), :(map(x -> ($ex; x), ())), [() => returns(())]),
    :typeassert => ex -> (nothing, (), :(($ex)::Union{}), [() => :trap]),
    :compared => ex -> (nothing, (), :(x = $ex; x === x), [() => :trap]),
    :generated => ex -> (:(@generated g(x) = $(QuoteNode(:($ex; x)))), (:x,), :(g(x); 1), [(1,) => :trap]),
    :nested_mode => ex -> (:(g() = $ex), (:w,), :(try Core._rcjulia_call(w, g) catch; 1 end), :world),
    :deferred => ex -> (nothing, (), :(h = () -> $ex; h === 1), [() => returns(false)]),
]

# (function, arguments, expected outcome, label)
const TRAP_PROGRAMS = Tuple{Any,Tuple,Outcome,String}[]
let n = 0
    for (op, ex) in TRAPS, (place, build) in PLACES
        n += 1
        f, g = Symbol(:trap_, n), Symbol(:callee_, n)
        rename(e) = e === :g ? g : e isa Expr ? Expr(e.head, map(rename, e.args)...) : e
        # in a block, since an assignment is something else among arguments
        defs, params, body, cases = build(Expr(:block, ex))
        # a method that a macro makes cannot be in a generated function
        place === :generated && Meta.isexpr(ex, :macrocall) && op === :new_opaque_closure && continue
        defs === nothing || Core.eval(THIS, rename(defs))
        method = Core.eval(THIS, :($f($(params...)) = $(rename(body))))
        cases === :world && (cases = [(world(),) => :trap])
        for (args, expected) in cases
            args isa Function && (args = args())
            push!(TRAP_PROGRAMS, (method, args,
                                  expected === :trap ? trap(op) : expected, "$place: $ex, $args"))
        end
    end
end
@testset "traps in every place" begin
    for (f, args, expected, label) in TRAP_PROGRAMS
        check(expected, f, args...; label)
    end
end

@generated gen_the_exception() = Expr(:the_exception)
@generated gen_the_exception_unused() = Expr(:block, Expr(:(=), :e, Expr(:the_exception)), 1)
# the lowered code of a function, with another statement in the place of the call of `first_of`
template() = (first_of(1, 2); 1)
const TEMPLATE = Base.uncompressed_ast(only(methods(template)))
function template_with(stmt)
    ci = copy(TEMPLATE)
    i = findfirst(e -> Meta.isexpr(e, :call), ci.code)
    ci.code[i] = stmt
    return ci
end
for (name, stmt) in (:gen_method => Expr(:method, GlobalRef(THIS, :a_new_method)),
                     :gen_loop_untaken => Core.GotoIfNot(true, 1),
                     :gen_loop_goto => Core.GotoNode(1),
                     :gen_enter_backwards => Core.EnterNode(1),
                     :gen_wrong_type => Core.PiNode(1.5, Int))
    code = template_with(stmt)
    stmt isa Core.PiNode && (code.code[end] = Core.ReturnNode(Core.SSAValue(findfirst(x -> x === stmt, code.code))))
    @eval function $name()
        $(Expr(:meta, :generated, (world, source, self) -> copy(code)))
        $(Expr(:meta, :generated_only))
    end
end
# a method that is active while a generator expands another instance of it
@testset "re-entry of a generated function that is not expanded yet" begin
    for (i, (_, mode)) in enumerate(engines()), k in 1:2
        f = Core.eval(THIS, :(@generated function $(Symbol(:gen_reenters_, i, :_, k))(x)
            x === Int ? :($$(Symbol(:gen_reenters_, i, :_, k))((x, x))) : 0
        end))
        @test same_outcome(with_engine(() -> outcome(f, 1), mode), trap(:recursion))
        @test same_outcome(with_engine(() -> outcome(f, 1.0), mode), returns(0))
    end
end
c_asks_wrong_type() = gen_wrong_type() === 1.5
# (with assertions the interpreter does look at the type)
ccall(:jl_is_assertsbuild, Int8, ()) == 0 && @testset "a type in generated code that is wrong" begin
    check(returns(1.5), gen_wrong_type)
    check(returns(true), c_asks_wrong_type)
end
# What the interpreter takes for a value in a `PiNode` would be another statement in its place.
function gen_from(name::Symbol, code::Vector{Any})
    ci = copy(TEMPLATE)
    ci.code = code
    ci.ssavaluetypes = length(code)
    ci.ssaflags = zeros(UInt32, length(code))
    ci.debuginfo = Core.DebugInfo(:none)
    @eval function $name()
        $(Expr(:meta, :generated, (world, source, self) -> copy(ci)))
        $(Expr(:meta, :generated_only))
    end
end
const ODD_PINODES = Any[Core.ReturnNode(9), Core.GotoNode(3), Core.GotoIfNot(false, 3), Core.EnterNode(3), LineNumberNode(1, :f),
    Core.PiNode(5, Any), Core.NewvarNode(Core.SlotNumber(1)), Expr(:boundscheck, false), Expr(:call, GlobalRef(Core, :tuple), 1), :THIS]
@testset "a node in a `PiNode`" begin
    # (a `PiNode` with a type that is right was once a value in compiled code, too)
    for (i, value) in enumerate(Any[1.5, nothing, QuoteNode(:q), GlobalRef(THIS, :first_of), ODD_PINODES...]), used in (true, false)
        name = Symbol(:gen_pinode_, i, used ? :_used : :_unused)
        gen_from(name, Any[Core.PiNode(value, Any), Expr(:call, GlobalRef(Core, :tuple), used ? Core.SSAValue(1) : 1), Core.ReturnNode(Core.SSAValue(2))])
        f = Core.eval(THIS, name)
        calls_it = Core.eval(THIS, :(() -> ($name(),)))
        tries_it = Core.eval(THIS, :(() -> try ($name(),) catch; 0 end))
        for g in (f, calls_it, tries_it)
            (interpreted, compiled) = (@invokelatest(with_engine(() -> outcome(g), mode)) for mode in (0, 1))
            @test (value, used, describe(compiled)) == (value, used, describe(interpreted))
            i <= 3 && @test interpreted.kind === :returns
        end
    end
end
gen_from(:gen_undef_global, Any[Expr(:throw_undef_if_not, :x, GlobalRef(THIS, :a_global)), Core.ReturnNode(1)])
gen_from(:gen_undef_partition, Any[Expr(:throw_undef_if_not, :x, a_partition), Core.ReturnNode(1)])
gen_from(:gen_undef_false, Any[Expr(:throw_undef_if_not, :x, false), Core.ReturnNode(1)])
gen_from(:gen_preserve_global, Any[Expr(:gc_preserve_begin, GlobalRef(THIS, :a_global)), Expr(:gc_preserve_end, Core.SSAValue(1)), Core.ReturnNode(1)])
gen_from(:gen_preserve_undefined, Any[Expr(:gc_preserve_begin, GlobalRef(THIS, :this_is_not_defined)), Expr(:gc_preserve_end, Core.SSAValue(1)), Core.ReturnNode(1)])
@testset "traps that only generated code can contain" begin
    check(trap(:getglobal), gen_undef_global)
    check(trap(:getglobal), gen_undef_partition)
    check(throws(UndefVarError), gen_undef_false)
    check(returns(1), gen_preserve_global)
    check(returns(1), gen_preserve_undefined)
    check(trap(:the_exception), gen_the_exception)
    check(trap(:the_exception), gen_the_exception_unused)
    check(trap(:method), gen_method)
    # jumps backwards that no loop makes: refused when the function is called, also if not taken
    check(trap(:backedge), gen_loop_untaken)
    check(trap(:backedge), gen_loop_goto)
    check(trap(:backedge), gen_enter_backwards)
    try
        error("what the caller of the mode handles")
    catch
        check(trap(:the_exception), gen_the_exception)
        check(trap(:the_exception), gen_the_exception_unused)
        check(trap(:_rethrow), rethrow)
        check(trap(:_rethrow), rethrow, DivideError())
    end
end

################################################################################################
# Recursion: what is accepted, what is refused, and with which trap
################################################################################################

struct Nil end
struct Cons
    head::Any
    tail::Union{Cons,Nil}
end
struct Pair2
    a::Any
    b::Any
end
struct Pt{T}
    x::T
    y::T
end
abstract type Tree end
struct Leaf <: Tree end
struct Node <: Tree
    left::Tree
    value::Int
    right::Tree
end
list(n) = foldl((l, i) -> Cons(i, l), 1:n; init=Nil())
full(d) = d == 0 ? Leaf() : Node(full(d - 1), d, full(d - 1))

r_fact(n) = n <= 1 ? 1 : n * r_fact(n - 1)
r_fib(n) = n < 2 ? n : r_fib(n - 1) + r_fib(n - 2)
r_up(n) = n >= 10 ? n : r_up(n + 1)
r_same(x) = r_same(x)
r_below_zero(n) = n == -3 ? 0 : r_below_zero(n - 1)
r_float(x) = x < 1 ? x : r_float(x / 2)
r_float_down(x) = x < -2 ? x : r_float_down(x - 1.0) # the bits of a negative float grow
r_bool(b) = b ? r_bool(false) : 0
r_char(c) = c == 'a' ? 0 : r_char(c - 1)
r_wide(n) = n == 0 ? 0 : r_wide(n - 0x1)
r_ack(m, n) = m == 0 ? n + 1 : n == 0 ? r_ack(m - 1, 1) : r_ack(m - 1, r_ack(m, n - 1))
r_lex(a, b) = a == 0 ? b : b == 0 ? r_lex(a - 1, 5) : r_lex(a, b - 1)
r_second(a, b) = b == 0 ? a : r_second(a + 1, b - 1) # the first argument that differs decides
r_gcd(a, b) = b == 0 ? a : r_gcd(b, a % b)
r_gcd2(b, a) = b == 0 ? a : r_gcd2(a % b, b)
r_peel() = 0
r_peel(x, xs...) = 1 + r_peel(xs...)
r_tail(t) = t === () ? 0 : t[1] + r_tail(Base.tail(t))
r_grow(t) = length(t) > 3 ? 0 : r_grow((t..., 1))
r_val(::Val{0}) = 0
r_val(::Val{N}) where {N} = 1 + r_val(Val(N - 1))
r_val_up(::Val{N}) where {N} = N == 5 ? 0 : r_val_up(Val(N + 1))
r_even(n) = n == 0 ? true : r_odd(n - 1)
r_odd(n) = n == 0 ? false : r_even(n - 1)
r_pingpong(n) = r_pongping(n)
r_pongping(n) = r_pingpong(n)
r_len(l) = l isa Nil ? 0 : 1 + r_len(l.tail)
r_sum(l::Nil) = 0
r_sum(l::Cons) = l.head + r_sum(l.tail)
r_copy(l) = l isa Nil ? l : r_copy(Cons(l.head, l.tail))
r_rest(l) = l isa Nil ? 0 : r_rest(Cons(0, l.tail)) # as large as before
r_mirror(t::Leaf) = t
r_mirror(t::Node) = Node(r_mirror(t.right), t.value, r_mirror(t.left))
r_types(::Type{Union{}}) = 0
r_types(::Type{T}) where {T} = T === Int ? 1 : r_types(T.parameters[1])
r_types_up(::Type{T}) where {T} = r_types_up(Tuple{T})
r_ping_types(::Type{T}, x) where {T} = r_ping_types(T === Int ? Float64 : Int, x)
r_visit(::Type{T}) where {T} = T === Int ? r_visit(Float64) : T === Float64 ? r_visit(Int8) : :done
r_apply(f, x) = f(x)
r_y(f) = x -> f(r_y(f))(x)
r_fact_y = r_y(self -> n -> n == 0 ? 1 : n * self(n - 1))
r_map(f, t) = t === () ? () : (f(t[1]), r_map(f, Base.tail(t))...)
r_nested_map(t) = r_map(x -> r_map(y -> y + 1, x), t)
r_call0(f) = f()
r_symbol(s) = s === :a ? r_symbol(:b) : s
r_string(s) = s === "a" ? r_string("b") : s
r_union(x::Union{Int,Nothing}) = x === nothing ? 0 : x == 0 ? r_union(nothing) : r_union(x - 1)
r_tuple(t) = t[1] == 0 ? t[2] : r_tuple((t[1] - 1, t[2] + 1))
r_tuple_up(t) = t[2] == 0 ? t[1] : r_tuple_up((t[1] + 1, t[2] - 1))
r_pt(p) = p.x == 0 ? p.y : r_pt(Pt(p.x - 1, p.y + 1))
r_unused(n) = (n == 0 || r_unused(n - 1); 7)              # the result of the recursion is not used
r_unused_same(n) = (n == 0 || r_unused_same(n); 7)        # nor here, where it would not end
r_unused_total(x) = (r_total_same(x); 7)
Base.@assume_effects :total r_total_same(x) = x == 0 ? 0 : r_total_same(x)
r_constant() = r_same(1)
r_dead_same(x) = x == 0 ? 0 : (false && r_dead_same(x); 1)
r_in_try(n) = try n == 0 ? div(1, 0) : r_in_try(n - 1) catch; n end
r_in_catch(n) = try div(1, 0) catch; n == 0 ? 0 : 1 + r_in_catch(n - 1) end
r_kw(n; acc=0) = n == 0 ? acc : r_kw(n - 1; acc=acc + n)
r_kw_down(n; left=n) = n == 0 ? left : r_kw_down(n - 1; left=left - 1)
r_default(n, m=n) = n == 0 ? m : r_default(n - 1)
r_vararg_up(xs...) = length(xs) > 3 ? length(xs) : r_vararg_up(xs..., 1)
r_abstract(@nospecialize(x)) = x isa Int ? (x == 0 ? 0 : r_abstract(x - 1)) : 1
r_loop_type(x::Int) = r_loop_type(1.0)
r_loop_type(x::Float64) = r_loop_type(1)
r_nest(n, t) = n == 0 ? t : r_nest(n - 1, (t,))             # a type that is n deep, stored inline
r_nest_pairs(n, t) = n == 0 ? t : r_nest_pairs(n - 1, (t, n))
r_nested_apply(t) = Core._apply_iterate(t...)
nested_apply(n) = foldl((t, _) -> Core.svec(iterate, Core._apply_iterate, t), 1:n; init=Core.svec(iterate, identity, Core.svec(1)))
r_throw(n) = n == 0 ? throw(DomainError(n)) : r_throw(n - 1)
# the inner `map` is part of the code of the closure, where the outer one has to know about it
r_map_inner(a::Int, b...) = map(x -> b, (0, 0))
r_map_outer(a) = map(x -> r_map_inner(a, 0), (0, 0))
@generated r_generated(::Val{N}) where {N} = N == 0 ? 0 : :(1 + r_generated(Val($(N - 1))))

@testset "recursion" begin
    for (expected, f, args...) in (
            (returns(3628800), r_fact, 10),
            (returns(55), r_fib, 10),
            (trap(:recursion), r_up, 0),
            (returns(10), r_up, 10),
            (trap(:recursion), r_same, 1),
            (trap(:recursion), r_same, nothing),
            (trap(:recursion), r_below_zero, 0),
            (returns(0.78125), r_float, 100.0),
            (trap(:recursion), r_float_down, 1.0),
            (returns(0), r_bool, true),
            (returns(0), r_char, 'e'),
            (returns(0), r_wide, 0x05),
            (returns(0), r_wide, UInt128(5)),
            (returns(9), r_ack, 2, 3),
            (returns(5), r_lex, 3, 2),
            (trap(:recursion), r_second, 1, 2),
            (returns(1), r_second, 1, 0),
            (returns(6), r_gcd, 48, 18),
            (trap(:recursion), r_gcd, 18, 48),
            (returns(6), r_gcd2, 18, 48),
            (returns(3), r_peel, 1, 2.0, "3"),
            (returns(6), r_tail, (1, 2, 3)),
            (trap(:recursion), r_grow, ()),
            (returns(4), r_val, Val(4)),
            (returns(0), r_val_up, Val(1)), # only the frame cap would end this
            (returns(true), r_even, 10),
            (returns(false), r_even, 11),
            (trap(:recursion), r_pingpong, 1),
            (returns(20), r_len, list(20)),
            (returns(210), r_sum, list(20)),
            (trap(:recursion), r_copy, list(3)),
            (trap(:recursion), r_rest, list(3)),
            (returns(full(4)), r_mirror, full(4)),
            (returns(1), r_types, Tuple{Tuple{Tuple{Int}}}),
            (trap(:recursion), r_types_up, Int),
            (trap(:recursion), r_ping_types, Int, 1),
            (returns(:done), r_visit, Int),
            (returns(3), r_apply, x -> r_apply(y -> r_apply(z -> z + 1, y), x), 2),
            (returns(((2, 3), (4, 5))), r_nested_map, ((1, 2), (3, 4))),
            (trap(:recursion), r_symbol, :a),
            (trap(:recursion), r_string, "a"),
            (returns(0), r_union, 3),
            (returns(7), r_tuple, (3, 4)),
            (trap(:recursion), r_tuple_up, (3, 4)),
            (returns(7), r_pt, Pt(3, 4)),
            (returns(7), r_unused, 5),
            (trap(:recursion), r_unused_same, 1),
            (returns(7), r_unused_same, 0),
            (trap(:recursion), r_unused_total, 1),
            (returns(7), r_unused_total, 0),
            (trap(:recursion), r_constant),
            (returns(1), r_dead_same, 1),
            (returns(0), r_in_try, 5),
            (returns(5), r_in_catch, 5),
            # the named tuple comes before the arguments, and the first difference decides
            (trap(:recursion), r_kw, 5),
            (returns(0), r_kw_down, 5),
            (returns(0), r_default, 5),
            (trap(:recursion), r_vararg_up, 1),
            (returns(0), r_abstract, 3),
            (returns(1), r_abstract, "a"),
            (trap(:recursion), r_loop_type, 1),
            (throws(DomainError(0)), r_throw, 5),
            (trap(:recursion), r_map_outer, 2),
            (returns(3), r_generated, Val(3)))
        check(expected, f, args...)
    end
    # To compile a method for each of these types takes a time that grows with the third power of
    # `n`, in ordinary Julia as well (10 s for 300), so only the interpreter gets the larger ones.
    for (f, n, value) in ((r_nest, 10, foldl((t, _) -> (t,), 1:10; init=1)), (r_nest, 100, foldl((t, _) -> (t,), 1:100; init=1)),
                          (r_nest_pairs, 10, foldl((t, i) -> (t, i), 10:-1:1; init=1)), (r_nest_pairs, 100, foldl((t, i) -> (t, i), 100:-1:1; init=1)))
        check(returns(value), f, n, 1; label="$f($n, 1)")
    end
    with_engine(0) do
        @test same_outcome(outcome(r_nest, 900, 1), returns(foldl((t, _) -> (t,), 1:900; init=1)))
        @test same_outcome(outcome(r_nest_pairs, 900, 1), returns(foldl((t, i) -> (t, i), 900:-1:1; init=1)))
    end
    for n in (10, 300, 900)
        # (no frame is counted for a builtin that applies a builtin: with 30000 of them the stack
        # overflows, today)
        check(returns(1), r_nested_apply, nested_apply(n))
    end
end

################################################################################################
# The cap on frames: exactly 1000, and never a matter of what was inlined
################################################################################################

const CAP = 1000
# `chain_k(x)` calls `chain_{k-1}(x)`, so it takes k + 1 frames
chain_0(x) = x
effect_chain_0(x) = nothing
throw_chain_0(x) = throw(x)
try_chain_0(x) = x
for k in 1:CAP+1
    chain(s, k) = Symbol(s, :_chain_, k)
    @eval $(Symbol(:chain_, k))(x) = $(Symbol(:chain_, k - 1))(x)
    @eval $(chain(:effect, k))(x) = ($(chain(:effect, k - 1))(x); nothing)
    @eval $(chain(:throw, k))(x) = $(chain(:throw, k - 1))(x)
    k <= 100 && @eval $(chain(:try, k))(x) = try $(chain(:try, k - 1))(x) catch; 0 end
end
# nothing but intrinsics, so that a call takes one frame
using Core: current_scope
import Core.Intrinsics: slt_int, sub_int, add_int, eq_int, sdiv_int, checked_sdiv_int
d_down(n) = eq_int(n, 0) ? 0 : d_down(sub_int(n, 1))                       # n + 1 frames
d_not_tail(n) = eq_int(n, 0) ? 0 : add_int(1, d_not_tail(sub_int(n, 1)))
d_calls(n) = n == 0 ? 0 : d_calls(n - 1)                                   # and one for `==`
d_a(n) = eq_int(n, 0) ? 0 : d_b(sub_int(n, 1))
d_b(n) = eq_int(n, 0) ? 1 : d_c(sub_int(n, 1))
@inline d_c(n) = eq_int(n, 0) ? 2 : d_a(sub_int(n, 1))
d_try(n) = eq_int(n, 0) ? 0 : try d_try(sub_int(n, 1)) catch; -1 end
d_finally(n) = eq_int(n, 0) ? 0 : try d_finally(sub_int(n, 1)) finally 1 end
d_throw(n) = eq_int(n, 0) ? throw(:bottom) : d_throw(sub_int(n, 1))
d_catch(n) = eq_int(n, 0) ? throw(:bottom) : try d_catch(sub_int(n, 1)) catch; rethrow() end
d_nested(w, n) = eq_int(n, 0) ? 0 : Core._rcjulia_call(w, d_nested, w, sub_int(n, 1))
d_splat(n) = eq_int(n, 0) ? 0 : d_splat((sub_int(n, 1),)...)
d_unused(n) = (eq_int(n, 0) || d_unused(sub_int(n, 1)); 5)
@inline identity_frame(x) = x
# at the bottom one more frame: of a function that a compiler removes or folds
d_then(f, n) = eq_int(n, 0) ? f() : d_then(f, sub_int(n, 1))
d_then_unused(f, n) = eq_int(n, 0) ? (f(); 0) : d_then_unused(f, sub_int(n, 1))
b_leaf() = 0
b_inlined() = identity_frame(0)
b_unused() = (identity_frame(0); 0)
b_untaken() = false ? identity_frame(0) : 0
b_folded() = 1 + 1
b_methoderror() = identity_frame(1, 2)
b_throw() = throw(DomainError(1))
b_divide() = checked_sdiv_int(1, 0)
b_backedge() = loop_up(0)
b_trap() = current_scope()
b_trap_property() = Core.current_scope()                                   # `getproperty` takes a frame
b_undefined() = this_name_is_defined_nowhere
b_catch() = try identity_frame(0) catch; 1 end
b_same() = d_then(b_same, 0)
b_total() = (total_frame(0); 0)
Base.@assume_effects :total total_frame(x) = x

@testset "the cap on frames" begin
    for (k, expected) in ((CAP - 2, returns(1)), (CAP - 1, returns(1)), (CAP, trap(:depth_limit)), (CAP + 1, trap(:depth_limit)))
        check(expected, getglobal(THIS, Symbol(:chain_, k)), 1)
        expected.kind === :returns && (expected = returns(nothing))
        check(expected, getglobal(THIS, Symbol(:effect_chain_, k)), 1)
        expected.kind === :returns && (expected = throws(1))
        check(expected, getglobal(THIS, Symbol(:throw_chain_, k)), 1)
    end
    check(returns(1), try_chain_100, 1)
    capped(f, last, value, before=()) = for n in last-1:last+2
        check(n <= last ? value(n) : trap(:depth_limit), f, before..., n)
    end
    capped(d_down, CAP - 1, n -> returns(0))
    capped(d_not_tail, CAP - 1, n -> returns(n))
    capped(d_calls, CAP - 2, n -> returns(0))
    capped(d_a, CAP - 1, n -> returns(n % 3))
    capped(d_try, CAP - 1, n -> returns(0))
    capped(d_finally, CAP - 1, n -> returns(0))
    capped(d_throw, CAP - 1, n -> throws(:bottom))
    capped(d_catch, CAP - 2, n -> throws(:bottom)) # `rethrow` and `getproperty` take two frames
    capped(d_nested, CAP - 1, n -> returns(0), (world(),))
    capped(d_splat, CAP - 1, n -> returns(0))
    capped(d_unused, CAP - 1, n -> returns(5))
    # far beyond it, too
    for f in (d_down, d_not_tail, d_try, d_throw, d_unused), n in (10^4, 10^6, typemax(Int))
        check(trap(:depth_limit), f, n)
    end
    # what the last frame does. `d_then(f, n)` takes n + 1 frames, `f` one more
    for then in (d_then, d_then_unused)
        value(x) = returns(then === d_then ? x : 0)
        last = CAP - 2
        for (f, below, at) in (
                # at: the frame of `f` is the last one; below: there is one more
                (b_leaf, value(0), value(0)),
                (b_inlined, value(0), trap(:depth_limit)),
                (b_unused, value(0), trap(:depth_limit)),
                (b_total, value(0), trap(:depth_limit)),
                (b_untaken, value(0), value(0)),
                (b_folded, value(2), trap(:depth_limit)),
                (b_methoderror, throws(MethodError), throws(MethodError)),
                (b_throw, throws(DomainError), trap(:depth_limit)), # the constructor takes a frame
                (b_divide, throws(DivideError()), throws(DivideError())),
                (b_backedge, trap(:backedge), trap(:backedge)),
                (b_trap, trap(:current_scope), trap(:current_scope)),
                (b_trap_property, trap(:current_scope), trap(:depth_limit)),
                (b_undefined, throws(UndefVarError), throws(UndefVarError)),
                (b_catch, value(0), trap(:depth_limit)))
            check(below, then, f, last - (f === b_throw ? 2 : 1))
            check(at, then, f, last)
            check(trap(:depth_limit), then, f, last + 1)
        end
        check(trap(:depth_limit), then, b_same, last)
    end
end

@testset "deep recursion in a task with a small stack" begin
    # what the machine allows is not an outcome of the call, but it must leave nothing behind
    in_task(f, args...; stack) = fetch(schedule(Task(() -> outcome(f, args...), stack)))
    for (_, mode) in engines(), stack in (0, 1 << 16, 1 << 18, 1 << 20), (f, value) in ((d_down, 0), (d_not_tail, 999), (d_try, 0))
        # Julia throws a stack overflow to the innermost handler, where it can happen again at once, for ever
        f === d_try && stack != 0 && continue
        with_engine(mode) do
            got = in_task(f, CAP - 1; stack)
            @test same_outcome(got, returns(value)) || (stack != 0 && same_outcome(got, throws(StackOverflowError())))
            got = in_task(f, CAP; stack)
            @test same_outcome(got, trap(:depth_limit)) || (stack != 0 && same_outcome(got, throws(StackOverflowError())))
            @test same_outcome(in_task(r_fact, 10; stack), returns(3628800))
        end
    end
end

################################################################################################
# Exceptions
################################################################################################

struct MyError <: Exception
    a::Any
    b::Int
end
struct Typed
    x::Int
    y::Float64
end
x_index(t, i) = t[i]
x_index_inbounds(t, i) = @inbounds t[i]
x_field(x, s) = getfield(x, s)
x_property(x) = x.nothing_like_this
x_add(a, b) = a + b
x_ambiguous(a::Int, b) = 1
x_ambiguous(a, b::Int) = 2
x_call(f, args...) = f(args...)
x_assert(x) = x::Int
x_assert_union(x) = (x::Union{Int,Nothing}) === nothing
x_convert(T, x) = convert(T, x)
x_construct(a, b) = Typed(a, b)
x_undefined() = this_name_is_defined_nowhere
x_undefined_local(c) = (c && (y = 1); y)
x_static_parameter(x::Vararg{T}) where {T} = T
x_kw(; a, b=1) = a + b
x_kw_callers(n) = n == 0 ? x_kw() : n == 1 ? x_kw(a=1) : n == 2 ? x_kw(a=1, c=2) : x_kw(a="", b=2)
x_error() = error("a message")
x_unused_throw(x) = (div(1, x); 1)
x_unused_index(t, i) = (t[i]; 1)
x_unused_assert(x) = (x::Int; 1)
x_unused_undefined() = (this_name_is_defined_nowhere; 1)
x_unused_convert(x) = (convert(Int, x); 1)
x_unused_checked(x) = (Base.checked_add(x, 1); 1)
x_order(x, t) = (div(1, x), t[5])            # two operations that throw: the first one wins
x_order2(x, t) = (t[5], div(1, x))
x_order3(x, y) = (a = x::Int; b = div(1, y); (a, b))
x_order4(x, t) = tuple(t[x], this_name_is_defined_nowhere)
x_both_branches(c, x) = c ? div(1, x) : rem(1, x)
x_hoist(c, x) = c ? 0 : div(1, x)
x_rethrow(x) = try div(1, x) catch; rethrow() end
x_rethrow_other(x) = try div(1, x) catch e; throw(MyError(e, 1)) end
x_type_of(x) = try div(1, x) catch e; typeof(e) end
x_catch_value(f, args...) = try f(args...) catch e; e end
x_finally(x) = try div(1, x) finally identity(2) end
x_finally_value(x) = try div(1, x) catch; 5 finally 6 end
x_finally_return(x) = try return div(1, x) finally return 8 end
x_else(x) = try div(1, x) catch; :caught else :else end
x_else_throws(x) = try x catch; :caught else div(1, 0) end
x_nested(x) = try; try div(1, x) catch e; throw(MyError(e, 2)) end catch e; e.a end
x_state(x) = (y = 1; try y = 2; div(1, x); y = 3 catch end; y) # which assignments happened
x_state2(x, t) = (y = 0; try y = t[x]; y = t[y]; y = -1 catch end; y)
x_after(x) = (y = try div(1, x) catch; 0 end; z = try div(2, x) catch; 0 end; (y, z))
x_twice() = (try div(1, 0) catch; end; try throw(MyError(1, 2)) catch e; e end)
x_in_catch() = try div(1, 0) catch; try throw(MyError(1, 2)) catch; end; rethrow() end
x_in_catch_value() = try; try div(1, 0) catch; try throw(MyError(1, 2)) catch; end; rethrow() end catch e; e end
x_loop_free_retry(x) = try div(1, x) catch; try div(1, x) catch; :twice end end
x_throw_any(x) = throw(x)
@eval x_new(a, b) = $(Expr(:new, Typed, :a, :b))
x_inexact(T, x) = T(x)
x_overflow(x) = Base.checked_mul(x, x)
x_big_tuple(i) = ntuple(identity, Val(20))[i]
x_apply(x) = tuple(x...)
x_abstract_call(@nospecialize(x)) = x + 1
x_method_later(x) = x_only_int(x)
x_only_int(x::Int) = x
x_if(c) = c ? 1 : 2
x_if_constant() = 0 ? 1 : 2                   # ordinary Julia says :typeassert where it knows the type
x_if_unused(c) = (if c end; 1)
x_and(c) = c && 1
x_while(c) = (while c; end; 1)
x_throw_methoderror(a) = Core.throw_methoderror(x_only_int, a)

@testset "exceptions" begin
    ambiguous = MethodError(x_ambiguous, (1, 1), world())
    for (expected, f, args...) in (
            (throws(DivideError()), div, 1, 0),
            (throws(DivideError()), div, typemin(Int), -1),
            (throws(DivideError()), rem, 1, 0),
            (returns(0), rem, typemin(Int), -1),
            (throws(BoundsError((1, 2), 3)), x_index, (1, 2), 3),
            (throws(BoundsError((1, 2), 0)), x_index, (1, 2), 0),
            (throws(BoundsError((), 1)), x_index, (), 1),
            (throws(BoundsError((1, 2.0, "a"), 4)), x_index, (1, 2.0, "a"), 4),
            (returns(2), x_index, (1, 2), 2),
            (throws(BoundsError((1, 2), 3)), x_index_inbounds, (1, 2), 3),
            (throws(BoundsError(1, 2)), x_index, 1, 2),
            (throws(FieldError), x_field, Typed(1, 2), :z),
            (throws(BoundsError(Typed(1, 2), 3)), x_field, Typed(1, 2), 3),
            (throws(TypeError), x_field, Typed(1, 2), "x"),
            (throws(FieldError), x_property, Typed(1, 2)),
            (throws(FieldError), x_property, (a=1,)),
            (throws(MethodError(+, (1, "a"), world())), x_add, 1, "a"),
            (throws(MethodError), x_add, "a", "b"),
            (throws(ambiguous), x_ambiguous, 1, 1),
            (throws(ambiguous), x_call, x_ambiguous, 1, 1),
            (throws(MethodError(1, (2,), world())), x_call, 1, 2),
            (throws(MethodError(x_error, (1,), world())), x_call, x_error, 1),
            (throws(TypeError(:if, Bool, 0)), x_if, 0),
            (throws(TypeError(:if, Bool, nothing)), x_if, nothing),
            (throws(TypeError(:if, Bool, 0)), x_if_constant),
            (throws(TypeError(:if, Bool, 0)), x_if_unused, 0),
            (throws(TypeError(:if, Bool, "a")), x_and, "a"),
            (returns(TypeError(:if, Bool, 0)), x_catch_value, x_if, 0),
            (trap(:backedge), x_while, 1),
            (throws(TypeError(:typeassert, Int, 1.0)), x_assert, 1.0),
            (throws(TypeError(:typeassert, Union{Int,Nothing}, 1.0)), x_assert_union, 1.0),
            (throws(InexactError(:Int64, Int64, 1.5)), x_convert, Int64, 1.5),
            (throws(InexactError(:trunc, UInt8, 300)), x_convert, UInt8, 300),
            (throws(MethodError), x_convert, Int, "a"),
            (throws(MethodError), x_convert, Int, nothing),
            (returns(Typed(1, 2.0)), x_construct, 1.0, 2),
            (throws(InexactError(:Int64, Int64, 1.5)), x_construct, 1.5, 2),
            (throws(UndefVarError), x_undefined),
            (throws(UndefVarError(:y, :local)), x_undefined_local, false),
            (returns(1), x_undefined_local, true),
            (throws(UndefVarError(:T, :static_parameter)), x_static_parameter),
            (returns(Int), x_static_parameter, 1, 2),
            (throws(UndefKeywordError(:a)), x_kw_callers, 0),
            (returns(2), x_kw_callers, 1),
            (throws(MethodError), x_kw_callers, 2),
            (throws(MethodError), x_kw_callers, 3),
            (throws(ErrorException("a message")), x_error),
            (throws(DivideError()), x_unused_throw, 0),
            (throws(BoundsError((1, 2), 3)), x_unused_index, (1, 2), 3),
            (throws(TypeError(:typeassert, Int, "a")), x_unused_assert, "a"),
            (throws(UndefVarError), x_unused_undefined),
            (throws(InexactError(:Int64, Int64, 1.5)), x_unused_convert, 1.5),
            (throws(DivideError()), x_order, 0, (1, 2)),
            (throws(BoundsError((1, 2), 5)), x_order, 1, (1, 2)),
            (throws(BoundsError((1, 2), 5)), x_order2, 0, (1, 2)),
            (throws(TypeError(:typeassert, Int, 1.0)), x_order3, 1.0, 0),
            (throws(DivideError()), x_order3, 1, 0),
            (throws(BoundsError((1,), 2)), x_order4, 2, (1,)),
            (throws(UndefVarError), x_order4, 1, (1,)),
            (throws(DivideError()), x_both_branches, true, 0),
            (throws(DivideError()), x_both_branches, false, 0),
            (returns(0), x_hoist, true, 0),
            (throws(DivideError()), x_hoist, false, 0),
            (throws(DivideError()), x_rethrow, 0),
            (throws(MyError(DivideError(), 1)), x_rethrow_other, 0),
            (returns(DivideError), x_type_of, 0),
            (returns(1), x_type_of, 1),
            (returns(BoundsError((1,), 5)), x_catch_value, x_index, (1,), 5),
            (returns(TypeError(:typeassert, Int, 1.0)), x_catch_value, x_assert, 1.0),
            (returns(MethodError(+, (1, "a"), world())), x_catch_value, x_add, 1, "a"),
            (throws(DivideError()), x_finally, 0),
            (returns(1), x_finally, 1),
            (returns(5), x_finally_value, 0),
            (returns(8), x_finally_return, 0),
            (returns(:caught), x_else, 0),
            (returns(:else), x_else, 1),
            (throws(DivideError()), x_else_throws, 0),
            (returns(DivideError()), x_nested, 0),
            (returns(2), x_state, 0),
            (returns(3), x_state, 1),
            (returns(0), x_state2, 5, (3, 1)),
            (returns(3), x_state2, 1, (3, 1)),
            (returns(-1), x_state2, 1, (2, 1)),
            (returns((0, 0)), x_after, 0),
            (returns(MyError(1, 2)), x_twice),
            (throws(DivideError()), x_in_catch),
            (returns(DivideError()), x_in_catch_value),
            (returns(:twice), x_loop_free_retry, 0),
            (throws(1), x_throw_any, 1),
            (throws("a string"), x_throw_any, "a string"),
            (throws(nothing), x_throw_any, nothing),
            (throws(MyError(Int, 3)), x_throw_any, MyError(Int, 3)),
            (throws(TypeError), x_new, 1.0, 1.0),
            (returns(Typed(1, 2.0)), x_new, 1, 2.0),
            (throws(InexactError(:trunc, Int8, 200)), x_inexact, Int8, 200),
            (throws(InexactError), x_inexact, UInt, -1),
            (throws(InexactError), x_inexact, Bool, 2),
            (throws(InexactError), x_inexact, Int, NaN),
            (throws(InexactError), x_inexact, Int, 1e300),
            (throws(BoundsError(ntuple(identity, 20), 21)), x_big_tuple, 21),
            (returns(20), x_big_tuple, 20),
            (throws(MethodError), x_abstract_call, "a"),
            (throws(MethodError(x_only_int, (1.0,), world())), x_method_later, 1.0),
            (throws(MethodError(x_only_int, (1.0,), world())), x_throw_methoderror, 1.0),
            # the message of this one is made lazily, with an object that the mode refuses to make
            (trap(:new), x_overflow, typemax(Int)),
            (trap(:new), x_unused_checked, typemax(Int)),
            (returns(16), x_overflow, 4))
        check(expected, f, args...)
    end
    # the caller of the mode catches the exception, and nothing of it stays
    @test isempty(current_exceptions())
end

################################################################################################
# Values: calls, types, numbers
################################################################################################

abstract type Shape end
struct Square <: Shape; a::Float64; end
struct Rect <: Shape; a::Float64; b::Float64; end
struct Circle <: Shape; r::Float64; end
struct Big
    a::NTuple{40,Int}
    b::Any
    c::Union{Int,Nothing}
end
area(s::Square) = s.a^2
area(s::Rect) = s.a * s.b
area(s::Circle) = 3.0 * s.r * s.r
v_areas(t) = t === () ? 0.0 : area(t[1]) + v_areas(Base.tail(t))
v_kw(x; by=1, scale=1) = (x + by) * scale
v_kw_callers() = (v_kw(1), v_kw(1; by=2), v_kw(1; scale=5, by=2), v_kw(1; (by=3,)...))
v_kw_slurp(x; by=1, kws...) = (x, by, values(kws))
v_varargs(a, xs::Vararg{Any,N}) where {N} = (N, xs)
v_splat(t) = v_varargs(t..., t...)
v_type(::Type{T}) where {T} = T
v_type_field(::Type{T}) where {T} = fieldtype(T, 1)
v_apply_type(T, n) = NTuple{n,T}
v_generated(x::T) where {T} = v_generated_(x)
@generated v_generated_(x::T) where {T} = T <: Integer ? :(x + 1) : :($(QuoteNode(T)))
v_ntuple(::Val{N}) where {N} = ntuple(i -> i * i, Val(N))
v_union(x) = x === nothing ? 0 : x isa Int ? x + 1 : 2x
v_union_field(b::Big) = b.c === nothing ? -1 : b.c + 1
v_big(b::Big) = Big(Base.setindex(b.a, 0, 40), b.a, nothing)
v_closure(a) = (b = 2a; f = x -> x + a + b; f(1))
v_boxed(a) = (f = () -> a; a = a + 1; f())
v_const_struct() = Rect(1.0, 2.0)
v_symbol(x) = x === :a ? :b : x
v_named(nt) = (nt.a, nt[:b], merge(nt, (c=3,)))
v_isa(x) = (x isa Number, x isa AbstractString, x isa Union{Int,String}, x isa Tuple{Int,Vararg{Any}})
v_types(T) = (T <: Number, supertype_of(T), isbitstype(T), isconcretetype(T))
supertype_of(::Type{<:Integer}) = Integer
supertype_of(::Type) = Any
v_static(::Pt{T}) where {T} = T
v_compose(x) = (sin_like ∘ abs ∘ -)(x)
sin_like(x) = x - x * x * x / 6
v_broadcast(a, b) = map(+, a, b)
v_strings(s) = (s === "abc", sizeof(s), s === "ab")
v_order(a, b) = isless(a, b) ? (a, b) : (b, a)
v_char(c) = (c + 1, codepoint(c), c < 'b')
v_complex(z) = z * z + 1
v_undef_field() = isdefined(Core.svec(1), 1)
v_applicable(f, x) = (applicable(f, x), applicable(f, x, x))
v_infer(x) = Base.promote_type(typeof(x), Float32)
v_ifelse(c, x) = ifelse(c, x, div(1, x)) # not lazy
v_world() = r_apply(x -> x, 1)
v_const_globals() = (a_const, THIS, Shape, area)
@eval v_quoted() = (:sym, $(QuoteNode(QuoteNode(:x))), $(QuoteNode(Core.svec(1, 2))))

@testset "values" begin
    big = Big(ntuple(identity, 40), "x", 5)
    for (f, args...) in (
            (v_areas, (Square(2.0), Rect(1.0, 3.0), Circle(1.5))), (v_kw_callers,), (v_varargs, 1, 2.0, "c"),
            (v_varargs, 1), (v_splat, (1, 2)), (v_type, Int), (v_type, Vector), (v_type, Union{}),
            (v_type_field, Rect), (v_type_field, Tuple{Int,Char}), (v_apply_type, Int, 3), (v_apply_type, Any, 0),
            (v_generated, 1), (v_generated, 1.0), (v_ntuple, Val(12)), (v_union, nothing), (v_union, 1), (v_union, 1.5),
            (v_union_field, big), (v_union_field, v_big(big)), (v_big, big), (v_closure, 3), (v_const_struct,),
            (v_symbol, :a), (v_symbol, :z), (v_named, (a=1, b="b")), (v_isa, 1), (v_isa, "a"), (v_isa, (1, "a")),
            (v_types, Int), (v_types, Vector{Int}), (v_types, Number), (v_static, Pt(1, 2)), (v_static, Pt{Any}(1, "a")),
            (v_compose, 0.5), (v_broadcast, (1, 2, 3), (1.0, 2.0, 3.0)), (v_strings, "abc"), (v_order, 2, 1),
            (v_order, NaN, 1.0), (v_char, 'a'), (v_complex, 1 + 2im), (v_undef_field,),
            (v_applicable, r_fact, 1), (v_infer, 1), (v_infer, 1.0), (v_ifelse, true, 1), (v_world,), (v_const_globals,), (v_quoted,))
        reference = native_outcome(f, args...)
        @test reference.kind === :returns
        check(reference, f, args...)
    end
    check(returns((1, 2, (a=3, b=4))), () -> v_kw_slurp(1; by=2, a=3, b=4))
    check(throws(DivideError()), v_ifelse, true, 0)
    # a captured variable that is assigned again lives in a mutable box
    check(trap(:new), v_boxed, 1)
end

n_muladd(a, b, c) = muladd(a, b, c)
n_muladd_written(a, b, c) = a * b + c
@fastmath n_fast(a, b, c) = (a + b) + c - a
@fastmath n_fast_div(a, b) = a / b
n_nan_bits(x, y) = (z = x + y; isnan(z) ? 0x0000000000000000 : reinterpret(UInt64, z))
n_nan_payload(x) = isnan(reinterpret(Float64, reinterpret(UInt64, x * 1.0)))
n_neg(x) = -x
n_minmax(a, b) = (min(a, b), max(a, b))
n_sqrt(x) = Core.Intrinsics.sqrt_llvm(x)
n_round(x) = (Core.Intrinsics.floor_llvm(x), Core.Intrinsics.ceil_llvm(x), Core.Intrinsics.trunc_llvm(x), Core.Intrinsics.rint_llvm(x))
n_trunc32(x) = Core.Intrinsics.fptrunc(Float32, x)
n_ext(x) = Core.Intrinsics.fpext(Float64, x)
n_fptosi(x) = Core.Intrinsics.fptosi(Int, x)
n_fptosi8(x) = Core.Intrinsics.fptosi(Int8, x)
n_fptoui(x) = Core.Intrinsics.fptoui(UInt, x)
n_shift(x, n) = (Core.Intrinsics.shl_int(x, n), Core.Intrinsics.lshr_int(x, n), Core.Intrinsics.ashr_int(x, n))
n_shifts(x, n) = (x << n, x >> n, x >>> n)
n_float_ops(a, b) = (a + b, a - b, a * b, a / b, a < b, a <= b, a == b, a != b, isequal(a, b), a === b)
bfloat(x) = reinterpret(Core.BFloat16, (reinterpret(UInt32, Float32(x)) >> 16) % UInt16)
n_bfloat_ops(a, b) = (Core.Intrinsics.add_float(a, b), Core.Intrinsics.sub_float(a, b), Core.Intrinsics.mul_float(a, b),
                      Core.Intrinsics.div_float(a, b), Core.Intrinsics.muladd_float(a, b, a), Core.Intrinsics.lt_float(a, b),
                      Core.Intrinsics.eq_float(a, b), Core.Intrinsics.fpiseq(a, b), Core.Intrinsics.fpext(Float32, a),
                      Core.Intrinsics.neg_float(a), Core.Intrinsics.fptosi(Int, a), Core.Intrinsics.sitofp(Core.BFloat16, 1000))
n_convert_all(x) = (Float16(x), Float32(x), Float64(x))
n_bits(x) = (count_ones(x), leading_zeros(x), trailing_zeros(x), bswap(x), ~x)
n_copysign(a, b) = (copysign(a, b), flipsign(1, signbit(b) ? -1 : 1), abs(a))
n_ulp(a) = (a + 1.0) - a
n_excess(a, b, c) = Float32(Float32(a * b) + c) # must round twice
n_div_unused_nan(x) = (y = 0.0 / x; x === x ? 1 : y)
n_poly(x, cs) = cs === () ? zero(x) : muladd(x, n_poly(x, Base.tail(cs)), cs[1])
n_poly_twice_rounded(x, cs) = cs === () ? zero(x) : x * n_poly_twice_rounded(x, Base.tail(cs)) + cs[1]
n_compare_nan(x) = (x == x, x === x, isequal(x, x), x < x, isnan(x))
n_unsafe_div(a, b) = Core.Intrinsics.sdiv_int(a, b)

@testset "numbers" begin
    payload = reinterpret(Float64, 0x7ff800000000beef)
    signaling = reinterpret(Float64, 0x7ff000000000beef)
    negative_nan = reinterpret(Float64, 0xfff8000000000000)
    floats = (0.0, -0.0, 1.0, -1.5, 0.1, 1e308, 5e-324, 2.0^-1040, Inf, -Inf, NaN, payload, negative_nan)
    # Which NaN an operation gives is not specified, otherwise the engines have to agree. (They are not
    # compared with native code here.)
    agree(f, args...) = check(with_engine(() -> outcome(f, args...), 0), f, args...)
    for a in floats, b in floats
        agree(n_float_ops, a, b)
        agree(n_nan_bits, a, b)
        agree(n_minmax, a, b)
        agree(n_copysign, a, b)
        agree(n_fast_div, a, b)
        agree(n_float_ops, Float32(a), Float32(b))
        agree(n_float_ops, Float16(a), Float16(b))
        agree(n_bfloat_ops, bfloat(a), bfloat(b))
    end
    for a in (floats..., signaling)
        for f in (n_nan_payload, n_neg, n_sqrt, n_round, n_trunc32, n_convert_all, n_ulp, n_div_unused_nan, n_compare_nan)
            agree(f, a)
        end
        agree(n_ext, Float32(a))
        agree(n_sqrt, Float32(a))
        agree(n_round, Float32(a))
        agree(n_round, Float16(a))
    end
    # Where the product is not exact, `muladd` differs from `fma`: the interpreter rounds twice
    a, b, c = 1.0 + 2.0^-30, 1.0 - 2.0^-30, -1.0
    @test fma(a, b, c) !== a * b + c
    check(returns(a * b + c), n_muladd_written, a, b, c)
    # `muladd` rounds twice as well, however this Julia was built
    check(returns(a * b + c), n_muladd, a, b, c)
    for f in (n_muladd, n_muladd_written)
        agree(f, a, b, c)
        agree(f, Float32(1.0f0 + 2.0f0^-13), Float32(1.0f0 - 2.0f0^-13), -1.0f0)
        agree(f, Float16(1.001), Float16(0.999), Float16(-1.0))
    end
    agree(n_poly, 0.1, (0.1, 0.3, 0.7, 1.1, 0.9))
    check(returns(n_poly_twice_rounded(0.1, (0.1, 0.3, 0.7, 1.1, 0.9))), n_poly_twice_rounded, 0.1, (0.1, 0.3, 0.7, 1.1, 0.9))
    agree(n_fast, 1e16, -1e16, 1.0)
    agree(n_fast, 0.1, 0.2, 0.3)
    agree(n_excess, 0.1f0, 0.3f0, 1.0f0)
    agree(n_excess, Float16(0.1), Float16(0.3), 1.0f0)
    # Conversions outside of the range and shifts by too much: a value that no rule of Julia
    # gives, so the engines have to agree on the interpreter's
    for x in (1.5, -1.5, 1e300, -1e300, NaN, Inf, 2.0^63, -2.0^63, 300.0)
        agree(n_fptosi, x)
        agree(n_fptosi8, x)
        agree(n_fptoui, x)
        agree(n_fptosi, Float32(x))
    end
    for x in (1, -5, typemin(Int)), n in (0, 1, 63, 64, 65, -1, typemax(Int))
        agree(n_shift, x, n)
        agree(n_shifts, x, n)
    end
    for x in (0, 1, -1, 0x05, Int128(7), typemin(Int16), true)
        x isa Bool || agree(n_bits, x)
    end
end

n_halve(x) = x * 0.5
n_halve_constant() = n_halve(1e-310)
n_halve_twice(x) = (n_halve(x), n_halve_constant(), x * 0.5 === 5.0e-311)
@testset "the floating-point state of the caller" begin
    check(returns(5.0e-311), n_halve, 1e-310)
    if set_zero_subnormals(true)
        # what the caller has set is not among the arguments, so the outcome does not change
        got = try
            [with_engine(() -> outcome(f, args...), mode) for (_, mode) in engines(), (f, args...) in ((n_halve, 1e-310), (n_halve_constant,), (n_halve_twice, 1e-310))]
        finally
            set_zero_subnormals(false)
        end
        @test same_outcome(got[1, 1], returns(5.0e-311))
        for engine in axes(got, 1), i in axes(got, 2)
            @test (engine, i, describe(got[engine, i])) == (engine, i, describe(got[1, i]))
        end
        @test got[1, 1].value === got[1, 2].value === got[1, 3].value[1]
    end
end

e_egal(a, b) = a === b
e_egal_unused(a, b) = (a === b; 1)
e_egal_same(a) = a === a
e_isequal_tree(a::Tree, b::Tree) = a === b ? 1 : 2
e_nested(a, b) = Pair2(a, 1) === Pair2(b, 1)
@testset "=== uses no stack in proportion to the depth" begin
    right(n, x) = (for i in 1:n; x = Pair2(i, x); end; x)
    left(n, x) = (for i in 1:n; x = Pair2((x, i), Core.svec(i, Int)); end; x)
    lists(n) = list(n)
    for make in (n -> right(n, 1), n -> left(n, 1), lists), n in (10, 2 * 10^5)
        a, b, c = make(n), make(n), make(n + 1)
        check(returns(true), e_egal, a, b)
        check(returns(false), e_egal, a, c)
        check(returns(true), e_egal_same, a)
        check(returns(1), e_egal_unused, a, b)
        check(returns(true), e_nested, a, b)
        check(returns(false), e_nested, a, c)
    end
    check(returns(1), e_isequal_tree, full(8), full(8))
    check(returns(2), e_isequal_tree, full(8), full(7))
    for (a, b) in ((0.0, -0.0), (NaN, NaN), (1, 1.0), ("a", "a"), (Pt(1, 2), Pt(1, 2)), (Pt(1.0, NaN), Pt(1.0, NaN)),
                   (Pt(0.0, 0.0), Pt(-0.0, 0.0)), (a_vector, a_vector), (Vector{Int}, Vector{Int}), (Vector, Array{T,1} where {T}))
        check(returns(a === b), e_egal, a, b)
    end
end

################################################################################################
# What ordinary Julia does while it compiles, and must not do for the mode
################################################################################################

struct Partial; a::Int; b::Int; c::Float64; Partial(a) = new(a); end
struct PartialAny; a::Int; b::Any; PartialAny(a) = new(a); end
struct PartialUnion; a::Int; b::Union{Int,Nothing}; PartialUnion(a) = new(a); end
@inline c_bounds(i) = (@boundscheck i > 0 || throw(DomainError(i)); i)
Base.@propagate_inbounds c_bounds_propagated(i) = c_bounds(i)
c_inbounds(i) = @inbounds c_bounds(i)
c_inbounds_propagated(i) = @inbounds c_bounds_propagated(i)
c_unchecked(t, i) = getfield(t, i, false)
c_unchecked_unused(t, i) = (getfield(t, i, false); 1)

# The arguments are constants and ordinary Julia knows the result when it compiles the function,
# by evaluating the call or by a rule of inference. In the mode these end in a trap, today.
const FOLDED = Pair{Symbol,Vector{Any}}[
    :foreigncall => Any[:(Base._return_type(+, Tuple{Int,Int})), :(Core.Compiler.return_type(+, Tuple{Int,Int})), :("a" * "b"),
                        :(hash("a")), :(fieldoffset(Partial, 2)), :(typeintersect(Int, Number)), :(supertype(Int)), :(hasfield(Partial, :a))],
    :have_fma => Any[:(sin(1.0)), :(tan(0.5)), :(2.0^0.5), :(fma(1.0, 2.0, 3.0)), :(hypot(3.0, 4.0))],
    :invoke => Any[:(log(2.0)), :(cbrt(2.0))],
    :new => Any[:(sqrt(-1.0)), :(big(1)), :(Ref(1)[])],
    :getfield => Any[:(nameof(sin)), :(Base.datatype_alignment(Int))],
    :current_scope => Any[:(big(pi))],
    :backedge => Any[:(Base.promote_op(+, Int, Int)), :(loop_up(10)), :(2^10), :(2.0^10), :(gcd(12, 18)), :(length("abc")), :(sum((1, 2, 3))), :(1//2 + 1//3),
                     :(any(isodd, (1, 2))), :(typejoin(Int, Float64)), :(string(1)), :(foldl(+, (1, 2, 3))), :(maximum((1, 2, 3)))],
    :depth_limit => Any[:(d_down(2000)), :(val_down(Val(1500)))],
]
const FOLDED_RUNS = Any[
    :(factorial(10)), :(sin(0.1f0)), :(sqrt(2.0)), :(2^3), :(2.0^3), :(isqrt(17)), :(hash(1)), :(sum(1:3)), :((1:3)[2]), :(3 in (1, 2, 3)),
    :(reverse((1, 2, 3))), :(round(Int, 2.5)), :(complex(1, 2) * 2), :(Int8(100) + Int8(100)), :(ntuple(identity, 3)), :(something(nothing, 1)),
    :(missing + 1), :(cmp(1, 2)), :(fieldnames(Partial)), :(fieldcount(Partial)), :(promote_type(Int, Float64)), :(Base.typename(Int)), :(pi + 1),
    :(Float64(pi)), :(ldexp(1.0, 3)), :(frexp(1.5)), :(nextfloat(1.0)), :(mod(-7, 3)), :(widemul(typemax(Int), 2)), :(div(Int128(100), 7)),
    :((1, 2) .+ 1), :((1, 2) < (1, 3)), :('a' + 1), :(uppercase('a')), :(@evalpoly(0.5, 1, 2, 3)), :(VERSION), :(string("a"))]

@testset "what ordinary Julia folds" begin
    for (op, exprs) in FOLDED, ex in exprs
        f = Core.eval(THIS, :(() -> $ex))
        unused = Core.eval(THIS, :(() -> ($ex; 1)))
        caught = Core.eval(THIS, :(() -> try $ex catch; 1 end))
        total = Core.eval(THIS, :(Base.@assume_effects :total () -> $ex))
        for (g, name) in ((f, ""), (unused, "unused: "), (caught, "caught: "), (total, "total: "))
            check(trap(op), g; label=name * string(ex))
        end
    end
    for ex in FOLDED_RUNS
        f = Core.eval(THIS, :(() -> $ex))
        reference = native_outcome(f)
        @test reference.kind === :returns
        check(reference, f; label=string(ex))
    end
    # functions of Base that use `muladd`: whichever way it is rounded, the engines have to agree
    for x in (1.0, 0.1, -3.7, 20.5, 1e-9), f in (exp, exp2, exp10, expm1, x -> sin(Float32(x)), x -> cos(Float32(x)), x -> @evalpoly(x, 0.1, 0.3, 0.7, 1.3), tanh, sinh)
        reference = with_engine(() -> outcome(f, x), 0)
        check(reference, f, x)
    end
end

@testset "checks that ordinary Julia leaves out" begin
    # the interpreter always checks bounds, so that is the outcome, whatever `@inbounds` says
    check(throws(DomainError(-1)), c_inbounds, -1)
    check(throws(DomainError(-1)), c_inbounds_propagated, -1)
    check(returns(1), c_inbounds, 1)
    # ordinary Julia has undefined behavior here
    check(throws(BoundsError((1, 2), 3)), c_unchecked, (1, 2), 3)
    check(throws(BoundsError((1, 2), 0)), c_unchecked, (1, 2), 0)
    check(throws(BoundsError((1, 2.0, "a"), 4)), c_unchecked, (1, 2.0, "a"), 4)
    check(throws(BoundsError((1, 2), 3)), c_unchecked_unused, (1, 2), 3)
    check(throws(BoundsError((1, 2), 3)), () -> c_unchecked((1, 2), 3))
    # fields that the constructor left undefined: bits are zero, a pointer is an UndefRefError
    check(returns(0), () -> Partial(1).b)
    check(returns(0.0), x -> Partial(x).c, 1)
    check(returns((0, 0.0)), x -> (p = x > 0 ? Partial(x) : Partial(2x); (p.b, p.c)), 1)
    check(returns(true), x -> Partial(x) === Partial(x), 1)
    check(returns(nothing), x -> PartialUnion(x).b, 1)
    check(throws(UndefRefError()), x -> PartialAny(x).b, 1)
    check(throws(UndefRefError()), x -> (PartialAny(x).b; 1), 1)
    check(returns(false), x -> isdefined(PartialAny(x), :b), 1)
    check(returns(true), x -> PartialAny(x) === PartialAny(x), 1)
end

const FINALIZED = Threads.Atomic{Int}(0)
mutable struct Finalized
    x::Int
    function Finalized(x)
        self = new(x)
        # has loops, memory and calls that the mode refuses, and one more function to compile
        finalizer(self) do o
            v = Int[]
            for i in 1:3
                push!(v, o.x)
            end
            Threads.atomic_add!(FINALIZED, length(v) == 3 ? 1 : 0)
        end
        return self
    end
end
make_finalized(n) = (foreach(Finalized, 1:n); nothing)
g_allocates(n) = n == 0 ? Nil() : Cons((n, "x"), g_allocates(n - 1))
g_helper(n) = (v = Int[]; for i in 1:n; push!(v, a_global); end; sum(v)) # nothing here runs in the mode
@generated g_generated(::Val{N}) where {N} = (x = g_helper(N); :($x + 1))
g_expands(n) = g_generated(Val(n & 7)) + 1

@testset "what runs in between, outside of the mode" begin
    expected = foldl((l, i) -> Cons((i, "x"), l), 1:300; init=Nil())
    for (_, mode) in engines()
        before = FINALIZED[]
        make_finalized(2000)
        good = with_engine(mode) do
            all(1:200000) do _
                FINALIZED[] - before > 1000 && return true
                same_outcome(outcome(g_allocates, 300), returns(expected))
            end
        end
        @test good
        @test FINALIZED[] - before > 1000 # the garbage collector ran inside of the mode, or this tests nothing
    end
    for n in 0:7
        check(returns(n + 2), g_expands, n)
    end
end

################################################################################################
# Entering the mode
################################################################################################

m_nested(w, f, args...) = Core._rcjulia_call(w, f, args...)
m_nested_twice(w, v, f) = (f(), Core._rcjulia_call(w, f), Core._rcjulia_call(v, f), f())
m_nested_catch(w, x) = try Core._rcjulia_call(w, div, 1, x) catch e; e end
m_nested_unused(w, f) = (Core._rcjulia_call(w, f); 1)
m_nested_rethrow(w) = try div(1, 0) catch; Core._rcjulia_call(w, rethrow) end
m_nested_deep(w, n) = n == 0 ? m_redefined() : Core._rcjulia_call(w, m_nested_deep, w, n - 1)
m_same() = r_same(1)
m_bad_world(f) = Core._rcjulia_call(1, f)
m_world_age() = Base.tls_world_age()
m_redefined() = 1
m_calls_redefined() = m_redefined()
const WORLD1 = Base.get_world_counter()
m_redefined() = 2
const WORLD2 = Base.get_world_counter()
@testset "nested calls of the mode, older worlds" begin
    check(returns(1), m_calls_redefined; world=WORLD1)
    check(returns(2), m_calls_redefined; world=WORLD2)
    check(returns(2), m_calls_redefined)
    check(returns(1), m_nested, WORLD1, m_calls_redefined; world=world())
    check(trap(:_rcjulia_call), m_nested, WORLD2, m_calls_redefined; world=WORLD1)
    # A nested call that asks for a world after that of the outer call: whether it is refused must
    # not depend on whether that world exists yet.
    later = typemax(UInt) - 1
    check(trap(:_rcjulia_call), m_nested, later, m_calls_redefined; world=WORLD2)
    check(trap(:_rcjulia_call), m_nested, later, m_calls_redefined)
    check(returns((2, 1, 2, 2)), m_nested_twice, WORLD1, WORLD2, m_calls_redefined)
    check(returns(DivideError()), m_nested_catch, world(), 0)
    check(returns(1), m_nested_catch, world(), 1)
    check(returns(1), m_nested_unused, WORLD1, m_calls_redefined)
    check(trap(:recursion), m_nested_unused, WORLD1, m_same)
    check(trap(:_rethrow), m_nested_rethrow, world())
    check(returns(1), m_nested_deep, WORLD1, 100)
    check(throws(TypeError), m_bad_world, m_calls_redefined)
    check(trap(:foreigncall), m_world_age)
    # a method from after the world does not exist
    after = Core.eval(THIS, :(m_from_later() = 1))
    check(throws(MethodError(after, (), WORLD2)), r_call0, after; world=WORLD2)
    check(returns(1), r_call0, after)
    @test world() === Base.get_world_counter()
end

# what the mode keeps on the task: after any outcome, ordinary code runs as before
@testset "the mode is left completely" begin
    for (_, mode) in engines(), f in (() -> 1, () -> div(1, 0), () -> r_same(1), () -> val_down(Val(2000)),
                                      () -> Core.current_scope(), () -> throw(StackOverflowError()),
                                      () -> try r_same(1) catch; 1 end)
        with_engine(() -> outcome(f), mode)
        @test a_global === 1
        @test loop_up(3) === 6
        @test isempty(current_exceptions())
        @test Core.current_scope() === Core.current_scope()
        @test same_outcome(with_engine(() -> outcome(d_down, CAP - 1), mode), returns(0)) # no frame is left
    end
end

################################################################################################
# Invalidation, and the caches of the engines
################################################################################################

struct Scenario
    name::String
    setup::Expr       # defines `f`
    args::Tuple
    before::Outcome
    change::Expr
    after::Outcome
    native::Bool      # whether ordinary Julia has the same outcomes
end
Scenario(name, setup, before, change, after; args=(), native=true) =
    Scenario(name, setup, args, before, change, after, native)

const SCENARIOS = [
    Scenario("a callee", quote
            g() = 1
            f() = g() + 10
        end, returns(11), :(g() = 2), returns(12)),
    Scenario("a callee of a callee, inlined", quote
            @inline h(x) = x + 1
            @inline g(x) = h(x) * 2
            f() = g(1)
        end, returns(4), :(h(x) = x + 2), returns(6)),
    Scenario("a callee of a callee, not inlined", quote
            @noinline h(x) = x + 1
            @noinline g(x) = h(x) * 2
            f(x) = g(x)
        end, returns(4), :(h(x) = x + 2), returns(6); args=(1,)),
    Scenario("a callee whose result is not used", quote
            g(x) = x
            f(x) = (g(x); 5)
        end, returns(5), :(g(x) = throw(DomainError(x))), throws(DomainError(1)); args=(1,)),
    Scenario("a callee that is now refused", quote
            g(x) = x
            f(x) = (g(x); 5)
        end, returns(5), :(g(x) = Core.current_scope()), trap(:current_scope); args=(1,), native=false),
    Scenario("a callee that is no longer refused", quote
            g(x) = (Core.current_scope(); x)
            f(x) = (g(x); 5)
        end, trap(:current_scope), :(g(x) = x), returns(5); args=(1,), native=false),
    Scenario("a callee that calls back", quote
            g(x) = x
            f(x) = x == 0 ? 0 : g(x)
        end, returns(3), :(g(x) = f(x)), trap(:recursion); args=(3,), native=false),
    Scenario("a more specific method", quote
            g(x) = 1
            f(x) = g(x)
        end, returns(1), :(g(x::Int) = 2), returns(2); args=(1,)),
    Scenario("a more specific method, called through Any", quote
            g(x) = 1
            f(t) = g(t[1]) + g(t[2])
        end, returns(2), :(g(x::String) = 10), returns(11); args=(Core.svec(1, "a"),)),
    Scenario("a method that another package would add to Base", quote
            struct S end
            f(x) = x + x
        end, throws(MethodError), :(Base.:+(a::S, b::S) = 7), returns(7); args=(:S,)),
    Scenario("a method that makes the call ambiguous", quote
            g(a::Int, b) = 1
            f() = g(1, 1)
        end, returns(1), :(g(a, b::Int) = 2), throws(MethodError)),
    Scenario("a method that settles an ambiguity", quote
            g(a::Int, b) = 1
            g(a, b::Int) = 2
            f() = g(1, 1)
        end, throws(MethodError), :(g(a::Int, b::Int) = 3), returns(3)),
    Scenario("the first method", quote
            function g end
            f() = g()
        end, throws(MethodError), :(g() = 3), returns(3)),
    Scenario("a deleted method", quote
            g(x) = 1
            g(x::Int) = 2
            f() = g(1)
        end, returns(2), :(Base.delete_method(which(g, (Int,)))), returns(1)),
    Scenario("the only method, deleted", quote
            g(x::Int) = 2
            f() = g(1)
        end, returns(2), :(Base.delete_method(which(g, (Int,)))), throws(MethodError)),
    Scenario("a constant", quote
            const C = 1
            f() = C + 1
        end, returns(2), :(const C = 5), returns(6)),
    Scenario("a constant of another type", quote
            const C = 1
            f() = C
        end, returns(1), :(const C = "x"), returns("x")),
    Scenario("a constant that decides a branch", quote
            const C = true
            f() = C ? 1 : Core.current_scope()
        end, returns(1), :(const C = false), trap(:current_scope); native=false),
    Scenario("a constant read by getglobal", quote
            const C = 1
            f() = getglobal(@__MODULE__, :C)
        end, returns(1), :(const C = 5), returns(5)),
    Scenario("a global that becomes a constant", quote
            global G
            f() = G
        end, trap(:getglobal), :(const G = 5), returns(5); native=false),
    Scenario("an undefined name that becomes a constant", quote
            f() = U
        end, throws(UndefVarError), :(const U = 5), returns(5)),
    Scenario("an undefined name that becomes a global", quote
            f() = U
        end, throws(UndefVarError), :(global U = 5), trap(:getglobal); native=false),
    Scenario("whether a name is defined", quote
            f() = isdefinedglobal(@__MODULE__, :U)
        end, returns(false), :(const U = 5), returns(true)),
    Scenario("a constant of a module that is used", quote
            module A; export X; const X = 1; end
            using .A
            f() = X + A.X
        end, returns(2), :(Core.eval(A, :(const X = 2))), returns(4)),
    Scenario("a name that is imported from elsewhere later", quote
            module A; export X; const X = 1; end
            module B; const X = 2; end
            using .A
            f() = X
        end, returns(1), :(using .B: X), returns(2)),
    Scenario("a struct", quote
            struct S; x::Int; end
            f() = nfields(S(1))
        end, returns(1), :(struct S; x::Int; y::Int; S(x) = new(x, 7); end), returns(2)),
    Scenario("a struct that becomes mutable", quote
            struct S; x::Int; end
            f() = S(1).x
        end, returns(1), :(mutable struct S; x::Int; end), trap(:new); native=false),
    Scenario("what a generated function calls when it expands", quote
            h() = 1
            @generated g() = h()
            f() = g()
        end, returns(1), :(h() = 2), returns(1)), # a generator runs in the world of its definition
    Scenario("what the code of a generated function calls", quote
            h() = 1
            @generated g(x) = :(h() + x)
            f() = g(1)
        end, returns(2), :(h() = 2), returns(3)),
    Scenario("a generated function", quote
            @generated g(x) = :(1)
            f() = g(1)
        end, returns(1), :(@generated g(x) = :(2)), returns(2)),
    Scenario("whether a method is applicable", quote
            g(x::Int) = 1
            f() = applicable(g, "a")
        end, returns(false), :(g(x::String) = 1), returns(true)),
    Scenario("a keyword argument's default", quote
            g(; a=1) = a
            f() = g()
        end, returns(1), :(g(; a=2) = a), returns(2)),
    Scenario("a keyword argument that is new", quote
            g(; a=1) = a
            f() = g(b=3)
        end, throws(MethodError), :(g(; a=1, b=2) = b), returns(3)),
    Scenario("a promise that is no longer kept", quote
            Base.@assume_effects :total g(x) = x
            f() = (g(1); 1)
        end, returns(1), :(g(x) = Core.current_scope()), trap(:current_scope); native=false),
    Scenario("a method that is called at the end of a deep recursion", quote
            g() = 0
            f(n) = n == 0 ? g() : f(n - 1)
        end, returns(0), :(g() = 1), returns(1); args=(500,)),
    Scenario("one more frame", quote
            g() = 0
            h() = 1
            f(n) = Core.Intrinsics.eq_int(n, 0) ? g() : f(Core.Intrinsics.sub_int(n, 1))
        end, returns(0), :(g() = h()), trap(:depth_limit); args=(998,), native=false),
]

in_module(m, args) = map(a -> a isa Symbol ? invokelatest(getglobal(m, a)) : a, args)
same_native(a::Outcome, expected::Outcome) =
    a.kind === expected.kind &&
        (a.kind === :throws ? typeof(a.value) <: (expected.value isa Type ? expected.value : typeof(expected.value)) :
                              same_value(a.value, expected.value))

@testset "after a redefinition, the new world and the old" begin
    # who runs first, before and after the change, decides what the caches hold
    for sc in SCENARIOS, order in (:mode_first, :native_first, :only_after, :alternating)
        order === :native_first && !sc.native && continue
        modes = order === :alternating ? [[last(e) for e in engines()]] : [[last(e)] for e in engines()]
        for mode in modes
            m = Module(:Scenario)
            Core.eval(m, :(const eval = Expr -> Core.eval(@__MODULE__, Expr)))
            foreach(e -> Core.eval(m, e), sc.setup.args)
            f = invokelatest(getglobal, m, :f)
            args = invokelatest(in_module, m, sc.args)
            old = world()
            run(expected, w, when) = for md in mode, i in 1:2
                got = with_engine(() -> outcome_in(w, f, args...), md)
                @test (when, sc.name, order, md, i, describe(got), matches(got, expected)) ==
                      (when, sc.name, order, md, i, describe(got), true)
            end
            native(expected, when) = if sc.native
                got = native_outcome(f, args...)
                @test (when, sc.name, order, describe(got), same_native(got, expected)) ==
                      (when, sc.name, order, describe(got), true)
            end
            order === :native_first && native(sc.before, "before")
            order === :only_after || run(sc.before, old, "before")
            order === :mode_first && native(sc.before, "before")
            Core.eval(m, sc.change)
            order === :native_first && native(sc.after, "after")
            run(sc.after, world(), "after, in the new world")
            # (ordinary Julia backdates a constant: there it replaces what was undefined, or a global
            # without a value, in the older worlds, too)
            run(sc.before, old, "after, in the old world")
            native(sc.after, "after")
            run(sc.after, world(), "after, in the new world, again")
            # and a second change, which takes back the first where that is a method
            if startswith(sc.name, "a callee")
                foreach(e -> Core.eval(m, e), sc.setup.args)
                run(sc.before, world(), "changed back")
                run(sc.after, world() - UInt(length(filter(e -> e isa Expr, sc.setup.args))), "before it was changed back")
            end
        end
    end
end

@noinline s_leaf(x) = x + 1
s_calls(x) = s_leaf(x) * 2
s_catches(x) = try div(1, x) catch; -1 end
s_reads() = an_untyped_global
s_scope() = (Core.current_scope(); 1)
s_total(x) = (Core.Intrinsics.have_fma(Float64); x)
@testset "ordinary code and code of the mode do not see each other's" begin
    # a function that means something else in the two, in both orders
    for (_, mode) in engines()
        with_engine(mode) do
            for round in 1:3
                @test s_calls(1) === 4
                @test same_outcome(outcome(s_calls, 1), returns(4))
                @test s_reads() === 1
                @test same_outcome(outcome(s_reads), trap(:getglobal))
                @test s_scope() === 1
                @test same_outcome(outcome(s_scope), trap(:current_scope))
                @test s_total(2) === 2
                @test same_outcome(outcome(s_total, 2), trap(:have_fma))
                @test s_catches(0) === -1
                @test same_outcome(outcome(s_catches, 0), returns(-1))
                @test loop_up(4) === 10
                @test get_x(a_mutint) === 1
                @test same_outcome(outcome(get_x, a_mutint), trap(:getfield))
            end
        end
    end
    # what the compiler says about ordinary code does not change because the mode ran it
    @test Base.infer_return_type(s_scope, ()) === Int
    @test Base.infer_return_type(s_reads, ()) === Any
end

@testset "tasks that call new functions at once" begin
    script = """
    include($(repr(joinpath(@__DIR__, "testhelpers", "RCJuliaEngines.jl"))))
    using .RCJuliaEngines: outcome_in, with_engine, engines, describe
    module M end
    # in generation i, `g(x) == x + i`; `f_k` is called for the first time by all tasks at once
    const K = 40
    Core.eval(M, :(g(x) = x + 0))
    Core.eval(M, :(h(x) = g(x) + 0))
    for k in 1:K
        Core.eval(M, :(\$(Symbol(:f_, k))(x) = h(x) + \$k))
        Core.eval(M, :(\$(Symbol(:r_, k))(n) = n == 0 ? h(0) : \$(Symbol(:r_, k))(n - 1)))
    end
    const fs = [getglobal(M, Symbol(:f_, k)) for k in 1:K]
    const rs = [getglobal(M, Symbol(:r_, k)) for k in 1:K]
    const generations = [(Base.get_world_counter(), 0)]
    generation(w) = last(filter(g -> g[1] <= w, generations))[2]
    for (engine, mode) in engines()
        with_engine(mode) do
            done = Threads.Atomic{Bool}(false)
            tasks = map(1:32) do t
                Threads.@spawn begin
                    seen = Tuple{UInt,Int,Any,Any}[]
                    for k in 1:K, _ in 1:3
                        w = Base.get_world_counter()
                        a = outcome_in(w, fs[k], 1)
                        b = outcome_in(w, rs[k], 20)
                        push!(seen, (w, k, a, b))
                    end
                    seen
                end
            end
            for i in 1:30
                Core.eval(M, :(g(x) = x + \$i))
                push!(generations, (Base.get_world_counter(), i))
                sleep(0.002)
            end
            for t in tasks, (w, k, a, b) in fetch(t)
                # the counter moves before the list, so look the generation up afterwards
                i = generation(w)
                (a.kind === :returns && a.value === 1 + i + k) || error("\$engine, world \$w, generation \$i, f_\$k: \$(describe(a))")
                (b.kind === :returns && b.value === i) || error("\$engine, world \$w, generation \$i, r_\$k: \$(describe(b))")
            end
            # and back to the start for the next engine
            Core.eval(M, :(g(x) = x + 0))
            push!(generations, (Base.get_world_counter(), 0))
        end
    end
    print("ok")
    """
    err = IOBuffer()
    p = run(pipeline(ignorestatus(`$(Base.julia_cmd()) --startup-file=no --threads=8 -e $script`); stdout=err, stderr=err))
    text = String(take!(err))
    @test success(p)
    @test (endswith(text, "ok") ? "ok" : first(text, 1000)) == "ok"
end

@testset "code from a package image" begin
    mktempdir() do dir
        depot, load = mkpath(joinpath(dir, "depot")), mkpath(joinpath(dir, "packages"))
        write(joinpath(load, "RCPkgA.jl"), """
        module RCPkgA
        # so that the image has compiled code of the mode, if this Julia can make any
        const last_setting = try ccall(:jl_rc_set_compile, Cint, (Cint,), 2) catch; nothing end
        g() = 1
        f() = g() + 10
        @noinline g2(x) = x + 1
        f2(x) = g2(x) * 2
        const C = 100
        h() = C
        k(x) = 1
        f3(x) = k(x)
        r(n) = n == 0 ? g() : r(n - 1)
        t() = Core.current_scope()
        t2() = (t(); 1)
        struct S; x::Int; end
        s() = nfields(S(1))
        e(x) = try div(1, x) catch; g() end
        ext(x) = x * 2
        function ext_undefined end
        u() = ext_undefined()
        mode(f, args...) = Core._rcjulia_call(Base.get_world_counter(), f, args...)
        const RESULTS = (mode(f), mode(f2, 1), mode(h), mode(f3, 1), mode(r, 50), mode(s), mode(e, 0), mode(ext, 1),
                         try mode(t) catch e; e.op end, try mode(t2) catch e; e.op end, try mode(u) catch e; typeof(e) end)
        # ordinary code for some of them as well, which must not be taken for the other
        const NATIVE = (f(), f2(1), h(), t2())
        end
        """)
        write(joinpath(load, "RCPkgB.jl"), """
        module RCPkgB
        using RCPkgA
        struct T; x::Int; end
        Base.:*(a::T, b::Int) = T(a.x * b)
        RCPkgA.k(x::Int) = 2
        RCPkgA.ext_undefined() = 5
        through(x) = RCPkgA.f3(x) + RCPkgA.ext(x)
        const RESULT = RCPkgA.mode(through, 1)
        const RESULT_T = RCPkgA.mode(RCPkgA.ext, T(4))
        end
        """)
        write(joinpath(load, "RCPkgStripped.jl"), """
        module RCPkgStripped
        # `twice` has to find the frame of `once` that is active
        @noinline once(n) = n == 2 ? 0 : twice(n)
        @noinline twice(n) = once(n + 1)
        const RESULT = try Core._rcjulia_call(Base.get_world_counter(), once, 1) catch e; e end
        end
        """)
        script = """
        include($(repr(joinpath(@__DIR__, "testhelpers", "RCJuliaEngines.jl"))))
        using .RCJuliaEngines, Test
        using .RCJuliaEngines: outcome_in
        @test Base.isprecompiled(Base.identify_package("RCPkgA")) == (ARGS[1] == "again")
        using RCPkgA
        @test RCPkgA.RESULTS === (11, 4, 100, 1, 1, 1, 1, 2, :current_scope, :current_scope, MethodError)
        # the image has the machine code of what was compiled for the mode, so nothing was called yet
        @testset "machine code" begin
            compiled_before(f, T) = (ci = Base.method_instance(f, T).cache;
                                     while ci.owner !== :rcjulia; ci = ci.next; end; ci.invoke != C_NULL)
            for (f, T) in ((RCPkgA.f, Tuple{}), (RCPkgA.f2, Tuple{Int}), (RCPkgA.g2, Tuple{Int}), (RCPkgA.r, Tuple{Int}), (RCPkgA.e, Tuple{Int}))
                @test compiled_before(f, T)
            end
        end
        const w0 = Base.get_world_counter()
        function in_first_world(w)
            check(returns(11), RCPkgA.f; world=w)
            check(returns(4), RCPkgA.f2, 1; world=w)
            check(returns(100), RCPkgA.h; world=w)
            check(returns(1), RCPkgA.f3, 1; world=w)
            check(returns(1), RCPkgA.r, 50; world=w)
            check(returns(1), RCPkgA.s; world=w)
            check(returns(1), RCPkgA.e, 0; world=w)
            check(returns(2), RCPkgA.ext, 1; world=w)
            check(throws(MethodError), RCPkgA.u; world=w)
            check(trap(:current_scope), RCPkgA.t2; world=w)
            check(trap(:depth_limit), RCPkgA.r, 1000; world=w)
        end
        @testset "loaded" begin in_first_world(w0) end
        using RCPkgB
        const w1 = Base.get_world_counter()
        function in_second_world(w)
            check(returns(2), RCPkgA.f3, 1; world=w)
            check(returns(1), RCPkgA.f3, "a"; world=w)
            check(returns(4), RCPkgB.through, 1; world=w)
            check(returns(RCPkgB.T(8)), RCPkgA.ext, RCPkgB.T(4); world=w)
            check(returns(5), RCPkgA.u; world=w)
            check(returns(11), RCPkgA.f; world=w)
            check(returns(1), RCPkgA.r, 50; world=w)
        end
        @testset "another package adds methods" begin
            @test RCPkgB.RESULT === 4
            @test RCPkgB.RESULT_T === RCPkgB.T(8)
            in_second_world(w1)
            in_first_world(w0)
        end
        @eval RCPkgA g() = 3
        @eval RCPkgA g2(x) = x + 5
        @eval RCPkgA const C = 200
        @eval RCPkgA (struct S; x::Int; y::Int; S(x) = new(x, 1); end)
        @eval RCPkgA t() = 9
        const w2 = Base.get_world_counter()
        @testset "invalidated" begin
            for _ in 1:2
                check(returns(13), RCPkgA.f)
                check(returns(12), RCPkgA.f2, 1)
                check(returns(200), RCPkgA.h)
                check(returns(3), RCPkgA.r, 50)
                check(returns(2), RCPkgA.s)
                check(returns(3), RCPkgA.e, 0)
                check(returns(1), RCPkgA.t2)
                in_second_world(w1)
                in_first_world(w0)
            end
            @test RCPkgA.f() === 13
            @test RCPkgA.f2(1) === 12
            @test RCPkgA.h() === 200
        end
        """
        # The methods of this image have no file and no line, and nothing about them may depend on that
        script_stripped = """
        include($(repr(joinpath(@__DIR__, "testhelpers", "RCJuliaEngines.jl"))))
        using .RCJuliaEngines, Test
        Base.compilecache(Base.identify_package("RCPkgStripped"); flags=`--strip-metadata`)
        using RCPkgStripped
        @test only(methods(RCPkgStripped.once)).line == 0
        @test RCPkgStripped.RESULT === CapabilityError(:recursion)
        check(trap(:recursion), RCPkgStripped.once, 1)
        """
        # RCPkgA.jl and RCPkgB.jl are compiled in the first run and only loaded in the second, and
        # compiled in a process with each default of the engine
        env = ["JULIA_DEPOT_PATH" => depot * (Sys.iswindows() ? ";" : ":"), "JULIA_LOAD_PATH" => join((load, "@stdlib"), Sys.iswindows() ? ";" : ":")]
        for (code, run_) in ((script, "first"), (script, "again"), (script_stripped, "stripped"))
            out = IOBuffer()
            p = run(pipeline(ignorestatus(addenv(`$(Base.julia_cmd()) --startup-file=no -e $code $run_`, env...)); stdout=out, stderr=out))
            text = String(take!(out))
            success(p) || println(first(text, 6000))
            @test success(p)
        end
    end
end

################################################################################################
# What a compiler gets wrong easily: each of these programs once had another outcome compiled
################################################################################################

# Which calls the types permit. What is inlined, and what has no record, is not there to be compared at run time.
c_type_argument(x, T) = x isa Tuple ? 0 : c_type_argument((x, x, x), Int)
c_unspecialized(@nospecialize(x), y) = y isa Tuple ? 0 : c_unspecialized(1, (y, y, y, y))
c_hides_larger(::Val{N}, y) where {N} =
    N == 2 ? (c_hides_larger(Val(1), (1, 2)), 1) : N == 1 ? c_hides_larger(Val(5), (1, 2)) : 0
# The method calls itself at smaller types, and is inlined into a function that it calls. The inner call is smaller than the hidden frame,
# but not than the outer one, which is the one with a record.
@noinline one_more(x) = x + 1
c_descends(::Val{N}, x) where {N} =
    N == 3 ? c_descends(Val(2), (x, x, x, x)) : N == 1 ? Base.compilerbarrier(:type, c_between)(x) :
        ((((one_more(x[1]) + one_more(x[2])) + one_more(x[3])) + one_more(x[4])) + (one_more(x[1]) + one_more(x[2])), x)
c_between(x) = c_descends(Val(3), x)
# These two are equal, but not the same object, and `::Type{TWO_TUPLES}` takes both
const TWO_TUPLES = Tuple{Union{Int,Float64}}
const UNION_OF_TUPLES = Union{Tuple{Int},Tuple{Float64}}
opaque(x) = Base.compilerbarrier(:type, x)
c_equal_types(x::Type{TWO_TUPLES}, n) =
    n == 0 ? 0 : c_equal_types(opaque(n % 2 == 0 ? UNION_OF_TUPLES : TWO_TUPLES)::Type{TWO_TUPLES}, n - 1)
c_equal_types_up(x::Type{TWO_TUPLES}, n) =
    x === TWO_TUPLES ? n : c_equal_types_up(opaque(TWO_TUPLES)::Type{TWO_TUPLES}, n + 1)
c_call_with_type(f, T, n) = f(opaque(T)::Type{TWO_TUPLES}, n)

@testset "calls that are permitted by their types" begin
    check(trap(:recursion), c_type_argument, 1, Int)
    check(trap(:recursion), c_unspecialized, 1, 1)
    check(trap(:recursion), c_hides_larger, Val(2), 0)
    check(returns((6, (0, 0, 0, 0))), c_descends, Val(1), 0)
    check(trap(:recursion), c_call_with_type, c_equal_types, TWO_TUPLES, 2)
    check(returns(2), c_call_with_type, c_equal_types_up, UNION_OF_TUPLES, 1)
end

# Inference can look at one method instance twice, if the cycle that it belongs to is entered from another side, and
# inline other calls each time. What it says about the frames has to belong to the code that runs.
@testset "a cycle of calls that is entered from another side" begin
    setup = quote
        isz(x::Bool) = !x;       isz(x::Int) = x <= 0;   isz(x) = true
        dec(x::Bool) = false;    dec(x::Int) = x - 1;    dec(x) = nothing
        bar(x) = Base.compilerbarrier(:type, x)
        f(x, y) = isz(y) ? x : y === true ? f(true, 5) : g(0, x)
        @noinline g(x, y) = f(bar(y), dec(y))
        h(x, y) = isz(y) ? x : h(y, k(0, x))
        @noinline k(x, y) = h(bar(y), dec(y))
        pad(n) = n === 0 ? k(0, true) : pad(n - 1)
    end
    for (first_call, args, expected, call...) in (
            (:g, (0, 1), trap(:recursion), :f, false, true), (:f, (false, true), trap(:recursion), :f, false, true),
            (:k, (0, 1), trap(:depth_limit), :pad, 996), (:h, (1, 1), trap(:depth_limit), :pad, 996),
            (:k, (0, true), trap(:depth_limit), :pad, 996), (:pad, (3,), trap(:depth_limit), :pad, 996))
        m = Module(:Cycle)
        foreach(e -> Core.eval(m, e), setup.args)
        with_engine(() -> outcome(invokelatest(getglobal, m, first_call), args...), 1)
        check(expected, invokelatest(getglobal, m, call[1]), call[2:end]...; label="$call after $first_call$args")
    end
end

# Operations whose arguments are not what they should be. Inference and codegen assume more about some of them than the
# runtime functions do.
c_ntuple_caught(n) = try; NTuple{n}; 1 catch; 2 end
c_ntuple_caught_value(n) = try NTuple{n} catch e; (1, typeof(e)) end
c_apply_type_caught(n) = try Core.apply_type(NTuple, n) catch e; (1, typeof(e)) end
c_ntuple_unused(n) = (NTuple{n,Int}; 1)
c_union_unused(x) = (Union{Int,x}; 1)
c_memory_type(x) = try Memory{x} catch; 1 end
c_memory_type_unused(x) = (GenericMemory{x,Int,Core.CPU}; 1)
mutable struct Counter
    n::Int
end
const a_counter = Counter(41)
c_svec_len(x) = Core._svec_len(x)
c_svec_ref(x, i) = Core._svec_ref(x, i)
c_svec_ref_error(x, i) = try Core._svec_ref(x, i) catch e; e isa BoundsError end
c_barrier(x, s) = Core.compilerbarrier(s, x)
c_barrier_constant(x) = Core.compilerbarrier(:no_such_thing, x)
c_barrier_caught(x) = try Core.compilerbarrier(:no_such_thing, x) catch; 1 end
c_getfield4(x, order, boundscheck) = getfield(x, 1, order, boundscheck)
c_getfield4_constant(x) = getfield(x, 1, true, true)
c_getfield4_out_of_bounds(x, i) = getfield(x, i, :not_atomic, false)
struct TwoFields
    a::Int
    b::String
end
c_fieldtype(x, i) = fieldtype(typeof(x), i)
@eval c_new_int() = $(Expr(:new, Int))
@eval c_new_pointer(T) = $(Expr(:new, :T))
@eval c_splatnew_int() = $(Expr(:splatnew, Int, ()))
@eval c_new_ref(p, mem) = $(Expr(:new, MemoryRef{Int}, :p, :mem))
@eval c_new_ref_unused(p, mem) = ($(Expr(:new, MemoryRef{Int}, :p, :mem)); 1)
@eval c_new_ref_of(T, p, mem) = $(Expr(:new, :T, :p, :mem))
@eval c_new_ref_offset(p, mem) = Core.memoryrefoffset($(Expr(:new, MemoryRef{Int}, :p, :mem)))
@eval c_splatnew_ref(p, mem) = $(Expr(:splatnew, MemoryRef{Int}, :((p, mem))))

@testset "operations with the wrong arguments" begin
    length_error = throws(ErrorException)
    check(returns(2), c_ntuple_caught, -1)
    check(returns(1), c_ntuple_caught, 2)
    check(returns((1, ErrorException)), c_ntuple_caught_value, -1)
    check(returns((1, ErrorException)), c_apply_type_caught, -1)
    check(length_error, c_ntuple_unused, -1)
    check(returns(1), c_ntuple_unused, 3)
    for f in (c_union_unused, c_memory_type, c_memory_type_unused), x in (-1, 1, Int, :a, "a", TypeVar(:T), (1, 2))
        check(with_engine(() -> outcome(f, x), 0), f, x)
    end
    # a count read from a mutable object would be 41, and change with it
    check(throws(TypeError), c_svec_len, a_counter)
    a_counter.n = 7
    check(throws(TypeError), c_svec_len, a_counter)
    check(returns(2), c_svec_len, Core.svec(1, 2))
    check(returns(2), c_svec_ref, Core.svec(1, 2), 2)
    check(throws(BoundsError), c_svec_ref, Core.svec(1, 2), 3)
    check(returns(false), c_svec_ref_error, 1, 1)
    check(returns(false), c_svec_ref_error, Core.svec(1), 0x01)
    check(returns(true), c_svec_ref_error, Core.svec(1), 2)
    check(throws(ErrorException), c_barrier, 1, :no_such_thing)
    check(returns(1), c_barrier, 1, :type)
    check(throws(ErrorException), c_barrier_constant, 1)
    check(returns(1), c_barrier_caught, 2)
    check(throws(TypeError), c_getfield4, (1, 2), true, true)
    check(returns(1), c_getfield4, (1, 2), :not_atomic, true)
    check(throws(TypeError), c_getfield4_constant, (1, 2))
    check(throws(BoundsError), c_getfield4_out_of_bounds, (1, 2), 3)
    check(returns(Int), c_fieldtype, TwoFields(1, "a"), 1)
    check(throws(BoundsError), c_fieldtype, TwoFields(1, "a"), 3)
    Int === Int64 && check(throws(BoundsError), c_fieldtype, TwoFields(1, "a"), 2^32 + 1)
    # memory that nobody has written
    check(trap(:new), c_new_int)
    check(trap(:new), c_new_pointer, Ptr{Int})
    check(trap(:new), c_splatnew_int)
    # a reference to any address
    mem = Memory{Int}([1, 2, 3])
    for p in (C_NULL, Ptr{Nothing}(pointer(mem)))
        check(trap(:new), c_new_ref, p, mem)
        check(trap(:new), c_new_ref_unused, p, mem)
        check(trap(:new), c_new_ref_of, MemoryRef{Int}, p, mem)
        check(trap(:new), c_new_ref_offset, p, mem)
        check(trap(:new), c_splatnew_ref, p, mem)
    end
end

module SomeImports
    import Base: sin
    using Base.Math
    import ..a_global
    using ..THIS: first_of
    const own = 1
    global variable::Int = 1
end
c_defined(m, s, imports) = isdefinedglobal(m, s, imports)
@testset "`isdefinedglobal` without imports" begin
    for (name, own, any) in ((:sin, returns(false), returns(true)), (:first_of, returns(false), returns(true)), (:a_global, returns(false), trap(:isdefinedglobal)),
                             (:own, returns(true), returns(true)), (:variable, trap(:isdefinedglobal), trap(:isdefinedglobal)),
                             (:nowhere, returns(false), returns(false)), (:cos, returns(true), returns(true)))
        check(own, c_defined, SomeImports, name, false)
        check(any, c_defined, SomeImports, name, true)
        # where the compiler knows the name
        check(own, Core.eval(THIS, :(() -> isdefinedglobal(SomeImports, $(QuoteNode(name)), false))))
        check(any, Core.eval(THIS, :(() -> isdefinedglobal(SomeImports, $(QuoteNode(name)), true))))
    end
end

@testset "intrinsics on Bool" begin
    # a Bool is one bit, for the runtime functions as for codegen
    ops1 = (:not_int, :neg_int, :ctpop_int, :ctlz_int, :cttz_int, :bswap_int)
    ops2 = (:add_int, :sub_int, :mul_int, :and_int, :or_int, :xor_int, :shl_int, :lshr_int, :ashr_int, :eq_int, :ne_int, :slt_int,
            :ult_int, :sle_int, :ule_int, :flipsign_int, :checked_sadd_int, :checked_uadd_int, :checked_ssub_int, :checked_usub_int,
            :checked_smul_int, :checked_umul_int, :checked_sdiv_int, :checked_udiv_int, :checked_srem_int, :checked_urem_int)
    # the types that a function converts to a Bool, or from one
    conversions = (:sext_int => (Int8, Int, UInt128), :zext_int => (Int8, Int, UInt128), :sitofp => (Float32, Float64), :uitofp => (Float64,))
    to_bool = (:trunc_int => (0x00, 0x01, 0x02, 0xff, 2^40, 2^40 + 1), :fptosi => (0.0, 1.0, 2.0, 3.7), :fptoui => (0.0, 1.0, 2.0, 3.7))
    n = 0
    function agree(op, args...)
        n += 1
        f, c = Core.eval(THIS, :($(Symbol(:c_bool_, n))(args...) = Core.Intrinsics.$op(args...))), Core.eval(THIS, :($(Symbol(:c_bool_constant_, n))() = Core.Intrinsics.$op($(args...))))
        check(with_engine(() -> outcome(f, args...), 0), f, args...; label="$op$args")
        check(with_engine(() -> outcome(f, args...), 0), c; label="$op$args, constant")
        return f
    end
    # what is right is what ordinary compiled code does, where that is defined
    same(op, args...) = (f = agree(op, args...); @test (op, args, describe(outcome(f, args...))) == (op, args, describe(native_outcome(f, args...))))
    for a in (false, true)
        foreach(op -> agree(op, a), ops1)
        foreach(op -> same(op, a), setdiff(ops1, (:bswap_int,)))
        for b in (false, true), op in ops2
            same(op, a, b)
        end
        for (op, types) in conversions, T in types
            same(op, T, a)
        end
        same(:shl_int, 5, a)
        same(:lshr_int, a, 1)
        same(:ashr_int, a, 0x02)
    end
    for (op, values) in to_bool, x in values
        op === :trunc_int ? same(op, Bool, x) : agree(op, Bool, x)
    end
end

@inline c_sparam_inline(x::Union{Nothing,T}) where {T} = (T; 1)
c_undefined_sparam(x) = c_sparam_inline(x)
c_undefined_sparam_scope(x) = try c_undefined_sparam(x) catch e; e.scope end

@testset "an undefined static parameter of an inlined function" begin
    check(throws(UndefVarError), c_undefined_sparam, nothing)
    check(returns(:static_parameter), c_undefined_sparam_scope, nothing)
    check(returns(1), c_undefined_sparam, 1)
end

# A union whose first type has two references is converted to one that has a type with one reference. The value that is
# returned must have both (see also "conversion to a wider union" in Compiler/test/codegen.jl).
struct TwoReferences
    h::Any
    t::Union{TwoReferences,Nothing}
end
c_tail(x::TwoReferences) = x.t
c_tail(x) = nothing
c_wrap(x) = (x,)
c_unwrap(x::Tuple{Any}) = TwoReferences(x[1], nothing)
c_last(x::TwoReferences) = x.t === nothing
c_last(x) = true
@inline c_union_of_pairs(x, y) = c_last(x) ? (x, y) : (opaque(c_union_of_pairs)(c_tail(c_tail(y)), c_unwrap(c_wrap(y))), 0)

@testset "references in a union" begin
    a = TwoReferences(TwoReferences(1, nothing), TwoReferences(2, TwoReferences(3, nothing)))
    check(returns(((TwoReferences(3, nothing), TwoReferences(a, nothing)), 0)), c_union_of_pairs, a, a)
end

# Which NaN an operation returns is not specified, but one that is only passed on is the same afterwards. (Ordinary
# code can change the bits of a `BFloat16` in the same way, so the values are only made and compared at top level.)
c_pass(x) = Core.svec(x)
c_pass_in_tuple(x) = Core.svec((x, 1))
c_flip(x) = Core.svec(Core.Intrinsics.not_int(x))
c_flip_twice(x) = Core.svec(Core.Intrinsics.not_int(Core.Intrinsics.not_int(x)))
c_one_of(x, y) = (t = opaque(true) ? (x, y) : (y, x); Core.svec(t[2]))
@noinline c_identity(x) = x
c_pass_on(x) = Core.svec(c_identity(x))
const NANS = Any[]
for (T, U, values) in ((:Float16, :UInt16, (0x7e01, 0x7c01, 0xfe07)), (:BFloat16, :UInt16, (0x7fc1, 0x7f81, 0xffc3)),
                       (:Float32, :UInt32, (0x7fc00001, 0x7f800001, 0xffc00003)),
                       (:Float64, :UInt64, (0x7ff8000000000001, 0x7ff0000000000001, 0xfff8000000000003))), bits in values
    push!(NANS, Core.eval(THIS, :(Core.Intrinsics.bitcast(Core.$T, $(getglobal(Core, U)(bits))))))
end
@testset "a NaN that is passed on" begin
    for i in eachindex(NANS), f in (c_pass, c_pass_in_tuple, c_flip, c_flip_twice, c_one_of, c_pass_on), (engine, mode) in engines(), _ in 1:2
        args = f === c_one_of ? (1, NANS[i]) : (NANS[i],)
        got = with_engine(() -> outcome(f, args...), mode)
        reference = with_engine(() -> outcome(f, args...), 0)
        @test (i, f, engine, invokelatest(===, got.value, reference.value)) === (i, f, engine, true)
    end
end

primitive type Bits40 40 end
const a_bits40 = Core.Intrinsics.trunc_int(Bits40, 3)
c_divide_by_constant(x) = Core.Intrinsics.sdiv_int(x, a_bits40)
c_finally_in_front(x) = try (try x === 1 ? throw(:a) : x finally nfields(x) end) catch; 2 finally nfields(x) end
const DEEP1 = foldl((l, i) -> (i, l), 1:10^5; init=())
const DEEP2 = foldl((l, i) -> (i, l), 1:10^5; init=())
c_deep_constants() = DEEP1 === DEEP2
c_many(t, n) = n == 0 ? t[1] : c_many_too(t, n - 1)
c_many_too(t, n) = n == 0 ? t[2] : opaque(c_many)(t, n - 1)

@testset "what the compiler has to see through" begin
    check(returns(Core.Intrinsics.trunc_int(Bits40, 2)), c_divide_by_constant, Core.Intrinsics.trunc_int(Bits40, 7))
    check(returns(2), c_finally_in_front, 1)
    check(returns(:b), c_finally_in_front, :b)
    check(returns(true), c_deep_constants)
    # arguments take up space on the stack as well, and here there are 990 times 12 kB of them
    check(returns(1), c_many, ntuple(identity, 1500), 990)
end

################################################################################################
# Loops
################################################################################################

# A function that contains a loop is refused when it is called, also if the loop would not run.
l_down(n) = (while n > 0; n -= 1; end; n)
l_up_unused(n) = (i = 0; while i < n; i += 1; end; 1)
l_until(n) = (while true; n == 0 && break; n -= 1; end; n)
l_loop_in_try(n) = try while true; div(6, n); n -= 1; end catch; n end
l_loop_in_catch(n) = try div(1, n) catch; while true; end end
l_same() = (while true; end; 1)
l_same_caught() = try while true; end catch; 1 end
l_same_unused(n) = (while n > 0; end; 1) # LLVM may delete such a loop
l_dead(n) = (false && while true; end; n)
Base.@assume_effects :total l_total_same(n) = (while n > 0; end; 1)
l_total_unused(n) = (l_total_same(n); 1)
l_untaken_call(n) = n == 0 ? 0 : l_same_unused(n)
f_sum(itr) = (s = 0; for x in itr; s += x; end; s)
f_unused(itr) = (for x in itr; end; 1)
f_empty() = (for x in (); error(); end; 1)
goto_loop(n) = (@label again; n == 0 && return 0; n -= 1; @goto again)

@testset "loops" begin
    for (f, args...) in ((l_down, 5), (l_down, 0), (l_up_unused, 3), (l_until, 0), (l_loop_in_try, 5), (l_loop_in_catch, 1), (l_same,),
                         (l_same_caught,), (l_same_unused, 0), (l_total_unused, 0), (l_untaken_call, 1), (f_sum, 1:3),
                         (f_sum, (1, 2)), (f_unused, ()), (f_empty,), (goto_loop, 0))
        check(trap(:backedge), f, args...)
    end
    check(returns(0), l_untaken_call, 0)
    # lowering may leave out the dead loop
    check(with_engine(() -> outcome(l_dead, 1), 0), l_dead, 1)
end

@testset "compiled and interpreted frames alternate" begin
    setup = quote
        import Core: current_scope
        bottom(k) = k == 0 ? 0 : k == 1 ? div(1, 0) : k == 2 ? current_scope() : k == 3 ? throw(:bottom) : rethrow()
        a(n, k) = n <= 0 ? bottom(k) : try b(n - 1, k) catch e; e isa DivideError && n % 4 != 0 ? (n, b(0, 0)) : rethrow() end
        b(n, k) = n <= 0 ? bottom(k) : c(n - 1, k)
        c(n, k) = n <= 0 ? bottom(k) : try (a(n - 1, k), 1)[1] finally nfields(n) end
    end
    fresh() = (m = Module(:Alternating); foreach(e -> Core.eval(m, e), setup.args); m)
    # the functions in `warm` are compiled beforehand; the others are up to the default setting
    for warm in ((), (:a,), (:b,), (:c,), (:a, :c), (:b, :bottom), (:bottom,), (:a, :b, :c, :bottom))
        m, reference = fresh(), fresh()
        for name in warm
            f = invokelatest(getglobal, m, name)
            with_engine(() -> outcome(f, (name === :bottom ? (0,) : (0, 0))...), 1)
        end
        for n in (0, 1, 2, 3, 4, 5, 12, 13, 994:1000...), k in 0:4
            f, g = invokelatest(getglobal, m, :a), invokelatest(getglobal, reference, :a)
            w = world()
            expected = with_engine(() -> outcome_in(w, g, n, k), 0)
            for mode in (has_switch ? (1, 1, 0) : (0,))
                got = with_engine(() -> outcome_in(w, f, n, k), mode)
                @test (warm, n, k, mode, describe(got)) == (warm, n, k, mode, describe(expected))
            end
        end
    end
end

isdefined(Main, :RCJuliaFuzz) || @eval Main include("rcjulia_fuzz.jl")
@testset "random programs" begin
    # see rcjulia_fuzz.jl, which can also run by itself, with many more
    text = IOBuffer()
    result = Main.RCJuliaFuzz.fuzz(1:150; loops=true, io=text)
    @test result.programs == 150
    @test (result.found, String(take!(text))) == (0, "")
    @test !has_switch || result.compiled > 0
end

if has_switch
    @testset "compiled code did run" begin
        @test RCJuliaEngines.has_counter
        before = compiled_calls()
        with_engine(() -> outcome(r_fact, 10), 1)
        @test compiled_calls() > before
        before = compiled_calls()
        with_engine(() -> outcome(r_fact, 10), 0)
        @test compiled_calls() == before
        @test compiled_calls() > compiled_calls_at_start
        # and the compiler did not give up on any of these programs
        @test compiler_errors() == compiler_errors_at_start
    end
end

end # module
