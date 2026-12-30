# This file is a part of Julia. License is MIT: https://julialang.org/license

using Test

include("setup_Compiler.jl")
include("irutils.jl")
include("newinterp.jl")

# interpreter that performs abstract interpretation only
# (semi-concrete interpretation should be disabled automatically)
@newinterp AbsIntOnlyInterp1
Compiler.may_optimize(::AbsIntOnlyInterp1) = false
@test Base.infer_return_type(Base.init_stdio, (Ptr{Cvoid},); interp=AbsIntOnlyInterp1()) >: IO

# it should work even if the interpreter discards inferred source entirely
@newinterp AbsIntOnlyInterp2
Compiler.may_optimize(::AbsIntOnlyInterp2) = false
Compiler.transform_result_for_cache(::AbsIntOnlyInterp2, ::Compiler.InferenceResult, edges::Core.SimpleVector) = nothing
@test Base.infer_return_type(Base.init_stdio, (Ptr{Cvoid},); interp=AbsIntOnlyInterp2()) >: IO

# interpreter with constant propagation disabled
@newinterp NoConstPropInterp
Compiler.InferenceParams(::NoConstPropInterp) = Compiler.InferenceParams(; ipo_constant_propagation=false)
@noinline noconstprop_callee(x::Int) = x == 1 ? 1 : "one"
@test Base.infer_return_type(() -> noconstprop_callee(1)) === Int
@test Base.infer_return_type(() -> noconstprop_callee(1); interp=NoConstPropInterp()) === Union{Int,String}

# concrete evaluation of a call returning a const global mutable object should preserve
# its `:inaccessiblememonly` taint (JuliaLang/julia#64412)
# Here `getproperty(Issue64412, :live)` is not foldable in general, but const-prop' refines
# it to be foldable, and thus it is concretely evaluated afterwards. An optimizing interpreter
# discards that concrete result since the mutable object can not be inlined, and uses the
# const-prop' result, which retains the taint. A non-optimizing interpreter, however, always
# uses the concrete result, so this case is specific to it.
module Issue64412
const live = Ref(0)
end
let effects = Base.infer_effects(; interp=AbsIntOnlyInterp1()) do
        Issue64412.live[]
    end
    @test !Compiler.is_inaccessiblememonly(effects)
    @test !Compiler.is_consistent(effects)
end

# OverlayMethodTable
# ==================

using Base.Experimental: @MethodTable, @overlay, @consistent_overlay

# @overlay method with return type annotation
@MethodTable RT_METHOD_DEF
@overlay RT_METHOD_DEF Base.sin(x::Float64)::Float64 = cos(x)
@overlay RT_METHOD_DEF function Base.sin(x::T)::T where T<:AbstractFloat
    cos(x)
end

@newinterp MTOverlayInterp
@MethodTable OVERLAY_MT
Compiler.method_table(interp::MTOverlayInterp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), OVERLAY_MT)

# `include_ambiguous` preserves ambiguous matches across method-table views and cache modes.
ambiguous_lookup(x::Integer, y) = 1
ambiguous_lookup(x, y::Integer) = 2
ambiguous_overlay(x, y) = 0
@overlay OVERLAY_MT ambiguous_overlay(x::Integer, y) = 1
@overlay OVERLAY_MT ambiguous_overlay(x, y::Integer) = 2

@testset "ambiguous method lookup" begin
    world = Base.get_world_counter()
    sig = Tuple{typeof(ambiguous_lookup),Integer,Integer}
    internal = Compiler.InternalMethodTable(world)
    filtered = Compiler.findall(sig, internal)
    inclusive = Compiler.findall(sig, internal; include_ambiguous=true)
    @test filtered !== nothing
    @test Compiler.length(filtered) == 0
    @test inclusive !== nothing
    @test inclusive.ambig
    @test Compiler.length(inclusive) == 2
    @test Set(match.method for match in inclusive) == Set(methods(ambiguous_lookup))

    cached = Compiler.CachedMethodTable(internal)
    @test Compiler.length(Compiler.findall(sig, cached)) == 0
    @test Compiler.length(Compiler.findall(sig, cached; include_ambiguous=true)) == 2
    @test length(cached.cache) == 2

    overlay_sig = Tuple{typeof(ambiguous_overlay),Integer,Integer}
    overlay = Compiler.OverlayMethodTable(world, OVERLAY_MT)
    overlay_matches = Compiler.findall(overlay_sig, overlay; include_ambiguous=true)
    @test overlay_matches !== nothing
    @test overlay_matches.ambig
    @test Compiler.length(overlay_matches) == 2
    base_method = only(methods(ambiguous_overlay))
    @test all(match -> match.method !== base_method, overlay_matches)
end

function Compiler.add_remark!(interp::MTOverlayInterp, ::Compiler.InferenceState, remark)
    if interp.meta !== nothing
        # Core.println(remark)
        push!(interp.meta, remark)
    end
    return nothing
end

struct StrangeSinError end
strangesin(x) = sin(x)
@overlay OVERLAY_MT strangesin(x::Float64) =
    iszero(x) ? throw(StrangeSinError()) : x < 0 ? nothing : cos(x)

# inference should use the overlayed method table
@test Base.return_types((Float64,); interp=MTOverlayInterp()) do x
    strangesin(x)
end |> only === Union{Float64,Nothing}
@test Base.return_types((Any,); interp=MTOverlayInterp()) do x
    @invoke strangesin(x::Float64)
end |> only === Union{Float64,Nothing}
@test only(Base.return_types(strangesin, (Float64,); interp=MTOverlayInterp())) === Union{Float64,Nothing}
@test Base.infer_exception_type(strangesin, (Float64,); interp=MTOverlayInterp()) === Union{StrangeSinError,DomainError}
@test only(Base.infer_exception_types(strangesin, (Float64,); interp=MTOverlayInterp())) === Union{StrangeSinError,DomainError}
@test last(only(code_typed(strangesin, (Float64,); interp=MTOverlayInterp()))) === Union{Float64,Nothing}
@test last(only(Base.code_ircode(strangesin, (Float64,); interp=MTOverlayInterp()))) === Union{Float64,Nothing}

# effect analysis should figure out that the overlayed method is used
@test Base.infer_effects((Float64,); interp=MTOverlayInterp()) do x
    strangesin(x)
end |> !Compiler.is_nonoverlayed
@test Base.infer_effects((Any,); interp=MTOverlayInterp()) do x
    @invoke strangesin(x::Float64)
end |> !Compiler.is_nonoverlayed

# account for overlay possibility in unanalyzed matching method
callstrange(::Float64) = strangesin(x)
callstrange(::Number) = Core.compilerbarrier(:type, nothing) # trigger inference bail out
callstrange(::Any) = 1.0
callstrange_entry(x) = callstrange(x) # needs to be defined here because of world age
let interp = MTOverlayInterp(Set{Any}())
    matches = Compiler.findall(Tuple{typeof(callstrange),Any}, Compiler.method_table(interp))
    @test matches !== nothing
    @test Compiler.length(matches) == 3
    @test Base.infer_effects(callstrange_entry, (Any,); interp) |> !Compiler.is_nonoverlayed
    @test "Call inference reached maximally imprecise information: bailing on doing more abstract inference." in interp.meta
end

# but it should never apply for the native compilation
@test Base.infer_effects((Float64,)) do x
    strangesin(x)
end |> Compiler.is_nonoverlayed
@test Base.infer_effects((Any,)) do x
    @invoke strangesin(x::Float64)
end |> Compiler.is_nonoverlayed

# fallback to the internal method table
@test Base.return_types((Int,); interp=MTOverlayInterp()) do x
    cos(x)
end |> only === Float64
@test Base.return_types((Any,); interp=MTOverlayInterp()) do x
    @invoke cos(x::Float64)
end |> only === Float64

# not fully covered overlay method match
overlay_match(::Any) = nothing
@overlay OVERLAY_MT overlay_match(::Int) = missing
@test Base.return_types((Any,); interp=MTOverlayInterp()) do x
    overlay_match(x)
end |> only === Union{Nothing,Missing}

# overlay method should shadow the base method with the same signature,
# filtering it out from method match results
overlay_shadow_zero() = Any[]
overlay_shadow_zero(xs::Vector{Int}...) = Int[xs[i][j] for i=eachindex(xs) for j=eachindex(xs[i])]
@overlay OVERLAY_MT overlay_shadow_zero() = error()
@test Base.infer_return_type((Vector{Vector{Int}},); interp=MTOverlayInterp()) do x
    overlay_shadow_zero(x...)
end == Vector{Int}

# partial concrete evaluation
@test Base.return_types(; interp=MTOverlayInterp()) do
    isbitstype(Int) ? nothing : missing
end |> only === Nothing
Base.@assume_effects :terminates_locally function issue41694(x)
    res = 1
    0 ≤ x < 20 || error("bad fact")
    while x > 1
        res *= x
        x -= 1
    end
    return res
end
@test Base.return_types(; interp=MTOverlayInterp()) do
    issue41694(3) == 6 ? nothing : missing
end |> only === Nothing

# disable partial concrete evaluation when tainted by any overlayed call
Base.@assume_effects :total totalcall(f, args...) = f(args...)
@test Base.return_types(; interp=MTOverlayInterp()) do
    if totalcall(strangesin, 1.0) == cos(1.0)
        return nothing
    else
        return missing
    end
end |> only === Nothing

# override `:native_executable` to allow concrete-eval for overlay-ed methods
function myfactorial(x::Int, raise)
    res = 1
    0 ≤ x < 20 || raise("x is too big")
    Base.@assume_effects :terminates_locally while x > 1
        res *= x
        x -= 1
    end
    return res
end
raise_on_gpu1(x) = error(x)
@overlay OVERLAY_MT @noinline raise_on_gpu1(x) = #=do something with GPU=# error(x)
raise_on_gpu2(x) = error(x)
@consistent_overlay OVERLAY_MT @noinline raise_on_gpu2(x) = #=do something with GPU=# error(x)
raise_on_gpu3(x) = error(x)
@consistent_overlay OVERLAY_MT @noinline Base.@assume_effects :foldable raise_on_gpu3(x) = #=do something with GPU=# error_on_gpu(x)
cpu_factorial(x::Int) = myfactorial(x, error)
gpu_factorial1(x::Int) = myfactorial(x, raise_on_gpu1)
gpu_factorial2(x::Int) = myfactorial(x, raise_on_gpu2)
gpu_factorial3(x::Int) = myfactorial(x, raise_on_gpu3)

@test Base.infer_effects(cpu_factorial, (Int,); interp=MTOverlayInterp()) |> Compiler.is_nonoverlayed
@test Base.infer_effects(gpu_factorial1, (Int,); interp=MTOverlayInterp()) |> !Compiler.is_nonoverlayed
@test Base.infer_effects(gpu_factorial2, (Int,); interp=MTOverlayInterp()) |> Compiler.is_consistent_overlay
let effects = Base.infer_effects(gpu_factorial3, (Int,); interp=MTOverlayInterp())
    # check if `@consistent_overlay` together works with `@assume_effects`
    # N.B. the overlaid `raise_on_gpu3` is not :foldable otherwise since `error_on_gpu` is (intentionally) undefined.
    @test Compiler.is_consistent_overlay(effects)
    @test Compiler.is_foldable(effects)
end
@test Base.infer_return_type(; interp=MTOverlayInterp()) do
    Val(gpu_factorial2(3))
end == Val{6}
@test Base.infer_return_type(; interp=MTOverlayInterp()) do
    Val(gpu_factorial3(3))
end == Val{6}

# `@consistent_overlay` also covers the overlays it calls when they lead back into a cycle
# with its callers, as with GPU exception runtimes that use checked conversions
# (Int32(::Int) -> checked_trunc_sint -> throw_inexacterror) and device intrinsics
cycle_intrinsic(x) = error("not available on the host")
@overlay OVERLAY_MT cycle_intrinsic(x::Int) = cycle_convert(x)
@noinline cycle_throw(x) = throw(ArgumentError("negative"))
@consistent_overlay OVERLAY_MT @noinline cycle_throw(x) =
    (cycle_intrinsic(1); throw(ArgumentError("negative")))
cycle_convert(x::Int) = x < 0 ? cycle_throw(x) : x
cycle_convert_direct(x::Int) = x < 0 ? cycle_throw(x) : cycle_intrinsic(x)
# (`collect` keeps constant propagation from folding this, only concrete evaluation can)
Base.@assume_effects :foldable cycle_foldable(x::Int) = length(collect(1:cycle_convert(x)))
@test Base.infer_effects(x -> cycle_convert(x), (Int,); interp=MTOverlayInterp()) |> Compiler.is_consistent_overlay
@test Base.infer_effects(x -> cycle_convert_direct(x), (Int,); interp=MTOverlayInterp()) |> !Compiler.is_consistent_overlay
@test Base.infer_return_type(; interp=MTOverlayInterp()) do
    Val(cycle_foldable(42))
end == Val{42}

# GPUCompiler needs accurate inference through kwfunc with the overlay of `Core.throw_inexacterror`
# https://github.com/JuliaLang/julia/issues/48097
@newinterp Issue48097Interp
@MethodTable ISSUE_48097_MT
Compiler.method_table(interp::Issue48097Interp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), ISSUE_48097_MT)
function Compiler.concrete_eval_eligible(interp::Issue48097Interp,
    @nospecialize(f), result::Compiler.MethodCallResult, arginfo::Compiler.ArgInfo, sv::Compiler.AbsIntState)
    ret = @invoke Compiler.concrete_eval_eligible(interp::Compiler.AbstractInterpreter,
        f::Any, result::Compiler.MethodCallResult, arginfo::Compiler.ArgInfo, sv::Compiler.AbsIntState)
    if ret === :semi_concrete_eval
        # disable semi-concrete interpretation
        return :none
    end
    return ret
end
@overlay ISSUE_48097_MT @noinline Core.throw_inexacterror(f::Symbol, ::Type{T}, val) where {T} = return
issue48097(; kwargs...) = return 42
@test fully_eliminated(; interp=Issue48097Interp(), retval=42) do
    issue48097(; a=1f0, b=1.0)
end

# https://github.com/JuliaLang/julia/issues/52938
@newinterp Issue52938Interp
@MethodTable ISSUE_52938_MT
Compiler.method_table(interp::Issue52938Interp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), ISSUE_52938_MT)
inner52938(x, types::Type, args...; kwargs...) = x
outer52938(x) = @inline inner52938(x, Tuple{}; foo=Ref(42), bar=1)
@test fully_eliminated(outer52938, (Any,); interp=Issue52938Interp(), retval=Argument(2))

# https://github.com/JuliaGPU/CUDA.jl/issues/2241
@newinterp Cuda2241Interp
@MethodTable CUDA_2241_MT
Compiler.method_table(interp::Cuda2241Interp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), CUDA_2241_MT)
inner2241(f, types::Type, args...; kwargs...) = nothing
function outer2241(f)
    @inline inner2241(f, Tuple{}; foo=Ref(42), bar=1)
    return nothing
end
# NOTE CUDA.jl overlays `throw_boundserror` in a way that causes effects, but these effects
#      are ignored for this call graph at the `@assume_effects` annotation on `typejoin`.
#      Here it's important to use `@consistent_overlay` to avoid tainting the `:nonoverlayed` bit.
const cuda_kernel_state = Ref{Any}()
@consistent_overlay CUDA_2241_MT @inline Base.throw_boundserror(A, I) =
    (cuda_kernel_state[] = (A, I); error())
@test fully_eliminated(outer2241, (Nothing,); interp=Cuda2241Interp(), retval=nothing)

# Should not concrete-eval overlayed methods in semi-concrete interpretation
@newinterp OverlaySinInterp
@MethodTable OVERLAY_SIN_MT
Compiler.method_table(interp::OverlaySinInterp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), OVERLAY_SIN_MT)
overlay_sin1(x) = error("Not supposed to be called.")
@overlay OVERLAY_SIN_MT overlay_sin1(x) = cos(x)
@overlay OVERLAY_SIN_MT Base.sin(x::Union{Float32,Float64}) = overlay_sin1(x)
let ir = Base.code_ircode(; interp=OverlaySinInterp()) do
        sin(0.)
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    @test oc() == cos(0.)
end
@overlay OVERLAY_SIN_MT Base.sin(x::Union{Float32,Float64}) = @noinline overlay_sin1(x)
let ir = Base.code_ircode(; interp=OverlaySinInterp()) do
        sin(0.)
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    @test oc() == cos(0.)
end
_overlay_sin2(x) = error("Not supposed to be called.")
@overlay OVERLAY_SIN_MT _overlay_sin2(x) = cos(x)
overlay_sin2(x) = _overlay_sin2(x)
@overlay OVERLAY_SIN_MT Base.sin(x::Union{Float32,Float64}) = @noinline overlay_sin2(x)
let ir = Base.code_ircode(; interp=OverlaySinInterp()) do
        sin(0.)
    end |> only |> first
    ir.argtypes[1] = Tuple{}
    oc = Core.OpaqueClosure(ir)
    @test oc() == cos(0.)
end

# AbstractLattice
# ===============

using Core: SlotNumber, Argument
using .Compiler: slot_id, tmerge_fast_path
import .Compiler:
    AbstractLattice, BaseInferenceLattice, IPOResultLattice, InferenceLattice,
    widenlattice, is_valid_lattice_norec, typeinf_lattice, ipo_lattice, optimizer_lattice,
    widenconst, tmeet, tmerge, ⊑, abstract_eval_special_value, widenreturn

@newinterp TaintInterpreter
struct TaintLattice{PL<:AbstractLattice} <: Compiler.AbstractLattice
    parent::PL
end
Compiler.widenlattice(𝕃::TaintLattice) = 𝕃.parent
Compiler.is_valid_lattice_norec(::TaintLattice, @nospecialize(elm)) = isa(elm, Taint)

struct InterTaintLattice{PL<:AbstractLattice} <: Compiler.AbstractLattice
    parent::PL
end
Compiler.widenlattice(𝕃::InterTaintLattice) = 𝕃.parent
Compiler.is_valid_lattice_norec(::InterTaintLattice, @nospecialize(elm)) = isa(elm, InterTaint)

const AnyTaintLattice{L} = Union{TaintLattice{L},InterTaintLattice{L}}

Compiler.typeinf_lattice(::TaintInterpreter) = InferenceLattice(TaintLattice(BaseInferenceLattice.instance))
Compiler.ipo_lattice(::TaintInterpreter) = InferenceLattice(InterTaintLattice(IPOResultLattice.instance))
Compiler.optimizer_lattice(::TaintInterpreter) = InterTaintLattice(SimpleInferenceLattice.instance)

struct Taint
    typ
    slots::BitSet
    function Taint(@nospecialize(typ), slots::BitSet)
        if typ isa Taint
            slots = typ.slots ∪ slots
            typ = typ.typ
        end
        return new(typ, slots)
    end
end
Taint(@nospecialize(typ), id::Int) = Taint(typ, push!(BitSet(), id))
function Base.:(==)(a::Taint, b::Taint)
    return a.typ == b.typ && a.slots == b.slots
end

struct InterTaint
    typ
    slots::BitSet
    function InterTaint(@nospecialize(typ), slots::BitSet)
        if typ isa InterTaint
            slots = typ.slots ∪ slots
            typ = typ.typ
        end
        return new(typ, slots)
    end
end
InterTaint(@nospecialize(typ), id::Int) = InterTaint(typ, push!(BitSet(), id))
function Base.:(==)(a::InterTaint, b::InterTaint)
    return a.typ == b.typ && a.slots == b.slots
end

const AnyTaint = Union{Taint, InterTaint}

function Compiler.tmeet(𝕃::AnyTaintLattice, @nospecialize(v), @nospecialize(t::Type))
    T = isa(𝕃, TaintLattice) ? Taint : InterTaint
    if isa(v, T)
        v = v.typ
    end
    return tmeet(widenlattice(𝕃), v, t)
end
function Compiler.tmerge(𝕃::AnyTaintLattice, @nospecialize(typea), @nospecialize(typeb))
    r = tmerge_fast_path(𝕃, typea, typeb)
    r !== nothing && return r
    # type-lattice for Taint
    T = isa(𝕃, TaintLattice) ? Taint : InterTaint
    if isa(typea, T)
        if isa(typeb, T)
            return T(
                tmerge(widenlattice(𝕃), typea.typ, typeb.typ),
                typea.slots ∪ typeb.slots)
        else
            typea = typea.typ
        end
    elseif isa(typeb, T)
        typeb = typeb.typ
    end
    return tmerge(widenlattice(𝕃), typea, typeb)
end
function Compiler.:⊑(𝕃::AnyTaintLattice, @nospecialize(typea), @nospecialize(typeb))
    T = isa(𝕃, TaintLattice) ? Taint : InterTaint
    if isa(typea, T)
        if isa(typeb, T)
            typea.slots ⊆ typeb.slots || return false
            return ⊑(widenlattice(𝕃), typea.typ, typeb.typ)
        end
        typea = typea.typ
    elseif isa(typeb, T)
        return false
    end
    return ⊑(widenlattice(𝕃), typea, typeb)
end
Compiler.widenconst(taint::AnyTaint) = widenconst(taint.typ)

function Compiler.abstract_eval_special_value(interp::TaintInterpreter,
    @nospecialize(e), sstate::Compiler.StatementState, sv::Compiler.InferenceState)
    ret = @invoke Compiler.abstract_eval_special_value(interp::Compiler.AbstractInterpreter,
        e::Any, sstate::Compiler.StatementState, sv::Compiler.InferenceState)
    if isa(e, SlotNumber) || isa(e, Argument)
        return Taint(ret, slot_id(e))
    end
    return ret
end

function Compiler.widenreturn(𝕃::InferenceLattice{<:InterTaintLattice}, @nospecialize(rt), @nospecialize(bestguess), nargs::Int, slottypes::Vector{Any}, changes::Compiler.VarTable)
    if isa(rt, Taint)
        return InterTaint(rt.typ, BitSet((id for id in rt.slots if id ≤ nargs)))
    end
    return Compiler.widenreturn(widenlattice(𝕃), rt, bestguess, nargs, slottypes, changes)
end

@test Compiler.tmerge(typeinf_lattice(TaintInterpreter()), Taint(Int, 1), Taint(Int, 2)) == Taint(Int, BitSet(1:2))

# code_typed(ifelse, (Bool, Int, Int); interp=TaintInterpreter())

# External lattice without `Conditional`

import .Compiler:
    AbstractLattice, ConstsLattice, PartialsLattice, InferenceLattice,
    typeinf_lattice, ipo_lattice, optimizer_lattice

@newinterp NonconditionalInterpreter
Compiler.typeinf_lattice(::NonconditionalInterpreter) = InferenceLattice(PartialsLattice(ConstsLattice()))
Compiler.ipo_lattice(::NonconditionalInterpreter) = InferenceLattice(PartialsLattice(ConstsLattice()))
Compiler.optimizer_lattice(::NonconditionalInterpreter) = PartialsLattice(ConstsLattice())

@test Base.return_types((Any,); interp=NonconditionalInterpreter()) do x
    c = isa(x, Int) || isa(x, Float64)
    if c
        return x
    else
        return nothing
    end
end |> only === Any

# CallInfo × inlining
# ===================

@newinterp NoinlineInterpreter
noinline_modules(interp::NoinlineInterpreter) = interp.meta::Set{Module}

import .Compiler: CallInfo

struct NoinlineCallInfo <: CallInfo
    info::CallInfo # wrapped call
end
Compiler.add_edges_impl(edges::Vector{Any}, info::NoinlineCallInfo) = Compiler.add_edges!(edges, info.info)
Compiler.nsplit_impl(info::NoinlineCallInfo) = Compiler.nsplit(info.info)
Compiler.getsplit_impl(info::NoinlineCallInfo, idx::Int) = Compiler.getsplit(info.info, idx)
Compiler.getresult_impl(info::NoinlineCallInfo, idx::Int) = Compiler.getresult(info.info, idx)

function Compiler.abstract_call(interp::NoinlineInterpreter, arginfo::Compiler.ArgInfo, si::Compiler.StmtInfo,
    vtypes::Union{Compiler.VarTable,Nothing}, sv::Compiler.InferenceState, max_methods::Int)
    ret = @invoke Compiler.abstract_call(interp::Compiler.AbstractInterpreter,
        arginfo::Compiler.ArgInfo, si::Compiler.StmtInfo, vtypes::Union{Compiler.VarTable,Nothing}, sv::Compiler.InferenceState, max_methods::Int)
    return Compiler.Future{Compiler.CallMeta}(ret, interp, sv) do ret, interp, sv
        if sv.mod in noinline_modules(interp)
            (;rt, exct, effects, info) = ret
            return Compiler.CallMeta(rt, exct, effects, NoinlineCallInfo(info))
        end
        return ret
    end
end
function Compiler.src_inlining_policy(interp::NoinlineInterpreter,
    @nospecialize(src), @nospecialize(info::CallInfo), stmt_flag::UInt32)
    if isa(info, NoinlineCallInfo)
        return false
    end
    return @invoke Compiler.src_inlining_policy(interp::Compiler.AbstractInterpreter,
        src::Any, info::CallInfo, stmt_flag::UInt32)
end

@inline function inlined_usually(x, y, z)
    return x * y + z
end
foo_split(x::Float64) = 1
foo_split(x::Int) = 2

# check if the inlining algorithm works as expected
let src = code_typed1((Float64,Float64,Float64)) do x, y, z
        inlined_usually(x, y, z)
    end
    @test count(isinvoke(:inlined_usually), src.code) == 0
    @test count(iscall((src, inlined_usually)), src.code) == 0
end
let NoinlineModule = Module()
    OtherModule = Module()
    main_func(x, y, z) = inlined_usually(x, y, z)
    @eval NoinlineModule noinline_func(x, y, z) = $inlined_usually(x, y, z)
    @eval OtherModule other_func(x, y, z) = $inlined_usually(x, y, z)
    @eval NoinlineModule bar_split_error() = $foo_split(Core.compilerbarrier(:type, nothing))

    interp = NoinlineInterpreter(Set((NoinlineModule,)))

    # this anonymous function's context is Main -- it should be inlined as usual
    let src = code_typed1(main_func, (Float64,Float64,Float64); interp)
        @test count(isinvoke(:inlined_usually), src.code) == 0
        @test count(iscall((src, inlined_usually)), src.code) == 0
    end

    # it should work for cached results
    method = only(methods(inlined_usually, (Float64,Float64,Float64,)))
    mi = Compiler.specialize_method(method, Tuple{typeof(inlined_usually),Float64,Float64,Float64}, Core.svec())
    @test Compiler.haskey(Compiler.code_cache(interp), mi)
    let src = code_typed1(main_func, (Float64,Float64,Float64); interp)
        @test count(isinvoke(:inlined_usually), src.code) == 0
        @test count(iscall((src, inlined_usually)), src.code) == 0
    end

    # now the context module is `NoinlineModule` -- it should not be inlined
    let src = code_typed1(NoinlineModule.noinline_func, (Float64,Float64,Float64); interp)
        @test count(isinvoke(:inlined_usually), src.code) == 1
        @test count(iscall((src, inlined_usually)), src.code) == 0
    end

    # the context module is totally irrelevant -- it should be inlined as usual
    let src = code_typed1(OtherModule.other_func, (Float64,Float64,Float64); interp)
        @test count(isinvoke(:inlined_usually), src.code) == 0
        @test count(iscall((src, inlined_usually)), src.code) == 0
    end

    let src = code_typed1(NoinlineModule.bar_split_error)
        @test count(iscall((src, foo_split)), src.code) == 0
        @test count(iscall((src, Core.throw_methoderror)), src.code) > 0
    end
end

# custom inferred data
# ====================

@newinterp CustomDataInterp
struct CustomDataInterpToken end
Compiler.cache_owner(::CustomDataInterp) = CustomDataInterpToken()
struct CustomData
    inferred
    CustomData(@nospecialize inferred) = new(inferred)
end
function Compiler.transform_result_for_cache(
    interp::CustomDataInterp, result::Compiler.InferenceResult, edges::Core.SimpleVector)
    inferred_result = @invoke Compiler.transform_result_for_cache(
        interp::Compiler.AbstractInterpreter, result::Compiler.InferenceResult, edges::Core.SimpleVector)
    return CustomData(inferred_result)
end
function Compiler.src_inlining_policy(
    interp::CustomDataInterp, @nospecialize(src), @nospecialize(info::Compiler.CallInfo),
    stmt_flag::UInt32)
    if src isa CustomData
        src = src.inferred
    end
    return @invoke Compiler.src_inlining_policy(
        interp::Compiler.AbstractInterpreter, src::Any, info::Compiler.CallInfo,
        stmt_flag::UInt32)
end
Compiler.retrieve_ir_for_inlining(cached_result::CodeInstance, src::CustomData) =
    Compiler.retrieve_ir_for_inlining(cached_result, src.inferred)
Compiler.retrieve_ir_for_inlining(mi::MethodInstance, src::CustomData, preserve_local_sources::Bool) =
    Compiler.retrieve_ir_for_inlining(mi, src.inferred, preserve_local_sources)
let src = code_typed((Int,); interp=CustomDataInterp()) do x
        return (@noinline sin(x)) + (@noinline cos(x))
    end |> only |> first
    @test count(isinvoke(:sin), src.code) == 1
    @test count(isinvoke(:cos), src.code) == 1
    @test_broken count(isinvoke(:+), src.code) == 0
end

# ephemeral cache mode
@newinterp DebugInterp #=ephemeral_cache=#true
func_ext_cache1(a) = func_ext_cache2(a) * cos(a)
func_ext_cache2(a) = sin(a)
let interp = DebugInterp()
    @test Base.infer_return_type(func_ext_cache1, (Float64,); interp) === Float64
    @test isdefined(interp, :global_cache)
    found = false
    for (mi, codeinst) in interp.global_cache.dict
        if mi.def.name === :func_ext_cache2
            found = true
            break
        end
    end
    @test found
end

@newinterp InvokeInterp
struct InvokeOwner end
global codegen::IdDict{CodeInstance, CodeInfo} = IdDict{CodeInstance, CodeInfo}()
Compiler.cache_owner(::InvokeInterp) = InvokeOwner()
Compiler.codegen_cache(::InvokeInterp) = codegen
let interp = InvokeInterp()
    source_mode = Compiler.SOURCE_MODE_ABI
    f = (+)
    args = (1, 1)
    mi = @ccall jl_method_lookup(Any[f, args...]::Ptr{Any}, (1+length(args))::Csize_t, Base.tls_world_age()::Csize_t)::Ref{Core.MethodInstance}
    ci = Compiler.typeinf_ext_toplevel(interp, mi, source_mode)
    @test invoke(f, ci, args...) == 2

    f = error
    args = "test"
    mi = @ccall jl_method_lookup(Any[f, args...]::Ptr{Any}, (1+length(args))::Csize_t, Base.tls_world_age()::Csize_t)::Ref{Core.MethodInstance}
    ci = Compiler.typeinf_ext_toplevel(interp, mi, source_mode)
    result = nothing
    try
        invoke(f, ci, args...)
    catch e
        result = sprint(Base.show_backtrace, catch_backtrace())
    end
    @test isa(result, String)
    @test contains(result, "[1] error(::Char, ::Char, ::Char, ::Char)")
end

# A root inferred with constant arguments is published under an owner of its own, apart
# from the generic CodeInstance of its MethodInstance and from recursive calls to it.
@newinterp SeededRootInterp
const seeded_root_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::SeededRootInterp) = seeded_root_codegen
struct SeededRootOwner
    argtypes::Tuple
end
seeded_root_base() = :base
seeded_root(n::Int) = n == 0 ? seeded_root_base() : (seeded_root(n - 1); n)
function seeded_root_ci(interp, mi, n, source_mode=Compiler.SOURCE_MODE_NOT_REQUIRED)
    argtypes = Any[Core.Const(seeded_root), Core.Const(n)]
    𝕃 = Compiler.typeinf_lattice(interp)
    defaults = Compiler.matching_cache_argtypes(𝕃, mi)
    overridden = BitVector(map(i -> !Compiler.is_lattice_equal(𝕃, argtypes[i], defaults[i]),
                               eachindex(argtypes)))
    result = Compiler.InferenceResult(mi, argtypes, overridden)
    owner = SeededRootOwner(Tuple(argtypes))
    return Compiler.typeinf_ext(interp, result, owner, source_mode), owner
end
let interp = SeededRootInterp()
    mi = Base.method_instance(seeded_root, (Int,))
    # seeded before the generic MethodInstance is inferred: the recursive call infers
    # it generically instead of joining the seeded root
    ci, owner = seeded_root_ci(interp, mi, 1)
    @test ci isa CodeInstance
    @test ci.owner === owner
    @test ci.rettype_const === 1
    @test ci.max_world == typemax(UInt)
    generic = get(Compiler.code_cache(interp), mi, nothing)
    @test generic isa CodeInstance && generic !== ci
    @test generic.rettype === Union{Int,Symbol}
    @test seeded_root_ci(interp, mi, 1)[1] === ci

    # seeded with the generic CodeInstance cached, and requiring source
    ci2, owner2 = seeded_root_ci(interp, mi, 2, Compiler.SOURCE_MODE_GET_SOURCE)
    @test ci2 !== ci && ci2 !== generic
    @test ci2.owner === owner2
    @test ci2.rettype_const === 2
    @test Compiler.ci_has_source(interp, ci2)
    @test seeded_root_ci(interp, mi, 2, Compiler.SOURCE_MODE_GET_SOURCE)[1] === ci2
    @test get(Compiler.code_cache(interp), mi, nothing) === generic

    # invalidated by a callee only the recursion reaches
    @eval seeded_root_base() = :redefined
    @test ci.max_world != typemax(UInt)
    @test ci2.max_world != typemax(UInt)
end

# Global publication and per-interpreter source/ABI capability are selected separately,
# including when a winner appears while inference is running.
@newinterp SourceModeWinnerInterp
global source_mode_codegen::IdDict{CodeInstance,CodeInfo} = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::SourceModeWinnerInterp) = source_mode_codegen

source_mode_inadequate_winner(x::Int) = x + 1
source_mode_inadequate_winner_other(x::Int) = x + 2
let interp = SourceModeWinnerInterp()
    mi = Base.method_instance(source_mode_inadequate_winner, (Int,))
    inadequate = Core.CodeInstance(mi, Compiler.cache_owner(interp), Int, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    Compiler.code_cache(interp)[mi] = inadequate
    @test !Compiler.ci_has_source(interp, inadequate)

    ci = Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_ABI)
    @test ci !== inadequate
    @test Compiler.ci_has_source(interp, ci)
    @test iszero(@ccall jl_mi_cache_has_ci(mi::Any, ci::Any)::Cint)
    # The capability-blind global winner remains unique. The source-capable result
    # is session-local and can be reused by this interpreter without allowing it to
    # escape into the global executable cache.
    @test get(Compiler.code_cache(interp), mi, nothing) === inadequate
    @test Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_ABI) === ci
    overlay = Compiler.OverlayCodeCache(
        Compiler.code_cache(interp), Compiler.InferenceCache())
    valid_worlds = Compiler.WorldRange(interp.world)
    @test Compiler.find_cached_ci(interp, overlay, mi,
        valid_worlds, Compiler.SOURCE_MODE_ABI) === nothing
    @test Compiler.find_local_cached_ci(interp, mi,
        valid_worlds, Compiler.SOURCE_MODE_ABI) === ci
    # executable lookups and stores go to the global cache only
    @test haskey(overlay, mi)
    @test overlay[mi] === get(overlay, mi, nothing) === inadequate
    other_mi = Base.method_instance(source_mode_inadequate_winner_other, (Int,))
    @test !haskey(overlay, other_mi)
    other = Core.CodeInstance(other_mi, Compiler.cache_owner(interp), Any, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    overlay[other_mi] = other
    @test Compiler.code_cache(interp)[other_mi] === other

    # JIT compilation uses the local source to compile the ABI-equivalent global
    # winner; the local CI itself remains outside the executable cache.
    @test Compiler.typeinf_ext_toplevel(
        interp, mi, Compiler.SOURCE_MODE_ABI) === inadequate
    @test Compiler.ci_has_invoke(inadequate)
    @test iszero(@ccall jl_mi_cache_has_ci(mi::Any, ci::Any)::Cint)
    # `inadequate` lives in the native `mi.cache` chain (an `InternalCodeCache`
    # with a custom owner), which already roots it for the process lifetime, so
    # the JIT handoff must not have leaked a redundant global root for it.
    @test (@ccall jl_as_global_root(inadequate::Any, 0::Cint)::Ptr{Cvoid}) == C_NULL
end

# A source-inadequate winner with a different return ABI cannot suppress normal
# publication. The completed CI is globally inserted and promoted before JIT use.
source_mode_nonequivalent_winner(x::Int) = x + 1
let interp = SourceModeWinnerInterp()
    mi = Base.method_instance(source_mode_nonequivalent_winner, (Int,))
    inadequate = Core.CodeInstance(mi, Compiler.cache_owner(interp), Any, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    Compiler.code_cache(interp)[mi] = inadequate

    ci = Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
    @test ci !== inadequate
    @test ci.rettype === Int
    @test !iszero(@ccall jl_mi_cache_has_ci(mi::Any, ci::Any)::Cint)
    @test ci.max_world == typemax(UInt)

    @eval source_mode_world_bump_62338() = nothing
    newer = SourceModeWinnerInterp(; world=Base.get_world_counter())
    @test Compiler.typeinf_ext_toplevel(
        newer, mi, Compiler.SOURCE_MODE_ABI) === ci
end

# Equivalent-winner selection also goes through the cache abstraction rather than
# assuming that every executable cache is the native MethodInstance chain.
@newinterp SourceModeEphemeralInterp true
global source_mode_ephemeral_codegen::IdDict{CodeInstance,CodeInfo} =
    IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::SourceModeEphemeralInterp) = source_mode_ephemeral_codegen
source_mode_ephemeral_winner(x::Int) = x + 1
let interp = SourceModeEphemeralInterp()
    mi = Base.method_instance(source_mode_ephemeral_winner, (Int,))
    winner = Core.CodeInstance(mi, Compiler.cache_owner(interp), Int, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    Compiler.code_cache(interp)[mi] = winner

    @test Compiler.typeinf_ext_toplevel(
        interp, mi, Compiler.SOURCE_MODE_ABI) === winner
    @test Compiler.code_cache(interp)[mi] === winner
    @test Compiler.ci_has_invoke(winner)
    # The JIT retains raw pointers to the emitted `winner` for the lifetime of
    # the process, and this ephemeral cache dies with `interp`, so the JIT
    # handoff must have promoted `winner` to a global root (`jit_cache_root!`).
    @test (@ccall jl_as_global_root(winner::Any, 0::Cint)::Ptr{Cvoid}) != C_NULL
    empty!(source_mode_ephemeral_codegen)
end

const source_mode_interp_ref = Ref{Any}()
const source_mode_winner_ref = Ref{Any}()
@generated function source_mode_publish_winner()
    interp = source_mode_interp_ref[]::SourceModeWinnerInterp
    winner = source_mode_winner_ref[]::Core.CodeInstance
    Compiler.code_cache(interp)[winner.def] = winner
    return :(nothing)
end
source_mode_qualifying_winner(x::Int) = (source_mode_publish_winner(); x + 1)
let interp = SourceModeWinnerInterp()
    mi = Base.method_instance(source_mode_qualifying_winner, (Int,))
    winner = Core.CodeInstance(mi, Compiler.cache_owner(interp), Int, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    source_mode_codegen[winner] = Compiler.retrieve_code_info(mi, interp.world)
    source_mode_interp_ref[] = interp
    source_mode_winner_ref[] = winner

    ci = Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_ABI)
    @test ci === winner
    local_results = [
        entry for entry in Compiler.get_inference_cache(interp).results
        if entry isa Compiler.LocalInferenceResult && entry.result.linfo === mi
    ]
    @test length(local_results) == 1
    local_result = only(local_results)
    @test local_result.result.replacement_ci === winner
    @test iszero(@ccall jl_mi_cache_has_ci(mi::Any, local_result.result.ci::Any)::Cint)
    source_mode_interp_ref[] = nothing
    source_mode_winner_ref[] = nothing
    empty!(source_mode_codegen)
end

# The executable cache for a custom interpreter remains CodeInstance-only even when
# inference also retains completed local source/proof entries.
using REPL.REPLCompletions: completions
@newinterp OverlayCacheInterp true
@test let
    interp = OverlayCacheInterp()
    # `completions` has a call graph deep enough to exercise repeated global and local
    # cache lookups for the same MethodInstances.
    f = completions
    args = ("", 0)
    mi = @ccall jl_method_lookup(Any[f, args...]::Ptr{Any}, (1+length(args))::Csize_t,
        Base.tls_world_age()::Csize_t)::Ref{Core.MethodInstance}
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_NOT_REQUIRED)
    true
end

# A callee of another owner is compiled along with its caller even if it might not run,
# as the JIT can only compile native code when it is first called
@noinline deferred_foreign_callee(x) = x + 1.0
deferred_foreign_caller(x, c) = c ? deferred_foreign_callee(x) : x
let interp = InvokeInterp()
    mi = Base.method_instance(deferred_foreign_caller, (Float64, Bool))
    ci = Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
    @test invoke(deferred_foreign_caller, ci, 1.0, false) == 1.0
    @test invoke(deferred_foreign_caller, ci, 1.0, true) == 2.0
end

# method lookups should be inferred as documented for `findall`, even if the type of the
# method table view isn't known and packages have defined many views
struct ViewInterp{V<:Compiler.MethodTableView} <: Compiler.AbstractInterpreter
    view::V
end
Compiler.method_table(interp::ViewInterp) = interp.view
for View in (:LookupView1, :LookupView2, :LookupView3)
    @eval struct $View <: Compiler.MethodTableView end
    @eval Compiler.findall(@nospecialize(sig::Type), ::$View; limit::Int=-1,
                           include_ambiguous::Bool=false) = nothing
end
let f = Compiler.find_union_split_method_matches
    body = Base.bodyfunction(only(methods(f)))
    for (f, types, var) in (
            (Compiler.find_simple_method_matches, (ViewInterp, Type, Int), :matches),
            (body, (Nothing, typeof(f), ViewInterp, Vector{Any}, Int), :thismatches))
        src = only(code_typed(f, types; optimize=false))[1]
        matches = src.slottypes[findfirst(==(var), src.slotnames)]
        @test Compiler.widenconst(matches) <: Union{Compiler.MethodLookupResult, Nothing}
    end
end

# `get_inference_world` returns a `UInt`; asserting that avoids dynamic dispatch through
# `WorldRange(::UnitRange)` -> `first(::UnitRange)` -> `convert` when `interp` is abstract
# and packages have defined additional `AbstractInterpreter`s.
for Interp in (:WorldAgeInterp1, :WorldAgeInterp2, :WorldAgeInterp3, :WorldAgeInterp4)
    @eval struct $Interp <: Compiler.AbstractInterpreter
        world::UInt
    end
    @eval Compiler.get_inference_world(interp::$Interp) = interp.world
    @eval Compiler.cache_owner(::$Interp) = nothing
end
let
    function has_call(src::Core.CodeInfo, target; include_invoke::Bool=false)
        gr = GlobalRef(Compiler, nameof(target))
        base_gr = GlobalRef(Base, nameof(target))
        return any(src.code) do stmt
            if Meta.isexpr(stmt, :call)
                return stmt.args[1] === gr || stmt.args[1] === base_gr || stmt.args[1] === target
            elseif include_invoke && Meta.isexpr(stmt, :invoke)
                return stmt.args[2] === gr || stmt.args[2] === base_gr || stmt.args[2] === target
            end
            return false
        end
    end
    typed = code_typed(Compiler.code_cache, (Compiler.AbstractInterpreter,))
    @test !isempty(typed)
    for (src, _) in typed
        @test !has_call(src, Compiler.WorldRange)
        @test !has_call(src, Compiler.InternalCodeCache)
    end
    typed = code_typed(Compiler.method_table, (Compiler.AbstractInterpreter,))
    @test !isempty(typed)
    for (src, _) in typed
        @test !has_call(src, Compiler.InternalMethodTable)
    end
    typed = code_typed(Compiler.typeinf_ext, (Compiler.AbstractInterpreter, Core.MethodInstance, UInt8))
    @test !isempty(typed)
    for (src, _) in typed
        @test !has_call(src, Compiler.WorldRange)
    end
    @test Compiler.WorldRange(UInt(1):UInt(5)) === Compiler.WorldRange(UInt(1), UInt(5))
    @test Compiler.WorldRange(1:5) === Compiler.WorldRange(UInt(1), UInt(5))
    @test Compiler.WorldRange(5:3) === Compiler.WorldRange(UInt(5), UInt(4))
    src = only(code_typed(Compiler.WorldRange, (UnitRange,)))[1]
    @test !has_call(src, first; include_invoke=true)
    @test !has_call(src, last; include_invoke=true)
end

# a method of a module with inference disabled is cached without being inferred
module NoInferModule
Base.Experimental.@compiler_options infer=false
f(x::Int) = x + 1
end
@newinterp NoInferInterp
let interp = NoInferInterp()
    mi = Base.method_instance(NoInferModule.f, (Int,))
    ci = Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_ABI)
    @test ci.rettype === Any
    @test ci.max_world == typemax(UInt)
    @test get(Compiler.code_cache(interp), mi, nothing) === ci
end

# External calls isolate the delegate's work queue and preserve dependencies even
# when the caller cannot use the delegate's CallInfo for optimization.
@newinterp ExternalCaller
@newinterp ExternalDelegate
external_leaf(x::Int) = x
external_caller(x::Int) = external_leaf(x)
external_warm(x::Int) = external_leaf(x)
external_choice(b::Bool) = b ? 1 : "no"
external_const() = external_choice(true)
external_ping(x::Int) = external_pong(x)
external_pong(x::Int) = external_ping(x)
external_revisit(x) = external_back(x)
external_back(x::Int) = external_revisit(Float64(x))
external_back(x::Float64) = 1
external_start(x::Int) = external_middle(x)
external_middle(x::Int) = external_end(x)
external_end(x::Int) = x
external_region(f, x) = f(x)
external_inline(x) = external_region(identity, x)
external_invoke(x) = @noinline external_region(identity, x)
external_inner(b, x) = b ? external_region(identity, x) : "no"
external_outer(x) = external_inner(true, x)
external_narrow(x) = external_region(isnothing, x) ? 0 : x

function Compiler.abstract_call_known(interp::ExternalCaller,
        f::Union{typeof(external_leaf),typeof(external_choice),typeof(external_region),
                 typeof(external_pong),typeof(external_middle),typeof(external_back)},
        args::Compiler.ArgInfo, si::Compiler.StmtInfo, vt::Union{Compiler.VarTable,Nothing},
        sv::Compiler.AbsIntState, n::Int)
    delegate = if f === external_pong || f === external_middle || f === external_back
        ExternalDelegate(; world=interp.world)
    else
        Compiler.NativeInterpreter(interp.world)
    end
    return Compiler.abstract_call_external(delegate, args, si, vt, sv, n; keep_callinfo=f === external_region)
end
function Compiler.abstract_call_known(interp::ExternalDelegate,
        f::Union{typeof(external_ping),typeof(external_end),typeof(external_revisit)},
        args::Compiler.ArgInfo, si::Compiler.StmtInfo, vt::Union{Compiler.VarTable,Nothing},
        sv::Compiler.AbsIntState, n::Int)
    return Compiler.abstract_call_external(ExternalCaller(; world=interp.world), args, si, vt, sv, n)
end

@testset "external abstract calls" begin
    interp = ExternalCaller()
    mi = Base.method_instance(external_caller, (Int,))
    ci = Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_NOT_REQUIRED)
    @test ci.rettype === Int
    @test ci.max_world == typemax(UInt)
    @test Base.infer_return_type(external_warm, (Int,); interp) === Int
    @test Base.infer_return_type(external_const, (); interp) === Int
    @test Base.infer_return_type(external_ping, (Int,); interp) === Any
    delegate = ExternalDelegate(; world=interp.world)
    pong = Base.method_instance(external_pong, (Int,))
    @test get(Compiler.code_cache(delegate), pong, nothing) === nothing
    # A second visit with a different specialization hits the delegation limit.
    # The intermediate results must still be inferable independently.
    @test Base.infer_return_type(external_revisit, (Int,); interp) === Any
    back = Base.method_instance(external_back, (Int,))
    @test get(Compiler.code_cache(delegate), back, nothing) === nothing
    @test Base.infer_return_type(external_back, (Int,); interp=delegate) === Int
    @test Base.infer_return_type(external_start, (Int,); interp) === Int
    @test Base.infer_return_type(external_middle, (Int,); interp=delegate) === Int
    @test fully_eliminated(external_inline, (Int,); interp, retval=Argument(2))
    @test any(get_code(external_invoke, (Int,); interp)) do stmt
        isexpr(stmt, :invoke) || return false
        edge = stmt.args[1]
        target = edge isa Core.MethodInstance ? edge : Base.get_ci_mi(edge)
        target.def.name === :external_region
    end
    @test Base.infer_return_type(external_outer, (Int,); interp) === Int
    @test Base.infer_return_type(external_narrow, (Union{Nothing,Int},); interp) === Int

    sv = Compiler.InferenceState(Compiler.InferenceResult(mi), :no, interp)
    args = Compiler.ArgInfo(nothing, Any[Compiler.Const(external_leaf), Int])
    si = Compiler.StmtInfo(true, false)
    native = Compiler.NativeInterpreter(interp.world)
    result = Compiler.abstract_call_external(native, args, si, nothing, sv)
    @test isready(result)
    @test result[].rt === Int
    @test result[].info isa Compiler.NoCallInfo
    @test result[].refinements === nothing
    @test isempty(sv.tasks) && isempty(sv.callstack)

    for _ in 1:100
        Compiler.abstract_call_external(native, args, si, sv)
    end
    @test length(sv.edges) == 1
    other = Compiler.ArgInfo(nothing, Any[Compiler.Const(external_choice), Bool])
    Compiler.abstract_call_external(native, other, si, sv)
    Compiler.abstract_call_external(native, args, si, sv)
    @test length(sv.edges) == 2

    # A slot can be referenced by a wrapper even when it is not itself an argument.
    vt = Compiler.VarState[Compiler.VarState(Any, 0, false), Compiler.VarState(Union{Nothing,Int}, 7, false)]
    cond = Compiler.Conditional(2, 7, Nothing, Int)
    conditional_args = Compiler.ArgInfo(Any[nothing, nothing], Any[Compiler.Const(Core.Intrinsics.not_int), cond])
    negated = Compiler.abstract_call_external(native, conditional_args, si, vt, sv)[]
    @test negated.rt === Compiler.Conditional(2, 7, Int, Nothing)
    tainted = Compiler.InferenceState(Compiler.InferenceResult(mi), :no, TaintInterpreter(; world=interp.world))
    @test Compiler.abstract_call_external(native, conditional_args, si, vt, tainted)[].rt === negated.rt
    vt[2] = Compiler.VarState(Int, 8, false)
    @test Compiler.abstract_call_external(native, conditional_args, si, vt, sv)[].rt === Bool

    tupletype = Tuple{Union{Nothing,Int}}
    vt[2] = Compiler.VarState(tupletype, 9, false)
    field_args = Compiler.ArgInfo(Any[nothing, Core.SlotNumber(2), nothing],
        Any[Compiler.Const(getfield), tupletype, Compiler.Const(1)])
    field = Compiler.abstract_call_external(native, field_args, si, vt, sv)[]
    @test field.rt === Compiler.MustAlias(2, 9, tupletype, 1, Union{Nothing,Int})
    assert_args = Compiler.ArgInfo(Any[nothing, Core.SlotNumber(2), nothing],
        Any[Compiler.Const(typeassert), Any, Compiler.Const(Int)])
    vt[2] = Compiler.VarState(Any, 10, false)
    asserted = Compiler.abstract_call_external(native, assert_args, si, vt, sv)[]
    @test asserted.refinements === Compiler.SlotRefinement(Core.SlotNumber(2), Int)

    # The source, block entry and definition lookup agree even without an explicit VarTable.
    root = Compiler.external_call_root(native, interp.world, nothing, [2, 1], vt)
    @test length(root.src.slotnames) == length(root.src.slotflags) == length(root.slottypes) == 3
    @test Compiler.slot_ssadef_before(root, SlotNumber(3), 1) == 0
    @test Compiler.slot_has_def(SlotNumber(3), 0, nothing, root)

    # Project nested custom elements without dropping the whole partial struct.
    partial = Compiler.PartialStruct(Compiler.typeinf_lattice(tainted.interp),
        Tuple{Int,Int}, Any[Compiler.Const(42), Taint(Int, 2)])
    firstfield = Compiler.ArgInfo(nothing, Any[Compiler.Const(getfield), partial, Compiler.Const(1)])
    @test Compiler.abstract_call_external(native, firstfield, si, tainted)[].rt === Compiler.Const(42)
    @test Compiler.external_call_value(Compiler.fallback_lattice, partial).fields[2] === Int
    @test partial.fields[2] isa Taint
    plain = Compiler.InferenceState(Compiler.InferenceResult(mi), :no, NonconditionalInterpreter(; world=interp.world))
    @test Compiler.abstract_call_external(native, field_args, si, vt, plain)[].rt === Union{Nothing,Int}

    @eval external_leaf(x::Int) = :changed
    @test_throws ArgumentError Compiler.abstract_call_external(
        Compiler.NativeInterpreter(Base.get_world_counter()), args, si, nothing, sv)
    @test ci.max_world != typemax(UInt)
    @test Base.infer_return_type(external_caller, (Int,); interp=ExternalCaller()) === Symbol
end
