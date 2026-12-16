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

# `invoke(f, ci, args...)` with a `CodeInstance` from another `cache_owner` must keep
# invoking exactly that `CodeInstance`, even once the native cache holds code for the
# same `MethodInstance` (which the inlining pass otherwise prefers as invoke target).
@newinterp OwnerSwapInterp
@MethodTable OWNER_SWAP_MT
Compiler.method_table(interp::OwnerSwapInterp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), OWNER_SWAP_MT)
global owner_swap_codegen::IdDict{CodeInstance,CodeInfo} = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::OwnerSwapInterp) = owner_swap_codegen
owner_swap_leaf(x::Int) = x + 1
@overlay OWNER_SWAP_MT owner_swap_leaf(x::Int) = x - 1
owner_swap_target(x::Int) = owner_swap_leaf(x) * 10
const owner_swap_ci = let interp = OwnerSwapInterp()
    @test owner_swap_target(2) == 30 # populate the native cache first
    mi = Base.method_instance(owner_swap_target, (Int,))
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
end
@test owner_swap_ci.owner === OwnerSwapInterp
@test invoke(owner_swap_target, owner_swap_ci, 2) == 10
owner_swap_wrapper(x::Int) = invoke(owner_swap_target, owner_swap_ci, x)
@test Base.return_types(owner_swap_wrapper, (Int,)) == Any[Int]
let src = code_typed1(owner_swap_wrapper, (Int,))
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] === owner_swap_ci
    end == 1
end
@test owner_swap_wrapper(2) == 10
# Whether the runtime can run a foreign-owned `CodeInstance` depends on its owner having
# given it code, not on the arguments: unlike a native one the call is neither nothrow
# nor consistent, so it is never folded (which would evaluate it through native dispatch)
@test Base.infer_exception_type(owner_swap_wrapper, (Int,)) === ErrorException
@test !Compiler.is_nothrow(Base.infer_effects(owner_swap_wrapper, (Int,)))
@test !Compiler.is_consistent(Base.infer_effects(owner_swap_wrapper, (Int,)))
owner_swap_offset(x::Int, y::Int) = invoke(owner_swap_target, owner_swap_ci, x) + y
owner_swap_const(y::Int) = owner_swap_offset(2, y)
let src = code_typed1(owner_swap_const, (Int,))
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] === owner_swap_ci
    end == 1
end
@test owner_swap_const(0) == 10

# A foldable wrapper can trigger semi-concrete evaluation of the `:invoke` even
# though the foreign call itself is not consistent. Keep its exact target.
Base.@assume_effects :foldable owner_swap_fold(x::Int, y::Int) = invoke(owner_swap_target, owner_swap_ci, x) + y
owner_swap_folded(y::Int) = owner_swap_fold(2, y)
@test owner_swap_folded(-8) == 2
@test any(get_code(owner_swap_folded, (Int,))) do @nospecialize stmt
    isexpr(stmt, :invoke) && stmt.args[1] === owner_swap_ci
end

# Even without overlays, the interpreter may have changed the code of a method.
@newinterp RewriteInvokeInterp
Compiler.codegen_cache(interp::RewriteInvokeInterp) = interp.meta
rewrite_product(x::Int) = x * 10
function Compiler.transform_result_for_cache(
    interp::RewriteInvokeInterp, result::Compiler.InferenceResult, edges::Core.SimpleVector)
    src = @invoke Compiler.transform_result_for_cache(
        interp::Compiler.AbstractInterpreter, result::Compiler.InferenceResult, edges::Core.SimpleVector)
    if result.linfo.def.name === :rewrite_product
        mul = only(stmt for stmt in src.code if isexpr(stmt, :call))
        mul.args[3] = 11
    end
    return src
end
const rewrite_product_ci = Compiler.typeinf_ext(RewriteInvokeInterp(IdDict{CodeInstance,CodeInfo}()),
    Base.method_instance(rewrite_product, (Int,)), Compiler.SOURCE_MODE_GET_SOURCE)
@test Compiler.is_nonoverlayed(Compiler.ipo_effects(rewrite_product_ci))
@test rewrite_product(2) == 20
Base.@assume_effects :foldable rewrite_offset(x::Int, y::Int) = invoke(rewrite_product, rewrite_product_ci, x) + y
rewrite_folded(y::Int) = rewrite_offset(2, y)
# The same owner can fold from the stored IR even before JIT compilation,
# without the original interpreter's codegen cache.
@test !Compiler.ci_has_invoke(rewrite_product_ci)
@test any(get_code(rewrite_folded, (Int,); interp=RewriteInvokeInterp())) do @nospecialize stmt
    isexpr(stmt, :call) && 22 in stmt.args
end
@test rewrite_folded(-8) == 14
@test invoke(rewrite_product, rewrite_product_ci, 2) == 22

# inference's reservations of two cache owners that are not egal are separate, whatever
# their hashes: two modules of one name have the same `objectid`
@newinterp KeyedOwnerInterp
Compiler.cache_owner(interp::KeyedOwnerInterp) = interp.meta
keyed_owner_target(x::Int) = x + 1
let a = Module(:SameName), b = Module(:SameName), mi = Base.method_instance(keyed_owner_target, (Int,))
    @test a !== b && objectid(a) == objectid(b)
    x, y = KeyedOwnerInterp(a), KeyedOwnerInterp(b)
    ci = Compiler.engine_reserve(x, mi)
    try
        @test Compiler.engine_hasreserved(x, mi)
        @test !Compiler.engine_hasreserved(y, mi)
        @test Compiler.typeinf_ext(y, mi, Compiler.SOURCE_MODE_NOT_REQUIRED) isa CodeInstance
    finally
        Compiler.engine_reject(x, ci)
    end
    @test !Compiler.engine_hasreserved(x, mi)
end

# A CodeInstance owned by another interpreter that is `invoke`d from natively compiled
# code must be emitted from its own source, not replaced by a native inference of its
# MethodInstance (the two bodies differ here through an overlay method table), even when
# its owner keeps it in an ephemeral cache that is not on the `mi.cache` chain.
@MethodTable FOREIGN_INVOKE_MT
foreign_invoke_leaf(x::Int) = x + 1
@overlay FOREIGN_INVOKE_MT foreign_invoke_leaf(x::Int) = x - 1
foreign_invoke_target(x::Int) = foreign_invoke_leaf(x) * 10
@newinterp ForeignInvokeEphInterp true
Compiler.method_table(interp::ForeignInvokeEphInterp) =
    Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), FOREIGN_INVOKE_MT)
const foreign_invoke_eph_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::ForeignInvokeEphInterp) = foreign_invoke_eph_codegen
const foreign_invoke_eph_ci = let interp = ForeignInvokeEphInterp()
    mi = Base.method_instance(foreign_invoke_target, (Int,))
    # inferred but not compiled: the native JIT has to emit it when compiling the caller
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_NOT_REQUIRED)
end
foreign_invoke_eph_caller(x::Int) = invoke(foreign_invoke_target, foreign_invoke_eph_ci, x)
@test iszero(@ccall jl_mi_cache_has_ci(Compiler.get_ci_mi(foreign_invoke_eph_ci)::Any,
                                       foreign_invoke_eph_ci::Any)::Cint)
@test foreign_invoke_eph_caller(2) == 10
@test foreign_invoke_eph_ci.invoke != C_NULL
@test foreign_invoke_target(2) == 30

# When the foreign CodeInstance has no retrievable source, the caller must not run the
# native body in its place either: the call fails as `invoke(f, ci, args...)` does.
@newinterp ForeignInvokeOwnedInterp
Compiler.method_table(interp::ForeignInvokeOwnedInterp) =
    Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), FOREIGN_INVOKE_MT)
const foreign_invoke_owned_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::ForeignInvokeOwnedInterp) = foreign_invoke_owned_codegen
const foreign_invoke_owned_ci = let interp = ForeignInvokeOwnedInterp()
    mi = Base.method_instance(foreign_invoke_target, (Int,))
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_NOT_REQUIRED)
end
@test !iszero(@ccall jl_mi_cache_has_ci(Compiler.get_ci_mi(foreign_invoke_owned_ci)::Any,
                                        foreign_invoke_owned_ci::Any)::Cint)
@atomic foreign_invoke_owned_ci.inferred = nothing
empty!(foreign_invoke_owned_codegen)
foreign_invoke_owned_caller(x::Int) = invoke(foreign_invoke_target, foreign_invoke_owned_ci, x)
@test_throws "Failed to invoke or compile external codeinst" foreign_invoke_owned_caller(2)
@test_throws "Failed to invoke or compile external codeinst" invoke(foreign_invoke_target, foreign_invoke_owned_ci, 2)
@test foreign_invoke_target(2) == 30

# A foreign target whose MethodInstance needs its static parameters at run time takes
# the `needsparams` path of `emit_invoke`, which used to dispatch on the MethodInstance
# (running the native body). Such a CodeInstance has no valid ABI for the drain loops
# (`has_valid_abi_sparams`), so it cannot be given code and the call must fail instead.
foreign_invoke_sp_target(x::Vector{T}) where {T} = foreign_invoke_leaf(length(x)) * 10
const foreign_invoke_sp_ci = let interp = ForeignInvokeEphInterp()
    mi = Compiler.specialize_method(Base._which(Tuple{typeof(foreign_invoke_sp_target),Vector}))
    @test !Compiler.has_valid_abi_sparams(mi)
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
end
foreign_invoke_sp_caller(x::Vector) = invoke(foreign_invoke_sp_target, foreign_invoke_sp_ci, x)
let src = only(Base.code_typed(foreign_invoke_sp_caller, (Vector{Int},)))[1]
    # the edge is the foreign CodeInstance itself
    @test any(s -> Meta.isexpr(s, :invoke) && s.args[1] === foreign_invoke_sp_ci, src.code)
end
@test foreign_invoke_sp_ci.invoke == C_NULL
@test_throws "Failed to invoke or compile external codeinst" foreign_invoke_sp_caller([1, 2])
@test foreign_invoke_sp_target([1, 2]) == 30

# A body that `invoke`s a foreign CodeInstance of its own MethodInstance must call that
# instance, not take the self-recursion shortcut to its own (native) code.
foreign_invoke_self(x::Int) = x <= 0 ? foreign_invoke_leaf(x) * 10 : invoke(foreign_invoke_self, foreign_invoke_self_ci, x - 1)
const foreign_invoke_self_ci = let interp = ForeignInvokeEphInterp()
    mi = Base.method_instance(foreign_invoke_self, (Int,))
    Compiler.typeinf_ext_toplevel(interp, mi, Compiler.SOURCE_MODE_ABI)
end
@test invoke(foreign_invoke_self, foreign_invoke_self_ci, 0) == -10
@test foreign_invoke_self(0) == 10
@test foreign_invoke_self(1) == -10

# `Core.GeneratedFunctionTransform` infers the call with the interpreter returned by its
# factory and invokes the resulting `CodeInstance`; the inner `CodeInstance` is an edge of
# the generated body, so redefinitions regenerate it.
@eval function gft_overdub(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
gft_target(x::Int) = owner_swap_leaf(x) * 10
@test gft_target(2) == 30
@test gft_overdub(gft_target, 2) == 10
# Folding a call through a generated stub must also keep its foreign target.
Base.@assume_effects :foldable gft_offset(x::Int, y::Int) = gft_overdub(gft_target, x) + y
gft_folded(y::Int) = gft_offset(2, y)
@test gft_folded(-8) == 2
gft_caller(x::Int) = gft_overdub(gft_target, x) + 1
@test Base.return_types(gft_caller, (Int,)) == Any[Int]
let src = code_typed1(gft_caller, (Int,))
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] isa CodeInstance && stmt.args[1].owner === OwnerSwapInterp
    end == 1
end
@test gft_caller(2) == 11
gft_target(x::Int) = owner_swap_leaf(x) * 100
@test gft_overdub(gft_target, 2) == 100
@test gft_caller(2) == 101
@test gft_folded(-8) == 92
@test_throws "no unique method" gft_overdub(gft_target, "not an Int")
# the lookup in the overlay table is an edge too: an overlay method added later, which the
# lookup would now find, regenerates the body
gft_overlaid(x::Integer) = 1
gft_overlaid_caller(x::Int) = gft_overdub(gft_overlaid, x)
@test gft_overlaid_caller(2) == 1
@overlay OWNER_SWAP_MT gft_overlaid(x::Int) = 2
@test gft_overlaid_caller(2) == 2
# varargs are splatted back out: zero, one and several trailing arguments
const gft_va_zero = Ref(0)  # keeps the zero-argument call from being constant folded
gft_va() = owner_swap_leaf(gft_va_zero[])
gft_va(x::Int) = owner_swap_leaf(x)
gft_va(x::Int, y::Int, z::Int) = owner_swap_leaf(x) + y * z
@test gft_overdub(gft_va) == -1
@test gft_overdub(gft_va, 5) == 4
@test gft_overdub(gft_va, 5, 2, 3) == 10
gft_va_caller(x::Int) = gft_overdub(gft_va) + gft_overdub(gft_va, x) + gft_overdub(gft_va, x, x, x)
@test gft_va_caller(2) == -1 + 1 + 5
let src = code_typed1(gft_va_caller, (Int,))
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] isa CodeInstance && stmt.args[1].owner === OwnerSwapInterp
    end == 3
    @test !any(src.code) do @nospecialize stmt
        isexpr(stmt, :call) && stmt.args[1] === GlobalRef(Core, :_apply_iterate)
    end
end
# a fixed-arity generated method works the same way
@eval function gft_overdub_fixed(f, x)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test gft_overdub_fixed(gft_target, 2) == 100
# an anonymous argument has no slot name to reuse; the others keep theirs
@eval function gft_overdub_anon(f, ::Int)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test gft_overdub_anon(gft_target, 2) == 100
@test only(code_lowered(gft_overdub_anon, (typeof(gft_target), Int))).slotnames == [Symbol("#self#"), :f, Symbol("#unused2")]
@test only(code_lowered(gft_overdub, (typeof(gft_target), Int))).slotnames == [Symbol("#self#"), :f, :args]
@eval function gft_overdub_clash(f, var"#unused3", ::Int)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test_throws "is reserved" gft_overdub_clash(gft_va, 2, 3)
# static parameters and a `Type` callee
@eval function gft_overdub_sp(f, x::T) where {T<:Integer}
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test gft_overdub_sp(gft_target, 2) == 100
@test gft_overdub_sp(Float64, 2) === 2.0
# when the varargs are the only argument, the callee is the first of them
@eval function gft_va_only(args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test gft_va_only(gft_target, 2) == 100
@test gft_va_only(gft_va) == -1
@test gft_va_only(gft_va, 5, 2, 3) == 10
gft_va_only_caller(x::Int) = gft_va_only(gft_target, x) + gft_va_only(gft_va) + gft_va_only(gft_va, x, x, x)
@test gft_va_only_caller(2) == 100 - 1 + 5
let src = code_typed1(gft_va_only_caller, (Int,))
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] isa CodeInstance && stmt.args[1].owner === OwnerSwapInterp
    end == 3
    @test !any(src.code) do @nospecialize stmt
        isexpr(stmt, :call) && stmt.args[1] === GlobalRef(Core, :_apply_iterate)
    end
end
# there must be a callee
@test_throws "must be called with the function to call" gft_va_only()
# `gen` must return an interpreter for the requesting world with its own cache
@newinterp GFTNoCodegenInterp
@newinterp GFTNativeOwnerInterp
Compiler.cache_owner(::GFTNativeOwnerInterp) = nothing
Compiler.method_table(interp::GFTNativeOwnerInterp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), OWNER_SWAP_MT)
Compiler.codegen_cache(::GFTNativeOwnerInterp) = owner_swap_codegen
for (name, gen) in ((:gft_bad_type, (world::UInt) -> world),
                    (:gft_bad_codegen, (world::UInt) -> GFTNoCodegenInterp(; world)),
                    (:gft_bad_owner, (world::UInt) -> GFTNativeOwnerInterp(; world)),
                    (:gft_bad_world, (world::UInt) -> OwnerSwapInterp(; world = world - 1)))
    @eval function $name(f, args...)
        $(Expr(:meta, :generated_only))
        $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gen)))
    end
end
@test_throws "Expected AbstractInterpreter" gft_bad_type(gft_target, 2)
@test_throws "must define a `Compiler.codegen_cache`" gft_bad_codegen(gft_target, 2)
@test_throws "returned an interpreter for world" gft_bad_world(gft_target, 2)
# an interpreter sharing the native owner would publish its overlay results to native calls
gft_owner_target(x::Int) = owner_swap_leaf(x) * 10
@test_throws "must define a `Compiler.cache_owner`" gft_bad_owner(gft_owner_target, 2)
@test gft_owner_target(2) == 30
# keyword arguments are refused: the method holding the body receives them first
@eval function gft_overdub_kw(f, args...; k = 1)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> OwnerSwapInterp(; world))))
end
@test_throws "keyword arguments are not supported" gft_overdub_kw(gft_target, 2)
@test_throws "keyword arguments are not supported" gft_overdub_kw(gft_target, 2; k = 3)
# recursion through the generated method: the code of one callee reaches the generated
# method for another, whose code reaches the first. The interpreter infers a call of the
# generated method as the call it forwards, in its own run, so this is an ordinary
# inference cycle: no generation nests in another, and the calls are typed.
const gft_gen_count = Ref(0)
@eval function gft_overdub_counting(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(
        (world::UInt) -> (gft_gen_count[] += 1; OwnerSwapInterp(; world)))))
end
# passing the generated function as its own callee is ordinary nested generation:
# `gft_overdub_counting(gft_overdub_counting, f, x)` transforms the call `gft_overdub_counting(f, x)`, a
# different specialization, which is generated in turn
@test gft_overdub_counting(gft_overdub_counting, gft_target, 2) == 100
@test gft_gen_count[] == 2
@test gft_overdub_counting(gft_overdub_counting, gft_target, 2) == 100
@test gft_gen_count[] == 2
gft_gen_count[] = 0
gft_ping(n::Int) = n <= 0 ? 0 : gft_overdub_counting(gft_pong, n - 1) + 1
gft_pong(n::Int) = n <= 0 ? 0 : gft_overdub_counting(gft_ping, n - 1) + 1
@test gft_overdub_counting(gft_ping, 4) == 4
@test gft_gen_count[] == 4       # the native body, `ping`, `pong`, and `ping` again as the cycle converges
@test Base.return_types(gft_overdub_counting, (typeof(gft_ping), Int)) == Any[Int]
@test Base.return_types(gft_overdub_counting, (typeof(gft_pong), Int)) == Any[Int]
gft_self(n::Int) = n <= 0 ? 0 : gft_overdub_counting(gft_self, n - 1) + 1
gft_gen_count[] = 0
@test gft_overdub_counting(gft_self, 3) == 3
@test gft_gen_count[] == 3       # the native body, `self`, and `self` again as the cycle converges
@test Base.return_types(gft_overdub_counting, (typeof(gft_self), Int)) == Any[Int]
# redefining a function of the cycle reaches the callers compiled through it
gft_self(n::Int) = n <= 0 ? 10 : gft_overdub_counting(gft_self, n - 1) + 1
@test gft_overdub_counting(gft_self, 3) == 13
# the interpreter's own code for a forwarded call is the call, with its effects
let caller = Compiler.typeinf_ext(OwnerSwapInterp(), Base.method_instance(gft_caller, (Int,)), Compiler.SOURCE_MODE_GET_SOURCE)
    @test caller.rettype === Int
    @test Compiler.is_nothrow(Compiler.ipo_effects(caller))
    @test !any(owner_swap_codegen[caller].code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] isa CodeInstance && Compiler.get_ci_mi(stmt.args[1]).def === only(methods(gft_overdub))
    end
end
# constants propagated into a forwarded call reach the call, not a body that invokes it
const gft_cp_ref = Ref(1)
gft_cp_target(x::Bool) = x ? gft_cp_ref[] : 0
gft_cp_caller() = gft_overdub(gft_cp_target, true)
let caller = Compiler.typeinf_ext(OwnerSwapInterp(), Base.method_instance(gft_cp_caller, ()), Compiler.SOURCE_MODE_GET_SOURCE)
    @test !any(@nospecialize(stmt) -> isexpr(stmt, :invoke), owner_swap_codegen[caller].code)
end
@test gft_cp_caller() == 1
# a callee calling itself directly is an ordinary inference cycle, not a generator cycle
gft_fact(n::Int) = n <= 1 ? 1 : n * gft_fact(n - 1)
gft_gen_count[] = 0
@test gft_overdub_counting(gft_fact, 5) == 120
@test gft_gen_count[] == 1
# On a small stack the outer specialization still runs, but inference leaves the
# distinct nested one to runtime. It must still run under the overlay.
gft_stack_leaf(x::Int) = owner_swap_leaf(x)
gft_stack_parent(x::Int) = gft_overdub_counting(gft_stack_leaf, x)
let
    gft_gen_count[] = 0
    task = Task(Sys.WORD_SIZE == 64 ? 1024^2 : 512*1024) do
        rt = only(Base.return_types(gft_overdub_counting, (typeof(gft_stack_parent), Int)))
        return rt, gft_gen_count[], Base.invokelatest(gft_overdub_counting, gft_stack_parent, 3)
    end
    @test fetch(schedule(task)) === (Any, 1, 2)
end
# the bound holds for an owner that is a fresh, egal object on every request
struct GFTOwnerKey; version::Int; end
@newinterp GFTEgalOwnerInterp
Compiler.cache_owner(::GFTEgalOwnerInterp) = GFTOwnerKey(1)
const gft_egal_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::GFTEgalOwnerInterp) = gft_egal_codegen
@eval function gft_overdub_egal(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(
        (world::UInt) -> (gft_gen_count[] += 1; gft_gen_count[] > 20 && error("unbounded"); GFTEgalOwnerInterp(; world)))))
end
gft_egal_ping(n::Int) = n <= 0 ? 0 : gft_overdub_egal(gft_egal_pong, n - 1) + 1
gft_egal_pong(n::Int) = n <= 0 ? 0 : gft_overdub_egal(gft_egal_ping, n - 1) + 1
gft_gen_count[] = 0
@test gft_overdub_egal(gft_egal_ping, 4) == 4
@test gft_gen_count[] == 4
@test Base.return_types(gft_overdub_egal, (typeof(gft_egal_ping), Int)) == Any[Int]

# The factory may switch tasks. Inference reserves the generated method for the thread
# that runs the factory, not for its task, so a call of the same method that another task
# on that thread makes meanwhile does not wait for it, and every call returns the
# transformed result.
@newinterp GFTYieldInterp
const gft_yield_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::GFTYieldInterp) = gft_yield_codegen
const gft_yield_started = Channel{Nothing}(1)
const gft_yield_gate = Channel{Nothing}(1)
const gft_yield_first = Ref(true)
function gft_yield_factory(world::UInt)
    if gft_yield_first[]
        gft_yield_first[] = false
        put!(gft_yield_started, nothing)
        take!(gft_yield_gate) # switches to the test's task
    end
    return GFTYieldInterp(; world)
end
@eval function gft_yield_overdub(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gft_yield_factory)))
end
gft_yield_t1(x::Int) = 7x + 1
gft_yield_t2(x::Int) = 5x + 2
gft_yield_caller1(x) = gft_yield_overdub(gft_yield_t1, x)
gft_yield_caller2(x) = gft_yield_overdub(gft_yield_t2, x)
let task = @async gft_yield_caller1(2)
    take!(gft_yield_started) # `task` is inside the factory, on this thread
    @test gft_yield_overdub(gft_yield_t1, 2) == 15
    @test gft_yield_caller1(2) == 15
    @test gft_yield_caller2(2) == 12
    put!(gft_yield_gate, nothing)
    @test fetch(task) == 15
end
@test gft_yield_caller1(2) == 15

# A factory can be the cache owner. Another factory with that owner reuses its target.
const gft_shared_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::KeyedOwnerInterp) = gft_shared_codegen
gft_shared_owner(world::UInt) = KeyedOwnerInterp(gft_shared_owner; world)
for (name, gen) in ((:gft_named, gft_shared_owner), (:gft_wrapped, world -> gft_shared_owner(world)))
    @eval function $name(f, x)
        $(Expr(:meta, :generated_only))
        $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gen)))
    end
end
let types = (typeof(keyed_owner_target), Int)
    ci = only(only(code_lowered(gft_named, types)).edges)
    @test ci.owner === gft_shared_owner
    @test ci === only(only(code_lowered(gft_wrapped, types)).edges)
    @test invoke(keyed_owner_target, ci, 3) == 4
end

# `gen` and the interpreter's methods are not dependencies of a generated body: redefining
# them leaves bodies generated before as they are, and redefining the generated method
# regenerates them.
@newinterp GFTFactoryNativeInterp
@newinterp GFTFactoryOverlayInterp
const gft_factory_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::Union{GFTFactoryNativeInterp,GFTFactoryOverlayInterp}) = gft_factory_codegen
@MethodTable GFT_FACTORY_MT
Compiler.method_table(interp::GFTFactoryOverlayInterp) =
    Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), GFT_FACTORY_MT)
gft_factory_leaf(x::Int) = x + 1
@overlay GFT_FACTORY_MT gft_factory_leaf(x::Int) = x + 10
gft_factory_target(x::Int) = gft_factory_leaf(x) * 2
gft_factory(world::UInt) = GFTFactoryNativeInterp(; world)
gft_factory_define() = @eval function gft_factory_overdub(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gft_factory)))
end
gft_factory_define()
gft_factory_caller(x::Int) = gft_factory_overdub(gft_factory_target, x)
@test gft_factory_caller(2) == 6
gft_factory(world::UInt) = GFTFactoryOverlayInterp(; world)
@test gft_factory_caller(2) == 6
gft_factory_define()
@test gft_factory_caller(2) == 24

# Adding a hook leaves compiled callers alone. On a miss, asking for the old world
# first must not fill the current one, nor may a new body reach back into the old one.
@newinterp GFTHistoryInterp
const gft_history_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::GFTHistoryInterp) = gft_history_codegen
@eval function gft_history(f, x)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTHistoryInterp(; world))))
end
gft_early(x::Int) = x + 1
gft_old_first(x::Int) = x + 1
gft_new_first(x::Int) = x + 1
gft_history_caller(f, x) = gft_history(f, x)
const gft_old_world = Base.get_world_counter()
@test gft_history_caller(gft_early, 2) == 3
function Compiler.generate_transformed_body(::GFTHistoryInterp, world::UInt, method::Method, @nospecialize(genargs::Tuple))
    stub = Core.GeneratedFunctionStub(identity, Core.svec(Symbol("#self#"), :f, :x), Core.svec())
    return stub(world, method, :(100 + x))
end
@test gft_history_caller(gft_early, 2) == 3
@test Base.invoke_in_world(gft_old_world, gft_history_caller, gft_old_first, 2) == 3
@test gft_history_caller(gft_old_first, 2) == 102
@test gft_history_caller(gft_new_first, 2) == 102
@test Base.invoke_in_world(gft_old_world, gft_history_caller, gft_new_first, 2) == 3

# A method defined while the generator runs, after it looked the call up and inferred it,
# misses the caller's code in its invalidation pass, since the caller has not recorded its
# backedges yet. The body handed to the caller's inference is therefore valid at most up to
# the world the generator started in, and the call regenerates in the next world.
@newinterp GFTRaceInterp
const gft_race_codegen = IdDict{CodeInstance,CodeInfo}()
const gft_race_armed = Ref(false)
function gft_race_promoted() # the transformed callee is final, valid for every world
    mi = Base.method_instance(gft_race_target, (Int,))
    isdefined(mi, :cache) || return false
    ci = mi.cache
    while !(ci.owner === GFTRaceInterp && ci.max_world == typemax(UInt))
        isdefined(ci, :next) || return false
        ci = ci.next
    end
    return true
end
function Compiler.codegen_cache(::GFTRaceInterp)
    if gft_race_armed[] && gft_race_promoted()
        gft_race_armed[] = false
        Core.eval(@__MODULE__, :(gft_race_target(x::Int) = x * 7))
    end
    return gft_race_codegen
end
@eval function gft_race_overdub(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTRaceInterp(; world))))
end
gft_race_target(x::Int) = x * 3
gft_race_armed[] = true
@test gft_race_overdub(gft_race_target, 2) == 6 # in the world it was called in
@test !gft_race_armed[]
@test gft_race_target(2) == 14
@test gft_race_overdub(gft_race_target, 2) == 14

# An interpreter that needs other code than a compilation of the call adds a method to
# `generate_transformed_body` for its own type. That method publishes a CodeInstance of
# the interpreter's own on the specialization of the generated method itself, with its
# dependencies as edges, and returns a body that invokes it. Callers infer the return type
# of that CodeInstance and `:invoke` exactly it, and redefining a dependency regenerates
# the body. Other calls fall through to the default.
@newinterp GFTExtInterp
const gft_ext_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::GFTExtInterp) = gft_ext_codegen
const gft_ext_calls = Ref(0)
const gft_ext_derivations = Ref(0)
const gft_ext_published = Ref{CodeInstance}()
# Optimized code of the call `sig`, as a stand-in for code a tool derives, with what it
# depends on: its native CodeInstance, the edges of the code, and the lookup that found it.
function gft_ext_derive(world::UInt, @nospecialize(sig::Type))
    native = Compiler.NativeInterpreter(world)
    match, valid_worlds = Compiler.findsup(sig, Compiler.InternalMethodTable(world))
    mi = Compiler.specialize_method(match::Core.MethodMatch)
    dep = Compiler.typeinf_ext(native, mi, Compiler.SOURCE_MODE_NOT_REQUIRED)::CodeInstance
    src = Compiler.typeinf_code(native, mi, true)::CodeInfo
    return src, Core.svec(dep, sig, Core.methodtable, src.edges...), valid_worlds
end
# Code written for the arguments of `mi`, inferred and optimized with `interp`, which
# records the calls it resolved as edges.
function gft_ext_infer(interp::GFTExtInterp, mi::MethodInstance, src::CodeInfo)
    result = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
    frame = Compiler.InferenceState(result, src, #=cache_mode=#:no, interp)
    Compiler.typeinf(interp, frame)
    @assert Compiler.is_inferred(frame)
    opt = Compiler.OptimizationState(frame, interp)
    Compiler.optimize(interp, opt, result)
    return Compiler.ir_to_codeinf!(opt, frame, Compiler.materialize_inference_edges(opt.inlining.edges))
end
gft_ext_stub(world::UInt, method::Method, argnames, body) =
    Core.GeneratedFunctionStub(identity, Core.svec(argnames...), Core.svec())(world, method, body)::CodeInfo
function gft_ext_body(world::UInt, method::Method, argnames, ci::CodeInstance, valid_worlds::Compiler.WorldRange)
    src = gft_ext_stub(world, method, argnames, Expr(:call, GlobalRef(Core, :invoke), argnames[1], ci, argnames[2:end]...))
    src.edges = Core.svec(ci)
    src.min_world = max(ci.min_world, first(valid_worlds))
    src.max_world = min(ci.max_world, last(valid_worlds))
    return src
end
gft_ext_leaf(x::Float64) = 2x

# the rule takes the arguments of its code, and there is no function to call first
struct GFTExtRule end
@eval function (rule::GFTExtRule)(x::Float64)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTExtInterp(; world))))
end
struct GFTExtRuleImpl end
(::GFTExtRuleImpl)(x::Float64) = (gft_ext_leaf(x), x)

# the code derived for a recursive function calls the generated method for that function
@eval function gft_ext_rec(f, x::Float64)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTExtInterp(; world))))
end
gft_ext_rec_target(x::Float64) = x <= 0.0 ? 0.0 : gft_ext_rec_target(x - 1.0) + 1.0

@eval function gft_chain(n, x)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTExtInterp(; world))))
end

# every other call is left to the default
@eval function gft_ext_overdub(f, args...)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTExtInterp(; world))))
end

function Compiler.generate_transformed_body(interp::GFTExtInterp, world::UInt, method::Method, @nospecialize(genargs::Tuple))
    gft_ext_calls[] += 1
    if genargs[1] === typeof(gft_chain)
        n = genargs[2].parameters[1]
        body = n == 0 ? :x : :(gft_chain($(Val(n - 1)), x) + 1)
        return gft_ext_stub(world, method, (Symbol("#self#"), :n, :x), body)
    elseif genargs === (GFTExtRule, Float64)
        impl, deps, valid_worlds = gft_ext_derive(world, Tuple{GFTExtRuleImpl,Float64})
        mi = Compiler.specialize_method(method, Tuple{genargs...}, Core.svec())
        ci = publish_generated_code!(interp, mi) do
            gft_ext_derivations[] += 1
            impl.slottypes[1] = GFTExtRule
            impl, deps
        end
        gft_ext_published[] = ci
        return gft_ext_body(world, method, (:rule, :x), ci, valid_worlds)
    elseif genargs === (typeof(gft_ext_rec), typeof(gft_ext_rec_target), Float64)
        argnames = (Symbol("#self#"), :f, :x)
        mi = Compiler.specialize_method(method, Tuple{genargs...}, Core.svec())
        ci = publish_generated_code!(interp, mi) do
            gft_ext_derivations[] += 1
            code = gft_ext_infer(interp, mi, gft_ext_stub(world, method, argnames, quote
                x <= 0.0 && return (0.0, 0.0)
                r = $gft_ext_rec(f, x - 1.0)
                return (r[1] + 1.0, r[2])
            end))
            code, code.edges::Core.SimpleVector
        end
        gft_ext_published[] = ci
        return gft_ext_body(world, method, argnames, ci, Compiler.WorldRange(world, typemax(UInt)))
    end
    return @invoke Compiler.generate_transformed_body(interp::Compiler.AbstractInterpreter, world::UInt, method::Method, genargs::Tuple)
end
gft_ext_owned(mi::MethodInstance) = let n = 0, ci = mi.cache
    while true
        n += ci.owner === GFTExtInterp
        isdefined(ci, :next) || break
        ci = ci.next
    end
    n
end

gft_ext_rule_caller(x::Float64) = GFTExtRule()(x)[1] + 0.5
@test GFTExtRule()(3.0) === (6.0, 3.0)
@test gft_ext_derivations[] == 1
let ci = gft_ext_published[]
    @test ci.owner === GFTExtInterp
    @test ci.def === Base.method_instance(GFTExtRule(), (Float64,))
    @test ci.max_world == typemax(UInt)
    @test Base.return_types(GFTExtRule(), (Float64,)) == Any[Tuple{Float64,Float64}]
    @test Base.return_types(gft_ext_rule_caller, (Float64,)) == Any[Float64]
    @test count(code_typed1(gft_ext_rule_caller, (Float64,)).code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] === ci
    end == 1
end
@test gft_ext_rule_caller(3.0) === 6.5
@test gft_ext_derivations[] == 1
gft_ext_leaf(x::Float64) = 3x
@test gft_ext_rule_caller(3.0) === 9.5
@test gft_ext_derivations[] == 2
(::GFTExtRuleImpl)(x::Float64) = (gft_ext_leaf(x), -x)
@test GFTExtRule()(3.0) === (9.0, -3.0)
@test gft_ext_derivations[] == 3

# The request for the body that its own derivation makes is refused, so the code is
# derived once; the call that made the request is dispatched at run time.
gft_ext_calls[] = gft_ext_derivations[] = 0
@test gft_ext_rec(gft_ext_rec_target, 3.0) === (3.0, 0.0)
@test gft_ext_calls[] == gft_ext_derivations[] == 1
@test gft_ext_owned(Base.method_instance(gft_ext_rec, (typeof(gft_ext_rec_target), Float64))) == 1
@test gft_ext_rec(gft_ext_rec_target, 5.0) === (5.0, 0.0)
@test gft_ext_derivations[] == 1

gft_ext_target(x::Float64) = gft_ext_leaf(x) - 1.0
gft_ext_calls[] = 0
@test gft_ext_overdub(gft_ext_target, 3.0) === 8.0
@test gft_ext_calls[] == 1
gft_ext_leaf(x::Float64) = 5x
@test gft_ext_overdub(gft_ext_target, 3.0) === 14.0
@test gft_ext_calls[] == 2
# A call the method leaves to the default is forwarded as the default forwards it: the
# interpreter infers the call in its own run, so recursion through it is typed.
gft_ext_ping(n::Int) = n <= 0 ? 0 : gft_ext_overdub(gft_ext_pong, n - 1) + 1
gft_ext_pong(n::Int) = n <= 0 ? 0 : gft_ext_overdub(gft_ext_ping, n - 1) + 1
@test gft_ext_overdub(gft_ext_ping, 4) == 4
@test Base.return_types(gft_ext_overdub, (typeof(gft_ext_ping), Int)) == Any[Int]
@test Base.return_types(gft_ext_overdub, (typeof(gft_ext_pong), Int)) == Any[Int]
gft_ext_pong(n::Int) = n <= 0 ? 10 : gft_ext_overdub(gft_ext_ping, n - 1) + 1
@test gft_ext_overdub(gft_ext_ping, 3) == 13

# The recursion heuristic must not generate the uncached body a second time.
let mi = Base.method_instance(gft_chain, (Val{4}, Int))
    gft_ext_calls[] = 0
    @test Compiler.typeinf_ircode(Compiler.NativeInterpreter(), mi, nothing)[2] === Int
    @test gft_ext_calls[] == 5
    @test !haskey(Compiler.InternalCodeCache(:uninferred, Base.get_world_counter()), mi)
    @test gft_chain(Val(4), 3) == 7
end

# What the generator requires of the interpreter and of the method is checked before
# `generate_transformed_body` is called, so a method added to it cannot skip the checks.
# What it returns is checked as well: the body may refer to no CodeInstance that is not
# among its edges, since nothing else would regenerate it once that code is invalid, and
# may not be valid where one of them is not. It need not invoke anything.
@newinterp GFTExtBadInterp
@newinterp GFTExtBadOwnerInterp
const gft_ext_bad_calls = Ref(0)
Compiler.codegen_cache(interp::Union{GFTExtBadInterp,GFTExtBadOwnerInterp}) = interp.meta === :nocodegen ? nothing : gft_ext_codegen
Compiler.cache_owner(::GFTExtBadOwnerInterp) = nothing
function Compiler.generate_transformed_body(interp::Union{GFTExtBadInterp,GFTExtBadOwnerInterp}, world::UInt, method::Method, @nospecialize(genargs::Tuple))
    gft_ext_bad_calls[] += 1
    interp.meta === :notcode && return :(f(x))
    if interp.meta === :plain
        src = gft_ext_stub(world, method, (Symbol("#self#"), :f, :x), :(f(x)))
        src.edges = Core.svec(Tuple{genargs[2:end]...}, Core.methodtable)
        src.min_world = world
        return src
    end
    src = Compiler.forwarded_invoke_body(GFTExtInterp(; world), world, method, genargs)
    if interp.meta === :worlds
        src.max_world = typemax(UInt)
        src.edges = Core.svec(src.edges..., gft_ext_stale)
    elseif interp.meta === :unlisted
        src.edges = Core.svec(gft_ext_listed)
        src.min_world = max(src.min_world, gft_ext_listed.min_world)
    end
    return src
end
for (name, gen) in ((:gft_ext_bad_codegen, (world::UInt) -> GFTExtBadInterp(:nocodegen; world)),
                    (:gft_ext_bad_owner, (world::UInt) -> GFTExtBadOwnerInterp(; world)),
                    (:gft_ext_bad_world, (world::UInt) -> GFTExtBadInterp(; world = world - 1)),
                    (:gft_ext_bad_result, (world::UInt) -> GFTExtBadInterp(:notcode; world)),
                    (:gft_ext_bad_edge, (world::UInt) -> GFTExtBadInterp(:unlisted; world)),
                    (:gft_ext_bad_range, (world::UInt) -> GFTExtBadInterp(:worlds; world)),
                    (:gft_ext_plain, (world::UInt) -> GFTExtBadInterp(:plain; world)))
    @eval function $name(f, x)
        $(Expr(:meta, :generated_only))
        $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gen)))
    end
end
@eval function gft_ext_bad_kw(f, x; k = 1)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTExtBadInterp(; world))))
end
@test_throws "must define a `Compiler.codegen_cache`" gft_ext_bad_codegen(gft_ext_target, 3.0)
@test_throws "must define a `Compiler.cache_owner`" gft_ext_bad_owner(gft_ext_target, 3.0)
@test_throws "returned an interpreter for world" gft_ext_bad_world(gft_ext_target, 3.0)
@test_throws "keyword arguments are not supported" gft_ext_bad_kw(gft_ext_target, 3.0)
@test gft_ext_bad_calls[] == 0
@test_throws "must return a `CodeInfo`" gft_ext_bad_result(gft_ext_target, 3.0)
gft_ext_stale_leaf(x::Float64) = x
@noinline gft_ext_stale_target(x::Float64) = gft_ext_stale_leaf(x)
@noinline gft_ext_listed_target(x::Float64) = x
gft_ext_stale, gft_ext_listed = let world = Base.get_world_counter()
    map((gft_ext_stale_target, gft_ext_listed_target)) do f
        Compiler.typeinf_ext_toplevel(GFTExtBadInterp(; world), Base.method_instance(f, (Float64,); world), Compiler.SOURCE_MODE_ABI)::CodeInstance
    end
end
# the body invokes one CodeInstance and has another as its edge
@test_throws "refers to a `CodeInstance` that is not in its `edges`" gft_ext_bad_edge(gft_ext_target, 3.0)
# the body is valid in worlds in which code it depends on is not
gft_ext_stale_leaf(x::Float64) = -x
@test gft_ext_stale.max_world < Base.get_world_counter()
@test_throws "an edge of it, is not" gft_ext_bad_range(gft_ext_target, 3.0)
@test gft_ext_bad_calls[] > 0
# a body that is an ordinary call, with the lookup as its edge
@test gft_ext_plain(gft_ext_target, 3.0) === 14.0
gft_ext_target(x::Float64) = gft_ext_leaf(x) - 2.0
@test gft_ext_plain(gft_ext_target, 3.0) === 13.0

# A body of ordinary calls is source: each compiler that infers it resolves the calls by
# its own rules. What the interpreter infers for the generated method through its overlay
# table is its own code of the body, and a native caller is not given it in place of the
# body, whether or not the interpreter compiled the call first.
@newinterp GFTSourceInterp
@MethodTable GFT_SOURCE_MT
Compiler.method_table(interp::GFTSourceInterp) = Compiler.OverlayMethodTable(Compiler.get_inference_world(interp), GFT_SOURCE_MT)
Compiler.codegen_cache(::GFTSourceInterp) = gft_ext_codegen
gft_source_leaf(x::Int) = x + 1
@overlay GFT_SOURCE_MT gft_source_leaf(x::Int) = x + 100
const gft_source_mode = Ref(:body)
struct GFTSourceRule end
@eval function (rule::GFTSourceRule)(x::Int)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTSourceInterp(gft_source_mode[]; world))))
end
function Compiler.generate_transformed_body(interp::GFTSourceInterp, world::UInt, method::Method, @nospecialize(genargs::Tuple))
    sig = Tuple{typeof(gft_source_leaf),Int}
    if interp.meta === :ir
        ir, edges = Compiler.get_transform_input(interp, sig)
        ir.argtypes[1] = genargs[1]
        return ir, edges
    end
    src = gft_ext_stub(world, method, (Symbol("#self#"), :x), Expr(:call, gft_source_leaf, :x))
    src.edges = Core.svec(sig, Core.methodtable)
    src.min_world = world
    return src
end
let world = Base.get_world_counter(), mi = Base.method_instance(GFTSourceRule(), (Int,); world)
    ci = Compiler.typeinf_ext_toplevel(GFTSourceInterp(; world), mi, Compiler.SOURCE_MODE_ABI)::CodeInstance
    @test ci.owner === GFTSourceInterp && ci.def === mi
    @test invoke(GFTSourceRule(), ci, 3) === 103
    @test GFTSourceRule()(3) === 4
    @test invoke(GFTSourceRule(), ci, 3) === 103
end
# IR returned for the specialization now would be a second function for that interpreter
gft_source_mode[] = :ir
@test_throws "was not published from IR" code_lowered(GFTSourceRule(), (Int,))

# A method of `generate_transformed_body` may instead return typed IR for the
# specialization, with the edges only it knows. The compiler types the statements left to
# it, optimizes the IR, and publishes it as the interpreter's code of the specialization
# with the return type and effects it finds, the edges it recorded and the declared ones;
# the body invokes that code. Code published before that is still valid is used without
# deriving it again.
@newinterp GFTIRInterp
@newinterp GFTPrivateIRInterp true
@MethodTable GFT_IR_MT
Compiler.method_table(interp::GFTIRInterp) = Compiler.OverlayMethodTable(interp.world, GFT_IR_MT)
const gft_ir_codegen = IdDict{CodeInstance,CodeInfo}()
Compiler.codegen_cache(::Union{GFTIRInterp,GFTPrivateIRInterp}) = gft_ir_codegen
const gft_ir_derivations = Ref(0)
struct GFTIRRule end
@eval function (rule::GFTIRRule)(x::Float64, y::Float64)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform((world::UInt) -> GFTIRInterp(; world))))
end
gft_ir_leaf(x::Float64) = 2x
@noinline gft_ir_callee(x::Float64) = x + 1.0
gft_ir_source(x::Float64, y::Float64) = gft_ir_leaf(x) + y
gft_ir_extra(x::Float64) = (x, gft_ir_callee(x))
function Compiler.generate_transformed_body(interp::Union{GFTIRInterp,GFTPrivateIRInterp}, world::UInt,
                                            method::Method, @nospecialize(genargs::Tuple))
    gft_ir_derivations[] += 1
    interp.meta === :notir && return (1, Core.svec())
    sig = Tuple{typeof(gft_ir_source),Float64,Float64}
    ir, edges = Compiler.get_transform_input(interp, sig)
    # the code of the source, for the arguments of the rule, with one more call applied
    # to what it returns: the type of that call is left to the compiler
    ir.argtypes[1] = genargs[1]
    interp.meta === :arity && pop!(ir.argtypes)
    idx = findfirst(stmt -> stmt isa Core.ReturnNode, ir.stmts.stmt)::Int
    call = Compiler.insert_node!(ir, Core.SSAValue(idx), Compiler.NewInstruction(
        Expr(:call, gft_ir_extra, ir[Core.SSAValue(idx)][:stmt].val), Any, Compiler.NoCallInfo(), nothing, Compiler.IR_FLAG_REFINED))
    ir[Core.SSAValue(idx)][:stmt] = Core.ReturnNode(call)
    dep = edges[1]
    interp.meta === :vector   && return ir, CodeInstance[dep]
    interp.meta === :trailing && return ir, Core.svec(dep, sig)
    interp.meta === :notedge  && return ir, Core.svec(:dep, dep)
    return ir, edges
end
gft_ir_code(world::UInt = Base.get_world_counter()) = Compiler.find_typeinf_cached_ci(GFTIRInterp(; world),
    Base.method_instance(GFTIRRule(), (Float64, Float64); world), Compiler.WorldRange(world), Compiler.SOURCE_MODE_ABI)
gft_ir_caller(x::Float64) = GFTIRRule()(x, 1.0)[2] + 0.5
# Even the first call from this interpreter gets the derived effects, not those of `invoke`.
let mi = Base.method_instance(gft_ir_caller, (Float64,))
    caller = Compiler.typeinf_ext(GFTIRInterp(), mi, Compiler.SOURCE_MODE_GET_SOURCE)
    @test caller.exctype === Union{}
    @test Compiler.is_nothrow(Compiler.ipo_effects(caller))
    # The rule inlines here, leaving only its explicitly non-inlined callee.
    @test any(isinvoke(:gft_ir_callee), gft_ir_codegen[caller].code)
end
@test GFTIRRule()(3.0, 1.0) === (7.0, 8.0)
@test gft_ir_derivations[] == 1
let ci = gft_ir_code()::CodeInstance
    @test ci.owner === GFTIRInterp
    @test ci.max_world == typemax(UInt)
    @test ci.rettype === Tuple{Float64,Float64}
    effects = Compiler.decode_effects(ci.ipo_purity_bits)
    @test Compiler.is_effect_free(effects) && Compiler.is_nothrow(effects) && Compiler.is_consistent(effects)
    @test ci.exctype === Union{}
    # the call the tool added is inlined, and the call left in it is resolved to the code
    # the interpreter has for it
    src = gft_ir_codegen[ci]
    @test all(src.code) do @nospecialize stmt
        !isexpr(stmt, :call) || Compiler.singleton_type(Compiler.argextype(stmt.args[1], src, Compiler.VarState[])) isa Union{Core.Builtin,Core.IntrinsicFunction}
    end
    @test count(src.code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] isa CodeInstance && stmt.args[1].owner === GFTIRInterp &&
            Compiler.get_ci_mi(stmt.args[1]).def === only(methods(gft_ir_callee))
    end == 1
    @test Base.return_types(GFTIRRule(), (Float64, Float64)) == Any[Tuple{Float64,Float64}]
    @test Base.return_types(gft_ir_caller, (Float64,)) == Any[Float64]
    @test Compiler.is_effect_free(Base.infer_effects(gft_ir_caller, (Float64,)))
    # Inlining the rule must leave the exact, non-inlined callee chosen by the tool.
    callee = only(stmt.args[1] for stmt in src.code if isexpr(stmt, :invoke))
    @test count(code_typed1(gft_ir_caller, (Float64,)).code) do @nospecialize stmt
        isexpr(stmt, :invoke) && stmt.args[1] === callee
    end == 1
    # a body that is generated again finds the code and invokes it
    world = Base.get_world_counter()
    method = only(methods(GFTIRRule()))
    body = Compiler.generated_function_transform_body(GFTIRInterp(; world), world, method, (GFTIRRule, Float64, Float64))
    @test body.edges == Core.svec(ci)
    @test gft_ir_derivations[] == 1
end
@test gft_ir_caller(3.0) === 8.5
@test gft_ir_derivations[] == 1
# a declared edge: the code the IR was taken from
gft_ir_leaf(x::Float64) = 3x
@test gft_ir_caller(3.0) === 11.5
@test gft_ir_derivations[] == 2
# edges recorded while typing: the method the added call resolves to, and one it calls
gft_ir_extra(x::Float64) = (x, gft_ir_callee(x) + 1.0)
@test gft_ir_caller(3.0) === 12.5
@test gft_ir_derivations[] == 3
@noinline gft_ir_callee(x::Float64) = x + 10.0
@test GFTIRRule()(3.0, 1.0) === (10.0, 21.0)
@test gft_ir_derivations[] == 4
# the IR must be that of the specialization, and its edges in the format of
# `CodeInstance.edges`
for (name, gen) in ((:gft_ir_bad_arity, (world::UInt) -> GFTIRInterp(:arity; world)),
                    (:gft_ir_bad_result, (world::UInt) -> GFTIRInterp(:notir; world)),
                    (:gft_ir_bad_vector, (world::UInt) -> GFTIRInterp(:vector; world)),
                    (:gft_ir_bad_trailing, (world::UInt) -> GFTIRInterp(:trailing; world)),
                    (:gft_ir_bad_notedge, (world::UInt) -> GFTIRInterp(:notedge; world)))
    @eval function $name(x::Float64, y::Float64)
        $(Expr(:meta, :generated_only))
        $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(gen)))
    end
end
@test_throws "takes 2 arguments" gft_ir_bad_arity(3.0, 1.0)
@test_throws "must return a `CodeInfo`" gft_ir_bad_result(3.0, 1.0)
@test_throws "must be a `SimpleVector` or a `Vector{Any}`" gft_ir_bad_vector(3.0, 1.0)
@test_throws "is a signature without a `MethodTable` or callee after it" gft_ir_bad_trailing(3.0, 1.0)
@test_throws "is not an edge" gft_ir_bad_notedge(3.0, 1.0)

# A fresh interpreter with a private cache hands the derived target to the requesting
# interpreter. Inlining can use its retained source even after the codegen cache is cleared.
const gft_private_factories = Ref(0)
function gft_private_factory(world::UInt)
    gft_private_factories[] += 1
    return GFTPrivateIRInterp(; world)
end
Compiler.cache_owner(::GFTPrivateIRInterp) = gft_private_factory
@eval function gft_private(x::Float64, y::Float64)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(world -> gft_private_factory(world))))
end
let mi = Base.method_instance(gft_private, (Float64, Float64)), interp = GFTPrivateIRInterp()
    ir, rt = Compiler.typeinf_ircode(interp, mi, nothing)
    @test rt === Tuple{Float64,Float64}
    @test any(isinvoke(:gft_ir_callee), ir.stmts.stmt)
    ci = Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_GET_SOURCE)
    @test ci.owner === gft_private_factory
    @test ir.valid_worlds == Compiler.WorldRange(ci.min_world, ci.max_world)
    @test invoke(gft_private, ci, 3.0, 1.0) === (10.0, 21.0)
    ir.stmts.stmt[1] = nothing
    @test Compiler.ci_get_source(interp, ci).code[1] !== nothing
    delete!(gft_ir_codegen, ci)
    @test Compiler.typeinf_ext(interp, mi, Compiler.SOURCE_MODE_GET_SOURCE) === ci
    @test any(isinvoke(:gft_ir_callee), Compiler.typeinf_ircode(interp, mi, nothing)[1].stmts.stmt)
    @test gft_private_factories[] == 1
    for other in (GFTIRInterp(), Compiler.NativeInterpreter())
        body, _ = Compiler.typeinf_ircode(other, mi, nothing)
        @test any(isinvoke(:gft_ir_callee), body.stmts.stmt)
        callee = only(stmt.args[1] for stmt in body.stmts.stmt if isexpr(stmt, :invoke))
        @test callee.owner === gft_private_factory
        body = Compiler.ssa_inlining_pass!(body, Compiler.InliningState(other), false)
        @test any(stmt -> isexpr(stmt, :invoke) && stmt.args[1] === callee, body.stmts.stmt)
    end
    @test gft_private_factories[] == 3
    # The runtime interpreter can cache a stub. It must not hide the target
    # from a new instance of the owning interpreter with an empty cache.
    Compiler.call_get_staged(mi, Base.get_world_counter(), true)
    fresh, _ = Compiler.typeinf_ircode(GFTPrivateIRInterp(), mi, nothing)
    @test any(isinvoke(:gft_ir_callee), fresh.stmts.stmt)
end

# An overlay invalidates the lookup of the input even though its native code is
# still valid. The old lookup bounds the copy, without changing that code.
const gft_ir_before_overlay = Base.get_world_counter()
@test gft_ir_caller(3.0) === 21.5
@overlay GFT_IR_MT gft_ir_source(x::Float64, y::Float64) = 4x + y
@test gft_ir_caller(3.0) === 24.5
@test Base.invoke_in_world(gft_ir_before_overlay, gft_ir_caller, 3.0) === 21.5
let interp = GFTIRInterp(; world=gft_ir_before_overlay), sig = Tuple{typeof(gft_ir_source),Float64,Float64}
    ir, edges = Compiler.get_transform_input(interp, sig)
    @test gft_ir_before_overlay in ir.valid_worlds
    @test ir.valid_worlds.max_world < Base.get_world_counter() <= edges[1].max_world
    ir.stmts.stmt[1] = nothing
    @test Compiler.ci_get_source(interp, edges[1]).code[1] !== nothing
    @test_throws "no unique method" Compiler.get_transform_input(interp, Tuple{typeof(gft_ir_source),Int})
end

# A statement the method puts in the place of another and flags for typing gets the
# effects its typing finds, not the flags of the statement it replaced.
@newinterp GFTStaleInterp
Compiler.codegen_cache(::GFTStaleInterp) = gft_ir_codegen
@noinline gft_stale_good(x::Int) = x + 1
gft_stale_source(x::Int) = gft_stale_good(x)
@noinline gft_stale_throw(x::Int) = x > 0 ? error("boom") : x
struct GFTStaleRule end
@eval function (rule::GFTStaleRule)(x::Int)
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(world -> GFTStaleInterp(; world))))
end
function Compiler.generate_transformed_body(interp::GFTStaleInterp, world::UInt, method::Method, @nospecialize(genargs::Tuple))
    ir, edges = Compiler.get_transform_input(interp, Tuple{typeof(gft_stale_source),Int})
    ir.argtypes[1] = genargs[1]
    i = findfirst(stmt -> isexpr(stmt, :invoke), ir.stmts.stmt)::Int
    ir.stmts.stmt[i] = Expr(:call, gft_stale_throw, Core.Argument(2))
    ir.stmts.type[i] = Any
    ir.stmts.info[i] = Compiler.NoCallInfo()
    ir.stmts.flag[i] |= Compiler.IR_FLAG_REFINED
    return ir, edges
end
@test_throws "boom" GFTStaleRule()(1)
let world = Base.get_world_counter(), mi = Base.method_instance(GFTStaleRule(), (Int,); world)
    ci = Compiler.find_typeinf_cached_ci(GFTStaleInterp(; world), mi, Compiler.WorldRange(world), Compiler.SOURCE_MODE_ABI)::CodeInstance
    @test !Compiler.is_nothrow(Compiler.decode_effects(ci.ipo_purity_bits))
    @test ci.exctype !== Union{}
end

# Callers can optimize the published rule, but must never substitute native dispatch
# for the overlay, even when folding a call or inlining around a non-inlined call.
@newinterp GFTOptInterp
Compiler.method_table(interp::GFTOptInterp) = Compiler.OverlayMethodTable(interp.world, GFT_IR_MT)
Compiler.codegen_cache(::GFTOptInterp) = gft_ir_codegen
struct GFTOptRule{F} end
@eval function (rule::GFTOptRule{F})(x, flag) where F
    $(Expr(:meta, :generated_only))
    $(Expr(:meta, :generated, Core.GeneratedFunctionTransform(world -> GFTOptInterp(; world))))
end
function Compiler.generate_transformed_body(interp::GFTOptInterp, world::UInt, method::Method, @nospecialize(args::Tuple))
    F, R, X, B = args
    ir, edges = Compiler.get_transform_input(interp, Tuple{F,X,B})
    ir.argtypes[1] = R
    return ir, edges
end
gft_opt_leaf(x::Int) = x * x
@overlay GFT_IR_MT gft_opt_leaf(x::Int) = x + x
gft_opt_small(x, flag) = flag ? gft_opt_leaf(x) : nothing
gft_opt_ref(x, _) = Ref(gft_opt_leaf(x))
@noinline gft_opt_step(x::Int) = x + 1
gft_opt_big(x, _) = gft_opt_step(gft_opt_step(gft_opt_step(gft_opt_step(
    gft_opt_step(gft_opt_step(gft_opt_step(gft_opt_leaf(x))))))))
function gft_opt_loop(x, flag)
    while flag
        x += 1
    end
    return x
end
@noinline gft_opt_spin(x, flag) = gft_opt_loop(x, flag)
gft_opt_outer(x, flag) = gft_opt_spin(x, flag)
gft_opt_pick(x) = GFTOptRule{typeof(gft_opt_small)}()(x, true)
gft_opt_const() = gft_opt_pick(3)
gft_opt_read(x) = GFTOptRule{typeof(gft_opt_ref)}()(x, false)[]
gft_opt_dead(x, flag) = (GFTOptRule{typeof(gft_opt_big)}()(x, flag); x)
gft_opt_fold() = GFTOptRule{typeof(gft_opt_big)}()(3, false)
mutable struct GFTOptBox; x::Int; end
gft_opt_keep(a::Int, b::Int) = a + b
gft_opt_keep(a::Int, b::Float64) = a
gft_opt_modify(box, flag) = Core.modifyfield!(box, :x, gft_opt_keep, flag ? 3 : 3.0)
gft_opt_modify_caller(box::GFTOptBox, flag::Bool) = GFTOptRule{typeof(gft_opt_modify)}()(box, flag)
@testset "Optimization through a GFT rule" begin
    for interp in (Compiler.NativeInterpreter(), GFTOptInterp(), GFTPrivateIRInterp())
        @test only(code_typed(gft_opt_pick, (Int,); interp, optimize=false))[2] === Int
        @test !any(stmt -> isexpr(stmt, :invoke), get_code(gft_opt_pick, (Int,); interp))
        @test fully_eliminated(gft_opt_const, (); interp, retval=6)
        @test Compiler.is_foldable_nothrow(Base.infer_effects(gft_opt_read, (Int,); interp))
        @test !any(stmt -> isnew(stmt) || isexpr(stmt, :invoke), get_code(gft_opt_read, (Int,); interp))
        @test fully_eliminated(gft_opt_dead, (Int, Bool); interp)
        # The large rule needs concrete evaluation, which only the native compiler makes
        # of a call of the generated method.
        if interp isa Compiler.NativeInterpreter
            @test fully_eliminated(gft_opt_fold, (); interp, retval=13)
        end
        for f in (gft_opt_loop, gft_opt_outer)
            @test !Compiler.is_terminates(Base.infer_effects(GFTOptRule{typeof(f)}(), (Int, Bool); interp))
        end
        # `modifyfield!` is left to call a function that inference did not resolve. Inlined
        # into this caller, a later pass would resolve it by the caller's rules.
        if !(interp isa GFTOptInterp)
            @test any(stmt -> isexpr(stmt, :invoke), get_code(gft_opt_modify_caller, (GFTOptBox, Bool); interp))
        end
    end
    @test gft_opt_const() === gft_opt_read(3) === 6
    @test gft_opt_fold() === 13
    @test gft_opt_leaf(3) === 9
end
# Folding away the rule must still record the dependencies of the overlay.
const gft_opt_world = Base.get_world_counter()
@overlay GFT_IR_MT gft_opt_leaf(x::Int) = x - 1
@test gft_opt_const() === 2
@test gft_opt_fold() === 9
@test Base.invoke_in_world(gft_opt_world, gft_opt_fold) === 13
