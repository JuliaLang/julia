# This file is a part of Julia. License is MIT: https://julialang.org/license

# Check that methods added by packages do not invalidate the compiler.
#
# `invalidation.jl` runs this in a new process. Inference records no dependency on a call that
# matches too many methods, so interpreters defined by other tests could hide a problem.

include("setup_Compiler.jl")

using Test
using .Compiler: AbstractInterpreter, ArgInfo, InferenceState, InferIterate2Arg,
    IRInterpretationState, NativeInterpreter, StmtInfo, VarState

# An interpreter that is already loaded, so that the hooks have more than one method
struct LoadedInterpreter <: AbstractInterpreter
    native::NativeInterpreter
end
Compiler.InferenceParams(interp::LoadedInterpreter) = Compiler.InferenceParams(interp.native)
Compiler.OptimizationParams(interp::LoadedInterpreter) = Compiler.OptimizationParams(interp.native)
Compiler.get_inference_world(interp::LoadedInterpreter) = Compiler.get_inference_world(interp.native)
Compiler.get_inference_cache(interp::LoadedInterpreter) = Compiler.get_inference_cache(interp.native)
Compiler.cache_owner(::LoadedInterpreter) = :LoadedInterpreter

function infer(@nospecialize(sig::Type))
    match = only(Base._methods_by_ftype(sig, -1, Base.get_world_counter()))
    return Compiler.typeinf_ext_toplevel(NativeInterpreter(), Compiler.specialize_method(match),
                                         Compiler.SOURCE_MODE_NOT_REQUIRED)
end
isvalid(ci) = ci.max_world == typemax(UInt)

const VarTypes = Union{Nothing, Vector{VarState}}
call_sigs(Interp, State) = Any[
    Tuple{typeof(Compiler.abstract_call_gf_by_type), Interp, Any, ArgInfo, StmtInfo, Any, VarTypes, State, Int},
    Tuple{typeof(Compiler.abstract_apply), Interp, Vector{Any}, StmtInfo, VarTypes, State},
    Tuple{InferIterate2Arg, Interp, State}]

const native_cis = map(infer, Any[
    call_sigs(NativeInterpreter, InferenceState{NativeInterpreter});
    call_sigs(NativeInterpreter, IRInterpretationState{NativeInterpreter});
    Tuple{typeof(Compiler.typeinf_ext_toplevel), Vector{Any}, Vector{UInt}, Bool, Bool}])
const external_cis = map(infer, call_sigs(LoadedInterpreter, InferenceState{LoadedInterpreter}))
const abstract_cis = map(infer, call_sigs(AbstractInterpreter, IRInterpretationState{NativeInterpreter}))

# This does depend on the methods of a hook, to check that invalidations are detected
call_hook(interp::AbstractInterpreter) = Compiler.cache_owner(interp)
const control_ci = infer(Tuple{typeof(call_hook), AbstractInterpreter})

@testset "extending functions of Base" begin
    struct Extended end
    struct ExtendedReal <: Real end
    @test all(isvalid, [native_cis; external_cis; abstract_cis])
    @eval Base.isready(::Extended) = true
    @eval Base.:(:)(::Int, ::Extended) = 1:0
    @eval Base.:(>)(::ExtendedReal, ::Integer) = true
    @eval Base.:(>)(::Integer, ::ExtendedReal) = true
    @eval Base.:(>=)(::Int, ::ExtendedReal) = true
    @eval Base.:(<=)(::Int, ::ExtendedReal) = true
    @test all(isvalid, [native_cis; external_cis; abstract_cis])
end

@testset "defining an `AbstractInterpreter`" begin
    struct NewInterpreter <: AbstractInterpreter end
    @test isvalid(control_ci)
    @eval Compiler.cache_owner(::NewInterpreter) = :NewInterpreter
    @test !isvalid(control_ci)
    @test all(isvalid, [native_cis; external_cis])
    @eval Compiler.get_inference_world(::NewInterpreter) = Base.get_world_counter()
    @eval Compiler.method_table(::NewInterpreter) = error()
    @test all(isvalid, [native_cis; external_cis])
end
