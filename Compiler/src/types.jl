# This file is a part of Julia. License is MIT: https://julialang.org/license

const WorkThunk = Any
# #@eval struct WorkThunk
#    thunk::Core.OpaqueClosure{Tuple{Vector{Tasks}}, Bool}
#    WorkThunk(work) = new($(Expr(:opaque_closure, :(Tuple{Vector{Tasks}}), :Bool, :Bool, :((tasks) -> work(tasks))))) # @opaque Vector{Tasks}->Bool (tasks)->work(tasks)
# end
# (p::WorkThunk)() = p.thunk()

# This corresponds to the type of `CodeInfo`'s `inlining_cost` field
const InlineCostType = UInt16
const MAX_INLINE_COST = typemax(InlineCostType)
const MIN_INLINE_COST = InlineCostType(10)
const MaybeCompressed = Union{CodeInfo, String}

"""
    AbstractInterpreter

An abstract base class that allows multiple dispatch to determine the method of
executing Julia code. The native Julia-LLVM pipeline is enabled by using the
`NativeInterpreter` concrete instantiation of this abstract class, others can be
swapped in as long as they follow the `AbstractInterpreter` API.

If `interp::NewInterpreter` is an `AbstractInterpreter`, it is expected to provide at least
the following methods to satisfy the `AbstractInterpreter` API requirement:
- `InferenceParams(interp::NewInterpreter)` - return an `InferenceParams` instance
- `OptimizationParams(interp::NewInterpreter)` - return an `OptimizationParams` instance
- `get_inference_world(interp::NewInterpreter)` - return the world age for this interpreter
- `get_inference_cache(interp::NewInterpreter)` - return the local inference cache
- `cache_owner(interp::NewInterpreter)` - return the owner of any new cache entries

If `CodeInstance`s compiled using `interp::NewInterpreter` are meant to be executed with `invoke`,
a method `codegen_cache(interp::NewInterpreter) -> IdDict{CodeInstance, CodeInfo}` must be defined,
and inference must be triggered via `typeinf_ext_toplevel` with source mode `SOURCE_MODE_ABI`.
"""
abstract type AbstractInterpreter end

abstract type AbstractLattice end

struct InvalidIRError <: Exception end

struct ArgInfo
    fargs::Union{Nothing,Vector{Any}}
    argtypes::Vector{Any}
end

struct StmtInfo
    """
    If `used` is false, we know that the return value is statically unused and
    need thus not be computed.
    """
    used::Bool
    saw_latestworld::Bool
end

struct SpecInfo
    nargs::Int
    isva::Bool
    propagate_inbounds::Bool
    method_for_inference_limit_heuristics::Union{Nothing,Method}
end
SpecInfo(src::CodeInfo) = SpecInfo(
    Int(src.nargs), src.isva,
    src.propagate_inbounds,
    src.method_for_inference_limit_heuristics::Union{Nothing,Method})

"""
    v::VarState

A special wrapper that represents a local variable of a method being analyzed.
This does not participate in the native type system nor the inference lattice, and it thus
should be always unwrapped to `v.typ` when performing any type or lattice operations on it.

`v.undef` represents undefined-ness of this local variable. If `true`, it means that the
variable _may_ be undefined at runtime, otherwise it is guaranteed to be defined.
If `v.typ === Bottom` it means that the variable is strictly undefined.

`v.ssadef` represents the "reaching definition" for the variable.
If zero, then the value comes from an argument.
If negative, this refers to a "virtual ϕ-block" preceding the given index,
that would have been inserted as the value of this slot in a truly SSA-form IR.
If a slot has the same `ssadef` at two different program points,
the slot contents are guaranteed to share identity (`x₀ === x₁`).
"""
struct VarState
    typ
    ssadef::Int
    undef::Bool
    VarState(@nospecialize(typ), ssadef::Int, undef::Bool) = new(typ, ssadef, undef)
end

struct AnalysisResults
    result
    next::AnalysisResults
    AnalysisResults(@nospecialize(result), next::AnalysisResults) = new(result, next)
    AnalysisResults(@nospecialize(result)) = new(result)
    # NullAnalysisResults() = new(nothing)
    # global const NULL_ANALYSIS_RESULTS = NullAnalysisResults()
end
const NULL_ANALYSIS_RESULTS = AnalysisResults(nothing)

# Abstract type for completed call inference results that can be stored in CallInfo
abstract type InferredCallResult end

"""
    result::InferenceResult

A type that represents the result of running type inference on a chunk of code.
There are two constructor available:
- `InferenceResult(mi::MethodInstance, [𝕃::AbstractLattice])` for regular inference,
  without extended lattice information included in `result.argtypes`.
- `InferenceResult(mi::MethodInstance, argtypes::Vector{Any}, overridden_by_const::BitVector)`
  for constant inference, with extended lattice information included in `result.argtypes`.
"""
mutable struct InferenceResult
    #=== constant fields ===#
    const linfo::MethodInstance
    const argtypes::Vector{Any}
    const overridden_by_const::Union{Nothing,BitVector}

    #=== mutable fields ===#
    result                            # extended lattice element if inferred, nothing otherwise
    exc_result                        # like `result`, but for the thrown value
    src                               # ::Union{CodeInfo, IRCode, OptimizationState} if inferred copy is available, nothing otherwise
    valid_worlds::WorldRange          # if inference and optimization is finished
    ipo_effects::Effects              # if inference is finished
    effects::Effects                  # if optimization is finished
    analysis_results::AnalysisResults # AnalysisResults with e.g. result::ArgEscapeCache if optimized, otherwise NULL_ANALYSIS_RESULTS
    cache_world::UInt                 # exact inference world for session-local reuse, or zero
    tombstone::Bool
    replacement_ci::Union{Nothing,CodeInstance} # global publication winner selected before optimizer exposure

    #=== uninitialized fields ===#
    ci::CodeInstance                  # CodeInstance that will contain the result in full
    function InferenceResult(mi::MethodInstance, argtypes::Vector{Any}, overridden_by_const::Union{Nothing,BitVector})
        result = exc_result = src = nothing
        valid_worlds = WorldRange()
        ipo_effects = effects = Effects()
        analysis_results = NULL_ANALYSIS_RESULTS
        return new(mi, argtypes, overridden_by_const, result, exc_result, src,
            valid_worlds, ipo_effects, effects, analysis_results, zero(UInt),
            false, nothing)
    end
end

"""
    LocalInferenceProof

A dependency certificate for inference work that is not represented by a published
[`CodeInstance`](@ref). `edges` is an internal forward-edge stream whose entries may
include other `LocalInferenceProof`s. Keeping those references as a shared graph avoids
repeatedly copying the transitive dependency closure; the graph is flattened only when a
result is published as a `CodeInstance`. The type is mutable only to give each proof a
stable identity; both fields are immutable.
"""
mutable struct LocalInferenceProof
    const valid_worlds::WorldRange
    const edges::SimpleVector
    function LocalInferenceProof(valid_worlds::WorldRange, edges::SimpleVector)
        # Local proofs are not registered with the global invalidation machinery.
        # Inference states cap their range at the current world counter, and exact-world
        # local-cache reuse relies on that cap to keep an unregistered proof from
        # claiming validity in a future world.
        @assert first(valid_worlds) <= last(valid_worlds) <= get_world_counter()
        for edge in edges
            edge_worlds = if edge isa LocalInferenceProof
                edge.valid_worlds
            elseif edge isa CodeInstance && edge.min_world <= edge.max_world
                # Skip a provisional CI (`min_world > max_world`); an SCC fills it
                # before any proof containing it can escape.
                WorldRange(edge.min_world, edge.max_world)
            else
                continue
            end
            @assert (first(edge_worlds) <= first(valid_worlds) &&
                last(valid_worlds) <= last(edge_worlds))
        end
        return new(valid_worlds, edges)
    end
end

const InferenceProof = Union{CodeInstance,LocalInferenceProof}

proof_worlds(proof::CodeInstance) = WorldRange(proof.min_world, proof.max_world)
proof_worlds(proof::LocalInferenceProof) = proof.valid_worlds

"""
    LocalInferenceResult

The completed, reusable view of an [`InferenceResult`](@ref). `result` owns the inferred
source and facts, while `proof` certifies them. The executable edge for a particular call
is deliberately stored separately in its `CallInfo`.
"""
struct LocalInferenceResult <: InferredCallResult
    result::InferenceResult
    proof::InferenceProof
    function LocalInferenceResult(result::InferenceResult, proof::InferenceProof, world::UInt)
        @assert result.result !== nothing "cannot complete an unfinished InferenceResult"
        @assert !result.tombstone "cannot complete a tombstoned InferenceResult"
        @assert world in proof_worlds(proof) "inference proof does not cover its cache world"
        @assert iszero(result.cache_world) || result.cache_world == world
        result.cache_world = world
        if proof isa CodeInstance
            @assert proof.def === result.linfo "CodeInstance proof does not match InferenceResult"
        else
            @assert first(proof.valid_worlds) <= last(proof.valid_worlds)
        end
        return new(result, proof)
    end
end

inference_proof(result::LocalInferenceResult) = result.proof

"""
    LimitedInferenceResult

A completed [`InferenceResult`](@ref) of a call whose accuracy was limited by the recursion
heuristic, i.e. a tombstoned one, together with the `proof` of its dependencies. Its facts
depend on the inference context of the call, so it is never cached. Instead, the calling
frame keeps it while that frame is being inferred, and later calls made by that frame
reuse it instead of inferring it again.
"""
struct LimitedInferenceResult
    result::InferenceResult
    proof::LocalInferenceProof
    function LimitedInferenceResult(result::InferenceResult, proof::LocalInferenceProof)
        @assert result.tombstone "a limited result must be tombstoned"
        return new(result, proof)
    end
end

const InferenceCacheEntry = Union{InferenceResult,LocalInferenceResult}
function InferenceResult(mi::MethodInstance, 𝕃::AbstractLattice=fallback_lattice)
    argtypes = matching_cache_argtypes(𝕃, mi)
    return InferenceResult(mi, argtypes, #=overridden_by_const=#nothing)
end

function stack_analysis_result!(inf_result::InferenceResult, @nospecialize(result))
    return inf_result.analysis_results = AnalysisResults(result, inf_result.analysis_results)
end

"""
    FastMathUnused()

Analysis result of a CodeInstance compiled for fast-math flags inherited from the caller
(see `fastmath_interp`) whose optimized code does not depend on the flags. Non-inlined calls
to it use the code without the flags instead, to avoid compiling the same code twice.
"""
struct FastMathUnused end

"""
    FastMathQueried()

Analysis result recorded while inferring code whose `Core._fastmath_flags()` calls returned
nonzero flags, so that its code depends on the flags even without floating-point operations
using them.
"""
struct FastMathQueried end

is_fastmath_unused(ci::CodeInstance) =
    traverse_analysis_results(@nospecialize(r) -> r isa FastMathUnused ? true : nothing, ci) === true

function traverse_analysis_results(callback, (;analysis_results)::Union{InferenceResult,CodeInstance})
    analysis_results isa AnalysisResults || return nothing
    while isdefined(analysis_results, :next)
        if (result = callback(analysis_results.result)) !== nothing
            return result
        end
        analysis_results = analysis_results.next
    end
    return nothing
end

"""
    InferenceCache

A cache for local inference work that maintains an index for fast lookups by
`MethodInstance`. Successful entries are stored as [`LocalInferenceResult`](@ref), while
raw `InferenceResult` entries are retained only as internal unresolved-cycle or tombstone
markers for constant propagation. Entries are reused only at their exact `cache_world`;
their static world range is not itself registered for invalidation while they remain local.
"""
struct InferenceCache
    results::Vector{InferenceCacheEntry}
    # Index from MethodInstance to indices in `results` where linfo === mi
    index::IdDict{MethodInstance, Vector{Int}}
end

InferenceCache() = InferenceCache(Vector{InferenceCacheEntry}(), IdDict{MethodInstance, Vector{Int}}())

function Base.push!(cache::InferenceCache, entry::InferenceCacheEntry)
    if entry isa InferenceResult
        @assert (entry.result === nothing || entry.tombstone) "completed InferenceResult must be wrapped before caching"
    end
    push!(cache.results, entry)
    result = entry isa LocalInferenceResult ? entry.result : entry
    mi = result.linfo
    idx = length(cache.results)
    if haskey(cache.index, mi)
        push!(cache.index[mi], idx)
    else
        cache.index[mi] = Int[idx]
    end
    return cache
end

Base.length(cache::InferenceCache) = length(cache.results)
Base.isempty(cache::InferenceCache) = isempty(cache.results)

Base.iterate(cache::InferenceCache) = iterate(cache.results)
Base.iterate(cache::InferenceCache, state) = iterate(cache.results, state)
Base.eltype(::Type{InferenceCache}) = InferenceCacheEntry
Base.getindex(cache::InferenceCache, i::Int) = cache.results[i]

# Get indices for a specific MethodInstance (returns empty vector if not found)
function get_indices(cache::InferenceCache, mi::MethodInstance)
    return get(cache.index, mi, Int[])
end

"""
    inf_params::InferenceParams

Parameters that control abstract interpretation-based type inference operation.

---
- `inf_params.max_methods::Int = 3`\\
  Type inference gives up analysis on a call when there are more than `max_methods` matching
  methods. This trades off between compiler latency and generated code performance.
  Typically, considering many methods means spending _lots_ of time obtaining poor type
  information, so this option should be kept low. [`Base.Experimental.@max_methods`](@ref)
  can have a more fine-grained control on this configuration with per-module or per-method
  annotation basis.
---
- `inf_params.max_union_splitting::Int = 4`\\
  Specifies the maximum cost of splitting the union-typed arguments of a call before computing
  the set of matching methods or conditional types. The cost is the product of the numbers of
  members of those unions, with the largest union counted as having 2 members. So a call with
  a single union argument costs 2 however many members it has, and a call with a 3-member and
  a 2-member union argument costs 4 although it splits into 6 signatures.
---
- `inf_params.max_apply_union_enum::Int = 8`\\
  Specifies the maximum number of union-tuples to swap or expand when inferring a call to
  `Core._apply_iterate`.
---
- `inf_params.max_tuple_splat::Int = 32`\\
  When attempting to infer a call to `Core._apply_iterate`, abort the analysis if the tuple
  contains more than this many elements.
---
- `inf_params.tuple_complexity_limit_depth::Int = 3`\\
  Specifies the maximum depth of large tuple type that can appear as specialized method
  signature when inferring a recursive call graph.
---
- `inf_params.ipo_constant_propagation::Bool = true`\\
  If `false`, disables analysis with extended lattice information, i.e. disables any of
  the concrete evaluation, semi-concrete interpretation and constant propagation entirely.
  [`Base.@constprop :none`](@ref Base.@constprop) can have a more fine-grained control on
  this configuration with per-method annotation basis.
---
- `inf_params.aggressive_constant_propagation::Bool = false`\\
  If `true`, forces constant propagation on any methods when any extended lattice
  information available. [`Base.@constprop :aggressive`](@ref Base.@constprop) can have a
  more fine-grained control on this configuration with per-method annotation basis.
---
- `inf_params.assume_bindings_static::Bool = false`\\
  If `true`, assumes that no new bindings will be added, i.e. a non-existing binding at
  inference time can be assumed to always not exist at runtime (and thus e.g. any access to
  it will `throw`). Defaults to `false` since this assumption does not hold in Julia's
  semantics for native code execution.
---
- `inf_params.force_enable_inference::Bool = false`\\
  If `true`, inference will be performed on functions regardless of whether it was disabled
  at the module level via `Base.Experimental.@compiler_options`.
---
"""
struct InferenceParams
    max_methods::Int
    max_union_splitting::Int
    max_apply_union_enum::Int
    max_tuple_splat::Int
    tuple_complexity_limit_depth::Int
    ipo_constant_propagation::Bool
    aggressive_constant_propagation::Bool
    assume_bindings_static::Bool
    ignore_recursion_hardlimit::Bool
    force_enable_inference::Bool
    cache_owner::Any
    fastmath_flags::UInt32 # fast-math flags inherited from the caller, see `fastmath_interp`

    function InferenceParams(
        max_methods::Int,
        max_union_splitting::Int,
        max_apply_union_enum::Int,
        max_tuple_splat::Int,
        tuple_complexity_limit_depth::Int,
        ipo_constant_propagation::Bool,
        aggressive_constant_propagation::Bool,
        assume_bindings_static::Bool,
        ignore_recursion_hardlimit::Bool,
        force_enable_inference::Bool,
        @nospecialize(cache_owner),
        fastmath_flags::UInt32 = UInt32(0),
    )
        return new(
            max_methods,
            max_union_splitting,
            max_apply_union_enum,
            max_tuple_splat,
            tuple_complexity_limit_depth,
            ipo_constant_propagation,
            aggressive_constant_propagation,
            assume_bindings_static,
            ignore_recursion_hardlimit,
            force_enable_inference,
            cache_owner,
            fastmath_flags,
        )
    end
end
function InferenceParams(
    params::InferenceParams = InferenceParams( # default constructor
        #=max_methods::Int=# BuildSettings.MAX_METHODS,
        #=max_union_splitting::Int=# 4,
        #=max_apply_union_enum::Int=# 8,
        #=max_tuple_splat::Int=# 32,
        #=tuple_complexity_limit_depth::Int=# 3,
        #=ipo_constant_propagation::Bool=# true,
        #=aggressive_constant_propagation::Bool=# false,
        #=assume_bindings_static::Bool=# false,
        #=ignore_recursion_hardlimit::Bool=# false,
        #=force_enable_inference::Bool=# false,
        #=cache_owner=# nothing
    );
    max_methods::Int = params.max_methods,
    max_union_splitting::Int = params.max_union_splitting,
    max_apply_union_enum::Int = params.max_apply_union_enum,
    max_tuple_splat::Int = params.max_tuple_splat,
    tuple_complexity_limit_depth::Int = params.tuple_complexity_limit_depth,
    ipo_constant_propagation::Bool = params.ipo_constant_propagation,
    aggressive_constant_propagation::Bool = params.aggressive_constant_propagation,
    assume_bindings_static::Bool = params.assume_bindings_static,
    ignore_recursion_hardlimit::Bool = params.ignore_recursion_hardlimit,
    force_enable_inference::Bool = params.force_enable_inference,
    cache_owner = params.cache_owner,
    fastmath_flags::UInt32 = params.fastmath_flags,
)
    return InferenceParams(
        max_methods,
        max_union_splitting,
        max_apply_union_enum,
        max_tuple_splat,
        tuple_complexity_limit_depth,
        ipo_constant_propagation,
        aggressive_constant_propagation,
        assume_bindings_static,
        ignore_recursion_hardlimit,
        force_enable_inference,
        cache_owner,
        fastmath_flags,
    )
end

"""
    opt_params::OptimizationParams

Parameters that control optimizer operation.

---
- `opt_params.inlining::Bool = inlining_enabled()`\\
  Controls whether or not inlining is enabled.
---
- `opt_params.inline_cost_threshold::Int = 100`\\
  Specifies the number of CPU cycles beyond which it's not worth inlining.
---
- `opt_params.inline_nonleaf_penalty::Int = 1000`\\
  Specifies the penalty cost for a dynamic dispatch.
---
- `opt_params.inline_tupleret_bonus::Int = 250`\\
  Specifies the extra inlining willingness for a method specialization with non-concrete
  tuple return types (in hopes of splitting it up). `opt_params.inline_tupleret_bonus` will
  be added to `opt_params.inline_cost_threshold` when making inlining decision.
---
- `opt_params.max_tuple_splat::Int = 32`\\
  When attempting to inline `Core._apply_iterate`, abort the optimization if the tuple
  contains more than this many elements.
---
- `opt_params.compilesig_invokes::Bool = true`\\
  If `true`, gives the inliner license to change which `MethodInstance` to invoke when
  generating `:invoke` expression based on the [`@nospecialize`](@ref) annotation,
  in order to avoid over-specialization.
---
- `opt_params.assume_fatal_throw::Bool = false`\\
  If `true`, gives the optimizer license to assume that any `throw` is fatal and thus the
  state after a `throw` is not externally observable. In particular, this gives the
  optimizer license to move side effects (that are proven not observed within a particular
  code path) across a throwing call. Defaults to `false`.
---
- `opt_params.preserve_local_sources::Bool = false`\\
  If `true`, the inliner is restricted from modifying locally-cached sources that are
  retained in `CallInfo` objects and always makes their copies before inlining them into
  caller context. Defaults to `false`.
---
"""
struct OptimizationParams
    inlining::Bool
    inline_cost_threshold::Int
    inline_nonleaf_penalty::Int
    inline_tupleret_bonus::Int
    max_tuple_splat::Int
    compilesig_invokes::Bool
    assume_fatal_throw::Bool
    preserve_local_sources::Bool

    function OptimizationParams(
        inlining::Bool,
        inline_cost_threshold::Int,
        inline_nonleaf_penalty::Int,
        inline_tupleret_bonus::Int,
        max_tuple_splat::Int,
        compilesig_invokes::Bool,
        assume_fatal_throw::Bool,
        preserve_local_sources::Bool)
        return new(
            inlining,
            inline_cost_threshold,
            inline_nonleaf_penalty,
            inline_tupleret_bonus,
            max_tuple_splat,
            compilesig_invokes,
            assume_fatal_throw,
            preserve_local_sources)
    end
end
function OptimizationParams(
    params::OptimizationParams = OptimizationParams(
        #=inlining::Bool=# inlining_enabled(),
        #=inline_cost_threshold::Int=# 100,
        #=inline_nonleaf_penalty::Int=# 1000,
        #=inline_tupleret_bonus::Int=# 250,
        #=max_tuple_splat::Int=# 32,
        #=compilesig_invokes::Bool=# true,
        #=assume_fatal_throw::Bool=# false,
        #=preserve_local_sources::Bool=# false);
    inlining::Bool = params.inlining,
    inline_cost_threshold::Int = params.inline_cost_threshold,
    inline_nonleaf_penalty::Int = params.inline_nonleaf_penalty,
    inline_tupleret_bonus::Int = params.inline_tupleret_bonus,
    max_tuple_splat::Int = params.max_tuple_splat,
    compilesig_invokes::Bool = params.compilesig_invokes,
    assume_fatal_throw::Bool = params.assume_fatal_throw,
    preserve_local_sources::Bool = params.preserve_local_sources)
    return OptimizationParams(
        inlining,
        inline_cost_threshold,
        inline_nonleaf_penalty,
        inline_tupleret_bonus,
        max_tuple_splat,
        compilesig_invokes,
        assume_fatal_throw,
        preserve_local_sources)
end

"""
    NativeInterpreter <: AbstractInterpreter

This represents Julia's native type inference algorithm and the Julia-LLVM codegen backend.
"""
struct NativeInterpreter <: AbstractInterpreter
    # The world age we're working inside of
    world::UInt

    # method table to lookup for during inference on this world age
    method_table::CachedMethodTable{InternalMethodTable}

    # Cache of inference results for this particular interpreter
    inf_cache::InferenceCache
    codegen::IdDict{CodeInstance,CodeInfo}

    # Parameters for inference and optimization
    inf_params::InferenceParams
    opt_params::OptimizationParams
end

function NativeInterpreter(world::UInt = get_world_counter();
                           inf_params::InferenceParams = InferenceParams(),
                           opt_params::OptimizationParams = OptimizationParams(),
                           codegen::IdDict{CodeInstance,CodeInfo} = IdDict{CodeInstance,CodeInfo}())
    curr_max_world = get_world_counter()
    # Sometimes the caller is lazy and passes typemax(UInt).
    # we cap it to the current world age for correctness
    if world == typemax(UInt)
        world = curr_max_world
    end
    # If they didn't pass typemax(UInt) but passed something more subtly
    # incorrect, fail out loudly.
    @assert world <= curr_max_world
    method_table = CachedMethodTable(InternalMethodTable(world))
    inf_cache = InferenceCache() # Initially empty cache
    return NativeInterpreter(world, method_table, inf_cache, codegen, inf_params, opt_params)
end

# Quickly and easily satisfy the AbstractInterpreter API contract
InferenceParams(interp::NativeInterpreter) = interp.inf_params
OptimizationParams(interp::NativeInterpreter) = interp.opt_params
get_inference_world(interp::NativeInterpreter) = interp.world
get_inference_cache(interp::NativeInterpreter) = interp.inf_cache
cache_owner(interp::NativeInterpreter) = interp.inf_params.cache_owner

fastmath_flags(interp::NativeInterpreter) = interp.inf_params.fastmath_flags

function fastmath_interp(interp::NativeInterpreter, flags::UInt32)
    flags == fastmath_flags(interp) && return interp
    # The local inference cache is not shared since its entries are not keyed by the flags.
    # The codegen cache is shared so that the code is available to the JIT.
    return NativeInterpreter(interp.world, interp.method_table, InferenceCache(), interp.codegen,
                             InferenceParams(interp.inf_params; fastmath_flags=flags),
                             interp.opt_params)
end

# Fast-math flags inherited from the caller
#
# Code compiled for a caller's fast-math flags (`@fastmath flags expr` regions, see
# `IR_FLAG_FASTMATH_SHIFT`) is cached in separate CodeInstances, identified by `ci.fpflags`
# in addition to `ci.def` and `ci.owner`. Only methods marked with `Base.@inherit_fastmath`
# (`method.fastmath != 0`) get such versions, so that only code that opted in is specialized.
# Only CodeInstances with `fpflags == 0` are used by dispatch.

const METHOD_FASTMATH_INHERIT = 0x01 # sync with JL_METHOD_FASTMATH_INHERIT

"""
    fastmath_flags(interp::AbstractInterpreter) -> UInt32

The fast-math flags that the code inferred by `interp` inherits from its caller.
Interpreters that support this also implement [`fastmath_interp`](@ref).
"""
fastmath_flags(interp::AbstractInterpreter) = UInt32(0)

# The flags a CodeInstance was compiled for
ci_fastmath_flags(ci::CodeInstance) = UInt32(ci.fpflags)

"""
    fastmath_interp(interp::AbstractInterpreter, flags::UInt32) -> AbstractInterpreter

Return the interpreter to infer code that inherits the fast-math flags `flags` from its
caller (`flags == 0` for code that does not inherit any), i.e. with
`fastmath_flags(interp′) == flags` and the same cache owner. Interpreters that do not
support this keep using `interp`, i.e. drop the flags, which is always valid.
"""
fastmath_interp(interp::AbstractInterpreter, flags::UInt32) = interp

engine_reserve(interp::AbstractInterpreter, mi::MethodInstance) =
    engine_reserve(mi, cache_owner(interp), fastmath_flags(interp))
engine_reserve(mi::MethodInstance, @nospecialize(owner), fpflags::UInt32=UInt32(0)) =
    ccall(:jl_engine_reserve_fpflags, Any, (Any, Any, UInt8), mi, owner, fpflags % UInt8)::CodeInstance
# engine_fulfill(::AbstractInterpreter, ci::CodeInstance, src::CodeInfo) = ccall(:jl_engine_fulfill, Cvoid, (Any, Any), ci, src) # currently the same as engine_reject, so just use that one
engine_reject(::AbstractInterpreter, ci::CodeInstance) = ccall(:jl_engine_fulfill, Cvoid, (Any, Ptr{Cvoid}), ci, C_NULL)

function already_inferred_quick_test end
function lock_mi_inference end
function unlock_mi_inference end

"""
    add_remark!(::AbstractInterpreter, sv::InferenceState, remark)

Emit an analysis remark during inference for the current line (i.e. `sv.currpc`).
These annotations are ignored by default, but can be used by external tooling to annotate
inference results.
"""
function add_remark! end

may_optimize(::AbstractInterpreter) = true
may_compress(::AbstractInterpreter) = true
may_discard_trees(::AbstractInterpreter) = true
may_discard_trees(::NativeInterpreter) =
    ccall(:jl_get_type_infer_preserve_ir, Int8, ()) == 0

"""
    method_table(interp::AbstractInterpreter)::MethodTableView

Returns a method table this `interp` uses for method lookup.
External `AbstractInterpreter` can optionally return `OverlayMethodTable` here
to incorporate customized dispatches for the overridden methods.
"""
method_table(interp::AbstractInterpreter) = InternalMethodTable(get_inference_world(interp))
method_table(interp::NativeInterpreter) = interp.method_table

"""
    codegen_cache(interp::AbstractInterpreter) -> Union{Nothing, IdDict{CodeInstance, CodeInfo}}

Optionally return a cache associating a `CodeInfo` to a `CodeInstance` that should be added to the JIT
for future execution via `invoke(f, ::CodeInstance, args...)`. This cache is used during `typeinf_ext_toplevel`,
and may be safely discarded between calls to this function.

By default, a value of `nothing` is returned indicating that `CodeInstance`s should not be added to the JIT.
Attempting to execute them via `invoke` will result in an error.
"""
codegen_cache(::AbstractInterpreter) = nothing
codegen_cache(interp::NativeInterpreter) = interp.codegen

"""
By default `AbstractInterpreter` implements the following inference bail out logic:
- `bail_out_toplevel_call(::AbstractInterpreter, sig, ::InferenceState)`: bail out from
   inter-procedural inference when inferring top-level and non-concrete call site `callsig`
- `bail_out_call(::AbstractInterpreter, rt, ::InferenceState)`: bail out from
  inter-procedural  inference when return type `rt` grows up to `Any`
- `bail_out_apply(::AbstractInterpreter, rt, ::InferenceState)`: bail out from
  `_apply_iterate` inference when return type `rt` grows up to `Any`

It also bails out from local statement/frame inference when any lattice element gets down to `Bottom`,
but `AbstractInterpreter` doesn't provide a specific interface for configuring it.
"""
function bail_out_toplevel_call end, function bail_out_call end, function bail_out_apply end

"""
    widen_call_result(interp::AbstractInterpreter, si::StmtInfo, state::CallInferenceState,
                      sv::AbsIntState) -> Bool

Decide whether to widen `state.rettype` of the currently-inferred call to `Any` before
returning the result to the enclosing frame. By default this returns
`call_result_unused(si) && !(state.rettype === Bottom)`: when the call has no SSA consumer,
precise return type information is locally useless, so widening lets downstream `=== Any`
short-circuits (e.g. the cycle backedge revisit filter in `update_cycle_worklists!`) elide
redundant work; `Bottom` is preserved so that always-throw behavior remains observable.
"""
function widen_call_result end

"""
    infer_compilation_signature(::AbstractInterpreter)::Bool

For some call sites (for example calls to varargs methods), the signature to be compiled
and executed at run time can differ from the argument types known at the call site.
This flag controls whether we should always infer the compilation signature in addition
to the call site signature.
"""
infer_compilation_signature(::AbstractInterpreter) = false
infer_compilation_signature(::NativeInterpreter) = true

typeinf_lattice(::AbstractInterpreter) = InferenceLattice(BaseInferenceLattice.instance)
ipo_lattice(::AbstractInterpreter) = InferenceLattice(IPOResultLattice.instance)
optimizer_lattice(::AbstractInterpreter) = SimpleInferenceLattice.instance

"""
    OverlayCodeCache(globalcache, localcache)

Compatibility wrapper for custom interpreters that keep an executable cache and an
inference cache together. Executable lookup delegates exclusively to `globalcache`;
completed local inference results are accessed through `get_inference_cache` instead.
"""
struct OverlayCodeCache{Cache}
    globalcache::Cache
    localcache::InferenceCache
end

function setindex!(cache::OverlayCodeCache, ci::CodeInstance, mi::MethodInstance)
    setindex!(cache.globalcache, ci, mi)
    return cache
end
haskey(cache::OverlayCodeCache, mi::MethodInstance) = haskey(cache.globalcache, mi)
get(cache::OverlayCodeCache, mi::MethodInstance, default) =
    get(cache.globalcache, mi, default)
getindex(cache::OverlayCodeCache, mi::MethodInstance) = getindex(cache.globalcache, mi)

code_cache(interp::AbstractInterpreter, #=extended_range=#::WorldRange) = code_cache(interp)

function code_cache(interp::AbstractInterpreter)
    return InternalCodeCache(cache_owner(interp), get_inference_world(interp);
                             fpflags=fastmath_flags(interp))
end

function code_cache(interp::NativeInterpreter, extended_range::WorldRange)
    @assert get_inference_world(interp) in extended_range
    return InternalCodeCache(cache_owner(interp), extended_range; fpflags=fastmath_flags(interp))
end

function lookup_local_inference_result(interp::AbstractInterpreter, mi::MethodInstance)
    cache = get_inference_cache(interp)
    indices = get_indices(cache, mi)
    world = get_inference_world(interp)
    for i in length(indices):-1:1
        cached = cache.results[indices[i]]
        cached isa LocalInferenceResult || continue
        result = cached.result
        result.overridden_by_const === nothing || continue
        result.cache_world == world || continue
        world in proof_worlds(cached.proof) || continue
        return cached
    end
    return nothing
end

get_escape_cache(interp::AbstractInterpreter) = GetNativeEscapeCache(interp)

abstract type CallInfo end

@nospecialize

function add_edges!(edges::Vector{Any}, info::CallInfo)
    if info === NoCallInfo()
        return nothing # just a minor optimization to avoid dynamic dispatch
    end
    add_edges_impl(edges, info)
    nothing
end
nsplit(info::CallInfo) = nsplit_impl(info)::Union{Nothing,Int}
getsplit(info::CallInfo, idx::Int) = getsplit_impl(info, idx)::MethodLookupResult
getresult(info::CallInfo, idx::Int) = getresult_impl(info, idx)#=::Union{Nothing,InferredCallResult}=#
getedge(info::CallInfo, idx::Int) = getedge_impl(info, idx)::Union{Nothing,CodeInstance}

add_edges_impl(::Vector{Any}, ::CallInfo) = error("""
    All `CallInfo` is required to implement `add_edges_impl(::Vector{Any}, ::CallInfo)`""")
nsplit_impl(::CallInfo) = nothing
getsplit_impl(::CallInfo, ::Int) = error("""
    A `info::CallInfo` that implements `nsplit_impl(info::CallInfo)::Int` must implement `getsplit_impl(info::CallInfo, idx::Int)::MethodLookupResult`
    in order to correctly opt in to inlining""")
getresult_impl(::CallInfo, ::Int) = nothing
getedge_impl(::CallInfo, ::Int) = nothing

@specialize
