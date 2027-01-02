# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
The module `Core.Compiler.Timings` provides a simple implementation of nested timers that
can be used to measure the exclusive time spent inferring each method instance that is
recursively inferred during type inference.

This is meant to be internal to the compiler, and makes some specific assumptions about
being used for this purpose alone.
"""
module Timings

using ..Core
using ..Compiler: -, +, :, Vector, length, first, empty!, push!, pop!, @inline,
    @inbounds, copy, backtrace, _time_ns

# What we record for any given frame we infer during type inference.
struct InferenceFrameInfo
    mi::Core.MethodInstance
    sptypes::Vector{Compiler.VarState}
    slottypes::Vector{Any}
    nargs::Int
end

function _typeinf_identifier(frame::Compiler.InferenceState)
    mi_info = InferenceFrameInfo(
        frame.linfo,
        copy(frame.sptypes),
        copy(frame.slottypes),
        length(frame.result.argtypes),
    )
    return mi_info
end

_typeinf_identifier(frame::InferenceFrameInfo) = frame

"""
    Compiler.Timing(mi_info, start_time, ...)

Internal type containing the timing result for running type inference on a single
MethodInstance.
"""
struct Timing
    mi_info::InferenceFrameInfo
    start_time::UInt64
    cur_start_time::UInt64
    time::UInt64
    children::Core.Array{Timing,1}
    bt         # backtrace collected upon initial entry to typeinf
end
Timing(mi_info, start_time, cur_start_time, time, children) = Timing(mi_info, start_time, cur_start_time, time, children, nothing)
Timing(mi_info, start_time) = Timing(mi_info, start_time, start_time, UInt64(0), Timing[])

# We keep a stack of the Timings for each of the MethodInstances currently being timed.
# Since type inference currently operates via a depth-first search (during abstract
# evaluation), this vector operates like a call stack. The last node in _timings is the
# node currently being inferred, and its parent is directly before it, etc.
# Each Timing also contains its own vector for all of its children, so that the tree
# call structure through type inference is recorded. (It's recorded as a tree, not a graph,
# because we create a new node for duplicates.)
const _timings = Timing[]
# ROOT() is an empty function used as the top-level Timing node to measure all time spent
# *not* in type inference during a given recording trace. It is used as a "dummy" node.
function ROOT() end
const ROOTmi = Compiler.specialize_method(
    first(Compiler.methods(ROOT)), Tuple{typeof(ROOT)}, Core.svec())
"""
    Compiler.reset_timings()

Empty out the previously recorded type inference timings (`Compiler._timings`), and
start the ROOT() timer again. `ROOT()` measures all time spent _outside_ inference.
"""
function reset_timings() end
push!(_timings, Timing(
    # The MethodInstance for ROOT(), and default empty values for other fields.
    InferenceFrameInfo(ROOTmi, Compiler.VarState[], Any[Core.Const(ROOT)], 1),
    _time_ns()))
function close_current_timer() end
function enter_new_timer(frame) end
function exit_current_timer(_expected_frame_) end

end  # module Timings

"""
    Compiler.__set_measure_typeinf(onoff::Bool)

If set to `true`, record per-method-instance timings within type inference in the Compiler.
"""
__set_measure_typeinf(onoff::Bool) = __measure_typeinf__[] = onoff
const __measure_typeinf__ = RefValue{Bool}(false)

function internal_result_edges(caller::InferenceState)
    result = caller.result
    opt = result.src
    if isa(opt, OptimizationState)
        return opt.inlining.edges
    else
        return caller.edges
    end
end

result_edges(::AbstractInterpreter, caller::InferenceState) =
    materialize_inference_edges(internal_result_edges(caller))

function finish!(interp::AbstractInterpreter, caller::InferenceState, validation_world::UInt, time_before::UInt64)
    result = caller.result
    valid_worlds = caller.valid_worlds
    min_world, max_world = first(valid_worlds), last(valid_worlds)
    result.valid_worlds = valid_worlds
    caller.src.min_world = min_world
    caller.src.max_world = max_world
    if isdefined(result, :ci)
        # A tombstoned CI is never published nor used as an edge: its callers copy its
        # internal edges instead. So there is no need to materialize its edges.
        edges = result.tombstone ? Core.svec() : result_edges(interp, caller)
        #@assert max_world <= get_world_counter() || isempty(edges)
        ci = result.ci
        mi = result.linfo
        result_type = result.result
        result_type isa LimitedAccuracy && (result_type = result_type.typ)
        @assert !(result_type === nothing)
        const_flag = is_result_constabi_eligible(result)
        if isa(result_type, Const)
            rettype_const = result_type.val
            const_flags = const_flag ? 0x3 : 0x2
        elseif isa(result_type, PartialTask)
            rettype_const = result_type
            const_flags = 0x2
        elseif isa(result_type, PartialOpaque)
            rettype_const = result_type
            const_flags = 0x2
        elseif isconstType(result_type)
            rettype_const = type_parameter(result_type)
            const_flags = 0x2
        elseif isa(result_type, PartialStruct)
            rettype_const = (_getundefs(result_type), result_type.fields)
            const_flags = 0x2
        elseif isa(result_type, InterConditional)
            rettype_const = result_type
            const_flags = 0x2
        elseif isa(result_type, InterMustAlias)
            rettype_const = result_type
            const_flags = 0x2
        else
            rettype_const = nothing
            const_flags = 0x0
        end
        inferred_result = nothing
        debuginfo = nothing
        const_flag = is_result_constabi_eligible(result)
        discard_src = caller.cache_mode === CACHE_MODE_NULL || (const_flag && may_discard_trees(interp))
        if !discard_src
            inferred_result = transform_result_for_cache(interp, result, edges)
            if inferred_result !== nothing
                result.src = inferred_result
                debuginfo = get_debuginfo(inferred_result)
            else
                if isa(result.src, OptimizationState)
                    debuginfo = get_debuginfo(ir_to_codeinf!(result.src))
                elseif isa(result.src, CodeInfo)
                    debuginfo = get_debuginfo(result.src)
                end
            end
            # TODO: do we want to augment edges here with any :invoke targets that we got from inlining (such that we didn't have a direct edge to it already)?
            if inferred_result isa CodeInfo
                if may_compress(interp)
                    nslots = length(inferred_result.slotflags)
                    resize!(inferred_result.slottypes::Vector{Any}, nslots)
                    resize!(inferred_result.slotnames, nslots)
                end
                inferred_result = maybe_compress_codeinfo(interp, mi, inferred_result, result.ipo_effects)
            elseif ci.owner === nothing
                # The global cache can only handle objects that codegen understands (nothing or CodeInfo)
                inferred_result = nothing
            end
        else
            result.src = nothing
        end
        if debuginfo === nothing
            debuginfo = DebugInfo(mi)
        end
        # if we aren't cached, we don't need this edge
        # but our caller might, so let's just make it anyways.
        # No caller can reach a tombstoned CodeInstance (they copy its edges instead),
        # and each new caller infers it again, so its backedges would only pile up.
        unique_backedges = false
        if max_world >= validation_world && !result.tombstone
            # if we can record all of the backedges in the global reverse-cache,
            # we can now widen our applicability in the global cache too
            unique_backedges = store_backedges(ci, edges)
        end
        ipo_effects = encode_effects(result.ipo_effects)
        time_now = _time_ns()
        time_self_ns = caller.time_self_ns + (time_now - time_before)
        time_before = time_now
        time_total = (time_now - caller.time_start - caller.time_paused) * 1e-9
        ccall(:jl_fill_codeinst, Cvoid, (Any, Any, Any, Any, Any, Int32, UInt, UInt, UInt32, Any, Float64, Float64, Float64, Any, Any),
            ci, widenconst_split(result_type), widenconst_split(result.exc_result), rettype_const, inferred_result,
            const_flags, min_world, max_world,
            ipo_effects, result.analysis_results, time_total, caller.time_caches, time_self_ns * 1e-9, debuginfo, edges)
        if unique_backedges
            @atomic :monotonic ci.flags |= CI_FLAGS_UNIQUE_BACKEDGES
        end
    elseif caller.cache_mode === CACHE_MODE_LOCAL
        result.src = transform_result_for_local_cache(interp, result)
    end
    return time_before
end

function promotecache!(interp::AbstractInterpreter, caller::InferenceState)
    result = caller.result
    if isdefined(result, :ci)
        ci = result.ci
        mi = result.linfo
        # Only an early winner kept `ci` out of `opt_cache`, so only that case may
        # still be demoted here. If a winner appeared during optimization, `ci` may
        # already occur in optimized IR and must be published even if equivalent.
        if result.replacement_ci !== nothing
            equivalent = find_equivalent_cached_ci(
                interp, ci, result.valid_worlds)
            if equivalent === nothing
                # The early winner was sufficient to keep this provisional CI out
                # of optimizer state, but it cannot represent the completed result's
                # return ABI. Publish the now-complete CI normally.
                caller.cache_mode |= CACHE_MODE_GLOBAL
                caller.cache_mode &= ~CACHE_MODE_LOCAL
                result.replacement_ci = nothing
            else
                result.replacement_ci = equivalent
            end
        end
        if !iszero(caller.cache_mode & CACHE_MODE_GLOBAL)
            code_cache(interp)[mi] = ci
        elseif !iszero(caller.cache_mode & CACHE_MODE_ROOT)
            InternalCodeCache(ci.owner, caller.valid_worlds)[mi] = ci
        end
        # A globally committed exact CI becomes visible before its reservation is
        # released and any waiters wake. A publication loser is still filled as a
        # session-local ephemeral CI before its reservation is released: it may carry
        # source required by this interpreter even when the global winner does not.
        engine_reject(interp, ci)
        codegen = codegen_cache(interp)
        if codegen !== nothing
            uncompressed = result.src
            if isa(uncompressed, OptimizationState)
                uncompressed = ir_to_codeinf!(uncompressed, ci.edges)
                result.src = uncompressed
            end
            if isa(uncompressed, CodeInfo)
                # record that the caller could use this result to generate code when required, if desired, to avoid repeating n^2 work
                codegen[ci] = uncompressed
                if bootstrapping_compiler
                    # This is necessary to get decent bootstrapping performance
                    # when compiling the compiler to inject everything eagerly
                    # where codegen can start finding and using it right away
                    if mi.def isa Method && isa_compileable_sig(mi) && is_cached(caller)
                        ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), Any[ci], Any[uncompressed])
                    end
                end
            end
        end
    end
    if !iszero(caller.cache_mode & CACHE_MODE_LOCAL)
        if result.tombstone
            # Preserve rejected constant-propagation work as an internal marker. It is
            # never exposed as a completed call result.
            result.cache_world = get_inference_world(interp)::UInt
            push!(get_inference_cache(interp), result)
        elseif result.result !== nothing && result.overridden_by_const === nothing
            # Local work is reusable only through its explicit dependency proof. Its
            # provisional CI, if any, is deliberately not allowed to escape as a target.
            proof = LocalInferenceProof(result.valid_worlds,
                Core.svec(internal_result_edges(caller)...))
            local_result = LocalInferenceResult(result, proof, get_inference_world(interp))
            push!(get_inference_cache(interp), local_result)
        end
        # Successful constant propagation is published by `const_prop_call` only after
        # concrete-evaluation overrides have been finalized.
    end
    nothing
end

function finish!(interp::AbstractInterpreter, mi::MethodInstance, ci::CodeInstance, src::CodeInfo)
    user_edges = src.edges
    edges = user_edges isa SimpleVector ? user_edges : user_edges === nothing ? Core.svec() : Core.svec(user_edges...)
    di = src.debuginfo
    rettype = Any
    exctype = Any
    const_flags = 0x0
    ipo_effects = zero(UInt32)
    min_world = src.min_world
    max_world = src.max_world
    if max_world >= get_world_counter()
        max_world = typemax(UInt)
    end
    unique_backedges = false
    if max_world == typemax(UInt)
        # if we can record all of the backedges in the global reverse-cache,
        # we can now widen our applicability in the global cache too
        unique_backedges = store_backedges(ci, edges)
    end
    ccall(:jl_fill_codeinst, Cvoid, (Any, Any, Any, Any, Any, Int32, UInt, UInt, UInt32, Any, Float64, Float64, Float64, Any, Any),
        ci, rettype, exctype, nothing, nothing, const_flags, min_world, max_world, ipo_effects, nothing, 0.0, 0.0, 0.0, di, edges)
    if unique_backedges
        @atomic :monotonic ci.flags |= CI_FLAGS_UNIQUE_BACKEDGES
    end
    code_cache(interp)[mi] = ci
    codegen = codegen_cache(interp)
    if codegen !== nothing
        codegen[ci] = src
    end
    engine_reject(interp, ci)
    return nothing
end

function finish_nocycle(interp::AbstractInterpreter, frame::InferenceState{I}, time_before::UInt64) where {I<:AbstractInterpreter}
    if !isempty(frame.cycle_backedges)
        # a self-recursive frame has called itself while in progress: a cycle of one
        converge_cycle_effects!(frame.callstack, frame.cycleid)
        narrow_cycle_call_flags!(frame)
    end
    opt_cache = IdDict{MethodInstance,CodeInstance}()
    finishinfer!(frame, interp::I, frame.cycleid, opt_cache)
    opt = frame.result.src
    if opt isa OptimizationState # implies `may_optimize(interp) === true`
        optimize(interp::I, opt::OptimizationState{I}, frame.result)
        # check the valid_worlds hasn't been narrowed by added :invoke edges or resolving a global access
        valid_worlds = intersect(frame.valid_worlds, world_range(opt.src))
        valid_worlds = intersect(valid_worlds, compute_recursive_worlds(opt.inlining.edges))
        update_valid_age!(frame, get_inference_world(interp::I), valid_worlds)
    end
    empty!(opt_cache)
    validation_world = get_world_counter()
    time_before = finish!(interp::I, frame, validation_world, time_before)
    promotecache!(interp::I, frame)
    if (!iszero(frame.cache_mode & (CACHE_MODE_GLOBAL | CACHE_MODE_ROOT)) &&
            isdefined(frame.result, :ci))
        # After validation, under the world_counter_lock, set max_world to typemax(UInt) for all dependencies
        # (recursively). From that point onward the ordinary backedge mechanism is responsible for maintaining
        # validity.
        ccall(:jl_promote_ci_to_current, Cvoid, (Any, UInt), frame.result.ci, validation_world)
    end
    if frame.cycleid != 0
        frames = frame.callstack
        @assert frames[end] === frame
        pop!(frames)
    end
    return time_before
end

function propagate_unpublished_cycle_proof!(
        frames::Vector{AbsIntState{I}}, cycleid::Int, world::UInt,
        cycle_valid_worlds::WorldRange
    ) where {I<:AbstractInterpreter}
    unpublished = Vector{InferenceState{I}}(undef, 0)
    anchor = nothing
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        if iszero(caller.cache_mode & CACHE_MODE_GLOBAL)
            push!(unpublished, caller)
        elseif (anchor === nothing && isdefined(caller.result, :ci) &&
                caller.linfo.def isa Method)
            anchor = caller
        end
    end
    isempty(unpublished) && return nothing

    proof_edges = Any[]
    for frameid = cycleid:length(frames)
        append!(proof_edges, internal_result_edges(frames[frameid]::InferenceState))
    end
    cycle_proof = LocalInferenceProof(cycle_valid_worlds, Core.svec(proof_edges...))
    # An unpublished member needs the shared fixed-point proof for later local
    # reuse. Any caller that directly consumed that member while it was in progress
    # needs the same proof. Other published SCC members remain connected through
    # their ordinary CI edges, so copying the union onto every member would only
    # multiply serialized edge streams by the SCC size.
    consumers = IdSet{InferenceState{I}}()
    for callee in unpublished
        push!(consumers, callee)
        for (caller, _) in callee.cycle_backedges
            push!(consumers, caller)
        end
    end
    if anchor === nothing
        for caller in consumers
            add_inference_proof!(internal_result_edges(caller), cycle_proof)
            update_valid_age!(caller, world, proof_worlds(cycle_proof))
        end
    else
        # A published member, the anchor, carries the SCC-wide proof once. Its CI is then
        # invalidated whenever any SCC dependency changes, and so is every caller whose
        # edges contain that CI. So the other consumers can depend on the anchor CI instead
        # of copying the proof.
        add_inference_proof!(internal_result_edges(anchor), cycle_proof)
        update_valid_age!(anchor, world, proof_worlds(cycle_proof))
        anchor_ci = anchor.result.ci
        for caller in consumers
            caller === anchor && continue
            add_inference_proof!(internal_result_edges(caller), anchor_ci)
            update_valid_age!(caller, world, proof_worlds(cycle_proof))
        end
    end
    return nothing
end

# Inside a cycle, a call to a function that is still being inferred can only
# record an edge to its MethodInstance. Once the cycle is done, point those edges
# to the finished CodeInstance instead. Then package caches save that code together
# with its caller, and invalidating it also invalidates the caller.
function link_cycle_ci_edges!(frames::Vector{AbsIntState{I}}, cycleid::Int) where {I<:AbstractInterpreter}
    members = IdDict{MethodInstance,CodeInstance}()
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        if !iszero(caller.cache_mode & CACHE_MODE_GLOBAL) && isdefined(caller.result, :ci)
            members[caller.linfo] = caller.result.ci
        end
    end
    isempty(members) && return nothing
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        edges = internal_result_edges(caller)
        for i = 1:length(edges)
            edge = edges[i]
            (edge isa MethodInstance && edge !== caller.linfo) || continue
            ci = get(members, edge, nothing)
            ci === nothing || (edges[i] = ci)
        end
    end
    return nothing
end

function finish_cycle(interp::AbstractInterpreter, frames::Vector{AbsIntState{I}}, cycleid::Int, time_before::UInt64) where {I<:AbstractInterpreter}
    world = get_inference_world(interp::I)
    cycle_valid_worlds = WorldRange()
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        @assert caller.cycleid == cycleid
        # converge the world age range for this cycle here:
        # all frames in the cycle should have the same `valid_worlds`, which is simply the
        # intersection of each partial computation, without having dependencies on each
        # other (unlike rt and exct)
        cycle_valid_worlds = intersect(cycle_valid_worlds, caller.valid_worlds)
    end
    converge_cycle_effects!(frames, cycleid)
    for frameid = cycleid:length(frames)
        adjust_cycle_frame!(frames[frameid]::InferenceState, world, cycle_valid_worlds)
    end
    opt_cache = IdDict{MethodInstance,CodeInstance}()
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        finishinfer!(caller, caller.interp::I, cycleid, opt_cache)
        time_now = _time_ns()
        caller.time_self_ns += (time_now - time_before)
        time_before = time_now
    end
    time_caches = 0.0 # the total and adjusted time of every entry in the cycle are the same
    time_paused = UInt64(0)
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        opt = caller.result.src
        if opt isa OptimizationState # implies `may_optimize(caller.interp) === true`
            optimize(caller.interp::I, opt::OptimizationState{I}, caller.result)
            cycle_valid_worlds = intersect(cycle_valid_worlds, world_range(opt.src))
            cycle_valid_worlds = intersect(cycle_valid_worlds, compute_recursive_worlds(opt.inlining.edges))
            time_now = _time_ns()
            caller.time_self_ns += (time_now - time_before)
            time_before = time_now
        end
        time_caches += caller.time_caches
        time_paused += caller.time_paused
        caller.time_paused = UInt64(0)
        caller.time_caches = 0.0
    end
    # Calls to an already in-progress SCC member consume its current facts
    # immediately and record only a cycle backedge. Usually the member's published
    # CI later certifies those facts. If any member will not publish its exact CI
    # (for example, it was demoted in favor of a reentrant cached winner or its
    # source was tombstoned), preserve the SCC's external dependencies explicitly.
    # One shared proof for the whole SCC avoids constructing a cyclic proof graph.
    propagate_unpublished_cycle_proof!(frames, cycleid, world, cycle_valid_worlds)
    link_cycle_ci_edges!(frames, cycleid)
    empty!(opt_cache)
    cycletop = frames[cycleid]::InferenceState
    time_start = cycletop.time_start
    validation_world = get_world_counter()
    cis = CodeInstance[]
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        caller.time_start = time_start
        caller.time_caches = time_caches
        caller.time_paused = time_paused
        update_valid_age!(caller, world, cycle_valid_worlds)
        time_before = finish!(caller.interp::I, caller, validation_world, time_before)
    end
    if cycletop.parentid != 0
        parent = frames[cycletop.parentid]
        parent.time_caches += time_caches
        parent.time_paused += time_paused
    end
    # After everything is finished, promote the work into visible caches
    for frameid = cycleid:length(frames)
        caller = frames[frameid]::InferenceState
        promotecache!(caller.interp::I, caller)
        if (!iszero(caller.cache_mode & CACHE_MODE_GLOBAL) &&
                isdefined(caller.result, :ci))
            push!(cis, caller.result.ci)
        end
    end
    # After validation, under the world_counter_lock, set max_world to typemax(UInt) for all dependencies
    # (recursively). From that point onward the ordinary backedge mechanism is responsible for maintaining
    # validity.
    ccall(:jl_promote_cis_to_current, Cvoid, (Ptr{CodeInstance}, Csize_t, UInt), cis, length(cis), validation_world)
    resize!(frames, cycleid - 1)
    return time_before
end

# Unlike rt and exct, effects are not converged during inference: a call into an in-progress
# frame merges that frame's partial effects and is recorded in its `cycle_backedges`, but a
# change of those effects alone does not revisit it. Propagate the effects along those calls
# until they reach a fixed point. Overrides apply as they do during inference (see
# `cycle_call_effects`), so e.g. `@consistent_overlay` or `:terminates_globally` on one
# method of the cycle also covers the other members it calls.
function converge_cycle_effects!(frames::Vector{AbsIntState{I}}, cycleid::Int) where {I<:AbstractInterpreter}
    worklist = BitSet(cycleid:length(frames))
    while !isempty(worklist)
        callee = frames[pop!(worklist)]::InferenceState
        for (caller, pc) in callee.cycle_backedges
            @assert caller.cycleid == cycleid
            effects = merge_effects(caller.ipo_effects, cycle_call_effects(callee, caller, pc))
            if effects !== caller.ipo_effects
                caller.ipo_effects = effects
                push!(worklist, caller.frameid)
            end
        end
    end
    return nothing
end

# What the call at `pc` in `caller` merges from the in-progress frame `callee` (other targets
# of the call may add more), adjusted as by `typeinf_edge`, `MethodCallResult`,
# `abstract_eval_basic_statement` and `merge_override_effects!`, in that order. Must run
# before `finishinfer!(caller)`, which replaces the statement overrides in
# `caller.src.ssaflags`.
function cycle_call_effects(callee::InferenceState, caller::InferenceState, pc::Int)
    effects = effects_for_cycle(callee, callee.linfo.def::Method)
    if is_effect_overridden(frame_instance(caller), :terminates_globally)
        effects = Effects(effects; terminates=true)
    end
    effects = adjust_noub_for_inbounds(effects, caller, pc)
    return override_effects(effects, decode_statement_effects_override(caller.src.ssaflags[pc]))
end

function adjust_cycle_frame!(sv::InferenceState, world::UInt, cycle_valid_worlds::WorldRange)
    update_valid_age!(sv, world, cycle_valid_worlds)
    narrow_cycle_call_flags!(sv)
    return nothing
end

# The flags of the calls into `sv` while it was in progress were computed from its partial
# effects. Drop those its final effects no longer provide. Flags are never added: the call
# may have other targets, or throw a `MethodError`. Like `cycle_call_effects`, this must run
# before `finishinfer!` of the callers.
function narrow_cycle_call_flags!(sv::InferenceState)
    for (caller, pc) in sv.cycle_backedges
        flags = flags_for_effects(cycle_call_effects(sv, caller, pc))
        caller.ssaflags[pc] &= flags | ~(IR_FLAGS_EFFECTS | IR_FLAGS_NEEDS_EA | IR_FLAG_RSIIMO)
    end
    return nothing
end

function get_debuginfo(src)
    isa(src, CodeInfo) && return src.debuginfo
    isa(src, OptimizationState) && return src.src.debuginfo
    return nothing
end

function is_result_constabi_eligible(result::InferenceResult)
    result_type = result.result
    return isa(result_type, Const) && is_foldable_nothrow(result.ipo_effects) && is_inlineable_constant(result_type.val)
end

function compute_inlining_cost(interp::AbstractInterpreter, result::InferenceResult)
    src = result.src
    isa(src, OptimizationState) || return MAX_INLINE_COST
    compute_inlining_cost(interp, result, src.optresult)
end

function compute_inlining_cost(interp::AbstractInterpreter, result::InferenceResult, optresult#=::OptimizationResult=#)
    return inline_cost_model(interp, result, optresult.inline_flag, optresult.ir)
end

function inline_cost_model(interp::AbstractInterpreter, result::InferenceResult,
        inline_flag::UInt8, ir::IRCode)

    inline_flag === SRC_FLAG_DECLARED_NOINLINE && return MAX_INLINE_COST

    mi = result.linfo
    (; def, specTypes) = mi
    if !isa(def, Method)
        return MAX_INLINE_COST
    end

    declared_inline = inline_flag === SRC_FLAG_DECLARED_INLINE

    rt = result.result
    @assert !(rt isa LimitedAccuracy)
    rt = widenslotwrapper(rt)

    sig = unwrap_unionall(specTypes)
    if !(isa(sig, DataType) && sig.name === Tuple.name)
        return MAX_INLINE_COST
    end
    if !declared_inline && rt === Bottom
        return MAX_INLINE_COST
    end

    if declared_inline && isdispatchtuple(specTypes)
        # obey @inline declaration if a dispatch barrier would not help
        return MIN_INLINE_COST
    else
        # compute the cost (size) of inlining this code
        params = OptimizationParams(interp)
        cost_threshold = default = params.inline_cost_threshold
        if ⊑(optimizer_lattice(interp), rt, Tuple) && !isconcretetype(widenconst(rt))
            cost_threshold = plus_saturate(cost_threshold, params.inline_tupleret_bonus)
        end
        # if the method is declared as `@inline`, increase the cost threshold 20x
        if declared_inline
            cost_threshold = plus_saturate(cost_threshold, times_saturate(19, default))
        end
        # a few functions get special treatment
        if def.module === _topmod(def.module)
            name = def.name
            if name === :iterate || name === :unsafe_convert || name === :cconvert
                cost_threshold = plus_saturate(cost_threshold, times_saturate(4, default))
            end
        end
        return inline_cost_model(ir, params, cost_threshold)
    end
end

function transform_result_for_local_cache(interp::AbstractInterpreter, result::InferenceResult)
    ## XXX: this must perform the exact same operations as transform_result_for_cache to avoid introducing soundness bugs
    if may_discard_trees(interp) && is_result_constabi_eligible(result)
        return nothing
    end
    src = result.src
    if isa(src, OptimizationState)
        # Compute and store any information required to determine the inlineability of the callee.
        opt = src
        opt.src.inlining_cost = compute_inlining_cost(interp, result)
    end
    return src
end

function transform_result_for_cache(interp::AbstractInterpreter, result::InferenceResult, edges::SimpleVector)
    inlining_cost = nothing
    src = result.src
    if isa(src, OptimizationState)
        opt = src
        inlining_cost = compute_inlining_cost(interp, result, opt.optresult)
        discard_optimized_result(interp, opt.linfo, inlining_cost) && return nothing
        src = ir_to_codeinf!(opt)
    end
    if isa(src, CodeInfo)
        src.edges = edges
        if inlining_cost !== nothing
            src.inlining_cost = inlining_cost
        elseif may_optimize(interp)
            src.inlining_cost = compute_inlining_cost(interp, result)
        end
    end
    return src
end

function discard_optimized_result(interp::AbstractInterpreter, mi::MethodInstance, inlining_cost::InlineCostType)
    may_discard_trees(interp) || return false
    inlining_cost == MAX_INLINE_COST || return false
    keep_source_for_output(mi) && return false
    return true
end

# The source of every compileable signature is kept while generating output, so that
# collecting the code for the image does not infer it again. A cache without native
# code stores it, or loading it means inferring them all again. Caches with native
# code drop it on save (see should_store_source in staticdata.c).
# A session that will save its code as an image without native code keeps it too.
keep_source_for_output(mi::MethodInstance) =
    (ccall(:jl_generating_output, Cint, ()) != 0 || ccall(:jl_saving_live_image, Cint, ()) != 0) &&
    isa_compileable_sig(mi)

function maybe_compress_codeinfo(interp::AbstractInterpreter, mi::MethodInstance, ci::CodeInfo,
                                 ipo_effects::Effects)
    def = mi.def
    isa(def, Method) || return ci # don't compress toplevel code
    can_discard_trees = may_discard_trees(interp)
    inlineable = is_inlineable(ci)
    if can_discard_trees && !inlineable
        keep_source_for_output(mi) || return nothing
        # Compressing adds roots to the method, which the image keeps even if it drops
        # the source, so keep source that it drops uncompressed.
        cache_owner(interp) === nothing &&
            ccall(:jl_image_drops_source, Cint, (Any, UInt32), def, encode_effects(ipo_effects)) != 0 &&
            return ci
    end
    # TODO: do we want to augment edges here with any :invoke targets that we got from inlining (such that we didn't have a direct edge to it already)?
    may_compress(interp) && return ccall(:jl_compress_ir, String, (Any, Any), def, ci)
    return ci
end

function cycle_fix_limited(@nospecialize(typ), sv::InferenceState, cycleid::Int)
    if typ isa LimitedAccuracy
        frames = sv.callstack
        causes = typ.causes
        for frameid = cycleid:length(frames)
            caller = frames[frameid]::InferenceState
            caller in causes || continue
            causes === typ.causes && (causes = copy(causes))
            pop!(causes, caller)
            if isempty(causes)
                return typ.typ
            end
        end
        @assert sv.parentid != 0
        if causes !== typ.causes
            return LimitedAccuracy(typ.typ, causes)
        end
    end
    return typ
end

function adjust_effects(ipo_effects::Effects, def::Method)
    # override the analyzed effects using manually annotated effect settings
    override = decode_effects_override(def.purity)
    if is_effect_overridden(override, :consistent)
        ipo_effects = Effects(ipo_effects; consistent=ALWAYS_TRUE)
    end
    if is_effect_overridden(override, :effect_free)
        ipo_effects = Effects(ipo_effects; effect_free=ALWAYS_TRUE)
    end
    if is_effect_overridden(override, :nothrow)
        ipo_effects = Effects(ipo_effects; nothrow=true)
    end
    if is_effect_overridden(override, :terminates_globally)
        ipo_effects = Effects(ipo_effects; terminates=true)
    end
    if is_effect_overridden(override, :notaskstate)
        ipo_effects = Effects(ipo_effects; notaskstate=true)
    end
    if is_effect_overridden(override, :inaccessiblememonly)
        ipo_effects = Effects(ipo_effects; inaccessiblememonly=ALWAYS_TRUE)
    end
    if is_effect_overridden(override, :noub)
        ipo_effects = Effects(ipo_effects; noub=ALWAYS_TRUE)
    elseif is_effect_overridden(override, :noub_if_noinbounds) && ipo_effects.noub !== ALWAYS_TRUE
        ipo_effects = Effects(ipo_effects; noub=NOUB_IF_NOINBOUNDS)
    end
    if is_effect_overridden(override, :consistent_overlay)
        ipo_effects = Effects(ipo_effects; nonoverlayed=CONSISTENT_OVERLAY)
    end
    if is_effect_overridden(override, :nortcall)
        ipo_effects = Effects(ipo_effects; nortcall=true)
    end
    return ipo_effects
end

function adjust_effects(sv::InferenceState)
    ipo_effects = sv.ipo_effects

    # refine :consistent-cy effect using the return type information
    # TODO this adjustment tries to compromise imprecise :consistent-cy information,
    # that is currently modeled in a flow-insensitive way: ideally we want to model it
    # with a proper dataflow analysis instead
    rt = sv.bestguess
    if rt === Bottom
        # always throwing an error counts or never returning both count as consistent
        ipo_effects = Effects(ipo_effects; consistent=ALWAYS_TRUE)
    end
    if sv.exc_bestguess === Bottom
        # if the exception type of this frame is known to be `Bottom`,
        # this frame is known to be safe
        ipo_effects = Effects(ipo_effects; nothrow=true)
    end
    if is_inaccessiblemem_or_argmemonly(ipo_effects) && all(1:narguments(sv, #=include_va=#true)) do i::Int
            return is_mutation_free_argtype(sv.slottypes[i])
        end
        ipo_effects = Effects(ipo_effects; inaccessiblememonly=ALWAYS_TRUE)
    end
    if is_consistent_if_notreturned(ipo_effects) && is_identity_free_argtype(rt)
        # in a case when the :consistent-cy here is only tainted by mutable allocations
        # (indicated by `CONSISTENT_IF_NOTRETURNED`), we may be able to refine it if the return
        # type guarantees that the allocations are never returned
        consistent = ipo_effects.consistent & ~CONSISTENT_IF_NOTRETURNED
        ipo_effects = Effects(ipo_effects; consistent)
    end
    if is_consistent_if_inaccessiblememonly(ipo_effects)
        if is_inaccessiblememonly(ipo_effects)
            consistent = ipo_effects.consistent & ~CONSISTENT_IF_INACCESSIBLEMEMONLY
            ipo_effects = Effects(ipo_effects; consistent)
        elseif is_inaccessiblemem_or_argmemonly(ipo_effects)
        else # `:inaccessiblememonly` is already tainted, there will be no chance to refine this
            ipo_effects = Effects(ipo_effects; consistent=ALWAYS_FALSE)
        end
    end
    if is_effect_free_if_inaccessiblememonly(ipo_effects)
        if is_inaccessiblememonly(ipo_effects)
            effect_free = ipo_effects.effect_free & ~EFFECT_FREE_IF_INACCESSIBLEMEMONLY
            ipo_effects = Effects(ipo_effects; effect_free)
        elseif is_inaccessiblemem_or_argmemonly(ipo_effects)
        else # `:inaccessiblememonly` is already tainted, there will be no chance to refine this
            ipo_effects = Effects(ipo_effects; effect_free=ALWAYS_FALSE)
        end
    end

    # override the analyzed effects using manually annotated effect settings
    def = sv.linfo.def
    if isa(def, Method)
        ipo_effects = adjust_effects(ipo_effects, def)
    end

    return ipo_effects
end

function refine_exception_type(@nospecialize(exc_bestguess), ipo_effects::Effects)
    ipo_effects.nothrow && return Bottom
    return exc_bestguess
end

const empty_edges = Core.svec()

# inference completed on `me`
# update the MethodInstance
function finishinfer!(me::InferenceState, interp::AbstractInterpreter, cycleid::Int,
                      opt_cache::IdDict{MethodInstance, CodeInstance})
    # prepare to run optimization passes on fulltree
    @assert isempty(me.ip)
    # inspect whether our inference had a limited result accuracy,
    # else it may be suitable to cache
    bestguess = me.bestguess = cycle_fix_limited(me.bestguess, me, cycleid)
    exc_bestguess = me.exc_bestguess = cycle_fix_limited(me.exc_bestguess, me, cycleid)
    limited_ret = bestguess isa LimitedAccuracy || exc_bestguess isa LimitedAccuracy
    limited_src = false
    if limited_ret
        @assert me.parentid != 0
    else
        gt = me.ssavaluetypes
        for j = 1:length(gt)
            gt[j] = gtj = cycle_fix_limited(gt[j], me, cycleid)
            if gtj isa LimitedAccuracy
                @assert me.parentid != 0
                limited_src = true
                break
            end
        end
    end
    result = me.result
    result.result = bestguess
    ipo_effects = result.ipo_effects = me.ipo_effects = adjust_effects(me)
    result.exc_result = me.exc_bestguess = refine_exception_type(me.exc_bestguess, ipo_effects)
    src = me.src
    src.rettype = widenconst_split(ignorelimited(bestguess))
    src.ssaflags = me.ssaflags
    valid_worlds = me.valid_worlds
    result.valid_worlds = valid_worlds
    min_world, max_world = first(valid_worlds), last(valid_worlds)
    src.min_world = min_world
    src.max_world = max_world
    istoplevel = !(me.linfo.def isa Method)
    istoplevel || compute_edges!(me) # don't add backedges to toplevel method instance

    if limited_ret || limited_src
        # A parent may be cached still, but not this intermediate work:
        # we can throw everything else away now. Caching anything can confuse later
        # heuristics to consider it worth trying to pursue compiling this further and
        # finding infinite work as a result. Avoiding global caching helps to ensure there
        # is only a finite amount of work that can be discovered later (although potentially
        # still a large multiplier on it). We still allow local caching so that tombstoned
        # entries can be found by `constprop_cache_lookup` to prevent re-attempting the same
        # const-prop work that would hit the same limit.
        result.src = nothing
        result.tombstone = true
        me.cache_mode &= ~(CACHE_MODE_GLOBAL | CACHE_MODE_ROOT)
        set_inlineable!(src, false)
    else
        # annotate fulltree with type information,
        # either because we are the outermost code, or we might use this later
        type_annotate!(interp, me)
        mayopt = may_optimize(interp)
        doopt = mayopt &&
                # disable optimization if we don't use this later (because it is not cached)
                me.cache_mode != CACHE_MODE_NULL &&
                # disable optimization if we've already obtained very accurate result
                !result_is_constabi(interp, result)
        if doopt
            result.src = OptimizationState(me, interp, opt_cache)
        else
            result.src = src # for reflection etc.
        end
    end

    maybe_validate_code(me.linfo, src, "inferred")

    # check global cache again for :invoke use, and put in the opt_cache if it wasn't there at this time
    if isdefined(result, :ci)
        ci = result.ci
        ipo_effects = encode_effects(result.ipo_effects)
        # populate a few fields that won't change again (and are inspected by optimization)
        @atomic :monotonic ci.ipo_purity_bits = ipo_effects
        ci.analysis_results = result.analysis_results
        if !iszero(me.cache_mode & CACHE_MODE_GLOBAL)
            ci = result.ci
            replacement_ci = find_cached_ci(interp, result)
            if replacement_ci !== nothing
                # Make the publication decision before this CI can enter `opt_cache`.
                # The provisional object remains private to this inference session and
                # is filled only after optimization, so no published caller can observe
                # it as an executable edge.
                result.replacement_ci = replacement_ci
                me.cache_mode = CACHE_MODE_LOCAL
            else
                opt_cache[result.linfo] = ci
            end
        end
    end
    nothing
end

function find_cached_ci(interp::AbstractInterpreter, result::InferenceResult)
    # Any inferred global CI covering this result is sufficient to defer publication
    # until the new result's ABI is known. `promotecache!` then keeps an equivalent
    # result local, or publishes the completed CI normally when no equivalent winner
    # exists.
    return find_cached_ci(interp, result.linfo, result.valid_worlds,
        SOURCE_MODE_NOT_REQUIRED)
end

# Iterate a series of back-edges that need registering, based on the provided forward edge list.
# Back-edges are returned as (invokesig, item), where the item is a Binding, MethodInstance, or
# MethodTable.
struct ForwardToBackedgeIterator
    forward_edges::SimpleVector
end

function Base.iterate(it::ForwardToBackedgeIterator, i::Int = 1)
    edges = it.forward_edges
    i > length(edges) && return nothing
    while i ≤ length(edges)
        item = edges[i]
        if item isa PossiblyAmbiguous
            i += 1
            continue
        elseif item isa Int
            i += 2
            continue # ignore the query information if present but process the contents
        elseif isa(item, Method)
            # ignore `Method`-edges (from e.g. failed `abstract_call_method`)
            i += 1
            continue
        elseif isa(item, Core.Binding)
            return ((nothing, item), i + 1)
        end
        if isa(item, CodeInstance)
            item = get_ci_mi(item)
            return ((nothing, item), i + 1)
        elseif isa(item, MethodInstance) # regular dispatch
            return ((nothing, item), i + 1)
        else
            invokesig = item
            callee = edges[i+1]
            isa(callee, Method) && (i += 2; continue) # ignore `Method`-edges (from e.g. failed `abstract_call_method`)
            isa(callee, TooManyMatches) && (i += 2; continue) # only checked when loading an image
            if isa(callee, MethodTable)
                # abstract dispatch (legacy style edges)
                return ((invokesig, callee), i + 2)
            else
                # `invoke` edge
                callee = isa(callee, CodeInstance) ? get_ci_mi(callee) : callee::MethodInstance
                return ((invokesig, callee), i + 2)
            end
        end
    end
    return nothing
end

# record the backedges

function maybe_add_binding_backedge!(b::Core.Binding, edge::Union{Method, CodeInstance})
    meth = isa(edge, Method) ? edge : get_ci_mi(edge).def
    ccall(:jl_maybe_add_binding_backedge, Cint, (Any, Any, Any), b, edge, meth)
    return nothing
end

# `==` on the signatures of two backedges, `nothing` for a plain dispatch edge
invokesig_equal(@nospecialize(a), @nospecialize(b)) =
    a === b || (a !== nothing && b !== nothing && (a::Type) == (b::Type))

# Whether the (invokesig, item) backedge at iterator state `upto` already appeared earlier in
# `edges`. Used instead of a hash table for short edge lists, which is nearly all of them.
function backedge_seen_before(edges::SimpleVector, upto::Int, @nospecialize(invokesig), @nospecialize(item))
    backedges = ForwardToBackedgeIterator(edges)
    next = iterate(backedges)
    while next !== nothing
        (invokesig2, item2), i = next
        i > upto && return false
        if item2 === item && invokesig_equal(invokesig2, invokesig)
            return true
        end
        next = iterate(backedges, i)
    end
    return false
end

# Above this many forward edges, dedup with hash tables instead of rescanning the list.
const STORE_BACKEDGES_SCAN_LIMIT = 64

# Set on a CodeInstance once its edges are known to give no backedge twice. Package images keep
# this flag, so loading the code can register its backedges without checking for duplicates again.
const CI_FLAGS_UNIQUE_BACKEDGES = 0b10000

function add_backedge!(caller::CodeInstance, @nospecialize(invokesig), @nospecialize(item))
    if item isa Core.Binding
        maybe_add_binding_backedge!(item, caller)
    elseif item isa MethodTable
        ccall(:jl_method_table_add_backedge, Cvoid, (Any, Any), invokesig, caller)
    else
        item::MethodInstance
        ccall(:jl_method_instance_add_backedge, Cvoid, (Any, Any, Any), item, invokesig, caller)
    end
    return nothing
end

# Returns whether no backedge appeared twice in `edges`.
# `scratch` lets a caller storing many edge lists in a row reuse one set for the long ones.
function store_backedges(caller::CodeInstance, edges::SimpleVector, scratch::Union{Nothing,IdSet{Any}}=nothing)
    isa(get_ci_mi(caller).def, Method) || return false # don't add backedges to toplevel method instance

    backedges = ForwardToBackedgeIterator(edges)
    if (@atomic :monotonic caller.flags) & CI_FLAGS_UNIQUE_BACKEDGES != 0 && edges === caller.edges
        for (invokesig, item) in backedges
            add_backedge!(caller, invokesig, item)
        end
        return true
    end
    # Avoid allocating hash tables for short lists (a median of three backedges).
    scan = length(edges) <= STORE_BACKEDGES_SCAN_LIMIT
    unique = true
    plain = nothing
    invoked = nothing
    next = iterate(backedges)
    prev_i = 1
    while next !== nothing
        (invokesig, item), i = next
        if scan
            duplicate = backedge_seen_before(edges, prev_i, invokesig, item)
        elseif invokesig === nothing
            if plain === nothing
                plain = scratch === nothing ? IdSet{Any}() : empty!(scratch)
            end
            duplicate = item in plain
            duplicate || push!(plain, item)
        else
            if invoked === nothing
                invoked = EdgeCacheIdDict()
            end
            duplicate = !record_invoke_edge!(invoked, invokesig, item)
        end
        prev_i = i
        next = iterate(backedges, i)
        if duplicate
            unique = false
            continue
        end
        add_backedge!(caller, invokesig, item)
    end
    return unique
end

function compute_edges!(sv::InferenceState)
    edges = sv.edges
    # An unseen hash rules out both the missing-method edge and the encoded lookup.
    # Removing a PossiblyAmbiguous marker shifts edges, so don't cache positions.
    seen = nothing
    threshold = STORE_BACKEDGES_SCAN_LIMIT
    for i in 1:length(sv.stmt_info)
        info = sv.stmt_info[i]
        info === NoCallInfo() && continue
        if info isa MethodMatchInfo
            if seen === nothing && length(edges) > threshold && !fully_covering(info)
                # Only rebuild after the list has doubled.
                threshold = 2 * length(edges)
                seen = IdSet{UInt}()
                for edge in edges
                    edge isa Type && push!(seen, edge_sig_hash(edge))
                end
            end
            _add_edges_impl(edges, info, #=mi_edge=#false, seen)
        else
            # Other CallInfos may add lookups without updating seen.
            info isa FailedMethodMatch || (seen = nothing)
            add_edges!(edges, info)
        end
    end
    user_edges = sv.src.edges
    if user_edges isa Union{SimpleVector, Vector{Any}}
        user_edges === empty_edges || append!(edges, user_edges)
    elseif user_edges !== nothing
        # Generated functions in older packages store a narrowly typed vector here.
        append!(edges, user_edges::Vector)
    end
    nothing
end

function compute_recursive_worlds(edges::Vector{Any})
    range = WorldRange(typemin(UInt), typemax(UInt))
    for edge in edges
        if edge isa CodeInstance
            wr = WorldRange(edge.min_world, edge.max_world)
            iszero(last(wr.max_world)) && continue # part of the current cycle, not yet valid
            range = intersect(range, wr)
        elseif edge isa LocalInferenceProof
            range = intersect(range, edge.valid_worlds)
        end
    end
    return range
end

function record_slot_assign!(sv::InferenceState)
    # look at all assignments to slots
    # and union the set of types stored there
    # to compute a lower bound on the storage required
    # (`type_annotate!` has wrapped the unreachable ones in `Const`)
    body = sv.src.code::Vector{Any}
    slottypes = sv.slottypes::Vector{Any}
    ssavaluetypes = sv.ssavaluetypes
    for i = 1:length(body)
        expr = body[i]
        # find all reachable assignments to locals
        if isexpr(expr, :(=))
            lhs = expr.args[1]
            if isa(lhs, SlotNumber)
                vt = widenconst_split(ssavaluetypes[i])
                if vt !== Bottom
                    id = slot_id(lhs)
                    otherTy = slottypes[id]
                    if otherTy === Bottom
                        slottypes[id] = vt
                    elseif otherTy === Any
                        slottypes[id] = Any
                    else
                        slottypes[id] = tmerge(otherTy, vt)
                    end
                end
            end
        end
    end
    sv.src.slottypes = slottypes
    return nothing
end

# Find the statements that can be reached according to the final types. Inference may have reached
# more: in a recursive cycle, the type of a call can become `Bottom` after inference went on to the
# code that follows the call.
function find_reachable_stmts(sv::InferenceState)
    reachable = BitSet()
    worklist = Int[1]
    while !isempty(worklist)
        block = sv.cfg.blocks[pop!(worklist)]
        first(block.stmts) in reachable && continue
        for i in block.stmts
            was_reached(sv, i) || break
            push!(reachable, i)
            sv.ssavaluetypes[i] === Bottom && !isa(sv.src.code[i], PhiNode) && break # must-throw
            i == last(block.stmts) && append!(worklist, block.succs)
        end
    end
    return reachable
end

# annotate types of all symbols in AST, preparing for optimization
function type_annotate!(::AbstractInterpreter, sv::InferenceState)
    # widen slot wrappers from `slottypes`
    slottypes = sv.slottypes
    for i = 1:length(slottypes)
        slottypes[i] = widenslotwrapper(slottypes[i])
    end

    # annotate variables load types
    src = sv.src
    stmts = src.code
    nstmt = length(stmts)
    ssavaluetypes = sv.ssavaluetypes
    nslots = length(src.slotflags)

    # widen slot wrappers (`Conditional` and `MustAlias`) and remove `NOT_FOUND` from `ssavaluetypes`
    # and mark any unreachable statements by wrapping them in Const(...), to distinguish them from
    # must-throw statements which also have type Bottom
    has_bottom = any(@nospecialize(typ) -> typ === Bottom, ssavaluetypes)
    reachable = has_bottom ? find_reachable_stmts(sv) : nothing
    for i = 1:nstmt
        expr = stmts[i]
        if reachable === nothing ? was_reached(sv, i) : i in reachable
            ssavaluetypes[i] = widenslotwrapper(ssavaluetypes[i]) # 3
        else # i.e. any runtime execution will never reach this statement
            push!(sv.unreachable, i)
            if is_meta_expr(expr) # keep any lexically scoped expressions
                ssavaluetypes[i] = Any # 3
            else
                ssavaluetypes[i] = Bottom # 3
                # annotate that this statement actually is dead
                stmts[i] = Const(expr)
            end
        end
    end

    # compute the required type for each slot
    # to hold all of the items assigned into it
    record_slot_assign!(sv)

    # widen slot wrappers (`Conditional` and `MustAlias`) in `bb_states`
    for bbstate in sv.bb_states
        if bbstate !== nothing
            vartable = bbstate.vartable
            for slot in 1:nslots
                vt = vartable[slot]
                widened_type = widenslotwrapper(ignorelimited(vt.typ))
                vartable[slot] = VarState(widened_type, vt.ssadef, vt.undef)
            end
        end
    end

    return nothing
end

function merge_call_chain!(::AbstractInterpreter, parent::InferenceState, child::InferenceState)
    # update all cycleid to be in the same group
    frames = parent.callstack
    @assert child.callstack === frames
    ancestorid = child.cycleid
    # ensure that walking the callstack has the same cycleid (DAG)
    for frameid = reverse(ancestorid:length(frames))
        frame = frames[frameid]::InferenceState
        frame.cycleid == ancestorid && break
        @assert frame.cycleid > ancestorid
        frame.cycleid = ancestorid
    end
end

function add_cycle_backedge!(caller::InferenceState, frame::InferenceState)
    backedge = (caller, caller.currpc)
    contains_is(frame.cycle_backedges, backedge) || push!(frame.cycle_backedges, backedge)
    return frame
end

function is_same_frame(interp::I, mi::MethodInstance, frame::InferenceState) where {I<:AbstractInterpreter}
    mi === frame_instance(frame) || return false
    frame_interp = frame.interp
    return frame_interp isa I && cache_owner(interp) === cache_owner(frame_interp::I)
end

function poison_callstack!(infstate::InferenceState, topmost::InferenceState)
    push!(infstate.pclimitations, topmost)
    nothing
end

# Find `mi` in the contiguous inference portion of `parent`'s upstream call chain.
function find_call_cycle(interp::AbstractInterpreter, mi::MethodInstance, parent::AbsIntState)
    # TODO (#48913) implement a proper recursion handling for irinterp:
    # This works most of the time currently just because the irinterp code doesn't get used much with
    # `@assume_effects`, so it never sees a cycle normally, but that may not be a sustainable solution.
    parent isa InferenceState || return nothing
    frames = parent.callstack
    uncached = false
    for frameid = reverse(1:length(frames))
        frame = frames[frameid]
        isa(frame, InferenceState) || break
        uncached |= !is_cached(frame) # ensure we never add a (globally) uncached frame to a cycle
        if is_same_frame(interp, mi, frame)
            return frame, uncached
        end
    end
    return nothing
end

# Resolve a cycle by merging its call chain and return `mi`'s pre-existing frame.
# Return `true` for an unresolvable cycle and `false` when no cycle was found.
function resolve_call_cycle!(interp::AbstractInterpreter, mi::MethodInstance, parent::AbsIntState)
    cycle = find_call_cycle(interp, mi, parent)
    cycle === nothing && return false
    frame, uncached = cycle
    if uncached
        # our attempt to speculate into a constant call lead to an undesired self-cycle
        # that cannot be converged: if necessary, poison our call-stack (up to the discovered duplicate frame)
        # with the limited flag and abort (set return type to Any) now
        poison_callstack!(parent::InferenceState, frame)
        return true
    end
    merge_call_chain!(interp, parent::InferenceState, frame)
    return frame
end

ipo_effects(code::CodeInstance) = decode_effects(code.ipo_purity_bits)

# return cached result of regular inference
function return_cached_result(interp::AbstractInterpreter, method::Method, codeinst::CodeInstance, @nospecialize(src), caller::AbsIntState, edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool)
    rt = cached_return_type(codeinst)
    exct = codeinst.exctype
    effects = ipo_effects(codeinst)
    valid_worlds = WorldRange(min_world(codeinst), max_world(codeinst))
    if src !== nothing
        # Create an InferenceResult to preserve cached source lookup
        inf_result = InferenceResult(codeinst.def, typeinf_lattice(interp))
        inf_result.result = rt
        inf_result.exc_result = exct
        inf_result.src = src::CodeInfo
        inf_result.ipo_effects = effects
        inf_result.ci = codeinst
        inf_result.valid_worlds = valid_worlds
        local_result = LocalInferenceResult(inf_result, codeinst, get_inference_world(interp))
        push!(get_inference_cache(interp), local_result)
    else
        local_result = nothing
    end
    update_valid_age!(caller, get_inference_world(interp), valid_worlds)
    caller.time_caches += reinterpret(Float16, codeinst.time_infer_total)
    caller.time_caches += reinterpret(Float16, codeinst.time_infer_cache_saved)
    return Future(MethodCallResult(interp, caller, method, rt, exct, effects, codeinst,
        edgecycle, edgelimited, edgerecursed, local_result))
end

function return_cached_result(
        interp::AbstractInterpreter, method::Method, local_result::LocalInferenceResult,
        codeinst::Union{Nothing,CodeInstance}, caller::AbsIntState,
        edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool
    )
    inf_result = local_result.result
    rt = inf_result.result
    exct = inf_result.exc_result
    effects = inf_result.ipo_effects
    world = get_inference_world(interp)
    update_valid_age!(caller, world, proof_worlds(local_result.proof))
    if codeinst !== nothing
        update_valid_age!(caller, world, WorldRange(codeinst.min_world, codeinst.max_world))
        caller.time_caches += reinterpret(Float16, codeinst.time_infer_total)
        caller.time_caches += reinterpret(Float16, codeinst.time_infer_cache_saved)
    end
    return Future(MethodCallResult(interp, caller, method, rt, exct, effects,
        codeinst, edgecycle, edgelimited, edgerecursed, local_result))
end

function return_cached_result(
        interp::AbstractInterpreter, method::Method, limited::LimitedInferenceResult,
        codeinst::Union{Nothing,CodeInstance}, caller::AbsIntState,
        edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool
    )
    inf_result = limited.result
    world = get_inference_world(interp)
    update_valid_age!(caller, world, inf_result.valid_worlds)
    # Like a newly inferred limited result, this provides neither a CI target nor a
    # reusable local result, so retain the dependencies of its facts explicitly.
    add_inference_proof!(caller.edges, limited.proof)
    update_valid_age!(caller, world, proof_worlds(limited.proof))
    if codeinst !== nothing
        update_valid_age!(caller, world, proof_worlds(codeinst))
    end
    effects = inf_result.ipo_effects
    exct = refine_exception_type(inf_result.exc_result, effects)
    return Future(MethodCallResult(interp, caller, method, inf_result.result, exct, effects,
        codeinst, edgecycle, edgelimited, edgerecursed;
        force_edgecycle=false, needs_mi_edge=codeinst === nothing))
end

function record_limited_result!(caller::InferenceState, result::InferenceResult,
                                proof::LocalInferenceProof)
    limited_results = caller.limited_results
    if limited_results === nothing
        caller.limited_results = limited_results =
            IdDict{MethodInstance,LimitedInferenceResult}()
    end
    limited_results[result.linfo] = LimitedInferenceResult(result, proof)
    return nothing
end

function is_on_callstack(sv::AbsIntState, callstack::Vector)
    frameid = sv.frameid
    return 1 <= frameid <= length(callstack) && callstack[frameid] === sv
end

"""
    lookup_limited_result(
            interp::AbstractInterpreter, caller::AbsIntState, mi::MethodInstance
        ) -> Union{Nothing,LimitedInferenceResult}

Find a limited result of `mi` that `caller` kept for an earlier call of its own.

A limited result is not cached since its accuracy depends on the inference context. When
`caller` makes the same call again (e.g. at another call site or in a later iteration over a
cycle), the call is made under the same callers as the first one, so inferring it again
would usually hit the same limitation, repeating the inference of the whole limited subtree
for every such call.
"""
function lookup_limited_result(
        interp::I, caller::AbsIntState, mi::MethodInstance
    ) where {I<:AbstractInterpreter}
    caller isa InferenceState || return nothing
    limited_results = caller.limited_results
    limited_results === nothing && return nothing
    limited = get(limited_results, mi, nothing)
    limited === nothing && return nothing
    get_inference_world(interp)::UInt in proof_worlds(limited.proof) || return nothing
    caller_interp = caller.interp
    caller_interp isa I || return nothing
    cache_owner(caller_interp::I) === cache_owner(interp) || return nothing
    # The caller collects the limitation causes of the result, and only frames that finish
    # after the caller can resolve them.
    result = limited.result
    callstack = caller.callstack
    for typ in (result.result, result.exc_result)
        if typ isa LimitedAccuracy
            for cause in typ.causes
                is_on_callstack(cause, callstack) || return nothing
            end
        end
    end
    return limited
end

function lookup_cached_edge(interp::AbstractInterpreter, method::Method,
                            mi::MethodInstance, caller::AbsIntState, force_inline::Bool,
                            edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool)
    local_result = lookup_local_inference_result(interp, mi)
    codeinst = get(code_cache(interp), mi, nothing)
    if !(codeinst isa CodeInstance)
        local_result === nothing && return nothing, nothing
        return return_cached_result(interp, method, local_result, nothing, caller,
            edgecycle, edgelimited, edgerecursed), nothing
    end
    @assert codeinst.def === mi "MethodInstance for cached edge does not match"

    if local_result !== nothing
        return return_cached_result(interp, method, local_result, codeinst, caller,
            edgecycle, edgelimited, edgerecursed), nothing
    end

    inferred = @atomic :monotonic codeinst.inferred
    need_inlineable_code = (may_optimize(interp) &&
        (force_inline || is_inlineable(inferred) || use_const_api(codeinst)))
    if need_inlineable_code
        src = ci_get_source(interp, codeinst, inferred)
        src === nothing && return nothing, codeinst
        return return_cached_result(interp, method, codeinst, src, caller,
            edgecycle, edgelimited, edgerecursed), nothing
    end
    return return_cached_result(interp, method, codeinst, nothing, caller,
        edgecycle, edgelimited, edgerecursed), nothing
end


function MethodCallResult(::AbstractInterpreter, sv::AbsIntState, method::Method,
                          @nospecialize(rt), @nospecialize(exct), effects::Effects,
                          edge::Union{Nothing,CodeInstance}, edgecycle::Bool, edgelimited::Bool,
                          edgerecursed::Bool, call_result::Union{Nothing,InferredCallResult} = nothing;
                          force_edgecycle::Bool = true, needs_mi_edge::Bool = false)
    if force_edgecycle && edge === nothing && call_result === nothing
        edgecycle = edgelimited = true
    end

    # we look for the termination effect override here as well, since the :terminates effect
    # may have been tainted due to recursion at this point even if it's overridden
    if is_effect_overridden(sv, :terminates_globally)
        # this frame is known to terminate
        effects = Effects(effects, terminates=true)
    elseif is_effect_overridden(method, :terminates_globally)
        # this edge is known to terminate
        effects = Effects(effects; terminates=true)
    elseif edgecycle
        # Some sort of recursion was detected.
        if (edge !== nothing || call_result isa LocalInferenceResult) && !edgelimited && !edgerecursed
            # no `MethodInstance` cycles -- don't taint :terminate
        else
            # we cannot guarantee that the call will terminate
            effects = Effects(effects; terminates=false)
        end
    end

    return MethodCallResult(rt, exct, effects, edge, edgecycle, edgelimited, call_result;
        needs_mi_edge)
end

function completed_inference_result(interp::AbstractInterpreter, frame::InferenceState)
    result = frame.result
    @assert result.result !== nothing
    @assert !result.tombstone
    if (!iszero(frame.cache_mode & CACHE_MODE_GLOBAL) && isdefined(result, :ci) &&
            get(code_cache(interp, result.valid_worlds), result.linfo, nothing) === result.ci)
        proof = result.ci
    else
        cache = get_inference_cache(interp)
        indices = get_indices(cache, result.linfo)
        for i in length(indices):-1:1
            cached = cache.results[indices[i]]
            if cached isa LocalInferenceResult && cached.result === result
                return cached
            end
        end
        proof = LocalInferenceProof(result.valid_worlds,
            Core.svec(internal_result_edges(frame)...))
    end
    return LocalInferenceResult(result, proof, get_inference_world(interp))
end

function _complete_edge_infer(interp::AbstractInterpreter, caller::AbsIntState,
                              frame::InferenceState, result::InferenceResult,
                              method::Method, edge_ci::Union{Nothing,CodeInstance},
                              edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool)
    update_valid_age!(caller, get_inference_world(interp), frame.valid_worlds)
    isinferred = is_inferred(frame)
    call_result = nothing
    edge = edge_ci
    if isinferred
        if !result.tombstone
            call_result = completed_inference_result(interp, frame)
            update_valid_age!(caller, get_inference_world(interp),
                proof_worlds(call_result.proof))
        else
            # A limited source can still produce clean return/effect facts. Retain
            # their dependencies without exposing the tombstoned source as reusable.
            proof = LocalInferenceProof(result.valid_worlds,
                Core.svec(internal_result_edges(frame)...))
            add_inference_proof!(caller.edges, proof)
            update_valid_age!(caller, get_inference_world(interp), proof_worlds(proof))
            caller isa InferenceState && record_limited_result!(caller, result, proof)
        end
        effects = result.ipo_effects # effects are adjusted already within `finish` for ipo_effects
        if !iszero(frame.cache_mode & CACHE_MODE_GLOBAL) && isdefined(result, :ci)
            edge = result.ci
        else
            cached = get(code_cache(interp), result.linfo, nothing)
            cached isa CodeInstance && (edge = cached)
        end
    else
        # Do not expose this frame's provisional CI. The ordinary Method/MI lookup
        # edge is sufficient until the cycle resolves, and an existing published
        # target may still be reused when one was available at scheduling time.
        effects = effects_for_cycle(frame, method)
        add_cycle_backedge!(caller, frame)
    end
    # Both provisional SCC results and completed tombstones can contribute body
    # facts without a CI target or reusable local result. Their transitive proof
    # edges do not replace the dispatch dependency on this MethodInstance.
    needs_mi_edge = edge === nothing && call_result === nothing
    if edge !== nothing
        update_valid_age!(caller, get_inference_world(interp), proof_worlds(edge))
    end
    bestguess = frame.bestguess
    exc_bestguess = refine_exception_type(frame.exc_bestguess, effects)
    # Propagate newly inferred source to the inliner, allowing efficient inlining
    # without deserialization.
    # A missing target here is deliberate; preserve the cycle/limiting decision made
    # by `abstract_call_method` instead of inferring a new cycle from target absence.
    return MethodCallResult(interp, caller, method, bestguess, exc_bestguess, effects,
        edge, edgecycle, edgelimited, edgerecursed, call_result;
        force_edgecycle=false, needs_mi_edge)
end

function _schedule_edge_infer_task!(caller::AbsIntState, frame::InferenceState, result::InferenceResult,
                                    method::Method, edge_ci::Union{Nothing,CodeInstance},
                                    edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool)
    mresult = Future{MethodCallResult}()
    function get_infer_result(interp, caller)
        mresult[] = _complete_edge_infer(interp, caller, frame, result, method,
            edge_ci, edgecycle, edgelimited, edgerecursed)
        return true
    end
    push!(caller.tasks, get_infer_result)
    return mresult
end

# compute (and cache) an inferred AST and return the current best estimate of the result type
function typeinf_edge(interp::I, method::Method, @nospecialize(atype), sparams::SimpleVector, caller::AbsIntState, edgecycle::Bool, edgelimited::Bool, edgerecursed::Bool) where {I<:AbstractInterpreter}
    mi = specialize_method(method, atype, sparams)
    cache_mode = CACHE_MODE_GLOBAL # cache edge targets globally by default
    force_inline = is_stmt_inline(get_curr_ssaflag(caller))
    edge_ci = nothing
    cached, missing_source_edge = lookup_cached_edge(interp, method, mi, caller,
        force_inline, edgecycle, edgelimited, edgerecursed)
    if cached !== nothing
        return cached
    elseif missing_source_edge !== nothing
        # Reuse a sourceless result only when `mi` is already active in this
        # interpreter's inference cycle; otherwise local inference may recover source.
        if edgerecursed && find_call_cycle(interp, mi, caller) !== nothing
            return return_cached_result(interp, method, missing_source_edge, nothing, caller,
                edgecycle, edgelimited, edgerecursed)
        end
        # A globally published executable target exists, but its source was discarded.
        # Re-infer only the source/facts and certify that local work with a local proof.
        cache_mode = CACHE_MODE_LOCAL
        edge_ci = missing_source_edge
    end
    if !InferenceParams(interp).force_enable_inference && ccall(:jl_get_module_infer, Cint, (Any,), method.module) == 0
        add_remark!(interp, caller, "[typeinf_edge] Inference is disabled for the target module")
        return Future(MethodCallResult(interp, caller, method, Any, Any, Effects(), nothing, edgecycle, edgelimited, edgerecursed))
    end
    if !edgerecursed && !edgelimited
        # the callstack walk proved there is no cycle to resolve, as long as
        # `atype` was not coarsened to an on-stack specialization after that walk
        frame = false
    elseif !is_cached(caller) && frame_parent(caller) === nothing
        # this caller exists to return to the user
        # (if we asked resolve_call_cycle!, it might instead detect that there is a cycle that it can't merge)
        frame = false
    else
        frame = resolve_call_cycle!(interp, mi, caller)
    end
    if frame === false
        limited = lookup_limited_result(interp, caller, mi)
        if limited !== nothing
            return return_cached_result(interp, method, limited, edge_ci, caller,
                edgecycle, edgelimited, edgerecursed)
        end
        # completely new, but check again after reserving in the engine
        if cache_mode == CACHE_MODE_GLOBAL
            reserve_start = _time_ns() # subtract engine_reserve (thread-synchronization) time from callers to avoid double-counting
            ci_from_engine = engine_reserve(interp, mi)
            caller.time_paused += (_time_ns() - reserve_start)
            cached, missing_source_edge = lookup_cached_edge(interp, method, mi, caller,
                force_inline, edgecycle, edgelimited, edgerecursed)
            if cached !== nothing
                engine_reject(interp, ci_from_engine)
                return cached
            elseif missing_source_edge !== nothing
                engine_reject(interp, ci_from_engine)
                ci_from_engine = nothing
                cache_mode = CACHE_MODE_LOCAL
                edge_ci = missing_source_edge
            end
        else
            ci_from_engine = nothing
        end
        result = InferenceResult(mi, typeinf_lattice(interp))
        if ci_from_engine !== nothing
            result.ci = ci_from_engine
        elseif !iszero(cache_mode & CACHE_MODE_GLOBAL)
            result.ci = ccall(:jl_new_codeinst_uninit, Any, (Any, Any),
                mi, cache_owner(interp))::CodeInstance
        end
        frame = InferenceState(result, cache_mode, interp) # always use the cache for edge targets
        if frame === nothing
            add_remark!(interp, caller, "[typeinf_edge] Failed to retrieve source")
            # can't get the source for this, so we know nothing
            if ci_from_engine !== nothing
                engine_reject(interp, ci_from_engine)
            end
            return Future(MethodCallResult(interp, caller, method, Any, Any, Effects(), nothing, edgecycle, edgelimited, edgerecursed))
        end
        if caller isa AbsIntState{I}
            assign_parentchild!(frame, caller::AbsIntState{I})
            # the actual inference task for this edge is going to be scheduled within `typeinf_local` via the callstack queue
            # while splitting off the rest of the work for this caller into a separate workq thunk
            return _schedule_edge_infer_task!(caller::AbsIntState{I}, frame, result, method, edge_ci, edgecycle, edgelimited, edgerecursed)
        else
            # Cross-interpreter edge: `frame` has a different interpreter type than `caller`,
            # so it cannot share `caller.callstack` or `caller.tasks`. Infer it synchronously
            # on its own callstack and return an already-ready `Future`.
            if frame.frameid == 0
                push!(frame.callstack, frame)
                frame.cycleid = frame.frameid = 1
            end
            @assert typeinf(interp, frame)
            caller.time_caches += frame.time_caches
            caller.time_paused += frame.time_paused
            return Future(_complete_edge_infer(interp, caller, frame, result, method,
                edge_ci, edgecycle, edgelimited, edgerecursed))
        end
    elseif frame === true
        # unresolvable cycle
        add_remark!(interp, caller, "[typeinf_edge] Unresolvable cycle")
        return Future(MethodCallResult(interp, caller, method, Any, Any, Effects(), nothing, edgecycle, edgelimited, edgerecursed))
    end
    # return the current knowledge about this cycle
    frame = frame::InferenceState
    update_valid_age!(caller, get_inference_world(interp), frame.valid_worlds)
    effects = effects_for_cycle(frame, method)
    bestguess = frame.bestguess
    exc_bestguess = refine_exception_type(frame.exc_bestguess, effects)
    add_cycle_backedge!(caller, frame)
    result = frame.result
    edge = get(code_cache(interp), result.linfo, nothing)
    edge isa CodeInstance || (edge = nothing)
    if edge !== nothing
        update_valid_age!(caller, get_inference_world(interp), proof_worlds(edge))
    end
    return Future(MethodCallResult(interp, caller, method, bestguess, exc_bestguess, effects,
        edge, edgecycle, edgelimited, edgerecursed;
        force_edgecycle=false, needs_mi_edge=edge === nothing))
end

# The effects of a call into the in-progress `frame` of `method`.
# The `:terminates` effect bit must be conservatively tainted unless recursion cycle has
# been fully resolved. As for other effects, there's no need to taint them at this moment
# because they will be tainted as we try to resolve the cycle.
effects_for_cycle(frame::InferenceState, method::Method) =
    adjust_effects(Effects(frame.ipo_effects; terminates=false), method)

function cached_return_type(code::CodeInstance)
    rettype = code.rettype
    isdefined(code, :rettype_const) || return rettype
    rettype_const = code.rettype_const
    # the second subtyping/egal conditions are necessary to distinguish usual cases
    # from rare cases when `Const` wrapped those extended lattice type objects
    if isa(rettype_const, Tuple{Vector{Union{Nothing,Bool}}, Vector{Any}}) && !(Tuple{Vector{Union{Nothing,Bool}}, Vector{Any}} <: rettype)
        undefs, fields = rettype_const
        return PartialStruct(fallback_lattice, rettype, undefs, fields)
    elseif isa(rettype_const, PartialOpaque) && rettype <: Core.OpaqueClosure
        return rettype_const
    elseif isa(rettype_const, PartialTask) && rettype <: Task
        return rettype_const
    elseif isa(rettype_const, InterConditional) && rettype !== InterConditional
        return rettype_const
    elseif isa(rettype_const, InterMustAlias) && rettype !== InterMustAlias
        return rettype_const
    else
        return Const(rettype_const)
    end
end

#### entry points for inferring a MethodInstance given a type signature ####

"""
    codeinfo_for_const(interp::AbstractInterpreter, mi::MethodInstance, worlds::WorldRange, edges::SimpleVector, @nospecialize(val))

Return a fake CodeInfo that just contains `return \$val`. This function is used in various reflection APIs when asking
for the code of a function that inference has found to just return a constant. For such functions, no code is actually
stored - the constant is used directly. However, because this is an ABI implementation detail, it is nice to maintain
consistency and just synthesize a CodeInfo when the reflection APIs ask for them - this function does that.
"""
function codeinfo_for_const(::AbstractInterpreter, mi::MethodInstance, worlds::WorldRange, edges::SimpleVector, @nospecialize(val))
    method = mi.def::Method
    tree = ccall(:jl_new_code_info_uninit, Ref{CodeInfo}, ())
    tree.code = Any[ ReturnNode(quoted(val)) ]
    nargs = Int(method.nargs)
    tree.slotnames = ccall(:jl_uncompress_argnames, Vector{Symbol}, (Any,), method.slot_syms)
    tree.slotflags = fill(0x00, nargs)
    tree.ssavaluetypes = 1
    tree.debuginfo = DebugInfo(mi)
    tree.ssaflags = [IR_FLAG_NULL]
    tree.rettype = Core.Typeof(val)
    tree.min_world = first(worlds)
    tree.max_world = last(worlds)
    tree.edges = edges
    tree.nargs = UInt(nargs)
    tree.isva = method.isva
    set_inlineable!(tree, true)
    tree.parent = mi
    return tree
end

result_is_constabi(interp::AbstractInterpreter, result::InferenceResult) =
    may_discard_trees(interp) && is_result_constabi_eligible(result)

# compute an inferred AST and return type
typeinf_code(interp::AbstractInterpreter, match::MethodMatch, run_optimizer::Bool) =
    typeinf_code(interp, specialize_method(match), run_optimizer)
typeinf_code(interp::AbstractInterpreter, method::Method, @nospecialize(atype), sparams::SimpleVector,
             run_optimizer::Bool) =
    typeinf_code(interp, specialize_method(method, atype, sparams), run_optimizer)
function typeinf_code(interp::AbstractInterpreter, mi::MethodInstance, run_optimizer::Bool)
    frame = typeinf_frame(interp, mi, run_optimizer)
    frame === nothing && return nothing
    return frame.src
end

"""
    typeinf_ircode(interp::AbstractInterpreter, match::MethodMatch,
                   optimize_until::Union{Int,String,Nothing}) -> (ir::Union{IRCode,Nothing}, returntype::Type)
    typeinf_ircode(interp::AbstractInterpreter,
                   method::Method, atype, sparams::SimpleVector,
                   optimize_until::Union{Int,String,Nothing}) -> (ir::Union{IRCode,Nothing}, returntype::Type)
    typeinf_ircode(interp::AbstractInterpreter, mi::MethodInstance,
                   optimize_until::Union{Int,String,Nothing}) -> (ir::Union{IRCode,Nothing}, returntype::Type)

Infer a `method` and return an `IRCode` with inferred `returntype` on success.
"""
typeinf_ircode(interp::AbstractInterpreter, match::MethodMatch,
               optimize_until::Union{Int,String,Nothing}) =
    typeinf_ircode(interp, specialize_method(match), optimize_until)
typeinf_ircode(interp::AbstractInterpreter, method::Method, @nospecialize(atype), sparams::SimpleVector,
               optimize_until::Union{Int,String,Nothing}) =
    typeinf_ircode(interp, specialize_method(method, atype, sparams), optimize_until)
function typeinf_ircode(interp::AbstractInterpreter, mi::MethodInstance,
                        optimize_until::Union{Int,String,Nothing})
    frame = typeinf_frame(interp, mi, false)
    if frame === nothing
        return nothing, Any
    end
    (; result) = frame
    opt = OptimizationState(frame, interp)
    ir = run_passes_ipo_safe(opt.src, opt, optimize_until)
    rt = widenconst(ignorelimited(result.result))
    return ir, rt
end

# compute an inferred frame
typeinf_frame(interp::AbstractInterpreter, match::MethodMatch, run_optimizer::Bool) =
    typeinf_frame(interp, specialize_method(match), run_optimizer)
typeinf_frame(interp::AbstractInterpreter, method::Method, @nospecialize(atype), sparams::SimpleVector,
              run_optimizer::Bool) =
    typeinf_frame(interp, specialize_method(method, atype, sparams), run_optimizer)
function typeinf_frame(interp::AbstractInterpreter, mi::MethodInstance, run_optimizer::Bool)
    result = InferenceResult(mi, typeinf_lattice(interp))
    frame = InferenceState(result, #=cache_mode=#:no, interp)
    frame === nothing && return nothing
    typeinf(interp, frame)
    is_inferred(frame) || return nothing
    if run_optimizer
        if result_is_constabi(interp, frame.result)
            rt = frame.result.result::Const
            edges = materialize_inference_edges(frame.edges)
            src = codeinfo_for_const(interp, frame.linfo, frame.valid_worlds, edges, rt.val)
        else
            opt = OptimizationState(frame, interp)
            optimize(interp, opt, frame.result)
            src = ir_to_codeinf!(opt, frame, materialize_inference_edges(opt.inlining.edges))
        end
        result.src = frame.src = src
    end
    return frame
end

# N.B.: These need to be aligned with the C side headers
"""
    SOURCE_MODE_NOT_REQUIRED

Indicates to inference that the source is not required and the only fields of
the resulting `CodeInstance` that the caller is interested in are return or
exception types and IPO effects. Inference is still free to create source for
it or add it to the JIT even, but is not required or expected to do so.
"""
const SOURCE_MODE_NOT_REQUIRED = 0x0

"""
    SOURCE_MODE_ABI

Indicates to inference that it should return a CodeInstance that can
be `->invoke`'d (because it has already been compiled).
"""
const SOURCE_MODE_ABI = 0x1

"""
    SOURCE_MODE_GET_SOURCE

Indicates to inference that it should return a CodeInstance after it has
prepared interp to be able to provide source code for it.
"""
const SOURCE_MODE_GET_SOURCE = 0xf

"""
    ci_has_abi(interp::AbstractInterpreter, code::CodeInstance)

Determine whether this CodeInstance is something that could be invoked if
interp gave it to the runtime system (either because it already has an ->invoke
ptr, or because interp has source that could be compiled).
"""
function ci_has_abi(interp::AbstractInterpreter, code::CodeInstance)
    (@atomic :acquire code.invoke) !== C_NULL && return true
    return ci_has_source(interp, code)
end

"""
    ci_has_source(interp::AbstractInterpreter, code::CodeInstance)

Determine whether this CodeInstance is something that will return something
compileable by ci_get_source.
"""
function ci_has_source(interp::AbstractInterpreter, code::CodeInstance)
    codegen = codegen_cache(interp)
    codegen === nothing && return false
    use_const_api(code) && return true
    inf = get(codegen, code, nothing)
    inf === nothing || return true
    inf = @atomic :monotonic code.inferred
    if isa(inf, String)
        inf = _uncompressed_ir(code, inf)
    end
    if isa(inf, CodeInfo)
        codegen[code] = inf
        return true
    end
    return false
end

# Get source if available for inlining, otherwise return nothing
# populates codegen cache for code, if successful
function ci_get_source(interp::AbstractInterpreter, code::CodeInstance, @nospecialize src)
    codegen = codegen_cache(interp)
    if codegen !== nothing
        inf = get(codegen, code, nothing)
        inf === nothing || return inf
    end
    if use_const_api(code)
        return codeinfo_for_const(interp, get_ci_mi(code), WorldRange(code.min_world, code.max_world), code.edges, code.rettype_const)
    end
    if isa(src, String)
        src = _uncompressed_ir(code, src)
    end
    if isa(src, CodeInfo)
        if codegen !== nothing
            codegen[code] = src
        end
        return src
    elseif isa(src, IRCode)
        error("IRCode is unexpected")
    end
    return nothing
end

function ci_get_source(interp::AbstractInterpreter, code::CodeInstance)
    return ci_get_source(interp, code, isdefined(code, :inferred) ? code.inferred : nothing)
end

function ci_has_invoke(code::CodeInstance)
    return (@atomic :monotonic code.invoke) !== C_NULL
end

const CI_FLAGS_FROM_IMAGE = 0b0100
function ci_from_image(code::CodeInstance)
    return (@atomic :monotonic code.flags) & CI_FLAGS_FROM_IMAGE != 0
end

function ci_meets_requirement(interp::AbstractInterpreter, code::CodeInstance, source_mode::UInt8)
    source_mode == SOURCE_MODE_NOT_REQUIRED && return true
    source_mode == SOURCE_MODE_ABI && return ci_has_abi(interp, code)
    source_mode == SOURCE_MODE_GET_SOURCE && return ci_has_source(interp, code)
    return false
end

function ci_worlds_cover(code::CodeInstance, valid_worlds::WorldRange)
    min_world = @atomic :acquire code.min_world
    max_world = @atomic :acquire code.max_world
    return min_world <= first(valid_worlds) && last(valid_worlds) <= max_world
end

function ci_cache_head(mi::MethodInstance)
    isdefined(mi, :cache, :acquire) || return nothing
    return @atomic :acquire mi.cache
end

function ci_cache_next(code::CodeInstance)
    isdefined(code, :next, :acquire) || return nothing
    return @atomic :acquire code.next
end

function find_cached_ci(interp::AbstractInterpreter, mi::MethodInstance,
                        valid_worlds::WorldRange, source_mode::UInt8)
    cache = code_cache(interp, valid_worlds)
    return find_cached_ci(interp, cache, mi, valid_worlds, source_mode)
end

function find_cached_ci(interp::AbstractInterpreter, cache, mi::MethodInstance,
                        valid_worlds::WorldRange, source_mode::UInt8)
    code = get(cache, mi, nothing)
    if (code isa CodeInstance &&
            ci_worlds_cover(code, valid_worlds) &&
            isdefined(code, :inferred, :acquire) &&
            ci_meets_requirement(interp, code, source_mode))
        return code
    end
    return nothing
end

function find_cached_ci(interp::AbstractInterpreter, cache::OverlayCodeCache,
                        mi::MethodInstance, valid_worlds::WorldRange, source_mode::UInt8)
    return find_cached_ci(interp, cache.globalcache, mi, valid_worlds, source_mode)
end

function find_cached_ci(interp::AbstractInterpreter, cache::InternalCodeCache,
                        mi::MethodInstance, valid_worlds::WorldRange, source_mode::UInt8)
    # `jl_rettype_inferred` returns the first inferred CI spanning the requested
    # worlds, without considering whether it carries source or an ABI. Once a
    # source-less CI is at the head of the native cache, repeatedly looking only at
    # that entry would publish a new source-capable CI for every ABI/source request.
    # Walk the native cache chain to find the first entry that satisfies the full
    # request. Cache wrappers dispatch back to this implementation through their
    # underlying global cache. A concurrent `jl_mi_cache_insert` may briefly make
    # the chain circular while moving an existing CI; like the C-side walkers
    # (e.g. `jl_get_ci_equiv`), keep following `next` until the writer's fixup
    # store lands.
    code = ci_cache_head(mi)
    while code !== nothing
        if (ci_worlds_cover(code, valid_worlds) &&
                code.owner === cache.owner &&
                isdefined(code, :inferred, :acquire) &&
                ci_meets_requirement(interp, code, source_mode))
            return code
        end
        code = ci_cache_next(code)
    end
    return nothing
end

function ci_is_equivalent_winner(candidate::CodeInstance, ci::CodeInstance,
                                 valid_worlds::WorldRange)
    return (candidate !== ci &&
        ci_worlds_cover(candidate, valid_worlds) &&
        candidate.def === ci.def &&
        candidate.owner === ci.owner &&
        isdefined(candidate, :inferred, :acquire) &&
        isdefined(candidate, :rettype) &&
        candidate.rettype === ci.rettype)
end

function find_equivalent_cached_ci(interp::AbstractInterpreter, cache,
                                   ci::CodeInstance, valid_worlds::WorldRange)
    candidate = get(cache, get_ci_mi(ci), nothing)
    return (candidate isa CodeInstance &&
        ci_is_equivalent_winner(candidate, ci, valid_worlds)) ? candidate : nothing
end

function find_equivalent_cached_ci(interp::AbstractInterpreter,
                                   cache::OverlayCodeCache, ci::CodeInstance,
                                   valid_worlds::WorldRange)
    return find_equivalent_cached_ci(
        interp, cache.globalcache, ci, valid_worlds)
end

function find_equivalent_cached_ci(::AbstractInterpreter,
                                   ::InternalCodeCache, ci::CodeInstance,
                                   valid_worlds::WorldRange)
    candidate = ci_cache_head(get_ci_mi(ci))
    while candidate !== nothing
        ci_is_equivalent_winner(candidate, ci, valid_worlds) && return candidate
        candidate = ci_cache_next(candidate)
    end
    return nothing
end

function find_equivalent_cached_ci(interp::AbstractInterpreter, ci::CodeInstance,
                                   valid_worlds::WorldRange)
    cache = code_cache(interp, valid_worlds)
    return find_equivalent_cached_ci(interp, cache, ci, valid_worlds)
end

function find_local_cached_ci(interp::AbstractInterpreter, mi::MethodInstance,
                              valid_worlds::WorldRange, source_mode::UInt8)
    cache = get_inference_cache(interp)
    indices = get_indices(cache, mi)
    world = get_inference_world(interp)::UInt
    for i in length(indices):-1:1
        cached = cache.results[indices[i]]
        cached isa LocalInferenceResult || continue
        result = cached.result
        result.overridden_by_const === nothing || continue
        result.cache_world == world || continue
        world in proof_worlds(cached.proof) || continue
        isdefined(result, :ci) || continue
        code = result.ci
        if (ci_worlds_cover(code, valid_worlds) &&
                isdefined(code, :inferred, :acquire) &&
                ci_meets_requirement(interp, code, source_mode))
            return code
        end
    end
    return nothing
end

function find_typeinf_cached_ci(interp::AbstractInterpreter, mi::MethodInstance,
                                valid_worlds::WorldRange, source_mode::UInt8)
    code = find_cached_ci(interp, mi, valid_worlds, source_mode)
    code === nothing || return code
    return find_local_cached_ci(interp, mi, valid_worlds, source_mode)
end

# compute (and cache) an inferred AST and return type
function typeinf_ext(interp::AbstractInterpreter, mi::MethodInstance, source_mode::UInt8)
    start_time = ccall(:jl_typeinf_timing_begin, UInt64, ())
    valid_worlds = WorldRange(get_inference_world(interp)::UInt)
    let code = find_typeinf_cached_ci(interp, mi, valid_worlds, source_mode)
        if code !== nothing
            ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
            return code
        end
    end
    def = mi.def
    ci = engine_reserve(interp, mi)
    # check cache again if it is still new after reserving in the engine
    let code = find_typeinf_cached_ci(interp, mi, valid_worlds, source_mode)
        if code !== nothing
            engine_reject(interp, ci)
            ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
            return code
        end
    end
    if !InferenceParams(interp).force_enable_inference
        if isa(def, Method) && ccall(:jl_get_module_infer, Cint, (Any,), def.module) == 0
            src = retrieve_code_info(mi, get_inference_world(interp))
            if src isa CodeInfo
                finish!(interp, mi, ci, src)
            else
                engine_reject(interp, ci)
                ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
                return nothing
            end
            ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
            return ci
        end
    end
    result = InferenceResult(mi, typeinf_lattice(interp))
    result.ci = ci
    frame = InferenceState(result, #=cache_mode=#:global, interp)
    if frame === nothing
        engine_reject(interp, ci)
        ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
        return nothing
    end
    typeinf(interp, frame)
    ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)

    publication_winner = result.replacement_ci
    ci = if (publication_winner !== nothing &&
             ci_meets_requirement(interp, publication_winner, source_mode))
        publication_winner
    else
        result.ci
    end
    codegen = codegen_cache(interp)
    @assert frame.cache_mode != CACHE_MODE_NULL
    @assert isdefined(ci, :inferred) "interpreter did not fulfill our expectations"
    @assert codegen === nothing || ci_meets_requirement(interp, ci, source_mode)
    if ci === result.ci
        @assert is_result_constabi_eligible(result) || codegen === nothing || haskey(codegen, ci)
        @assert is_result_constabi_eligible(result) == use_const_api(ci)
    end
    return ci
end

"""
    typeinf_ext(interp::AbstractInterpreter, result::InferenceResult, root_owner,
                source_mode::UInt8) -> Union{CodeInstance, Nothing}

Infer `result` as a root of its own, typically with argument types overridden by
constants (`result.overridden_by_const`), and return its `CodeInstance`. Unlike a
constant-propagated result, that `CodeInstance` carries the edges and valid worlds of
this inference, and is cached for later use. It is looked up, reserved and published
under `root_owner`, while callees are cached under `cache_owner(interp)` as usual.

Lookups only compare the owner and the `MethodInstance`, so `root_owner` must be
dedicated to this root: distinct from `cache_owner(interp)`, and identifying both that
owner and the argument types of `result`, e.g. by containing them. Owners are compared
with `===`, also when the `CodeInstance` was loaded from a package image, so a root is
only found there again if the caller can reconstruct an `===` owner, e.g. an immutable
value with immutable contents. The `CodeInstance` is only valid for the seeded
arguments. `result` must be fresh, and not for the method's `unspecialized` instance,
whose code the runtime may call without checking its owner. Returns `nothing` if
inference failed.

As inference reserves a root by the identity of its owner, callers that infer the same
root concurrently with separately constructed, equal owners must serialize these calls
to get a single `CodeInstance`.
"""
function typeinf_ext(interp::AbstractInterpreter, result::InferenceResult,
                     @nospecialize(root_owner), source_mode::UInt8)
    @assert !isdefined(result, :ci) "`result` has already been inferred"
    @assert root_owner !== nothing && root_owner !== cache_owner(interp) "`root_owner` must be dedicated to the root"
    mi = result.linfo
    start_time = ccall(:jl_typeinf_timing_begin, UInt64, ())
    valid_worlds = WorldRange(get_inference_world(interp)::UInt)
    cache = InternalCodeCache(root_owner, valid_worlds)
    let code = find_cached_ci(interp, cache, mi, valid_worlds, source_mode)
        if code !== nothing
            ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
            return code
        end
    end
    ci = engine_reserve(mi, root_owner)
    # `result` refers to `ci` once inference starts, so make sure the reservation is
    # released even if it fails
    try
        # check cache again if it is still new after reserving in the engine
        code = find_cached_ci(interp, cache, mi, valid_worlds, source_mode)
        code === nothing || return code
        def = mi.def
        if (!InferenceParams(interp).force_enable_inference && isa(def, Method) &&
                ccall(:jl_get_module_infer, Cint, (Any,), def.module) == 0)
            # without inference, there are no constants to propagate
            return nothing
        end
        result.ci = ci
        frame = InferenceState(result, CACHE_MODE_ROOT, interp)
        frame === nothing && return nothing
        typeinf(interp, frame)
        # a limited result is not published
        iszero(frame.cache_mode & CACHE_MODE_ROOT) && return nothing
        codegen = codegen_cache(interp)
        @assert isdefined(ci, :inferred) "interpreter did not fulfill our expectations"
        @assert codegen === nothing || ci_meets_requirement(interp, ci, source_mode)
        return ci
    finally
        engine_reject(interp, ci) # a no-op after successful inference
        ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start_time, 0)
    end
end

# compute (and cache) an inferred AST and return the inferred return type
function typeinf_type(interp::AbstractInterpreter, method::Method, @nospecialize(atype), sparams::SimpleVector)
    if contains_is(unwrap_unionall(atype).parameters, Union{})
        return Union{} # don't ask: it does weird and unnecessary things, if it occurs during bootstrap
    end
    return typeinf_type(interp, specialize_method(method, atype, sparams))
end
typeinf_type(interp::AbstractInterpreter, match::MethodMatch) =
    typeinf_type(interp, specialize_method(match))
function typeinf_type(interp::AbstractInterpreter, mi::MethodInstance)
    ci = typeinf_ext(interp, mi, SOURCE_MODE_NOT_REQUIRED)
    ci isa CodeInstance || return nothing
    return ci.rettype
end

# Resolve a call, as described by `argtype` to a single matching
# Method and return a compilable MethodInstance for the call, if
# it will be runtime-dispatched to exactly that MethodInstance
function compileable_specialization_for_call(interp::AbstractInterpreter, @nospecialize(argtype))
    mt = ccall(:jl_method_table_for, Any, (Any,), argtype)
    if mt === nothing
        # this would require scanning all method tables, so give up instead
        return nothing
    end

    matches = findall(argtype, method_table(interp); limit = 1)
    matches === nothing && return nothing
    length(matches.matches) == 0 && return nothing
    return compileable_specialization_for_match(only(matches.matches)::MethodMatch)
end

# Return the compilable MethodInstance that every call dispatched to `match` will be
# runtime-dispatched to, if there is exactly one
function compileable_specialization_for_match(match::MethodMatch)
    compileable_atype = get_compileable_sig(match.method, match.spec_types, match.sparams)
    compileable_atype === nothing && return nothing
    if match.spec_types !== compileable_atype
        (_, sparams) = typeintersect_env(compileable_atype, match.method.sig)
        mi = specialize_method(match.method, compileable_atype, sparams)
    else
        mi = specialize_method(match.method, compileable_atype, match.sparams)
    end

    return mi
end

# Find all methods for `T <: ftyp` and return each paired with its unique
# compileable specialization, if one could be resolved.
function _compileable_methods(table::MethodTableView, @nospecialize(ftyp))
    result = findall(Tuple{ftyp}, table)
    result === nothing && return nothing
    matches = Pair{Method,Union{Nothing,MethodInstance}}[]
    for match in result.matches
        match = match::MethodMatch
        push!(matches, match.method => compileable_specialization_for_match(match))
    end
    return matches
end

const QueueItems = Union{CodeInstance,MethodInstance,SimpleVector}

struct CompilationQueue{I<:AbstractInterpreter}
    tocompile::Vector{QueueItems}
    inspected::IdSet{QueueItems}
    interp::I

    CompilationQueue(; interp::I) where {I<:AbstractInterpreter} =
        new{I}(QueueItems[], IdSet{QueueItems}(), interp)
end

Base.push!(queue::CompilationQueue, item) = push!(queue.tocompile, item)
Base.append!(queue::CompilationQueue, items) = append!(queue.tocompile, items)
Base.pop!(queue::CompilationQueue) = pop!(queue.tocompile)
Base.empty!(queue::CompilationQueue) = (empty!(queue.tocompile); empty!(queue.inspected))
markinspected!(queue::CompilationQueue, item) = push!(queue.inspected, item)
isinspected(queue::CompilationQueue, item) = item in queue.inspected
Base.isempty(queue::CompilationQueue) = isempty(queue.tocompile)

function has_valid_abi_sparams(mi::MethodInstance)
    isa(mi.specTypes, UnionAll) && return false
    def = mi.def
    isa(def, Method) || return true
    unionall_depth(def.sig) == length(mi.sparam_vals) || return false
    for i = 1:length(mi.sparam_vals)
        sp = mi.sparam_vals[i]
        if isa(sp, SimpleVector) || isvarargtype(sp)
            return false
        end
    end
    return true
end

# The runner of a `Threads.@threads` loop is not specialized on the loop body, so its tasks
# call the body through a dynamic dispatch, which `--trim` cannot follow. So at each call of
# the runner, where the body type is known, return the signature of that body call for the
# trim compiler to compile and verify. Return `nothing` for any other invoke.
function threads_deferred_call_type(stmt::Expr, ci::CodeInfo, sptypes::Vector{VarState})
    length(stmt.args) == 4 || return nothing
    edge = stmt.args[1]
    def = edge isa CodeInstance ? get_ci_mi(edge).def : edge isa MethodInstance ? edge.def : nothing
    def isa Method || return nothing
    is_base_threads_method(def, :threading_run) || return nothing
    ft = argextype(stmt.args[3], ci, sptypes)
    return argtypes_to_type(Any[ft, Int])
end

# Identified by name rather than through the `Base.Threads` binding, which does not exist
# in the world this code is compiled in.
function is_base_threads_method(def::Method, name::Symbol)
    m = def.module
    return def.name === name && nameof(m) === :Threads && parentmodule(m) === Base
end

is_threads_call_def(@nospecialize def) = def isa Method && is_base_threads_method(def, :_threads_call)

function _libdl_dlopen()
    dlopen_ptr = unsafe_load(cglobal(:jl_libdl_dlopen_func, Ptr{Cvoid}))
    dlopen_ptr == C_NULL && return nothing # Libdl was never loaded
    dlopen_fn = unsafe_load(cglobal(:jl_libdl_dlopen_func, Any))
    return dlopen_fn
end

# The type of element `i` of a foreigncall / foreignglobal spec when the symbol is looked up
# (see `jl_lookup_foreignsymbol`)
function foreignsymbol_argextype(spec::Expr, i::Int, ci::CodeInfo)
    x = spec.args[i]
    x isa Core.BindingPartition && return partition_rt(x)
    x isa GlobalRef && return globalref_rt(x, ci)
    x isa QuoteNode && return Const(x.value)
    (x isa Expr || x isa SSAValue || x isa Argument || x isa SlotNumber) && return Any
    return Const(x)
end

# Returns the type of library that a foreigncall / foreignglobal spec (aka foreignsymbol)
# makes the runtime `dlopen(lib)` on first use, or `nothing` if no such call is made
function foreign_library_type(@nospecialize(spec), ci::CodeInfo)
    isexpr(spec, :tuple) || return nothing # a function pointer
    length(spec.args) == 1 && return nothing # no library
    library_type = widenconst(foreignsymbol_argextype(spec, 2, ci))
    library_type <: Union{Symbol,String} && return nothing # resolved natively by the runtime
    return library_type
end

"""
    stmts_likely_to_run(code::Vector{Any}) -> Vector{Bool}

Whether each statement of `code` is likely to run whenever the code does, unless something
throws first. A block is likely to run if every path from the entry to a return passes through
it. Loops are assumed to complete at least one iteration: a loop entered from a block that is
likely to run is likely to run, and so is each block of its body that every path from its
header back to the header passes through. Blocks that throw, and branches that may not be
taken, in a loop or not, are not likely to run. Leaving a loop early, by a `break` or `return`
that may not be taken, is ignored: the rest of the iteration is still likely to run.
"""
function stmts_likely_to_run(code::Vector{Any})
    blocks = compute_basic_blocks(code).blocks
    nblocks = length(blocks)
    likely = fill(false, nblocks)
    domtree = construct_domtree(blocks)
    # The blocks that every path from the entry to a return passes through are those that
    # dominate every block that returns. If no block returns, the code always throws, and the
    # blocks that throw count instead.
    exits = Int[]
    for throws in (false, true)
        for b = 1:nblocks
            bb_unreachable(domtree, b) && continue
            term = code[last(blocks[b].stmts)]
            if throws ? isempty(blocks[b].succs) : isa(term, ReturnNode) && isdefined(term, :val)
                push!(exits, b)
            end
        end
        isempty(exits) || break
    end
    mark_dominators!(likely, domtree, exits, 1)
    # The latches of each loop header: the blocks with a back edge to it
    latches = [Int[] for _ = 1:nblocks]
    for latch = 1:nblocks
        bb_unreachable(domtree, latch) && continue
        for header in blocks[latch].succs
            dominates(domtree, header, latch) && push!(latches[header], latch)
        end
    end
    # A loop runs if it is entered from a block that is likely to run, even if the branch into
    # it (such as the check that a `for` loop's iterator is not empty) is conditional. That
    # can make a loop nested in it likely to run too. Of its body, the blocks that every path
    # from the header back to it passes through run: those that dominate all of its latches.
    done = fill(false, nblocks)
    changed = true
    while changed
        changed = false
        for header = 1:nblocks
            (done[header] || isempty(latches[header])) && continue
            if !likely[header]
                for pred in blocks[header].preds
                    if pred != 0 && likely[pred] && !dominates(domtree, header, pred)
                        likely[header] = true
                        break
                    end
                end
                likely[header] || continue
            end
            done[header] = changed = true
            mark_dominators!(likely, domtree, latches[header], header)
        end
    end
    stmts = fill(false, length(code))
    for b = 1:nblocks
        likely[b] || continue
        for i in blocks[b].stmts
            stmts[i] = true
        end
    end
    return stmts
end

# Mark the blocks that dominate all of `targets`, up to and including `top`, which dominates
# them all (just `top` if there are no targets)
function mark_dominators!(likely::Vector{Bool}, domtree::DomTree, targets::Vector{Int}, top::Int)
    isempty(targets) && return (likely[top] = true; likely)
    b = targets[1]
    for i = 2:length(targets)
        b = nearest_common_dominator(domtree, b, targets[i])
    end
    while true
        likely[b] = true
        b == top && break
        b = domtree.idoms_bb[b]
    end
    return likely
end

# Whether `edge` is a CodeInstance of another owner. The JIT can only compile native code when
# it is first called (see `emit_deferred_trampolines`): the runtime has no way to ask another
# owner for code, so calling such a CodeInstance fails unless it was compiled with its caller.
is_foreign_codeinst(@nospecialize edge) = edge isa CodeInstance && edge.owner !== nothing

# collect a list of all code that is needed along with CodeInstance to codegen it fully
# (with `likely_to_run`, only the callees of `:invoke` statements that are likely to run, so
# that the others are compiled when first called)
function collectinvokes!(workqueue::CompilationQueue, ci::CodeInfo, sptypes::Vector{VarState};
                         invokelatest_queue::Union{CompilationQueue,Nothing} = nothing,
                         trim::Bool = false,
                         external_linkage::Bool = false,
                         likely_to_run::Union{Vector{Bool},Nothing} = nothing,
                         deferred::Vector{Any} = Any[])
    src = ci.code
    for i = 1:length(src)
        stmt = src[i]
        isexpr(stmt, :(=)) && (stmt = stmt.args[2])
        if isexpr(stmt, :invoke) && likely_to_run !== nothing && !likely_to_run[i] &&
                !is_foreign_codeinst(stmt.args[1])
            # leave it to be compiled when first called, through a trampoline
            push!(deferred, stmt.args[1])
        elseif isexpr(stmt, :invoke) || isexpr(stmt, :invoke_modify)
            edge = stmt.args[1]
            # If this CodeInstance is already compiled in the image, and we can
            # link to it, we should do that instead of compiling it again.  With
            # invoke_modify, we need to compile it regardless.
            if edge isa CodeInstance && has_valid_abi_sparams(get_ci_mi(edge)) &&
                    (isexpr(stmt, :invoke_modify) ||
                     !(external_linkage && ci_from_image(edge) && ci_has_invoke(edge)))
                push!(workqueue, edge)
            elseif trim && edge isa MethodInstance && has_valid_abi_sparams(edge)
                # without a JIT, the callee for which inlining had no code must be compiled now
                push!(workqueue, edge)
            end
        end
        if invokelatest_queue !== nothing && isexpr(stmt, :invoke)
            atype = threads_deferred_call_type(stmt, ci, sptypes)
            if atype !== nothing
                mi = compileable_specialization_for_call(invokelatest_queue.interp, atype)
                mi === nothing || push!(invokelatest_queue, mi)
            end
        end
        if trim && (isexpr(stmt, :foreigncall) || isexpr(stmt, :foreignglobal))
            # Enqueue (in this world) for `--trim`, but not otherwise since
            # this callback is relatively unlikely to run in any given world
            library_type = foreign_library_type(stmt.args[1], ci)
            dlopen_fn = library_type === nothing ? nothing : _libdl_dlopen()
            if dlopen_fn !== nothing
                atype = Tuple{typeof(dlopen_fn), library_type}
                mi = compileable_specialization_for_call(workqueue.interp, atype)
                mi === nothing || push!(workqueue, mi)
            end
        end

        invokelatest_queue === nothing && continue
        if isexpr(stmt, :call)
            farg = stmt.args[1]
            !applicable(argextype, farg, ci, sptypes) && continue # TODO: Why is this failing during bootstrap
            ftyp = argextype_widened(farg, ci, sptypes)

            if ftyp === typeof(Core.finalizer) && 3 <= length(stmt.args) <= 5
                finalizer = argextype(stmt.args[2], ci, sptypes)
                obj = argextype(stmt.args[3], ci, sptypes)
                atype = argtypes_to_type(Any[finalizer, obj])
            else
                # No dynamic dispatch to resolve / enqueue
                continue
            end
        elseif isexpr(stmt, :cfunction) && length(stmt.args) == 5
            (_, f, _, at, _) = stmt.args
            linfo = ci.parent

            linfo isa MethodInstance || continue
            at isa SimpleVector || continue

            ft = argextype(f, ci, sptypes)
            argtypes = Any[ft]
            for i = 1:length(at)
                push!(argtypes, sp_type_rewrap(at[i], linfo, #= isreturn =# false))
            end
            atype = argtypes_to_type(argtypes)
        elseif isexpr(stmt, :new)
            # When creating a struct of Function type, check to see if we should
            # proactively compile the lambda
            t, _, _, _ = instanceof_tfunc(argextype(stmt.args[1], ci, sptypes))
            t <: Function || continue
            atype = Tuple{t, Vararg}
        else
            # TODO: handle other StmtInfo like OpaqueClosure?
            continue
        end
        let workqueue = invokelatest_queue
            # make a best-effort attempt to enqueue the relevant code for the dynamic invokelatest call
            mi = compileable_specialization_for_call(workqueue.interp, atype)
            mi === nothing && continue

            push!(workqueue, mi)
        end
    end
end

"""
    jit_cache_root!(cache, ci::CodeInstance)

Establish a GC root for `ci` that is adequate for handing it to the JIT.

The JIT retains raw, non-GC-visible pointers to every CodeInstance it emits code
for (in its symbol table and in the debuginfo address map used for backtraces
and profiling), for the lifetime of the process. Every CodeInstance passed to
`jl_add_codeinsts_to_jit` must therefore remain GC-reachable permanently.
[`add_codeinsts_to_jit!`](@ref) calls this function for each CodeInstance it is
about to emit that is not already rooted through the native `mi.cache` chain
(which guarantees the required lifetime on its own); the executable cache that
holds the CodeInstance is responsible for guaranteeing an equivalent lifetime.

The generic fallback conservatively promotes the CodeInstance to a global root,
which matches the lifetime of the code emitted for it (JIT code is never
freed). A custom cache whose entries are process-rooted by other means may
override this with a no-op.
"""
function jit_cache_root!(cache, ci::CodeInstance)
    ccall(:jl_as_global_root, Any, (Any, Cint), ci, 1)
    return nothing
end
# Entries in the native `mi.cache` chain are already rooted for the lifetime of
# the process through their MethodInstance.
jit_cache_root!(::InternalCodeCache, ::CodeInstance) = nothing
jit_cache_root!(cache::OverlayCodeCache, ci::CodeInstance) =
    jit_cache_root!(cache.globalcache, ci)

function add_codeinsts_to_jit!(interp::AbstractInterpreter, ci, source_mode::UInt8)
    source_mode == SOURCE_MODE_ABI || return ci
    ci isa CodeInstance && !ci_has_invoke(ci) || return ci
    codegen = codegen_cache(interp)
    codegen === nothing && return ci
    workqueue = CompilationQueue(; interp)
    push!(workqueue, ci)
    codeinsts, srcs, deferred = Any[], Any[], Any[]
    eager = IdSet{Any}()
    stubbed = Any[] # what `eager` code from the code cache calls through a trampoline
    # Compile along with `ci` only the code likely to run when it does; a callee called only
    # where it might not run is compiled the first time it is called. Also when generating
    # a package image: what goes into it is decided by what was inferred, not by what the
    # JIT compiled while its workload ran. Not when building a system image.
    defer = iszero(ccall(:jl_generating_output, Cint, ())) || JLOptions().incremental != 0
    while !isempty(workqueue)
        # ci_has_real_invoke(ci) && return ci # optimization: cease looping if ci happens to get compiled (not just jl_fptr_wait_for_compiled, but fully jl_is_compiled_codeinst)
        callee = pop!(workqueue)
        isinspected(workqueue, callee) && continue
        if ci_has_invoke(callee)
            # code from the code cache is linked along with other code, which may have left
            # its callees to be compiled when first called
            if callee in eager
                markinspected!(workqueue, callee)
                r = ccall(:jl_codecache_link_record, Any, (Any,), callee)
                r isa LinkRecord && push_linked!(workqueue, eager, stubbed, r, true)
            end
            continue
        end
        if !has_valid_abi_sparams(get_ci_mi(callee))
            markinspected!(workqueue, callee)
            continue
        end
        let cached = ccall(:jl_get_ci_equiv, Any, (Any, UInt), callee, get_inference_world(workqueue.interp)::UInt)::CodeInstance
            if cached !== callee
                markinspected!(workqueue, callee)
                continue
            end
        end
        # an earlier session may have left its object in the code cache
        load_linked_code!(interp, callee)
        let r = ccall(:jl_add_codeinst_from_cache, Any, (Any,), callee)
            if r isa LinkRecord
                markinspected!(workqueue, callee)
                push_linked!(workqueue, eager, stubbed, r, callee in eager)
                continue
            end
        end
        src = ci_get_source(interp, callee)
        if !isa(src, CodeInfo)
            newcallee = typeinf_ext(workqueue.interp, callee.def, source_mode) # always SOURCE_MODE_ABI
            if newcallee isa CodeInstance
                callee === ci && (ci = newcallee) # ci stopped meeting the requirements after typeinf_ext last checked, try again with newcallee
                callee in eager && push!(eager, newcallee)
                push!(workqueue, newcallee)
            end
            if newcallee !== callee
                markinspected!(workqueue, callee)
            end
            continue
        end
        markinspected!(workqueue, callee)
        mi = get_ci_mi(callee)
        sptypes = sptypes_from_meth_instance(mi)
        # `@force_compile` (as in `@time` and `@allocated`) asks for what a function calls to
        # be compiled before it runs, so that none of the compiling happens in what they
        # measure: nothing reached from it is deferred
        lazy = defer && !(callee in eager || has_force_compile(src))
        queued = length(workqueue.tocompile)
        collectinvokes!(workqueue, src, sptypes;
                        likely_to_run = lazy ? stmts_likely_to_run(src.code) : nothing, deferred)
        if defer && !lazy
            for i = queued+1:length(workqueue.tocompile)
                push!(eager, workqueue.tocompile[i])
            end
        end
        if iszero(ccall(:jl_mi_cache_has_ci, Cint, (Any, Any), mi, callee))
            valid_worlds = WorldRange(get_inference_world(workqueue.interp)::UInt)
            cached = find_equivalent_cached_ci(
                workqueue.interp, callee, valid_worlds)
            if cached === nothing
                # make sure callee is cached, as required by jl_add_codeinsts_to_jit
                code_cache(workqueue.interp)[mi] = callee
            else
                # use an existing CI from the cache, if there is available one that is compatible
                callee === ci && (ci = cached)
                callee = cached
            end
            # `callee` is about to be emitted while absent from the native
            # `mi.cache` chain; the executable cache it lives in must root it
            # for the lifetime of the process (see `jit_cache_root!`).
            jit_cache_root!(code_cache(workqueue.interp), callee)
        end
        push!(codeinsts, callee)
        push!(srcs, src)
    end
    ccall(:jl_add_codeinsts_to_jit, Cvoid, (Any, Any), codeinsts, srcs)
    for callee in codeinsts
        ccall(:jl_drop_deferred_source, Cint, (Any,), callee)
    end
    for callee in stubbed
        # no code refers to it directly, so the JIT would only finish it when first called
        cached = ccall(:jl_get_ci_equiv, Any, (Any, UInt), callee, get_inference_world(interp))::CodeInstance
        ccall(:jl_compile_codeinst, Cint, (Any,), cached)
        ccall(:jl_jit_link_deferred_stubs, Cvoid, (Any,), callee)
    end
    keep_deferred_sources!(codegen, deferred)
    return ci
end

has_force_compile(src::CodeInfo) =
    any(stmt -> isexpr(stmt, :meta) && :force_compile in stmt.args, src.code)

# A callee left to be compiled when first called keeps its optimized source until then, as
# do the callees it calls, which were inferred along with it: inference otherwise discards
# the source of what is not inlined, and compiling them would mean inferring them again.
# `jl_drop_deferred_source` discards it once they are compiled or invalidated.
function keep_deferred_sources!(codegen::IdDict{CodeInstance,CodeInfo}, deferred::Vector{Any})
    while !isempty(deferred)
        callee = pop!(deferred)
        callee isa CodeInstance && callee.owner === nothing && !ci_has_invoke(callee) || continue
        (@atomic :monotonic callee.inferred) === nothing || continue
        src = get(codegen, callee, nothing)
        src isa CodeInfo || continue
        def = get_ci_mi(callee).def
        def isa Method || continue
        # Compressing adds roots to the method, which an image keeps even if it drops the
        # source, so keep source that it drops uncompressed (see maybe_compress_codeinfo)
        kept = ccall(:jl_generating_output, Cint, ()) != 0 &&
            ccall(:jl_image_drops_source, Cint, (Any, UInt32), def, callee.ipo_purity_bits) != 0 ?
            src : ccall(:jl_compress_ir, String, (Any, Any), def, src)
        (@atomicreplace :release :monotonic callee.inferred nothing => kept).success || continue
        for stmt in src.code
            isexpr(stmt, :(=)) && (stmt = stmt.args[2])
            isexpr(stmt, :invoke) && push!(deferred, stmt.args[1])
        end
    end
end

# The JIT's record of how it linked a batch of code
const LinkRecord = SimpleVector
link_defines(r::LinkRecord) = r[2]::Vector{Any} # the code in the batch
link_calls(r::LinkRecord) = r[3]::Vector{Any}   # the code it calls directly
link_refs(r::LinkRecord) = r[4]::Vector{Any}    # other values, and code to compile when first called

# Queue what linked code calls, and if `iseager` also what it left to be compiled when first called
function push_linked!(workqueue::CompilationQueue, eager::IdSet{Any}, stubbed::Vector{Any},
                      r::LinkRecord, iseager::Bool)
    for x in link_calls(r)
        x isa CodeInstance || continue
        iseager && push!(eager, x)
        push!(workqueue, x)
    end
    iseager || return
    for x in link_refs(r)
        x isa CodeInstance || continue
        push!(eager, x)
        push!(stubbed, x)
        push!(workqueue, x)
    end
end

# Load the saved code that `ci` was linked to when an earlier session compiled it
function load_linked_code!(interp::AbstractInterpreter, ci::CodeInstance)
    # a record is only used for code from an image
    ccall(:jl_object_in_image, UInt8, (Any,), ci) == 0 && return
    r = ccall(:jl_codecache_link_record, Any, (Any,), ci)
    if r === nothing
        ci.owner === nothing && load_saved(get_ci_mi(ci), true) || return
        r = ccall(:jl_codecache_link_record, Any, (Any,), ci)
        r === nothing && return
    end
    r = r::LinkRecord
    cache = code_cache(interp)
    for list in (link_defines(r), link_calls(r), link_refs(r)), x in list
        x isa CodeInstance && get(cache, get_ci_mi(x), nothing)
    end
    nothing
end

function typeinf_ext_toplevel(interp::AbstractInterpreter, mi::MethodInstance, source_mode::UInt8)
    mi2 = ccall(:jl_normalize_to_compilable_mi, Any, (Any,), mi)::MethodInstance
    # code loaded from the code cache may have an object, which then needs no source
    ci = source_mode == SOURCE_MODE_ABI ? find_typeinf_cached_ci(interp, mi2,
        WorldRange(get_inference_world(interp)), SOURCE_MODE_NOT_REQUIRED) : nothing
    if !(ci isa CodeInstance && !ci_has_invoke(ci) && ci.owner === nothing &&
         !ci_meets_requirement(interp, ci, source_mode))
        ci = typeinf_ext(interp, mi2, source_mode)
    end
    ci = add_codeinsts_to_jit!(interp, ci, source_mode)
    return ci
end

# This is a bridge for the C code calling `jl_typeinf_func()` on a single Method match
function typeinf_ext_toplevel(mi::MethodInstance, world::UInt, source_mode::UInt8)
    interp = NativeInterpreter(world)
    return typeinf_ext_toplevel(interp, mi, source_mode)
end

function compile!(codeinfos::Vector{Any}, workqueue::CompilationQueue;
    invokelatest_queue::Union{CompilationQueue,Nothing} = nothing,
    trim::Bool = false,
    external_linkage::Bool,
    emitted::IdSet{CodeInstance} = IdSet{CodeInstance}(),
)
    interp = workqueue.interp
    world = get_inference_world(interp)::UInt
    while !isempty(workqueue)
        item = pop!(workqueue)
        # each item in this list is either a MethodInstance indicating something
        # to compile, or an svec(rettype, sig) describing a C-callable alias to create.
        if item isa MethodInstance
            isinspected(workqueue, item) && continue
            # if this method is generally visible to the current compilation world,
            # and this is either the primary world, or not applicable in the primary world
            # then we want to compile and emit this
            if item.def.primary_world <= world
                ci = typeinf_ext(interp, item, SOURCE_MODE_GET_SOURCE)
                ci isa CodeInstance && push!(workqueue, ci)
            end
            markinspected!(workqueue, item)
        elseif item isa SimpleVector
            invokelatest_queue === nothing && continue
            (rt::Type, sig::Type) = item
            # make a best-effort attempt to enqueue the relevant code for the ccallable
            mi = ccall(:jl_get_specialization1, Any, (Any, Csize_t), sig, world)
            if mi !== nothing
                mi = mi::MethodInstance
                ci = typeinf_ext(interp, mi, SOURCE_MODE_GET_SOURCE)
                ci isa CodeInstance && push!(invokelatest_queue, ci)
            end
            # additionally enqueue the ccallable entrypoint / adapter, which implicitly
            # invokes the above ci
            push!(codeinfos, item)
        elseif item isa CodeInstance
            callee = item
            isinspected(workqueue, callee) && continue
            mi = get_ci_mi(callee)
            if !has_valid_abi_sparams(mi)
                markinspected!(workqueue, callee)
                continue
            end
            # now make sure everything has source code, if desired
            if use_const_api(callee)
                src = codeinfo_for_const(interp, mi, WorldRange(callee.min_world, callee.max_world), callee.edges, callee.rettype_const)
            else
                src = get(interp.codegen, callee, nothing)
                if src === nothing
                    newcallee = typeinf_ext(interp, mi, SOURCE_MODE_GET_SOURCE)
                    if newcallee isa CodeInstance
                        @assert use_const_api(newcallee) || haskey(interp.codegen, newcallee)
                        push!(workqueue, newcallee)
                    end
                    if newcallee !== callee
                        markinspected!(workqueue, callee)
                    end
                    continue
                end
            end
            markinspected!(workqueue, callee)
            if src isa CodeInfo
                sptypes = sptypes_from_meth_instance(mi)
                collectinvokes!(workqueue, src, sptypes; invokelatest_queue,
                                trim, external_linkage)
                # try to reuse an existing CodeInstance from before to avoid making duplicates in the cache
                if iszero(ccall(:jl_mi_cache_has_ci, Cint, (Any, Any), mi, callee))
                    cached = find_equivalent_cached_ci(
                        interp, callee, WorldRange(world))
                    if cached === nothing
                        code_cache(interp)[mi] = callee
                    else
                        # Use an existing CI from the cache, if there is available one that is compatible
                        callee = cached
                        # and keep the source under that name too, so a later request for it
                        # (from another caller or another world) does not infer it again
                        get!(interp.codegen, callee, src)
                    end
                end
                if !(callee in emitted)
                    push!(emitted, callee)
                    push!(codeinfos, callee)
                    push!(codeinfos, src)
                end
            end
        else @assert false "unexpected item in queue" end
    end
    return codeinfos
end

# This is a bridge for the C code calling `jl_typeinf_func()` on set of Method matches
function typeinf_ext_toplevel(methods::Vector{Any}, worlds::Vector{UInt}, trim::Bool, external_linkage::Bool;
                              callbacks::Vector{Any} = Any[])
    # During `--trim`, infer against an isolated cache namespace. The owner is re-stamped
    # back to `nothing` at serialization time (see `src/staticdata.c`).
    cache_owner = trim ? :trim : nothing
    inf_params = InferenceParams(; force_enable_inference = trim, cache_owner)

    # Most CodeInstances are valid in every world compiled here, so share their source
    # between the interpreters and emit each of them only once.
    codegen = IdDict{CodeInstance,CodeInfo}()
    emitted = IdSet{CodeInstance}()

    # Create an "invokelatest" queue to enable eager compilation of speculative
    # invokelatest calls such as from `Core.finalizer` and `ccallable`
    invokelatest_queue = CompilationQueue(;
        interp = NativeInterpreter(get_world_counter(); inf_params, codegen)
    )

    codeinfos = []
    for this_world in reverse!(sort!(worlds))
        workqueue = CompilationQueue(;
            interp = NativeInterpreter(this_world; inf_params, codegen)
        )

        append!(workqueue, methods)
        compile!(codeinfos, workqueue; invokelatest_queue, external_linkage,
                 trim, emitted)
    end

    callback_cis = IdSet{CodeInstance}()
    if invokelatest_queue !== nothing
        # This queue is intentionally aliased, to handle e.g. a `finalizer` calling `Core.finalizer`
        # (it will enqueue into itself and immediately drain)
        compile!(codeinfos, invokelatest_queue; invokelatest_queue, external_linkage,
                 trim, emitted)

        # `callbacks` are just another invokelatest target, but they are compiled separately to
        # identify the CIs that are reachable exclusively from `callbacks`
        first_cb = length(codeinfos) + 1
        append!(invokelatest_queue, callbacks)
        compile!(codeinfos, invokelatest_queue; invokelatest_queue, external_linkage,
                 trim, emitted)

        for item in codeinfos[first_cb:end]
            item isa CodeInstance || continue
            push!(callback_cis, item)
        end
    end

    # `methods` is processed once per world, and may list the same entrypoint more than
    # once, but a ccallable must only be emitted once, since it defines a symbol in the output
    let seen = IdSet{Any}()
        filter!(codeinfos) do item
            item isa SimpleVector || return true
            item in seen && return false
            push!(seen, item)
            return true
        end
    end

    # Build the ordered list of CodeInstances to store in the image's method
    # caches. This is kept as its own array (rather than being recovered from
    # `codeinfos` by the caller) so the set and ordering of cached entries can be
    # chosen independently of what native code gets emitted. The linked list of
    # each MethodInstance's cache is rebuilt from this order during serialization
    # (see jl_rewrite_mi_caches in staticdata.c).
    #
    # First the compiled entries, in compilation order: every entry paired with a
    # CodeInfo in `codeinfos` is inferred and selected for compilation, so it lands in
    # the single invoke+inferred group that jl_mi_cache_insert (gf.c) keeps at the
    # front, and the compilation order already lists higher-`max_world` entries
    # first (worlds are processed newest-first).
    cis = Any[]
    seen = IdSet{CodeInstance}()
    for i = 1:length(codeinfos)
        item = codeinfos[i]
        if item isa CodeInstance && !(item in seen)
            push!(seen, item)
            push!(cis, item)
        end
    end

    # Then walk each CodeInstance's forward `edges` recursively and append every
    # reachable CodeInstance. These callees are inferred but were not compiled
    # (no `invoke` assigned), so appending them after the compiled entries places
    # them in gf.c's inferred (post-invoke) group within each MethodInstance's
    # cache. Preserving them keeps the inference results callers depend on from
    # being dropped by the cache-clearing pass in staticdata.c. `cis` doubles as
    # the worklist, so edges discovered from appended entries are visited too.
    #
    # Skip under `--trim` where inferred-but-not-compiled entries are not useful
    # at runtime without a Compiler / JIT.
    if !trim
        i = 1
        while i <= length(cis)
            ci = cis[i]::CodeInstance
            if isdefined(ci, :edges)
                edges = ci.edges
                for j = 1:length(edges)
                    isassigned(edges, j) || continue
                    edge = edges[j]
                    if edge isa CodeInstance && !(edge in seen)
                        push!(seen, edge)
                        push!(cis, edge)
                    end
                end
            end
            i += 1
        end
    end

    # Keep cache CodeInstances that represent an existing cache entry: either they are
    # already linked into their MethodInstance's cache, or jl_get_ci_equiv finds
    # another equivalent already cached for them.
    # This hack avoids putting badly inferred edges in the cache, while still trying to populate the cache sufficiently.
    filter!(cis) do ci
        ci = ci::CodeInstance
        mi = get_ci_mi(ci)
        return !iszero(ccall(:jl_mi_cache_has_ci, Cint, (Any, Any), mi, ci)) ||
            ccall(:jl_get_ci_equiv, Any, (Any, UInt), ci, 0x0)::CodeInstance !== ci
    end

    return Core.svec(codeinfos, cis, callback_cis)
end

function _return_type_opaque_closure(@nospecialize(oc::Core.OpaqueClosure), t::DataType)
    ocargt, ocrt = typeof(oc).parameters
    hasintersect(t, ocargt) || return Union{}
    return ocrt
end

function return_type(@nospecialize(f), t::DataType) # this method has a special tfunc
    isa(f, Core.OpaqueClosure) && return _return_type_opaque_closure(f, t)
    world = tls_world_age()
    args = Any[_return_type, NativeInterpreter(world), Tuple{Core.Typeof(f), t.parameters...}]
    return ccall(:jl_call_in_typeinf_world, Any, (Ptr{Any}, Cint), args, length(args))
end

function return_type(@nospecialize(f), t::DataType, world::UInt)
    isa(f, Core.OpaqueClosure) && return _return_type_opaque_closure(f, t)
    return return_type(Tuple{Core.Typeof(f), t.parameters...}, world)
end

function return_type(t::DataType)
    world = tls_world_age()
    return return_type(t, world)
end

function return_type(t::DataType, world::UInt)
    args = Any[_return_type, NativeInterpreter(world), t]
    return ccall(:jl_call_in_typeinf_world, Any, (Ptr{Any}, Cint), args, length(args))
end

function _return_type(interp::AbstractInterpreter, t::DataType)
    rt = Union{}
    f = singleton_type(t.parameters[1])
    if isa(f, Builtin)
        args = Any[t.parameters...]
        popfirst!(args)
        rt = builtin_tfunction(interp, f, args, nothing)
        rt = widenconst(rt)
    else
        for match in _methods_by_ftype(t, -1, get_inference_world(interp))::Vector
            ty = typeinf_type(interp, match::MethodMatch)
            ty === nothing && return Any
            rt = tmerge(rt, ty)
            rt === Any && break
        end
    end
    return rt
end
