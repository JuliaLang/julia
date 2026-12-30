# This file is a part of Julia. License is MIT: https://julialang.org/license

struct SlotRefinement
    slot::SlotNumber
    typ::Any
    SlotRefinement(slot::SlotNumber, @nospecialize(typ)) = new(slot, typ)
end

# See if the inference result of the current statement's result value might affect
# the final answer for the method (aside from optimization potential and exceptions).
# To do that, we need to check both for slot assignment and SSA usage.
call_result_unused(sv::InferenceState, currpc::Int) =
    isexpr(sv.src.code[currpc], :call) && isempty(sv.ssavalue_uses[currpc])
call_result_unused(si::StmtInfo) = !si.used

is_const_bool_or_bottom(@nospecialize(b)) = (isa(b, Const) && isa(b.val, Bool)) || b == Bottom
function can_propagate_conditional(@nospecialize(rt), argtypes::Vector{Any})
    isa(rt, InterConditional) || return false
    if rt.slot > length(argtypes)
        # In the vararg tail - can't be conditional
        @assert isvarargtype(argtypes[end])
        return false
    end
    return isa(argtypes[rt.slot], Conditional) &&
        is_const_bool_or_bottom(rt.thentype) && is_const_bool_or_bottom(rt.elsetype)
end

function propagate_conditional(rt::InterConditional, cond::Conditional)
    new_thentype = rt.thentype === Const(false) ? cond.elsetype : cond.thentype
    new_elsetype = rt.elsetype === Const(true) ? cond.thentype : cond.elsetype
    if rt.thentype == Bottom
        @assert rt.elsetype != Bottom
        return Conditional(cond.slot, cond.ssadef, Bottom, new_elsetype)
    elseif rt.elsetype == Bottom
        @assert rt.thentype != Bottom
        return Conditional(cond.slot, cond.ssadef, new_thentype, Bottom)
    end
    return Conditional(cond.slot, cond.ssadef, new_thentype, new_elsetype)
end

mutable struct SafeBox{T}
    x::T
    SafeBox{T}(x::T) where T = new{T}(x)
    SafeBox(@nospecialize x) = new{Any}(x)
end
getindex(box::SafeBox) = box.x
setindex!(box::SafeBox{T}, x::T) where T = setfield!(box, :x, x)

struct FailedMethodMatch
    reason::String
end

struct MethodMatchTarget
    match::MethodMatch
    edges::Vector{Union{Nothing,CodeInstance}}
    needs_mi_edges::BitVector
    call_results::Vector{Union{Nothing,InferredCallResult}}
    edge_idx::Int
end

# Mutable (with const fields) so that the one allocation is shared wherever they are held as
# `Union{MethodMatches,UnionSplitMethodMatches}`, instead of being boxed again each time.
mutable struct MethodMatches
    const applicable::Vector{MethodMatchTarget}
    const info::MethodMatchInfo
    const valid_worlds::WorldRange
end
any_ambig(result::MethodLookupResult) = result.ambig
any_ambig(info::MethodMatchInfo) = any_ambig(info.results)
any_ambig(m::MethodMatches) = any_ambig(m.info)
fully_covering(info::MethodMatchInfo) = info.fullmatch
fully_covering(m::MethodMatches) = fully_covering(m.info)
multiple_methods(m::MethodMatches) = length(m.applicable) > 1

mutable struct UnionSplitMethodMatches
    const applicable::Vector{MethodMatchTarget}
    const applicable_argtypes::Vector{Vector{Any}}
    const info::UnionSplitInfo
    const valid_worlds::WorldRange
end
any_ambig(info::UnionSplitInfo) = any(any_ambig, info.split)
any_ambig(m::UnionSplitMethodMatches) = any_ambig(m.info)
fully_covering(info::UnionSplitInfo) = all(fully_covering, info.split)
fully_covering(m::UnionSplitMethodMatches) = fully_covering(m.info)
function multiple_methods(m::UnionSplitMethodMatches)
    first_method = nothing
    for target in m.applicable
        if first_method === nothing
            first_method = target.match.method
        elseif target.match.method !== first_method
            return true
        end
    end
    return false
end

# intermediate state for computing gfresult
mutable struct CallInferenceState
    inferidx::Int
    rettype
    exctype
    all_effects::Effects
    conditionals::Union{Nothing,Tuple{Vector{Any},Vector{Any}}} # keeps refinement information of call argument types when the return type is boolean
    slotrefinements::Union{Nothing,Vector{Any}} # keeps refinement information on slot types obtained from call signature

    # some additional fields for untyped objects (just to avoid capturing)
    const func
    const matches::Union{MethodMatches,UnionSplitMethodMatches}
    function CallInferenceState(@nospecialize(func), matches::Union{MethodMatches,UnionSplitMethodMatches})
        return new(#=inferidx=#1, #=rettype=#Bottom, #=exctype=#Bottom, #=all_effects=#EFFECTS_TOTAL,
            #=conditionals=#nothing, #=slotrefinements=#nothing, func, matches)
    end
end

widen_call_result(::AbstractInterpreter, si::StmtInfo, state::CallInferenceState, ::AbsIntState) =
    call_result_unused(si) && !(state.rettype === Bottom)

function abstract_call_gf_by_type(interp::AbstractInterpreter, @nospecialize(func),
                                  arginfo::ArgInfo, si::StmtInfo, @nospecialize(atype),
                                  vtypes::Union{VarTable,Nothing}, sv::AbsIntState, max_methods::Int)
    𝕃ₚ, 𝕃ᵢ = ipo_lattice(interp), typeinf_lattice(interp)
    ⊑ₚ, ⊔ₚ, ⊔ᵢ  = partialorder(𝕃ₚ), join(𝕃ₚ), join(𝕃ᵢ)
    argtypes = arginfo.argtypes
    if si.saw_latestworld
        add_remark!(interp, sv, "Cannot infer call, because we previously saw :latestworld")
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    end
    current_world = get_world_counter()
    # Branch on `fargs` so that both keyword calls are statically dispatched.
    fargs = arginfo.fargs
    matches = fargs === nothing ?
        find_method_matches(interp, argtypes, atype; max_methods) :
        find_method_matches(interp, argtypes, atype; max_methods, fargs)
    if isa(matches, FailedMethodMatch)
        add_remark!(interp, sv, matches.reason)
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    end

    (; valid_worlds, applicable) = matches
    update_valid_age!(sv, get_inference_world(interp), valid_worlds) # need to record the negative world now, since even if we don't generate any useful information, inlining might want to add an invoke edge and it won't have this information anymore
    # Concrete-only functions refuse to commit (and record no backedge) when any
    # applicable match has a non-concrete signature, regardless of scope. This is the
    # generalization of the top-level `!isdispatchtuple` bail below to a per-function opt-in.
    if is_concrete_only(func)
        for i = 1:length(applicable)
            if !isdispatchtuple(applicable[i].match.spec_types)
                add_remark!(interp, sv, "Refusing to infer non-concrete call site for concrete-only function")
                return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
            end
        end
    end
    if bail_out_toplevel_call(interp, sv)
        local napplicable = length(applicable)
        for i = 1:napplicable
            local sig = applicable[i].match.spec_types
            if !isdispatchtuple(sig)
                # only infer fully concrete call sites in top-level expressions (ignoring even isa_compileable_sig matches)
                add_remark!(interp, sv, "Refusing to infer non-concrete call site in top-level expression")
                return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
            end
        end
    end

    # final result
    gfresult = Future{CallMeta}()
    state = CallInferenceState(func, matches)

    # split the for loop off into a function, so that we can pause and restart it at will
    function infercalls(interp, sv)
        local napplicable = length(applicable)
        local multiple_matches = multiple_methods(state.matches)
        while state.inferidx <= napplicable
            (; match, edges, needs_mi_edges, call_results, edge_idx) = applicable[state.inferidx]
            local method = match.method
            local sig = match.spec_types
            if bail_out_call(interp, InferenceLoopState(state.rettype, state.all_effects), sv)
                add_remark!(interp, sv, "Call inference reached maximally imprecise information: bailing on doing more abstract inference.")
                break
            end
            # TODO: this is unmaintained now as it didn't seem to improve things, though it does avoid hard-coding the union split at the higher level,
            # it also can hurt infer-ability of some constrained parameter types (e.g. quacks like a duck)
            # sigtuple = unwrap_unionall(sig)::DataType
            # splitunions = 1 < unionsplitcost(sigtuple.parameters) * napplicable <= InferenceParams(interp).max_union_splitting
            #if splitunions
            #    splitsigs = switchtupleunion(sig)
            #    for sig_n in splitsigs
            #        result = abstract_call_method(interp, method, sig_n, svec(), multiple_matches, si, sv)::Future
            #        handle1(...)
            #    end
            #end
            mresult = abstract_call_method(interp, method, sig, match.sparams, multiple_matches, si, sv)::Future
            function handle1(interp, sv)
                local (; rt, exct, effects, edge, needs_mi_edge, call_result) = mresult[]
                this_conditional = ignorelimited(rt)
                this_rt = widenwrappedconditional(rt)
                this_exct = exct
                # try constant propagation with argtypes for this match
                # this is in preparation for inlining, or improving the return result
                local matches = state.matches
                this_argtypes = isa(matches, MethodMatches) ? argtypes : matches.applicable_argtypes[state.inferidx]
                this_arginfo = ArgInfo(arginfo.fargs, this_argtypes)
                const_call_result = abstract_call_method_with_const_args(interp,
                    mresult[], state.func, this_arginfo, si, match, sv)
                if const_call_result !== nothing
                    this_const_conditional = ignorelimited(const_call_result.rt)
                    this_const_rt = widenwrappedconditional(const_call_result.rt)
                    narrowed = narrow_mustalias(𝕃ₚ, this_const_rt, this_rt)
                    if narrowed !== this_const_rt
                        this_const_rt = narrowed
                        this_const_conditional = ignorelimited(narrowed)
                    end
                    const_result = nothing
                    # compare the values only: `narrow_mustalias` above has put the alias of
                    # `this_rt` on `this_const_rt` where applicable
                    if this_const_rt ⊑ₚ widenwrappedmustalias(this_rt)
                        # As long as the const-prop result we have is not *worse* than
                        # what we found out on types, we'd like to use it. Even if the
                        # end result is exactly equivalent, it is likely that the IR
                        # we produced while constproping is better than that with
                        # generic types.
                        # Return type of const-prop' inference can be wider than that of non const-prop' inference
                        # e.g. in cases when there are cycles but cached result is still accurate
                        this_conditional = this_const_conditional
                        this_rt = this_const_rt
                        (; effects, const_result) = const_call_result
                    elseif is_better_effects(const_call_result.effects, effects)
                        (; effects, const_result) = const_call_result
                    else
                        add_remark!(interp, sv, "[constprop] Discarded because the result was wider than inference")
                    end
                    # Treat the exception type separately. Currently, constprop often cannot determine the exception type
                    # because consistent-cy does not apply to exceptions.
                    if const_call_result.exct ⋤ this_exct
                        this_exct = const_call_result.exct
                        (; const_result) = const_call_result
                    else
                        add_remark!(interp, sv, "[constprop] Discarded exception type because result was wider than inference")
                    end
                    if const_result !== nothing
                        update_valid_age!(sv, get_inference_world(interp),
                            proof_worlds(inference_proof(const_result)))
                        call_result = const_result
                    end
                end

                state.all_effects = merge_effects(state.all_effects, effects)
                @assert !(this_conditional isa Conditional || this_rt isa MustAlias) "invalid lattice element returned from inter-procedural context"
                if can_propagate_conditional(this_conditional, argtypes)
                    # The only case where we need to keep this in rt is where
                    # we can directly propagate the conditional to a slot argument
                    # that is not one of our arguments, otherwise we keep all the
                    # relevant information in `conditionals` below.
                    this_rt = this_conditional
                end

                state.rettype = state.rettype ⊔ₚ this_rt
                state.exctype = state.exctype ⊔ₚ this_exct
                if has_conditional(𝕃ₚ, sv) && this_conditional !== Bottom && is_lattice_bool(𝕃ₚ, state.rettype) && arginfo.fargs !== nothing
                    local conditionals = state.conditionals
                    if conditionals === nothing
                        conditionals = state.conditionals = (
                            Any[Bottom for _ in 1:length(argtypes)],
                            Any[Bottom for _ in 1:length(argtypes)])
                    end
                    for i = 1:length(argtypes)
                        cnd = conditional_argtype(𝕃ᵢ, this_conditional, match.spec_types, argtypes, i)
                        conditionals[1][i] = conditionals[1][i] ⊔ᵢ cnd.thentype
                        conditionals[2][i] = conditionals[2][i] ⊔ᵢ cnd.elsetype
                    end
                end
                edges[edge_idx] = edge
                needs_mi_edges[edge_idx] = needs_mi_edge
                call_results[edge_idx] = call_result

                state.inferidx += 1
                return true
            end # function handle1
            if isready(mresult) && handle1(interp, sv)
                continue
            else
                push!(sv.tasks, handle1)
                return false
            end
        end # while

        seenall = state.inferidx > napplicable
        retinfo = state.matches.info
        if seenall # small optimization to skip some work that is already implied
            if !fully_covering(state.matches) || any_ambig(state.matches)
                # Account for the fact that we may encounter a MethodError with a non-covered or ambiguous signature.
                state.all_effects = Effects(state.all_effects; nothrow=false)
                state.exctype = state.exctype ⊔ₚ MethodError
            end
            local fargs = arginfo.fargs
            if sv isa InferenceState && fargs !== nothing
                state.slotrefinements = collect_slot_refinements(𝕃ᵢ, applicable, argtypes, fargs, sv)
            end
            state.rettype = from_interprocedural!(interp, state.rettype, sv, arginfo, state.conditionals, vtypes)
            if widen_call_result(interp, si, state, sv)
                add_remark!(interp, sv, "Call result type was widened")
                # Encode the decision as a local `Any` in `state.rettype`, which flows into
                # `ssavaluetypes[pc]` of the enclosing frame. Downstream `=== Any` gates
                # (most notably the cycle backedge revisit filter in `update_cycle_worklists!`)
                # then treat this call site as needing no further refinement. By default
                # `Bottom` is excluded so that "always throws" remains observable.
                state.rettype = Any
            end
            # if from_interprocedural added any pclimitations to the set inherited from the arguments,
            if isa(sv, InferenceState)
                # TODO (#48913) implement a proper recursion handling for irinterp:
                # This works most of the time just because currently the `:terminate` condition often guarantees that
                # irinterp doesn't fail into unresolved cycles, but it is not a good (or working) solution.
                # We should revisit this once we have a better story for handling cycles in irinterp.
                delete!(sv.pclimitations, sv) # remove self, if present
            end
        else
            # there is unanalyzed candidate, widen type and effects to the top
            state.rettype = state.exctype = Any
            state.all_effects = Effects()
        end

        # Also consider inferring the compilation signature for this method, so
        # it is available to the compiler in case it ends up needing it for the invoke.
        if (isa(sv, InferenceState) && infer_compilation_signature(interp) &&
            (!is_removable_if_unused(state.all_effects) || !call_result_unused(si)))
            inferidx = SafeBox{Int}(1)
            function infercalls2(interp, sv)
                local napplicable = length(applicable)
                local multiple_matches = multiple_methods(state.matches)
                while inferidx[] <= napplicable
                    (; match, call_results, edge_idx) = applicable[inferidx[]]
                    inferidx[] += 1
                    local method = match.method
                    local sig = match.spec_types
                    local mi = specialize_method(match; preexisting=true)
                    local call_result = call_results[edge_idx]
                    if (mi === nothing || !(call_result isa LocalInferenceResult) ||
                        !const_prop_methodinstance_heuristic(interp, call_result.result, mi, arginfo, sv))
                        csig = get_compileable_sig(method, sig, match.sparams)
                        if csig !== nothing && (!seenall || csig !== sig) # corresponds to whether the first look already looked at this, so repeating abstract_call_method is not useful
                            #println(sig, " changed to ", csig, " for ", method)
                            (_, sparams) = typeintersect_env(csig, method.sig)
                            mresult = abstract_call_method(interp, method, csig, sparams, multiple_matches, StmtInfo(false, false), sv)::Future
                            function infercalls3(interp, sv)
                                local edge = mresult[].edge
                                if edge !== nothing
                                    local sig = match.spec_types
                                    local mi = get_ci_mi(edge)
                                    local vw = valid_worlds
                                    ccall(:jl_recache_method_by_type, Cvoid, (Any, Any, Any, Any, UInt, UInt, UInt, UInt),
                                            sig, match.sparams, mi, mi.specTypes, get_inference_world(interp)::UInt,
                                            first(vw), last(vw), current_world)
                                end
                                return true
                            end
                            if !isready(mresult) || !infercalls3(interp, sv)
                                push!(sv.tasks, infercalls3)
                                return false # wait for mresult Future to resolve off the callstack before continuing
                            end
                        end
                    end
                end
                return true
            end
            # start making progress on the first call
            infercalls2(interp, sv) || push!(sv.tasks, infercalls2)
        end

        gfresult[] = CallMeta(state.rettype, state.exctype, state.all_effects, retinfo, state.slotrefinements)
        return true
    end # function infercalls
    # start making progress on the first call
    infercalls(interp, sv) || push!(sv.tasks, infercalls)
    return gfresult
end

function find_method_matches(interp::AbstractInterpreter, argtypes::Vector{Any}, @nospecialize(atype);
                             max_union_splitting::Int = InferenceParams(interp).max_union_splitting,
                             max_methods::Int = InferenceParams(interp).max_methods,
                             fargs::Union{Nothing,Vector{Any}}=nothing)
    if is_union_split_eligible(typeinf_lattice(interp), argtypes, max_union_splitting; fargs)
        return find_union_split_method_matches(interp, argtypes, max_methods; fargs)
    end
    return find_simple_method_matches(interp, atype, max_methods)
end

# NOTE this is valid as far as any "constant" lattice element doesn't represent `Union` type
is_union_split_eligible(𝕃::AbstractLattice, argtypes::Vector{Any}, max_union_splitting::Int;
                        fargs::Union{Nothing,Vector{Any}}=nothing) =
    1 < unionsplitcost(𝕃, argtypes; fargs) <= max_union_splitting

function find_union_split_method_matches(interp::AbstractInterpreter, argtypes::Vector{Any},
                                         max_methods::Int;
                                         fargs::Union{Nothing,Vector{Any}}=nothing)
    split_argtypes = switchtupleunion(typeinf_lattice(interp), argtypes; fargs)
    infos = MethodMatchInfo[]
    applicable = MethodMatchTarget[]
    applicable_argtypes = Vector{Any}[] # arrays like `argtypes`, including constants, for each match
    valid_worlds = WorldRange()
    for i in 1:length(split_argtypes)
        arg_n = split_argtypes[i]::Vector{Any}
        sig_n = argtypes_to_type(arg_n)
        sig_n === Bottom && continue
        thismatches = findall(sig_n, method_table(interp); limit = max_methods)::Union{MethodLookupResult,Nothing}
        if thismatches === nothing
            return FailedMethodMatch("For one of the union split cases, too many methods matched")
        end
        valid_worlds = intersect(valid_worlds, thismatches.valid_worlds)
        thisfullmatch = any(match::MethodMatch->match.fully_covers, thismatches)
        mt = Core.methodtable
        thisinfo = MethodMatchInfo(thismatches, mt, sig_n, thisfullmatch)
        push!(infos, thisinfo)
        for idx = 1:length(thismatches)
            push!(applicable, MethodMatchTarget(thismatches[idx], thisinfo.edges,
                thisinfo.needs_mi_edges, thisinfo.call_results, idx))
            push!(applicable_argtypes, arg_n)
        end
    end
    info = UnionSplitInfo(infos)
    return UnionSplitMethodMatches(
        applicable, applicable_argtypes, info, valid_worlds)
end

function find_simple_method_matches(interp::AbstractInterpreter, @nospecialize(atype), max_methods::Int)
    matches = findall(atype, method_table(interp); limit = max_methods)::Union{MethodLookupResult,Nothing}
    if matches === nothing
        # this means too many methods matched
        # (assume this will always be true, so we don't compute / update valid age in this case)
        return FailedMethodMatch("Too many methods matched")
    end
    fullmatch = any(match::MethodMatch->match.fully_covers, matches)
    mt = Core.methodtable
    info = MethodMatchInfo(matches, mt, atype, fullmatch)
    applicable = MethodMatchTarget[MethodMatchTarget(matches[idx], info.edges,
        info.needs_mi_edges, info.call_results, idx) for idx = 1:length(matches)]
    return MethodMatches(applicable, info, matches.valid_worlds)
end

"""
    from_interprocedural!(interp::AbstractInterpreter, rt, sv::AbsIntState,
                          arginfo::ArgInfo, maybecondinfo) -> newrt

Converts inter-procedural return type `rt` into a local lattice element `newrt`,
that is appropriate in the context of current local analysis frame `sv`, especially:
- unwraps `rt::LimitedAccuracy` and collects its limitations into the current frame `sv`
- converts boolean `rt` to new boolean `newrt` in a way `newrt` can propagate extra conditional
  refinement information, e.g. translating `rt::InterConditional` into `newrt::Conditional`
  that holds a type constraint information about a variable in `sv`

This function _should_ be used wherever we propagate results returned from
`abstract_call_method` or `abstract_call_method_with_const_args`.

When `maybecondinfo !== nothing`, this function also tries extra conditional argument type refinement.
In such cases `maybecondinfo` should be either of:
- `maybecondinfo::Tuple{Vector{Any},Vector{Any}}`: precomputed argument type refinement information
- method call signature tuple type
When we deal with multiple `MethodMatch`es, it's better to precompute `maybecondinfo` by
`tmerge`ing argument signature types of each method call.
"""
function from_interprocedural!(interp::AbstractInterpreter, @nospecialize(rt), sv::AbsIntState,
                               arginfo::ArgInfo, @nospecialize(maybecondinfo), vtypes::Union{VarTable,Nothing})
    rt = collect_limitations!(rt, sv)
    if isa(rt, InterMustAlias)
        rt = from_intermustalias(typeinf_lattice(interp), rt, arginfo, vtypes, sv)
    elseif is_lattice_bool(ipo_lattice(interp), rt)
        if maybecondinfo === nothing
            rt = widenconditional(rt)
        else
            rt = from_interconditional(typeinf_lattice(interp), rt, sv, arginfo, maybecondinfo, vtypes)
        end
    end
    @assert !(rt isa InterConditional || rt isa InterMustAlias) "invalid lattice element returned from inter-procedural context"
    return rt
end

function collect_limitations!(@nospecialize(typ), sv::InferenceState)
    if isa(typ, LimitedAccuracy)
        union!(sv.pclimitations, typ.causes)
        return typ.typ
    end
    return typ
end

function from_intermustalias(𝕃ᵢ::AbstractLattice, rt::InterMustAlias, arginfo::ArgInfo, vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    fargs = arginfo.fargs
    if fargs !== nothing && 1 ≤ rt.slot ≤ length(fargs)
        arg = ssa_def_slot(fargs[rt.slot], vtypes, sv)
        if isa(arg, SlotNumber)
            @assert vtypes !== nothing
            argtyp = widenslotwrapper(arginfo.argtypes[rt.slot])
            ⊑ = partialorder(𝕃ᵢ)
            if rt.vartyp ⊑ argtyp
                vtyp = vtypes[slot_id(arg)]
                return MustAlias(arg, vtyp.ssadef, rt.vartyp, rt.fldidx, rt.fldtyp)
            end
        end
    end
    return widenmustalias(rt)
end

function from_interconditional(𝕃ᵢ::AbstractLattice, @nospecialize(rt), sv::AbsIntState,
                               arginfo::ArgInfo, @nospecialize(maybecondinfo), vtypes::Union{VarTable,Nothing})
    has_conditional(𝕃ᵢ, sv) || return widenconditional(rt)
    (; fargs, argtypes) = arginfo
    fargs === nothing && return widenconditional(rt)
    if can_propagate_conditional(rt, argtypes)
        return propagate_conditional(rt, argtypes[rt.slot]::Conditional)
    end
    slot = 0
    alias = nothing
    thentype = elsetype = Any
    condval = maybe_extract_const_bool(rt)
    ⊑, ⋤, ⊓ = partialorder(𝕃ᵢ), strictneqpartialorder(𝕃ᵢ), meet(𝕃ᵢ)
    for i in 1:length(fargs)
        # find the first argument which supports refinement,
        # and intersect all equivalent arguments with it
        argtyp = argtypes[i]
        if alias === nothing
            arg = ssa_def_slot(fargs[i], vtypes, sv)
            if isa(arg, SlotNumber) && widenslotwrapper(argtyp) isa Type
                # refine the slot itself
                old = argtyp
                id = slot_id(arg)
                argalias = nothing
            elseif argtyp isa MustAlias && slot == 0
                # refine the field of slot `argtyp.slot` that this argument aliases:
                # the field is a different object from that slot, so it can't be
                # intersected with a refinement target on the slot itself
                old = argtyp.fldtyp
                id = argtyp.slot
                argalias = argtyp
            else
                continue # unlikely to refine
            end
        elseif argtyp isa MustAlias && issubalias(argtyp, alias)
            old = alias.fldtyp
            id = alias.slot
            argalias = argtyp
        else
            continue
        end
        if slot == 0 || id == slot
            if isa(maybecondinfo, Tuple{Vector{Any},Vector{Any}})
                # if we have already computed argument refinement information, apply that now to get the result
                new_thentype = maybecondinfo[1][i]
                new_elsetype = maybecondinfo[2][i]
            else
                # otherwise compute it on the fly
                cnd = conditional_argtype(𝕃ᵢ, rt, maybecondinfo, argtypes, i)
                new_thentype = cnd.thentype
                new_elsetype = cnd.elsetype
            end
            if condval === false
                thentype = Bottom
            elseif new_thentype ⊑ thentype
                thentype = new_thentype
            else
                thentype = thentype ⊓ widenconst(new_thentype)
            end
            if condval === true
                elsetype = Bottom
            elseif new_elsetype ⊑ elsetype
                elsetype = new_elsetype
            else
                elsetype = elsetype ⊓ widenconst(new_elsetype)
            end
            if (slot > 0 || condval !== false) && thentype ⋤ old
                slot = id
                alias = argalias
            elseif (slot > 0 || condval !== true) && elsetype ⋤ old
                slot = id
                alias = argalias
            else # reset: no new useful information for this slot
                slot = 0
                alias = nothing
                thentype = elsetype = Any
            end
        end
    end
    if thentype === Bottom && elsetype === Bottom
        return Bottom # accidentally proved this call to be dead / throw !
    elseif slot > 0
        if alias !== nothing
            return form_mustalias_conditional(alias, thentype, elsetype)
        end
        @assert vtypes !== nothing
        return Conditional(slot, vtypes[slot].ssadef, thentype, elsetype) # record a Conditional improvement to this slot
    end
    return widenconditional(rt)
end

function conditional_argtype(𝕃ᵢ::AbstractLattice, @nospecialize(rt), @nospecialize(sig),
                             argtypes::Vector{Any}, i::Int)
    argt = widenslotwrapper(argtypes[i])
    if isvarargtype(argt)
        @assert fieldcount(sig) == i
        argt = unwrapva(argt)
    end
    argt = tmeet(𝕃ᵢ, argt, fieldtype(sig, i))
    if isa(rt, InterConditional) && rt.slot == i
        return InterConditional(i, tmeet(𝕃ᵢ, rt.thentype, widenconst(argt)), tmeet(𝕃ᵢ, rt.elsetype, widenconst(argt)))
    end
    thentype = elsetype = argt
    condval = maybe_extract_const_bool(rt)
    condval === true && (elsetype = Bottom)
    condval === false && (thentype = Bottom)
    return InterConditional(i, thentype, elsetype)
end

function collect_slot_refinements(𝕃ᵢ::AbstractLattice, applicable::Vector{MethodMatchTarget},
    argtypes::Vector{Any}, fargs::Vector{Any}, sv::InferenceState)
    ⊏, ⊔ = strictpartialorder(𝕃ᵢ), join(𝕃ᵢ)
    slotrefinements = nothing
    for i = 1:length(fargs)
        fargᵢ = fargs[i]
        if fargᵢ isa SlotNumber
            fidx = slot_id(fargᵢ)
            argt = widenslotwrapper(argtypes[i])
            if isvarargtype(argt)
                argt = unwrapva(argt)
            end
            sigt = Bottom
            for j = 1:length(applicable)
                (;match) = applicable[j]
                valid_as_lattice(match.spec_types, true) || continue
                sigt = sigt ⊔ fieldtype(match.spec_types, i)
            end
            if sigt ⊏ argt # i.e. signature type is strictly more specific than the type of the argument slot
                if slotrefinements === nothing
                    slotrefinements = fill!(Vector{Any}(undef, length(sv.slottypes)), nothing)
                end
                slotrefinements[fidx] = sigt
            end
        elseif argtypes[i] isa MustAlias
            alias = argtypes[i]::MustAlias
            argt = alias.fldtyp
            if isvarargtype(argt)
                argt = unwrapva(argt)
            end
            sigt = Bottom
            for j = 1:length(applicable)
                (;match) = applicable[j]
                valid_as_lattice(match.spec_types, true) || continue
                sigt = sigt ⊔ fieldtype(match.spec_types, i)
            end
            if sigt ⊏ argt # i.e. signature type is strictly more specific than the field type
                newtyp = form_mustalias_refinement(alias, sigt)
                if newtyp !== nothing
                    aidx = alias.slot
                    if slotrefinements === nothing
                        slotrefinements = fill!(Vector{Any}(undef, length(sv.slottypes)), nothing)
                    end
                    # TODO: if multiple MustAlias arguments refer to different fields
                    # of the same slot, we only apply the first refinement. Merging
                    # multiple PartialStruct refinements would require a meet operation
                    # on PartialStruct, which is not currently implemented.
                    if slotrefinements[aidx] === nothing
                        slotrefinements[aidx] = newtyp
                    end
                end
            end
        end
    end
    return slotrefinements
end

const RECURSION_UNUSED_MSG = "Bounded recursion detected with unused result. Annotated return type may be wider than true result."
const RECURSION_MSG = "Bounded recursion detected. Call was widened to force convergence."
const RECURSION_MSG_HARDLIMIT = "Bounded recursion detected under hardlimit. Call was widened to force convergence."

function abstract_call_method(interp::AbstractInterpreter,
                              method::Method, @nospecialize(sig), sparams::SimpleVector,
                              hardlimit::Bool, si::StmtInfo, sv::AbsIntState)
    sigtuple = unwrap_unionall(sig)
    sigtuple isa DataType ||
        return Future(MethodCallResult(Any, Any, Effects(), nothing, false, false))
    all(@nospecialize(x) -> isvarargtype(x) || valid_as_lattice(x, true), sigtuple.parameters) ||
        return Future(MethodCallResult(Union{}, Any, EFFECTS_THROWS, nothing, false, false)) # catch bad type intersections early

    if is_nospecializeinfer(method)
        sig = get_nospecializeinfer_sig(method, sig, sparams)
    end

    # Limit argument type tuple growth of functions:
    # look through the parents list to see if there's a call to the same method
    # and from the same method.
    # Returns the topmost occurrence of that repeated edge.
    edgecycle = edgelimited = edgerecursed = false
    topmost = nothing

    for sv′ in AbsIntStackUnwind(sv)
        infmi = frame_instance(sv′)
        if method === infmi.def
            if infmi.specTypes::Type == sig::Type
                # avoid widening when detecting self-recursion
                topmost = nothing
                edgecycle = true
                edgerecursed = true
                break
            end
            topmost === nothing || continue
            if edge_matches_sv(interp, sv′, method, sig, sparams, hardlimit, sv)
                topmost = sv′
                edgecycle = true
            end
        end
    end
    washardlimit = hardlimit

    if topmost !== nothing
        msig = unwrap_unionall(method.sig)::DataType
        spec_len = length(msig.parameters) + 1
        mi = frame_instance(sv)

        if isdefined(method, :recursion_relation)
            # We don't require the recursion_relation to be transitive, so
            # apply a hard limit
            hardlimit = true
        end

        if method === mi.def
            # Under direct self-recursion, permit much greater use of reducers.
            # here we assume that complexity(specTypes) :>= complexity(sig)
            comparison = mi.specTypes
            l_comparison = length((unwrap_unionall(comparison)::DataType).parameters)
            spec_len = max(spec_len, l_comparison)
        elseif !hardlimit && isa(topmost, InferenceState)
            # Without a hardlimit, permit use of reducers too.
            comparison = frame_instance(topmost).specTypes
            # n.b. currently don't allow vararg reducers
            #l_comparison = length((unwrap_unionall(comparison)::DataType).parameters)
            #spec_len = max(spec_len, l_comparison)
        else
            comparison = method.sig
        end

        # see if the type is actually too big (relative to the caller), and limit it if required
        newsig = limit_type_size(sig, comparison, hardlimit ? comparison : mi.specTypes, InferenceParams(interp).tuple_complexity_limit_depth, spec_len)

        if newsig !== sig
            # continue inference, but note that we've limited parameter complexity
            # on this call (to ensure convergence), so that we don't cache this result
            if call_result_unused(si)
                add_remark!(interp, sv, RECURSION_UNUSED_MSG)
                # if we don't (typically) actually care about this result,
                # don't bother trying to examine some complex abstract signature
                # since it's very unlikely that we'll try to inline this,
                # or want to make an invoke edge to its calling convention return type.
                # (atypically, this means that we lose the ability to detect a guaranteed StackOverflow in some cases)
                return Future(MethodCallResult(Any, Any, Effects(), nothing, true, true))
            end
            add_remark!(interp, sv, washardlimit ? RECURSION_MSG_HARDLIMIT : RECURSION_MSG)
            # TODO (#48913) implement a proper recursion handling for irinterp:
            # This works just because currently the `:terminate` condition usually means this is unreachable here
            # for irinterp because there are not unresolved cycles, but it's not a good solution.
            # We should revisit this once we have a better story for handling cycles in irinterp.
            if isa(sv, InferenceState)
                # since the hardlimit is against the edge to the parent frame,
                # we should try to poison the whole edge, not just the topmost frame
                parentframe = frame_parent(topmost)
                while !isa(parentframe, InferenceState)
                    # attempt to find a parent frame that can handle this LimitedAccuracy result correctly
                    # so we don't try to cache this incomplete intermediate result
                    parentframe === nothing && break
                    parentframe = frame_parent(parentframe)
                end
                if isa(parentframe, InferenceState)
                    poison_callstack!(sv, parentframe)
                elseif isa(topmost, InferenceState)
                    poison_callstack!(sv, topmost)
                end
            end
            # n.b. this heuristic depends on the non-local state, so we must record the limit later
            sig = newsig
            sparams = svec()
            edgelimited = true
        end
    end

    # if sig changed, may need to recompute the sparams environment
    if isa(method.sig, UnionAll) && isempty(sparams)
        (_, sparams) = typeintersect_env(sig, method.sig)
        #@assert recomputed[1] !== Bottom
        # We must not use `sig` here, since that may re-introduce structural complexity that
        # our limiting heuristic sought to eliminate. The alternative would be to not increment depth over covariant contexts,
        # but we prefer to permit inference of tuple-destructuring, so we don't do that right now
        # For example, with a signature such as `Tuple{T, Ref{T}} where {T <: S}`
        # we might want to limit this to `Tuple{S, Ref}`, while type-intersection can instead give us back the original type
        # (which moves `S` back up to a lower comparison depth)
        # Optionally, we could try to drive this to a fixed point, but I think this is getting too complex,
        # and this would only cause more questions and more problems
        # (the following is only an example, most of the statements are probable in the wrong order):
        #     newsig = sig
        #     seen = IdSet()
        #     while !(newsig in seen)
        #         push!(seen, newsig)
        #         lsig = length((unwrap_unionall(sig)::DataType).parameters)
        #         newsig = limit_type_size(newsig, sig, sv.linfo.specTypes, InferenceParams(interp).tuple_complexity_limit_depth, lsig)
        #         recomputed = ccall(:jl_type_intersection_with_env, Any, (Any, Any), newsig, method.sig)::SimpleVector
        #         newsig = recomputed[2]
        #     end
        #     sig = ?
    end

    return typeinf_edge(interp, method, sig, sparams, sv, edgecycle, edgelimited, edgerecursed)
end

function edge_matches_sv(interp::I, frame::AbsIntState,
                         method::Method, @nospecialize(sig), sparams::SimpleVector,
                         hardlimit::Bool, sv::AbsIntState) where {I<:AbstractInterpreter}
    # The `method_for_inference_heuristics` will expand the given method's generator if
    # necessary in order to retrieve this field from the generated `CodeInfo`, if it exists.
    # The other `CodeInfo`s we inspect will already have this field inflated, so we just
    # access it directly instead (to avoid regeneration).
    world = get_inference_world(interp)
    callee_method2 = method_for_inference_heuristics(method, sig, sparams, world)
    inf_method2 = method_for_inference_limit_heuristics(frame)
    if callee_method2 !== inf_method2 # limit only if user token match
        return false
    end
    # Frames in one callstack share the same interpreter type (enforced by the
    # `AbsIntState{I}` parameter), but distinct instances of that type may still
    # have different cache owners.
    if isa(frame, InferenceState) && cache_owner(frame.interp::I) !== cache_owner(interp)
        return false
    end
    if !hardlimit || InferenceParams(interp).ignore_recursion_hardlimit
        # if this is a soft limit,
        # also inspect the parent of this edge,
        # to see if they are the same Method as sv
        # in which case we'll need to ensure it is convergent
        # otherwise, we don't

        # check in the cycle list first
        # all items in here are considered mutual parents of all others
        if !any(p::AbsIntState->matches_sv(p, sv), callers_in_cycle(frame))
            let parent = cycle_parent(frame)
                parent === nothing && return false
                (is_cached(parent) || frame_parent(parent) !== nothing) || return false
                matches_sv(parent, sv) || return false
            end
        end

        # If the method defines a recursion relation, give it a chance
        # to tell us that this recursion is actually ok.
        if isdefined(method, :recursion_relation)
            if Core._call_in_world_total(get_world_counter(), method.recursion_relation, method, callee_method2, sig, frame_instance(frame).specTypes)
                return false
            end
        end
    end
    return true
end

# This function is used for computing alternate limit heuristics
function method_for_inference_heuristics(method::Method, @nospecialize(sig), sparams::SimpleVector, world::UInt)
    if (hasgenerator(method) && !(method.generator isa Core.GeneratedFunctionStub) &&
        may_invoke_generator(method, sig, sparams))
        mi = specialize_method(method, sig, sparams)
        cinfo = get_staged(mi, world)
        if isa(cinfo, CodeInfo)
            method2 = cinfo.method_for_inference_limit_heuristics
            if method2 isa Method
                return method2
            end
        end
    end
    return nothing
end

function matches_sv(parent::AbsIntState, sv::AbsIntState)
    # limit only if user token match
    return (frame_instance(parent).def === frame_instance(sv).def &&
            method_for_inference_limit_heuristics(sv) === method_for_inference_limit_heuristics(parent))
end

function is_constprop_edge_recursed(edge::MethodInstance, caller::AbsIntState)
    return any(AbsIntStackUnwind(caller)) do sv::AbsIntState
        return edge === frame_instance(sv) && is_constproped(sv)
    end
end

function is_constprop_method_recursed(method::Method, caller::AbsIntState)
    return any(AbsIntStackUnwind(caller)) do sv::AbsIntState
        return method === frame_instance(sv).def && is_constproped(sv)
    end
end

# keeps result and context information of abstract_call_method, which will later be used for
# backedge computation, and concrete evaluation or constant-propagation
struct MethodCallResult
    rt
    exct
    effects::Effects
    edge::Union{Nothing,CodeInstance}
    edgecycle::Bool
    edgelimited::Bool
    call_result::Union{Nothing,InferredCallResult}
    needs_mi_edge::Bool # targetless body-derived facts require an invalidation target
    function MethodCallResult(@nospecialize(rt), @nospecialize(exct), effects::Effects,
                              edge::Union{Nothing,CodeInstance}, edgecycle::Bool, edgelimited::Bool,
                              call_result::Union{Nothing,InferredCallResult} = nothing;
                              needs_mi_edge::Bool = false)
        @assert !needs_mi_edge || (edge === nothing && call_result === nothing)
        return new(rt, exct, effects, edge, edgecycle, edgelimited, call_result,
            needs_mi_edge)
    end
end

struct InvokeCall
    types     # ::Type
    InvokeCall(@nospecialize(types)) = new(types)
end

struct ConstCallResult
    rt::Any
    exct::Any
    const_result::InferredCallResult
    effects::Effects
    function ConstCallResult(
        @nospecialize(rt), @nospecialize(exct),
        const_result::InferredCallResult, effects::Effects)
        return new(rt, exct, const_result, effects)
    end
    function ConstCallResult(
            result::ConstCallResult;
            effects::Effects = result.effects
        )
        return new(result.rt, result.exct, result.const_result, effects)
    end
end

function use_concrete_eval_result(
        interp::AbstractInterpreter, concrete_eval_result::ConstCallResult
    )
    # if we don't inline the result of this concrete evaluation,
    # give const-prop' a chance to inline a better method body
    return !may_optimize(interp) ||
        may_inline_concrete_result(concrete_eval_result.const_result::ConcreteResult) ||
        concrete_eval_result.rt === Bottom # unless this call deterministically throws and thus is non-inlineable
end

function abstract_call_method_with_const_args(interp::AbstractInterpreter,
    result::MethodCallResult, @nospecialize(f), arginfo::ArgInfo, si::StmtInfo,
    match::MethodMatch, sv::AbsIntState, invokecall::Union{Nothing,InvokeCall}=nothing)
    if bail_out_const_call(interp, result, si, match, sv)
        return nothing
    end
    eligibility = concrete_eval_eligible(interp, f, result, arginfo, sv)
    concrete_eval_result = nothing
    always_nothrow = false
    if eligibility === :concrete_eval
        concrete_eval_result = concrete_eval_call(interp, f, result, arginfo, sv, invokecall)
        # allow external abstract interpreters to disable concrete evaluation ad-hoc
        if concrete_eval_result !== nothing
            if use_concrete_eval_result(interp, concrete_eval_result)
                return concrete_eval_result
            elseif concrete_eval_result.rt !== Bottom
                always_nothrow = true
            end
        end
        # TODO allow semi-concrete interp for this call?
    end
    mi = maybe_get_const_prop_profitable(interp, result, f, arginfo, si, match, sv)
    mi === nothing && return concrete_eval_result
    if is_constprop_recursed(result, mi, sv)
        add_remark!(interp, sv, "[constprop] Edge cycle encountered")
        return nothing
    end
    # try semi-concrete evaluation
    if eligibility === :semi_concrete_eval
        irinterp_result = semi_concrete_eval_call(interp, mi, result, arginfo, sv)
        if irinterp_result !== nothing
            return irinterp_result
        end
    end
    # try constant prop'
    new_result = const_prop_call(interp, mi, result, arginfo, sv, concrete_eval_result)
    new_result === nothing && return nothing
    # running a call that never returns gains nothing, and if it also cannot throw,
    # its code is unreachable and may be undefined behavior
    if eligibility === :none && new_result.rt !== Bottom
        # const-prop' may have refined effects to be foldable when the original
        # call was not; in that case, prefer concrete eval over the const-prop' result
        proof = inference_proof(new_result.const_result)
        new_eligibility = _concrete_eval_eligible(
            interp, f, new_result.effects, proof, arginfo, sv)
        if new_eligibility === :concrete_eval
            new_concrete_eval_result = _concrete_eval_call(
                interp, f, result.edge, new_result.effects, arginfo, sv, invokecall; proof)
            if new_concrete_eval_result !== nothing
                if use_concrete_eval_result(interp, new_concrete_eval_result)
                    return new_concrete_eval_result
                elseif new_concrete_eval_result.rt !== Bottom
                    always_nothrow = true
                end
            end
        end
    end
    if always_nothrow
        return ConstCallResult(new_result;
            effects = Effects(new_result.effects; nothrow = true))
    else
        return new_result
    end
end

function bail_out_const_call(interp::AbstractInterpreter, result::MethodCallResult,
                             si::StmtInfo, match::MethodMatch, sv::AbsIntState)
    if !InferenceParams(interp).ipo_constant_propagation
        add_remark!(interp, sv, "[constprop] Disabled by parameter")
        return true
    end
    if is_no_constprop(match.method)
        add_remark!(interp, sv, "[constprop] Disabled by method parameter")
        return true
    end
    if is_removable_if_unused(result.effects)
        if isa(result.rt, Const)
            add_remark!(interp, sv, "[constprop] No more information to be gained (const)")
            return true
        elseif call_result_unused(si)
            add_remark!(interp, sv, "[constprop] No more information to be gained (unused result)")
            return true
        end
    end
    if result.rt === Bottom
        if is_terminates(result.effects) && is_effect_free(result.effects)
            # In the future, we may want to add `&& isa(result.exct, Const)` to
            # the list of conditions here, but currently, our effect system isn't
            # precise enough to let us determine :consistency of `exct`, so we
            # would have to force constprop just to determine this, which is too
            # expensive.
            add_remark!(interp, sv, "[constprop] No more information to be gained (bottom)")
            return true
        end
    end
    return false
end

function concrete_eval_eligible(
        interp::AbstractInterpreter, @nospecialize(f), result::MethodCallResult,
        arginfo::ArgInfo, sv::AbsIntState
    )
    proof = result.call_result === nothing ? result.edge : inference_proof(result.call_result)
    return _concrete_eval_eligible(interp, f, result.effects, proof, arginfo, sv)
end

function _concrete_eval_eligible(
        interp::AbstractInterpreter, @nospecialize(f), effects::Effects,
        proof::Union{Nothing,InferenceProof}, arginfo::ArgInfo, sv::AbsIntState
    )
    if inbounds_option() === :off
        if !is_nothrow(effects)
            # Disable concrete evaluation in `--check-bounds=no` mode,
            # unless it is known to not throw.
            return :none
        end
    end
    if proof !== nothing && is_foldable(effects, #=check_rtcall=#true)
        if f !== nothing && is_all_const_arg(arginfo, #=start=#2)
            if (is_nonoverlayed(interp) || is_nonoverlayed(effects) ||
                # Even if overlay methods are involved, when `:consistent_overlay` is
                # explicitly applied, we can still perform concrete evaluation using the
                # original methods for executing them.
                # While there's a chance that the non-overlayed counterparts may raise
                # non-egal exceptions, it will not impact the compilation validity, since:
                # - the results of the concrete evaluation will not be inlined
                # - the exception types from the concrete evaluation will not be propagated
                is_consistent_overlay(effects))
                return :concrete_eval
            end
            # disable concrete-evaluation if this function call is tainted by some overlayed
            # method since currently there is no easy way to execute overlayed methods
            add_remark!(interp, sv, "[constprop] Concrete eval disabled for overlayed methods")
        end
        if may_optimize(interp)
            if any_conditional(arginfo)
                # N.B. semi-concrete eval uses `IRInterpretationState` which does not support
                # `Conditional`, so skip it when these lattice elements are present in argtypes
                add_remark!(interp, sv, "[constprop] Semi-concrete interpretation disabled due to conditional")
            elseif !iszero(typename(typeof(f)).constprop_heuristic & Core.DISABLE_SEMI_CONCRETE_EVAL)
                add_remark!(interp, sv, "[constprop] Semi-concrete interpretation disabled due to constprop_heuristic")
            else
                return :semi_concrete_eval
            end
        else
            # disable irinterp if optimization is disabled, since it requires optimized IR
            add_remark!(interp, sv, "[constprop] Semi-concrete interpretation disabled for non-optimizing interpreter")
        end
    end
    return :none
end

is_all_const_arg(arginfo::ArgInfo, start::Int) = is_all_const_arg(arginfo.argtypes, start::Int)
function is_all_const_arg(argtypes::Vector{Any}, start::Int)
    for i = start:length(argtypes)
        argtype = widenslotwrapper(argtypes[i])
        is_const_argtype(argtype) || return false
    end
    return true
end

is_const_argtype(@nospecialize argtype) = isa(argtype, Const) || isconstType(argtype) || issingletontype(argtype)

any_conditional(argtypes::Vector{Any}) = any(@nospecialize(x)->isa(x, Conditional), argtypes)
any_conditional(arginfo::ArgInfo) = any_conditional(arginfo.argtypes)

collect_const_args(arginfo::ArgInfo, start::Int) = collect_const_args(arginfo.argtypes, start)
function collect_const_args(argtypes::Vector{Any}, start::Int)
    return Any[ let a = widenslotwrapper(argtypes[i])
                    isa(a, Const) ? a.val :
                    isconstType(a) ? type_parameter(a) :
                    (a::DataType).instance
                end for i = start:length(argtypes) ]
end

function concrete_eval_call(
        interp::AbstractInterpreter, @nospecialize(f), result::MethodCallResult,
        arginfo::ArgInfo, sv::AbsIntState, invokecall::Union{InvokeCall,Nothing} = nothing
    )
    proof = result.call_result === nothing ? result.edge : inference_proof(result.call_result)
    return _concrete_eval_call(
        interp, f, result.edge, result.effects, arginfo, sv, invokecall; proof)
end

function _concrete_eval_call(
        interp::AbstractInterpreter, @nospecialize(f), edge::Union{Nothing,CodeInstance}, effects::Effects,
        arginfo::ArgInfo, ::AbsIntState, invokecall::Union{InvokeCall,Nothing} = nothing;
        proof::Union{Nothing,InferenceProof} = nothing
    )
    args = collect_const_args(arginfo, #=start=#2)
    if invokecall !== nothing
        # this call should be `invoke`d, rewrite `args` back now
        pushfirst!(args, f, invokecall.types)
        f = invoke
    end
    world = get_inference_world(interp)
    value = try
        Core._call_in_world_total(world, f, args...)
    catch
        # The evaluation threw. By :consistent-cy, we're guaranteed this would have happened at runtime.
        # However, at present, :consistency does not mandate the type of the exception
        concrete_result = ConcreteResult(edge, effects; proof)
        return ConstCallResult(Bottom, Any, concrete_result, effects)
    end
    rt = Const(value)
    # A non-mutation-free value obtained by concrete evaluation may refer to global
    # memory (e.g. a const global `Ref`), so preserve the `:inaccessiblememonly` taint
    # of the call: otherwise the caller may access the value's memory and still be
    # refined to be `:inaccessiblememonly` (and thus `:consistent`)
    concrete_effects = is_mutation_free_argtype(rt) ? EFFECTS_TOTAL :
        Effects(EFFECTS_TOTAL; inaccessiblememonly=effects.inaccessiblememonly)
    concrete_result = ConcreteResult(edge, concrete_effects, value; proof)
    return ConstCallResult(rt, Bottom, concrete_result, concrete_effects)
end

# check if there is a cycle and duplicated inference of `mi`
function is_constprop_recursed(result::MethodCallResult, mi::MethodInstance, sv::AbsIntState)
    result.edgecycle || return false
    if result.edgelimited
        return is_constprop_method_recursed(mi.def::Method, sv)
    else
        # if the type complexity limiting didn't decide to limit the call signature (as
        # indicated by `result.edgelimited === false`), we can relax the cycle detection
        # by comparing `MethodInstance`s and allow inference to propagate different
        # constant elements if the recursion is finite over the lattice
        return is_constprop_edge_recursed(mi, sv)
    end
end

# if there's a possibility we could get a better result with these constant arguments
# (hopefully without doing too much work), returns `MethodInstance`, or nothing otherwise
function maybe_get_const_prop_profitable(interp::AbstractInterpreter,
    result::MethodCallResult, @nospecialize(f), arginfo::ArgInfo, si::StmtInfo,
    match::MethodMatch, sv::AbsIntState)
    method = match.method
    force = force_const_prop(interp, f, method)
    if !const_prop_rettype_heuristic(interp, result, si, sv, force)
        # N.B. remarks are emitted within `const_prop_rettype_heuristic`
        return nothing
    end
    if !const_prop_argument_heuristic(interp, arginfo, sv)
        add_remark!(interp, sv, "[constprop] Disabled by argument heuristics")
        return nothing
    end
    all_overridden = is_all_overridden(interp, arginfo, sv)
    if !force && !const_prop_function_heuristic(interp, f, arginfo, all_overridden, sv)
        add_remark!(interp, sv, "[constprop] Disabled by function heuristic")
        return nothing
    end
    force |= all_overridden
    mi = specialize_method(match; preexisting=!force)
    if mi === nothing
        add_remark!(interp, sv, "[constprop] Failed to specialize")
        return nothing
    end
    mi = mi::MethodInstance
    call_result = result.call_result
    inf_result = call_result isa LocalInferenceResult ? call_result.result : nothing
    if !force && !const_prop_methodinstance_heuristic(interp, inf_result, mi, arginfo, sv)
        add_remark!(interp, sv, "[constprop] Disabled by method instance heuristic")
        return nothing
    end
    return mi
end

function const_prop_rettype_heuristic(interp::AbstractInterpreter, result::MethodCallResult,
                                      si::StmtInfo, sv::AbsIntState, force::Bool)
    rt = result.rt
    if rt isa LimitedAccuracy
        # optimizations like inlining are disabled for limited frames,
        # thus there won't be much benefit in constant-prop' here
        # N.B. don't allow forced constprop' for safety (xref #52763)
        add_remark!(interp, sv, "[constprop] Disabled by rettype heuristic (limited accuracy)")
        return false
    elseif force
        return true
    elseif call_result_unused(si) && result.edgecycle
        add_remark!(interp, sv, "[constprop] Disabled by rettype heuristic (edgecycle with unused result)")
        return false
    end
    # check if this return type is improvable (i.e. whether it's possible that with more
    # information, we might get a more precise type)
    if isa(rt, Type)
        # could always be improved to `Const`, `PartialStruct` or just a more precise type,
        # unless we're already at `Bottom`
        if rt === Bottom
            add_remark!(interp, sv, "[constprop] Disabled by rettype heuristic (erroneous result)")
            return false
        end
        return true
    elseif isa(rt, PartialStruct) || isa(rt, InterConditional) || isa(rt, InterMustAlias)
        # could be improved to `Const` or a more precise wrapper
        return true
    elseif isa(rt, Const)
        if is_nothrow(result.effects)
            add_remark!(interp, sv, "[constprop] Disabled by rettype heuristic (nothrow const)")
            return false
        end
        # Could still be improved to Bottom (or at least could see the effects improved)
        return true
    else
        add_remark!(interp, sv, "[constprop] Disabled by rettype heuristic (unimprovable result)")
        return false
    end
end

# determines heuristically whether if constant propagation can be worthwhile
# by checking if any of given `argtypes` is "interesting" enough to be propagated
function const_prop_argument_heuristic(interp::AbstractInterpreter, arginfo::ArgInfo, sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    argtypes = arginfo.argtypes
    for i in 1:length(argtypes)
        a = argtypes[i]
        if has_conditional(𝕃ᵢ, sv) && isa(a, Conditional) && arginfo.fargs !== nothing
            is_const_prop_profitable_conditional(a, arginfo.fargs, sv) && return true
        else
            a = widenslotwrapper(a)
            has_nontrivial_extended_info(𝕃ᵢ, a) && is_const_prop_profitable_arg(𝕃ᵢ, a) && return true
        end
    end
    return false
end

function is_const_prop_profitable_conditional(cnd::Conditional, fargs::Vector{Any}, sv::InferenceState)
    slotid = find_constrained_arg(cnd, fargs, sv)
    if slotid !== nothing
        return true
    end
    # as a minor optimization, we just check the result is a constant or not,
    # since both `has_nontrivial_extended_info`/`is_const_prop_profitable_arg` return `true`
    # for `Const(::Bool)`
    return isa(widenconditional(cnd), Const)
end

function find_constrained_arg(cnd::Conditional, fargs::Vector{Any}, sv::InferenceState)
    for i in 1:length(fargs)
        holds_slot_value(fargs[i], cnd.slot, cnd.ssadef, sv) && return i
    end
    return nothing
end

# checks if all argtypes have additional information other than what `Type` can provide
function is_all_overridden(interp::AbstractInterpreter, (; fargs, argtypes)::ArgInfo, sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    for i in 1:length(argtypes)
        a = argtypes[i]
        if has_conditional(𝕃ᵢ, sv) && isa(a, Conditional) && fargs !== nothing
            is_const_prop_profitable_conditional(a, fargs, sv) || return false
        else
            is_forwardable_argtype(𝕃ᵢ, widenslotwrapper(a)) || return false
        end
    end
    return true
end

function force_const_prop(interp::AbstractInterpreter, @nospecialize(f), method::Method)
    return is_aggressive_constprop(method) ||
           InferenceParams(interp).aggressive_constant_propagation ||
           !iszero(typename(typeof(f)).constprop_heuristic & Core.FORCE_CONST_PROP)
end

function const_prop_function_heuristic(interp::AbstractInterpreter, @nospecialize(f),
    arginfo::ArgInfo, all_overridden::Bool, sv::AbsIntState)
    argtypes = arginfo.argtypes
    heuristic = typename(typeof(f)).constprop_heuristic
    if length(argtypes) > 1
        𝕃ᵢ = typeinf_lattice(interp)
        if !iszero(heuristic & Core.ARRAY_INDEX_HEURISTIC)
            arrty = argtypes[2]
            # don't propagate constant index into indexing of non-constant array
            if arrty isa Type && arrty <: AbstractArray && !issingletontype(arrty)
                # For static arrays, allow the constprop if we could possibly
                # deduce nothrow as a result.
                still_nothrow = isa(sv, InferenceState) ? is_nothrow(sv.ipo_effects) : false
                if !still_nothrow || ismutabletype(arrty)
                    return false
                end
            elseif ⊑(𝕃ᵢ, arrty, Array) || ⊑(𝕃ᵢ, arrty, GenericMemory)
                return false
            end
        end
        if !iszero(heuristic & Core.ITERATE_HEURISTIC)
            itrty = argtypes[2]
            if ⊑(𝕃ᵢ, itrty, Array) || ⊑(𝕃ᵢ, itrty, GenericMemory)
                return false
            end
        end
    end
    if !all_overridden && !iszero(heuristic & Core.SAMETYPE_HEURISTIC)
        # it is almost useless to inline the op when all the same type,
        # but highly worthwhile to inline promote of a constant
        length(argtypes) > 2 || return false
        t1 = widenconst_split(argtypes[2])
        for i in 3:length(argtypes)
            at = argtypes[i]
            ty = isvarargtype(at) ? unwraptv(at) : widenconst_split(at)
            if ty !== t1
                return true
            end
        end
        return false
    end
    return true
end

# This is a heuristic to avoid trying to const prop through complicated functions
# where we would spend a lot of time, but are probably unlikely to get an improved
# result anyway.
function const_prop_methodinstance_heuristic(interp::AbstractInterpreter,
    inf_result::Union{InferenceResult,Nothing}, mi::MethodInstance, ::ArgInfo, sv::AbsIntState)
    method = mi.def::Method
    if method.is_for_opaque_closure
        # Not inlining an opaque closure can be very expensive, so be generous
        # with the const-prop-ability. It is quite possible that we can't infer
        # anything at all without const-propping, so the inlining check below
        # isn't particularly helpful here.
        return true
    end
    # now check if the source of this method instance is inlineable, since the extended type
    # information we have here would be discarded if it is not inlined into a callee context
    # (modulo the inferred return type that can be potentially refined)
    if is_declared_inline(method)
        # this method is declared as `@inline` and will be inlined
        return true
    end
    flag = get_curr_ssaflag(sv)
    if is_stmt_inline(flag)
        # force constant propagation for a call that is going to be inlined
        # since the inliner will try to find this constant result
        # if these constant arguments arrive there
        return true
    elseif is_stmt_noinline(flag)
        # this call won't be inlined, thus this constant-prop' will most likely be unfruitful
        return false
    else
        # Peek at the inferred result for the method to determine if the optimizer
        # was able to cut it down to something simple (inlineable in particular).
        # If so, there will be a good chance we might be able to const prop
        # all the way through and learn something new.
        if inf_result isa InferenceResult
            inferred = inf_result.src
            # TODO propagate a specific `CallInfo` that conveys information about this call
            if src_inlining_policy(interp, mi, inferred, NoCallInfo(), IR_FLAG_NULL)
                return true
            end
        end
    end
    return false # the cache isn't inlineable, so this constant-prop' will most likely be unfruitful
end

function semi_concrete_eval_call(interp::AbstractInterpreter,
    mi::MethodInstance, result::MethodCallResult, arginfo::ArgInfo, sv::AbsIntState)
    call_result = result.call_result
    call_result isa LocalInferenceResult || return nothing
    inf_result = call_result.result
    edge = result.edge
    edge isa CodeInstance || return nothing
    proof = inference_proof(call_result)
    inferred = inf_result.src
    src_inlining_policy(interp, mi, inferred, NoCallInfo(), IR_FLAG_NULL) || return nothing # hack to work-around test failures caused by #58183 until both it and #48913 are fixed
    irsv = IRInterpretationState(interp, edge, mi, arginfo.argtypes, inferred,
                                 proof_worlds(proof))
    irsv === nothing && return nothing
    assign_parentchild!(irsv, sv)
    rt, (nothrow, noub) = ir_abstract_constant_propagation(interp, irsv)
    @assert !(rt isa Conditional || rt isa MustAlias) "invalid lattice element returned from irinterp"
    if !(isa(rt, Type) && hasintersect(rt, Bool))
        ir = irsv.ir
        # TODO (#48913) enable double inlining pass when there are any calls
        # that are newly resolved by irinterp
        # state = InliningState(interp)
        # ir = ssa_inlining_pass!(irsv.ir, state, propagate_inbounds(irsv))
        effects = result.effects
        if nothrow
            effects = Effects(effects; nothrow=true)
        end
        if noub
            effects = Effects(effects; noub=ALWAYS_TRUE)
        end
        exct = refine_exception_type(result.exct, effects)
        proof_edges = Any[]
        add_inference_proof!(proof_edges, proof, edge)
        for info in ir.stmts.info
            add_edges!(proof_edges, info)
        end
        append!(proof_edges, irsv.edges)
        semi_concrete_proof = LocalInferenceProof(irsv.valid_worlds,
            Core.svec(proof_edges...))
        semi_concrete_result = SemiConcreteResult(edge, ir, effects, spec_info(irsv);
                                                  proof = semi_concrete_proof)
        return ConstCallResult(rt, exct, semi_concrete_result, effects)
    end
    nothing
end

function const_prop_result(local_result::LocalInferenceResult)
    inf_result = local_result.result
    return ConstCallResult(inf_result.result, inf_result.exc_result, local_result,
                           inf_result.ipo_effects)
end

# return cached result of constant analysis
return_localcache_result(::AbstractInterpreter, local_result::LocalInferenceResult, ::AbsIntState) =
    const_prop_result(local_result)

function const_prop_inference_proof(frame::InferenceState, result::MethodCallResult,
                                    concrete_eval_result::Union{Nothing,ConstCallResult})
    proof_edges = Any[]
    valid_worlds = frame.valid_worlds
    # This proof is cached independently of the executable target chosen at a
    # particular call site, so it must remain self-contained. Pairing/elision is
    # only valid later, when the cached result is attached to a concrete CallInfo.
    add_result_proof!(proof_edges, result.call_result)
    if result.call_result !== nothing
        valid_worlds = intersect(valid_worlds,
            proof_worlds(inference_proof(result.call_result)))
    end
    if concrete_eval_result !== nothing
        add_result_proof!(proof_edges, concrete_eval_result.const_result)
        valid_worlds = intersect(valid_worlds,
            proof_worlds(inference_proof(concrete_eval_result.const_result)))
    end
    append!(proof_edges, frame.edges)
    return LocalInferenceProof(valid_worlds, Core.svec(proof_edges...))
end

function compute_forwarded_argtypes(interp::AbstractInterpreter, arginfo::ArgInfo, sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    if has_mustalias(𝕃ᵢ, sv) || has_conditional(𝕃ᵢ, sv)
        return ForwardableArgtypes(arginfo, sv)
    end
    return SimpleArgtypes(arginfo.argtypes)
end

function const_prop_call(interp::AbstractInterpreter,
    mi::MethodInstance, result::MethodCallResult, arginfo::ArgInfo, sv::AbsIntState,
    concrete_eval_result::Union{Nothing,ConstCallResult}=nothing)
    𝕃ᵢ = typeinf_lattice(interp)
    forwarded_argtypes = compute_forwarded_argtypes(interp, arginfo, sv)
    # use `cache_argtypes` that has been constructed for fresh regular inference if available
    call_result = result.call_result
    if call_result isa LocalInferenceResult
        cache_argtypes = call_result.result.argtypes
    else
        cache_argtypes = matching_cache_argtypes(𝕃ᵢ, mi)
    end
    argtypes = matching_cache_argtypes(𝕃ᵢ, mi, forwarded_argtypes, cache_argtypes)
    argtypes = get_nospecializeinfer_argtypes(argtypes, cache_argtypes, mi.def::Method)
    inf_result = constprop_cache_lookup(𝕃ᵢ, mi, argtypes, get_inference_cache(interp),
        get_inference_world(interp))
    if inf_result === missing
        # a previous const-prop attempt hit a cycle and produced a limited result;
        # don't re-attempt the same work that would lead to the same limited outcome
        add_remark!(interp, sv, "[constprop] Found cached but limited constant inference result")
        return nothing
    elseif inf_result isa LocalInferenceResult
        # found the cache for this constant prop'
        @assert inf_result.result.linfo === mi "MethodInstance for cached inference result does not match"
        return return_localcache_result(interp, inf_result, sv)
    elseif inf_result isa InferenceResult
        # Raw entries are internal sentinels for an unresolved constant-inference cycle.
        @assert inf_result.result === nothing
        add_remark!(interp, sv, "[constprop] Found cached constant inference in a cycle")
        return nothing
    end
    overridden_by_const = falses(length(argtypes))
    for i = 1:length(argtypes)
        if unwrapva(argtypes[i]) !== argtype_by_index(cache_argtypes, i)
            overridden_by_const[i] = true
        end
    end
    if !any(overridden_by_const)
        add_remark!(interp, sv, "[constprop] Could not handle constant info in matching_cache_argtypes")
        return nothing
    end
    # perform fresh constant prop'
    inf_result = InferenceResult(mi, argtypes, overridden_by_const)
    frame = InferenceState(inf_result, #=cache_mode=#:local, interp) # TODO: this should also be converted to a stackless Future
    if frame === nothing
        add_remark!(interp, sv, "[constprop] Could not retrieve the source")
        return nothing # this is probably a bad generated function (unsound), but just ignore it
    end
    assign_parentchild!(frame, sv)
    if !typeinf(interp, frame)
        sv.time_caches += frame.time_caches
        sv.time_paused += frame.time_paused
        add_remark!(interp, sv, "[constprop] Fresh constant inference hit a cycle")
        @assert frame.frameid != 0 && frame.cycleid == frame.frameid
        callstack = frame.callstack
        @assert callstack[end] === frame && length(callstack) == frame.frameid
        pop!(callstack)
        # add to the cache to record that this will always fail
        inf_result.cache_world = get_inference_world(interp)::UInt
        push!(get_inference_cache(interp), inf_result)
        return nothing
    end
    if inf_result.tombstone
        # This const-prop attempt resolved but hit a cycle and produced a limited result.
        # The tombstoned entry is already cached by `promotecache!` via the normal local
        # cache mechanism, so `constprop_cache_lookup` will find it on subsequent lookups.
        add_remark!(interp, sv, "[constprop] Constant inference produced a limited result")
        return nothing
    end
    @assert frame.frameid != 0 && frame.cycleid == frame.frameid
    @assert frame.parentid == sv.frameid
    @assert inf_result.result !== nothing
    # ForwardableArgtypes is allowed, because the only case in which it modifies
    # the argtypes is when one of the argtypes is a `Conditional` or `MustAlias`, in
    # which case concrete_eval_result will not be available (all args must be `Const`).
    if concrete_eval_result !== nothing && isa(forwarded_argtypes, Union{SimpleArgtypes,ForwardableArgtypes})
        # override return type and effects with concrete evaluation result if available
        inf_result.result = concrete_eval_result.rt
        inf_result.ipo_effects = concrete_eval_result.effects
    end
    # The caller may retain regular-inference return/exception facts while taking
    # only an effect (or another component) from constant propagation. Make the
    # const result's proof certify every input to that component-wise merge, not
    # merely the const-prop frame itself.
    proof = const_prop_inference_proof(frame, result, concrete_eval_result)
    local_result = LocalInferenceResult(inf_result, proof, get_inference_world(interp))
    push!(get_inference_cache(interp), local_result)
    return const_prop_result(local_result)
end

struct ForwardableArgtypes
    arginfo::ArgInfo
    sv::InferenceState
end

function find_mustalias_target_arg(ma::MustAlias, fargs::Vector{Any}, sv::InferenceState)
    for i in 1:length(fargs)
        holds_slot_value(fargs[i], ma.slot, ma.ssadef, sv) && return i
    end
    return nothing
end

function matching_cache_argtypes(𝕃::AbstractLattice, mi::MethodInstance,
                                 forwardable_argtypes::ForwardableArgtypes,
                                 cache_argtypes::Vector{Any})
    (; arginfo, sv) = forwardable_argtypes
    (; fargs, argtypes) = arginfo
    given_argtypes = Vector{Any}(undef, length(argtypes))
    def = mi.def::Method
    nargs = Int(def.nargs)
    for i in 1:length(argtypes)
        argtype = argtypes[i]
        # forward `Conditional` if it conveys a constraint on any other argument
        if isa(argtype, Conditional) && fargs !== nothing
            cnd = argtype
            slotid = find_constrained_arg(cnd, fargs, sv)
            if slotid !== nothing
                # using union-split signature, we may be able to narrow down `Conditional`
                sigt = widenconst(slotid > nargs ? argtypes[slotid] : cache_argtypes[slotid])
                ⊓ = meet(𝕃)
                thentype = cnd.thentype ⊓ sigt
                elsetype = cnd.elsetype ⊓ sigt
                if thentype === Bottom && elsetype === Bottom
                    # we accidentally proved this method match is impossible
                    # TODO bail out here immediately rather than just propagating Bottom ?
                    given_argtypes[i] = Bottom
                else
                    given_argtypes[i] = Conditional(slotid, #= ssadef =# 0, thentype, elsetype)
                end
                continue
            end
        end
        # forward `MustAlias` if it conveys aliasing on any other argument
        if isa(argtype, MustAlias) && fargs !== nothing
            slotid = find_mustalias_target_arg(argtype, fargs, sv)
            if slotid !== nothing
                sigt = widenconst(slotid > nargs ? argtypes[slotid] : cache_argtypes[slotid])
                if ⊑(𝕃, argtype.vartyp, sigt)
                    given_argtypes[i] = MustAlias(slotid, 0, argtype.vartyp, argtype.fldidx, argtype.fldtyp)
                    continue
                end
            end
        end
        given_argtypes[i] = widenslotwrapper(argtype)
    end
    return pick_const_args!(𝕃, given_argtypes, cache_argtypes)
end

# Call `f(slot, def)` for each slot whose value `arg` may hold, where `def` is the definition
# of `slot` that the value came from, `typemin(Int)` if that is not known, or `nothing` if
# `arg` is the slot itself. Stops at the first result of `f` other than `nothing`, and returns it.
function foreach_slot_source(f::F, @nospecialize(arg), sv::InferenceState) where {F}
    isa(arg, Argument) && (arg = SlotNumber(arg.n))
    isa(arg, SlotNumber) && return f(arg, nothing)
    isa(arg, SSAValue) || return nothing
    code = sv.src.code
    init = arg.id
    while isa(code[init], SSAValue)
        init = (code[init]::SSAValue).id
    end
    src = code[init]
    isa(src, Argument) && (src = SlotNumber(src.n))
    if isa(src, SlotNumber) # %init = x
        r = f(src, slot_ssadef_before(sv, src, init))
        r === nothing || return r
    end
    def = SSAValue(init)
    for i in sv.ssavalue_uses[init] # x = %init
        e = code[i]
        if isexpr(e, :(=)) && e.args[2] === def
            lhs = e.args[1]
            if isa(lhs, SlotNumber)
                r = f(lhs, i)
                r === nothing || return r
            end
        end
    end
    return nothing
end

# Whether `slot` still has the definition `def` at the current statement.
function slot_has_def(slot::SlotNumber, def::Union{Int,Nothing}, vtypes::Union{VarTable,Nothing},
                      sv::InferenceState)
    def === nothing && return true
    def == typemin(Int) && return false
    if vtypes === nothing
        return slot_ssadef_before(sv, slot, sv.currpc) == def
    end
    return vtypes[slot_id(slot)].ssadef == def
end

# Whether `arg` holds the value of slot `slot` from its current definition `ssadef`.
holds_slot_value(@nospecialize(arg), slot::Int, ssadef::Int, sv::InferenceState) =
    foreach_slot_source(arg, sv) do s::SlotNumber, def::Union{Int,Nothing}
        slot_id(s) == slot && (def === nothing || def == ssadef) ? true : nothing
    end === true
holds_slot_value(@nospecialize(arg), ::Int, ::Int, ::IRInterpretationState) = false

# A slot whose current value `arg` holds, to attach a `Conditional` or `MustAlias` to.
ssa_def_slot(@nospecialize(arg), vtypes::Union{VarTable,Nothing}, sv::InferenceState) =
    foreach_slot_source(arg, sv) do s::SlotNumber, def::Union{Int,Nothing}
        slot_has_def(s, def, vtypes, sv) ? s : nothing
    end

# The reaching definition of `slot` just before statement `pc` (see `VarState`).
function slot_ssadef_before(sv::InferenceState, slot::SlotNumber, pc::Int)
    bb = block_for_inst(sv.cfg, pc)
    entry = sv.bb_states[bb]
    entry === nothing && return typemin(Int)
    defs = sv.slot_defs[slot_id(slot)]
    i = searchsortedlast(defs.data, pc - 1, defs.start, defs.stop, Forward)
    if i ≥ defs.start && defs.data[i] ≥ first(sv.cfg.blocks[bb].stmts)
        return defs.data[i]
    end
    return entry.vartable[slot_id(slot)].ssadef
end

# No slots in irinterp
ssa_def_slot(@nospecialize(arg), ::Union{VarTable,Nothing}, ::IRInterpretationState) = nothing

struct AbstractIterationResult
    cti::Vector{Any}
    info::MaybeAbstractIterationInfo
    ai_effects::Effects
end
AbstractIterationResult(cti::Vector{Any}, info::MaybeAbstractIterationInfo) =
    AbstractIterationResult(cti, info, EFFECTS_TOTAL)

# `typ` is the inferred type for expression `arg`.
# if the expression constructs a container (e.g. `svec(x,y,z)`),
# refine its type to an array of element types.
# Union of Tuples of the same length is converted to Tuple of Unions.
# returns an array of types
function precise_container_type(interp::AbstractInterpreter, @nospecialize(itft), @nospecialize(typ),
                                vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    if isa(typ, PartialStruct)
        widet = unwrap_unionall(typ.typ)
        if isa(widet, DataType)
            if widet.name === Tuple.name
                return Future(AbstractIterationResult(typ.fields, nothing))
            elseif widet.name === _NAMEDTUPLE_NAME
                return Future(AbstractIterationResult(typ.fields, nothing))
            end
        end
    end

    if isa(typ, Const)
        val = typ.val
        if isa(val, SimpleVector) || isa(val, Tuple) || isa(val, NamedTuple)
            return Future(AbstractIterationResult(Any[ Const(val[i]) for i in 1:length(val) ], nothing)) # avoid making a tuple Generator here!
        end
    end

    tti0 = widenconst(typ)
    tti = unwrap_unionall(tti0)
    if isa(tti, DataType) && tti.name === _NAMEDTUPLE_NAME
        # A NamedTuple iteration is the same as the iteration of its Tuple parameter:
        # compute a new `tti == unwrap_unionall(tti0)` based on that Tuple type
        tti = unwraptv(tti.parameters[2])
        tti0 = rewrap_unionall(tti, tti0)
    end
    if isa(tti, Union)
        utis = uniontypes(tti)
        # refine the Union to remove elements that are not valid tags for objects
        filter!(@nospecialize(x) -> valid_as_lattice(x, true), utis)
        if length(utis) == 0
            return Future(AbstractIterationResult(Any[], nothing)) # oops, this statement was actually unreachable
        elseif length(utis) == 1
            tti = utis[1]
            tti0 = rewrap_unionall(tti, tti0)
        else
            if any(@nospecialize(t) -> !isa(t, DataType) || !(t <: Tuple) || !isknownlength(t), utis)
                return Future(AbstractIterationResult(Any[Vararg{Any}], nothing, Effects()))
            end
            ltp = length((utis[1]::DataType).parameters)
            for t in utis
                if length((t::DataType).parameters) != ltp
                    return Future(AbstractIterationResult(Any[Vararg{Any}], nothing))
                end
            end
            result = Any[ Union{} for _ in 1:ltp ]
            for t in utis
                tps = (t::DataType).parameters
                for j in 1:ltp
                    @assert valid_as_lattice(tps[j], true)
                    result[j] = tmerge(result[j], rewrap_unionall(tps[j], tti0))
                end
            end
            return Future(AbstractIterationResult(result, nothing))
        end
    end
    if tti0 <: Tuple
        if isa(tti0, DataType)
            return Future(AbstractIterationResult(Any[ p for p in tti0.parameters ], nothing))
        elseif !isa(tti, DataType)
            return Future(AbstractIterationResult(Any[Vararg{Any}], nothing))
        else
            len = length(tti.parameters)
            last = tti.parameters[len]
            va = isvarargtype(last)
            elts = Any[ fieldtype(tti0, i) for i = 1:len ]
            if va
                if elts[len] === Union{}
                    pop!(elts)
                else
                    elts[len] = Vararg{elts[len]}
                end
            end
            return Future(AbstractIterationResult(elts, nothing))
        end
    elseif tti0 === SimpleVector
        return Future(AbstractIterationResult(Any[Vararg{Any}], nothing))
    elseif tti0 === Any
        return Future(AbstractIterationResult(Any[Vararg{Any}], nothing, Effects()))
    elseif tti0 <: Array || tti0 <: GenericMemory
        # Reading the elements has the effects of `memoryrefget`: the result depends on
        # mutable memory, and an `#undef` element throws `UndefRefError`.
        T = eltype(tti0)
        maybe_atomic = !(tti0 <: Array || tti0 <: GenericMemory{:not_atomic})
        nothrow = !element_undefable(T, maybe_atomic)
        effects = Effects(EFFECTS_TOTAL; consistent=CONSISTENT_IF_INACCESSIBLEMEMONLY,
            inaccessiblememonly=INACCESSIBLEMEM_OR_ARGMEMONLY, nothrow)
        cti = T === Union{} ? Any[] : Any[Vararg{T}]
        return Future(AbstractIterationResult(cti, nothing, effects))
    else
        return abstract_iteration(interp, itft, typ, vtypes, sv)
    end
end

# State and captured context for the `iterate(arg)` / `iterate(arg, state)` continuations
# (`InferIterate` / `InferIterate2Arg` below). User-derived data (`iteratef`, `itertype`) is
# held here behind `@nospecialize` so that these continuations are not specialized on user
# types (cf. `CallInferenceState`, `AbstractApplyState`, which exist for the same reason).
mutable struct AbstractIterationState
    stateordonet
    stateordonet_widened
    valtype
    statetype
    iteratef
    itertype
    may_have_terminated::Bool
    nextstate::UInt8
    const vtypes::Union{VarTable,Nothing}
    const iterateresult::Future{AbstractIterationResult}
    const call1future::Future{CallMeta}
    const calls::Vector{CallMeta}
    const ret::Vector{Any}
    call2future::Future{CallMeta}
    function AbstractIterationState(
            @nospecialize(iteratef), @nospecialize(itertype), vtypes::Union{VarTable,Nothing},
            iterateresult::Future{AbstractIterationResult}, call1future::Future{CallMeta}
        )
        return new(
            #=stateordonet=#Bottom, #=stateordonet_widened=#Bottom, #=valtype=#Bottom, #=statetype=#Bottom,
            iteratef, itertype, #=may_have_terminated=#false, #=nextstate=#0x00,
            vtypes, iterateresult, call1future, #=calls=#CallMeta[], #=ret=#Any[])
    end
end

# continuation for `iterate(arg)`
struct InferIterate
    state::AbstractIterationState
end
# continuation for `iterate(arg, state)`
struct InferIterate2Arg
    state::AbstractIterationState
end

# simulate iteration protocol on container type up to fixpoint
function abstract_iteration(interp::AbstractInterpreter, @nospecialize(itft), @nospecialize(itertype),
                            vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    if isa(itft, Const)
        iteratef = itft.val
    else
        return Future(AbstractIterationResult(Any[Vararg{Any}], nothing, Effects()))
    end
    @assert !isvarargtype(itertype)
    iterateresult = Future{AbstractIterationResult}()
    call1future = abstract_call_known(interp, iteratef, ArgInfo(nothing, Any[itft, itertype]), StmtInfo(true, false), vtypes, sv)::Future{CallMeta}
    state = AbstractIterationState(iteratef, itertype, vtypes, iterateresult, call1future)
    inferiterate = InferIterate(state)
    # continue making progress as soon as possible, on iterate(arg)
    if !(isready(call1future) && inferiterate(interp, sv))
        push!(sv.tasks, inferiterate)
    end
    return iterateresult
end

function (inferiterate::InferIterate)(interp, sv)
    state = inferiterate.state
    call1 = state.call1future[]
    # Return Bottom if this is not an iterator.
    # WARNING: Changes to the iteration protocol must be reflected here,
    # this is not just an optimization.
    # TODO: this doesn't realize that Array, GenericMemory, SimpleVector, Tuple, and NamedTuple do not use the iterate protocol
    if call1.rt === Bottom
        state.iterateresult[] = AbstractIterationResult(Any[Bottom], AbstractIterationInfo(CallMeta[CallMeta(Bottom, Any, call1.effects, call1.info)], true))
        return true
    end
    push!(state.calls, call1)
    state.stateordonet = call1.rt
    state.stateordonet_widened = widenconst(call1.rt)
    # continue making progress as much as possible, on iterate(arg, state)
    inferiterate_2arg = InferIterate2Arg(state)
    inferiterate_2arg(interp, sv) || push!(sv.tasks, inferiterate_2arg)
    return true
end

function (inferiterate_2arg::InferIterate2Arg)(interp, sv)
    state = inferiterate_2arg.state
    𝕃ᵢ = typeinf_lattice(interp)
    iteratef = state.iteratef
    itertype = state.itertype
    vtypes = state.vtypes
    calls = state.calls
    ret = state.ret
    iterateresult = state.iterateresult
    if state.nextstate === 0x1
        state.nextstate = 0xff
        @goto state1
    elseif state.nextstate === 0x2
        state.nextstate = 0xff
        @goto state2
    else
        @assert state.nextstate === 0x0
        state.nextstate = 0xff
    end

    # Try to unroll the iteration up to max_tuple_splat, which covers any finite
    # length iterators, or interesting prefix
    while true
        stateordonet_widened = state.stateordonet_widened
        if stateordonet_widened === Nothing
            iterateresult[] = AbstractIterationResult(ret, AbstractIterationInfo(calls, true))
            return true
        end
        if Nothing <: stateordonet_widened || length(ret) >= InferenceParams(interp).max_tuple_splat
            break
        end
        if (!isa(stateordonet_widened, DataType) ||
            !(stateordonet_widened <: Tuple) ||
            isvatuple(stateordonet_widened) ||
            length(stateordonet_widened.parameters) != 2)
            break
        end
        nstatetype = getfield_tfunc(𝕃ᵢ, state.stateordonet, Const(2))
        # If there's no new information in this statetype, don't bother continuing,
        # the iterator won't be finite.
        if ⊑(𝕃ᵢ, nstatetype, state.statetype)
            iterateresult[] = AbstractIterationResult(Any[Bottom], AbstractIterationInfo(calls, false), EFFECTS_THROWS)
            return true
        end
        state.valtype = getfield_tfunc(𝕃ᵢ, state.stateordonet, Const(1))
        push!(ret, state.valtype)
        state.statetype = nstatetype
        state.call2future = abstract_call_known(
            interp, iteratef, ArgInfo(nothing, Any[Const(iteratef), itertype, state.statetype]),
            StmtInfo(true, false), vtypes, sv)::Future{CallMeta}
        if !isready(state.call2future)
            state.nextstate = 0x1
            return false
            @label state1
        end
        let call = state.call2future[]
            push!(calls, call)
            state.stateordonet = call.rt
            state.stateordonet_widened = widenconst(state.stateordonet)
        end
    end
    # From here on, we start asking for results on the widened types, rather than
    # the precise (potentially const) state type
    # statetype and valtype are reinitialized in the first iteration below from the
    # (widened) stateordonet, which has not yet been fully analyzed in the loop above
    state.valtype = state.statetype = Bottom
    state.may_have_terminated = Nothing <: state.stateordonet_widened
    while state.valtype !== Any
        nounion = typeintersect(state.stateordonet_widened, Tuple{Any,Any})
        if nounion !== Union{} && !isa(nounion, DataType)
            # nounion is of a type we cannot handle
            state.valtype = Any
            break
        end
        if nounion === Union{} || (nounion.parameters[1] <: state.valtype && nounion.parameters[2] <: state.statetype)
            # reached a fixpoint or iterator failed/gave invalid answer
            if !hasintersect(state.stateordonet_widened, Nothing)
                # ... but cannot terminate
                if state.may_have_terminated
                    # ... and iterator may have terminated prior to this loop, but not during it
                    state.valtype = Bottom
                else
                    #  ... or cannot have terminated prior to this loop
                    iterateresult[] = AbstractIterationResult(Any[Bottom], AbstractIterationInfo(calls, false), Effects())
                    return true
                end
            end
            break
        end
        state.valtype = tmerge(state.valtype, nounion.parameters[1])
        state.statetype = tmerge(state.statetype, nounion.parameters[2])
        state.call2future = abstract_call_known(
            interp, iteratef, ArgInfo(nothing, Any[Const(iteratef), itertype, state.statetype]),
            StmtInfo(true, false), vtypes, sv)::Future{CallMeta}
        if !isready(state.call2future)
            state.nextstate = 0x2
            return false
            @label state2
        end
        let call = state.call2future[]
            push!(calls, call)
            state.stateordonet = call.rt
            state.stateordonet_widened = widenconst(state.stateordonet)
        end
    end
    if state.valtype !== Union{}
        push!(ret, Vararg{state.valtype})
    end
    iterateresult[] = AbstractIterationResult(ret, AbstractIterationInfo(calls, false))
    return true
end

mutable struct AbstractApplyState
    res
    exctype
    i::Int
    j::Int
    nextstate::UInt8
    all_effects::Effects
    ctypes::Vector{Vector{Any}}
    ctypes´::Vector{Vector{Any}}
    infos::Vector{Vector{MaybeAbstractIterationInfo}}
    infos´::Vector{Vector{MaybeAbstractIterationInfo}}
    argtypesi::Vector{Any}
    ctfuture::Future{AbstractIterationResult}
    callfuture::Future{CallMeta}
    function AbstractApplyState(
            res, exctype, i::Int, j::Int, nextstate::UInt8, all_effects::Effects,
            ctypes::Vector{Vector{Any}}, ctypes´::Vector{Vector{Any}},
            infos::Vector{Vector{MaybeAbstractIterationInfo}},
            infos´::Vector{Vector{MaybeAbstractIterationInfo}},
        )
        @nospecialize res exctype
        return new(res, exctype, i, j, nextstate, all_effects, ctypes, ctypes´, infos, infos´)
    end
end

# do apply(af, fargs...), where af is a function value
function abstract_apply(interp::AbstractInterpreter, argtypes::Vector{Any}, si::StmtInfo,
                        vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    itft = Core.Box(argtype_by_index(argtypes, 2))
    aft = argtype_by_index(argtypes, 3)
    (itft.contents === Bottom || aft === Bottom) && return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
    aargtypes = argtype_tail(argtypes, 4)
    aftw = widenconst(aft)
    if !isa(aft, Const) && !isa(aft, PartialOpaque) && (!isType(aftw) || has_free_typevars(aftw))
        if !isconcretetype(aftw) || (aftw <: Builtin)
            add_remark!(interp, sv, "Core._apply_iterate called on a function of a non-concrete type")
            # bail now, since it seems unlikely that abstract_call will be able to do any better after splitting
            # this also ensures we don't call abstract_call_gf_by_type below on an IntrinsicFunction or Builtin
            return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
        end
    end
    splitunions = 1 < unionsplitcost(typeinf_lattice(interp), aargtypes) <= InferenceParams(interp).max_apply_union_enum
    retinfos = ApplyCallInfo[]
    retinfo = UnionSplitApplyCallInfo(retinfos)
    applyresult = Future{CallMeta}()
    state = AbstractApplyState(Union{}, Union{}, 1, 1, 0x00, EFFECTS_TOTAL,
        Vector{Any}[Any[aft]], Vector{Any}[],
        Vector{MaybeAbstractIterationInfo}[MaybeAbstractIterationInfo[]], Vector{MaybeAbstractIterationInfo}[])

    function infercalls(interp, sv)
        # n.b. Remember that variables will lose their values across restarts,
        # so be sure to manually hoist any values that must be preserved and do
        # not rely on program order.
        # This is a little more complex than the closure continuations often used elsewhere, but avoids needing to manage all of that indentation
        if state.nextstate === 0x1
            state.nextstate = 0xff
            @goto state1
        elseif state.nextstate === 0x2
            state.nextstate = 0xff
            @goto state2
        elseif state.nextstate === 0x3
            state.nextstate = 0xff
            @goto state3
        else
            @assert state.nextstate === 0x0
            state.nextstate = 0xff
        end
        while state.i <= length(aargtypes)
            state.argtypesi = (splitunions ? uniontypes(aargtypes[state.i]) : Any[aargtypes[state.i]])
            state.i += 1
            state.j = 1
            while state.j <= length(state.argtypesi)
                ti = state.argtypesi[state.j]
                state.j += 1
                if !isvarargtype(ti)
                    state.ctfuture = precise_container_type(interp, itft.contents, ti, vtypes, sv)::Future{AbstractIterationResult}
                    if !isready(state.ctfuture)
                        state.nextstate = 0x1
                        return false
                        @label state1
                    end
                    (;cti, info, ai_effects) = state.ctfuture[]
                else
                    state.ctfuture = precise_container_type(interp, itft.contents, unwrapva(ti), vtypes, sv)::Future{AbstractIterationResult}
                    if !isready(state.ctfuture)
                        state.nextstate = 0x2
                        return false
                        @label state2
                    end
                    (;cti, info, ai_effects) = state.ctfuture[]
                    # We can't represent a repeating sequence of the same types,
                    # so tmerge everything together to get one type that represents
                    # everything.
                    if !isempty(cti)
                        argt = cti[end]
                        if isvarargtype(argt)
                            argt = unwrapva(argt)
                        end
                        for k in 1:(length(cti)-1)
                            argt = tmerge(argt, cti[k])
                        end
                        cti = Any[Vararg{argt}]
                    end
                end
                state.all_effects = merge_effects(state.all_effects, ai_effects)
                if info !== nothing
                    for call in info.each
                        state.all_effects = merge_effects(state.all_effects, call.effects)
                    end
                end
                if any(@nospecialize(t) -> t === Bottom, cti)
                    continue
                end
                for k = 1:length(state.ctypes)
                    ct = state.ctypes[k]
                    if isvarargtype(ct[end])
                        # This is vararg, we're not gonna be able to do any inlining,
                        # drop the info
                        info = nothing
                        tail = tuple_tail_elem(typeinf_lattice(interp), unwrapva(ct[end]), cti)
                        push!(state.ctypes´, push!(ct[1:(end - 1)], tail))
                    else
                        push!(state.ctypes´, append!(ct[:], cti))
                    end
                    push!(state.infos´, push!(copy(state.infos[k]), info))
                end
            end
            # swap for the new array and empty the temporary one
            state.ctypes´, state.ctypes = state.ctypes, state.ctypes´
            state.infos´, state.infos = state.infos, state.infos´
            empty!(state.ctypes´)
            empty!(state.infos´)
        end
        state.all_effects.nothrow || (state.exctype = Any)

        state.i = 1
        while state.i <= length(state.ctypes)
            ct = state.ctypes[state.i]
            if bail_out_apply(interp, InferenceLoopState(state.res, state.all_effects), sv)
                add_remark!(interp, sv, "_apply_iterate inference reached maximally imprecise information: bailing on analysis of more methods.")
                # there is unanalyzed candidate, widen type and effects to the top
                let retinfo = NoCallInfo() # NOTE this is necessary to prevent the inlining processing
                    applyresult[] = CallMeta(Any, Any, Effects(), retinfo)
                    return true
                end
            end
            lct = length(ct)
            # truncate argument list at the first Vararg
            for k = 1:lct-1
                cti = ct[k]
                if isvarargtype(cti)
                    ct[k] = tuple_tail_elem(typeinf_lattice(interp), unwrapva(cti), ct[(k+1):lct])
                    resize!(ct, k)
                    break
                end
            end
            state.callfuture = abstract_call(interp, ArgInfo(nothing, ct), si, vtypes, sv)::Future{CallMeta}
            if !isready(state.callfuture)
                state.nextstate = 0x3
                return false
                @label state3
            end
            let (; info, rt, exct, effects) = state.callfuture[]
                push!(retinfos, ApplyCallInfo(info, state.infos[state.i]))
                state.res = tmerge(typeinf_lattice(interp), state.res, rt)
                state.exctype = tmerge(typeinf_lattice(interp), state.exctype, exct)
                state.all_effects = merge_effects(state.all_effects, effects)
            end
            state.i += 1
        end
        # TODO: Add a special info type to capture all the iteration info.
        # For now, only propagate info if we don't also union-split the iteration
        applyresult[] = CallMeta(state.res, state.exctype, state.all_effects, retinfo)
        return true
    end # function infercalls
    # start making progress on the first call
    infercalls(interp, sv) || push!(sv.tasks, infercalls)
    return applyresult
end

function argtype_by_index(argtypes::Vector{Any}, i::Int)
    n = length(argtypes)
    na = argtypes[n]
    if isvarargtype(na)
        return i >= n ? unwrapva(na) : argtypes[i]
    else
        return i > n ? Bottom : argtypes[i]
    end
end

function argtype_tail(argtypes::Vector{Any}, i::Int)
    n = length(argtypes)
    if isvarargtype(argtypes[n]) && i > n
        i = n
    end
    return argtypes[i:n]
end

struct ConditionalTypes
    thentype
    elsetype
    ConditionalTypes(thentype, elsetype) = (@nospecialize; new(thentype, elsetype))
end

@inline function isa_condition(@nospecialize(xt), @nospecialize(ty), max_union_splitting::Int,
    @nospecialize(rt))
    if isa(rt, Const)
        xt = widenslotwrapper(xt)
        if rt.val === false
            return ConditionalTypes(Bottom, xt)
        elseif rt.val === true
            return ConditionalTypes(xt, Bottom)
        end
    end
    return isa_condition(xt, ty, max_union_splitting)
end
@inline function isa_condition(@nospecialize(xt), @nospecialize(ty), max_union_splitting::Int)
    tty_ub, isexact_tty = instanceof_tfunc(ty, true)
    tty = widenconst(xt)
    if isexact_tty && !isa(tty_ub, TypeVar)
        tty_lb = tty_ub # TODO: this would be wrong if !isexact_tty, but instanceof_tfunc doesn't preserve this info
        if !has_free_typevars(tty_lb) && !has_free_typevars(tty_ub)
            thentype = typeintersect(tty, tty_ub)
            if iskindtype(tty_ub) && thentype !== Bottom
                # `typeintersect` may be unable narrow down `Type`-type
                thentype = tty_ub
            end
            valid_as_lattice(thentype, true) || (thentype = Bottom)
            elsetype = typesubtract(tty, tty_lb, max_union_splitting)
            return ConditionalTypes(thentype, elsetype)
        end
    end
    return nothing
end

@inline function egal_condition(c::Const, @nospecialize(xt), max_union_splitting::Int,
    @nospecialize(rt))
    thentype = c
    elsetype = widenslotwrapper(xt)
    if rt === Const(false)
        thentype = Bottom
    elseif rt === Const(true)
        elsetype = Bottom
    elseif elsetype isa Type && issingletontype(typeof(c.val)) # can only widen a if it is a singleton
        elsetype = typesubtract(elsetype, typeof(c.val), max_union_splitting)
    end
    return ConditionalTypes(thentype, elsetype)
end
@inline function egal_condition(c::Const, @nospecialize(xt), max_union_splitting::Int)
    thentype = c
    elsetype = widenslotwrapper(xt)
    if elsetype isa Type && issingletontype(typeof(c.val)) # can only widen a if it is a singleton
        elsetype = typesubtract(elsetype, typeof(c.val), max_union_splitting)
    end
    return ConditionalTypes(thentype, elsetype)
end

function abstract_call_builtin(interp::AbstractInterpreter, f::Builtin, (; fargs, argtypes)::ArgInfo,
                               vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    @nospecialize f
    la = length(argtypes)
    𝕃ᵢ = typeinf_lattice(interp)
    ⊑, ⊏, ⊔, ⊓ = partialorder(𝕃ᵢ), strictpartialorder(𝕃ᵢ), join(𝕃ᵢ), meet(𝕃ᵢ)
    if has_conditional(𝕃ᵢ, sv) && f === Core.ifelse && fargs isa Vector{Any} && la == 4
        cnd = argtypes[2]
        if isa(cnd, Conditional)
            newcnd = widenconditional(cnd)
            tx = argtypes[3]
            ty = argtypes[4]
            if isa(newcnd, Const)
                # if `cnd` is constant, we should just respect its constantness to keep inference accuracy
                return newcnd.val::Bool ? tx : ty
            else
                # try to simulate this as a real conditional (`cnd ? x : y`), so that the penalty for using `ifelse` instead isn't too high
                if holds_slot_value(fargs[3], cnd.slot, cnd.ssadef, sv)
                    tx = (cnd.thentype ⊑ tx ? cnd.thentype : tx ⊓ widenconst(cnd.thentype))
                end
                if holds_slot_value(fargs[4], cnd.slot, cnd.ssadef, sv)
                    ty = (cnd.elsetype ⊑ ty ? cnd.elsetype : ty ⊓ widenconst(cnd.elsetype))
                end
                return tx ⊔ ty
            end
        end
    end
    ft = popfirst!(argtypes)
    rt = builtin_tfunction(interp, f, argtypes, sv)
    pushfirst!(argtypes, ft)
    if has_mustalias(𝕃ᵢ) && f === getfield && isa(fargs, Vector{Any}) && la ≥ 3
        a3 = argtypes[3]
        if isa(a3, Const)
            if rt !== Bottom && !isalreadyconst(rt)
                var = ssa_def_slot(fargs[2], vtypes, sv)
                if isa(var, SlotNumber)
                    vartyp = widenslotwrapper(argtypes[2])
                    fldidx = maybe_const_fldidx(vartyp, a3.val)
                    if fldidx !== nothing
                        # wrap this aliasable field into `MustAlias` for possible constraint propagations
                        @assert vtypes !== nothing
                        vtyp = vtypes[slot_id(var)]
                        return MustAlias(var, vtyp.ssadef, vartyp, fldidx, rt)
                    end
                end
            end
        end
    elseif has_conditional(𝕃ᵢ, sv) && (rt === Bool || (isa(rt, Const) && isa(rt.val, Bool))) && isa(fargs, Vector{Any})
        # perform very limited back-propagation of type information for `is` and `isa`
        if f === isa
            # try splitting value argument, based on types
            a = ssa_def_slot(fargs[2], vtypes, sv)
            a2 = argtypes[2]
            a3 = argtypes[3]
            if isa(a, SlotNumber)
                cndt = isa_condition(a2, a3, InferenceParams(interp).max_union_splitting, rt)
                if cndt !== nothing
                    @assert vtypes !== nothing
                    vtyp = vtypes[slot_id(a)]
                    return Conditional(a, vtyp.ssadef, cndt.thentype, cndt.elsetype)
                end
            end
            if isa(a2, MustAlias)
                if !isa(rt, Const) # skip refinement when the field is known precisely (just optimization)
                    cndt = isa_condition(a2, a3, InferenceParams(interp).max_union_splitting)
                    if cndt !== nothing
                        return form_mustalias_conditional(a2, cndt.thentype, cndt.elsetype)
                    end
                end
            end
            # try splitting type argument, based on value
            if isdispatchelem(widenconst(a2)) && a3 isa Union && !has_free_typevars(a3) && !isa(rt, Const)
                b = ssa_def_slot(fargs[3], vtypes, sv)
                if isa(b, SlotNumber)
                    # !(x isa T) implies !(Type{a2} <: T)
                    # TODO: complete splitting, based on which portions of the Union a3 for which isa_tfunc returns Const(true) or Const(false) instead of Bool
                    elsetype = typesubtract(a3, Type{widenconst(a2)}, InferenceParams(interp).max_union_splitting)
                    @assert vtypes !== nothing
                    vtyp = vtypes[slot_id(b)]
                    return Conditional(b, vtyp.ssadef, a3, elsetype)
                end
            end
        elseif f === (===)
            a = ssa_def_slot(fargs[2], vtypes, sv)
            b = ssa_def_slot(fargs[3], vtypes, sv)
            aty = argtypes[2]
            bty = argtypes[3]
            # if doing a comparison to a singleton, consider returning a `Conditional` instead
            if isa(aty, Const)
                if isa(b, SlotNumber)
                    @assert vtypes !== nothing
                    vtyp = vtypes[slot_id(b)]
                    cndt = egal_condition(aty, bty, InferenceParams(interp).max_union_splitting, rt)
                    return Conditional(b, vtyp.ssadef, cndt.thentype, cndt.elsetype)
                elseif isa(bty, MustAlias) && !isa(rt, Const) # skip refinement when the field is known precisely (just optimization)
                    cndt = egal_condition(aty, bty.fldtyp, InferenceParams(interp).max_union_splitting)
                    return form_mustalias_conditional(bty, cndt.thentype, cndt.elsetype)
                end
            elseif isa(bty, Const)
                if isa(a, SlotNumber)
                    @assert vtypes !== nothing
                    vtyp = vtypes[slot_id(a)]
                    cndt = egal_condition(bty, aty, InferenceParams(interp).max_union_splitting, rt)
                    return Conditional(a, vtyp.ssadef, cndt.thentype, cndt.elsetype)
                elseif isa(aty, MustAlias) && !isa(rt, Const) # skip refinement when the field is known precisely (just optimization)
                    cndt = egal_condition(bty, aty.fldtyp, InferenceParams(interp).max_union_splitting)
                    return form_mustalias_conditional(aty, cndt.thentype, cndt.elsetype)
                end
            end
            # TODO enable multiple constraints propagation here, there are two possible improvements:
            # 1. propagate constraints for both lhs and rhs
            # 2. we can propagate both constraints on aliased fields and slots
            # As for 2, for now, we prioritize constraints on aliased fields, since currently
            # different slots that represent the same object can't share same field constraint,
            # and thus binding `MustAlias` to the other slot is less likely useful
            if !isa(rt, Const) # skip refinement when the field is known precisely (just optimization)
                if isa(bty, MustAlias)
                    thentype = widenslotwrapper(aty)
                    elsetype = bty.fldtyp
                    if thentype ⊏ elsetype
                        return form_mustalias_conditional(bty, thentype, elsetype)
                    end
                elseif isa(aty, MustAlias)
                    thentype = widenslotwrapper(bty)
                    elsetype = aty.fldtyp
                    if thentype ⊏ elsetype
                        return form_mustalias_conditional(aty, thentype, elsetype)
                    end
                end
            end
            # narrow the lattice slightly (noting the dependency on one of the slots), to promote more effective smerge
            if isa(b, SlotNumber)
                thentype = rt === Const(false) ? Bottom : widenslotwrapper(bty)
                elsetype = rt === Const(true)  ? Bottom : widenslotwrapper(bty)
                @assert vtypes !== nothing
                vtyp = vtypes[slot_id(b)]
                return Conditional(b, vtyp.ssadef, thentype, elsetype)
            elseif isa(a, SlotNumber)
                thentype = rt === Const(false) ? Bottom : widenslotwrapper(aty)
                elsetype = rt === Const(true)  ? Bottom : widenslotwrapper(aty)
                @assert vtypes !== nothing
                vtyp = vtypes[slot_id(a)]
                return Conditional(a, vtyp.ssadef, thentype, elsetype)
            end
        elseif f === Core.Intrinsics.not_int
            aty = argtypes[2]
            if isa(aty, Conditional)
                thentype = rt === Const(false) ? Bottom : aty.elsetype
                elsetype = rt === Const(true)  ? Bottom : aty.thentype
                @assert vtypes !== nothing
                vtyp = vtypes[aty.slot]
                return Conditional(aty.slot, vtyp.ssadef, thentype, elsetype)
            end
        elseif f === isdefined
            a = ssa_def_slot(fargs[2], vtypes, sv)
            if isa(a, SlotNumber)
                argtype2 = argtypes[2]
                if isa(argtype2, Union)
                    fld = argtypes[3]
                    thentype = Bottom
                    elsetype = Bottom
                    for ty in uniontypes(argtype2)
                        cnd = isdefined_tfunc(𝕃ᵢ, ty, fld)
                        if isa(cnd, Const)
                            if cnd.val::Bool
                                thentype = thentype ⊔ ty
                            else
                                elsetype = elsetype ⊔ ty
                            end
                        else
                            thentype = thentype ⊔ ty
                            elsetype = elsetype ⊔ ty
                        end
                    end
                    @assert vtypes !== nothing
                    vtyp = vtypes[slot_id(a)]
                    return Conditional(a, vtyp.ssadef, thentype, elsetype)
                else
                    thentype = form_partially_defined_struct(𝕃ᵢ, argtype2, argtypes[3])
                    if thentype !== nothing
                        elsetype = widenslotwrapper(argtype2)
                        if rt === Const(false)
                            thentype = Bottom
                        elseif rt === Const(true)
                            elsetype = Bottom
                        end
                        @assert vtypes !== nothing
                        vtyp = vtypes[slot_id(a)]
                        return Conditional(a, vtyp.ssadef, thentype, elsetype)
                    end
                end
            end
        end
    end
    @assert !isa(rt, TypeVar) "unhandled TypeVar"
    return rt
end

function form_partially_defined_struct(𝕃ᵢ::AbstractLattice, @nospecialize(obj), @nospecialize(name))
    obj isa Const && return nothing # nothing to refine
    name isa Const || return nothing
    objt0 = widenconst(obj)
    objt = unwrap_unionall(objt0)
    objt isa DataType || return nothing
    isabstracttype(objt) && return nothing
    objt <: Tuple && return nothing
    fldidx = try_compute_fieldidx(objt, name.val)
    fldidx === nothing && return nothing
    if isa(obj, PartialStruct)
        _getundefs(obj)[fldidx] === false && return nothing
        obj.fields[fldidx] === Union{} && return nothing # `Union{}` field never transitions to be defined
        newundefs = copy(_getundefs(obj))
        newundefs[fldidx] = false
        return PartialStruct(𝕃ᵢ, obj.typ, newundefs, copy(obj.fields))
    end
    nminfld = datatype_min_ninitialized(objt)
    fldidx ≤ nminfld && return nothing
    fldcnt = fieldcount_noerror(objt)::Int
    fields = Any[fieldtype(objt0, i) for i = 1:fldcnt]
    if fields[fldidx] === Union{}
        return nothing # `Union{}` field never transitions to be defined
    end
    undefs = partialstruct_init_undefs(objt, fields)
    if undefs === nothing
        # this object never exists at runtime, avoid creating unprofitable `PartialStruct`
        return nothing
    end
    undefs[fldidx] = false
    return PartialStruct(𝕃ᵢ, objt0, undefs, fields)
end

function abstract_call_unionall(interp::AbstractInterpreter, argtypes::Vector{Any}, call::CallMeta)
    na = length(argtypes)
    if isvarargtype(argtypes[end])
        if na ≤ 2
            return CallMeta(Any, Any, EFFECTS_THROWS, call.info)
        elseif na > 4
            return CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo())
        end
        a2 = argtypes[2]
        a3 = unwrapva(argtypes[3])
        nothrow = false
    elseif na == 3
        a2 = argtypes[2]
        a3 = argtypes[3]
        ⊑ = partialorder(typeinf_lattice(interp))
        nothrow = a2 ⊑ TypeVar && (a3 ⊑ Type || a3 ⊑ TypeVar)
    else
        return CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo())
    end
    canconst = true
    if isa(a3, Const)
        body = a3.val
    elseif isconstType(a3)
        # the body value is pinned exactly (`===`)
        body = type_parameter(a3)
    elseif isType(a3)
        body = type_parameter(a3)
        canconst = false
    else
        return CallMeta(Any, Any, Effects(EFFECTS_TOTAL; nothrow), call.info)
    end
    if !(isa(body, Type) || isa(body, TypeVar))
        return CallMeta(Any, Any, EFFECTS_THROWS, call.info)
    end
    if has_free_typevars(body)
        if isa(a2, Const)
            tv = a2.val
        elseif isa(a2, PartialTypeVar)
            tv = a2.tv
            canconst = false
        else
            return CallMeta(Any, Any, EFFECTS_THROWS, call.info)
        end
        isa(tv, TypeVar) || return CallMeta(Any, Any, EFFECTS_THROWS, call.info)
        body = UnionAll(tv, body)
    end
    ret = canconst ? Const(body) : Type{body}
    return CallMeta(ret, Any, Effects(EFFECTS_TOTAL; nothrow), call.info)
end

function get_ci_abi(ci::CodeInstance)
    def = ci.def
    isa(def, ABIOverride) && return def.abi
    (def::MethodInstance).specTypes
end

# whether `invoke(f, ci, args...)` passes its argument type check for any arguments of `argtype`
function invoke_ci_argtypes_valid(@nospecialize(argtype), ci::CodeInstance)
    argtype <: get_ci_abi(ci) || return false
    isa(ci.def, ABIOverride) && return true
    defdef = get_ci_mi(ci).def
    return !isa(defdef, Method) || argtype <: defdef.sig
end

function abstract_invoke(interp::AbstractInterpreter, arginfo::ArgInfo, si::StmtInfo, vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    argtypes = arginfo.argtypes
    ft′ = argtype_by_index(argtypes, 2)
    ft = widenconst(ft′)
    ft === Bottom && return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
    types = argtype_by_index(argtypes, 3)
    our_world = get_inference_world(interp)::UInt
    if types isa Const && types.val isa Union{Method, CodeInstance}
        method_or_ci = types.val
        if isa(method_or_ci, CodeInstance)
            argtype = argtypes_to_type(pushfirst!(argtype_tail(argtypes, 4), ft))
            specsig = get_ci_abi(method_or_ci)
            exct_ci = method_or_ci.exctype
            if !hasintersect(argtype, specsig)
                return Future(CallMeta(Bottom, TypeError, EFFECTS_THROWS, NoCallInfo()))
            elseif !invoke_ci_argtypes_valid(argtype, method_or_ci)
                exct_ci = Union{exct_ci, TypeError}
            end
            callee_valid_range = WorldRange(method_or_ci.min_world, method_or_ci.max_world)
            if !(our_world in callee_valid_range)
                if our_world < first(callee_valid_range)
                    update_valid_age!(sv, our_world, WorldRange(first(sv.valid_worlds), first(callee_valid_range)-1))
                else
                    update_valid_age!(sv, our_world, WorldRange(last(callee_valid_range)+1, last(sv.valid_worlds)))
                end
                return Future(CallMeta(Bottom, ErrorException, EFFECTS_THROWS, NoCallInfo()))
            end
            # a foreign CodeInstance throws if its owner has not added code for it to the JIT
            # (a native one falls back to `jl_invoke` of its MethodInstance)
            # TODO: When we add curing, we may want to assume this is nothrow
            if method_or_ci.owner !== nothing
                exct_ci = Union{exct_ci, ErrorException}
            end
            update_valid_age!(sv, our_world, callee_valid_range)
            return Future(CallMeta(method_or_ci.rettype, exct_ci, Effects(decode_effects(method_or_ci.ipo_purity_bits), nothrow=(exct_ci===Bottom)),
                InvokeCICallInfo(method_or_ci)))
        else
            method = method_or_ci::Method
            types = method # argument value
            lookupsig = method.sig # edge kind
            argtype = argtypes_to_type(pushfirst!(argtype_tail(argtypes, 4), ft))
            nargtype = typeintersect(lookupsig, argtype)
            nargtype === Bottom && return Future(CallMeta(Bottom, TypeError, EFFECTS_THROWS, NoCallInfo()))
            nargtype isa DataType || return Future(CallMeta(Any, Any, Effects(), NoCallInfo())) # other cases are not implemented below
            # Fall through to generic invoke handling
        end
    else
        hasintersect(widenconst(types), Union{Method, CodeInstance}) && return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
        types, isexact, _, _ = instanceof_tfunc(argtype_by_index(argtypes, 3), false)
        isexact || return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
        unwrapped = unwrap_unionall(types)
        types === Bottom && return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
        if !(unwrapped isa DataType && unwrapped.name === Tuple.name)
            return Future(CallMeta(Bottom, TypeError, EFFECTS_THROWS, NoCallInfo()))
        end
        argtype = argtypes_to_type(argtype_tail(argtypes, 4))
        nargtype = typeintersect(types, argtype)
        nargtype === Bottom && return Future(CallMeta(Bottom, TypeError, EFFECTS_THROWS, NoCallInfo()))
        nargtype isa DataType || return Future(CallMeta(Any, Any, Effects(), NoCallInfo())) # other cases are not implemented below
        isdispatchelem(ft) || return Future(CallMeta(Any, Any, Effects(), NoCallInfo())) # check that we might not have a subtype of `ft` at runtime, before doing supertype lookup below
        lookupsig = rewrap_unionall(Tuple{ft, unwrapped.parameters...}, types)::Type
        nargtype = Tuple{ft, nargtype.parameters...}
        argtype = Tuple{ft, argtype.parameters...}
        matched, valid_worlds = findsup(lookupsig, method_table(interp))
        matched === nothing && return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
        update_valid_age!(sv, our_world, valid_worlds)
        method = matched.method
    end
    tienv = ccall(:jl_type_intersection_with_env, Any, (Any, Any), nargtype, method.sig)::SimpleVector
    ti = tienv[1]
    env = tienv[2]::SimpleVector
    mresult = abstract_call_method(interp, method, ti, env, false, si, sv)::Future
    # `invoke` checks the arguments against the requested signature (`lookupsig`),
    # which may be narrower than `method.sig`.
    match = MethodMatch(ti, env, method, argtype <: lookupsig)
    ft′_box = Core.Box(ft′)
    lookupsig_box = Core.Box(lookupsig)
    invokecall = InvokeCall(types)
    return Future{CallMeta}(mresult, interp, sv) do result, interp, sv
        (; rt, exct, effects, edge, call_result) = result
        local ft′ = ft′_box.contents
        sig = match.spec_types
        argtypes′ = invoke_rewrite(arginfo.argtypes)
        fargs = arginfo.fargs
        fargs′ = fargs === nothing ? nothing : invoke_rewrite(fargs)
        arginfo′ = ArgInfo(fargs′, argtypes′)
        # # typeintersect might have narrowed signature, but the accuracy gain doesn't seem worth the cost involved with the lattice comparisons
        # for i in 1:length(argtypes′)
        #     t, a = ti.parameters[i], argtypes′[i]
        #     argtypes′[i] = t ⊑ a ? t : a
        # end
        𝕃ₚ = ipo_lattice(interp)
        ⊑, ⋤, ⊔ = partialorder(𝕃ₚ), strictneqpartialorder(𝕃ₚ), join(𝕃ₚ)
        f = singleton_type(ft′)
        const_call_result = abstract_call_method_with_const_args(interp,
            result, f, arginfo′, si, match, sv, invokecall)
        if const_call_result !== nothing
            const_result = nothing
            if const_call_result.rt ⊑ rt
                (; rt, effects, const_result) = const_call_result
            end
            if const_call_result.exct ⋤ exct
                (; exct, const_result) = const_call_result
            end
            if const_result !== nothing
                update_valid_age!(sv, get_inference_world(interp),
                    proof_worlds(inference_proof(const_result)))
                call_result = const_result
            end
        end
        rt = from_interprocedural!(interp, rt, sv, arginfo′, sig, vtypes)
        info = InvokeCallInfo(edge, match, call_result, lookupsig_box.contents,
            result.needs_mi_edge)
        if !match.fully_covers
            effects = Effects(effects; nothrow=false)
            exct = exct ⊔ TypeError
        end
        return CallMeta(rt, exct, effects, info)
    end
end

function invoke_rewrite(xs::Vector{Any})
    x0 = xs[2]
    newxs = xs[3:end]
    newxs[1] = x0
    return newxs
end

function abstract_finalizer(interp::AbstractInterpreter, argtypes::Vector{Any}, vtypes, sv::AbsIntState)
    if length(argtypes) == 3
        finalizer_argvec = Any[argtypes[2], argtypes[3]]
        call = abstract_call(interp, ArgInfo(nothing, finalizer_argvec), StmtInfo(false, false), vtypes, sv, #=max_methods=#1)::Future
        return Future{CallMeta}(call, interp, sv) do call, _, _
            return CallMeta(Nothing, Any, Effects(), FinalizerInfo(call.info, call.effects))
        end
    end
    return Future(CallMeta(Nothing, Any, Effects(), NoCallInfo()))
end

function abstract_throw(interp::AbstractInterpreter, argtypes::Vector{Any}, ::AbsIntState)
    na = length(argtypes)
    ⊔ = join(typeinf_lattice(interp))
    if na == 2
        argtype2 = argtypes[2]
        if isvarargtype(argtype2)
            exct = unwrapva(argtype2) ⊔ ArgumentError
        else
            exct = argtype2
        end
    elseif na == 3 && isvarargtype(argtypes[3])
        exct = argtypes[2] ⊔ ArgumentError
    else
        exct = ArgumentError
    end
    return Future(CallMeta(Union{}, exct, EFFECTS_THROWS, NoCallInfo()))
end

function abstract_throw_methoderror(::AbstractInterpreter, argtypes::Vector{Any}, ::AbsIntState)
    exct = if length(argtypes) == 1
        ArgumentError
    elseif !isvarargtype(argtypes[2])
        MethodError
    else
        Union{MethodError, ArgumentError}
    end
    return Future(CallMeta(Union{}, exct, EFFECTS_THROWS, NoCallInfo()))
end

const generic_getglobal_effects = Effects(EFFECTS_THROWS, effect_free=ALWAYS_FALSE, consistent=ALWAYS_FALSE, inaccessiblememonly=ALWAYS_FALSE) #= effect_free for depwarn =#
const generic_getglobal_exct = Union{ArgumentError, TypeError, ConcurrencyViolationError, UndefVarError}
function abstract_eval_getglobal(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, @nospecialize(M), @nospecialize(s))
    ⊑ = partialorder(typeinf_lattice(interp))
    if M isa Const && s isa Const
        M, s = M.val, s.val
        if M isa Module && s isa Symbol
            gr = GlobalRef(M, s)
            ret = abstract_eval_globalref(interp, gr, saw_latestworld, sv)
            return CallMeta(ret, GlobalAccessInfo(convert(Core.Binding, gr)))
        end
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    elseif !hasintersect(widenconst(M), Module) || !hasintersect(widenconst(s), Symbol)
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    elseif M ⊑ Module && s ⊑ Symbol
        return CallMeta(Any, UndefVarError, generic_getglobal_effects, NoCallInfo())
    end
    return CallMeta(Any, Union{UndefVarError, TypeError}, generic_getglobal_effects, NoCallInfo())
end

function merge_exct(cm::CallMeta, @nospecialize(exct))
    if exct !== Bottom
        cm = CallMeta(cm.rt, Union{cm.exct, exct}, Effects(cm.effects; nothrow=false), cm.info)
    end
    return cm
end

function abstract_eval_getglobal(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, @nospecialize(M), @nospecialize(s), @nospecialize(order))
    goe = global_order_exct(order, #=loading=#true, #=storing=#false)
    cm = abstract_eval_getglobal(interp, sv, saw_latestworld, M, s)
    return merge_exct(cm, goe)
end

function abstract_eval_getglobal(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) == 3
            return abstract_eval_getglobal(interp, sv, saw_latestworld, argtypes[2], argtypes[3])
        elseif length(argtypes) == 4
            return abstract_eval_getglobal(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[4])
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 5
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Any, generic_getglobal_exct, generic_getglobal_effects, NoCallInfo())
    end
end

# The binding lookup code uses the current world to bound its scan to only those worlds that are currently valid
binding_world_hints(world::UInt, sv::AbsIntState) = WorldWithRange(world, sv.valid_worlds)

@nospecs function abstract_eval_get_binding_type(interp::AbstractInterpreter, sv::AbsIntState, M, s)
    @nospecialize M s
    ⊑ = partialorder(typeinf_lattice(interp))
    if isa(M, Const) && isa(s, Const)
        (M, s) = (M.val, s.val)
        if !isa(M, Module) || !isa(s, Symbol)
            return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
        end
        gr = GlobalRef(M, s)
        world = get_inference_world(interp)
        valid_worlds, leaf = binding_access_range(gr, binding_world_hints(world, sv), false)
        update_valid_age!(sv, world, valid_worlds)
        partition = leaf.partition
        kind = binding_kind(partition)
        if is_some_guard(kind) || kind == PARTITION_KIND_DECLARED
            # We do not currently assume an invalidation for guard -> defined transitions
            # rt = Const(nothing)
            rt = Type
        elseif is_some_const_binding(kind)
            rt = Const(Any)
        else
            rt = Const(partition_restriction(partition))
        end
        return CallMeta(rt, Union{}, EFFECTS_TOTAL, GlobalAccessInfo(convert(Core.Binding, gr)))
    elseif !hasintersect(widenconst(M), Module) || !hasintersect(widenconst(s), Symbol)
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    elseif M ⊑ Module && s ⊑ Symbol
        return CallMeta(Type, Union{}, EFFECTS_TOTAL, NoCallInfo())
    end
    return CallMeta(Type, TypeError, EFFECTS_THROWS, NoCallInfo())
end

function abstract_eval_get_binding_type(interp::AbstractInterpreter, sv::AbsIntState, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) == 3
            return abstract_eval_get_binding_type(interp, sv, argtypes[2], argtypes[3])
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 4
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Type, Union{TypeError, ArgumentError}, EFFECTS_THROWS, NoCallInfo())
    end
end

const setglobal!_effects = Effects(EFFECTS_TOTAL; effect_free=ALWAYS_FALSE, nothrow=false, inaccessiblememonly=ALWAYS_FALSE)

function abstract_eval_setglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, @nospecialize(M), @nospecialize(s), @nospecialize(v))
    if isa(M, Const) && isa(s, Const)
        M, s = M.val, s.val
        if M isa Module && s isa Symbol
            gr = GlobalRef(M, s)
            (rt, exct) = global_assignment_rt_exct(interp, sv, saw_latestworld, gr, v)
            return CallMeta(rt, exct, Effects(setglobal!_effects, nothrow=exct===Bottom), GlobalAccessInfo(convert(Core.Binding, gr)))
        end
        return CallMeta(Union{}, Union{TypeError, ErrorException}, EFFECTS_THROWS, NoCallInfo())
    end
    if !(hasintersect(widenconst(M), Module) && hasintersect(widenconst(s), Symbol))
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    end
    # even a known `Module` and `Symbol` may name a typed global that rejects `v`
    return CallMeta(v, Union{TypeError, ErrorException}, setglobal!_effects, NoCallInfo())
end

function abstract_eval_setglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, @nospecialize(M), @nospecialize(s), @nospecialize(v), @nospecialize(order))
    goe = global_order_exct(order, #=loading=#false, #=storing=#true)
    cm = abstract_eval_setglobal!(interp, sv, saw_latestworld, M, s, v)
    return merge_exct(cm, goe)
end

const generic_setglobal!_exct = Union{ArgumentError, TypeError, ErrorException, ConcurrencyViolationError}

function abstract_eval_setglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) == 4
            return abstract_eval_setglobal!(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[4])
        elseif length(argtypes) == 5
            return abstract_eval_setglobal!(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[4], argtypes[5])
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 6
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Any, generic_setglobal!_exct, setglobal!_effects, NoCallInfo())
    end
end

# Shared model for the read-modify-write global builtins (`swapglobal!`, `replaceglobal!`).
# The runtime resolves a single binding for the whole operation: `jl_get_binding_wr` (a
# `write=true` walk, which never follows imports -- a store through an import throws) picks
# the slot that is both read and written, so the read is modeled from that same own
# partition rather than from the leaf a `getglobal` would resolve. The read is observable
# without a successful store (`replaceglobal!` returns the old value when the comparison
# fails), so its exception type and effects are always merged in; conversely, when the store
# can never succeed the old value is never returned, so the result type is `Bottom`.
# Returns the operation's `CallMeta` -- whose `rt` is the type of the value read -- paired
# with the binding's declared type, or `nothing` if the partition does not declare one.
function abstract_eval_rmwglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool,
                                  @nospecialize(M), @nospecialize(s), @nospecialize(v))
    if isa(M, Const) && isa(s, Const)
        M, s = M.val, s.val
        if M isa Module && s isa Symbol
            gr = GlobalRef(M, s)
            info = GlobalAccessInfo(convert(Core.Binding, gr))
            if saw_latestworld
                return Pair{CallMeta,Any}(CallMeta(Any, Any,
                    merge_effects(generic_getglobal_effects, setglobal!_effects), info), nothing)
            end
            world = get_inference_world(interp)
            valid_worlds, leaf = binding_access_range(gr, binding_world_hints(world, sv), true)
            update_valid_age!(sv, world, valid_worlds)
            partition = leaf.partition
            rte = abstract_eval_partition_load(interp, leaf)
            (srt, sexct) = global_assignment_binding_rt_exct(interp, partition, v)
            exct = Union{rte.exct, sexct}
            effects = merge_effects(rte.effects, Effects(setglobal!_effects, nothrow=exct===Bottom))
            T = binding_kind(partition) == PARTITION_KIND_GLOBAL ? partition_restriction(partition) : nothing
            return Pair{CallMeta,Any}(CallMeta(srt === Bottom ? Bottom : rte.rt, exct, effects, info), T)
        end
        return Pair{CallMeta,Any}(CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo()), nothing)
    end
    if !(hasintersect(widenconst(M), Module) && hasintersect(widenconst(s), Symbol))
        return Pair{CallMeta,Any}(CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo()), nothing)
    end
    # even a known `Module` and `Symbol` may name a typed global that rejects `v`
    exct = Union{UndefVarError, TypeError, ErrorException}
    return Pair{CallMeta,Any}(CallMeta(Any, exct,
        merge_effects(generic_getglobal_effects, setglobal!_effects), NoCallInfo()), nothing)
end

function abstract_eval_swapglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) in (4, 5)
            cm = abstract_eval_rmwglobal!(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[4])
            sg = cm.first
            if length(argtypes) == 5
                # a swap both loads and stores, so the order is validated once, as the runtime
                # does with `jl_get_atomic_order_checked(order, #=loading=#1, #=storing=#1)`
                sg = merge_exct(sg, global_order_exct(argtypes[5], #=loading=#true, #=storing=#true))
            end
            return sg
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 6
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Any, Union{generic_getglobal_exct,generic_setglobal!_exct}, setglobal!_effects, NoCallInfo())
    end
end

function abstract_eval_setglobalonce!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) in (4, 5, 6)
            cm = abstract_eval_setglobal!(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[4])
            if length(argtypes) >= 5
                goe = global_order_exct(argtypes[5], #=loading=#true, #=storing=#true)
                cm = merge_exct(cm, goe)
            end
            if length(argtypes) == 6
                goe = global_order_exct(argtypes[6], #=loading=#true, #=storing=#false)
                cm = merge_exct(cm, goe)
            end
            return CallMeta(Bool, cm.exct, cm.effects, cm.info)
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 7
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Bool, generic_setglobal!_exct, setglobal!_effects, NoCallInfo())
    end
end

function abstract_eval_replaceglobal!(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if length(argtypes) in (5, 6, 7)
            # only the `desired` value (`argtypes[5]`) is type-checked against the binding;
            # `expected` is merely compared
            cm = abstract_eval_rmwglobal!(interp, sv, saw_latestworld, argtypes[2], argtypes[3], argtypes[5])
            sg = cm.first
            if length(argtypes) >= 6
                goe = global_order_exct(argtypes[6], #=loading=#true, #=storing=#true)
                sg = merge_exct(sg, goe)
            end
            if length(argtypes) == 7
                goe = global_order_exct(argtypes[7], #=loading=#true, #=storing=#false)
                sg = merge_exct(sg, goe)
            end
            sg.rt === Bottom && return sg
            T = cm.second
            rt = T === nothing ?
                ccall(:jl_apply_cmpswap_type, Any, (Any,), S) where S :
                ccall(:jl_apply_cmpswap_type, Any, (Any,), T)
            return CallMeta(rt, sg.exct, sg.effects, sg.info)
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 8
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Any, Union{generic_getglobal_exct,generic_setglobal!_exct}, setglobal!_effects, NoCallInfo())
    end
end

function argtypes_are_actually_getglobal(argtypes::Vector{Any})
    length(argtypes) in (3, 4) || return false
    M = argtypes[2]
    s = argtypes[3]
    isa(M, Const) || return false
    isa(s, Const) || return false
    return isa(M.val, Module) && isa(s.val, Symbol)
end

# The optimizer turns splatted tuples into `Core.svec` calls, and the type of an svec does not
# record its elements. Look through those calls so that splatting them stays precise.
function svec_apply_argtypes(𝕃::AbstractLattice, fargs::Vector{Any}, argtypes::Vector{Any}, ir::IRCode)
    newargtypes = argtypes
    for i in 4:min(length(fargs), length(argtypes))
        a = fargs[i]
        isa(a, SSAValue) || continue
        isa(argtypes[i], Const) && continue
        stmt = ir[a][:stmt]
        is_known_call(stmt, Core.svec, ir) || continue
        if newargtypes === argtypes
            newargtypes = copy(argtypes)
        end
        newargtypes[i] = tuple_tfunc(𝕃, Any[argextype(x, ir) for x in stmt.args[2:end]])
    end
    return newargtypes
end

# call where the function is known exactly
function abstract_call_known(interp::AbstractInterpreter, @nospecialize(f),
        arginfo::ArgInfo, si::StmtInfo, vtypes::Union{VarTable,Nothing},
        sv::AbsIntState, max_methods::Int = get_max_methods(interp, f, sv))
    (; fargs, argtypes) = arginfo # don't reassign `argtypes`: closures below capture it
    la = length(argtypes)
    𝕃ᵢ = typeinf_lattice(interp)
    if isa(f, Builtin)
        if f === _apply_iterate
            if sv isa IRInterpretationState && fargs !== nothing
                return abstract_apply(interp, svec_apply_argtypes(𝕃ᵢ, fargs, argtypes, sv.ir), si, vtypes, sv)
            end
            return abstract_apply(interp, argtypes, si, vtypes, sv)
        elseif f === invoke
            return abstract_invoke(interp, arginfo, si, vtypes, sv)
        elseif f === modifyfield! || f === Core.modifyglobal! ||
               f === Core.modifyglobal_partition ||
               f === Core.memoryrefmodify! || f === atomic_pointermodify
            return abstract_modifyop!(interp, f, argtypes, si, vtypes, sv)
        elseif f === Core.finalizer
            return abstract_finalizer(interp, argtypes, vtypes, sv)
        elseif f === applicable
            return abstract_applicable(interp, argtypes, sv)
        elseif f === throw
            return abstract_throw(interp, argtypes, sv)
        elseif f === Core.throw_methoderror
            return abstract_throw_methoderror(interp, argtypes, sv)
        elseif f === Core.getglobal
            return Future(abstract_eval_getglobal(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.setglobal!
            return Future(abstract_eval_setglobal!(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.swapglobal!
            return Future(abstract_eval_swapglobal!(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.setglobalonce!
            return Future(abstract_eval_setglobalonce!(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.replaceglobal!
            return Future(abstract_eval_replaceglobal!(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.getfield && argtypes_are_actually_getglobal(argtypes)
            return Future(abstract_eval_getglobal(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.isdefined && argtypes_are_actually_getglobal(argtypes)
            return Future(abstract_eval_isdefinedglobal(interp, argtypes[2], argtypes[3], Const(true),
                length(argtypes) == 4 ? argtypes[4] : Const(:unordered),
                si.saw_latestworld, sv))
        elseif f === Core.isdefinedglobal
            return Future(abstract_eval_isdefinedglobal(interp, sv, si.saw_latestworld, argtypes))
        elseif f === Core.get_binding_type
            return Future(abstract_eval_get_binding_type(interp, sv, argtypes))
        elseif f === Core._task
            return abstract_eval_task_builtin(interp, arginfo, si, vtypes, sv)
        end
        rt = abstract_call_builtin(interp, f, arginfo, vtypes, sv)
        ft = popfirst!(argtypes)
        effects = builtin_effects(𝕃ᵢ, f, argtypes, rt)
        if effects.nothrow
            exct = Union{}
        else
            exct = builtin_exct(𝕃ᵢ, f, argtypes, rt)
        end
        pushfirst!(argtypes, ft)
        refinements = nothing
        if sv isa InferenceState
            if f === typeassert
                # perform very limited back-propagation of invariants after this type assertion
                if rt !== Bottom && isa(fargs, Vector{Any})
                    farg2 = ssa_def_slot(fargs[2], vtypes, sv)
                    if farg2 isa SlotNumber
                        refinements = SlotRefinement(farg2, rt)
                    end
                end
            elseif f === setfield! && length(argtypes) == 4 && isa(argtypes[3], Const)
                # from there on we know that the struct field will never be undefined,
                # so we try to encode that information with a `PartialStruct`
                if rt !== Bottom && isa(fargs, Vector{Any})
                    farg2 = ssa_def_slot(fargs[2], vtypes, sv)
                    if farg2 isa SlotNumber
                        refined = form_partially_defined_struct(𝕃ᵢ, argtypes[2], argtypes[3])
                        if refined !== nothing
                            refinements = SlotRefinement(farg2, refined)
                        end
                    end
                end
            end
        end
        return Future(CallMeta(rt, exct, effects, NoCallInfo(), refinements))
    elseif isa(f, Core.OpaqueClosure)
        # calling an OpaqueClosure about which we have no information returns no information
        return Future(CallMeta(typeof(f).parameters[2], Any, Effects(), NoCallInfo()))
    elseif f === UnionAll
        let call = abstract_call_gf_by_type(interp, f, ArgInfo(nothing, Any[Const(UnionAll), Any, Any]), si, Tuple{Type{UnionAll}, Any, Any}, vtypes, sv, max_methods)::Future
            return Future{CallMeta}(call, interp, sv) do call, interp, sv
                return abstract_call_unionall(interp, argtypes, call)
            end
        end
    elseif f === Tuple && la == 2
        aty = argtypes[2]
        ty = isvarargtype(aty) ? unwrapva(aty) : widenconst(aty)
        if !isconcretetype(ty)
            return Future(CallMeta(Tuple, Any, EFFECTS_UNKNOWN, NoCallInfo()))
        end
    elseif is_return_type(f)
        return return_type_tfunc(interp, argtypes, si, sv)
    elseif la == 3 && f === Core.:(!==)
        # mark !== as exactly a negated call to ===
        let callfuture = abstract_call_gf_by_type(interp, f, ArgInfo(fargs, Any[Const(f), Any, Any]), si, Tuple{typeof(f), Any, Any}, vtypes, sv, max_methods)::Future,
            rtfuture = abstract_call_known(interp, (===), arginfo, si, vtypes, sv, max_methods)::Future
            return Future{CallMeta}(isready(callfuture) && isready(rtfuture), interp, sv) do interp, sv
                local rty = rtfuture[].rt
                if isa(rty, Conditional)
                    return CallMeta(Conditional(rty.slot, rty.ssadef, rty.elsetype, rty.thentype), Bottom, EFFECTS_TOTAL, NoCallInfo()) # swap if-else
                elseif isa(rty, Const)
                    return CallMeta(Const(rty.val === false), Bottom, EFFECTS_TOTAL, MethodResultPure())
                end
                return callfuture[]
            end
        end
    elseif la == 3 && f === Core.:(>:)
        # mark issupertype as an exact alias for issubtype
        # swap T1 and T2 arguments and call <:
        let call = abstract_call_gf_by_type(interp, f, ArgInfo(fargs, Any[Const(f), Any, Any]), si, Tuple{typeof(f), Any, Any}, vtypes, sv, max_methods)::Future
            if fargs !== nothing && length(fargs) == 3
                fargs_reverse = Any[<:, fargs[3], fargs[2]]
            else
                fargs_reverse = nothing
            end
            argtypes_reverse = Any[typeof(<:), argtypes[3], argtypes[2]]
            call_reverse = abstract_call_known(interp, <:, ArgInfo(fargs_reverse, argtypes_reverse), si, vtypes, sv, max_methods)::Future
            return Future{CallMeta}(isready(call) && isready(call_reverse), interp, sv) do interp, sv
                return call_reverse[]
            end
        end
    end
    atype = argtypes_to_type(argtypes)
    call = abstract_call_gf_by_type(interp, f, arginfo, si, atype, vtypes, sv, max_methods)::Future
    # Improve some results with custom tfuncs,
    # now that we've inferred the target function to generate source code,
    # which might be needed for inlining / invoke / dispatch.
    if f === TypeVar && !isvarargtype(argtypes[end])
        # Manually look through the definition of TypeVar to
        # make sure to be able to get `PartialTypeVar`s out.
        2 ≤ la ≤ 4 || return Future{CallMeta}(call, interp, sv) do _, _, _
            return CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo())
        end
        return Future{CallMeta}(call, interp, sv) do call, interp, sv
            local effects, exct
            n = argtypes[2]
            ub_var = Const(Any)
            lb_var = Const(Union{})
            if la == 4
                ub_var = argtypes[4]
                lb_var = argtypes[3]
            elseif la == 3
                ub_var = argtypes[3]
            end
            pT = typevar_tfunc(𝕃ᵢ, n, lb_var, ub_var)
            typevar_argtypes = Any[n, lb_var, ub_var]
            effects = builtin_effects(𝕃ᵢ, Core._typevar, typevar_argtypes, pT)
            if effects.nothrow
                exct = Union{}
            else
                exct = builtin_exct(𝕃ᵢ, Core._typevar, typevar_argtypes, pT)
            end
            return CallMeta(pT, exct, effects, call.info)
        end
    elseif la == 2 && f === Core.typename
        return Future{CallMeta}(call, interp, sv) do call, interp, sv
            # wrap `call.info` so that a call that does not fold to a constant can still be
            # inlined, rather than left as a dynamic dispatch
            return CallMeta(typename_static(argtypes[2]), Bottom, EFFECTS_TOTAL, MethodResultPure(call.info))
        end
    elseif f === Core._hasmethod
        return Future{CallMeta}(call, interp, sv) do call, interp, sv
            return _hasmethod_tfunc(interp, argtypes, sv)
        end
    end
    return call
end

function abstract_call_opaque_closure(interp::AbstractInterpreter, closure::PartialOpaque,
    arginfo::ArgInfo, si::StmtInfo, vtypes::Union{VarTable,Nothing}, sv::AbsIntState, check::Bool=true)
    sig = argtypes_to_type(arginfo.argtypes)
    tt = closure.typ
    ocargsig = rewrap_unionall((unwrap_unionall(tt)::DataType).parameters[1], tt)
    ocargsig′ = unwrap_unionall(ocargsig)
    ocargsig′ isa DataType || return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    ocsig = rewrap_unionall(Tuple{Tuple, ocargsig′.parameters...}, ocargsig)
    hasintersect(sig, ocsig) || return Future(CallMeta(Union{}, Union{MethodError,TypeError}, EFFECTS_THROWS, NoCallInfo()))
    ocmethod = closure.source::Method
    if !isdefined(ocmethod, :source)
        # This opaque closure was created from optimized source. We cannot infer it further.
        ocrt = rewrap_unionall((unwrap_unionall(tt)::DataType).parameters[2], tt)
        if isa(ocrt, DataType)
            return Future(CallMeta(ocrt, Any, Effects(), NoCallInfo()))
        end
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    end
    match = MethodMatch(sig, Core.svec(), ocmethod, sig <: ocsig)
    mresult = abstract_call_method(interp, ocmethod, sig, Core.svec(), false, si, sv)
    ocsig_box = Core.Box(ocsig)
    return Future{CallMeta}(mresult, interp, sv) do result, interp, sv
        (; rt, exct, effects, call_result, edge, edgecycle) = result
        𝕃ₚ = ipo_lattice(interp)
        ⊑, ⋤, ⊔ = partialorder(𝕃ₚ), strictneqpartialorder(𝕃ₚ), join(𝕃ₚ)
        if !edgecycle
            const_call_result = abstract_call_method_with_const_args(interp, result,
                #=f=#nothing, arginfo, si, match, sv)
            if const_call_result !== nothing
                const_result = nothing
                if const_call_result.rt ⊑ rt
                    (; rt, effects, const_result) = const_call_result
                end
                if const_call_result.exct ⋤ exct
                    (; exct, const_result) = const_call_result
                end
                if const_result !== nothing
                    update_valid_age!(sv, get_inference_world(interp),
                        proof_worlds(inference_proof(const_result)))
                    call_result = const_result
                end
            end
        end
        if check # analyze implicit type asserts on argument and return type
            ftt = closure.typ
            rty = (unwrap_unionall(ftt)::DataType).parameters[2]
            rty = rewrap_unionall(rty isa TypeVar ? rty.ub : rty, ftt)
            if !(rt ⊑ rty && match.spec_types ⊑ ocsig_box.contents)
                effects = Effects(effects; nothrow=false)
                exct = exct ⊔ TypeError
            end
        end
        rt = from_interprocedural!(interp, rt, sv, arginfo, match.spec_types, vtypes)
        info = OpaqueClosureCallInfo(edge, match, call_result, result.needs_mi_edge)
        return CallMeta(rt, exct, effects, info)
    end
end

function most_general_argtypes(closure::PartialOpaque)
    cc = widenconst(closure)
    argt = (unwrap_unionall(cc)::DataType).parameters[1]
    if !isa(argt, DataType) || argt.name !== typename(Tuple)
        argt = Tuple
    end
    return Any[argt.parameters...]
end

function abstract_call_unknown(interp::AbstractInterpreter, @nospecialize(ft),
                               arginfo::ArgInfo, si::StmtInfo, vtypes::Union{VarTable,Nothing},
                               sv::AbsIntState, max_methods::Int)
    if isa(ft, PartialOpaque)
        newargtypes = copy(arginfo.argtypes)
        newargtypes[1] = ft.env
        return abstract_call_opaque_closure(interp,
            ft, ArgInfo(arginfo.fargs, newargtypes), si, vtypes, sv, #=check=#true)
    end
    wft = widenconst_split(ft)
    if hasintersect(wft, Builtin)
        add_remark!(interp, sv, "Could not identify method table for call")
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    elseif hasintersect(wft, Core.OpaqueClosure)
        uft = unwrap_unionall(wft)
        if isa(uft, DataType)
            return Future(CallMeta(rewrap_unionall(uft.parameters[2], wft), Any, Effects(), NoCallInfo()))
        end
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    elseif wft !== Union{} && wft <: Core.LazyLibraryCallback && !isconcretetype(wft)
        # An abstract call of `LazyLibrary` on-load callbacks must be opaque to
        # inference so that callback code is collected separately in `collectinvokes!`
        return Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    end
    # non-constant function, but the number of arguments is known and the `f` is not a builtin or intrinsic
    atype = argtypes_to_type(arginfo.argtypes)
    atype === Bottom && return Future(CallMeta(Union{}, Union{}, EFFECTS_THROWS, NoCallInfo())) # accidentally unreachable
    return abstract_call_gf_by_type(interp, nothing, arginfo, si, atype, vtypes, sv, max_methods)::Future
end

# call where the function is any lattice element
function abstract_call(interp::AbstractInterpreter, arginfo::ArgInfo, si::StmtInfo,
                       vtypes::Union{VarTable,Nothing}, sv::AbsIntState, max_methods::Int=typemin(Int))
    ft = widenslotwrapper(arginfo.argtypes[1])
    f = singleton_type(ft)
    if f === nothing
        max_methods = max_methods == typemin(Int) ? get_max_methods(interp, sv) : max_methods
        return abstract_call_unknown(interp, ft, arginfo, si, vtypes, sv, max_methods)
    end
    max_methods = max_methods == typemin(Int) ? get_max_methods(interp, max_methods_callee(f, arginfo.argtypes), sv) : max_methods
    return abstract_call_known(interp, f, arginfo, si, vtypes, sv, max_methods)
end

# Finish a standalone statement, including child inference that may still be
# pending after the result future becomes ready.
function drain_call_tasks!(interp::AbstractInterpreter, sv::AbsIntState)
    reverse!(sv.tasks)
    while true
        if length(sv.callstack) > sv.frameid
            typeinf(interp, sv.callstack[sv.frameid + 1])
        elseif !doworkloop(interp, sv)
            break
        end
    end
    @assert length(sv.callstack) == sv.frameid && isempty(sv.tasks)
    return nothing
end

# A single statement context for abstract_call. This root is never inferred or cached.
_external_call_root() = nothing
const external_call_mi = specialize_method(first(methods(_external_call_root)),
    Tuple{typeof(_external_call_root)}, Core.svec())

# Project onto the receiving lattice in each direction. A shared outer
# representation alone doesn't guarantee that a nested value is portable.
function external_call_value(𝕃::AbstractLattice, @nospecialize(x))
    x isa LimitedAccuracy && return Any
    (x isa Type || isvarargtype(x)) && return x
    if x isa PartialStruct && is_valid_lattice(𝕃, x)
        fields = x.fields
        for i in eachindex(fields)
            field = external_call_value(𝕃, fields[i])
            if field !== fields[i]
                fields === x.fields && (fields = copy(fields))
                fields[i] = field
            end
        end
        return fields === x.fields ? x : PartialStruct(𝕃, x.typ, _getundefs(x), fields)
    elseif x isa Conditional
        if is_valid_lattice(𝕃, x) && external_call_value(𝕃, x.thentype) === x.thentype &&
                external_call_value(𝕃, x.elsetype) === x.elsetype
            return x
        end
        return external_call_value(𝕃, widenconditional(x))
    elseif x isa MustAlias
        if is_valid_lattice(𝕃, x) && external_call_value(𝕃, x.vartyp) === x.vartyp &&
                external_call_value(𝕃, x.fldtyp) === x.fldtyp
            return x
        end
        return external_call_value(𝕃, widenmustalias(x))
    elseif x isa PartialOpaque
        is_valid_lattice(𝕃, x) && external_call_value(𝕃, x.env) === x.env && return x
    elseif x isa PartialTask
        is_valid_lattice(𝕃, x) && external_call_value(𝕃, x.fetch_type) === x.fetch_type && return x
    elseif x isa Union{Const,PartialTypeVar} && is_valid_lattice(𝕃, x)
        return x
    end
    return widenconst(x)
end

# Standard inference on both sides needs only the slot translation.
external_call_value(::Nothing, @nospecialize(x)) = x isa LimitedAccuracy ? Any : x

# The external root is a boundary for scheduling and cycle resolution. Follow
# the link only to detect repeated delegation sites, independent of specialization
# and interpreter type (both may change on every trip around the cycle).
external_call_pc(sv::InferenceState) = sv.currpc
external_call_pc(sv::IRInterpretationState) = sv.curridx
function limit_external_call!(caller::AbsIntState, frame::AbsIntState=caller)
    isempty(frame.callstack) && return false
    root = first(frame.callstack)
    root isa InferenceState || return false
    root.external_calls === nothing && return false
    parent = root.external_calls.caller
    parent === nothing && return false
    if (frame_instance(parent).def === frame_instance(caller).def &&
            external_call_pc(parent) == external_call_pc(caller)) ||
            limit_external_call!(caller, parent)
        # Limit each intermediate query relative to its own root. Otherwise
        # a delegate could publish the cutoff as its final inference result.
        while frame isa IRInterpretationState
            frame = frame_parent(frame)
        end
        poison_callstack!(frame, root)
        return true
    end
    return false
end

# Give each referenced caller slot a single input slot in the query. This
# includes slots mentioned only by a Conditional or MustAlias, as in f(x isa T).
function external_slot!(slots::Vector{Int}, id::Int)
    i = findfirst(==(id), slots)
    i !== nothing && return i + 1
    push!(slots, id)
    return length(slots) + 1 # slot 1 is the root's #self#
end

function external_call_args(𝕃, arginfo::ArgInfo, vtypes::VarTable, caller::InferenceState)
    slots = Int[]
    fargs = arginfo.fargs
    if fargs !== nothing
        fargs = copy(fargs)
        for i in eachindex(fargs)
            slot = ssa_def_slot(fargs[i], vtypes, caller)
            fargs[i] = slot === nothing ? nothing : SlotNumber(external_slot!(slots, slot_id(slot)))
        end
    end
    types = copy(arginfo.argtypes)
    for i in eachindex(types)
        x = external_call_value(𝕃, widen_stale_slotwrapper(types[i], vtypes))
        if x isa Union{Conditional,MustAlias}
            x = rebind_slotwrapper(x, external_slot!(slots, x.slot), 0)
        end
        types[i] = x
    end
    return ArgInfo(fargs, types), slots
end

function external_call_root(interp::AbstractInterpreter, world::UInt, 𝕃, slots, vtypes)
    src = retrieve_code_info(external_call_mi, world)
    src === nothing && return nothing
    # Declare the projected locals before computing slot definitions and block
    # entry states. Keep the stub's own argument in slot 1.
    if slots !== nothing && !isempty(slots)
        src.slotnames = vcat(src.slotnames, fill(:none, length(slots)))
        src.slotflags = vcat(src.slotflags, zeros(UInt8, length(slots)))
    end
    root = InferenceState(InferenceResult(external_call_mi), src, :no, interp)
    if slots !== nothing
        vars = root.bb_states[1].vartable
        for i in eachindex(slots)
            v = vtypes[slots[i]]
            typ = external_call_value(𝕃, widenslotwrapper(v.typ))
            root.slottypes[i+1] = typ
            vars[i+1] = VarState(typ, 0, v.undef)
        end
    end
    push!(root.callstack, root)
    root.cycleid = root.frameid = 1
    return root
end

function restore_external_value(𝕃, @nospecialize(x), slots::Vector{Int}, vtypes::VarTable)
    x = external_call_value(𝕃, x)
    if x isa Union{Conditional,MustAlias}
        x.ssadef == 0 && x.slot > 1 || return widenslotwrapper(x)
        id = slots[x.slot-1]
        return rebind_slotwrapper(x, id, vtypes[id].ssadef)
    end
    return x
end

function restore_external_refinements(𝕃, refs, slots::Vector{Int}, vtypes::VarTable)
    refs === nothing && return nothing
    if refs isa SlotRefinement
        id = slot_id(refs.slot)
        id == 1 && return nothing
        return SlotRefinement(SlotNumber(slots[id-1]),
                              restore_external_value(𝕃, refs.typ, slots, vtypes))
    end
    out = fill!(Vector{Any}(undef, length(vtypes)), nothing)
    for i in eachindex(slots)
        ref = refs[i+1]
        ref === nothing && continue
        out[slots[i]] = restore_external_value(𝕃, ref, slots, vtypes)
    end
    return out
end

# A fresh root can produce an equivalent proof on every visit to a statement.
# Index the entire edge stream, including the boundaries of lookup groups.
function record_external_edges!(caller::AbsIntState, root::InferenceState)
    isempty(root.edges) && return
    edges = materialize_inference_edges(root.edges)
    state = caller.external_calls
    state === nothing && (state = caller.external_calls = ExternalCallState(nothing, nothing))
    proofs = state.proofs
    proofs === nothing && (proofs = state.proofs = IdSet{SimpleVector}())
    # SimpleVector identity compares the individual entries with ===.
    in!(edges, proofs) && return
    push!(caller.edges, LocalInferenceProof(root.valid_worlds, edges))
    return
end

"""
    abstract_call_external(interp, arginfo, si, [vtypes,] caller, [max_methods];
                           keep_callinfo=false) -> Future{CallMeta}

Infer a call synchronously in an independent interpreter at the caller's world.
The delegate must describe the semantics of the call, including its effects.
Pass the current variable table to preserve slot refinements. Standard lattice
elements are preserved when supported by the receiving interpreter. Custom
elements are widened before crossing the boundary.

By default only the dependencies of the delegate's call info are retained.
Set `keep_callinfo=true` only when delegating the statement's own call and the
caller's optimizer can use the delegate's call info and cached source to inline
or invoke that target. Leave it disabled for queries about a different call,
such as a helper used to model the statement.

Repeated delegation from an active call site gives an unknown result.
"""
function abstract_call_external(interp::AbstractInterpreter, arginfo::ArgInfo, si::StmtInfo,
                                vtypes::Union{VarTable,Nothing}, caller::AbsIntState{I},
                                max_methods::Int=typemin(Int); keep_callinfo::Bool=false) where {I}
    world = get_inference_world(interp)::UInt
    outer = caller.interp::I
    world == get_inference_world(outer) ||
        throw(ArgumentError("delegated inference requires the caller's world age"))
    unknown = Future(CallMeta(Any, Any, Effects(), NoCallInfo()))
    limit_external_call!(caller) && return unknown
    outer_lattice, inner_lattice = typeinf_lattice(outer), typeinf_lattice(interp)
    if outer_lattice === fallback_lattice && inner_lattice === fallback_lattice
        outer_lattice = inner_lattice = nothing
    end
    if vtypes !== nothing && caller isa InferenceState
        args, slots = external_call_args(inner_lattice, arginfo, vtypes, caller)
    else
        slots = nothing
        args = ArgInfo(nothing, Any[external_call_value(inner_lattice, widenslotwrapper(x))
                                     for x in arginfo.argtypes])
    end
    root = external_call_root(interp, world, inner_lattice, slots, vtypes)
    root === nothing && return unknown
    vars = slots === nothing ? nothing : root.bb_states[1].vartable
    root.ssaflags[1] = get_curr_ssaflag(caller)
    root.external_calls = ExternalCallState(caller, nothing)
    call = try
        result = abstract_call(interp, args, si, vars, root, max_methods)
        drain_call_tasks!(interp, root)
        result[]
    finally
        root.external_calls = nothing
        caller.time_caches += root.time_caches
        caller.time_paused += root.time_paused
    end
    isempty(root.pclimitations) || return unknown

    update_valid_age!(caller, world, root.valid_worlds)
    keep_callinfo || add_edges!(root.edges, call.info)
    record_external_edges!(caller, root)
    info = keep_callinfo ? call.info : NoCallInfo()
    exct = external_call_value(outer_lattice, call.exct)
    if slots !== nothing
        rt = restore_external_value(outer_lattice, call.rt, slots, vtypes)
        refs = restore_external_refinements(outer_lattice, call.refinements, slots, vtypes)
        return Future(CallMeta(rt, exct, call.effects, info, refs))
    end
    rt = external_call_value(outer_lattice, widenslotwrapper(call.rt))
    return Future(CallMeta(rt, exct, call.effects, info))
end

function abstract_call_external(interp::AbstractInterpreter, arginfo::ArgInfo, si::StmtInfo,
                                caller::AbsIntState, max_methods::Int=typemin(Int);
                                keep_callinfo::Bool=false)
    return abstract_call_external(interp, arginfo, si, nothing, caller, max_methods; keep_callinfo)
end

function sp_type_rewrap(@nospecialize(T), mi::MethodInstance, isreturn::Bool)
    isref = false
    if unwrapva(T) === Bottom
        return Bottom
    elseif isa(T, Type)
        if isa(T, DataType) && (T::DataType).name === Ref.body.name
            isref = true
            T = T.parameters[1]
            if isreturn && T === Any
                return Bottom # a return type of Ref{Any} is invalid
            end
        end
    else
        return Any
    end
    if isa(mi.def, Method)
        spsig = mi.def.sig
        if isa(spsig, UnionAll)
            if !isempty(mi.sparam_vals)
                sparam_vals = Any[isvarargtype(v) ? TypeVar(:N, Union{}, Any) :
                                  v for v in  mi.sparam_vals]
                free_sps_before = find_free_typevars(mi.specTypes)
                T = ccall(:jl_instantiate_type_in_env, Any, (Any, Any, Ptr{Any}), T, spsig, sparam_vals)
                isref && isreturn && T === Any && return Bottom # catch invalid return Ref{T} where T = Any
                T = rewrap_free_typevars(T, free_sps_before)
            else
                T = rewrap_unionall(T, spsig)
            end
        end
    end
    return unwraptv(T)
end

function abstract_eval_cfunction(interp::AbstractInterpreter, e::Expr, sstate::StatementState, sv::AbsIntState)
    f = abstract_eval_value(interp, e.args[2], sstate, sv)
    # rt = sp_type_rewrap(e.args[3], sv.linfo, true) # verify that the result type make sense?
    # rt === Bottom && return RTEffects(Union{}, Any, EFFECTS_UNKNOWN)
    atv = e.args[4]::SimpleVector
    at = Vector{Any}(undef, length(atv) + 1)
    at[1] = f
    for i = 1:length(atv)
        atᵢ = at[i + 1] = sp_type_rewrap(atv[i], frame_instance(sv), false)
        atᵢ === Bottom && return RTEffects(Union{}, Any, EFFECTS_UNKNOWN)
    end
    # this may be the wrong world for the call,
    # but some of the result is likely to be valid anyways
    # and that may help generate better codegen
    abstract_call(interp, ArgInfo(nothing, at), StmtInfo(false, false), sstate.vtypes, sv)::Future
    rt = e.args[1]
    isconcretetype(rt) || (rt = Any)
    return RTEffects(rt, Any, EFFECTS_UNKNOWN)
end

function abstract_eval_special_value(interp::AbstractInterpreter, @nospecialize(e), sstate::StatementState, sv::AbsIntState)
    if isa(e, SSAValue)
        return RTEffects(abstract_eval_ssavalue(e, sv), Union{}, EFFECTS_TOTAL)
    elseif isa(e, SlotNumber)
        if sstate.vtypes !== nothing
            vtyp = sstate.vtypes[slot_id(e)]
            if !vtyp.undef
                return RTEffects(vtyp.typ, Union{}, EFFECTS_TOTAL)
            end
            return RTEffects(vtyp.typ, UndefVarError, EFFECTS_THROWS)
        end
        return RTEffects(Any, UndefVarError, EFFECTS_THROWS)
    elseif isa(e, Argument)
        if sstate.vtypes !== nothing
            return RTEffects(sstate.vtypes[slot_id(e)].typ, Union{}, EFFECTS_TOTAL)
        else
            @assert isa(sv, IRInterpretationState)
            return RTEffects(sv.ir.argtypes[e.n], Union{}, EFFECTS_TOTAL) # TODO frame_argtypes(sv)[e.n] and remove the assertion
        end
    elseif isa(e, GlobalRef)
        # No need for an edge since an explicit GlobalRef will be picked up by the source scan
        return abstract_eval_globalref(interp, e, sstate.saw_latestworld, sv)
    elseif isa(e, Core.BindingPartition)
        return abstract_eval_partition_load(interp, partition_owner(e), e)
    end
    if isa(e, QuoteNode)
        e = e.value
    end
    rt = Const(e)
    return RTEffects(rt, Union{}, constant_effects(rt))
end

# obtaining a constant that refers to mutable memory reaches that memory (see `:inaccessiblememonly`)
constant_effects(@nospecialize rt) = is_mutation_free_argtype(rt) ? EFFECTS_TOTAL :
    Effects(EFFECTS_TOTAL; inaccessiblememonly=ALWAYS_FALSE)

function abstract_eval_value_expr(interp::AbstractInterpreter, e::Expr, sv::AbsIntState)
    @assert e.head !== :(=)
    # Some of our tests expect us to handle invalid IR here and error later
    # - permit that for now.
    # @assert false "Unexpected EXPR head in value position"
    merge_effects!(interp, sv, EFFECTS_UNKNOWN)
    return Any
end

function abstract_eval_value(interp::AbstractInterpreter, @nospecialize(e), sstate::StatementState, sv::AbsIntState)
    if isa(e, Expr)
        return abstract_eval_value_expr(interp, e, sv)
    else
        (;rt, effects) = abstract_eval_special_value(interp, e, sstate, sv)
        merge_effects!(interp, sv, effects)
        return collect_limitations!(rt, sv)
    end
end

function collect_argtypes(interp::AbstractInterpreter, ea::Vector{Any}, sstate::StatementState, sv::AbsIntState)
    n = length(ea)
    argtypes = Vector{Any}(undef, n)
    @inbounds for i = 1:n
        ai = abstract_eval_value(interp, ea[i], sstate, sv)
        if ai === Bottom
            return nothing
        end
        argtypes[i] = widen_stale_slotwrapper(ai, sstate.vtypes)
    end
    return argtypes
end

# A `Conditional` or `MustAlias` whose slot has been reassigned since it was formed no
# longer describes the slot's current value, so it must not reach the callee, where it
# would be applied to whichever argument currently reads that slot (see `find_constrained_arg`).
function widen_stale_slotwrapper(@nospecialize(typ), vtypes::Union{VarTable,Nothing})
    vtypes === nothing && return typ
    if isa(typ, Conditional)
        conditional_valid(typ, vtypes) || return widenconditional(typ)
    elseif isa(typ, MustAlias)
        vtypes[typ.slot].ssadef == typ.ssadef || return widenmustalias(typ)
    end
    return typ
end

struct RTEffects
    rt::Any
    exct::Any
    effects::Effects
    refinements # ::Union{Nothing,SlotRefinement,Vector{Any}}
    function RTEffects(rt, exct, effects::Effects, refinements=nothing)
        @nospecialize rt exct refinements
        return new(rt, exct, effects, refinements)
    end
end

CallMeta(rte::RTEffects, info::CallInfo) =
    CallMeta(rte.rt, rte.exct, rte.effects, info, rte.refinements)

function abstract_call(interp::AbstractInterpreter, arginfo::ArgInfo, sstate::StatementState, sv::InferenceState)
    unused = call_result_unused(sv, sv.currpc)
    if unused
        add_curr_ssaflag!(sv, IR_FLAG_UNUSED)
    end
    si = StmtInfo(!unused, sstate.saw_latestworld)
    call = abstract_call(interp, arginfo, si, sstate.vtypes, sv)::Future
    Future{Any}(call, interp, sv) do call, _, sv
        # this only is needed for the side-effect, sequenced before any task tries to consume the return value,
        # which this will do even without returning this Future
        sv.stmt_info[sv.currpc] = call.info
        nothing
    end
    return call
end

function abstract_eval_call(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                            sv::AbsIntState)
    ea = e.args
    argtypes = collect_argtypes(interp, ea, sstate, sv)
    if argtypes === nothing
        return Future(RTEffects(Bottom, Any, Effects()))
    end
    arginfo = ArgInfo(ea, argtypes)
    call = abstract_call(interp, arginfo, sstate, sv)::Future
    return Future{RTEffects}(call, interp, sv) do call, _, _
        (; rt, exct, effects, refinements) = call
        return RTEffects(rt, exct, effects, refinements)
    end
end

function is_field_pointerfree(dt::DataType, fidx::Int)
    dt.layout::Ptr{Cvoid} == C_NULL && return false
    DataTypeFieldDesc(dt)[fidx].isptr && return false
    ft = fieldtype(dt, fidx)
    ft isa DataType || return false
    # Without a field layout, conservatively treat the allocation as inconsistent.
    ft.layout::Ptr{Cvoid} == C_NULL && return true
    return datatype_pointerfree(ft)
end

# The helpers below loop instead of calling `any` or `all` with a closure, since a closure
# capturing `dt` would have a different type for each value of `dt` at runtime.

function any_field_pointerfree(dt::DataType, fidxs::UnitRange{Int})
    for fidx in fidxs
        is_field_pointerfree(dt, fidx) && return true
    end
    return false
end

# whether each of `vals` is an instance of the type of the corresponding field of `dt`
function all_isa_fieldtypes(@nospecialize(vals::Tuple), dt::DataType)
    for i = 1:length(vals)
        getfield(vals, i) isa fieldtype(dt, i) || return false
    end
    return true
end

# whether each of `fields` is a subtype of the type of the corresponding field of `dt`
function all_partialorder_fieldtypes(𝕃::AbstractLattice, fields::Vector{Any}, dt::DataType)
    for i = 1:length(fields)
        ⊑(𝕃, fields[i], fieldtype(dt, i)) || return false
    end
    return true
end

function abstract_eval_new(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                           sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    argtype = abstract_eval_value(interp, e.args[1], sstate, sv)
    rt, _... = instanceof_tfunc(argtype, true)
    ut = unwrap_unionall(rt)
    # only the runtime may allocate such a type (see `check_new_struct_type`)
    isa(ut, DataType) && datatype_hashiddenfields(ut) && return RTEffects(Bottom, ErrorException, EFFECTS_THROWS)
    exct = Union{ErrorException,TypeError}
    if isa(ut, DataType) && !isabstracttype(ut)
        ismutable = ismutabletype(ut)
        fcount = datatype_fieldcount(ut)
        nargs = length(e.args) - 1
        # whether the type passes `check_new_struct_type`: `:new` throws on a `UnionAll` or
        # `Union` rep that is only `==` to `rt` (#61323)
        typenothrow = isconcretedispatch(rt) && widenconst(argtype) <: DataType
        # the runtime requires a value for every field that is always initialized, and no more
        # values than fields (see `jl_new_structv`)
        if nargs < datatype_min_ninitialized(ut) || (fcount !== nothing && nargs > fcount)
            return RTEffects(Bottom, typenothrow ? ErrorException : exct, EFFECTS_THROWS)
        end
        has_any_uninitialized = fcount === nothing || (fcount > nargs &&
            any_field_pointerfree(ut, (nargs+1):fcount))
        if has_any_uninitialized
            # allocation with undefined field is inconsistent always
            consistent = ALWAYS_FALSE
        elseif ismutable
            # mutable allocation isn't `:consistent`, but we still have a chance that
            # return type information later refines the `:consistent`-cy of the method
            consistent = CONSISTENT_IF_NOTRETURNED
        else
            consistent = ALWAYS_TRUE # immutable allocation is consistent
        end
        # `:new` can carry `PartialStruct` even when `rt` isn't `isconcretedispatch` —
        # partially-instantiated parametric types (e.g. `Generator{Vector{Int}, F<:OC{Tuple{Int}, T} where T}`) still
        # have well-defined field count, and field-level extended lattice elements carry
        # information beyond the declared type.
        if fcount !== nothing
            nothrow = typenothrow
            ats = Vector{Any}(undef, nargs)
            local anyrefine = false
            local allconst = isconcretedispatch(rt)
            for i = 1:nargs
                at = widenslotwrapper(abstract_eval_value(interp, e.args[i+1], sstate, sv))
                ft = fieldtype(rt, i)
                nothrow && (nothrow = ⊑(𝕃ᵢ, at, ft))
                at = tmeet(𝕃ᵢ, at, ft)
                at === Bottom && return RTEffects(Bottom, TypeError, EFFECTS_THROWS)
                if ismutable && !isconst(rt, i)
                    ats[i] = ft # can't constrain this field (as it may be modified later)
                    continue
                end
                allconst &= isa(at, Const)
                if !anyrefine
                    anyrefine = has_nontrivial_extended_info(𝕃ᵢ, at) || # extended lattice information
                                ⋤(𝕃ᵢ, at, ft) # just a type-level information, but more precise than the declared type
                end
                ats[i] = at
            end
            if allconst && fcount == nargs && consistent === ALWAYS_TRUE
                argvals = Vector{Any}(undef, nargs)
                for j in 1:nargs
                    argvals[j] = (ats[j]::Const).val
                end
                rt = Const(ccall(:jl_new_structv, Any, (Any, Ptr{Cvoid}, UInt32), rt, argvals, nargs))
            elseif anyrefine || nargs > datatype_min_ninitialized(rt)
                # propagate partially initialized struct as `PartialStruct` when:
                # - any refinement information is available (`anyrefine`), or when
                # - `nargs` is greater than `n_initialized` derived from the struct type
                #   information alone
                undefs = Union{Nothing,Bool}[false for _ in 1:nargs]
                if nargs < fcount # fill in uninitialized fields
                    for i = (nargs+1):fcount
                        ft = fieldtype(rt, i)
                        push!(ats, ft)
                        if ft === Union{} # `Union{}`-typed field is never initialized
                            push!(undefs, true)
                        elseif isconcretetype(ft) && allocatedinline(ft) && datatype_pointerfree(ft) # this check is probably incomplete
                            push!(undefs, false)
                        # TODO If we can implement the query such that it accurately
                        #      identifies fields that never be `#undef'd, we can make the
                        #      following improvements:
                        # elseif is_field_pointerfree(rt, i)
                        #     push!(undefs, false)
                        # elseif ismutable && !isconst(rt, i) # can't constrain this field (as it may be modified later)
                        #     push!(undefs, nothing)
                        # else
                        #     push!(undefs, true)
                        else
                            push!(undefs, nothing)
                        end
                    end
                end
                rt = PartialStruct(𝕃ᵢ, rt, undefs, ats)
            else
                rt = refine_partial_type(rt)
            end
        else
            rt = refine_partial_type(rt)
            nothrow = false
        end
    else
        consistent = ALWAYS_FALSE
        nothrow = false
    end
    nothrow && (exct = Union{})
    effects = Effects(EFFECTS_TOTAL; consistent, nothrow)
    return RTEffects(rt, exct, effects)
end

function abstract_eval_splatnew(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                                sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    argtype = abstract_eval_value(interp, e.args[1], sstate, sv)
    rt, isexact = instanceof_tfunc(argtype, true)
    ut = unwrap_unionall(rt)
    # only the runtime may allocate such a type (see `check_new_struct_type`)
    isa(ut, DataType) && datatype_hashiddenfields(ut) && return RTEffects(Bottom, ErrorException, EFFECTS_THROWS)
    # `:splatnew` throws on a `UnionAll` or `Union` rep that is only `==` to `rt` (#61323)
    isexact = isexact && widenconst(argtype) <: DataType
    nothrow = false
    if length(e.args) == 2 && isconcretedispatch(rt) && !ismutabletype(rt)
        at = abstract_eval_value(interp, e.args[2], sstate, sv)
        n = fieldcount(rt)
        if (isa(at, Const) && let atval = at.val
                isa(atval, Tuple) && n == length(atval) && all_isa_fieldtypes(atval, rt)
            end)
            nothrow = isexact
            rt = Const(ccall(:jl_new_structt, Any, (Any, Any), rt, at.val))
        elseif at isa PartialStruct
            if ⊑(𝕃ᵢ, at, Tuple) && n > 0
                fields = at.fields
                if (n == length(fields) && !isvarargtype(fields[end]) &&
                    all_partialorder_fieldtypes(𝕃ᵢ, fields, rt))
                    nothrow = isexact
                    undefs = Union{Nothing,Bool}[false for _ in 1:n]
                    rt = PartialStruct(𝕃ᵢ, rt, undefs, fields)
                end
            end
        end
    else
        rt = refine_partial_type(rt)
    end
    consistent = !ismutabletype(rt) ? ALWAYS_TRUE : CONSISTENT_IF_NOTRETURNED
    effects = Effects(EFFECTS_TOTAL; consistent, nothrow)
    return RTEffects(rt, Any, effects)
end

# Effects of the `Core._task` builtin itself; the deferred body does not run here.
# Creating a task returns a fresh mutable object, inherits the current task's scope
# and forks its RNG state (advancing the parent's internal RNG via `jl_rng_split`),
# so the call is not consistent, not effect-free, and accesses task state. It may
# throw, e.g. for an invalid stack size, but always terminates and has no UB.
const TASK_BUILTIN_EFFECTS = Effects(EFFECTS_TOTAL;
    consistent=ALWAYS_FALSE, effect_free=ALWAYS_FALSE, nothrow=false,
    notaskstate=false, inaccessiblememonly=ALWAYS_FALSE)

function abstract_eval_task_builtin(interp::AbstractInterpreter, arginfo::ArgInfo, si::StmtInfo,
                                    vtypes::Union{VarTable,Nothing}, sv::AbsIntState)
    argtypes = arginfo.argtypes
    la = length(argtypes)
    isva = !isempty(argtypes) && isvarargtype(argtypes[end])
    if isva
        la > 5 && return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
        size_arg = argtype_by_index(argtypes, 3)
    elseif !(3 <= la <= 4)
        return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
    else
        size_arg = argtypes[3]
    end
    if !hasintersect(widenconst(size_arg), Int)
        return Future(CallMeta(Bottom, Any, EFFECTS_THROWS, NoCallInfo()))
    end
    if isva && la < 5
        # Without a fixed invoke target, the vararg may supply any of the required
        # arguments, so only retain the builtin's guaranteed return type.
        return Future(CallMeta(Task, Any, TASK_BUILTIN_EFFECTS, NoCallInfo()))
    end
    func_arg = argtypes[2]

    # Handle the fixed Method/CodeInstance/Type argument (4th parameter) as invoke.
    # A trailing vararg may be empty; non-empty tails throw an arity error before
    # the deferred invoke can run.
    if la >= 4
        invoke_args = Any[Const(Core.invoke), func_arg, argtypes[4]]
        invoke_arginfo = ArgInfo(nothing, invoke_args)
        invoke_future = abstract_invoke(interp, invoke_arginfo, si, vtypes, sv)
        return Future{CallMeta}(task_callmeta, invoke_future, interp, sv)
    end

    # Otherwise use abstract_call for function analysis
    callinfo_future = abstract_call(interp, ArgInfo(nothing, Any[func_arg]), StmtInfo(true, si.saw_latestworld), vtypes, sv, #=max_methods=#1)
    return Future{CallMeta}(task_callmeta, callinfo_future, interp, sv)
end

# Convert the `CallMeta` of the task body call into the `CallMeta` of the `Core._task`
# call that creates it, tracking the body's result type with a `PartialTask` and keeping
# its call information for the inlining pass.
function task_callmeta(call::CallMeta, ::AbstractInterpreter, ::AbsIntState)
    fetch_type = widenconst(call.rt)
    rt_result = fetch_type === Any ? Task : PartialTask(fetch_type)
    info_result = TaskCallInfo(call.info)
    return CallMeta(rt_result, Any, TASK_BUILTIN_EFFECTS, info_result)
end

function abstract_eval_new_opaque_closure(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                                          sv::AbsIntState)
    𝕃ᵢ = typeinf_lattice(interp)
    rt = Union{}
    effects = Effects() # TODO
    if length(e.args) >= 5
        ea = e.args
        argtypes = collect_argtypes(interp, ea, sstate, sv)
        if argtypes === nothing
            rt = Bottom
            effects = EFFECTS_THROWS
        else
            mi = frame_instance(sv)
            rt = opaque_closure_tfunc(𝕃ᵢ, argtypes[1], argtypes[2], argtypes[3],
                argtypes[5], argtypes[6:end], mi)
            if rt === Bottom
                effects = EFFECTS_THROWS
            elseif ea[4] !== true && isa(rt, PartialOpaque)
                rt = widenconst(rt)
                # Propagation of PartialOpaque disabled
            end
            if isa(rt, PartialOpaque) && isa(sv, InferenceState) && !call_result_unused(sv, sv.currpc)
                # Infer this now so that the specialization is available to
                # optimization.
                argtypes = most_general_argtypes(rt)
                pushfirst!(argtypes, rt.env)
                callinfo = abstract_call_opaque_closure(interp, rt,
                    ArgInfo(nothing, argtypes), StmtInfo(true, false), sstate.vtypes, sv, #=check=#false)::Future
                Future{Any}(callinfo, interp, sv) do callinfo, _, sv
                    sv.stmt_info[sv.currpc] = OpaqueClosureCreateInfo(callinfo)
                    nothing
                end
            end
        end
    end
    return Future(RTEffects(rt, Any, effects))
end

function abstract_eval_copyast(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                               sv::AbsIntState)
    effects = EFFECTS_UNKNOWN
    rt = abstract_eval_value(interp, e.args[1], sstate, sv)
    if rt isa Const && rt.val isa Expr
        # `copyast` makes copies of Exprs
        rt = Expr
    end
    return RTEffects(rt, Any, effects)
end

function abstract_eval_isdefined_expr(::AbstractInterpreter, e::Expr, sstate::StatementState,
                                      sv::AbsIntState)
    sym = e.args[1]
    if isa(sym, SlotNumber) && sstate.vtypes !== nothing
        vtyp = sstate.vtypes[slot_id(sym)]
        if vtyp.typ === Bottom
            rt = Const(false) # never assigned previously
        elseif !vtyp.undef
            rt = Const(true) # definitely assigned previously
        else # form `Conditional` to refine `vtyp.undef` in the then branch
            rt = Conditional(sym, vtyp.ssadef, widenslotwrapper(vtyp.typ), widenslotwrapper(vtyp.typ); isdefined=true)
        end
        return RTEffects(rt, Union{}, EFFECTS_TOTAL)
    end
    rt = Bool
    effects = EFFECTS_TOTAL
    exct = Union{}
    if isexpr(sym, :static_parameter)
        n = sym.args[1]::Int
        if 1 <= n <= length(sv.sptypes)
            sp = sv.sptypes[n]
            if !sp.undef
                rt = Const(true)
            elseif sp.typ === Bottom
                rt = Const(false)
            end
        end
    else
        effects = EFFECTS_UNKNOWN
        exct = Any
    end
    return RTEffects(rt, exct, effects)
end

const generic_isdefinedglobal_effects = Effects(EFFECTS_TOTAL, consistent=ALWAYS_FALSE, nothrow=false)
function abstract_eval_isdefinedglobal(interp::AbstractInterpreter, mod::Module, sym::Symbol, allow_import::Union{Bool, Nothing}, saw_latestworld::Bool, sv::AbsIntState)
    rt = Bool
    if saw_latestworld
        return CallMeta(RTEffects(rt, Union{}, Effects(generic_isdefinedglobal_effects, nothrow=true)), NoCallInfo())
    end

    effects = EFFECTS_TOTAL
    gr = GlobalRef(mod, sym)
    if allow_import !== true
        gr = GlobalRef(mod, sym)
        partition = lookup_binding_partition!(interp, gr, sv)
        if allow_import !== true && !is_leaf_partition(partition)
            if allow_import === false
                rt = Const(false)
            else
                effects = Effects(generic_isdefinedglobal_effects, nothrow=true)
            end
            @goto done
        end
    end

    world = get_inference_world(interp)
    valid_worlds, leaf = binding_access_range(gr, binding_world_hints(world, sv), false)
    update_valid_age!(sv, world, valid_worlds)
    rte = abstract_eval_partition_load(interp, leaf)
    if rte.exct == Union{}
        rt = Const(true)
    elseif rte.rt === Union{} && rte.exct === UndefVarError
        rt = Const(false)
    else
        effects = Effects(generic_isdefinedglobal_effects, nothrow=true)
    end
@label done
    return CallMeta(RTEffects(rt, Union{}, effects), GlobalAccessInfo(convert(Core.Binding, gr)))
end

function abstract_eval_isdefinedglobal(interp::AbstractInterpreter, @nospecialize(M), @nospecialize(s), @nospecialize(allow_import_arg), @nospecialize(order_arg), saw_latestworld::Bool, sv::AbsIntState)
    exct = Bottom
    allow_import = true
    if allow_import_arg !== nothing
        if !isa(allow_import_arg, Const)
            allow_import = nothing
            if widenconst(allow_import_arg) != Bool
                exct = Union{exct, TypeError}
            end
        else
            allow_import = allow_import_arg.val
            isa(allow_import, Bool) || return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
        end
    end
    if order_arg !== nothing
        exct = Union{exct, global_order_exct(order_arg, #=loading=#true, #=storing=#false)}
        order = isa(order_arg, Const) ? order_arg.val : nothing
        if !(isa(order, Symbol) && get_atomic_order(order, #=loading=#true, #=storing=#false).x >= MEMORY_ORDER_UNORDERED.x)
            exct = Union{exct, ConcurrencyViolationError}
        end
    end
    ⊑ = partialorder(typeinf_lattice(interp))
    if M isa Const && s isa Const
        M, s = M.val, s.val
        if M isa Module && s isa Symbol
            return merge_exct(abstract_eval_isdefinedglobal(interp, M, s, allow_import, saw_latestworld, sv), exct)
        end
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    elseif !hasintersect(widenconst(M), Module) || !hasintersect(widenconst(s), Symbol)
        return CallMeta(Union{}, TypeError, EFFECTS_THROWS, NoCallInfo())
    elseif M ⊑ Module && s ⊑ Symbol
        return CallMeta(Bool, Union{exct, UndefVarError}, generic_isdefinedglobal_effects, NoCallInfo())
    end
    return CallMeta(Bool, Union{exct, TypeError, UndefVarError}, generic_isdefinedglobal_effects, NoCallInfo())
end

function abstract_eval_isdefinedglobal(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, argtypes::Vector{Any})
    if !isvarargtype(argtypes[end])
        if 3 <= length(argtypes) <= 5
            return abstract_eval_isdefinedglobal(interp, argtypes[2], argtypes[3],
                length(argtypes) >= 4 ? argtypes[4] : Const(true),
                length(argtypes) >= 5 ? argtypes[5] : Const(:unordered),
                saw_latestworld, sv)
        else
            return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
        end
    elseif length(argtypes) > 6
        return CallMeta(Union{}, ArgumentError, EFFECTS_THROWS, NoCallInfo())
    else
        return CallMeta(Bool, generic_getglobal_exct, generic_isdefinedglobal_effects, NoCallInfo())
    end
end

function abstract_eval_throw_undef_if_not(interp::AbstractInterpreter, e::Expr, sstate::StatementState, sv::AbsIntState)
    condt = abstract_eval_value(interp, e.args[2], sstate, sv)
    condval = maybe_extract_const_bool(condt)
    rt = Nothing
    exct = UndefVarError
    effects = EFFECTS_THROWS
    if condval isa Bool
        if condval
            effects = EFFECTS_TOTAL
            exct = Union{}
        else
            rt = Union{}
        end
    elseif !hasintersect(widenconst(condt), Bool)
        rt = Union{}
    end
    return RTEffects(rt, exct, effects)
end

function abstract_eval_the_exception(::AbstractInterpreter, sv::InferenceState)
    (;handler_info) = sv
    if handler_info === nothing
        return the_exception_info(Any)
    end
    (;handlers, handler_at) = handler_info
    handler_id = handler_at[sv.currpc][2]
    if handler_id === 0
        return the_exception_info(Any)
    end
    return the_exception_info(handlers[handler_id].exct)
end
abstract_eval_the_exception(::AbstractInterpreter, ::IRInterpretationState) = the_exception_info(Any)
the_exception_info(@nospecialize t) = RTEffects(t, Union{}, Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE))

function abstract_eval_static_parameter(::AbstractInterpreter, e::Expr, sv::AbsIntState)
    n = e.args[1]::Int
    nothrow = false
    if 1 <= n <= length(sv.sptypes)
        sp = sv.sptypes[n]
        rt = sp.typ
        nothrow = !sp.undef
    else
        rt = Any
    end
    exct = nothrow ? Union{} : UndefVarError
    effects = Effects(EFFECTS_TOTAL; nothrow)
    return RTEffects(rt, exct, effects)
end

function abstract_eval_statement_expr(interp::AbstractInterpreter, e::Expr, sstate::StatementState,
                                      sv::AbsIntState)::Future{RTEffects}
    ehead = e.head
    if ehead === :call
        return abstract_eval_call(interp, e, sstate, sv)
    elseif ehead === :new
        return abstract_eval_new(interp, e, sstate, sv)
    elseif ehead === :splatnew
        return abstract_eval_splatnew(interp, e, sstate, sv)
    elseif ehead === :new_opaque_closure
        return abstract_eval_new_opaque_closure(interp, e, sstate, sv)
    elseif ehead === :foreigncall
        return abstract_eval_foreigncall(interp, e, sstate, sv)
    elseif ehead === :foreignglobal
        return abstract_eval_foreignglobal(interp, e, sstate, sv)
    elseif ehead === :cfunction
        return abstract_eval_cfunction(interp, e, sstate, sv)
    elseif ehead === :copyast
        return abstract_eval_copyast(interp, e, sstate, sv)
    elseif ehead === :invoke || ehead === :invoke_modify
        error("type inference data-flow error: tried to double infer a function")
    elseif ehead === :isdefined
        return abstract_eval_isdefined_expr(interp, e, sstate, sv)
    elseif ehead === :throw_undef_if_not
        return abstract_eval_throw_undef_if_not(interp, e, sstate, sv)
    elseif ehead === :boundscheck
        return RTEffects(Bool, Union{}, Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE))
    elseif ehead === :the_exception
        return abstract_eval_the_exception(interp, sv)
    elseif ehead === :static_parameter
        return abstract_eval_static_parameter(interp, e, sv)
    elseif ehead === :gc_preserve_begin || ehead === :aliasscope
        return RTEffects(Any, Union{}, Effects(EFFECTS_TOTAL; consistent=ALWAYS_FALSE, effect_free=EFFECT_FREE_GLOBALLY))
    elseif ehead === :gc_preserve_end || ehead === :leave || ehead === :pop_exception || ehead === :popaliasscope
        return RTEffects(Nothing, Union{}, Effects(EFFECTS_TOTAL; effect_free=EFFECT_FREE_GLOBALLY))
    elseif ehead === :thunk
        return RTEffects(Any, Any, Effects())
    end
    # N.B.: abstract_eval_value_expr can modify the global effects, but
    # we move out any arguments with effects during SSA construction later
    # and recompute the effects.
    rt = abstract_eval_value_expr(interp, e, sv)
    return RTEffects(rt, Any, EFFECTS_TOTAL)
end

# refine the result of instantiation of partially-known type `t` if some invariant can be assumed
function refine_partial_type(@nospecialize t)
    t′ = unwrap_unionall(t)
    if isa(t′, DataType) && t′.name === _NAMEDTUPLE_NAME && length(t′.parameters) == 2 &&
        (t′.parameters[1] === () || t′.parameters[2] === Tuple{})
        # if the first/second parameter of `NamedTuple` is known to be empty,
        # the second/first argument should also be empty tuple type,
        # so refine it here
        return Const((;))
    end
    return t
end

function abstract_eval_foreigncall(interp::AbstractInterpreter, e::Expr, sstate::StatementState, sv::AbsIntState)
    callee = e.args[1]
    if isexpr(callee, :tuple)
        if length(callee.args) >= 1
            # Evaluate the arguments to constrain the world, effects, and other info for codegen,
            # but note there is an implied `if !=(C_NULL)` branch here that might read data
            # in a different world (the exact cache behavior is unspecified), so we do not use
            # these results to refine reachability of the subsequent foreigncall.
            abstract_eval_value(interp, callee.args[1], sstate, sv)
            if length(callee.args) >= 2
                abstract_eval_value(interp, callee.args[2], sstate, sv)
                #TODO: implement abstract_eval_nonlinearized_foreigncall_name correctly?
                # lib_effects = abstract_call(interp, ArgInfo(e.args, Any[typeof(Libdl.dlopen), lib]), sstate, sv)::Future
            end
        end
    else
        abstract_eval_value(interp, callee, sstate, sv)
    end
    mi = frame_instance(sv)
    t = sp_type_rewrap(e.args[2], mi, true)
    let fptr = e.args[1]
        if !isexpr(fptr, :tuple)
            if !hasintersect(widenconst(abstract_eval_value(interp, fptr, sstate, sv)), Ptr)
                return RTEffects(Bottom, Any, EFFECTS_THROWS)
            end
        end
    end
    for i = 3:length(e.args)
        if abstract_eval_value(interp, e.args[i], sstate, sv) === Bottom
            return RTEffects(Bottom, Any, EFFECTS_THROWS)
        end
    end
    effects = foreigncall_effects(e) do @nospecialize x
        abstract_eval_value(interp, x, sstate, sv)
    end
    cconv = e.args[5]
    if isa(cconv, QuoteNode)
        cc = cconv.value
        cc isa SimpleVector && (cc = cc[3])
        if isa(cc, Union{Tuple{Symbol, UInt16, Bool}, Tuple{Symbol, UInt16, Bool, Bool}})
            override = decode_effects_override(cc[2])
            effects = override_effects(effects, override)
        end
    end
    return RTEffects(t, Any, effects)
end

function abstract_eval_foreignglobal(interp::AbstractInterpreter, e::Expr, sstate::StatementState, sv::AbsIntState)
    arg = e.args[1]
    # Evaluate the arguments to constrain the world for codegen
    if isexpr(arg, :tuple)
        for elt in arg.args
            abstract_eval_value(interp, elt, sstate, sv)
            #TODO: implement abstract_eval_nonlinearized_foreigncall_name correctly?
            #      (see foreigncall implementation above)
        end
    else
        abstract_eval_value(interp, arg, sstate, sv)
    end
    return RTEffects(Ptr{Cvoid}, Any, EFFECTS_UNKNOWN)
end

function abstract_eval_phi(interp::AbstractInterpreter, phi::PhiNode, sstate::StatementState, sv::AbsIntState)
    rt = Union{}
    for i in 1:length(phi.values)
        isassigned(phi.values, i) || continue
        val = phi.values[i]
        # N.B.: Phi arguments are restricted to not have effects, so we can drop
        # them here safely.
        thisval = abstract_eval_special_value(interp, val, sstate, sv).rt
        rt = tmerge(typeinf_lattice(interp), rt, thisval)
    end
    return rt
end

function merge_override_effects!(interp::AbstractInterpreter, effects::Effects, sv::InferenceState)
    # N.B.: This only applies to the effects of the statement itself.
    # It is possible for arguments (GlobalRef/:static_parameter) to throw,
    # but these will be recomputed during SSA construction later.
    override = decode_statement_effects_override(sv)
    effects = override_effects(effects, override)
    set_curr_ssaflag!(sv, flags_for_effects(effects), IR_FLAGS_EFFECTS)
    merge_effects!(interp, sv, effects)
    return effects
end

# Resolve a callee's `:noub_if_noinbounds` against the `@inbounds` state of the call at `pc`.
@inline function adjust_noub_for_inbounds(effects::Effects, sv::InferenceState, pc::Int)
    if effects.noub === NOUB_IF_NOINBOUNDS
        if has_flag(sv.ssaflags[pc], IR_FLAG_INBOUNDS)
            return Effects(effects; noub=ALWAYS_FALSE)
        elseif !propagate_inbounds(sv)
            # The callee read our inbounds flag, but unless we propagate inbounds,
            # we ourselves don't read our parent's inbounds.
            return Effects(effects; noub=ALWAYS_TRUE)
        end
    end
    return effects
end

function override_effects(effects::Effects, override::EffectsOverride)
    return Effects(effects;
        consistent = override.consistent ? ALWAYS_TRUE : effects.consistent,
        effect_free = override.effect_free ? ALWAYS_TRUE : effects.effect_free,
        nothrow = override.nothrow ? true : effects.nothrow,
        terminates = override.terminates_globally ? true : effects.terminates,
        notaskstate = override.notaskstate ? true : effects.notaskstate,
        inaccessiblememonly = override.inaccessiblememonly ? ALWAYS_TRUE : effects.inaccessiblememonly,
        noub = override.noub ? ALWAYS_TRUE :
            (override.noub_if_noinbounds && effects.noub !== ALWAYS_TRUE) ? NOUB_IF_NOINBOUNDS :
            effects.noub,
        nortcall = override.nortcall ? true : effects.nortcall)
end

world_range(ir::IRCode) = ir.valid_worlds
world_range(ci::CodeInfo) = WorldRange(ci.min_world, ci.max_world)
world_range(ci::CodeInstance) = WorldRange(ci.min_world, ci.max_world)
world_range(compact::IncrementalCompact) = world_range(compact.ir)

# The leaf a global access resolves to: the binding and partition that carry
# the access's behavior, and whether `getglobal` would deprecation-warn for it.
struct LeafAccess
    binding::Core.Binding
    partition::Core.BindingPartition
    depwarn::Bool
end

# Like `walk_binding_partition` but drops the WorldRange tracking — IR-only callers don't use it.
@inline function walk_to_leaf_partition(binding::Core.Binding, partition::Core.BindingPartition, world::UInt)
    leaf = walk_binding_partition(binding, partition, world, false).second
    return (leaf.binding, leaf.partition)
end

# Whether `partition` is a leaf partition is the inverse of asking if it is imported.
# A non-leaf partition isn't resolved to a specific behavior, so queries that reach that case are necessarily conservative,
# thus the compiler usually avoids attempting those queries itself by using walk_to_leaf_partition.
@inline is_leaf_partition(partition::Core.BindingPartition) =
    !is_some_binding_imported(binding_kind(partition))

@inline function partition_rt(partition::Core.BindingPartition)
    is_leaf_partition(partition) || return Any
    kind = binding_kind(partition)
    (is_some_guard(kind) || kind == PARTITION_KIND_DECLARED) && return Any
    if is_defined_const_binding(kind)
        kind == PARTITION_KIND_BACKDATED_CONST && return Any
        return Const(partition_restriction(partition))
    end
    return partition_restriction(partition)
end

@inline function partition_rt_widened(partition::Core.BindingPartition)
    is_leaf_partition(partition) || return Any
    kind = binding_kind(partition)
    (is_some_guard(kind) || kind == PARTITION_KIND_DECLARED) && return Any
    if is_defined_const_binding(kind)
        kind == PARTITION_KIND_BACKDATED_CONST && return Any
        return Core.Typeof(partition_restriction(partition))
    end
    return partition_restriction(partition)
end

# IR-level GlobalRef queries. Not abstract eval (unsound there): inference already
# guarantees consistency across the world range, so we just look up at max_world.
@inline function globalref_leaf_partition(g::GlobalRef, src::Union{CodeInfo, IRCode, IncrementalCompact})
    world = max_world(world_range(src))
    binding = convert(Core.Binding, g)
    partition = lookup_binding_partition(world, binding)
    _, leaf_partition = walk_to_leaf_partition(binding, partition, world)
    return leaf_partition
end

globalref_rt(g::GlobalRef, src::Union{CodeInfo, IRCode, IncrementalCompact}) =
    partition_rt(globalref_leaf_partition(g, src))

# `widenconst`-compatible variant — skips the `Const(...)` box on defined-const bindings.
globalref_rt_widened(g::GlobalRef, src::Union{CodeInfo, IRCode, IncrementalCompact}) =
    partition_rt_widened(globalref_leaf_partition(g, src))

# `singleton_type`-compatible variant — skips the `Const(...)` box on defined-const
# bindings, and (like `singleton_type`) also unwraps `Type{T}` / singleton restrictions.
function partition_singleton(partition::Core.BindingPartition)
    is_leaf_partition(partition) || return nothing
    kind = binding_kind(partition)
    (is_some_guard(kind) || kind == PARTITION_KIND_DECLARED) && return nothing
    if is_defined_const_binding(kind)
        kind == PARTITION_KIND_BACKDATED_CONST && return nothing
        return partition_restriction(partition)
    end
    return singleton_type(partition_restriction(partition))
end

globalref_singleton(g::GlobalRef, src::Union{CodeInfo, IRCode, IncrementalCompact}) =
    partition_singleton(globalref_leaf_partition(g, src))

function lookup_binding_partition!(interp::AbstractInterpreter, g::Union{GlobalRef, Core.Binding}, sv::AbsIntState)
    world = get_inference_world(interp)
    partition = lookup_binding_partition(world, g)
    update_valid_age!(sv, world, WorldRange(partition.min_world, partition.max_world))
    partition
end

# Walk `(b, partition)` to the `LeafAccess` of a read (`write=false`), following imports, or
# of a store (`write=true`), which never follows them, along with the world range over which
# every partition on the walk is the one looked up.
function walk_binding_partition(b::Core.Binding, partition::Core.BindingPartition, world::UInt, write::Bool)
    valid_worlds = WorldRange(partition.min_world, partition.max_world)
    depwarn = (partition.kind & PARTITION_FLAG_DEPWARN) != 0
    if !write
        passed_explicit = false
        while !is_leaf_partition(partition)
            is_some_explicit_imported(binding_kind(partition)) && (passed_explicit = true)
            b = partition_restriction(partition)::Core.Binding
            partition = lookup_binding_partition(world, b)
            valid_worlds = intersect(valid_worlds, WorldRange(partition.min_world, partition.max_world))
            passed_explicit || (depwarn |= (partition.kind & PARTITION_FLAG_DEPWARN) != 0)
        end
    end
    return Pair{WorldRange, LeafAccess}(valid_worlds, LeafAccess(b, partition, depwarn))
end


function abstract_eval_binding_partition!(interp::AbstractInterpreter, g::GlobalRef, sv::AbsIntState)
    b = convert(Core.Binding, g)
    partition = lookup_binding_partition!(interp, b, sv)
    world = get_inference_world(interp)
    valid_worlds, leaf = walk_binding_partition(b, partition, world, false)
    update_valid_age!(sv, world, valid_worlds)
    return leaf.partition
end

abstract_eval_partition_load(interp::AbstractInterpreter, leaf::LeafAccess) =
        abstract_eval_partition_load(leaf, InferenceParams(interp).assume_bindings_static)
abstract_eval_partition_load(interp::AbstractInterpreter, binding::Core.Binding, partition::Core.BindingPartition) =
        abstract_eval_partition_load(binding, partition, InferenceParams(interp).assume_bindings_static)
abstract_eval_partition_load(leaf::LeafAccess, assume_bindings_static::Bool) =
        abstract_eval_partition_load(leaf.binding, leaf.partition, assume_bindings_static, leaf.depwarn)

# The load of a bare `partition`, where `isdepwarn` can either be its own flag
# or computed from a leaf walk, depending on how partition was arrived at.
function abstract_eval_partition_load(binding::Core.Binding, partition::Core.BindingPartition, assume_bindings_static::Bool,
                                      isdepwarn::Bool = (partition.kind & PARTITION_FLAG_DEPWARN) != 0)
    kind = binding_kind(partition)
    local_getglobal_effects = Effects(generic_getglobal_effects, effect_free=isdepwarn ? ALWAYS_FALSE : ALWAYS_TRUE)
    if !is_leaf_partition(partition)
        return RTEffects(Any, UndefVarError, local_getglobal_effects)
    end
    if is_some_guard(kind)
        if assume_bindings_static
            return RTEffects(Union{}, UndefVarError, EFFECTS_THROWS)
        else
            # We do not currently assume an invalidation for guard -> defined transitions
            # return RTEffects(Union{}, UndefVarError, EFFECTS_THROWS)
            return RTEffects(Any, UndefVarError, local_getglobal_effects)
        end
    end

    if is_defined_const_binding(kind)
        if kind == PARTITION_KIND_BACKDATED_CONST
            # Infer this as guard. We do not want a later const definition to retroactively improve
            # inference results in an earlier world.
            return RTEffects(Any, UndefVarError, local_getglobal_effects)
        end
        rt = Const(partition_restriction(partition))
        return RTEffects(rt, Union{}, Effects(constant_effects(rt);
            effect_free=isdepwarn ? ALWAYS_FALSE : ALWAYS_TRUE))
    end

    if kind == PARTITION_KIND_DECLARED
        # Could be replaced by a backdated const which has an effect, so we can't assume it won't.
        # Besides, we would prefer not to merge the world range for this into the world range for
        # _GLOBAL, because that would pessimize codegen.
        effects = Effects(local_getglobal_effects, effect_free=ALWAYS_FALSE)
        rt = Any
    else
        rt = partition_restriction(partition)
        effects = local_getglobal_effects
    end
    if (assume_bindings_static &&
        is_some_global(kind) &&
        isdefined(binding, :value))
        exct = Union{}
        effects = Effects(generic_getglobal_effects; nothrow=true)
    else
        # We do not assume in general that assigned global bindings remain assigned.
        # The existence of pkgimages allows them to revert in practice.
        exct = UndefVarError
    end
    return RTEffects(rt, exct, effects)
end

# This key is our definition for whether two binding partition behave identically under a global access.
# Shared between invalidations and inference, so they have a common vocabulary of what it means to be valid interchangeably.
# It ignores flag such as `export`/`public`, so those queries must not be folded by inference.

# The first element is the maximum information inference/codegen reads from a partition.
# The second element is the maximum information inference/codegen can write via a partition.
#
# The identity for `DECLARED` matters because the load half of the key does not separate it from a
# deprecated guard-like partition (both are `Any`/`UndefVarError` with `effect_free` false),
# while a store to the former is `nothrow` and a store to the latter throws.
#
# Within `DECLARED` the key deliberately says less than it does for `GLOBAL`: it does not separate a
# deprecated partition from an undeprecated one. That is correct as things stand since nothing ever freezes a
# `DECLARED` partition, and would need to fixed if we ever want to start optimizing these.
#
# The depwarn flag is carried through the effect_free of the result.
function binding_access_key(leaf::LeafAccess)
    kind = binding_kind(leaf.partition)
    slot = is_some_global(kind) ? leaf.binding : nothing
    return Pair{RTEffects,Union{Core.Binding,Nothing}}(abstract_eval_partition_load(leaf, false), slot)
end

# Evaluate the query "which world range is a global access to `g` valid over, and which partition does it resolve to."
# n.b. Passing `write=false` never returns a wider valid world range than `write=true`, but it may change the behavior of the returned partition.
# n.b. The returned partition might not actually be in the lookup world, but it does have identical access behavior to the partition that is.
binding_access_range(g::GlobalRef, wwr::WorldWithRange, write::Bool) =
    binding_access_range(convert(Core.Binding, g), wwr, write)
function binding_access_range(binding::Core.Binding, wwr::WorldWithRange, write::Bool)
    lookup_world = max_world(wwr.valid_worlds)
    wwr_min = min_world(wwr.valid_worlds)
    binding_partition = lookup_binding_partition(lookup_world, binding)
    partition_validity, leaf = walk_binding_partition(binding, binding_partition, lookup_world, write)
    @assert lookup_world in partition_validity
    total_validity = partition_validity
    total_min = min_world(total_validity)
    # The partition found in the lookup world already covers everything asked for, so no
    # earlier partition can widen the answer. Returning here rather than falling into the
    # scan below is what keeps the query cheap: `binding_access_key` allocates, and this is
    # the common case (the binding was last repartitioned before `wwr_min`), so
    # materializing a key that is never compared would dominate the cost of the query.
    total_min <= wwr_min && return total_validity, leaf
    key = binding_access_key(leaf)
    lookup_world = total_min - 1

    # Scan backwards to find the largest sub-range of valid_worlds that
    # gives a consistent key and contains wwr.this.
    while total_min > wwr_min
        if lookup_world < binding_partition.min_world
            binding_partition = lookup_binding_partition(lookup_world, binding, binding_partition)
        end
        while lookup_world >= binding_partition.min_world && total_min > wwr_min
            this_partition_validity, this_leaf = walk_binding_partition(binding, binding_partition, lookup_world, write)
            @assert lookup_world in this_partition_validity
            this_key = binding_access_key(this_leaf)
            if this_key === key
                total_validity = union(total_validity, this_partition_validity)
            else
                # Key changed: if we already cover wwr.this, return current range
                total_min <= wwr.this && @goto out
                # Otherwise the old key wasn't for our world, start fresh
                total_validity = this_partition_validity
                leaf = this_leaf
                key = this_key
            end
            total_min = min_world(total_validity)
            lookup_world = total_min - 1
        end
    end
@label out
    return total_validity, leaf
end

function abstract_eval_globalref(interp::AbstractInterpreter, g::GlobalRef, saw_latestworld::Bool, sv::AbsIntState{I}) where {I<:AbstractInterpreter}
    if saw_latestworld
        return RTEffects(Any, Any, generic_getglobal_effects)
    end
    # For inference purposes, we don't particularly care which global partition we end up loading, we
    # only care about its type, but we still narrow `valid_worlds` to the binding's access range.
    # The optimizer would have to narrow to that anyways in order to be valid to optimize this load to a single pointer.
    world = get_inference_world(interp::I)
    valid_worlds, leaf = binding_access_range(g, binding_world_hints(world, sv), false)
    update_valid_age!(sv, world, valid_worlds)
    return abstract_eval_partition_load(interp, leaf)
end

function global_assignment_rt_exct(interp::AbstractInterpreter, sv::AbsIntState, saw_latestworld::Bool, g::GlobalRef, @nospecialize(newty))
    if saw_latestworld
        return Pair{Any,Any}(newty, Union{TypeError, ErrorException})
    end
    world = get_inference_world(interp)
    valid_worlds, leaf = binding_access_range(g, binding_world_hints(world, sv), true)
    update_valid_age!(sv, world, valid_worlds)
    return global_assignment_binding_rt_exct(interp, leaf.partition, newty)
end

function global_assignment_binding_rt_exct(interp::AbstractInterpreter, partition::Core.BindingPartition, @nospecialize(newty))
    kind = binding_kind(partition)
    if is_some_guard(kind)
        return Pair{Any,Any}(newty, ErrorException)
    elseif is_some_const_binding(kind) || is_some_imported(kind)
        # N.B.: Backdating should not improve inference in an earlier world
        return Pair{Any,Any}(kind == PARTITION_KIND_BACKDATED_CONST ? newty : Bottom, ErrorException)
    end
    ty = kind == PARTITION_KIND_DECLARED ? Any : partition_restriction(partition)
    wnewty = widenconst(newty)
    if !hasintersect(wnewty, ty)
        return Pair{Any,Any}(Bottom, TypeError)
    elseif !(wnewty <: ty)
        retty = tmeet(typeinf_lattice(interp), newty, ty)
        return Pair{Any,Any}(retty, TypeError)
    end
    return Pair{Any,Any}(newty, Bottom)
end

abstract_eval_ssavalue(s::SSAValue, sv::InferenceState) = abstract_eval_ssavalue(s, sv.ssavaluetypes)

function abstract_eval_ssavalue(s::SSAValue, ssavaluetypes::Vector{Any})
    (1 ≤ s.id ≤ length(ssavaluetypes)) || throw(InvalidIRError())
    typ = ssavaluetypes[s.id]
    if typ === NOT_FOUND
        return Bottom
    end
    return typ
end

struct AbstractEvalBasicStatementResult
    rt
    exct
    effects::Union{Nothing,Effects}
    changes::Union{Nothing,StateUpdate}
    refinements # ::Union{Nothing,SlotRefinement,Vector{Any}}
    currsaw_latestworld::Bool
    function AbstractEvalBasicStatementResult(rt, exct, effects::Union{Nothing,Effects},
        changes::Union{Nothing,StateUpdate}, refinements, currsaw_latestworld::Bool)
        @nospecialize rt exct refinements
        return new(rt, exct, effects, changes, refinements, currsaw_latestworld)
    end
end

@inline function abstract_eval_basic_statement(
    interp::AbstractInterpreter, @nospecialize(stmt), sstate::StatementState, frame::InferenceState,
    result::Union{Nothing,Future{RTEffects}}=nothing)
    rt = nothing
    exct = Bottom
    changes = nothing
    refinements = nothing
    effects = nothing
    currsaw_latestworld = sstate.saw_latestworld
    if result !== nothing
        @goto injectresult
    end
    if isa(stmt, NewvarNode)
        changes = StateUpdate(stmt.slot, VarState(Bottom, frame.currpc, #= undef =# true))
    elseif isa(stmt, PhiNode)
        add_curr_ssaflag!(frame, IR_FLAGS_REMOVABLE)
        # Implement convergence for PhiNodes. In particular, PhiNodes need to tmerge over
        # the incoming values from all iterations, but `abstract_eval_phi` will only tmerge
        # over the first and last iterations. By tmerging in the current old_rt, we ensure that
        # we will not lose an intermediate value.
        rt = abstract_eval_phi(interp, stmt, sstate, frame)
        old_rt = frame.ssavaluetypes[frame.currpc]
        rt = old_rt === NOT_FOUND ? rt : tmerge(typeinf_lattice(interp), old_rt, rt)
    else
        lhs = nothing
        if isexpr(stmt, :(=))
            lhs = stmt.args[1]
            stmt = stmt.args[2]
        end
        if !isa(stmt, Expr)
            (; rt, exct, effects, refinements) = abstract_eval_special_value(interp, stmt, sstate, frame)
        else
            hd = stmt.head
            if (hd === :code_coverage_effect ||
                    # :boundscheck can be narrowed to Bool
                    (hd !== :boundscheck && is_meta_expr(stmt)))
                rt = Nothing
            elseif hd === :latestworld
                currsaw_latestworld = true
                rt = Nothing
            else
                result = abstract_eval_statement_expr(interp, stmt, sstate, frame)::Future{RTEffects}
                if !isready(result) || !isempty(frame.tasks)
                    return result

                    @label injectresult
                    # reload local variables
                    lhs = nothing
                    if isexpr(stmt, :(=))
                        lhs = stmt.args[1]
                        stmt = stmt.args[2]
                    end
                end
                result = result[]
                (; rt, exct, effects, refinements) = result
                effects = adjust_noub_for_inbounds(effects, frame, frame.currpc)
                @assert !isa(rt, TypeVar) "unhandled TypeVar"
                rt = maybe_singleton_const(rt)
                if !isempty(frame.pclimitations)
                    if rt isa Const || rt === Union{}
                        empty!(frame.pclimitations)
                    else
                        rt = LimitedAccuracy(rt, frame.pclimitations)
                        frame.pclimitations = IdSet{InferenceState}()
                    end
                end
            end
        end
        if lhs !== nothing && rt !== Bottom
            changes = StateUpdate(lhs::SlotNumber, VarState(rt, frame.currpc, #= undef =# false))
        end
    end
    return AbstractEvalBasicStatementResult(rt, exct, effects, changes, refinements, currsaw_latestworld)
end

struct BestguessInfo{Interp<:AbstractInterpreter}
    interp::Interp
    bestguess
    nargs::Int
    slottypes::Vector{Any}
    changes::VarTable
    function BestguessInfo(interp::Interp, @nospecialize(bestguess), nargs::Int,
        slottypes::Vector{Any}, changes::VarTable) where Interp<:AbstractInterpreter
        new{Interp}(interp, bestguess, nargs, slottypes, changes)
    end
end

@nospecializeinfer function widenreturn(@nospecialize(rt), info::BestguessInfo)
    return widenreturn(typeinf_lattice(info.interp), rt, info)
end

@nospecializeinfer function widenreturn(𝕃ᵢ::AbstractLattice, @nospecialize(rt), info::BestguessInfo)
    return widenreturn(widenlattice(𝕃ᵢ), rt, info)
end
@nospecializeinfer function widenreturn_noslotwrapper(𝕃ᵢ::AbstractLattice, @nospecialize(rt), info::BestguessInfo)
    return widenreturn_noslotwrapper(widenlattice(𝕃ᵢ), rt, info)
end

@nospecializeinfer function widenreturn(𝕃ᵢ::MustAliasesLattice, @nospecialize(rt), info::BestguessInfo)
    if isa(rt, MustAlias)
        if 1 ≤ rt.slot ≤ info.nargs && rt.ssadef == 0
            rt = InterMustAlias(rt)
        else
            rt = widenmustalias(rt)
        end
    end
    isa(rt, InterMustAlias) && return rt
    return widenreturn(widenlattice(𝕃ᵢ), rt, info)
end

@nospecializeinfer function widenreturn(𝕃ᵢ::ConditionalsLattice, @nospecialize(rt), info::BestguessInfo)
    ⊑ᵢ = ⊑(𝕃ᵢ)
    if !(⊑(ipo_lattice(info.interp), info.bestguess, Bool)) || info.bestguess === Bool
        # give up inter-procedural constraint back-propagation
        # when tmerge would widen the result anyways (as an optimization)
        rt = widenconditional(rt)
    else
        if isa(rt, Conditional)
            id = rt.slot
            if 1 ≤ id ≤ info.nargs
                old_id_type = widenconditional(info.slottypes[id]) # same as `(states[1]::VarTable)[id].typ`
                if (!(rt.thentype ⊑ᵢ old_id_type) || old_id_type ⊑ᵢ rt.thentype) &&
                   (!(rt.elsetype ⊑ᵢ old_id_type) || old_id_type ⊑ᵢ rt.elsetype)
                   # discard this `Conditional` since it imposes
                   # no new constraint on the argument type
                   # (the caller will recreate it if needed)
                   rt = widenconditional(rt)
               end
            else
                # discard this `Conditional` imposed on non-call arguments,
                # since it's not interesting in inter-procedural context;
                # we may give constraints on other call argument
                rt = widenconditional(rt)
            end
        end
        if isa(rt, Conditional) && rt.ssadef == 0
            rt = InterConditional(rt.slot, rt.thentype, rt.elsetype)
        elseif is_lattice_bool(𝕃ᵢ, rt)
            rt = bool_rt_to_conditional(rt, info)
        end
    end
    if isa(rt, Conditional) && rt.ssadef == 0
        rt = InterConditional(rt)
    end
    isa(rt, InterConditional) && return rt
    return widenreturn(widenlattice(𝕃ᵢ), rt, info)
end
@nospecializeinfer function bool_rt_to_conditional(@nospecialize(rt), info::BestguessInfo)
    bestguess = info.bestguess
    if isa(bestguess, InterConditional)
        # if the bestguess so far is already `Conditional`, try to convert
        # this `rt` into `Conditional` on the slot to avoid overapproximation
        # due to conflict of different slots
        rt = bool_rt_to_conditional(rt, bestguess.slot, info)
    else
        # pick up the first "interesting" slot, convert `rt` to its `Conditional`
        # TODO: ideally we want `Conditional` and `InterConditional` to convey
        # constraints on multiple slots
        for slot_id = 1:Int(info.nargs)
            rt = bool_rt_to_conditional(rt, slot_id, info)
            rt isa InterConditional && break
        end
    end
    return rt
end
@nospecializeinfer function bool_rt_to_conditional(@nospecialize(rt), slot_id::Int, info::BestguessInfo)
    ⊑ᵢ = ⊑(typeinf_lattice(info.interp))
    change = info.changes[slot_id]
    change.ssadef == 0 || return rt # the slot no longer holds the argument
    old = info.slottypes[slot_id]
    new = widenslotwrapper(change.typ) # avoid nested conditional
    if isvarargtype(old) || isvarargtype(new)
        return rt
    end
    if new ⊑ᵢ old && !(old ⊑ᵢ new)
        if isa(rt, Const)
            val = rt.val
            if val === true
                return InterConditional(slot_id, new, Bottom)
            elseif val === false
                return InterConditional(slot_id, Bottom, new)
            end
        elseif rt === Bool
            return InterConditional(slot_id, new, new)
        end
    end
    return rt
end

@nospecializeinfer function widenreturn(𝕃ᵢ::PartialsLattice, @nospecialize(rt), info::BestguessInfo)
    return widenreturn_partials(𝕃ᵢ, rt, info)
end
@nospecializeinfer function widenreturn_noslotwrapper(𝕃ᵢ::PartialsLattice, @nospecialize(rt), info::BestguessInfo)
    return widenreturn_partials(𝕃ᵢ, rt, info)
end
@nospecializeinfer function widenreturn_partials(𝕃ᵢ::PartialsLattice, @nospecialize(rt), info::BestguessInfo)
    if isa(rt, PartialStruct)
        fields = copy(rt.fields)
        anyrefine = n_initialized(rt) > datatype_min_ninitialized(rt.typ)
        𝕃 = typeinf_lattice(info.interp)
        ⊏ = strictpartialorder(𝕃)
        for i in 1:length(fields)
            a = fields[i]
            a = isvarargtype(a) ? a : widenreturn_noslotwrapper(𝕃, a, info)
            if !anyrefine
                # TODO: consider adding && const_prop_profitable(a) here?
                anyrefine = has_extended_info(a) || a ⊏ fieldtype(rt.typ, i)
            end
            fields[i] = a
        end
        anyrefine && return PartialStruct(𝕃ᵢ, rt.typ, _getundefs(rt), fields)
    elseif isa(rt, PartialTask)
        return rt # already widened, by construction
    end
    if isa(rt, PartialOpaque)
        return rt # XXX: this case was missed in #39512
    end
    return widenreturn(widenlattice(𝕃ᵢ), rt, info)
end

@nospecializeinfer function widenreturn(::ConstsLattice, @nospecialize(rt), ::BestguessInfo)
    return widenreturn_consts(rt)
end
@nospecializeinfer function widenreturn_noslotwrapper(::ConstsLattice, @nospecialize(rt), ::BestguessInfo)
    return widenreturn_consts(rt)
end
@nospecializeinfer function widenreturn_consts(@nospecialize(rt))
    isa(rt, Const) && return rt
    return widenconst_split(rt)
end

@nospecializeinfer function widenreturn(::JLTypeLattice, @nospecialize(rt), ::BestguessInfo)
    return widenconst(rt)
end
@nospecializeinfer function widenreturn_noslotwrapper(::JLTypeLattice, @nospecialize(rt), ::BestguessInfo)
    return widenconst(rt)
end

function handle_control_backedge!(interp::AbstractInterpreter, frame::InferenceState, from::Int, to::Int)
    if from >= to
        if is_effect_overridden(frame, :terminates_locally)
            # this backedge is known to terminate
        else
            merge_effects!(interp, frame, Effects(EFFECTS_TOTAL; terminates=false))
        end
    end
    return nothing
end

# Intersect `dest` alias table with `src` in-place (meet operation at CFG join points).
# A slot is considered aliased in the merged state only if it has the same alias on all
# incoming paths. Returns true if `dest` changed.
function intersect_alias_tables!(dest::Vector{Int}, src::Vector{Int})
    changed = false
    for i in 1:length(dest)
        if dest[i] != 0 && dest[i] != src[i]
            dest[i] = 0
            changed = true
        end
    end
    return changed
end

function update_bbstate!(
        𝕃ᵢ::AbstractLattice, vartable::VarTable, slot_aliases::Vector{Int}, bb::Int,
        saw_latestworld::Bool, frame::InferenceState
    )
    frame.bb_saw_latestworld[bb] |= saw_latestworld
    bbstate = frame.bb_states[bb]
    if bbstate === nothing
        # if a basic block hasn't been analyzed yet,
        # we can update its state a bit more aggressively
        frame.bb_states[bb] = BBEntryState(copy(vartable), copy(slot_aliases))
        return true
    else
        pc = first(frame.cfg.blocks[bb].stmts)
        # Minus sign marks this as a "virtual" PC so that it is
        # not confused with a real assignment at this PC.
        changed = stupdate!(𝕃ᵢ, bbstate.vartable, vartable, -pc)
        changed |= intersect_alias_tables!(bbstate.aliases, slot_aliases)
        return changed
    end
end

function init_vartable!(vartable::VarTable, frame::InferenceState)
    nargtypes = length(frame.result.argtypes)
    for i = 1:length(vartable)
        vartable[i] = VarState(Bottom, #= ssadef =# typemin(Int), i > nargtypes)
    end
    return vartable
end

function update_bestguess!(interp::AbstractInterpreter, frame::InferenceState,
                           currstate::VarTable, @nospecialize(rt))
    bestguess = frame.bestguess
    nargs = narguments(frame, #=include_va=#false)
    slottypes = frame.slottypes
    rt = widenreturn(rt, BestguessInfo(interp, bestguess, nargs, slottypes, currstate))
    # narrow representation of bestguess slightly to prepare for tmerge with rt
    if rt isa InterConditional && bestguess isa Const && bestguess.val isa Bool
        slot_id = rt.slot
        old_id_type = widenconditional(slottypes[slot_id])
        if bestguess.val === true && rt.elsetype !== Bottom
            bestguess = InterConditional(slot_id, old_id_type, Bottom)
        elseif bestguess.val === false && rt.thentype !== Bottom
            bestguess = InterConditional(slot_id, Bottom, old_id_type)
        end
    # or narrow representation of rt slightly to prepare for tmerge with bestguess
    elseif bestguess isa InterConditional && rt isa Const && rt.val isa Bool
        slot_id = bestguess.slot
        old_id_type = widenconditional(slottypes[slot_id])
        if rt.val === true && bestguess.elsetype !== Bottom
            rt = InterConditional(slot_id, old_id_type, Bottom)
        elseif rt.val === false && bestguess.thentype !== Bottom
            rt = InterConditional(slot_id, Bottom, old_id_type)
        end
    end
    # copy limitations to return value
    if !isempty(frame.pclimitations)
        union!(frame.limitations, frame.pclimitations)
        empty!(frame.pclimitations)
    end
    if !isempty(frame.limitations)
        rt = LimitedAccuracy(rt, copy(frame.limitations))
    end
    𝕃ₚ = ipo_lattice(interp)
    if !⊑(𝕃ₚ, rt, bestguess)
        # TODO: if bestguess isa InterConditional && !interesting(bestguess); bestguess = widenconditional(bestguess); end
        frame.bestguess = tmerge(𝕃ₚ, bestguess, rt) # new (wider) return type for frame
        return true
    else
        return false
    end
end

function update_exc_bestguess!(interp::AbstractInterpreter, @nospecialize(exct), frame::InferenceState)
    𝕃ₚ = ipo_lattice(interp)
    handler = gethandler(frame)
    exct = widenslotwrapper(exct)
    if handler === nothing
        if !⊑(𝕃ₚ, exct, frame.exc_bestguess)
            frame.exc_bestguess = tmerge(𝕃ₚ, frame.exc_bestguess, exct)
            update_cycle_worklists!(frame) do caller::InferenceState, caller_pc::Int
                caller_handler = gethandler(caller, caller_pc)
                caller_exct = caller_handler === nothing ?
                    caller.exc_bestguess : caller_handler.exct
                return caller_exct !== Any
            end
        end
    else
        if !⊑(𝕃ₚ, exct, handler.exct)
            handler.exct = tmerge(𝕃ₚ, handler.exct, exct)
            enter = frame.src.code[handler.enter_idx]::EnterNode
            exceptbb = block_for_inst(frame.cfg, enter.catch_dest)
            push!(frame.ip, exceptbb)
        end
    end
end

function propagate_to_error_handler!(
        𝕃ᵢ::AbstractLattice, currstate::VarTable, slot_aliases::Vector{Int},
        currsaw_latestworld::Bool, frame::InferenceState,
    )
    # If this statement potentially threw, propagate the currstate to the
    # exception handler, BEFORE applying any state changes.
    curr_hand = gethandler(frame)
    if curr_hand !== nothing
        enter = frame.src.code[curr_hand.enter_idx]::EnterNode
        exceptbb = block_for_inst(frame.cfg, enter.catch_dest)
        if update_bbstate!(𝕃ᵢ, currstate, slot_aliases, exceptbb, currsaw_latestworld, frame)
            push!(frame.ip, exceptbb)
        end
    end
end

function update_cycle_worklists!(callback, frame::InferenceState)
    for (caller, caller_pc) in frame.cycle_backedges
        if callback(caller, caller_pc)
            push!(caller.ip, block_for_inst(caller.cfg, caller_pc))
        end
    end
end

# make as much progress on `frame` as possible (without handling cycles)
struct CurrentState
    result::Future{RTEffects}
    currstate::VarTable
    slot_aliases::Vector{Int}
    currsaw_latestworld::Bool
    bbstart::Int
    bbend::Int
    CurrentState(
        result::Future{RTEffects}, currstate::VarTable, slot_aliases::Vector{Int},
        currsaw_latestworld::Bool, bbstart::Int, bbend::Int
    ) = new(result, currstate, slot_aliases, currsaw_latestworld, bbstart, bbend)
    CurrentState() = new()
end

function typeinf_local(interp::AbstractInterpreter, frame::InferenceState, nextresult::CurrentState)
    @assert !is_inferred(frame)
    W = frame.ip
    ssavaluetypes = frame.ssavaluetypes
    bbs = frame.cfg.blocks
    nbbs = length(bbs)
    𝕃ᵢ = typeinf_lattice(interp)
    states = frame.bb_states
    saw_latestworld = frame.bb_saw_latestworld
    currbb = frame.currbb
    currpc = frame.currpc

    if isdefined(nextresult, :result)
        # for reasons that are fairly unclear, some state is arbitrarily on the stack instead in the InferenceState as normal
        bbstart = nextresult.bbstart
        bbend = nextresult.bbend
        currstate = nextresult.currstate
        currsaw_latestworld = nextresult.currsaw_latestworld
        slot_aliases = nextresult.slot_aliases
        stmt = frame.src.code[currpc]
        result = abstract_eval_basic_statement(interp, stmt, StatementState(currstate, currsaw_latestworld), frame, nextresult.result)
        @goto injected_result
    end

    if currbb != 1
        currbb = frame.currbb = _bits_findnext(W.bits, 1)::Int # next basic block
    end
    currstate = copy((states[currbb]::BBEntryState).vartable)
    currsaw_latestworld = saw_latestworld[currbb]
    slot_aliases = copy((states[1]::BBEntryState).aliases)
    while currbb <= nbbs
        delete!(W, currbb)
        bbstart = first(bbs[currbb].stmts)
        bbend = last(bbs[currbb].stmts)
        init_slot_aliases!(slot_aliases, frame, currbb)

        currpc = bbstart - 1
        while currpc < bbend
            currpc += 1
            frame.currpc = currpc
            stmt = frame.src.code[currpc]
            # If we're at the end of the basic block ...
            if currpc == bbend
                # Handle control flow
                if isa(stmt, GotoNode)
                    succs = bbs[currbb].succs
                    @assert length(succs) == 1
                    nextbb = succs[1]
                    ssavaluetypes[currpc] = Any
                    handle_control_backedge!(interp, frame, currpc, stmt.label)
                    add_curr_ssaflag!(frame, IR_FLAG_NOTHROW)
                    @goto branch
                elseif isa(stmt, GotoIfNot)
                    condx = stmt.cond
                    condslot = ssa_def_slot(condx, currstate, frame)
                    condt = abstract_eval_value(interp, condx, StatementState(currstate, currsaw_latestworld), frame)
                    if condt === Bottom
                        ssavaluetypes[currpc] = Bottom
                        empty!(frame.pclimitations)
                        @goto find_next_bb
                    end
                    orig_condt = condt
                    if !(isa(condt, Const) || isa(condt, Conditional)) && isa(condslot, SlotNumber)
                        vtyp = currstate[slot_id(condslot)]
                        # if this non-`Conditional` object is a slot, we form and propagate
                        # the conditional constraint on it
                        condt = Conditional(condslot, vtyp.ssadef, Const(true), Const(false))
                    end
                    condval = maybe_extract_const_bool(condt)
                    nothrow = (condval !== nothing) || ⊑(𝕃ᵢ, orig_condt, Bool)
                    if nothrow
                        add_curr_ssaflag!(frame, IR_FLAG_NOTHROW)
                    else
                        set_curr_ssaflag!(frame, IR_FLAG_NULL, IR_FLAG_NOTHROW)
                        update_exc_bestguess!(interp, TypeError, frame)
                        propagate_to_error_handler!(𝕃ᵢ, currstate, slot_aliases, currsaw_latestworld, frame)
                        merge_effects!(interp, frame, EFFECTS_THROWS)
                    end

                    if !isempty(frame.pclimitations)
                        # we can't model the possible effect of control
                        # dependencies on the return
                        # directly to all the return values (unless we error first)
                        condval isa Bool || union!(frame.limitations, frame.pclimitations)
                        empty!(frame.pclimitations)
                    end
                    ssavaluetypes[currpc] = Any
                    if condval === true
                        @goto fallthrough
                    else
                        if !nothrow && !hasintersect(widenconst(orig_condt), Bool)
                            ssavaluetypes[currpc] = Bottom
                            @goto find_next_bb
                        end

                        succs = bbs[currbb].succs
                        if length(succs) == 1
                            @assert condval === false || (stmt.dest === currpc + 1)
                            nextbb = succs[1]
                            @goto branch
                        end
                        @assert length(succs) == 2
                        truebb = currbb + 1
                        falsebb = succs[1] == truebb ? succs[2] : succs[1]
                        if condval === false
                            nextbb = falsebb
                            handle_control_backedge!(interp, frame, currpc, stmt.dest)
                            @goto branch
                        end

                        # We continue with the true branch, but process the false
                        # branch here.
                        if isa(condt, Conditional) && conditional_valid(condt, currstate)
                            else_change = conditional_change(𝕃ᵢ, currstate, condt, :else)
                            if else_change !== nothing
                                elsestate = copy(currstate)
                                strefine1!(elsestate, else_change)
                                propagate_aliased_condition!(𝕃ᵢ, elsestate, condt, :else, slot_aliases)
                            elseif condslot isa SlotNumber
                                elsestate = copy(currstate)
                            else
                                elsestate = currstate
                            end
                            if condslot isa SlotNumber # refine the type of this conditional object itself for this else branch
                                strefine1!(elsestate, condition_object_change(currstate, condt, condslot, :else))
                            end
                            else_changed = update_bbstate!(𝕃ᵢ, elsestate, slot_aliases, falsebb, currsaw_latestworld, frame)
                            then_change = conditional_change(𝕃ᵢ, currstate, condt, :then)
                            thenstate = currstate
                            if then_change !== nothing
                                strefine1!(thenstate, then_change)
                                propagate_aliased_condition!(𝕃ᵢ, thenstate, condt, :then, slot_aliases)
                            end
                            if condslot isa SlotNumber # refine the type of this conditional object itself for this then branch
                                strefine1!(thenstate, condition_object_change(currstate, condt, condslot, :then))
                            end
                        else
                            else_changed = update_bbstate!(𝕃ᵢ, currstate, slot_aliases, falsebb, currsaw_latestworld, frame)
                        end
                        if else_changed
                            handle_control_backedge!(interp, frame, currpc, stmt.dest)
                            push!(W, falsebb)
                        end
                        @goto fallthrough
                    end
                elseif isa(stmt, ReturnNode)
                    rt = abstract_eval_value(interp, stmt.val, StatementState(currstate, currsaw_latestworld), frame)
                    if update_bestguess!(interp, frame, currstate, rt)
                        update_cycle_worklists!(frame) do caller::InferenceState, caller_pc::Int
                            # no reason to revisit if that call-site doesn't affect the final result
                            return caller.ssavaluetypes[caller_pc] !== Any
                        end
                    end
                    ssavaluetypes[currpc] = Any
                    @goto find_next_bb
                elseif isa(stmt, EnterNode)
                    ssavaluetypes[currpc] = Any
                    add_curr_ssaflag!(frame, IR_FLAG_NOTHROW)
                    if isdefined(stmt, :scope)
                        scopet = abstract_eval_value(interp, stmt.scope, StatementState(currstate, currsaw_latestworld), frame)
                        handler = gethandler(frame, currpc + 1)::TryCatchFrame
                        @assert handler.scopet !== nothing
                        if !⊑(𝕃ᵢ, scopet, handler.scopet)
                            handler.scopet = tmerge(𝕃ᵢ, scopet, handler.scopet)
                            if isdefined(handler, :scope_uses)
                                for bb in handler.scope_uses
                                    push!(W, bb)
                                end
                            end
                        end
                    end
                    @goto fallthrough
                elseif isexpr(stmt, :leave)
                    ssavaluetypes[currpc] = Any
                    @goto fallthrough
                end
                # Fall through terminator - treat as regular stmt
            end
            # Process non control-flow statements
            @assert isempty(frame.tasks)
            sstate = StatementState(currstate, currsaw_latestworld)
            result = abstract_eval_basic_statement(interp, stmt, sstate, frame)
            if result isa Future{RTEffects}
                return CurrentState(result, currstate, slot_aliases, currsaw_latestworld, bbstart, bbend)
            else
                @label injected_result
                (; rt, exct, effects, changes, refinements, currsaw_latestworld) = result
            end
            effects === nothing || merge_override_effects!(interp, effects, frame)
            if !has_curr_ssaflag(frame, IR_FLAG_NOTHROW)
                if exct !== Union{}
                    update_exc_bestguess!(interp, exct, frame)
                    # TODO: assert that these conditions match. For now, we assume the `nothrow` flag
                    # to be correct, but allow the exct to be an over-approximation.
                end
                propagate_to_error_handler!(𝕃ᵢ, currstate, slot_aliases, currsaw_latestworld, frame)
            end
            if rt === Bottom
                ssavaluetypes[currpc] = Bottom
                # Special case: Bottom-typed PhiNodes do not error (but must also be unused)
                if isa(stmt, PhiNode)
                    continue
                end
                @goto find_next_bb
            end
            if changes !== nothing
                stoverwrite1!(currstate, changes)
                update_alias_table!(slot_aliases, stmt, frame.src.code, currstate, bbstart, currpc)
            end
            if refinements isa SlotRefinement
                apply_refinement!(𝕃ᵢ, refinements.slot, refinements.typ, currstate, changes, slot_aliases)
            elseif refinements isa Vector{Any}
                for i = 1:length(refinements)
                    newtyp = refinements[i]
                    newtyp === nothing && continue
                    apply_refinement!(𝕃ᵢ, SlotNumber(i), newtyp, currstate, changes, slot_aliases)
                end
            end
            if rt === nothing
                ssavaluetypes[currpc] = Any
                continue
            end
            record_ssa_assign!(𝕃ᵢ, currpc, rt, frame)
        end # for currpc in bbstart:bbend

        # Case 1: Fallthrough termination
        begin @label fallthrough
            nextbb = currbb + 1
        end

        # Case 2: Directly branch to a different BB
        begin @label branch
            if update_bbstate!(𝕃ᵢ, currstate, slot_aliases, nextbb, currsaw_latestworld, frame)
                push!(W, nextbb)
            end
        end

        # Case 3: Control flow ended along the current path (converged, return or throw)
        begin @label find_next_bb
            currbb = frame.currbb = _bits_findnext(W.bits, 1)::Int # next basic block
            currbb == -1 && break # the working set is empty
            currbb > nbbs && break

            nextstate = states[currbb]
            if nextstate === nothing
                init_vartable!(currstate, frame)
            else
                stoverwrite!(currstate, nextstate.vartable)
            end
        end
    end # while currbb <= nbbs

    return CurrentState()
end

function apply_refinement!(
        𝕃ᵢ::AbstractLattice, slot::SlotNumber, @nospecialize(newtyp),
        currstate::VarTable, currchanges::Union{Nothing,StateUpdate},
        slot_aliases::Vector{Int}
    )
    if currchanges !== nothing && currchanges.var == slot
        return # type propagation from statement (like assignment) should have the precedence
    end
    slotid = slot_id(slot)
    vtype = currstate[slotid]
    oldtyp = vtype.typ
    ⊏ = strictpartialorder(𝕃ᵢ)
    # a slot holding a `MustAlias` still aliases the field after the refinement,
    # so compare with the field type and keep the alias (cf. `conditional_change`)
    if newtyp ⊏ widenmustalias(ignorelimited(oldtyp))
        refinement = StateRefinement(slotid, narrow_mustalias(𝕃ᵢ, newtyp, oldtyp), vtype.undef)
        strefine1!(currstate, refinement)
        for i in 1:length(currstate)
            slot_aliases[i] == slotid || continue
            alias_vtype = currstate[i]
            if newtyp ⊏ widenmustalias(ignorelimited(alias_vtype.typ))
                alias_newtyp = narrow_mustalias(𝕃ᵢ, newtyp, alias_vtype.typ)
                strefine1!(currstate, StateRefinement(i, alias_newtyp, alias_vtype.undef))
            end
        end
    end
end

function init_slot_aliases!(slot_aliases::Vector{Int}, frame::InferenceState, bb::Int)
    entry = frame.bb_states[bb]
    if entry !== nothing
        copyto!(slot_aliases, entry.aliases)
    else
        fill!(slot_aliases, 0)
    end
end

function clear_slot_aliases!(aliases::Vector{Int}, slot::Int)
    for i in 1:length(aliases)
        if aliases[i] == slot
            aliases[i] = 0
        end
    end
    aliases[slot] = 0
    return aliases
end

# Core transfer function: update an alias table for a single statement.
# Handles assignments (`y = x`) and `NewvarNode` declaration
function update_alias_table!(aliases::Vector{Int}, @nospecialize(stmt), code::Vector{Any},
                             currstate::VarTable, bbstart::Int, currpc::Int)
    if isa(stmt, NewvarNode)
        # When a slot is killed, also clear any slots that alias it, since
        # those aliases are now stale (the target has a new undefined value).
        clear_slot_aliases!(aliases, slot_id(stmt.slot))
        return
    end
    lhs = rhs = nothing
    if isexpr(stmt, :(=)) && length(stmt.args) == 2
        lhs = stmt.args[1]
        rhs = stmt.args[2]
    end
    isa(lhs, SlotNumber) || return
    lhs_id = slot_id(lhs)
    # When a slot is reassigned, clear any slots that were aliasing it.
    # They still hold the OLD value of lhs, so the alias lhs_id→... is stale.
    clear_slot_aliases!(aliases, lhs_id)
    rhs === nothing && return
    readpc = currpc
    while isa(rhs, SSAValue)
        readpc = rhs.id
        rhs = code[readpc]
    end
    if isa(rhs, SlotNumber)
        rhs_id = slot_id(rhs)
        if readpc != currpc
            # `lhs` holds the value the slot had when it was read at `readpc`, which is
            # stale if the slot was reassigned in between (e.g. `x, y = y, x`).
            # `ssadef` can only order definitions within the current block,
            # so give up on reads from earlier blocks.
            readpc ≥ bbstart || return
            readpc < currstate[rhs_id].ssadef < currpc && return
        end
        rhs_alias = aliases[rhs_id]
        aliases[lhs_id] = rhs_alias == 0 ? rhs_id : rhs_alias
    end
end

# When a Conditional refines slot `x`, propagate the same refinement to all slots aliased to `x`.
function propagate_aliased_condition!(
        𝕃ᵢ::AbstractLattice, state::VarTable, condt::Conditional, then_or_else::Symbol,
        slot_aliases::Vector{Int}
    )
    condslot = condt.slot
    for i in 1:length(state)
        slot_aliases[i] == condslot || continue
        alias_condt = Conditional(i, state[i].ssadef, condt.thentype, condt.elsetype)
        alias_change = conditional_change(𝕃ᵢ, state, alias_condt, then_or_else)
        if alias_change !== nothing
            strefine1!(state, alias_change)
        end
    end
end

"""
    conditional_valid(condt::Conditional, currstate::VarTable) -> Bool

Check whether a `Conditional` is still valid for refining the type of its slot.

A `Conditional` becomes invalid when the slot it references has been reassigned
since the conditional was created. This is detected by comparing the `ssadef`
(reaching definition) stored in the `Conditional` with the current `ssadef` of
the slot in `currstate`. If they differ, the slot now holds a different object
and the conditional's type constraints no longer apply.

For example:
```julia
x = foo()        # ssadef=1
cond = x isa Int # creates Conditional(slot=x, ssadef=1, ...)
x = bar()        # ssadef=2, x is now a different object
if cond          # conditional_valid returns false here
    # Cannot assume x::Int because x was reassigned
end
```
"""
function conditional_valid(condt::Conditional, currstate::VarTable)
    @assert condt.ssadef != typemin(Int)
    return currstate[condt.slot].ssadef == condt.ssadef
end

function conditional_change(𝕃ᵢ::AbstractLattice, currstate::VarTable, condt::Conditional, then_or_else::Symbol)
    vtype = currstate[condt.slot]
    oldtyp = vtype.typ
    newtyp = if then_or_else === :then
        condt.thentype
    elseif then_or_else === :else
        condt.elsetype
    else @assert false end
    if iskindtype(newtyp)
        # this code path corresponds to the special handling for `isa(x, iskindtype)` check
        # implemented within `abstract_call_builtin`
    elseif ⊑(𝕃ᵢ, newtyp, widenmustalias(ignorelimited(oldtyp)))
        # approximate test for `typ ∩ oldtyp` being better than `oldtyp`
        # since we probably formed these types with `typesubstract`,
        # the comparison is likely simple
    elseif condt.isdefined && then_or_else === :then && vtype.undef
        # For `@isdefined slot`, the type may not be a refinement
        # but the `.undef` information still can be
        return StateRefinement(condt.slot, oldtyp, #= undef =# false)
    else
        return nothing
    end
    newtyp = narrow_mustalias(𝕃ᵢ, newtyp, oldtyp) # intersect with mustalias info from `oldtyp`, if possible
    newtyp = narrow_limited_typ(newtyp, oldtyp)   # intersect with "limited" causes from `oldtyp`
    # if this `Conditional` is from `@isdefined condt.slot`, refine its `undef` information
    newundef = condt.isdefined ? (then_or_else === :else) : vtype.undef
    return StateRefinement(condt.slot, newtyp, newundef)
end

function condition_object_change(currstate::VarTable, condt::Conditional,
                                 condslot::SlotNumber, then_or_else::Symbol)
    vtype = currstate[slot_id(condslot)]
    if then_or_else === :then
        thentype = condt.thentype
        elsetype = Union{}
    else
        @assert then_or_else === :else
        thentype = Union{}
        elsetype = condt.elsetype
    end
    newcondt = Conditional(condt.slot, condt.ssadef, thentype, elsetype)
    return StateRefinement(slot_id(condslot), newcondt, vtype.undef)
end

# make as much progress on `frame` as possible (by handling cycles)
warnlength::Int = 2500
function typeinf(interp::AbstractInterpreter, frame::InferenceState{I}) where {I<:AbstractInterpreter}
    time_before = _time_ns()
    callstack = frame.callstack
    nextstates = CurrentState[]
    takenext = frame.frameid
    minwarn = warnlength
    @zone "CC: ABSTRACT_INTERPRET" while takenext >= frame.frameid
        callee = takenext == 0 ? frame : callstack[takenext]::InferenceState
        if !isempty(callstack)
            if length(callstack) - frame.frameid >= minwarn
                topmethod = callstack[1].linfo
                topmethod.def isa Method || (topmethod = callstack[2].linfo)
                print(Core.stderr, "info: inference of ", topmethod, " exceeding ", length(callstack), " frames (may be slow).\n")
                minwarn *= 2
            end
            topcallee = (callstack[end]::InferenceState)
            if topcallee.cycleid != callee.cycleid
                callee = topcallee
                takenext = length(callstack)
            end
        end
        interp = callee.interp::I
        nextstateid = takenext + 1 - frame.frameid
        while length(nextstates) < nextstateid
            push!(nextstates, CurrentState())
        end
        if doworkloop(interp, callee)
            # First drain the workloop. Note that since some scheduled work doesn't
            # affect the result (e.g. cfunction or abstract_call_method on
            # get_compileable_sig), but still must be finished up since it may see and
            # change the local variables of the InferenceState at currpc, we do this
            # even if the nextresult status is already completed.
        elseif isdefined(nextstates[nextstateid], :result) || !isempty(callee.ip)
            # Next make progress on this frame
            prev = length(callee.tasks) + 1
            # dynamic call, so that inference does not fold `typeinf_local` and all it
            # reaches into one cycle with `typeinf` (cycle members are not inlined into
            # each other); pass the field (already boxed) so this does not box `interp`
            nextstates[nextstateid] = compilerbarrier(:type, typeinf_local)(callee.interp, callee, nextstates[nextstateid])::CurrentState
            reverse!(callee.tasks, prev)
        elseif callee.cycleid == length(callstack)
            # With no active ip's and no cycles, frame is done
            time_now = _time_ns()
            callee.time_self_ns += (time_now - time_before)
            time_before = time_now
            time_before = finish_nocycle(interp, callee, time_before)
            callee.frameid == 0 && break
            takenext = length(callstack)
            nextstateid = takenext + 1 - frame.frameid
            #@assert length(nextstates) == nextstateid + 1
            #@assert all(i -> !isdefined(nextstates[i], :result), nextstateid+1:length(nextstates))
            resize!(nextstates, nextstateid)
            continue
        elseif callee.cycleid == callee.frameid
            # If the current frame is the top part of a cycle, check if the whole cycle
            # is done, and if not, pick the next item to work on.
            time_now = _time_ns()
            callee.time_self_ns += (time_now - time_before)
            time_before = time_now
            no_active_ips_in_cycle = true
            for i = callee.cycleid:length(callstack)
                caller = callstack[i]::InferenceState
                @assert caller.cycleid == callee.cycleid
                if !isempty(caller.tasks) || isdefined(nextstates[i+1-frame.frameid], :result) || !isempty(caller.ip)
                    no_active_ips_in_cycle = false
                    break
                end
            end
            if no_active_ips_in_cycle
                time_before = finish_cycle(interp, callstack, callee.cycleid, time_before)
            end
            takenext = length(callstack)
            nextstateid = takenext + 1 - frame.frameid
            if no_active_ips_in_cycle
                #@assert all(i -> !isdefined(nextstates[i], :result), nextstateid+1:length(nextstates))
                resize!(nextstates, nextstateid)
            else
                #@assert length(nextstates) == nextstateid
            end
            continue
        else
            # Continue to the next frame in this cycle
            takenext = takenext - 1
        end
        time_now = _time_ns()
        callee.time_self_ns += (time_now - time_before)
        time_before = time_now
    end
    #@assert all(nextresult -> !isdefined(nextresult, :result), nextstates)
    return is_inferred(frame)
end
