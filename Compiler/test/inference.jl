# This file is a part of Julia. License is MIT: https://julialang.org/license

module inference

using Test

include("setup_Compiler.jl")
include("irutils.jl")
include("newinterp.jl")

# tests for Compiler correctness and precision
using .Compiler: Conditional, ⊑
isdispatchelem(@nospecialize x) = !isa(x, Type) || Compiler.isdispatchelem(x)

using Random, Core.IR
using InteractiveUtils

f39082(x::Vararg{T}) where {T <: Number} = x[1]
let ast = only(code_typed(f39082, Tuple{Vararg{Rational}}))[1]
    @test ast.slottypes == Any[Const(f39082), Tuple{Vararg{Rational}}]
end
let ast = only(code_typed(f39082, Tuple{Rational, Vararg{Rational}}))[1]
    @test ast.slottypes == Any[Const(f39082), Tuple{Rational, Vararg{Rational}}]
end

# demonstrate some of the type-size limits
@test Compiler.limit_type_size(Ref{Complex{T} where T}, Ref, Ref, 100, 0) == Ref
@test Compiler.limit_type_size(Ref{Complex{T} where T}, Ref{Complex{T} where T}, Ref, 100, 0) == Ref{Complex{T} where T}

# Local-cache entries contain reusable source plus a proof, while executable targets
# remain exclusively in the global CodeInstance cache.
local_wrapper62338(x::Int) = x + 1
let
    precompile(local_wrapper62338, (Int,))
    interp = Compiler.NativeInterpreter(Base.get_world_counter())
    mi = Base.method_instance(local_wrapper62338, (Int,))
    ci = get(Compiler.code_cache(interp), mi, nothing)
    @test ci isa Core.CodeInstance

    pending = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
    pending.ci = ci
    push!(Compiler.get_inference_cache(interp), pending)
    @test get(Compiler.code_cache(interp), mi, nothing) === ci

    artifact = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
    artifact.result = Int
    artifact.exc_result = Any
    artifact.src = Compiler.retrieve_code_info(mi, Base.get_world_counter())
    artifact.ci = ci
    artifact.valid_worlds = Compiler.WorldRange(ci.min_world, Base.get_world_counter())
    proof = Compiler.LocalInferenceProof(artifact.valid_worlds, Core.svec())
    local_result = Compiler.LocalInferenceResult(artifact, proof, Base.get_world_counter())
    push!(Compiler.get_inference_cache(interp), local_result)
    got = Compiler.lookup_local_inference_result(interp, mi)
    @test got === local_result
    @test got.proof === proof
    @test got.result.ci === ci
    @test get(Compiler.code_cache(interp), mi, nothing) === ci
    @test_throws AssertionError push!(Compiler.get_inference_cache(interp), artifact)
end

# A nested inference session can publish a global CI while an outer SCC member is still
# in progress. No provisional CI that is later kept local may escape into a published
# caller, and every exact CI used by a published SCC edge must itself be published.
wrapper62338_bump() = 0
wrapper62338_a(x::Int) = x <= 0 ? wrapper62338_bump() : wrapper62338_req(x - 1)
wrapper62338_req(x::Int) = x <= 0 ? 1 : wrapper62338_v(x - 1) + 1
wrapper62338_v(x::Int) = x <= 0 ? 2 : wrapper62338_w(x - 1) + 2
wrapper62338_trigger(x::Int) = wrapper62338_v(x)
@generated function wrapper62338_gencache(x)
    precompile(wrapper62338_trigger, (Int,))
    return :(x)
end
wrapper62338_w(x::Int) = x <= 0 ? 3 : (r = wrapper62338_a(x - 1); wrapper62338_gencache(x); r + 3)
wrapper62338_root(x::Int) = wrapper62338_a(x) + wrapper62338_v(x)
wrapper62338_bump() = 1
let interp = Compiler.NativeInterpreter(Base.get_world_counter())
    @test code_typed(wrapper62338_root, (Int,); interp) isa Vector
    cycle_methods = (which(wrapper62338_a, (Int,)), which(wrapper62338_req, (Int,)),
        which(wrapper62338_v, (Int,)), which(wrapper62338_w, (Int,)))
    cache_entries = Compiler.get_inference_cache(interp).results
    local_cycle_entries = [
        entry for entry in cache_entries
        if entry isa Compiler.LocalInferenceResult && entry.result.linfo.def in cycle_methods
    ]
    local_cycle_results = map(entry -> entry.result, local_cycle_entries)
    @test !isempty(local_cycle_results)
    @test any(result -> result.replacement_ci !== nothing, local_cycle_results)
    @test all(result -> result.replacement_ci === nothing ||
                        isdefined(result.replacement_ci, :inferred), local_cycle_results)

    published = Core.CodeInstance[]
    for f in (wrapper62338_a, wrapper62338_req, wrapper62338_v, wrapper62338_w,
              wrapper62338_root)
        mi = Base.method_instance(f, (Int,))
        ci = get(Compiler.code_cache(interp), mi, nothing)
        if ci isa Core.CodeInstance
            push!(published, ci)
        end
        live_cis = Core.CodeInstance[]
        if isdefined(mi, :cache)
            cached_ci = mi.cache
            while cached_ci isa Core.CodeInstance
                if cached_ci.owner === Compiler.cache_owner(interp) &&
                        cached_ci.min_world <= interp.world <= cached_ci.max_world
                    push!(live_cis, cached_ci)
                end
                isdefined(cached_ci, :next) || break
                cached_ci = cached_ci.next
            end
        end
        @test length(live_cis) <= 1
    end
    @test !isempty(published)
    bump_method = which(wrapper62338_bump, ())
    @test all(local_cycle_entries) do entry
        edges = Compiler.materialize_inference_edges(entry.proof.edges)
        any(edges) do edge
            edge === bump_method ||
                (edge isa Core.MethodInstance && edge.def === bump_method) ||
                (edge isa Core.CodeInstance && edge.def.def === bump_method)
        end
    end
    for caller in published, edge in caller.edges
        if edge isa Core.CodeInstance
            @test !iszero(ccall(:jl_mi_cache_has_ci, Cint, (Any, Any), edge.def, edge))
        end
    end
    for result in local_cycle_results
        isdefined(result, :ci) || continue
        if iszero(ccall(:jl_mi_cache_has_ci, Cint, (Any, Any), result.linfo, result.ci))
            @test all(caller -> all(edge -> edge !== result.ci, caller.edges), published)
        end
    end
end

# A limited source may still return clean facts. Its scheduled consumer must retain the
# dependency proof even though the tombstoned source itself is not reusable.
module LimitedSrcTombstoneProof62338
    const FLAG = true
    callee() = FLAG ? 1 : 2
    bystander() = 3
    entry() = 1
end

# A deferred mutual-SCC edge may consume provisional facts even when the original
# recursion heuristic did not mark the call as an edge cycle. Preserve that as an
# independent invalidation requirement.
let
    interp = Compiler.NativeInterpreter(Base.get_world_counter())
    outer_mi = Base.method_instance(LimitedSrcTombstoneProof62338.entry, ())
    outer_result = Compiler.InferenceResult(outer_mi, Compiler.typeinf_lattice(interp))
    outer = Compiler.InferenceState(outer_result, Compiler.CACHE_MODE_LOCAL, interp)

    child_mi = Base.method_instance(LimitedSrcTombstoneProof62338.callee, ())
    child_result = Compiler.InferenceResult(child_mi, Compiler.typeinf_lattice(interp))
    child = Compiler.InferenceState(child_result, Compiler.CACHE_MODE_LOCAL, interp)
    Compiler.assign_parentchild!(child, outer)

    mresult = Compiler._schedule_edge_infer_task!(
        outer, child, child.result, child_mi.def, nothing, false, false, false)
    @test Compiler.doworkloop(interp, outer)
    @test isready(mresult)
    scheduled = mresult[]
    @test !scheduled.edgecycle
    @test scheduled.needs_mi_edge
end

let
    world = Base.get_world_counter()
    inf_params = Compiler.InferenceParams(; cache_owner=LimitedSrcTombstoneProof62338)
    interp = Compiler.NativeInterpreter(world; inf_params)
    binding = convert(Core.Binding, GlobalRef(LimitedSrcTombstoneProof62338, :FLAG))

    outer_mi = Base.method_instance(LimitedSrcTombstoneProof62338.entry, ())
    outer_result = Compiler.InferenceResult(outer_mi, Compiler.typeinf_lattice(interp))
    outer_result.ci = Compiler.engine_reserve(interp, outer_mi)
    outer = Compiler.InferenceState(outer_result, Compiler.CACHE_MODE_GLOBAL, interp)

    child_mi = Base.method_instance(LimitedSrcTombstoneProof62338.callee, ())
    child_result = Compiler.InferenceResult(child_mi, Compiler.typeinf_lattice(interp))
    child = Compiler.InferenceState(child_result, Compiler.CACHE_MODE_LOCAL, interp)
    Compiler.assign_parentchild!(child, outer)

    bystander_mi = Base.method_instance(LimitedSrcTombstoneProof62338.bystander, ())
    bystander_result = Compiler.InferenceResult(
        bystander_mi, Compiler.typeinf_lattice(interp))
    bystander = Compiler.InferenceState(
        bystander_result, Compiler.CACHE_MODE_GLOBAL, interp)
    Compiler.assign_parentchild!(bystander, child)

    # Model a clean return with a limited intermediate statement, then finalize it
    # through the ordinary tombstone path.
    empty!(child.ip)
    fill!(child.ssavaluetypes, Any)
    causes = Compiler.IdSet{Compiler.InferenceState}()
    push!(causes, outer)
    child.ssavaluetypes[1] = Compiler.LimitedAccuracy(Int, causes)
    child.bestguess = Core.Const(1)
    child.exc_bestguess = Union{}
    child.ipo_effects = Compiler.EFFECTS_TOTAL
    push!(child.edges, binding)
    Compiler.finishinfer!(child, interp, child.cycleid,
        IdDict{Core.MethodInstance,Core.CodeInstance}())

    @test child.result.tombstone
    @test child.ssavaluetypes[1] isa Compiler.LimitedAccuracy
    @test child.result.result === Core.Const(1)
    @test child.result.src === nothing

    # Model the direct, already-in-progress SCC edge. Unlike the deferred task
    # below, this path consumed the child's clean facts before its tombstone was
    # known and therefore needs proof propagation when the SCC is finalized.
    Compiler.add_cycle_backedge!(outer, child)
    cycle_worlds = child.valid_worlds
    Compiler.propagate_unpublished_cycle_proof!(
        child.callstack, 2, world, cycle_worlds)
    cycle_proofs = filter(edge -> edge isa Compiler.LocalInferenceProof, outer.edges)
    @test length(cycle_proofs) == 1
    @test any(edge -> edge === binding,
        Compiler.materialize_inference_edges(only(cycle_proofs).edges))
    @test !any(edge -> edge isa Compiler.LocalInferenceProof, bystander.edges)

    resize!(outer.callstack, 1)
    mresult = Compiler._schedule_edge_infer_task!(
        outer, child, child.result, child_mi.def, nothing, false, false, false)

    @test Compiler.typeinf(interp, outer)
    @test isready(mresult)
    @test mresult[].needs_mi_edge
    ci = outer.result.ci
    @test get(Compiler.code_cache(interp), outer_mi, nothing) === ci
    @test ci.rettype_const === 1
    @test any(edge -> edge === binding, ci.edges)
end

let
    interp = Compiler.NativeInterpreter(Base.get_world_counter())
    mi = Base.method_instance(LimitedSrcTombstoneProof62338.entry, ())
    frame = Compiler.InferenceState(
        Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp)), Compiler.CACHE_MODE_LOCAL, interp)
    out = mktemp() do path, io
        redirect_stdout(() -> Compiler.print_callstack(frame), io)
        close(io)
        read(path, String)
    end
    @test startswith(out, "=================== Callstack: ==================\n*[0] MethodInstance entry() from entry()")
    @test endswith(out, "================= End callstack ==================\n")
end

# Local constant inference keeps its dependency proof separate from the executable target.
module LocalProofConstpropCache
    const SINK = Ref{Any}()
    const VALUE = "v1"

    @noinline Base.@constprop :aggressive function readglobal(M::Module, s::Symbol)
        SINK[] = s
        return getglobal(M, s)
    end

    probe_twice() = (
        readglobal(LocalProofConstpropCache, :VALUE)::String,
        readglobal(LocalProofConstpropCache, :VALUE)::String,
    )
    probe_once() = readglobal(LocalProofConstpropCache, :VALUE)::String
end

let interp = Compiler.NativeInterpreter(Base.get_world_counter())
    mi = Base.method_instance(LocalProofConstpropCache.probe_twice, ())
    frame = Compiler.typeinf_frame(interp, mi, false)
    infos = [info for info in frame.stmt_info if info isa Compiler.MethodMatchInfo]
    @test length(infos) == 2

    results = [only(info.call_results) for info in infos]
    targets = [only(info.edges) for info in infos]
    callee_mi = Base.method_instance(LocalProofConstpropCache.readglobal, (Module, Symbol))
    cache_entries = Compiler.get_inference_cache(interp).results
    cached = [
        entry for entry in cache_entries
        if entry isa Compiler.LocalInferenceResult &&
           entry.result.linfo === callee_mi &&
           entry.result.overridden_by_const !== nothing
    ]
    @test length(cached) == 1
    @test cached[1] === results[1] === results[2]
    @test targets[1] === targets[2]
    @test targets[1] === get(Compiler.code_cache(interp), callee_mi, nothing)
    @test all(i -> Compiler.getedge(infos[i], 1) === targets[i], eachindex(infos))

    proofs = map(Compiler.inference_proof, results)
    binding = convert(Core.Binding, GlobalRef(LocalProofConstpropCache, :VALUE))
    @test all(proof -> proof isa Compiler.LocalInferenceProof, proofs)
    @test all(proofs) do proof
        edges = Compiler.materialize_inference_edges(proof.edges)
        any(edge -> edge === binding, edges)
    end
    callee_edges = [
        edge for edge in frame.edges
        if edge isa Core.CodeInstance && edge.def === callee_mi
    ]
    @test only(callee_edges) === targets[1]
end

let interp = Compiler.NativeInterpreter(Base.get_world_counter())
    callee_mi = Base.method_instance(LocalProofConstpropCache.readglobal, (Module, Symbol))
    caller_mi = Base.method_instance(LocalProofConstpropCache.probe_once, ())
    frame = Compiler.typeinf_frame(interp, caller_mi, true)
    src = frame.src
    invokes = [stmt for stmt in src.code if stmt isa Expr && stmt.head === :invoke]
    @test length(invokes) == 1
    target = only(invokes).args[1]
    @test target === get(Compiler.code_cache(interp), callee_mi, nothing)

    binding = convert(Core.Binding, GlobalRef(LocalProofConstpropCache, :VALUE))
    @test any(edge -> edge === binding, src.edges)
    callee_edges = [
        edge for edge in src.edges
        if edge isa Core.CodeInstance && edge.def === callee_mi
    ]
    @test only(callee_edges) === target
end

stmtinfo_edge_target(x::Int) = x
function stmtinfo_codeinstance(mi::Core.MethodInstance, owner,
                               edges::Core.SimpleVector=Core.svec())
    return Core.CodeInstance(mi, owner, Any, Any, nothing, nothing, zero(Int32),
        typemin(UInt), typemax(UInt), zero(UInt32), nothing, nothing, edges)
end

@testset "inference proof edge materialization" begin
    world = Base.get_world_counter()
    atype = Tuple{typeof(stmtinfo_edge_target),Int}
    match = only(Base._methods_by_ftype(atype, -1, world))
    mi = Compiler.specialize_method(match)
    interp = Compiler.NativeInterpreter(world)
    owner = Compiler.cache_owner(interp)
    ci1 = stmtinfo_codeinstance(mi, owner)
    ci2 = stmtinfo_codeinstance(mi, owner)
    @test_throws AssertionError Compiler.LocalInferenceProof(
        Compiler.WorldRange(world, world + 1), Core.svec())

    @testset "constprop cache worlds" begin
        lattice = Compiler.typeinf_lattice(interp)
        argtypes = Compiler.matching_cache_argtypes(lattice, mi)
        argtypes[2] = Compiler.Const(1)
        overridden = falses(length(argtypes))
        overridden[2] = true

        result = Compiler.InferenceResult(mi, copy(argtypes), overridden)
        result.result = Int
        result.valid_worlds = Compiler.WorldRange(UInt(1), UInt(3))
        proof = Compiler.LocalInferenceProof(result.valid_worlds, Core.svec())
        local_result = Compiler.LocalInferenceResult(result, proof, UInt(2))
        cache = Compiler.InferenceCache()
        push!(cache, local_result)
        @test Compiler.constprop_cache_lookup(
            lattice, mi, argtypes, cache, UInt(2)) === local_result
        @test Compiler.constprop_cache_lookup(
            lattice, mi, argtypes, cache, UInt(3)) === nothing

        tombstone = Compiler.InferenceResult(mi, copy(argtypes), overridden)
        tombstone.result = Int
        tombstone.tombstone = true
        tombstone.cache_world = UInt(2)
        tombstone.valid_worlds = Compiler.WorldRange(UInt(1), UInt(3))
        cache = Compiler.InferenceCache()
        push!(cache, tombstone)
        @test ismissing(Compiler.constprop_cache_lookup(
            lattice, mi, argtypes, cache, UInt(2)))
        @test Compiler.constprop_cache_lookup(
            lattice, mi, argtypes, cache, UInt(3)) === nothing
    end

    @testset "proof streams and paired edges" begin
        plain_edges = Core.svec(ci1, ci2)
        @test Compiler.materialize_inference_edges(plain_edges) === plain_edges

        edges = Any[]
        Compiler.add_inference_proof!(edges, ci1, ci1)
        @test isempty(edges)
        Compiler.add_inference_proof!(edges, ci2, ci1)
        @test edges == Any[match.method.sig, ci2]

        encoded = Core.svec(-1, atype, ci1, atype, mi)
        proof = Compiler.LocalInferenceProof(Compiler.WorldRange(UInt(1), UInt(2)), encoded)
        Compiler.add_inference_proof!(edges, proof, ci1)
        @test edges[end] === proof
        flat = Compiler.materialize_inference_edges(edges)
        @test length(flat) == 2 + length(encoded)
        @test all(i -> flat[i + 2] === encoded[i], eachindex(encoded))

        leaf = Compiler.LocalInferenceProof(Compiler.WorldRange(world), Core.svec(ci2))
        root = Compiler.LocalInferenceProof(Compiler.WorldRange(world), Core.svec(leaf, leaf))
        # adding a proof doesn't search the edges, as that would take quadratic time;
        # repeated proofs are only dropped once the edges are materialized
        internal_edges = Any[]
        Compiler.add_inference_proof!(internal_edges, root)
        Compiler.add_inference_proof!(internal_edges, root)
        @test internal_edges == Any[root, root]
        @test Compiler.materialize_inference_edges(internal_edges) == Core.svec(ci2)

        duplicate_leaf = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(ci2))
        duplicate_root = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(leaf, duplicate_leaf))
        @test Compiler.materialize_inference_edges(duplicate_root.edges) ==
            Core.svec(ci2)

        invoke_leaf1 = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(atype, ci1))
        invoke_leaf2 = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(atype, ci1))
        invoke_root = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(invoke_leaf1, invoke_leaf2))
        @test Compiler.materialize_inference_edges(invoke_root.edges) ==
            Core.svec(atype, ci1)

        # missing-method edges share a target, and are only redundant for equal signatures,
        # also when those have the same hash (as types containing a `Union` do)
        for T in (Int, Union{Int,Missing})
            missing_edges = [Core.svec(Tuple{typeof(stmtinfo_edge_target),T,Val{i}}, Core.methodtable)
                for i in 1:3]
            missing_leaves = [Compiler.LocalInferenceProof(Compiler.WorldRange(world), missing_edges[i])
                for i in (1, 2, 1, 3, 2)]
            @test Compiler.materialize_inference_edges(Core.svec(missing_leaves...)) ==
                Core.svec(missing_edges[1]..., missing_edges[2]..., missing_edges[3]...)
        end

        # a flattened identity edge is redundant with a dispatch edge to the same target
        identity_leaf = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(match.method.sig, ci1))
        @test Compiler.materialize_inference_edges(Core.svec(ci1, identity_leaf)) ==
            Core.svec(ci1)
        @test Compiler.materialize_inference_edges(Core.svec(identity_leaf, ci1)) ==
            Core.svec(ci1)
        # but a different CodeInstance of the same MethodInstance may carry another proof
        @test Compiler.materialize_inference_edges(Core.svec(ci2, identity_leaf)) ==
            Core.svec(ci2, match.method.sig, ci1)

        encoded_leaf = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(1, atype, ci1))
        standalone_leaf = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(ci1))
        encoded_root = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(encoded_leaf, standalone_leaf))
        @test Compiler.materialize_inference_edges(encoded_root.edges) ==
            Core.svec(1, atype, ci1)

        # a possibly-ambiguous group does not replace a later edge to the same target
        possibly_ambiguous_leaf = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(Core.PossiblyAmbiguous(), 1, atype, ci1))
        possibly_ambiguous_root = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world), Core.svec(possibly_ambiguous_leaf, standalone_leaf))
        @test Compiler.materialize_inference_edges(possibly_ambiguous_root.edges) ==
            Core.svec(Core.PossiblyAmbiguous(), 1, atype, ci1, ci1)

        regular_inf = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
        regular_inf.result = Int
        regular_inf.valid_worlds = Compiler.WorldRange(world - 2, world)
        regular_proof = Compiler.LocalInferenceProof(
            regular_inf.valid_worlds, Core.svec(ci2))
        regular_result = Compiler.LocalInferenceResult(regular_inf, regular_proof, world)
        frame_result = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
        frame = Compiler.InferenceState(frame_result, Compiler.CACHE_MODE_LOCAL, interp)
        push!(frame.edges, ci1)
        method_result = Compiler.MethodCallResult(
            Int, Any, Compiler.Effects(), ci1, false, false, regular_result)
        concrete_proof = Compiler.LocalInferenceProof(
            Compiler.WorldRange(world - 1, world), Core.svec(match.method))
        concrete_result = Compiler.ConcreteResult(
            ci1, Compiler.Effects(); proof=concrete_proof)
        concrete_call = Compiler.ConstCallResult(
            Int, Any, concrete_result, Compiler.Effects())
        composite = Compiler.const_prop_inference_proof(
            frame, method_result, concrete_call)
        @test composite.valid_worlds == Compiler.WorldRange(world - 1, world)
        @test Compiler.materialize_inference_edges(composite.edges) ==
            Core.svec(ci2, match.method, ci1)

        concrete = Compiler.ConcreteResult(ci1, Compiler.Effects(); proof)
        @test Compiler.inference_proof(concrete) === proof
        @test !isdefined(concrete, :result)
        concrete_with_value = Compiler.ConcreteResult(ci1, Compiler.Effects(), 1; proof)
        @test concrete_with_value.result === 1
    end

    @testset "lookup edges precede their proofs" begin
        results = Compiler.MethodLookupResult(Any[match],
            Compiler.WorldRange(typemin(UInt), typemax(UInt)), false)
        singleton = Compiler.MethodMatchInfo(results, Core.methodtable, atype, true)
        singleton.edges[1] = ci1
        singleton.call_results[1] = Compiler.ConcreteResult(ci2, Compiler.Effects())
        edges = Any[]
        Compiler.add_edges!(edges, singleton)
        @test edges == Any[ci1, match.method.sig, ci2]

        singleton.call_results[1] = Compiler.ConcreteResult(ci1, Compiler.Effects())
        empty!(edges)
        Compiler.add_edges!(edges, singleton)
        @test edges == Any[ci1]

        flat_stream = Core.svec(1, atype, ci2)
        flat = Compiler.LocalInferenceProof(Compiler.WorldRange(world), flat_stream)
        singleton.call_results[1] = Compiler.ConcreteResult(ci1, Compiler.Effects(); proof=flat)
        empty!(edges)
        Compiler.add_edges!(edges, singleton)
        @test edges == Any[ci1, flat]
        materialized = Compiler.materialize_inference_edges(edges)
        @test materialized[1] === ci1
        @test all(i -> materialized[i + 1] === flat_stream[i], eachindex(flat_stream))

        invoke = Compiler.InvokeCallInfo(ci1, match,
            Compiler.ConcreteResult(ci2, Compiler.Effects()), atype)
        empty!(edges)
        Compiler.add_edges!(edges, invoke)
        @test edges == Any[atype, ci1, match.method.sig, ci2]

        local_inf = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
        local_inf.result = Int
        local_inf.valid_worlds = Compiler.WorldRange(world)
        local_proof = Compiler.LocalInferenceProof(local_inf.valid_worlds, Core.svec())
        local_result = Compiler.LocalInferenceResult(local_inf, local_proof, world)

        multi_results = Compiler.MethodLookupResult(
            Any[match, match], Compiler.WorldRange(), false)
        multi = Compiler.MethodMatchInfo(multi_results, Core.methodtable, atype, true)
        multi.call_results[1] = local_result
        empty!(edges)
        Compiler.add_edges!(edges, multi)
        @test edges[3] === mi
        has_mi_backedge = false
        flat_edges = Compiler.materialize_inference_edges(edges)
        for (_, edge) in Compiler.ForwardToBackedgeIterator(flat_edges)
            has_mi_backedge |= edge === mi
        end
        @test has_mi_backedge

        multi.call_results[1] = nothing
        multi.needs_mi_edges[1] = true
        empty!(edges)
        Compiler.add_edges!(edges, multi)
        @test edges[3] === mi
        flat_edges = Compiler.materialize_inference_edges(edges)
        @test any(Compiler.ForwardToBackedgeIterator(flat_edges)) do (_, edge)
            edge === mi
        end
        multi.needs_mi_edges[1] = false

        # Each CallInfo type implements the targetless-facts upgrade separately;
        # cover both triggers (attached result, needs-mi-edge bit) per type, and
        # every result representation (local, targetless concrete) at least once.
        targetless_concrete = Compiler.ConcreteResult(
            nothing, Compiler.Effects(); proof=local_proof)

        invoke_concrete = Compiler.InvokeCallInfo(
            nothing, match, targetless_concrete, atype)
        empty!(edges)
        Compiler.add_edges!(edges, invoke_concrete)
        @test edges[2] === mi
        flat_edges = Compiler.materialize_inference_edges(edges)
        @test any(Compiler.ForwardToBackedgeIterator(flat_edges)) do (_, edge)
            edge === mi
        end

        invoke_provisional = Compiler.InvokeCallInfo(
            nothing, match, nothing, atype, true)
        empty!(edges)
        Compiler.add_edges!(edges, invoke_provisional)
        @test edges[2] === mi

        opaque_local = Compiler.OpaqueClosureCallInfo(nothing, match, local_result)
        empty!(edges)
        Compiler.add_edges!(edges, opaque_local)
        @test first(edges) === mi

        opaque_provisional = Compiler.OpaqueClosureCallInfo(
            nothing, match, nothing, true)
        empty!(edges)
        Compiler.add_edges!(edges, opaque_provisional)
        @test first(edges) === mi
    end

    @testset "lookup identity and edge access" begin
        results = Compiler.MethodLookupResult(Any[match], Compiler.WorldRange(), false)
        info1 = Compiler.MethodMatchInfo(results, Core.methodtable, atype, false)
        info1.edges[1] = ci1
        info2 = Compiler.MethodMatchInfo(results, Core.methodtable, atype, false)
        info2.edges[1] = ci2

        edges = Any[]
        Compiler.add_edges!(edges, info1)
        Compiler.add_edges!(edges, info1)
        @test count(edge -> edge isa Int, edges) == 1
        Compiler.add_edges!(edges, info2)
        @test count(edge -> edge isa Int, edges) == 2
        starts = findall(edge -> edge isa Int, edges)
        @test edges[starts[1] + 2] === ci1
        @test edges[starts[2] + 2] === ci2

        # Cross the scan limit, then repeat lookups on both sides of it.
        result = Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp))
        frame = Compiler.InferenceState(result, Compiler.CACHE_MODE_LOCAL, interp)
        misses = Compiler.MethodLookupResult(Any[], Compiler.WorldRange(), false)
        infos = [Compiler.MethodMatchInfo(misses, Core.methodtable,
            Tuple{typeof(stmtinfo_edge_target),Val{i}}, false) for i in 1:32]
        append!(frame.stmt_info, infos)
        push!(frame.stmt_info, first(infos), last(infos), info1, info1, info2)
        expected = copy(frame.edges)
        for info in frame.stmt_info
            Compiler.add_edges!(expected, info)
        end
        Compiler.compute_edges!(frame)
        @test frame.edges == expected

        @test Compiler.getedge(info1, 1) === ci1
        split = Compiler.UnionSplitInfo([info1, info2])
        @test Compiler.getedge(split, 1) === ci1
        @test Compiler.getedge(split, 2) === ci2
        @test Compiler.getedge(Compiler.InvokeCallInfo(ci1, match, nothing, atype), 1) === ci1
        @test Compiler.getedge(Compiler.OpaqueClosureCallInfo(ci2, match, nothing), 1) === ci2
        @test Compiler.getedge(Compiler.VirtualMethodMatchInfo(split), 2) === ci2
    end

    @testset "possibly-ambiguous edges" begin
        pa = Core.PossiblyAmbiguous()
        edges = Any[]
        Compiler.add_one_edge!(edges, mi, true)
        Compiler.add_one_edge!(edges, mi, true)
        @test edges == Any[pa, mi]
        # an edge that is not possibly ambiguous takes over the record
        Compiler.add_one_edge!(edges, mi)
        @test edges == Any[mi]
        Compiler.add_one_edge!(edges, mi, true)
        @test edges == Any[mi]

        edges = Any[pa, mi]
        Compiler.add_one_edge!(edges, ci1, true)
        @test edges == Any[pa, ci1]
        Compiler.add_one_edge!(edges, ci1)
        @test edges == Any[ci1]

        # an inlined call is not possibly ambiguous
        edges = Any[pa, mi]
        Compiler.add_inlining_edge!(edges, mi)
        @test edges == Any[mi]
        edges = Any[pa, mi]
        Compiler.add_inlining_edge!(edges, ci1)
        @test edges == Any[ci1]

        # the same rule holds when inference proofs are flattened
        proof(edges...) = Compiler.LocalInferenceProof(Compiler.WorldRange(world), Core.svec(edges...))
        flatten(proofs...) = Compiler.materialize_inference_edges(Core.svec(proofs...))
        @test flatten(proof(pa, ci1), proof(ci1)) == Core.svec(ci1)
        @test flatten(proof(ci1), proof(pa, ci1)) == Core.svec(ci1)
        @test flatten(proof(pa, ci1), proof(pa, ci1)) == Core.svec(pa, ci1)
        @test flatten(proof(pa, ci1), proof(1, atype, ci1)) == Core.svec(ci1, 1, atype, ci1)
        @test flatten(proof(1, atype, ci1), proof(pa, ci1)) == Core.svec(1, atype, ci1)
    end

    @testset "encoded groups are immutable units" begin
        encoded = Any[1, atype, mi]
        Compiler.add_one_edge!(encoded, ci1)
        Compiler.add_one_edge!(encoded, ci2)
        Compiler.add_one_edge!(encoded, ci1)
        @test encoded == Any[1, atype, mi, ci1, ci2]

        invoke_edges = Any[1, atype, mi]
        Compiler.add_invoke_edge!(invoke_edges, atype, ci1)
        Compiler.add_invoke_edge!(invoke_edges, atype, ci2)
        Compiler.add_invoke_edge!(invoke_edges, atype, ci1)
        @test invoke_edges == Any[1, atype, mi, atype, ci1, atype, ci2]

        inline_edges = Any[1, atype, mi]
        Compiler.add_inlining_edge!(inline_edges, ci1)
        Compiler.add_inlining_edge!(inline_edges, ci2)
        Compiler.add_inlining_edge!(inline_edges, ci1)
        @test inline_edges[3] === mi
        @test inline_edges[5] === ci1
        @test inline_edges[7] === ci2

        upgraded = Any[mi]
        Compiler.add_one_edge!(upgraded, ci1)
        @test only(upgraded) === ci1
        invoke_upgraded = Any[atype, mi]
        Compiler.add_invoke_edge!(invoke_upgraded, atype, ci1)
        @test invoke_upgraded[2] === ci1
        inline_upgraded = Any[match.method]
        Compiler.add_inlining_edge!(inline_upgraded, ci1)
        @test only(inline_upgraded) === ci1
    end
end

let comparison = Tuple{X, X} where X<:Tuple
    sig = Tuple{X, X} where X<:comparison
    ref = Tuple{X, X} where X
    @test Compiler.limit_type_size(sig, comparison, comparison, 100, 100) == Tuple{Tuple, Tuple}
    @test Compiler.limit_type_size(sig, ref, comparison, 100, 100) == Tuple{Any, Any}
    @test Compiler.limit_type_size(Tuple{sig}, Tuple{ref}, comparison, 100, 100) == Tuple{Tuple{Any, Any}}
    @test Compiler.limit_type_size(ref, sig, Union{}, 100, 100) == ref
end

let ref = Tuple{T, Val{T}} where T<:Val
    sig = Tuple{T, Val{T}} where T<:(Val{T} where T<:Val)
    @test Compiler.limit_type_size(sig, ref, Union{}, 100, 100) == Tuple{Val, Val}
    @test Compiler.limit_type_size(ref, sig, Union{}, 100, 100) == ref
end
let ref = Tuple{T, Val{T}} where T<:(Val{T} where T<:(Val{T} where T<:(Val{T} where T<:Val)))
    sig = Tuple{T, Val{T}} where T<:(Val{T} where T<:(Val{T} where T<:(Val{T} where T<:(Val{T} where T<:Val))))
    @test Compiler.limit_type_size(sig, ref, Union{}, 100, 100) == Tuple{Val, Val}
    @test Compiler.limit_type_size(ref, sig, Union{}, 100, 100) == ref
end

let t = Tuple{Ref{T},T,T} where T, c = Tuple{Ref, T, T} where T # #36407
    @test t <: Compiler.limit_type_size(t, c, Union{}, 1, 100)
end

# no tuple field can have the upper bound of this variable as its type
@test Compiler.limit_type_size(Tuple{T} where T<:Union{}, Tuple{Int}, Union{}, 1, 100) === Tuple{Any}

# obtain Vararg with 2 undefined fields
let va = Base.typeintersect_env(Tuple{Tuple}, Tuple{Tuple{Vararg{Any, N}}} where N)[2][1]
    @test Compiler.__limit_type_size(Tuple, va, Core.svec(va, Union{}), 2, 2) === Tuple
end

mutable struct TS14009{T}; end
let A = TS14009{TS14009{TS14009{TS14009{TS14009{T}}}}} where {T},
    B = Base.rewrap_unionall(TS14009{Base.unwrap_unionall(A)}, A)

    @test Compiler.Compiler.limit_type_size(B, A, A, 2, 2) == TS14009
end

# issue #42835
@test !Compiler.type_more_complex(Int, Any, Core.svec(), 1, 1, 1)
@test !Compiler.type_more_complex(Int, Type{Int}, Core.svec(), 1, 1, 1)
@test !Compiler.type_more_complex(Type{Int}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Int}}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.limit_type_size(Type{Int}, Any, Union{}, 0, 0) == Type{Int}
@test  Compiler.type_more_complex(Type{Type{Int}}, Type{Int}, Core.svec(Type{Int}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Int}}, Int, Core.svec(Type{Int}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Int}}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Type{Int}}}, Type{Type{Int}}, Core.svec(Type{Type{Int}}), 1, 1, 1)

@test  Compiler.type_more_complex(ComplexF32, Any, Core.svec(), 1, 1, 1)
@test !Compiler.type_more_complex(ComplexF32, Any, Core.svec(Type{ComplexF32}), 1, 1, 1)
@test  Compiler.type_more_complex(ComplexF32, Type{ComplexF32}, Core.svec(), 1, 1, 1)
@test !Compiler.type_more_complex(Type{ComplexF32}, Any, Core.svec(Type{Type{ComplexF32}}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{ComplexF32}, Type{Type{ComplexF32}}, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{ComplexF32}, ComplexF32, Core.svec(), 1, 1, 1)
@test  Compiler.limit_type_size(Type{ComplexF32}, ComplexF32, Union{}, 1, 1) == Type{<:Complex}
@test  Compiler.type_more_complex(Type{ComplexF32}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{ComplexF32}}, Type{ComplexF32}, Core.svec(Type{ComplexF32}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{ComplexF32}}, ComplexF32, Core.svec(ComplexF32), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Type{ComplexF32}}}, Type{Type{ComplexF32}}, Core.svec(Type{ComplexF32}), 1, 1, 1)

# n.b. Type{Type{Union{}} === Type{Core.TypeofBottom}
@test !Compiler.type_more_complex(Type{Union{}}, Any, Core.svec(), 1, 1, 1)
@test !Compiler.type_more_complex(Type{Type{Union{}}}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Type{Union{}}}}, Any, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Type{Union{}}}}, Type{Type{Union{}}}, Core.svec(Type{Type{Union{}}}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Type{Type{Union{}}}}}, Type{Type{Type{Union{}}}}, Core.svec(Type{Type{Type{Union{}}}}), 1, 1, 1)

@test !Compiler.type_more_complex(Type{1}, Type{2}, Core.svec(), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Union{Float32,Float64}}, Union{Float32,Float64}, Core.svec(Union{Float32,Float64}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Union{Float32,Float64}}}, Union{Float32,Float64}, Core.svec(Union{Float32,Float64}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{Type{Union{Float32,Float64}}}, Type{Union{Float32,Float64}}, Core.svec(Type{Union{Float32,Float64}}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{<:Union{Float32,Float64}}, Type{Union{Float32,Float64}}, Core.svec(Union{Float32,Float64}), 1, 1, 1)
@test  Compiler.type_more_complex(Type{<:Union{Float32,Float64}}, Any, Core.svec(Union{Float32,Float64}), 1, 1, 1)

# issue #49287
@test !Compiler.type_more_complex(Tuple{Vararg{Tuple{}}}, Tuple{Vararg{Tuple}}, Core.svec(), 0, 0, 0)
@test  Compiler.type_more_complex(Tuple{Vararg{Tuple}}, Tuple{Vararg{Tuple{}}}, Core.svec(), 0, 0, 0)

# issue #59918: the parameters of a `Tuple` type can be values
let c = Tuple{Ref{Int}, 2}
    for (t, r) in (Tuple{Ref{Ref{Int}}, 2} => Tuple{Ref, 2},
                   Tuple{Ref{Ref{Int}}, 1} => Tuple{Ref, 1}, # smaller integers are not more complex
                   Tuple{Ref{Ref{Int}}, 3} => Tuple{Ref, Any},
                   Tuple{Ref{Ref{Int}}, :a} => Tuple{Ref, Any},
                   Tuple{Ref{Ref{Int}}, Complex{Int}} => Tuple{Ref, Complex},
                   Tuple{Ref{Ref{Int}}, Vararg{3}} => Tuple{Ref, Vararg{Any}},
                   Tuple{Ref{Ref{Int}}, 2, 2} => Tuple{Ref, Vararg{Any}})
        @test t <: r
        @test Compiler.limit_type_size(t, c, Union{}, 100, 0) == r
        @test Compiler.limit_type_size(Type{t}, Type{c}, Union{}, 100, 0) == Type{<:r}
    end
    @test Compiler.limit_type_size(Tuple{Ref{Ref{Int}}, 2}, Tuple{Ref{Int}, n} where n, Union{}, 100, 0) == Tuple{Ref, Any}
end
f59918(::Type{Tuple{T, n}}, k) where {T, n} = k == 0 ? T : f59918(Tuple{Vector{T}, n}, k - 1)
@test Type{Vector{Vector{Int}}} <: Base.infer_return_type(k -> f59918(Tuple{Int, 0}, k), (Int,)) <: Type
g59918(::Type{Tuple{T, n}}, k) where {T, n} = k == 0 ? n : g59918(Tuple{Vector{T}, n + 1}, k - 1)
@test Base.infer_return_type(k -> g59918(Tuple{Int, 1}, k), (Int,)) == Any
h59918(::Type{T}, k) where {T} = k == 0 ? T :
    h59918(Tuple{T, Tuple{Int, 1}, Tuple{Int, 2}, Tuple{Int, 3}, Tuple{Vector{Int}, 4}}, k - 1)
@test Base.infer_return_type(k -> h59918(Tuple{Int}, k), (Int,)) <: Type

# issue #51694
@test Compiler.type_more_complex(
       Base.Generator{Base.Iterators.Flatten{Vector{Bool}}, typeof(identity)},
       Base.Generator{Vector{Bool}, typeof(identity)},
       Core.svec(), 0, 0, 0)
@test Compiler.type_more_complex(
       Base.Generator{Base.Iterators.Flatten{Base.Generator{Vector{Bool}, typeof(identity)}}, typeof(identity)},
       Base.Generator{Vector{Bool}, typeof(identity)},
       Core.svec(), 0, 0, 0)

let # 40336
    t = Type{Type{Type{Int}}}
    c = Type{Type{Int}}
    r = Compiler.limit_type_size(t, c, c, 100, 100)
    @test t !== r && t <: r
end

@test Compiler.limit_type_size(Type{Type{Type{Int}}}, Type, Union{}, 0, 0) == Type{<:Type}
@test Compiler.limit_type_size(Type{Type{Int}}, Type, Union{}, 0, 0) == Type{<:Type}
@test Compiler.limit_type_size(Type{Int}, Type, Union{}, 0, 0) == Type{Int}
@test Compiler.limit_type_size(Type{<:Int}, Type, Union{}, 0, 0) == Type{<:Int}
@test Compiler.limit_type_size(Type{ComplexF32}, ComplexF32, Union{}, 0, 0) == Type{<:Complex} # added nesting
@test Compiler.limit_type_size(Type{ComplexF32}, Type{ComplexF64}, Union{}, 0, 0) == Type{ComplexF32} # base matches
@test Compiler.limit_type_size(Type{ComplexF32}, Type, Union{}, 0, 0) == Type{<:Complex}
@test_broken  Compiler.limit_type_size(Type{<:ComplexF64}, Type, Union{}, 0, 0) == Type{<:Complex}
@test Compiler.limit_type_size(Type{<:ComplexF64}, Type, Union{}, 0, 0) == Type #50692
@test Compiler.limit_type_size(Type{Union{ComplexF32,ComplexF64}}, Type, Union{}, 0, 0) == Type
@test_broken Compiler.limit_type_size(Type{Union{ComplexF32,ComplexF64}}, Type, Union{}, 0, 0) == Type{<:Complex} #50692
@test Compiler.limit_type_size(Type{Union{Float32,Float64}}, Type, Union{}, 0, 0) == Type
@test Compiler.limit_type_size(Type{Union{Int,Type{Int}}}, Type{Type{Int}}, Union{}, 0, 0) == Type
@test Compiler.limit_type_size(Type{Union{Int,Type{Int}}}, Union{Type{Int},Type{Type{Int}}}, Union{}, 0, 0) == Type
@test Compiler.limit_type_size(Type{Union{Int,Type{Int}}}, Type{Union{Type{Int},Type{Type{Int}}}}, Union{}, 0, 0) == Type{Union{Int, Type{Int}}}
@test Compiler.limit_type_size(Type{Union{Int,Type{Int}}}, Type{Type{Int}}, Union{}, 0, 0) == Type
@test Compiler.limit_type_size(Type{Any}, Union{}, Union{}, 0, 0) ==
      Compiler.limit_type_size(Type{Any}, Any, Union{}, 0, 0) ==
      Compiler.limit_type_size(Type{Any}, Type, Union{}, 0, 0) ==
      Type{Any}

# issue #43296
struct C43296{t,I} end
r43296(b) = r43296(typeof(b))
r43296(::Type) = nothing
r43296(::Nothing) = nonexistent
r43296(::Type{C43296{c,d}}) where {c,d} = f43296(r43296(c), e)
f43296(::Nothing, :) = nothing
f43296(g, :) = h
k43296(b, j, :) = l
k43296(b, j, ::Nothing) = b
i43296(b, j) = k43296(b, j, r43296(j))
@test only(Base.return_types(i43296, (Int, C43296{C43296{C43296{Val, Tuple}}}))) <: Int
@test only(Base.return_types(i43296, (Int, C43296{C43296{C43296{Val, <:Tuple}}}))) <: Int

abstract type e43296{a, j} <: AbstractArray{a, j} end
abstract type b43296{a, j, c, d} <: e43296{a, j} end
struct h43296{a, j, f, d, i} <: b43296{a, j, f, d} end
Base.ndims(::Type{f}) where {f<:e43296} = ndims(supertype(f))
Base.ndims(g::e43296) = ndims(typeof(g))
@test only(Base.return_types(ndims, (h43296{Any, 0, Any, Int, Any},))) == Int

@test Compiler.unionlen(Union{}) == 1
@test Compiler.unionlen(Int8) == 1
@test Compiler.unionlen(Union{Int8, Int16}) == 2
@test Compiler.unionlen(Union{Int8, Int16, Int32, Int64}) == 4
@test Compiler.unionlen(Tuple{Union{Int8, Int16, Int32, Int64}}) == 1
@test Compiler.unionlen(Union{Int8, Int16, Int32, T} where T) == 1

@test Compiler.unioncomplexity(Union{}) == 0
@test Compiler.unioncomplexity(Int8) == 0
@test Compiler.unioncomplexity(Val{Union{Int8, Int16, Int32, Int64}}) == 0
@test Compiler.unioncomplexity(Union{Int8, Int16}) == 1
@test Compiler.unioncomplexity(Union{Int8, Int16, Int32, Int64}) == 3
@test Compiler.unioncomplexity(Tuple{Union{Int8, Int16, Int32, Int64}}) == 3
@test Compiler.unioncomplexity(Union{Int8, Int16, Int32, T} where T) == 3
@test Compiler.unioncomplexity(Tuple{Val{T}, Union{Int8, Int16}, Int8} where T<:Union{Int8, Int16, Int32, Int64}) == 3
@test Compiler.unioncomplexity(Tuple{Vararg{Tuple{Union{Int8, Int16}}}}) == 2
@test Compiler.unioncomplexity(Tuple{Vararg{Symbol}}) == 1
@test Compiler.unioncomplexity(Tuple{Vararg{Union{Symbol, Tuple{Vararg{Symbol}}}}}) == 3
@test Compiler.unioncomplexity(Tuple{Vararg{Union{Symbol, Tuple{Vararg{Union{Symbol, Tuple{Vararg{Symbol}}}}}}}}) == 5
@test Compiler.unioncomplexity(Tuple{Vararg{Union{Symbol, Tuple{Vararg{Union{Symbol, Tuple{Vararg{Union{Symbol, Tuple{Vararg{Symbol}}}}}}}}}}}) == 7


# PR 22120
function tuplemerge_test(a, b, r, commutative=true)
    @test r == Compiler.tuplemerge(a, b)
    @test r == Compiler.tuplemerge(b, a) broken=!commutative
end
tuplemerge_test(Tuple{Int}, Tuple{String}, Tuple{Union{Int, String}})
tuplemerge_test(Tuple{Int}, Tuple{String, String}, Tuple)
tuplemerge_test(Tuple{Vararg{Int}}, Tuple{String}, Tuple)
tuplemerge_test(Tuple{Int}, Tuple{Int, Int},
    Tuple{Vararg{Int}})
tuplemerge_test(Tuple{Integer}, Tuple{Int, Int},
    Tuple{Vararg{Integer}})
tuplemerge_test(Tuple{}, Tuple{Int, Int},
    Tuple{Vararg{Int}})
tuplemerge_test(Tuple{}, Tuple{Complex},
    Tuple{Vararg{Complex}})
tuplemerge_test(Tuple{ComplexF32}, Tuple{ComplexF32, ComplexF64},
    Tuple{Vararg{Complex}})
tuplemerge_test(Tuple{Vararg{ComplexF32}}, Tuple{Vararg{ComplexF64}},
    Tuple{Vararg{Complex}})
tuplemerge_test(Tuple{}, Tuple{ComplexF32, Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Union{ComplexF32, ComplexF64}}})
tuplemerge_test(Tuple{ComplexF32}, Tuple{ComplexF32, Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Union{ComplexF32, ComplexF64}}})
tuplemerge_test(Tuple{ComplexF32, ComplexF32, ComplexF32}, Tuple{ComplexF32, Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Union{ComplexF32, ComplexF64}}})
tuplemerge_test(Tuple{}, Tuple{Union{ComplexF64, ComplexF32}, Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Union{ComplexF32, ComplexF64}}})
tuplemerge_test(Tuple{ComplexF64, ComplexF64, ComplexF32}, Tuple{Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Complex}}, false)
tuplemerge_test(Tuple{}, Tuple{Complex, Vararg{Union{ComplexF32, ComplexF64}}},
    Tuple{Vararg{Complex}})
tuplemerge_test(Tuple{Int, 1}, Tuple{String, 2}, Tuple{Union{Int, String}, Any}) # issue #59918
tuplemerge_test(Tuple{Int, 1}, Tuple{Int}, Tuple)
@test Compiler.tmerge(Tuple{}, Union{Nothing, Tuple{ComplexF32, ComplexF32}}) ==
    Union{Nothing, Tuple{}, Tuple{ComplexF32, ComplexF32}}
@test Compiler.tmerge(Tuple{}, Union{Nothing, Tuple{ComplexF32}, Tuple{ComplexF32, ComplexF32}}) ==
    Union{Nothing, Tuple{Vararg{ComplexF32}}}
@test Compiler.tmerge(Union{Nothing, Tuple{ComplexF32}}, Union{Nothing, Tuple{ComplexF32, ComplexF32}}) ==
    Union{Nothing, Tuple{ComplexF32}, Tuple{ComplexF32, ComplexF32}}
@test Compiler.tmerge(Union{Nothing, Tuple{}, Tuple{ComplexF32}}, Union{Nothing, Tuple{ComplexF32, ComplexF32}}) ==
    Union{Nothing, Tuple{Vararg{ComplexF32}}}
@test Compiler.tmerge(Vector{Int}, Compiler.tmerge(Vector{String}, Vector{Bool})) ==
    Union{Vector{Bool}, Vector{Int}, Vector{String}}
@test Compiler.tmerge(Vector{Int}, Compiler.tmerge(Vector{String}, Union{Vector{Bool}, Vector{Symbol}})) == Vector
@test Compiler.tmerge(Base.BitIntegerType, Union{}) === Base.BitIntegerType
@test Compiler.tmerge(Union{}, Base.BitIntegerType) === Base.BitIntegerType
@test Compiler.tmerge(Compiler.fallback_ipo_lattice, Compiler.InterConditional(1, Int, Union{}), Compiler.InterConditional(2, String, Union{})) === Compiler.Const(true)
# test issue behind https://github.com/JuliaLang/julia/issues/50458
@test Compiler.tmerge(Nothing, Tuple{Base.BitInteger, Int}) == Union{Nothing, Tuple{Base.BitInteger, Int}}
@test Compiler.tmerge(Union{Nothing, Tuple{Int, Int}}, Tuple{Base.BitInteger, Int}) == Union{Nothing, Tuple{Any, Int}}
@test Compiler.tmerge(Nothing, Tuple{Union{Char, String, SubString{String}, Symbol}, Int}) == Union{Nothing, Tuple{Union{Char, String, SubString{String}, Symbol}, Int}}
@test Compiler.tmerge(Union{Nothing, Tuple{Char, Int}}, Tuple{Union{Char, String, SubString{String}, Symbol}, Int}) == Union{Nothing, Tuple{Union{Char, String, SubString{String}, Symbol}, Int}}
@test Compiler.tmerge(Nothing, Tuple{Integer, Int}) == Union{Nothing, Tuple{Integer, Int}}
@test Compiler.tmerge(Union{Nothing, Tuple{Int, Int}}, Tuple{Integer, Int}) == Union{Nothing, Tuple{Integer, Int}}
@test Compiler.tmerge(Union{Nothing, Int, AbstractVector{Int}}, Vector) == Union{Nothing, Int, AbstractVector}
@test Compiler.tmerge(Union{Nothing, Int, AbstractVector{Int}}, Matrix) == Union{Nothing, Int, AbstractArray}
@test Compiler.tmerge(Union{Nothing, Int, AbstractVector{Int}}, Matrix{Int}) == Union{Nothing, Int, AbstractArray{Int}}
@test Compiler.tmerge(Union{Nothing, Int, AbstractVector{Int}}, Array) == Union{Nothing, Int, AbstractArray}
@test Compiler.tmerge(Union{Nothing, Int, AbstractArray{Int}}, Vector) == Union{Nothing, Int, AbstractArray}
@test Compiler.tmerge(Union{Nothing, Int, AbstractVector}, Matrix{Int}) == Union{Nothing, Int, AbstractArray}
@test Compiler.tmerge(Union{Nothing, AbstractFloat}, Integer) == Union{Nothing, AbstractFloat, Integer}
@test Compiler.tmerge(AbstractVector, AbstractMatrix) == Union{AbstractVector, AbstractMatrix}
@test Compiler.tmerge(Union{AbstractVector, Nothing}, AbstractMatrix) == Union{Nothing, AbstractVector, AbstractMatrix}
@test Compiler.tmerge(Union{AbstractVector, Int}, AbstractMatrix) == Union{Int, AbstractVector, AbstractMatrix}
@test Compiler.tmerge(Union{AbstractVector, Integer}, AbstractMatrix) == Union{Integer, AbstractArray}
@test Compiler.tmerge(Union{AbstractVector, Nothing, Int}, AbstractMatrix) == Union{Nothing, Int, AbstractArray}

# issue #44425: more types than fit in a `Union` are merged to their kinds, not to `Any`
let tmerges(ts...) = foldl(Compiler.tmerge, ts),
    Const = Compiler.Const
    @test tmerges(Const(Int), Const(Signed), Const(Integer), Const(Real)) == DataType
    @test tmerges(Const(Int), Const(Signed), Const(Integer), Nothing) == Union{Nothing, DataType}
    @test tmerges(Const(Int), Const(Vector), Const(Matrix), Const(Array)) == Union{DataType, UnionAll}
    @test tmerges(Const(Int), Const(Vector), Const(Type{Int}), Nothing) == Union{Nothing, DataType, UnionAll, TypeEq}
    @test tmerges(Type{Int}, Type{Signed}, Type{Integer}, Type{Real}) == Type
    @test tmerges(Type{<:Integer}, Type{<:AbstractString}, Const(Vector), Const(Matrix)) == Type
    # a single type is kept if other elements can be merged
    @test tmerges(Const(Int), Vector{Int}, Vector{Float64}, Vector{String}) == Union{Core.TypeEgal{Int}, Vector}
end
function nonnumber_supertype_name44425()
    x = Int
    while x <: Number
        x = supertype(x)::DataType
    end
    return x.name
end
@test Base.infer_return_type(nonnumber_supertype_name44425, ()) == Core.TypeName
@test nonnumber_supertype_name44425() === Any.name

# test that recursively more complicated types don't widen all the way to Any when there is a useful valid type upper bound
# Specifically test with base types of a trivial type, a simple union, a complicated union, and a tuple.
for T in (Nothing, Base.BitInteger, Union{Int, Int32, Int16, Int8}, Tuple{Int, Int})
    Ta, Tb = T, T
    for i in 1:10
        Ta = Union{Tuple{Ta}, Nothing}
        Tb = Compiler.tmerge(Tuple{Tb}, Nothing)
        @test Ta <: Tb <: Union{Nothing, Tuple}
    end
end

struct SomethingBits
    x::Base.BitIntegerType
end
@test Base.return_types(getproperty, (SomethingBits, Symbol)) == Any[Base.BitIntegerType]


# issue 9770
@noinline x9770() = false
function f9770(x)
    return if x9770()
        g9770(:a, :foo)
    else
        x
    end
end
function g9770(x,y)
   return if isa(y, Symbol)
       f9770(x)
   else
       g9770(:a, :foo)
   end
end
@test g9770(:a, "c") === :a
@test g9770(:b, :c) === :b


# issue #1628
mutable struct I1628{X}
    x::X
end
let
    # here the potential problem is that the run-time value of static
    # parameter X in the I1628 constructor is (DataType,DataType),
    # but type inference will track it more accurately as
    # (Type{Integer}, Type{Int}).
    f1628() = I1628((Integer,Int))
    @test isa(f1628(), I1628{Tuple{DataType,DataType}})
end

let
    fT(x::T) where {T} = T
    @test fT(Any) === DataType
    @test fT(Int) === DataType
    @test fT(Type{Any}) === Core.TypeEq
    @test fT(Type{Int}) === Core.TypeEq

    ff(x::Type{T}) where {T} = T
    @test ff(Type{Any}) === Type{Any}
    @test ff(Type{Int}) === Type{Int}
    @test ff(Any) === Any
    @test ff(Int) === Int
end


# issue #3182
f3182(::Type{T}) where {T} = 0
f3182(x) = 1
function g3182(t::DataType)
    # tricky thing here is that DataType is a concrete type, and a
    # subtype of Type, but we cannot infer the T in Type{T} just
    # by knowing (at compile time) that the argument is a DataType.
    # however the ::Type{T} method should still match at run time.
    return f3182(t)
end
@test g3182(Complex.body) == 0


# issue #5906

abstract type Outer5906{T} end

struct Inner5906{T}
    a:: T
end

struct Empty5906{T} <: Outer5906{T}
end

struct Hanoi5906{T} <: Outer5906{T}
    a::T
    succ :: Outer5906{Inner5906{T}}
    Hanoi5906{T}(a) where T = new(a, Empty5906{Inner5906{T}}())
end

function f5906(h::Hanoi5906{T}) where T
    if isa(h.succ, Empty5906) return end
    f5906(h.succ)
end

# can cause infinite recursion in type inference via instantiation of
# the type of the `succ` field
@test f5906(Hanoi5906{Int}(1)) === nothing

# issue on the flight from DFW
# (type inference deducing Type{:x} rather than Symbol)
mutable struct FooBarDFW{s}; end
fooDFW(p::Type{FooBarDFW}) = string(p.parameters[1])
fooDFW(p) = string(p.parameters[1])
@test fooDFW(FooBarDFW{:x}) == "x" # not ":x"

# Type inference for tuple parameters
struct fooTuple{s}; end
barTuple1() = fooTuple{(:y,)}()
barTuple2() = fooTuple{tuple(:y)}()

@test Base.return_types(barTuple1,Tuple{})[1] == Base.return_types(barTuple2,Tuple{})[1] == fooTuple{(:y,)}

# issue #6050
@test Compiler.getfield_tfunc(Compiler.fallback_lattice,
          Dict{Int64,Tuple{UnitRange{Int64},UnitRange{Int64}}},
          Compiler.Const(:vals)) == Memory{Tuple{UnitRange{Int64},UnitRange{Int64}}}

# assert robustness of `getfield_tfunc`
struct GetfieldRobustness
    field::String
end
@test Base.return_types((GetfieldRobustness,String,)) do obj, s
    t = (10, s) # to form `PartialStruct`
    getfield(obj, t)
end |> only === Union{}

# issue #12476
function f12476(a)
    (k, v) = a
    return v
end
@inferred f12476(1.0 => 1)


# issue #12551 (make sure these don't throw in inference)
Base.return_types(unsafe_load, (Ptr{nothing},))
Base.return_types(getindex, (Vector{nothing},))


# issue #12636
module MyColors

abstract type Paint{T} end
struct RGB{T<:AbstractFloat} <: Paint{T}
    r::T
    g::T
    b::T
end

myeltype(::Type{Paint{T}}) where {T} = T
myeltype(::Type{P}) where {P<:Paint} = myeltype(supertype(P))
myeltype(::Type{Any}) = Any

end

@test @inferred(MyColors.myeltype(MyColors.RGB{Float32})) == Float32
@test @inferred(MyColors.myeltype(MyColors.RGB)) == Any


# issue #12826
f12826(v::Vector{I}) where {I<:Integer} = v[1]
@test Base.return_types(f12826,Tuple{Vector{I} where I<:Integer})[1] == Integer


# non-terminating inference, issue #14009
# non-terminating codegen, issue #16201
mutable struct A14009{T}; end
A14009(a::T) where {T} = A14009{T}()
f14009(a) = rand(Bool) ? f14009(A14009(a)) : a
code_typed(f14009, (Int,))
code_llvm(devnull, f14009, (Int,))

mutable struct B14009{T}; end
g14009(a) = g14009(B14009{a})
code_typed(g14009, (Type{Int},))
code_llvm(devnull, g14009, (Type{Int},))

# issue #9232
arithtype9232(::Type{T},::Type{T}) where {T<:Real} = arithtype9232(T)
result_type9232(::Type{T1}, ::Type{T2}) where {T1<:Number,T2<:Number} = arithtype9232(T1, T2)
# this gave a "type too large", but not reliably
@test length(code_typed(result_type9232, Tuple{(Type{x} where x<:Union{Float32,Float64}), Type{T2} where T2<:Number})) == 1


# issue #10878
function g10878(x; kw...); end
invoke_g10878() = invoke(g10878, Tuple{Any}, 1)
code_typed(invoke_g10878, ())
code_llvm(devnull, invoke_g10878, ())


# issue #10930
@test isa(Base.return_types(promote, (Any,Any,Vararg{Any})), Vector)
find_tvar10930(sig::Type{T}) where {T<:Tuple} = 1
function find_tvar10930(arg)
    if isa(arg, Type) && arg<:Tuple
        find_tvar10930(arg[random_var_name])
    end
    return 1
end
@test find_tvar10930(Vararg{Int}) === 1


# issue #12474
@generated function f12474(::Any)
    return :(for i in 1
        end)
end
let ast12474 = code_typed(f12474, Tuple{Float64})
    @test isdispatchelem(ast12474[1][2])
end


# pr #15259
struct A15259
    x
    y
end
# check that allocation was elided
@eval f15259(x,y) = (a = $(Expr(:new, :A15259, :x, :y)); (a.x, a.y, getfield(a,1), getfield(a, 2)))
@test isempty(filter(x -> isa(x,Expr) && x.head === :(=) &&
                          isa(x.args[2], Expr) && x.args[2].head === :new,
                     code_typed(f15259, (Any,Int))[1][1].code))
@test f15259(1,2) == (1,2,1,2)
# check that error cases are still correct
@eval g15259(x,y) = (a = $(Expr(:new, :A15259, :x, :y)); a.z)
@test_throws FieldError g15259(1,1)
@eval h15259(x,y) = (a = $(Expr(:new, :A15259, :x, :y)); getfield(a, 3))
@test_throws BoundsError h15259(1,1)


# issue #7810
mutable struct Foo7810{T<:AbstractVector}
    v::T
end
bar7810() = [Foo7810([(a,b) for a in 1:2]) for b in 3:4]
@test Base.return_types(bar7810,Tuple{})[1] == Array{Foo7810{Array{Tuple{Int,Int},1}},1}


# issue #11366
f11366(x::Type{Ref{T}}) where {T} = Ref{x}
@test !isconcretetype(Base.return_types(f11366, (Any,))[1])


let f(T) = Type{T}
    @test Base.return_types(f, Tuple{Type{Int}}) == Any[Type{Type{Int}}]
end

# Keep tuple iteration precise when joining ordinary values with kind values.
@test Core.Compiler.tmerge(String, Type) == Union{String, Type}
@test Base.return_types(iterate, Tuple{Tuple{String, Type}, Int}) ==
    Any[Union{Nothing, Tuple{Union{String, Type}, Int}}]

# issue #9222
function SimpleTest9222(pdedata, mu_actual::Vector{T1},
        nu_actual::Vector{T1}, v0::Vector{T1}, epsilon::T1, beta::Vector{T1},
        delta::T1, l::T1, R::T1, s0::T1, show_trace::Bool = true) where T1<:Real
    return 0.0
end
function SimpleTest9222(pdedata, mu_actual::Vector{T1},
        nu_actual::Vector{T1}, v0::Vector{T1}, epsilon::T1, beta::Vector{T1},
        delta::T1, l::T1, R::T1) where T1<:Real
    return SimpleTest9222(pdedata, mu_actual, nu_actual, v0, epsilon,
        beta, delta, l, R, v0[1])
end
function foo9222()
    v0 = rand(10)
    mu_actual = rand(10)
    nu_actual = rand(10)
    SimpleTest9222(0.0, mu_actual, nu_actual, v0, 0.0, [1.0,1.0], 0.5, 5.0, 20.0)
end
@test 0.0 == foo9222()

# branching based on inferable conditions
let f(x) = isa(x,Int) ? 1 : ""
    @test Base.return_types(f, Tuple{Int}) == [Int]
end

let g() = Int <: Real ? 1 : ""
    @test Base.return_types(g, Tuple{}) == [Int]
end

const NInt{N} = Tuple{Vararg{Int, N}}
const NInt1{N} = Tuple{Int, Vararg{Int, N}}
@test Base.eltype(NInt) === Int
@test Base.eltype(NInt1) === Int
@test Base.eltype(NInt{0}) === Union{}
@test Base.eltype(NInt{1}) === Int
@test Base.eltype(NInt1{0}) === Int
@test Base.eltype(NInt1{1}) === Int
fNInt(x::NInt) = (x...,)
gNInt() = fNInt(x)
@test Base.return_types(gNInt, ()) == Any[NInt]
# issue 21763: a closed equality-keyed query folds `eltype`'s `@isdefined(E)` sparam
# guard — every `==`-equal rep of the argument binds the var (BOUND_EQ), even
# though its value is only `==`-certain. The value-typed entry must stay `Type`: its
# `Type{<:NInt}` argtype includes `Tuple{}`, which matches without binding the var.
@test Base.return_types(Base._eltype_ntuple, (Type{Tuple{Int}},)) == Any[Type{Int}]
@test Base.return_types(eltype, (Type{NInt{1}},)) == Any[Type{Int}]
@test Base.return_types(eltype, (NInt,)) == Any[Type]
f21763_def(t::Type{<:Tuple{Vararg{E}}}) where E = @isdefined(E) ? E : :undef
@test Base.return_types(f21763_def, (Type{Tuple{Int}},)) == Any[Type{Int}]
@test Base.return_types(f21763_def, (Type{<:NInt},)) == Any[Union{Symbol, Type{Int}}]
# the un-pinning is a property of the `Type{<:X}` range, not of `Vararg`: a
# fixed-length tuple range still admits the `Union{}` member, which binds
# nothing, so `E` is reached only through the range var's bound and stays undef
f21763_def_fixed(t::Type{<:Tuple{E}}) where E = @isdefined(E) ? E : :undef
@test Base.return_types(f21763_def_fixed, (Type{Tuple{Int}},)) == Any[Type{Int}]
@test Base.return_types(f21763_def_fixed, (Type{<:Tuple{Int}},)) == Any[Union{Symbol, Type{Int}}]

# `fieldtype` of an `==`-only `Type{X}` element must not fold to an egal constant:
# an `==`-equal rep of `X` yields a fieldtype that is `==` but not `===` the stored
# one (#61323)
let rep = Tuple{Tuple{S}} where S<:Int
    @test rep == Tuple{Tuple{Int}} && rep !== Tuple{Tuple{Int}}
    @test fieldtype(rep, 1) == Tuple{Int} && fieldtype(rep, 1) !== Tuple{Int}
    @test Base.return_types((Type{Tuple{Tuple{Int}}},)) do t
        fieldtype(t, 1)
    end == Any[Type{Tuple{Int}}]
    fldrep(t) = fieldtype(t, 1) === Tuple{Int}
    fldreparr(tarr, i) = fldrep(tarr[i])
    @test fldreparr(Type{Tuple{Tuple{Int}}}[rep, Tuple{Tuple{Int}}], 1) === false
    @test fldreparr(Type{Tuple{Tuple{Int}}}[rep, Tuple{Tuple{Int}}], 2) === true
end

# a bare `TypeEgal{T}` lattice element pins a `Type{...}` construction argument
# like `Const(T)` does, while an `==`-only `Type{T}` element must not
let apply_type_tfunc = Compiler.apply_type_tfunc
    𝕃 = Compiler.fallback_lattice
    rt = apply_type_tfunc(𝕃, Const(Type), Core.TypeEgal{Int})
    @test rt isa Compiler.Const && rt.val === Type{Int}
    @test apply_type_tfunc(𝕃, Const(Type), Type{Int}) == Type{Type{Int}}
end

# a value of type `TypeEgal{Array}` isn't inferred as a constant, because of its `TypeVar`s, but
# what doesn't depend on them is still known
@test Base.infer_return_type(T -> Vector{Type{T}}(), (Core.TypeEgal{Array},)) === Vector{Type{Array}}
@test Base.infer_return_type(T -> T{Int}(undef, 1), (Core.TypeEgal{Array},)) === Vector{Int}
@test Base.infer_return_type(fill, (Core.TypeEgal{Array}, Int)) === Vector{UnionAll}
# the same parameter in many places is only looked at once: this would take 8^40 steps
let T = foldl((T, _) -> NTuple{8,T}, 1:40; init=Any)
    @test Compiler.isconstType(Core.TypeEgal{T})
end

# Generated-function static parameters from TypeEgal signatures need exact
# datatype-parameter bindings.
struct P62001{T,N} end
@generated generated_type_sparam62001(::Type{P62001{T,N}}) where {T,N} = :(Val{$T}())
const P62001Int4 = P62001{Int,4}
@test only(Base.return_types(generated_type_sparam62001, Tuple{Core.TypeEgal{P62001Int4}})) === Val{Int}

# Invariant datatype parameters preserve the exact runtime spelling of the
# `Type{Union{}}`/`Core.TypeofBottom` alias family when forming static params.
struct TypeofBottomParam62001{S} end
typeofbottom_param62001(::Type{TypeofBottomParam62001{S}}) where {S} =
    S === Type{Union{}} ? 1 : ""
@test typeofbottom_param62001(TypeofBottomParam62001{Type{Union{}}}) == 1
@test only(Base.return_types(typeofbottom_param62001,
    Tuple{Type{TypeofBottomParam62001{Type{Union{}}}}})) === Int
@test only(Base.return_types(typeofbottom_param62001,
    Tuple{Core.TypeEgal{TypeofBottomParam62001{Type{Union{}}}}})) === Int

# Structural TypeofVararg results should remain usable when constructing Tuple types.
vararg_tail62001(X::Tuple{S,Vararg{S}}) where S =
    X[2:end]::Tuple{Vararg{eltype(X::Tuple{Any,Vararg{Any}})}}
@test only(Base.return_types(vararg_tail62001, Tuple{Tuple{Int,Vararg{Int}}})) == Tuple{Vararg{Int}}

# issue #17572
function f17572(::Type{Val{A}}) where A
    return Tuple{Int}(Tuple{A}((1,)))
end
# test that inference doesn't error
@test isa(code_typed(f17572, (Type{Val{0}},)), Array)

# === with singleton constants
let f(x) = (x===nothing) ? 1 : 1.0
    @test Base.return_types(f, (Nothing,)) == Any[Int]
end

# issue #16530
mutable struct Foo16530a{dim}
    c::Vector{NTuple{dim, Float64}}
    d::Vector
end
mutable struct Foo16530b{dim}
    c::Vector{NTuple{dim, Float64}}
end
f16530a() = fieldtype(Foo16530a, :c)
f16530a(c) = fieldtype(Foo16530a, c)
f16530b() = fieldtype(Foo16530b, :c)
f16530b(c) = fieldtype(Foo16530b, c)

let T = Vector{Tuple{Vararg{Float64,dim}}} where dim
    @test f16530a() == T
    @test f16530a(:c) == T
    @test Base.return_types(f16530a, ()) == Any[Core.TypeEgal{T}]
    @test Base.return_types(f16530b, ()) == Any[Core.TypeEgal{T}]
    @test Base.return_types(f16530b, (Symbol,)) == Any[Core.TypeEgal{T}]
end
@test f16530a(:d) == Vector

let T1 = Tuple{Int, Float64},
    T2 = Tuple{Int, Float32},
    T = Tuple{T1, T2}

    global f18037
    f18037() = fieldtype(T, 1)
    f18037(i) = fieldtype(T, i)

    @test f18037() === T1
    @test f18037(1) === T1
    @test f18037(2) === T2

    @test Base.return_types(f18037, ()) == Any[Core.TypeEgal{T1}]
    @test Base.return_types(f18037, (Int,)) == Any[Union{Core.TypeEgal{T1},Core.TypeEgal{T2}}]
end

# issue #18015
mutable struct Triple18015
    a::Int
    b::Int
    c::Int
end
a18015(tri) = tri.a
b18015(tri) = tri.b
c18015(tri) = tri.c
setabc18015!(tri, a, b, c) = (tri.a = a; tri.b = b; tri.c = c)
let tri = Triple18015(1, 2, 3)
    setabc18015!(tri, b18015(tri), c18015(tri), a18015(tri))
    @test tri.a === 2 && tri.b === 3 && tri.c === 1
end

# issue #18222
f18222(::Union{T, Int}) where {T<:AbstractFloat} = false
f18222(x) = true
g18222(x) = f18222(x)
@test f18222(1) == g18222(1) == false
@test f18222(1.0) == g18222(1.0) == false

# issue #18399
# TODO: this test is rather brittle
mutable struct TSlow18399{T}
    x::T
end
function hvcat18399(as)
    cb = ri->as[ri]
    g = Base.Generator(cb, 1)
    return g.f(1)
end
function cat_t18399(X...)
    for i = 2:1
        X[i]
        d->i
    end
end
C18399 = TSlow18399{Int}(1)
GB18399 = TSlow18399{Int}(1)
function test18399(C)
    B = GB18399::Union{TSlow18399{Int},TSlow18399{Any}}
    cat_t18399()
    cat_t18399(B, B, B)
    hvcat18399((C,))
    return hvcat18399(((2, 3),))
end
@test test18399(C18399) == (2, 3)

# issue #18450
f18450() = ifelse(true, Tuple{Vararg{Int}}, Tuple{Vararg})
@test f18450() == Tuple{Vararg{Int}}

# issue #18569
@test !Compiler.isconstType(Type{Tuple})

# issue #10880
function cat10880(a, b)
    Tuple{a.parameters..., b.parameters...}
end
@inferred cat10880(Tuple{Int8,Int16}, Tuple{Int32})

# issue #19348
function is_typed_expr(e::Expr)
    if e.head === :call ||
       e.head === :invoke ||
       e.head === :new ||
       e.head === :copyast ||
       e.head === :inert
        return true
    end
    return false
end
is_typed_expr(@nospecialize other) = false
test_inferred_static(@nospecialize(other)) = true
function test_inferred_static(expr::Expr)
    for a in expr.args
        test_inferred_static(a)
    end
end
function test_inferred_static(arrow::Pair, all_ssa)
    code, rt = arrow
    @test isdispatchelem(rt)
    for i = 1:length(code.code)
        e = code.code[i]
        test_inferred_static(e)
        if all_ssa && is_typed_expr(e)
            @test isdispatchelem(code.ssavaluetypes[i])
        end
    end
end

function f18679()
    local a
    for i = 1:2
        if i == 1
            a = ((),)
        else
            return a[1]
        end
    end
    error()
end
g18679(x::Tuple) = ()
g18679() = g18679(any_undef_global::Union{Int, Tuple{}})
function h18679()
    for i = 1:2
        local a
        if i == 1
            a = ((),)
        else
            @isdefined(a) && return "BAD"
        end
    end
end

function g19348(x)
    a, b = x
    g = 1
    g = 2
    c = Base.indexed_iterate(x, g, g)
    return a + b + c[1]
end

for (codetype, all_ssa) in Any[
        (code_typed(f18679, ())[1], true),
        (code_typed(g18679, ())[1], false),
        (code_typed(h18679, ())[1], true),
        (code_typed(g19348, (typeof((1, 2.0)),))[1], true)]
    code = codetype[1]
    local i
    for i = 1:length(code.ssavaluetypes)
        typ = code.ssavaluetypes[i]
        @test isa(typ, Type) || isa(typ, Const) || isa(typ, Conditional) context=typ
    end
    test_inferred_static(codetype, all_ssa)
end
@test f18679() === ()
@test_throws UndefVarError(:any_undef_global, @__MODULE__) g18679()
@test h18679() === nothing


# issue #5575: inference with abstract types on a reasonably complex method tree
zeros5575(::Type{T}, dims::Tuple{Vararg{Any,N}}) where {T,N} = Array{T,N}(undef, dims)
zeros5575(dims::Tuple) = zeros5575(Float64, dims)
zeros5575(::Type{T}, dims...) where {T} = zeros5575(T, dims)
zeros5575(a::AbstractArray) = zeros5575(a, Float64)
zeros5575(a::AbstractArray, ::Type{T}) where {T} = zeros5575(a, T, size(a))
zeros5575(a::AbstractArray, ::Type{T}, dims::Tuple) where {T} = zeros5575(T, dims)
zeros5575(a::AbstractArray, ::Type{T}, dims...) where {T} = zeros5575(T, dims)
zeros5575(dims...) = zeros5575(dims)
f5575() = zeros5575(Type[Float64][1], 1)
@test Base.return_types(f5575, ())[1] == Vector

g5575() = zeros(Type[Float64][1], 1)
@test Base.return_types(g5575, ())[1] == Vector


# make sure Tuple{unknown} handles the possibility that `unknown` is a Vararg
function maybe_vararg_tuple_1()
    x = Any[Vararg{Int}][1]
    Tuple{x}
end
@test Type{Tuple{Vararg{Int}}} <: Base.return_types(maybe_vararg_tuple_1, ())[1]
function maybe_vararg_tuple_2()
    x = [Vararg{Int}][1]
    Tuple{x}
end
@test Type{Tuple{Vararg{Int}}} <: Base.return_types(maybe_vararg_tuple_2, ())[1]

# inference of `fieldtype`
mutable struct UndefField__
    x::Union{}
    UndefField__() = new()
end
f_infer_undef_field() = fieldtype(UndefField__, :x)
@test Base.return_types(f_infer_undef_field, ()) == Any[Type{Union{}}]
@test f_infer_undef_field() === Union{}

mutable struct HasAbstractlyTypedField
    x::Union{Int,String}
end
f_infer_abstract_fieldtype() = fieldtype(HasAbstractlyTypedField, :x)
@test Base.return_types(f_infer_abstract_fieldtype, ()) == Any[Core.TypeEgal{Union{Int,String}}]
let fieldtype_tfunc(@nospecialize args...) =
        Compiler.fieldtype_tfunc(Compiler.fallback_lattice, args...),
    fieldtype_nothrow(@nospecialize(s0), @nospecialize(name)) = Compiler.fieldtype_nothrow(
        Compiler.SimpleInferenceLattice.instance, s0, name)
    @test fieldtype_tfunc(Union{}, :x) == Union{}
    @test fieldtype_tfunc(Union{Type{Int32}, Int32}, Const(:x)) == Union{}
    @test fieldtype_tfunc(Union{Type{Base.RefValue{T}}, Type{Int32}} where {T<:Array}, Const(:x)) == Type{<:Array}
    @test fieldtype_tfunc(Union{Type{Base.RefValue{T}}, Type{Int32}} where {T<:Real}, Const(:x)) == Type{<:Real}
    # the `Type{...}` elements are only `==`-certain, so no `Const` fold (#61323)
    @test fieldtype_tfunc(Union{Type{Base.RefValue{<:Array}}, Type{Int32}}, Const(:x)) == Type{Array}
    @test fieldtype_tfunc(Union{Type{Base.RefValue{<:Real}}, Type{Int32}}, Const(:x)) == Type{Real}
    @test fieldtype_tfunc(Const(Union{Base.RefValue{<:Real}, Type{Int32}}), Const(:x)) == Const(Real)
    @test fieldtype_tfunc(Type{Union{Base.RefValue{T}, Type{Int32}}} where {T<:Real}, Const(:x)) == Type{<:Real}
    @test fieldtype_tfunc(Type{<:Tuple}, Const(1)) == Any
    @test fieldtype_tfunc(Type{<:Tuple}, Any) == Any
    @test !fieldtype_nothrow(Type{Base.RefValue{<:Real}}, Const(:x))
    @test fieldtype_nothrow(Core.TypeEgal{Base.RefValue{<:Real}}, Const(:x))
    @test !fieldtype_nothrow(Type{Union{}}, Const(:x))
    @test !fieldtype_nothrow(Union{Type{Base.RefValue{T}}, Int32} where {T<:Real}, Const(:x))
    @test !fieldtype_nothrow(Union{Type{Base.RefValue{<:Real}}, Int32}, Const(:x))
    @test fieldtype_nothrow(Const(Union{Base.RefValue{<:Real}, Int32}), Const(:x))
    @test !fieldtype_nothrow(Type{Union{Base.RefValue{T}, Int32}} where {T<:Real}, Const(:x)) # improvable?
    @test !fieldtype_nothrow(Union{Type{Base.RefValue{T}}, Type{Base.RefValue{Any}}} where {T<:Real}, Const(:x))
    @test !fieldtype_nothrow(Union{Type{Base.RefValue{<:Real}}, Type{Base.RefValue{Any}}}, Const(:x))
    @test fieldtype_nothrow(Union{Core.TypeEgal{Base.RefValue{Int}}, Core.TypeEgal{Base.RefValue{Any}}}, Const(:x))
    @test fieldtype_nothrow(Const(Union{Base.RefValue{<:Real}, Base.RefValue{Any}}), Const(:x))
    @test !fieldtype_nothrow(Type{Union{Base.RefValue{T}, Base.RefValue{Any}}} where {T<:Real}, Const(:x))
    @test !fieldtype_nothrow(Type{Tuple{}}, Const(1))
    @test !fieldtype_nothrow(Type{Tuple{Int}}, Const(1))
    @test fieldtype_nothrow(Core.TypeEgal{Tuple{Int}}, Const(1))
    @test !fieldtype_nothrow(Type{Tuple{Vararg{Int}}}, Const(1))
    @test fieldtype_nothrow(Core.TypeEgal{Tuple{Vararg{Int}}}, Const(1))
    @test fieldtype_nothrow(Core.TypeEgal{Tuple{Vararg{Int}}}, Const(2))
    @test fieldtype_nothrow(Core.TypeEgal{Tuple{Vararg{Int}}}, Const(42))
    @test !fieldtype_nothrow(Type{<:Tuple{Vararg{Int}}}, Const(1))
    @test TypeVar <: fieldtype_tfunc(Any, Any)
    # JuliaLang/julia#30807: malformed types like `NTuple{<:Any, 3}` should not crash `fieldtype_tfunc`
    @test fieldtype_tfunc(Const(NTuple{<:Any, 3}), Const(1)) == Union{}
    @test fieldtype_tfunc(Const(NTuple{<:Any, 3}), Int) == Union{}
    # a value-parameter tuple field (e.g. `Tuple{1:2}`) makes `fieldtype` return
    # that value rather than throw, so the tfunc must not fold to `Union{}` (#62001)
    @test fieldtype_tfunc(Const(Tuple{1:2, 3:4}), Const(1)) == Const(1:2)
    @test fieldtype_tfunc(Const(Tuple{1:2, 3:4}), Const(2)) == Const(3:4)
    @test fieldtype_tfunc(Const(Tuple{1:2, 3:4}), Const(3)) == Union{} # out of bounds
    @test fieldtype_tfunc(Const(Tuple{1:2, 3:4}), Int) == UnitRange{Int}
    @test fieldtype_tfunc(Const(Tuple{Int, 5, Char}), Const(2)) == Const(5)
    # non-type parameters are `===`-pinned by type identity, so a value field is
    # `Const` even when the argument type is only `==`-certain (#61323)
    @test fieldtype_tfunc(Type{Tuple{1:2, 3:4}}, Const(1)) == Const(1:2)
    @test fieldtype_tfunc(Type{Tuple{1:2, 3:4}}, Int) == UnitRange{Int}
    # `fieldtype` throws if it would have to make a `Union` with a value
    @test !fieldtype_nothrow(Const(Union{Tuple{5}, Tuple{5,Int}}), Const(1))
    @test !fieldtype_nothrow(Const(Union{Tuple{5}, Tuple{}}), Const(1))
    @test fieldtype_nothrow(Const(Union{Tuple{5}, Tuple{5,Int}}), Const(2))
    @test !fieldtype_nothrow(Const(Union{T, Tuple{Int}} where T), Const(1))
end

# `fieldtype` of a `Union` is not the `Union` of the results for its members
struct FieldtypeDiagonal{T}
    x::T
    y::Tuple{T,T}
end
const FieldtypeUnionDiagonal = Union{FieldtypeDiagonal{T}, FieldtypeDiagonal{Set{T}}} where T
const FieldtypeUnionValue = Union{Tuple{5}, Tuple{5,Int}}
const FieldtypeUnionSimplified = Union{Tuple{}, Tuple{Float64, Union{Nothing,Q}} where Q<:Real}
let fieldtype_tfunc(@nospecialize(s0), @nospecialize(name)) =
        Compiler.widenconst(Compiler.fieldtype_tfunc(Compiler.fallback_lattice, s0, name))
    # `T` is diagonal in the type of field 2 of the first member, but not in that of the `Union`
    U = FieldtypeUnionDiagonal
    @test (1, 2.0) isa fieldtype(U, 2)
    @test U isa Type{FieldtypeDiagonal}
    for name in Any[Const(2), Const(:y), Int, Symbol]
        for s0 in Any[Const(U), Core.TypeEgal{U}, Type{U}, Type{<:U}, Type{FieldtypeDiagonal}]
            @test fieldtype(U, 2) isa fieldtype_tfunc(s0, name)
        end
        @test fieldtype(FieldtypeDiagonal{Any}, 2) isa fieldtype_tfunc(Type{<:FieldtypeDiagonal}, name)
    end
    @test fieldtype_tfunc(Const(FieldtypeDiagonal), Const(2)) == Core.TypeEgal{Tuple{T,T} where T}
    @test fieldtype_tfunc(Type{FieldtypeDiagonal{Int}}, Const(2)) == Type{Tuple{Int,Int}}
    # the runtime simplifies the `Union` of the field types
    U = FieldtypeUnionSimplified
    @test fieldtype(U, 2) === Union{Nothing,Real}
    for name in Any[Const(2), Int]
        @test fieldtype(U, 2) isa fieldtype_tfunc(Const(U), name)
    end
end
let f(b, v) = v isa fieldtype(b ? FieldtypeUnionDiagonal : Tuple{Int}, 2)
    @test f(true, (1, 2.0))
end
let f(b) = (fieldtype(b ? FieldtypeUnionValue : Tuple{Int}, 1); nothing)
    @test_throws TypeError f(true)
end
let f(b) = fieldtype(b ? FieldtypeUnionSimplified : Tuple{Int}, 2) isa Union
    @test f(true)
end

# #62001: const-propagating a value-parameter tuple type through `fieldtypes`
# (which reads each field via `fieldtype`) must yield valid IR rather than fold
# the non-throwing value reads to `Union{}`
let (ci, rt) = only(code_typed(() -> fieldtypes(Tuple{1:2, 3:4}), (); optimize=true))
    @test rt == Tuple{UnitRange{Int}, UnitRange{Int}}
end

const FieldRep62001 = Tuple{Tuple{S}} where S<:Int
mutable struct FieldRepA62001
    x::FieldRep62001
end
mutable struct FieldRepB62001
    x::Tuple{Tuple{Int}}
end
@test fieldtype(FieldRepA62001, :x) == fieldtype(FieldRepB62001, :x)
@test fieldtype(FieldRepA62001, :x) !== fieldtype(FieldRepB62001, :x)
let rt = Compiler.modifyfield!_tfunc(Compiler.fallback_lattice,
        Union{FieldRepA62001, FieldRepB62001}, Compiler.Const(:x), Any, Any, Symbol)
    @test rt == Pair{Tuple{Tuple{Int}}, Tuple{Tuple{Int}}}
end

# JuliaLang/julia#30807: malformed types like `NTuple{<:Any, 3}` should not crash `fieldtype_tfunc`
struct Issue30807
    xs::NTuple{<:Any, 3}
    Issue30807(xs...) = new(xs)
end
@test Base.infer_return_type((Int,Int,Int)) do x, y, z
    Issue30807(x, y, z)
end === Union{}

# issue #11480
@noinline f11480(x,y) = x
let A = Ref
    function h11480(x::A{A{A{A{A{A{A{A{A{Int}}}}}}}}}) # enough for type_too_complex
        y :: Tuple{Vararg{typeof(x)}} = (x,) # apply_type(Vararg, too_complex) => TypeVar(_,Vararg)
        f(y[1], # fool getfield logic : Tuple{_<:Vararg}[1] => Vararg
          1) # make it crash by construction of the signature Tuple{Vararg,Int}
    end
    @test !Base.isvarargtype(Base.return_types(h11480, (Any,))[1])
end

# Issue 19641
foo19641() = let a = 1.0
    Base._return_type(x -> x + a, Tuple{Float64})
end
@inferred foo19641()

test_fast_eq(a, b) = @fastmath a == b
test_fast_ne(a, b) = @fastmath a != b
test_fast_lt(a, b) = @fastmath a < b
test_fast_le(a, b) = @fastmath a <= b
@inferred test_fast_eq(1f0, 1f0)
@inferred test_fast_ne(1f0, 1f0)
@inferred test_fast_lt(1f0, 1f0)
@inferred test_fast_le(1f0, 1f0)
@inferred test_fast_eq(1.0, 1.0)
@inferred test_fast_ne(1.0, 1.0)
@inferred test_fast_lt(1.0, 1.0)
@inferred test_fast_le(1.0, 1.0)

abstract type AbstractMyType18457{T,F,G} end
struct MyType18457{T,F,G}<:AbstractMyType18457{T,F,G} end
tpara18457(::Type{AbstractMyType18457{I}}) where {I} = I
tpara18457(::Type{A}) where {A<:AbstractMyType18457} = tpara18457(supertype(A))
@test tpara18457(MyType18457{true}) === true

struct ShiftTri{A,B,C} end
shift_tri(::Type{ShiftTri{A,B,C}}, n::Int) where {A,B,C} = n == 0 ? Val(A) : shift_tri(ShiftTri{B,C,C}, n - 1)
@test only(Base.return_types(n -> shift_tri(ShiftTri{Int8,Int16,Vector{Int}}, n), (Int,))) ==
    Union{Val{Int8}, Val{Int16}, Val{Vector{Int}}}

abstract type RootSelfSuper{T} end
abstract type SelfSuper{T} <: RootSelfSuper{SelfSuper{T}} end
grow_self_super(::Type{SelfSuper{T}}) where {T} = grow_self_super(SelfSuper{supertype(SelfSuper{T})})
@test only(Base.return_types(() -> grow_self_super(SelfSuper{Int}), ())) === Union{}

grow_vector_super(::Type{Vector{T}}) where {T} = grow_vector_super(Vector{supertype(Vector{T})})
@test only(Base.return_types(() -> grow_vector_super(Vector{Int}), ())) === Union{}

walk_super_chain(::Type{AbstractArray{T,N}}, n::Int) where {T,N} = Val(N)
walk_super_chain(::Type{T}, n::Int) where {T} = n == 0 ? Val(:fallback) : walk_super_chain(supertype(T), n - 1)
@test only(Base.return_types(n -> walk_super_chain(UnitRange{Int}, n), (Int,))) == Union{Val{1}, Val{:fallback}}

abstract type RootCycleSuper{T} end
abstract type MidCycleSuper{T} <: RootCycleSuper{Int} end
struct LeafCycleSuper{T} <: MidCycleSuper{RootCycleSuper{T}} end
@test Compiler.limit_type_size(Tuple{RootCycleSuper{Int}}, Tuple{LeafCycleSuper{Int}}, Tuple{LeafCycleSuper{Int}}, 100, 100) ==
    Tuple{RootCycleSuper{Int}}

@testset "type inference error #19322" begin
    Y_19322 = reshape(round.(Int, abs.(randn(5*1000))) .+ 1, 1000, 5)

    function FOO_19322(Y::AbstractMatrix; frac::Float64=0.3, nbins::Int=100, n_sims::Int=100)
        num_iters, num_chains = size(Y)
        start_iters = unique([1; map(s->round(Int64, exp10(s)), range(log(10,100),
                                                                      stop=log(10,num_iters/2),
                                                                      length=nbins-1))])
        result = zeros(Float64, 10, length(start_iters) * num_chains)
        j=1
        for c in 1:num_chains
            for st in 1:length(start_iters)
                n = length(start_iters[st]:num_iters)
                idx1 = start_iters[st]:round(Int64, start_iters[st] + frac * n - 1)
                idx2 = round(Int64, num_iters - frac * n + 1):num_iters
                y1 = Y[idx1,c]
                y2 = Y[idx2,c]
                n_min = min(length(y1), length(y2))
                X = [y1[1:n_min] y2[(end - n_min + 1):end]]
            end
        end
    end

    @test_nowarn FOO_19322(Y_19322)
end

randT_inferred_union() = rand(Bool) ? rand(Bool) ? 1 : 2.0 : nothing
function f_inferred_union()
    b = randT_inferred_union()
    if !(nothing !== b) === true
        return f_inferred_union_nothing(b)
    elseif (isa(b, Float64) === true) !== false
        return f_inferred_union_float(b)
    else
        return f_inferred_union_int(b)
    end
end
f_inferred_union_nothing(::Nothing) = 1
f_inferred_union_nothing(::Any) = "broken"
f_inferred_union_float(::Float64) = 2
f_inferred_union_float(::Any) = "broken"
f_inferred_union_int(::Int) = 3
f_inferred_union_int(::Any) = "broken"
@test @inferred(f_inferred_union()) in (1, 2, 3)

# issue #11015
mutable struct AT11015
    f::Union{Bool,Function}
end

g11015(::Type{S}, ::S) where {S} = 1
f11015(a::AT11015) = g11015(Base.fieldtype(typeof(a), :f), true)
g11015(::Type{Bool}, ::Bool) = 2.0
@test Base.return_types(f11015, (AT11015,)) == Any[Int]
@test f11015(AT11015(true)) === 1

# better inference of apply (#20343)
f20343(::String, ::Int) = 1
f20343(::Int, ::String, ::Int, ::Int) = 2
f20343(::Int, ::Int, ::String, ::Int, ::Int, ::Int) = 3
f20343(::Int, ::Int, ::Int, ::String, ::Int, ::Int, ::Int, ::Int, ::Int, ::Int, ::Int, ::Int) = 4
f20343(::Union{Int,String}...) = Int8(5)
f20343(::Any...) = "no"
function g20343()
    n = rand(1:3)
    T = Union{Tuple{String, Int}, Tuple{Int, String, Int, Int}, Tuple{Int, Int, String, Int, Int, Int}}
    i = ntuple(i -> n == i ? "" : 0, 2n)::T
    f20343(i...)
end
@test Base.return_types(g20343, ()) == [Int]
function h20343()
    n = rand(1:3)
    T = Union{Tuple{String, Int, Int}, Tuple{Int, String, Int}, Tuple{Int, Int, String}}
    i = ntuple(i -> n == i ? "" : 0, 3)::T
    f20343(i..., i..., i..., i...)
end
@test Base.return_types(h20343, ()) == [Union{Int8, Int}]
function i20343()
    f20343([1,2,3]..., 4)
end
@test Base.return_types(i20343, ()) == [Int8]
struct Foo20518 <: AbstractVector{Int}; end # issue #20518; inference assumed AbstractArrays
Base.getindex(::Foo20518, ::Int) = "oops"      # not to lie about their element type
Base.axes(::Foo20518) = (Base.OneTo(4),)
foo20518(xs::Any...) = -1
foo20518(xs::Int...) = [0]
bar20518(xs) = sum(foo20518(xs...))
@test bar20518(Foo20518()) == -1
f19957(::Int) = Int8(1)            # issue #19957, inference failure when splatting a number
f19957(::Int...) = Int16(1)
f19957(::Any...) = "no"
g19957(x) = f19957(x...)
@test Base.return_types(g19957, (Int,)) == Any[Int8]

# a splat of a value that may be something that can't be iterated
splat_maybe_nothing(c) = (v = c ? nothing : 5; (v...,))
splat_maybe_nothing_unused(c) = (v = c ? nothing : 5; (v...,); nothing)
splat_maybe_nothing_sum(c) = (v = c ? nothing : 5; +(1, v..., v...))
@test splat_maybe_nothing(false) === (5,)
@test splat_maybe_nothing_sum(false) === 11
@test_throws MethodError splat_maybe_nothing(true)
@test_throws MethodError splat_maybe_nothing_unused(true)
@test_throws MethodError splat_maybe_nothing_sum(true)

# a splat depends on the methods of `iterate`, also if they don't exist yet, or if there is no call to infer or inline
struct IterateLater1; end
struct IterateLater2; end
struct IterateLater3; end
splat_later(x) = (x...,)
splat_later_union(c) = (v = c ? IterateLater2() : 5; (v...,))
splat_later_vararg(a, b) = (a..., b...)[2]
Base.iterate(::IterateLater3) = (7, nothing)
Base.iterate(::IterateLater3, ::Nothing) = nothing
@test_throws MethodError splat_later_union(true)
@test splat_later_vararg([1], IterateLater3()) === 7
Base.iterate(::IterateLater2, s=1) = s > 2 ? nothing : (s, s + 1)
Base.iterate(::IterateLater3) = ("s", nothing)
@test splat_later_union(true) === (1, 2)
@test splat_later_vararg([1], IterateLater3()) === "s"
@test_throws MethodError splat_later(IterateLater1())
Base.iterate(::IterateLater1, s=1) = s > 2 ? nothing : (s, s + 1)
@test splat_later(IterateLater1()) === (1, 2) # used to crash

# Inference for some type-level computation
fUnionAll(::Type{T}) where {T} = Type{S} where S <: T
@inferred fUnionAll(Real) == Type{T} where T <: Real
@inferred fUnionAll(Rational{T} where T <: AbstractFloat) == Type{T} where T<:(Rational{S} where S <: AbstractFloat)

# issue #20733
# run this test in a separate process to avoid interfering with `getindex`
let def = "Base.getindex(t::NTuple{3,NTuple{2,Int}}, i::Int, j::Int, k::Int) = (t[1][i], t[2][j], t[3][k])"
    @test read(`$(Base.julia_cmd()) --startup-file=no -E "$def;test(t) = t[2,1,2];test(((3,4), (5,6), (7,8)))"`, String) ==
        "(4, 5, 8)\n"
end

# issue #20267
mutable struct T20267{T}
    inds::Vector{T}
end
# infinite type growth via lower bounds (formed by intersection)
f20267(x::T20267{T}, y::T) where (T) = f20267(Any[1][1], x.inds)
@test Base.return_types(f20267, (Any, Any)) == Any[Union{}]

#issue #21065, elision of _apply_iterate when splatted expression is not effect_free
function f21065(x,y)
    println("x=$x, y=$y")
    return x, y
end
g21065(x,y) = +(f21065(x,y)...)
function test_no_apply(expr::Expr)
    return all(test_no_apply, expr.args)
end
function test_no_apply(ref::GlobalRef)
    return ref.mod != Core || ref.name !== :_apply_iterate
end
test_no_apply(::Any) = true
@test all(test_no_apply, code_typed(g21065, Tuple{Int,Int})[1].first.code)

# issue #20033
# check return_type_tfunc for calls where no method matches
bcast_eltype_20033(f, A) = Base._return_type(f, Tuple{eltype(A)})
err20033(x::Float64...) = prod(x)
@test bcast_eltype_20033(err20033, [1]) === Union{}
@test Base.return_types(bcast_eltype_20033, (typeof(err20033), Vector{Int},)) == Any[Type{Union{}}]
# return_type on builtins
@test Base._return_type(tuple, Tuple{Int,Int8,Int}) === Tuple{Int,Int8,Int}

# issue #21088
@test Base._return_type(typeof, Tuple{Int}) == Core.TypeEgal{Int}

# Inference of constant svecs
@eval fsvecinf() = $(QuoteNode(Core.svec(Tuple{Int,Int}, Int)))[1]
@test only(Base.return_types(fsvecinf, Tuple{})) == Core.TypeEgal{Tuple{Int,Int}}

# nfields tfunc on `DataType`
let f = ()->Val{nfields(DataType[Int][1])}
    @test f() == Val{length(DataType.types)}
end

# inference on invalid getfield call
@eval _getfield_with_string_() = getfield($(1=>2), "")
@test Base.return_types(_getfield_with_string_, ()) == Any[Union{}]

# inference AST of a constant return value
f21175() = 902221
@test code_typed(f21175, ())[1].second === Int
# call again, so that the AST is built on-demand
let e = code_typed(f21175, ())[1].first.code[1]::ReturnNode
    @test e.val ∈ (902221, Core.QuoteNode(902221))
end

# issue #10207
mutable struct T10207{A, B}
    a::A
    b::B
end
@test code_typed(T10207, (Int,Any))[1].second == T10207{Int,T} where T

# issue #21410
f21410(::V, ::Pair{V,E}) where {V, E} = E
@test only(Base.return_types(f21410, Tuple{Ref, Pair{Ref{T},Ref{T}} where T<:Number})) ==
    Type{Ref{T}} where T<:Number

# issue #21369
function inf_error_21369(arg)
    if arg
        # invalid instantiation, causing throw during inference
        Complex{String}
    end
end
function break_21369()
    try
        error("uhoh")
    catch
        eval(:(inf_error_21369(false)))
        bt = catch_backtrace()
        i = 1
        local fr
        while true
            fr = Base.StackTraces.lookup(bt[i])[end]
            if !fr.from_c && fr.func !== :error
                break
            end
            i += 1
        end
        @test fr.func === :break_21369
        rethrow()
    end
end
@test_throws ErrorException break_21369()  # not TypeError

# issue #17003
abstract type AArray_17003{T,N} end
AVector_17003{T} = AArray_17003{T,1}

struct Nable_17003{T}
end

struct NArray_17003{T,N} <: AArray_17003{Nable_17003{T},N}
end

NArray_17003(::Array{T,N}) where {T,N} = NArray_17003{T,N}()

gl_17003 = [1, 2, 3]

f2_17003(item::AVector_17003) = nothing
f2_17003(::Any) = f2_17003(NArray_17003(gl_17003))

@test f2_17003(1) === nothing

# issue #20847
function segfaultfunction_20847(A::Vector{NTuple{N, T}}) where {N, T}
    B = reshape(reinterpret(T, A), (N, length(A)))
    return nothing
end

tuplevec_20847 = Tuple{Float64, Float64}[(0.0,0.0), (1.0,0.0)]

for A in (1,)
    @test segfaultfunction_20847(tuplevec_20847) === nothing
end

# Issue #20902, check that this doesn't error.
@generated function test_20902()
    quote
        10 + 11
    end
end
@test length(code_typed(test_20902, (), optimize = false)) == 1
@test length(code_typed(test_20902, (), optimize = false)) == 1

# normalization of arguments with constant Types as parameters
g21771(T) = T
f21771(::Val{U}) where {U} = Tuple{g21771(U)}
@test @inferred(f21771(Val{Int}())) === Tuple{Int}
@test_throws ErrorException @inferred(f21771(Val{Union{}}()))
@test @inferred(f21771(Val{Integer}())) === Tuple{Integer}

# PR #28284, check that constants propagate through calls to new
struct t28284
    x::Int
end
f28284() = Val(t28284(1))
@inferred f28284()

# ...even if we have a non-bitstype
struct NonBitstype
    a::NTuple{N, Int} where N
    b::NTuple{N, Int} where N
end
function fNonBitsTypeConstants()
    val = NonBitstype((1,2),(3,4))
    Val((val.a[1],val.b[2]))
end
@test @inferred(fNonBitsTypeConstants()) === Val((1,4))

# missing method should be inferred as Union{}, ref https://github.com/JuliaLang/julia/issues/20033#issuecomment-282228948
@test Base.return_types(f -> f(1), (typeof((x::String) -> x),)) == Any[Union{}]

# issue #21653
# ensure that we don't try to resolve cycles using uncached edges
# but which also means we should still be storing the inference result from inferring the cycle
f21653() = f21653()
@test code_typed(f21653, Tuple{}, optimize=false)[1] isa Pair{CodeInfo, typeof(Union{})}
let meth = which(f21653, ())
    tt = Tuple{typeof(f21653)}
    mi = ccall(:jl_specializations_lookup, Any, (Any, Any), meth, tt)::Core.MethodInstance
    @test mi.cache.rettype === Union{}
end

# issue #22290
f22290() = return 3
for i in 1:3
    ir = sprint(io -> code_llvm(io, f22290, Tuple{}))
    @test occursin("julia_f22290", ir)
end

# constant inference of isdefined
let f(x) = isdefined(x, 2) ? 1 : ""
    @test Base.return_types(f, (Tuple{Int,Int},)) == Any[Int]
    @test Base.return_types(f, (Tuple{Int,},)) == Any[String]
end
let f(x) = isdefined(x, :re) ? 1 : ""
    @test Base.return_types(f, (ComplexF32,)) == Any[Int]
    @test Base.return_types(f, (Complex,)) == Any[Int]
end
let f(x) = isdefined(x, :NonExistentField) ? 1 : ""
    @test Base.return_types(f, (ComplexF32,)) == Any[String]
    @test Union{Int,String} <: Base.return_types(f, (AbstractArray,))[1]
end
mutable struct SometimesDefined
    x
    function SometimesDefined()
        v = new()
        if rand(Bool)
            v.x = 0
        end
        return v
    end
end
struct UnionIsdefinedA; x; end
struct UnionIsdefinedB; x; end
let isdefined_tfunc(@nospecialize xs...) =
        Compiler.isdefined_tfunc(Compiler.fallback_lattice, xs...)
    @test isdefined_tfunc(typeof(NamedTuple()), Const(0)) === Const(false)
    @test isdefined_tfunc(typeof(NamedTuple()), Const(1)) === Const(false)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(:a)) === Const(true)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(:b)) === Const(true)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(:c)) === Const(false)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(0)) === Const(false)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(1)) === Const(true)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(2)) === Const(true)
    @test isdefined_tfunc(typeof((a=1,b=2)), Const(3)) === Const(false)
    @test isdefined_tfunc(NamedTuple, Const(1)) == Bool
    @test isdefined_tfunc(NamedTuple, Symbol) == Bool
    @test Const(false) ⊑ isdefined_tfunc(NamedTuple{(:x,:y)}, Const(:z))
    @test Const(true) ⊑ isdefined_tfunc(NamedTuple{(:x,:y)}, Const(1))
    @test Const(false) ⊑ isdefined_tfunc(NamedTuple{(:x,:y)}, Const(3))
    @test Const(true) ⊑ isdefined_tfunc(NamedTuple{(:x,:y)}, Const(:y))

    @test isdefined_tfunc(ComplexF32, Const(())) === Union{}
    @test isdefined_tfunc(ComplexF32, Const(1)) === Const(true)
    @test isdefined_tfunc(ComplexF32, Const(2)) === Const(true)
    @test isdefined_tfunc(ComplexF32, Const(3)) === Const(false)
    @test isdefined_tfunc(ComplexF32, Const(0)) === Const(false)
    @test isdefined_tfunc(SometimesDefined, Const(:x)) == Bool
    @test isdefined_tfunc(SometimesDefined, Const(:y)) === Const(false)
    # a field of bits type is always defined, also if more is known about the object
    @test isdefined_tfunc(Const(Ref(1)), Const(:x)) === Const(true)
    @test isdefined_tfunc(PartialStruct(Compiler.fallback_lattice, Base.RefValue{Int}, Any[Int]), Const(:x)) === Const(true)
    @test isdefined_tfunc(Core.SimpleVector, Const(1)) === Const(false)
    @test Const(false) ⊑ isdefined_tfunc(Const(:x), Symbol)
    @test Const(false) ⊑ isdefined_tfunc(Const(:x), Const(:y))
    @test isdefined_tfunc(Module, Int) === Union{}
    @test isdefined_tfunc(Tuple{Any,Vararg{Any}}, Const(0)) === Const(false)
    @test isdefined_tfunc(Tuple{Any,Vararg{Any}}, Const(1)) === Const(true)
    @test isdefined_tfunc(Tuple{Any,Vararg{Any}}, Const(2)) === Bool
    @test isdefined_tfunc(Tuple{Any,Vararg{Any}}, Const(3)) === Bool
    @testset "isdefined check for `NamedTuple`s" begin
        # concrete `NamedTuple`s
        @test isdefined_tfunc(NamedTuple{(:x,:y),Tuple{Int,Int}}, Const(:x)) === Const(true)
        @test isdefined_tfunc(NamedTuple{(:x,:y),Tuple{Int,Int}}, Const(:y)) === Const(true)
        @test isdefined_tfunc(NamedTuple{(:x,:y),Tuple{Int,Int}}, Const(:z)) === Const(false)
        # non-concrete `NamedTuple`s
        @test isdefined_tfunc(NamedTuple{(:x,:y),<:Tuple{Int,Any}}, Const(:x)) === Const(true)
        @test isdefined_tfunc(NamedTuple{(:x,:y),<:Tuple{Int,Any}}, Const(:y)) === Const(true)
        @test isdefined_tfunc(NamedTuple{(:x,:y),<:Tuple{Int,Any}}, Const(:z)) === Const(false)
    end
    @test isdefined_tfunc(Union{UnionIsdefinedA,UnionIsdefinedB}, Const(:x)) === Const(true)
    @test isdefined_tfunc(Union{UnionIsdefinedA,UnionIsdefinedB}, Const(:y)) === Const(false)
    @test isdefined_tfunc(Union{UnionIsdefinedA,Nothing}, Const(:x)) === Bool
    @test isdefined_tfunc(Nothing, Any) === Const(false)
end

# https://github.com/aviatesk/JET.jl/issues/379
fJET379(x::Union{Complex{T}, T}) where T = isdefined(x, :im)
@test only(Base.return_types(fJET379)) === Bool

@noinline map3_22347(f, t::Tuple{}) = ()
@noinline map3_22347(f, t::Tuple) = (f(t[1]), map3_22347(f, Base.tail(t))...)
# issue #22347
let niter = 0
    map3_22347((1, 2, 3, 4)) do y
        niter += 1
        nothing
    end
    @test niter == 4
end

# issue #22875
let typeargs = Tuple{Type{Int},}
    @test only(Base.return_types((args...) -> one(args...), typeargs)) === Int
end
let typeargs = Tuple{Type{Int},Type{Int},Type{Int},Type{Int},Type{Int},Type{Int}}
    @test only(Base.return_types(promote_type, typeargs)) === Type{Int}
end

# demonstrate that inference can complete without waiting for MAX_TYPE_DEPTH
copy_dims_out(out) = ()
copy_dims_out(out, dim::Int, tail...) =  copy_dims_out((out..., dim), tail...)
copy_dims_out(out, dim::Colon, tail...) = copy_dims_out((out..., dim), tail...)
@test Base.return_types(copy_dims_out, (Tuple{}, Vararg{Union{Int,Colon}})) == Any[Tuple{}, Tuple{}, Tuple{}]
@test all(m -> 4 < length(Base.specializations(m)) < 15, methods(copy_dims_out)) # currently about 5

copy_dims_pair(out) = ()
copy_dims_pair(out, dim::Int, tail...) =  copy_dims_pair(out => dim, tail...)
copy_dims_pair(out, dim::Colon, tail...) = copy_dims_pair(out => dim, tail...)
@test Base.return_types(copy_dims_pair, (Tuple{}, Vararg{Union{Int,Colon}})) == Any[Tuple{}, Tuple{}, Tuple{}]
@test all(m -> 3 < length(Base.specializations(m)) < 15, methods(copy_dims_pair)) # currently about 5

# splatting an ::Any should still allow inference to use types of parameters preceding it
f22364(::Int, ::Any...) = 0
f22364(::String, ::Any...) = 0.0
g22364(x) = f22364(x, Any[[]][1]...)
@test @inferred(g22364(1)) === 0
@test @inferred(g22364("1")) === 0.0

function get_linfo(@nospecialize(f), @nospecialize(t))
    if isa(f, Core.Builtin)
        throw(ArgumentError("argument is not a generic function"))
    end
    # get the MethodInstance for the method match
    match = Base._which(Base.signature_type(f, t))
    precompile(match.spec_types)
    return Compiler.specialize_method(match)
end

function test_const_return(@nospecialize(f), @nospecialize(t), @nospecialize(val))
    interp = Compiler.NativeInterpreter()
    linfo = Compiler.getindex(Compiler.code_cache(interp), get_linfo(f, t))
    # If coverage is not enabled, make the check strict by requiring constant ABI
    # Otherwise, check the typed AST to make sure we return a constant.
    if Base.JLOptions().code_coverage == 0
        @test Compiler.invoke_api(linfo) == 2
    end
    if Compiler.invoke_api(linfo) == 2
        @test linfo.rettype_const == val
        return
    end
    ct = code_typed(f, t)
    @test length(ct) == 1
    ast = first(ct[1])
    ret_found = false
    for ex in ast.code::Vector{Any}
        if isa(ex, LineNumberNode)
            continue
        elseif isa(ex, ReturnNode)
            # multiple returns
            @test !ret_found
            ret_found = true
            ret = ex.val
            # return value mismatch
            @test ret === val || (isa(ret, QuoteNode) && (ret::QuoteNode).value === val)
            continue
        elseif isa(ex, Expr)
            if Compiler.is_meta_expr_head(ex.head)
                continue
            end
        end
        @test false context="Side effect expressions found $ex"
        return
    end
end

function find_call(code::Core.CodeInfo, @nospecialize(func), narg)
    for ex in code.code
        Meta.isexpr(ex, :(=)) && (ex = ex.args[2])
        isa(ex, Expr) || continue
        if ex.head === :call && length(ex.args) == narg
            farg = ex.args[1]
            if isa(farg, GlobalRef)
                if isdefined(farg.mod, farg.name) && isconst(farg.mod, farg.name)
                    farg = typeof(getfield(farg.mod, farg.name))
                end
            elseif isa(farg, Core.SSAValue)
                farg = Compiler.widenconst(code.ssavaluetypes[farg.id])
            elseif isa(farg, Core.BindingPartition)
                farg = typeof(Base.partition_restriction(farg))
            else
                farg = typeof(farg)
            end
            if farg === typeof(func)
                return true
            end
        end
    end
    return false
end

test_const_return(()->1, Tuple{}, 1)
test_const_return(()->sizeof(Int), Tuple{}, sizeof(Int))
test_const_return(()->sizeof(1), Tuple{}, sizeof(Int))
test_const_return(()->sizeof(DataType), Tuple{}, sizeof(DataType))
test_const_return(()->sizeof(1 < 2), Tuple{}, 1)
test_const_return(()->fieldtype(Dict{Int64,Nothing}, :age), Tuple{}, UInt)
test_const_return(@eval(()->Core.sizeof($(Array{Int,0}(undef)))), Tuple{}, 2 * sizeof(Int))
test_const_return(@eval(()->Core.sizeof($(Matrix{Float32}(undef, 2, 2)))), Tuple{}, 4 * sizeof(Int))
primitive type BitsizeofUInt17 17 end
# TODO: do we want to implement these?
# test_const_return(@eval(()->sizeof($(Array{Int,0}(undef)))), Tuple{}, sizeof(Int))
# test_const_return(@eval(()->sizeof($(Matrix{Float32}(undef, 2, 2)))), Tuple{}, 4 * 2 * 2)
# test_const_return(@eval(()->Core.sizeof($(Memory{Int}(undef, 0)))), Tuple{}, 0)

# Make sure Core.sizeof with a ::DataType as inferred input type is inferred but not constant.
function sizeof_typeref(typeref)
    return Core.sizeof(typeref[])
end
@test @inferred(sizeof_typeref(Ref{DataType}(Int))) == sizeof(Int)
@test find_call(only(code_typed(sizeof_typeref, (Ref{DataType},)))[1], Core.sizeof, 2)
# Make sure Core.bitsizeof with a ::DataType as inferred input type is inferred but not constant.
function bitsizeof_typeref(typeref)
    return Core.bitsizeof(typeref[])
end
@test bitsizeof_typeref(Ref{DataType}(BitsizeofUInt17)) == 17
let (src, rt) = only(code_typed(bitsizeof_typeref, (Ref{DataType},)))
    @test rt === Int
    @test find_call(src, Core.bitsizeof, 2)
end
# Constant `Vector` can be resized and shouldn't be optimized to a constant.
const constvec = [1, 2, 3]
@eval function sizeof_constvec()
    return sizeof($constvec)
end
@test @inferred(sizeof_constvec()) == sizeof(Int) * 3
push!(constvec, 10)
@test sizeof_constvec() == sizeof(Int) * 4

test_const_return(x->isdefined(x, :re), Tuple{ComplexF64}, true)

isdefined_f3(x) = isdefined(x, 3)
@test @inferred(isdefined_f3(())) == false
@test find_call(only(code_typed(isdefined_f3, Tuple{Tuple{Vararg{Int}}}))[1], isdefined, 3)

let isa_tfunc(@nospecialize xs...) =
        Compiler.isa_tfunc(Compiler.fallback_lattice, xs...)
    @test isa_tfunc(Array, Const(AbstractArray)) === Const(true)
    @test isa_tfunc(Array, Type{AbstractArray}) === Const(true)
    @test isa_tfunc(Array, Type{AbstractArray{Int}}) == Bool
    @test isa_tfunc(Array{Real}, Type{AbstractArray{Int}}) === Const(false)
    @test isa_tfunc(Array{Real, 2}, Const(AbstractArray{Real, 2})) === Const(true)
    @test isa_tfunc(Array{Real, 2}, Const(AbstractArray{Int, 2})) === Const(false)
    @test isa_tfunc(DataType, Int) === Union{}
    @test isa_tfunc(DataType, Const(Type{Int})) === Bool
    @test isa_tfunc(DataType, Const(Type{Array})) === Bool
    @test isa_tfunc(UnionAll, Const(Type{Int})) === Bool # could be improved
    @test isa_tfunc(UnionAll, Const(Type{Array})) === Bool
    @test isa_tfunc(Union, Const(Union{Float32, Float64})) === Bool
    @test isa_tfunc(Union, Type{Union}) === Const(true)
    @test isa_tfunc(typeof(Union{}), Const(Int)) === Const(false)
    @test isa_tfunc(typeof(Union{}), Const(Union{})) === Const(false)
    @test isa_tfunc(typeof(Union{}), typeof(Union{})) === Const(false)
    @test isa_tfunc(typeof(Union{}), Union{}) === Union{} # any result is ok
    @test isa_tfunc(typeof(Union{}), Type{typeof(Union{})}) === Const(true)
    @test isa_tfunc(typeof(Union{}), Const(typeof(Union{}))) === Const(true)
    let c = Conditional(#= slot =# 0, #= ssadef =# 0, Const(Union{}), Const(Union{}))
        @test isa_tfunc(c, Const(Bool)) === Const(true)
        @test isa_tfunc(c, Type{Bool}) === Const(true)
        @test isa_tfunc(c, Const(Real)) === Const(true)
        @test isa_tfunc(c, Type{Real}) === Const(true)
        @test isa_tfunc(c, Const(Signed)) === Const(false)
        @test isa_tfunc(c, Type{Complex}) === Const(false)
        @test isa_tfunc(c, Type{Complex{T}} where T) === Const(false)
    end
    @test isa_tfunc(Val{1}, Type{Val{T}} where T) === Bool
    @test isa_tfunc(Val{1}, DataType) === Bool
    @test isa_tfunc(Any, Const(Any)) === Const(true)
    @test isa_tfunc(Any, Union{}) === Union{} # any result is ok
    @test isa_tfunc(Any, Type{Union{}}) === Const(false)
    @test isa_tfunc(Union{Int64, Float64}, Type{Real}) === Const(true)
    @test isa_tfunc(Union{Int64, Float64}, Type{Integer}) === Bool
    @test isa_tfunc(Union{Int64, Float64}, Type{AbstractArray}) === Const(false)
end

let subtype_tfunc(@nospecialize xs...) =
        Compiler.subtype_tfunc(Compiler.fallback_lattice, xs...)
    @test subtype_tfunc(Type{<:Array}, Const(AbstractArray)) === Const(true)
    @test subtype_tfunc(Type{<:Array}, Type{AbstractArray}) === Const(true)
    @test subtype_tfunc(Type{<:Array}, Type{AbstractArray{Int}}) == Bool
    @test subtype_tfunc(Type{<:Array{Real}}, Type{AbstractArray{Int}}) === Bool # Union{} <: AbstractArray{Int}
    @test subtype_tfunc(Type{<:Array{Real, 2}}, Const(AbstractArray{Real, 2})) === Const(true)
    @test subtype_tfunc(Type{Array{Real, 2}}, Const(AbstractArray{Int, 2})) === Const(false)
    @test subtype_tfunc(DataType, Int) === Bool
    @test subtype_tfunc(DataType, Const(Type{Int})) === Bool
    @test subtype_tfunc(DataType, Const(Type{Array})) === Bool
    @test subtype_tfunc(UnionAll, Const(Type{Int})) === Bool
    @test subtype_tfunc(UnionAll, Const(Type{Array})) === Bool
    @test subtype_tfunc(Union, Const(Union{Float32, Float64})) === Bool
    @test subtype_tfunc(Union, Type{Union}) === Bool
    @test subtype_tfunc(Union{}, Const(Int)) === Const(true) # any result is ok
    @test subtype_tfunc(Union{}, Const(Union{})) === Const(true) # any result is ok
    @test subtype_tfunc(Union{}, typeof(Union{})) === Const(true) # any result is ok
    @test subtype_tfunc(Union{}, Union{}) === Const(true) # any result is ok
    @test subtype_tfunc(Union{}, Type{typeof(Union{})}) === Const(true) # any result is ok
    @test subtype_tfunc(Union{}, Const(typeof(Union{}))) === Const(true) # any result is ok
    @test subtype_tfunc(typeof(Union{}), Const(typeof(Union{}))) === Const(true) # Union{} <: typeof(Union{})
    @test subtype_tfunc(typeof(Union{}), Const(Int)) === Const(true) # Union{} <: Int
    @test subtype_tfunc(typeof(Union{}), Const(Union{})) === Const(true) # Union{} <: Union{}
    @test subtype_tfunc(typeof(Union{}), Type{typeof(Union{})}) === Const(true) # Union{} <: Union{}
    @test subtype_tfunc(typeof(Union{}), Type{typeof(Union{})}) === Const(true) # Union{} <: typeof(Union{})
    @test subtype_tfunc(typeof(Union{}), Type{Union{}}) === Const(true) # Union{} <: Union{}
    @test subtype_tfunc(Type{Union{}}, typeof(Union{})) === Const(true) # Union{} <: Union{}
    @test subtype_tfunc(Type{Union{}}, Const(typeof(Union{}))) === Const(true) # Union{} <: typeof(Union{})
    @test subtype_tfunc(Type{Union{}}, Const(Int)) === Const(true) # Union{} <: typeof(Union{})
    @test subtype_tfunc(Type{Union{}}, Any) === Const(true) # Union{} <: Any
    @test subtype_tfunc(Type{Union{}}, Union{Type{Int64}, Type{Float64}}) === Const(true)
    @test subtype_tfunc(Type{Union{}}, Union{Type{T}, Type{Float64}} where T) === Const(true)
    let c = Conditional(#= slot =# 0, #= ssadef =# 0, Const(Union{}), Const(Union{}))
        @test subtype_tfunc(c, Const(Bool)) === Const(true) # any result is ok
    end
    @test subtype_tfunc(Type{Val{1}}, Type{Val{T}} where T) === Bool
    @test subtype_tfunc(Type{Val{1}}, DataType) === Bool
    @test subtype_tfunc(Type, Type{Val{T}} where T) === Bool
    @test subtype_tfunc(Type{Val{T}} where T, Type) === Bool
    @test subtype_tfunc(Any, Const(Any)) === Const(true)
    @test subtype_tfunc(Type{Any}, Const(Any)) === Const(true)
    @test subtype_tfunc(Any, Union{}) === Bool # any result is ok
    @test subtype_tfunc(Type{Any}, Union{}) === Const(false) # any result is ok
    @test subtype_tfunc(Type, Union{}) === Bool # any result is ok
    @test subtype_tfunc(Type, Type{Union{}}) === Bool
    @test subtype_tfunc(Union{Type{Int64}, Type{Float64}}, Type{Real}) === Const(true)
    @test subtype_tfunc(Union{Type{Int64}, Type{Float64}}, Type{Integer}) === Bool
    @test subtype_tfunc(Union{Type{Int64}, Type{Float64}}, Type{AbstractArray}) === Const(false)
    @test subtype_tfunc(Type{<:Integer}, Type{String}) === Bool # Union{} <: String
    @test subtype_tfunc(Union{Type{Int}, typeof(Union{})}, Type{String}) === Bool # Union{} <: String
end

let egal_tfunc
    function egal_tfunc(a, b)
        𝕃 = Compiler.fallback_lattice
        r = Compiler.egal_tfunc(𝕃, a, b)
        @test r === Compiler.egal_tfunc(𝕃, b, a)
        return r
    end
    @test egal_tfunc(Const(12345.12345), Const(12344.12345 + 1)) == Const(true)
    @test egal_tfunc(Array, Const(Array)) === Const(false)
    @test egal_tfunc(Array, Type{Array}) === Const(false)
    @test egal_tfunc(Int, Int) == Bool
    @test egal_tfunc(Array, Array) == Bool
    @test egal_tfunc(Array, AbstractArray{Int}) == Bool
    @test egal_tfunc(Array{Real}, AbstractArray{Int}) === Const(false)
    @test egal_tfunc(Matrix{Real}, AbstractMatrix{Real}) === Bool
    @test egal_tfunc(Matrix{Real}, AbstractMatrix{Int}) === Const(false)
    @test egal_tfunc(DataType, Int) === Const(false)
    @test egal_tfunc(DataType, Const(Int)) === Bool
    @test egal_tfunc(DataType, Const(Array)) === Const(false)
    @test egal_tfunc(UnionAll, Const(Int)) === Const(false)
    @test egal_tfunc(UnionAll, Const(Array)) === Bool
    @test egal_tfunc(Union, Const(Union{Float32, Float64})) === Bool
    @test egal_tfunc(Const(Union{Float32, Float64}), Const(Union{Float32, Float64})) === Const(true)
    @test egal_tfunc(Type{Union{Float32, Float64}}, Type{Union{Float32, Float64}}) === Bool
    @test egal_tfunc(typeof(Union{}), typeof(Union{})) === Bool # could be improved
    @test egal_tfunc(Const(typeof(Union{})), Const(typeof(Union{}))) === Const(true)
    let c = Conditional(#= slot =# 0, #= ssadef =# 0, Const(Union{}), Const(Union{}))
        @test egal_tfunc(c, Const(Bool)) === Const(false)
        @test egal_tfunc(c, Type{Bool}) === Const(false)
        @test egal_tfunc(c, Const(Real)) === Const(false)
        @test egal_tfunc(c, Type{Real}) === Const(false)
        @test egal_tfunc(c, Const(Signed)) === Const(false)
        @test egal_tfunc(c, Type{Complex}) === Const(false)
        @test egal_tfunc(c, Type{Complex{T}} where T) === Const(false)
        @test egal_tfunc(c, Bool) === Bool
        @test egal_tfunc(c, Any) === Bool
    end
    let c = Conditional(#= slot =# 0, #= ssadef =# 0, Union{}, Const(Union{})) # === Const(false)
        @test egal_tfunc(c, Const(false)) === Conditional(c.slot, c.ssadef, c.elsetype, Union{})
        @test egal_tfunc(c, Const(true)) === Conditional(c.slot, c.ssadef, Union{}, c.elsetype)
        @test egal_tfunc(c, Const(nothing)) === Const(false)
        @test egal_tfunc(c, Int) === Const(false)
        @test egal_tfunc(c, Bool) === Bool
        @test egal_tfunc(c, Any) === Bool
    end
    let c = Conditional(#= slot =# 0, #= ssadef =# 0, Const(Union{}), Union{}) # === Const(true)
        @test egal_tfunc(c, Const(false)) === Conditional(c.slot, c.ssadef, Union{}, c.thentype)
        @test egal_tfunc(c, Const(true)) === Conditional(c.slot, c.ssadef, c.thentype, Union{})
        @test egal_tfunc(c, Const(nothing)) === Const(false)
        @test egal_tfunc(c, Int) === Const(false)
        @test egal_tfunc(c, Bool) === Bool
        @test egal_tfunc(c, Any) === Bool
    end
    @test egal_tfunc(Type{Val{1}}, Type{Val{T}} where T) === Bool
    @test egal_tfunc(Type{Val{1}}, DataType) === Bool
    @test egal_tfunc(Const(Any), Const(Any)) === Const(true)
    @test egal_tfunc(Any, Union{}) === Const(false) # any result is ok
    @test egal_tfunc(Type{Any}, Type{Union{}}) === Const(false)
    @test egal_tfunc(Union{Int64, Float64}, Real) === Bool
    @test egal_tfunc(Union{Int64, Float64}, Integer) === Bool
    @test egal_tfunc(Union{Int64, Float64}, AbstractArray) === Const(false)
end
egal_conditional_lattice1(x, y) = x === y ? "" : 1
egal_conditional_lattice2(x, y) = x + x === y ? "" : 1
egal_conditional_lattice3(x, y) = x === y + y ? "" : 1
@test Base.return_types(egal_conditional_lattice1, (Int64, Int64)) == Any[Union{Int, String}]
@test Base.return_types(egal_conditional_lattice1, (Int32, Int64)) == Any[Int]
@test Base.return_types(egal_conditional_lattice2, (Int64, Int64)) == Any[Union{Int, String}]
@test Base.return_types(egal_conditional_lattice2, (Int32, Int64)) == Any[Int]
@test Base.return_types(egal_conditional_lattice3, (Int64, Int64)) == Any[Union{Int, String}]
@test Base.return_types(egal_conditional_lattice3, (Int32, Int64)) == Any[Int]

let nfields_tfunc(@nospecialize xs...) =
        Compiler.nfields_tfunc(Compiler.fallback_lattice, xs...)
    sizeof_tfunc(@nospecialize xs...) =
        Compiler.sizeof_tfunc(Compiler.fallback_lattice, xs...)
    bitsizeof_tfunc(@nospecialize xs...) =
        Compiler.bitsizeof_tfunc(Compiler.fallback_lattice, xs...)
    sizeof_nothrow(@nospecialize xs...) =
        Compiler.sizeof_nothrow(xs...)
    @test sizeof_tfunc(Const(Ptr)) === sizeof_tfunc(Union{Ptr, Int, Type{Ptr{Int8}}, Type{Int}}) === Const(Sys.WORD_SIZE ÷ 8)
    @test sizeof_tfunc(Type{Ptr}) === Const(sizeof(Ptr))
    @test bitsizeof_tfunc(Type{BitsizeofUInt17}) === Const(17)
    @test bitsizeof_tfunc(DataType) === Int
    @test bitsizeof_tfunc(Core.TypeEgal{BitsizeofUInt17}) === Const(17)
    @test bitsizeof_tfunc(BitsizeofUInt17) === Const(17)
    @test bitsizeof_tfunc(Const(0x01)) === Const(8)
    @test bitsizeof_tfunc(Const(Pair{Int32,Int16})) === Int
    @test bitsizeof_tfunc(Core.TypeEgal{Union{Int8,Int16}}) === Int
    @test bitsizeof_tfunc(Tuple{Int}) === Int
    bitsizeof_nothrow(@nospecialize xs...) = Compiler.bitsizeof_nothrow(xs...)
    @test bitsizeof_nothrow(Const(Int))
    @test bitsizeof_nothrow(Const(1.0))
    @test bitsizeof_nothrow(Core.TypeEgal{BitsizeofUInt17})
    @test bitsizeof_nothrow(Union{Int8, Ptr, Core.TypeEgal{Float32}})
    @test !bitsizeof_nothrow(Type{BitsizeofUInt17})
    @test !bitsizeof_nothrow(Const(Ptr))
    @test !bitsizeof_nothrow(Core.TypeEgal{Ptr})
    @test !bitsizeof_nothrow(Const(Pair{Int32,Int16}))
    @test !bitsizeof_nothrow(Core.TypeEgal{Tuple{Int}})
    @test !bitsizeof_nothrow(Core.TypeEgal{Union{Int8,Int16}})
    @test !bitsizeof_nothrow(Const("abc"))
    @test !bitsizeof_nothrow(String)
    @test !bitsizeof_nothrow(Union{Int, String})
    @test !bitsizeof_nothrow(DataType)
    @test !bitsizeof_nothrow(Any)
    @test !sizeof_nothrow(Union{Ptr, Int, Type{Ptr{Int8}}, Type{Int}})
    @test sizeof_nothrow(Union{Ptr, Int, Core.TypeEgal{Ptr{Int8}}, Core.TypeEgal{Int}})
    @test sizeof_nothrow(Const(Ptr))
    @test !sizeof_nothrow(Type{Ptr})
    @test sizeof_nothrow(Core.TypeEgal{Ptr})
    @test !sizeof_nothrow(Type{Union{Ptr{Int}, Int}})
    @test sizeof_nothrow(Core.TypeEgal{Union{Ptr{Int}, Int}})
    @test !sizeof_nothrow(Const(Tuple))
    @test !sizeof_nothrow(Type{Vector{Int}})
    @test sizeof_nothrow(Core.TypeEgal{Vector{Int}})
    @test !sizeof_nothrow(Type{Union{Int, String}})
    @test sizeof_nothrow(String)
    @test !sizeof_nothrow(Type{String})
    @test sizeof_tfunc(Type{Union{Int64, Int32}}) == Const(Core.sizeof(Union{Int64, Int32}))
    let PT = Core.PartialStruct(Compiler.fallback_lattice, Tuple{Int64,UInt64}, Any[Const(10), UInt64])
        @test sizeof_tfunc(PT) === Const(16)
        @test nfields_tfunc(PT) === Const(2)
        @test sizeof_nothrow(PT)
    end
    @test nfields_tfunc(Type) === Int
    @test nfields_tfunc(Number) === Int
    @test nfields_tfunc(Int) === Const(0)
    @test nfields_tfunc(Complex) === Const(2)
    # only the egality kind `TypeEgal{X}` pins the value to exactly `X` (#61323)
    @test nfields_tfunc(Type{Type{Int}}) === Int
    @test nfields_tfunc(Core.TypeEgal{Type{Int}}) === Const(nfields(Type{Int}))
    @test nfields_tfunc(UnionAll) === Const(2)
    @test nfields_tfunc(DataType) === Const(nfields(DataType))
    @test nfields_tfunc(Type{Int}) === Int
    @test nfields_tfunc(Core.TypeEgal{Int}) === Const(nfields(DataType))
    @test nfields_tfunc(Type{Integer}) === Int
    @test nfields_tfunc(Core.TypeEgal{Integer}) === Const(nfields(DataType))
    @test nfields_tfunc(Type{Complex}) === Int
    @test nfields_tfunc(typeof(Union{})) === Const(0)
    # `Type{Union{}}` stays egality-pinned (unique bottom object, see `isconstType`);
    # `TypeEgal{Union{}}` normalizes to `typeof(Union{})` at construction
    @test nfields_tfunc(Type{Union{}}) === Const(0)
    @test Core.TypeEgal{Union{}} === typeof(Union{})
    @test nfields_tfunc(Core.TypeEgal{Union{}}) === Const(0)
    @test nfields_tfunc(Tuple{Int, Vararg{Int}}) === Int
    @test nfields_tfunc(Tuple{Int, Integer}) === Const(2)
    @test nfields_tfunc(Union{Tuple{Int, Float64}, Tuple{Int, Int}}) === Const(2)
    @test nfields_tfunc(@NamedTuple{a::Int,b::Integer}) === Const(2)
    @test nfields_tfunc(NamedTuple{(:a,:b),T} where T<:Tuple{Int,Integer}) === Const(2)
    @test nfields_tfunc(NamedTuple{(:a,:b)}) === Const(2)
    @test nfields_tfunc(NamedTuple{names,Tuple{Any,Any}} where names) === Const(2)
    @test nfields_tfunc(Union{NamedTuple{(:a,:b)},NamedTuple{(:c,:d)}}) === Const(2)
end

let typeof_tfunc(@nospecialize xs...) =
        Compiler.typeof_tfunc(Compiler.fallback_lattice, xs...)
    @test typeof_tfunc(Tuple{Vararg{Int}}) == Type{Tuple{Vararg{Int,N}}} where N
    @test typeof_tfunc(Tuple{Any}) == Type{<:Tuple{Any}}
    @test typeof_tfunc(Type{Array}) === DataType
    @test typeof_tfunc(Type{<:Array}) === DataType
    @test typeof_tfunc(Array{Int}) == Type{Array{Int,N}} where N
    @test typeof_tfunc(AbstractArray{Int}) == Type{<:AbstractArray{Int,N}} where N
    @test typeof_tfunc(Union{<:T, <:Real} where T<:Complex) == Union{Type{Complex{T}} where T<:Real, Type{<:Real}}
end

f_typeof_tfunc(x) = typeof(x)
@test Base.return_types(f_typeof_tfunc, (Union{<:T, Int} where T<:Complex,)) == Any[Union{Core.TypeEgal{Int}, Type{Complex{T}} where T<:Real}]

# memoryref_tfunc, memoryrefget_tfunc, memoryrefset!_tfunc, memoryref_isassigned, memoryrefoffset_tfunc
let memoryref_tfunc(@nospecialize xs...) = Compiler.memoryref_tfunc(Compiler.fallback_lattice, xs...)
    memoryrefget_tfunc(@nospecialize xs...) = Compiler.memoryrefget_tfunc(Compiler.fallback_lattice, xs...)
    memoryref_isassigned_tfunc(@nospecialize xs...) = Compiler.memoryref_isassigned_tfunc(Compiler.fallback_lattice, xs...)
    memoryrefset!_tfunc(@nospecialize xs...) = Compiler.memoryrefset!_tfunc(Compiler.fallback_lattice, xs...)
    memoryrefoffset_tfunc(@nospecialize xs...) = Compiler.memoryrefoffset_tfunc(Compiler.fallback_lattice, xs...)
    interp = Compiler.NativeInterpreter()
    builtin_tfunction(@nospecialize xs...) = Compiler.builtin_tfunction(interp, xs..., nothing)
    @test memoryref_tfunc(Memory{Int}) == MemoryRef{Int}
    @test memoryref_tfunc(Memory{Integer}) == MemoryRef{Integer}
    @test memoryref_tfunc(MemoryRef{Int}, Int) == MemoryRef{Int}
    @test memoryref_tfunc(MemoryRef{Int}, Vararg{Int}) == MemoryRef{Int}
    @test memoryref_tfunc(MemoryRef{Int}, Int, Symbol) == Union{}
    @test memoryref_tfunc(MemoryRef{Int}, Int, Bool) == MemoryRef{Int}
    @test memoryref_tfunc(MemoryRef{Int}, Int, Vararg{Bool}) == MemoryRef{Int}
    @test memoryref_tfunc(Memory{Int}, Int) == MemoryRef{Int}
    @test memoryref_tfunc(Memory{Int}, Int, Symbol) == Union{}
    @test memoryref_tfunc(Memory{Int}, Int, Bool) == MemoryRef{Int}
    @test memoryref_tfunc(Memory{Int}, Int, Vararg{Bool}) == MemoryRef{Int}
    @test memoryref_tfunc(Any, Any, Any) == GenericMemoryRef
    @test memoryref_tfunc(Any, Any) == GenericMemoryRef
    @test memoryref_tfunc(Any) == GenericMemoryRef
    @test memoryrefget_tfunc(MemoryRef{Int}, Symbol, Bool) === Int
    @test memoryrefget_tfunc(MemoryRef{Int}, Any, Any) === Int
    @test memoryrefget_tfunc(MemoryRef{<:Integer}, Symbol, Bool) === Integer
    @test memoryrefget_tfunc(GenericMemoryRef, Symbol, Bool) === Any
    @test memoryrefget_tfunc(GenericMemoryRef{:not_atomic}, Symbol, Bool) === Any
    @test memoryrefget_tfunc(Vector{Int}, Symbol, Bool) === Union{}
    @test memoryrefget_tfunc(String, Symbol, Bool) === Union{}
    @test memoryrefget_tfunc(MemoryRef{Int}, String, Bool) === Union{}
    @test memoryrefget_tfunc(MemoryRef{Int}, Symbol, String) === Union{}
    @test memoryrefget_tfunc(Any, Any, Any) === Any
    @test builtin_tfunction(Core.memoryrefget, Any[MemoryRef{Int}, Vararg{Any}]) == Int
    @test builtin_tfunction(Core.memoryrefget, Any[MemoryRef{Int}, Symbol, Bool, Vararg{Bool}]) == Int
    @test memoryref_isassigned_tfunc(MemoryRef{Any}, Symbol, Bool) === Bool
    @test memoryref_isassigned_tfunc(MemoryRef{Any}, Any, Any) === Bool
    @test memoryref_isassigned_tfunc(MemoryRef{<:Integer}, Symbol, Bool) === Bool
    @test memoryref_isassigned_tfunc(GenericMemoryRef, Symbol, Bool) === Bool
    @test memoryref_isassigned_tfunc(GenericMemoryRef{:not_atomic}, Symbol, Bool) === Bool
    @test memoryref_isassigned_tfunc(Vector{Int}, Symbol, Bool) === Union{}
    @test memoryref_isassigned_tfunc(String, Symbol, Bool) === Union{}
    @test memoryref_isassigned_tfunc(MemoryRef{Int}, String, Bool) === Union{}
    @test memoryref_isassigned_tfunc(MemoryRef{Int}, Symbol, String) === Union{}
    @test memoryref_isassigned_tfunc(Any, Any, Any) === Bool
    @test builtin_tfunction(Core.memoryref_isassigned, Any[MemoryRef{Int}, Vararg{Any}]) == Bool
    @test builtin_tfunction(Core.memoryref_isassigned, Any[MemoryRef{Int}, Symbol, Bool, Vararg{Bool}]) == Bool
    @test memoryrefset!_tfunc(MemoryRef{Int}, Int, Symbol, Bool) === Int
    let ua = MemoryRef{<:Integer}
        @test memoryrefset!_tfunc(ua, Int, Symbol, Bool) === Int
    end
    @test memoryrefset!_tfunc(GenericMemoryRef, Int, Symbol, Bool) === Int
    @test memoryrefset!_tfunc(GenericMemoryRef{:not_atomic}, Int, Symbol, Bool) === Int
    @test memoryrefset!_tfunc(Any, Int, Symbol, Bool) === Int
    @test memoryrefset!_tfunc(MemoryRef{String}, Int, Symbol, Bool) === Union{}
    @test memoryrefset!_tfunc(String, Char, Symbol, Bool) === Union{}
    @test memoryrefset!_tfunc(MemoryRef{Int}, Any, Symbol, Bool) === Any # could improve this to Int
    @test memoryrefset!_tfunc(MemoryRef{Int}, Any, Any, Any) === Any # could improve this to Int
    @test memoryrefset!_tfunc(GenericMemoryRef{:not_atomic}, Any, Any, Any) === Any
    @test memoryrefset!_tfunc(GenericMemoryRef, Any, Any, Any) === Any
    @test memoryrefset!_tfunc(Any, Any, Any, Any) === Any
    @test builtin_tfunction(Core.memoryrefset!, Any[MemoryRef{Int}, Vararg{Any}]) == Any
    @test builtin_tfunction(Core.memoryrefset!, Any[MemoryRef{Int}, Vararg{Symbol}]) == Union{}
    @test builtin_tfunction(Core.memoryrefset!, Any[MemoryRef{Int}, Any, Symbol, Vararg{Bool}]) === Any # could improve this to Int
    @test builtin_tfunction(Core.memoryrefset!, Any[MemoryRef{Int}, Any, Symbol, Bool, Vararg{Any}]) === Any # could improve this to Int
    @test memoryrefoffset_tfunc(MemoryRef) == memoryrefoffset_tfunc(GenericMemoryRef) == Int
    @test memoryrefoffset_tfunc(Memory) == memoryrefoffset_tfunc(GenericMemory) == Union{}
    @test builtin_tfunction(Core.memoryrefoffset, Any[Vararg{MemoryRef}]) == Int
    @test builtin_tfunction(Core.memoryrefoffset, Any[Vararg{Any}]) == Int
    @test builtin_tfunction(Core.memoryrefoffset, Any[Vararg{Memory}]) == Union{}
end

# Byte access types come from the requested type/value, rather than the storage element type.
@testset "MemoryRef byte access inference" begin
    loadbytes(args...) = Compiler.unsafe_memoryrefload_tfunc(Compiler.fallback_lattice, args...)
    storebytes(args...) = Compiler.unsafe_memoryrefstore!_tfunc(Compiler.fallback_lattice, args...)
    @test loadbytes(MemoryRef{UInt8}, Const(Int32), Int, Bool) === Int32
    @test loadbytes(MemoryRef{UInt8}, Type{ComplexF64}, Const(1), Bool) === ComplexF64
    @test loadbytes(MemoryRef{UInt8}, Const(String), Int, Bool) === Union{}
    W = Union{T,U} where {T<:Int32,U<:Int32}
    @test loadbytes(MemoryRef{UInt8}, Type{W}, Int, Bool) == Int32
    @test loadbytes(MemoryRef{UInt8}, Core.TypeEgal{W}, Int, Bool) === Union{}
    @test storebytes(MemoryRef{UInt8}, Int32, Int, Bool) === Int32
    @test storebytes(MemoryRef{UInt8}, Const(Int32(7)), Int, Bool) === Const(Int32(7))
    @test storebytes(MemoryRef{UInt8}, String, Int, Bool) === Union{}
    for f in (Core.unsafe_memoryrefload, Core.unsafe_memoryrefstore!)
        value = f === Core.unsafe_memoryrefload ? Const(Int32) : Int32
        @test Compiler.builtin_nothrow(Compiler.fallback_lattice, f,
                                      Any[MemoryRef{UInt8}, value, Int, Const(false)], Int32)
        @test !Compiler.builtin_nothrow(Compiler.fallback_lattice, f,
                                       Any[MemoryRef{Any}, value, Int, Const(false)], Int32)
    end
    @test Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.unsafe_memoryrefload,
                                  Any[MemoryRef{UInt8}, Core.TypeEgal{Int32}, Int, Const(false)], Int32)
    @test !Compiler.builtin_nothrow(Compiler.fallback_lattice, Core.unsafe_memoryrefload,
                                   Any[MemoryRef{UInt8}, Type{Int32}, Int, Const(false)], Int32)
end

let tuple_tfunc(@nospecialize xs...) =
        Compiler.tuple_tfunc(Compiler.fallback_lattice, Any[xs...])
    # only the egality kind `TypeEgal{X}` pins the element's `typeof` (#61323)
    @test Compiler.widenconst(tuple_tfunc(Type{Int})) === Tuple{Type}
    @test Compiler.widenconst(tuple_tfunc(Core.TypeEgal{Int})) === Tuple{DataType}
    # https://github.com/JuliaLang/julia/issues/44705
    @test tuple_tfunc(Union{Type{Int32},Type{Int64}}) === Tuple{Type}
    @test tuple_tfunc(DataType) === Tuple{DataType}
    @test tuple_tfunc(UnionAll) === Tuple{UnionAll}
    # the element type of a trailing `Vararg` gets the same rewrite
    @test tuple_tfunc(Vararg{Type{Int}}) === Tuple{Vararg{Type}}
    @test tuple_tfunc(Vararg{Core.TypeEgal{Int}}) === Tuple{Vararg{DataType}}
    @test tuple_tfunc(Int, Vararg{Union{Int,Type{Int}}, 2}) === Tuple{Int, Vararg{Union{Int,Type}, 2}}
    # and a `PartialStruct` keeps its trailing `Vararg` field in sync with its type
    let a = tuple_tfunc(Const(1), Vararg{Type{Vector}}), b = tuple_tfunc(Const(1), Vararg{Type})
        @test a isa Core.PartialStruct && a.fields[end] === Vararg{Type}
        @test Compiler.is_lattice_equal(Compiler.fallback_lattice, a, b)
    end
end
tuple_splat_isa(v::Vector{Type{Int}}) = tuple(v...) isa Tuple{Vararg{Type{Int}}}
@test !tuple_splat_isa(Type{Int}[Int, Int])

function f23024(::Type{T}, ::Int) where T
    1 + 1
end
v23024 = 0
g23024(TT::Tuple{DataType}) = f23024(TT[1], v23024)
@test Base.return_types(f23024, (DataType, Any)) == Any[Int]
@test Base.return_types(g23024, (Tuple{DataType},)) == Any[Int]
@test g23024((UInt8,)) === 2

@test !Compiler.isconstType(Type{typeof(Union{})}) # could be Core.TypeofBottom or Type{Union{}} at runtime
let 𝕃 = Compiler.fallback_lattice, t = Type{Core.TypeofBottom}
    # only `Core.TypeofBottom` has a `name`, and only `Type{Union{}}` has a `T`
    @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:name)) === Compiler.Const(Core.TypeofBottom.name)
    @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:T)) === Compiler.Const(Union{})
    @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:var)) === TypeVar
    @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:a)) === Union{}
    @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:foo)) === Union{}
    @test !Compiler.getfield_nothrow(𝕃, t, Compiler.Const(:name), true)
    @test !Compiler.getfield_nothrow(𝕃, t, Compiler.Const(:T), true)
end
@noinline call_type_bottom(f, @nospecialize(x)) = f(Base.inferencebarrier(x)::Type{Core.TypeofBottom})
let getT(x) = getfield(x, :T), getname(x) = getfield(x, :name), getfield1(x) = getfield(x, 1)
    @test call_type_bottom(getT, Type{Union{}}) === Union{}
    @test call_type_bottom(getfield1, Type{Union{}}) === Union{}
    @test_throws FieldError call_type_bottom(getname, Type{Union{}})
    @test_throws FieldError call_type_bottom(getT, Core.TypeofBottom)
    @test call_type_bottom(getfield1, Core.TypeofBottom) === Core.TypeofBottom.name
    @test call_type_bottom(getname, Core.TypeofBottom) === Core.TypeofBottom.name
    @test call_type_bottom(getfield1, Type{S} where S<:Union{}) isa TypeVar
end
# values of `Type{typeof(Union{})}` include `UnionAll` spellings (#33136) and the
# `TypeEq` `Type{Union{}}`, so `supertype(::UnionAll)` and `supertype(::TypeEq)` are
# applicable too; the egal-pinned type stays precise
@test Base.return_types(supertype, (Type{typeof(Union{})},)) == Any[Core.TypeEgal{Core.AnyType}, Any, Type{Core.AnyType}]
@test Base.return_types(supertype, (Core.TypeEgal{typeof(Union{})},)) == Any[Core.TypeEgal{Core.AnyType}]

# issue #23685
struct Node23685{T}
end
@inline function update23685!(::Node23685{T}) where T
    convert(Node23685{T}, Node23685{Float64}())
end
h23685 = Node23685{Float64}()
f23685() = update23685!(h23685)
@test f23685() === h23685

let c(::Type{T}, x) where {T<:Array} = T,
    f() = c(Vector{Any[Int][1]}, [1])
    @test f() === Vector{Int}
end

# issue #13183
_false13183 = false
gg13183(x::X...) where {X} = (_false13183 ? gg13183(x, x) : 0)
@test gg13183(5) == 0

# test the external OptimizationState constructor
let linfo = get_linfo(Base.convert, Tuple{Type{Int64}, Int32}),
    world = UInt(23) # some small-numbered world that should be valid
    interp = Compiler.NativeInterpreter()
    opt = Compiler.OptimizationState(linfo, interp)
    # make sure the state of the properties look reasonable
    @test opt.src !== linfo.def.source
    @test length(opt.src.slotflags) == linfo.def.nargs <= length(opt.src.slotnames)
    @test opt.src.ssavaluetypes isa Vector{Any}
    @test opt.mod === Base
end

# approximate static parameters due to unions
let T1 = Array{Float64}, T2 = Array{_1,2} where _1
    inference_test_copy(a::T) where {T<:Array} = ccall(:array_copy_like, Ref{T}, (Any,), a)
    rt = Base.return_types(inference_test_copy, (Union{T1,T2},))[1]
    @test rt >: T1 && rt >: T2

    el(x::T) where {T} = eltype(T)
    rt = Base.return_types(el, (Union{T1,Array{Float32,2}},))[1]
    @test rt >: Union{Type{Float64}, Type{Float32}}

    g(x::Ref{T}) where {T} = T
    rt = Base.return_types(g, (Union{Ref{Array{Float64}}, Ref{Array{Float32}}},))[1]
    @test rt >: Union{Type{Array{Float64}}, Type{Array{Float32}}}
end

# Demonstrate IPO constant propagation (#24362)
f_constant(x) = convert(Int, x)
g_test_constant() = (f_constant(3) == 3 && f_constant(4) == 4 ? true : "BAD")
@test @inferred g_test_constant()

f_pure_add() = (1 + 1 == 2) ? true : "FAIL"
@test @inferred f_pure_add()

using Core: Const
mutable struct ARef{T}
    @atomic x::T
end
let getfield_tfunc(@nospecialize xs...) =
        Compiler.getfield_tfunc(Compiler.fallback_lattice, xs...)

    # inference of `T.mutable`
    @test getfield_tfunc(Const(Int.name), Const(:flags)) == Const(0x4)
    @test getfield_tfunc(Const(Vector{Int}.name), Const(:flags)) == Const(0x2)
    @test getfield_tfunc(Core.TypeName, Const(:flags)) == UInt8

    # getfield on abstract named tuples. issue #32698
    @test getfield_tfunc(NamedTuple{(:id, :y), T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Const(:y)) == Union{Missing, Float64}
    @test getfield_tfunc(NamedTuple{(:id, :y), T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Const(2)) == Union{Missing, Float64}
    @test getfield_tfunc(NamedTuple{(:id, :y), T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Symbol) == Union{Missing, Float64, Int}
    @test getfield_tfunc(NamedTuple{<:Any, T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Symbol) == Union{Missing, Float64, Int}
    @test getfield_tfunc(NamedTuple{<:Any, T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Int) == Union{Missing, Float64, Int}
    @test getfield_tfunc(NamedTuple{<:Any, T} where {T <: Tuple{Int, Union{Float64, Missing}}},
                         Const(:x)) == Union{Missing, Float64, Int}

    @test getfield_tfunc(ARef{Int},Const(:x),Symbol) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Bool) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Symbol,Bool) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Symbol,Vararg{Symbol}) === Int # `Vararg{Symbol}` might be empty
    @test getfield_tfunc(ARef{Int},Const(:x),Vararg{Symbol}) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Any,) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Any,Any) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Any,Vararg{Any}) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Vararg{Any}) === Int
    @test getfield_tfunc(ARef{Int},Const(:x),Int) === Union{}
    @test getfield_tfunc(ARef{Int},Const(:x),Bool,Symbol) === Union{}
    @test getfield_tfunc(ARef{Int},Const(:x),Symbol,Symbol) === Union{}
    @test getfield_tfunc(ARef{Int},Const(:x),Bool,Bool) === Union{}
end

using Core: Const, PartialStruct
mutable struct XY{X,Y}
    x::X
    y::Y
end
mutable struct ABCDconst
    const a
    const b::Int
    c
    const d::Union{Int,Nothing}
end
mutable struct UndefConstField
    const x
    UndefConstField() = new()
end
let setfield!_tfunc(@nospecialize xs...) =
        Compiler.setfield!_tfunc(Compiler.fallback_lattice, xs...)
    @test setfield!_tfunc(Base.RefValue{Int}, Const(:x), Int) === Int
    @test setfield!_tfunc(Base.RefValue{Int}, Const(:x), Int, Symbol) === Int
    @test setfield!_tfunc(Base.RefValue{Int}, Const(1), Int) === Int
    @test setfield!_tfunc(Base.RefValue{Int}, Const(1), Int, Symbol) === Int
    @test setfield!_tfunc(Base.RefValue{Int}, Int, Int) === Int
    @test setfield!_tfunc(Base.RefValue{Any}, Const(:x), Int) === Int
    @test setfield!_tfunc(Base.RefValue{Any}, Const(:x), Int, Symbol) === Int
    @test setfield!_tfunc(Base.RefValue{Any}, Const(1), Int) === Int
    @test setfield!_tfunc(Base.RefValue{Any}, Const(1), Int, Symbol) === Int
    @test setfield!_tfunc(Base.RefValue{Any}, Int, Int) === Int
    @test setfield!_tfunc(XY{Any,Any}, Const(1), Int) === Int
    @test setfield!_tfunc(XY{Any,Any}, Const(2), Float64) === Float64
    @test setfield!_tfunc(XY{Int,Float64}, Const(1), Int) === Int
    @test setfield!_tfunc(XY{Int,Float64}, Const(2), Float64) === Float64
    @test setfield!_tfunc(ABCDconst, Const(:c), Any) === Any
    @test setfield!_tfunc(ABCDconst, Const(3), Any) === Any
    @test setfield!_tfunc(ABCDconst, Symbol, Any) === Any
    @test setfield!_tfunc(PartialStruct(Compiler.fallback_lattice, ABCDconst, Any[Const(42), Int, Any, Union{Int,Nothing}]), Const(:a), Int) === Union{}
    @test setfield!_tfunc(ABCDconst, Int, Any) === Any
    @test setfield!_tfunc(Union{Base.RefValue{Any},Some{Any}}, Const(:x), Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue,Some{Any}}, Const(:x), Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue{Any},Some{Any}}, Const(1), Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue,Some{Any}}, Const(1), Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue{Any},Some{Any}}, Symbol, Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue,Some{Any}}, Symbol, Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue{Any},Some{Any}}, Int, Int) === Int
    @test setfield!_tfunc(Union{Base.RefValue,Some{Any}}, Int, Int) === Int
    @test setfield!_tfunc(Any, Symbol, Int) === Int
    @test setfield!_tfunc(Any, Int, Int) === Int
    @test setfield!_tfunc(Any, Any, Int) === Int
    @test setfield!_tfunc(Base.RefValue{Int}, Const(:x), Float64) === Union{}
    @test setfield!_tfunc(Base.RefValue{Int}, Const(:x), Float64, Symbol) === Union{}
    @test setfield!_tfunc(Base.RefValue{Int}, Const(1), Float64) === Union{}
    @test setfield!_tfunc(Base.RefValue{Int}, Const(1), Float64, Symbol) === Union{}
    @test setfield!_tfunc(Base.RefValue{Int}, Int, Float64) === Union{}
    @test setfield!_tfunc(Base.RefValue{Any}, Const(:y), Int) === Union{}
    @test setfield!_tfunc(Base.RefValue{Any}, Const(:y), Int, Bool) === Union{}
    @test setfield!_tfunc(Base.RefValue{Any}, Const(2), Int) === Union{}
    @test setfield!_tfunc(Base.RefValue{Any}, Const(2), Int, Bool) === Union{}
    @test setfield!_tfunc(Base.RefValue{Any}, String, Int) === Union{}
    @test setfield!_tfunc(Some{Any}, Const(:value), Int) === Union{}
    @test setfield!_tfunc(Some, Const(:value), Int) === Union{}
    @test setfield!_tfunc(Some{Any}, Const(1), Int) === Union{}
    @test setfield!_tfunc(Some, Const(1), Int) === Union{}
    @test setfield!_tfunc(Some{Any}, Symbol, Int) === Union{}
    @test setfield!_tfunc(Some, Symbol, Int) === Union{}
    @test setfield!_tfunc(Some{Any}, Int, Int) === Union{}
    @test setfield!_tfunc(Some, Int, Int) === Union{}
    @test setfield!_tfunc(Const(@__MODULE__), Const(:v), Int) === Union{}
    @test setfield!_tfunc(Const(@__MODULE__), Int, Int) === Union{}
    @test setfield!_tfunc(Module, Const(:v), Int) === Union{}
    @test setfield!_tfunc(Union{Module,Base.RefValue{Any}}, Const(:v), Int) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(:a), Any) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(:b), Any) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(:d), Any) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(1), Any) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(2), Any) === Union{}
    @test setfield!_tfunc(ABCDconst, Const(4), Any) === Union{}
    # a `const` field of a constant object can't be written either, although its value is
    # known, and a write to another field is checked against its declared type only
    let obj = ABCDconst(1, 2, 3, 4)
        @test setfield!_tfunc(Const(obj), Const(:a), Any) === Union{}
        @test setfield!_tfunc(Const(obj), Const(:b), Int) === Union{}
        @test setfield!_tfunc(Const(obj), Const(:d), Int) === Union{}
        @test setfield!_tfunc(Const(obj), Const(1), Any) === Union{}
        @test setfield!_tfunc(Const(obj), Const(2), Int) === Union{}
        @test setfield!_tfunc(Const(obj), Const(4), Int) === Union{}
        @test setfield!_tfunc(Const(obj), Const(:c), Any) === Any
        @test setfield!_tfunc(Const(obj), Const(:c), String) === String
        @test setfield!_tfunc(Const(obj), Const(3), Any) === Any
        @test setfield!_tfunc(Const(obj), Symbol, Any) === Any
        @test setfield!_tfunc(Const(obj), Int, Any) === Any
    end
    @test setfield!_tfunc(Const(UndefConstField()), Const(:x), Any) === Union{}
    @test setfield!_tfunc(Const(Memory{Int}(undef, 1)), Const(:length), Int) === Union{}
    @test setfield!_tfunc(Const(Int.name), Const(:name), Symbol) === Union{}
    # of all kinds of type objects, only `DataType` can be written, and a write to one of
    # its fields is checked against the declared type of the field only
    @test setfield!_tfunc(Const(Int), Const(:name), Core.TypeName) === Union{}
    @test setfield!_tfunc(Core.TypeEgal{Int}, Const(:name), Core.TypeName) === Union{}
    @test setfield!_tfunc(Type{Int}, Const(:name), Core.TypeName) === Union{}
    @test setfield!_tfunc(Type{Int}, Const(1), Core.TypeName) === Union{}
    @test setfield!_tfunc(Type{Vector{T}} where T, Const(:name), Core.TypeName) === Union{}
    @test setfield!_tfunc(Union{Core.TypeEgal{Int},Base.RefValue{Any}}, Const(:name), Any) === Union{}
    @test setfield!_tfunc(Type{Int}, Symbol, Core.TypeName) === Union{}
    @test setfield!_tfunc(Const(Vector), Const(:var), TypeVar) === Union{}
    @test setfield!_tfunc(Type{Vector{T}} where T, Const(:body), Any) === Union{}
    @test setfield!_tfunc(Const(Vector), Const(:super), DataType) === Union{}
    @test setfield!_tfunc(Const(Vector), Symbol, Any) === Union{}
    @test setfield!_tfunc(Core.TypeEgal{Vector}, Const(:flags), UInt16) === Union{}
    @test setfield!_tfunc(Const(Union{Int,Float64}), Const(:flags), UInt16) === Union{}
    @test setfield!_tfunc(Type{Union{}}, Const(:flags), UInt16) === Union{}
    @test setfield!_tfunc(Type{Type{Int}}, Const(:flags), UInt16) === Union{}
    @test setfield!_tfunc(Const(Int), Const(:super), Type{Any}, Const(:release)) === Type{Any}
    @test setfield!_tfunc(Type{Int}, Const(2), Type{Any}, Const(:release)) === Type{Any}
    @test setfield!_tfunc(Type{Some{T}} where T, Const(:super), Type{Integer}, Const(:release)) === Type{Integer}
    @test setfield!_tfunc(Type{Tuple{Int}}, Const(:super), Type{Integer}, Const(:release)) === Type{Integer}
    @test setfield!_tfunc(Type{Int}, Const(:super), String, Const(:release)) === Union{}
    @test setfield!_tfunc(Type{Tuple{Int}}, Const(:super), String, Const(:release)) === Union{}
end
mutable struct ConstFieldWrite
    const x::Int
    y::Int
end
const CONST_FIELD_WRITE = ConstFieldWrite(1, 2)
@test Base.infer_return_type(() -> (CONST_FIELD_WRITE.x = 2)) === Union{}
@test Base.infer_return_type(() -> (CONST_FIELD_WRITE.y = 2)) === Int
@test Base.infer_return_type(() -> (obj = ConstFieldWrite(1, 2); obj.x = 2)) === Union{}
@test Base.infer_return_type(() -> (obj = ConstFieldWrite(1, 2); obj.y = 2)) === Int
@test Base.infer_return_type((obj::ConstFieldWrite) -> (obj.x = 2), (ConstFieldWrite,)) === Union{}
@test Base.infer_return_type(() -> swapfield!(CONST_FIELD_WRITE, :x, 2)) === Union{}
@test Base.infer_return_type(() -> replacefield!(CONST_FIELD_WRITE, :x, 1, 2)) === Union{}
@test Base.infer_return_type(() -> modifyfield!(CONST_FIELD_WRITE, :x, +, 1)) === Union{}
@test Base.infer_return_type(() -> setfieldonce!(CONST_FIELD_WRITE, :x, 2)) === Union{}
@test Base.infer_return_type(() -> swapfield!(CONST_FIELD_WRITE, :y, 2)) === Int
@test Base.infer_return_type(() -> replacefield!(CONST_FIELD_WRITE, :y, 1, 2)) ===
    ccall(:jl_apply_cmpswap_type, Any, (Any,), Int)
@test Base.infer_return_type(() -> modifyfield!(CONST_FIELD_WRITE, :y, +, 1)) === Pair{Int,Int}
@test Base.infer_return_type(() -> setfieldonce!(CONST_FIELD_WRITE, :y, 2)) === Bool
@test Base.infer_return_type(() -> setfield!(Vector, :flags, 0x0000)) === Union{}
let setfield!_nothrow(@nospecialize xs...) =
        Compiler.setfield!_nothrow(Compiler.SimpleInferenceLattice.instance, xs...)
    @test setfield!_nothrow(Base.RefValue{Int}, Const(:x), Int)
    @test setfield!_nothrow(Base.RefValue{Int}, Const(1), Int)
    @test setfield!_nothrow(Base.RefValue{Any}, Const(:x), Int)
    @test setfield!_nothrow(Base.RefValue{Any}, Const(1), Int)
    @test setfield!_nothrow(XY{Any,Any}, Const(:x), Int)
    @test setfield!_nothrow(XY{Any,Any}, Const(:x), Any)
    @test setfield!_nothrow(XY{Int,Float64}, Const(:x), Int)
    @test setfield!_nothrow(ABCDconst, Const(:c), Any)
    @test setfield!_nothrow(ABCDconst, Const(3), Any)
    @test !setfield!_nothrow(XY{Int,Float64}, Symbol, Any)
    @test !setfield!_nothrow(XY{Int,Float64}, Int, Any)
    @test !setfield!_nothrow(Base.RefValue{Int}, Const(:x), Any)
    @test !setfield!_nothrow(Base.RefValue{Int}, Const(1), Any)
    @test !setfield!_nothrow(Base.RefValue{Any}, Const(:x), Int, Symbol)
    @test !setfield!_nothrow(Base.RefValue{Any}, Symbol, Int)
    @test !setfield!_nothrow(Base.RefValue{Any}, Int, Int)
    @test !setfield!_nothrow(XY{Int,Float64}, Const(:y), Int)
    @test !setfield!_nothrow(XY{Int,Float64}, Symbol, Int)
    @test !setfield!_nothrow(XY{Int,Float64}, Int, Int)
    @test !setfield!_nothrow(ABCDconst, Const(:a), Any)
    @test !setfield!_nothrow(ABCDconst, Const(:b), Any)
    @test !setfield!_nothrow(ABCDconst, Const(:d), Any)
    @test !setfield!_nothrow(ABCDconst, Symbol, Any)
    @test !setfield!_nothrow(ABCDconst, Const(1), Any)
    @test !setfield!_nothrow(ABCDconst, Const(2), Any)
    @test !setfield!_nothrow(ABCDconst, Const(4), Any)
    @test !setfield!_nothrow(ABCDconst, Int, Any)
    @test !setfield!_nothrow(Union{Base.RefValue{Any},Some{Any}}, Const(:x), Int)
    @test !setfield!_nothrow(Union{Base.RefValue,Some{Any}}, Const(:x), Int)
    @test !setfield!_nothrow(Union{Base.RefValue{Any},Some{Any}}, Const(1), Int)
    @test !setfield!_nothrow(Union{Base.RefValue,Some{Any}}, Const(1), Int)
    @test !setfield!_nothrow(Union{Base.RefValue{Any},Some{Any}}, Symbol, Int)
    @test !setfield!_nothrow(Union{Base.RefValue,Some{Any}}, Symbol, Int)
    @test !setfield!_nothrow(Union{Base.RefValue{Any},Some{Any}}, Int, Int)
    @test !setfield!_nothrow(Union{Base.RefValue,Some{Any}}, Int, Int)
    # only an upper bound of the type of the field is known
    @test !setfield!_nothrow(Base.RefValue, Const(:x), Int)
    # the type of this field is known, although another type parameter isn't
    @test setfield!_nothrow(XY{<:Any,Any}, Const(:y), Int)
    @test !setfield!_nothrow(Any, Symbol, Int)
    @test !setfield!_nothrow(Any, Int, Int)
    @test !setfield!_nothrow(Any, Any, Int)
end

mutable struct AtomicFields
    @atomic a::Int
    b::Int
    const c::Int
end
let modifyfield!_tfunc(@nospecialize xs...) =
        Compiler.modifyfield!_tfunc(Compiler.fallback_lattice, xs...)
    replacefield!_tfunc(@nospecialize xs...) =
        Compiler.replacefield!_tfunc(Compiler.fallback_lattice, xs...)
    cmpswap_Int = ccall(:jl_apply_cmpswap_type, Any, (Any,), Int)
    # writable fields (`@atomic` and plain) of a mutable struct
    @test modifyfield!_tfunc(AtomicFields, Const(:a), Any, Any) === Pair{Int,Int}
    @test replacefield!_tfunc(AtomicFields, Const(:a), Int, Int) === cmpswap_Int
    @test modifyfield!_tfunc(AtomicFields, Const(:b), Any, Any) === Pair{Int,Int}
    @test replacefield!_tfunc(AtomicFields, Const(:b), Int, Int) === cmpswap_Int
    # `replacefield!` type-checks the replacement value unconditionally, so a value that
    # can never be stored always throws
    @test replacefield!_tfunc(AtomicFields, Const(:a), Int, String) === Union{}
    @test replacefield!_tfunc(AtomicFields, Const(:b), Int, String) === Union{}
    # `const` fields can never be written, so the operation always throws
    @test modifyfield!_tfunc(AtomicFields, Const(:c), Any, Any) === Union{}
    @test modifyfield!_tfunc(AtomicFields, Const(3), Any, Any) === Union{}
    @test replacefield!_tfunc(AtomicFields, Const(:c), Int, Int) === Union{}
    @test replacefield!_tfunc(AtomicFields, Const(3), Int, Int) === Union{}
    # immutable types can never be written, so the operation always throws
    @test modifyfield!_tfunc(Some{Int}, Const(:value), Any, Any) === Union{}
    @test replacefield!_tfunc(Some{Int}, Const(:value), Int, Int) === Union{}
    @test modifyfield!_tfunc(Some, Const(:value), Any, Any) === Union{}
    @test replacefield!_tfunc(Some, Const(:value), Any, Any) === Union{}
end

struct Foo_22708
    x::Ptr{Foo_22708}
end

f_22708(x::Int) = f_22708(Foo_22708, x)
f_22708(::Type{Foo_22708}, x) = bar_22708("x")
f_22708(x) = x
bar_22708(x) = f_22708(x)

@test bar_22708(1) == "x"

struct EarlyGeneratedFunctionStub
    stub::Core.GeneratedFunctionStub
end
(stub::EarlyGeneratedFunctionStub)(args...) = (@nospecialize; stub.stub(args...))

# mechanism for spoofing work-limiting heuristics and early generator expansion (#24852)
function _generated_stub(gen::Symbol, args::Core.SimpleVector, params::Core.SimpleVector, expand_early::Bool)
    stub = Expr(:new, Core.GeneratedFunctionStub, gen, args, params)
    if expand_early
        stub = Expr(:new, EarlyGeneratedFunctionStub, stub)
    end
    return Expr(:meta, :generated, stub)
end

f24852_kernel1(x, y::Tuple) = x * y[1][1][1]
f24852_kernel2(x, y::Tuple) = f24852_kernel1(x, (y,))
f24852_kernel3(x, y::Tuple) = f24852_kernel2(x, (y,))
f24852_kernel(x, y::Number) = f24852_kernel3(x, (y,))

function f24852_kernel_cinfo(world::UInt, source, fsig::Type)
    matches = Base._methods_by_ftype(fsig, -1, world)
    if matches === nothing || length(matches) != 1
        match = nothing
    else
        match = matches[1]
        if !isdefined(match.method, :source)
            match = nothing
        end
    end
    if match === nothing
        code_info = :(f(x, y))
        code_info = Core.GeneratedFunctionStub(identity, Core.svec(:self, :f, :x, :y), Core.svec(:X, :Y))(world, source, code_info)
        return (nothing, code_info)
    end
    code_info = Base.uncompressed_ir(match.method)
    Meta.partially_inline!(code_info.code, Any[], match.spec_types, Any[match.sparams...], 1, 0, :propagate)
    if startswith(String(match.method.name), "f24852")
        for a in code_info.code
            if Meta.isexpr(a, :(=))
                a = a.args[2]
            end
            if Meta.isexpr(a, :call) && length(a.args) === 3
                pushfirst!(a.args, Core.SlotNumber(1))
            end
        end
    end
    pushfirst!(code_info.slotnames, Symbol("#self#"))
    pushfirst!(code_info.slotflags, 0x00)
    code_info.nargs = 4
    code_info.isva = false
    # TODO: this is mandatory: code_info.min_world = max(code_info.min_world, min_world[])
    # TODO: this is mandatory: code_info.max_world = min(code_info.max_world, max_world[])
    return match.method, code_info
end

function f24852_gen_cinfo_uninflated(world::UInt, source, X, Y, _, f, x, y)
    _, code_info = f24852_kernel_cinfo(world, source, Tuple{f, x, y})
    return code_info
end

function f24852_gen_cinfo_inflated(world::UInt, source, X, Y, _, f, x, y)
    method, code_info = f24852_kernel_cinfo(world, source, Tuple{f, x, y})
    code_info.method_for_inference_limit_heuristics = method
    return code_info
end

function f24852_gen_expr(X, Y, _, f, x, y) # deparse of f(x::X, y::Y) where {X, Y}
    if f === typeof(f24852_kernel)
        f2 = :f24852_kernel3
    elseif f === typeof(f24852_kernel3)
        f2 = :f24852_kernel2
    elseif f === typeof(f24852_kernel2)
        f2 = :f24852_kernel1
    elseif f === typeof(f24852_kernel1)
        return :((x::$X) * (y::$Y)[1][1][1])
    else
        return :(error(repr(f)))
    end
    return :(f24852_late_expr($f2, x::$X, (y::$Y,)))
end

@eval begin
    function f24852_late_expr(f, x::X, y::Y) where {X, Y}
        $(_generated_stub(:f24852_gen_expr, Core.svec(:self, :f, :x, :y),
                          Core.svec(:X, :Y), false))
        $(Expr(:meta, :generated_only))
        #= no body =#
    end
end

@eval begin
    function f24852_early_expr(f, x::X, y::Y) where {X, Y}
        $(_generated_stub(:f24852_gen_expr, Core.svec(:self, :f, :x, :y),
                          Core.svec(:X, :Y), true))
        $(Expr(:meta, :generated_only))
        #= no body =#
    end
    function f24852_early_inflated(f, x::X, y::Y) where {X, Y}
        $(Expr(:meta, :generated, f24852_gen_cinfo_inflated))
        $(Expr(:meta, :generated_only))
        #= no body =#
    end
    function f24852_early_uninflated(f, x::X, y::Y) where {X, Y}
        $(Expr(:meta, :generated, f24852_gen_cinfo_uninflated))
        $(Expr(:meta, :generated_only))
        #= no body =#
    end
end

x, y = rand(), rand()
result = f24852_kernel(x, y)

@test result === f24852_late_expr(f24852_kernel, x, y)
@test Base.return_types(f24852_late_expr, typeof((f24852_kernel, x, y))) == Any[Any]

@test result === f24852_early_expr(f24852_kernel, x, y)
@test Base.return_types(f24852_early_expr, typeof((f24852_kernel, x, y))) == Any[Any]
@test result === f24852_early_uninflated(f24852_kernel, x, y)
@test Base.return_types(f24852_early_uninflated, typeof((f24852_kernel, x, y))) == Any[Any]
@test result === @inferred f24852_early_inflated(f24852_kernel, x, y)
@test Base.return_types(f24852_early_inflated, typeof((f24852_kernel, x, y))) == Any[Float64]
# TODO: test that `expand_early = true` + inflated `method_for_inference_limit_heuristics`
# can be used to tighten up some inference result.

f26339(T) = T === Union{} ? 1 : ""
g26339(T) = T === Int ? 1 : ""
@test Base.return_types(f26339, (Int,)) == Any[String]
@test Base.return_types(g26339, (Int,)) == Any[String]
@test Base.return_types(f26339, (Type{Int},)) == Any[String]
# only the egality kind pins the argument to `=== Int`; a `Type{Int}` query also
# admits `S == Int` reps with `S !== Int` (#61323), so there `T === Int` cannot fold
@test Base.return_types(g26339, (Core.TypeEgal{Int},)) == Any[Int]
@test Base.return_types(g26339, (Type{Int},)) == Any[Union{Int, String}]
@test Base.return_types(f26339, (Type{Union{}},)) == Any[Int]
@test Base.return_types(g26339, (Type{Union{}},)) == Any[String]
@test Base.return_types(f26339, (typeof(Union{}),)) == Any[Int]
@test Base.return_types(g26339, (typeof(Union{}),)) == Any[String]
@test Base.return_types(f26339, (Type,)) == Any[Union{Int, String}]
@test Base.return_types(g26339, (Type,)) == Any[Union{Int, String}]

@noinline call_type_int61323(f, x) = f(Base.inferencebarrier(x)::Type{Int})

# JuliaLang/julia#61323: a `Type{X}`-typed (`==`-only) value must not be treated as
# `=== X`, neither directly nor through a static parameter bound from it, while
# egality-pinned (`Const`/dispatch) queries keep folding. `S == Int` but `S !== Int`:
let S = (Union{T, U} where {T<:Int, U<:Int})
    @test S == Int && S !== Int
    garg61323(x) = x === Int ? 1 : ""
    fsparam61323(::Type{T}) where {T} = T === Int ? 1 : ""
    for f in Any[garg61323, fsparam61323]
        @test f(Int) === 1
        @test f(S) === ""
        @test call_type_int61323(f, S) === ""
        @test Base.return_types(f, (Type{Int},)) == Any[Union{Int, String}]
        @test Base.return_types(f, (Core.TypeEgal{Int},)) == Any[Int]
    end
    @test Base.return_types(() -> garg61323(Int)) == Any[Int]
    @test Base.return_types(() -> fsparam61323(Int)) == Any[Int]
    # instantiation `==`-deduplicates parameters, so this folds for every rep,
    # consistently with the runtime
    fapply61323(::Type{T}) where {T} = Ref{T} === Ref{Int} ? 1 : ""
    @test fapply61323(Int) === 1
    @test fapply61323(S) === 1
    @test call_type_int61323(fapply61323, S) === 1
    @test Base.return_types(fapply61323, (Type{Int},)) == Any[Int]
    # only `DataType` reps have the fields of `DataType`, while `UnionAll` and `Union`
    # reps reach the fields of their own types
    getvar61323(x) = getfield(x, :var)
    getfield1_61323(x) = getfield(x, 1)
    @test call_type_int61323(getvar61323, S) isa TypeVar
    @test call_type_int61323(getfield1_61323, S) isa TypeVar
    @test Base.infer_return_type(getvar61323, (Type{Int},)) == TypeVar
    @test Base.infer_return_type(getvar61323, (Core.TypeEgal{Int},)) == Union{}
    @test TypeVar <: Base.infer_return_type(getfield1_61323, (Type{Int},))
    @test Union{} != Base.infer_return_type(supertype, (Type{Int},))
    let 𝕃 = Compiler.fallback_lattice
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(:name)) === Compiler.Const(Int.name)
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(:super)) === Type{Signed}
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(:foo)) === Union{}
        # only tuples may be `==` to a `Union`
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(:a)) === Union{}
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(1)) == Union{Core.TypeName, TypeVar}
        @test Compiler.getfield_tfunc(𝕃, Type{Tuple{Any}}, Compiler.Const(:a)) === Any
        @test Compiler.getfield_tfunc(𝕃, Type{Int}, Compiler.Const(1.0)) === Union{}
    end
    let 𝕃 = Compiler.fallback_lattice
        # if the parameter isn't a `DataType`, the value may be a type of any kind
        for t in Any[Type, Type{<:Tuple}, Type{Vector}, Type{Union{Int,String}}, Type{Type{T}} where T]
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:parameters)) === Core.SimpleVector
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:name)) === Core.TypeName
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:var)) === TypeVar
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:a)) === Any
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:T)) === Any
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(1)) === Any
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(:foo)) === Union{}
            @test Compiler.getfield_tfunc(𝕃, t, Compiler.Const(1.0)) === Union{}
        end
        # and if the name isn't known, it may be any field
        for t in Any[Type, Type{<:Tuple}, Type{Tuple{Any}}, Type{Int}, Type{Core.TypeofBottom}]
            @test Compiler.getfield_tfunc(𝕃, t, Symbol) === Any
            @test Compiler.getfield_tfunc(𝕃, t, Int) === Any
            @test Compiler.getfield_tfunc(𝕃, t, Float64) === Union{}
        end
    end
    @test Base.infer_return_type(x -> getfield(x, 1.0), (Type{Int},)) == Union{}
end

# a `Type{<:Tuple}` value may also be a `Union`, since tuples are covariant
@noinline call_type_tuple61323(f, @nospecialize(x)) =
    f(Base.inferencebarrier(x)::Type{Tuple{Union{Int,Float64}}})
let T = Tuple{Union{Int,Float64}},
    U = Union{Tuple{Int},Tuple{Float64}},
    A = Tuple{S} where S<:Union{Int,Float64}
    @test T == U == A && U isa Union && A isa UnionAll
    getname61323(x) = getfield(x, :name)
    geta61323(x) = getfield(x, :a)
    getvar61323(x) = getfield(x, :var)
    getfield1_61323(x) = getfield(x, 1)
    # before the calls, which would cache the results of the sysimage's compiler
    @test Base.infer_return_type(getname61323, (Type{T},)) == Core.TypeName
    @test !Compiler.is_nothrow(Base.infer_effects(getname61323, (Type{T},)))
    @test Base.infer_return_type(getvar61323, (Type{T},)) == TypeVar
    @test call_type_tuple61323(getname61323, T) === Tuple.name
    @test_throws FieldError call_type_tuple61323(getname61323, U)
    @test_throws FieldError call_type_tuple61323(getname61323, A)
    @test call_type_tuple61323(geta61323, U) === U.a
    @test call_type_tuple61323(getvar61323, A) === A.var
    @test call_type_tuple61323(getfield1_61323, T) === Tuple.name
    @test call_type_tuple61323(getfield1_61323, U) === U.a
    @test call_type_tuple61323(getfield1_61323, A) === A.var
end

# a `Type` value may be a type of any kind
@noinline call_type61323(f, @nospecialize(x)) = f(Base.inferencebarrier(x)::Type)
let getT61323(x) = getfield(x, :T), getfield1_61323(x) = getfield(x, 1)
    @test Base.infer_return_type(x -> getfield(x, :parameters), (Type,)) == Core.SimpleVector
    for (x, y) in Any[(Type{Int}, Int), (Core.TypeEgal{Int}, Int), (Type{Union{}}, Union{})]
        @test call_type61323(getT61323, x) === y
        @test call_type61323(getfield1_61323, x) === y
    end
    @test_throws FieldError call_type61323(getT61323, Int)
    @test_throws FieldError call_type61323(getT61323, Vector)
    @test_throws FieldError call_type61323(getT61323, Union{Int,String})
end

# the only value of `TypeEgal{T}` is `T`, also if it is wrapped in a `MustAlias`
struct EgalField{T}
    x::T
end
let 𝕃 = Compiler.fallback_lattice
    for (T, name) in Any[(Int, :name), (Tuple{Int}, :name), (Vector, :var), (Union{Int,String}, :a)]
        t = Core.TypeEgal{T}
        alias = Compiler.MustAlias(Compiler.SlotNumber(2), 0, EgalField{t}, 1, t)
        for x in Any[t, alias]
            @test Compiler.getfield_nothrow(𝕃, x, Compiler.Const(name), true)
            @test !Compiler.getfield_nothrow(𝕃, x, Compiler.Const(:foo), true)
        end
    end
end

# Defined type-valued static parameters should retain egality so DataType
# parameter reads can fold through StaticArrays-like Size computation.
tuple_svec62001(::Type{T}) where {T<:Tuple} = T.parameters
Base.@pure tuple_tuple62001(::Type{T}) where {T<:Tuple} = (tuple_svec62001(T)...,)
struct Size62001{S} end
Base.@pure Size62001(s::Tuple) = Size62001{s}()
Size62001(::Type{T}) where {T<:Tuple} = Size62001{tuple_tuple62001(T)}()
abstract type StaticArray62001{S<:Tuple,T,N} <: AbstractArray{T,N} end
struct SArray62001{S<:Tuple,T,N,L} <: StaticArray62001{S,T,N}
    data::NTuple{L,T}
end
const SMatrix62001{N,M,T,L} = SArray62001{Tuple{N,M},T,2,L}
Size62001(::Type{SA}) where {SA <: StaticArray62001} = error()
Size62001(::Type{SA}) where {SA <: StaticArray62001{S}} where {S<:Tuple} =
    @isdefined(S) ? Size62001(S) : error()
Size62001(a::T) where {T<:AbstractArray} = Size62001(T)
Base.getindex(a::SArray62001, i::Int) = getfield(a, :data)[i]
@generated function _getindex_scalar62001(::Size62001{S}, a::StaticArray62001,
                                           inds::Int...) where S
    if length(inds) == 0
        return :(a[1])
    end
    stride = 1
    ind_expr = :()
    for i in 1:length(inds)
        if i == 1
            ind_expr = :(inds[1])
        else
            ind_expr = :($ind_expr + $stride * (inds[$i] - 1))
        end
        stride *= S[i]
    end
    return :(a[$ind_expr])
end
Base.getindex(a::StaticArray62001, inds::Int...) = _getindex_scalar62001(Size62001(a), a, inds...)
struct StaticKernel62001{N,T}
    P::SMatrix62001{N,N,T}
end
static_matrix_getindex62001(k::StaticKernel62001{N,T}, i::Int, j::Int) where {N,T} = k.P[i,j]
let A = SMatrix62001{2,2,Float64,4}((1.0, 2.0, 3.0, 4.0))
    @test only(Base.return_types(Size62001, Tuple{Type{SMatrix62001{2,2,Float64}}})) == Size62001{(2,2)}
    @test only(Base.return_types(Size62001, Tuple{SMatrix62001{2,2,Float64}})) == Size62001{(2,2)}
    @test only(Base.return_types(getindex, Tuple{SMatrix62001{2,2,Float64},Int,Int})) === Float64
    @test only(Base.return_types(static_matrix_getindex62001,
        Tuple{typeof(StaticKernel62001{2,Float64}(A)),Int,Int})) === Float64
end

# A type parameter written as `Vector` can be the equal, but not identical type
# `Vector{S} where S`, if a type with that parameter was made first.
struct ParamSpelling{B,T} end
abstract type AbstractParamSpelling{B,T} end
struct SubParamSpelling{B,T} <: AbstractParamSpelling{B,T} end
const EqualVector = Vector{S} where S
@test EqualVector == Vector && EqualVector !== Vector
ParamSpelling{Int,EqualVector}
SubParamSpelling{Int,EqualVector}
param_spelling_type(::Type{ParamSpelling{B,T}}) where {B,T} = T
param_spelling_value(::ParamSpelling{B,T}) where {B,T} = T
param_spelling_bound(::S) where {B,T,S<:ParamSpelling{B,T}} = T
param_spelling_super(::AbstractParamSpelling{<:Any,T}) where {T} = T
param_spelling_both(::Type{T}, ::ParamSpelling{B,T}) where {B,T} = T
param_spelling_element(::Type{T}, ::T) where {T} = T
param_spelling_vararg(::ParamSpelling{<:Any,T}...) where {T} = T
param_spelling_union(::Union{Type{T},ParamSpelling{<:Any,T}}) where {T} = T
param_spelling_union(::Union{Type{T},ParamSpelling{<:Any,T}}, ::Type{T}) where {T} = T
param_spelling_types(::Type{T}, ::Type{T}, ::Type{T}) where {T} = T
let x = ParamSpelling{Int,Vector}(), y = SubParamSpelling{Int,Vector}()
    @test typeof(x).parameters[2] === EqualVector
    f1(r) = param_spelling_type(ParamSpelling{typeof(r[]),Vector}) === Vector
    @test f1(Ref{Any}(1)) === (param_spelling_type(ParamSpelling{Int,Vector}) === Vector) === false
    f2(r) = param_spelling_value(r[]::ParamSpelling{<:Any,Vector}) === Vector
    @test !f2(Ref{Any}(x))
    f3(r) = param_spelling_bound(r[]::ParamSpelling{<:Any,Vector}) === Vector
    @test !f3(Ref{Any}(x))
    f4(r) = param_spelling_super(r[]::SubParamSpelling{<:Any,Vector}) === Vector
    @test !f4(Ref{Any}(y))
    f5(r) = param_spelling_both(Vector, r[]::ParamSpelling{<:Any,Vector}) === Vector
    @test !f5(Ref{Any}(x))
    f6(r) = param_spelling_element(r[]::Type{Vector}, [1]) === Vector
    @test !f6(Ref{Any}(EqualVector))
    f7(r) = param_spelling_vararg(r[]::ParamSpelling{<:Any,Vector}, r[]::ParamSpelling{<:Any,Vector}) === Vector
    @test !f7(Ref{Any}(x))
    f8(r) = param_spelling_union(r[]::Type{typeof(Union{})}) === typeof(Union{})
    @test !f8(Ref{Any}(Type{Union{}}))
    # an argument can be any spelling of a type, even one that is not kept as a parameter
    A1, A2 = (Array{S,N} where {S,N}), (Array{R,N} where {R,N})
    @test Array == A1 == A2 && Array !== A1 !== A2 !== Array
    f9(r) = param_spelling_union(r[]::Type{Array}, Array) === Array
    @test !f9(Ref{Any}(A1))
    f10(r, s) = param_spelling_types(Array, r[]::Type{Array}, s[]::Type{Array}) === Array
    @test f10(Ref{Any}(A1), Ref{Any}(A2)) === (param_spelling_types(Array, A1, A2) === Array)
end
# a parameter that has one usual spelling, and those of a closed type, stay constants
for T in (Int, Any, Array, Vector{Int}, Tuple{Int,String}, Union{Int,Missing})
    @test Base.infer_return_type(param_spelling_value, (ParamSpelling{B,T} where B,)) === Core.TypeEgal{T}
    @test Base.infer_return_type(param_spelling_type, (Type{ParamSpelling{B,T}} where B,)) === Core.TypeEgal{T}
end
@test Base.infer_return_type(param_spelling_value, (ParamSpelling{Int,Vector},)) === Core.TypeEgal{EqualVector}
@test Base.infer_return_type(param_spelling_value, (ParamSpelling{B,Vector} where B,)) === Type{Vector}

# Test that Conditional doesn't get widened to Bool too quickly
f25261() = (1, 1)
f25261(s) = i == 1 ? (1, 2) : nothing
function foo25261()
    next = f25261()
    while next !== nothing
        next = f25261(Core.getfield(next, 2))
    end
end
let opt25261 = code_typed(foo25261, Tuple{}, optimize=true)[1].first.code
    i = 1
    # Skip to after the branch
    while !isa(opt25261[i], GotoIfNot)
        i += 1
    end
    foundslot = false
    for expr25261 in opt25261[i:end]
        if expr25261 isa Core.PiNode && expr25261.typ === Tuple{Int, Int}
            # This should be the assignment to the SSAValue into the getfield
            # call - make sure it's a TypedSlot
            foundslot = true
        end
    end
    @test foundslot
end

@testset "inter-procedural conditional constraint propagation" begin
    # simple cases
    isaint(a) = isa(a, Int)
    @test Base.return_types((Any,)) do a
        isaint(a) && return a # a::Int
        return 0
    end == Any[Int]
    eqnothing(a) = a === nothing
    @test Base.return_types((Union{Nothing,Int},)) do a
        eqnothing(a) && return 0
        return a # a::Int
    end == Any[Int]

    # more complicated cases
    ispositive(a) = isa(a, Int) && a > 0
    @test Base.return_types((Any,)) do a
        ispositive(a) && return a # a::Int
        return 0
    end == Any[Int]
    global isaint2
    isaint2(a::Int)           = true
    isaint2(@nospecialize(_)) = false
    @test Base.return_types((Any,)) do a
        isaint2(a) && return a # a::Int
        return 0
    end == Any[Int]
    global ispositive2
    ispositive2(a::Int)           = a > 0
    ispositive2(@nospecialize(_)) = false
    @test Base.return_types((Any,)) do a
        ispositive2(a) && return a # a::Int
        return 0
    end == Any[Int]

    # type constraints from multiple constant boolean return types
    function f(x)
        isa(x, Int) && return true
        isa(x, Symbol) && return true
        return false
    end
    @test Base.return_types((Any,)) do x
        f(x) && return x # x::Union{Int,Symbol}
        return nothing
    end == Any[Union{Int,Symbol,Nothing}]

    # constraint on non-vararg argument of `isva` method
    isaint_isvapositive(a, va...) = isa(a, Int) && sum(va) > 0
    @test Base.return_types((Any,Int,Int)) do a, b, c
        isaint_isvapositive(a, b, c) && return a # a::Int
        0
    end == Any[Int]

    # slot as SSA
    isaT(x, T) = isa(x, T)
    @test Base.return_types((Any,Int)) do a, b
        c = a
        if isaT(c, typeof(b))
            return c # c::Int
        end
        return 0
    end |> only === Int

    # with Base functions
    @test Base.return_types((Any,)) do a
        Base.Fix2(isa, Int)(a) && return a # a::Int
        return 0
    end == Any[Int]
    @test Base.return_types((Union{Nothing,Int},)) do a
        isnothing(a) && return 0
        return a # a::Int
    end == Any[Int]
    @test Base.return_types((Union{Missing,Int},)) do a
        ismissing(a) && return 0
        return a # a::Int
    end == Any[Int]
    @test Base.return_types((Any,)) do x
        Meta.isexpr(x, :call) && return x # x::Expr
        return nothing
    end == Any[Union{Nothing,Expr}]

    # handle edge case
    @test (@eval Module() begin
        edgecase(_) = $(Compiler.InterConditional(2, Int, Any))
        Base.return_types(edgecase, (Any,)) # create cache
        Base.return_types((Any,)) do x
            edgecase(x)
        end
    end) == Any[Compiler.InterConditional]

    # a tricky case: if constant inference derives `Const` while non-constant inference has
    # derived `InterConditional`, we should not discard that constant information
    iszero_simple(x) = x === 0
    @test Base.return_types() do
        iszero_simple(0) ? nothing : missing
    end |> only === Nothing
end
sigisint(x::Integer, c::Bool) = c ? x isa Int : true
sigisint(x::String, c::Bool) = false
@test Base.return_types((Union{Int,String}, Bool)) do x, c
    sigisint(x, c) ? x : nothing
end |> only == Union{Nothing,Int}

@testset "branching on conditional object" begin
    # simple
    @test Base.infer_return_type((Union{Nothing,Int},)) do a
        b = a === nothing
        return b ? 0 : a # ::Int
    end == Int

    # can use multiple times (as far as the subject of condition hasn't changed)
    @test Base.infer_return_type((Union{Nothing,Int},)) do a
        b = a === nothing
        c = b ? 0 : a # c::Int
        d = !b ? a : 0 # d::Int
        return c, d # ::Tuple{Int,Int}
    end == Tuple{Int,Int}

    # should invalidate old constraint when the subject of condition has changed
    @test Base.infer_return_type((Union{Nothing,Int},)) do a
        cond = a === nothing
        r1 = cond ? 0 : a # r1::Int
        a = 0
        r2 = cond ? a : 1 # r2::Int, not r2::Union{Nothing,Int}
        return r1, r2 # ::Tuple{Int,Int}
    end == Tuple{Int,Int}
end

# https://github.com/JuliaLang/julia/issues/42090#issuecomment-911824851
# `PartialStruct` shouldn't wrap `Conditional`
struct BePartialStruct
    val::Int
    cond
end
@test Tuple{Union{Nothing,Int},Any} == @eval Base.infer_return_type((Union{Nothing,Int},)) do a
    cond = a === nothing
    obj = $(Expr(:new, BePartialStruct, 42, :cond))
    r1 = getfield(obj, :cond) ? 0 : a # r1::Union{Nothing,Int}, not r1::Int (because PartialStruct doesn't wrap Conditional)
    a = $(gensym(:anyvar))::Any
    r2 = getfield(obj, :cond) ? a : nothing # r2::Any, not r2::Const(nothing) (we don't need to worry about constraint invalidation here)
    return r1, r2 # ::Tuple{Union{Nothing,Int},Any}
end

# make sure we never form nested `Conditional` (https://github.com/JuliaLang/julia/issues/46207)
@test Base.infer_return_type((Any,)) do a
    c = isa(a, Integer)
    42 === c ? :a : "b"
end == String
@test Base.infer_return_type((Any,)) do a
    c = isa(a, Integer)
    c === 42 ? :a : "b"
end == String

function condition_object_update1(cond)
    if cond # `cond` is known to be `Const(true)` within this branch
        return !cond ? nothing : 1 # ::Int
    else
        return  cond ? nothing : 1 # ::Int
    end
end
function condition_object_update2(x)
    cond = x isa Int
    if cond # `cond` is known to be `Const(true)` within this branch
        return !cond ? nothing : x # ::Int
    else
        return  cond ? nothing : 1 # ::Int
    end
end
@testset "state update for condition object" begin
    # refine the type of condition object into constant boolean values on branching
    @test Base.infer_return_type(condition_object_update1, (Bool,)) == Int
    @test Base.infer_return_type(condition_object_update1, (Any,)) == Int
    # refine even when their original type is `Conditional`
    @test Base.infer_return_type(condition_object_update2, (Any,)) == Int
end

@testset "`from_interprocedural!`: translate inter-procedural information" begin
    # LimitedAccuracy from nested IR interpretation should be recorded on the
    # nearest enclosing inference frame.
    limited_parent62001(x) = x
    function make_irsv62001(interp, mi, argtypes, world)
        src = Compiler.retrieve_code_info(mi, world)
        spec_info = Compiler.SpecInfo(src)
        ir = Compiler.inflate_ir(src, mi)
        return Compiler.IRInterpretationState(interp, spec_info, ir, mi,
            Any[argtypes...], UInt(1), world)
    end
    let interp = Compiler.NativeInterpreter(), world = Base.get_world_counter()
        match = only(Base._methods_by_ftype(Tuple{typeof(limited_parent62001),Int}, -1, world))
        mi = Compiler.specialize_method(match)
        parent = Compiler.InferenceState(Compiler.InferenceResult(mi, Compiler.typeinf_lattice(interp)),
            :global, interp)
        child = make_irsv62001(interp, mi, (Core.Const(limited_parent62001), Int), world)
        Compiler.assign_parentchild!(child, parent)
        grandchild = make_irsv62001(interp, mi, (Core.Const(limited_parent62001), Int), world)
        Compiler.assign_parentchild!(grandchild, child)
        causes = IdSet{Compiler.InferenceState}()
        push!(causes, parent)
        @test Compiler.collect_limitations!(Compiler.LimitedAccuracy(String, causes), grandchild) === String
        @test parent in parent.pclimitations
    end

    # `InterConditional` handling: `abstract_invoke`
    ispositive(a) = isa(a, Int) && a > 0
    @test Base.return_types((Any,)) do a
        if @invoke ispositive(a::Any)
            return a
        end
        return 0
    end |> only == Int
    # the `fargs = nothing` edge case
    @test Base.return_types((Any,)) do a
        Base._return_type(invoke, Tuple{typeof(ispositive), Type{Tuple{Any}}, Any})
    end |> only == Core.TypeEgal{Bool}

    # `InterConditional` handling: `abstract_call_opaque_closure`
    @test Base.return_types((Any,)) do a
        f = Base.Experimental.@opaque a -> isa(a, Int) && a > 0
        if f(a)
            return a
        end
        return 0
    end |> only === Int
end

# type-based alias analysis
# =========================
# `MustAlias` propagates constraints imposed on aliased fields

struct AliasableField{T}
    f::T
end
struct AliasableFields{S,T}
    f1::S
    f2::T
end
struct NullableAliasableFields{S,T}
    f1::S
    f2::T
    NullableAliasableFields(f1::S, f2::T) where {S,T} = new{S,T}(f1, f2)
    NullableAliasableFields(f1::S) where {S} = new{S,Union{}}(f1)
end
mutable struct AliasableConstField{S,T}
    const f1::S
    f2::T
end

# lattice
# -------

using .Compiler: MustAlias, Const, PartialStruct, ⊑, tmerge
let 𝕃ᵢ = Compiler.InferenceLattice(Compiler.MustAliasesLattice(Compiler.BaseInferenceLattice.instance))
    ⊑(@nospecialize(a), @nospecialize(b)) = Compiler.:⊑(𝕃ᵢ, a, b)
    tmerge(@nospecialize(a), @nospecialize(b)) = Compiler.tmerge(𝕃ᵢ, a, b)
    isa_tfunc(@nospecialize xs...) = Compiler.isa_tfunc(𝕃ᵢ, xs...)
    ifelse_tfunc(@nospecialize xs...) = Compiler.ifelse_tfunc(𝕃ᵢ, xs...)

    @test (MustAlias(2, 0, AliasableField{Any}, 1, Int) ⊑ Int)
    @test !(Int ⊑ MustAlias(2, 0, AliasableField{Any}, 1, Int))
    # for soundness, ⊑ requires both alias and type information to be more narrow
    @test !(Int ⊑ MustAlias(2, 0, AliasableField{Any}, 1, Any))
    @test !(Const(42) ⊑ MustAlias(2, 0, AliasableField{Any}, 1, Int))
    @test (Union{} ⊑ MustAlias(2, 0, AliasableField{Any}, 1, Int))
    @test !(MustAlias(2, 0, AliasableField{Any}, 1, Any) ⊑ Int)
    @test tmerge(MustAlias(2, 0, AliasableField{Any}, 1, Any), Const(nothing)) === Any
    @test tmerge(MustAlias(2, 0, AliasableField{Any}, 1, Int), Const(nothing)) === Union{Int,Nothing}
    @test tmerge(Const(nothing), MustAlias(2, 0, AliasableField{Any}, 1, Any)) === Any
    @test tmerge(Const(nothing), MustAlias(2, 0, AliasableField{Any}, 1, Int)) === Union{Int,Nothing}
    # merging two aliases of the same field (same slot, slot definition and field) keeps the
    # alias, with the merged field type
    let m = tmerge(MustAlias(2, 0, AliasableField{Any}, 1, Int), MustAlias(2, 0, AliasableField{Any}, 1, Nothing))
        @test m isa MustAlias && m.slot == 2 && m.ssadef == 0 && m.fldidx == 1 && m.fldtyp === Union{Int,Nothing}
    end
    # different slot definitions or fields merge as their field types
    @test tmerge(MustAlias(2, 1, AliasableField{Any}, 1, Int), MustAlias(2, 2, AliasableField{Any}, 1, Nothing)) === Union{Int,Nothing}
    @test tmerge(MustAlias(2, 0, AliasableFields{Any,Any}, 1, Int), MustAlias(2, 0, AliasableFields{Any,Any}, 2, Nothing)) === Union{Int,Nothing}
    # so do different container types, since the merged container type has no definite field layout
    @test tmerge(MustAlias(2, 0, AliasableField{Any}, 1, Int), MustAlias(2, 0, AliasableFields{Any,Any}, 1, Nothing)) === Union{Int,Nothing}
    tmerge(Const(AbstractVector{<:Any}), Const(AbstractVector{T} where {T}))  # issue #56913
    @test isa_tfunc(MustAlias(2, 0, AliasableField{Any}, 1, Bool), Const(Bool)) === Const(true)
    @test isa_tfunc(MustAlias(2, 0, AliasableField{Any}, 1, Bool), Type{Bool}) === Const(true)
    @test isa_tfunc(MustAlias(2, 0, AliasableField{Any}, 1, Int), Type{Bool}) === Const(false)
    @test ifelse_tfunc(MustAlias(2, 0, AliasableField{Any}, 1, Bool), Int, Int) === Int
    @test ifelse_tfunc(MustAlias(2, 0, AliasableField{Any}, 1, Int), Int, Int) === Union{}
    @test Compiler.getfield_nothrow(𝕃ᵢ, MustAlias(2, 0, AliasableField{Any}, 1, Core.TypeEgal{Union{Int,Float64}}),
                                    Const(:a), true)

    # `tmeet` with a type narrows the field type and keeps the alias, or gives `Union{}` if
    # they are disjoint, or just the field type if it is already constant
    let m = Compiler.tmeet(𝕃ᵢ, MustAlias(2, 0, AliasableField{Any}, 1, Union{Int,String}), Integer)
        @test m isa MustAlias && m.slot == 2 && m.fldidx == 1 && m.fldtyp === Int
    end
    @test Compiler.tmeet(𝕃ᵢ, MustAlias(2, 0, AliasableField{Any}, 1, Int), String) === Union{}
    @test Compiler.tmeet(𝕃ᵢ, MustAlias(2, 0, AliasableField{Any}, 1, Union{Int,Nothing}), Nothing) === Nothing

    # a limited field type makes the constructor return that `LimitedAccuracy`, without the alias
    let causes = Compiler.IdSet{Compiler.InferenceState}()
        l = MustAlias(2, 0, AliasableField{Any}, 1, Compiler.LimitedAccuracy(Int, causes))
        @test l isa Compiler.LimitedAccuracy && l.typ === Int
    end

    # `narrow_mustalias(x, y)` gives the alias `y` with field type `x`
    let alias = MustAlias(2, 0, AliasableField{Any}, 1, Union{Int,String})
        narrow(@nospecialize(x), @nospecialize(y) = alias) = Compiler.narrow_mustalias(𝕃ᵢ, x, y)
        # `Union{}`, constants and slot wrappers are not narrowed
        for x in Any[Union{}, Const(1), Nothing,
                     alias, MustAlias(3, 0, AliasableField{Any}, 1, Int), Conditional(2, 0, Int, String)]
            @test narrow(x) === x
        end
        # a narrowed result keeps the limitation of `x` and of `y`
        causes = Compiler.IdSet{Compiler.InferenceState}()
        l = narrow(Compiler.LimitedAccuracy(Int, causes))
        @test l isa Compiler.LimitedAccuracy && l.typ == MustAlias(2, 0, AliasableField{Any}, 1, Int)
        l = narrow(Int, Compiler.LimitedAccuracy(alias, causes))
        @test l isa Compiler.LimitedAccuracy && l.typ == MustAlias(2, 0, AliasableField{Any}, 1, Int)
        # `x` gets the alias even if it is not ⊑ the field type
        @test narrow(Float64) == MustAlias(2, 0, AliasableField{Any}, 1, Float64)
    end
end

# https://github.com/JuliaLang/julia/issues/63677
struct Box63677
    a::Union{Int,String}
end
pick63677(b, s) = isempty(s) ? b.a : s
f63677(x, y) = typeof(x) === typeof(y)
g63677(b, s) = f63677(b.a, pick63677(b, s))
@test only(code_typed(g63677, (Box63677, String))).first.code[end] != ReturnNode(true) # not folded
@test !g63677(Box63677(1), "y")

# an alias of an earlier definition of a slot must not be merged into an alias of its
# current definition
@noinline function stale_alias_join(b1::AliasableField{Union{Int,String}}, b2::AliasableField{Union{Int,String}},
                                    c1::Bool, c2::Bool)
    y = b1
    x = getfield(y, :f)
    y = b2
    if c1
        x = getfield(y, :f)
    elseif c2
        x = getfield(y, :f)
    else
        Base.donotdelete(x) # `x` still is the field of `b1` here
    end
    if (x::Union{Int,String}) isa Int
        return getfield(y, :f)
    end
    return 0
end
let T = AliasableField{Union{Int,String}}
    @test Base.infer_return_type(stale_alias_join, (T, T, Bool, Bool)) == Union{Int,String}
    @test stale_alias_join(T(1), T("s"), false, false) == "s"
end

# an alias doesn't hide the value of a field that is known to be constant
@test Base.infer_return_type((AliasableField{Bool},)) do a
    x = a.f
    if x === true
        return x ? 1 : "unreachable"
    end
    return 2
end === Int
check_aliased_field(a, v) = (x = a.f; x === v || throw("unexpected"); x)
@test Base.infer_return_type((AliasableField{Bool},)) do a
    return check_aliased_field(a, true) ? 1 : "unreachable"
end === Int

# call-site refinement of a slot holding an alias
takes_int_only(::Int) = nothing
@test Base.infer_return_type((AliasableField{Union{Int,String}},)) do a
    x = a.f
    takes_int_only(x)
    return x
end === Int
@test Base.infer_return_type((AliasableField{Union{Int,String}},)) do a
    x = a.f
    y = x
    takes_int_only(x)
    return y
end === Int

# `conditional_change` on a slot holding a limited alias narrows the field type, and keeps
# both the alias and the limitation
let 𝕃ᵢ = Compiler.typeinf_lattice(Compiler.NativeInterpreter())
    causes = Compiler.IdSet{Compiler.InferenceState}()
    alias = MustAlias(2, 0, AliasableField{Any}, 1, Any)
    state = Compiler.VarTable(undef, 3)
    for i = 1:3
        state[i] = Compiler.VarState(i == 3 ? Compiler.LimitedAccuracy(alias, causes) : Any, 0, false)
    end
    refinement = Compiler.conditional_change(𝕃ᵢ, state, Conditional(3, 0, Int, Any), :then)
    @test refinement isa Compiler.StateRefinement
    @test refinement.newtyp isa Compiler.LimitedAccuracy && refinement.newtyp.causes == causes
    let newtyp = Compiler.ignorelimited(refinement.newtyp)
        @test newtyp isa MustAlias && newtyp.slot == 2 && newtyp.fldtyp === Int
    end
    # a kind type (from `isa(x, DataType)`) narrows an alias slot the same way
    let typealias = MustAlias(2, 0, AliasableField{Type}, 1, Type)
        state[3] = Compiler.VarState(typealias, 0, false)
        refinement = Compiler.conditional_change(𝕃ᵢ, state, Conditional(3, 0, DataType, Type), :then)
        @test refinement.newtyp == MustAlias(2, 0, AliasableField{Type}, 1, DataType)
    end
    # a slot with a limited plain type keeps its limitation when narrowed
    state[3] = Compiler.VarState(Compiler.LimitedAccuracy(Union{Int,String}, causes), 0, false)
    refinement = Compiler.conditional_change(𝕃ᵢ, state, Conditional(3, 0, Int, String), :then)
    @test refinement.newtyp isa Compiler.LimitedAccuracy && refinement.newtyp.typ === Int
end

maybeget_mustalias_tmerge(x::AliasableField) = x.f
maybeget_mustalias_tmerge(x) = x
@test Base.return_types((Union{Nothing,AliasableField{Any}},)) do x
    isa(maybeget_mustalias_tmerge(x)#=::Any, not MustAlias=#, Int) && throw()
    x
end |> only === Union{Nothing,AliasableField{Any}}

# isa constraint
# --------------

# simple intra-procedural case
@test Base.return_types((AliasableField,)) do a
    if isa(getfield(a, :f), Int)
        return getfield(a, :f)
    end
    return 0
end |> only === Int
@test Base.return_types((AliasableField,)) do a
    if isa(getfield(a, 1), Int)
        return getfield(a, 1)
    end
    return 0
end |> only === Int
@test Base.return_types((AliasableField{Union{Some{Int},Nothing}},)) do a
    if isa(getfield(a, 1), Some)
        return getfield(a, 1)
    end
    throw()
end |> only === Some{Int}
@test Base.return_types((Tuple{Any},)) do t
    if isa(getfield(t, 1), Int)
        return getfield(t, 1)
    end
    return 0
end |> only === Int
@test Base.return_types((Any,)) do a
    x = AliasableFields(a, 0)     # x::PartialStruct(AliasableFields, Any[Any, Const(0)])
    if isa(getfield(x, :f1), Int) # x::PartialStruct(AliasableFields, Any[Int, Const(0)])
        return getfield(x, :f1)
    end
    return 0
end |> only === Int
@test Base.return_types((Any,Any)) do a, b
    x = AliasableFields(a, b)         # x::AliasableFields
    if isa(getfield(x, :f1), Int)     # x::PartialStruct(AliasableFields, Any[Int, Any])
        if isa(getfield(x, :f2), Int) # x::PartialStruct(AliasableFields, Any[Int, Int])
            return getfield(x, :f1), getfield(x, :f2)
        end
    end
    return 0, 0
end |> only === Tuple{Int,Int}
@test Base.return_types((Any,)) do a
    x = AliasableConstField(a, 0)
    if isa(getfield(x, :f1), Int)
        return getfield(x, :f1)
    end
    return 0
end |> only === Int

# shouldn't use refinement information when not worthwhile
@test Base.return_types((AliasableField{Int},)) do a
    if isa(getfield(a, :f), Any)
        return getfield(a, :f) # shouldn't be ::Any
    end
    return 0
end |> only === Int
# shouldn't assume anything about mutable field
@test Base.return_types((Any,Any)) do a, b
    x = AliasableConstField{Any,Any}(a, b)
    if isa(getfield(x, :f2), Int)
        setfield!(x, :f2, z::Any)
        return getfield(x, :f2) # shouldn't be ::Int
    end
    return 0
end |> only === Any
# when abstract type, we shouldn't assume anything
@test Base.return_types((Any,)) do a
    if isa(getfield(a, :mayexist), Int)
        return getfield(a, :mayexist)
    end
    return 0
end |> only === Any

# works inter-procedurally
@test Base.return_types((AliasableField,)) do a
    if isa(a.f, Int)
        return a.f
    end
    return 0
end |> only === Int
@test Base.return_types((Tuple{Any},)) do t
    if isa(t[1], Int)
        return t[1]
    end
    return 0
end |> only === Int
@test Base.return_types((Any,)) do a
    x = AliasableFields(a, 0) # x::PartialStruct(AliasableFields, Any[Any, Const(0)])
    if isa(x.f1, Int)         # x::PartialStruct(AliasableFields, Any[Int, Const(0)])
        return x.f1
    end
    return 0
end |> only === Int
@test Base.return_types((Any,Any)) do a, b
    x = AliasableFields(a, b) # x::AliasableFields
    if isa(x.f1, Int)         # x::PartialStruct(AliasableFields, Any[Int, Any])
        if isa(x.f2, Int)     # x::PartialStruct(AliasableFields, Any[Int, Int])
            return x.f1, x.f2
        end
    end
    return 0, 0
end |> only === Tuple{Int,Int}
@test Base.return_types((Any,)) do a
    x = AliasableConstField(a, 0)
    if isa(x.f1, Int)
        return x.f1
    end
    return 0
end |> only === Int
getf(a) = a.f
@test Base.return_types((AliasableField,)) do a
    if isa(getf(a), Int)
        return getf(a)
    end
    return 0
end |> only === Int

# merge of same `MustAlias`s
merge_same_aliases(b, a) = b ? _merge_same_aliases1(a) : _merge_same_aliases2(a) # MustAlias(a, Const(:f1), Union{Int,Nothing})
_merge_same_aliases1(a) = (@assert isa(a.f, Int); a.f) # ::MustAlias(a, Const(:f1), Int)
_merge_same_aliases2(a) = (@assert isa(a.f, Nothing); a.f) # ::MustAlias(a, Const(:f1), Nothing)
@test Base.return_types((Bool,AliasableField,)) do b, a
    return merge_same_aliases(b, a) # ::Union{Int,Nothing}
end |> only === Union{Nothing,Int}
_merge_same_aliases3(a) = (@assert isa(a.f, String); a.f) # ::MustAlias(a, Const(:f1), String)
merge_same_aliases_nonconst(b, a) = b ? _merge_same_aliases1(a) : _merge_same_aliases3(a) # MustAlias(a, Const(:f1), Union{Int,String})
@test Base.return_types((Bool,AliasableField,)) do b, a
    if isa(merge_same_aliases_nonconst(b, a), Int)
        return a.f # ::Int
    end
    return 0
end |> only === Int

# call-site refinement
isaint(a) = isa(a, Int)
@test Base.return_types((AliasableField,)) do a
    if isaint(a.f)
        return a.f
    end
    return 0
end |> only === Int
# handle multiple call-site refinement targets
isasome(_) = true
isasome(::Nothing) = false
@test Base.infer_return_type((AliasableField{Union{Int,Nothing}},)) do a
    if isasome(a.f)
        return a.f
    end
    return 0
end === Int

# appropriate lattice order
@test Base.return_types((AliasableField{Any},)) do x
    v = x.f        # ::MustAlias(2, AliasableField{Any}, 1, Any)
    if isa(v, Int) # ::Conditional(3, _, Int, Any)
        v = v      # ::Int (∵ Int ⊑ MustAlias(2, AliasableField{Any}, 1, Any))
    else
        v = 42
    end
    return v
end |> only === Int

# complicated callsite refinement cases
from_interconditional_check11(y::Int, ::AliasableField) = y > 0
@test Base.return_types((AliasableField{Any},)) do x
    if from_interconditional_check11(x.f, x)
        return x.f
    end
    return 0
end |> only === Int
from_interconditional_check12(::AliasableField, y::Int) = y > 0
@test Base.return_types((AliasableField{Any},)) do x
    if from_interconditional_check12(x, x.f)
        return x.f
    end
    return 0
end |> only === Int
from_interconditional_check21(y, ::Union{Int,String}) = isa(y, Int)
@test Base.return_types((AliasableField{Any},)) do x
    if from_interconditional_check21(x.f, x.f)
        return x.f
    end
    return 0
end |> only === Int
from_interconditional_check22(::Union{Int,String}, y) = isa(y, Int)
@test Base.return_types((AliasableField{Any},)) do x
    if from_interconditional_check22(x.f, x.f)
        return x.f
    end
    return 0
end |> only === Int

# a field alias is a different refinement target from its parent slot (JuliaLang/julia#63981)
from_interconditional_check31(x::AliasableField, _) = isa(x.f, Int)
@test Base.infer_return_type((AliasableField{Any},)) do x
    if from_interconditional_check31(x, x.f)
        return x.f
    end
    return nothing
end === Union{Int,Nothing}
from_interconditional_check32(_, x::AliasableField) = isa(x.f, Int)
@test Base.infer_return_type((AliasableField{Any},)) do x
    if from_interconditional_check32(x.f, x)
        return x.f
    end
    return nothing
end === Union{Int,Nothing}
issue63981_mk(x) = (; status = x > 0 ? :a : :b, n = x)
issue63981_f(nt, _) = nt.status === :a
@test Base.infer_return_type((Int,)) do x
    nt = issue63981_mk(x)
    return issue63981_f(nt, nt.n)
end === Bool

# refine the aliased field when the argument is a slot holding a `MustAlias` of a field
# whose type isn't a `Type`
from_interconditional_check41_mk(c) = (; f = (; s = c ? :a : :b, n = 1))
from_interconditional_check41(y) = y.s === :a
@test Base.infer_return_type((Bool,)) do c
    x = from_interconditional_check41_mk(c)
    y = x.f
    if from_interconditional_check41(y)
        return Val(x.f.s)
    end
    return nothing
end === Union{Val{:a},Nothing}

# constant propagation gets an argument that aliases a field of another argument as `MustAlias`:
# the callee can still return a refinement of that argument
Base.@constprop :aggressive aliased_arg_check1(strict, _, y) = strict ? isa(y, Int) : isa(y, Integer)
Base.@constprop :aggressive function aliased_arg_check2(strict, _, y)
    if strict ? isa(y, Int) : isa(y, Integer)
        return true
    end
    return false
end
Base.@constprop :aggressive function aliased_arg_check3(strict, x, y)
    x.f2 && return false
    return strict ? isa(y, Int) : isa(y, Integer)
end
for check in (aliased_arg_check1, aliased_arg_check2, aliased_arg_check3)
    @test Base.infer_return_type((AliasableFields{Any,Bool},)) do x
        y = x.f1
        if check(true, x, y)
            return y
        end
        return 0
    end === Int
end

# prioritize constraints on slot objects
# https://github.com/aviatesk/JET.jl/issues/509
struct JET509
    list::Union{Tuple{},Vector{Int}}
end
jet509_hasitems(list) = length(list) >= 1
@test Base.return_types((JET509,)) do ilist::JET509
    list = ilist.list
    if jet509_hasitems(list)
        return list
    end
    error("list is empty")
end |> only == Vector{Int}

# don't form nested slot wrappers
@test Base.infer_return_type((NullableAliasableFields{NullableAliasableFields},)) do x
    y = getfield(x, :f1)
    if isdefined(y, :f2) && isa(getfield(y, :f2), Int)
        return getfield(y, :f2)
    end
    return 0
end == Int

# === constraint
# --------------

# simple symmetric tests
@test Base.return_types((AliasableField,)) do x
    if x.f === 0
        return x.f
    end
    return 0
end |> only === Int
@test Base.return_types((AliasableField,)) do x
    if 0 === x.f
        return x.f
    end
    return 0
end |> only === Int
# NOTE we prioritize constraints on aliased field over those on slots themselves
@test Base.return_types((AliasableField,Int,)) do x, a
    if x.f === a
        return x.f
    end
    return 0
end |> only === Int
@test Base.return_types((AliasableField,Int,)) do x, a
    if a === x.f
        return x.f
    end
    return 0
end |> only === Int
@test Base.infer_return_type((AliasableField{Union{Nothing,Int}},)) do x
    if !isnothing(x.f)
        return x.f
    end
    return 0
end === Int
@test Base.infer_return_type((AliasableField{Union{Some{Int},Nothing}},)) do x
    if !isnothing(x.f)
        return x.f
    end
    throw()
end === Some{Int}

# handle the edge case
@eval intermustalias_edgecase(_) = $(Compiler.InterMustAlias(2, Some{Any}, 1, Int))
Base.return_types(intermustalias_edgecase, (Any,)) # create cache
@test Base.return_types((Any,)) do x
    intermustalias_edgecase(x)
end |> only === Compiler.InterMustAlias

@test Base.infer_return_type((AliasableField,Integer,)) do a, x
    s = (;x)
    if getfield(a, :f) isa Symbol
        return getfield(s, getfield(a, :f))
    end
    return 0
end == Integer

# `isdefined` accuracy for `MustAlias`
@test Base.infer_return_type((Any,)) do x
    xx = Ref{Any}(x)
    xxx = Some{Any}(xx)
    Val(isdefined(xxx.value, :x))
end == Val{true}

# Test union splitting for MustAlias
struct GetSomethingA; x::Union{Nothing,Int}; end
struct GetSomethingB; x::Int; end
getsomethingx(a::GetSomethingA) = something(a.x, 0)
getsomethingx(b::GetSomethingB) = b.x
@test Base.infer_return_type((Union{GetSomethingA,GetSomethingB},)) do x
    getsomethingx(x)
end == Int

# https://github.com/JuliaLang/julia/issues/59975
struct Issue59975; a; end
function issue59975(x::Issue59975)
   if x.a isa Int
        return x.a
    end
    return 0
end
@test Base.infer_return_type(issue59975, (Issue59975,)) == Int

@testset "issue #56913: `BoundsError` in type inference" begin
    R = UnitRange{Int}
    @test Core.TypeEgal{AbstractVector} == Base.infer_return_type(Base.promote_typeof, Tuple{R, R, Vector{Any}, Vararg{R}})
    @test Core.TypeEgal{AbstractVector} == Base.infer_return_type(Base.promote_typeof, Tuple{R, R, Vector{Any}, R, Vararg{R}})
end

# issue #61953: `constprop_cache_lookup` asserted that all cached const-prop results for a
# `MethodInstance` share their `argtypes` length. That is false for an `mi` whose `specTypes`
# ends in an unbounded `Vararg` (its trailing varargs are not specialized to a fixed arity):
# such an `mi` can be const-propagated at multiple arities, yielding cached results whose
# `argtypes` differ in length. This is a reduction of the original report (inferring
# `Polyhedra.points` over a `CDDLib.CDDGeneratorMatrix`): a varargs `constructpolyhedron` whose
# trailing iterators are a large `Union` keyed on a union-constrained coefficient type var, so
# type intersection widens differing-arity calls to the same unbounded-`Vararg` `mi`.
module Issue61953
    const CoefT = Union{Float64, Rational{BigInt}}
    abstract type Rep{T} end
    abstract type VRep{T} <: Rep{T} end
    struct Line{T, AT<:AbstractVector{T}} end
    struct Ray{T, AT<:AbstractVector{T}} end
    abstract type AbstractRepIterator{T, ElemT} end
    struct AllRepIterator{T, ElemT, LinElemT, LRT<:AbstractRepIterator{T, LinElemT}, RT<:AbstractRepIterator{T, ElemT}} end
    const ElemIt{ElemT} = Union{AllRepIterator{<:Any, ElemT}, AbstractRepIterator{<:Any, ElemT}, AbstractVector{ElemT}}
    const It{T} = Union{ElemIt{<:AbstractVector{T}}, ElemIt{<:Line{T}}, ElemIt{<:Ray{T}}}
    const SINK = Ref{Any}(nothing)
    mkrep(::Type{R}, d, it...) where {R} = R(length(it))
    function constructpolyhedron(RepT::Type{<:Rep{T}}, d, p::Tuple{Vararg{Rep}}, it::It{T}...) where {T}
        SINK[] = d # observable effect, so const-prop is preferred over (semi-)concrete eval
        return mkrep(RepT, d, it...)::RepT
    end
    mutable struct ConcreteV{T<:CoefT} <: VRep{T}; x::Int; end
    # a statically-unknown-length iterator collection (splat yields a trailing `Vararg`)...
    itervar(p::VRep{T}) where {T} = Base.inferencebarrier(())::Tuple{Vararg{It{T}}}
    # ...and a fixed-length one (splat yields concrete trailing arguments)
    iterfix(p::VRep{T}) where {T} = ntuple(_ -> Base.inferencebarrier(nothing)::It{T}, Val(3))
    asrep(p::VRep{T}) where {T} = Base.inferencebarrier(p)::VRep{T}
    abstractrep(::Type{T}) where {T} = Base.inferencebarrier(ConcreteV{T})::Type{<:VRep{T}}
    cvar(p::VRep{T}) where {T} = constructpolyhedron(abstractrep(T), 2, (asrep(p),), itervar(p)...)
    cfix(p::VRep{T}) where {T} = constructpolyhedron(abstractrep(T), 2, (asrep(p),), iterfix(p)...)
    driver(p::VRep{<:CoefT}) = (cvar(p), cfix(p))
end
@test Base.infer_return_type(Issue61953.driver, Tuple{Issue61953.ConcreteV{<:Issue61953.CoefT}}) <: Tuple

function f25579(g)
    h = g[]
    t = (h === nothing)
    h = 3.0
    return t ? typeof(h) : typeof(h)
end
@test @inferred f25579(Ref{Union{Nothing, Int}}(nothing)) == Float64
@test @inferred f25579(Ref{Union{Nothing, Int}}(1)) == Float64
function g25579(g)
    h = g[]
    h = (h === nothing)
    return h ? typeof(h) : typeof(h)
end
@test @inferred g25579(Ref{Union{Nothing, Int}}(nothing)) == Bool
@test @inferred g25579(Ref{Union{Nothing, Int}}(1)) == Bool
function h25579(g)
    h = g[]
    t = (h === nothing)
    try
        h = -1.25
        error("continue at catch block")
    catch
    end
    return t ? typeof(h) : typeof(h)
end
@test Base.return_types(h25579, (Base.RefValue{Union{Nothing, Int}},)) ==
        Any[Core.TypeEgal{Float64}]

f26172(v) = Val{length(Base.tail(ntuple(identity, v)))}() # Val(M-1)
g26172(::Val{0}) = ()
g26172(v) = (nothing, g26172(f26172(v))...)
@test @inferred(g26172(Val(10))) === ntuple(_ -> nothing, 10)

function conflicting_assignment_conditional()
    x = iterate([])
    if x === (x = 4; nothing)
        return x
    end
    return 5
end
@test @inferred(conflicting_assignment_conditional()) === 4

# https://github.com/JuliaLang/julia/issues/45499
@test Base.return_types((Vector{Int},Int,)) do xs, x
    if (i = findfirst(==(x), xs)) !== nothing
        return i
    end
    return 0
end |> only === Int

# 26826 constant prop through varargs

struct Foo26826{A,B}
    a::A
    b::B
end

x26826 = rand()

apply26826(f, args...) = f(args...)

# We use getproperty to drive these tests because it requires constant
# propagation in order to lower to a well-inferred getfield call.
f26826(x) = apply26826(Base.getproperty, Foo26826(1, x), :b)

@test @inferred(f26826(x26826)) === x26826

getfield26826(x, args...) = Base.getproperty(x, getfield(args, 2))

g26826(x) = getfield26826(x, :a, :b)

@test @inferred(g26826(Foo26826(1, x26826))) === x26826

# Somewhere in here should be a single getfield call, and it should be inferred as Float64.
# If this test is broken (especially if inference is getting a correct, but loose result,
# like a Union) then it's potentially an indication that the optimizer isn't hitting the
# InferenceResult cache properly for varargs methods.
let ct = code_typed(f26826, (Float64,))[1]
    typed_code, retty = ct.first, ct.second
    found_poorly_typed_getfield_call = false
    for i = 1:length(typed_code.code)
        stmt = typed_code.code[i]
        rhs = Meta.isexpr(stmt, :(=)) ? stmt.args[2] : stmt
        if Meta.isexpr(rhs, :call) && rhs.args[1] == GlobalRef(Base, :getfield) && typed_code.ssavaluetypes[i] !== Float64
            found_poorly_typed_getfield_call = true
        end
    end
    @test !found_poorly_typed_getfield_call && retty === Float64
end

# 27059 fix fieldtype vararg and union handling

f27059(::Type{T}) where T = i -> fieldtype(T, i)
T27059 = Tuple{Float64,Vararg{Float32}}
@test f27059(T27059)(2) === fieldtype(T27059, 2) === Float32
@test f27059(Union{T27059,Tuple{Vararg{Symbol}}})(2) === Union{Float32,Symbol}
@test fieldtype(Union{Tuple{Int,Symbol},Tuple{Float64,String}}, 1) === Union{Int,Float64}
@test fieldtype(Union{Tuple{Int,Symbol},Tuple{Float64,String}}, 2) === Union{Symbol,String}
@test fieldtype(Union{Tuple{T,Symbol},Tuple{S,String}} where {T<:Number,S<:T}, 1) === Union{S,T} where {T<:Number,S<:T}

# PR #27068, improve `ifelse` inference

@noinline _f_ifelse_isa_() = rand(Bool) ? 1 : nothing
function _g_ifelse_isa_()
    x = _f_ifelse_isa_()
    ifelse(isa(x, Nothing), 1, x)
end
@test Base.return_types(_g_ifelse_isa_, ()) == [Int]

# Conditional forwarding
# ======================

# forward `Conditional` if it conveys a constraint on any other argument
ifelselike(cnd, x, y) = cnd ? x : y

@test Base.return_types((Any,Int,)) do x, y
    ifelselike(isa(x, Int), x, y)
end |> only == Int

# should work nicely with union-split
@test Base.return_types((Union{Int,Nothing},)) do x
    ifelselike(isa(x, Int), x, 0)
end |> only == Int

@test Base.return_types((Any,Int)) do x, y
    ifelselike(!isa(x, Int), y, x)
end |> only == Int

@test Base.return_types((Any,Int)) do x, y
    a = ifelselike(x === 0, x, 0) # ::Const(0)
    if a == 0
        return y
    else
        return nothing # dead branch
    end
end |> only == Int

# pick up the first if there are multiple constrained arguments
@test Base.return_types((Any,)) do x
    ifelselike(isa(x, Int), x, x)
end |> only == Any

# just propagate multiple constraints
ifelselike2(cnd1, cnd2, x, y, z) = cnd1 ? x : cnd2 ? y : z
@test Base.return_types((Any,Any)) do x, y
    ifelselike2(isa(x, Int), isa(y, Int), x, y, 0)
end |> only == Int

# work with `invoke`
@test Base.return_types((Any,Any)) do x, y
    @invoke ifelselike(isa(x, Int), x::Any, y::Int)
end |> only == Int

# don't be confused with vararg method
vacond(cnd, va...) = cnd ? va : 0
@test Base.return_types((Any,)) do x
    # at runtime we will see `va::Tuple{Tuple{Int,Int}, Tuple{Int,Int}}`
    vacond(isa(x, Tuple{Int,Int}), x, x)
end |> only == Union{Int,Tuple{Any,Any}}

let A = Core.Const(true)
    B = Core.InterConditional(2, Tuple, Union{})
    C = Core.InterConditional(2, Any, Union{})
    L = Compiler.ipo_lattice(Compiler.NativeInterpreter())
    @test !⊑(L, A, B)
    @test ⊑(L, B, A)
    @test tmerge(L, A, B) == C
    @test ⊑(L, A, C)
end
function tail_is_ntuple((@nospecialize t::Tuple))
    if unknown
        t isa Tuple
    else
        tail_is_ntuple(t)
    end
end
tail_is_ntuple_val((@nospecialize t::Tuple)) = Val(tail_is_ntuple(t))
@test Base.return_types(tail_is_ntuple, (Tuple,)) |> only === Bool
@test Base.return_types(tail_is_ntuple_val, (Tuple,)) |> only === Val{true}
function condgoto(x, q)
    h = x isa Int
    q && @goto a
    @label b; h = false
    @label a; h = false; @goto b
end
@test Base.infer_return_type(condgoto, (Any, Bool)) === Union{}

# https://github.com/JuliaLang/julia/issues/47435
is_closed_ex(e::InvalidStateException) = true
is_closed_ex(e) = false
function issue47435()
    try
    catch e
        println("caught $e: $(is_closed_ex(e))")
    end
end
@test only(Base.return_types(issue47435)) === Nothing

# demonstrate extra constraint propagation for Base.ifelse
@test Base.return_types((Any,Int,)) do x, y
    ifelse(isa(x, Int), x, y)
end |> only == Int

# forward conditional information imposed on SSA that is alised to a slot
@test Base.return_types((Any,Vector{Any})) do x, y
    z = x
    ifelselike(isa(z, Int), z, length(y))
end |> only === Int

# Equivalence of Const(T.instance) and T for singleton types
@test Const(nothing) ⊑ Nothing && Nothing ⊑ Const(nothing)

# https://github.com/JuliaLang/julia/pull/47947
# correct `apply_type` inference of `NamedTuple{(), <:Any}`
@test (() -> NamedTuple{(), <:Any})() isa UnionAll

# Don't pessimize apply_type to anything worse than Type (or TypeVar). An `==`-only
# `Type{Union}` head isn't pinned down (#61323), so these widen to the Type/TypeVar floor.
@test only(Base.return_types(Core.apply_type, Tuple{Type{Union}})) == Union{Type,TypeVar}
@test only(Base.return_types(Core.apply_type, Tuple{Type{Union},Any})) == Union{Type,TypeVar}
@test only(Base.return_types(Core.apply_type, Tuple{Type{Union},Any,Any})) == Union{Type,TypeVar}
@test only(Base.return_types(Core.apply_type, Tuple{Type{Union},Int})) == Union{Type,TypeVar}
@test only(Base.return_types(Core.apply_type, Tuple{Type{Union},Any,Int})) == Union{Type,TypeVar}
@test only(Base.return_types(Core.apply_type, Tuple{Any})) == Any
@test only(Base.return_types(Core.apply_type, Tuple{Any,Any})) == Any

# `apply_type_tfunc` accuracy for constrained type construction
# https://github.com/JuliaLang/julia/issues/47089
struct Issue47089{A<:Number,B<:Number} end
let apply_type_tfunc = Compiler.apply_type_tfunc
    𝕃 = Compiler.fallback_lattice
    Const = Core.Const
    A = Type{<:Integer}
    @test apply_type_tfunc(𝕃, Const(Issue47089), A, A) <: (Type{Issue47089{A,B}} where {A<:Integer, B<:Integer})
    @test apply_type_tfunc(𝕃, Const(Issue47089), Const(Int), Const(Int), Const(Int)) === Union{}
    @test apply_type_tfunc(𝕃, Const(Issue47089), Const(String)) === Union{}
    @test apply_type_tfunc(𝕃, Const(Issue47089), Const(AbstractString)) === Union{}
    @test apply_type_tfunc(𝕃, Const(Issue47089), Type{Ptr}, Type{Ptr{T}} where T) === Base.rewrap_unionall(Type{Issue47089.body.body}, Issue47089)
    # check complexity size limiting
    @test apply_type_tfunc(𝕃, Const(Val), Type{Pair{Pair{Pair{Pair{A,B},C},D},E}} where {A,B,C,D,E}) == Type{Val{Pair{A, B}}} where {A, B}
    @test apply_type_tfunc(𝕃, Const(Pair), Base.rewrap_unionall(Type{Pair.body.body},Pair), Type{Pair{Pair{Pair{Pair{A,B},C},D},E}} where {A,B,C,D,E}) == Type{Pair{Pair{A, B}, Pair{C, D}}} where {A, B, C, D}
    @test apply_type_tfunc(𝕃, Const(Val), Type{Union{Int,Pair{Pair{Pair{Pair{A,B},C},D},E}}} where {A,B,C,D,E}) == Type{Val{_A}} where _A
end
@test only(Base.return_types(keys, (Dict{String},))) == Base.KeySet{String, T} where T<:(Dict{String})
@test only(Base.return_types((r)->similar(Array{typeof(r[])}, 1), (Base.RefValue{Array{Int}},))) == Vector{Array{Int, N}} where N
@test only(Base.return_types((r)->similar(Array{typeof(r[])}, 1), (Base.RefValue{Array{<:Real}},))) == Vector{Array{T, N}} where {T<:Real, N}
# test complexity limit on apply_type on a function capturing functions returning functions
@test only(Base.return_types(Base.afoldl, (typeof((m, n) -> () -> Returns(nothing)(m, n)), Function, Function, Vararg{Function}))) === Function

let A = Tuple{A,B,C,D,E,F,G,H} where {A,B,C,D,E,F,G,H}
    B = Compiler.rename_unionall(A)
    for i in 1:8
        @test A.var != B.var && (i == 1 ? A == B : A != B)
        A, B = A.body, B.body
    end
end

# PR 27351, make sure optimized type intersection for method invalidation handles typevars

abstract type AbstractT27351 end
struct T27351 <: AbstractT27351 end
for i27351 in 1:15
    @eval f27351(::Val{$i27351}, ::AbstractT27351, ::AbstractT27351) = $i27351
end
f27351(::T, ::T27351, ::T27351) where {T} = 16
@test_throws MethodError f27351(Val(1), T27351(), T27351())

# Domsort stress test (from JLD2.jl) - Issue #27625
function JLD2_hash(k::Ptr{UInt8}, n::Integer=length(k), initval::UInt32=UInt32(0))
    # Set up the internal state
    a = b = c = 0xdeadbeef + convert(UInt32, n) + initval

    ptr = k
    @inbounds while n > 12
        a += unsafe_load(convert(Ptr{UInt32}, ptr))
        ptr += 4
        b += unsafe_load(convert(Ptr{UInt32}, ptr))
        ptr += 4
        c += unsafe_load(convert(Ptr{UInt32}, ptr))
        (a, b, c) = mix(a, b, c)
        ptr += 4
        n -= 12
    end
    @inbounds if n > 0
        if n == 12
            c += unsafe_load(convert(Ptr{UInt32}, ptr+8))
            @goto n8
        elseif n == 11
            c += UInt32(unsafe_load(Ptr{UInt8}(ptr+10)))<<16
            @goto n10
        elseif n == 10
            @label n10
            c += UInt32(unsafe_load(Ptr{UInt8}(ptr+9)))<<8
            @goto n9
        elseif n == 9
            @label n9
            c += unsafe_load(ptr+8)
            @goto n8
        elseif n == 8
            @label n8
            b += unsafe_load(convert(Ptr{UInt32}, ptr+4))
            @goto n4
        elseif n == 7
            @label n7
            b += UInt32(unsafe_load(Ptr{UInt8}(ptr+6)))<<16
            @goto n6
        elseif n == 6
            @label n6
            b += UInt32(unsafe_load(Ptr{UInt8}(ptr+5)))<<8
            @goto n5
        elseif n == 5
            @label n5
            b += unsafe_load(ptr+4)
            @goto n4
        elseif n == 4
            @label n4
            a += unsafe_load(convert(Ptr{UInt32}, ptr))
        elseif n == 3
            @label n3
            a += UInt32(unsafe_load(Ptr{UInt8}(ptr+2)))<<16
            @goto n2
        elseif n == 2
            @label n2
            a += UInt32(unsafe_load(Ptr{UInt8}(ptr+1)))<<8
            @goto n1
        elseif n == 1
            @label n1
            a += unsafe_load(ptr)
        end
        c = a + b + c
    end
    c
end
@test isa(code_typed(JLD2_hash, Tuple{Ptr{UInt8}, Int, UInt32}), Array)

# issue #19668
struct Foo19668
    Foo19668(; kwargs...) = new()
end
@test Base.return_types(Foo19668, ()) == [Foo19668]

# this `if` statement is necessary; make sure front-end var promotion isn't fooled
# by simple control flow.
if true
    struct Bar19668
        x
        Bar19668(; x=true) = new(x)
    end
end
@test Base.return_types(Bar19668, ()) == [Bar19668]

if false
    struct RD19668
        x
        RD19668() = new(0)
    end
else
    struct RD19668
        x
        RD19668(; x = true) = new(x)
    end
end
@test Base.return_types(RD19668, ()) == [RD19668]

# issue #15276
function f15276(x)
    if x > 1
    else
        y = 2
        z->y
    end
end
@test Base.return_types(f15276(1), (Int,)) == [Int]

# issue #29326
function f29326()::Any
    begin
        a = 1
        (() -> a)()
    end
end
@test Base.return_types(f29326, ()) == [Int]

function g15276()
    spp = Int[0]
    sol = [spp[i] for i=1:0]
    if false
        spp[1]
    end
    sol
end
@test g15276() isa Vector{Int}

function inbounds_30563()
    local y
    @inbounds for i in 1:10
        y = (m->2i)(0)
    end
    return y
end
@test Base.return_types(inbounds_30563, ()) == Any[Int]

function ifs_around_var_capture()
    if false end
    x = 1
    if false end
    f = y->x
    f(0)
end
@test Base.return_types(ifs_around_var_capture, ()) == Any[Int]

# issue #27316 - inference shouldn't hang on these
f27316(::Vector) = nothing
f27316(::Any) = f27316(Any[][1]), f27316(Any[][1])
let expected = NTuple{2, Union{Nothing, Tuple{Any, Any}}}
    @test Tuple{Nothing, Nothing} <: only(Base.return_types(f27316, Tuple{Int})) == expected # we may be able to improve this bound in the future
end
function g27316()
    x = nothing
    while rand() < 0.5
        x = (x,)
    end
    return x
end
@test Tuple{Tuple{Nothing}} <: only(Base.return_types(g27316, Tuple{})) == Union{Nothing, Tuple{Any}} # we may be able to improve this bound in the future
const R27316 = Tuple{Tuple{Vector{T}}} where T
h27316_(x) = (x,)
h27316_(x::Tuple{Vector}) = (Any[x][1],)::R27316 # a UnionAll of a Tuple, not vice versa!
function h27316()
    x = [1]
    while rand() < 0.5
        x = h27316_(x)
    end
    return x
end
@test Tuple{Tuple{Vector{Int}}} <: only(Base.return_types(h27316, Tuple{})) == Union{Vector{Int}, Tuple{Any}} # we may be able to improve this bound in the future

# PR 27434, inference when splatting iterators with type-based state
splat27434(x) = (x...,)
struct Iterator27434
    x::Int
    y::Int
    z::Int
end
Base.iterate(i::Iterator27434) = i.x, Val(1)
Base.iterate(i::Iterator27434, ::Val{1}) = i.y, Val(2)
Base.iterate(i::Iterator27434, ::Val{2}) = i.z, Val(3)
Base.iterate(::Iterator27434, ::Any) = nothing
@test @inferred(splat27434(Iterator27434(1, 2, 3))) == (1, 2, 3)
@test @inferred((1, 2, 3) == (1, 2, 3))
@test only(Base.return_types(splat27434, Tuple{typeof(Iterators.repeated(1))})) == Union{}

# A splat in a cycle with `iterate`: the call has to be inferred again when more is known about
# what `iterate` returns, even though the type of the call is already `Any`
struct RecursiveSplat; n::Int; end
@noinline count_splatted(xs...) = Base.inferencebarrier(length(xs))
splat_recursively(itr) = count_splatted(itr...)
function Base.iterate(itr::RecursiveSplat, state::Int=0)
    itr.n == 0 && return nothing
    x = splat_recursively(RecursiveSplat(itr.n - 1))
    return state == 0 ? (x, 1) : nothing
end
@test splat_recursively(RecursiveSplat(0)) == 0
@test splat_recursively(RecursiveSplat(1)) == 1

# issue #32465
let rt = Base.return_types(splat27434, (NamedTuple{(:x,), Tuple{T}} where T,))
    @test rt == Any[Tuple{Any}]
    @test !Base.has_free_typevars(rt[1])
end

# issue #27078
f27078(T::Type{S}) where {S} = isa(T, UnionAll) ? f27078(T.body) : T
T27078 = Vector{Vector{T}} where T
@test f27078(T27078) === T27078.body

# issue #28070
g28070(f, args...) = f(args...)
@test @inferred g28070(Core._apply, Base.:/, (1.0, 1.0)) == 1.0
@test @inferred g28070(Core._apply_iterate, Base.iterate, Base.:/, (1.0, 1.0)) == 1.0

# issue #28079
struct Foo28079 end
@inline h28079(x, args...) = g28079(x, args...)
@inline g28079(::Any, f, args...) = f(args...)
test28079(p, n, m) = h28079(Foo28079(), Base.pointerref, p, n, m)
cinfo_unoptimized = code_typed(test28079, (Ptr{Float32}, Int, Int); optimize=false)[].first
cinfo_optimized = code_typed(test28079, (Ptr{Float32}, Int, Int); optimize=true)[].first
@test cinfo_unoptimized.ssavaluetypes[end-1] === cinfo_optimized.ssavaluetypes[end-1] === Float32

# issue #27907
ig27907(T::Type, N::Integer, offsets...) = ig27907(T, T, N, offsets...)

function ig27907(::Type{T}, ::Type, N::Integer, offsets...) where {T}
    if length(offsets) < N
        return typeof(ig27907(T, N, offsets..., 0))
    else
        return 0
    end
end

@test ig27907(Int, Int, 1, 0) == 0

# issue #28279
# ensure that lowering doesn't move these into statement position, which would require renumbering
@eval function f28279(b::Bool)
    let i = 1
        while $(>)(i, b)
            i = $(-)(i, 1)
        end
        if b end
        return $(+)(i, 1)
    end
end
code28279 = code_lowered(f28279, (Bool,))[1].code
oldcode28279 = deepcopy(code28279)
ssachangemap = fill(0, length(code28279))
labelchangemap = fill(0, length(code28279))
let i
    for i in 1:length(code28279)
        stmt = code28279[i]
        if isa(stmt, GotoIfNot)
            ssachangemap[i] = 1
            if i < length(code28279)
                labelchangemap[i + 1] = 1
            end
        end
    end
end
Compiler.renumber_ir_elements!(code28279, ssachangemap, labelchangemap)
@test length(code28279) === length(oldcode28279)
offset = 1
let i
    for i in 1:length(code28279)
        if i == length(code28279)
            @test isa(code28279[i], ReturnNode)
            @test isa(oldcode28279[i], ReturnNode)
            @test code28279[i].val.id == (oldcode28279[i].val.id + offset - 1)
        elseif isa(code28279[i], GotoIfNot)
            @test isa(oldcode28279[i], GotoIfNot)
            @test code28279[i].cond == oldcode28279[i].cond
            @test code28279[i].dest == (oldcode28279[i].dest + offset)
            global offset += 1
        else
            @test code28279[i] == oldcode28279[i]
        end
    end
end

# issue #28356
# unit test to make sure countunionsplit overflows gracefully
# we don't care what number is returned as long as it's large
@test Compiler.unionsplitcost(Compiler.JLTypeLattice(), Any[Union{Int32, Int64} for i=1:80]) > 100000
@test Compiler.unionsplitcost(Compiler.JLTypeLattice(), Any[Union{Int8, Int16, Int32, Int64}]) == 2
@test Compiler.unionsplitcost(Compiler.JLTypeLattice(), Any[Union{Int8, Int16, Int32, Int64}, Union{Int8, Int16, Int32, Int64}, Int8]) == 8
@test Compiler.unionsplitcost(Compiler.JLTypeLattice(), Any[Union{Int8, Int16, Int32, Int64}, Union{Int8, Int16, Int32}, Int8]) == 6
@test Compiler.unionsplitcost(Compiler.JLTypeLattice(), Any[Union{Int8, Int16, Int32}, Union{Int8, Int16, Int32, Int64}, Int8]) == 6

# make sure compiler doesn't hang in union splitting

struct S28356{T<:Union{Float64,Float32}}
x1::T
x2::T
x3::T
x4::T
x5::T
x6::T
x7::T
x8::T
x9::T
x10::T
x11::T
x12::T
x13::T
x14::T
x15::T
x16::T
x17::T
x18::T
x19::T
x20::T
x21::T
x22::T
x23::T
x24::T
x25::T
x26::T
x27::T
x28::T
x29::T
x30::T
x31::T
x32::T
x33::T
x34::T
x35::T
x36::T
x37::T
x38::T
x39::T
x40::T
x41::T
x42::T
x43::T
x44::T
x45::T
x46::T
x47::T
x48::T
x49::T
x50::T
x51::T
x52::T
x53::T
x54::T
x55::T
x56::T
x57::T
x58::T
x59::T
x60::T
x61::T
x62::T
x63::T
x64::T
x65::T
x66::T
x67::T
x68::T
x69::T
x70::T
x71::T
x72::T
x73::T
x74::T
x75::T
x76::T
x77::T
x78::T
x79::T
x80::T
end

function f28356(::Type{T}) where {T<:Union{Float64,Float32}}
    S28356(T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0),T(0))
end

h28356() = f28356(Any[Float64][1])

@test h28356() isa S28356{Float64}

# Issue #28444
mutable struct foo28444
    a::Int
    b::Int
end
function bar28444()
    a = foo28444(1, 2)
    c, d = a.a, a.b
    e = (c, d)
    e[1]
end
@test bar28444() == 1

# issue #28641
struct VoxelIndices{T <: Integer}
    voxCrnrPos::NTuple{8,NTuple{3,T}}
    voxEdgeCrnrs::NTuple{19, NTuple{2,T}}
    voxEdgeDir::NTuple{19,T}
    voxEdgeIx::NTuple{8,NTuple{8,T}}
    subTets::NTuple{6,NTuple{4,T}}
    tetEdgeCrnrs::NTuple{6,NTuple{2,T}}
    tetTri::NTuple{16,NTuple{6,T}}
end
f28641(x::VoxelIndices, f) = getfield(x, f)
@test Base.return_types(f28641, (Any,Symbol)) == Any[Tuple]

# issue #29036
function f29036(s, i)
    val, i = iterate(s, i)
    val
end
@test Base.return_types(f29036, (String, Int)) == Any[Char]

# issue #26729
module I26729
struct Less{O}
    is_less::O
end

struct By{T,O}
    by::T
    is_less::O
end

struct Reverse{O}
    is_less::O
end

function get_order(by = identity, func = isless, rev = false)
    ord = By(by, Less(func))
    rev ? Reverse(ord) : ord
end

get_order_kwargs(; by = identity, func = isless, rev = false) = get_order(by, func, rev)

# test that this doesn't cause an internal error
get_order_kwargs()
end

# Test that tail-like functions don't block constant propagation
my_tail_const_prop(i, tail...) = tail
function foo_tail_const_prop()
    Val{my_tail_const_prop(1,2,3,4)}()
end
@test (@inferred foo_tail_const_prop()) == Val{(2,3,4)}()

# PR #28955

a28955(f, args...) = f(args...)
b28955(args::Tuple) = a28955(args...)
c28955(args...) = b28955(args)
d28955(f, x, y) = c28955(f, Bool, x, y)
f28955(::Type{Bool}, x, y) = x
f28955(::DataType, x, y) = y

@test @inferred(d28955(f28955, 1, 2.0)) === 1

function g28955(x, y)
    _1 = tuple(Bool)
    _2 = isa(y, Int) ? nothing : _1
    _3 = tuple(_1..., x...)
    return getfield(_3, 1)
end

@test @inferred(g28955((1,), 1.0)) === Bool

# Test that inlining can look through repeated _apply_iterates
foo_inlining_apply(args...) = ccall(:jl_, Nothing, (Any,), args[1])
bar_inlining_apply() = Core._apply_iterate(iterate, Core._apply_iterate, (iterate,), (foo_inlining_apply,), ((1,),))
let ci = code_typed(bar_inlining_apply, Tuple{})[1].first
    @test length(ci.code) == 2
    @test ci.code[1].head === :foreigncall
end

# Test that inference can infer .instance of types
f_instance(::Type{T}) where {T} = T.instance
@test @inferred(f_instance(Nothing)) === nothing

# test for some limit-cycle caching poisoning
_false30098 = false
f30098() = _false30098 ? g30098() : 3
g30098() = (h30098(:f30098); 4)
h30098(f) = getfield(@__MODULE__, f)()
@test @inferred(g30098()) == 4 # make sure that this
@test @inferred(f30098()) == 3 # doesn't pollute the inference cache of this

# issue #30394
mutable struct Base30394
    a::Int
end

mutable struct Foo30394
    foo_inner::Base30394
    Foo30394() = new(Base30394(1))
end

mutable struct Foo30394_2
    foo_inner::Foo30394
    Foo30394_2() = new(Foo30394())
end

f30394(foo::T1, ::Type{T2}) where {T2, T1 <: T2} = foo

f30394(foo, T2) = f30394(foo.foo_inner, T2)

@test Base.return_types(f30394, (Foo30394_2, Core.TypeEgal{Base30394})) == Any[Base30394]

# PR #30385

g30385(args...) = h30385(args...)
h30385(f, args...) = f(args...)
f30385(T, y) = g30385(getfield, g30385(tuple, T, y), 1)
k30385(::Type{AbstractFloat}) = 1
k30385(x) = "dummy"
j30385(T, y) = k30385(f30385(T, y))

@test @inferred(j30385(AbstractFloat, 1)) == 1
@test @inferred(j30385(:dummy, 1)) == "dummy"

@test Base.return_types(Tuple, (NamedTuple{<:Any,Tuple{Any,Int}},)) == Any[Tuple{Any,Int}]
@test Base.return_types(Base.splat(tuple), (typeof((a=1,)),)) == Any[Tuple{Int}]

# test that return_type_tfunc isn't affected by max_methods differently than return_type
_rttf_test(::Int8) = 0
_rttf_test(::Int16) = 0
_rttf_test(::Int32) = 0
_rttf_test(::Int64) = 0
_rttf_test(::Int128) = 0
_call_rttf_test() = Base._return_type(_rttf_test, Tuple{Any})
@test Base._return_type(_rttf_test, Tuple{Any}) === Int
@test _call_rttf_test() === Int

f_with_Type_arg(::Type{T}) where {T} = T
@test Base.return_types(f_with_Type_arg, (Any,)) == Any[Type]
@test Base.return_types(f_with_Type_arg, (Type{Vector{T}} where T,)) == Any[Type{Vector{T}} where T]

# Generated functions that only reference some of their arguments
@inline function my_ntuple(f::F, ::Val{N}) where {F,N}
    N::Int
    (N >= 0) || throw(ArgumentError(string("tuple length should be ≥0, got ", N)))
    if @generated
        quote
            Base.@nexprs $N i -> t_i = f(i)
            Base.@ncall $N tuple t
        end
    else
        Tuple(f(i) for i = 1:N)
    end
end
call_ntuple(a, b) = my_ntuple(i->(a+b; i), Val(4))
@test Base.return_types(call_ntuple, Tuple{Any,Any}) == [NTuple{4, Int}]
@test length(code_typed(my_ntuple, Tuple{Any, Val{4}})) == 1
let (src, rt) = only(code_typed(my_ntuple, Tuple{Any, Val}))
    @test src isa CodeInfo
    @test rt == Tuple
end

@generated unionall_sig_generated(::Vector{T}, b::Vector{S}) where {T, S} = :($b)
@test length(code_typed(unionall_sig_generated, Tuple{Any, Vector{Int}})) == 1

# Test that we don't limit recursions on the number of arguments, even if the
# arguments themselves are getting more complex
f_incr(x::Tuple, y::Tuple, args...) = f_incr((x, y), args...)
f_incr(x::Tuple) = x
@test @inferred(f_incr((), (), (), (), (), (), (), ())) ==
    ((((((((), ()), ()), ()), ()), ()), ()), ())

# Test PartialStruct for closures
@noinline use30783(x) = nothing
function foo30783(b)
    a = 1
    f = ()->(use30783(b); Val(a))
    f()
end
@test @inferred(foo30783(2)) == Val(1)

# PartialStruct tmerge
using .Compiler: PartialStruct, tmerge, Const, ⊑
struct FooPartial
    a::Int
    b::Int
    c::Int
end
let PT1 = PartialStruct(Compiler.fallback_lattice, FooPartial, Any[Const(1), Const(2), Int]),
    PT2 = PartialStruct(Compiler.fallback_lattice, FooPartial, Any[Const(1), Int, Int]),
    PT3 = PartialStruct(Compiler.fallback_lattice, FooPartial, Any[Const(1), Int, Const(3)])

    @test PT1 ⊑ PT2
    @test !(PT1 ⊑ PT3) && !(PT2 ⊑ PT1)
    let (==) = (a, b)->(a ⊑ b && b ⊑ a)
        @test tmerge(PT1, PT3) == PT2
    end
end

# issue 31164
struct NoInit31164
    a::Int
    b::Any
    NoInit31164(a::Int) = new(a)
    NoInit31164(a::Int, b) = new(a, b)
end

@eval function foo31164(b, x)
    if b
       a = NoInit31164(1, x)
    else
       a = $(NoInit31164(1))
    end
    return a
end

@test_nowarn code_typed(foo31164, Tuple{Bool, Int}; optimize=false)

# there are errors when these functions are defined inside the @testset
f28762(::Type{<:AbstractArray{T}}) where {T} = T
f28762(::Type{<:AbstractArray}) = Any
g28762(::Type{X}) where {X} = Array{eltype(X)}(undef, 0)
h28762(::Type{X}) where {X} = Array{f28762(X)}(undef, 0)

@testset "@inferred bug from #28762" begin
    # this works since Julia 1.1
    @test (@inferred eltype(Array)) == Any
    @test (@inferred f28762(Array)) == Any
    @inferred g28762(Array{Int})
    @inferred h28762(Array{Int})
    @inferred g28762(Array)
    @inferred h28762(Array)
end

# issue #31663
module I31663
abstract type AbstractNode end

struct Node{N1<:AbstractNode, N2<:AbstractNode} <: AbstractNode
    a::N1
    b::N2
end

struct Leaf <: AbstractNode
end

function gen_nodes(qty::Integer) :: AbstractNode
    @assert qty > 0
    result = Leaf()
    for i in 1:qty
        result = Node(result, Leaf())
    end
    return result
end
end
@test count(==('}'), string(I31663.gen_nodes(50))) == 1275

# issue #31572
struct MixedKeyDict{T<:Tuple} #<: AbstractDict{Any,Any}
    dicts::T
end
Base.mergewith(f::Function, d::MixedKeyDict, others::MixedKeyDict...) = _merge(f, (), d.dicts, (d->d.dicts).(others)...)
Base.mergewith(f, d::MixedKeyDict, others::MixedKeyDict...) = _merge(f, (), d.dicts, (d->d.dicts).(others)...)
function _merge(f, res, d, others...)
    ofsametype, remaining = _alloftype(Base.heads(d), ((),), others...)
    return _merge(f, (res..., mergewith(f, ofsametype...)), Base.tail(d), remaining...)
end
_merge(f, res, ::Tuple{}, others...) = _merge(f, res, others...)
_merge(f, res, d) = MixedKeyDict((res..., d...))
_merge(f, res, ::Tuple{}) = MixedKeyDict(res)
function _alloftype(ofdesiredtype::Tuple{Vararg{D}}, accumulated, d::Tuple{D,Vararg}, others...) where D
    return _alloftype((ofdesiredtype..., first(d)),
                      (Base.front(accumulated)..., (last(accumulated)..., Base.tail(d)...), ()),
                      others...)
end
function _alloftype(ofdesiredtype, accumulated, d, others...)
    return _alloftype(ofdesiredtype,
                      (Base.front(accumulated)..., (last(accumulated)..., first(d))),
                      Base.tail(d), others...)
end
function _alloftype(ofdesiredtype, accumulated, ::Tuple{}, others...)
    return _alloftype(ofdesiredtype,
                      (accumulated..., ()),
                      others...)
end
_alloftype(ofdesiredtype, accumulated) = ofdesiredtype, Base.front(accumulated)
let
    d = MixedKeyDict((Dict(1 => 3), Dict(4. => 2)))
    e = MixedKeyDict((Dict(1 => 7), Dict(5. => 9)))
    @test mergewith(+, d, e).dicts == (Dict(1 => 10), Dict(4.0 => 2, 5.0 => 9))
    f = MixedKeyDict((Dict(2 => 7), Dict(5. => 11)))
    @test mergewith(+, d, e, f).dicts == (Dict(1 => 10, 2 => 7), Dict(4.0 => 2, 5.0 => 20))
end

# Issue #31974
f31974(a::UnitRange) = (if first(a) <= last(a); f31974((first(a)+1):last(a)); end; a)
f31974(n::Int) = f31974(1:n)
# This query hangs if type inference improperly attempts to const prop
# call cycles.
@test code_typed(f31974, Tuple{Int}) !== nothing

# Issue #33472
struct WrapperWithUnionall33472{T<:Real}
    x::T
end

f_overly_abstract33472() = WrapperWithUnionall33472(Base.inferencebarrier(1)::Number)
# Check that this doesn't infer as `WrapperWithUnionall33472{T<:Number}`.
@test Base.return_types(f_overly_abstract33472, Tuple{}) == [WrapperWithUnionall33472]

# Issue 26724
const IntRange = AbstractUnitRange{<:Integer}
const DenseIdx = Union{IntRange,Integer}
@inline foo_26724(result) =
    (result...,)
@inline foo_26724(result, i::Integer, I::DenseIdx...) =
    foo_26724(result, I...)
@inline foo_26724(result, r::IntRange, I::DenseIdx...) =
    foo_26724((result..., length(r)), I...)
@test @inferred(foo_26724((), 1:4, 1:5, 1:6)) === (4, 5, 6)

# Non uniformity in expressions with PartialTypeVar
@test Compiler.:⊑(Compiler.PartialTypeVar(TypeVar(:N), true, true), TypeVar)
@test Compiler.:⊑(Compiler.PartialTypeVar(TypeVar(:N), true, true), Union{Nothing, TypeVar})
@test Compiler.:⊑(Compiler.optimizer_lattice(Compiler.NativeInterpreter()),
                  Compiler.PartialTypeVar(TypeVar(:N), true, true), Any)
# a `TypeVar` assigned in two merge blocks of a loop
function partialtypevar_merge_loop(q)
    h = nothing
    q && @goto a
    @label b; h = TypeVar(:T)
    @label a; h = TypeVar(:T); @goto b
end
@test Base.infer_return_type(partialtypevar_merge_loop, (Bool,)) === Union{}
let N = TypeVar(:N)
    𝕃 = Compiler.SimpleInferenceLattice.instance
    argtypes = Any[Compiler.Const(NTuple),
        Compiler.PartialTypeVar(N, true, true),
        Compiler.Const(Any)]
    rt = Type{Tuple{Vararg{Any,N}}}
    @test Compiler.apply_type_nothrow(𝕃, argtypes, rt)
end

# issue #33768
function f33768()
    Core._apply()
end
function g33768()
    a = Any[iterate, tuple, (1,)]
    Core._apply_iterate(a...)
end
function h33768()
    Core._apply_iterate()
end
@test_throws ArgumentError f33768()
@test Base.return_types(f33768, ()) == Any[Union{}]
@test g33768() === (1,)
@test Base.return_types(g33768, ()) == Any[Any]
@test_throws ArgumentError h33768()
@test Base.return_types(h33768, ()) == Any[Union{}]

# constant prop of `Symbol("")`
@test Base.return_types() do
    Val(Symbol("julia"))
end |> only == Val{:julia}
@test Base.return_types() do p::Pair{Int8,String}
    getfield(p, Symbol("first"))
end |> only == Int8

# issue #33954
struct X33954
    x::Ptr{X33954}
end
f33954(x) = rand(Bool) ? f33954((x,)) : x
@test Base.return_types(f33954, Tuple{X33954})[1] >: X33954

# issue #34752
struct a34752{T} end
function a34752(c, d...)
    length(d) > 1 || error()
end
function h34752()
    g = Tuple[(42, Any[42][1], 42)][1]
    a34752(g...)
end
@test h34752() === true

# issue 34834
pickvarnames(x::Symbol) = x
function pickvarnames(x::Vector{Any})
    varnames = ()
    for a in x
        varnames = (varnames..., pickvarnames(a) )
    end
    return varnames
end
@test pickvarnames(:a) === :a
@test pickvarnames(Any[:a, :b]) === (:a, :b)
@test only(Base.return_types(pickvarnames, (Vector{Any},))) == Tuple
@test only(Base.code_typed(pickvarnames, (Vector{Any},), optimize=false))[2] == Tuple{Vararg{Union{Symbol, Tuple}}}

# make sure this converges in a reasonable amount of time
function pickvarnames2(x::Vector{Any})
    varnames = ()
    for a in x
        varnames = (varnames..., pickvarnames(a) )
    end
    return varnames
end
@test only(Base.return_types(pickvarnames2, (Vector{Any},))) == Tuple{Vararg{Union{Symbol, Tuple}}}
@test only(Base.code_typed(pickvarnames2, (Vector{Any},), optimize=false))[2] == Tuple{Vararg{Union{Symbol, Tuple}}}


@test map(>:, [Int], [Int]) == [true]

# issue 35566
module Issue35566
function step(acc, x)
    xs, = acc
    y = x > 0.0 ? x : missing
    if y isa eltype(xs)
        ys = push!(xs, y)
    else
        ys = vcat(xs, [y])
    end
    return (ys,)
end

function probe(y)
    if y isa Tuple{Vector{Missing}}
        return Val(:missing)
    else
        return Val(:expected)
    end
end

function _foldl_iter(rf, val::T, iter, state) where {T}
    while true
        ret = iterate(iter, state)
        ret === nothing && break
        x, state = ret
        y = rf(val, x)
        if y isa T
            val = y
        else
            return probe(y)
        end
    end
    return Val(:expected)
end

f() = _foldl_iter(step, (Missing[],), [0.0], 1)
end
@test Compiler.typesubtract(Tuple{Union{Int,Char}}, Tuple{Char}, 0) == Tuple{Int}
@test Compiler.typesubtract(Tuple{Union{Int,Char}}, Tuple{Char}, 1) == Tuple{Int}
@test Compiler.typesubtract(Tuple{Union{Int,Char}}, Tuple{Char}, 2) == Tuple{Int}
@test Compiler.typesubtract(NTuple{3, Union{Int, Char}}, Tuple{Char, Any, Any}, 0) ==
        Tuple{Int, Union{Char, Int}, Union{Char, Int}}
@test Compiler.typesubtract(NTuple{3, Union{Int, Char}}, Tuple{Char, Any, Any}, 10) ==
        Union{Tuple{Int, Char, Char}, Tuple{Int, Char, Int}, Tuple{Int, Int, Char}, Tuple{Int, Int, Int}}
@test Compiler.typesubtract(NTuple{3, Union{Int, Char}}, NTuple{3, Char}, 0) ==
        NTuple{3, Union{Int, Char}}
@test Compiler.typesubtract(NTuple{3, Union{Int, Char}}, NTuple{3, Char}, 10) ==
        Union{Tuple{Char, Char, Int}, Tuple{Char, Int, Char}, Tuple{Char, Int, Int}, Tuple{Int, Char, Char},
              Tuple{Int, Char, Int}, Tuple{Int, Int, Char}, Tuple{Int, Int, Int}}
# Test that these don't throw
@test Compiler.typesubtract(Tuple{Vararg{Int}}, Tuple{Vararg{Char}}, 0) == Tuple{Vararg{Int}}
@test Compiler.typesubtract(Tuple{Vararg{Int}}, Tuple{Vararg{Int}}, 0) == Union{}
@test Compiler.typesubtract(Tuple{String,Int}, Tuple{String,Vararg{Int}}, 0) == Union{}
@test Compiler.typesubtract(Tuple{String,Vararg{Int}}, Tuple{String,Int}, 0) == Tuple{String,Vararg{Int}}
@test Compiler.typesubtract(NTuple{3, Real}, NTuple{3, Char}, 0) == NTuple{3, Real}
@test Compiler.typesubtract(NTuple{3, Union{Real, Char}}, NTuple{2, Char}, 0) == NTuple{3, Union{Real, Char}}
# `T` is diagonal in the first member alone but not in the whole union
abstract type TypeSubtractAbstract end
abstract type TypeSubtractParam{T} <: TypeSubtractAbstract end
@test (Int8(1), 2) isa Compiler.typesubtract(Union{Tuple{T,T}, TypeSubtractParam{T}} where T, TypeSubtractAbstract, 4)

@test Compiler.compatible_vatuple(Tuple{String,Vararg{Int}}, Tuple{String,Vararg{Int}})
@test !Compiler.compatible_vatuple(Tuple{String,Int}, Tuple{String,Vararg{Int}})
@test !Compiler.compatible_vatuple(Tuple{String,Vararg{Int}}, Tuple{String,Int})

@test Base.return_types(Issue35566.f) == [Val{:expected}]

# constant prop through keyword arguments
_unstable_kw(;x=1,y=2) = x == 1 ? 0 : ""
_use_unstable_kw_1() = _unstable_kw(x = 2)
_use_unstable_kw_2() = _unstable_kw(x = 2, y = rand())
@test Base.return_types(_use_unstable_kw_1) == Any[String]
@test Base.return_types(_use_unstable_kw_2) == Any[String]
@eval struct StructWithSplatNew
    x::String
    StructWithSplatNew(t) = $(Expr(:splatnew, :StructWithSplatNew, :t))
end
_construct_structwithsplatnew() = StructWithSplatNew(("",))
@test Base.return_types(_construct_structwithsplatnew) == Any[StructWithSplatNew]
@test isa(_construct_structwithsplatnew(), StructWithSplatNew)

# case where a call cycle can be broken by constant propagation
struct NotQRSparse
    x::Matrix{Float64}
    n::Int
end
@inline function getprop(F::NotQRSparse, d::Symbol)
    if d === :Q
        return NotQRSparse(getprop(F, :B), _size_ish(F, 2))
    elseif d === :A
        return Dict()
    elseif d === :B
        return rand(2,2)
    elseif d === :C
        return ""
    else
        error()
    end
end
_size_ish(F::NotQRSparse, i::Integer) = size(getprop(F, :B), 1)
_call_size_ish(x) = _size_ish(x,1)
@test Base.return_types(_call_size_ish, (NotQRSparse,)) == Any[Int]

module TestConstPropRecursion
mutable struct Node
    data
    child::Node
    sibling::Node
end

function Base.iterate(n::Node, state::Node = n.child)
    n === state && return nothing
    return state, state === state.sibling ? n : state.sibling
end

@inline function depth(node::Node, d)
    childd = d + 1
    for c in node
        d = max(d, depth(c, childd))
    end
    return d
end

f(n) = depth(n, 1)
end
@test Base.return_types(TestConstPropRecursion.f, (TestConstPropRecursion.Node,)) == Any[Int]

# issue #36230, keeping implications of all conditions in a && chain
function symcmp36230(vec)
    a, b = vec[1], vec[2]
    if isa(a, Symbol) && isa(b, Symbol)
        return a == b
    elseif isa(a, Int) && isa(b, Int)
        return a == b
    end
    return false
end
@test Base.return_types(symcmp36230, (Vector{Any},)) == Any[Bool]

function foo42190(r::Union{Nothing,Int}, n::Int)
    while r !== nothing && r < n
        return r # `r::Int`
    end
    return n
end
@test Base.return_types(foo42190, (Union{Nothing, Int}, Int)) == Any[Int]
function bar42190(r::Union{Nothing,Int}, n::Int)
    while r === nothing || r < n
        return n
    end
    return r # `r::Int`
end
@test Base.return_types(bar42190, (Union{Nothing, Int}, Int)) == Any[Int]

# Issue #36531, double varargs in abstract_iteration
f36531(args...) = tuple((args...)...)
@test @inferred(f36531(1,2,3)) == (1,2,3)
@test code_typed(f36531, Tuple{Vararg{Int}}) isa Vector

# PartialStruct results on typeinf edges
partial_return_1(x) = (x, 1)
partial_return_2(x) = Val{partial_return_1(x)[2]}

@test Base.return_types(partial_return_2, (Int,)) == Any[Core.TypeEgal{Val{1}}]

# Soundness and precision of abstract_iteration
f41839() = (1:100...,)
@test NTuple{100,Int} <: only(Base.return_types(f41839, ())) <: Tuple{Vararg{Int}}
f_splat(x) = (x...,)
@test Base.return_types(f_splat, (Pair{Int,Int},)) == Any[Tuple{Int, Int}]
@test Base.return_types(f_splat, (UnitRange{Int},)) == Any[Tuple{Vararg{Int}}]
struct Itr41839_1 end # empty or infinite
Base.iterate(::Itr41839_1) = rand(Bool) ? (nothing, nothing) : nothing
Base.iterate(::Itr41839_1, ::Nothing) = (nothing, nothing)
@test Base.return_types(f_splat, (Itr41839_1,)) == Any[Tuple{}]
struct Itr41839_2 end # empty or failing
Base.iterate(::Itr41839_2) = rand(Bool) ? (nothing, nothing) : nothing
Base.iterate(::Itr41839_2, ::Nothing) = error()
@test Base.return_types(f_splat, (Itr41839_2,)) == Any[Tuple{}]
struct Itr41839_3 end
Base.iterate(::Itr41839_3 ) = rand(Bool) ? nothing : (nothing, 1)
Base.iterate(::Itr41839_3 , i) = i < 16 ? (i, i + 1) : nothing
@test only(Base.return_types(f_splat, (Itr41839_3,))) <: Tuple{Vararg{Union{Nothing, Int}}}

# a splat takes the first two fields of whatever `iterate` returns
struct IteratePair; n::Int; end
Base.iterate(x::IteratePair, i=1) = i > x.n ? nothing : (i => i + 1)
struct IterateTriple; n::Int; end
Base.iterate(x::IterateTriple, i=1) = i > x.n ? nothing : (i, i + 1, 0)
struct IterateTripleOnce; end
Base.iterate(::IterateTripleOnce, i=1) = i === 1 ? (i, i + 1, 0) : nothing
struct IterateNoPair; done::Bool; end
Base.iterate(x::IterateNoPair, i=1) = x.done ? nothing : (i,)
struct IterateNoPairLater; n::Int; end
Base.iterate(x::IterateNoPairLater, i=1) = i > x.n ? 0.5 : i > 10 ? nothing : (i, i + 1)
@test f_splat(IteratePair(3)) === f_splat(IterateTriple(3)) === (1, 2, 3)
@test f_splat(IterateTripleOnce()) === (1,)
@test f_splat(IterateNoPair(true)) === ()
@test_throws BoundsError f_splat(IterateNoPair(false))
@test_throws BoundsError f_splat(IterateNoPairLater(1))
for T in (IteratePair, IterateTriple, IterateTripleOnce, IterateNoPair, IterateNoPairLater)
    @test !Compiler.is_nothrow(Base.infer_effects(f_splat, (T,)))
    @test Tuple{Int} <: only(Base.return_types(f_splat, (T,)))
end

# the effects of `iterate` count for every state, also if the elements are already known to be `Any`
struct IterateAnyThrow; done::Bool; x::Any; end
Base.iterate(itr::IterateAnyThrow) = itr.done ? nothing : (itr.x, 1)
Base.iterate(itr::IterateAnyThrow, ::Int) = (itr.x, "state")
Base.iterate(itr::IterateAnyThrow, ::String) = throw(DomainError(itr))
@noinline ignore_splatted(xs...) = nothing
ignore_splat(itr) = (ignore_splatted(itr...); nothing)
@test !Compiler.is_nothrow(Base.infer_effects(ignore_splat, (IterateAnyThrow,)))
@test_throws DomainError ignore_splat(IterateAnyThrow(false, 1))

# issue #32699
f32699(a) = (id = a[1],).id
@test only(Base.return_types(f32699, (Vector{Union{Int,Missing}},))) == Union{Int,Missing}
g32699(a) = Tuple{a}
@test only(Base.return_types(g32699, (Type{<:Integer},))) <: Type{<:Tuple{Any}}
@test only(Base.return_types(g32699, (Type,))) <: Type{<:Tuple}

# Inference precision of union-split calls
function f_apply_union_split(fs, x)
    i = rand(1:length(fs))
    f = fs[i]
    f(x)
end

@test Base.return_types(f_apply_union_split, Tuple{Tuple{typeof(sqrt), typeof(abs)}, Int64}) == Any[Union{Int64, Float64}]

# Precision of typeassert with PartialStruct
function f_typ_assert(x::Int)
    y = (x, 1)
    y = y::Any
    Val{y[2]}
end
@test Base.return_types(f_typ_assert, (Int,)) == Any[Core.TypeEgal{Val{1}}]

function f_typ_assert2(x::Any)
    y = (x::Union{Int, Float64}, 1)
    y = y::Tuple{Int, Any}
    (y[1], Val{y[2]}())
end
@test Base.return_types(f_typ_assert2, (Any,)) == Any[Tuple{Int, Val{1}}]

f_generator_splat(t::Tuple) = tuple((identity(l) for l in t)...)
@test Base.return_types(f_generator_splat, (Tuple{Symbol, Int64, Float64},)) == Any[Tuple{Symbol, Int64, Float64}]

# Issue #36710 - sizeof(::UnionAll) tfunc correctness
@test (sizeof(Ptr),) == sizeof.((Ptr,)) == sizeof.((Ptr{Cvoid},))
@test Compiler.sizeof_tfunc(Compiler.fallback_lattice, UnionAll) === Int
@test !Compiler.sizeof_nothrow(UnionAll)

@test only(Base.return_types(Core._expr)) === Expr
@test only(Base.return_types(Core.svec, (Any,))) === Core.SimpleVector

# Use a global constant to rely less on unrelated constant propagation
const const_int32_typename = Int32.name
# Check constant propagation for field of constant `TypeName`
# works for both valid and invalid field names. (Ref #37443)
getfield_const_typename_good1() = getfield(const_int32_typename, 1)
getfield_const_typename_good2() = getfield(const_int32_typename, :name)
getfield_const_typename_bad1() = getfield(const_int32_typename, 0x1)
@eval getfield_const_typename_bad2() = getfield(const_int32_typename, $(()))
for goodf in [getfield_const_typename_good1, getfield_const_typename_good2]
    local goodf
    local code = code_typed(goodf, Tuple{})[1].first.code
    @test code[1] === Core.ReturnNode(QuoteNode(:Int32))
    @test goodf() === :Int32
end
for badf in [getfield_const_typename_bad1, getfield_const_typename_bad2]
    local badf
    local code = code_typed(badf, Tuple{})[1].first.code
    # the invalid `getfield` call is not constant-folded away
    @test any(x -> Meta.isexpr(x, :call), code)
    @test code[end] === Core.ReturnNode()
    @test_throws TypeError badf()
end

# `typename` throws for what is not a type, and for unions of types with different names
call_typename(x) = Base.typename(x)
typename_or_nothing(x) = try Base.typename(x) catch; nothing end
has_typename(x) = (Base.typename(x); true)
@test typename_or_nothing(Int) === Int.name
@test typename_or_nothing(Union{Vector{Int},Matrix}) === Base.unwrap_unionall(Array).name
@test typename_or_nothing(Union{Int,String}) === nothing
@test typename_or_nothing(1) === nothing
@test has_typename(Int)
@test_throws Core.TypeNameError has_typename(Union{Int,String})
@test_throws Core.TypeNameError has_typename(1)
for (T, exct) in ((DataType, Union{}), (Type{Array}, Union{}), (Type{<:Array}, Core.TypeNameError),
                  (Type, Core.TypeNameError), (Int, Core.TypeNameError))
    @test Base.infer_exception_type(call_typename, (T,)) === exct
    @test Compiler.is_nothrow(Base.infer_effects(call_typename, (T,))) == (exct === Union{})
    @test Compiler.is_foldable(Base.infer_effects(call_typename, (T,)))
end
@test Base.infer_return_type(call_typename, (Type,)) === Core.TypeName
@test Base.infer_return_type(call_typename, (Type{Union{Int,String}},)) === Union{}
typename_of_egal() = Base.typename(Core.Typeof(Int)) # n.b. deprecated, but does not throw
@test Base.infer_return_type(typename_of_egal, ()) === Core.TypeName
typename_of_condition(x) = Base.typename(x isa Int)
@test Base.infer_return_type(typename_of_condition, (Int,)) === Union{}
@test Base.infer_exception_type(typename_of_condition, (Int,)) === Core.TypeNameError
@test_throws Core.TypeNameError typename_of_condition(1)
struct HasTypeName; x::Int; end
Core.typename(x::HasTypeName) = x.x
@test call_typename(HasTypeName(1)) === 1

# tfuncs precision with vararg argument
apply_fargs(f, args...) = f(args...)
@test only(Base.return_types(apply_fargs, Tuple{typeof(sizeof), Vararg{DataType}})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(sizeof), DataType, Vararg})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(sizeof), DataType, Any, Vararg})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(===), Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(===), Any, Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(===), Any, Any, Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(===), Any, Any, Any, Vararg})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Vararg{Symbol}})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Any, Vararg{Symbol}})) == Symbol
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Any, Symbol, Vararg{Integer}})) == Integer
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Any, Symbol, Integer, Vararg})) == Integer
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Any, Symbol, Integer, Any, Vararg})) == Integer
@test only(Base.return_types(apply_fargs, Tuple{typeof(setfield!), Any, Symbol, Integer, Any, Any, Vararg})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core._expr), Vararg})) == Expr
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core._expr), Any, Vararg})) == Expr
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core._expr), Any, Any, Vararg})) == Expr
@test only(Base.return_types(apply_fargs, Tuple{typeof(applicable), Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(applicable), Any, Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(applicable), Any, Any, Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(applicable), Any, Any, Any, Vararg})) == Bool
@test only(Base.return_types(apply_fargs, Tuple{typeof(getfield), Tuple{Int}, Vararg})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(getfield), Tuple{Int}, Any, Vararg})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(getfield), Tuple{Int}, Any, Any, Vararg})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(getfield), Tuple{Int}, Any, Any, Any, Vararg})) == Int
@test only(Base.return_types(apply_fargs, Tuple{typeof(getfield), Any, Any, Any, Any, Any, Vararg})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(fieldtype), Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(fieldtype), Any, Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(fieldtype), Any, Any, Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(fieldtype), Any, Any, Any, Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(fieldtype), Any, Any, Any, Any, Vararg})) == Union{}
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core.apply_type), Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core.apply_type), Any, Vararg})) == Any
@test only(Base.return_types(apply_fargs, Tuple{typeof(Core.apply_type), Any, Any, Vararg})) == Any
f_apply_cglobal(args...) = Core.Intrinsics.cglobal(args...)
@test only(Base.return_types(f_apply_cglobal, Tuple{Vararg{Type{Int}}})) == Ptr
@test only(Base.return_types(f_apply_cglobal, Tuple{Any, Vararg{Type{Int}}})) == Ptr
@test only(Base.return_types(f_apply_cglobal, Tuple{Any, Type{Int}, Vararg{Type{Int}}})) == Ptr{Int}
@test only(Base.return_types(f_apply_cglobal, Tuple{Any, Type{Int}, Type{Int}, Vararg{Type{Int}}})) == Union{}

# issue #37532
@test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{Ptr{Int}}, Int])
@test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{Ptr{T}} where T, Ptr])
@test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{Ptr}, Ptr])
f37532(T, x) = (Core.bitcast(Ptr{T}, x); x)
@test Base.return_types(f37532, Tuple{Any, Int}) == Any[Int]

# issue #63896: `bitcast` throws for an integer and a pointer in a GC address space
let P = Core.LLVMPtr{Int8}
    for AS in (10, 11, 12, 13, Int32(11), Int64(11))
        @test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{AS}}, UInt])
        @test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{UInt}, P{AS}])
        @test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{Ptr{Int8}}, P{AS}])
        @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{AS}}, Ptr{Int8}])
        @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{AS}}, P{Int32(0)}])
        @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{Core.LLVMPtr{Int,AS}}, P{AS}])
        @test Compiler.bitcast_tfunc(Compiler.fallback_lattice, Type{P{AS}}, UInt) === Union{}
        @test Compiler.bitcast_tfunc(Compiler.fallback_lattice, Type{P{AS}}, Ptr{Int8}) === P{AS}
        @test Compiler.bitcast_tfunc(Compiler.fallback_lattice, Type{P{AS}}, Any) === P{AS}
    end
    @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{11}}, P{10}])
    @test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{10}}, P{11}])
    @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{1}}, UInt])
    @test Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{UInt}, P{1}])
    @test !Compiler.intrinsic_nothrow(Core.bitcast, Any[Type{P{AS}} where AS, UInt])
    @test Compiler.bitcast_tfunc(Compiler.fallback_lattice, Type{P{AS}} where AS, UInt) === P
end

# issue #37638
@test only(Base.return_types(() -> (nothing, Any[]...)[2])) isa Type

# Issue #37943
f37943(x::Any, i::Int) = getfield((x::Pair{false, Int}), i)
g37943(i::Int) = fieldtype(Pair{false, T} where T, i)
@test only(Base.return_types(f37943, Tuple{Any, Int})) === Union{}
# the runtime-constructed `where`-type argument is only `==`-certain (#61323)
@test only(Base.return_types(g37943, Tuple{Int})) == Union{Type{Union{}}, Type{Any}}

# a parameter of a tuple type can be a value, which is not the type of an element
splat_tuple_value_param(x) = (x...,)
nested_splat_tuple_value_param(xs...) = ((xs...)...,)
for T in Any[Tuple{Int,1}, Tuple{1}, Tuple{:a,Vararg{Int}}, Tuple{Tuple{1}},
             (Tuple{T,1} where T), (Tuple{T,T,1} where T<:Integer),
             NamedTuple{(:a,),Tuple{1}}, Union{Tuple{Int,1},Tuple{1}}]
    @test Base.infer_return_type(splat_tuple_value_param, (T,)) === Union{}
    @test Base.infer_return_type(x -> +(x...), (T,)) === Union{}
    # there can still be no `xs`
    @test Base.infer_return_type(nested_splat_tuple_value_param, (Vararg{T},)) === Tuple{}
end
@test Base.infer_return_type(splat_tuple_value_param, (Union{Tuple{Int,1},Tuple{Int,Int}},)) === Tuple{Int,Int}
@test Base.infer_return_type(nested_splat_tuple_value_param, (Vararg{Union{Tuple{Tuple{1}},Tuple{Int}}},)) === Tuple{Vararg{Int}}
# if it is in the `Vararg`, there are just no more elements
for T in Any[Tuple{Int,Vararg{1}}, (Tuple{Int,Vararg{1,N}} where N)]
    @test (1,) isa T
    @test Base.infer_return_type(splat_tuple_value_param, (T,)) === Tuple{Int}
    @test Base.infer_return_type(x -> x[1], (T,)) === Int
    @test Base.infer_return_type(x -> x[2], (T,)) === Union{}
end
@test Base.infer_return_type(splat_tuple_value_param, (Tuple{Vector{T},T,Vararg{1}} where T,)) === Tuple{Vector,Any}

# Don't let PartialStruct prevent const prop
f_partial_struct_constprop(a, b) = (a[1]+b[1], nothing)
g_partial_struct_constprop() = Val{f_partial_struct_constprop((1,), (1,))[1]}()
@test only(Base.return_types(g_partial_struct_constprop, Tuple{})) === Val{2}

# N parameter of Vararg is known to be Int
gVarargInt(x::Int) = 1
gVarargInt(x) = 2
fVarargInt(::Tuple{Vararg{Int, N}}) where {N} = Val{gVarargInt(N)}()
@test only(Base.return_types(fVarargInt, Tuple{Tuple{Vararg{Int}}})) == Val{1}

# issue #38888
struct S38888{T}
    S38888(x::S) where {S<:Int} = new{S}()
    S38888(x::S, y) where {S2<:Int,S<:S2} = new{S}()
end
f38888() = S38888(Base.inferencebarrier(3))
@test f38888() isa S38888
g38888() = S38888(Base.inferencebarrier(3), nothing)
@test g38888() isa S38888

f_inf_error_bottom(x::Vector) = isempty(x) ? error(x[1]) : x
@test only(Base.return_types(f_inf_error_bottom, Tuple{Vector{Any}})) == Vector{Any}

# @constprop annotation
@noinline f_constprop_simple(f, x) = (f(x); Val{x}())
Base.@constprop :aggressive f_constprop_aggressive(f, x) = (f(x); Val{x}())
Base.@constprop :aggressive @noinline f_constprop_aggressive_noinline(f, x) = (f(x); Val{x}())
Base.@constprop :none f_constprop_none(f, x) = (f(x); Val{x}())
Base.@constprop :none @inline f_constprop_none_inline(f, x) = (f(x); Val{x}())

@test !Compiler.is_aggressive_constprop(only(methods(f_constprop_simple)))
@test !Compiler.is_no_constprop(only(methods(f_constprop_simple)))
@test Compiler.is_aggressive_constprop(only(methods(f_constprop_aggressive)))
@test !Compiler.is_no_constprop(only(methods(f_constprop_aggressive)))
@test Compiler.is_aggressive_constprop(only(methods(f_constprop_aggressive_noinline)))
@test !Compiler.is_no_constprop(only(methods(f_constprop_aggressive_noinline)))
@test !Compiler.is_aggressive_constprop(only(methods(f_constprop_none)))
@test Compiler.is_no_constprop(only(methods(f_constprop_none)))
@test !Compiler.is_aggressive_constprop(only(methods(f_constprop_none_inline)))
@test Compiler.is_no_constprop(only(methods(f_constprop_none_inline)))

# make sure that improvements to the compiler don't render the annotation effectless.
@test Base.return_types((Function,)) do f
    f_constprop_simple(f, 1)
end |> only == Val
@test Base.return_types((Function,)) do f
    f_constprop_aggressive(f, 1)
end |> only == Val{1}
@test Base.return_types((Function,)) do f
    f_constprop_aggressive_noinline(f, 1)
end |> only == Val{1}
@test Base.return_types((Function,)) do f
    f_constprop_none(f, 1)
end |> only == Val
@test Base.return_types((Function,)) do f
    f_constprop_none_inline(f, 1)
end |> only == Val

# anonymous function support for `@constprop`
@test Base.return_types((Function,)) do f
    map((1,2,3)) do x
        Base.@constprop :aggressive
        f(x)
        return Val{x}()
    end
end |> only == Tuple{Val{1},Val{2},Val{3}}

function splat_lotta_unions()
    a = Union{Tuple{Int},Tuple{String,Vararg{Int}},Tuple{Int,Vararg{Int}}}[(2,)][1]
    b = Union{Int8,Int16,Int32,Int64,Int128}[1][1]
    c = Union{Int8,Int16,Int32,Int64,Int128}[1][1]
    (a...,b...,c...)
end
@test only(Base.return_types(splat_lotta_unions, Tuple{})) >: Tuple{Int,Int,Int}

# Bare Core.Argument in IR
@eval f_bare_argument(x) = $(Core.Argument(2))
@test Base.return_types(f_bare_argument, (Int,))[1] == Int

# issue #39611
@test Base.return_types((Union{Int,Nothing},)) do x
    if x === nothing || x < 0
        return 0
    end
    x
end == [Int]
# ... also when the `||` chain is nested in a `&&` chain
@test Base.infer_return_type((Union{Int,Nothing},)) do x
    (x === nothing || x < 0) && return 0
    x
end == Int
@test Base.infer_return_type((Vector{Union{Int,Nothing}},)) do xs
    for x in xs
        (x === nothing || x < 0) && continue
        return x
    end
    return 0
end == Int
# ... and when the `&&` chain is nested in a `||` chain
@test Base.infer_return_type((Union{Int,Nothing},)) do x
    (x !== nothing && x >= 0) || return 0
    x
end == Int
# issue #43224
@test Base.infer_return_type((Any,)) do nv
    if !(isa(nv, Symbol) || isa(nv, Int))
        return 0
    end
    return nv
end == Union{Int,Symbol}
# issue #43130
@test Base.infer_return_type((Any,Type)) do uw, ti
    (uw isa DataType && ti <: uw.name.wrapper) || return nothing
    uw
end == Union{Nothing,DataType}
# issue #63976
@test Base.infer_return_type((Any,Any)) do a, b
    (a isa DataType && b isa DataType) || return 0
    length(a.parameters) + length(b.parameters)
end == Int

# issue #29100
let f() = Val(fieldnames(Complex{Int}))
    @test @inferred(f()) === Val((:re,:im))
end

@testset "switchtupleunion" begin
    # signature tuple
    let
        tunion = Compiler.switchtupleunion(Tuple{Union{Int32,Int64}, Nothing})
        @test Tuple{Int32, Nothing} in tunion
        @test Tuple{Int64, Nothing} in tunion
    end
    let
        tunion = Compiler.switchtupleunion(Tuple{Union{Int32,Int64}, Union{Float32,Float64}, Nothing})
        @test Tuple{Int32, Float32, Nothing} in tunion
        @test Tuple{Int32, Float64, Nothing} in tunion
        @test Tuple{Int64, Float32, Nothing} in tunion
        @test Tuple{Int64, Float64, Nothing} in tunion
    end

    # argtypes
    let
        tunion = Compiler.switchtupleunion(Compiler.ConstsLattice(), Any[Union{Int32,Int64}, Core.Const(nothing)])
        @test length(tunion) == 2
        @test Any[Int32, Core.Const(nothing)] in tunion
        @test Any[Int64, Core.Const(nothing)] in tunion
    end
    let
        tunion = Compiler.switchtupleunion(Compiler.ConstsLattice(), Any[Union{Int32,Int64}, Union{Float32,Float64}, Core.Const(nothing)])
        @test length(tunion) == 4
        @test Any[Int32, Float32, Core.Const(nothing)] in tunion
        @test Any[Int32, Float64, Core.Const(nothing)] in tunion
        @test Any[Int64, Float32, Core.Const(nothing)] in tunion
        @test Any[Int64, Float64, Core.Const(nothing)] in tunion
    end
end

@testset "alias-aware union splitting" begin
    let 𝕃 = Compiler.fallback_lattice
        argtypes = Any[typeof(+), Union{Int,Float64}, Union{Int,Float64}]
        # without aliasing: 2 * 2 = 4
        @test Compiler.unionsplitcost(𝕃, argtypes) == 4
        @test length(Compiler.switchtupleunion(𝕃, argtypes)) == 4
        # with aliasing: only one independent union, cost should be 2
        slot = SlotNumber(2)
        fargs = Any[SSAValue(1), slot, slot]
        @test Compiler.unionsplitcost(𝕃, argtypes; fargs) == 2
        tunion = Compiler.switchtupleunion(𝕃, argtypes; fargs)
        @test length(tunion) == 2
        @test Any[typeof(+), Int, Int] in tunion
        @test Any[typeof(+), Float64, Float64] in tunion
    end

    # unionsplitcost with 3 aliased args: cost 2 instead of 8
    let 𝕃 = Compiler.fallback_lattice
        slot = SlotNumber(2)
        fargs = Any[SSAValue(1), slot, slot, slot]
        argtypes = Any[typeof(+), Union{Int,Float64}, Union{Int,Float64}, Union{Int,Float64}]
        # without aliasing: 2*2*2 = 8
        @test Compiler.unionsplitcost(𝕃, argtypes) == 8
        @test length(Compiler.switchtupleunion(𝕃, argtypes)) == 8
        # with aliasing: only one independent union, cost should be 2
        @test Compiler.unionsplitcost(𝕃, argtypes; fargs) == 2
        tunion = Compiler.switchtupleunion(𝕃, argtypes; fargs)
        @test length(tunion) == 2
        @test Any[typeof(+), Int, Int, Int] in tunion
        @test Any[typeof(+), Float64, Float64, Float64] in tunion
    end

    # MustAlias-based aliasing: different SSAValues but same (slot, ssadef, fldidx)
    # e.g. f(a.x, a.x) where two getfield calls produce different SSAValues
    let 𝕃 = Compiler.MustAliasesLattice(Compiler.fallback_lattice)
        ma1 = Compiler.MustAlias(2, 0, AliasableField{Union{Int,Float64}}, 1, Union{Int,Float64})
        ma2 = Compiler.MustAlias(2, 0, AliasableField{Union{Int,Float64}}, 1, Union{Int,Float64})
        fargs = Any[SSAValue(1), SSAValue(2), SSAValue(3)]
        argtypes = Any[typeof(+), ma1, ma2]
        @test Compiler.unionsplitcost(𝕃, argtypes; fargs) == 2
        tunion = Compiler.switchtupleunion(𝕃, argtypes; fargs)
        @test length(tunion) == 2
        @test Any[typeof(+), Int, Int] in tunion
        @test Any[typeof(+), Float64, Float64] in tunion
    end

    # MustAlias with different slot should NOT be aliased
    let 𝕃 = Compiler.MustAliasesLattice(Compiler.fallback_lattice)
        ma1 = Compiler.MustAlias(2, 0, AliasableField{Union{Int,Float64}}, 1, Union{Int,Float64})
        ma2 = Compiler.MustAlias(3, 0, AliasableField{Union{Int,Float64}}, 1, Union{Int,Float64})
        fargs = Any[SSAValue(1), SSAValue(2), SSAValue(3)]
        argtypes = Any[typeof(+), ma1, ma2]
        @test Compiler.unionsplitcost(𝕃, argtypes; fargs) == 4
        @test length(Compiler.switchtupleunion(𝕃, argtypes; fargs)) == 4
    end
end

# Integration test: alias-aware splitting eliminates impossible cross-type methods
# When `a::Union{A,B}`, `f(a, a, a)` can only ever call the diagonal methods.
# The cross-type method `f(::A, ::B, ::A)` is impossible when all args are aliased.
# Without alias-aware splitting, inference includes `f(::A, ::B, ::A)` and returns
# `Union{Int, String}`. With alias-aware splitting, only diagonal combinations are
# considered, giving the precise return type `Int`.
struct AliasUnionSplitA end
struct AliasUnionSplitB end
alias_union_split_f(::AliasUnionSplitA, ::AliasUnionSplitA) = 1
alias_union_split_f(::AliasUnionSplitB, ::AliasUnionSplitB) = 2
alias_union_split_f(::AliasUnionSplitA, ::AliasUnionSplitB) = "bad1"
alias_union_split_f(::AliasUnionSplitB, ::AliasUnionSplitA) = "bad2"
@test Base.infer_return_type((Union{AliasUnionSplitA,AliasUnionSplitB},)) do a
    alias_union_split_f(a, a)
end == Int
# MustAlias integration: `getfield` produces MustAlias which enables alias detection
# across different SSAValues that access the same field of the same slot
@test Base.infer_return_type((AliasableField{Union{AliasUnionSplitA,AliasUnionSplitB}},)) do x
    alias_union_split_f(getfield(x, :f), getfield(x, :f))
end == Int
# `getproperty` (`x.f`) produces MustAlias via InterMustAlias pipeline
@test Base.infer_return_type((AliasableField{Union{AliasUnionSplitA,AliasUnionSplitB}},)) do x
    alias_union_split_f(x.f, x.f)
end == Int

# Slot alias conditional refinement: when `y = x` and a branch refines `x`,
# the refinement should propagate to `y` as well.
@testset "slot alias conditional refinement" begin
    # basic case: `y = x; if x isa Int; sin(y)` should infer y::Int
    @test Base.infer_return_type((Any,)) do x
        y = x
        if x isa Int
            return sin(y)
        end
    end == Union{Nothing, Float64}
    # else branch should also refine aliases
    @test Base.infer_return_type((Union{Int,String},)) do x
        y = x
        if x isa Int
            return y
        else
            return y
        end
    end == Union{Int, String}
    # chained alias: z = y = x, refining x should also refine z
    @test Base.infer_return_type((Union{Int,Float64},)) do x
        z = y = x
        if x isa Int
            return z
        end
        return nothing
    end == Union{Nothing, Int}
    # alias should be broken by reassignment
    @test Base.infer_return_type((Any,)) do x
        y = x
        if x isa Int
            y = "hello"
            return y
        end
        return nothing
    end == Union{Nothing, String}
    @test Base.infer_return_type((Any, Any)) do a, b
        x = a; y = b
        x, y = y, x
        if b isa Int
            return y
        end
        return nothing
    end == Any
    @test Base.infer_return_type((Any, Any)) do a, b
        x = a; y = b
        x, y = y, x
        typeassert(b, Int)
        return y
    end == Any
    # after the swap, `x` does hold `b` and should still be refined
    @test Base.infer_return_type((Any, Any)) do a, b
        x = a; y = b
        x, y = y, x
        if b isa Int
            return x
        end
        return nothing
    end == Union{Nothing, Int}
    @test Base.infer_return_type((Any, Any, Bool)) do a, b, c
        x = a
        y = b
        y, z = x, (c && (x = 1; true); y)
        if x isa Int
            return y
        end
        return nothing
    end == Any
    @test Base.infer_return_type((Any,)) do a
        x = y = identity(a)
        z = x
        if x isa Int
            return z
        end
        return nothing
    end == Union{Nothing, Int}
    # typeassert-based refinement should also propagate to aliases
    @test Base.infer_return_type((Any,)) do x
        y = x
        typeassert(x, Int)
        return y
    end == Int
    # cross-BB: alias established before join point should survive to condition check
    @test Base.infer_return_type((Union{Int,String}, Bool)) do x, cond
        if cond
            y = x
        else
            y = x
        end
        if x isa Int
            return sin(y)
        end
        return nothing
    end == Union{Nothing, Float64}
    # cross-BB: alias broken on one path → no refinement at join point
    @test Base.infer_return_type((Union{Int,String}, Bool)) do x, cond
        if cond
            y = x
        else
            y = "broken"
        end
        if x isa Int
            return y
        end
        return nothing
    end == Union{Nothing, String, Int}
end

@testset "constant prop' for union split signature" begin
    # indexing into tuples really relies on constant prop', and we will get looser result
    # (`Union{Int,String,Char}`) if constant prop' doesn't happen for splitunion signatures
    tt = (Union{Tuple{Int,String},Tuple{Int,Char}},)
    @test Base.return_types(tt) do t
        getindex(t, 1)
    end == Any[Int]
    @test Base.return_types(tt) do t
        getindex(t, 2)
    end == Any[Union{String,Char}]
    @test Base.return_types(tt) do t
        a, b = t
        a
    end == Any[Int]
    @test Base.return_types(tt) do t
        a, b = t
        b
    end == Any[Union{String,Char}]

    @test (@eval Module() begin
        struct F32
            val::Float32
            _v::Int
        end
        struct F64
            val::Float64
            _v::Int
        end
        Base.return_types((Union{F32,F64},)) do f
            f.val
        end
    end) == Any[Union{Float32,Float64}]

    @test (@eval Module() begin
        struct F32
            val::Float32
            _v
        end
        struct F64
            val::Float64
            _v
        end
        Base.return_types((Union{F32,F64},)) do f
            f.val
        end
    end) == Any[Union{Float32,Float64}]

    @test Base.return_types((Union{Tuple{Nothing,Any,Any},Tuple{Nothing,Any}},)) do t
        getindex(t, 1)
    end == Any[Nothing]

    # issue #37610
    @test Base.return_types((typeof(("foo" => "bar", "baz" => nothing)), Int)) do a, i
        y = iterate(a, i)
        if y !== nothing
            (k, v), st = y
            return k, v
        end
        return y
    end == Any[Union{Nothing, Tuple{String, Union{Nothing, String}}}]
end

@test Base.return_types((Int,)) do x
    if x === 0
        Some(0.0)
    elseif x == 1
        Some(1)
    else
        Some(0x2)
    end
end == [Union{Some{Float64}, Some{Int}, Some{UInt8}}]

@testset "constraint back-propagation from typeassert" begin
    @test Base.infer_return_type((Any,)) do a
        typeassert(a, Int)
        return a
    end == Int

    @test Base.infer_return_type((Any,Bool)) do a, b
        if b
            typeassert(a, Int64)
        else
            typeassert(a, Int32)
        end
        return a
    end == Union{Int32,Int64}

    @test Base.infer_return_type((Vector{Any},)) do args
        codeinst = first(args)
        if codeinst isa Core.MethodInstance
            mi = codeinst
        else
            codeinst::Core.CodeInstance
            def = codeinst.def
            if isa(def, Core.ABIOverride)
                mi = def.def
            else
                mi = def::Core.MethodInstance
            end
        end
        return mi
    end == Core.MethodInstance
end

callsig_backprop_basic(::Int) = nothing
callsig_backprop_unionsplit(::Int32) = nothing
callsig_backprop_unionsplit(::Int64) = nothing
callsig_backprop_multi(::Int32, ::Int64) = nothing
callsig_backprop_any(::Any) = nothing
callsig_backprop_lhs(::Int) = nothing
callsig_backprop_bailout(::Val{0}) = 0
callsig_backprop_bailout(::Val{1}) = undefvar # undefvar::Any triggers `bail_out_call`
callsig_backprop_bailout(::Val) = 2
callsig_backprop_addinteger(a::Integer, b::Integer) = a + b # results in too many matching methods and triggers `bail_out_call`)
@test Base.infer_return_type(callsig_backprop_addinteger) == Any
let effects = Base.infer_effects(callsig_backprop_addinteger)
    @test !Compiler.is_consistent(effects)
    @test !Compiler.is_effect_free(effects)
    @test !Compiler.is_nothrow(effects)
    @test !Compiler.is_terminates(effects)
end
callsig_backprop_anti(::Any) = :any
callsig_backprop_anti(::Int) = :int

@testset "constraint back-propagation from call signature" begin
    # basic case
    @test Base.infer_return_type(a->(callsig_backprop_basic(a); return a), (Any,)) == Int

    # union-split case
    @test Base.infer_return_type(a->(callsig_backprop_unionsplit(a); return a), (Any,)) == Union{Int32,Int64}

    # multiple arguments updates
    @test Base.infer_return_type((Any,Any)) do a, b
        callsig_backprop_multi(a, b)
        return a, b
    end == Tuple{Int32,Int64}

    # refinement should happen only when it's worthwhile
    @test Base.infer_return_type(a->(callsig_backprop_any(a); return a), (Integer,)) == Integer

    # state update on lhs slot (assignment effect should have the precedence)
    @test Base.infer_return_type((Any,)) do a
        a = callsig_backprop_lhs(a)
        return a
    end == Nothing

    # make sure to throw away an intermediate refinement information when we bail out early
    # (inference would bail out on `callsig_backprop_bailout(::Val{1})`)
    @test Base.infer_return_type(a->(callsig_backprop_bailout(a); return a), (Any,)) == Any

    # if we see all the matching methods, we don't need to throw away refinement information
    # even if it's caught by `bail_out_call` check
    @test Base.infer_return_type((Any,Any)) do a, b
        callsig_backprop_addinteger(a, b)
        return a, b
    end == Tuple{Integer,Integer}

    # anti case
    @test Base.infer_return_type((Any,)) do x
        callsig_backprop_anti(x)
        return x
    end == Any
end

# make sure to add backedges when we use call signature constraint
function callsig_backprop_invalidation_outer(a)
    callsig_backprop_invalidation_inner!(a)
    return a
end
@eval callsig_backprop_invalidation_inner!(::Int) = $(gensym(:undefvar)) # ::Any
@test Base.infer_return_type((Any,)) do a
    callsig_backprop_invalidation_outer(a)
end == Int
# new definition of `callsig_backprop_invalidation_inner!` should invalidate `callsig_backprop_invalidation_outer`
# (even if the previous return type is annotated as `Any`)
@eval callsig_backprop_invalidation_inner!(::Nothing) = $(gensym(:undefvar)) # ::Any
@test Base.infer_return_type((Any,)) do a
    # since inference will bail out at the first matched `_inner!` and so call signature constraint won't be available
    callsig_backprop_invalidation_outer(a)
end ≠ Int

# MustAlias signature constraint propagation:
# when a call like `f(x.value)` constrains `x.value` via the method signature,
# the refinement should propagate back to the slot `x` as a PartialStruct
check_int_positive(x::Int) = x > 0 || error("x must be positive")
# basic case: field type should be narrowed after the call
@test Base.infer_return_type((Some{Any},)) do x
    check_int_positive(x.value)
    return sin(x.value)
end == Float64

# https://github.com/JuliaLang/julia/issues/37866
function issue37866(v::Vector{Union{Nothing,Float64}})
    for x in v
        if x > 5.0
            return x # x > 5.0 is MethodError for Nothing so can assume ::Float64
        end
    end
    return 0.0
end
@test Base.infer_return_type(issue37866, (Vector{Union{Nothing,Float64}},)) == Float64

# make sure inference on a recursive call graph with nested `Type`s terminates
# https://github.com/JuliaLang/julia/issues/40336
f40336(@nospecialize(t)) = f40336(Type{t})
@test Base.return_types() do
    f40336(Int)
end |> only === Union{}

g40336(@nospecialize(t)) = tdepth(t) == 10 ? t : g40336(Type{t})
tdepth(@nospecialize(t)) = (!isa(t, DataType) || isempty(t.parameters)) ? 1 : 1+tdepth(t.parameters[1])
@test (Base.return_types() do
    g40336(Int)
end |> only; true)

# Make sure that const prop doesn't fall into cycles that aren't problematic
# in the type domain
f_recurse(x) = x > 1000000 ? x : f_recurse(x+1)
@test Base.return_types() do
    f_recurse(1)
end |> first === Int

# issue #39915
function f33915(a_tuple, which_ones)
    rest = f33915(Base.tail(a_tuple), Base.tail(which_ones))
    if first(which_ones)
        (first(a_tuple), rest...)
    else
        rest
    end
end
f33915(a_tuple::Tuple{}, which_ones::Tuple{}) = ()
g39915(a_tuple) = f33915(a_tuple, (true, false, true, false))
@test Base.return_types() do
    g39915((1, 1.0, "a", :a))
end |> first === Tuple{Int, String}

# issue #40742
@test Base.return_types(string, (Vector{Tuple{:x}},)) == Any[String]

# issue #40804
@test Base.return_types(()) do; ===(); end == Any[Union{}]
@test Base.return_types(()) do; typeassert(); end == Any[Union{}]

primitive type UInt24ish 24 end
f34288(x) = Core.Intrinsics.checked_sdiv_int(x, Core.Intrinsics.trunc_int(UInt24ish, 0))
@test Base.return_types(f34288, (UInt24ish,)) == Any[UInt24ish]

# Inference of PhiNode showing up in lowered AST
function f_convert_me_to_ir(b, x)
    a = b ? sin(x) : cos(x)
    return a
end

let # Test the presence of PhiNodes in lowered IR by taking the above function,
    # running it through SSA conversion and then putting it into an opaque
    # closure.
    mi = Compiler.specialize_method(first(methods(f_convert_me_to_ir)),
        Tuple{Bool, Float64}, Core.svec())
    ci = Base.uncompressed_ast(mi.def)
    ci.slottypes = Any[ Any for i = 1:length(ci.slotflags) ]
    ci.ssavaluetypes = Any[Any for i = 1:ci.ssavaluetypes]
    sv = Compiler.OptimizationState(mi, Compiler.NativeInterpreter())
    ir = Compiler.convert_to_ircode!(ci, sv)
    ir = Compiler.slot2reg(ir, ci, sv)
    ir = Compiler.compact!(ir)
    Compiler.replace_code_newstyle!(ci, ir)
    ci.ssavaluetypes = length(ci.ssavaluetypes)
    @test any(x->isa(x, Core.PhiNode), ci.code)
    oc = @eval b->$(Expr(:new_opaque_closure, Tuple{Bool, Float64}, Any, Any, true,
        Expr(:opaque_closure_method, nothing, 2, false, LineNumberNode(0, nothing), ci)))(b, 1.0)
    @test Base.return_types(oc, Tuple{Bool}) == Any[Float64]
    oc = @eval ()->$(Expr(:new_opaque_closure, Tuple{Bool, Float64}, Any, Any, true,
        Expr(:opaque_closure_method, nothing, 2, false, LineNumberNode(0, nothing), ci)))(true, 1.0)
    @test Base.return_types(oc, Tuple{}) == Any[Float64]
end

# constant prop' on `invoke` calls
invoke_constprop(a::Any,    typ::Bool) = typ ? Any : :any
invoke_constprop(a::Number, typ::Bool) = typ ? Number : :number
@test Base.return_types((Any,)) do a
    @invoke invoke_constprop(a::Any, true::Bool)
end |> only == Core.TypeEgal{Any}
@test Base.return_types((Any,)) do a
    @invoke invoke_constprop(a::Number, true::Bool)
end |> only == Core.TypeEgal{Number}
@test Base.return_types((Any,)) do a
    @invoke invoke_constprop(a::Any, false::Bool)
end |> only === Symbol
@test Base.return_types((Any,)) do a
    @invoke invoke_constprop(a::Number, false::Bool)
end |> only === Symbol

# https://github.com/JuliaLang/julia/issues/41024
abstract type Interface41024 end
Base.getproperty(x::Interface41024, sym::Symbol) =
    sym === :x ? getfield(x, sym)::Int :
    return getfield(x, sym) # fallback

# extended mixin, which expects additional field `y::Rational{Int}`
abstract type Interface41024Extended <: Interface41024 end
Base.getproperty(x::Interface41024Extended, sym::Symbol) =
    sym === :y ? getfield(x, sym)::Rational{Int} :
    return @invoke getproperty(x::Interface41024, sym::Symbol)

@test Base.return_types((Interface41024Extended,)) do x
    x.x
end |> only === Int

function call_func_itr(func, itr)
    local r = 0
    r += func(itr[1])
    r += func(itr[2])
    r += func(itr[3])
    r += func(itr[4])
    r += func(itr[5])
    r
end

global inline_checker = c -> c # untyped global, a call of this func will prevent inlining
# if `f` is inlined, a read of `inline_checker` should appear within the body of `invokef`
function is_inline_checker(@nospecialize stmt)
    (isa(stmt, GlobalRef) && stmt.name === :inline_checker) ||
        (isa(stmt, Core.BindingPartition) && Base.partition_owner(stmt).globalref.name === :inline_checker)
end

function func_nospecialized(@nospecialize a)
    c = isa(a, Function)
    inline_checker(c) # dynamic dispatch, preventing inlining
end

@inline function func_nospecialized_inline(@nospecialize a)
    c = isa(a, Function)
    inline_checker(c) # dynamic dispatch, preventing inlining (but forced by the annotation)
end

Base.@nospecializeinfer function func_nospecializeinfer(@nospecialize a)
    c = isa(a, Function)
    inline_checker(c) # dynamic dispatch, preventing inlining
end

Base.@nospecializeinfer @inline function func_nospecializeinfer_inline(@nospecialize a)
    c = isa(a, Function)
    inline_checker(c) # dynamic dispatch, preventing inlining (but forced by the annotation)
end

Base.@nospecializeinfer Base.@constprop :aggressive function func_nospecializeinfer_constprop(c::Bool, @nospecialize a)
    if c
        return inline_checker(a) # dynamic dispatch, preventing inlining/constprop (but forced by the annotation)
    end
    return false
end
Base.@nospecializeinfer func_nospecializeinfer_constprop(@nospecialize a) = func_nospecializeinfer_constprop(false, a)

itr_dispatchonly = Any[sin, muladd, "foo", nothing, missing]   # untyped container can cause excessive runtime dispatch
itr_withinfernce = tuple(sin, muladd, "foo", nothing, missing) # typed container can cause excessive inference

function count_inferred(m::Method)
    count = 0
    for mi in Base.specializations(m)
        isdefined(mi, :cache) || continue
        # inferred methods come first in the cache by construction, so no iteratation needed
        count += isdefined(mi.cache, :inferred)
    end
    return count
end

@testset "compilation annotations" begin
    @testset "@nospecialize" begin
        # `@nospecialize` should suppress runtime dispatches of `nospecialize`
        @test call_func_itr(func_nospecialized, itr_dispatchonly) == 2
        @test length(Base.specializations(only(methods(func_nospecialized)))) == 1
        # `@nospecialize` should allow inference to happen
        @test call_func_itr(func_nospecialized, itr_withinfernce) == 2
        @test length(Base.specializations(only(methods(func_nospecialized)))) == 6
        @test count(is_inline_checker, @get_code call_func_itr(func_nospecialized, itr_dispatchonly)) == 0

        # `@nospecialize` should allow inlinining
        @test call_func_itr(func_nospecialized_inline, itr_dispatchonly) == 2
        @test length(Base.specializations(only(methods(func_nospecialized_inline)))) == 1
        @test call_func_itr(func_nospecialized_inline, itr_withinfernce) == 2
        @test length(Base.specializations(only(methods(func_nospecialized_inline)))) == 6
        @test count(is_inline_checker, @get_code call_func_itr(func_nospecialized_inline, itr_dispatchonly)) == 5
    end

    @testset "@nospecializeinfer" begin
        # `@nospecialize` should suppress runtime dispatches of `nospecialize`
        @test call_func_itr(func_nospecializeinfer, itr_dispatchonly) == 2
        @test length(Base.specializations(only(methods(func_nospecializeinfer)))) == 1
        # `@nospecializeinfer` suppresses inference also
        @test call_func_itr(func_nospecializeinfer, itr_withinfernce) == 2
        @test count_inferred(only(methods(func_nospecializeinfer))) == 1
        @test !any(is_inline_checker, @get_code call_func_itr(func_nospecializeinfer, itr_dispatchonly))

        # `@nospecializeinfer` should allow inlinining
        @test call_func_itr(func_nospecializeinfer_inline, itr_dispatchonly) == 2
        @test length(Base.specializations(only(methods((func_nospecializeinfer_inline))))) == 1
        @test call_func_itr(func_nospecializeinfer_inline, itr_withinfernce) == 2
        @test count_inferred(only(methods(func_nospecializeinfer_inline))) == 1
        @test any(is_inline_checker, @get_code call_func_itr(func_nospecializeinfer_inline, itr_dispatchonly))

        # `@nospecializeinfer` should allow constprop
        @test Base.return_types((Any,)) do x
            Val(func_nospecializeinfer_constprop(x))
        end |> only == Val{false}
        @test call_func_itr(func_nospecializeinfer_constprop, itr_dispatchonly) == 0
        for m = methods(func_nospecializeinfer_constprop)
            @test length(Base.specializations(m)) == 1
        end
        @test call_func_itr(func_nospecializeinfer_constprop, itr_withinfernce) == 0
        for m = methods(func_nospecializeinfer_constprop)
            @test count_inferred(m) == 1
        end
    end
end

@testset "fieldtype for unions" begin # e.g. issue #40177
    f40177(::Type{T}) where {T} = fieldtype(T, 1)
    for T in [
        Union{Tuple{Val}, Tuple{Tuple}},
        Union{Base.RefValue{T}, Type{Int32}} where T<:Real,
        Union{Tuple{Vararg{Symbol}}, Tuple{Float64, Vararg{Float32}}},
    ]
        @test @inferred(f40177(T)) == fieldtype(T, 1)
    end

    # the result must cover every field if the field is not known
    fieldtype_tfunc(@nospecialize(s0), @nospecialize(name)) =
        Compiler.widenconst(Compiler.fieldtype_tfunc(Compiler.fallback_lattice, s0, name))
    for T in Any[
        Union{Tuple{Int,Int}, Tuple{Float64}}, # not all members have the field
        Union{Tuple{Int,Float64}, Tuple{Float64,Int}},
        Union{Tuple{Int,Int}, Tuple{Int,Float64}},
        Union{Tuple{Int}, Tuple{Float64,Float64}, Tuple{String,String,String}},
        Union{Tuple{Vararg{Int}}, Tuple{Float64,Float64}},
        Union{Tuple{Vector{T}}, Tuple{Set{T}}} where T,
        Union{Tuple{Vector{T}}, Tuple{Vector,Int}} where T,
        Union{Complex{Int}, Pair{Int,Float64}, Nothing},
        Union{UnitRange{Int}, Tuple{Symbol,Vararg{Any}}},
    ]
        for name in (1, 2, 3, :re, :first, :start)
            ft = try
                fieldtype(T, name)
            catch
                continue
            end
            for s0 in Any[Const(T), Core.TypeEgal{T}, Type{T}, Type{<:T}]
                @test ft isa fieldtype_tfunc(s0, Const(name))
                @test ft isa fieldtype_tfunc(s0, typeof(name))
                @test ft isa fieldtype_tfunc(s0, Any)
            end
        end
    end
    @test fieldtype_tfunc(Const(Union{Tuple{Int,Int}, Tuple{Int}, Nothing}), Int) == Type{Int}
    f_unknown_field(x, i) = x isa fieldtype(Union{Tuple{Int,Int}, Tuple{Float64}}, i)
    @test [f_unknown_field(2.0, i) for i in 1:2] == [true, false]
    g_unknown_field(i) = fieldtype(Union{Tuple{Int,Float64}, Tuple{Float64,Int}}, i) === Union{Int,Float64}
    @test [g_unknown_field(i) for i in 1:2] == [true, true]

    # types that are only `==` to the argument may have field types that are only `==`
    let T = Union{Tuple{Vector}, Tuple{Set}}, S = Union{Tuple{Vector{T}}, Tuple{Set{T}}} where T
        @test S isa Type{T}
        @test fieldtype(S, 1) !== fieldtype(T, 1)
        @test fieldtype(S, 1) isa fieldtype_tfunc(Type{T}, Const(1))
    end
end

# issue #41908
f41908(x::Complex{T}) where {String<:T<:String} = 1
g41908() = f41908(Any[1][1])
@test only(Base.return_types(g41908, ())) <: Int

# issue #42022
let x = Tuple{Int,Any}[
        #= 1=# (0, Expr(:(=), Core.SlotNumber(3), 1))
        #= 2=# (0, EnterNode(17))
        #= 3=# (2, Expr(:(=), Core.SlotNumber(3), 2.0))
        #= 4=# (2, EnterNode(12))
        #= 5=# (4, Expr(:(=), Core.SlotNumber(3), '3'))
        #= 6=# (4, Core.GotoIfNot(Core.SlotNumber(2), 9))
        #= 7=# (4, Expr(:leave, Core.SSAValue(4), Core.SSAValue(2)))
        #= 8=# (0, Core.ReturnNode(1))
        #= 9=# (4, Expr(:call, GlobalRef(Main, :throw)))
        #=10=# (4, Expr(:leave, Core.SSAValue(4)))
        #=11=# (2, Core.GotoNode(15))
        #=12=# (2, Expr(:(=), Core.SlotNumber(4), Expr(:the_exception)))
        #=13=# (2, Expr(:call, GlobalRef(Main, :rethrow)))
        #=14=# (2, Expr(:pop_exception, Core.SSAValue(4)))
        #=15=# (2, Expr(:leave, Core.SSAValue(2)))
        #=16=# (0, Core.GotoNode(20))
        #=17=# (0, Expr(:(=), Core.SlotNumber(5), Expr(:the_exception)))
        #=18=# (0, nothing)
        #=19=# (0, Expr(:pop_exception, Core.SSAValue(2)))
        #=20=# (0, Core.ReturnNode(Core.SlotNumber(3)))
    ]
    (;handler_at, handlers) = Compiler.compute_trycatch(last.(x))
    @test map(x->x[1] == 0 ? 0 : Compiler.get_enter_idx(handlers[x[1]]), handler_at) == first.(x)
end

# Every way to get to a statement has to lead to the same handler and exception
for code in Vector{Any}[
        # by a goto that leaves the `try` without a :leave
        [EnterNode(3), Core.GotoNode(1), Core.ReturnNode(1)],
        # by a gotoifnot that leaves the `catch` block without a :pop_exception
        [EnterNode(4), Expr(:leave, Core.SSAValue(1)), Core.ReturnNode(1),
         Core.GotoIfNot(Core.SlotNumber(2), 3), Core.ReturnNode(1)],
        # into a catch block, and into a try block
        [Core.GotoIfNot(Core.SlotNumber(2), 4), EnterNode(4), Core.ReturnNode(), Core.ReturnNode(1)],
        [Core.GotoIfNot(Core.SlotNumber(2), 3), EnterNode(4), Core.ReturnNode(), Core.ReturnNode(1)],
    ]
    @test_throws "unbalanced try/catch" Compiler.compute_trycatch(code)
end

# A block can end with a call that throws, without any successors. Block 4 doesn't lead to the
# `:leave` that follows it.
let ir = make_ircode(Any[
        #= 1=# Core.GotoIfNot(Core.Argument(2), 4),
        #= 2=# EnterNode(7),
        #= 3=# Core.GotoNode(5),
        #= 4=# Expr(:call, GlobalRef(Core, :throw), 1),
        #= 5=# Expr(:leave, Core.SSAValue(2)),
        #= 6=# Core.ReturnNode(1),
        #= 7=# Expr(:pop_exception, Core.SSAValue(2)),
        #= 8=# Core.ReturnNode(2)
    ]; verify=false)
    ir.stmts[4][:type] = Union{}
    Compiler.kill_edge!(ir.cfg.blocks, 4, 5)
    Compiler.verify_ir(ir)
    (;handler_at) = Compiler.compute_trycatch(ir)
    @test handler_at == [(0, 0), (0, 0), (1, 0), (0, 0), (1, 0), (0, 0), (0, 1), (0, 0)]
end

# With `@goto`, the code of a `try` can precede the code that leads to its `:enter`. The outer
# `catch` block has to see what is assigned after the inner `try`.
function assign_after_nested_try(stop)
    x = 1
    try
        @goto check
        @label work
        try; yield(); catch; end
        x = "new"
        error()
        @label check
        yield()
        stop && return nothing
        @goto work
    catch
        return x
    end
end
@test Base.infer_return_type(assign_after_nested_try, (Bool,)) === Union{Nothing,Int,String}
@test assign_after_nested_try(false) == "new"
# a `try` in dead code
@test Base.infer_return_type((Int,)) do x
    try
        return x
        try; yield(); finally; yield(); end
    catch
        return 0
    end
end === Int

@test only(Base.return_types((Bool,)) do y
        x = 1
        try
            x = 2.0
            try
                x = '3'
                y ? (return 1) : throw()
            catch ex1
                rethrow()
            end
        catch ex2
            nothing
        end
        return x
    end) === Union{Int, Char}

# issue #42097
struct Foo42097{F} end
Foo42097(f::F, args) where {F} = Foo42097{F}()
Foo42097(A) = Foo42097(Base.inferencebarrier(+), Base.inferencebarrier(1)...)
foo42097() = Foo42097([1]...)
@test foo42097() isa Foo42097{typeof(+)}

# eliminate unbound `TypeVar`s on `argtypes` construction
let
    a0(a01, a02, a03, a04, a05, a06, a07, a08, a09, a10, va...) = nothing
    method = only(methods(a0))
    unbound = TypeVar(:Unbound, Integer)
    specTypes = Tuple{typeof(a0),
               # TypeVar
        #=01=# Bound,                  # => Integer
        #=02=# unbound,                # => Integer (invalid `TypeVar` widened beforehand)
               # DataType
        #=03=# Type{Bound},            # => Type{Bound} where Bound<:Integer
        #=04=# Type{unbound},          # => Type
        #=05=# Vector{Bound},          # => Vector{Bound} where Bound<:Integer
        #=06=# Vector{unbound},        # => Any
               # UnionAll
        #=07=# Type{<:Bound},          # => Type{<:Bound} where Bound<:Integer
        #=08=# Type{<:unbound},        # => Any
               # Union
        #=09=# Union{Nothing,Bound},   # => Union{Nothing,Bound} where Bound<:Integer
        #=10=# Union{Nothing,unbound}, # => Any
               # Vararg
        #=va=# Bound, unbound,         # => Tuple{Integer,Integer} (invalid `TypeVar` widened beforehand)
        } where Bound<:Integer
    argtypes = Compiler.most_general_argtypes(method, specTypes)
    popfirst!(argtypes)
    # N.B.: `argtypes` do not have va processing applied yet
    @test length(argtypes) == 12
    @test argtypes[1] == Integer
    @test argtypes[2] == Integer
    @test argtypes[3] == Type{Bound} where Bound<:Integer
    @test argtypes[4] == Type
    @test argtypes[5] == Vector{Bound} where Bound<:Integer
    @test argtypes[6] == Any
    @test argtypes[7] == Type{<:Bound} where Bound<:Integer
    @test argtypes[8] == Any
    @test argtypes[9] == Union{Nothing,Bound} where Bound<:Integer
    @test argtypes[10] == Any
    @test argtypes[11] == Integer
    @test argtypes[12] == Integer
end

# make sure not to call `widenconst` on `TypeofVararg` objects
@testset "unhandled Vararg" begin
    struct UnhandledVarargCond
        val::Bool
    end
    function Base.:+(a::UnhandledVarargCond, xs...)
        if a.val
            return nothing
        else
            s = 0
            for x in xs
                s += x
            end
            return s
        end
    end
    @test Base.return_types((Vector{Int},)) do xs
        +(UnhandledVarargCond(false), xs...)
    end |> only === Int

    @test Base.return_types((Vector{Vector{Int}},)) do xs
        Tuple(xs...)
    end |> only === Tuple{Vararg{Int}}
end

# issue #42646
@test only(Base.return_types(getindex, (Array{undef}, Int))) >: Union{} # check that it does not throw

# form PartialStruct for extra type information propagation
struct FieldTypeRefinement{S,T}
    s::S
    t::T
end
@test Base.return_types((Int,)) do s
    o = FieldTypeRefinement{Any,Int}(s, s)
    o.s
end |> only == Int
@test Base.return_types((Int,)) do s
    o = FieldTypeRefinement{Int,Any}(s, s)
    o.t
end |> only == Int
@test Base.return_types((Int,)) do s
    o = FieldTypeRefinement{Any,Any}(s, s)
    o.s, o.t
end |> only == Tuple{Int,Int}
@test Base.return_types((Int,)) do a
    s1 = Some{Any}(a)
    s2 = Some{Any}(s1)
    s2.value.value
end |> only == Int

# form PartialStruct for mutables with `const` field
using Core: Const
using .Compiler: ⊑
mutable struct PartialMutable{S,T}
    const s::S
    t::T
end
@test Base.return_types((Int,)) do s
    o = PartialMutable{Any,Any}(s, s) # form `PartialStruct(PartialMutable{Any,Any}, Any[Int,Any])` here
    o.s
end |> only === Int
@test Const(nothing) ⊑ Base.return_types((Int,)) do s
    o = PartialMutable{Any,Any}(s, s) # don't form `PartialStruct(PartialMutable{Any,Any}, Any[Int,Int])` here
    o.t = nothing
    o.t
end |> only

# issue #42986
@testset "narrow down `Union` using `isdefined` checks" begin
    # basic functionality
    @test Base.return_types((Union{Nothing,Core.CodeInstance},)) do x
        if isdefined(x, :inferred)
            return x
        else
            throw("invalid")
        end
    end |> only === Core.CodeInstance

    @test Base.return_types((Union{Nothing,Core.CodeInstance},)) do x
        if isdefined(x, :not_exist)
            return x
        else
            throw("invalid")
        end
    end |> only === Union{}

    # even when isdefined is malformed, we can filter out types with no fields
    @test Base.return_types((Union{Nothing, Core.CodeInstance},)) do x
        if isdefined(x, 5)
            return x
        else
            throw("invalid")
        end
    end |> only === Core.CodeInstance

    struct UnionNarrowingByIsdefinedA; x; end
    struct UnionNarrowingByIsdefinedB; x; end
    struct UnionNarrowingByIsdefinedC; x; end

    # > 2 types in the union
    @test  Base.return_types((Union{UnionNarrowingByIsdefinedA, UnionNarrowingByIsdefinedB, UnionNarrowingByIsdefinedC},)) do x
        if isdefined(x, :x)
            return x
        else
            throw("invalid")
        end
    end |> only === Union{UnionNarrowingByIsdefinedA, UnionNarrowingByIsdefinedB, UnionNarrowingByIsdefinedC}

    # > 2 types in the union and some aren't defined
    @test  Base.return_types((Union{UnionNarrowingByIsdefinedA, Core.CodeInstance, UnionNarrowingByIsdefinedC},)) do x
        if isdefined(x, :x)
            return x
        else
            throw("invalid")
        end
    end |> only === Union{UnionNarrowingByIsdefinedA, UnionNarrowingByIsdefinedC}

    # should respect `Const` information still
    @test Base.return_types((Union{UnionNarrowingByIsdefinedA, UnionNarrowingByIsdefinedB},)) do x
        if isdefined(x, :x)
            return x
        else
            return nothing # dead branch
        end
    end |> only === Union{UnionNarrowingByIsdefinedA, UnionNarrowingByIsdefinedB}
end

# issue #43784
@testset "issue #43784" begin
    ⊑ = Compiler.partialorder(Compiler.fallback_lattice)
    ⊔ = Compiler.join(Compiler.fallback_lattice)
    𝕃 = Compiler.fallback_lattice
    Const, PartialStruct = Core.Const, Core.PartialStruct
    alldefined = Union{Nothing,Bool}[false, false, false]
    defined1 = Union{Nothing,Bool}[false, nothing, nothing]
    let init = Base.ImmutableDict{Any,Any}()
        a = Const(init)
        b = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), Any, Any])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c === typeof(init)
    end
    let init = Base.ImmutableDict{Any,Any}(1,2)
        a = Const(init)
        b = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(getfield(init,1)), Any, Any])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c isa PartialStruct
        @test length(c.fields) == 3
    end
    let init = Base.ImmutableDict{Number,Number}()
        a = Const(init)
        b = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), Number, ComplexF64])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c === typeof(init)
    end
    let init = Base.ImmutableDict{Number,Number}()
        a = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), ComplexF64, ComplexF64])
        b = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), Number, ComplexF64])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c isa PartialStruct
        @test c.fields[2] === Number
        @test c.fields[3] === ComplexF64
    end
    let init = Base.ImmutableDict{Number,Number}()
        a = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), ComplexF64, ComplexF64])
        b = PartialStruct(𝕃, typeof(init), alldefined, Any[Const(init), ComplexF32, Union{ComplexF32,ComplexF64}])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c isa PartialStruct
        @test c.fields[2] === Complex
        @test c.fields[3] === Complex
    end
    let T = Base.ImmutableDict{Number,Number}
        a = PartialStruct(𝕃, T, defined1, Any[T, Number, Number])
        b = PartialStruct(𝕃, T, alldefined, Any[T, Number, Number])
        @test b ⊑ a
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c isa PartialStruct
        @test length(c.fields) == 3 && c.undefs == defined1
    end
    let T = Base.ImmutableDict{Number,Number}
        a = PartialStruct(𝕃, T, defined1, Any[T, Number, Number])
        b = Const(T())
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c === T
    end
    let T = Base.ImmutableDict{Number,Number}
        a = Const(T())
        b = PartialStruct(𝕃, T, defined1, Any[T, Number, Number])
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c === T
    end
    let T = Base.ImmutableDict{Number,Number}
        a = Const(T())
        b = Const(T(1,2))
        c = a ⊔ b
        @test a ⊑ c && b ⊑ c
        @test c === T
    end

    global const ginit43784 = Base.ImmutableDict{Any,Any}()
    @test Base.return_types() do
            g = ginit43784
            while true
                g = Base.ImmutableDict(g, 1=>2)
            end
        end |> only === Union{}

    a = Val{Union{}}
    a = Compiler.tmerge(Union{a, Val{a}}, a)
    @test a == Union{Val{Union{}}, Val{Val{Union{}}}}
    a = Compiler.tmerge(Union{a, Val{a}}, a)
    @test a == Union{Val{Union{}}, Val{Val{Union{}}}, Val{Union{Val{Union{}}, Val{Val{Union{}}}}}}
    a = Compiler.tmerge(Union{a, Val{a}}, a)
    @test a == Val

    a = Val{Union{}}
    a = Compiler.tmerge(Compiler.JLTypeLattice(), Val{<:a}, a)
    @test_broken a != Val{<:Val{Union{}}}
    @test_broken a == Val{<:Val} || a == Val

    a = Tuple{Vararg{Tuple{}}}
    a = Compiler.tmerge(Compiler.JLTypeLattice(), Tuple{a}, a)
    @test a == Union{Tuple{Tuple{Vararg{Tuple{}}}}, Tuple{Vararg{Tuple{}}}}
    a = Compiler.tmerge(Compiler.JLTypeLattice(), Tuple{a}, a)
    @test a == Tuple{Vararg{Union{Tuple{Tuple{Vararg{Tuple{}}}}, Tuple{Vararg{Tuple{}}}}}}
    a = Compiler.tmerge(Compiler.JLTypeLattice(), Tuple{a}, a)
    @test a == Tuple
    a = Compiler.tmerge(Compiler.JLTypeLattice(), Tuple{a}, a)
    @test a == Tuple
end

module _Partials_inference
    mutable struct Partial
        x::String
        y::Integer
        z::Any
        Partial() = new()
    end

    struct Partial2
        x::String
        y::Integer
        z::Any
        Partial2(x) = new(x)
    end

    struct Partial3
        x::Int
        y::String
        z::Float64
        Partial3(x, y) = new(x, y)
    end

    struct Partial4
        x::Int
        y::String
        z::Float64
        Partial4(x) = new(x)
    end
end

let ⊑ = Compiler.partialorder(Compiler.fallback_lattice)
    ⋢ = !⊑
    ⊔ = Compiler.join(Compiler.fallback_lattice)
    𝕃 = Compiler.fallback_lattice
    Const, PartialStruct = Core.Const, Core.PartialStruct
    form_partially_defined_struct = Compiler.form_partially_defined_struct
    M = _Partials_inference
    Partial, Partial2, Partial3, Partial4 = M.Partial, M.Partial2, M.Partial3, M.Partial4

    @test  (Const((1,2)) ⊑ PartialStruct(𝕃, Tuple{Int,Int}, Any[Const(1),Int]))
    @test !(Const((1,2)) ⊑ PartialStruct(𝕃, Tuple{Int,Int,Int}, Any[Const(1),Int,Int]))
    @test !(Const((1,2,3)) ⊑ PartialStruct(𝕃, Tuple{Int,Int}, Any[Const(1),Int]))
    @test  (Const((1,2,3)) ⊑ PartialStruct(𝕃, Tuple{Int,Int,Int}, Any[Const(1),Int,Int]))
    @test  (Const((1,2)) ⊑ PartialStruct(𝕃, Tuple{Int,Vararg{Int}}, Any[Const(1),Vararg{Int}]))
    @test  (Const((1,2)) ⊑ PartialStruct(𝕃, Tuple{Int,Int,Vararg{Int}}, Any[Const(1),Int,Vararg{Int}])) broken=true
    @test  (Const((1,2,3)) ⊑ PartialStruct(𝕃, Tuple{Int,Int,Vararg{Int}}, Any[Const(1),Int,Vararg{Int}]))
    @test !(PartialStruct(𝕃, Tuple{Int,Int}, Any[Const(1),Int]) ⊑ Const((1,2)))
    @test !(PartialStruct(𝕃, Tuple{Int,Int,Int}, Any[Const(1),Int,Int]) ⊑ Const((1,2)))
    @test !(PartialStruct(𝕃, Tuple{Int,Int}, Any[Const(1),Int]) ⊑ Const((1,2,3)))
    @test !(PartialStruct(𝕃, Tuple{Int,Int,Int}, Any[Const(1),Int,Int]) ⊑ Const((1,2,3)))
    @test !(PartialStruct(𝕃, Tuple{Int,Vararg{Int}}, Any[Const(1),Vararg{Int}]) ⊑ Const((1,2)))
    @test !(PartialStruct(𝕃, Tuple{Int,Int,Vararg{Int}}, Any[Const(1),Int,Vararg{Int}]) ⊑ Const((1,2)))
    @test !(PartialStruct(𝕃, Tuple{Int,Int,Vararg{Int}}, Any[Const(1),Int,Vararg{Int}]) ⊑ Const((1,2,3)))
    # test comparison between conflicting elements
    let a = PartialStruct(M.Partial, Union{Nothing,Bool}[false,false,false], Any[Int,Int,Any])
        b = Const(M.Partial())
        @test a ⋢ b && b ⋢ a
    end
    let a = PartialStruct(M.Partial, Union{Nothing,Bool}[false,nothing,nothing], Any[Int,Int,Any])
        b = Const(M.Partial())
        @test a ⋢ b && b ⋢ a
    end
    let a = PartialStruct(M.Partial, Union{Nothing,Bool}[nothing,nothing,nothing], Any[Int,Int,Any])
        b = Const(M.Partial())
        @test a ⋢ b && b ⊑ a
    end

    let t = Const((false, false)) ⊔ Const((false, true))
        @test t isa PartialStruct && length(t.fields) == 2 && t.fields[1] === Const(false)
        t = t ⊔ Const((false, false, 0))
        @test t ⊑ Union{Tuple{Bool,Bool},Tuple{Bool,Bool,Int}}
    end

    let t = PartialStruct(𝕃, Tuple{Int, Int}, Any[Const(1),Int])
        @test Compiler.n_initialized(t) == 2
        @test t ⊑ t && t ⊔ t === t
        t = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,false,nothing], Any[String, Const(2), Any])
        @test Compiler.n_initialized(t) == 2
        @test t ⊑ t && t ⊔ t === t
    end

    let t1 = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,false,nothing], Any[String, Const(3), Any])
        t2 = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,nothing], Any[Const("x"), Integer, Any])
        @test t1 ⋢ t2 && t2 ⋢ t1
        t3 = t1 ⊔ t2
        @test t3.fields == Any[String, Integer, Any]
    end

    let t1 = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[nothing,false,false], Any[String, Int, Const(3)])
        @test Compiler.n_initialized(t1) == 0
        @test t1 ⊑ t1 && t1 ⊔ t1 === t1
        t2 = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,false], Any[Const("x"), Int, Any])
        @test Compiler.n_initialized(t2) == 1
        @test t1 ⊔ t2 isa PartialStruct
    end

    let t1 = PartialStruct(𝕃, Tuple{Int,String,Vararg}, Any[Int, String, Vararg])
        @test t1 ⊑ t1 && t1 ⊔ t1 == t1
        t2 = PartialStruct(𝕃, Tuple{Int,String}, Any[Int, String])
        @test t1 ⋢ t2 && t2 ⋢ t1
        t3 = t1 ⊔ t2
        @test_broken t3 isa PartialStruct && Compiler.n_initialized(t3) == 2
    end

    let t = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,nothing], Any[Const("x"),Integer,Any])
        @test form_partially_defined_struct(𝕃, t, Const(:x)) === nothing
        t′ = form_partially_defined_struct(𝕃, t, Const(:z))
        @test t′ == PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,false], Any[Const("x"), Integer, Any])
    end
    let t = PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,nothing], Any[String,Integer,Const(2)])
        @test form_partially_defined_struct(𝕃, t, Const(:x)) === nothing
        t′ = form_partially_defined_struct(𝕃, t, Const(:z))
        @test t′ == PartialStruct(𝕃, Partial, Union{Nothing,Bool}[false,nothing,false], Any[String,Integer,Const(2)])
    end

    @test form_partially_defined_struct(𝕃, Partial2, Const(:x)) === nothing
    let t = PartialStruct(𝕃, Partial2, Any[String, Const(2), Any])
        @test form_partially_defined_struct(𝕃, t, Const(:x)) === nothing
        t′ = form_partially_defined_struct(𝕃, t, Const(:z))
        @test t′ == PartialStruct(𝕃, Partial2, Union{Nothing,Bool}[false,nothing,false], Any[String, Const(2), Any])
    end

    @test form_partially_defined_struct(𝕃, Partial3, Const(:x)) === nothing
    @test form_partially_defined_struct(𝕃, Partial3, Const(:y)) === nothing
    let t = form_partially_defined_struct(𝕃, Partial3, Const(:z))
        @test t == PartialStruct(𝕃, Partial3, Union{Nothing,Bool}[false,false,false], Any[Int, String, Float64])
    end
    let t = PartialStruct(𝕃, Partial3, Any[Int, String, Float64])
        t′ = form_partially_defined_struct(𝕃, t, Const(:z))
        @test t′ == PartialStruct(𝕃, Partial3, Union{Nothing,Bool}[false,false,false], Any[Int, String, Float64])
    end

    let t1 = PartialStruct(𝕃, Partial4, Union{Nothing,Bool}[false,false,nothing], Any[Int, String, Float64])
        t2 = PartialStruct(𝕃, Partial4, Union{Nothing,Bool}[false,nothing,false], Any[Const(1), String, Float64])
        @test t1 ⋢ t2 && t2 ⋢ t1
        c = Const(Partial4(1))
        @test c ⋢ t1 && t1 ⋢ c && c ⊑ t2 && t2 ⋢ c
        t3 = PartialStruct(𝕃, Partial4, Union{Nothing,Bool}[false,false,nothing], Any[Const(1), Const("x"), Float64])
        @test c ⋢ t3 && t3 ⋢ c
        # `t3` doesn't say that the `Float64` field is defined. If the merge did, inference of a loop
        # might never end.
        @test t3 ⊑ t3 ⊔ c
    end

    let c = Const(Ref{Any}(1))
        t = PartialStruct(Base.RefValue{Any}, Union{Nothing,Bool}[true], Any[String])
        @test c ⋢ t && t ⋢ c
    end

    let a = PartialStruct(𝕃, Base.RefValue{Any}, Union{Nothing,Bool}[false], Any[Int])
        b = PartialStruct(𝕃, Base.RefValue{Any}, Union{Nothing,Bool}[true], Any[Int])
        @test a ⊔ b == b ⊔ a
        c = a ⊔ b
        @test c isa PartialStruct && Compiler.n_initialized(c) == 0
    end
    let a = PartialStruct(𝕃, Base.RefValue{Any}, Union{Nothing,Bool}[false], Any[Int])
        b = PartialStruct(𝕃, Base.RefValue{Any}, Union{Nothing,Bool}[nothing], Any[Int])
        @test a ⊔ b == b ⊔ a
        c = a ⊔ b
        @test c isa PartialStruct && Compiler.n_initialized(c) == 0
    end
    let a = PartialStruct(𝕃, Base.RefValue{Int}, Union{Nothing,Bool}[false], Any[Int])
        b = Const(Base.RefValue{Int}(42))
        @test a == a ⊔ b == b ⊔ a
    end
    let a = Const(Base.RefValue{Int}(1))
        b = Const(Base.RefValue{Int}(2))
        @test a ⊔ b == b ⊔ a
        c = a ⊔ b
        @test c isa PartialStruct && Compiler.n_initialized(c) == 1
    end
    # nothing is known about the writable field, so there is no need for a `PartialStruct`
    @test Const(Ref{Any}(1)) ⊔ Const(Ref{Any}(2)) === Base.RefValue{Any}
end

# strict undef information of `PartialStruct`
struct StrictUndefXY1{X,Y}
    x::X
    y::Y
    StrictUndefXY1{Y}(x::X) where {X,Y} = new{X,Y}(x)
    StrictUndefXY1(x::X,y::Y) where {X,Y} = new{X,Y}(x,y)
end
@test Base.infer_return_type() do
    Val(isdefined(StrictUndefXY1{Union{}}(42), :y))
end == Val{false}
@test Base.infer_return_type() do
    Val(isdefined(StrictUndefXY1{Int}(42), :y))
end == Val{true}
@test Base.infer_return_type() do
    Val(isdefined(StrictUndefXY1(42,nothing), :y))
end == Val{true}

# a field that isn't stored inline can be undefined, even if its type contains no references
struct StrictUndefSelfRef{N} # not stored inline since it refers to itself
    x::Int
    y::NTuple{N,StrictUndefSelfRef{0}}
end
struct StrictUndefBoxed{Y}
    x
    y::Y
    StrictUndefBoxed{Y}(x) where Y = new{Y}(x)
end
isdefined_strict_undef(::Type{Y}, x) where Y = Val(isdefined(StrictUndefBoxed{Y}(x), :y))
getfield_strict_undef(::Type{Y}, x) where Y = StrictUndefBoxed{Y}(x).y
for Y in (Base.RefValue{Int}, BigInt, StrictUndefSelfRef{0})
    @test Base.datatype_pointerfree(Y) && !Base.allocatedinline(Y)
    @test Base.infer_return_type(isdefined_strict_undef, (Type{Y},Int)) >: Val{false}
    @test !Compiler.is_nothrow(Base.infer_effects(getfield_strict_undef, (Type{Y},Int)))
    @test isdefined_strict_undef(Y, 42) === Val(false)
    @test (try; getfield_strict_undef(Y, 42); catch; :caught; end) === :caught
end
mutable struct StrictUndefLazy
    const f
    value::BigInt
    StrictUndefLazy(f) = new(f)
end
function make_strict_undef_lazy(f)
    l = StrictUndefLazy(f)
    return isdefined(l, :value) ? l.value : (l.value = f())
end
@test make_strict_undef_lazy(() -> big(42)) == 42

# the type of a field can be `Union{}`, if inference only knows an upper bound of it
@test !Compiler.getfield_nothrow(Compiler.fallback_lattice, StrictUndefBoxed{<:Int}, Const(:y), true)
getfield_undef_upper(ts, x) = (StrictUndefBoxed{ts[1]}(x).y; nothing) # the read isn't used, but can throw
@test_throws UndefRefError getfield_undef_upper(Type{<:Int}[Union{}], 42)
@test getfield_undef_upper(Type{<:Int}[Int], 42) === nothing

mutable struct StrictUndefXY2{X,Y}
    const x::X
    y::Y
    StrictUndefXY2{Y}(x::X) where {X,Y} = new{X,Y}(x)
    StrictUndefXY2(x::X,y::Y) where {X,Y} = new{X,Y}(x,y)
end
@test Base.infer_return_type() do
    Val(isdefined(StrictUndefXY2{Union{}}(42), :y))
end == Val{false}
@test Base.infer_return_type() do
    Val(isdefined(StrictUndefXY2{Bool}(42), :y))
end == Val{true}
# `isdefined` on a variable whose field is never defined
@test Base.infer_return_type() do
    xy = StrictUndefXY2{Union{}}(42)
    Val(isdefined(xy, :y))
end == Val{false}
struct StrictUndefXY3
    x
    y
    StrictUndefXY3(x) = new(x)
end
const strict_undef_xy3 = (StrictUndefXY3(1), StrictUndefXY3(2))
@test Base.infer_return_type((Bool,)) do b
    xy = b ? strict_undef_xy3[1] : strict_undef_xy3[2]
    Val(isdefined(xy, :y))
end == Val{false}
let rt = Base.infer_return_type((Bool,)) do b
        xy = StrictUndefXY2{Any}(42)
        if b
            xy.y = nothing
        end
        Val(isdefined(xy, :y))
    end
    @test rt >: Val{false} && rt >: Val{true}
end

# whether a writable field of a constant is defined can change after inference
mutable struct StrictUndefConst
    x # always set by the constructor
    const y
    z
    w::Union{}
    StrictUndefConst(x) = new(x)
end
let 𝕃 = Compiler.fallback_lattice, ⊔ = Compiler.join(𝕃)
    a, b = Const(StrictUndefConst(1)), Const(StrictUndefConst(2))
    undefs = [false, true, nothing, true]
    @test (a ⊔ b).undefs == undefs
    a.val.z = b.val.z = 1
    @test (a ⊔ b).undefs == undefs
    # an object for which `z` is known to be defined
    c = PartialStruct(𝕃, StrictUndefConst, Union{Nothing,Bool}[false, true, false, true],
        Any[Any, Union{}, Any, Union{}])
    @test (a ⊔ c).undefs == undefs
end

# Test that a function-wise `@max_methods` works as expected
Base.Experimental.@max_methods 1 function f_max_methods end
f_max_methods(x::Int; k=1) = 1
f_max_methods(x::Float64; k=1) = 2
f_max_methods(x; k=1) = 3
g_max_methods(x) = f_max_methods(x)
@test Base.infer_return_type(g_max_methods, Tuple{Int}) === Int
@test Base.infer_return_type(g_max_methods, Tuple{Any}) === Any
@test Base.infer_return_type(x -> f_max_methods(x...), Tuple{Tuple{Int}}) === Int
@test Base.infer_return_type(x -> f_max_methods(x...), Tuple{Tuple{Any}}) === Any
@test Base.infer_return_type(x -> f_max_methods(x; k=2), Tuple{Int}) === Int
@test Base.infer_return_type(x -> f_max_methods(x; k=2), Tuple{Any}) === Any
@test Base.infer_return_type(x -> applicable(f_max_methods, x) ? 1 : nothing, Tuple{Int}) === Int
@test Base.infer_return_type(x -> applicable(f_max_methods, x) ? 1 : nothing, Tuple{Any}) === Union{Nothing,Int}
@test Base.infer_return_type(x -> applicable(f_max_methods, x; k=2) ? 1 : nothing, Tuple{Int}) === Int
@test Base.infer_return_type(x -> applicable(f_max_methods, x; k=2) ? 1 : nothing, Tuple{Any}) === Union{Nothing,Int}

# Test that `Core.TypeName.concrete_only` makes inference give up at call sites with
# non-concrete argument types while keeping concrete call sites precise
function f_concrete_only end
typeof(f_concrete_only).name.concrete_only = true
f_concrete_only(x) = 1
g_concrete_only(x) = f_concrete_only(x)
@test only(Base.return_types(g_concrete_only, Tuple{Int})) === Int
@test only(Base.return_types(g_concrete_only, Tuple{Integer})) === Any
# also if the signatures of all matching methods are concrete, or no method matches
function f_concrete_only_sigs end
typeof(f_concrete_only_sigs).name.concrete_only = true
f_concrete_only_sigs(::Int) = 1
f_concrete_only_sigs(::String) = "a"
g_concrete_only_sigs(xs...) = f_concrete_only_sigs(xs...)
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Int})) === Int
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Union{Int,String}})) === Union{Int,String}
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Any})) === Any
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Union{Int,AbstractString}})) === Any
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Vararg{Int}})) === Any
@test only(Base.return_types(g_concrete_only_sigs, Tuple{Float64})) === Union{}
@test only(Base.return_types(g_concrete_only_sigs, Tuple{AbstractFloat})) === Any

# Test that a module-wise `@max_methods` works as expected
module Test43370
using Test
Base.Experimental.@max_methods 1
f_max_methods(x::Int) = 1
f_max_methods(x::Float64) = 2
g_max_methods(x) = f_max_methods(x)
@test only(Base.return_types(g_max_methods, Tuple{Int})) === Int
@test only(Base.return_types(g_max_methods, Tuple{Any})) === Any
end

# Make sure return_type_tfunc doesn't accidentally cause bad inference if used
# at top level.
@test let
    Base.Experimental.@force_compile
    Base._return_type(+, NTuple{2, Rational})
end == Rational

# vararg-tuple comparison within `Compiler.PartialStruct`
# https://github.com/JuliaLang/julia/issues/44965
let 𝕃ᵢ = Compiler.fallback_lattice
    t = Compiler.tuple_tfunc(𝕃ᵢ, Any[Const(42), Vararg{Any}])
    @test Compiler.issimplertype(𝕃ᵢ, t, t)

    t = Compiler.tuple_tfunc(𝕃ᵢ, Any[Const(42), Vararg{Union{}}])
    @test t === Const((42,))
    t = Compiler.tuple_tfunc(𝕃ᵢ, Any[Const(42), Int, Vararg{Union{}}])
    @test t.typ === Tuple{Int, Int}
    @test t.fields == Any[Const(42), Int]
end

# issue #60715
let 𝕃 = Compiler.fallback_lattice
    local fn, fn1, pn, pn1
    F(n) = iszero(n) ? Union{} : Tuple{Int, Union{Int, F(n-1)}}
    P(n) = (f = F(n); Compiler.PartialStruct(𝕃, f, [Const(0), fieldtype(f, 2)]))

    n = 0
    while Compiler.issimpleenoughtype(F(n+1))
        n += 1
        fn, fn1, pn, pn1 = F(n), F(n+1), P(n), P(n+1)
        @test Compiler.:⊑(𝕃, pn, pn1)
    end
    @test !Compiler.issimplertype(𝕃, pn1, pn)
    @test !isa(Compiler.tmerge(𝕃, pn, pn1), Compiler.PartialStruct)
end

foo_empty_vararg(i...) = i[2]
bar_empty_vararg(i) = foo_empty_vararg(10, 20, 30, i...)
@test bar_empty_vararg(Union{}[]) === 20


# check the inference convergence with an empty vartable:
# the inference state for the toplevel chunk below will have an empty vartable,
# and so we may fail to terminate (or optimize) it if we don't update vartables correctly
let # NOTE make sure this toplevel chunk doesn't contain any local binding
    Base.Experimental.@force_compile
    global xcond::Bool = false
    while xcond end
end
@test !xcond

struct Issue45780
    oc::Core.OpaqueClosure{Tuple{}}
end
f45780() = Val{Issue45780(Base.Experimental.@opaque ()->1).oc()}()
@test (@inferred f45780()) == Val{1}()

# issue #45600
@test only(code_typed() do
    while true
        x = try finally end
    end
end)[2] == Union{}
@test only(code_typed() do
    while true
        @time 1
    end
end)[2] == Union{}

# compilerbarrier builtin
import Core: compilerbarrier
# runtime semantics
for setting = (:type, :const, :conditional, :blackbox)
    @test compilerbarrier(setting, 42) == 42
    @test compilerbarrier(setting, :sym) == :sym
end
@test_throws ErrorException compilerbarrier(:nonexisting, 42)
@test_throws TypeError compilerbarrier("badtype", 42)
@test_throws ArgumentError compilerbarrier(:nonexisting, 42, nothing)
# barrier on abstract interpretation
@test Base.return_types((Int,)) do a
    x = compilerbarrier(:type, a) # `x` won't be inferred as `x::Int`
    return x
end |> only === Any
@test Base.return_types() do
    x = compilerbarrier(:const, 42)
    if x == 42 # no constant information here, so inference also accounts for the else branch (leading to less accurate return type inference)
        return x # but `x` is still inferred as `x::Int` at least here
    else
        return nothing
    end
end |> only === Union{Int,Nothing}
@test Base.return_types((Union{Int,Nothing},)) do a
    if compilerbarrier(:conditional, isa(a, Int))
        # the conditional information `a::Int` isn't available here (leading to less accurate return type inference)
        return a
    else
        return nothing
    end
end |> only === Union{Int,Nothing}
@test Base.return_types((Symbol,Int)) do setting, val
    compilerbarrier(setting, val)
end |> only === Any # XXX we may want to have "compile-time" error for this instead
for setting = (#=:type, :const,=# :conditional,)
    # a successful barrier on abstract interpretation should be eliminated at the optimization
    @test @eval fully_eliminated((Int,)) do a
        compilerbarrier($(QuoteNode(setting)), 42)
    end
end
# :blackbox preserves type information (unlike :type) but strips Const
@test Base.return_types((Int,)) do a
    compilerbarrier(:blackbox, a)
end |> only === Int
@test Base.return_types() do
    compilerbarrier(:blackbox, 42)
end |> only === Int  # must not be Const(42)

# https://github.com/JuliaLang/julia/issues/46426
@noinline typebarrier() = Base.inferencebarrier(0.0)
@noinline constbarrier() = Base.compilerbarrier(:const, 0.0)
let src = code_typed1() do
        typebarrier()
    end
    @test any(isinvoke(:typebarrier), src.code)
    @test Base.return_types() do
        typebarrier()
    end |> only === Any
end
let src = code_typed1() do
        constbarrier()
    end
    @test any(isinvoke(:constbarrier), src.code)
    @test Base.return_types() do
        constbarrier()
    end |> only === Float64
end

# Test that Const ⊑ PartialStruct respects vararg
@test Const((1,2)) ⊑ PartialStruct(Compiler.fallback_lattice, Tuple{Int,Vararg{Int}}, Union{Nothing,Bool}[false,nothing], [Const(1), Vararg{Int}])

# Test that semi-concrete interpretation doesn't break on functions with while loops in them.
Base.@assume_effects :consistent :effect_free :terminates_globally function pure_annotated_loop(x::Int, y::Int)
    for i = 1:2
        x += y
    end
    return y
end
call_pure_annotated_loop(x) = Val{pure_annotated_loop(x, 1)}()
@test only(Base.return_types(call_pure_annotated_loop, Tuple{Int})) === Val{1}

function isa_kindtype(T::Type{<:AbstractVector})
    if isa(T, DataType)
        # `T` here should be inferred as `DataType` rather than `Type{<:AbstractVector}`
        return T.name.name # should be inferred as ::Symbol
    end
    return nothing
end
@test only(Base.return_types(isa_kindtype)) === Union{Nothing,Symbol}

invoke_concretized1(a::Int) = a > 0 ? :int : nothing
invoke_concretized1(a::Integer) = a > 0 ? "integer" : nothing
# check if `invoke(invoke_concretized1, Tuple{Integer}, ::Int)` is foldable
@test Base.infer_effects((Int,)) do a
    @invoke invoke_concretized1(a::Integer)
end |> Compiler.is_foldable
@test Base.return_types() do
    @invoke invoke_concretized1(42::Integer)
end |> only === String

invoke_concretized2(a::Int) = a > 0 ? :int : nothing
invoke_concretized2(a::Integer) = a > 0 ? :integer : nothing
# check if `invoke(invoke_concretized2, Tuple{Integer}, ::Int)` is foldable
@test Base.infer_effects((Int,)) do a
    @invoke invoke_concretized2(a::Integer)
end |> Compiler.is_foldable
@test let
    Base.Experimental.@force_compile
    @invoke invoke_concretized2(42::Integer)
end === :integer

# Semi-concrete evaluation must fold the target of `:invoke`, not the ordinary dispatch target (#65302).
function irinterp_invoke_pair(value::Int, other)
    tag = @noinline invoke(invoke_concretized2, Tuple{Integer}, value)
    return tag, other
end
for owner in (nothing, Ref(nothing))
    interp = Compiler.NativeInterpreter(; inf_params=Compiler.InferenceParams(; cache_owner=owner))
    @test fully_eliminated((Int,); interp, retval=:integer) do other
        first(irinterp_invoke_pair(42, other))
    end
end

# Test that abstract_apply doesn't fail to fully infer if the result is unused
struct FiniteIteration
    n::Int
end
Base.iterate(f::FiniteIteration, i::Int = 0) = i < f.n ? (i, i+1) : nothing
function unused_apply_iterate()
    tuple(FiniteIteration(4)...)
    return nothing
end
@test fully_eliminated(unused_apply_iterate, ())

@testset "#45956: non-linearized cglobal needs special treatment for stmt effects" begin
    function foo()
        cglobal((a, ))
        ccall(C_NULL, Cvoid, (Nothing,), b)
    end
    @test only(code_typed() do
        cglobal((a, ))
        ccall(C_NULL, Cvoid, (Nothing,), b)
    end)[2] === Nothing
end

# singleton_type on slot wrappers
@test Base.return_types((Int,)) do x
    c = isa(x, Int) # ::Conditional
    c(false)        # ::Union{}
end |> only === Union{}
@test Base.return_types((Tuple{typeof(typeof),Float64},)) do args
    f = args[1] # ::MustAlias
    v = args[2] # ::MustAlias
    f(v)        # exactly `Float64`
end |> only == Core.TypeEgal{Float64}

# Issue #46839: `abstract_invoke` should handle incorrect call type
@test only(Base.return_types(()->invoke(BitSet, Any, x), ())) === Union{}
@test only(Base.return_types(()->invoke(BitSet, Union{Tuple{Int32},Tuple{Int64}}, 1), ())) === Union{}

# Issue #47688: Abstract iteration should take into account `iterate` effects
global it_count47688 = 0
struct CountsIterate47688{N}; end
function Base.iterate(::CountsIterate47688{N}, n=0) where N
    global it_count47688 += 1
    n <= N ? (n, n+1) : nothing
end
foo47688() = tuple(CountsIterate47688{5}()...)
bar47688() = foo47688()
@test only(Base.return_types(bar47688)) == NTuple{6, Int}
@test it_count47688 == 0
@test isa(bar47688(), NTuple{6, Int})
@test it_count47688 == 7
@test isa(foo47688(), NTuple{6, Int})
@test it_count47688 == 14

# refine instantiation of partially-known NamedTuple that is known to be empty
function empty_nt_values(Tpl)
    T = NamedTuple{(),Tpl}
    nt = T(())
    values(nt)
end
function empty_nt_keys(Tpl)
    T = NamedTuple{(),Tpl}
    nt = T(())
    keys(nt)
end
@test Base.return_types(empty_nt_values, (Any,)) |> only === Tuple{}
@test Base.return_types(empty_nt_keys, (Any,)) |> only === Tuple{}
g() = empty_nt_values(Base.inferencebarrier(Tuple{}))
@test g() == () # Make sure to actually run this to test this in the inference world age

# This is somewhat sensitive to the exact recursion level that inference is willing to do, but the intention
# is to test the case where inference limited a recursion, but then a forced constprop nevertheless managed
# to terminate the call.
@newinterp RecurseInterpreter
function Compiler.const_prop_rettype_heuristic(
    interp::RecurseInterpreter, result::Compiler.MethodCallResult,
    si::Compiler.StmtInfo, sv::Compiler.AbsIntState, force::Bool)
    if result.rt isa Compiler.LimitedAccuracy
        return force # allow forced constprop to recurse into unresolved cycles
    end
    return @invoke Compiler.const_prop_rettype_heuristic(
        interp::Compiler.AbstractInterpreter, result::Compiler.MethodCallResult,
        si::Compiler.StmtInfo, sv::Compiler.AbsIntState, force::Bool)
end
Base.@constprop :aggressive type_level_recurse1(x...) = x[1] == 2 ? 1 : (length(x) > 100 ? x : type_level_recurse2(x[1] + 1, x..., x...))
Base.@constprop :aggressive type_level_recurse2(x...) = type_level_recurse1(x...)
type_level_recurse_entry() = Val{type_level_recurse1(1)}()
@test Base.infer_return_type(type_level_recurse_entry, (); interp=RecurseInterpreter()) == Val{1}

# No method instance is inferred twice here: a frame reuses the limited results of its
# callees while it is in progress, rather than inferring a limited callee (and its whole
# limited subtree) again for each call.
module LimitedResultReuse
    c(x, b::Bool) = b ? x : (t((x,), b), t((x,), b))
    t(x, b::Bool) = c(x, b)
end
@newinterp LimitedResultReuseInterp
function Compiler.finish!(interp::LimitedResultReuseInterp, caller::Compiler.InferenceState,
                          validation_world::UInt, time_before::UInt64)
    Compiler.is_constproped(caller) || push!(interp.meta, caller.linfo)
    return @invoke Compiler.finish!(interp::Compiler.AbstractInterpreter,
        caller::Compiler.InferenceState, validation_world::UInt, time_before::UInt64)
end
let inferred = Core.MethodInstance[]
    Base.infer_return_type(LimitedResultReuse.c, (Int, Bool);
        interp=LimitedResultReuseInterp(inferred))
    @test allunique(inferred)
end

# issue #48376: inference shouldn't hang on a loop where results with different causes of
# their limited accuracy meet. The calls of `a`, `c` and `d` in the last part of `f` are
# limited by different frames.
module LimitedMerge48376
    struct T{N} end
    bool() = Base.inferencebarrier(true)::Bool
    int() = Base.inferencebarrier(1)::Integer
    @noinline g(x, y) = int()
    function f(x)
        bool() && return int()
        x isa T{0} && return a(x)
        x isa T{1} && return c(x)
        x isa T{2} && return d(x)
        y = Some(Some(Some(x)))
        z = c(y)
        @label loop
        z = g(a(y), d(y))
        @goto loop
    end
    a(x) = x isa T{0} ? f(T{1}()) : int()
    c(x) = x isa T{1} ? f(T{2}()) : int()
    d(x) = x isa T{2} ? f(T{3}()) : int()
end
@test Base.infer_return_type(LimitedMerge48376.f, (LimitedMerge48376.T{0},)) == Integer

# Test that inference doesn't give up if it can potentially refine effects,
# even if the return type is Any.
f_no_bail_effects_any(x::Any) = x
f_no_bail_effects_any(x::NamedTuple{(:x,), Tuple{Any}}) = getfield(x, 1)
g_no_bail_effects_any(x::Any) = f_no_bail_effects_any(x)
@test Compiler.is_foldable_nothrow(Base.infer_effects(g_no_bail_effects_any, Tuple{Any}))

# issue #48374
@test (() -> Union{<:Nothing})() == Nothing

struct Issue49027{Ty<:Number}
    x::Ty
end
function issue49027(::Type{<:Issue49027{Ty}}) where Ty
    if @isdefined Ty # should be false when `Ty` is given as a free type var.
        return Ty::DataType
    end
    return nothing
end
@test_skip only(Base.return_types(issue49027, (Type{Issue49027{TypeVar(:Ty)}},))) >: Nothing
@test_skip isnothing(issue49027(Issue49027{TypeVar(:Ty)}))
function issue49027_integer(::Type{<:Issue49027{Ty}}) where Ty<:Integer
    if @isdefined Ty # should be false when `Ty` is given as a free type var.
        return Ty::DataType
    end
    nothing
end
@test_skip only(Base.return_types(issue49027_integer, (Type{Issue49027{TypeVar(:Ty,Int)}},))) >: Nothing
@test_skip isnothing(issue49027_integer(Issue49027{TypeVar(:Ty,Int)}))

struct TypeVarParam62001 end
myeltype62001(::Type{Vector{T}}) where T = @isdefined(T) ? T : TypeVarParam62001
paramtype62001(::Type{V}) where V<:Vector =
    isa(V, UnionAll) ? myeltype62001(Base.unwrap_unionall(V)) : myeltype62001(V)
# A static parameter may be exactly a TypeVar object from the input.
typevar_length62001(::Type{NTuple{N, VecElement{T}}}) where {N, T} = N + 32
let T = Base.unwrap_unionall(Vector).parameters[1]
    @test myeltype62001(Base.unwrap_unionall(Vector)) === T
    @test paramtype62001(Vector{Int8}) === Int8
    @test paramtype62001(Vector) === T
    @test only(Base.return_types(myeltype62001, (Type{Base.unwrap_unionall(Vector)},))) === TypeVar
end
let N = TypeVar(:N), T = TypeVar(:T)
    @test_throws MethodError typevar_length62001(NTuple{N, VecElement{T}})
end
# A TypeVar-valued sparam used in type application: the result is a type with
# a free typevar, which no closed `Type{...}`/existential form contains, so
# inference must keep the typevar's identity (or give up to the top kind
# forms) rather than invent a fresh existential.
applysparam62001(::Type{Vector{T}}) where T = Vector{T}
let v = Base.unwrap_unionall(Vector)
    @test applysparam62001(v) === v
    @test only(Base.return_types(applysparam62001, (Type{v},))) == Core.TypeEgal{v}
end
# Identityless TypeVar values as type parameters widen to the top kind forms.
applytypevar62001(tv::TypeVar) = Vector{tv}
applytypevar62001b(tv::TypeVar) = isa(Vector{tv}, Type{Vector{_A}} where _A)
applytypevar62001c(tv::TypeVar) = Vararg{tv}
let x = TypeVar(:x)
    @test applytypevar62001(x).parameters[1] === x
    # `isa` of an open type answers what dispatch on its `TypeEgal` key would
    @test applytypevar62001b(x) === true
    @test applytypevar62001c(x) isa Core.TypeofVararg
    @test only(Base.return_types(applytypevar62001, (TypeVar,))) == Type
    @test only(Base.return_types(applytypevar62001c, (TypeVar,))) == Core.TypeofVararg
end
# A pinned-TypeVar env marker (`svec(TypeVar(name, w, w), constrained)`) keeps
# `Const` identity only when `w` is free in `specTypes`: there the object is
# part of the call's own types. A pinned var that is not free in `specTypes`
# gets rewrapped and stands for a different binding per instantiation, so it is
# only `==`-known (the TypeEq path).
pinnedtv62001(::Type{Vector{T}}) where T = T
let m = only(methods(pinnedtv62001))
    tv = TypeVar(:tv)
    atype = Tuple{typeof(pinnedtv62001), Type{Vector{tv}}}
    mi = Compiler.specialize_method(m, atype, Core.svec(Core.svec(TypeVar(:T, tv, tv), true)))
    st = only(Compiler.sptypes_from_meth_instance(mi))
    @test st.typ isa Core.Const && st.typ.val === tv

    S = TypeVar(:S)
    atype = UnionAll(S, Tuple{typeof(pinnedtv62001), Type{Vector{S}}})
    mi = Compiler.specialize_method(m, atype, Core.svec(Core.svec(TypeVar(:T, S, S), true)))
    st = only(Compiler.sptypes_from_meth_instance(mi))
    @test !(st.typ isa Core.Const)
    @test st.typ == (Core.TypeEq{X} where X)
end

# Expanding a generated function whose MethodInstance carries a pinned sparam
# uncertainty marker must hand the generator the marker's `==`-representative,
# not the raw `svec(tvar, constrained)` env entry.
@generated pinnedstaged62001(::Type{Val{S}}) where {S} = QuoteNode(S)
let m = only(methods(pinnedstaged62001))
    X = Tuple{Tuple{Int}}
    atype = Tuple{typeof(pinnedstaged62001), Core.TypeEgal{Val{X}}}
    mi = Compiler.specialize_method(m, atype, Core.svec(Core.svec(TypeVar(:S, X, X), true)))
    src = ccall(:jl_code_for_staged, Any, (Any, UInt, Ptr{Cvoid}), mi, Base.get_world_counter(), C_NULL)
    @test src isa Core.CodeInfo
    retvals = Any[v isa QuoteNode ? v.value : v for v in
                  (stmt.val for stmt in src.code if stmt isa Core.ReturnNode)]
    @test any(v -> v === X, retvals)
end

# The bound of a static parameter `P<:Tuple{T,T}` does not tell that `T` is concrete if the
# method has a `v::Vector{T}` too
struct DiagonalSparams; x; v; end
diagonal_sparam_same(::Tuple{T,T}) where {T} = true
diagonal_sparam_same(::Tuple) = false
diagonal_sparam(x::P, v::Vector{T}) where {T,P<:Tuple{T,T}} = P
diagonal_sparam_egal(x::P, v::Vector{T}) where {T,P<:Tuple{T,T}} = P === Tuple{Int,Float64}
diagonal_sparam_assert(x::P, v::Vector{T}) where {T,P<:Tuple{T,T}} = P::Type{Tuple{Int,Float64}}
diagonal_sparam_type(::Type{P}, v::Vector{T}) where {T,P<:Tuple{T,T}} = P === Tuple{Any,Any}
diagonal_sparam_nested(x::Q, v::Vector{T}) where {T,P<:Tuple{T,T},Q<:Vector{P}} = Q === Vector{Tuple{Int,Float64}}
diagonal_sparam_lower(x::P, y::T) where {T>:Int,P<:Tuple{T,Vararg{T}}} = P === Tuple{Int}
diagonal_sparam_ccall(x, v::Vector{T}) where {T} =
    diagonal_sparam_same(ccall(:jl_call1, Ref{Tuple{T,T}}, (Any, Any), identity, x))
diagonal_sparam_ccall_bound(x::P, v::Vector{T}) where {T,P<:Tuple{T,T}} =
    diagonal_sparam_same(ccall(:jl_call1, Ref{P}, (Any, Any), identity, x))
diagonal_sparam_float_int_vector(::Tuple{Float64,Int,Vector{Int}}) = true
diagonal_sparam_ccall_chain(x, v::Vector{T}, w::Vector{W}) where {T,V<:T,W>:V} =
    diagonal_sparam_float_int_vector(ccall(:jl_call1, Ref{Tuple{Float64,T,Vector{W}}}, (Any, Any), identity, x))
let x = DiagonalSparams((1, 2.0), Any[])
    f1(x) = diagonal_sparam_egal(x.x, x.v)
    @test f1(x)
    f2(x) = diagonal_sparam_assert(x.x, x.v)
    @test f2(x) === Tuple{Int,Float64} # was compiled as unreachable
    f3(x) = diagonal_sparam_type(x.x, x.v)
    @test f3(DiagonalSparams(Tuple{Any,Any}, Any[]))
    f4(x) = diagonal_sparam_nested(x.x, x.v)
    @test f4(DiagonalSparams([(1, 2.0)], Any[]))
    f5(x) = diagonal_sparam_ccall(x.x, x.v)
    @test !f5(x)
    f6(x) = diagonal_sparam_ccall_bound(x.x, x.v)
    @test !f6(x)
    # type intersection returns the bounds `Int<:T<:Tuple` for this call
    f7(x) = diagonal_sparam_lower(x.x::Tuple, x.v::Tuple)
    @test f7(DiagonalSparams((1,), (1, 2)))
    # `T` is not in the lower bound of `W` itself
    f8(x) = diagonal_sparam_ccall_chain(x.x, x.v, x.v)
    @test f8(DiagonalSparams((1.0, 1, [1]), Int[]))
end
@test Base.infer_return_type(diagonal_sparam, (Any, Any)) == Type{P} where P<:Tuple{Any,Any}
# `T` can also be a variable of the argument types
diagonal_sparam_any(x::P, v) where {P} = P
@test Base.infer_return_type(diagonal_sparam_any, Tuple{Tuple{T,T},Vector{T}} where T) == Type{P} where P<:Tuple{Any,Any}
diagonal_sparam_bound(x::P, v::Vector{T}) where {T<:Integer,P<:Tuple{T,Vararg{T}}} = P
@test Base.infer_return_type(diagonal_sparam_bound, (Any, Any)) == Type{P} where P<:Tuple{Integer,Vararg{Integer}}
# `T` has to be concrete here
diagonal_sparam_really(::Type{P}, i::Int) where {T,P<:Tuple{T,T}} = P
@test Base.infer_return_type(diagonal_sparam_really, (Any, Int)) == Type{P} where {T,P<:Tuple{T,T}}
# `T` is not repeated in the signature, but in the type of the `ccall`
diagonal_sparam_ccall_once(::Tuple{T,S}, x) where {T,S<:T} = ccall(:jl_call1, Ref{Tuple{T,T}}, (Any, Any), identity, x)
@test Base.infer_return_type(diagonal_sparam_ccall_once, (Any, Any)) === Tuple{Any,Any}

# Closed type-valued arguments should make `Core.Typeof` infer the `TypeEgal` branch.
@test @inferred(Core.has_free_typevars(Pair)) === false
@test @inferred(Core.Typeof(Pair)) === Core.TypeEgal{Pair}

function fapplicable end
gapplicable() = Val(applicable(fapplicable))
gapplicable(x) = Val(applicable(fapplicable; x))
@test only(Base.return_types(gapplicable, ())) === Val{false}
@test only(Base.return_types(gapplicable, (Int,))) === Val{false}
fapplicable() = 1
@test only(Base.return_types(gapplicable, ())) === Val{true}
@test only(Base.return_types(gapplicable, (Int,))) === Val{false}
Base.delete_method(which(fapplicable, ()))
@test only(Base.return_types(gapplicable, ())) === Val{false}
@test only(Base.return_types(gapplicable, (Int,))) === Val{false}
fapplicable(; x) = x
@test only(Base.return_types(gapplicable, ())) === Val{true}
@test only(Base.return_types(gapplicable, (Int,))) === Val{true}
@test only(Base.return_types(()) do; applicable(); end) === Union{}
@test only(Base.return_types((Any,)) do x; Val(applicable(x...)); end) == Val
# an argument type that no object has forms no signature
@test only(Base.return_types((Some{Union{}},)) do x; applicable(sin, x); end) === Union{}
@test only(Base.return_types((Tuple{Vararg{Int}},)) do x; Val(applicable(+, 1, 2, x...)); end) == Val # could be improved to Val{true}
@test only(Base.return_types((Tuple{Vararg{Int}},)) do x; Val(applicable(+, 1, 2, 3, x...)); end) === Val{true}
@test only(Base.return_types((Int,)) do x; Val(applicable(+, 1, x)); end) === Val{true}
@test only(Base.return_types((Union{Int32,Int64},)) do x; Val(applicable(+, 1, x)); end) === Val{true}
@test only(Base.return_types((String,)) do x; Val(applicable(+, 1, x)); end) === Val{false}
fapplicable(::Int, ::Integer) = 2
fapplicable(::Integer, ::Int32) = 3
@test only(Base.return_types((Int32,)) do x; Val(applicable(fapplicable, 1, x)); end) === Val{false}
@test only(Base.return_types((Int64,)) do x; Val(applicable(fapplicable, 1, x)); end) === Val{true}
@test only(Base.return_types((Tuple{Vararg{Int}},)) do x; Val(applicable(tuple, x...)); end) === Val{true}
@test only(Base.return_types((Tuple{Vararg{Int}},)) do x; Val(applicable(sin, 1, x...)); end) == Val
@test only(Base.return_types((Tuple{Vararg{Int}},)) do x; Val(applicable(sin, 1, 2, x...)); end) === Val{false}
# If the answer isn't known, there is no edge, so it must not be evaluated at compile time
struct HiddenCall; f; args::Tuple; end
hidden_fapplicable() = 0
hidden_gapplicable(c) = applicable(c.f, 1), applicable(c.args...)
hidden_happlicable() = hidden_gapplicable(HiddenCall(hidden_fapplicable, (hidden_fapplicable, 1)))
@test hidden_happlicable() === (false, false)
hidden_fapplicable(x::Int) = x
@test hidden_happlicable() === (true, true)
Base.delete_method(which(hidden_fapplicable, (Int,)))
@test hidden_happlicable() === (false, false)

function fhasmethod end
ghasmethod() = Val(hasmethod(fhasmethod, Tuple{}))
@test only(Base.return_types(ghasmethod, ())) === Val{false}
fhasmethod() = 1
@test only(Base.return_types(ghasmethod, ())) === Val{true}
Base.delete_method(which(fhasmethod, ()))
@test only(Base.return_types(ghasmethod, ())) === Val{false}
@test only(Base.return_types(()) do; Core._hasmethod(); end) === Any
@test only(Base.return_types(()) do; Core._hasmethod(+, Tuple, 1); end) === Any
@test only(Base.return_types(()) do; Core._hasmethod(+, 1); end) === Bool
@test only(Base.return_types(()) do; Core._hasmethod(+, Tuple{1}); end) === Bool
@test only(Base.return_types((Any,)) do x; Val(hasmethod(x...)); end) == Val
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Int})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Int, Vararg{Int}})); end) === Val{false}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Int, Int, Vararg{Int}})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Int})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Union{Int32,Int64}})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Union{Int,String}})); end) === Val{false}
@test only(Base.return_types(()) do; Val(hasmethod(+, Tuple{Int, Any})); end) === Val{false}
@test only(Base.return_types() do; Val(hasmethod(+, Tuple{Int, String})); end) === Val{false}
fhasmethod(::Int, ::Integer) = 2
fhasmethod(::Integer, ::Int32) = 3
@test only(Base.return_types(()) do; Val(hasmethod(fhasmethod, Tuple{Int, Int32})); end) === Val{false}
@test only(Base.return_types(()) do; Val(hasmethod(fhasmethod, Tuple{Int, Int64})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(tuple, Tuple{Vararg{Int}})); end) === Val{true}
@test only(Base.return_types(()) do; Val(hasmethod(sin, Tuple{Int, Vararg{Int}})); end) == Val{false}
@test only(Base.return_types(()) do; Val(hasmethod(sin, Tuple{Int, Int, Vararg{Int}})); end) === Val{false}

# interprocedural call inference from irinterp
@noinline Base.@assume_effects :total issue48679_unknown_any(x) = Base.inferencebarrier(x)

@noinline _issue48679(y::Union{Nothing,T}) where {T} = T::Type
Base.@constprop :aggressive function issue48679(x, b)
    if b
        x = issue48679_unknown_any(x)
    end
    return _issue48679(x)
end
@test Base.return_types((Float64,)) do x
    issue48679(x, false)
end |> only == Core.TypeEgal{Float64}

Base.@constprop :aggressive @noinline _issue48679_const(b, y::Union{Nothing,T}) where {T} = b ? nothing : T::Type
Base.@constprop :aggressive function issue48679_const(x, b)
    if b
        x = issue48679_unknown_any(x)
    end
    return _issue48679_const(b, x)
end
@test Base.return_types((Float64,)) do x
    issue48679_const(x, false)
end |> only == Core.TypeEgal{Float64}

# `invoke` call in irinterp
@noinline _irinterp_invoke(x::Any) = :any
@noinline _irinterp_invoke(x::T) where T = T
Base.@constprop :aggressive Base.@assume_effects :foldable function irinterp_invoke(x::T, b) where T
    return @invoke _irinterp_invoke(x::(b ? T : Any))
end
@test Base.return_types((Int,)) do x
    irinterp_invoke(x, true)
end |> only == Core.TypeEgal{Int}

# recursion detection for semi-concrete interpretation
# avoid direct infinite loop via `concrete_eval_invoke`
Base.@assume_effects :foldable function recur_irinterp1(x, y)
    if rand(Bool)
        return x, y
    end
    return recur_irinterp1(x+1, y)
end
@test Base.return_types((Symbol,)) do y
    recur_irinterp1(0, y)
end |> only === Tuple{Int,Symbol}
@test last(recur_irinterp1(0, :y)) === :y
# avoid indirect infinite loop via `concrete_eval_invoke`
Base.@assume_effects :foldable function recur_irinterp2(x, y)
    if rand(Bool)
        return x, y
    end
    return _recur_irinterp2(x+1, y)
end
Base.@assume_effects :foldable _recur_irinterp2(x, y) = @noinline recur_irinterp2(x, y)
@test Base.return_types((Symbol,)) do y
    recur_irinterp2(0, y)
end |> only === Tuple{Int,Symbol}
@test last(recur_irinterp2(0, :y)) === :y
# no semi-concrete interpretation if the recursion limit widened the signature
Base.@assume_effects :foldable function recur_irinterp3(t::Tuple, acc, x)
    isempty(t) && return acc
    return recur_irinterp3(Base.tail(t), (t[1], acc), 1)
end
@test Base.infer_return_type(t -> recur_irinterp3(t, (), 1), (Tuple{Int,Int},)) <: Tuple{Int,Any}
@test recur_irinterp3((1, 2), (), 1) === (2, (1, ()))

# irinterp must terminate if a type in a loop can always be refined one level deeper (`x`), or if
# constants depend on each other (`n`), but it must not stop before other refinements got
# everywhere: `r` is refined for each of `c`, `b` and `a`
Base.@assume_effects :foldable function irinterp_cycle(k, y)
    x = nothing
    n = 1
    a = b = c = 0
    r = ((a, b, c),)
    for i in 1:y
        x = (x, k)
        n = (1, (n,))[k]
        r = ((a, b, c),)
        a = Core.ifelse(i > 1, b, 0)
        b = Core.ifelse(i > 1, c, 0)
        c = (i, :a)[k]
    end
    return x, n, r
end
@test Base.infer_return_type(y -> irinterp_cycle(1, y)[3], (Int,)) === Tuple{NTuple{3,Int}}

# irinterp must refine `PhiNode`s that lose an edge, also after a loop. If that makes `k` a constant,
# there are constants that depend on each other (`n`) again.
Base.@assume_effects :foldable function irinterp_phi_after_loop(flag, y)
    while y > 10
        y -= 1
    end
    k = flag ? 1 : 2
    x = flag ? 1 : "a"
    n = 1
    for i in 1:y
        n = (1, (n,))[k]
    end
    z = x isa Int ? 1.0 : :b
    return x, n, z
end
@test Base.infer_return_type(y -> irinterp_phi_after_loop(true, y), (Int,)) === Tuple{Int,Int,Float64}
@test (y -> irinterp_phi_after_loop(true, y))(4) === (1, 1, 1.0)
# So it finds more branches that are never taken, and has to remove their edges to other `PhiNode`s (`y`)
Base.@assume_effects :foldable function irinterp_branch_after_loop1(flag, n, c, d)
    m = n
    while m > 10
        m -= 1
    end
    a = flag ? 1 : 2
    y = d
    s = 0
    for i in 1:n
        a == 2 && continue
        s += y
        y = c
    end
    return s
end
@test ((n, c, d) -> irinterp_branch_after_loop1(true, n, c, d))(3, 5, 7) == 17
Base.@assume_effects :foldable function irinterp_branch_after_loop2(flag, n, c, d)
    m = n
    while m > 10
        m -= 1
    end
    k = k0 = flag ? 1 : 2
    s = 0
    for i in 1:n
        x = k0
        y = c
        if k == 1
            x = 1
            y = d
        end
        s += y
        k = x
    end
    return s
end
Base.@constprop :aggressive @inline function irinterp_branch_after_loop2(n, verbose)
    verbose && println(n)
    return irinterp_branch_after_loop2(true, n, 10, 100)
end
@test map(n -> 2irinterp_branch_after_loop2(n, false), [3]) == [600]
# The same with `try` blocks that are never entered, or that store a value which becomes a constant
Base.@assume_effects :terminates_locally @inline function irinterp_try_after_loop(flag, y)
    while y > 2
        y -= 1
    end
    a = flag ? 41 : 2
    if a == 2
        try
            return div(y, y)
        catch
            return -1
        end
    end
    v = 0
    try
        v = a
        div(1, y)
    catch
    end
    return v
end
@test map(y -> irinterp_try_after_loop(true, y), [0, 1]) == [41, 41]

# test Conditional Union splitting of info derived from fieldtype (e.g. in abstract setproperty! handling)
@test only(Base.return_types((Int, Pair{Int,Nothing}, Symbol)) do a, x, s
    T = fieldtype(typeof(x), s)
    if a isa T
        throw(a)
    else
        return T
    end
end) == Core.TypeEgal{Nothing}

# Test that Base._return_type inference works for the 1-arg version
@test Base.return_types() do
    Base._return_type(Tuple{typeof(+), Int, Int})
end |> only == Core.TypeEgal{Int}

# Test that NamedTuple abstract iteration works for PartialStruct/Const
function nt_splat_const()
    nt = (; x=1, y=2)
    Val{tuple(nt...)[2]}()
end
@test @inferred(nt_splat_const()) == Val{2}()

function nt_splat_partial(x::Int)
    nt = (; x, y=2)
    Val{tuple(nt...)[2]}()
end
@test @inferred(nt_splat_partial(42)) == Val{2}()

# `div(x, 0)` always throws, so irinterp deletes the loop's back edge. The φ-node of `n` must lose its
# value for this edge, although the φ-node of `x` before it is already replaced by the constant 3.
Base.@assume_effects :foldable function irinterp_loop_throws(x, n, d)
    while n < 100
        n += div(x, d)
        x = 3
    end
    return n
end
irinterp_loop_throws(n, verbose) = (verbose && println(n); irinterp_loop_throws(3, n, 0))
@test map(n -> 2irinterp_loop_throws(n, false), [200]) == [400]

# Test that irinterp refines based on discovered errors
Base.@assume_effects :foldable Base.@constprop :aggressive function kill_error_edge(b1, b2, xs, x)
    y = b1 ? "julia" : xs[]
    if b2
        a = length(y)
    else
        a = sin(y)
    end
    a + x
end

Base.@assume_effects :foldable Base.@constprop :aggressive function kill_error_edge(b1, b2, xs, ys, x)
    y = b1 ? xs[] : ys[]
    if b2
        a = length(y)
    else
        a = sin(y)
    end
    a + x
end

let src = code_typed1((Bool,Base.RefValue{Any},Int,)) do b2, xs, x
        kill_error_edge(true, b2, xs, x)
    end
    @test count(@nospecialize(x)->isa(x, Core.PhiNode), src.code) == 0
end

let src = code_typed1((Bool,Base.RefValue{String}, Base.RefValue{Any},Int,)) do b2, xs, ys, x
        kill_error_edge(true, b2, xs, ys, x)
    end
    @test count(@nospecialize(x)->isa(x, Core.PhiNode), src.code) == 0
end

# Test that irinterp ignores a `return` that turns out to be dead after a loop, also if it is
# in a `catch` block
Base.@assume_effects :terminates_locally @inline function irinterp_dead_return(y::Int, check::Bool)
    while y > 100
        y -= 100
    end
    if check
        try
            return y > 10 ? throw(DomainError(y)) : y
        catch
            return nothing
        end
    end
    return "unchecked"
end
let checked = y -> irinterp_dead_return(y, true),
    unchecked = y -> irinterp_dead_return(y, false)
    @test Base.infer_return_type(checked, (Int,)) === Union{Int,Nothing}
    @test Base.infer_return_type(unchecked, (Int,)) === String
    @test map(checked, [101, 111]) == [1, nothing]
    @test map(unchecked, [101, 111]) == ["unchecked", "unchecked"]
end

struct Issue49785{S, T<:S} end
struct ApplyTypeLowerBound{S, T>:S} end
let 𝕃 = Compiler.SimpleInferenceLattice.instance
    argtypes = Any[Compiler.Const(Issue49785),
        Union{Type{String},Type{Int}},
        Union{Type{String},Type{Int}}]
    rt = Type{Issue49785{<:Any, Int}}
    # the following should not throw
    @test !Compiler.apply_type_nothrow(𝕃, argtypes, rt)
    @test code_typed() do
        S = Union{Type{String},Type{Int}}[Int][1]
        map(T -> Issue49785{S,T}, (a = S,))
    end isa Vector
    @test !Base.infer_effects((S, T) -> ApplyTypeLowerBound{S,T}, (Type, Type{Int})).nothrow
end

# `apply_type` checks a parameter not only against the bounds of the type variable, but also
# wherever the variable occurs, so `apply_type_nothrow` must not claim nothrow for these
struct ApplyTypeNothrowInt{T<:Integer} end
abstract type ApplyTypeNothrowAbsInt{T<:Integer} end
struct ApplyTypeNothrowSup{T} <: ApplyTypeNothrowAbsInt{T} end
struct ApplyTypeNothrowDep{S, T<:S} end
const ApplyTypeNothrowAlias{X} = ApplyTypeNothrowInt{X}
const ApplyTypeNothrowMaybe{T} = Union{T, Nothing}
const ApplyTypeNothrowNT{N, Y} = Tuple{NamedTuple{N, Tuple{Int}}, Y}
const ApplyTypeNothrowVa{X, N} = Tuple{X, Vararg{Union{}, N}}
const ApplyTypeNothrowEqual{A, B} = Ref{Vector{Tuple{S}} where Union{A,B}<:S<:Union{A,B}}
const ApplyTypeNothrowBound{X, Z<:X} = Rational{Z}
const ApplyTypeNothrowNames{X} = NamedTuple{Vector{X}, Tuple{Int}}
const ApplyTypeNothrowUpper{N, A} = Tuple{Tuple{S, Vararg{Vector{S}, N}} where S<:A}
const ApplyTypeNothrowNested = foldl((t, _) -> Vector{t}, 1:20; init=T) where T
abstract type ApplyTypeNothrowAbsTree{T} end
struct ApplyTypeNothrowTree{T} <: ApplyTypeNothrowAbsTree{ApplyTypeNothrowTree{T}} end
applytypenothrow_try(T) = try ApplyTypeNothrowAlias{T} catch; :caught end
applytypenothrow_kw(; a) = a
applytypenothrow_kwcall(x) = applytypenothrow_kw(; a=x)
applytypenothrow_typeofslot(x) = (T = typeof((x,)); NamedTuple{(:a,), T}; x)
@testset "apply_type_nothrow beyond the bounds of the type variable" begin
    for (f, argtype) in Any[
            (n -> NTuple{n}, Int),
            (T -> NTuple{2,T}, Type{<:Integer}),
            (x -> ApplyTypeNothrowMaybe{x}, Int),
            (x -> Union{x}, Any),
            (T -> ApplyTypeNothrowAlias{T}, DataType),
            (T -> ApplyTypeNothrowSup{T}, DataType),
            (x -> ApplyTypeNothrowDep{x}, Int),
            (k -> GenericMemory{k,Int,Core.CPU}, Int),
            (a -> GenericMemory{:not_atomic,Int,a}, Int),
            (T -> NamedTuple{(:a,:b),T}, Type{<:Tuple{Union{Int,String},Int}}),
            (Y -> ApplyTypeNothrowNT{(:a,:b),Y}, DataType),
            (X -> ApplyTypeNothrowNames{X}, Type),
            (X -> ApplyTypeNothrowVa{X,1}, DataType),
            (T -> ApplyTypeNothrowEqual{T,T}, Type),
            (A -> ApplyTypeNothrowUpper{0,A}, Type),
            # a `Const` result of union splitting, where another split throws
            (c -> ApplyTypeNothrowInt{c ? Int : String}, Bool),
            (c -> NamedTuple{(:a,), c ? Tuple{Int} : Tuple{Int,Int}}, Bool),
            (T -> Tuple{Vararg{Int, Union{T, Nothing}}}, DataType)]
        @test !Compiler.is_nothrow(Base.infer_effects(f, (argtype,)))
    end
    @test !Compiler.is_nothrow(Base.infer_effects((X, Z) -> ApplyTypeNothrowBound{X,Z}, (Type, Type)))
    @test_throws TypeError (c -> ApplyTypeNothrowInt{c ? Int : String})(Base.inferencebarrier(false))
    @test Compiler.is_nothrow(Base.infer_effects(c -> ApplyTypeNothrowInt{c ? Int : Int8}, (Bool,)))
    # an `apply_type` call that always throws must keep its exception handler
    @test Base.inferencebarrier(applytypenothrow_try)(String) === :caught
    @test Base.infer_return_type(() -> try UnitRange{Any} catch; :caught end) === Symbol
    let ir = first(only(Base.code_ircode(() -> UnitRange{Any})))
        i = findfirst(iscall((ir, Core.apply_type)), ir.stmts.stmt)
        @test !Compiler.has_flag(ir.stmts.flag[i], Compiler.IR_FLAG_NOTHROW)
    end
    # but the result of `typeof`, as in the `NamedTuple` constructor, is a concrete type
    @test fully_eliminated(applytypenothrow_kwcall, (Any,); retval=Core.Argument(2))
    @test fully_eliminated(applytypenothrow_typeofslot, (Any,); retval=Core.Argument(2))
    @test Compiler.is_nothrow(Base.infer_effects(x -> GenericMemory{:not_atomic,eltype(x),Core.CPU}, (Vector{<:Real},)))
    @test Compiler.is_nothrow(Base.infer_effects(T -> NTuple{3,T}, (DataType,)))
    @test Compiler.is_nothrow(Base.infer_effects(T -> ApplyTypeNothrowTree{T}, (DataType,)))
    @test Compiler.is_nothrow(Base.infer_effects(T -> ApplyTypeNothrowNested{T}, (DataType,)))
end

# `getindex(::SimpleVector, ::Int)` should be concrete-evaluated
@eval Base.return_types() do
    $(Core.svec(1,Int,nothing))[2]
end |> only == Type{Int}
# https://github.com/JuliaLang/julia/issues/50544
struct Issue50544{T<:Tuple}
    t::T
end
Base.@propagate_inbounds f_issue50544(x, i, ii...) = f_issue50544(f_issue50544(x, i), ii...)
Base.@propagate_inbounds f_issue50544(::Type{Issue50544{T}}, i) where T = T.parameters[i]
g_issue50544(T...) = Issue50544{Tuple{T...}}
h_issue50544(x::T) where T = g_issue50544(f_issue50544(T, 1), f_issue50544(T, 2, 1))
let x = Issue50544((1, Issue50544((2.0, 'x'))))
    @test only(Base.return_types(h_issue50544, (typeof(x),))) == Core.TypeEgal{Issue50544{Tuple{Int,Float64}}}
end

# refine const-prop'ed `PartialStruct` with declared method signature type
Base.@constprop :aggressive function refine_partial_struct1((a, b)::Tuple{String,Int})
    if iszero(b)
        println("b=0") # to prevent semi-concrete eval
        return nothing
    else
        return a
    end
end
@test Base.return_types() do s::AbstractString
    refine_partial_struct1((s, 42))
end |> only === String

function refine_partial_struct2(xs::Union{Int,String,Symbol}...)
    first(xs) isa Int && iszero(first(xs)) && return nothing
    for x in xs[2:end]
        if x isa String
            continue
        else
            return nothing
        end
    end
    return string(length(xs))
end
@test Base.return_types() do s::AbstractString
    refine_partial_struct2(42, s)
end |> only === String
# JET.test_call(s::AbstractString->Base._string(s, 'c'))

# issue #45759 #46557
g45759(x::Tuple{Any,Vararg}) = x[1] + _g45759(x[2:end])
g45759(x::Tuple{}) = 0
_g45759(x) = g45759(x)
@test only(Base.return_types(g45759, Tuple{Tuple{Int,Int,Int,Int,Int,Int,Int}})) == Int

h45759(x::Tuple{Any,Vararg}; kwargs...) = x[1] + h45759(x[2:end]; kwargs...)
h45759(x::Tuple{}; kwargs...) = 0
@test only(Base.return_types(h45759, Tuple{Tuple{Int,Int,Int,Int,Int,Int,Int}})) == Int

# issue #50709
@test Base.code_typed_by_type(Tuple{Type{Vector{S}} where {T, S<:AbstractVector{T}}, UndefInitializer, Int})[1][2] == Vector{<:AbstractVector{T}} where T

@test only(Base.return_types((typeof([[[1]]]),)) do x
    sum(x) do v
        sum(length, v)
    end
end) == Int

struct FunctionSum{Tf}
    functions::Tf
end
(F::FunctionSum)(x) = sum(f -> f(x), F.functions)
F = FunctionSum((x -> sqrt(x), FunctionSum((x -> x^2, x -> x^3))))
@test @inferred(F(1.)) === 3.0

f31485(arr::AbstractArray{T, 0}) where {T} = arr
indirect31485(arr) = f31485(arr)
f31485(arr::AbstractArray{T, N}) where {T, N} = indirect31485(view(arr, 1, ntuple(i -> :, Val(N-1))...))
@test @inferred(f31485(zeros(3,3,3,3,3),)) == fill(0.0)

props_walk_names(x::NamedTuple) = x
props_walk_names(x::String) = (;)
walk_names(x) = map(walk_names, props_walk_names(x))
@test only(Base.return_types(walk_names, (@NamedTuple{d::String},))) === @NamedTuple{d::@NamedTuple{}}

# override const-prop' return type with the concrete-eval result
# if concrete-eval returns non-inlineable constant
Base.@assume_effects :foldable function continue_const_prop(i, j)
    chars = map(Char, i:j)
    String(chars)
end
@test Base.return_types() do
    Val(length(continue_const_prop(1, 5)))
end |> only === Val{5}
@test fully_eliminated() do
    length(continue_const_prop(1, 5))
end

# issue #51090
@noinline function bar51090(b)
    b == 0 && return
    r = foo51090(b - 1)
    Base.donotdelete(b)
    return r
end
foo51090(b) = return bar51090(b)
@test !fully_eliminated(foo51090, (Int,))

Base.@assume_effects :terminates_globally @noinline function bar51090_terminates(b)
    b == 0 && return
    r = foo51090_terminates(b - 1)
    Base.donotdelete(b)
    return r
end
foo51090_terminates(b) = return bar51090_terminates(b)
@test !fully_eliminated(foo51090_terminates, (Int,))

# exploit throwness from concrete eval for intrinsics
@test Base.return_types() do
    Base.or_int(true, 1)
end |> only === Union{}

# [add|or]_int tfuncs
@test Base.return_types((Bool,)) do b
    Val(Core.Intrinsics.and_int(b, false))
end |> only == Val{false}
@test Base.return_types((Bool,)) do b
    Val(Core.Intrinsics.or_int(true, b))
end |> only == Val{true}

# https://github.com/JuliaLang/julia/issues/51310
@test code_typed() do
    b = UnionAll(TypeVar(:c), d...)
end |> only |> first isa Core.CodeInfo

abstract_call_unionall_vararg(some::Some{Any}) = UnionAll(some.value...)
@test only(Base.return_types(abstract_call_unionall_vararg)) !== Union{}
let TV = TypeVar(:T)
    t = Vector{TV}
    some = Some{Any}((TV, t))
    @test abstract_call_unionall_vararg(some) isa UnionAll
end

# use `Vararg` type constraints
use_vararg_constraint1(args::Vararg{T,N}) where {T,N} = Val(T), Val(N)
@test only(Base.return_types(use_vararg_constraint1, Tuple{Int,Int})) == Tuple{Val{Int},Val{2}}
use_vararg_constraint2(args::Vararg{T,N}) where {T,N} = Val(T), N
@test only(Base.return_types(use_vararg_constraint2, Tuple{Vararg{Int}})) == Tuple{Val{Int},Int}
use_vararg_constraint3(args::NTuple{N,T}) where {T,N} = Val(T), Val(N)
@test only(Base.return_types(use_vararg_constraint3, Tuple{Tuple{Int,Int}})) == Tuple{Val{Int},Val{2}}
use_vararg_constraint4(args::NTuple{N,T}) where {T,N} = Val(T), N
@test only(Base.return_types(use_vararg_constraint4, Tuple{NTuple{N,Int}} where N)) == Tuple{Val{Int},Int}

# issue 51228
global whatever_unknown_value51228
f51228() = f51228(whatever_unknown_value51228)
f51228(x) = 1
f51228(::Vararg{T,T}) where {T} = "2"
@test only(Base.return_types(f51228, ())) == Int

struct A51317
    b::Tuple{1}
    A1() = new()
end
struct An51317
    a::Int
    b::Tuple{1}
    An51317() = new()
end
@test only(Base.return_types((x,f) -> getfield(x, f), (A51317, Symbol))) === Union{}
@test only(Base.return_types((x,f) -> getfield(x, f), (An51317, Symbol))) === Int
@test only(Base.return_types(x -> getfield(x, :b), (A51317,))) === Union{}
@test only(Base.return_types(x -> getfield(x, :b), (An51317,))) === Union{}

# Don't visit the catch block for empty try/catch
function completely_dead_try_catch()
    try
    catch
        return 2.0
    end
    return 1
end
@test Base.return_types(completely_dead_try_catch) |> only === Int
@test fully_eliminated(completely_dead_try_catch)

function nothrow_try_catch()
    try
        1+1
    catch
        return 2.0
    end
    return 1
end
@test Base.return_types(nothrow_try_catch) |> only === Int
@test fully_eliminated(nothrow_try_catch)

may_error(b) = Base.inferencebarrier(b) && error()
function phic_type1()
    a = 1
    try
        may_error(false)
        a = 1.0
    catch
        return a
    end
    return 2
end
@test Base.return_types(phic_type1) |> only === Int
@test phic_type1() === 2

function phic_type2()
    a = 1
    try
        may_error(false)
        a = 1.0
        may_error(false)
    catch
        return a
    end
    return 2
end
@test Base.return_types(phic_type2) |> only === Union{Int, Float64}
@test phic_type2() === 2

function phic_type3()
    a = 1
    try
        may_error(false)
        a = 1.0
        may_error(false)
        if Base.inferencebarrier(false)
            a = Ref(1)
        elseif Base.inferencebarrier(false)
            a = nothing
        end
    catch
        return a
    end
    return 2
end
@test Base.return_types(phic_type3) |> only === Union{Int, Float64}
@test phic_type3() === 2

# Issue #51852
function phic_type4()
    a = (;progress = "a")
    try
        may_error(false)
        let b = Base.inferencebarrier(true) ? (;progress = 1.0) : a
            a = b
        end
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type4) |> only === Union{@NamedTuple{progress::Float64}, @NamedTuple{progress::String}}
@test phic_type4() === (;progress = 1.0)

function phic_type5()
    a = (;progress = "a")
    try
        vals = (a, (progress=1.0,))
        may_error(false)
        a = vals[Base.inferencebarrier(false) ? 1 : 2]
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type5) |> only === Union{@NamedTuple{progress::Float64}, @NamedTuple{progress::String}}
@test phic_type5() === (;progress = 1.0)

function phic_type6()
    a = Base.inferencebarrier(true) ? (;progress = "a") : (;progress = Ref{Any}(0))
    try
        may_error(false)
        let b = Base.inferencebarrier(true) ? (;progress = 1.0) : a
            a = b
        end
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type6) |> only === Union{@NamedTuple{progress::Float64}, @NamedTuple{progress::Base.RefValue{Any}}, @NamedTuple{progress::String}}
@test phic_type6() === (;progress = 1.0)

function phic_type7()
    a = Base.inferencebarrier(true) ? (;progress = "a") : (;progress = Ref{Any}(0))
    try
        vals = (a, (progress=1.0,))
        may_error(false)
        a = vals[Base.inferencebarrier(false) ? 1 : 2]
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type7) |> only === Union{@NamedTuple{progress::Float64}, @NamedTuple{progress::Base.RefValue{Any}}, @NamedTuple{progress::String}}
@test phic_type7() === (;progress = 1.0)

function phic_type8()
    local a
    try
        may_error(true)
        a = Base.inferencebarrier(1)
    catch
    end

    try
        a = 2
        may_error(true)
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type8) |> only === Int
@test phic_type8() === 2

function phic_type9()
    local a
    try
        may_error(false)
        a = Base.inferencebarrier(false) ? 1 : nothing
    catch
    end

    try
        a = 2
        may_error(true)
    catch
    end
    GC.gc()
    return a
end
@test Base.return_types(phic_type9) |> only === Int
@test phic_type9() === 2

function phic_type10()
    local a
    try
        may_error(false)
        a = Base.inferencebarrier(true) ? missing : nothing
    catch
    end

    try
        Base.inferencebarrier(true) && (a = 2)
        may_error(true)
    catch
    end
    GC.gc()
    return a::Int
end
@test Base.return_types(phic_type10) |> only === Int
@test phic_type10() === 2

undef_trycatch() = try (a_undef_trycatch = a_undef_trycatch, b = 2); return 1 catch end
# `global a_undef_trycatch` could be defined dynamically, so both paths must be allowed
@test Base.return_types(undef_trycatch) |> only === Union{Nothing, Int}
@test undef_trycatch() === nothing

# Test that `exit` returns `Union{}` (issue #51856)
function test_exit_bottom(s)
    n = tryparse(Int, s)
    isnothing(n) && exit()
    n
end
@test only(Base.return_types(test_exit_bottom, Tuple{String})) == Int

function foo_typed_throw_error()
    try
        error()
    catch e
        if isa(e, ErrorException)
            return 1.0
        end
    end
    return 1
end
@test Base.return_types(foo_typed_throw_error) |> only === Float64

will_throw_no_method(x::Int) = 1
function foo_typed_throw_metherr()
    try
        will_throw_no_method(1.0)
    catch e
        if isa(e, MethodError)
            return 1.0
        end
    end
    return 1
end
@test Base.return_types(foo_typed_throw_metherr) |> only === Float64

# refine `exct` when `:nothrow` is proven
Base.@assume_effects :nothrow function sin_nothrow(x::Float64)
    x == Inf && return zero(x)
    return sin(x)
end
@test Base.infer_exception_type(sin_nothrow, (Float64,)) == Union{}
@test Base.return_types((Float64,)) do x
    try
        return sin_nothrow(x)
    catch err
        return err
    end
end |> only === Float64
# for semi-concrete interpretation result too
Base.@constprop :aggressive function sin_maythrow(x::Float64, maythrow::Bool)
    if maythrow
        return sin(x)
    else
        return @noinline sin_nothrow(x)
    end
end
@test Base.return_types((Float64,)) do x
    try
        return sin_maythrow(x, false)
    catch err
        return err
    end
end |> only === Float64

# If a recursive call is found to throw only after something else has made the exception type of
# the handler `Any`, the handler still has to see what the variables hold at the call
function recursive_throw_in_try(n::Int)
    b = "x"
    try
        b = n > 0 ? recursive_throw_in_try(n - 1) : 1
        Base.inferencebarrier(identity)(n)
    catch
        throw(b)
    end
    error("end")
end
@test try; recursive_throw_in_try(1); catch err; err; end == "x"
# The same if the call is found to throw while it still waits for its other target `(::Int, ::String, ...)`
struct ThrowInTryArg; x::Union{Int,String}; first::Bool; end
@noinline throw_in_try_callee(n::Int, ::Int, s) = (n > 0 && pending_throw_in_try(n - 1, s); 1)
@noinline throw_in_try_callee(n::Int, ::String, s) = 1
function pending_throw_in_try(n::Int, s::ThrowInTryArg)
    getfield(s, :first) && throw_in_try_callee(n, 1, s)
    n === 0 && throw("zero")
    b = 2
    try
        Core.compilerbarrier(:type, identity)(n)
        b = "x"
        throw_in_try_callee(n, getfield(s, :x), s)
        b = 3
    catch
        return b
    end
    return 0
end
@test pending_throw_in_try(1, ThrowInTryArg(1, false)) == "x"

# exception type from GotoIfNot
@test Base.infer_exception_type(c::Bool -> c ? 1 : 2) == Union{}
@test Base.infer_exception_type(c::Missing -> c ? 1 : 2) == TypeError
@test Base.infer_exception_type(c::Any -> c ? 1 : 2) == TypeError

# exception type inference for `:new`
@eval struct NewExctInference
    a::Int
    NewExctInference(a) = $(Expr(:new, :NewExctInference, :a))
end
@test Base.infer_exception_type(NewExctInference, (Float64,)) == TypeError

# `:new` throws `ErrorException` when it is given fewer arguments than the fields that are
# always initialized or more arguments than fields, before it checks their types
struct NewArgCount
    x::Int
    y::Int
end
@eval new_too_few_args() = $(Expr(:new, NewArgCount, 1))
@eval new_too_few_args_badarg() = $(Expr(:new, NewArgCount, 1.0))
@eval new_too_many_args() = $(Expr(:new, NewArgCount, 1, 2, 3))
@test Base.infer_return_type(new_too_few_args, ()) === Union{}
@test !Compiler.is_nothrow(Base.infer_effects(new_too_few_args, ()))
@test Base.infer_exception_type(new_too_few_args_badarg, ()) == ErrorException
@test Base.infer_return_type(new_too_many_args, ()) === Union{}
@test Base.infer_exception_type(new_too_many_args, ()) == ErrorException
mutable struct NewArgCountPartial
    x::Int
    y::Any
    NewArgCountPartial(x) = new(x)
end
@eval new_min_args() = $(Expr(:new, NewArgCountPartial, 1))
@eval new_below_min_args() = $(Expr(:new, NewArgCountPartial))
@test Base.infer_return_type(new_min_args, ()) === NewArgCountPartial
@test Compiler.is_nothrow(Base.infer_effects(new_min_args, ()))
@test Base.infer_return_type(new_below_min_args, ()) === Union{}
@test Base.infer_exception_type(new_below_min_args, ()) == ErrorException
# with an inexact type, `:new` may also throw a `TypeError` for the type itself
@eval new_too_few_args_inexact(T) = $(Expr(:new, :T, 1))
@test Base.infer_return_type(new_too_few_args_inexact, (Type{<:NewArgCount},)) === Union{}
@test Base.infer_exception_type(new_too_few_args_inexact, (Type{<:NewArgCount},)) ==
    Union{ErrorException,TypeError}

# `:new` throws a `TypeError` for a type with free type variables
struct NewTypeVarParameter{T}
    x::T
    NewTypeVarParameter(x) = (T = TypeVar(:T); new{T}(x))
end
@test !Compiler.is_nothrow(Base.infer_effects(NewTypeVarParameter, (Int,)))
@test_throws TypeError NewTypeVarParameter(1)
struct NewFreeTypeVars{S,T}
    x::S
    y::T
end
@eval new_free_typevars() = $(Expr(:new, NewFreeTypeVars.body.body, 1, 2))
@eval new_free_typevars_unionall() = $(Expr(:new, NewFreeTypeVars.body, 1, 2))
@eval new_free_typevars_getfield() = $(Expr(:new, NewFreeTypeVars.body.body, 1, 2)).x
@eval new_free_typevars_hiddenfields() = $(Expr(:new, Memory.body))
for f in (new_free_typevars, new_free_typevars_unionall, new_free_typevars_getfield,
          new_free_typevars_hiddenfields)
    @test Base.infer_return_type(f, ()) === Union{}
    @test Base.infer_exception_type(f, ()) == TypeError
    @test !Compiler.is_nothrow(Base.infer_effects(f, ()))
    @test_throws TypeError f()
end
# a value that is only known to be `==` to such a type may be a type that `:new` accepts
let T = NewFreeTypeVars.body.body
    @eval new_free_typevars_inexact(T) = $(Expr(:new, :(T::$(Type{T})), 1, 2))
    @test Base.infer_return_type(new_free_typevars_inexact, (Any,)) !== Union{}
    @test_throws TypeError new_free_typevars_inexact(T)
end
let T = NewFreeTypeVars{Int,Type{Union{Vector{TypeVar(:T)},Vector}}}
    @eval new_free_typevars_equal(T) = $(Expr(:new, :(T::$(Type{T})), 1, Vector))
    @test NewFreeTypeVars{Int,Type{Vector}} == T
    @test new_free_typevars_equal(NewFreeTypeVars{Int,Type{Vector}}) ===
        NewFreeTypeVars{Int,Type{Vector}}(1, Vector)
end

# exception types of atomic intrinsics (#63357)
function atomic_load_invalid_order(p::Ptr{Int})
    try
        unsafe_load(p, :release)
        return false
    catch e
        return e isa ConcurrencyViolationError
    end
end
function atomic_fence_invalid_order()
    try
        Core.Intrinsics.atomic_fence(:unordered, :system)
        return nothing
    catch e
        return e
    end
end
@testset "exception types of atomic intrinsics" begin
    buf = Int[0]
    @test GC.@preserve buf atomic_load_invalid_order(pointer(buf))
    @test Base.infer_return_type(atomic_fence_invalid_order, ()) >: ConcurrencyViolationError
    @test atomic_fence_invalid_order() isa ConcurrencyViolationError

    # the inferred exception type must cover what is thrown at run time, and only widen
    # to `Any` when the call involves arbitrary code
    # (`ReadOnlyMemoryError` is tested below)
    U = Union{ConcurrencyViolationError, TypeError, ErrorException, ReadOnlyMemoryError}
    for (f, E, maxexct) in Any[
            (p -> unsafe_load(p, :release), ConcurrencyViolationError, U),
            (p -> unsafe_load(p, Base.inferencebarrier(:release)::Symbol), ConcurrencyViolationError, Any),
            (p -> unsafe_store!(p, 1, :acquire), ConcurrencyViolationError, U),
            (p -> unsafe_swap!(p, 1, :unordered), ConcurrencyViolationError, U),
            (p -> unsafe_modify!(p, +, 1, :unordered), ConcurrencyViolationError, Any),
            (p -> unsafe_replace!(p, 0, 1, :sequentially_consistent, :release), ConcurrencyViolationError, U),
            (p -> unsafe_replace!(p, 0, 1, :monotonic, :acquire), ConcurrencyViolationError, U),
            (p -> Core.Intrinsics.atomic_fence(:unordered, :system), ConcurrencyViolationError, U),
            (p -> Core.Intrinsics.atomic_fence(:acquire, :invalid), ErrorException, U),
            (p -> Core.Intrinsics.atomic_pointerref(p, 1), TypeError, U),
            (p -> Core.Intrinsics.atomic_pointerset(p, 1.0, :release), TypeError, U),
            (p -> unsafe_load(Ptr{NTuple{3,UInt8}}(p), :acquire), ErrorException, U)]
        exct = Base.infer_exception_type(f, (Ptr{Int},))
        @test E <: exct <: maxexct
        ex = try
            GC.@preserve buf f(pointer(buf))
            nothing
        catch e
            e
        end
        @test ex isa E
        @test ex isa exct
    end
    @test Compiler.builtin_exct(Compiler.SimpleInferenceLattice.instance,
        Core.Intrinsics.atomic_pointermodify, Any[Ptr{Int}, typeof(+), Int, Symbol], Pair{Int,Int}) === Any
end

# A store to memory that is mapped read-only throws a `ReadOnlyMemoryError`. This does not taint
# `:nothrow`, but it is part of the exception type, so that a `catch` block can handle it.
readonly_store(p::Ptr{Int}, x::Int) = (unsafe_store!(p, x); nothing)
function catch_readonly_store(p::Ptr{Int}, x::Int, domain_error::Bool)
    v = nothing
    try
        domain_error && throw(DomainError(x))
        v = x
        readonly_store(p, x)
    catch e
        return (e, v)
    end
end
function catch_readonly_store_cycle(p::Ptr{Int}, n::Int)
    try
        n > 0 && catch_readonly_store_cycle(p, n - 1)
        n < 0 && throw(DomainError(n))
    catch e
        return e
    end
    n == 5 || return nothing
    readonly_store(p, n)
    return nothing
end
@testset "exception types of stores to read-only memory" begin
    @test Base.infer_exception_type(setindex!, (Vector{Int}, Int, Int)) == Union{BoundsError, ReadOnlyMemoryError}
    @test Base.infer_exception_type(setindex!, (Memory{Any}, Int, Int)) >: ReadOnlyMemoryError
    @test Base.infer_exception_type(getindex, (Vector{Int}, Int)) == BoundsError
    @test Base.infer_exception_type(readonly_store, (Ptr{Int}, Int)) == ReadOnlyMemoryError
    @test Compiler.is_nothrow(Base.infer_effects(readonly_store, (Ptr{Int}, Int)))
    for f in Any[
            p -> unsafe_store!(p, 1, :monotonic),
            p -> unsafe_swap!(p, 1, :monotonic),
            p -> unsafe_replace!(p, 0, 1, :monotonic),
            p -> unsafe_modify!(p, +, 1, :monotonic),
            p -> unsafe_load(p, :monotonic)] # `cmpxchg16b` for 16 bytes on some CPUs
        @test Base.infer_exception_type(f, (Ptr{Int},)) >: ReadOnlyMemoryError
    end

    # the type of the exception, and the variables that the `catch` block sees
    @test Base.infer_return_type(catch_readonly_store, (Ptr{Int}, Int, Bool)) >:
        Union{Tuple{DomainError, Nothing}, Tuple{ReadOnlyMemoryError, Int}}
    @test Base.infer_return_type(catch_readonly_store_cycle, (Ptr{Int}, Int)) ==
        Union{Nothing, DomainError, ReadOnlyMemoryError}
    # the `catch` block is kept if nothing else can throw
    @test Base.infer_return_type((Ptr{Int},)) do p
        try
            readonly_store(p, 1)
        catch e
            e
        end
    end == Union{Nothing, ReadOnlyMemoryError}

    # `invoke` of a `CodeInstance` keeps `:nothrow` as well
    precompile(readonly_store, (Ptr{Int}, Int))
    readonly_store_ci = Base.method_instance(readonly_store, (Ptr{Int}, Int)).cache
    invoke_readonly_store = @eval (p, x) -> invoke(readonly_store, $readonly_store_ci, p, x)
    @test Base.infer_exception_type(invoke_readonly_store, (Ptr{Int}, Int)) == ReadOnlyMemoryError
    @test Compiler.is_nothrow(Base.infer_effects(invoke_readonly_store, (Ptr{Int}, Int)))

    # `throw` is not `:nothrow`, no matter which exception it is
    throw_readonly(x) = x ? throw(ReadOnlyMemoryError()) : nothing
    @test Base.infer_exception_type(throw_readonly, (Bool,)) == ReadOnlyMemoryError
    @test !Compiler.is_nothrow(Base.infer_effects(throw_readonly, (Bool,)))

    # newly allocated memory and mutable objects are always writable
    @test Base.infer_exception_type((a, b) -> [a, b], (Int, Int)) == Union{}
    @test Base.infer_exception_type(setindex!, (Base.RefValue{Int}, Int)) == Union{}
end

# checked division of values with different types throws an `ErrorException`
for f in (Core.Intrinsics.checked_sdiv_int, Core.Intrinsics.checked_udiv_int,
          Core.Intrinsics.checked_srem_int, Core.Intrinsics.checked_urem_int)
    is_error = @eval (x, y) -> try
        $f(x, y)
    catch e
        e isa ErrorException
    end
    @test Base.invokelatest(is_error, 1, 0x01) === true
    @test Base.invokelatest(is_error, "a", "a") === true
    @test Base.invokelatest(is_error, 1, 0) === false
    @test Base.infer_exception_type((@eval (x, y) -> $f(x, y)), (Int, Int)) === DivideError
end

# `Core._svec_ref` throws a `BoundsError` only if the arguments have the right types
svec_ref(v, i) = Core._svec_ref(v, i)
@test Base.infer_exception_type(svec_ref, (Core.SimpleVector, Int)) === BoundsError
@test TypeError <: Base.infer_exception_type(svec_ref, (Any, Int))
@test TypeError <: Base.infer_exception_type(svec_ref, (Core.SimpleVector, Any))
@test ArgumentError <: Base.infer_exception_type((Core.SimpleVector, Vector{Int})) do v, is
    Core._svec_ref(v, is...)
end
svec_ref_error(v, i) = try; svec_ref(v, i); catch err; err isa BoundsError; end
@test svec_ref_error(Core.svec(1), 2) === true
@test svec_ref_error(1, 1) === false
@test svec_ref_error(Core.svec(1), 0x01) === false

# semi-concrete interpretation accuracy
# https://github.com/JuliaLang/julia/issues/50037
@inline countvars50037(bitflags::Int, var::Int) = bitflags >> 0
@test Base.infer_return_type() do var::Int
    Val(countvars50037(1, var))
end == Val{1}

# `T` is not diagonal in `Type{Tuple{T,T}}`, so it says nothing about the types of the elements of `x::t`
struct AssertDiagonal; x; t::Type; end
same_eltypes_asserted(::Tuple{T,T}) where T = true
same_eltypes_asserted(::Tuple) = false
int_and_float(::Tuple{Int,Float64}) = true
two_ints_and_vector(::Tuple{Int,Int,Vector{Int}}) = true
float_int_vector(::Tuple{Float64,Int,Vector{Int}}) = true
assert_diagonal(f, x, t::Type{Tuple{T,T}}) where T = f(x::t)
assert_bounded(f, x, t::Type{Tuple{S,T}}) where {T,S<:T} = f(x::t)
assert_lower_bounded(f, x, t::Type{Tuple{T,T,Vector{S}}}) where {T,S>:T} = f(x::t)
assert_chain(f, x, t::Type{Tuple{Float64,T,Vector{W}}}) where {T,V<:T,W>:V} = f(x::t)
is_int_type(::Type{Int}) = true
assert_union(f, x, t::Union{Type{Tuple{T}},Type{Type{V}}}) where {T<:Real,V>:T} = f(x::t)
const OptionalDiagonal = Type{Tuple{Tuple{T,T},Union{Nothing,Vector{S}}}} where {T,S<:Vector{T}}
assert_optional(@nospecialize(x), @nospecialize(t::OptionalDiagonal)) =
    (y = x::t; y isa Tuple{Any,Nothing} && y isa Tuple{Tuple{Int,Float64},Nothing})
isa_vararg_tuple(x, t::Type{Tuple{Vararg{T}}}) where T = x isa t
let x = AssertDiagonal((1, 2.0), Tuple{Any,Any})
    f1(x) = assert_diagonal(same_eltypes_asserted, x.x, x.t)
    @test !f1(x)
    f2(x) = assert_diagonal(int_and_float, x.x, x.t)
    @test f2(x) # was compiled as unreachable
    f3(x) = assert_bounded(same_eltypes_asserted, x.x, x.t)
    @test !f3(x)
    f4(x) = assert_lower_bounded(two_ints_and_vector, x.x, x.t)
    @test f4(AssertDiagonal((1, 1, [1]), Tuple{Int,Int,Vector{Int}}))
    f5(x) = isa_vararg_tuple(x.x::Tuple{Int,Float64}, x.t)
    @test f5(AssertDiagonal(x.x, Tuple))
    @test !f5(AssertDiagonal(x.x, Tuple{Vararg{Int}})) # not every `t` contains `x`
    f6(x) = assert_chain(float_int_vector, x.x, x.t)
    @test f6(AssertDiagonal((1.0, 1, [1]), Tuple{Float64,Int,Vector{Int}}))
    f7(x) = assert_union(is_int_type, x.x, x.t)
    @test f7(AssertDiagonal(Int, Type{Int}))
    f8(x) = assert_optional(x.x, x.t::OptionalDiagonal)
    @test f8(AssertDiagonal(((1, 2.0), nothing), Tuple{Tuple{Any,Any},Union{Nothing,Vector{Vector{Any}}}}))
end
let instanceof_tfunc = Compiler.instanceof_tfunc
    @test instanceof_tfunc(Type{Tuple{T,T}} where T) === (Tuple{Any,Any}, false, false, true)
    @test instanceof_tfunc(Type{Tuple{T,T}} where T<:Int) === (Tuple{Int,Int}, false, false, true)
    @test instanceof_tfunc(Type{Tuple{Vararg{T}}} where T) === (Tuple, false, false, true)
    @test instanceof_tfunc(Type{Tuple{Int,Vararg{T,2}}} where T<:Real)[1] === Tuple{Int,Real,Real}
    # variables that also occur in an invariant parameter stay
    @test instanceof_tfunc(Type{Tuple{T,T,Vector{T}}} where T)[1] == Tuple{T,T,Vector{T}} where T
    @test instanceof_tfunc(Type{Tuple{T,T,S,Vector{S}}} where {T,S})[1] == Tuple{Any,Any,S,Vector{S}} where S
    @test instanceof_tfunc(Union{Type{Tuple{T,T}},Type{Vector{T}}} where T)[1] == Union{Tuple{Any,Any},Vector}
    # a `Union` in the parameter becomes a part of another one
    @test Tuple{Int,Int,Float64} <:
        instanceof_tfunc(Union{Type{Int},Type{Union{Tuple{S,T,T},Vector{T}}}} where {T,S<:T})[1]
    # those of the parameter itself too
    @test instanceof_tfunc(Type{Tuple{T,T,Tuple{S,S} where S}} where T)[1] == Tuple{Any,Any,Tuple{S,S} where S}
    # variables that depend on each other
    @test instanceof_tfunc(Type{Tuple{S,T}} where {T,S<:T})[1] === Tuple{Any,Any}
    @test instanceof_tfunc(Union{Type{Tuple{S,T}},Type{Tuple{S,T,T}}} where {T,S<:T})[1] ===
        Union{Tuple{Any,Any},Tuple{Any,Any,Any}}
    @test instanceof_tfunc(Type{R} where {T,S<:T,R<:Tuple{S,T}})[1] === Tuple{Any,Any}
    @test instanceof_tfunc(Type{Tuple{Union{T,Vector{S}},T,S,S}} where {T,S})[1] === NTuple{4,Any}
    @test Tuple{Int,Int,Type{Int},Type{Int}} <:
        instanceof_tfunc(Type{Tuple{T,T,S,S}} where {T,S<:Type{T}})[1]
    # the result must still be right as a parameter of another type
    @test Tuple{Tuple{Int,Float64,Vector{Real}}} <:
        Tuple{instanceof_tfunc(Type{Tuple{T,T,Vector{S}}} where {T,S>:T})[1]}
    @test Tuple{Tuple{Float64,Int,Vector{Int}}} <:
        Tuple{instanceof_tfunc(Type{Tuple{Float64,T,Vector{W}}} where {T,V<:T,W>:V})[1]}
    @test Tuple{Type{Int}} <:
        Tuple{instanceof_tfunc(Union{Type{Tuple{T}},Type{Type{V}}} where {T<:Real,V>:T})[1]}
    # a variable that has no value
    @test instanceof_tfunc(Type{Tuple{T,T}} where T<:Union{})[1] <: Tuple{Any,Any}
end

# Issue #52168
f52168(x, t::Type) = x::NTuple{2, Base.inferencebarrier(t)::Type}
@test f52168((1, 2.), Any) === (1, 2.)

# A field or element of type `Tuple{T,T}` does not tell that `T` is concrete
struct DiagonalField{T}
    x
    y::Tuple{T,T}
    z
    DiagonalField{T}(x, y) where T = new{T}(x, y)
end
mutable struct MutableDiagonalField{T}
    const x
    y::Tuple{T,T}
    MutableDiagonalField{T}(x) where T = new{T}(x)
    MutableDiagonalField{T}(x, y) where T = new{T}(x, y)
end
struct DiagonalFieldBound{T,S<:Tuple{T,T}}; y::Vector{S}; end
struct DiagonalFieldLowerBound{T,S>:T}; y::Tuple{T,T,Vector{S}}; end
struct DiagonalUnionField{T}; y::Union{Tuple{T,T},Vector{T}}; end
struct DiagonalNestedUnionField{T,S<:T}; y::Tuple{Tuple{S,T},Union{Nothing,Vector{T}}}; end
struct DiagonalTupleBoundField{T,S<:Tuple{T}}; y::Tuple{S,T,Union{Nothing,Vector{T}}}; end
struct DiagonalVectorBoundField{T,S<:Vector{T}}; y::Tuple{Tuple{T,T},Union{Nothing,Vector{S}}}; end
struct DiagonalChainedBoundField{T,S<:Tuple{T,T},V<:Union{S,Vector{T}}}; y::Tuple{V,Int}; end
struct DiagonalFieldInt{T<:Int}; x; y::Tuple{T,T}; DiagonalFieldInt{T}(x) where T = new{T}(x); end
is_diagonal(::Tuple{T,T}) where T = true
is_diagonal(::Tuple) = false
@eval new_diagonal_field(T, x, y) = $(Expr(:new, :(DiagonalField{T}), :x, :y))
@eval new_undef_diagonal_field(T, x) = $(Expr(:new, :(MutableDiagonalField{T}), :x))
@eval isdefined_diagonal_field(T, x) = isdefined($(Expr(:new, :(DiagonalFieldInt{T}), :x)), :y)
let AnyTuple = Tuple{Any,Any}, OC = Core.OpaqueClosure{Tuple{},Tuple{T,T}} where T
    # fields
    @test Base.infer_return_type(x -> x.y, (DiagonalField,)) === AnyTuple
    @test Base.infer_return_type(x -> x.y, (DiagonalField{<:Real},)) === Tuple{Real,Real}
    @test AnyTuple <: Base.infer_return_type(getfield, (Pair{Tuple{T,T},Int} where T, Int))
    @test Vector{Tuple{Int,Float64}} <: Base.infer_return_type(x -> x.y, (DiagonalFieldBound,))
    @test Base.infer_return_type(first, (Tuple{Tuple{T,T},Vector{T}} where T,)) === AnyTuple
    @test Base.infer_return_type(x -> x.a, (@NamedTuple{a::Tuple{T,T}} where T,)) === AnyTuple
    @test Compiler.getfield_tfunc(Compiler.fallback_lattice, Pair{Tuple{Vararg{Tuple{T}}},Int} where T<:Union{},
        Const(1)) <: Tuple # a variable bounded by `Union{}`
    @test Compiler.getfield_tfunc(Compiler.fallback_lattice, Pair{Tuple{Vararg{Tuple{S}}},T} where {T<:Union{},S<:T},
        Const(1)) <: Tuple
    @test Tuple{Int,Int,Tuple{Int,Float64}} <: Compiler.getfield_tfunc(Compiler.fallback_lattice,
        Pair{Tuple{T,T,Tuple{A,B}},A} where {T,B,A<:B}, Const(1)) # a variable bounded by another one
    @test Tuple{Int,Int,Int,Float64} <: Compiler.getfield_tfunc(Compiler.fallback_lattice,
        Pair{Tuple{Union{T,Vector{S}},T,S,S},S} where {T,S}, Const(1)) # `S` is diagonal once `T` is `Any`
    # each part of a `Union` must be right on its own
    @test Tuple{Int,Float64} <: Base.infer_return_type(x -> x.y::Tuple, (DiagonalUnionField,))
    # the type must still be right as a parameter of another type
    @test Tuple{Tuple{Int,Int,Vector{Int}}} <: Tuple{Base.infer_return_type(x -> x.y, (DiagonalFieldLowerBound,))}
    @test Tuple{Vector{Int}} <: Tuple{Compiler.getfield_tfunc(Compiler.fallback_lattice,
        Pair{Union{Tuple{T},Vector{S}},T} where {T,S>:T}, Const(1))}
    # type intersection can return bounds that exclude each other
    @test Tuple{Int} <: Compiler.getfield_tfunc(Compiler.fallback_lattice,
        Tuple{Tuple{T,Vararg{T}},T} where Int<:T<:Tuple, Const(1))
    # variables that are not diagonal and those that the type of the field binds itself stay
    @test Compiler.getfield_tfunc(Compiler.fallback_lattice, Pair{Tuple{T,T,Vector{T}},T} where T, Const(1)) ==
        Tuple{T,T,Vector{T}} where T
    @test Compiler.getfield_tfunc(Compiler.fallback_lattice, Pair{Tuple{S,S,Vector{T}} where S,T} where T, Const(1)) ==
        Tuple{S,S,Vector{T}} where {S,T}
    # elements of a `Memory`
    @test Base.infer_return_type(x -> x[1], (Memory{Union{Nothing,Tuple{T,T}}} where T,)) === Union{Nothing,AnyTuple}
    @test Base.infer_return_type(x -> x[1], (Vector{NTuple{N,T}} where {N,T},)) == Tuple
    # fields of a `PartialStruct`
    @test Base.infer_return_type((T, x, y) -> new_diagonal_field(T, x, y).y, (Type, Any, Any)) === AnyTuple
    @test Base.infer_return_type((T, x, y) -> new_diagonal_field(T, x, y).y, (Type, Any, Tuple{Int,Float64})) ===
        Tuple{Int,Float64}
    @test Base.infer_return_type((Type, Bool)) do T, c
        x = c ? new_diagonal_field(T, 1, (1, 2.0)) : new_diagonal_field(T, 1, (2.0, 1))
        return x.y
    end === AnyTuple
    @test Base.infer_return_type((T, x) -> new_undef_diagonal_field(T, x).y, (Type, Int)) === AnyTuple
    @test Base.infer_return_type(x -> isdefined(x, :z) ? x.y : (1, 2), (DiagonalField,)) === AnyTuple
    @test Base.infer_return_type(x -> x.x isa Int ? x.y : (1, 2), (DiagonalField,)) === AnyTuple
    # splatting
    @test Base.infer_return_type(x -> tuple(x...)[1], (Tuple{Tuple{T,T},Vector{T}} where T,)) === AnyTuple
    @test AnyTuple <: Base.infer_return_type(x -> tuple(x...)[1],
        (Union{Tuple{Tuple{T,T},Int},Tuple{Vector{T},Int}} where T,))
    # opaque closures
    @test Base.infer_return_type(f -> f(), (OC,)) === AnyTuple
    @test Type{AnyTuple} <: Base.infer_return_type(f -> Compiler.return_type(f, Tuple{}), (OC,))
    @test Base.infer_return_type(f -> Compiler.return_type(f, Tuple{Int,Float64}),
        (Core.OpaqueClosure{Tuple{T,T},Bool} where T,)) !== Core.TypeofBottom
end
let v = Any[DiagonalField{Any}(1, (1, 2.0)), MutableDiagonalField{Any}(1, (1, 1))]
    f(v) = (y = (v[1]::DiagonalField).y; (y isa Tuple{Int,Float64}, is_diagonal(y)))
    @test f(v) === (true, false)
    g(v) = (x = v[2]::MutableDiagonalField; setfield!(x, :y, (1, 2.0)); x.y)
    @test g(v) === (1, 2.0) # was compiled as unreachable
    @test !isdefined_diagonal_field(Union{}, 1) # the type of the field is `Union{}`, not `Tuple{Int,Int}`
end
let v = Any[DiagonalFieldLowerBound{Int,Int}((1, 1, [1])), DiagonalUnionField{Any}((1, 2.0))]
    two_ints(::Tuple{Int,Int,Vector{Int}}) = true
    f(v) = two_ints((v[1]::DiagonalFieldLowerBound).y)
    @test f(v)
    g(v) = (y = (v[2]::DiagonalUnionField).y::Tuple; (y isa Tuple{Int,Float64}, is_diagonal(y)))
    @test g(v) === (true, false)
    # no bound adds another `T`, which would be wrong once a type check excludes the `Vector{T}`
    k(v) = (y = (v[1]::DiagonalNestedUnionField).y; y isa Tuple{Any,Nothing} && y isa Tuple{Tuple{Int,Float64},Nothing})
    @test k(Any[DiagonalNestedUnionField{Any,Int}(((1, 2.0), nothing))])
    l(v) = (y = (v[1]::DiagonalTupleBoundField).y; y isa Tuple{Any,Any,Nothing} && y isa Tuple{Tuple{Int},Float64,Nothing})
    @test l(Any[DiagonalTupleBoundField{Any,Tuple{Any}}(((1,), 2.0, nothing))])
    # the `Vector{T}` in the bound of `S` does not keep `T` from being diagonal once the `Vector{S}` is excluded
    m(v) = (y = (v[1]::DiagonalVectorBoundField).y; y isa Tuple{Any,Nothing} && y isa Tuple{Tuple{Int,Float64},Nothing})
    @test m(Any[DiagonalVectorBoundField{Any,Vector{Any}}(((1, 2.0), nothing))])
    # the bound of `S`, which the one of `V` contains, adds no `T` either
    n(v) = (y = (v[1]::DiagonalChainedBoundField).y; y isa Tuple{Tuple,Int} && y isa Tuple{Tuple{Int,Float64},Int})
    @test n(Any[DiagonalChainedBoundField{Any,Tuple{Int,Float64},Tuple{Int,Float64}}(((1, 2.0), 3))])
end

# Issue #27031
let x = 1, _Any = Any
    @noinline bar27031(tt::Tuple{T,T}, ::Type{Val{T}}) where {T} = notsame27031(tt)
    @noinline notsame27031(tt::Tuple{T, T}) where {T} = error()
    @noinline notsame27031(tt::Tuple{T, S}) where {T, S} = "OK"
    foo27031() = bar27031((x, 1.0), Val{_Any})
    @test foo27031() == "OK"
end

# An argument `p::Tuple{T,T}` does not tell that `T` is concrete if the method has a `v::Vector{T}` too
struct DiagonalArgs; p::Tuple{Any,Any}; v::Vector; end
same_eltypes(::Tuple{T,T}) where T = true
same_eltypes(::Tuple) = false
diagonal_arg(p::Tuple{T,T}, v::Vector{T}) where T = p
diagonal_arg_really(p::Tuple{T,T}, i::Int) where T = p
diagonal_arg_isa(p::Tuple{T,T}, v::Vector{T}) where T = (p isa Tuple{Int,Float64}, same_eltypes(p))
diagonal_arg_assert(p::Tuple{T,T}, v::Vector{T}) where T = p::Tuple{Int,Float64}
@noinline diagonal_arg_cond(p::Tuple{T,T}, v::Vector{T}) where T = p isa Tuple{Int,Any}
diagonal_arg_union(p::Union{Tuple{T,T},Vector{T}}, v::Vector{T}) where T = same_eltypes(p::Tuple)
float_int_and_vector(::Tuple{Float64,Int,Vector{Int}}) = true
diagonal_arg_chain(p::Tuple{Float64,T,Vector{W}}, v::Vector{T}) where {T,V<:T,W>:V} = float_int_and_vector(p)
diagonal_arg_bounded(p::Tuple{S,T}, i::Int) where {T,S<:T} = same_eltypes(p)
diagonal_arg_optional(p::Tuple{T,V,Union{Nothing,Pair{S,S}}}, i::Int) where {T,S<:T,V} =
    p isa Tuple{Int,Any,Any} && p isa Tuple{Int,String,Pair{Integer,Integer}}
let x = DiagonalArgs((1, 2.0), Any[])
    f1(x) = diagonal_arg_isa(x.p, x.v)
    @test f1(x) === (true, false)
    f2(x) = diagonal_arg_assert(x.p, x.v)
    @test f2(x) === (1, 2.0) # was compiled as unreachable
    # what the caller knows about the argument after the call
    f3(x) = (p = x.p; diagonal_arg_cond(p, x.v); same_eltypes(p))
    @test !f3(x)
    f4(x) = (p = x.p; diagonal_arg_cond(p, x.v) ? same_eltypes(p) : nothing)
    @test f4(x) === false
    f5(x) = (diagonal_arg_cond(x.p, x.v); same_eltypes(x.p))
    @test !f5(x)
    f6(x) = diagonal_arg_union(x[1], x[2])
    @test !f6(Any[(1, 2.0), Any[]])
    f7(x) = diagonal_arg_chain(x[1], x[2])
    @test f7(Any[(1.0, 1, [1]), Int[]])
    f8(x) = diagonal_arg_bounded(x[1], x[2])
    @test !f8(Any[(1, 2.0), 1])
    f9(x) = diagonal_arg_optional(x[1], x[2])
    @test f9(Any[(1, "a", Pair{Integer,Integer}(1, 2)), 1])
end
@test Base.infer_return_type(diagonal_arg, (Any, Any)) === Tuple{Any,Any}
@test Base.infer_return_type(diagonal_arg_really, (Any, Any)) == Tuple{T,T} where T
let argtype = Compiler.signature_argtype
    @test argtype(Tuple{Tuple{T,T},Vector{T}} where T<:Real, 1) === Tuple{Real,Real}
    @test argtype(Tuple{Vector{T},Vararg{Tuple{T,T}}} where T, 3) === Tuple{Any,Any}
    # only `T` is not diagonal
    @test argtype(Tuple{Tuple{T,T,S,S},Vector{T}} where {T,S}, 1) == Tuple{Any,Any,S,S} where S
    # `S` is not diagonal in the argument alone
    @test argtype(Tuple{Tuple{S,T,T},S} where {T,S<:Real}, 1) == Tuple{Real,T,T} where T
    @test argtype(Tuple{Tuple{S,T},Int} where {T,S}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{Tuple{Vararg{T}},Int} where T, 1) == Tuple{Vararg{T}} where T
    # occurrences in bounds
    @test argtype(Tuple{Tuple{T,T},S} where {T,S<:Vector{T}}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{S,Vector{T}} where {T,S<:Tuple{T,T}}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{Tuple{S,T},Vector{S}} where {T,S<:T}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{Tuple{S,S,T},Vector{S}} where {T,S<:T}, 1) === Tuple{Any,Any,Any}
    # `T` is not diagonal here, but would be in the simplified `Tuple{T,T}`
    @test argtype(Tuple{Tuple{S,T},Int} where {T,S<:T}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{Tuple{S,V},Int} where {T,S<:T,V<:T}, 1) === Tuple{Any,Any}
    @test argtype(Tuple{Tuple{S,T},Int} where {T,S<:Tuple{T}}, 1) === Tuple{Tuple{Any},Any}
    # and here it is
    @test argtype(Tuple{P,Int} where {T,P<:Tuple{T,T}}, 1) == Tuple{T,T} where T
    @test Tuple{Int,Float64,Vector{Real}} <:
        argtype(Tuple{Tuple{T,T,Vector{S}},Vector{T}} where {T,S>:T}, 1)
    # `T` is not in the lower bound of `W` itself, and the result must still be right as a parameter
    @test Tuple{Tuple{Float64,Int,Vector{Int}}} <:
        Tuple{argtype(Tuple{Tuple{Float64,T,Vector{W}},Vector{T}} where {T,V<:T,W>:V}, 1)}
    # each part of a `Union` must be right on its own
    @test argtype(Tuple{Union{Tuple{T,T},Vector{T}},Vector{T}} where T, 1) === Union{Tuple{Any,Any},Vector}
    @test argtype(Tuple{Union{Tuple{T,T},Nothing},Int} where T, 1) == Union{Tuple{T,T},Nothing} where T
    # `T` is not diagonal in the signature, but would be if `S` were replaced by its bound alone
    @test Tuple{Float64,String} <: argtype(Tuple{Tuple{S,T},Vector{S}} where {T,S<:Union{T,Int}}, 1)
    # `S` is diagonal once `T` is `Any`
    @test argtype(Tuple{Tuple{Union{T,Vector{S}},T,S,S},Vector{T}} where {T,S}, 1) === Tuple{Any,Any,Any,Any}
    # variables that have no value
    @test argtype(Tuple{Tuple{T,T},Vector{T}} where T<:Union{}, 1) <: Tuple{Any,Any}
    @test argtype(Tuple{Tuple{T,T},Vector{T}} where Int<:T<:String, 1) === Any
end

# Issue #51927
let apply_type_tfunc = Compiler.apply_type_tfunc
    𝕃 = Compiler.fallback_lattice
    @test apply_type_tfunc(𝕃, Const(Tuple{Vararg{Any,N}} where N), Int) == Type{NTuple{_A, Any}} where _A
end

# Issue #52613
@test (code_typed((Any,)) do x; TypeVar(x...); end)[1][2] === TypeVar

# https://github.com/JuliaLang/julia/issues/53590
func53590(b) = b ? Int : Float64
function issue53590(b1, b2)
    T1 = func53590(b1)
    T2 = func53590(b2)
    return typejoin(T1, T2)
end
@test issue53590(true, true) == Int
@test issue53590(true, false) == Real
@test issue53590(false, false) == Float64
@test issue53590(false, true) == Real

# Expr(:throw_undef_if_not) handling
@eval function has_tuin()
    $(Expr(:throw_undef_if_not, :x, false))
end
@test Base.infer_return_type(has_tuin, Tuple{}) === Union{}
@test_throws UndefVarError has_tuin()

function gen_tuin_from_arg(world::UInt, source, _, _)
    ci = make_codeinfo(Any[
        Expr(:throw_undef_if_not, :x, Core.Argument(2)),
        ReturnNode(true),
    ]; slottypes=Any[Any, Bool])
    ci.slotnames = Symbol[:var"#self#", :def]
    ci.nargs = 2
    ci.isva = false
    ci
end

@eval function has_tuin2(def)
    $(Expr(:meta, :generated, gen_tuin_from_arg))
    $(Expr(:meta, :generated_only))
end
@test_throws UndefVarError has_tuin2(false)
@test has_tuin2(true)

# issue #53585
let t = ntuple(i -> i % 8 == 1 ? Int64 : Float64, 4000)
    @test only(Base.return_types(Base.promote_typeof, t)) == Core.TypeEgal{Float64}
    @test only(Base.return_types(vcat, t)) == Vector{Float64}
end

# Infinite loop in inference on SSA assignment
const stop_infinite_loop::Base.Threads.Atomic{Bool} = Base.Threads.Atomic{Bool}(false)
function gen_infinite_loop_ssa_generator(world::UInt, source, _)
    ci = make_codeinfo(Any[
        # Block 1
        (),
        # Block 2
        PhiNode(Int32[1, 5], Any[SSAValue(1), SSAValue(3)]),
        Expr(:call, tuple, SSAValue(2)),
        Expr(:call, getindex, GlobalRef(@__MODULE__, :stop_infinite_loop)),
        GotoIfNot(SSAValue(4), 2),
        # Block 3
        ReturnNode(SSAValue(2))
    ]; slottypes=Any[Any])
    ci.slotnames = Symbol[:var"#self#"]
    ci.nargs = 1
    ci.isva = false
    ci
end

@eval function gen_infinite_loop_ssa()
    $(Expr(:meta, :generated, gen_infinite_loop_ssa_generator))
    $(Expr(:meta, :generated_only))
    #= no body =#
end

# We want to make sure that both this returns `Tuple` and that
# it doesn't infinite loop inside inference.
@test Base.infer_return_type(gen_infinite_loop_ssa, Tuple{}) === Tuple

# inference local cache lookup with extended lattice elements that may be transformed
# by `matching_cache_argtypes`
@newinterp CachedConditionalInterp
Base.@constprop :aggressive function func_cached_conditional(x, y)
    if x
        @noinline sin(y)
    else
        0.0
    end
end;
function test_func_cached_conditional(y)
    y₁ = func_cached_conditional(isa(y, Float64), y)
    y₂ = func_cached_conditional(isa(y, Float64), y)
    return y₁, y₂
end;
let interp = CachedConditionalInterp();
    @test Base.infer_return_type(test_func_cached_conditional, (Any,); interp) == Tuple{Float64, Float64}
    @test count(interp.inf_cache) do entry
        result = entry isa Compiler.LocalInferenceResult ? entry.result : entry
        result.linfo.def.name === :func_cached_conditional
    end == 1
end

# inference local cache lookup with argument types that end in `Vararg`
@newinterp CachedVarargInterp
const CACHED_VARARG_SIDE_EFFECT = Ref(0)
# the side effect forces constprop rather than semi-concrete evaluation
func_cached_vararg(a, b...) = (CACHED_VARARG_SIDE_EFFECT[] = 1; a == 1 ? length(b) : "s")
test_func_cached_vararg(v) = (func_cached_vararg(1, v...), func_cached_vararg(1, v...))
let interp = CachedVarargInterp()
    @test Base.infer_return_type(test_func_cached_vararg, (Vector{Int},); interp) == Tuple{Int, Int}
    @test count(interp.inf_cache) do entry
        result = entry isa Compiler.LocalInferenceResult ? entry.result : entry
        result.linfo.def.name === :func_cached_vararg && result.overridden_by_const !== nothing
    end == 1
end

# fieldcount on `Tuple` should constant fold, even though `.fields` not const
# (only for the egality kind; an `==`-only `Type{T}` no longer folds, #61323)
@test fully_eliminated(Base.fieldcount, Tuple{Core.TypeEgal{Tuple{Nothing, Int, Int}}})

# Vararg-constprop regression from MutableArithmetics (#54341)
global SIDE_EFFECT54341::Int
function foo54341(a, b, c, d, args...)
    # Side effect to force constprop rather than semi-concrete
    global SIDE_EFFECT54341 = a + b + c + d
    return SIDE_EFFECT54341
end
bar54341(args...) = foo54341(4, args...)

@test Base.infer_return_type(bar54341, Tuple{Vararg{Int}}) === Int

# `PartialStruct` for partially initialized structs:
struct PartiallyInitialized1
    a; b; c
    PartiallyInitialized1(a) = (@nospecialize; new(a))
    PartiallyInitialized1(a, b) = (@nospecialize; new(a, b))
    PartiallyInitialized1(a, b, c) = (@nospecialize; new(a, b, c))
end
mutable struct PartiallyInitialized2
    a; b; c
    PartiallyInitialized2(a) = (@nospecialize; new(a))
    PartiallyInitialized2(a, b) = (@nospecialize; new(a, b))
    PartiallyInitialized2(a, b, c) = (@nospecialize; new(a, b, c))
end

# 1. isdefined modeling for partial struct
@test Base.infer_return_type((Any,Any)) do a, b
    Val(isdefined(PartiallyInitialized1(a, b), :b))
end == Val{true}
@test Base.infer_return_type((Any,Any,)) do a, b
    Val(isdefined(PartiallyInitialized1(a, b), :c))
end >: Val{false}
@test Base.infer_return_type((PartiallyInitialized1,)) do x
    @assert isdefined(x, :a)
    return Val(isdefined(x, :c))
end == Val
@test Base.infer_return_type((Any,Any,Any)) do a, b, c
    Val(isdefined(PartiallyInitialized1(a, b, c), :c))
end == Val{true}
@test Base.infer_return_type((Any,Any)) do a, b
    Val(isdefined(PartiallyInitialized2(a, b), :b))
end == Val{true}
@test Base.infer_return_type((Any,Any,)) do a, b
    Val(isdefined(PartiallyInitialized2(a, b), :c))
end >: Val{false}
@test Base.infer_return_type((Any,Any,Any)) do a, b, c
    s = PartiallyInitialized2(a, b)
    s.c = c
    Val(isdefined(s, :c))
end >: Val{true}
@test Base.infer_return_type((Any,Any,Any)) do a, b, c
    Val(isdefined(PartiallyInitialized2(a, b, c), :c))
end == Val{true}
@test Base.infer_return_type((Vector{Int},)) do xs
    Val(isdefined(tuple(1, xs...), 1))
end == Val{true}
@test Base.infer_return_type((Vector{Int},)) do xs
    Val(isdefined(tuple(1, xs...), 2))
end == Val

# 2. getfield modeling for partial struct
@test Base.infer_effects((Any,Any); optimize=false) do a, b
    getfield(PartiallyInitialized1(a, b), :b)
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Symbol,); optimize=false) do a, b, f
    getfield(PartiallyInitialized1(a, b), f, #=boundscheck=#false)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Any); optimize=false) do a, b, c
    getfield(PartiallyInitialized1(a, b, c), :c)
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Any,Symbol); optimize=false) do a, b, c, f
    getfield(PartiallyInitialized1(a, b, c), f, #=boundscheck=#false)
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any); optimize=false) do a, b
    getfield(PartiallyInitialized2(a, b), :b)
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Symbol,); optimize=false) do a, b, f
    getfield(PartiallyInitialized2(a, b), f, #=boundscheck=#false)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Any); optimize=false) do a, b, c
    getfield(PartiallyInitialized2(a, b, c), :c)
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any,Any,Symbol); optimize=false) do a, b, c, f
    getfield(PartiallyInitialized2(a, b, c), f, #=boundscheck=#false)
end |> Compiler.is_nothrow

# isdefined-Conditionals
@test Base.infer_effects((Base.RefValue{Any},)) do x
    if isdefined(x, :x)
        return getfield(x, :x)
    end
end |> Compiler.is_nothrow
@test Base.infer_effects((Base.RefValue{Any},)) do x
    if isassigned(x)
        return x[]
    end
end |> Compiler.is_nothrow
@test Base.infer_effects((Any,Any); optimize=false) do a, c
    x = PartiallyInitialized2(a)
    x.c = c
    if isdefined(x, :c)
        return x.b
    end
end |> !Compiler.is_nothrow
@test Base.infer_effects((PartiallyInitialized2,); optimize=false) do x
    if isdefined(x, :b)
        if isdefined(x, :c)
            return x.c
        end
        return x.b
    end
    return nothing
end |> Compiler.is_nothrow
@test Base.infer_effects((Bool,Int,); optimize=false) do c, b
    x = c ? PartiallyInitialized1(true) : PartiallyInitialized1(true, b)
    if isdefined(x, :b)
        return Val(x.a), x.b
    end
    return nothing
end |> Compiler.is_nothrow

# refine `undef` information from `@isdefined` check
function isdefined_nothrow(c, x)
    local val
    if c
        val = x
    end
    if @isdefined val
        return val
    end
    return zero(Int)
end
@test Compiler.is_nothrow(Base.infer_effects(isdefined_nothrow, (Bool,Int)))
@test !any(first(only(code_typed(isdefined_nothrow, (Bool,Int)))).code) do @nospecialize x
    Meta.isexpr(x, :throw_undef_if_not)
end

# End to end test case for the partially initialized struct with `PartialStruct`
@noinline broadcast_noescape1(a) = (broadcast(identity, a); nothing)
@test fully_eliminated() do
    broadcast_noescape1(Ref("x"))
end

# InterConditional rt with Vararg argtypes
fcondvarargs(a, b, c, d) = isa(d, Int64)
gcondvarargs(a, x...) = return fcondvarargs(a, x...) ? isa(a, Int64) : !isa(a, Int64)
@test Base.infer_return_type(gcondvarargs, Tuple{Vararg{Any}}) === Bool

# JuliaLang/julia#55627: argtypes check in `abstract_call_opaque_closure`
issue55627_make_oc() = Base.Experimental.@opaque (x::Int) -> 2x
@test Base.infer_return_type() do
    f = issue55627_make_oc()
    return f(1), f()
end == Union{}
@test Base.infer_return_type((Vector{Int},)) do xs
    f = issue55627_make_oc()
    return f(1), f(xs...)
end == Tuple{Int,Int}
@test Base.infer_exception_type() do
    f = issue55627_make_oc()
    return f(1), f()
end >: MethodError
@test Base.infer_exception_type() do
    f = issue55627_make_oc()
    return f(1), f('1')
end >: TypeError

# `exct` modeling for opaque closure
oc_exct_1() = Base.Experimental.@opaque (x) -> x < 0 ? throw(x) : x
@test Base.infer_exception_type((Int,)) do x
    oc_exct_1()(x)
end == Int
oc_exct_2() = Base.Experimental.@opaque Tuple{Number}->Number (x) -> '1'
@test Base.infer_exception_type((Int,)) do x
    oc_exct_2()(x)
end == TypeError
# a splat may also have the wrong number of arguments, which is a `MethodError`
oc_exct_3() = Base.Experimental.@opaque (x::Int) -> x
@test Base.infer_exception_type((Tuple{Vararg{Int}},)) do xs
    oc_exct_3()(xs...)
end == Union{MethodError,TypeError}
function oc_exct_3_catch(xs)
    try
        return oc_exct_3()(xs...)
    catch e
        return e isa MethodError ? :MethodError : e isa TypeError ? :TypeError : :other
    end
end
@test oc_exct_3_catch([1]) === 1
@test oc_exct_3_catch(Int[]) === :MethodError
@test oc_exct_3_catch([1, 2]) === :MethodError
@test oc_exct_3_catch(Any["a"]) === :TypeError

# nothrow modeling for `invoke` calls
f_invoke_nothrow(::Number) = :number
f_invoke_nothrow(::Int) = :int
@test Base.infer_effects((Int,)) do x
    @invoke f_invoke_nothrow(x::Number)
end |> Compiler.is_nothrow
@test Base.infer_effects((Char,)) do x
    @invoke f_invoke_nothrow(x::Number)
end |> !Compiler.is_nothrow
@test Base.infer_effects((Union{Nothing,Int},)) do x
    @invoke f_invoke_nothrow(x::Number)
end |> !Compiler.is_nothrow

# `exct` modeling for `invoke` calls
f_invoke_exct(x::Number) = x < 0 ? throw(x) : x
f_invoke_exct(x::Int) = x
@test Base.infer_exception_type((Int,)) do x
    @invoke f_invoke_exct(x::Number)
end == Int
@test Base.infer_exception_type() do
    @invoke f_invoke_exct(42::Number)
end == Union{}
@test Base.infer_exception_type((Union{Nothing,Int},)) do x
    @invoke f_invoke_exct(x::Number)
end == Union{Int,TypeError}
@test Base.infer_exception_type((Int,)) do x
    invoke(f_invoke_exct, Number, x)
end == TypeError
@test Base.infer_exception_type((Char,)) do x
    invoke(f_invoke_exct, Tuple{Number}, x)
end == TypeError

@test Base.infer_exception_type((Tuple{Vararg{Any}},)) do args
    Core.throw_methoderror(args...)
end == Union{MethodError,ArgumentError}

# Issue https://github.com/JuliaLang/julia/issues/55751

abstract type AbstractGrid55751{T, N} <: AbstractArray{T, N} end
struct Grid55751{T, N, AT} <: AbstractGrid55751{T, N}
    axes::AT
end

t155751 = Union{AbstractArray{UInt8, 4}, Array{Float32, 4}, Grid55751{Float32, 3, _A} where _A}
t255751 = Array{Float32, 3}
@test Compiler.tmerge_types_slow(t155751,t255751) == AbstractArray # shouldn't hang

issue55882_nfields(x::Union{T,Nothing}) where T<:Number = nfields(x)
@test Base.infer_return_type(issue55882_nfields) <: Int

# issue #55916
f55916(x) = 1
f55916(::Vararg{T,T}) where {T} = "2"
g55916(x) = f55916(x)
# this shouldn't error
@test only(code_typed(g55916, (Any,); optimize=false))[2] == Int

# JuliaLang/julia#56248
@test Base.infer_return_type() do
    TypeVar(:Issue56248, 1)
end === Union{}
@test Base.infer_return_type() do
    TypeVar(:Issue56248, Any, 1)
end === Union{}
# a `TypeVar` call with a wrong number of arguments throws a `MethodError`
@test Base.infer_return_type() do
    TypeVar()
end === Union{}
@test Base.infer_return_type((Symbol,Any,Any,Any)) do name, lb, ub, x
    TypeVar(name, lb, ub, x)
end === Union{}
@test Base.infer_exception_type((Symbol,Any,Any,Any)) do name, lb, ub, x
    TypeVar(name, lb, ub, x)
end === MethodError
# unless somebody added a method that takes them
struct TypeVarFourArgs end
Core.TypeVar(::TypeVarFourArgs, a, b, c) = (a, b, c)
@test Base.infer_return_type((TypeVarFourArgs,Int,Int,Int)) do x, a, b, c
    TypeVar(x, a, b, c)
end === Tuple{Int,Int,Int}

@test Base.infer_return_type((Nothing,)) do x
    @atomic x.count += 1
end == Union{}
@test Base.infer_return_type((Nothing,)) do x
    @atomicreplace x.count 0 => 1
end == Union{}
mutable struct AtomicModifySafety
    @atomic count::Int
end
let src = code_typed((Union{Nothing,AtomicModifySafety},)) do x
        @atomic x.count += 1
    end |> only |> first
    @test any(@nospecialize(x)->Meta.isexpr(x, :invoke_modify), src.code)
end

function issue56387(nt::NamedTuple, field::Symbol=:a)
    NT = typeof(nt)
    names = fieldnames(NT)
    types = fieldtypes(NT)
    index = findfirst(==(field), names)
    if index === nothing
        throw(ArgumentError("Field $field not found"))
    end
    types[index]
end
@test Base.infer_return_type(issue56387, (typeof((;a=1)),)) == Core.TypeEgal{Int}

# `apply_type_tfunc` with `Union` in its arguments
let apply_type_tfunc = Compiler.apply_type_tfunc
    𝕃 = Compiler.fallback_lattice
    Const = Core.Const
    @test apply_type_tfunc(𝕃, Any[Const(Vector), Union{Type{Int},Type{Nothing}}]) == Union{Core.TypeEgal{Vector{Int}},Core.TypeEgal{Vector{Nothing}}}
end

@test Base.infer_return_type((Bool,Int,)) do b, y
    x = b ? 1 : missing
    inner = y -> x + y
    return inner(y)
end == Union{Int,Missing}

function issue31909(ys)
    x = if @noinline rand(Bool)
        1
    else
        missing
    end
    map(y -> x + y, ys)
end
@test Base.infer_return_type(issue31909, (Vector{Int},)) == Union{Vector{Int},Vector{Missing}}

global setglobal!_refine::Int
@test Base.infer_return_type((Integer,)) do x
    setglobal!(@__MODULE__, :setglobal!_refine, x)
end === Int
global setglobal!_must_throw::Int = 42
@test Base.infer_return_type((String,)) do x
    setglobal!(@__MODULE__, :setglobal!_must_throw, x)
end === Union{}

global swapglobal!_xxx::Int = 42
@test Base.infer_return_type((Int,)) do x
    swapglobal!(@__MODULE__, :swapglobal!_xxx, x)
end === Int
@test Base.infer_return_type((String,)) do x
    swapglobal!(@__MODULE__, :swapglobal!_xxx, x)
end === Union{}
# a swap does both a load and store, so its order is validated once for both
@test Base.infer_exception_type((Int,)) do x
    swapglobal!(@__MODULE__, :swapglobal!_xxx, x, :unordered)
end >: ConcurrencyViolationError
@test !(Base.infer_exception_type((Int,)) do x
    swapglobal!(@__MODULE__, :swapglobal!_xxx, x, :acquire_release)
end >: ConcurrencyViolationError)

# the order for failure must not be stronger than the one for success
module CmpswapGlobalOrder
    global x::Int = 1
    replace(::Val{success}, ::Val{failure}) where {success, failure} =
        replaceglobal!(@__MODULE__, :x, 1, 1, success, failure)
    once(::Val{success}, ::Val{failure}) where {success, failure} =
        setglobalonce!(@__MODULE__, :x, 1, success, failure)
    caught(f, args...) = try
        f(args...)
        nothing
    catch err
        typeof(err)
    end
end
let orders = (:not_atomic, :unordered, :monotonic, :acquire, :release, :acquire_release, :sequentially_consistent)
    for success in orders, failure in orders
        exct = try
            Base.inferencebarrier(replaceglobal!)(CmpswapGlobalOrder, :x, 1, 1, success, failure)
            nothing
        catch err
            typeof(err)
        end
        @test exct in (nothing, ConcurrencyViolationError)
        args = (Val(success), Val(failure))
        for f in (CmpswapGlobalOrder.replace, CmpswapGlobalOrder.once)
            @test (ConcurrencyViolationError <: Base.infer_exception_type(f, typeof(args))) === (exct !== nothing)
            @test CmpswapGlobalOrder.caught(f, args...) === exct
        end
    end
end

# `replaceglobal!` reads the binding it writes, so it can throw `UndefVarError`
@test Base.infer_exception_type((Module,)) do m
    replaceglobal!(m, :swapglobal!_xxx, 1, 2)
end >: UndefVarError
# the `desired` value is type-checked before the comparison, so a bad store never returns
@test Base.infer_return_type((String,)) do x
    replaceglobal!(@__MODULE__, :swapglobal!_xxx, 1, x)
end === Union{}
@test Base.infer_return_type((Int,)) do x
    replaceglobal!(@__MODULE__, :swapglobal!_xxx, 1, x)
end === ccall(:jl_apply_cmpswap_type, Any, (Any,), Int)
# a store through an import throws before anything is read, so no old value is returned
module RMWGlobalImportSource
    global rmwglobal_imported::Int = 1
    global rmwglobal_used::Int = 2
end
import .RMWGlobalImportSource: rmwglobal_imported
using .RMWGlobalImportSource: rmwglobal_used
@test Base.infer_return_type((Int,)) do x
    replaceglobal!(@__MODULE__, :rmwglobal_imported, 1, x)
end === Union{}
@test Base.infer_exception_type((Int,)) do x
    replaceglobal!(@__MODULE__, :rmwglobal_imported, 1, x)
end >: ErrorException
@test Base.infer_return_type((Int,)) do x
    swapglobal!(@__MODULE__, :rmwglobal_used, x)
end === Union{}
@test Base.infer_exception_type((Int,)) do x
    swapglobal!(@__MODULE__, :rmwglobal_used, x)
end >: ErrorException

@newinterp AssumeBindingsStaticInterp
Compiler.InferenceParams(::AssumeBindingsStaticInterp) = Compiler.InferenceParams(; assume_bindings_static=true)

eval(Expr(:const, :swapglobal!_must_throw))
function func_swapglobal!_must_throw(x)
    swapglobal!(@__MODULE__, :swapglobal!_must_throw, x)
end
@test Base.infer_return_type(func_swapglobal!_must_throw, (Int,); interp=AssumeBindingsStaticInterp()) === Union{}
@test !Compiler.is_effect_free(Base.infer_effects(func_swapglobal!_must_throw, (Int,); interp=AssumeBindingsStaticInterp()) )

global global_decl_defined
global_decl_defined = 42
@test Base.infer_effects(; interp=AssumeBindingsStaticInterp()) do
    global global_decl_defined
    return global_decl_defined
end |> Compiler.is_nothrow
global global_decl_defined2::Int
global_decl_defined2 = 42
@test Base.infer_effects(; interp=AssumeBindingsStaticInterp()) do
    global global_decl_defined2
    return global_decl_defined2
end |> Compiler.is_nothrow

@eval get_exception() = $(Expr(:the_exception))
@test Base.infer_return_type() do
    get_exception()
end <: Any
@test @eval Base.infer_return_type((Float64,)) do x
    out = $(Expr(:the_exception))
    try
        out = sin(x)
    catch
        out = $(Expr(:the_exception))
    end
    return out
end == Union{Float64,DomainError}

# issue #56628
@test Compiler.argtypes_to_type(Any[ Int, UnitRange{Int}, Vararg{Pair{Any, Union{}}} ]) === Tuple{Int, UnitRange{Int}}
@test Compiler.argtypes_to_type(Any[ Int, UnitRange{Int}, Vararg{Pair{Any, Union{}}}, Float64 ]) === Tuple{Int, UnitRange{Int}, Float64}
@test Compiler.argtypes_to_type(Any[ Int, UnitRange{Int}, Vararg{Pair{Any, Union{}}}, Float64, Memory{2} ]) === Union{}
@test Base.return_types(Tuple{Tuple{Int, Vararg{Pair{Any, Union{}}}}},) do x; Returns(true)(x...); end |> only === Bool

# issue #57292
f57292(xs::Union{Tuple{String}, Int}...) = getfield(xs...)
g57292(xs::String...) = getfield(("abc",), 1, :not_atomic, xs...)
@test Base.infer_return_type(f57292) == String
@test Base.infer_return_type(g57292) == String
# a `Vararg` that may be empty, after fewer arguments than the most `getfield` takes
getfield_maybe_empty_vararg(x, b::Bool...) = (getfield(x, 1, false, b...); :reached)
@test Base.infer_return_type(getfield_maybe_empty_vararg, (Tuple{Int}, Vararg{Bool})) === Symbol
@test getfield_maybe_empty_vararg((1,)) === :reached

mutable struct Issue57673{C<:Union{Int,Float64}}
    c::C
    d
    Issue57673(c::C, d) where C = new{C}(c, d)
    Issue57673(c::C) where C = new{C}(c)
end
@test Base.infer_return_type((Issue57673,)) do a::Issue57673{<:String}
    setfield!(a, :d, nothing)
    a
end === Union{} # `setfield!` tfunc should be able to figure out this object is runtime invalid

# only refine with `PartialStruct` on `setfield!` when we have full argument type information
let src = code_typed1((Base.RefValue{String}, String)) do x, val
        setfield!(x, :x, val)
        isdefined(x, :x)
    end
    retval = src.code[end].val
    @test retval === true
    src = code_typed1((Base.RefValue{String}, String)) do x, args...
        setfield!(x, :x, args...)
        isdefined(x, :x)
    end
    retval = src.code[end].val
    @test isa(retval, Core.SSAValue)
end

global invalid_setglobal!_exct_modeling::Int
@test Base.infer_exception_type((Float64,)) do x
    setglobal!(@__MODULE__, :invalid_setglobal!_exct_modeling, x)
end == TypeError
# a store by an unknown name may still reach a typed global that rejects the value
@test Base.infer_exception_type((Module, Symbol, Float64)) do m, s, x
    setglobal!(m, s, x)
end === Union{ErrorException, TypeError}
@test Base.infer_exception_type((Module, Symbol, Float64)) do m, s, x
    setglobalonce!(m, s, x)
end === Union{ErrorException, TypeError}
@test Base.infer_exception_type((Module, Symbol, Float64)) do m, s, x
    swapglobal!(m, s, x)
end === Union{ErrorException, TypeError, UndefVarError}
@test Base.infer_exception_type((Module, Symbol, Float64)) do m, s, x
    replaceglobal!(m, s, 1, x)
end === Union{ErrorException, TypeError, UndefVarError}

# `isdefinedglobal` throws a `TypeError` for a non-`Bool` import flag or a non-`Symbol` order
@test Base.infer_return_type(() -> isdefinedglobal(@__MODULE__, :x, 1)) === Union{}
@test Base.infer_exception_type(() -> isdefinedglobal(@__MODULE__, :x, 1)) === TypeError
@test TypeError <: Base.infer_exception_type(() -> isdefinedglobal(@__MODULE__, :x, true, 1))
@test Base.infer_exception_type((Module, Symbol, Any)) do m, s, b
    isdefinedglobal(m, s, b)
end === Union{TypeError, UndefVarError}

# arguments that are a field of another argument, or the elements of a vector
@test Base.infer_exception_type(o -> getglobal(Core, :Int, o.value), (Some{Symbol},)) === ConcurrencyViolationError
@test Base.infer_return_type(v -> isdefined(Core, :Int, v...), (Vector{Symbol},)) === Bool
@test Base.infer_return_type(n -> Core.memorynew(Memory{Int}, n.value), (Some{Int},)) === Memory{Int}

# Issue #58257 - Hang in inference during BindingPartition resolution
module A58257
    module B58257
        const age = Base.get_world_counter()
        using ..A58257
        # World age here is N
    end
    using .B58257
    # World age here is N+1
    @eval f() = $(GlobalRef(B58257, :get!))
end

## The sequence of events is critical here.
A58257.get!      # Creates binding partition in A, N+1:∞
A58257.B58257.get!    # Creates binding partition in A.B, N+1:∞
Base.invoke_in_world(A58257.B58257.age, getglobal, A58257, :get!) # Expands binding partition in A through <N
@test Base.infer_return_type(A58257.f) == typeof(Base.get!) # Attempt to lookup A.B in world age N hangs

# global builtins with arguments of the wrong type, or the wrong number of arguments
let VS = Tuple{Vararg{Symbol}}, VI = Tuple{Vararg{Int}}
    CVE = ConcurrencyViolationError
    for (f, argtypes, rt, exct) in Any[
        (() -> getglobal(1, :x), (), Union{}, TypeError),
        ((x, s) -> getglobal(x, s), (Int, Symbol), Union{}, TypeError),
        ((m, s) -> getglobal(m, s), (Any, Symbol), Any, Union{TypeError, UndefVarError}),
        ((m, s) -> getglobal(m, s, :monotonic, 1), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> getglobal(m, :x, :monotonic, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> getglobal(m, xs...), (Module, VS), Any, Union{ArgumentError, CVE, TypeError, UndefVarError}),
        (() -> Core.get_binding_type(1, :x), (), Union{}, TypeError),
        (() -> Core.get_binding_type(Base, :pi), (), Core.TypeEgal{Any}, Union{}),
        ((x, s) -> Core.get_binding_type(x, s), (Int, Symbol), Union{}, TypeError),
        ((m, s) -> Core.get_binding_type(m, s), (Any, Symbol), Type, TypeError),
        ((m, s) -> Core.get_binding_type(m, s, 1), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> Core.get_binding_type(m, :x, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> Core.get_binding_type(m, xs...), (Module, VS), Type, Union{ArgumentError, TypeError}),
        (v -> setglobal!(1, :x, v), (Int,), Union{}, Union{ErrorException, TypeError}),
        ((x, s, v) -> setglobal!(x, s, v), (Int, Symbol, Int), Union{}, TypeError),
        ((m, s, v) -> setglobal!(m, s, v, :monotonic, 1), (Module, Symbol, Int), Union{}, ArgumentError),
        ((m, xs) -> setglobal!(m, :x, 1, :monotonic, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> setglobal!(m, xs...), (Module, VS), Any, Union{ArgumentError, CVE, ErrorException, TypeError}),
        (v -> swapglobal!(1, :x, v), (Int,), Union{}, TypeError),
        ((x, s, v) -> swapglobal!(x, s, v), (Int, Symbol, Int), Union{}, TypeError),
        ((m, s) -> swapglobal!(m, s), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> swapglobal!(m, :x, 1, :monotonic, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> swapglobal!(m, xs...), (Module, VS), Any, Union{ArgumentError, CVE, ErrorException, TypeError, UndefVarError}),
        ((m, s) -> setglobalonce!(m, s), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> setglobalonce!(m, :x, 1, :monotonic, :monotonic, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> setglobalonce!(m, xs...), (Module, VS), Bool, Union{ArgumentError, CVE, ErrorException, TypeError}),
        ((m, s) -> replaceglobal!(m, s, 1), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> replaceglobal!(m, :x, 1, 2, :monotonic, :monotonic, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> replaceglobal!(m, xs...), (Module, VS), Any, Union{ArgumentError, CVE, ErrorException, TypeError, UndefVarError}),
        (() -> isdefinedglobal(1, :x), (), Union{}, TypeError),
        ((x, s) -> isdefinedglobal(x, s), (Int, Symbol), Union{}, TypeError),
        ((m, s) -> isdefinedglobal(m, s), (Any, Symbol), Bool, Union{TypeError, UndefVarError}),
        ((m, s, o) -> isdefinedglobal(m, s, true, o), (Module, Symbol, Symbol), Bool, Union{CVE, UndefVarError}),
        ((m, s) -> isdefinedglobal(m, s, true, :not_an_order), (Module, Symbol), Bool, Union{CVE, UndefVarError}),
        ((m, s) -> isdefinedglobal(m, s, true, :unordered, 1), (Module, Symbol), Union{}, ArgumentError),
        ((m, xs) -> isdefinedglobal(m, :x, true, :unordered, 1, xs...), (Module, VI), Union{}, ArgumentError),
        ((m, xs) -> isdefinedglobal(m, xs...), (Module, VS), Bool, Union{ArgumentError, CVE, TypeError, UndefVarError}),
    ]
        @test Base.infer_return_type(f, argtypes) === rt
        @test Base.infer_exception_type(f, argtypes) === exct
    end
end

# Tests for `reformulate_globals_pass!`.
module ReformGlobals
    global g::Int = 0
    getg() = g
    setg!(v) = setglobal!(ReformGlobals, :g, v)
end
let readcode = code_typed(ReformGlobals.getg, ())[1][1].code,
    writecode = code_typed(ReformGlobals.setg!, (Int,))[1][1].code
    # the read is reformulated to a bare partition, with no `GlobalRef` left over
    @test any(x -> isa(x, Core.BindingPartition), readcode)
    @test !any(x -> isa(x, GlobalRef), readcode)
    # the store reformulates to `BindingPartition = value`, even though `global g::Int`
    # creates a one-world `PARTITION_KIND_DECLARED` partition just before the `= 0`
    # assignment: the write must resolve the typed-global partition.
    @test any(x -> Meta.isexpr(x, :(=)) && isa(x.args[1], Core.BindingPartition), writecode)
end
# The `load_consistent` bound must still span flag-only (`public`/`export`) partition
# changes, so adding an `export` does not needlessly invalidate the store.
module ReformGlobalsExport
    global g::Int = 0
    getg() = g
    setg!(v) = setglobal!(ReformGlobalsExport, :g, v)
    export g
end
let setg! = ReformGlobalsExport.setg!
    b = convert(Core.Binding, GlobalRef(ReformGlobalsExport, :g))
    exported_min = Base.lookup_binding_partition(Base.get_world_counter(), b).min_world
    writeci = code_typed(setg!, (Int,))[1][1]
    # store still reformulates
    @test any(x -> Meta.isexpr(x, :(=)) && isa(x.args[1], Core.BindingPartition), writeci.code)
    # and its validity spans back across the `export` flag-only partition boundary
    @test writeci.min_world < exported_min
end
# A user-inserted `BindingPartition` should get handled the same as `GlobalRef` in IR.
module ReformGlobalsSplice
    global gdecl::Int # declared but unassigned: reading it throws UndefVarError
end
let b = convert(Core.Binding, GlobalRef(ReformGlobalsSplice, :gdecl)),
    part = Base.lookup_binding_partition(Base.get_world_counter(), b),
    readpart = @eval function ()
        v = $(part)
        return v
    end
    effects = Base.infer_effects(readpart, ())
    @test !Compiler.is_consistent(effects)
    @test !Compiler.is_nothrow(effects)
    @test Base.infer_return_type(readpart, ()) == Int
    @test Base.infer_exception_type(readpart, ()) == UndefVarError
    @test_throws UndefVarError readpart()
end
# The partition queries may be handed a non-leaf (import) partition, whose restriction is
# another binding rather than a value or a declared type: the `Core.*_partition` builtins are
# ordinary functions, and a `Core.BindingPartition` can be spliced into hand-built code. Such
# an access is resolved by an import walk at the calling world, and inference has no edge to
# cover that walk, so it answers conservatively -- exactly as for an unresolved global read.
module ReformGlobalsImport
    module Inner
        export gi
        global gi::Int = 5
        const ci = identity
    end
    using .Inner
    import .Inner: ci
end
let b = convert(Core.Binding, GlobalRef(ReformGlobalsImport, :gi)),
    part = Base.lookup_binding_partition(Base.get_world_counter(), b),
    readpart = @eval function ()
        v = $(part)
        return v
    end
    @test !Compiler.is_leaf_partition(part)
    @test Compiler.partition_singleton(part) === nothing
    @test Compiler.partition_rt(part) === Any
    @test Compiler.partition_rt_widened(part) === Any
    @test Base.infer_return_type(readpart, ()) === Any
    @test Base.infer_exception_type(readpart, ()) === UndefVarError
    @test !Compiler.is_nothrow(Base.infer_effects(readpart, ()))
    @test readpart() === 5
end
# Inference does not walk an imported partition in value position -- it has no edge to
# cover the world-dependent walk -- so the callee stays dynamic even though the import
# currently resolves to a constant. It must still run.
let b = convert(Core.Binding, GlobalRef(ReformGlobalsImport, :ci)),
    part = Base.lookup_binding_partition(Base.get_world_counter(), b),
    callpart = @eval function (x)
        f = $(part)
        return f(x)
    end
    @test !Compiler.is_leaf_partition(part)
    @test Compiler.partition_singleton(part) === nothing
    @test callpart(42) === 42
end

# A read through an import still freezes its leaf, but as the call form carrying the source
# `GlobalRef`: a bare partition would name the module the binding was imported from in the
# `UndefVarError`, not the one the source asked for.
module ReformGlobalsImportName
    module Inner
        export gu
        global gu::Int          # declared, never assigned
    end
    using .Inner
    getgu() = gu
end
let code = code_typed(ReformGlobalsImportName.getgu, ())[1][1].code
    @test !any(x -> isa(x, Core.BindingPartition), code)
    @test any(code) do x
        Meta.isexpr(x, :call) && x.args[1] === GlobalRef(Core, :getglobal_partition) &&
            x.args[2] === QuoteNode(GlobalRef(ReformGlobalsImportName, :gu)) &&
            isa(x.args[3], QuoteNode) && isa(x.args[3].value, Core.BindingPartition)
    end
    # the frozen partition is still the leaf, so no import walk happens at run time
    part = only(x.args[3].value for x in code
                if Meta.isexpr(x, :call) && x.args[1] === GlobalRef(Core, :getglobal_partition))
    @test Compiler.is_leaf_partition(part)
    @test Base.partition_owner(part) === convert(Core.Binding, GlobalRef(ReformGlobalsImportName.Inner, :gu))
    # and the error names the module the source asked for, as the unoptimized read does
    err = try; ReformGlobalsImportName.getgu(); catch e; e; end
    @test err isa UndefVarError && err.var === :gu && err.scope === ReformGlobalsImportName
    err2 = try; getglobal(ReformGlobalsImportName, :gu); catch e; e; end
    @test err2 isa UndefVarError && err2.var === :gu && err2.scope === ReformGlobalsImportName
end
# The same read in operand position: an operand slot cannot hold a call, so the call form is
# inserted as its own statement and its value used, keeping the partition frozen.
module ReformGlobalsImportOperand
    module Inner
        export go
        global go::Int          # declared, never assigned
    end
    using .Inner
    useo() = identity(go)
end
let code = code_typed(ReformGlobalsImportOperand.useo, ())[1][1].code
    @test any(code) do x
        Meta.isexpr(x, :call) && x.args[1] === GlobalRef(Core, :getglobal_partition) &&
            x.args[2] === QuoteNode(GlobalRef(ReformGlobalsImportOperand, :go)) &&
            isa(x.args[3], QuoteNode) && isa(x.args[3].value, Core.BindingPartition)
    end
    err = try; ReformGlobalsImportOperand.useo(); catch e; e; end
    @test err isa UndefVarError && err.var === :go && err.scope === ReformGlobalsImportOperand
end
# An imported *constant* is always defined, so it has no error to misname and keeps the
# bare-partition form.
module ReformGlobalsImportConst
    module Inner
        export cu
        const cu = 42
    end
    using .Inner
    getcu() = cu
end
@test ReformGlobalsImportConst.getcu() === 42

# An atomic order inference cannot prove constant does not keep an access on the runtime
# path: it rides along on the reformulated node as an ordinary operand, which the
# `Core.*_partition` builtin validates exactly as the access it replaces would. Only the
# inlined access is given up (codegen falls back to a generic builtin call), not the frozen
# partition or its invalidation edge.
module ReformGlobalsOrder
    global g::Int = 0
    getg(o) = getglobal(ReformGlobalsOrder, :g, o)
    setg!(v, o) = setglobal!(ReformGlobalsOrder, :g, v, o)
    swapg!(v, o) = swapglobal!(ReformGlobalsOrder, :g, v, o)
    replaceg!(c, v, o, fo) = replaceglobal!(ReformGlobalsOrder, :g, c, v, o, fo)
    onceg!(v, o) = setglobalonce!(ReformGlobalsOrder, :g, v, o)
    definedg(o) = isdefinedglobal(ReformGlobalsOrder, :g, true, o)
    # a literal `nothing` operand: an invalid order, not an absent one
    @eval setgnothing!(v) = setglobal!(ReformGlobalsOrder, :g, v, $(nothing))
end
# the sole reformulated `Core.<name>` call in the optimized code of `f(tt...)`
function only_partition_call(@nospecialize(f), @nospecialize(tt::Tuple), name::Symbol)
    code = code_typed(f, tt)[1][1].code
    return only(x for x in code
                if Meta.isexpr(x, :call) && x.args[1] === GlobalRef(Core, name))
end
is_frozen_partition(@nospecialize x) = isa(x, QuoteNode) && isa(x.value, Core.BindingPartition)
let M = ReformGlobalsOrder
    # every access still freezes its partition, with the unproven order as an operand
    read = only_partition_call(M.getg, (Symbol,), :getglobal_partition)
    @test is_frozen_partition(read.args[3]) && read.args[4] === Core.Argument(2)
    store = only_partition_call(M.setg!, (Int,Symbol), :setglobal_partition)
    @test is_frozen_partition(store.args[2]) && store.args[4] === Core.Argument(3)
    swap = only_partition_call(M.swapg!, (Int,Symbol), :swapglobal_partition)
    @test is_frozen_partition(swap.args[2]) && swap.args[4] === Core.Argument(3)
    repl = only_partition_call(M.replaceg!, (Int,Int,Symbol,Symbol), :replaceglobal_partition)
    @test is_frozen_partition(repl.args[2]) && repl.args[5] === Core.Argument(4) &&
        repl.args[6] === Core.Argument(5)
    once = only_partition_call(M.onceg!, (Int,Symbol), :setglobalonce_partition)
    @test is_frozen_partition(once.args[2]) && once.args[4] === Core.Argument(3)
    defined = only_partition_call(M.definedg, (Symbol,), :isdefinedglobal_partition)
    @test is_frozen_partition(defined.args[2]) && defined.args[3] === Core.Argument(2)
    # a `nothing` order is carried as an order, not mistaken for an absent argument
    setnothing = only_partition_call(M.setgnothing!, (Int,), :setglobal_partition)
    @test is_frozen_partition(setnothing.args[2]) && setnothing.args[4] === QuoteNode(nothing)
    # and every forwarded order is validated as the access it replaced would validate it
    @test M.getg(:acquire) === 0
    @test_throws ConcurrencyViolationError M.getg(:not_atomic)
    @test_throws TypeError M.getg(1)
    @test M.setg!(3, :release) === 3
    @test M.getg(:monotonic) === 3
    @test_throws ConcurrencyViolationError M.setg!(4, :acquire)
    @test_throws TypeError M.setg!(4, 1)
    @test_throws TypeError M.setgnothing!(4)
    @test M.swapg!(4, :acquire_release) === 3
    @test M.replaceg!(4, 5, :acquire_release, :monotonic) === (old = 4, success = true)
    @test !M.onceg!(6, :release)
    @test M.definedg(:acquire)
    @test_throws ConcurrencyViolationError M.definedg(:not_atomic)
    @test M.getg(:acquire) === 5
end

# `modifyglobal!` reformulates like the other stores, in both the plain call form and the
# `:invoke_modify` form the inliner gives it: the module and name become the frozen partition,
# and an `:invoke_modify` keeps the reduce function's code instance so codegen still calls the
# specialized op. A store that does not resolve names no partition, so it is left alone.
module ReformGlobalsModify
    module Inner
        export mi
        global mi::Int = 0
    end
    using .Inner                # a store to `mi` is an error, so it never resolves
    global g::Int = 0
    addg!(v) = modifyglobal!(ReformGlobalsModify, :g, +, v)
    addmi!(v) = modifyglobal!(ReformGlobalsModify, :mi, +, v)
    addgop!(op, v) = modifyglobal!(ReformGlobalsModify, :g, op, v)
end
# the callee is the `GlobalRef` the reformulation writes, or the builtin itself for a call
# whose callee inlining already resolved
is_modify_partition_callee(@nospecialize callee) =
    callee === GlobalRef(Core, :modifyglobal_partition) || callee === Core.modifyglobal_partition
is_modify_partition_call(@nospecialize x) =
    iscall(is_modify_partition_callee, x) ||
    (Meta.isexpr(x, :invoke_modify) && is_modify_partition_callee(x.args[2]))
# the sole reformulated modify statement in the optimized code of `f(tt...)`
only_modify_call(@nospecialize(f), @nospecialize(tt::Tuple)) =
    only(x for x in code_typed(f, tt)[1][1].code if is_modify_partition_call(x))
let M = ReformGlobalsModify
    # a constant reduce function is statically dispatched, so the node keeps its code
    # instance, and the resolved store names the frozen partition
    inv = only_modify_call(M.addg!, (Int,))
    @test Meta.isexpr(inv, :invoke_modify) && isa(inv.args[1], Core.CodeInstance)
    @test is_frozen_partition(inv.args[3]) && inv.args[5] === Core.Argument(2)
    # a store that does not resolve is left on the runtime path, code instance and all
    unrescode = code_typed(M.addmi!, (Int,))[1][1].code
    unres = only(x for x in unrescode if Meta.isexpr(x, :invoke_modify))
    @test !any(is_modify_partition_call, unrescode)
    @test isa(unres.args[1], Core.CodeInstance)
    # a reduce function that is not statically dispatched has no code instance, so the store
    # reformulates as a plain call
    dyn = only_modify_call(M.addgop!, (Any,Int))
    @test Meta.isexpr(dyn, :call) && is_frozen_partition(dyn.args[2])
    # and each form runs, enforcing the declared type as `modifyglobal!` does
    @test Base.infer_return_type(M.addg!, (Int,)) === Pair{Int,Int}
    @test M.addg!(2) === (0 => 2)
    # the resolved store records exactly one edge to the binding it froze
    b = convert(Core.Binding, GlobalRef(M, :g))
    @test count(==(b), collect(Base.method_instance(M.addg!, (Int,)).cache.edges)) == 1
    @test M.addgop!(+, 5) === (2 => 7)
    @test M.addgop!(-, 7) === (7 => 0)
    @test_throws TypeError M.addgop!((_, _) -> 1.5, 1)
    @test_throws "cannot assign a value to imported variable" M.addmi!(1)
    @test M.Inner.mi === 0
    # the builtin is modeled by `abstract_modifyop!`, like `modifyglobal!`: it takes the
    # declared type from the frozen partition, and its reduce function is inlined the same
    # way (so a hand-written call becomes an `:invoke_modify` too)
    callpart = @eval v -> Core.modifyglobal_partition($(QuoteNode(inv.args[3].value)), +, v)
    @test Base.infer_return_type(callpart, (Int,)) === Pair{Int,Int}
    @test Meta.isexpr(only_modify_call(callpart, (Int,)), :invoke_modify)
    @test callpart(3) === (0 => 3)
    @test M.g === 3
end

# There should be exactly one edge to `g`, even though it is referenced twice.
module ReformGlobalsEdges
    global g::Int = 0
    getgg() = g + g
end
let f = ReformGlobalsEdges.getgg
    @test f() === 0
    ci = Base.method_instance(f, ()).cache
    b = convert(Core.Binding, GlobalRef(ReformGlobalsEdges, :g))
    @test count(==(b), collect(ci.edges)) == 1
end

function tt57873(a::Vector{String}, pref)
    ret = String[]
    for j in a
        append!(ret, tt57873(a[2:end], (pref..., "")))
    end
    return ret
end
let code = Compiler.typeinf_ext_toplevel(Any[Core.svec(Any,Tuple{typeof(tt57873),Vector{String},Tuple{String}})], [Base.get_world_counter()], false, false)[1]
    @test !isempty(code)
    ## If we were to run trim here, we should fail with:
    #    Verifier error #1: unresolved invoke from statement tt57873(::Vector{String}, ::Tuple{String, String})::Vector{String}
    #Stacktrace:
    # [1] tt57873(a::Vector{String}, pref::Tuple{String})
    #   @ Main REPL[1]:4
end

# `--compile=all` compiles the generic fallback of each method, also if it has static parameters
generic_fallback(x) = x
generic_fallback_sparams(x::Vector{T}) where {T} = T
for f in (generic_fallback, generic_fallback_sparams)
    mi = ccall(:jl_get_unspecialized, Any, (Any,), only(methods(f)))::Core.MethodInstance
    code = Compiler.typeinf_ext_toplevel(Any[mi], [Base.get_world_counter()], false, false)[1]
    @test any(ci -> ci isa Core.CodeInstance && Compiler.get_ci_mi(ci) === mi, code)
end

function ss57873(a::Vector{String}, pref)
    ret = String[]
    for j in a
        append!(ret, ss57873(a[2:end], (pref..., "")))
    end
    return ret
end
@test ss57873(["a", "b", "c"], ("",)) == String[]

@test Base.infer_return_type((Module,Symbol,Vector{Any})) do m, n, xs
    getglobal(m, n, xs...)
end <: Any
@test Base.infer_return_type((Module,Symbol,Any,Vector{Any})) do m, n, v, xs
    setglobal!(m, n, v, xs...)
end <: Any
@test Base.infer_return_type((Module,Symbol,Vector{Any})) do m, n, xs
    isdefinedglobal(m, n, xs...)
end <: Bool
@test Base.infer_return_type((Module,Symbol,Vector{Any})) do m, n, xs
    Core.get_binding_type(m, n, xs...)
end <: Type

# issue #59269
function haskey_inference_test()
    kwargs = Core.compilerbarrier(:const, Base.pairs((; item = false)))
    return haskey(kwargs, :item) ? nothing : Any[]
end
@inferred haskey_inference_test()

# JuliaLang/julia#55548: invalidate stale slot wrapper types in `ssavaluetypes`
_issue55548_proj1(a, b) = a
function issue55548(a)
    a = Base.inferencebarrier(a)::Union{Int64,Float64}
    if _issue55548_proj1(isa(a, Int64), (a = Base.inferencebarrier(1.0)::Union{Int64,Float64}; true))
        return a
    end
    return 2
end
@test Float64 <: Base.infer_return_type(issue55548, (Int,))
@test issue55548(Int64(0)) === 1.0

# a `Conditional` on a since-reassigned slot must not be forwarded to const-prop as a
# constraint on the slot's new value
_stale_cond_pair(a, b) = (a, b)
stale_cond1(c, n) = (h = (c && n === nothing); n = 1; _stale_cond_pair(n, h)[2] ? 1 : "")
stale_cond2(n) = (h = n isa Nothing; n = 1; _stale_cond_pair(n, h)[2] ? 1 : "")
stale_cond3(n) = _stale_cond_pair(n === nothing, (n = 1; n))[1] ? 1 : ""
@test Base.infer_return_type(stale_cond1, (Bool, Nothing)) == Union{Int, String}
@test Base.infer_return_type(stale_cond2, (Union{Nothing,Int},)) == Union{Int, String}
@test Base.infer_return_type(stale_cond3, (Union{Nothing,Int},)) == Union{Int, String}
@test stale_cond1(true, nothing) === 1
# nor be applied to the slot's new value by the `Core.ifelse` refinement for builtins
stale_cond4(n, m) = (h = n isa Int; n = m; Core.ifelse(h, n, 0))
@test Base.infer_return_type(stale_cond4, (Union{Nothing,Int}, Union{Nothing,Int})) == Union{Nothing, Int}
@test stale_cond4(1, nothing) === nothing

# JuliaLang/julia#64183: a slot wrapper must not apply to a later value of its slot
# when control flow returns to the definition that the wrapper was formed for
struct C64183 end
struct Box64183
    x::Any
end
function issue64183(a, b)
    was_c = false
    result = false
    for element in (a, b)
        result = was_c && element isa String
        was_c = element isa C64183
    end
    return result
end
@test issue64183(C64183(), "y")
function stale_alias64183(bs, n)
    local v
    i = 1
    for b in bs
        if i > 1 && v === n
            return b.x
        end
        v = b.x
        i += 1
    end
    return nothing
end
@test Base.infer_return_type(stale_alias64183, (Vector{Box64183}, Int)) == Any
function stale_merge64183(xs, flag)
    was_c = false
    i = 1
    if flag
        x = xs[1]
    else
        x = xs[2]
    end
    while i < length(xs)
        was_c && return x
        was_c = x isa C64183
        i += 1
        x = xs[i]
    end
    return nothing
end
@test Base.infer_return_type(stale_merge64183, (Vector{Any}, Bool)) == Any
function stale_try64183(xs)
    was_c = false
    for x in xs
        try
            was_c && return x
            was_c = x isa C64183
            length(xs) > 1 && error()
        catch
        end
    end
    return nothing
end
@test Base.infer_return_type(stale_try64183, (Vector{Any},)) == Any
function stale_assign64183(a::Union{C64183,String}, b::Union{C64183,String}, c::Union{C64183,String})
    was_c = false
    result = false
    element = a
    for i in 1:3
        v = Core.ifelse(was_c, element, C64183())
        result = v isa String
        if i == 1
            element = b
            was_c = false
        else
            element, was_c = c, element isa C64183
        end
    end
    return result
end
@test stale_assign64183("a", C64183(), "s")
function stale_entry64183(a, b, flag)
    if flag
        x = a
        c = x isa Int
        x = b
    else
        x = b
        c = false
    end
    return c ? x : 0
end
@test Base.infer_return_type(stale_entry64183, (Union{Nothing,Int}, Union{Nothing,Int}, Bool)) == Union{Nothing,Int}
function flag_loop64183(xs)
    x = xs[1]
    flag = x isa Int
    i = 1
    s = 0
    while i < length(xs)
        if flag
            s += x
        end
        i += 1
        x = xs[i]
        flag = x isa Int
    end
    return s
end
@test Base.infer_return_type(flag_loop64183, (Vector{Any},)) == Int
function flag_branches64183(cond, a, b)
    if cond
        x = a
        flag = x isa Int
    else
        x = b
        flag = x isa Int
    end
    return flag ? x : 0
end
@test Base.infer_return_type(flag_branches64183, (Bool, Union{Nothing,Int}, Union{Nothing,Int})) == Int
function flag_branch64183(cond, a)
    x = nothing
    flag = false
    if cond
        x = a
        flag = x isa Int
    end
    return flag ? x : 0
end
@test Base.infer_return_type(flag_branch64183, (Bool, Union{Nothing,Int})) == Int
function alias_branches64183(b1::AliasableField{Union{Int,String}}, b2::AliasableField{Union{Int,String}}, c::Bool)
    if c
        y = b1
        x = getfield(y, :f)
    else
        y = b2
        x = getfield(y, :f)
    end
    if (x::Union{Int,String}) isa Int
        return getfield(y, :f)
    end
    return 0
end
let T = AliasableField{Union{Int,String}}
    @test Base.infer_return_type(alias_branches64183, (T, T, Bool)) == Int
end

# issue #60883: conditional propagation through wrapper functions
mutable struct A60883
    a::Int
end
inner60883(a, b) = iszero(a.a) && !b
outer60883(a, b) = inner60883(a, b)
function issue60883()
    a = A60883(0)
    b = iszero(a.a)
    if outer60883(a, b) else end
    return b  # should not be narrowed to Const(false)
end
@test issue60883() === true

throwconditional(c, x) = c ? throw(x isa Int) : throw(x isa Float64)
@test Base.infer_exception_type((Bool, Any)) do c, x
    throwconditional(c, x)
end == Bool

# A frame owned by another inference cache must not trigger sourceless cached-edge reuse.
recursed_edge_cache_owner61177(x::Int) = x + 1
let
    world = Base.get_world_counter()
    owner_a, owner_b = Ref(nothing), Ref(nothing)
    interp_a = Compiler.NativeInterpreter(world;
        inf_params=Compiler.InferenceParams(; cache_owner=owner_a))
    interp_b = Compiler.NativeInterpreter(world;
        inf_params=Compiler.InferenceParams(; cache_owner=owner_b))
    target_mi = Base.method_instance(recursed_edge_cache_owner61177, (Int,))
    target_ci = Core.CodeInstance(target_mi, owner_b, Int, Any,
        nothing, nothing, zero(Int32), UInt(1), typemax(UInt), zero(UInt32),
        nothing, nothing, Core.svec())
    Compiler.code_cache(interp_b)[target_mi] = target_ci

    caller = Compiler.InferenceState(
        Compiler.InferenceResult(target_mi, Compiler.typeinf_lattice(interp_a)),
        :global, interp_a)
    Compiler.add_curr_ssaflag!(caller, Compiler.IR_FLAG_INLINE)
    reinferred = Compiler.abstract_call_method(interp_b, target_mi.def, target_mi.specTypes,
        Core.svec(), false, Compiler.StmtInfo(true, false), caller)
    @test !isready(reinferred)
    @test caller.callstack[end].cache_mode == Compiler.CACHE_MODE_LOCAL
end

# issue #61177: effects of a recursive `@inline` function must not degrade on re-inference
f61177(@nospecialize x) = x isa Int ? @inline(f61177(x + 1)) + x : 0
let eff = Base.infer_effects(f61177)
    @test Compiler.is_consistent(eff)
    @test Compiler.is_effect_free(eff)
    @test Compiler.is_nothrow(eff)
    @test !Compiler.is_terminates(eff)
    @test eff == Base.infer_effects(f61177)
end

# issue #60715
let
    f() = 1; f(_, x...) = (0, f(x...))
    @test f(1, 2, 3) == (0, (0, (0, 1)))
end

# aviatesk/JETLS.jl/issues/618
Base.@nospecializeinfer function jetls618(a, @nospecialize(rest...))
    if a > 0
        z = a + length(rest)
    else
        z = 0
    end
    println(z)
    return z
end
@test Base.infer_return_type() do
    jetls618(1,2,3), jetls618(1,2,3,4)
end == Tuple{Int,Int}

# issue #64985: preserve constant varargs when only a fixed argument is nospecialized
Base.@nospecializeinfer f64985(@nospecialize(x), ys...) = Any[y for y in ys]
@test (() -> f64985(0, 1, 2, 3, 4))() == Any[1, 2, 3, 4]

# issue #60252
f60252(f, nt::NamedTuple) = NamedTuple{keys(nt)}(f(v) for v in values(nt))
@inferred f60252(identity, (a=1, b=2))
f60252_2(t::Tuple) = NamedTuple{(:a, :b), typeof(t)}(t)
@test Base.infer_return_type(f60252_2, (Tuple{Vararg{Int64}},)) == @NamedTuple{a::Int64, b::Int64}
f60252_3(::Type{T}) where {T<:Tuple{Any}} = NamedTuple{(), T}(())
@test Base.infer_return_type(f60252_3, (Type{T} where T<:Tuple{Any},)) === Union{}

# perform post const-prop' concrete evaluation when effects are further improved by const-prop'
@noinline function concrete_eval_eligible_if_false(x::Float64, n::Int, y::Bool)
    if y # this prevents initial concrete-evaluation
        println("x = ", x)
    end
    s = 0.0
    Base.@assume_effects :terminates_locally for i = 1:n
        s += sin(x)
    end
    return s
end
@test Base.infer_return_type() do
    Val(concrete_eval_eligible_if_false(42., 5, false) == 5sin(42.))
end == Val{true}

# Const-prop' `PartialStruct` of well-formed types that are `!isconcretedispatch`:
# Test with an example using `OpaqueClosure`, which would be represented as `PartialOpaque`,
# which will be a field of `PartialStruct` representing `Some`. Here, since this `oc` has
# untyped argument types, the return type cannot be derived by eager inference in the
# current OC framework, so inference will fail unless `PartialOpaque` is propagated all the
# way to `call_someoc`.
call_someoc(some, x) = some.value(x)
@test Base.infer_return_type() do
    oc = Base.Experimental.@opaque x -> 2x
    call_someoc(Some(oc), 1)
end == Int
# A somewhat artificial example, but a test case that exercises the above code path without
# using `OpaqueClosure`
struct UntypedBoxWithParam{T}
    x::Some{Any}
    UntypedBoxWithParam{T}(x) where T = new{T}(Some{Any}(x))
end
readbox(box::UntypedBoxWithParam) = box.x.value
@test Base.infer_return_type((Type,Int)) do T, x
    readbox(UntypedBoxWithParam{T}(x))
end == Int

# issue #65408: `PartialStruct` of a `NamedTuple` whose names are not known
# must not treat a `Symbol` field access as an access to a nonexistent field
@noinline unknown_names65408() = Base.inferencebarrier((:a, :b))::Tuple{Symbol,Symbol}
function getfield65408()
    nt = NamedTuple{unknown_names65408()}((rand(), 1.0))
    return nt.a
end
@test Base.infer_return_type(getfield65408, ()) == Float64
let 𝕃 = Compiler.fallback_lattice
    nt = Compiler.PartialStruct(𝕃, NamedTuple{N,Tuple{Float64,Float64}} where N,
        Union{Nothing,Bool}[false, false], Any[Float64, Const(1.0)])
    @test Compiler.getfield_tfunc(𝕃, nt, Const(:a)) == Float64
    @test Compiler.getfield_tfunc(𝕃, nt, Const(2)) == Const(1.0)
    @test Compiler.getfield_tfunc(𝕃, nt, Const(3)) === Union{}
    nt = Compiler.PartialStruct(𝕃, NamedTuple{(:a,:b),T} where T<:Tuple{Int,Float64},
        Union{Nothing,Bool}[false, false], Any[Int, Const(1.0)])
    @test Compiler.getfield_tfunc(𝕃, nt, Const(1)) == Int
    @test Compiler.getfield_tfunc(𝕃, nt, Const(:b)) == Const(1.0)
    @test Compiler.getfield_tfunc(𝕃, nt, Const(:c)) === Union{}
end

# A constructor call where one argument is `Any`-typed forces the corresponding
# sparam (M) to be unresolved. Inference must still tighten the *other* sparam
# (B) from its declared `<:Tuple` to `<:Tuple{Vector}`.
module NestedTVarSPtype
struct ParamStruct{N,M,A<:Tuple,B<:Tuple,C<:Tuple}
    output_size::NTuple{N,Int}
    temparray_size::NTuple{M,Int}
    output_indices::A
    temparray_indices::B
    data_indices::C
end
mk(tempinds::Vector, tempsize) =
    ParamStruct((1,), (tempsize,), (Colon(),), (tempinds,), (1:1,))
end # module NestedTVarSPtype
let rt = Base.infer_return_type(NestedTVarSPtype.mk, (Vector, Any))
    @test rt <: (NestedTVarSPtype.ParamStruct{1, 1, Tuple{Colon}, B, Tuple{UnitRange{Int}}} where B<:Tuple{Vector})
end

# a static parameter can be a value that is not a type, like `:a`, if its bound allows another one that can
sparam_bounded_by_sparam(::Val{X}, ::Val{S}) where {S, X<:(Union{S, Vector{T}} where T)} = X
@test Base.infer_return_type(sparam_bounded_by_sparam, (Val, Val)) === Any

# `Compiler.return_type` on an `OpaqueClosure` should model the declared
# return type stored in the OC type without inspecting the OC source.
@test Base.infer_return_type() do
    oc = Base.Experimental.@opaque Tuple{Int}->Real x -> 2x
    Compiler.return_type(oc, Tuple{Int})
end == Core.TypeEgal{Real}
# When the OC is still a `PartialOpaque`, but its declared return type parameter is
# not exact, do not use the source to recover the runtime-selected OC type.
@test Base.infer_return_type() do
    oc = Base.Experimental.@opaque x::Int -> 2x
    Compiler.return_type(oc, Tuple{Int})
end == Type
@test Base.infer_return_type((Core.OpaqueClosure{Tuple{Int},Real},)) do oc
    Compiler.return_type(oc, Tuple{Int})
end == Core.TypeEgal{Real}
@test Base.infer_return_type((Core.OpaqueClosure{Tuple{Int},<:Real},)) do oc
    Compiler.return_type(oc, Tuple{Int})
end == Type{<:Real}
@test Base.infer_return_type((Core.OpaqueClosure{Tuple{Int},Real},)) do oc
    Compiler.return_type(oc, Tuple{String})
end == Type{Union{}}

# `return_type_tfunc` should bail out (rather than crash inference) when the queried
# signature has no function type to model
@test Base.infer_return_type() do
    Compiler.return_type(Tuple{Vararg{Any}})
end == Type
@test Base.infer_return_type() do
    Compiler.return_type(Tuple)
end == Type

@test Compiler._return_type(Compiler.NativeInterpreter(), Tuple{typeof(Core.current_scope)}) === Any

@test Base.infer_return_type(Core.task_result_type, (Task,)) === Type
task_returner() = Task(() -> "hello")
@test Base.infer_return_type((typeof(task_returner),)) do f
    Core.task_result_type(f())
end === Core.TypeEgal{String}
@test Base.infer_return_type((typeof(task_returner),)) do f
    fetch(f())
end === String
@test Base.infer_return_type((Int,)) do i
    fetch(Threads.@spawn sin(i))
end === Float64

# Unknown splats must be handled conservatively, while a fixed invoke target remains precise.
splatted_task_inference(xs::Tuple) = Core._task(xs...)
@test Base.infer_return_type(splatted_task_inference, (Tuple,)) === Task
splatted_task_invalid_size(rest::Tuple) = Core._task(identity, "invalid", rest...)
@test Base.infer_return_type(splatted_task_invalid_size, (Tuple,)) === Union{}
splatted_task_target() = 42
splatted_task_target(xs...) = xs
function splatted_task_invoke(@nospecialize(rest::Tuple))
    targets = (Tuple{Vararg}, rest...)
    t = Core._task(splatted_task_target, 0, targets...)
    t.donenotify = Base.ThreadSynchronizer()
    return fetch(schedule(t))
end
@test Base.infer_return_type(splatted_task_invoke, (Tuple,)) === Tuple{}

# `invoke` with a signature narrower than the method signature must keep the
# runtime `TypeError` check: the call is neither `nothrow` nor inlinable unless
# the argument types are known to satisfy the requested signature.
invoke_narrower_target(::Integer) = 1
invoke_narrower(x::Integer) = invoke(invoke_narrower_target, Tuple{Int}, x)
invoke_covered(x::Int) = invoke(invoke_narrower_target, Tuple{Integer}, x)
@testset "invoke with a signature narrower than the method signature" begin
    @test Base.infer_return_type(invoke_narrower, (Integer,)) === Int
    @test Base.infer_exception_type(invoke_narrower, (Integer,)) === TypeError
    @test !Compiler.is_nothrow(Base.infer_effects(invoke_narrower, (Integer,)))
    @test !fully_eliminated(invoke_narrower, (Integer,))
    @test_throws TypeError invoke_narrower(big(1))
    @test invoke_narrower(1) === 1
    # when the argument types are known to satisfy the requested signature,
    # the call is still fully covered
    @test Base.infer_exception_type(invoke_covered, (Int,)) === Union{}
    @test Compiler.is_nothrow(Base.infer_effects(invoke_covered, (Int,)))
    @test fully_eliminated(invoke_covered, (Int,); retval=1)
end

# JuliaLang/julia#63351: merging vararg-tuple `PartialStruct`s must keep the trailing `Vararg`
issue63351(c, xs) = c ? (1, :a, xs...) : (2, :a, xs...)
@testset "tmerge of vararg-tuple `PartialStruct`s" begin
    @test Base.infer_return_type(issue63351, (Bool, Vector{Any})) == Tuple{Int, Symbol, Vararg{Any}}
    @test issue63351(true, Any[3]) === (1, :a, 3)
end

# JuliaLang/julia#62057: the trailing `Vararg` of a `PartialStruct` is not a lattice element
struct Issue62057A; x::Tuple{Vararg{Vector{T} where T<:Real}}; end
struct Issue62057B; x::Tuple{Vararg{Vector{S} where S<:Real}}; end
issue62057_merge(c, a, b, n) = first(c ? ((1, a.x...), 2) : ((1, b.x...), n))
issue62057_return(xs) = (TypeVar(:T), xs...)
@testset "trailing `Vararg` of a `PartialStruct`" begin
    @test Base.infer_return_type(issue62057_merge, (Bool, Issue62057A, Issue62057B, Int)) ==
        Tuple{Int, Vararg{Vector{T} where T<:Real}}
    @test Base.infer_return_type(issue62057_return, (Vector{Int},)) == Tuple{TypeVar, Vararg{Int}}
end

# irinterp must visit every reachable block even when block numbers are not in
# topological order: once constant folding kills the fall-through path into a join
# block, that block may be reachable only through a jump from a higher-numbered block (#63136)
struct IRInterpScanDual{V}
    value::V
    partial::V
end
Base.one(x::IRInterpScanDual{V}) where {V} = IRInterpScanDual(one(V), zero(V))
Base.:*(x::IRInterpScanDual, y::IRInterpScanDual) = IRInterpScanDual(x.value*y.value, x.partial*y.value + y.partial*x.value)
Base.:*(x::IRInterpScanDual, y::Int) = IRInterpScanDual(x.value*y, x.partial*y)
@inline function Base.:^(x::IRInterpScanDual, y::Int)
    v = x.value
    p = (y == 0 || x.partial == 0) ? x.partial * 0 : x.partial * y * v^(y-1)
    return IRInterpScanDual(v^y, p)
end
@inline irinterp_scan_derivative(f, x) = f(IRInterpScanDual(x, one(x))).partial
irinterp_scan_square(t) = t^2
irinterp_scan_d1(t) = irinterp_scan_derivative(irinterp_scan_square, t)
irinterp_scan_d2(t) = irinterp_scan_derivative(irinterp_scan_d1, t)
@test Base.infer_return_type(irinterp_scan_d2, (Int,)) === Int
@test irinterp_scan_d2(2) == 2

# irinterp removes one of the two entries of a loop that contains a `catch` block
@noinline irinterp_loop_op(n::Int) = n > 100 ? throw(DomainError(n)) : n - 1
Base.@assume_effects :terminates_locally @inline function irinterp_two_entry_loop(b::Bool, n::Int)
    b && @goto body
    @goto check
    @label body
    try
        n = irinterp_loop_op(n)
    catch
        n = 3
    end
    @label check
    n -= 1
    n > 0 && @goto body
    return n
end
@test Base.infer_return_type(n -> irinterp_two_entry_loop(false, n), (Int,)) === Int

# irinterp must handle the `UpsilonNode`s that store `v` for the `catch` block: with `flag = false`
# and a constant `x`, `v` is undefined before the `try`, `v = 1` is dead code, and `v = x` stores a
# constant
@inline function irinterp_try(flag::Bool, x::Int, y::Int)
    flag && (v = 0)
    try
        div(1, y)
        flag && (v = 1)
        v = x
        div(1, y - 1)
    catch
        return @isdefined(v) ? v : -2
    end
    return -1
end
irinterp_try_caller(y) = irinterp_try(false, 41, y)
# the same after a loop, for which irinterp needs more than one scan
Base.@assume_effects :terminates_locally @inline function irinterp_try_loop(flag::Bool, x::Int, y::Int)
    while y > 2
        y -= 1
    end
    return irinterp_try(flag, x, y)
end
irinterp_try_loop_caller(y) = irinterp_try_loop(false, 41, y)
for f in (irinterp_try_caller, irinterp_try_loop_caller)
    ir = only(Base.code_ircode(f, (Int,)))[1]
    @test any(stmt -> isa(stmt, PhiCNode), ir.stmts.stmt) # inlined
    Compiler.verify_ir(ir)
    @test map(f, (0, 1, 2)) == (-2, 41, -1)
end

# irinterp must keep splats precise after the optimizer turns them into `Core.svec` calls
const SPLAT_SVEC_NAMES = ntuple(i -> Symbol(:a, i), 33)
@inline splat_svec_inner(names, vals...) = NamedTuple{names}(vals)
@inline splat_svec_outer(names, vals::Tuple) = splat_svec_inner(names, vals...)
splat_svec_caller(vals) = splat_svec_outer(SPLAT_SVEC_NAMES, vals)
@test Base.infer_return_type(splat_svec_caller, (NTuple{33,Int},)) === NamedTuple{SPLAT_SVEC_NAMES, NTuple{33,Int}}

# a reference at a non-constant index of a constant `MemoryRef` is not that constant
const memoryref_at_const = Core.memoryrefnew(Memory{Int}(undef, 4))
memoryref_at_offset(i::Int) = Core.memoryrefoffset(Core.memoryrefnew(memoryref_at_const, i, true))
@test Compiler.builtin_tfunction(Compiler.NativeInterpreter(), Core.memoryrefnew,
    Any[Core.Const(memoryref_at_const), Int, Core.Const(true)], nothing) === MemoryRef{Int}
@test memoryref_at_offset(3) == 3

# Nested splatting over a `Vararg` of empty containers
apply_empty_vararg_callee(xs...) = length(xs)
apply_empty_vararg(t) = apply_empty_vararg_callee((t...)...)
@test Base.infer_return_type(apply_empty_vararg, (Tuple{Vararg{Tuple{}}},)) == Int

# a slot reassigned on a path that jumps back between the load and the check is not narrowed
function reassigned_before_typeassert(x, y, b::Bool, c::Bool)
    Core.typeassert(x, begin
        b && @goto replace
        @label check
        Int
    end)
    c && return x
    return x
    @label replace
    x = y
    @goto check
end
function reassigned_in_try_before_typeassert(x, y, b::Bool, c::Bool)
    Core.typeassert(x, begin
        b && @goto replace
        @label check
        Int
    end)
    c && return x
    return x
    @label replace
    try
        x = y
        error("fail")
    catch
        @goto check
    end
end
@test Base.infer_return_type(reassigned_before_typeassert, (Int, Float64, Bool, Bool)) == Union{Int, Float64}
@test Base.infer_return_type(reassigned_in_try_before_typeassert, (Int, Float64, Bool, Bool)) == Union{Int, Float64}
function reassigned_after_typeassert_in_loop(x::Int, y::Float64)
    n = 0
    Core.typeassert(x, begin
        @label again
        Int
    end)
    z = x
    x = y
    n += 1
    n < 2 && @goto again
    return z
end
@test Base.infer_return_type(reassigned_after_typeassert_in_loop, (Int, Float64)) == Union{Int, Float64}
# ... while a check that spans blocks still narrows the slot
@test Base.infer_return_type((Union{Int,Nothing}, Bool)) do x, c
    x = x
    Core.typeassert(x, c ? Int : Int)
    x
end == Int
@test Base.infer_return_type((Union{Int,Nothing}, Bool)) do x, c
    x = x
    Core.typeassert(x, try
        c || error("fail")
        Int
    catch
        Int
    end)
    x
end == Int
function reassigned_after_assigning_typeassert(x::Int, y::Float64, n::Int)
    Core.typeassert(begin
        x = identity(x)
    end, begin
        @label check
        Int
    end)
    n <= 0 && return x
    x = y
    n -= 1
    @goto check
end
@test Base.infer_return_type(reassigned_after_assigning_typeassert, (Int, Float64, Int)) == Union{Int, Float64}
# an assignment in an earlier `try` or in dead code does not stop the narrowing
@test Base.infer_return_type((Union{Int,Nothing}, Bool)) do x, c
    try
        x = identity(x)
    catch
        return 0
    end
    Core.typeassert(x, try
        c || error("fail")
        Int
    catch
        Int
    end)
    x
end == Int
function assigned_in_dead_code_before_typeassert(x, c::Bool)
    x = x
    Core.typeassert(x, begin
        @label check
        c ? Int : Int
    end)
    return x
    x = nothing
    @goto check
end
@test Base.infer_return_type(assigned_in_dead_code_before_typeassert, (Union{Int,Nothing}, Bool)) == Int
# a slot assigned from a value still narrows when the slot the value was loaded from does not
function reassigned_load_assigned_copy(x)
    if isa(begin y = x end, begin x = nothing; Int end)
        return y
    end
    return 0
end
@test Base.infer_return_type(reassigned_load_assigned_copy, (Any,)) == Int
@test reassigned_load_assigned_copy(1.5) === 0

# a callee that assigns its argument slot says nothing about the argument of the caller
const reassigned_argument_ref = Ref(true)
function gen_reassigned_argument(world::UInt, source, _, x)
    ci = make_codeinfo(Any[
        Expr(:(=), SlotNumber(2), 1),
        Expr(:call, getindex, GlobalRef(@__MODULE__, :reassigned_argument_ref)),
        ReturnNode(SSAValue(2)),
    ]; slottypes=Any[Any, Any])
    ci.slotnames = Symbol[:var"#self#", :x]
    ci.nargs = 2
    ci.isva = false
    ci
end
@eval function reassigned_argument(x)
    $(Expr(:meta, :generated, gen_reassigned_argument))
    $(Expr(:meta, :generated_only))
end
reassigned_argument_caller(x) = reassigned_argument(x) ? x + 10 : 0
@test reassigned_argument_caller(3) === 13

# In a recursive cycle, the type of a call can become `Union{}` only after inference went on to the
# code after it. This code has to be marked as unreachable then, in the same block and in later ones.
@newinterp UnreachableInterp
function Compiler.optimize(interp::UnreachableInterp, opt::Compiler.OptimizationState, caller::Compiler.InferenceResult)
    (; cfg, src, unreachable) = opt
    reached, worklist = BitSet(), Int[1]
    while !isempty(worklist)
        i = pop!(worklist)
        (i in reached || i in unreachable) && continue
        push!(reached, i)
        src.ssavaluetypes[i] === Union{} && !isa(src.code[i], Core.PhiNode) && continue
        (; stmts, succs) = cfg.blocks[Compiler.block_for_inst(cfg, i)]
        i < last(stmts) ? push!(worklist, i + 1) : append!(worklist, first(cfg.blocks[bb].stmts) for bb in succs)
    end
    @test length(reached) + length(unreachable) == length(src.code)
    # assignments that can't be reached don't count for the type of a slot
    opt.linfo.def.name === :cycle_try3 && @test opt.slottypes[4] === Union{} # `y`
    @invoke Compiler.optimize(interp::Compiler.AbstractInterpreter, opt::Compiler.OptimizationState, caller::Compiler.InferenceResult)
end
cycle_noreturn(x, y) = x == y ? (y,) : cycle_noreturn(cycle_noreturn(1, x), x)
@test last(only(code_typed(cycle_noreturn, (Tuple{Int}, Int); interp=UnreachableInterp()))) === Union{}
cycle_check(x) = x isa Tuple ? error() : x
cycle_try1(x, n) = n == 0 ? cycle_check(x) : cycle_try3(x, n)
cycle_try2(x, n) = cycle_try1(x, n)
function cycle_try3(x, n)
    cycle_try1(1, n - 1)
    y = cycle_try1((x,), n - 1)
    while true # the end of the loop leads back to its start, but nothing gets there
        try
            y += 1
        catch
            n == 5 && cycle_try2((x,), n - 1)
        end
    end
end
@test last(only(code_typed(cycle_try1, (Tuple{Int}, Int); interp=UnreachableInterp()))) === Union{}

# issue #56121: `Tuple(x)` has methods like any other function, and they need not return a `Tuple`
struct TupleIsNotATuple end
Base.Tuple(x::TupleIsNotATuple) = x
call_tuple_constructor(x) = Tuple(x)
@test Base.infer_return_type(call_tuple_constructor, (Union{TupleIsNotATuple,Int},)) == Union{TupleIsNotATuple,Tuple{Int}}
@test Base.infer_return_type(call_tuple_constructor, (Any,)) >: TupleIsNotATuple
@test Base.infer_return_type((Vector{Union{TupleIsNotATuple,Int}},)) do xs
    Tuple(xs...)
end >: TupleIsNotATuple
@test !((() -> Tuple(Core.compilerbarrier(:type, TupleIsNotATuple())::Union{TupleIsNotATuple,Int}) isa Tuple)())
# the methods in Base are still known to return a `Tuple`
@test Base.infer_return_type(call_tuple_constructor, (Vector,)) == Tuple
@test Base.infer_return_type(call_tuple_constructor, (Array{Int},)) == Tuple{Vararg{Int}}
@test Base.infer_return_type(call_tuple_constructor, (Union{Int,Float64},)) == Union{Tuple{Int},Tuple{Float64}}

# the known type parameters of a constructor call are not lost if another one is unknown
struct Issue50965{T,B,S}
    b::B
    s::S
    Issue50965{T,B}(b::B, s::S) where {T,B,S} = new{T,B,S}(b, s)
end
make50965(r) = (b = r[]; Issue50965{Float64,typeof(b)}(b, 1))
@test Base.infer_return_type(make50965, (Ref{Any},)) == Issue50965{Float64,B,Int} where {B}
@test make50965(Ref{Any}("a")) === Issue50965{Float64,String}("a", 1)
@eval struct Issue48325{N,B,P}
    x::B
    y::P
    Issue48325{N,B,P}(x::B, y::P) where {N,B,P} = $(Expr(:new, :(Issue48325{N,B,P}), :x, :y))
end
@test only(Base.code_typed_by_type(Tuple{Type{Issue48325{1,Float64,Tuple{T}}} where T<:Union{Float64,Tuple{Float64}},
                                         Float64, Tuple{Float64}}))[2] <: Issue48325{1,Float64}

end # module inference
