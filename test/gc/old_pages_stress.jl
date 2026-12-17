# This file is a part of Julia. License is MIT: https://julialang.org/license

# Random churn of small objects under explicit quick and full collections.
# Quick sweeps leave full pages of old cells off their walk (see `gc_sweep_pool` in
# src/gc-stock.c), so this churn keeps moving pages on and off those lists.
# After every collection, check the live objects, the finalizers and the weak references.

using Test, Random

mutable struct StressCell{N}
    id::Int
    pad::NTuple{N,Int}
end

cell_ok(cell::StressCell) = all(==(cell.id), cell.pad)

# Allocate a cell of one of several size classes.
function new_cell(id::Int, size_class::Int)
    size_class == 1 && return StressCell{0}(id, ())
    size_class == 2 && return StressCell{1}(id, ntuple(Returns(id), Val(1)))
    size_class == 3 && return StressCell{3}(id, ntuple(Returns(id), Val(3)))
    size_class == 4 && return StressCell{7}(id, ntuple(Returns(id), Val(7)))
    size_class == 5 && return StressCell{15}(id, ntuple(Returns(id), Val(15)))
    return StressCell{31}(id, ntuple(Returns(id), Val(31)))
end

struct CountFinalizer
    counts::Vector{Threads.Atomic{Int}}
end
(f::CountFinalizer)(cell::StressCell) = (Threads.atomic_add!(f.counts[cell.id], 1); nothing)

mutable struct StressState
    slots::Vector{Any}
    slot_ids::Vector{Int}
    weak::Vector{Any}
    finalizer::CountFinalizer
    has_finalizer::Vector{Bool}
    dropped_finalizable::Vector{Int}
    dropped_weak::Vector{WeakRef}
    next_id::Int
    finalized::Int
    weak_cleared::Int
end

function StressState(num_slots::Int, max_ids::Int)
    counts = [Threads.Atomic{Int}(0) for _ in 1:max_ids]
    return StressState(Vector{Any}(nothing, num_slots), zeros(Int, num_slots), Vector{Any}(nothing, num_slots),
        CountFinalizer(counts), falses(max_ids), Int[], WeakRef[], 1, 0, 0)
end

finalized_count(state::StressState, id::Int) = state.finalizer.counts[id][]

function drop!(state::StressState, slot::Int)
    id = state.slot_ids[slot]
    id == 0 && return
    state.has_finalizer[id] && push!(state.dropped_finalizable, id)
    weak = state.weak[slot]
    weak === nothing || push!(state.dropped_weak, weak)
    state.slots[slot] = nothing
    state.slot_ids[slot] = 0
    state.weak[slot] = nothing
    return
end

# Fill `targets` with new cells, split across threads; a kind of 1 adds a finalizer, 2 a weak reference.
@noinline function fill_slots!(state::StressState, targets::Vector{Int}, size_classes::Vector{Int}, kinds::Vector{Int})
    isempty(targets) && return
    first_id = state.next_id
    state.next_id += length(targets)
    for (k, slot) in enumerate(targets)
        state.slot_ids[slot] = first_id + k - 1
        state.has_finalizer[first_id + k - 1] = kinds[k] == 1
    end
    chunks = collect(Iterators.partition(eachindex(targets), cld(length(targets), Threads.nthreads())))
    Threads.@threads :static for chunk in chunks
        for k in chunk
            cell = new_cell(first_id + k - 1, size_classes[k])
            slot = targets[k]
            kinds[k] == 1 && finalizer(state.finalizer, cell)
            state.weak[slot] = kinds[k] == 2 ? WeakRef(cell) : nothing
            state.slots[slot] = cell
        end
    end
    return
end

@noinline function churn!(rng::AbstractRNG, state::StressState, share::Float64)
    num_slots = length(state.slots)
    targets = randperm(rng, num_slots)[1:max(1, round(Int, share * num_slots))]
    foreach(slot -> drop!(state, slot), targets)
    refill = filter(_ -> rand(rng) < 0.8, targets)
    size_classes = rand(rng, 1:6, length(refill))
    kinds = [rand(rng) < 0.1 ? 1 : rand(rng) < 0.12 ? 2 : 0 for _ in refill]
    fill_slots!(state, refill, size_classes, kinds)
    return
end

# Check the state after a collection; a full collection must have freed every dropped cell.
@noinline function check(state::StressState, full::Bool)
    for (slot, id) in enumerate(state.slot_ids)
        id == 0 && continue
        cell = state.slots[slot]::StressCell
        cell.id == id && cell_ok(cell) || error("slot $slot lost cell $id")
        finalized_count(state, id) == 0 || error("cell $id finalized while live")
        weak = state.weak[slot]
        weak === nothing || weak.value === cell || error("weak reference to live cell $id cleared")
    end
    for id in state.dropped_finalizable
        finalized_count(state, id) <= 1 || error("cell $id finalized more than once")
    end
    full || return true
    for id in state.dropped_finalizable
        finalized_count(state, id) == 1 || error("dropped cell $id not finalized by a full collection")
    end
    state.finalized += length(state.dropped_finalizable)
    empty!(state.dropped_finalizable)
    for weak in state.dropped_weak
        weak.value === nothing || error("weak reference to a dropped cell survived a full collection")
    end
    state.weak_cleared += length(state.dropped_weak)
    empty!(state.dropped_weak)
    return true
end

"""
    old_pages_stress(seed, num_slots, num_steps, record)

Run `num_steps` of random churn over `num_slots` slots, with a random collection after most steps.
Call `record(state, step, kind)` after each collection, where `kind` is `:quick` or `:full`.
"""
function old_pages_stress(seed::Int, num_slots::Int, num_steps::Int, record)
    rng = Xoshiro(seed)
    state = StressState(num_slots, num_slots + num_steps * cld(num_slots, 4))
    fill_slots!(state, collect(1:num_slots), rand(rng, 1:6, num_slots), zeros(Int, num_slots))
    collect!(full::Bool, step::Int) = (GC.gc(full); record(state, step, full ? :full : :quick))
    # promote the cells, then mark them old: their full pages leave the walk
    collect!(false, 0)
    collect!(false, 0)
    for step in 1:num_steps
        churn!(rng, state, rand(rng, (1 / 64, 1 / 16, 1 / 4)))
        draw = rand(rng)
        draw < 0.08 ? collect!(true, step) : draw < 0.7 ? collect!(false, step) : nothing
    end
    foreach(slot -> drop!(state, slot), eachindex(state.slots))
    collect!(true, num_steps + 1)
    return state
end

pool_live_bytes() = ccall(:jl_gc_pool_live_bytes, Int64, ())

if abspath(PROGRAM_FILE) == @__FILE__
    @testset "old pages under random churn" begin
        checker = (state, step, kind) -> check(state, kind === :full)
        old_pages_stress(0, 2^8, 4, checker)
        GC.gc(true)
        baseline = pool_live_bytes()
        for seed in 1:2
            state = old_pages_stress(seed, 2^15, 60, checker)
            @test state.finalized > 0 && state.weak_cleared > 0
        end
        GC.gc(true)
        GC.gc(true)
        @test pool_live_bytes() < baseline + 2^23
    end
end
