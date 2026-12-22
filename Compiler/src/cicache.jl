# This file is a part of Julia. License is MIT: https://julialang.org/license

struct WorldRange
    min_world::UInt
    max_world::UInt
end
WorldRange() = WorldRange(typemin(UInt), typemax(UInt))
WorldRange(w::UInt) = WorldRange(w, w)
WorldRange(r::UnitRange) = WorldRange(first(r), last(r))
first(wr::WorldRange) = wr.min_world
last(wr::WorldRange) = wr.max_world
min_world(wr::WorldRange) = first(wr)
max_world(wr::WorldRange) = last(wr)

# Worlds are partially ordered: `world_reaches(a, b)` says whether the state of the
# world as of `a` is part of the history of `b`. See "world age segments" in
# `src/julia_internal.h` for the model, and for the functions called here.
# Two worlds on the spine (the worlds that the world counter goes through)
# compare as integers.
const WORLD_IDX_BITS = UInt === UInt64 ? 48 : 16
world_seg(w::UInt) = w >> WORLD_IDX_BITS
world_reaches(a::UInt, b::UInt) = world_seg(a) == world_seg(b) ? a <= b :
    ccall(:jl_world_seg_reaches, Cint, (Csize_t, Csize_t), world_seg(a), world_seg(b)) != 0
world_on_spine(w::UInt) = ccall(:jl_world_on_spine, Cint, (Csize_t,), w) != 0
# The last world on the spine that does not see the event at world `event`
world_spine_before(event::UInt) = ccall(:jl_world_spine_before, Csize_t, (Csize_t,), event) % UInt
# The latest world for which to claim validity of a result computed at `world`,
# before taking into account what the result depends on
function world_latest(world::UInt)
    counter = get_world_counter()
    world_reaches(world, counter) && return counter
    return ccall(:jl_world_branch_end, Csize_t, (Csize_t,), world) % UInt
end

# A `WorldRange` holds the worlds `w` with `min_world <= w <= max_world`, in the
# order given by `world_reaches`. `typemax(UInt)` is above every world.
in(world::UInt, wr::WorldRange) =
    world_reaches(wr.min_world, world) && world_reaches(world, wr.max_world)
issubset(a::WorldRange, b::WorldRange) =
    world_reaches(b.min_world, a.min_world) && world_reaches(a.max_world, b.max_world)
isempty(wr::WorldRange) = !world_reaches(wr.min_world, wr.max_world)

"""
    intersect(a::WorldRange, b::WorldRange, observer::UInt)

Return a range of worlds that lies in both `a` and `b` and contains `observer`, which both
have to contain. If the bounds of `a` and `b` are on different branches of the world
history, then the intersection is not a range in general, and `observer` determines which
part of it to return.
"""
@inline function intersect(a::WorldRange, b::WorldRange, observer::UInt)
    minw = world_seg(a.min_world) == world_seg(b.min_world) ? max(a.min_world, b.min_world) :
        ccall(:jl_world_join, Csize_t, (Csize_t, Csize_t, Csize_t), a.min_world, b.min_world, observer) % UInt
    maxw = world_seg(a.max_world) == world_seg(b.max_world) ? min(a.max_world, b.max_world) :
        ccall(:jl_world_meet, Csize_t, (Csize_t, Csize_t, Csize_t), a.max_world, b.max_world, observer) % UInt
    ret = WorldRange(minw, maxw)
    @assert !isempty(ret) "attempting to intersect disjoint world ranges"
    return ret
end
intersect(a::WorldRange, b::WorldRange) = intersect(a, b, get_world_counter())

# The range of worlds in which `partition`, which has to be visible at `world`, is
# the partition of its binding
function partition_worlds(partition::Core.BindingPartition, world::UInt)
    max_world = @atomic partition.max_world
    if max_world != typemax(UInt)
        max_world = ccall(:jl_world_cap_before, Csize_t, (Csize_t, Csize_t), max_world + UInt(1), world) % UInt
    end
    return WorldRange(partition.min_world, max_world)
end

@inline function union(a::WorldRange, b::WorldRange)
    if b.min_world < a.min_world
        (b, a) = (a, b)
    end
    @assert a.max_world >= b.min_world - 1
    return WorldRange(a.min_world, b.max_world)
end

"""
    struct InternalCodeCache

Internally, each `MethodInstance` keeps a unique global cache of code instances
that have been created for the given method instance, stratified by world age
ranges. This struct abstracts over access to this cache.
"""
struct InternalCodeCache
    owner::Any # `jl_egal` is used for comparison
    worlds::WorldRange
    InternalCodeCache(@nospecialize(owner), wr::WorldRange) = new(owner, wr)
    InternalCodeCache(@nospecialize(owner), args...) = new(owner, WorldRange(args...))
end

function setindex!(cache::InternalCodeCache, ci::CodeInstance, mi::MethodInstance)
    @assert ci.owner === cache.owner
    m = mi.def
    if isa(m, Method)
        ccall(:jl_push_newly_inferred, Cvoid, (Any,), ci)
    end
    ccall(:jl_mi_cache_insert, Cvoid, (Any, Any), mi, ci)
    return cache
end

function haskey(wvc::InternalCodeCache, mi::MethodInstance)
    return ccall(:jl_rettype_inferred, Any, (Any, Any, UInt, UInt), wvc.owner, mi, first(wvc.worlds), last(wvc.worlds)) !== nothing
end

function get(wvc::InternalCodeCache, mi::MethodInstance, default)
    r = ccall(:jl_rettype_inferred, Any, (Any, Any, UInt, UInt), wvc.owner, mi, first(wvc.worlds), last(wvc.worlds))
    if r === nothing
        return default
    end
    return r::CodeInstance
end

function getindex(wvc::InternalCodeCache, mi::MethodInstance)
    r = get(wvc, mi, nothing)
    r === nothing && throw(KeyError(mi))
    return r::CodeInstance
end
