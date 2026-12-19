# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache, shared by every session, of what inference found for Base and package code.
# At exit, a session saves the code it inferred as images in the database of the native code
# cache, grouped by the packages the code refers to. A later session loads a group once its
# packages are loaded, or for code that needs no package, once that code is first needed.
# Its code then needs no inference, and its native code comes from the native code cache.
module CodeCache

using ..Base: PkgId, IdSet, loaded_modules_order, package_callbacks, module_build_id, moduleroot
using Core: CodeInstance, MethodInstance, DebugInfo, SimpleVector

struct Segment
    id::UInt128                # build id of its module
    requires::Vector{UInt128}  # build ids of the modules to have loaded first, in order
end

# owns what this session saves
const session = Ref{Union{Nothing,Module}}(nothing)
const inferred = Any[]
# what the database holds that this session has not loaded
const pending = Segment[]
# the segments this session loaded; later ones can refer to them
const loaded = Module[]
# the ids of the segments this session could not load
const failed = Set{UInt128}()
# For each segment, the packages loaded in sessions where most of its code was invalid when it
# loaded. A session that has all of one of those sets loaded does not load the segment.
const unusable = Dict{UInt128,Vector{Vector{UInt128}}}()
# what this session adds to it
const new_unusable = Pair{UInt128,Vector{UInt128}}[]
# Segments of code that needs no package, loaded only once inference or the JIT asks for their
# code, since any session can load them, and they would all load at start. Guarded by the
# package loading lock.
const lazy = Dict{UInt128,Segment}()
# the ids of all the segments that were listed as such
const lazy_ids = Set{UInt128}()
# the segment that has code for a signature, by its `objectid`
const lazy_keys = Dict{UInt64,UInt128}()
# the segment that has a record of how to link the code for a signature
const record_keys = Dict{UInt64,UInt128}()
# set while a segment loads, which may need code that another segment has
const loading = Ref(false)
# how many of the loaded modules have been checked for the segments that need them
const checked = Ref(0)
# how much code this session had inferred when each of the loaded modules was loaded
const inferred_at_load = Int[]
# How each batch of code this session compiled was linked, so that a later session can link
# its object without emitting it. A segment keeps those of its code in `shortcuts`.
const records = Any[]

const NAMESPACE = "julia-codecache"
const MAX_SEGMENTS = 64
# not worth an image, unless an earlier session dropped the same code
const MIN_SECONDS = 0.02
# how many dropped signatures are remembered
const MAX_DROPPED = 4096
# how many sets of packages a segment is not loaded with are remembered
const MAX_UNUSABLE = 256

# how long the other threads get to stop when saving
const SUSPEND_TIMEOUT_NS = UInt64(100_000_000)

enabled() = Base.get_bool_env("JULIA_CODE_CACHE", true) === true && !Base.generating_output() &&
    Base.JLOptions().code_coverage == 0 && Base.JLOptions().malloc_log == 0 &&
    ccall(:jl_objcache_kv_enabled, Cint, ()) != 0

# Each value ends with its checksum, so that a damaged one is ignored
kvget_stored(key::Vector{UInt8}) = ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t),
    NAMESPACE, key, length(key))::Union{Nothing,Vector{UInt8}}
function unwrap(val::Union{Nothing,Vector{UInt8}})
    (val === nothing || length(val) < 4) && return nothing
    data = val[1:end-4]
    return Base._crc32c(data) == reinterpret(UInt32, val[end-3:end])[1] ? data : nothing
end
kvget(key::Vector{UInt8}) = unwrap(kvget_stored(key))
# With `stored`, the value is written only if what is stored is still that (`nothing`: no value),
# and -1 is returned otherwise
function kvput(key::Vector{UInt8}, val::Vector{UInt8}, stored...)
    val = append!(copy(val), reinterpret(UInt8, [Base._crc32c(val)]))
    old = something(stored..., UInt8[])
    return ccall(:jl_objcache_kv_put_sync, Cint,
        (Cstring, Ptr{UInt8}, Csize_t, Ptr{UInt8}, Csize_t, Cint, Ptr{UInt8}, Csize_t),
        NAMESPACE, key, length(key), val, length(val), !isempty(stored), old, length(old))
end

bytes(x::Vector{UInt128}) = collect(reinterpret(UInt8, x))
# the signatures a segment has code for, if it is loaded only when needed
lazy_key(id::UInt128) = push!(bytes(UInt128[id]), 0x02)
# the signatures a segment has code for, sorted
sigs_key(id::UInt128) = push!(bytes(UInt128[id]), 0x04)
sig_key(ci) = objectid((ci::CodeInstance).def.specTypes) % UInt64
# everything that all the sessions that can share images have in common
index_key() = bytes(UInt128[module_build_id(Base), module_build_id(Core), ccall(:jl_cache_flags, UInt8, ())])

unusable_key() = push!(index_key(), 0x03)

# a list of ids, each followed by a list of ids
function read_lists(data::Union{Nothing,Vector{UInt8}})
    lists = Segment[]
    data === nothing && return lists
    words = reinterpret(UInt128, data)
    i = 1
    while i < length(words)
        n = Int(words[i+1])
        push!(lists, Segment(words[i], words[i+2:i+1+n]))
        i += 2 + n
    end
    return lists
end
function write_lists(lists::Vector{Segment})
    words = UInt128[]
    for s in lists
        push!(words, s.id, length(s.requires))
        append!(words, s.requires)
    end
    return bytes(words)
end
read_index(data = kvget(index_key())) = read_lists(data)

# Replace the value under `key` by what `f` makes of it (`nothing`: leave it), unless other
# sessions keep changing it
function update(f, key::Vector{UInt8})
    for _ in 1:10
        stored = kvget_stored(key)
        val = f(unwrap(stored))
        val === nothing && return
        kvput(key, val, stored) == -1 || return
    end
end

# Add `new` to the index. If one segment has all the code of another with the same
# requirements, as when sessions run at the same time, only keep that one.
function add_to_index(new::Vector{Segment}, sigs::Dict{UInt128,Vector{UInt64}})
    update(index_key()) do data
        segments = read_index(data)
        fresh = filter(new) do n
            !any(segments) do s
                s.requires == n.requires || return false
                have = kvget(sigs_key(s.id))
                have !== nothing && issubset(sigs[n.id], reinterpret(UInt64, have))
            end
        end
        isempty(fresh) && return nothing
        needed = Set{UInt128}(id for s in Iterators.flatten((segments, fresh)) for id in s.requires)
        filter!(segments) do s
            s.id in needed && return true
            have = kvget(sigs_key(s.id))
            have === nothing && return true
            return !any(n -> s.requires == n.requires && issubset(reinterpret(UInt64, have), sigs[n.id]), fresh)
        end
        write_lists(prune!(append!(segments, fresh), fresh))
    end
end

# Add what this session found unusable, for the segments still in the index
function add_unusable()
    ids = Set{UInt128}(s.id for s in read_index())
    update(unusable_key()) do data
        lists = append!(read_lists(data), Segment(id, pkgs) for (id, pkgs) in new_unusable)
        filter!(s -> s.id in ids, lists)
        write_lists(lists[max(1, end - MAX_UNUSABLE + 1):end])
    end
end

# With `async`, what is ready now is left for `load_in_background`.
function start(async::Bool)
    append!(pending, read_index())
    for s in read_lists(kvget(unusable_key()))
        push!(get!(Vector{Vector{UInt128}}, unusable, s.id), s.requires)
    end
    m = Module(:CodeCacheSegment, false, false)
    session[] = m
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), inferred)
    ccall(:jl_start_live_image, Cvoid, (Any,), m)
    ccall(:jl_codecache_record, Cvoid, (Any,), records)
    checked[] = length(loaded_modules_order)
    append!(inferred_at_load, zeros(Int, checked[]))
    Base.Compiler.cache_miss[] = load_for
    async || load_ready()
    push!(package_callbacks, on_load)
    atexit(save)
    nothing
end

# for a REPL, once it is loaded, since this holds up package loads
function load_in_background()
    session[] === nothing || errormonitor(Threads.@spawn load_ready())
    nothing
end

function on_load(::PkgId)
    while length(inferred_at_load) < length(loaded_modules_order)
        push!(inferred_at_load, length(inferred))
    end
    isempty(pending) && return
    # in the loading world, so that loaded packages can't invalidate this code
    world = Base._require_world_age[]
    world == typemax(UInt) && (world = Base.get_world_counter())
    Base.invoke_in_world(world, load_ready, true)
    nothing
end

available() = Module[loaded_modules_order; loaded]

# One segment at a time, so that a load in the background holds up other loads little. With
# `new_only`, only the segments that need a module loaded since the last check, so that a
# package load doesn't wait for what loads in the background.
function load_ready(new_only::Bool = false)
    new = nothing
    if new_only
        new = @lock Base.require_lock begin
            ids = UInt128[module_build_id(m) for m in loaded_modules_order[checked[]+1:end]]
            checked[] = length(loaded_modules_order)
            ids
        end
    end
    while (id = load_next(new)) !== nothing
        new === nothing || push!(new, id)
    end
    nothing
end

function load_next(new::Union{Nothing,Vector{UInt128}})
    @lock Base.require_lock begin
        have = Dict{UInt128,Module}(module_build_id(m) => m for m in available())
        ready(s) = all(id -> haskey(have, id) || haskey(lazy, id), s.requires) && (new === nothing || any(in(new), s.requires))
        local s
        while true
            i = findfirst(ready, pending)
            i === nothing && return nothing
            s = popat!(pending, i)
            # the packages it was invalid with are loaded, and stay loaded
            any(pkgs -> all(id -> haskey(have, id), pkgs), get(unusable, s.id, ())) || break
        end
        keys = kvget(lazy_key(s.id))
        if keys === nothing
            load_segment(s)
        else
            lazy[s.id] = s
            push!(lazy_ids, s.id)
            words = reinterpret(UInt64, keys)
            n = Int(words[1])
            for k in words[2:n+1]
                lazy_keys[k] = s.id
            end
            for k in words[n+2:end]
                record_keys[k] = s.id
            end
        end
        return s.id
    end
end

# with the segments it needs first; requires the package loading lock
function load_segment(s::Segment)
    for id in s.requires
        r = pop!(lazy, id, nothing)
        r === nothing || load_segment(r)
    end
    have = Dict{UInt128,Module}(module_build_id(m) => m for m in available())
    if !all(id -> haskey(have, id), s.requires)
        push!(failed, s.id)
        return
    end
    loading[] = true
    try
        load(s, Any[have[id] for id in s.requires]) === nothing && push!(failed, s.id)
    finally
        loading[] = false
    end
    nothing
end

# Called when no code is cached for `mi`, or with `records`, when there is no record of how to
# link it. Returns whether a segment was loaded.
function load_for(mi::MethodInstance, records::Bool)
    isempty(lazy) && return false
    key = objectid(mi.specTypes) % UInt64
    # another thread that holds the lock may wait for this inference
    trylock(Base.require_lock) || return false
    try
        loading[] && return false
        id = get(records ? record_keys : lazy_keys, key, nothing)
        id === nothing && return false
        s = pop!(lazy, id, nothing)
        s === nothing && return false
        load_segment(s)
        return true
    finally
        unlock(Base.require_lock)
    end
end

function load(s::Segment, deps::Vector{Any})
    key = bytes(UInt128[s.id])
    sv = ccall(:jl_codecache_restore, Any, (Cstring, Ptr{UInt8}, Csize_t, Any, Cstring),
        NAMESPACE, key, length(key), deps, "the code cache")
    sv === nothing && return nothing # evicted or damaged
    if sv isa Exception
        @debug "code cache: image not loaded" exception = sv
        return nothing
    end
    sv = sv::SimpleVector
    cis = sv[3]::Vector{Any}
    Base.ReinferUtils.insert_backedges_typeinf(cis)
    n = count(ci -> ci isa CodeInstance, cis)
    invalid = count(ci -> ci isa CodeInstance && (@atomic :monotonic ci.max_world) != typemax(UInt), cis)
    if 2 * invalid > n
        pkgs = UInt128[module_build_id(x) for x in loaded_modules_order
                       if in_image(x) && image_index(x) != image_index(Base)]
        filter!(!in(s.requires), pkgs)
        # with none, the methods that made it invalid are not from a package
        isempty(pkgs) || push!(new_unusable, s.id => pkgs)
    end
    m = (sv[1]::Vector{Any})[end]::Module
    # a load from inference runs in an older world, where the module's globals don't exist yet
    Base.invoke_in_world(Base.get_world_counter(), add_shortcuts, m)
    push!(loaded, m)
    return m
end

add_shortcuts(m::Module) =
    isdefined(m, :shortcuts) && ccall(:jl_codecache_add_shortcuts, Cvoid, (Any,), getglobal(m, :shortcuts))

in_image(@nospecialize(x)) = ccall(:jl_object_in_image, UInt8, (Any,), x) != 0

# Which images some code refers to: a byte for each loaded image
const Uses = Vector{UInt8}

# Whether other sessions can find or rebuild `x`. Adds the images it refers to to `uses`.
can_save(@nospecialize(x), uses::Uses) = ccall(:jl_live_image_uses, Cint, (Any, Ptr{UInt8}), x, uses) != 0

# The images that debug info refers to, or `nothing` if it can't be saved, by its address.
# Functions share most of their debug info, and comparing it by value is slow.
const DebugInfoUses = Dict{Ptr{Cvoid},Union{Nothing,Uses}}

function can_save_debuginfo(x::DebugInfo, uses::Uses, known::DebugInfoUses)
    in_image(x) && return can_save(x, uses)
    addr = ccall(:jl_value_ptr, Ptr{Cvoid}, (Any,), x)
    if !haskey(known, addr)
        u = zeros(UInt8, length(uses))
        ok = can_save(x.def, u)
        lt = x.linetable
        ok = ok && !(lt isa DebugInfo && !can_save_debuginfo(lt, u, known))
        for e in x.edges
            ok = ok && !(e isa DebugInfo && !can_save_debuginfo(e, u, known))
        end
        known[addr] = ok ? u : nothing
    end
    u = known[addr]
    u === nothing && return false
    uses .|= u
    return true
end

# Not a binding that this session gave a value, such as in an `__init__`. An implicit import
# is only resolved on first use, so it is not in an image either.
function can_save_binding(b::Core.Binding, uses::Uses)
    isdefined(b, :partitions) || return true
    p = b.partitions
    kind = Base.binding_kind(p)
    return in_image(p) || ((kind == Base.PARTITION_KIND_IMPLICIT_CONST || kind == Base.PARTITION_KIND_IMPLICIT_GLOBAL) &&
        (!isdefined(p, :restriction) || can_save(p.restriction, uses)))
end

# The roots this session added to a method are saved with any code of the method
function can_save_roots(m::Method, uses::Uses)
    isdefined(m, :roots) && isdefined(m, :root_blocks) || return true
    roots, blocks = m.roots, m.root_blocks
    key = module_build_id(session[]::Module) % UInt64
    for b in 1:2:length(blocks)
        blocks[b] == key || continue
        last = b + 2 < length(blocks) ? Int(blocks[b+3]) : length(roots)
        for r in Int(blocks[b+1])+1:last
            can_save(roots[r], uses) || return false
        end
    end
    return true
end

# Whether `ci` refers to nothing that other sessions don't have, apart from the
# `CodeInstance`s among its edges.
function can_save_alone(ci::CodeInstance, uses::Uses, debuginfos::DebugInfoUses)
    ci.owner === nothing && ci.max_world == typemax(UInt) && !in_image(ci) && isdefined(ci, :inferred) || return false
    mi = ci.def
    mi isa MethodInstance && can_save(mi, uses) && can_save(ci.rettype, uses) && can_save(ci.exctype, uses) || return false
    if isdefined(ci, :rettype_const)
        c = ci.rettype_const
        if c isa Tuple{Any,Vector{Any}} # the fields of a `PartialStruct`
            all(x -> can_save(x, uses), c[2]) || return false
        else
            can_save(c, uses) || return false
        end
    end
    for e in ci.edges
        e isa CodeInstance && !in_image(e) && continue
        can_save(e, uses) || return false
        e isa Core.Binding && !can_save_binding(e, uses) && return false
    end
    return can_save_roots(mi.def::Method, uses) && can_save_debuginfo(ci.debuginfo, uses, debuginfos)
end

new_callees(ci::CodeInstance) = (e::CodeInstance for e in ci.edges if e isa CodeInstance && !in_image(e))

# The code to save, grouped by the images it refers to, so that any session that loads those
# can use it.
function select()
    uses = IdDict{CodeInstance,Uses}()
    debuginfos = DebugInfoUses()
    nimages = ccall(:jl_live_image_nimages, Csize_t, ())
    for ci in inferred
        ci isa CodeInstance && !haskey(uses, ci) || continue
        u = zeros(UInt8, nimages)
        can_save_alone(ci, u, debuginfos) && (uses[ci] = u)
    end
    # code refers to whatever its callees do, and can't be saved without them
    changed = true
    while changed
        changed = false
        for ci in collect(keys(uses))
            u = uses[ci]
            for e in new_callees(ci)
                ue = get(uses, e, nothing)
                if ue === nothing
                    delete!(uses, ci)
                    changed = true
                    break
                elseif any(i -> ue[i] > u[i], eachindex(u))
                    u .|= ue
                    changed = true
                end
            end
        end
    end
    # what `__init__` functions call goes in separate groups, which load before they run
    init = IdSet{CodeInstance}()
    work = CodeInstance[ci for ci in keys(uses) if ((ci.def::MethodInstance).def::Method).name === :__init__]
    while !isempty(work)
        ci = pop!(work)
        ci in init && continue
        push!(init, ci)
        for e in new_callees(ci)
            haskey(uses, e) && push!(work, e)
        end
    end
    groups = Dict{Uses,Vector{Any}}()
    init_groups = Dict{Uses,Vector{Any}}()
    for ci in inferred # in this order
        ci isa CodeInstance || continue
        u = pop!(uses, ci, nothing)
        u === nothing && continue
        ccall(:jl_live_image_close, Cvoid, (Ptr{UInt8}, Csize_t), u, length(u))
        push!(get!(Vector{Any}, ci in init ? init_groups : groups, u), ci)
    end
    return groups, init_groups
end

# The time saved by not inferring and compiling `cis` again. The runtime stores the bits of a
# `Float16`, and adds the time to compile a batch to each of its code instances.
seconds(t) = Float64(reinterpret(Float16, t))
saved_seconds(cis::Vector{Any}) = sum(ci -> seconds((ci::CodeInstance).time_infer_self), cis; init = 0.0) +
    maximum(ci -> seconds((ci::CodeInstance).time_compile), cis; init = 0.0)

# How much code this session had inferred when it could have loaded a group with these uses
function ready_at(uses::Uses)
    at = 0
    for (m, n) in zip(loaded_modules_order, inferred_at_load)
        in_image(m) && uses[image_index(m)] != 0 && (at = max(at, n))
    end
    return at
end

# Add each group that isn't worth an image to the next one that refers to all it does. Not to
# one that loads only after the code was needed, as a package load would then always infer it
# again. Keep it if there is none and an earlier session dropped all of its code; otherwise add
# it to `dropped`.
function merge_small!(groups::Vector{Pair{Uses,Vector{Any}}}, seen::Set{UInt64}, dropped::Vector{UInt64})
    sort!(groups; by = g -> sum(Int, g[1]))
    ready = Int[ready_at(g[1]) for g in groups]
    position = IdDict{Any,Int}()
    for i in length(inferred):-1:1
        position[inferred[i]] = i
    end
    i = 1
    while i <= length(groups)
        uses, cis = groups[i]
        if saved_seconds(cis) >= MIN_SECONDS
            i += 1
            continue
        end
        first_needed = minimum(ci -> position[ci], cis)
        j = findnext(eachindex(groups), i + 1) do j
            ready[j] < first_needed && all(k -> uses[k] <= groups[j][1][k], eachindex(uses))
        end
        if j === nothing
            # these are the same in every session of this build
            ids = UInt64[objectid((ci::CodeInstance).def.specTypes) for ci in cis]
            if all(in(seen), ids)
                i += 1
                continue
            end
            append!(dropped, Iterators.filter(!in(seen), ids))
        else
            append!(groups[j][2], cis)
        end
        deleteat!(groups, i)
        deleteat!(ready, i)
    end
    return groups
end

image_index(m::Module) = ccall(:jl_external_blob_index, Csize_t, (Any,), m) + 1

# The records to save with each group. A record goes with the smallest group that can refer
# to all it does. The code it refers to may be saved with other groups; a session that uses
# the record finds that code in its cache.
function attach_records(groups::Vector{Pair{Uses,Vector{Any}}})
    group_of = IdDict{CodeInstance,Int}()
    for (i, (_, cis)) in enumerate(groups), ci in cis
        group_of[ci::CodeInstance] = i
    end
    attached = Vector{Any}[Any[] for _ in groups]
    isempty(groups) && return attached
    nimages = length(groups[1][1])
    for r in records
        r = r::SimpleVector
        u = zeros(UInt8, nimages)
        ok = true
        for (list, step) in ((r[2], 4), (r[3], 3), (r[4], 2), (r[5], 3))
            for j in 1:step:length(list::Vector{Any})
                x = list[j]
                if x isa CodeInstance && !in_image(x)
                    g = get(group_of, x, 0)
                    ok = g != 0
                    ok && (u .|= groups[g][1])
                else
                    ok = can_save(x, u) && !(x isa Core.Binding && !can_save_binding(x, u))
                end
                ok || break
            end
            ok || break
        end
        ok || continue
        # groups are sorted by the number of images they refer to
        i = findfirst(g -> all(k -> u[k] <= groups[g][1][k], eachindex(u)), eachindex(groups))
        i === nothing || push!(attached[i], r)
    end
    return attached
end

function save(code::Integer)
    m = session[]
    m === nothing && return
    # what the saving itself compiles is not part of the session
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), nothing)
    ccall(:jl_start_live_image, Cvoid, (Ptr{Cvoid},), C_NULL)
    ccall(:jl_codecache_record, Cvoid, (Any,), nothing)
    code == 0 || return
    isempty(new_unusable) || add_unusable()
    isempty(inferred) || save_session(m)
end

# Serialize the code in groups. Other threads must not change what it refers to meanwhile, nor
# hold a lock that this needs.
function serialize(m::Module, stash::Vector{Any})
    images = Tuple{Vector{UInt8},Vector{Any},Vector{Any},Bool,Vector{Any}}[]
    dropped_key = append!(index_key(), 0x01)
    earlier = collect(reinterpret(UInt64, something(kvget(dropped_key), UInt8[])))
    dropped = UInt64[]
    digest = ccall(:jl_codecache_env_digest, Any, ())
    ccall(:jl_safepoint_try_suspend_all_threads, Cint, (UInt64,), SUSPEND_TIMEOUT_NS) == 0 && return images
    try
        islocked(Base.require_lock) && return images
        groups, init_groups = select()
        groups = merge_small!(collect(groups), Set(earlier), dropped)
        # init code runs on every load, and a bigger group would load after it runs
        append!(groups, init_groups)
        sort!(groups; by = g -> sum(Int, g[1]))
        attached = attach_records(groups)
        for (i, (uses, cis)) in enumerate(groups)
            mods = Any[x for x in available() if in_image(x) && uses[image_index(x)] != 0]
            empty!(stash)
            if !isempty(attached[i])
                push!(stash, digest)
                append!(stash, attached[i])
            end
            data = ccall(:jl_save_live_image, Any, (Any, Any, Any), m, cis, mods)::Union{Nothing,Vector{UInt8}}
            if data === nothing && !isempty(stash)
                empty!(stash)
                data = ccall(:jl_save_live_image, Any, (Any, Any, Any), m, cis, mods)::Union{Nothing,Vector{UInt8}}
            end
            # code for packages loads with them
            listed = all(x -> image_index(x) == image_index(Base) ||
                                             module_build_id(x) in lazy_ids, mods)
            data === nothing || push!(images, (data, mods, cis, listed, copy(stash)))
        end
    finally
        ccall(:jl_safepoint_resume_all_threads, Cvoid, (Any,), current_task())
    end
    isempty(dropped) || update(dropped_key) do data
        ids = append!(collect(reinterpret(UInt64, something(data, UInt8[]))), dropped)
        collect(reinterpret(UInt8, ids[max(1, end - MAX_DROPPED + 1):end]))
    end
    return images
end

# Drop the segments that could not be loaded and those that need them. Then, while there are
# too many, drop the oldest that no other segment needs.
function prune!(segments::Vector{Segment}, new::Vector{Segment})
    gone = copy(failed)
    # a segment comes after those it needs
    filter!(segments) do s
        s.id in gone || any(in(gone), s.requires) || return true
        push!(gone, s.id)
        return false
    end
    # drop first what was read longest ago, or never read since it was saved
    atime(s) = ccall(:jl_objcache_kv_atime, Int64, (Cstring, Ptr{UInt8}, Csize_t),
        NAMESPACE, bytes(UInt128[s.id]), 16)
    while length(segments) > MAX_SEGMENTS
        needed = Set{UInt128}(id for s in segments for id in s.requires)
        old = findall(s -> !(s.id in needed) && !any(n -> n.id == s.id, new), segments)
        # what this session saved goes only if every older segment is needed
        isempty(old) && (old = findall(s -> !(s.id in needed), segments))
        deleteat!(segments, argmin(i -> atime(segments[i]), old))
    end
    return segments
end

function save_session(m::Module)
    try
        stash = Any[]
        Core.declare_const(m, :shortcuts, stash)
        new = Segment[]
        sigs = Dict{UInt128,Vector{UInt64}}()
        for (data, mods, cis, listed, recs) in serialize(m, stash)
            checksum = GC.@preserve data unsafe_load(Ptr{UInt32}(pointer(data, 21)))
            id = (UInt128(checksum) << 64) | (module_build_id(m) % UInt64)
            kvput(bytes(UInt128[id]), data) == 1 || continue
            keys = UInt64[sig_key(ci) for ci in cis]
            unique!(sort!(keys))
            kvput(sigs_key(id), collect(reinterpret(UInt8, keys)))
            sigs[id] = keys
            if listed
                rkeys = UInt64[]
                for r in recs
                    r isa SimpleVector || continue
                    list = r[2]::Vector{Any}
                    for j in 1:4:length(list)
                        push!(rkeys, sig_key(list[j]))
                    end
                end
                unique!(sort!(rkeys))
                words = UInt64[length(keys)]
                append!(words, keys)
                append!(words, rkeys)
                kvput(lazy_key(id), collect(reinterpret(UInt8, words)))
            end
            push!(new, Segment(id, UInt128[module_build_id(x) for x in mods]))
        end
        isempty(new) && return
        add_to_index(new, sigs)
    catch err
        @debug "code cache: not saved" exception = err
    end
    nothing
end

end # module CodeCache
