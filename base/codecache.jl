# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache, shared by every session, of what inference found for Base and package code.
# At exit, a session saves the code it inferred as images in the database of the native code
# cache, one for each group of code that refers to the same packages. A later session loads an
# image once its packages are loaded, or if it needs no package or has to run package code to
# check that what was inferred holds, once its code is first needed.
# That code then needs no inference, and its native code comes from the native code cache.
module CodeCache

using ..Base: IdSet, JLOptions, fieldindex, loaded_modules_order, module_build_id
using Core: CodeInfo, CodeInstance, MethodInstance, DebugInfo, SimpleVector
using ..Compiler: InferenceRun, LinkRecord, NUM_IR_FLAGS, frozen, link_defines, link_calls, link_refs, _uncompressed_ir
using ..Compiler.ReinferUtils: anygr, binding_changed_since_require_world

struct SavedImage
    id::UInt128                # build id of its module
    requires::Vector{UInt128}  # build ids of the modules to have loaded first, in order
end

# What the cache knows about this session. The package loading lock guards all but the first
# three fields. The runtime adds to the vectors, so saving reads them once it has stopped, or
# reads a copy.
mutable struct Session
    const owner::Module        # owns what this session saves
    const inferred::Vector{Any}
    # How each batch of code this session compiled was linked, so that a later session can link
    # its object without emitting it. An image keeps those of its code in `stash`.
    link_records::Vector{Any}
    const earlier_link_records::Vector{Any} # those up to the last save
    nsaved::Int                # how much of `inferred` there was then
    const saved::Vector{SavedImage}
    const dropped::Set{UInt64} # signatures of code this session didn't save, as it was too little
    # the images in the database that need a module that is not loaded
    const waiting::Vector{SavedImage}
    # Images that would all load at start, as they need no package, or that run package code.
    # Each is loaded once inference or the JIT asks for its code.
    const on_demand::Dict{UInt128,SavedImage}
    # which of those has the code for a signature, or with `true`, a record of how to link it
    const on_demand_for::Dict{Tuple{UInt64,Bool},UInt128}
    # the images this session loaded, which later ones can refer to, and those it couldn't
    const loaded::Vector{Module}
    const loaded_with_runs::Vector{Module} # those that had to run package code first
    const failed::Set{UInt128}
    # What the package code gave that inference ran in this session, or that an image had to run.
    # Some generators count how often they run, so all the code has to agree on one result.
    const results::IdDict{SimpleVector,SimpleVector}
    nnoted::Int                # how much of `inferred` is in `results`
    # how much code this session had inferred when each of the loaded modules was loaded
    const inferred_at_load::Vector{Int}
    const world_at_load::Vector{UInt} # the world then, with the methods of that module
    loading::Bool              # loading an image may need code that another one has
    Session(owner::Module) = new(owner, Any[], Any[], Any[], 0, SavedImage[], Set{UInt64}(),
        SavedImage[], Dict{UInt128,SavedImage}(),
        Dict{Tuple{UInt64,Bool},UInt128}(), Module[], Module[], Set{UInt128}(),
        IdDict{SimpleVector,SimpleVector}(), 0, Int[], UInt[], false)
end
const session = Ref{Union{Nothing,Session}}(nothing)

const NAMESPACE = "julia-codecache"
# Each costs startup about 0.01 ms. With too few, sessions keep replacing each other's code.
const MAX_IMAGES = 256
# Loading an image takes about 1 ms, so code that took less than a few of those to compile is
# only worth one if it turns up again.
const MIN_SECONDS = 0.02
# how many signatures of such code are remembered, at 8 bytes each
const MAX_DROPPED = 4096
# After this long, saving skips what is left, so that a big session doesn't hold up the exit.
# Distributed kills a worker that takes 15 s.
const SAVE_TIMEOUT_NS = UInt64(5_000_000_000)
# A REPL also saves once it has waited this long for input, if it compiled for long enough since
# the last time. The user may start typing meanwhile, so that has less time.
const IDLE_SECONDS = 3
const IDLE_MIN_SECONDS = 0.25
const IDLE_SAVE_TIMEOUT_NS = UInt64(1_000_000_000)

enabled() = Base.get_bool_env("JULIA_CODE_CACHE", true) === true && !Base.generating_output() &&
    Base.JLOptions().code_coverage == 0 && Base.JLOptions().malloc_log == 0 &&
    ccall(:jl_objcache_kv_enabled, Cint, ()) != 0

kvget(key::Vector{UInt8}) = ccall(:jl_objcache_kv_get, Any, (Cstring, Ptr{UInt8}, Csize_t),
    NAMESPACE, key, length(key))::Union{Nothing,Vector{UInt8}}
# With `stored`, the value is written only if what is stored is still that (`nothing`: no value),
# and -1 is returned otherwise
function kvput(key::Vector{UInt8}, val::Vector{UInt8}, stored...)
    old = something(stored..., UInt8[])
    return @ccall gc_safe=true jl_objcache_kv_put_sync(NAMESPACE::Cstring, key::Ptr{UInt8}, length(key)::Csize_t,
        val::Ptr{UInt8}, length(val)::Csize_t, (!isempty(stored))::Cint, old::Ptr{UInt8}, length(old)::Csize_t)::Cint
end

bytes(x::Vector{UInt128}) = collect(reinterpret(UInt8, x))
# the same in every session of a build
sig_key(mi::MethodInstance) = objectid(mi.specTypes) % UInt64
sig_keys(cis::Vector{Any}) = sort!(collect(Set{UInt64}(sig_key((ci::CodeInstance).def::MethodInstance) for ci in cis)))
# everything that all the sessions that can share images have in common
index_key() = bytes(UInt128[module_build_id(Base), module_build_id(Core), ccall(:jl_cache_flags, UInt8, ())])

# The signatures an image has code for, and those it has link records for, both sorted
struct Signatures
    on_demand::Bool
    code::Vector{UInt64}
    link_records::Vector{UInt64}
end
sigs_key(id::UInt128) = push!(bytes(UInt128[id]), 0x02)
function read_sigs(id::UInt128)
    data = kvget(sigs_key(id))
    data === nothing && return nothing
    words = reinterpret(UInt64, data)
    n = Int(words[2])
    return Signatures(words[1] != 0, words[3:n+2], words[n+3:end])
end
write_sigs(id::UInt128, s::Signatures) =
    kvput(sigs_key(id), collect(reinterpret(UInt8, UInt64[s.on_demand; length(s.code); s.code; s.link_records])))

function read_index(data::Union{Nothing,Vector{UInt8}} = kvget(index_key()))
    images = SavedImage[]
    data === nothing && return images
    words = reinterpret(UInt128, data)
    i = 1
    while i < length(words)
        n = Int(words[i+1])
        push!(images, SavedImage(words[i], words[i+2:i+1+n]))
        i += 2 + n
    end
    return images
end

# Replace the value under `key` by what `f` makes of it (`nothing`: leave it), unless other
# sessions keep changing it
function update(f, key::Vector{UInt8})
    for _ in 1:10
        stored = kvget(key)
        val = f(stored)
        val === nothing && return
        kvput(key, val, stored) == -1 || return
    end
end

# Whether `a` has all the code of `b`, and loads whenever `b` would. `sigs` holds the signatures
# of the images looked at so far.
function replaces(a::SavedImage, b::SavedImage, sigs::Dict{UInt128,Union{Nothing,Signatures}})
    a.requires == b.requires || return false
    have = get!(() -> read_sigs(a.id), sigs, a.id)
    want = get!(() -> read_sigs(b.id), sigs, b.id)
    return have !== nothing && want !== nothing && issubset(want.code, have.code)
end

# Add `new` to the index, and drop the images in `failed`. If one image replaces another, as
# when sessions run at the same time, only keep that one. Of the images this session `saved`
# before, only keep those with code that is not in a new one.
function add_to_index(new::Vector{SavedImage}, sigs::Dict{UInt128,Union{Nothing,Signatures}}, failed::Set{UInt128}, saved::Vector{SavedImage})
    code = Set{UInt64}(k for n in new for k in (sigs[n.id]::Signatures).code)
    old = Set{UInt128}()
    for s in saved
        have = read_sigs(s.id)
        have !== nothing && issubset(have.code, code) && push!(old, s.id)
    end
    update(index_key()) do data
        images = read_index(data)
        nstored = length(images)
        drop_failed!(images, failed) # or they would keep out what this session saved in their place
        needed = Set{UInt128}(id for s in Iterators.flatten((images, new)) for id in s.requires)
        filter!(s -> s.id in needed || !(s.id in old), images)
        fresh = filter(n -> !any(s -> replaces(s, n, sigs), images), new)
        isempty(fresh) && length(images) == nstored && return nothing
        filter!(s -> s.id in needed || !any(n -> replaces(n, s, sigs), fresh), images)
        words = UInt128[]
        for s in prune!(append!(images, fresh), fresh)
            push!(words, s.id, length(s.requires))
            append!(words, s.requires)
        end
        bytes(words)
    end
end

# With `async`, what is ready now is left for `load_in_background`.
function start(async::Bool)
    s = Session(Module(:CodeCacheImage, false, false))
    append!(s.waiting, read_index())
    append!(s.inferred_at_load, zeros(Int, length(loaded_modules_order)))
    append!(s.world_at_load, fill(Base.get_world_counter(), length(loaded_modules_order)))
    session[] = s
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), s.inferred)
    ccall(:jl_start_live_image, Cvoid, (Any,), s.owner)
    ccall(:jl_codecache_record, Cvoid, (Any,), s.link_records)
    ccall(:jl_set_saved_code_loader, Cvoid, (Any,), load_for)
    async || load_ready(s)
    atexit(save)
    nothing
end

# for a REPL, once it is loaded, since this holds up package loads
function load_in_background()
    s = session[]
    s === nothing || errormonitor(Threads.@spawn load_ready(s))
    nothing
end

# called when the modules of a package image are loaded
function on_load()
    s = session[]
    s === nothing && return
    @lock Base.require_lock begin
        new = UInt128[module_build_id(m) for m in loaded_modules_order[length(s.inferred_at_load)+1:end]]
        append!(s.inferred_at_load, fill(length(s.inferred), length(new)))
        append!(s.world_at_load, fill(Base.get_world_counter(), length(new)))
        isempty(s.waiting) && return
        # in the loading world, so that loaded packages can't invalidate this code
        world = Base._require_world_age[]
        world == typemax(UInt) && (world = Base.get_world_counter())
        Base.invoke_in_world(world, load_ready, s, new)
    end
    nothing
end

available(s::Session) = Module[loaded_modules_order; s.loaded]

# One image at a time, so that a load in the background holds up other loads little. With `new`,
# only the images that need one of those modules, so that a package load doesn't wait for what
# loads in the background.
function load_ready(s::Session, new::Union{Nothing,Vector{UInt128}} = nothing)
    while (id = load_next(s, new)) !== nothing
        new === nothing || push!(new, id)
    end
    nothing
end

function load_next(s::Session, new::Union{Nothing,Vector{UInt128}})
    @lock Base.require_lock begin
        have = Set{UInt128}(module_build_id(m) for m in available(s))
        i = findfirst(s.waiting) do image
            all(id -> id in have || haskey(s.on_demand, id), image.requires) &&
                (new === nothing || any(in(new), image.requires))
        end
        i === nothing && return nothing
        image = popat!(s.waiting, i)
        sigs = read_sigs(image.id)
        if sigs === nothing || !sigs.on_demand
            load_image(s, image)
        else
            s.on_demand[image.id] = image
            for k in sigs.code
                s.on_demand_for[(k, false)] = image.id
            end
            for k in sigs.link_records
                s.on_demand_for[(k, true)] = image.id
            end
        end
        return image.id
    end
end

# with the images it needs first; requires the package loading lock
function load_image(s::Session, image::SavedImage)
    for id in image.requires
        r = pop!(s.on_demand, id, nothing)
        r === nothing || load_image(s, r)
    end
    s.loading = true
    try
        restore(s, image) || push!(s.failed, image.id)
    catch err
        # the session works without it
        @debug "code cache: image not loaded" exception = err
        push!(s.failed, image.id)
    finally
        s.loading = false
    end
    nothing
end

function timed_load(f)
    before = Base.LOAD_TIME_NS[]
    try
        return Base.@time_load f()
    finally
        start = ccall(:jl_typeinf_timing_begin, UInt64, ())
        if start != 0
            ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start, 0)
        elseif unsafe_load(cglobal(:jl_measure_compile_time_enabled, UInt8), :monotonic) != 0
            # inference is waiting for this, and will count all of its time as compilation
            unsafe_modify!(cglobal(:jl_cumulative_compile_time, UInt64), -%,
                           Base.LOAD_TIME_NS[] -% before, :monotonic)
        end
    end
end

# Called when no code is cached for `mi`, or with `records`, when there is no record of how to
# link it. Returns whether an image was loaded.
function load_for(mi::MethodInstance, records::Bool)
    s = session[]::Session
    isempty(s.on_demand) && return false
    key = (sig_key(mi), records)
    # another thread that holds the lock may wait for this inference
    trylock(Base.require_lock) || return false
    try
        s.loading && return false
        id = get(s.on_demand_for, key, nothing)
        id === nothing && return false
        image = pop!(s.on_demand, id, nothing)
        image === nothing && return false
        load_image(s, image)
        return true
    finally
        unlock(Base.require_lock)
    end
end

# Returns whether the image could be loaded
function restore(s::Session, image::SavedImage)
    have = Dict{UInt128,Module}(module_build_id(m) => m for m in available(s))
    deps = Any[]
    for id in image.requires
        haskey(have, id) || return false
        push!(deps, have[id])
    end
    key = bytes(UInt128[image.id])
    sv = timed_load() do
        ccall(:jl_codecache_restore, Any, (Cstring, Ptr{UInt8}, Csize_t, Any, Cstring),
            NAMESPACE, key, length(key), deps, "the code cache")
    end
    sv === nothing && return false # evicted or damaged
    sv isa Exception && throw(sv)
    images, edges = (sv::SimpleVector)[1]::Vector{Any}, sv[3]::Vector{Any}
    m = images[end]::Module
    # a load from inference runs in an older world, where the module's globals don't exist yet
    records, runs, loaded = Base.invoke_in_world(Base.get_world_counter(), getglobal, m, :stash)::Vector{Any}
    # not timed as loading, since inference would run this too
    isempty(runs::Vector{Any}) || note_results(s)
    all(run -> same_result(s, run), runs) || return false
    all_methods = loaded !== nothing && all(id -> haskey(have, id), loaded::Vector{UInt128})
    timed_load(() -> Base.ReinferUtils.insert_backedges_typeinf(edges, all_methods))
    ccall(:jl_codecache_add_link_records, Cvoid, (Any,), records)
    push!(s.loaded, m)
    isempty(runs) || push!(s.loaded_with_runs, m)
    return true
end

run_key(run::InferenceRun) = Core.svec(run.f, run.args)

function note_results(s::Session)
    added = ccall(:jl_copy_newly_inferred, Any, (Csize_t,), s.nnoted)::Vector{Any}
    s.nnoted += length(added)
    for x in added
        x isa SimpleVector || continue
        run = x[2]::InferenceRun
        s.results[run_key(run)] = run.result
    end
end

function run_again(run::InferenceRun)
    (; f, args) = run
    world = Base.get_world_counter()
    return try
        Core.svec(f isa MethodInstance ?
            frozen(ccall(:jl_code_for_staged, Any, (Any, UInt, Ptr{Cvoid}), f, world, C_NULL)) :
            Core._call_in_world_total(world, f, args...))
    catch
        Core.svec()
    end
end

# Whether code that inference ran in another session gives the same here
same_result(s::Session, run::InferenceRun) =
    get!(() -> run_again(run), s.results, run_key(run)) === run.result

in_image(@nospecialize(x)) = ccall(:jl_object_in_image, UInt8, (Any,), x) != 0

# Which images some code refers to: a byte for each loaded image, and a last one for whether
# using it takes running package code again. Code for which that gives something else each time
# gets its own images, as those are often dropped.
const Uses = Vector{UInt8}
const RUNS = 0x01
const UNSTABLE_RUNS = 0x03

# Whether other sessions can find or rebuild `x`. Adds the images it refers to to `uses`.
can_save(@nospecialize(x), uses::Uses) = ccall(:jl_live_image_can_save, Cint, (Any, Ptr{UInt8}), x, uses) != 0

# one part at a time, since generated code can be big
can_save_parts(@nospecialize(x), uses::Uses) =
    x isa SimpleVector ? all(@nospecialize(p) -> can_save_parts(p, uses), x) : can_save(x, uses)

# Not a binding that this session gave a value, such as in an `__init__`. An implicit import
# is only resolved on first use, so it is not in an image either.
function can_save(b::Core.Binding, uses::Uses)
    @invoke(can_save(b::Any, uses::Uses)) || return false
    isdefined(b, :partitions) || return true
    p = b.partitions
    kind = Base.binding_kind(p)
    return in_image(p) || ((kind == Base.PARTITION_KIND_IMPLICIT_CONST || kind == Base.PARTITION_KIND_IMPLICIT_GLOBAL) &&
        (!isdefined(p, :restriction) || can_save(p.restriction, uses)))
end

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

# The roots this session added to a method are saved with any code of the method
function can_save_roots(m::Method, uses::Uses)
    isdefined(m, :roots) && isdefined(m, :root_blocks) || return true
    roots, blocks = m.roots, m.root_blocks
    key = module_build_id((session[]::Session).owner) % UInt64
    for b in 1:2:length(blocks)
        blocks[b] == key || continue
        last = b + 2 < length(blocks) ? Int(blocks[b+3]) : length(roots)
        for r in Int(blocks[b+1])+1:last
            can_save(roots[r], uses) || return false
        end
    end
    return true
end

# Whether the source of `m` names a global of a package that this session changed. Inference
# doesn't record an edge for each of those.
function uses_changed_global(m::Method)
    isdefined(m, :source) && m.source isa Union{CodeInfo,String} || return false
    world = Base.get_world_counter()
    return anygr(_uncompressed_ir(m)) do gr
        binding_changed_since_require_world(convert(Core.Binding, gr), world)
    end
end

in_package(@nospecialize(x)) = ccall(:jl_external_blob_index, Csize_t, (Any,), x) != 0

# Whether `f` holds for the method of `ci` or of any code it calls. Leaves out what only calls
# code of the system image.
function any_method(f, ci::CodeInstance)
    seen = IdSet{Any}()
    work = Any[ci]
    while !isempty(work)
        x = pop!(work)
        x isa Union{CodeInstance,MethodInstance,Method} && in_package(x) && !(x in seen) || continue
        push!(seen, x)
        m = x isa Method ? x : x isa MethodInstance ? x.def : Base.get_ci_mi(x).def
        m isa Method && f(x, m) && return true
        x isa CodeInstance && isdefined(x, :edges) && append!(work, x.edges)
    end
    return false
end

# Whether an `@assume_effects` in `m` says that it, or a call in it, always gives the same
function asserts_consistent(m::Method)
    Base.decode_effects_override(m.purity).consistent && return true
    isdefined(m, :source) && m.source isa Union{CodeInfo,String} || return false
    return any(flag -> Base.decode_effects_override((flag >> NUM_IR_FLAGS) % UInt16).consistent, _uncompressed_ir(m).ssaflags)
end

# What inference noted about the code it inferred: the code it ran
struct Notes
    of::IdDict{MethodInstance,Vector{InferenceRun}}
    results::IdDict{SimpleVector,Any}      # of each run, or `missing` if they differ
    order::IdDict{SimpleVector,Int}        # which run was first
    stable::IdDict{SimpleVector,Bool}      # whether it gives the same again
    unproven::IdDict{CodeInstance,Bool}
    past_limit::IdDict{SimpleVector,Int}   # the loaded module that took a call past its limit
end

function Notes(inferred::Vector{Any})
    notes = Notes(IdDict{MethodInstance,Vector{InferenceRun}}(), IdDict{SimpleVector,Any}(), IdDict{SimpleVector,Int}(),
        IdDict{SimpleVector,Bool}(), IdDict{CodeInstance,Bool}(), IdDict{SimpleVector,Int}())
    for x in inferred
        x isa SimpleVector || continue
        mi, run = x
        run = run::InferenceRun
        key = run_key(run)
        get!(notes.order, key, length(notes.order) + 1)
        haskey(notes.results, key) && notes.results[key] !== run.result && (notes.results[key] = missing)
        get!(notes.results, key, run.result)
        push!(get!(Vector{InferenceRun}, notes.of, mi::MethodInstance), run)
    end
    return notes
end

# Whether only package code, or an assertion about it, says that the result is always the same.
# Otherwise inference proved it, and the edges cover that.
function needs_rerun(run::InferenceRun, notes::Notes)
    code = run.code
    code isa CodeInstance || return true
    return get!(notes.unproven, code) do
        any_method(code) do @nospecialize(x), m
            asserts_consistent(m) || return false
            in_package(m) || (x isa CodeInstance && any_method((@nospecialize(_), callee) -> in_package(callee), x))
        end
    end
end

# The notes for `ci`. Inference may have looked into a callee again, with the constants passed
# to it, so those of its callees count too.
function each_note(f::F, ci::CodeInstance, notes::Notes) where {F}
    all(f, get(notes.of, ci.def, ())) || return false
    return all(ci.edges) do @nospecialize e
        callee = e isa CodeInstance ? Base.get_ci_mi(e) : e
        !(callee isa MethodInstance) || all(f, get(notes.of, callee, ()))
    end
end

function can_save_run(run::InferenceRun, uses::Uses, notes::Notes)
    needs_rerun(run, notes) || return true
    stable = get!(() -> run_again(run) === run.result, notes.stable, run_key(run))
    uses[end] |= stable ? RUNS : UNSTABLE_RUNS
    return notes.results[run_key(run)] !== missing &&
        can_save(run.f, uses) && can_save_parts(run.args, uses) && can_save_parts(run.result, uses)
end

# What to run again before `cis` can be used, or the code that `records` name
function runs_to_check(cis::Vector{Any}, records::Vector{Any}, notes::Notes)
    runs = IdDict{SimpleVector,InferenceRun}()
    seen = IdSet{CodeInstance}()
    work = copy(cis)
    for r in records, list in (link_defines(r), link_calls(r), link_refs(r))
        append!(work, Iterators.filter(@nospecialize(x) -> x isa CodeInstance && !in_image(x), list))
    end
    while !isempty(work)
        ci = pop!(work)::CodeInstance
        ci in seen && continue
        push!(seen, ci)
        append!(work, new_callees(ci))
        each_note(ci, notes) do run
            if needs_rerun(run, notes)
                runs[run_key(run)] = InferenceRun(run.f, run.args, run.result, nothing)
            end
            true
        end
    end
    # in the order inference ran them, so that a generator that counts gives the same
    return sort!(collect(Any, values(runs)); by = run -> notes.order[run_key(run)])
end

# A call was not inferred since more than `limit` methods match. That code may not refer to the
# package that brought the last of them, but would be rejected without it, so add it to `uses`.
# Returns false if this session added methods itself to get there.
function can_save_too_many(@nospecialize(sig), limit::Int, uses::Uses, notes::Notes)
    worlds = (session[]::Session).world_at_load
    i = get!(notes.past_limit, Core.svec(sig, limit)) do
        too_many(i) = Base._methods_by_ftype(sig, limit, worlds[i]) === nothing
        lo, hi = 1, length(worlds) + 1
        too_many(lo) && return lo # usual, as the methods are in the system image
        while lo < hi
            mid = (lo + hi) >>> 1
            too_many(mid) ? (hi = mid) : (lo = mid + 1)
        end
        return lo
    end
    i <= length(worlds) || return false
    return can_save(loaded_modules_order[i], uses)
end

# Whether `ci` refers to nothing that other sessions don't have, apart from the
# `CodeInstance`s among its edges
function can_save_alone(ci::CodeInstance, uses::Uses, debuginfos::DebugInfoUses, notes::Notes)
    ci.owner === nothing && ci.max_world == typemax(UInt) && !in_image(ci) && isdefined(ci, :inferred) || return false
    mi = ci.def
    mi isa MethodInstance && can_save(mi, uses) && can_save(ci.rettype, uses) && can_save(ci.exctype, uses) || return false
    if isdefined(ci, :rettype_const)
        c = ci.rettype_const
        if c isa Tuple{Any,Vector{Any}} # the fields of a `PartialStruct`
            all(@nospecialize(x) -> can_save(x, uses), c[2]) || return false
        else
            can_save(c, uses) || return false
        end
    end
    each_note(run -> can_save_run(run, uses, notes), ci, notes) || return false
    for (i, e) in enumerate(ci.edges)
        e isa CodeInstance && !in_image(e) && continue
        can_save(e, uses) || return false
        e isa Core.TooManyMatches && !can_save_too_many(ci.edges[i-1], e.limit, uses, notes) && return false
    end
    ci.min_world >= unsafe_load(cglobal(:jl_first_image_replacement_world, UInt)) &&
        uses_changed_global(mi.def::Method) && return false
    return can_save_roots(mi.def::Method, uses) && can_save_debuginfo(ci.debuginfo, uses, debuginfos)
end

new_callees(ci::CodeInstance) = (e::CodeInstance for e in ci.edges if e isa CodeInstance && !in_image(e))

# The code to save, grouped by the images it refers to, so that any session that loads those
# can use it. Leaves out what it didn't get to by `deadline`.
function select(s::Session, inferred::Vector{Any}, notes::Notes, deadline::UInt64)
    known = Set{Int}(image_index(m) for m in available(s) if in_image(m))
    with_runs = Int[image_index(m) for m in s.loaded_with_runs]
    uses = IdDict{CodeInstance,Uses}()
    debuginfos = DebugInfoUses()
    nimages = ccall(:jl_live_image_nimages, Csize_t, ())
    for ci in inferred
        ci isa CodeInstance && !haskey(uses, ci) || continue
        time_ns() < deadline || break
        u = zeros(UInt8, nimages + 1)
        can_save_alone(ci, u, debuginfos, notes) && (uses[ci] = u)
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
        ccall(:jl_live_image_close, Cvoid, (Ptr{UInt8}, Csize_t), u, nimages)
        # such as the types of an image that could not be used
        all(i -> u[i] == 0 || i in known, 1:nimages) || continue
        any(i -> u[i] != 0, with_runs) && (u[end] |= RUNS)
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
function ready_at(s::Session, uses::Uses)
    at = 0
    for (m, n) in zip(loaded_modules_order, s.inferred_at_load)
        in_image(m) && uses[image_index(m)] != 0 && (at = max(at, n))
    end
    return at
end

# Add each group that isn't worth an image to the next one that refers to all it does. Not to
# one that loads only after the code was needed, as a package load would then always infer it
# again. Keep it if there is none and an earlier session dropped all of its code; otherwise add
# it to `dropped`.
function merge_small!(s::Session, inferred::Vector{Any}, groups::Vector{Pair{Uses,Vector{Any}}}, seen::Set{UInt64}, dropped::Vector{UInt64})
    sort!(groups; by = g -> sum(Int, g[1]))
    ready = Int[ready_at(s, g[1]) for g in groups]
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
            ready[j] < first_needed && uses[end] == groups[j][1][end] && all(k -> uses[k] <= groups[j][1][k], eachindex(uses))
        end
        if j === nothing
            keys = sig_keys(cis)
            if all(in(seen), keys)
                i += 1
                continue
            end
            append!(dropped, Iterators.filter(!in(seen), keys))
        else
            append!(groups[j][2], cis)
        end
        deleteat!(groups, i)
        deleteat!(ready, i)
    end
    return groups
end

image_index(m::Module) = ccall(:jl_external_blob_index, Csize_t, (Any,), m) + 1

# The link records to save with each group. A record goes with the smallest group that can refer
# to all it does. The code it refers to may be saved with other groups; a session that uses
# the record finds that code in its cache.
function attach_records(groups::Vector{Pair{Uses,Vector{Any}}}, records::Vector{Any})
    group_of = IdDict{CodeInstance,Int}()
    for (i, (_, cis)) in enumerate(groups), ci in cis
        group_of[ci::CodeInstance] = i
    end
    attached = Vector{Any}[Any[] for _ in groups]
    isempty(groups) && return attached
    nimages = length(groups[1][1])
    for r in records
        r = r::LinkRecord
        u = zeros(UInt8, nimages)
        ok = true
        for list in (link_defines(r), link_calls(r), link_refs(r)), x in list
            if x isa CodeInstance && !in_image(x)
                g = get(group_of, x, 0)
                ok = g != 0
                ok && (u .|= groups[g][1])
            else
                ok = can_save(x, u)
            end
            ok || break # out of both loops
        end
        ok || continue
        # groups are sorted by the number of images they refer to
        i = findfirst(g -> all(k -> u[k] <= g[1][k], eachindex(u)), groups)
        i === nothing || push!(attached[i], r)
    end
    return attached
end

# Stop keeping what the session infers. What it kept so far is still saved at exit.
stop() = ccall(:jl_stop_live_image, Cvoid, ())

function save(code::Integer)
    s = session[]
    s === nothing && return
    # what the saving itself compiles is not part of the session, and must load nothing
    stop()
    ccall(:jl_set_saved_code_loader, Cvoid, (Any,), nothing)
    # nor is it traced, as writing to a full pipe that nobody reads any more would block the exit
    for option in (:trace_compile, :trace_dispatch)
        p = cglobal(:jl_options) + fieldoffset(JLOptions, fieldindex(JLOptions, option))
        unsafe_store!(Ptr{Ptr{UInt8}}(p), C_NULL)
    end
    code == 0 && save_session(s, s.inferred, SAVE_TIMEOUT_NS)
    nothing
end

# Save what a REPL has so far if it stays idle, so that other sessions can use it before this one
# exits. The caller closes the timer when there is input.
function save_when_idle()
    s = session[]
    s === nothing && return nothing
    return Timer(_ -> save_so_far(s), IDLE_SECONDS; spawn = true)
end

function save_so_far(s::Session, min_seconds::Float64 = IDLE_MIN_SECONDS)
    # empty if the session no longer keeps what it infers
    inferred = ccall(:jl_copy_newly_inferred, Any, (Csize_t,), 0)::Vector{Any}
    new = Any[ci for ci in Iterators.drop(inferred, s.nsaved) if ci isa CodeInstance]
    saved_seconds(new) >= min_seconds && save_session(s, inferred, IDLE_SAVE_TIMEOUT_NS)
    nothing
end

# The link records so far. The runtime adds later ones to another vector.
function take_link_records!(s::Session)
    added = s.link_records
    s.link_records = Any[]
    saving = ccall(:jl_saving_live_image, Cint, ()) != 0
    ccall(:jl_codecache_record, Cvoid, (Any,), saving ? s.link_records : nothing)
    return append!(s.earlier_link_records, added)
end

# Serialize the code in groups, each as the bytes of an image, the build ids it requires, and
# its signatures. Holds the package loading lock, so that no image loads meanwhile. The runtime
# suspends the other threads while it writes the images, and checks first that the code is
# still valid.
function serialize(s::Session, inferred::Vector{Any}, stash::Vector{Any}, timeout::UInt64, deadline::UInt64)
    images = Tuple{Vector{UInt8},Vector{UInt128},Signatures}[]
    dropped_key = append!(index_key(), 0x01)
    earlier = collect(reinterpret(UInt64, something(kvget(dropped_key), UInt8[])))
    dropped = UInt64[]
    digest = ccall(:jl_codecache_env_digest, Any, ())
    (islocked(Base.require_lock) || !trylock(Base.require_lock)) && return images
    try
        notes = Notes(inferred)
        groups, init_groups = select(s, inferred, notes, deadline - timeout ÷ 2)
        groups = merge_small!(s, inferred, collect(groups), setdiff!(Set(earlier), s.dropped), dropped)
        setdiff!(dropped, s.dropped)
        union!(s.dropped, dropped)
        # init code runs on every load, and a bigger group would load after it runs
        append!(groups, init_groups)
        sort!(groups; by = g -> sum(Int, g[1]))
        attached = attach_records(groups, take_link_records!(s))
        required = Vector{Any}[Any[m for m in available(s) if in_image(m) && uses[image_index(m)] != 0]
                               for (uses, _) in groups]
        runs = Vector{Any}[runs_to_check(cis, records, notes) for ((_, cis), records) in zip(groups, attached)]
        work = Any[Core.svec(cis, mods, isempty(records) ? records : pushfirst!(records, digest), rs)
                   for ((_, cis), mods, records, rs) in zip(groups, required, attached, runs)]
        saved = ccall(:jl_save_live_images, Any, (Any, Any, Any, UInt64), s.owner, work, stash, deadline)
        saved === nothing && return images
        for (i, data) in enumerate(saved::Vector{Any})
            if !(data isa Vector{UInt8})
                @debug "code cache: group not saved" cannot_save = data isa SimpleVector ? typeof(data[1]) : "timeout"
                continue
            end
            # code that needs a package loads with it, unless that takes running package code
            on_demand = groups[i][1][end] != 0 || !any(m -> m in loaded_modules_order && image_index(m) != image_index(Base), required[i])
            records = (work[i]::SimpleVector)[3]::Vector{Any} # empty if the group was saved without them
            defined = Any[ci for r in records if on_demand && r isa LinkRecord for ci in link_defines(r)]
            push!(images, (data, UInt128[module_build_id(m) for m in required[i]],
                Signatures(on_demand, sig_keys(groups[i][2]), sig_keys(defined))))
        end
    finally
        unlock(Base.require_lock)
    end
    isempty(dropped) || update(dropped_key) do data
        ids = append!(collect(reinterpret(UInt64, something(data, UInt8[]))), dropped)
        collect(reinterpret(UInt8, ids[max(1, end - MAX_DROPPED + 1):end]))
    end
    return images
end

# Drop the images that could not be loaded and those that need them
function drop_failed!(images::Vector{SavedImage}, failed::Set{UInt128})
    gone = copy(failed)
    # an image comes after those it needs
    filter!(images) do s
        s.id in gone || any(in(gone), s.requires) || return true
        push!(gone, s.id)
        return false
    end
end

# While there are too many images, drop the oldest that no other image needs
function prune!(images::Vector{SavedImage}, new::Vector{SavedImage})
    # drop first what was read longest ago, or never read since it was saved
    atime(s) = ccall(:jl_objcache_kv_atime, Int64, (Cstring, Ptr{UInt8}, Csize_t),
        NAMESPACE, bytes(UInt128[s.id]), 16)
    while length(images) > MAX_IMAGES
        needed = Set{UInt128}(id for s in images for id in s.requires)
        old = findall(s -> !(s.id in needed) && !any(n -> n.id == s.id, new), images)
        # what this session saved goes only if every older image is needed
        isempty(old) && (old = findall(s -> !(s.id in needed), images))
        deleteat!(images, argmin(i -> atime(images[i]), old))
    end
    return images
end

# Whether this session added methods to a function of an image, or a constructor of its types
function extends_images()
    contributors = Core.methodtable.contributors
    for i in 1:2:length(contributors)
        isassigned(contributors, i) && isassigned(contributors, i + 1) || continue
        # a negative tag is for methods in no image
        in_image(contributors[i]) && any(<(0), contributors[i + 1]::Vector{Int32}) && return true
    end
    return false
end

# Save all of `inferred`, also what an earlier save had, as new code may belong in the same image
function save_session(s::Session, inferred::Vector{Any}, timeout::UInt64)
    length(inferred) > s.nsaved || return
    unsafe_load(cglobal(:jl_image_setting_changed, UInt8)) == 0 || return
    deadline = time_ns() + timeout
    try
        # the link records of an image, the code to run first, and the modules whose methods were
        # present, or `nothing` if other methods were too
        loaded = extends_images() ? nothing : UInt128[module_build_id(m) for m in loaded_modules_order]
        stash = Any[nothing, nothing, loaded]
        Core.declare_const(s.owner, :stash, stash)
        new = SavedImage[]
        sigs = Dict{UInt128,Union{Nothing,Signatures}}()
        for (data, requires, signatures) in serialize(s, inferred, stash, timeout, deadline)
            time_ns() < deadline || break # an image only needs earlier ones
            checksum = GC.@preserve data unsafe_load(Ptr{UInt32}(pointer(data, 21)))
            id = (UInt128(checksum) << 64) | (module_build_id(s.owner) % UInt64)
            kvput(bytes(UInt128[id]), data) == 1 || continue
            write_sigs(id, signatures)
            sigs[id] = signatures
            push!(new, SavedImage(id, requires))
        end
        isempty(new) && isempty(s.failed) || add_to_index(new, sigs, s.failed, s.saved)
        append!(s.saved, new)
        # otherwise the next save tries again
        isempty(new) || time_ns() >= deadline || (s.nsaved = length(inferred))
    catch err
        @debug "code cache: not saved" exception = err
    end
    nothing
end

end # module CodeCache
