# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache, shared by every session, of what inference found for code that uses packages.
# At exit, a session saves the code it inferred as images in the database of the native code
# cache, one for each group of code that refers to the same packages. A later session loads an
# image once its packages are loaded. That code then needs no inference, and its native code
# comes from the native code cache.
module CodeCache

using ..Base: IdSet, loaded_modules_order, module_build_id
using Core: CodeInfo, CodeInstance, MethodInstance, DebugInfo, SimpleVector
using ..Compiler: NUM_IR_FLAGS, _uncompressed_ir
using ..Compiler.ReinferUtils: anygr, binding_changed_since_require_world

struct SavedImage
    id::UInt128                # build id of its module
    requires::Vector{UInt128}  # build ids of the modules to have loaded first, in order
end

# What the cache knows about this session. The package loading lock guards the last three fields.
# The runtime adds to `inferred`, so saving reads it once that has stopped.
struct Session
    owner::Module                # owns what this session saves
    inferred::Vector{Any}
    waiting::Vector{SavedImage}  # the images in the database that are not loaded
    loaded::Vector{Module}       # the images this session loaded, which later ones can refer to
    failed::Set{UInt128}         # and those it couldn't
    Session(owner::Module) = new(owner, Any[], SavedImage[], Module[], Set{UInt128}())
end
const session = Ref{Union{Nothing,Session}}(nothing)

const NAMESPACE = "julia-codecache"
# Each costs startup about 0.01 ms. With too few, sessions keep replacing each other's code.
const MAX_IMAGES = 256
# Loading an image takes up to 1 ms, so code that took little time to compile is not worth one.
const MIN_SECONDS = Ref(0.02)
# how long the other threads get to stop when saving
const SUSPEND_TIMEOUT_NS = UInt64(100_000_000)
# After this long, saving skips what is left, so that a big session doesn't hold up the exit.
const SAVE_TIMEOUT_NS = UInt64(5_000_000_000)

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
# everything that all the sessions that can share images have in common
index_key() = bytes(UInt128[module_build_id(Base), module_build_id(Core), ccall(:jl_cache_flags, UInt8, ())])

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

# Replace the value under `key` by what `f` makes of it, unless other sessions keep changing it
function update(f, key::Vector{UInt8})
    for _ in 1:10
        stored = kvget(key)
        kvput(key, f(stored), stored) == -1 || return
    end
end

# Add `new` to the index, and drop the images in `failed`
function add_to_index(new::Vector{SavedImage}, failed::Set{UInt128})
    update(index_key()) do data
        images = drop_failed!(read_index(data), failed)
        filter!(s -> !any(n -> n.id == s.id, new), images)
        words = UInt128[]
        for s in prune!(append!(images, new))
            push!(words, s.id, length(s.requires))
            append!(words, s.requires)
        end
        bytes(words)
    end
end

function start()
    s = Session(Module(:CodeCacheImage, false, false))
    append!(s.waiting, read_index())
    session[] = s
    ccall(:jl_set_newly_inferred, Cvoid, (Any,), s.inferred)
    ccall(:jl_start_live_image, Cvoid, (Any,), s.owner)
    atexit(save)
    nothing
end

# called when the modules of a package image are loaded
function on_load()
    s = session[]
    s === nothing && return
    @lock Base.require_lock begin
        isempty(s.waiting) && return
        # in the loading world, so that loaded packages can't invalidate this code
        world = Base._require_world_age[]
        world == typemax(UInt) && (world = Base.get_world_counter())
        Base.invoke_in_world(world, load_ready, s)
    end
    nothing
end

available(s::Session) = Module[loaded_modules_order; s.loaded]

# requires the package loading lock
function load_ready(s::Session)
    have = Dict{UInt128,Module}(module_build_id(m) => m for m in available(s))
    while true
        i = findfirst(image -> all(in(keys(have)), image.requires), s.waiting)
        i === nothing && return
        image = popat!(s.waiting, i)
        try
            m = restore(image, Any[have[id] for id in image.requires])
            if m === nothing
                push!(s.failed, image.id)
            else
                push!(s.loaded, m)
                have[image.id] = m
            end
        catch err
            # the session works without it
            @debug "code cache: image not loaded" exception = err
            push!(s.failed, image.id)
        end
    end
end

# Returns the module of the image, or `nothing` if it was evicted or damaged
function restore(image::SavedImage, deps::Vector{Any})
    data = kvget(bytes(UInt128[image.id]))
    data === nothing && return nothing
    sv = ccall(:jl_restore_live_image, Any, (Ptr{UInt8}, Csize_t, Any, Cstring), data, length(data), deps, "the code cache")
    sv isa Exception && throw(sv)
    images, edges = (sv::SimpleVector)[1]::Vector{Any}, sv[3]::Vector{Any}
    Base.ReinferUtils.insert_backedges_typeinf(edges)
    return images[end]::Module
end

in_image(@nospecialize(x)) = ccall(:jl_object_in_image, UInt8, (Any,), x) != 0
image_index(m::Module) = ccall(:jl_external_blob_index, Csize_t, (Any,), m) + 1

# Which images some code refers to: a byte for each loaded image
const Uses = Vector{UInt8}

# Whether other sessions can find or rebuild `x`. Adds the images it refers to to `uses`.
can_save(@nospecialize(x), uses::Uses) = ccall(:jl_live_image_can_save, Cint, (Any, Ptr{UInt8}), x, uses) != 0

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

# What inference noted about the code it inferred: the methods because of which it gave up on
# a call, and the code it ran
struct Notes
    of::IdDict{MethodInstance,Vector{Any}}
    unproven::IdDict{CodeInstance,Bool}
end

function Notes(inferred::Vector{Any})
    notes = Notes(IdDict{MethodInstance,Vector{Any}}(), IdDict{CodeInstance,Bool}())
    for x in inferred
        x isa SimpleVector && x[1] isa MethodInstance || continue
        append!(get!(Vector{Any}, notes.of, x[1]), Iterators.drop(x, 1))
    end
    return notes
end

# Whether only package code, or an assertion about it, says that a run of `code` always gives the
# same. Otherwise inference proved it, and the edges cover that.
function unproven(@nospecialize(code), notes::Notes)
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
function each_note(f, ci::CodeInstance, notes::Notes)
    all(f, get(notes.of, ci.def, ())) || return false
    return all(ci.edges) do @nospecialize e
        callee = e isa CodeInstance ? Base.get_ci_mi(e) : e
        !(callee isa MethodInstance) || all(f, get(notes.of, callee, ()))
    end
end

# What package code gave when inference ran it may depend on the state of this session
can_save_note(@nospecialize(note), uses::Uses, notes::Notes) =
    note isa Method ? can_save(note, uses) : !unproven(note, notes)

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
    each_note(@nospecialize(note) -> can_save_note(note, uses, notes), ci, notes) || return false
    for e in ci.edges
        e isa CodeInstance && !in_image(e) && continue
        can_save(e, uses) || return false
    end
    ci.min_world >= unsafe_load(cglobal(:jl_first_image_replacement_world, UInt)) &&
        uses_changed_global(mi.def::Method) && return false
    return can_save_roots(mi.def::Method, uses) && can_save_debuginfo(ci.debuginfo, uses, debuginfos)
end

new_callees(ci::CodeInstance) = (e::CodeInstance for e in ci.edges if e isa CodeInstance && !in_image(e))

# The code to save, grouped by the images it refers to, so that any session that loads those
# can use it. Leaves out what it didn't get to by `deadline`.
function select(s::Session, deadline::UInt64)
    known = Set{Int}(image_index(m) for m in available(s) if in_image(m))
    notes = Notes(s.inferred)
    uses = IdDict{CodeInstance,Uses}()
    debuginfos = DebugInfoUses()
    nimages = ccall(:jl_live_image_nimages, Csize_t, ())
    for ci in s.inferred
        ci isa CodeInstance && !haskey(uses, ci) || continue
        time_ns() < deadline || break
        u = zeros(UInt8, nimages)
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
    groups = Dict{Uses,Vector{Any}}()
    for ci in s.inferred # in this order
        ci isa CodeInstance || continue
        u = pop!(uses, ci, nothing)
        u === nothing && continue
        ccall(:jl_live_image_close, Cvoid, (Ptr{UInt8}, Csize_t), u, nimages)
        # such as the types of an image that could not be used
        all(i -> u[i] == 0 || i in known, 1:nimages) || continue
        push!(get!(Vector{Any}, groups, u), ci)
    end
    return groups
end

# The time saved by not inferring and compiling `cis` again. The runtime stores the bits of a
# `Float16`, and adds the time to compile a batch to each of its code instances.
seconds(t) = Float64(reinterpret(Float16, t))
saved_seconds(cis::Vector{Any}) = sum(ci -> seconds((ci::CodeInstance).time_infer_self), cis; init = 0.0) +
    maximum(ci -> seconds((ci::CodeInstance).time_compile), cis; init = 0.0)

# Serialize the code in groups, each as the bytes of an image and the build ids it requires.
# Holds the package loading lock, so that no image loads meanwhile. The runtime suspends the
# other threads while it writes the images, and checks first that the code is still valid.
function serialize(s::Session, deadline::UInt64)
    images = Tuple{Vector{UInt8},Vector{UInt128}}[]
    (islocked(Base.require_lock) || !trylock(Base.require_lock)) && return images
    try
        required = Vector{Any}[]
        work = Any[]
        for (uses, cis) in sort!(collect(select(s, deadline - SAVE_TIMEOUT_NS ÷ 2)); by = g -> sum(Int, g[1]))
            saved_seconds(cis) >= MIN_SECONDS[] || continue
            mods = Any[m for m in available(s) if in_image(m) && uses[image_index(m)] != 0]
            # TODO: code that needs no package would have to load at every start
            all(m -> image_index(m) == image_index(Base), mods) && continue
            push!(required, mods)
            push!(work, Core.svec(cis, mods))
        end
        saved = ccall(:jl_save_live_images, Any, (Any, Any, UInt64, UInt64), s.owner, work, SUSPEND_TIMEOUT_NS, deadline)
        saved === nothing && return images
        for (data, mods) in zip(saved::Vector{Any}, required)
            if data isa Vector{UInt8}
                push!(images, (data, UInt128[module_build_id(m) for m in mods]))
            else
                @debug "code cache: group not saved" cannot_save = data isa SimpleVector ? typeof(data[1]) : "timeout"
            end
        end
    finally
        unlock(Base.require_lock)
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
function prune!(images::Vector{SavedImage})
    while length(images) > MAX_IMAGES
        needed = Set{UInt128}(id for s in images for id in s.requires)
        deleteat!(images, findfirst(s -> !(s.id in needed), images)::Int)
    end
    return images
end

# Stop keeping what the session infers. What it kept so far is still saved at exit.
stop() = ccall(:jl_stop_live_image, Cvoid, ())

function save(code::Integer)
    s = session[]
    s === nothing && return
    stop() # what the saving itself compiles is not part of the session
    code == 0 && !isempty(s.inferred) || return
    unsafe_load(cglobal(:jl_image_setting_changed, UInt8)) == 0 || return
    deadline = time_ns() + SAVE_TIMEOUT_NS
    try
        new = SavedImage[]
        for (data, requires) in serialize(s, deadline)
            time_ns() < deadline || break # an image only needs earlier ones
            checksum = GC.@preserve data unsafe_load(Ptr{UInt32}(pointer(data, 21)))
            id = (UInt128(checksum) << 64) | (module_build_id(s.owner) % UInt64)
            kvput(bytes(UInt128[id]), data) == 1 && push!(new, SavedImage(id, requires))
        end
        isempty(new) && isempty(s.failed) || add_to_index(new, s.failed)
    catch err
        @debug "code cache: not saved" exception = err
    end
    nothing
end

end # module CodeCache
