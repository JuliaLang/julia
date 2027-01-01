# This file is a part of Julia. License is MIT: https://julialang.org/license

using ..Compiler: _uncompressed_ir, specializations, get_ci_mi, convert, generating_output, has_image_globalref,
    PARTITION_KIND_FAILED, PARTITION_FLAG_EXPORTED, PARTITION_FLAG_DEPRECATED,
    BINDING_FLAG_ANY_IMPLICIT_EDGES, binding_kind, partition_restriction,
    is_some_explicit_imported, is_some_cyclic_imported, is_some_implicit, SizeUnknown, maybe_add_binding_backedge!, lookup_binding_partition, walk_binding_partition, binding_access_key, userefs,
    MaybeCompressed, LeafAccess, is_some_guard
using .Core: SimpleVector, CodeInfo

function foreachgr(visit, src::CodeInfo)
    stmts = src.code
    for i = 1:length(stmts)
        stmt = stmts[i]
        isa(stmt, GlobalRef) && visit(stmt)
        for ur in userefs(stmt)
            arg = ur[]
            isa(arg, GlobalRef) && visit(arg)
        end
    end
end

function anygr(visit, src::CodeInfo)
    stmts = src.code
    for i = 1:length(stmts)
        stmt = stmts[i]
        if isa(stmt, GlobalRef)
            visit(stmt) && return true
            continue
        end
        for ur in userefs(stmt)
            arg = ur[]
            isa(arg, GlobalRef) && visit(arg) && return true
        end
    end
    return false
end

function should_invalidate_code_for_globalref(gr::GlobalRef, src::CodeInfo)
    isgr(g::GlobalRef) = gr.mod == g.mod && gr.name === g.name
    isgr(g) = false
    return anygr(isgr, src)
end

function scan_edge_list(ci::Core.CodeInstance, binding::Core.Binding)
    isdefined(ci, :edges) || return false
    edges = ci.edges
    i = 1
    while i <= length(edges)
        if isassigned(edges, i) && edges[i] === binding
            return true
        end
        i += 1
    end
    return false
end

function invalidate_method_for_globalref!(gr::GlobalRef, method::Method, invalidated_bpart::Core.BindingPartition, new_max_world::UInt)
    invalidate_all = false
    binding = convert(Core.Binding, gr)
    if isdefined(method, :source) && isa(method.source, MaybeCompressed)
        src = _uncompressed_ir(method)
        invalidate_all = should_invalidate_code_for_globalref(gr, src)
    end
    if invalidate_all && !generating_output()
        @atomic method.did_scan_source |= 0x4
    end
    invalidated_any = false
    for mi in specializations(method)
        isdefined(mi, :cache) || continue
        ci = mi.cache
        invalidated = false
        while true
            if ci.max_world > new_max_world && (invalidate_all || scan_edge_list(ci, binding))
                ccall(:jl_invalidate_code_instance, Cvoid, (Any, UInt), ci, new_max_world)
                invalidated = true
            end
            isdefined(ci, :next) || break
            ci = ci.next
        end
        invalidated && ccall(:jl_maybe_log_binding_invalidation, Cvoid, (Any,), mi)
        invalidated_any |= invalidated
    end
    return invalidated_any
end

# What matters to the resolution of this name in modules that are `using` this one. They ignore it if it is
# undefined, but if it is ambiguous here, it is also ambiguous there. `leaf` is what `bpart` resolves to.
export_affecting_partition_flags(bpart::Core.BindingPartition, leaf::LeafAccess) =
    (binding_kind(leaf.partition) == PARTITION_KIND_FAILED,
     is_some_guard(binding_kind(leaf.partition)),
     (bpart.kind & PARTITION_FLAG_EXPORTED) != 0,
     (bpart.kind & PARTITION_FLAG_DEPRECATED) != 0)

function invalidate_code_for_globalref!(b::Core.Binding, invalidated_bpart::Core.BindingPartition, new_bpart::Core.BindingPartition, new_max_world::UInt,
                                         visited::Union{Nothing, IdSet{Core.BindingPartition}}=nothing)
    gr = b.globalref
    queued_bindings = Tuple{Core.Binding, Core.BindingPartition, Core.BindingPartition}[]    # defer handling these to keep the logging coherent

    if new_bpart !== invalidated_bpart && is_some_explicit_imported(binding_kind(new_bpart))
        # The source of a new import may itself have been found in `b` through `using`. Neither
        # provides a value for the other, so resolve the source again before checking what `b` is now.
        source_binding, source = b, new_bpart
        while is_some_explicit_imported(binding_kind(source))
            source_binding = partition_restriction(source)::Core.Binding
            source = lookup_binding_partition(new_max_world+1, source_binding)
        end
        if is_some_implicit(binding_kind(source)) && source.min_world <= new_max_world
            new_source = ccall(:jl_maybe_reresolve_implicit, Any, (Any, Csize_t), source_binding, new_max_world)::Core.BindingPartition
            new_source === source || push!(queued_bindings, (source_binding, source, new_source))
        end
    end

    (_, ileaf) = walk_binding_partition(b, invalidated_bpart, new_max_world, false)
    (_, nleaf) = walk_binding_partition(b, new_bpart, new_max_world+1, false)

    # `binding_access_key` captures everything inference/codegen accesses about a binding partition.
    # If this information does not change, we do not need to invalidate any code that inference created
    # because we know that the result will not change.
    need_to_invalidate_code = binding_access_key(ileaf) !== binding_access_key(nleaf)

    # If `b` was part of a cycle of imports, or imported from one, and now leads somewhere else, then the
    # import that is marked as cyclic (see `PARTITION_KIND_CYCLIC_IMPORTED`) might not be anymore. It is
    # among those that get visited below, also if `b` remains undefined.
    if is_some_cyclic_imported(binding_kind(ileaf.partition)) && ileaf.binding !== nleaf.binding
        need_to_invalidate_code = true
    end

    need_to_invalidate_export = export_affecting_partition_flags(invalidated_bpart, ileaf) !==
                                export_affecting_partition_flags(new_bpart, nleaf)

    invalidated_any = false
    if need_to_invalidate_code
        scan_pending_images!(b)
        if (b.flags & BINDING_FLAG_ANY_IMPLICIT_EDGES) != 0
            nmethods = ccall(:jl_module_scanned_methods_length, Csize_t, (Any,), gr.mod)
            for i = 1:nmethods
                method = ccall(:jl_module_scanned_methods_getindex, Any, (Any, Csize_t), gr.mod, i)::Method
                invalidated_any |= invalidate_method_for_globalref!(gr, method, invalidated_bpart, new_max_world)
            end
        end
    end

    if need_to_invalidate_code || need_to_invalidate_export
        nbackedges = ccall(:jl_binding_backedges_length, Csize_t, (Any,), b)
        for i = 1:nbackedges
            edge = ccall(:jl_binding_backedges_getindex, Any, (Any, Csize_t), b, i)
            if isa(edge, Core.Binding)
                # Modules that are `using` the importing module can be affected even if code is not
                isdefined(edge, :partitions) || continue
                latest_bpart = edge.partitions
                latest_bpart.max_world == typemax(UInt) || continue
                # Backedges of imports that were replaced since are still there
                kind = binding_kind(latest_bpart)
                (is_some_explicit_imported(kind) || is_some_cyclic_imported(kind)) || continue
                partition_restriction(latest_bpart) === b || continue
                # If this partition was created during this invalidation, it has been handled already (see
                # below). `edge` can be the binding that was replaced in the first place, or a cyclic import
                # that got resolved, which may have more than one backedge.
                latest_bpart.min_world > new_max_world && continue
                new_bpart = latest_bpart
                if is_some_cyclic_imported(kind)
                    new_bpart = ccall(:jl_resolve_import_cycle, Any, (Any, Csize_t), edge, new_max_world)::Core.BindingPartition
                    new_bpart === latest_bpart && continue # still undefined
                end
                push!(queued_bindings, (edge, latest_bpart, new_bpart))
            elseif !need_to_invalidate_code
                continue
            elseif isa(edge, CodeInstance)
                ccall(:jl_invalidate_code_instance, Cvoid, (Any, UInt), edge, new_max_world)
                invalidated_any = true
            else
                invalidated_any |= invalidate_method_for_globalref!(gr, edge::Method, invalidated_bpart, new_max_world)
            end
        end

        # This binding was exported - we need to check all modules that `using` us to see if they
        # have a binding that is affected by this change.
        usings_backedges = ccall(:jl_get_module_usings_backedges, Any, (Any,), gr.mod)
        if usings_backedges !== nothing
            for user::Module in usings_backedges::Vector{Any}
                user_binding = ccall(:jl_get_module_binding_or_nothing, Any, (Any, Any), user, gr.name)::Union{Core.Binding, Nothing}
                user_binding === nothing && continue
                isdefined(user_binding, :partitions) || continue
                latest_bpart = user_binding.partitions
                latest_bpart.max_world == typemax(UInt) || continue
                is_some_implicit(binding_kind(latest_bpart)) || continue
                new_bpart = ccall(:jl_maybe_reresolve_implicit, Any, (Any, Csize_t), user_binding, new_max_world)
                if latest_bpart.min_world > new_max_world
                    # Either this binding was already re-resolved in this world and queued then, because it
                    # reaches `b` through more than one `using` or because of another change in the same
                    # world, or a resolution materialized it just now and nothing compiled depends on it yet.
                    # Unless this change affects it as well, there is nothing left to do here.
                    new_bpart === latest_bpart && continue
                    latest_bpart = lookup_binding_partition(new_max_world, user_binding)
                end
                if need_to_invalidate_code || new_bpart !== latest_bpart
                    push!(queued_bindings, (convert(Core.Binding, user_binding), latest_bpart, new_bpart))
                end
            end
        end
    end
    invalidated_any && ccall(:jl_maybe_log_binding_invalidation, Cvoid, (Any,), invalidated_bpart)
    isempty(queued_bindings) && return nothing
    # The graph of imports can have cycles, so handle each of them only once
    visited === nothing && (visited = IdSet{Core.BindingPartition}())
    for (edge, invalidated_bpart, new_bpart) in queued_bindings
        new_bpart in visited && continue
        push!(visited, new_bpart)
        invalidate_code_for_globalref!(edge, invalidated_bpart, new_bpart, new_max_world, visited)
    end
    return nothing
end
invalidate_code_for_globalref!(gr::GlobalRef, invalidated_bpart::Core.BindingPartition, new_bpart::Core.BindingPartition, new_max_world::UInt) =
    invalidate_code_for_globalref!(convert(Core.Binding, gr), invalidated_bpart, new_bpart, new_max_world)

# Reconstruct, for a method whose source this process has not scanned yet, the invalidation
# that a binding change would have triggered had this code been present when it happened.
# Not every access records an edge (one inference left on the runtime path does not), so this
# source scan is what covers them, and it must ask the same question the edge check asks:
# `binding_changed_since_require_world`, not just "was this binding repartitioned".
function scan_new_method!(method::Method, world::UInt, image_backedges_only::Bool)
    isdefined(method, :source) || return
    isa(method.source, MaybeCompressed) || return
    if image_backedges_only && !has_image_globalref(method)
        return
    end
    _scan_method_source!(method, world, image_backedges_only)
end

# Methods awaiting image binding backedges. While `image_deps_unreplaced` holds,
# these backedges are unused. `scan_pending_images!` installs them when a binding
# in a dependency image is replaced.
mutable struct PendingImageScan
    const image::UInt # linkage blob
    const world::UInt
    const methods::Vector{Method}
    next::Union{PendingImageScan,Nothing}
end
mutable struct PendingImageScans
    @atomic head::Union{PendingImageScan,Nothing}
end
const PENDING_IMAGE_SCANS = PendingImageScans(nothing)

image_depends_on(image::UInt, blob::UInt) =
    ccall(:jl_linkage_blob_dep_world, Csize_t, (Csize_t, Csize_t), image, blob) != 0

# All images depend on `Main`. Scan methods that reference it at load time,
# since changes to its bindings do not trigger image scans.
names_main(method::Method) = method.module === Core.Main || !isa(method.source, String) ||
    ccall(:jl_method_has_root, Cint, (Any, Any), method, Core.Main) != 0

# Return whether the scan can be deferred, scanning methods that reference `Main` now.
function defers_image_scan(method::Method, world::UInt)
    isdefined(method, :source) || return false
    isa(method.source, MaybeCompressed) || return false
    has_image_globalref(method) || return false
    names_main(method) || return true
    _scan_method_source!(method, world, true)
    return false
end

# Defer scans for this image's methods and methods from earlier images with code in this image.
# Publish the pending scans before validating code or marking methods as scanned,
# so binding replacement finds them. Recheck for replacements after publishing;
# if a replacement already occurred, scan in full.
# With `stale`, the image's dependencies have replaced bindings: a method whose code can name a
# binding that this made stale is scanned in full (now, or for a method of another image when
# its code instance is validated), the others are deferred as above.
function defer_image_scans!(internal_methods::Vector{Any}, image::UInt, world::UInt,
                            stale::Union{Nothing,StaleBindings}=nothing)
    deferred = Method[]
    for item in internal_methods
        item isa Method || continue
        if stale !== nothing && names_stale_binding(item, world, stale)
            scan_new_method!(item, world, false)
        elseif defers_image_scan(item, world)
            push!(deferred, item)
        end
    end
    earlier = nothing
    for item in internal_methods
        item isa CodeInstance || continue
        method = get_ci_mi(item).def
        method isa Method || continue
        (method.did_scan_source & 0x1) == 0x0 || continue
        external_blob_index(method) == image && continue
        # Verification scans such a method in full, in the world in which it validates the code
        # instance. Scanned here, in `world`, it could miss a replacement made before that world
        # that did not find its backedges yet, and the recheck below does not scan it again.
        stale !== nothing && names_stale_binding(method, world, stale) && continue
        defers_image_scan(method, world) || continue
        earlier === nothing && (earlier = IdSet{Method}())
        method in earlier && continue
        push!(earlier, method)
        push!(deferred, method)
    end
    isempty(deferred) && return
    push_pending_image_scan!(PendingImageScan(image, world, deferred, nothing))
    for method in deferred
        @atomic method.did_scan_source |= 0x1
    end
    if stale === nothing
        ccall(:jl_linkage_blob_deps_replaced_locked, Cint, (Csize_t,), image) == 0 && return
    else
        # the methods were found clean in `world`: a replacement since then makes a new world
        ccall(:jl_get_world_counter_locked, Csize_t, ()) == world && return
    end
    world = get_world_counter()
    for method in deferred
        _scan_method_source!(method, world, false)
    end
    scan_new_methods!(internal_methods, world, false)
    nothing
end

function push_pending_image_scan!(pending::PendingImageScan)
    old = @atomic PENDING_IMAGE_SCANS.head
    while true
        pending.next = old
        old, ok = @atomicreplace PENDING_IMAGE_SCANS.head old => pending
        ok && break
    end
    nothing
end

# Install backedges for images that depend on the image containing `b`.
# Called only by `invalidate_code_for_globalref!` under `world_counter_lock`.
# Concurrent loads may enqueue scans after the drain; these remain pending until
# the next invalidation.
function scan_pending_images!(b::Core.Binding)
    (@atomic PENDING_IMAGE_SCANS.head) === nothing && return
    mod = b.globalref.mod
    mod === Core.Main && return
    blob = external_blob_index(mod)
    blob == typemax(UInt) && return # no image was built against this module
    pending = @atomicswap PENDING_IMAGE_SCANS.head = nothing
    unrelated = nothing
    while pending !== nothing
        next = pending.next
        if image_depends_on(pending.image, blob)
            for method in pending.methods
                _scan_method_source!(method, pending.world, true)
            end
        else
            pending.next = unrelated
            unrelated = pending
        end
        pending = next
    end
    while unrelated !== nothing
        next = unrelated.next
        push_pending_image_scan!(unrelated)
        unrelated = next
    end
    nothing
end

# What `jl_module_binding_changes` reports of a module
const MODULE_CHANGES_NO_IMAGE = Cint(0x1)  # `Main`, or a module of no image
const MODULE_CHANGES_REPLACED = Cint(0x2)  # its image had a binding replaced or a `using` added
const MODULE_CHANGES_DEPS = Cint(0x4)      # ... its image or a dependency of the image
const MODULE_CHANGES_REEXPORTS = Cint(0x8) # it has reexporting `using`s

module_binding_changes(m::Module) = ccall(:jl_module_binding_changes, Cint, (Any,), m)

function add_stale_bindings!(names::Vector{Symbol}, m::Module, world::UInt)
    table = ccall(:jl_module_bindings_table, Any, (Any,), m)::SimpleVector
    for i = 1:length(table)
        b = table[i]
        b isa Core.Binding || break
        isdefined(b, :partitions) || continue
        binding_changed_since_require_world(b, world) && push!(names, b.globalref.name)
    end
    return names
end

# The bindings of module `m` that a replacement can have made stale at `world`
# (`binding_changed_since_require_world`): `nothing` for none, `true` for possibly any, else
# their names.
function stale_binding_names(m::Module, world::UInt)
    changes = module_binding_changes(m)
    changes & (MODULE_CHANGES_NO_IMAGE | MODULE_CHANGES_REPLACED) == 0 || return true
    # A module of an image that neither it nor a dependency of it replaced holds the bindings it
    # was serialized with, which import only from those dependencies: importing from `Main` and
    # defining globals in other modules are errors during precompilation.
    changes & MODULE_CHANGES_DEPS == 0 && return nothing
    # Here the bindings are as serialized, but validated against changed dependencies, and those
    # they import from can be stale: check each one that has partitions. One without partitions
    # yet will resolve through the `using`s, which are as serialized too: check the bindings of
    # those whose dependencies changed (any of them if they reexport other modules).
    names = add_stale_bindings!(Symbol[], m, world)
    for u in ccall(:jl_module_usings, Any, (Any,), m)::Vector{Any}
        u = u::Module
        uchanges = module_binding_changes(u)
        uchanges & MODULE_CHANGES_NO_IMAGE == 0 || return true
        uchanges & MODULE_CHANGES_DEPS == 0 && continue
        uchanges & MODULE_CHANGES_REEXPORTS == 0 || return true
        add_stale_bindings!(names, u, world)
    end
    return isempty(names) ? nothing : names
end

function stale_binding_names(stale::StaleBindings, m::Module, world::UInt)
    if stale.world != world
        empty!(stale.modules)
        stale.world = world
    end
    names = get(stale.modules, m, stale)
    if names === stale
        names = stale.modules[m] = stale_binding_names(m, world)
    end
    return names::Union{Nothing,Bool,Vector{Symbol}}
end

# Add the names of the bindings of `m` that a replacement can have made stale at `world` to
# `wanted`; return false if that can be any of them.
function add_stale_binding_names!(wanted::Vector{Symbol}, stale::StaleBindings, m::Module, world::UInt)
    names = stale_binding_names(stale, m, world)
    names === true && return false
    names === nothing || append!(wanted, names::Vector{Symbol})
    return true
end

# Whether the code of `method` can name a binding that a replacement made stale at `world`,
# without decompressing it. The IR encodes the module of a GlobalRef inline only if it is
# `method.module`, `Core` or `Base`, and its name only if it is a common symbol: any other
# module or name is among the roots of the method.
function names_stale_binding(method::Method, world::UInt, stale::StaleBindings)
    isdefined(method, :source) || return false
    src = method.source
    src isa String || return src isa CodeInfo # uncompressed code: scan it
    wanted = Symbol[]
    for m in (method.module, Core, Base)
        add_stale_binding_names!(wanted, stale, m, world) || return true
    end
    roots = isdefined(method, :roots) ? method.roots : Any[]
    for i = 1:length(roots)
        r = roots[i]
        r isa Module || continue
        add_stale_binding_names!(wanted, stale, r, world) || return true
    end
    isempty(wanted) && return false
    for name in wanted
        ccall(:jl_ir_symbol_inline, Cint, (Any,), name) == 0 || return true
    end
    for i = 1:length(roots)
        r = roots[i]
        r isa Symbol || continue
        for name in wanted
            r === name && return true
        end
    end
    return false
end

function _scan_method_source!(method::Method, world::UInt, image_backedges_only::Bool)
    src = _uncompressed_ir(method)
    foreachgr(src) do gr::GlobalRef
        b = convert(Core.Binding, gr)
        if binding_changed_since_require_world(b, world)
            # TODO: We could turn this into an additional if condition. For now, use it as a reasonably cheap
            # additional consistency check
            @assert !image_backedges_only
            @atomic method.did_scan_source |= 0x4
        end
        maybe_add_binding_backedge!(b, method)
    end
    @atomic method.did_scan_source |= 0x1
end

function scan_new_methods!(internal_methods::Vector{Any}, world::UInt, image_backedges_only::Bool)
    if image_backedges_only && generating_output(true)
        # Replacing image bindings is forbidden during incremental precompilation - skip backedge insertion
        return
    end
    for method in internal_methods
        if isa(method, Method)
            scan_new_method!(method, world, image_backedges_only)
        end
    end
end
