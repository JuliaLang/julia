# This file is a part of Julia. License is MIT: https://julialang.org/license

using ..Compiler: _uncompressed_ir, specializations, get_ci_mi, convert, generating_output, has_image_globalref,
    PARTITION_KIND_FAILED, PARTITION_FLAG_EXPORTED, PARTITION_FLAG_DEPRECATED,
    BINDING_FLAG_ANY_IMPLICIT_EDGES, binding_kind, partition_restriction,
    is_some_imported, is_some_explicit_imported, is_some_cyclic_imported, is_some_implicit, SizeUnknown, maybe_add_binding_backedge!, lookup_binding_partition, walk_binding_partition, binding_access_key, userefs,
    MaybeCompressed, LeafAccess, is_some_guard
using .Core: SimpleVector, CodeInfo, ImportStatus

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

function scan_edge_list(ci::Core.CodeInstance, edge::Union{Core.Binding,ImportStatus})
    isdefined(ci, :edges) || return false
    edges = ci.edges
    i = 1
    while i <= length(edges)
        if isassigned(edges, i) && edges[i] === edge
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
    return invalidate_method_with_edge!(method, binding, new_max_world, invalidate_all)
end

function invalidate_method_with_edge!(method::Method, edge::Union{Core.Binding,ImportStatus}, new_max_world::UInt,
                                      invalidate_all::Bool=false)
    invalidated_any = false
    for mi in specializations(method)
        isdefined(mi, :cache) || continue
        ci = mi.cache
        invalidated = false
        while true
            if ci.max_world > new_max_world && (invalidate_all || scan_edge_list(ci, edge))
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

# `b` was an import and now isn't anymore, or the other way around, but an access gives the same as before.
# This only matters to code with an `ImportStatus` edge.
function invalidate_code_for_import_status!(b::Core.Binding, new_max_world::UInt)
    mod, status = b.globalref.mod, ImportStatus(b)
    if (b.flags & BINDING_FLAG_ANY_IMPLICIT_EDGES) != 0
        for i = 1:ccall(:jl_module_scanned_methods_length, Csize_t, (Any,), mod)
            method = ccall(:jl_module_scanned_methods_getindex, Any, (Any, Csize_t), mod, i)::Method
            invalidate_method_with_edge!(method, status, new_max_world)
        end
    end
    for i = 1:ccall(:jl_binding_backedges_length, Csize_t, (Any,), b)
        edge = ccall(:jl_binding_backedges_getindex, Any, (Any, Csize_t), b, i)
        if edge isa CodeInstance
            scan_edge_list(edge, status) && ccall(:jl_invalidate_code_instance, Cvoid, (Any, UInt), edge, new_max_world)
        elseif edge isa Method
            invalidate_method_with_edge!(edge, status, new_max_world)
        end
    end
    return nothing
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

    if !need_to_invalidate_code &&
       is_some_imported(binding_kind(invalidated_bpart)) != is_some_imported(binding_kind(new_bpart))
        invalidate_code_for_import_status!(b, new_max_world)
    end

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
#
# If no binding was replaced, a method of the image that is being loaded only needs the backedges from
# bindings of other images (`image_backedges_only`). Those within the image were saved with it if it has
# code for the method, else they are not needed yet. This does not hold for a method of an earlier image:
# if that has no code for the method, nothing scanned it, so it needs the backedges from all bindings.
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
function defers_image_scan(method::Method, world::UInt, image_backedges_only::Bool)
    isdefined(method, :source) || return false
    isa(method.source, MaybeCompressed) || return false
    image_backedges_only && !has_image_globalref(method) && return false
    names_main(method) || return true
    _scan_method_source!(method, world, image_backedges_only)
    return false
end

# Defer scans for this image's methods and methods from earlier images with code in this image.
# Publish the pending scans before validating code or marking methods as scanned,
# so binding replacement finds them. Recheck for replacements after publishing;
# if a replacement already occurred, scan in full.
function defer_image_scans!(internal_methods::Vector{Any}, image::UInt, world::UInt)
    deferred = Method[]
    for item in internal_methods
        if item isa Method && defers_image_scan(item, world, true)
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
        defers_image_scan(method, world, false) || continue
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
    ccall(:jl_linkage_blob_deps_replaced_locked, Cint, (Csize_t,), image) == 0 && return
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

function _scan_method_source!(method::Method, world::UInt, image_backedges_only::Bool)
    src = _uncompressed_ir(method)
    foreachgr(src) do gr::GlobalRef
        b = convert(Core.Binding, gr)
        if binding_changed_since_require_world(b, world)
            # TODO: We could turn this into an additional if condition. For now, use it as a reasonably cheap
            # additional consistency check. A change in `Main` does not count as a replacement in an image.
            @assert !image_backedges_only || gr.mod === Core.Main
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
