# This file is a part of Julia. License is MIT: https://julialang.org/license

compile_hint(@nospecialize(argt::Type)) = ccall(:jl_compile_hint, Int32, (Any,), argt) != 0

# Utility functions for type manipulation
function count_union_components(t::Union)
    count = 0
    while true
        count += 1
        t = t.b
        if !isa(t, Union)
            count += 1
            break
        end
    end
    return count
end

function nth_union_component(t::Union, n::Int)
    current = 1
    while current < n && isa(t, Union)
        current += 1
        t = t.b
    end
    if current == n
        return isa(t, Union) ? t.a : t
    else
        error("Index out of bounds for Union type")
    end
end

# Port of _compile_all_tvar_union
# f(...) where {T<:Union{...}} is a common pattern
function compile_all_tvar_union(methsig)
    tvarslen = unionall_depth(methsig)
    if tvarslen == 0
        return compile_hint(methsig)
    end

    sigbody = methsig
    env = Vector{Any}(undef, 2 * tvarslen)
    idx = Vector{Int}(undef, tvarslen)

    # Initialize environment
    for i in 1:tvarslen
        if !isa(sigbody, UnionAll)
            return false
        end
        idx[i] = 1
        var = sigbody.var
        env[2*i - 1] = var

        # Get upper bound
        tv = var
        while isa(tv, TypeVar)
            tv = tv.ub
        end

        # Any as TypeVar is common and not useful here to try to analyze further
        if isabstracttype(tv) && !isType(tv)
            return false
        end

        env[2*i] = tv
        sigbody = sigbody.body
    end

    all_success = true
    incr = false

    while !incr
        # Generate all combinations
        for i in 1:tvarslen
            incr = true
            tv = env[2*i - 1]
            while isa(tv, TypeVar)
                tv = tv.ub
            end

            if isa(tv, Union)
                l = count_union_components(tv)
                j = idx[i]
                env[2*i] = nth_union_component(tv, j)
                j += 1

                if incr
                    if j > l
                        idx[i] = 1
                    else
                        idx[i] = j
                        incr = false
                    end
                end
            end
        end

        # Try to instantiate and compile
        sig = try
                ccall(:jl_instantiate_type_with, Any, (Any, Ptr{Any}, Cint),
                        sigbody, env, tvarslen)
            catch
                nothing
            end
        if isa(sig, DataType) && ccall(:jl_has_concrete_subtype, Cint, (Any,), sig) != 0
            success = compile_hint(sig)
            all_success = all_success && success
        else
            all_success = false
        end
    end

    return all_success
end

# Port of _compile_all_union
function compile_all_union(sig)
    sigbody = unwrap_unionall(sig)::DataType

    if !isa(sigbody, Type) || !isa(sigbody, DataType)
        return compile_all_tvar_union(sig)
    end

    count_unions = 0
    union_size = 1
    params = sigbody.parameters

    for ty in params
        if isa(ty, Union)
            count_unions += 1
            union_size *= count_union_components(ty)
        elseif isa(ty, DataType) &&
               ((!isconcretetype(ty) || iskindtype(ty)) && !isType(ty))
            return false  # no amount of union splitting will help
        end
    end

    if union_size <= 1 || union_size > 8
        return compile_all_tvar_union(sig)
    end

    idx = zeros(Int, count_unions)
    all_success = true

    incr = false
    while !incr
        # Generate parameter combinations
        new_params = Vector{Any}(undef, length(params))
        idx_ctr = 1
        incr = true

        for (i, ty) in enumerate(params)
            if isa(ty, Union)
                l = count_union_components(ty)
                j = idx[idx_ctr]
                new_params[i] = nth_union_component(ty, j + 1)  # 1-based indexing
                j += 1

                if incr
                    if j >= l
                        idx[idx_ctr] = 0
                    else
                        idx[idx_ctr] = j
                        incr = false
                    end
                end
                idx_ctr += 1
            else
                new_params[i] = ty
            end
        end

        # Create new signature and try to compile
        # Reconstruct tuple type
        new_sigbody = Tuple{new_params...}
        # Rewrap in UnionAll if needed
        methsig = rewrap_unionall(new_sigbody, sig)
        success = compile_all_tvar_union(methsig)
        all_success = all_success && success
    end
    return all_success
end

# Complete method collection implementation
function collect_all_method_defs(newmodules)
    allmeths = Any[]
    worklist = newmodules === nothing ? nothing : newmodules::Vector{Any}

    function method_visitor(@nospecialize(method))
        method = method::Method
        if worklist !== nothing
            found = false
            for mod in worklist
                if mod === method.module
                    found = true
                    break
                end
            end
            found || return true
        end
        if isdefined(method, :external_mt)
            return true  # Continue iteration
        end
        push!(allmeths, method)
        return true
    end

    # Always visit the global method table first
    visit(method_visitor, Core.methodtable)

    return allmeths
end

function infer_all_method_defs!(all::Bool, allmeths, world::UInt, worklist)
    # Process collected methods and create method instances
    for m in allmeths
        m = m::Method

        # Skip macro methods unless specifically requested
        if !all && !iszero(ccall(:jl_method_is_macro, Cint, (Any,), m))
            continue
        end

        if !isdefined(m, :source)
            continue
        end

        # Check if this method has a single compilable specialization
        if isa(m.sig, DataType) && isa_compileable_sig(m.sig, Core.svec(), m)
            # Method has a single compilable specialization, e.g. its definition
            # signature is concrete. in this case we can just hint it.
            ccall(:jl_compile_method_sig, Cvoid, (Any, Any, Any, Csize_t),
                  m, m.sig, Core.svec(), world)
        else
            # Try to create leaf signatures using union expansion from the signature declaration and compile those
            compile_all_union(m.sig)

            if all
                # Also compile fully generic fallback if requested
                unspec = ccall(:jl_get_unspecialized, Any, (Any,), m)
                if unspec !== nothing
                    push!(worklist, unspec)
                end

            end
        end
    end
end

struct CCallableConflict <: Exception
    msg::String
end

# Add the C entry point requested for `method` with `@ccallable` to `worklist`, unless the
# method has been deleted or replaced since. The output can only define each C symbol once,
# so it is an error for two methods to request the same name.
function enqueue_ccallable!(worklist, names::IdDict{Symbol,Method}, method::Method)
    isdefined(method, :ccallable) || return
    ccallable = method.ccallable
    ccallable === nothing && return
    ReinferUtils.method_is_latest_which(method) || return
    ft = unwrap_unionall(ccallable[2]).parameters[1]::DataType
    name = length(ccallable) > 2 ? Symbol(ccallable[3]::String) : ft.name.singletonname
    prev = get(names, name, method)
    if prev !== method
        throw(CCallableConflict(string("@ccallable: the C symbol \"", name, "\" is defined by both `",
            prev.module, ".", prev.name, "` at ", prev.file, ":", prev.line, " and `",
            method.module, ".", method.name, "` at ", method.file, ":", method.line)))
    end
    names[name] = method
    push!(worklist, ccallable)
    return
end

function enqueue_specializations!(all::Bool, newmethods, worklist)
    ccallable_names = IdDict{Symbol,Method}()
    for method in newmethods
        method = method::Method

        # skip all macros
        if !all && !iszero(ccall(:jl_method_is_macro, Cint, (Any,), method))
            continue
        end

        # Check for special methods that should always be compiled
        if (method.name === :__init__ || isdefined(method, :ccallable)) && isdispatchtuple(method.sig)
            # Get method instance for __init__ methods and @ccallable functions
            mi = specialize_method(method, method.sig, Core.svec())::MethodInstance
            push!(worklist, mi)
        else
            # Process existing specializations
            specializations = method.specializations
            if isa(specializations, Core.SimpleVector)
                for i = 1:length(specializations)
                    mi = specializations[i]
                    if mi !== nothing
                        enqueue_specialization!(all, worklist, mi::MethodInstance)
                    end
                end
            elseif isa(specializations, MethodInstance)
                enqueue_specialization!(all, worklist, specializations)
            end
        end

        # Handle ccallable methods
        enqueue_ccallable!(worklist, ccallable_names, method)
    end
end

function enqueue_specialization!(all::Bool, worklist, mi::MethodInstance)
    if mi.precompile
        push!(worklist, mi)
        return true
    end
    codeinst = isdefined(mi, :cache) ? mi.cache : nothing
    while codeinst !== nothing
        do_compile = false
        if codeinst.owner !== nothing
            # This code instance is from a foreign interpreter, so we skip it
        elseif use_const_api(codeinst) # Check if invoke is jl_fptr_const_return
            do_compile = true
        elseif codeinst.invoke != C_NULL
            do_compile = true
        elseif !do_compile && isdefined(codeinst, :inferred)
            inferred = codeinst.inferred
            # Check compilation options and inlining cost
            if (all || inferred === nothing ||
                ((isa(inferred, String) || isa(inferred, CodeInfo) || isa(inferred, UInt8)) &&
                 ccall(:jl_ir_inlining_cost, UInt16, (Any,), inferred) == typemax(UInt16)))
                do_compile = true
            end
        end
        if do_compile
            push!(worklist, mi)
            return true
        end
        # Move to the next code instance in the chain
        codeinst = isdefined(codeinst, :next) ? codeinst.next : nothing
    end
    return true
end

# TODO: take the image kind as an argument instead of reading the `--output-*` options
is_package_image() = JLOptions().incremental != 0

function _collect_and_infer_code(worlds::Vector{UInt}; trim::Bool, compile_all::Bool)
    package = is_package_image()
    isempty(worlds) && throw(ArgumentError("no world to infer the code in"))
    package && (trim || compile_all) &&
        throw(ArgumentError("only a system image can be trimmed or compile all methods"))
    modules = ccall(:jl_image_worklist, Any, ())::Vector{Any}
    init_order = ccall(:jl_image_init_order, Any, (Any,), modules)::Vector{Any}
    worklist = package ? modules : nothing # a system image stores the code of all modules
    trim_mode = trim ? TRIM_SAFE : TRIM_NO
    latestworld = worlds[end]
    ext_foreign_cis = Any[]

    # Step 1: Precompile all __init__ methods that will be required
    for mod in init_order
        if Core.invoke_in_world(latestworld, isdefined, mod, :__init__)
            f = Core.invoke_in_world(latestworld, getglobal, mod, :__init__)
            # Get module compile setting
            setting = ccall(:jl_get_module_compile, Cint, (Any,), mod)
            # When trimming, the entrypoint list is the only thing that keeps `__init__`
            # alive so keep them regardless of compile option
            if setting != JL_OPTIONS_COMPILE_OFF && (trim_mode != TRIM_NO || setting != JL_OPTIONS_COMPILE_MIN)
                tt = Tuple{Core.Typeof(f)}
                compile_hint(tt)
                trim_mode == 0x00 || add_entrypoint(tt)
            end
        end
    end

    # Step 2: Collect all method definitions, filtered by worklist if provided
    newmethods = collect_all_method_defs(worklist)

    # Step 3: Collect set of method instances that seem worth compiling
    specialization_worklist = []
    if trim_mode == 0x00
        if worklist === nothing
            infer_all_method_defs!(compile_all, newmethods, latestworld, specialization_worklist)
        else
            # Compute new_used using queue_used with global newly_inferred
            new_used = ccall(:jl_compute_new_used_ci, Any, ())
            if new_used !== nothing
                for i in 1:length(new_used::Vector{Any})
                    ci = new_used[i]
                    if ci isa MethodInstance
                        push!(specialization_worklist, ci)
                    elseif ci isa CodeInstance
                        if ci.owner !== nothing
                            # enqueue_specialization will skip over CIs from foreign interpreters
                            # and currently will visit at most one (do_compile) CI per method instance
                            if ci.max_world === typemax(UInt)
                                push!(ext_foreign_cis, ci)
                            end
                        else
                            enqueue_specialization!(compile_all, specialization_worklist, get_ci_mi(ci))
                        end
                    end
                end
            end
        end
        enqueue_specializations!(compile_all, newmethods, specialization_worklist)

        # Process the specialization worklist and prepare final tocompile worklist
        tocompile = []
        for item in specialization_worklist
            if isa(item, Core.MethodInstance)
                processed_mi = process_method_instance_for_compilation(item, latestworld)
                if processed_mi !== nothing
                    push!(tocompile, processed_mi)
                end
            else
                # Handle SimpleVector (ccallable entries)
                push!(tocompile, item::Core.SimpleVector)
            end
        end
    else # trimming mode
        # array of MethodInstances and ccallable aliases to include in the output
        tocompile = []
        ccallable_names = IdDict{Symbol,Method}()

        # Process entrypoint method instances
        for mi in _entrypoint_mis
            # Add the method instance to compile list
            push!(tocompile, mi)

            # Check if this method has a ccallable annotation
            enqueue_ccallable!(tocompile, ccallable_names, mi.def::Method)
        end

        # Similar to `__init__()` any (::LazyLibraryCallback)() methods are special and
        # eagerly compiled under trim, so that they can be invoked dynamically.
        matches = _compileable_methods(InternalMethodTable(latestworld), Core.LazyLibraryCallback)
        if matches !== nothing
            for match in matches
                mi = match.second
                mi === nothing || push!(tocompile, mi)
            end
        end
    end

    # Step 4: Perform type inference on tocompile to create codeinfos, and the ordered
    # CodeInstances to place in the method caches of the output image
    codeinfos, ci_order = typeinf_ext_toplevel(tocompile, worlds, trim_mode, package)
    return ImageCode(codeinfos, ci_order, ext_foreign_cis, trim, package)

end

# Writing an image, from a build script or at exit

"""
    Compiler.ImageCode

The code to store in an image, from [`Compiler.collect_and_infer_code`](@ref). Do not modify
it.
"""
struct ImageCode
    codeinfos::Vector{Any}
    ci_order::Vector{Any}        # the CodeInstances to store in the method caches, in order
    ext_foreign_cis::Vector{Any} # the CodeInstances of foreign interpreters to add to a package image
    trim::Bool
    package::Bool # links to the code of other images
end

# no code, for an image that stores none
ImageCode() = ImageCode(Any[], Any[], Any[], false, is_package_image())

image_code_data(code::ImageCode) = Core.svec(code.codeinfos, code.ci_order, code.ext_foreign_cis, code.trim)

"""
    Compiler.wait_for_other_tasks()

Wait for all other tasks, pending I/O and timers to finish before writing an image. Must run
on the first thread.
"""
wait_for_other_tasks() = ccall(:jl_wait_for_other_tasks, Cvoid, ())

"""
    Compiler.collect_and_infer_code(worlds; trim, compile_all) -> ImageCode

Collect and infer the code to store in the image being written, in each of `worlds` (newest
last). The `--output-*` options decide whether this is a package image or a system image.
For a system image, `trim` keeps only the code reachable from entrypoints, and `compile_all`
adds every compileable method. Throws if two `@ccallable` methods use the same C name.
"""
function collect_and_infer_code(worlds::Vector{UInt}; trim::Bool, compile_all::Bool)
    typeinf_world = unsafe_load(cglobal(:jl_typeinf_world, UInt))
    start = ccall(:jl_typeinf_timing_begin, UInt64, ())
    try
        return Base.invoke_in_world(typeinf_world, _collect_and_infer_code, worlds; trim,
                                    compile_all)
    finally
        ccall(:jl_typeinf_timing_end, Cvoid, (UInt64, Cint), start, 0)
    end
end

"""
    Compiler.NativeCode

The native code of an image, from [`Compiler.create_native`](@ref).
"""
mutable struct NativeCode
    ptr::Ptr{Cvoid}
    reuse_method_roots::Bool
end

"""
    Compiler.create_native(code::ImageCode; strip_ir = false) -> NativeCode

Generate the native code for `code`. Pass `strip_ir` if the heap is serialized with it.
"""
function create_native(code::ImageCode; strip_ir::Bool = false)
    # trimming and stripping the IR drop all method roots in the serializer, under the
    # assumption that they root only objects for compressed IR, so codegen roots its
    # objects separately then
    reuse_method_roots = !(code.trim || strip_ir)
    ptr = ccall(:jl_create_native, Ptr{Cvoid}, (Any, Cint, Cint), code.codeinfos, code.package,
                reuse_method_roots)
    return NativeCode(ptr, reuse_method_roots)
end

"""
    Compiler.SerializedHeap

The serialized heap of an image, from [`Compiler.serialize_heap`](@ref).
"""
mutable struct SerializedHeap
    ptr::Ptr{Cvoid}
    udeps::Any
end

"""
    Compiler.serialize_heap(code, native = nothing; split = false, strip_ir = false,
                            strip_metadata = false, compress = false) -> SerializedHeap

Serialize the heap of an image. Must run on the first thread, and waits for other tasks
again. A system image without native code may pass `nothing` as `code` to keep the method
caches as they are (inferred code only). A system image needs `Base.__uninit_build()`
first, after which stdio and the load path are no longer set up.

The heap is written into the native code, or to its own `ji` file with `split` or without
native code. Only a `split` heap can be `compress`ed. A split package image with empty
native code gets no shared library.
"""
function serialize_heap(code::Union{ImageCode,Nothing}, native::Union{NativeCode,Nothing} = nothing;
                        split::Bool = false, strip_ir::Bool = false,
                        strip_metadata::Bool = false, compress::Bool = false)
    native_ptr = native === nothing ? C_NULL : native.ptr
    native === nothing || native_ptr != C_NULL || error("the native code was written already")
    native === nothing || !(strip_ir && native.reuse_method_roots) ||
        error("stripping the IR of an image needs its native code generated with `strip_ir = true`")
    isdefined(Base, :_build_initialized) && Base._build_initialized &&
        error("the setup for running code while writing a system image must be undone with `Base.__uninit_build()` first")
    data = ccall(:jl_serialize_heap, Any, (Any, Ptr{Cvoid}, Cint, Cint, Cint, Cint),
                 code === nothing ? nothing : image_code_data(code), native_ptr, split, strip_ir,
                 strip_metadata, compress)::SimpleVector
    return SerializedHeap(data[1]::Ptr{Cvoid}, data[2])
end

"""
    Compiler.write_image(heap, native = nothing; ji, o, bc, unopt_bc, asm)

Write `heap` and `native` to the given files, after which neither can be used again.
Nothing more is written at exit afterwards.
"""
function write_image(heap::SerializedHeap, native::Union{NativeCode,Nothing} = nothing;
                     ji::Union{String,Nothing} = nothing, o::Union{String,Nothing} = nothing,
                     bc::Union{String,Nothing} = nothing,
                     unopt_bc::Union{String,Nothing} = nothing,
                     asm::Union{String,Nothing} = nothing)
    heap.ptr == C_NULL && error("the heap was written already")
    native_ptr = native === nothing ? C_NULL : native.ptr
    native === nothing || native_ptr != C_NULL || error("the native code was written already")
    function path(p::Union{String,Nothing})
        p === nothing && return Ptr{UInt8}(C_NULL)
        Base.containsnul(p) && throw(ArgumentError("a path must not contain NUL characters"))
        return p
    end
    ccall(:jl_write_image, Cvoid,
          (Ptr{Cvoid}, Any, Ptr{Cvoid}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}),
          heap.ptr, heap.udeps, native_ptr, path(ji), path(o), path(bc), path(unopt_bc), path(asm))
    heap.ptr = C_NULL
    native === nothing || (native.ptr = C_NULL)
    return nothing
end

# Write the image requested by the `--output-*` options, at exit (see
# `jl_write_compiler_output`)
function write_compiler_output()
    opts = JLOptions()
    path(p::Ptr{UInt8}) = p == C_NULL ? nothing : unsafe_string(p)
    ji, o, bc = path(opts.outputji), path(opts.outputo), path(opts.outputbc)
    unopt_bc, asm = path(opts.outputunoptbc), path(opts.outputasm)
    incremental = opts.incremental != 0
    emit_native = o !== nothing || bc !== nothing || unopt_bc !== nothing || asm !== nothing

    wait_for_other_tasks()
    trim = opts.trim != 0
    code = if ccall(:jl_precompile_suppressed, Cint, ()) != 0
        ImageCode() # the package asked for its image to store no code
    elseif incremental || emit_native
        compile_all = !incremental && opts.compile_enabled == Base.JL_OPTIONS_COMPILE_ALL
        latest = get_world_counter()
        typeinf_world = unsafe_load(cglobal(:jl_typeinf_world, UInt))
        # An untrimmed system image also keeps the code of the compiler, for its own world
        worlds = !incremental && !trim && typeinf_world ∉ (0, latest) ?
            UInt[typeinf_world, latest] : UInt[latest]
        try
            collect_and_infer_code(worlds; trim, compile_all)
        catch exc
            exc isa CCallableConflict || rethrow()
            # Report the conflict without the backtrace of the compiler
            Core.println(Core.stderr, "ERROR: ", exc.msg)
            invokelatest(invokelatest(getglobal, Base, :exit), 1)
        end
    else
        nothing # a system image without native code saves its method caches as they are
    end

    # Check that the code can be trimmed, in the world chosen by the build script
    if code !== nothing && (opts.trim == TRIM_SAFE || opts.trim == TRIM_UNSAFE_WARN)
        try
            Core._call_in_world(_verify_trim_world_age[], TrimVerifier.verify_typeinf_trim,
                                Base.stderr, code.codeinfos, opts.trim == TRIM_UNSAFE_WARN)
        catch exc
            exc isa Core.TrimFailure || rethrow()
            # the verifier printed its errors already
            invokelatest(invokelatest(getglobal, Base, :exit), 1)
        end
    end

    native = emit_native ? create_native(code; strip_ir = opts.strip_ir != 0) : nothing

    # Emit a split image (heap in the .ji) if both are requested
    split = ji !== nothing && emit_native
    heap = serialize_heap(code, native; split,
                          strip_ir = opts.strip_ir != 0,
                          strip_metadata = opts.strip_metadata != 0,
                          compress = split && opts.compress_sysimage != 0)
    write_image(heap, native; ji, o, bc, unopt_bc, asm)
    return nothing
end

# Helper function to process method instances for compilation
function process_method_instance_for_compilation(mi::MethodInstance, world::UInt)
    method = mi.def::Method
    if !(isdefined(method, :unspecialized) && mi === method.unspecialized)
        if !isa_compileable_sig(mi.specTypes, mi.sparam_vals, method)
            # Try to get a compileable specialization
            mi = ccall(:jl_get_specialization1, Any, (Any, Csize_t),
                         mi.specTypes, world)::Union{Nothing,MethodInstance}
        end
    end
    return mi
end

const _entrypoint_mis = Vector{MethodInstance}()

# Add a method signature as an entrypoint for compilation.
function add_entrypoint(types::Type)
    world = get_world_counter()
    # Get the method instance for this signature
    mi = ccall(:jl_get_compile_hint_specialization, Any,
                   (Any, Csize_t, Cint),
                   types, world, 1)
    if mi === nothing
        return false
    end
    push!(_entrypoint_mis, mi::MethodInstance)
    return true
end

function add_ccallable_entrypoints!()
    visit(Core.methodtable) do method
        method = method::Method
        if isdefined(method, :ccallable)
            # Add the ccallable tuple signature
            ccallable_sig = method.ccallable[2]  # Second element is the signature
            add_entrypoint(ccallable_sig)
        end
        return true
    end
end
