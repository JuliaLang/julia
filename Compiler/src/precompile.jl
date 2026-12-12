# This file is a part of Julia. License is MIT: https://julialang.org/license

compile_hint(@nospecialize(argt::Type)) = ccall(:jl_compile_hint, Int32, (Any,), hint_call_signature(argt)) != 0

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
                  m, hint_call_signature(m.sig), Core.svec(), world)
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
generating_package_image() = JLOptions().incremental != 0

function _collect_and_infer_code(worlds::Vector{UInt}; trim::Bool, compile_all::Bool)
    isempty(worlds) && throw(ArgumentError("no world to infer the code in"))
    worlds = sort!(copy(worlds)) # oldest first
    latestworld = worlds[end]

    # TODO: Downstream method collection behavior still depends implicitly on whether
    # this is for pkgimage versus sysimage generation (e.g. collect "newly-inferred",
    # infer_all_method_defs!, etc). We should fix this to expose these policy differences
    # as explicit knobs and use package versus system image only to determine the output
    # format / serialization (not policy).
    package_image = generating_package_image()
    modules = ccall(:jl_image_worklist, Any, ())::Vector{Any}
    init_order = ccall(:jl_image_init_order, Any, (Any,), modules)::Vector{Any}
    worklist = package_image ? modules : nothing

    package_image && (trim || compile_all) &&
        throw(ArgumentError("only a system image can be trimmed or compile all methods"))

    # Step 1: Precompile all __init__ methods that will be required
    for mod in init_order
        if Core.invoke_in_world(latestworld, isdefined, mod, :__init__)
            f = Core.invoke_in_world(latestworld, getglobal, mod, :__init__)
            # Get module compile setting
            setting = ccall(:jl_get_module_compile, Cint, (Any,), mod)
            # When trimming, the entrypoint list is the only thing that keeps `__init__`
            # alive so keep them regardless of compile option
            if setting != JL_OPTIONS_COMPILE_OFF && (trim || setting != JL_OPTIONS_COMPILE_MIN)
                tt = Tuple{Core.Typeof(f)}
                compile_hint(tt)
                trim && add_entrypoint(tt)
            end
        end
    end

    # Step 2: Collect all method definitions, filtered by worklist if provided
    newmethods = collect_all_method_defs(worklist)

    # Step 3: Collect set of method instances that seem worth compiling
    ext_foreign_cis = []
    specialization_worklist = []
    if !trim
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

    # Step 4: Perform type inference on tocompile to create codeinfos
    # and the ordered CodeInstances to place in the method caches of
    # the output image.
    codeinfos, ci_order = typeinf_ext_toplevel(tocompile, worlds, trim, package_image)
    return ImageCode(codeinfos, ci_order, ext_foreign_cis, package_image)

end

struct ImageCode
    codeinfos::Vector{Any}
    ci_order::Vector{Any}        # CIs to store in the method caches, in order
    ext_foreign_cis::Vector{Any} # CIs of foreign interpreters to add to a package image
    package_image::Bool # whether this code links other images' code
    srcs::IdDict{CodeInstance,CodeInfo} # the CodeInfo of each CodeInstance of `codeinfos`
    function ImageCode(codeinfos::Vector{Any}, ci_order::Vector{Any}, ext_foreign_cis::Vector{Any},
                       package_image::Bool)
        # `codeinfos` has a CodeInstance followed by its CodeInfo, or an svec for a ccallable
        srcs = IdDict{CodeInstance,CodeInfo}()
        for i = 1:length(codeinfos)
            ci = codeinfos[i]
            ci isa CodeInstance && (srcs[ci] = codeinfos[i + 1]::CodeInfo)
        end
        return new(codeinfos, ci_order, ext_foreign_cis, package_image, srcs)
    end
end

# empty code (used e.g. for images with no native code)
ImageCode() = ImageCode(Any[], Any[], Any[], generating_package_image())

image_code_as_svec(code::ImageCode) = Core.svec(code.codeinfos, code.ci_order, code.ext_foreign_cis)

"""
    Compiler.wait_for_other_tasks()

Wait for all other tasks, pending I/O and timers to finish. Must run on the first thread.
"""
wait_for_other_tasks() = ccall(:jl_task_wait_empty, Cvoid, ())

"""
    Compiler.collect_and_infer_code(worlds; trim, compile_all) -> ImageCode

Collect and infer the code to store in the image being written, in each of `worlds`.
Throws `CCallableConflict` if names collide between `@ccallable`s.

Collection policy is semi-configurable, although it differs implicitly for pkgimages vs.
sysimages. For a sysimage, `trim` keeps only the code reachable from `entrypoint`s and
`compile_all` adds every method with a "compileable" signature (see `isa_compileable_sig`)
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
    Compiler.ForeignSymbolRef

A `ccall` or `cglobal` of the native code of an image: statement `stmt` of the code of `ci`.
"""
struct ForeignSymbolRef
    ci::CodeInstance
    stmt::Int
end

# Whether `name`, given with no library, is in Julia's own libraries (as for codegen)
function in_julia_runtime(name::Symbol)
    f_name = Ref(unsafe_convert(Ptr{UInt8}, name))
    lib = ccall(:jl_dlfind_foreignsymbol, Ptr{UInt8}, (Ref{Ptr{UInt8}},), f_name)
    # JL_EXE_LIBNAME, JL_LIBJULIA_DL_LIBNAME and JL_LIBJULIA_INTERNAL_DL_LIBNAME
    return UInt(1) <= UInt(lib) <= UInt(3)
end

# The symbol of a foreignsymbol spec, or `nothing` unless it is a constant
function foreignsymbol_const_symbol(@nospecialize(spec), src::CodeInfo)
    types = foreignsymbol_type(spec, src)
    types === nothing && return nothing # a function pointer
    symbol_type = types[1]
    symbol_type isa Const && symbol_type.val isa Union{Symbol,String} || return nothing
    return Symbol(symbol_type.val)
end

# The constant symbol and library of a foreignsymbol spec, or `nothing` unless both are
# constants and the symbol is not Julia's own
function foreignsymbol_const(@nospecialize(spec), src::CodeInfo)
    symbol = foreignsymbol_const_symbol(spec, src)
    symbol === nothing && return nothing
    library_type = (foreignsymbol_type(spec, src)::Tuple)[2]
    if library_type === nothing
        in_julia_runtime(symbol) && return nothing
        return symbol, nothing
    end
    library_type isa Const || return nothing
    library = library_type.val
    library isa Symbol && (library = String(library))
    return symbol, library
end

# Whether a foreigncall is an `llvmcall`, which names an LLVM intrinsic or function
function is_llvmcall(x::Expr)
    cconv = x.args[5]
    cconv isa QuoteNode || return false
    cc = cconv.value
    cc isa Tuple && (cc = first(cc)) # (cconv, effects, gc_safe[, cancel_guard])
    return cc === :llvmcall
end

# The kind of foreign symbol reference of a statement, or `nothing`
function foreign_ref_kind(@nospecialize(x))
    isexpr(x, :foreigncall) && isexpr(x.args[1], :tuple) && !is_llvmcall(x) && return :ccall
    isexpr(x, :foreignglobal) && isexpr(x.args[1], :tuple) && return :cglobal
    return nothing
end

"""
    Compiler.foreign_symbol_refs(code::ImageCode) -> Vector{Compiler.ForeignSymbolRef}

The `ccall`s and `cglobal`s of a symbol (not of a function pointer) that the native code of
`code` contains. See [`Compiler.resolve_foreign_symbol`](@ref) for the symbol of each.
"""
function foreign_symbol_refs(code::ImageCode)
    refs = ForeignSymbolRef[]
    codeinfos = code.codeinfos
    for i = 1:length(codeinfos)
        ci = codeinfos[i]
        ci isa CodeInstance || continue
        code.package_image && ci_from_image(ci) && continue # not compiled into this image
        src = codeinfos[i + 1]::CodeInfo
        for (stmt, x) in enumerate(src.code)
            foreign_ref_kind(x) === nothing || push!(refs, ForeignSymbolRef(ci, stmt))
        end
    end
    return refs
end

function foreign_ref_src(code::ImageCode, ref::ForeignSymbolRef)
    src = get(code.srcs, ref.ci, nothing)
    if src !== nothing && !(code.package_image && ci_from_image(ref.ci))
        1 <= ref.stmt <= length(src.code) && foreign_ref_kind(src.code[ref.stmt]) !== nothing &&
            return src
    end
    throw(ArgumentError("not a foreign symbol reference of the code: $(Base.repr(ref))"))
end

"""
    Compiler.resolve_foreign_symbol(code::ImageCode, ref::Compiler.ForeignSymbolRef)
        -> Union{Nothing, @NamedTuple{kind::Symbol, symbol::Symbol, library::Any}}

The foreign symbol that `ref` uses: `kind` is `:ccall` or `:cglobal`, `symbol` is the
symbol's name, and `library` is its library as the code gives it (a library object such as a
`Libdl.LazyLibrary`, a name as a `String`, or `nothing` for none). `nothing` if the name or
library is only known at runtime, or the symbol is one of Julia's own: those are always looked
up at runtime.
"""
function resolve_foreign_symbol(code::ImageCode, ref::ForeignSymbolRef)
    src = foreign_ref_src(code, ref)
    x = src.code[ref.stmt]::Expr
    target = foreignsymbol_const(x.args[1], src)
    target === nothing && return nothing
    symbol, library = target
    return (; kind = foreign_ref_kind(x)::Symbol, symbol, library)
end

# the id of a native link mode, as `jl_codegen_output_t::foreign_link_policy_t::mode_t`
link_mode_id(mode::Symbol) = mode === :dynamic ? 0 : 1

"""
    Compiler.LinkPolicy(mode::Symbol, symbol::Union{Symbol,Nothing} = nothing)

How a [`Compiler.ForeignSymbolRef`](@ref) is linked: `mode` is `:lazy` (looked up when first used),
`:dynamic` (from a shared library) or `:static` (from a static library), both for the system
linker to resolve. `symbol` links a reference linked natively to another symbol of the same
library; `nothing` keeps its own.
"""
struct LinkPolicy
    mode::Symbol
    symbol::Union{Symbol,Nothing}
    function LinkPolicy(mode::Symbol, symbol::Union{Symbol,Nothing} = nothing)
        if !(mode === :lazy || mode === :dynamic || mode === :static)
            throw(ArgumentError("link mode must be `:lazy`, `:dynamic` or `:static`, not $(Base.repr(mode))"))
        end
        if mode === :lazy && symbol !== nothing
            throw(ArgumentError("a `:lazy` link cannot redirect the symbol, to `$symbol`"))
        end
        return new(mode, symbol)
    end
end

"""
    Compiler.NativeCode

The native code of an image, from [`Compiler.create_native`](@ref).

`NativeCode()` can be used to create a dummy object (no native code) if emitting
a heap-only image.
"""
mutable struct NativeCode
    ptr::Ptr{Cvoid}
    const use_method_roots::Bool
    consumed::Bool # `write_image!` destroys the Module in ptr
    function NativeCode(ptr::Ptr{Cvoid}, use_method_roots::Bool)
        native = new(ptr, use_method_roots, false)
        ptr == C_NULL || Base.finalizer(free_native, native)
        return native
    end
end
NativeCode() = NativeCode(C_NULL, false)

function free_native(native::NativeCode)
    native.ptr == C_NULL || ccall(:jl_free_native, Cvoid, (Ptr{Cvoid},), native.ptr)
    native.ptr = C_NULL
    return nothing
end

# The links of `link_policy` for codegen, after checking them: svec(ci, stmt, symbol, mode) for
# each reference linked natively
function foreign_link_table(code::ImageCode, link_policy::Vector{Pair{ForeignSymbolRef,LinkPolicy}})
    table = Any[]
    seen = IdSet{ForeignSymbolRef}()
    native_modes = IdDict{Symbol,Symbol}() # the mode of each symbol linked natively
    for (ref, policy) in link_policy
        if ref in seen
            throw(ArgumentError("`link_policy` has the same reference twice: $(Base.repr(ref))"))
        end
        push!(seen, ref)
        src = foreign_ref_src(code, ref) # checks that `ref` is a reference of `code`
        # looked up at runtime, as by default
        policy.mode === :lazy && continue
        # linked natively: the linker needs a symbol, with one mode
        symbol = policy.symbol
        if symbol === nothing
            symbol = foreignsymbol_const_symbol((src.code[ref.stmt]::Expr).args[1], src)
        end
        if symbol === nothing
            throw(ArgumentError("`link_policy` links a reference whose symbol is only known at runtime natively, without redirecting it: $(Base.repr(ref))"))
        end
        mode = get!(native_modes, symbol, policy.mode)
        if mode !== policy.mode
            throw(ArgumentError("`link_policy` links `$symbol` both `:$mode` and `:$(policy.mode)`"))
        end
        push!(table, Core.svec(ref.ci, ref.stmt, symbol, link_mode_id(policy.mode)))
    end
    return table
end

"""
    Compiler.create_native(code::ImageCode; use_method_roots = true,
                           link_policy = Pair{ForeignSymbolRef,LinkPolicy}[]) -> NativeCode

Generate the native code for `code`. With `use_method_roots=false`, the code will not embed
references to any existing objects in the method roots tables. This allows the tables to be
safely dropped / stripped downstream (by `strip_ir`).

`link_policy` gives the [`Compiler.LinkPolicy`](@ref) of some of the references of
[`Compiler.foreign_symbol_refs(code)`](@ref Compiler.foreign_symbol_refs); the others are
`:lazy`. A reference linked natively needs a symbol: its own, if constant, or the one it is
redirected to. A symbol linked natively must have one mode, `:dynamic` or `:static`.
"""
function create_native(code::ImageCode; use_method_roots::Bool = true,
                       link_policy::Vector{Pair{ForeignSymbolRef,LinkPolicy}} =
                           Pair{ForeignSymbolRef,LinkPolicy}[])
    ptr = ccall(:jl_create_native, Ptr{Cvoid}, (Any, Cint, Cint, Any), code.codeinfos, code.package_image,
                use_method_roots, foreign_link_table(code, link_policy))
    return NativeCode(ptr, use_method_roots)
end

"""
    Compiler.SerializedHeap

The serialized heap of an image, from [`Compiler.serialize_heap`](@ref).
"""
mutable struct SerializedHeap
    ptr::Ptr{Cvoid} # C_NULL once it is written
    const udeps::Any
    const split::Bool
    const native::NativeCode
    function SerializedHeap(ptr::Ptr{Cvoid}, @nospecialize(udeps), split::Bool, native::NativeCode)
        heap = new(ptr, udeps, split, native)
        Base.finalizer(free_serialized_heap, heap)
        return heap
    end
end

function free_serialized_heap(heap::SerializedHeap)
    heap.ptr == C_NULL || ccall(:jl_free_serialized_heap, Cvoid, (Ptr{Cvoid},), heap.ptr)
    heap.ptr = C_NULL
    return nothing
end

"""
    Compiler.serialize_heap(code, native = NativeCode(); split = false,
                            trim = false, strip_ir = false, strip_metadata = false,
                            compress = false,
                            preserve_method_caches = false) -> SerializedHeap

Serialize the heap of an image, based on the provided CIs and (optional) native code.

Must run on the first thread, and waits for other tasks (see
[`Compiler.wait_for_other_tasks`](@ref)).

The method caches of the image are rebuilt to hold the CIs in `code`. With
`preserve_method_caches`, they are saved as they are in this process instead (system images
without native code only, and `code` must be empty).

Precompilation semantics typically require `atexit` side effects have run before
serialization, so most builds expect `Base.__finish_build()` to run before calling this
function (although the serializer does not care).

The `split` argument is used to choose between a combined image file (heap embedded in
shared library) or split to its own `ji` file. `compress` is only supported for a
`split` image. The `trim` argument enables assorted pruning behavior in the serializer
(for bindings + method cache pruning), dropping heap objects considered "unreachable"
from the provided `code`. More work is still needed to make this operation entirely sound.
"""
function serialize_heap(code::ImageCode, native::NativeCode = NativeCode();
                        split::Bool = false, trim::Bool = false, strip_ir::Bool = false,
                        strip_metadata::Bool = false, compress::Bool = false,
                        preserve_method_caches::Bool = false)
    preserve_method_caches &&
        !(isempty(code.codeinfos) && isempty(code.ci_order) && isempty(code.ext_foreign_cis)) &&
        error("`preserve_method_caches` needs empty `code`")
    native.consumed && error("the native code was written already")
    native.ptr != C_NULL && strip_ir && native.use_method_roots &&
        error("stripping the IR of an image needs its native code generated with `use_method_roots = false`")
    data = ccall(:jl_serialize_heap, Any, (Any, Ptr{Cvoid}, Cint, Cint, Cint, Cint, Cint, Cint),
                 image_code_as_svec(code), native.ptr, trim, split, strip_ir,
                 strip_metadata, compress, preserve_method_caches)::SimpleVector
    return SerializedHeap(data[1]::Ptr{Cvoid}, data[2], split, native)
end

"""
    Compiler.write_image!(heap, native = NativeCode(); ji, o, bc, unopt_bc, asm)

Write `heap`, and the `native` code it was serialized with, to the given files.

The provided heap and native code are freed during this process (to minimize peak RSS).
They cannot be serialized twice.
"""
function write_image!(heap::SerializedHeap, native::NativeCode = NativeCode();
                      ji::Union{String,Nothing} = nothing, o::Union{String,Nothing} = nothing,
                      bc::Union{String,Nothing} = nothing,
                      unopt_bc::Union{String,Nothing} = nothing,
                      asm::Union{String,Nothing} = nothing)
    heap.ptr == C_NULL && error("the heap was written already")
    native.consumed && error("the native code was written already")
    has_native = native.ptr != C_NULL
    heap.native === native || (heap.native.ptr == C_NULL && !has_native) ||
        error("the heap must be written with the native code it was serialized with")
    if o !== nothing || bc !== nothing || unopt_bc !== nothing || asm !== nothing
        has_native || error("an `o`, `bc`, `unopt_bc` or `asm` file needs native code")
    else
        has_native && error("native code needs an `o`, `bc`, `unopt_bc` or `asm` file")
    end
    if heap.split || !has_native
        ji === nothing && error("a split image, or one without native code, needs a `ji` file")
    else
        ji === nothing || error("only the heap of a split image is written to a `ji` file")
    end
    function path(p::Union{String,Nothing})
        p === nothing && return Ptr{UInt8}(C_NULL)
        Base.containsnul(p) && throw(ArgumentError("a path must not contain NUL characters"))
        return p
    end
    ji, o, bc, unopt_bc, asm = path(ji), path(o), path(bc), path(unopt_bc), path(asm)
    # both belong to the callee from here, also if it throws
    heap_ptr, native_ptr = heap.ptr, native.ptr
    heap.ptr = native.ptr = C_NULL
    native.consumed = has_native
    ccall(:jl_write_image, Cvoid,
          (Ptr{Cvoid}, Any, Ptr{Cvoid}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}, Ptr{UInt8}),
          heap_ptr, heap.udeps, native_ptr, ji, o, bc, unopt_bc, asm)
    return nothing
end

enable_finalizers(b::Bool) =
    ccall(:jl_gc_enable_finalizers, Cvoid, (Ptr{Cvoid}, Cint), C_NULL, b ? 1 : 0)

function wait_and_disable_finalizers()
    wait_for_other_tasks() # wait for most work to finish (except possibly finalizers)
    ccall(:jl_gc_collect, Cvoid, (Cint,), 1) # full
    ccall(:jl_gc_collect, Cvoid, (Cint,), 2) # incremental, to sweep finalizers
    enable_finalizers(false) # disable finalizers, which could otherwise schedule new tasks
    wait_for_other_tasks()   # then make sure we have finished all existing work
    return nothing
end

# Write the image requested by the `--output-*` options, once the program returns (see
# `jl_write_compiler_output`)
function write_compiler_output()
    opts = JLOptions()
    path(p::Ptr{UInt8}) = p == C_NULL ? nothing : unsafe_string(p)
    ji, o, bc = path(opts.outputji), path(opts.outputo), path(opts.outputbc)
    unopt_bc, asm = path(opts.outputunoptbc), path(opts.outputasm)
    incremental = opts.incremental != 0
    emit_native = o !== nothing || bc !== nothing || unopt_bc !== nothing || asm !== nothing
    # run atexit hooks before waiting, since they may close handles that keep the event loop alive
    isdefined(Base, :__finish_build) && invokelatest(Base.__finish_build)
    wait_and_disable_finalizers()
    # a system image without native code saves its method caches as they are
    preserve_method_caches = !incremental && !emit_native &&
        ccall(:jl_precompile_suppressed, Cint, ()) == 0
    code = if preserve_method_caches
        ImageCode()
    elseif ccall(:jl_precompile_suppressed, Cint, ()) != 0
        ImageCode() # the package asked for its image to store no code
    else
        compile_all = !incremental && opts.compile_enabled == Base.JL_OPTIONS_COMPILE_ALL
        latest = get_world_counter()
        typeinf_world = unsafe_load(cglobal(:jl_typeinf_world, UInt))
        # A system image also keeps the code of the compiler, for its own world
        worlds = !incremental && typeinf_world ∉ (0, latest) ?
            UInt[typeinf_world, latest] : UInt[latest]
        try
            collect_and_infer_code(worlds; trim = false, compile_all)
        catch exc
            exc isa CCallableConflict || rethrow()
            # Report the conflict without the backtrace of the compiler
            Core.println(Core.stderr, "ERROR: ", exc.msg)
            invokelatest(invokelatest(getglobal, Base, :exit), 1)
        end
    end

    strip_ir = opts.strip_ir != 0
    native = emit_native ? create_native(code; use_method_roots = !strip_ir) : NativeCode()

    # Emit a split image (heap in the .ji) if both are requested
    split = ji !== nothing && emit_native
    heap = serialize_heap(code, native; split, strip_ir,
                          strip_metadata = opts.strip_metadata != 0,
                          compress = split && opts.compress_sysimage != 0,
                          preserve_method_caches)
    write_image!(heap, native; ji, o, bc, unopt_bc, asm)

    enable_finalizers(true)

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
