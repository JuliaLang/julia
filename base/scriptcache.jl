# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache of the code a script compiles, enabled by `--cache`.
# Runs load the script's image once the packages it needs are loaded, so their calls need no
# compilation. At exit, a run that had no image, or whose script was edited and compiled
# something the image lacks, writes the signatures it compiled and builds a new image.
module ScriptCache

using ..Base: PkgId, UUID, loaded_modules, loaded_modules_order, package_callbacks, OLDEST_EDITION,
    PkgLoadSpec, compilecache, stale_cachefile, specializations, visit

function enabled()
    opts = Base.JLOptions()
    # allocation counts would differ in code that comes from the image
    on = opts.script_cache == 1 || opts.script_cache == -1 &&
        !(lowercase(get(ENV, "JULIA_SCRIPT_CACHE", "")) in ("0", "false", "no", "off"))
    return on && !isempty(Base.DEPOT_PATH) && !Base.generating_output() &&
        opts.use_compiled_modules == 1 && opts.use_pkgimages == 1 && opts.malloc_log == 0
end

const NAMESPACE = UUID("0f6c7f3e-3a53-4c1b-9a4e-5f0b3b8f2d61")

# The image is a package named by the script and the load path. Like any package, its builds
# are kept apart by Julia's image, the code generation options and the CPU target.
image_id(script::String) =
    PkgId(Base.uuid5(NAMESPACE, repr((realpath(script), Base.load_path()))), "ScriptCache")

# next to the image's builds in the first depot
source_path(pkg::PkgId) = joinpath(abspath(Base.compilecache_dir(pkg)), Base.cache_file_entry(pkg)[2] * ".jl")
spec(pkg::PkgId) = PkgLoadSpec(source_path(pkg), OLDEST_EDITION)

struct Image
    pkg::PkgId
    file::String
    deps::Vector{PkgId} # the modules it was built against
end

# the image to load once its dependencies are loaded; set before the script runs, then
# taken under the loading lock
const pending = Ref{Union{Nothing,Image}}(nothing)
const loaded = Ref(false)
# whether to build an image at exit
const build = Ref(false)
# the files the script includes; the image records them as sources, like the script
const included = String[]
on_include(mod::Module, path::String) = Base.moduleroot(mod) === Main && !occursin('\n', path) && push!(included, path)

# Called before the script runs. Any problem with the cache means the script runs without it.
function start(script::String)
    try
        isfile(script) || return
        pkg = image_id(script)
        atexit(code -> build[] && record(pkg, script, code))
        push!(Base.include_callbacks, on_include)
        build[] = true
        for file in Base.find_all_in_cache_path(pkg)
            # the image holds no code from the script, so it still loads after an edit
            stale_cachefile(pkg, UInt128(0), spec(pkg), file; stalecheck = false, verify_checksums = false) === true && continue
            header = Base.parse_cache_header(file)
            # but an edit can compile more, so a newer image may be needed
            build[] = Base.any_includes_stale(header[2][1], file)
            pending[] = Image(pkg, file, PkgId[first(m) for m in header[3]])
            push!(package_callbacks, try_load)
            try_load()
            return
        end
    catch err
        @debug "script cache: not used" exception = err
    end
    nothing
end

function try_load(_ = nothing)
    @lock Base.require_lock begin
        image = pending[]
        image === nothing && return
        for dep in image.deps
            haskey(loaded_modules, dep) || return
        end
        pending[] = nothing
        try
            # in the loading world, so that loaded packages can't invalidate the loading code
            world = Base._require_world_age[]
            world == typemax(UInt) && (world = Base.get_world_counter())
            m = Base.invoke_in_world(world, Base._tryrequire_from_serialized, image.pkg, image.file,
                                     Base.ocachefile_from_cachefile(image.file))
            m isa Module || throw(m)
            loaded[] = true
        catch err
            @debug "script cache: image not loaded" exception = err
            build[] = true
        end
    end
    nothing
end

# Builds the image at the exit of a successful run.
function record(pkg::PkgId, script::String, code::Integer)
    # the build needs the loading lock, which a run that exits while loading never frees
    (code == 0 && enabled() && !islocked(Base.require_lock)) || return
    try
        src = source_path(pkg)
        txt = chopsuffix(src, ".jl") * ".txt"
        mkpath(dirname(src))
        isfile(src) || write(src, """
            module $(pkg.name)
            Base.ScriptCache.replay(@__MODULE__, $(repr(realpath(script))), $(repr(txt)))
            end
            """)
        tmp, io = mktemp(dirname(src))
        write_statements(io)
        close(io)
        # code specialized on the script's functions or types can't be saved
        new = filter(l -> !occursin("Main.", l), readlines(tmp))
        old = isfile(txt) ? filter(startswith("Tuple{"), readlines(txt)) : String[]
        # the loaded image already holds everything this run compiled
        loaded[] && new ⊆ old && return rm(tmp)
        open(tmp, "w") do io
            # only this run's packages, since an image that needs a package the script no longer
            # loads would never load
            for m in loaded_modules_order
                id = PkgId(m)
                id.uuid === nothing || id == pkg || Base.in_sysimage(id) || println(io, "require ", id.uuid, " ", id.name)
            end
            foreach(path -> println(io, "include ", path), unique(included))
            # a run that loaded the image didn't compile what it holds
            foreach(l -> println(io, l), unique!(vcat(old, new)))
        end
        mv(tmp, txt; force = true)
        compilecache(pkg, spec(pkg), devnull, devnull)
    catch err
        @debug "script cache: build failed" exception = err
    end
    nothing
end

# Writes the signature of each specialization this process compiled that no loaded image
# holds, except for methods defined in Main.
function write_statements(io::IOStream)
    buf = IOBuffer()
    visit(Core.methodtable) do method
        method isa Method || return
        Base.moduleroot(method.module) === Main && return
        for mi in specializations(method)
            T = mi.specTypes
            # `precompile` crashes on a `UnionAll` signature (#62692)
            (T isa DataType && !Base.has_free_typevars(T)) || continue
            ci = isdefined(mi, :cache) ? mi.cache : nothing
            while ci !== nothing
                if ci.owner === nothing && ci.invoke != C_NULL && ccall(:jl_object_in_image, UInt8, (Any,), ci) == 0
                    # as `--trace-compile` prints it; `show` is much slower
                    ccall(:jl_static_show, Csize_t, (Ptr{Cvoid}, Any), io.handle, T)
                    println(io)
                    break
                end
                ci = isdefined(ci, :next) ? ci.next : nothing
            end
        end
    end
end

# Runs in the process that builds the image.
function replay(mod::Module, script::String, txt::String)
    # so that a run can tell the script or a file it includes was edited
    include_dependency(script)
    lines = readlines(txt)
    for line in lines
        startswith(line, "include ") && isfile(line[9:end]) && include_dependency(line[9:end])
    end
    for line in lines
        startswith(line, "require ") || continue
        _, uuid, name = split(line)
        try
            Base.require(PkgId(UUID(uuid), name))
        catch
        end
    end
    # the statements name types by their module
    roots = Dict{Symbol,Any}(nameof(m) => m for (_, m) in loaded_modules)
    for line in lines
        startswith(line, "Tuple{") || continue
        try
            precompile(resolve(mod, Meta.parse(line), roots))
        catch
        end
    end
end

# The type that printed as `ex`, built from the names in `env` and what `mod` can see. It runs
# no code from the statements, so anything but names, type parameters and literals is an error.
function resolve(mod::Module, @nospecialize(ex), env::Dict{Symbol,Any})
    if ex isa Symbol
        return haskey(env, ex) ? env[ex] : getglobal(mod, ex)
    elseif ex isa QuoteNode && ex.value isa Symbol || ex isa Union{Number,String,Char}
        return ex isa QuoteNode ? ex.value : ex
    elseif ex isa Expr
        args = ex.args
        if ex.head === :. && length(args) == 2 && args[2] isa QuoteNode
            return getglobal(resolve(mod, args[1], env)::Module, args[2].value::Symbol)
        elseif ex.head === :curly
            return Core.apply_type(Any[resolve(mod, a, env) for a in args]...)
        elseif ex.head === :tuple
            return Tuple(Any[resolve(mod, a, env) for a in args])
        elseif ex.head === :call && length(args) == 2
            args[1] === :typeof && return typeof(resolve(mod, args[2], env))
            # a value of a primitive type prints as its bits, such as `Char(0x61000000)`
            T, x = resolve(mod, args[1], env), args[2]
            T isa DataType && isprimitivetype(T) && x isa Unsigned && sizeof(x) == sizeof(T) &&
                return reinterpret(T, x)
            # and these as calls to their type, such as `Int8(3)`
            T in (Int8, Int16, Int32, Int128, Float16) && x isa Real && return T(x)
        elseif ex.head === :where
            env = copy(env)
            vars = TypeVar[]
            for v in args[2:end]
                tv = v isa Symbol ? TypeVar(v) :
                    Meta.isexpr(v, :<:, 2) && v.args[1] isa Symbol ? TypeVar(v.args[1], resolve(mod, v.args[2], env)) :
                    error("unsupported type variable")
                push!(vars, tv)
                env[tv.name] = tv
            end
            body = resolve(mod, args[1], env)
            for tv in reverse(vars)
                body = UnionAll(tv, body)
            end
            return body
        end
    end
    error("not a type")
end

end # module ScriptCache
