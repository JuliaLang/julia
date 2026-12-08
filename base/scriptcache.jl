# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache of the code a script compiles, enabled by `--cache`.
# While the first run of a script runs, a precompile process loads the packages it loads and
# compiles what it compiles, and the run waits for it to write an image of that code at exit.
# Later runs load the image as soon as the packages the script loaded are loaded, so their calls
# need no compilation.
module ScriptCache

using ..Base: PkgId, UUID, loaded_modules, package_callbacks, OLDEST_EDITION, PkgLoadSpec,
    compilecache, stale_cachefile, Compiler

# a build that hangs, for example in a package's `__init__`, must not hang the run
const MAX_WAIT = 600.0

function enabled()
    opts = Base.JLOptions()
    # allocation counts would differ in code that comes from the image
    on = opts.script_cache == 1 || opts.script_cache == -1 &&
        !(lowercase(get(ENV, "JULIA_SCRIPT_CACHE", "")) in ("0", "false", "no", "off"))
    return on && !isempty(Base.DEPOT_PATH) && !Base.generating_output() &&
        opts.use_compiled_modules == 1 && opts.use_pkgimages == 1 && opts.malloc_log == 0
end

struct Entry
    pkg::PkgId
    triggers::Vector{PkgId}
    cachefile::String
end

struct Build
    task::Task
    signals::Channel{Int32}
    input::Base.PipeEndpoint # to the process that builds the image
end

const pending = Ref{Union{Nothing,Entry}}(nothing)
const building = Ref{Union{Nothing,Build}}(nothing)
# where an image keeps the statements it compiled, a name that no package can have
const STATEMENTS = Symbol("#statements")

const NAMESPACE = UUID("0f6c7f3e-3a53-4c1b-9a4e-5f0b3b8f2d61")

# The image is a package whose uuid comes from the script's path and the environments, so a
# change to the environments starts a new cache. Like any package, its builds are kept apart by
# Julia's image, the code generation options and the CPU target. The image holds no code from
# the script, so an edited script still loads it, and builds a newer one. The path is in the
# uuid, so that copies of a script that include other files don't share one.
image_id(script::String) =
    PkgId(Base.uuid5(NAMESPACE, string(environments_hash(hash(realpath(script))); base = 16)), "ScriptCache")

# by contents, so that a moved project keeps its cache
function environments_hash(h::UInt)
    for env in Base.load_path()
        project = Base.env_project_file(env)
        if project isa String
            manifest = Base.project_file_manifest_path(project)
            h = hash(read(something(manifest, project), String), h)
        else
            h = hash(env, h)
        end
    end
    return h
end

# the source of the image, next to its builds in the first depot
spec(pkg::PkgId) =
    PkgLoadSpec(joinpath(abspath(Base.compilecache_dir(pkg)), Base.cache_file_entry(pkg)[2] * ".jl"), OLDEST_EDITION)

# the newest build that passes the checks require makes before it loads a cache file
function find_image(pkg::PkgId)
    for file in Base.find_all_in_cache_path(pkg)
        stale_cachefile(pkg, UInt128(0), spec(pkg), file; stalecheck = false, verify_checksums = false) === true ||
            return file
    end
    return nothing
end

# Called before the script runs. Any problem with the cache means the script runs without it.
function start(script::String)
    try
        # the image is named by the script's real path, so only a regular file there can have one
        isfile(realpath(script)) || return
        pkg = image_id(script)
        image = find_image(pkg)
        header = image === nothing ? nothing : Base.parse_cache_header(image)
        # like a package, the image is built again when the script or a file it included has
        # changed, but a removed file, such as a temporary one, would make every run build
        stale = header === nothing || Base.any_includes_stale(filter(inc -> ispath(inc.filename), header[2][1]), image)
        stale && begin_build(pkg)
        header === nothing && return
        # every module the image was built against, including package extensions
        expect(Entry(pkg, first.(header[3]), image))
    catch err
        @debug "script cache: not used" exception = err
    end
    nothing
end

# Loads the image once the packages it needs are loaded.
function expect(entry::Entry)
    pending[] = entry
    push!(package_callbacks, on_package_loaded)
    try_load()
end

function on_package_loaded(pkg::PkgId)
    try_load()
    building[] === nothing || send("import $(pkg.name)\n")
    nothing
end

# A newer image keeps what the loaded one holds, which this run doesn't compile again.
function carry(m::Module)
    building[] === nothing && return
    isdefined(m, STATEMENTS) || return
    for line in getglobal(m, STATEMENTS)
        send(string(line, '\n'))
    end
end

# queued after the statements the runtime sends, without waiting for the process to read them
send(s::String) = ccall(:jl_write_precompile_statement_stream, Cvoid, (Ptr{UInt8}, Csize_t), s, sizeof(s))

ready(entry::Entry) = all(p -> haskey(loaded_modules, p), entry.triggers)

function try_load()
    pending[] === nothing && return
    @lock Base.require_lock begin
        entry = pending[]
        (entry === nothing || !ready(entry)) && return
        pending[] = nothing
        try
            # in the loading world, so that loaded packages can't invalidate the loading code
            world = Base._require_world_age[]
            world == typemax(UInt) && (world = Base.get_world_counter())
            carry(Base.invoke_in_world(world, load, entry))
        catch err
            @debug "script cache: image not loaded" exception = err
            # so that the next run builds it again
            guard = Base.lock_unused_cachefile(entry.pkg, entry.cachefile)
            guard === false || Base.evict_cachefile(entry.cachefile, guard)
        end
    end
    nothing
end

# Like require, but it runs no package callbacks, which would treat the image as a package.
function load(entry::Entry)
    found = stale_cachefile(entry.pkg, UInt128(0), spec(entry.pkg), entry.cachefile;
                            stalecheck = false, split_checksums = false)
    found === true && error("$(entry.cachefile) can't be loaded")
    depmods, ocachefile, _ = found
    # another build of a loaded package would load a second copy of it
    all(dep -> dep isa Module, depmods) || error("$(entry.cachefile) needs other builds of the loaded packages")
    m = Base._include_from_serialized(entry.pkg, entry.cachefile, ocachefile, depmods)
    m isa Module || throw(m)
    return m
end

# Starts a precompile process that builds the image from what this run compiles.
function begin_build(pkg::PkgId)
    src = spec(pkg).path
    mkpath(dirname(src))
    # kept with the image, so that it is not taken for the image of a removed package
    isfile(src) || write(src, source(pkg.name))
    input = Base.PipeEndpoint()
    signals = Channel{Int32}(Inf)
    pid = Channel{Int32}(1)
    task = Threads.@spawn build(pkg, signals, pid, input)
    # waits for the process to exist, so that it starts even if the script never yields
    try
        take!(pid)
    catch
        return
    end
    building[] = Build(task, signals, input)
    push!(package_callbacks, on_package_loaded)
    push!(Base.include_callbacks, on_include)
    ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), input.handle)
    atexit(finish)
    nothing
end

function build(pkg::PkgId, signals::Channel{Int32}, pid::Channel{Int32}, input::Base.PipeEndpoint)
    try
        compilecache(pkg, spec(pkg), devnull, devnull;
                     signal_channel = signals, pid_channel = pid, extra_input = input)
    catch err
        @debug "script cache: build failed" exception = err
    finally
        close(pid)
        # stops sending to a process that has exited
        ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), C_NULL)
    end
end

function stop(b::Build)
    try
        put!(b.signals, Base.SIGKILL)
    catch # the build has ended
    end
    nothing
end

# At exit, the build is committed if the run succeeded and is stopped otherwise. The run waits
# for it, so that no process is left behind.
function finish(code::Integer)
    b = building[]
    b === nothing && return
    building[] = nothing
    # the build needs the loading lock to finish, and a run that exits holding it never frees it
    commit = code == 0 && !islocked(Base.require_lock)
    if commit
        ccall(:jl_flush_precompile_statements, Cvoid, ())
        send("commit\n")
    end
    ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), C_NULL)
    commit || stop(b)
    timedwait(() -> istaskdone(b.task), MAX_WAIT; pollint = 0.01) === :ok || stop(b)
    close(b.input)
    nothing
end

# the script and the files it includes, which the image records as its sources
function on_include(mod::Module, path::String)
    # a package's files are tracked by its own image
    Base.moduleroot(mod) === Main && !occursin('\n', path) && send("include $path\n")
    nothing
end

source(name::String) = """
    module $name
    Base.ScriptCache.replay(@__MODULE__)
    end
    """

# Whether `ex` is what printing a type gives: names, parameters, literals, the types of functions
# and values of primitive types such as `Char(0x66000000)`. Nothing else is evaluated, as the names
# come from the run's data.
function is_type_expr(mod::Module, @nospecialize ex)
    ex isa Symbol && return true
    ex isa QuoteNode && return ex.value isa Symbol
    ex isa Expr || return ex isa Union{Number,AbstractString,AbstractChar}
    if ex.head === :.
        return length(ex.args) == 2 && is_type_expr(mod, ex.args[1]) && ex.args[2] isa QuoteNode &&
            ex.args[2].value isa Symbol
    elseif ex.head === :call
        length(ex.args) == 2 || return false
        ex.args[1] === :typeof && return is_type_expr(mod, ex.args[2])
        return primitive_value(mod, ex) !== nothing
    elseif ex.head in (:curly, :tuple, :where, :<:, :>:)
        return all(x -> is_type_expr(mod, x), ex.args)
    end
    return false
end

# The value of a primitive type that the runtime prints as `T(bits)`, such as `Char(0x66000000)`,
# or `Int8(3)` for an integer type, built without calling a constructor. Otherwise `nothing`.
function primitive_value(mod::Module, ex::Expr)
    T = resolve(mod, ex.args[1])
    x = ex.args[2]
    (T isa DataType && isprimitivetype(T) && x isa Union{Base.BitInteger,Char}) || return nothing
    sizeof(x) == sizeof(T) && return Some(reinterpret(T, x))
    T <: Base.BitInteger && return Some(x % T)
    return nothing
end

# The expression with each value of a primitive type in place of the call that printed it.
function with_values(mod::Module, @nospecialize ex)
    ex isa Expr || return ex
    if ex.head === :call && ex.args[1] !== :typeof
        return QuoteNode(something(primitive_value(mod, ex)))
    end
    return Expr(ex.head, Any[with_values(mod, a) for a in ex.args]...)
end

# The value a name refers to, found without calling any function, or `nothing`.
function resolve(mod::Module, @nospecialize ex)
    if ex isa Symbol
        return isdefined(mod, ex) ? getglobal(mod, ex) : nothing
    elseif ex isa Expr && ex.head === :. && length(ex.args) == 2 && ex.args[2] isa QuoteNode
        m = resolve(mod, ex.args[1])
        s = ex.args[2].value
        return m isa Module && s isa Symbol && isdefined(m, s) ? getglobal(m, s) : nothing
    end
    return nothing
end

# Returns whether the line is a signature that compiled, or `nothing` if it is not a signature.
function replay_line(mod::Module, line::AbstractString)
    ex = try
        Meta.parse(line)
    catch
        return nothing
    end
    (ex isa Expr && ex.head === :call && ex.args[1] === :precompile && length(ex.args) == 2 &&
        is_type_expr(mod, ex.args[2])) || return nothing
    try
        T = Core.eval(mod, with_values(mod, ex.args[2]))
        (T isa Type && precompile(T)) || return false
        infer(T)
        return true
    catch
        return false
    end
end

# Infers the signature now, while the run is still running. Writing the image would do it
# otherwise, while the run waits.
function infer(@nospecialize T)
    world = Base.get_world_counter()
    mi = ccall(:jl_get_compile_hint_specialization, Any, (Any, Csize_t, Cint), T, world, 1)
    mi isa Core.MethodInstance || return
    Compiler.typeinf_ext_toplevel(mi, world, Compiler.SOURCE_MODE_NOT_REQUIRED, Compiler.TRIM_NO)
    nothing
end

# Runs in the precompile process. It replays the packages the run loads and the signatures it
# compiles, and records the files it includes, which the run sends as file descriptor 3, until
# the run commits.
function replay(mod::Module)
    input = open(Base.RawFD(3))
    compiled = String[]
    failed = String[]
    committed = false
    for line in eachline(input)
        if line == "commit"
            committed = true
            break
        elseif startswith(line, "import ")
            name = line[8:end]
            Base.isidentifier(name) || continue
            try
                # into Main, as the run did, since no environment lists the image's dependencies
                Core.eval(Main, Expr(:import, Expr(:., Symbol(name))))
            catch
            end
            for (_, m) in loaded_modules
                s = nameof(m)
                isdefined(mod, s) || Core.eval(mod, Expr(:const, Expr(:(=), s, m)))
            end
        elseif startswith(line, "include ")
            try
                include_dependency(line[9:end])
            catch
            end
        else
            r = replay_line(mod, line)
            r === true ? push!(compiled, line) : r === false && push!(failed, line)
        end
    end
    close(input)
    committed || error("script cache: the run did not finish")
    # a signature can be compiled before the package that defines it finishes loading
    for line in failed
        replay_line(mod, line) === true && push!(compiled, line)
    end
    # so that a newer image can compile them again, as the run that loads this one doesn't
    Core.eval(mod, Expr(:const, Expr(:(=), STATEMENTS, unique!(compiled))))
    nothing
end

end # module ScriptCache
