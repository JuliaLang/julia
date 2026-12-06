# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache of the code a script compiles, disabled by `JULIA_SCRIPT_CACHE=0`.
# While the first run of a script runs, a precompile process loads the packages it loads and
# compiles what it compiles, and the run waits for it to write an image of that code at exit.
# Later runs load the image as soon as the packages the script loaded are loaded, so their calls
# need no compilation.
module ScriptCache

using ..Base: PkgId, loaded_modules, package_callbacks, OLDEST_EDITION, PkgLoadSpec,
    compilecache, _tryrequire_from_serialized, Compiler

const MAX_CACHES = 32

enabled() = !(lowercase(get(ENV, "JULIA_SCRIPT_CACHE", "")) in ("0", "false", "no", "off")) &&
    !isempty(Base.DEPOT_PATH) && !Base.generating_output() &&
    Base.JLOptions().use_compiled_modules == 1 && Base.JLOptions().use_pkgimages != 0

struct Entry
    name::String
    triggers::Vector{PkgId}
    cachefile::String
end

struct Build
    stem::String
    task::Task # returns whether the image was built
    signals::Channel{Int32}
    input::Base.PipeEndpoint # to the process that builds the image
    claim::Base.Filesystem.File # the build's lock
end

const pending = Ref{Union{Nothing,Entry}}(nothing)
const building = Ref{Union{Nothing,Build}}(nothing)
const included = Tuple{String,UInt32}[] # guarded by included_lock
const included_lock = ReentrantLock()

# Any change to the script's contents, the environments, Julia or the code generation options
# starts a new cache. A script that is moved or copied keeps its cache.
function cache_name(script::String)
    h = hash(read(script, String))
    h = environments_hash(h)
    h = hash(Base.module_build_id(Base), h)
    h = hash(unsafe_string(Base.JLOptions().image_file), h)
    h = hash(Base.CacheFlags(), h)
    return "ScriptCache_" * string(h; base = 16)
end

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

# The image goes where the image of a package without a UUID goes, in the first depot.
cachefile(name::String) = joinpath(Base.DEPOT_PATH[1], Base.cache_file_entry(PkgId(name))...) * ".ji"
stem(cachefile::String) = String(chopsuffix(cachefile, ".ji"))

# Called before the script runs. Any problem with the cache means the script runs without it.
function start(script::String)
    try
        name = cache_name(script)
        file = cachefile(name)
        # like a package, the cache is rebuilt when a file the script included has changed
        if !current(stem(file) * ".includes")
            # the build replaces the library, which Windows may not let us remove
            for f in (file, stem(file) * ".failed", stem(file) * ".includes")
                rm(f; force = true)
            end
        end
        if !isfile(file)
            isfile(stem(file) * ".failed") && return # a failed build is not tried again
            begin_build(name) && return
            # another run is building it, or has just built it
            isfile(file) || return
        end
        triggers = try
            image_packages(name, file)
        catch
            rm(file; force = true)
            return
        end
        expect(Entry(name, triggers, file))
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

# The packages the image imports, from its header.
function image_packages(name::String, file::String)
    requires = Base.parse_cache_header(file)[2][3]
    return PkgId[dep for (mod, dep) in requires if mod.name == name]
end

function on_package_loaded(pkg::PkgId)
    try_load()
    building[] === nothing || send("import $(pkg.name)\n")
    nothing
end

# queued after the statements the runtime sends, without waiting for the process to read them
send(s::String) = ccall(:jl_write_precompile_statement_stream, Cvoid, (Ptr{UInt8}, Csize_t), s, sizeof(s))

ready(entry::Entry) = all(p -> haskey(loaded_modules, p), entry.triggers)

function try_load()
    pending[] === nothing && return
    loaded = @lock Base.require_lock begin
        entry = pending[]
        (entry === nothing || !ready(entry)) && return
        pending[] = nothing
        file = entry.cachefile
        try
            # in the world of `require`, so that loaded packages can't invalidate the loading code
            world = Base._require_world_age[]
            world == typemax(UInt) && (world = Base.get_world_counter())
            # this loader runs no package callbacks, which would treat the image as a package
            m = Base.invoke_in_world(world, _tryrequire_from_serialized, PkgId(entry.name), file,
                                     Base.ocachefile_from_cachefile(file))
            m isa Module || throw(m)
            file
        catch err
            @debug "script cache: image not loaded" exception = err
            # so that the next run builds it again
            try
                rm(file; force = true)
            catch
            end
            nothing
        end
    end
    if loaded !== nothing
        # marks the cache as recently used, for pruning
        try
            touch(loaded)
        catch
        end
    end
    nothing
end

# Starts a precompile process that builds the image from what this run compiles, and returns
# whether it did.
function begin_build(name::String)
    file = cachefile(name)
    dir = dirname(file)
    mkpath(dir)
    prune(dir, MAX_CACHES - 1)
    # only one of the runs that start at the same time builds, and none in a read-only depot
    claim = lock_claim(stem(file) * ".lock")
    claim === nothing && return false
    if isfile(file) # another run built it meanwhile
        Base.release_cachefile_lock(claim)
        return false
    end
    # kept with the image, so that it is not taken for the image of a removed package
    src = stem(file) * ".jl"
    write(src, source(name))
    input = Base.PipeEndpoint()
    signals = Channel{Int32}(Inf)
    pid = Channel{Int32}(1)
    task = @async try
        open(stem(file) * ".log", "w") do io
            compilecache(PkgId(name), PkgLoadSpec(src, OLDEST_EDITION), io, io;
                         signal_channel = signals, pid_channel = pid, extra_input = input) isa Tuple
        end
    catch
        false
    finally
        close(pid)
        # stops sending to a process that has exited
        ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), C_NULL)
    end
    # waits for the process to exist, so that it starts even if the script never yields
    started = try
        take!(pid)
        true
    catch
        false
    end
    if !started
        fetch(task)
        Base.release_cachefile_lock(claim)
        return false
    end
    building[] = Build(stem(file), task, signals, input, claim)
    push!(package_callbacks, on_package_loaded)
    push!(Base.include_callbacks, on_include)
    ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), input.handle)
    atexit(finish)
    return true
end

# Returns the claim file, locked, or `nothing` if another process holds it.
function lock_claim(path::String)
    isfile(path) || close(Base.Filesystem.open(path, Base.JL_O_WRONLY | Base.JL_O_CREAT, 0o644))
    f = Base.open_and_trylock(path, Base.JL_O_RDWR, false)
    return f isa Base.Filesystem.File ? f : nothing
end

# At exit, the build is committed if the run succeeded and is stopped otherwise. The run waits
# for it, so that no process is left behind.
function finish(code::Integer)
    b = building[]
    b === nothing && return
    building[] = nothing
    try
        # the build may have ended already, after the run compiled nothing new for a while
        done = istaskdone(b.task)
        # a run that compiled nothing has nothing to save
        commit = code == 0 && !done && ccall(:jl_flush_precompile_statements, Csize_t, ()) > 0
        commit && send("commit\n")
        ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), C_NULL)
        # with nothing to save, the process has nothing to clean up either
        commit || done || put!(b.signals, Base.SIGKILL)
        # a build that hangs, for example in a package's `__init__`, must not hang the run
        timer = Timer(600) do _
            isopen(b.signals) && put!(b.signals, Base.SIGKILL)
        end
        built = fetch(b.task)
        close(timer)
        close(b.input)
        log = b.stem * ".log"
        if built
            rm(log; force = true)
            @static Sys.isapple() && assess(Base.ocachefile_from_cachefile(b.stem * ".ji"))
        elseif commit
            mv(log, b.stem * ".failed"; force = true)
        else # a failed run is not a failed build
            rm(log; force = true)
        end
        commit && write_includes(b.stem * ".includes")
    catch err
        @debug "script cache: saving failed" exception = err
    finally
        Base.release_cachefile_lock(b.claim)
    end
    nothing
end

function on_include(mod::Module, path::String)
    # a package's files are tracked by its own image
    Base.moduleroot(mod) === Main || return
    # the script itself is in the cache's key, and may move
    path == abspath(Base.PROGRAM_FILE) && return
    try
        crc = open(Base._crc32c, path)
        @lock included_lock push!(included, (path, crc))
    catch
    end
    nothing
end

function write_includes(file::String)
    lines = @lock included_lock [string(crc, " ", path) for (path, crc) in included]
    write(file, join(lines, '\n'))
end

# Whether the files listed in `file` are unchanged. One that cannot be read has changed.
function current(file::String)
    isfile(file) || return true
    for line in eachline(file)
        crc, path = split(line, ' '; limit = 2)
        isfile(path) && open(Base._crc32c, path) == parse(UInt32, crc) || return false
    end
    return true
end

cloexec(fd::Integer) = @static Sys.iswindows() ? nothing : @ccall fcntl(fd::Cint, 2::Cint; 1::Cint)::Cint # F_SETFD, FD_CLOEXEC

# macOS checks a new library the first time it is opened, which takes about 0.1 s. Asking for
# the check now saves the next run that time.
function assess(lib::String)
    fd = @ccall open(lib::Cstring, 0::Cint)::Cint
    fd < 0 && return
    msg = zeros(UInt8, 256)
    GC.@preserve msg begin
        args = Ref((Int64(0), Csize_t(length(msg)), pointer(msg))) # struct fchecklv
        @ccall fcntl(fd::Cint, 98::Cint; args::Ptr{Cvoid})::Cint # F_CHECK_LV
    end
    @ccall close(fd::Cint)::Cint
    nothing
end

# Removes the least recently used caches beyond `keep`, with all their files.
function prune(root::String, keep::Int)
    isdir(root) || return
    files = readdir(root)
    stems = unique!([split(f, '.')[1] for f in files if startswith(f, "ScriptCache_")])
    filter!(stem -> !building_now(joinpath(root, stem * ".lock")), stems)
    length(stems) > keep || return
    used(stem) = maximum(mtime(joinpath(root, f)) for f in files if startswith(f, stem * "."))
    sort!(stems; by = used)
    for stem in stems[1:end-keep], f in files
        startswith(f, stem * ".") && rm(joinpath(root, f); force = true, recursive = true)
    end
end

function building_now(lock::String)
    isfile(lock) || return false
    f = Base.open_and_trylock(lock, Base.JL_O_RDWR, false)
    f isa Base.Filesystem.File || return f === false # held by another process
    Base.release_cachefile_lock(f)
    return false
end

source(name::String) = """
    module $name
    Base.ScriptCache.replay(@__MODULE__)
    end
    """

function replay_line(mod::Module, line::AbstractString)
    try
        ex = Meta.parse(line)
        (ex isa Expr && ex.head === :call && ex.args[1] === :precompile && length(ex.args) == 2) || return true
        T = Core.eval(mod, ex.args[2])
        T isa Type && precompile(T) && infer(T)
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
# compiles, which the run sends as file descriptor 3, until the run commits, or until the run
# has compiled nothing new for `JULIA_SCRIPT_CACHE_IDLE` seconds (60 by default, 0 for never).
function replay(mod::Module)
    # so that processes started from here don't keep the run's pipe open
    cloexec(3)
    input = open(Base.RawFD(3))
    idle = something(tryparse(Float64, get(ENV, "JULIA_SCRIPT_CACHE_IDLE", "60")), 60.0)
    idled = Ref(false)
    timer = nothing
    failed = String[]
    committed = false
    for line in eachline(input)
        timer === nothing || close(timer)
        if idle > 0
            # a long-running script saves what it compiled so far, and stops sending
            timer = Timer(idle) do _
                idled[] = true
                close(input)
            end
        end
        if line == "commit"
            committed = true
            break
        elseif startswith(line, "import ")
            try
                Core.eval(mod, Expr(:import, Expr(:., Symbol(line[8:end]))))
            catch
            end
            for (_, m) in loaded_modules
                s = nameof(m)
                isdefined(mod, s) || Core.eval(mod, Expr(:const, Expr(:(=), s, m)))
            end
        else
            replay_line(mod, line) || push!(failed, line)
        end
    end
    timer === nothing || close(timer)
    close(input)
    committed || idled[] || error("script cache: the run did not finish")
    # a signature can be compiled before the package that defines it finishes loading
    for line in failed
        replay_line(mod, line)
    end
    nothing
end

end # module ScriptCache
