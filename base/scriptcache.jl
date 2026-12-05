# This file is a part of Julia. License is MIT: https://julialang.org/license

# A cache of the code a script compiles, disabled by `JULIA_SCRIPT_CACHE=0`.
# While the first run of a script runs, a precompile process loads the packages it loads and
# compiles what it compiles, then writes an image of that code. Later runs load the image as
# soon as the packages the script loaded are loaded, so their calls need no compilation.
module ScriptCache

using ..Base: PkgId, loaded_modules, package_callbacks, OLDEST_EDITION, PkgLoadSpec,
    compilecache, _tryrequire_from_serialized

const MAX_CACHES = 32

enabled() = !(lowercase(get(ENV, "JULIA_SCRIPT_CACHE", "")) in ("0", "false", "no", "off")) &&
    !isempty(Base.DEPOT_PATH) && !Base.generating_output() &&
    Base.JLOptions().use_compiled_modules == 1 && Base.JLOptions().use_pkgimages != 0

struct Entry
    name::String
    triggers::Vector{PkgId}
    cachefile::String
    # how long to wait for the image to be saved, after the run that built it exited
    patience::Float64
end

struct Build
    stem::String
    input::Base.PipeEndpoint # to the process that builds the image
    packages::Vector{PkgId}
end

const pending = Ref{Union{Nothing,Entry}}(nothing)
const building = Ref{Union{Nothing,Build}}(nothing)

# the longest a run waits for an image that is being saved, in seconds
const MAX_WAIT = 10.0
# Writing an image takes at least a few tenths of a second after the first run exits, so waiting
# for it only pays when the first run compiled for longer than this, in seconds.
const MIN_COMPILE = 0.5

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
        if !isfile(file)
            isfile(stem(file) * ".failed") && return # a failed build is not tried again
            begin_build(name) && return
            # another run is building it, or has just built it
            isfile(file) || return expect_saving(name, file)
        end
        triggers = try
            image_packages(name, file)
        catch
            rm(file; force = true)
            return
        end
        expect(Entry(name, triggers, file, 0.0))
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

# A run that starts right after the run that built the image waits for it to be saved.
function expect_saving(name::String, file::String)
    saving = stem(file) * ".saving"
    isfile(saving) || return
    lines = readlines(saving)
    compiled = parse(Float64, lines[1])
    compiled >= MIN_COMPILE || return
    # waiting longer than the first run spent compiling would cost more than the image saves
    patience = min(compiled, MAX_WAIT)
    triggers = PkgId[]
    for line in lines[2:end]
        uuid, pkg = split(line, ' '; limit = 2)
        push!(triggers, PkgId(isempty(uuid) ? nothing : Base.UUID(uuid), pkg))
    end
    expect(Entry(name, triggers, file, patience))
end

# The packages the image imports, from its header.
function image_packages(name::String, file::String)
    requires = Base.parse_cache_header(file)[2][3]
    return PkgId[dep for (mod, dep) in requires if mod.name == name]
end

function on_package_loaded(pkg::PkgId)
    try_load()
    b = building[]
    if b !== nothing
        push!(b.packages, pkg)
        send("import $(pkg.name)\n")
    end
    nothing
end

# queued after the statements the runtime sends, without waiting for the process to read them
send(s::String) = ccall(:jl_write_precompile_statement_stream, Cvoid, (Ptr{UInt8}, Csize_t), s, sizeof(s))

ready(entry::Entry) = all(p -> haskey(loaded_modules, p), entry.triggers)

function try_load()
    entry = pending[]
    if entry !== nothing && entry.patience > 0 && ready(entry)
        # waits once the image is needed, since saving may finish while packages load
        pending[] = nothing
        saved(entry.cachefile, entry.patience) || return
        triggers = try
            image_packages(entry.name, entry.cachefile)
        catch
            return
        end
        pending[] = Entry(entry.name, triggers, entry.cachefile, 0.0)
    end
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

# Starts a background process that builds the image from what this run compiles, and returns
# whether it did.
function begin_build(name::String)
    file = cachefile(name)
    dir = dirname(file)
    mkpath(dir)
    prune(dir, MAX_CACHES - 1)
    # only one of the runs that start at the same time builds, and none in a read-only depot
    claim = lock_claim(stem(file) * ".lock")
    claim === nothing && return false
    try
        isfile(file) && return false # another run built it meanwhile
        # left by a builder that died
        rm(stem(file) * ".saving"; force = true)
        # kept with the image, so that it is not taken for the image of a removed package
        write(stem(file) * ".jl", source(name))
        code = "Base.ScriptCache.build($(repr(name)), $(repr(Base.ACTIVE_PROJECT[])), " *
               "$(repr(Base.LOAD_PATH)), $(repr(Base.DEPOT_PATH)))"
        cmd = detach(`$(Base.julia_cmd()) --startup-file=no --history-file=no -e $code`)
        input = Base.PipeEndpoint()
        # the builder holds the lock until it is done, after this run has exited
        cmd = Base.CmdRedirect(Base.CmdRedirect(cmd, input, 3, true), claim, 4, false)
        run(pipeline(cmd; stdin = devnull, stdout = devnull, stderr = devnull); wait = false)
        building[] = Build(stem(file), input, PkgId[])
        # for the next run to tell how long the image is worth waiting for
        Base.cumulative_compile_timing(true)
        push!(package_callbacks, on_package_loaded)
        ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), input.handle)
        atexit(finish)
    finally
        # closing this copy leaves the lock with the builder
        building[] === nothing ? Base.release_cachefile_lock(claim) : close(claim)
    end
    building[] !== nothing
end

# Waits up to `limit` seconds for the build to finish, and returns whether the image exists.
function saved(file::String, limit::Float64)
    lock = stem(file) * ".lock"
    t = time()
    # checks rather than blocks on the lock, which would keep this process from exiting
    while building_now(lock)
        time() - t < limit || return false
        sleep(0.01)
    end
    return isfile(file)
end

# Returns the claim file, locked, or `nothing` if another process holds it.
function lock_claim(path::String)
    isfile(path) || close(Base.Filesystem.open(path, Base.JL_O_WRONLY | Base.JL_O_CREAT, 0o644))
    f = Base.open_and_trylock(path, Base.JL_O_RDWR, false)
    return f isa Base.Filesystem.File ? f : nothing
end

# At exit, the build is committed if the run succeeded and stopped otherwise. It finishes
# in the background.
function finish(code::Integer)
    b = building[]
    b === nothing && return
    building[] = nothing
    input = b.input
    try
        # a run that compiled nothing has nothing to save
        if code == 0 && ccall(:jl_flush_precompile_statements, Csize_t, ()) > 0
            # tells the builder the run succeeded, and the next runs to wait for the image and
            # which packages it needs. An image saved after the run went idle needs none of that.
            if !isfile(b.stem * ".ji")
                compiled = Base.cumulative_compile_time_ns()[1] / 1e9
                write(b.stem * ".saving", "$compiled\n", join(("$(something(p.uuid, "")) $(p.name)\n" for p in b.packages)))
            end
            send("commit\n")
        end
        ccall(:jl_set_precompile_statement_stream, Cvoid, (Ptr{Cvoid},), C_NULL)
        # a builder that stopped reading must not hang the exit
        timer = Timer(_ -> close(input), 10)
        try
            # waits until the builder has everything that was sent. On a pipe, macOS then
            # fails to shut down the write side, which doesn't matter.
            closewrite(input)
        catch
        end
        close(timer)
        close(input)
    catch err
        @debug "script cache: saving failed" exception = err
    end
    nothing
end

cloexec(fd::Integer) = @static Sys.iswindows() ? nothing : @ccall fcntl(fd::Cint, 2::Cint; 1::Cint)::Cint # F_SETFD, FD_CLOEXEC

# Runs in the background process. It builds the image from what the run sends as file
# descriptor 3, and holds the build's lock as file descriptor 4 until it exits.
function build(name::String, project, load_path::Vector{String}, depot_path::Vector{String})
    Base.ACTIVE_PROJECT[] = project
    append!(empty!(Base.LOAD_PATH), load_path)
    append!(empty!(Base.DEPOT_PATH), depot_path)
    # so that the precompile process gets the pipe only as its input, and not the lock
    cloexec(3)
    cloexec(4)
    file = cachefile(name)
    log = stem(file) * ".log"
    built = try
        open(log, "w") do io
            compilecache(PkgId(name), PkgLoadSpec(stem(file) * ".jl", OLDEST_EDITION), io, io;
                         extra_input = Base.RawFD(3)) isa Tuple
        end
    catch
        false
    end
    # the run leaves it only when it succeeded, so a failed run is not taken for a failed build
    committed = isfile(stem(file) * ".saving")
    rm(stem(file) * ".saving"; force = true)
    if built
        rm(log; force = true)
        @static Sys.isapple() && assess(Base.ocachefile_from_cachefile(file))
    elseif committed
        mv(log, stem(file) * ".failed"; force = true)
    else
        rm(log; force = true)
    end
    nothing
end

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
        T isa Type && precompile(T)
        return true
    catch
        return false
    end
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
