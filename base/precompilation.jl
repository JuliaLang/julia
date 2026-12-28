module Precompilation

using Base: CoreLogging, PkgId, UUID, SHA1, StaleCacheKey, parsed_toml,
            project_file_manifest_path, get_deps, preferences_names,
            base_project, isdefined

const Config = Pair{Cmd, Base.CacheFlags}
const PkgConfig = Tuple{PkgId,Config}

# --- Precompile jobserver (JuliaLang/julia#58591) ----------------------------
# A token pool of size `ntokens` shared with worker subprocesses that caps total
# CPU threads across all parallel workers: each holds one baseline token while
# CPU-active and its AOT imaging phase draws extra codegen threads from the same
# pool. Only one pool exists per process; a concurrent session (e.g. from package
# loading) whose create fails joins the existing pool instead, holding baselines
# against it without tearing it down. Returns:
#   :created -- created and owns the pool (must tear it down)
#   :joined  -- sharing a pool another session in this process owns
#   :none    -- no pool available; run uncoordinated
function setup_precompile_jobserver!(ntokens::Int)
    namep = ccall(:jl_precompile_jobserver_create, Ptr{UInt8}, (Cint,), ntokens)
    if namep != C_NULL
        ENV["JULIA_PRECOMPILE_JOBSERVER"] = unsafe_string(namep)
        return :created
    end
    # create failed: join an existing pool, else run uncoordinated (OS refused it)
    ccall(:jl_precompile_jobserver_active, Cint, ()) != 0 ? :joined : :none
end

function teardown_precompile_jobserver!()
    ccall(:jl_precompile_jobserver_destroy, Cvoid, ())
    delete!(ENV, "JULIA_PRECOMPILE_JOBSERVER")
    return nothing
end

# Bounds concurrently CPU-active workers. The `Base.Semaphore` enforces the
# process-count cap; when the jobserver is active each worker also holds one
# baseline token from the shared pool while CPU-active, balancing worker
# baselines and imaging codegen threads against one budget. A worker's main
# thread sleeps during imaging, so its baseline token doubles as that phase's
# first codegen thread.
#
# Baseline acquisition is best-effort: it proceeds tokenless when the pool is
# torn down, cancelled, or starved past a timeout (tokens leak if a worker is
# killed mid-imaging), degrading to bounded oversubscription instead of hanging.
# `ntokens` tracks tokens actually held, so releases only post back while it is
# positive and tokenless acquires can never over-post.
#
# Slots are handed out by priority rather than in request order: a package that a
# long chain of other packages is waiting on starts before one nothing depends on,
# so the environment's critical path is not delayed behind leaves that happened to
# become ready first.
mutable struct WorkerLimiter
    const cond::Threads.Condition   # guards `active`, `seq` and `waiting`
    const max::Int
    const jobserver::Bool
    active::Int
    seq::Int
    const waiting::Vector{Tuple{Float64,Int}} # (priority, -request order) of tasks waiting for a slot
    @atomic ntokens::Int
end
WorkerLimiter(max::Int, jobserver::Bool) =
    WorkerLimiter(Threads.Condition(), max, jobserver, 0, 0, Tuple{Float64,Int}[], 0)

# How long an acquire keeps polling for a baseline token before proceeding
# without one. Generous enough that it is only ever hit when the pool has been
# starved abnormally (leaked tokens), not during routine imaging contention.
const JOBSERVER_BASELINE_TIMEOUT_S = 240.0

# Try to take one baseline token from the shared pool, with a yielding backoff
# so the task scheduler keeps running while the pool is drained by imaging
# workers. Returns whether a token was acquired; bails out tokenless when the
# jobserver reports inactive (torn down), `cancel` returns true, or the timeout
# expires.
function _jobserver_acquire_baseline(w::WorkerLimiter; cancel=Returns(false))
    delay = 0.005
    # time_ns is monotonic, unlike time(); UInt64 subtraction is wrap-safe
    start_ns = time_ns()
    timeout_ns = round(UInt64, JOBSERVER_BASELINE_TIMEOUT_S * 1e9)
    while true
        r = ccall(:jl_precompile_jobserver_acquire, Cint, ())
        if r == 1
            @atomic w.ntokens += 1
            return true
        end
        if r == -1 || cancel()
            return false
        end
        if (time_ns() -% start_ns) >= timeout_ns
            @debug "Precompilation jobserver baseline token unavailable for $(JOBSERVER_BASELINE_TIMEOUT_S)s; proceeding without one"
            return false
        end
        Base.sleep(delay)
        delay = min(2 * delay, 0.1)
    end
end

function _jobserver_release_baseline(w::WorkerLimiter)
    while true
        old = @atomic w.ntokens
        old == 0 && return false
        (; success) = @atomicreplace w.ntokens old => old - 1
        if success
            ccall(:jl_precompile_jobserver_release, Cvoid, ())
            return true
        end
    end
end

function _acquire_slot(w::WorkerLimiter, priority::Float64)
    @lock w.cond begin
        key = (priority, -(w.seq += 1))
        push!(w.waiting, key)
        # admitted when a slot is free and no waiter outranks us
        while w.active >= w.max || maximum(w.waiting) != key
            wait(w.cond)
        end
        deleteat!(w.waiting, findfirst(==(key), w.waiting)::Int)
        w.active += 1
    end
    return nothing
end

function _release_slot(w::WorkerLimiter)
    @lock w.cond begin
        w.active -= 1
        notify(w.cond)
    end
    return nothing
end

function Base.acquire(w::WorkerLimiter; priority::Float64=0.0, cancel=Returns(false))
    _acquire_slot(w, priority)
    if w.jobserver
        try
            _jobserver_acquire_baseline(w; cancel)
        catch
            _release_slot(w)
            rethrow()
        end
    end
    return nothing
end

function Base.release(w::WorkerLimiter)
    w.jobserver && _jobserver_release_baseline(w)
    _release_slot(w)
    return nothing
end

function Base.acquire(f, w::WorkerLimiter; priority::Float64=0.0, cancel=Returns(false))
    Base.acquire(w; priority, cancel)
    try
        return f()
    finally
        Base.release(w)
    end
end

# What a request found in its environment for the packages that it needs. Another request to the same
# session can be for an environment with other versions of them.
struct RequestedPackages
    env_path::String
    direct_deps::Dict{PkgId, Vector{PkgId}}
    triggers::Dict{PkgId, Vector{PkgId}}
    loadable::Dict{PkgId, Vector{PkgId}}
    extensions::Dict{PkgId, Vector{Pair{String, Vector{PkgId}}}}
    sourcespecs::Dict{PkgId, Union{Nothing, Base.PkgLoadSpec}}
    preferences::Dict{PkgId, Dict{String, Any}}
    # filled by the jobs, under the `cache_lock` of the session
    cachepath_cache::Dict{PkgId, Vector{String}}
    stale_cache::Dict{StaleCacheKey, Bool}
end
# `graph` is the result of `build_dep_graph` for the environment `env_path`, which has to be the current one
RequestedPackages(env_path::String, graph) = RequestedPackages(
    env_path, graph.direct_deps, graph.triggers, graph.loadable, graph.extensions,
    Dict{PkgId, Union{Nothing, Base.PkgLoadSpec}}(pkg => Base.locate_package_load_spec(pkg) for pkg in keys(graph.direct_deps)),
    Dict{PkgId, Dict{String, Any}}(pkg => Base.get_preferences(pkg.uuid) for pkg in keys(graph.direct_deps)),
    Dict{PkgId, Vector{String}}(pkg => String[] for pkg in keys(graph.direct_deps)),
    Dict{StaleCacheKey, Bool}())

# Whether `a` and `b` have the same version of `pkg` and its dependencies, with the same preferences
function is_same_package(a::RequestedPackages, b::RequestedPackages, pkg::PkgId, known::Dict{PkgId, Bool})
    return get!(known, pkg) do
        known[pkg] = false # for circular dependencies
        return haskey(a.direct_deps, pkg) && a.sourcespecs[pkg] == b.sourcespecs[pkg] &&
            Base.toml_egal(a.preferences[pkg], b.preferences[pkg]) && issetequal(a.direct_deps[pkg], b.direct_deps[pkg]) &&
            all(dep -> is_same_package(a, b, dep, known), b.direct_deps[pkg])
    end
end

## PrecompileJob

# Compilation status of a package with one set of flags, and associated state.
@enum JobStatus::UInt8 begin
    JOB_PENDING      # not yet started
    JOB_STARTED      # compilation in progress
    JOB_RECOMPILED   # successfully compiled
    JOB_SOFT_ERROR   # compilecache returned an Exception (may work after restart)
    JOB_FAILED       # hard compile error
    JOB_DEP_FAILED   # not attempted because a dependency failed to precompile
end

mutable struct PrecompileJob
    status::JobStatus
    started_at::Float64
    error_msg::String
    output::IOBuffer
    pid::Int32
    had_pid::Bool  # sticky: true once a subprocess was actually spawned for this job
    lock_holder::String
    waiting_for_bg::Bool
    verbose_timing::String  # raw payload from the worker subprocess; surfaced in verbose mode
    peak_rss_bytes::UInt64  # max RSS observed by `poll_process_stats!`; 0 on unsupported platforms
    cachefile::Union{Nothing, String}  # the usable cache file that the job found or made
    unprecompilable::Bool  # the package can't be precompiled by design, as with `__precompile__(false)`
    # notified when the job is done, or earlier for a circular dependency or if the run is stopped
    const done::Base.Event
    const packages::RequestedPackages
    const keep_old_builds::Threads.Atomic{Bool}  # see `compilecache`; the jobs for the same package and flags share it
    const replaces::Union{Nothing, PrecompileJob}  # the finished job of an earlier request for the same version
    PrecompileJob(packages, keep_old_builds=Threads.Atomic{Bool}(false), replaces=nothing) =
        new(JOB_PENDING, 0.0, "", IOBuffer(), Int32(0), false, "", false, "", UInt64(0), nothing, false, Base.Event(), packages,
            keep_old_builds, replaces)
end

is_pending(j::PrecompileJob)    = j.status == JOB_PENDING
is_started(j::PrecompileJob)    = j.status == JOB_STARTED
is_recompiled(j::PrecompileJob) = j.status == JOB_RECOMPILED
is_soft_error(j::PrecompileJob) = j.status == JOB_SOFT_ERROR
is_failed(j::PrecompileJob)     = j.status == JOB_FAILED
is_dep_failed(j::PrecompileJob) = j.status == JOB_DEP_FAILED
has_pid(j::PrecompileJob)       = j.pid > 0
had_pid(j::PrecompileJob)       = j.had_pid
is_locked(j::PrecompileJob)     = !isempty(j.lock_holder)
is_waiting(j::PrecompileJob)    = j.waiting_for_bg

mark_started!(j::PrecompileJob, t::Float64=time()) = (j.status = JOB_STARTED; j.started_at = t)
mark_recompiled!(j::PrecompileJob) = (j.status = JOB_RECOMPILED)
mark_soft_error!(j::PrecompileJob) = (j.status = JOB_SOFT_ERROR)
mark_failed!(j::PrecompileJob, msg::String) = (j.status = JOB_FAILED; j.error_msg = msg)
# `root` names the package whose failure caused the skip
mark_dep_failed!(j::PrecompileJob, root::String) = (j.status = JOB_DEP_FAILED; j.error_msg = root)
set_pid!(j::PrecompileJob, pid::Int32) = (j.pid = pid; j.had_pid = true)
clear_pid!(j::PrecompileJob) = (j.pid = Int32(0))

function clear_failure!(j::PrecompileJob)
    j.status = JOB_PENDING
    j.error_msg = ""
    truncate(j.output, 0)
end

# A request to do precompilation work, either in a new session or merged into a running one.
struct PrecompileRequest
    pkgs::Union{Vector{String}, Vector{PkgId}}
    internal_call::Bool
    strict::Bool
    warn_loaded::Bool
    timing::Bool
    _from_loading::Bool
    reasons::Dict{Symbol,Int}
    configs::Vector{Config}
    io::IOContext
    fancyprint::Bool
    manifest::Bool
    ignore_loaded::Bool
    detachable::Bool
    skip_dependents::Bool
    force::Bool
    force_stdlibs::Bool
    result::Channel{Any}
    # The load path and project of the environment that the request is for, and what is looked up
    # there. Another one can be active when the session takes the request and while it compiles.
    loading_cache::Base.LoadingCache
end
in_environment(f, loading_cache::Base.LoadingCache) =
    Base.ScopedValues.with(f, Base.SESSION_LOADING_CACHE => loading_cache)

# Shared mutable state for a precompilation session.
Base.@kwdef mutable struct PrecompileSession
    # Configuration (set once, read-only after construction)
    configs::Vector{Config}
    io::IOContext
    logio::IOContext
    logcalls::CoreLogging.LogLevel # always set: loading can merge a request into any session
    fancyprint::Bool
    brief::Bool # only the header, reasons, failures and summary, without a line per package
    hascolor::Bool
    warn_loaded::Bool
    ignore_loaded::Bool
    internal_call::Bool
    strict::Bool
    _from_loading::Bool
    skip_dependents::Bool
    force::Bool
    force_stdlibs::Bool
    reasons::Dict{Symbol,Int} = Dict{Symbol,Int}() # why loading is precompiling, from its cache checks
    header_printed::Bool = false
    explained_pkgids::Set{PkgId} = Set{PkgId}() # requested packages whose reasons were explained
    explained_conflicts::Vector{String} = String[]
    flags_explained::Bool = false
    time_start::UInt64
    print_lock::ReentrantLock
    parallel_limiter::WorkerLimiter
    num_tasks::Int
    start_loaded_modules::Set{PkgId}
    requested_pkgids::Vector{PkgId}  # by any of the requests
    requested_all::Bool = false  # requested_pkgids was defaulted to the project deps

    # Dependency graph (built by setup, extended by drainer)
    direct_deps::Dict{PkgId, Vector{PkgId}}
    ext_to_parent::Dict{PkgId, PkgId}
    parent_to_exts::Dict{PkgId, Vector{PkgId}}
    project_deps::Vector{PkgId}
    serial_deps::Vector{PkgId}
    circular_deps::Vector{PkgId}
    unforced::Set{PkgId} = Set{PkgId}() # added only for an extension that a request triggers

    # Progress counters and flags
    n_done::Int                            = 0
    n_already_precomp::Int                 = 0
    n_loaded::Int                          = 0
    loaded_pkgs::Vector{PkgId}             = PkgId[]
    n_total::Int
    n_batches::Int                         = 1
    interrupted::Bool                      = false
    canceled::Bool                         = false
    interrupted_or_done::Bool              = false
    printloop_should_exit::Bool
    target::String
    pkg_liveprinted::Union{Nothing, PkgId} = nothing

    # Per-package tracking
    jobs::Dict{PkgConfig, PrecompileJob}           # the latest one of any request
    all_jobs::Vector{Pair{PkgConfig, PrecompileJob}} # also those that a later one replaced in `jobs`
    # cache files accepted without reading them, because their checksums passed earlier in this process
    unverified::Set{String}                        = Set{String}()
    pkg_queue::Vector{Pair{PkgConfig, PrecompileJob}} = Pair{PkgConfig, PrecompileJob}[]
    prev_cpu_times::Dict{Int32, UInt64}            = Dict{Int32,UInt64}()

    # Synchronization
    first_started::Base.Event                      = Base.Event()
    cache_lock::ReentrantLock                      = ReentrantLock()

    # Task tracking
    run::Task                                      = current_task() # `BG.task` until this run ends
    tasks::Vector{Task}                            = Task[]
    injected_tasks::Vector{Task}                   = Task[]
    result_waiters::Vector{Task}                   = Task[]
    # failures of merged requests whose call can't throw them
    unreported::Dict{PkgConfig, PrecompileJob}     = Dict{PkgConfig,PrecompileJob}()
end

# Background precompilation state
#
# Lock ordering (outermost first): BG.lock → BG.pkg_done → BG.task_done
# All three have independent ReentrantLocks. Always acquire in this order to avoid deadlocks.
mutable struct BackgroundPrecompileState
    task::Union{Nothing, Task}
    interrupt_requested::Bool
    cancel_requested::Bool
    monitoring::Bool
    completed_at::Union{Nothing, Float64}
    result::Union{Nothing, String}
    lock::ReentrantLock
    task_done::Threads.Condition
    signal_channels::Vector{Channel{Int32}}  # channels for broadcasting signals to all subprocesses
    pending_pkgids::Dict{PkgId, Int}  # packages queued and currently being precompiled (refcount for multi-config)
    completed_pkgids::Set{PkgId}  # packages that have finished precompiling (for fast-finish detection)
    pkg_done::Threads.Condition  # notified when a package finishes precompiling
    work_channel::Channel{PrecompileRequest}  # channel for injecting requests into running task
    verbose::Bool  # show PIDs and CPU% for each worker
    detachable::Bool  # whether the monitor can be detached
    confirming::Symbol  # :none, :cancel, or :info — action awaiting Enter to confirm
    confirm_deadline::Float64  # time() deadline for confirmation
    info_requested::Bool  # whether SIGINFO/SIGUSR1 has been broadcast at least once
    key_listening::Bool  # whether a key listener task is currently consuming stdin
    foreground_monitors::Int  # number of foreground tasks currently monitoring the run
    key_controls::Bool  # whether the current monitor offers key controls, set before its listener starts
end
# not cancellable, as a cancelled task also has to update the state; the lock is only held briefly
Base.lock(f, bg::BackgroundPrecompileState) = lock(f, bg.lock; cancel=nothing)
Base.lock(bg::BackgroundPrecompileState) = lock(bg.lock; cancel=nothing)
Base.unlock(bg::BackgroundPrecompileState) = unlock(bg.lock)

const BG = BackgroundPrecompileState(nothing, false, false, false, nothing, nothing, ReentrantLock(), Threads.Condition(), Channel{Int32}[], Dict{PkgId, Int}(), Set{PkgId}(), Threads.Condition(), Channel{PrecompileRequest}(Inf), false, false, :none, 0.0, false, false, 0, false)

# Serializes the inject-vs-launch decision in `_precompilepkgs` with the launch
# itself. Lock ordering: acquired before (outside) BG.lock, never while holding it.
const launch_lock = ReentrantLock()

## Constants and formatting utilities

const ansi_movecol1 = "\e[1G"
const ansi_cleartoend = "\e[0J"
const ansi_cleartoendofline = "\e[0K"
const ansi_enablecursor = "\e[?25h"
const ansi_disablecursor = "\e[?25l"
const ansi_clearline = "\e[2K"
const ansi_beginsync = "\e[?2026h"
const ansi_endsync = "\e[?2026l"
ansi_moveup(n::Int) = string("\e[", n, "A")

struct PkgPrecompileError <: Exception
    msg::String
end
Base.showerror(io::IO, err::PkgPrecompileError) = print(io, err.msg)
Base.showerror(io::IO, err::PkgPrecompileError, bt; kw...) = Base.showerror(io, err) # hide stacktrace

# This needs a show method to make `julia> err` show nicely
Base.show(io::IO, err::PkgPrecompileError) = print(io, "PkgPrecompileError: ", err.msg)

can_fancyprint(io::IO) = @something(get(io, :force_fancyprint, nothing), (Base.unwrapcontext(io)[1] isa Base.TTY && (get(ENV, "CI", nothing) != "true")))

# The driver prints through one concrete io type whatever stream it was given, so it and
# the closures it spawns are compiled once (into the sysimage) rather than once per
# stream type. A pipe, for example, is otherwise re-inferred by every process that
# captures `Pkg.precompile` output.
unstable_iocontext(io::IOContext{IO}) = io
unstable_iocontext(io::IOContext) = IOContext{IO}(io.io, io.dict)
unstable_iocontext(io::IO) = IOContext{IO}(io)

function printpkgstyle(io, header, msg; color=:green)
    return @lock io begin
        printstyled(io, header; color, bold=true)
        println(io, " ", msg)
    end
end

timing_string(t) = string(lpad(round(t, digits = 1), 6), " s")

# Parse the marker payload emitted by `Base.include_package_for_output` and
# format an inline breakdown (include / compilation / image-gen seconds,
# cache file size and cached method count) appended to the per-package timing
# line in verbose mode. Column labels are emitted once via
# `format_verbose_timing_header`. Returns an empty string if the payload is
# missing or unparsable.
function format_verbose_timing(payload::AbstractString, total_seconds::Float64, cache_bytes::Integer, peak_rss_bytes::UInt64, hascolor::Bool)
    isempty(payload) && return ""
    include_ns = compilation_ns = deps_ns = UInt64(0)
    methods = 0
    seen = false
    for tok in split(payload)
        m = match(r"^(include|compilation|deps)_ns=(\d+)$", tok)
        if m !== nothing
            v = parse(UInt64, m.captures[2])
            tag = m.captures[1]
            if tag == "include"
                include_ns = v; seen = true
            elseif tag == "compilation"
                compilation_ns = v
            else
                deps_ns = v
            end
            continue
        end
        m = match(r"^methods=(\d+)$", tok)
        m === nothing || (methods = parse(Int, m.captures[1]))
    end
    seen || return ""
    inc_s = include_ns / 1e9
    comp_s = compilation_ns / 1e9
    deps_s = deps_ns / 1e9
    img_s = max(total_seconds - inc_s, 0.0)
    dim(s, isz) = isz ? color_string(s, :light_black, hascolor) : s
    function col(x)
        s = string(round(x, digits = 2))
        dot = findfirst('.', s)
        if dot === nothing
            s *= ".00"
        elseif length(s) - dot == 1
            s *= "0"
        end
        dim(string(lpad(s, 6), "s"), x < 0.005)
    end
    cache_mb = cache_bytes / 1024^2
    cache_str = cache_bytes <= 0 ? dim(lpad("-", 8), true) :
                                   string(lpad(round(cache_mb, digits = 1), 6), "MB")
    peak_mb = peak_rss_bytes / 1024^2
    peak_str = peak_rss_bytes == 0 ? dim(lpad("-", 7), true) :
                                     string(lpad(round(Int, peak_mb), 5), "MB")
    methods_str = dim(lpad(methods, 7), methods == 0)
    bar = " │ "
    return string(bar, col(inc_s), "  ", col(deps_s), "  ", col(comp_s),
                  bar, methods_str, "  ", col(img_s), "  ", cache_str, "  ", peak_str)
end

# Header that labels the columns produced by `format_verbose_timing`. The leading
# 8 spaces account for `timing_string`'s width so columns line up.
format_verbose_timing_header() = "   total │ include   (deps)   (comp) │ methods  img-gen     cache  ~pk-rss"

# Sum the on-disk size of the `.ji` cache file and (optionally) its companion
# pkgimage (`.so`/`.dylib`/`.dll`). Returns 0 if files are missing.
function _precompile_cache_bytes(cf_jl::AbstractString, cf_so::Union{Nothing,AbstractString})
    total = Int64(0)
    try
        isfile(cf_jl) && (total += filesize(cf_jl))
        cf_so === nothing || (isfile(cf_so) && (total += filesize(cf_so)))
    catch
    end
    return total
end



function color_string(cstr::String, col::Union{Int64, Symbol}, hascolor)
    if hascolor
        enable_ansi  = get(Base.text_colors, col, Base.text_colors[:default])
        disable_ansi = get(Base.disable_text_style, col, Base.text_colors[:default])
        return string(enable_ansi, cstr, disable_ansi)
    else
        return cstr
    end
end

# using Printf
Base.@kwdef mutable struct MiniProgressBar
    max::Int = 1
    header::String = ""
    color::Symbol = :nothing
    width::Int = 40
    current::Int = 0
    prev::Int = 0
    has_shown::Bool = false
    time_shown::Float64 = 0.0
    percentage::Bool = true
    always_reprint::Bool = false
    indent::Int = 4
end

const PROGRESS_BAR_TIME_GRANULARITY = Ref(1 / 30.0) # 30 fps
const PROGRESS_BAR_PERCENTAGE_GRANULARITY = Ref(0.1)

function show_progress(io::IO, p::MiniProgressBar; termwidth=nothing, carriagereturn=true)
    if p.max == 0
        perc = 0.0
        prev_perc = 0.0
    else
        perc = p.current / p.max * 100
        prev_perc = p.prev / p.max * 100
    end
    # Bail early if we are not updating the progress bar,
    # Saves printing to the terminal
    if !p.always_reprint && p.has_shown && !((perc - prev_perc) > PROGRESS_BAR_PERCENTAGE_GRANULARITY[])
        return
    end
    t = time()
    if !p.always_reprint && p.has_shown && (t - p.time_shown) < PROGRESS_BAR_TIME_GRANULARITY[]
        return
    end
    p.time_shown = t
    p.prev = p.current
    p.has_shown = true

    progress_text = string(p.current, "/",  p.max)
    termwidth = @something termwidth (displaysize(io)::Tuple{Int,Int})[2]
    max_progress_width = max(0, min(termwidth - textwidth(p.header) - textwidth(progress_text) - 10 , p.width))
    filled = max_progress_width * clamp(perc / 100, 0.0, 1.0)
    (partial_filled, n_filled::Int64) = modf(filled) # get fractional / integer part
    n_left = max_progress_width - n_filled
    headers = split(p.header, ' ')
    to_print = sprint(; context=io) do io
        print(io, " "^p.indent)
        printstyled(io, headers[1], " "; color=:green, bold=true)
        printstyled(io, join(headers[2:end], ' '))
        print(io, " ")
        printstyled(io, "━"^n_filled; color=p.color)
        if n_left > 0
            if partial_filled > 0.5
                printstyled(io, "╸"; color=p.color) # More filled, use ╸
            else
                printstyled(io, "╺"; color=:light_black) # Less filled, use ╺
            end
            printstyled(io, "━"^(n_left-1); color=:light_black)
        end
        printstyled(io, " "; color=:light_black)
        print(io, progress_text)
        carriagereturn && print(io, "\r")
    end
    # Print everything in one call
    print(io, to_print)
end

print_progress_bottom(io::IO) = print(io, "\e[S", ansi_moveup(1), ansi_clearline, ansi_movecol1)

## ExplicitEnv

# This is currently only used for pkgprecompile but the plan is to use this in code loading in the future
# see the `kc/codeloading2.0` branch
struct ExplicitEnv
    path::String
    project_deps::Dict{String, UUID}     # [deps] in the active project's Project.toml
    project_weakdeps::Dict{String, UUID} # [weakdeps] in the active project's Project.toml
    project_extras::Dict{String, UUID}   # [extras] in the active project's Project.toml
    project_extensions::Dict{String, Vector{UUID}} # [extensions] in the active project's Project.toml
    workspace_deps::Dict{UUID, String}   # packages and [deps] from all workspace member Project.tomls
    deps::Dict{UUID, Vector{UUID}}       # full dependency graph from Manifest.toml
    weakdeps::Dict{UUID, Vector{UUID}}   # full weak dependency graph from Manifest.toml
    extensions::Dict{UUID, Dict{String, Vector{UUID}}}
    # Lookup name for a UUID
    names::Dict{UUID, String}
    lookup_strategy::Dict{UUID, Union{
                                      SHA1,     # `git-tree-sha1` entry
                                      String,   # `path` entry
                                      Nothing,  # stdlib (no `path` nor `git-tree-sha1`)
                                      Missing}} # not present in the manifest, nor a stdlib
    #prefs::Union{Nothing, Dict{String, Any}}
    #local_prefs::Union{Nothing, Dict{String, Any}}
end

ExplicitEnv() = ExplicitEnv(Base.active_project())
function ExplicitEnv(::Nothing, envpath::String="")
    ExplicitEnv(envpath,
        Dict{String, UUID}(),     # project_deps
        Dict{String, UUID}(),     # project_weakdeps
        Dict{String, UUID}(),     # project_extras
        Dict{String, Vector{UUID}}(), # project_extensions
        Dict{UUID, String}(),     # workspace_deps
        Dict{UUID, Vector{UUID}}(),   # deps
        Dict{UUID, Vector{UUID}}(),   # weakdeps
        Dict{UUID, Dict{String, Vector{UUID}}}(), # extensions
        Dict{UUID, String}(),     # names
        Dict{UUID, Union{SHA1, String, Nothing, Missing}}())
end
function ExplicitEnv(envpath::String)
    # Handle missing project file by creating an empty environment
    if !isfile(envpath)
        envpath = abspath(envpath)
        return ExplicitEnv(nothing, envpath)
    end
    envpath = abspath(envpath)
    project_d = parsed_toml(envpath)

    # TODO: Perhaps verify that two packages with the same UUID do not have different names?
    names = Dict{UUID, String}()
    project_name_to_uuid = Dict{String, UUID}()

    project_deps = Dict{String, UUID}()
    project_weakdeps = Dict{String, UUID}()
    project_extras = Dict{String, UUID}()

    # Collect all direct dependencies of the project
    for key in ["deps", "weakdeps", "extras"]
        for (name, _uuid) in get(Dict{String, Any}, project_d, key)::Dict{String, Any}
            v = key == "deps" ? project_deps :
                key == "weakdeps" ? project_weakdeps :
                key == "extras" ? project_extras :
                error()
            uuid = UUID(_uuid::String)
            v[name] = uuid
            names[uuid] = name
            project_name_to_uuid[name] = uuid
        end
    end

    # A package in both deps and weakdeps is in fact only a weakdep
    for (name, _) in project_weakdeps
        delete!(project_deps, name)
    end

    # This project might be a package, in that case, that is also a "dependency"
    # of the project.
    proj_name = get(project_d, "name", nothing)::Union{String, Nothing}
    _proj_uuid = get(project_d, "uuid", nothing)::Union{String, Nothing}
    proj_uuid = _proj_uuid === nothing ? nothing : UUID(_proj_uuid)

    project_is_package = proj_name !== nothing && proj_uuid !== nothing
    if project_is_package
        # TODO: Error on missing uuid?
        project_deps[proj_name] = proj_uuid
        names[proj_uuid] = proj_name
    end

    manifest = project_file_manifest_path(envpath)
    # A project of only stdlibs needs no manifest, since each stdlib's Project.toml lists its deps.
    stdlibs_only = manifest === nothing && !project_is_package && !isempty(project_deps) &&
        all(((name, uuid),) -> Base.is_stdlib(PkgId(uuid, name)), project_deps)
    manifest === nothing && !stdlibs_only && return ExplicitEnv(nothing, envpath)

    project_extensions = Dict{String, Vector{UUID}}()
    # Collect all extensions of the project
    for (name, triggers) in get(Dict{String, Any}, project_d, "extensions")::Dict{String, Any}
        if triggers isa String
            triggers = [triggers]
        else
            triggers = triggers::Vector{String}
        end
        uuids = UUID[]
        for trigger in triggers
            uuid = get(project_name_to_uuid, trigger, nothing)
            if uuid === nothing
                error("Trigger $trigger for extension $name not found in project")
            end
            push!(uuids, uuid)
        end
        project_extensions[name] = uuids
    end

    manifest_d = manifest === nothing ? Dict{String, Any}() : parsed_toml(manifest)

    # Dependencies in a manifest can either be stored compressed (when name is unique among all packages)
    # in which case it is a `Vector{String}` or expanded where it is a `name => uuid` mapping.
    deps = Dict{UUID, Union{Vector{String}, Vector{UUID}}}()
    weakdeps = Dict{UUID, Union{Vector{String}, Vector{UUID}}}()
    extensions = Dict{UUID, Dict{String, Vector{String}}}()
    name_to_uuid = Dict{String, UUID}()
    lookup_strategy = Dict{UUID, Union{SHA1, String, Nothing, Missing}}()

    sizehint!(deps, length(manifest_d))
    sizehint!(weakdeps, length(manifest_d))
    sizehint!(extensions, length(manifest_d))
    sizehint!(name_to_uuid, length(manifest_d))
    sizehint!(lookup_strategy, length(manifest_d))

    for (name, pkg_infos) in get_deps(manifest_d)
        for pkg_info in pkg_infos::Vector{Any}
            pkg_info = pkg_info::Dict{String, Any}
            m_uuid = UUID(pkg_info["uuid"]::String)

            # If we have multiple packages with the same name we will overwrite things here
            # but that is fine since we will only use the information in here for packages
            # with unique names
            names[m_uuid] = name
            name_to_uuid[name] = m_uuid

            for key in ["deps", "weakdeps"]
                deps_pkg = Base.manifest_dep_names(get(Vector{String}, pkg_info, key))::Union{Vector{String}, Dict{String, Any}}
                d = key == "deps" ? deps :
                    key == "weakdeps" ? weakdeps :
                    error()

                # Compressed format with unique names:
                if deps_pkg isa Vector{String}
                    d[m_uuid] = deps_pkg
                # Expanded format:
                else
                    uuids = UUID[]
                    for (name_dep, _dep_uuid) in deps_pkg
                        dep_uuid = UUID(_dep_uuid::String)
                        push!(uuids, dep_uuid)
                        names[dep_uuid] = name_dep
                    end
                    d[m_uuid] = uuids
                end
            end

            # Extensions
            deps_pkg = get(Dict{String, Any}, pkg_info, "extensions")::Dict{String, Any}
            deps_pkg_concrete = Dict{String, Vector{String}}()
            for (ext, triggers) in deps_pkg
                if triggers isa String
                    triggers = [triggers]
                else
                    triggers = triggers::Vector{String}
                end
                deps_pkg_concrete[ext] = triggers
            end
            extensions[m_uuid] = deps_pkg_concrete

            # Determine strategy to find package
            lookup_strat = begin
                if (path = get(pkg_info, "path", nothing)::Union{String, Nothing}) !== nothing
                    path
                elseif (git_tree_sha_str = get(pkg_info, "git-tree-sha1", nothing)::Union{String, Nothing}) !== nothing
                    SHA1(git_tree_sha_str)
                else
                    nothing
                end
            end
            lookup_strategy[m_uuid] = lookup_strat
        end
    end

    # No matter if the deps were stored compressed or not in the manifest,
    # we internally store them expanded
    deps_expanded = Dict{UUID, Vector{UUID}}()
    weakdeps_expanded = Dict{UUID, Vector{UUID}}()
    extensions_expanded = Dict{UUID, Dict{String, Vector{UUID}}}()
    sizehint!(deps_expanded, length(deps))
    sizehint!(weakdeps_expanded, length(deps))
    sizehint!(extensions_expanded, length(deps))

    for key in ["deps", "weakdeps"]
        d = key == "deps" ? deps :
            key == "weakdeps" ? weakdeps :
            error()
        d_expanded = key == "deps" ? deps_expanded :
                     key == "weakdeps" ? weakdeps_expanded :
                     error()
        for (pkg, deps) in d
            # dependencies was already expanded so use it directly:
            if deps isa Vector{UUID}
                d_expanded[pkg] = deps
                for dep in deps
                    name_to_uuid[names[dep]] = dep
                end
            # find the (unique) UUID associated with the name
            else
                deps_pkg = UUID[]
                sizehint!(deps_pkg, length(deps))
                for dep in deps
                    haskey(name_to_uuid, dep) || continue # loading does not find it either
                    push!(deps_pkg, name_to_uuid[dep])
                end
                d_expanded[pkg] = deps_pkg
            end
        end
    end

    for (pkg, exts) in extensions
        # a trigger names one of the package's own dependencies, which matters when a name is not unique
        own = Dict{String, UUID}()
        for d in (weakdeps_expanded, deps_expanded), uuid in get(Vector{UUID}, d, pkg)
            own[names[uuid]] = uuid
        end
        exts_expanded = Dict{String, Vector{UUID}}()
        for (ext, triggers) in exts
            triggers_expanded = UUID[]
            sizehint!(triggers_expanded, length(triggers))
            for trigger in triggers
                push!(triggers_expanded, get(() -> name_to_uuid[trigger], own, trigger))
            end
            exts_expanded[ext] = triggers_expanded
        end
        extensions_expanded[pkg] = exts_expanded
    end

    # Loading takes the project's dependencies and extensions from its own file, also when
    # the manifest has an entry for it, as it does for a workspace member.
    if proj_name !== nothing && proj_uuid !== nothing
        deps_expanded[proj_uuid] = filter!(!=(proj_uuid), collect(values(project_deps)))
        extensions_expanded[proj_uuid] = project_extensions
        path = get(project_d, "path", nothing)::Union{String, Nothing}
        entry_point = path !== nothing ? path : dirname(envpath)
        lookup_strategy[proj_uuid] = entry_point
    end

    # Everything that does not yet have a lookup_strategy is missing from the manifest
    for (_, uuid) in project_deps
        get!(lookup_strategy, uuid, missing)
    end

    fixup_stdlib_deps!(deps_expanded, weakdeps_expanded, extensions_expanded, names, lookup_strategy)

    # Loading can't find a package that is missing from the manifest, unless it is a stdlib,
    # so leave it out of the dependencies. Otherwise its dependents would wait for it.
    for pkg_deps in values(deps_expanded)
        filter!(in(keys(deps_expanded)), pkg_deps)
    end

    #=
    # Preferences:
    prefs = get(project_d, "preferences", nothing)

    # `(Julia)LocalPreferences.toml`
    project_dir = dirname(envpath)
    local_prefs = nothing
    for name in preferences_names
        toml_path = joinpath(project_dir, name)
        if isfile(toml_path)
            local_prefs = parsed_toml(toml_path)
            break
        end
    end
    =#

    workspace_deps = collect_workspace_deps(envpath)

    return ExplicitEnv(envpath, project_deps, project_weakdeps, project_extras,
                       project_extensions, workspace_deps,
                       deps_expanded, weakdeps_expanded, extensions_expanded,
                       names, lookup_strategy, #=prefs, local_prefs=#)
end

function collect_workspace_deps(project_file::String)
    while true
        base = base_project(project_file)
        base === nothing && break
        project_file = base
    end

    workspace_deps = Dict{UUID, String}()
    collect_workspace_deps!(workspace_deps, Set{String}(), project_file)
    return workspace_deps
end

function collect_workspace_deps!(workspace_deps::Dict{UUID, String}, seen::Set{String}, project_file::String)
    project_file = abspath(project_file)
    project_file in seen && return
    push!(seen, project_file)

    project = parsed_toml(project_file)
    for (name, _uuid) in get(Dict{String, Any}, project, "deps")::Dict{String, Any}
        workspace_deps[UUID(_uuid::String)] = name
    end

    name = get(project, "name", nothing)::Union{String, Nothing}
    _uuid = get(project, "uuid", nothing)::Union{String, Nothing}
    if name !== nothing && _uuid !== nothing
        workspace_deps[UUID(_uuid)] = name
    end

    workspace = get(project, "workspace", nothing)::Union{Dict{String, Any}, Nothing}
    workspace === nothing && return
    projects = get(workspace, "projects", nothing)::Union{Vector{String}, Nothing, String}
    projects isa Vector || return
    for member in projects
        member_file = Base.env_project_file(joinpath(dirname(project_file), member))
        member_file isa String || continue
        collect_workspace_deps!(workspace_deps, seen, member_file)
    end
    return
end

# A manifest resolved by a different Julia version can record stale information for
# stdlibs: a dependency or extension the stdlib gained later, a dependency that is not in
# the manifest at all, or a git-tree-sha1 from when the package was not a stdlib yet.
# Code loading tolerates this by falling back to the stdlib's own Project.toml (see
# `Base.identify_stdlib_project_dep` and `Base.insert_extension_triggers`), so the
# dependency graph must include those edges too, otherwise a missing dependency is never
# precompiled before the stdlib that needs it and the strict precompile worker fails.
function fixup_stdlib_deps!(deps::Dict{UUID, Vector{UUID}}, weakdeps::Dict{UUID, Vector{UUID}},
                            extensions::Dict{UUID, Dict{String, Vector{UUID}}}, names::Dict{UUID, String},
                            lookup_strategy::Dict{UUID, Union{SHA1, String, Nothing, Missing}})
    stdlib_names = Set(readdir(Sys.STDLIB))
    stack = collect(keys(lookup_strategy))
    while !isempty(stack)
        uuid = pop!(stack)
        name = names[uuid]
        # same check as `Base.is_stdlib`, but keeping the parsed Project.toml
        name in stdlib_names || continue
        project_file = Base.locate_project_file(joinpath(Sys.STDLIB, name))
        project_file isa String || continue
        project_d = parsed_toml(project_file)
        project_uuid = get(project_d, "uuid", nothing)::Union{String, Nothing}
        (project_uuid !== nothing && UUID(project_uuid) == uuid) || continue
        # a dependency of the project that is not in the manifest is loaded as a stdlib too
        lookup_strategy[uuid] === missing && (lookup_strategy[uuid] = nothing)
        project_deps = get(Dict{String, Any}, project_d, "deps")::Dict{String, Any}
        project_weakdeps = get(Dict{String, Any}, project_d, "weakdeps")::Dict{String, Any}
        project_extensions = get(Dict{String, Any}, project_d, "extensions")::Dict{String, Any}
        pkg_deps = get!(Vector{UUID}, deps, uuid)
        for (dep_name, _dep_uuid) in project_deps
            dep_uuid = UUID(_dep_uuid::String)
            dep_uuid in pkg_deps && continue
            push!(pkg_deps, dep_uuid)
            if !haskey(lookup_strategy, dep_uuid)
                # not in the manifest at all, so it is loaded as a stdlib
                names[dep_uuid] = dep_name
                lookup_strategy[dep_uuid] = nothing
                push!(stack, dep_uuid)
            end
        end
        pkg_weakdeps = get!(Vector{UUID}, weakdeps, uuid)
        for (dep_name, _dep_uuid) in project_weakdeps
            dep_uuid = UUID(_dep_uuid::String)
            dep_uuid in pkg_weakdeps && continue
            push!(pkg_weakdeps, dep_uuid)
            get!(names, dep_uuid, dep_name)
        end
        # The extensions are those of the copy that gets loaded: the manifest's for a path or
        # an installed tree, and the ones listed here for the stdlib itself.
        strategy = lookup_strategy[uuid]
        strategy isa String && continue
        strategy isa SHA1 && Base.find_installed_tree(PkgId(uuid, name), strategy) !== nothing && continue
        pkg_extensions = empty!(get!(Dict{String, Vector{UUID}}, extensions, uuid))
        for (ext, triggers) in project_extensions
            triggers = triggers isa String ? [triggers] : triggers::Vector{String}
            trigger_uuids = UUID[]
            for trigger in triggers
                _trigger_uuid = get(project_weakdeps, trigger, get(project_deps, trigger, nothing))::Union{String, Nothing}
                _trigger_uuid === nothing && break
                push!(trigger_uuids, UUID(_trigger_uuid))
            end
            length(trigger_uuids) == length(triggers) || continue
            pkg_extensions[ext] = trigger_uuids
        end
    end
    return deps
end

## Dependency graph

# name or parent → ext
function full_name(ext_to_parent::Dict{PkgId, PkgId}, pkg::PkgId)
    if haskey(ext_to_parent, pkg)
        return string(ext_to_parent[pkg].name, " → ", pkg.name)
    else
        return pkg.name
    end
end

function excluded_circular_deps_explanation(io::IOContext, ext_to_parent::Dict{PkgId, PkgId}, circular_deps, cycles)
    outer_deps = copy(circular_deps)
    cycles_names = ""
    hascolor = get(io, :color, false)::Bool
    for cycle in cycles
        filter!(!in(cycle), outer_deps)
        cycle_str = ""
        for (i, pkg) in enumerate(cycle)
            j = max(0, i - 1)
            if length(cycle) == 1
                line = " ─ "
            elseif i == 1
                line = " ┌ "
            elseif i < length(cycle)
                line = " │ " * " " ^j
            else
                line = " └" * "─" ^j * " "
            end
            line = color_string(line, :light_black, hascolor) * full_name(ext_to_parent, pkg) * "\n"
            cycle_str *= line
        end
        cycles_names *= cycle_str
    end
    plural1 = length(cycles) > 1 ? "these cycles" : "this cycle"
    plural2 = length(cycles) > 1 ? "cycles" : "cycle"
    msg = """Circular dependency detected.
    Precompilation will be skipped for dependencies in $plural1:
    $cycles_names"""
    if !isempty(outer_deps)
        msg *= "Precompilation will also be skipped for the following, which depend on the above $plural2:\n"
        msg *= join(("  " * full_name(ext_to_parent, pkg) for pkg in outer_deps), "\n")
    end
    return msg
end


function scan_pkg!(stack, could_be_cycle, cycles, pkg, dmap)
    if haskey(could_be_cycle, pkg)
        return could_be_cycle[pkg]
    else
        return scan_deps!(stack, could_be_cycle, cycles, pkg, dmap)
    end
end
function scan_deps!(stack, could_be_cycle, cycles, pkg, dmap)
    push!(stack, pkg)
    cycle = nothing
    for dep in dmap[pkg]
        if dep in stack
            # Created fresh cycle
            cycle′ = stack[findlast(==(dep), stack):end]
            if cycle === nothing || length(cycle′) < length(cycle)
                cycle = cycle′ # try to report smallest cycle possible
            end
        elseif scan_pkg!(stack, could_be_cycle, cycles, dep, dmap)
            # Reaches an existing cycle
            could_be_cycle[pkg] = true
            pop!(stack)
            return true
        end
    end
    pop!(stack)
    if cycle !== nothing
        push!(cycles, cycle)
        could_be_cycle[pkg] = true
        return true
    end
    could_be_cycle[pkg] = false
    return false
end

# restrict to dependencies of given packages
function collect_all_deps(direct_deps, dep, alldeps=Set{Base.PkgId}())
    for _dep in direct_deps[dep]
        if !(_dep in alldeps)
            push!(alldeps, _dep)
            collect_all_deps(direct_deps, _dep, alldeps)
        end
    end
    return alldeps
end

function visit_indirect_deps!(direct_deps::Dict{PkgId, Vector{PkgId}}, visited::Set{PkgId},
                               node::PkgId, all_deps::Set{PkgId})
    if node in visited
        return
    end
    push!(visited, node)
    for dep in get(Set{PkgId}, direct_deps, node)
        if !(dep in all_deps)
            push!(all_deps, dep)
            visit_indirect_deps!(direct_deps, visited, dep, all_deps)
        end
    end
    return
end

# Build dependency graph from an ExplicitEnv.
# Returns a NamedTuple of (direct_deps, ext_to_parent, parent_to_exts, triggers, loadable, extensions, project_deps, serial_deps).
function build_dep_graph(env::ExplicitEnv, manifest::Bool, _from_loading::Bool, requested_pkgids::Vector{PkgId})
    direct_deps = Dict{PkgId, Vector{PkgId}}()
    parent_to_exts = Dict{PkgId, Vector{PkgId}}()
    ext_to_parent = Dict{PkgId, PkgId}()
    triggers = Dict{PkgId, Vector{PkgId}}()
    # What code loading resolves for each node, which workers are handed instead of looking it up:
    loadable = Dict{PkgId, Vector{PkgId}}() # the packages it may load by name
    extensions = Dict{PkgId, Vector{Pair{String, Vector{PkgId}}}}() # all its extensions and their triggers

    # Determine which packages to consider for precompilation by walking
    # transitive dependencies from the appropriate roots.
    # `manifest` controls the scope: workspace_deps (all members) vs project_deps (current project).
    root_uuids = manifest ? keys(env.workspace_deps) : values(env.project_deps)
    pkg_uuids = Set{UUID}()
    for uuid in root_uuids
        _collect_reachable!(pkg_uuids, env.deps, uuid)
    end
    # a root that is missing from the manifest can't be loaded, so it doesn't trigger extensions
    filter!(in(keys(env.deps)), pkg_uuids)

    for dep in pkg_uuids
        pkg = PkgId(dep, env.names[dep])
        Base.in_sysimage(pkg) && continue
        deps = [PkgId(x, env.names[x]) for x in env.deps[dep]]
        # a name is the first dependency listed with it, as in the manifest
        loadable[pkg] = unique(d -> d.name, deps)
        direct_deps[pkg] = filter!(!Base.in_sysimage, deps)
        extensions[pkg] = Pair{String, Vector{PkgId}}[]
        for (ext_name, trigger_uuids) in get(Dict{String, Vector{UUID}}, env.extensions, dep)
            ext_uuid = Base.uuid5(pkg.uuid, ext_name)
            ext = PkgId(ext_uuid, ext_name)
            ext_triggers = PkgId[PkgId(x, env.names[x]) for x in trigger_uuids]
            push!(extensions[pkg], ext_name => ext_triggers)
            triggers[ext] = PkgId[pkg]
            all_triggers_available = true
            for trigger_uuid in trigger_uuids
                trigger_name = PkgId(trigger_uuid, env.names[trigger_uuid])
                if trigger_uuid in pkg_uuids || Base.in_sysimage(trigger_name)
                    push!(triggers[ext], trigger_name)
                else
                    all_triggers_available = false
                    break
                end
            end
            all_triggers_available || continue
            ext_to_parent[ext] = pkg
            # an extension may load its parent, its triggers, and what its parent may load
            loadable[ext] = unique(d -> d.name, PkgId[pkg; ext_triggers; loadable[pkg]])
            extensions[ext] = Pair{String, Vector{PkgId}}[]
            direct_deps[ext] = filter(!Base.in_sysimage, triggers[ext])
            if !haskey(parent_to_exts, pkg)
                parent_to_exts[pkg] = PkgId[ext]
            else
                push!(parent_to_exts[pkg], ext)
            end
        end
    end

    project_deps = PkgId[]
    if manifest
        for (uuid, name) in env.workspace_deps
            push!(project_deps, PkgId(uuid, name))
        end
    else
        for (name, uuid) in env.project_deps
            push!(project_deps, PkgId(uuid, name))
        end
    end
    filter!(!Base.in_sysimage, project_deps)
    # consider exts of project deps to be project deps so that errors are reported
    append!(project_deps, keys(filter(d -> last(d) in project_deps, ext_to_parent)))

    # The extensions that are loaded with one of their triggers alone, by that trigger, because it
    # (indirectly) depends on the other ones
    loaded_with = Dict{PkgId, Vector{PkgId}}()
    trigger_deps = Dict{PkgId, Set{PkgId}}()
    for ext in keys(ext_to_parent), trigger in direct_deps[ext]
        deps = get!(trigger_deps, trigger) do
            all_deps = Set{PkgId}((trigger,))
            visit_indirect_deps!(direct_deps, Set{PkgId}(), trigger, all_deps)
            all_deps
        end
        issubset(direct_deps[ext], deps) && push!(get!(Vector{PkgId}, loaded_with, trigger), ext)
    end
    # An extension effectively depends on another extension if it has a strict superset of its
    # triggers, or a trigger that loads the other one, unless the same trigger also loads it.
    # `Base.loadable_extensions_for` has the same rule.
    exts = collect(keys(ext_to_parent))
    ext_deps = map(exts) do ext
        deps = filter(dep -> triggers[ext] ⊋ triggers[dep], exts)
        for trigger in direct_deps[ext]
            loaded = get(Vector{PkgId}, loaded_with, trigger)
            ext in loaded || union!(deps, loaded)
        end
        return deps
    end
    for (ext, deps) in zip(exts, ext_deps)
        append!(triggers[ext], deps)
        append!(direct_deps[ext], deps)
    end

    # A package depends on an extension if it (indirectly) depends on all extension triggers
    # Iterate to a fixed point because adding an extension edge (e.g. ExtA → TopPkg)
    # may cause another extension (e.g. ExtAB, which depends on ExtA) to become
    # loadable in TopPkg on the next iteration.
    changed = true
    while changed
        changed = false
        indirect_deps = Dict{PkgId, Set{PkgId}}()
        for package in keys(direct_deps)
            all_deps = Set{PkgId}()
            visited = Set{PkgId}()
            visit_indirect_deps!(direct_deps, visited, package, all_deps)
            indirect_deps[package] = all_deps
        end
        for ext in keys(ext_to_parent)
            ext_loadable_in_pkg = Dict{PkgId,Bool}()
            for pkg in keys(direct_deps)
                is_trigger = in(pkg, direct_deps[ext])
                is_extension = in(pkg, keys(ext_to_parent))
                has_triggers = issubset(direct_deps[ext], indirect_deps[pkg])
                ext_loadable_in_pkg[pkg] = !is_extension && has_triggers && !is_trigger
            end
            for (pkg, ext_loadable) in ext_loadable_in_pkg
                if ext_loadable && !any((dep)->ext_loadable_in_pkg[dep], direct_deps[pkg])
                    if ext ∉ direct_deps[pkg]
                        # add an edge if the extension is loadable by pkg, and was not loadable in any
                        # of the pkg's dependencies
                        push!(direct_deps[pkg], ext)
                        changed = true
                    end
                end
            end
        end
    end

    serial_deps = PkgId[]
    if _from_loading
        for pkgid in requested_pkgids
            pkgid === nothing && continue
            if !haskey(direct_deps, pkgid)
                @debug "precompile: package `$(pkgid)` is outside of the environment, so adding as single package serial job"
                direct_deps[pkgid] = PkgId[]
                push!(project_deps, pkgid)
                push!(serial_deps, pkgid)
            end
        end
    end

    return (; direct_deps, ext_to_parent, parent_to_exts, triggers, loadable, extensions, project_deps, serial_deps)
end

# Detect circular dependencies and notify the Events of their `jobs` so waiting tasks can skip them.
# Returns the list of packages involved in or dependent on cycles.
function detect_circular_deps!(direct_deps, serial_deps, jobs, io, ext_to_parent)
    cycles = Vector{PkgId}[]
    could_be_cycle = Dict{PkgId, Bool}()
    stack = PkgId[]
    circular_deps = PkgId[]
    for pkg in keys(direct_deps)
        @assert isempty(stack)
        pkg in serial_deps && continue
        if scan_pkg!(stack, could_be_cycle, cycles, pkg, direct_deps)
            push!(circular_deps, pkg)
            for (pkg_config, job) in jobs
                pkg_config[1] == pkg && notify(job.done)
            end
        end
    end
    if !isempty(circular_deps)
        printpkgstyle(io, :Warning, excluded_circular_deps_explanation(io, ext_to_parent, circular_deps, cycles), color=Base.warn_color())
    end
    return circular_deps
end

# Filter the dependency graph to only include requested packages and their transitive deps.
# Returns true if the graph became empty (caller should return early).
function filter_dep_graph!(direct_deps, pkg_names, ext_to_parent, requested_pkgids, triggered_exts::Bool,
                           unforced::Set{PkgId}=Set{PkgId}())
    isempty(pkg_names) && return false
    keep = Set{PkgId}()
    for dep_pkgid in keys(direct_deps)
        if dep_pkgid.name in pkg_names
            push!(keep, dep_pkgid)
            collect_all_deps(direct_deps, dep_pkgid, keep)
        end
    end
    for requested_pkgid in requested_pkgids
        if haskey(direct_deps, requested_pkgid)
            push!(keep, requested_pkgid)
            collect_all_deps(direct_deps, requested_pkgid, keep)
        end
    end
    triggered = PkgId[]
    ext_deps = [ext => collect_all_deps(direct_deps, ext) for ext in keys(ext_to_parent)]
    # an extension that another one depends on has fewer dependencies, and so goes first
    sort!(ext_deps, by = length ∘ last)
    for (ext, deps) in ext_deps
        if issubset(deps, keep)
            push!(keep, ext)
        elseif triggered_exts && any(in(keep), direct_deps[ext])
            push!(triggered, ext)
        end
    end
    # build an extension that a requested package triggers in another package only if that
    # package and the other triggers are precompiled, as then the package is likely in use
    if !isempty(triggered)
        outside = unique!(PkgId[dep for ext in triggered for dep in direct_deps[ext] if !(dep in keep)])
        precompiled = Dict(zip(outside, Base.isprecompiled(outside; ignore_loaded=true)))
        for ext in triggered
            if all(dep -> dep in keep || precompiled[dep], direct_deps[ext])
                push!(keep, ext)
                # these are precompiled already, so `force` leaves them alone
                added = setdiff!(collect_all_deps(direct_deps, ext), keep)
                union!(keep, added)
                union!(unforced, added)
            end
        end
    end
    filter!(d->in(first(d), keep), direct_deps)
    return isempty(direct_deps)
end

# What this session resolved for everything a worker precompiling `pkg` may load, so that
# the worker does not look any of it up again. The dependencies of `pkg` are done by now.
function preresolved_closure(s::PrecompileSession, packages::RequestedPackages, jobs::Dict{PkgConfig, PrecompileJob}, (pkg, config)::PkgConfig)
    load_path = Base.load_path()
    # the graph only says what the environment it was built from resolves
    resolved = !isempty(load_path) && abspath(load_path[1]) == packages.env_path
    nodes = PkgId[pkg]
    seen = Set{PkgId}(nodes)
    loadable = Vector{PkgId}[]
    extensions = Union{Nothing, Vector{Pair{String, Vector{PkgId}}}}[]
    unprecompilable = Bool[]
    i = 0
    while i < length(nodes)
        node = nodes[i += 1]
        for dep in get(Vector{PkgId}, packages.direct_deps, node)
            dep in seen && continue
            push!(seen, dep)
            push!(nodes, dep)
        end
        push!(loadable, resolved ? get(Vector{PkgId}, packages.loadable, node) : PkgId[])
        push!(extensions, resolved ? get(packages.extensions, node, nothing) : nothing)
        job = get(jobs, (node, config), nothing)
        push!(unprecompilable, job !== nothing && job.unprecompilable)
    end
    sourcespecs = Vector{Union{Nothing, Base.PkgLoadSpec}}(nothing, length(nodes))
    cachefiles = Vector{Union{Nothing, String}}(nothing, length(nodes))
    @lock s.cache_lock for (i, node) in enumerate(nodes)
        resolved && (sourcespecs[i] = get(packages.sourcespecs, node, nothing))
        freshpaths = get(packages.cachepath_cache, node, nothing)
        freshpaths === nothing || isempty(freshpaths) || (cachefiles[i] = first(freshpaths))
    end
    for (i, path) in enumerate(cachefiles)
        path === nothing || checked_now!(s, path) || (cachefiles[i] = nothing)
    end
    return Base.PreresolvedPkg[
        Base.PreresolvedPkg(nodes[i], loadable[i], sourcespecs[i], cachefiles[i], UInt128(0), extensions[i], unprecompilable[i])
        for i in eachindex(nodes)]
end

# Workers and loading trust these paths without checks, so check a file the scan did not read.
function checked_now!(s::PrecompileSession, path::String)
    (@lock s.cache_lock path in s.unverified) || return true
    Base.checksums_valid_now(path) || return false
    @lock s.cache_lock delete!(s.unverified, path)
    return true
end

## Public API

"""
    precompilepkgs(pkgs; kwargs...)

Precompile packages and their dependencies, with support for parallel compilation,
progress tracking, and various compilation configurations.

`pkgs::Union{Vector{String}, Vector{PkgId}}`: Packages to precompile. When
empty (default), precompiles all project dependencies. When specified,
precompiles only the given packages and their dependencies (unless
`manifest=true`), along with the extensions they trigger in other packages
when those packages and the extensions' other triggers are already precompiled.

!!! note
    Errors will only throw when precompiling the top-level dependencies, given that
    not all manifest dependencies may be loaded by the top-level dependencies on the given system.
    This can be overridden to make errors in all dependencies throw by setting the kwarg `strict` to `true`

# Keyword Arguments
- `internal_call::Bool`: Indicates this is an automatic precompilation call
  from somewhere external (e.g. Pkg). Do not use this parameter.

- `strict::Bool`: Controls error reporting scope. When `false` (default), only reports
  errors for direct project dependencies. Only relevant when `manifest=true`.

- `warn_loaded::Bool`: When `true` (default), checks for and warns about packages that are
  precompiled but already loaded with a different version. Displays a warning that Julia
  needs to be restarted to use the newly precompiled versions.

- `timing::Bool`: When `true` (not default), displays timing information for
  each package compilation, but only if compilation might have succeeded.
  Disables fancy progress bar output (timing is shown in simple text mode).

- `verbose::Bool`: When `true` (not default), enables verbose timing mode: implies
  `timing=true` and appends a per-package breakdown to each completion line with
  these columns:
    * `total`   — total wall-clock time for the worker subprocess.
    * `include` — time spent in `Base.include` of the package source.
    * `(deps)`  — subset of `include`: time spent loading already-precompiled
                  dependencies from disk (via `require`).
    * `(comp)`  — subset of `include`: cumulative compile time (type inference
                  and code generation) reported by `cumulative_compile_time_ns`.
    * `methods` — number of newly-inferred methods cached for this package.
    * `img-gen` — `total - include`: post-include work (native-code generation,
                  serialization, writing the `.ji` and pkgimage to disk).
    * `cache`   — combined on-disk size of the `.ji` cache and any pkgimage.
    * `~pk-rss` — approximate peak resident set size of the worker subprocess.
                  The leading `~` indicates the value is sampled (every ~0.5 s)
                  rather than observed continuously, so transient peaks between
                  samples may be missed. Linux/macOS only, `-` elsewhere.
  Values under 5 ms and zero counts are dimmed for readability.

- `_from_loading::Bool`: Internal flag indicating the call originated from the
  package loading system. When `true` (not default): returns early instead of
  throwing when packages are not found; suppresses progress messages when not
  in an interactive session; allows packages outside the current environment to
  be added as serial precompilation jobs; and looks packages up in the environment
  that `require` uses at that moment, rather than in the active one.

- `_reasons::Dict{Symbol,Int}`: Internal, with `_from_loading`: why the loader rejected
  the requested packages' caches (see `Base.list_reasons`). The reasons a user can act
  on are explained at the start of the session.

- `configs::Union{Config,Vector{Config}}`: Compilation configurations to use. Each Config
  is a `Pair{Cmd, Base.CacheFlags}` specifying command flags and cache flags. When
  multiple configs are provided, each package is precompiled for each configuration.

- `io::IO`: Output stream for progress messages, warnings, and errors. Can be
  redirected (e.g., to `devnull` when called from loading in non-interactive mode).

- `fancyprint::Bool`: Controls output format. When `true`, displays an animated progress
  bar with spinners. When `false`, instead enables `timing` mode. Automatically
  disabled when `timing=true` or when called from loading in non-interactive mode.

- `manifest::Bool`: Controls the scope of packages to precompile. When `false` (default),
  precompiles only packages specified in `pkgs` and their dependencies. When `true`,
  precompiles all packages in the manifest (workspace mode), typically used by Pkg for
  workspace precompile requests.

- `ignore_loaded::Bool`: Controls whether already-loaded packages affect cache
  freshness checks. When `false` (not default), loaded package versions are considered when
  determining if cache files are fresh.

- `detachable::Bool`: When `true` (not default), allows detaching from the
  precompilation monitor with the `d` key, letting precompilation continue in
  the background. The monitor can be reattached later via
  [`Base.Precompilation.monitor_background_precompile`](@ref). Pkg.jl passes
  `detachable=true` in interactive sessions.

- `skip_dependents::Bool`: When `true` (default), packages that depend on a package
  which failed to precompile are not attempted, since loading the failed dependency
  would fail again. Set to `false` to attempt them anyway, for example when a package
  only loads that dependency on some platforms. Extensions always load their parent
  and triggers, so they are never attempted when one of those failed, regardless of
  this setting.

- `force::Bool`: When `true` (not default), recompiles packages whose cache files are
  already fresh. Standard libraries are left alone.

# Keyboard Controls

When running interactively in a TTY, the following keys are available during
precompilation:

  - **`c`** — Cancel precompilation. Prompts for Enter to confirm; ignored after
    5 seconds or if any other key is pressed.
  - **`d`/`q`/`]`** — Detach (only when `detachable=true`). Returns to the REPL while
    precompilation continues in the background.
  - **`i`** — Info. Sends a profiling signal (SIGINFO on macOS/BSD, SIGUSR1 on
    Linux) to subprocesses, triggering a profile peek without interrupting
    compilation. Prompts for Enter to confirm; ignored after 5 seconds or if any
    other key is pressed.
  - **`v`** — Toggle verbose mode. Shows elapsed time and worker PID for each actively
    compiling package, plus CPU% and memory (RSS) on Linux and macOS.
  - **`?`/`h`** — Show keyboard shortcut help.
  - **Ctrl-C** — Interrupt. Sends SIGINT to subprocesses and displays their output.

# Return
- `Vector{String}`: Paths to cache files for the requested packages.
- `Nothing`: there are no packages to precompile outside of the system image, or the call was
  detached or interrupted. With `_from_loading`, also if another request was already precompiling
  the package. The caller then searches the caches again, and compiles the package itself if it
  finds no usable file.

# Notes
- Packages in circular dependency cycles are skipped with a warning.
- Packages with `__precompile__(false)` are skipped if they are from loading to
  avoid repeated work on every session.
- Parallel compilation is controlled by `JULIA_NUM_PRECOMPILE_TASKS` environment variable
  (defaults to EFFECTIVE_CPU_THREADS + 1, capped at 16, halved on Windows). The total CPU-thread
  budget shared across those workers (worker baselines plus native-image codegen threads)
  is controlled by `JULIA_PRECOMPILE_THREADS` (defaults to EFFECTIVE_CPU_THREADS + 1).
- Extensions are precompiled when all their triggers are available in the environment.
"""
function precompilepkgs(pkgs::Union{Vector{String}, Vector{PkgId}}=String[];
                        internal_call::Bool=false,
                        strict::Bool = false,
                        warn_loaded::Bool = true,
                        timing::Bool = false,
                        verbose::Bool = false,
                        _from_loading::Bool=false,
                        _reasons::Dict{Symbol,Int}=Dict{Symbol,Int}(),
                        configs::Union{Config,Vector{Config}}=(``=>Base.CacheFlags()),
                        io::IO=stderr,
                        # asking for timing disables fancy mode, as timing is shown in non-fancy mode;
                        # verbose implies timing (see below), so also disables fancy mode
                        fancyprint::Bool = can_fancyprint(io) && !timing && !verbose,
                        manifest::Bool=false,
                        ignore_loaded::Bool=true,
                        detachable::Bool=false,
                        skip_dependents::Bool=true,
                        force::Bool=false,
                        # undocumented: `force` for stdlibs too. Warning: their new cache files land in
                        # the user depot rather than the one julia ships them in, and shadow those from then on
                        force_stdlibs::Bool=false)
    # verbose timing mode requires timing to be enabled (per-package breakdown
    # is only shown alongside timing lines in non-fancy mode)
    verbose && (timing = true)
    force_stdlibs && (force = true)
    @debug "precompilepkgs called with" pkgs internal_call strict warn_loaded timing verbose _from_loading configs fancyprint manifest ignore_loaded detachable skip_dependents force force_stdlibs
    # monomorphize this to avoid latency problems
    _precompilepkgs(pkgs, internal_call, strict, warn_loaded, timing, verbose, _from_loading, _reasons,
                   configs isa Vector{Config} ? configs : [configs],
                   unstable_iocontext(io), fancyprint, manifest, ignore_loaded, detachable,
                   skip_dependents, force, force_stdlibs)
end

"""
    precompile_for_loading(into::Module, names::Vector{Symbol})

Look-ahead for a `using`/`import` statement that is about to load the packages
`names` into `into`. Precompiles in one parallel session every package of the
statement that is not loaded yet and has no usable cache, together with the
extensions that become loadable once they all are (including extensions whose
other triggers are already loaded). Each subsequent `require` then finds a fresh
cache instead of starting its own session per package, and extensions do not
trail as extra sessions after their triggers load.

Any failure is left for `require` to report: this only does work `require`
would otherwise do itself, one package at a time.
"""
function precompile_for_loading(into::Module, names::Vector{Symbol})
    Base.JLOptions().use_compiled_modules == 1 || return
    Base.generating_output() && return
    Base.disable_parallel_precompile && return
    try
        _precompile_for_loading(into, names)
    catch err
        err isa Union{InterruptException, Base.CancellationRequest} && rethrow()
        @debug "Look-ahead precompilation failed, leaving it to `require`" exception=(err, catch_backtrace())
    end
    return
end

function _precompile_for_loading(into::Module, names::Vector{Symbol})
    pkgs = PkgId[]
    for name in names
        pkg = Base.identify_package(into, String(name))
        pkg === nothing && continue
        Base.root_module_exists(pkg) && continue
        pkg in pkgs || push!(pkgs, pkg)
    end
    isempty(pkgs) && return

    # Extensions the statement makes loadable: the parent is reachable from what is
    # being loaded or already loaded, at least one trigger is being loaded, and every
    # trigger is reachable, already loaded, or in the sysimage.
    env = ExplicitEnv()
    reachable = Set{UUID}()
    for pkg in pkgs
        pkg.uuid === nothing && continue
        _collect_reachable!(reachable, env.deps, pkg.uuid)
    end
    loaded = @lock Base.require_lock Set{UUID}(pkg.uuid::UUID for pkg in keys(Base.loaded_modules) if pkg.uuid !== nothing)
    available(uuid::UUID) = uuid in reachable || uuid in loaded ||
        (haskey(env.names, uuid) && Base.in_sysimage(PkgId(uuid, env.names[uuid])))
    ext_parents = Dict{PkgId, PkgId}()
    for uuid in Iterators.flatten((reachable, loaded))
        for (ext_name, trigger_uuids) in get(Dict{String, Vector{UUID}}, env.extensions, uuid)
            all(available, trigger_uuids) || continue
            (uuid in reachable || any(in(reachable), trigger_uuids)) || continue
            ext = PkgId(Base.uuid5(uuid, ext_name), ext_name)
            (Base.root_module_exists(ext) || haskey(ext_parents, ext)) && continue
            push!(pkgs, ext)
            ext_parents[ext] = PkgId(uuid, env.names[uuid])
        end
    end
    # a single package gets no benefit over the session `require` starts itself
    length(pkgs) > 1 || return

    stale = PkgId[]
    reasons = Dict{Symbol,Int}()
    stale_cache = Dict{Base.StaleCacheKey,Bool}()
    cachepath_cache = Dict{PkgId, Vector{String}}()
    @lock Base.require_lock begin
        # one loading cache for all packages, so that each one is only located once
        set_cache = Base.LOADING_CACHE[] === nothing
        set_cache && (Base.LOADING_CACHE[] = Base.LoadingCache())
        try
            for pkg in pkgs
                fresh = try
                    Base.compilecache_freshest_path(pkg; ignore_loaded=false, stale_cache, cachepath_cache,
                                                    remember_cachepaths=true, verify_checksums=false, reasons) !== nothing
                catch
                    true # e.g. no source located: leave it to `require` to report
                end
                fresh || push!(stale, pkg)
            end
        finally
            set_cache && (Base.LOADING_CACHE[] = nothing)
        end
    end
    isempty(stale) && return

    # the driver explains the actionable reasons to the user; this is the full record
    label(pkg) = haskey(ext_parents, pkg) ? Base.pkg_log_name(pkg, ext_parents[pkg]) : Base.pkg_log_name(pkg)
    @debug "Precompiling $(join((label(pkg) for pkg in stale), ", "))$(Base.list_reasons(reasons; full=true))"
    # `@invokelatest` for the same reason as in `Base.__require_prelocked`, see #60223
    @invokelatest precompilepkgs(pkgs; _from_loading=true, ignore_loaded=false,
                                 _reasons=reasons)
    return
end

## Background lifecycle

function is_precompiling_in_background()
    @lock BG (BG.task !== nothing && !istaskdone(BG.task))
end

# Check if `pkg` is currently being precompiled by a background task.
# This should be called while holding require_lock to avoid races.
# Returns true if the package is pending.
function is_package_pending(pkg::PkgId)
    @lock BG begin
        BG.task === nothing && return false
        istaskdone(BG.task) && return false
        return get(BG.pending_pkgids, pkg, 0) > 0
    end
end

# Monitor the precompile progress for `pkg` until that package finishes.
# This should be called after unlocking require_lock.
function wait_for_pending_package(pkg::PkgId)
    is_package_pending(pkg) || return false
    # `invokelatest`, so that new methods of what the monitor calls on `stderr` and `stdin`
    # do not invalidate `require`, which reaches this
    invokelatest(_wait_for_pending_package, pkg)
    return true
end

function _wait_for_pending_package(pkg::PkgId)
    printpkgstyle(stderr, :Info, "$(pkg.name) is currently being precompiled in the background. Waiting for it to finish...", color = Base.info_color())
    monitor_background_precompile(stderr, false, pkg)
    return nothing
end

# Broadcast a signal to all active precompilation subprocesses.
function broadcast_signal(sig::Int32)
    @lock BG begin
        for ch in BG.signal_channels
            try; isopen(ch) && put!(ch, sig); catch e; e isa InvalidStateException || rethrow(); end
        end
    end
end
broadcast_signal(sig::Integer) = broadcast_signal(Int32(sig))

# Record that `pkg` will not be precompiled by this session (e.g. missing source),
# so watchers waiting for it are released promptly.
function mark_completed_pkgid!(pkg::PkgId)
    @lock BG @lock BG.pkg_done begin
        push!(BG.completed_pkgids, pkg)
        notify(BG.pkg_done)
    end
    return nothing
end

function stop_background_precompile(; graceful::Bool = true)
    @lock BG begin
        if BG.task !== nothing && !istaskdone(BG.task)
            if graceful
                BG.interrupt_requested = true
            else
                BG.cancel_requested = true
                broadcast_signal(Base.SIGKILL) # re-entrant: broadcast_signal also @lock's BG
            end
            try; close(BG.work_channel); catch; end
            return true
        end
        return false
    end
end

# The running workers, which this hook kills. Guarded by the lock of `BG`.
const worker_processes = Base.Process[]
const register_atexit_hook = Base.OncePerProcess{Nothing}() do
    # Run this after the other hooks, unlike a hook of `atexit`: once the cancelled run has ended, the main
    # task goes on, and while another hook waits, it could exit first, with its own status.
    @lock Base._atexit_hooks_lock push!(Base.atexit_hooks, () -> begin
        # Don't wait for the run: a signal runs this on top of the current task of thread 0, and the run may
        # wait for that task.
        if stop_background_precompile(; graceful=false)
            # The tasks that forward this signal to the workers may not get to run any more, and neither may
            # the one that draws the progress display and then shows the cursor again.
            kill((@lock BG copy(worker_processes)), Base.SIGKILL)
            can_fancyprint(stderr) && Core.print(Core.stderr, ansi_enablecursor)
        end
    end)
    nothing
end

const _confirm_messages = Dict{Symbol, String}(
    :cancel => "cancel precompilation",
    :info   => "send profiling signal",
)

function keyboard_tip(s::BackgroundPrecompileState)
    s.monitoring || return "", :default
    s.key_listening || return "", :default
    if s.confirming !== :none
        remaining = max(0, ceil(Int, s.confirm_deadline - time()))
        msg = get(_confirm_messages, s.confirming, string(s.confirming))
        return "Press Enter to $(msg) (ignoring in $(remaining)s)", Base.info_color()
    end
    if s.detachable
        return "Press `?` for help, `c` to cancel, `d` to detach.", :default
    else
        return "Press `?` for help, `c` to cancel.", :default
    end
end

function monitor_background_precompile(io::IO = stderr, detachable::Bool = true, wait_for_pkg::Union{Nothing, PkgId} = nothing;
                                       key_controls::Union{Bool, Nothing} = nothing, run::Union{Task, Nothing} = nothing)
    _monitor_background_precompile(unstable_iocontext(io), detachable, wait_for_pkg; key_controls, run)
end

function _monitor_background_precompile(io::IOContext{IO}, detachable::Bool, wait_for_pkg::Union{Nothing, PkgId};
                                        key_controls::Union{Bool, Nothing}, run::Union{Task, Nothing})
    # By default only enable key controls when this task is the foreground task (see #61563, #61698).
    # Falls back to roottask when no foreground task is registered (e.g. non-REPL interactive scripts).
    foreground = current_task() === something(Base.foreground_task(), Base.roottask)
    key_controls = @something key_controls foreground
    local completed_at::Union{Nothing, Float64}
    local task

    @lock BG begin
        completed_at = BG.completed_at
        # The run to monitor. It is over when `BG.task` is no longer this task. `BG.completed_at`
        # doesn't tell, since the next run can start, and reset it, before anyone here looks at it.
        task = BG.task
        # The `run` that the caller waits for, or the one that was compiling the package, can be over
        # already, and another one can have started, for example while the caller printed a message.
        over = run !== nothing ? task !== run : wait_for_pkg !== nothing && !is_package_pending(wait_for_pkg)
        over && return
    end

    if task === nothing || istaskdone(task)
        if completed_at !== nothing
            elapsed = time() - completed_at
            time_str = if elapsed < 60
                "$(round(Int, elapsed)) seconds ago"
            elseif elapsed < 3600
                "$(round(Int, elapsed / 60)) minutes ago"
            elseif elapsed < 86400
                "$(round(Int, elapsed / 3600)) hours ago"
            else
                "$(round(Int, elapsed / 86400)) days ago"
            end
            printpkgstyle(io, :Info, "Background precompilation completed $time_str", color = Base.info_color())
            result = @lock BG BG.result
            if result !== nothing && !isempty(result)
                println(io, "  ", result)
            end
        else
            printpkgstyle(io, :Info, "No background precompilation is running or has been run in this session", color = Base.info_color())
        end
        return
    end

    key_controls &= stdin isa Base.TTY
    # Enable output from do_precompile
    @lock BG begin
        BG.monitoring = true
        BG.key_controls = key_controls
    end
    # cursor and clearing codes only mean something to a terminal showing the progress display
    clear = can_fancyprint(io) ? ansi_cleartoend : ""
    restore = isempty(clear) ? "" : ansi_enablecursor * clear

    exit_requested = Ref(false)
    cancel_requested = Ref(false)
    interrupt_requested = Ref(false)

    # Start a task to listen for keypresses. Skipped if another reader already holds
    # raw mode on stdin (e.g. runtests.jl's stdin_monitor).
    key_task = if key_controls
        Threads.@spawn :samepool try
            trylock(stdin.raw_lock) || return
            @lock BG begin
                BG.detachable = detachable
                BG.confirming = :none
                BG.key_listening = true
            end
            buffered_input = UInt8[]
            try
                term = Base.Terminals.TTYTerminal(get(ENV, "TERM", "dumb"), stdin, stdout, stderr)
                Base.Terminals.raw!(term, true)
                # Drain any pre-existing input (e.g. pasted or pre-typed text)
                # before entering the key listener. This avoids accidentally
                # triggering menu actions from stale input (see #61520).
                # The drained bytes are replayed into stdin on exit.
                # We must start_reading + yield first so libuv delivers any
                # bytes sitting in the kernel tty buffer into stdin.buffer.
                Base.start_reading(stdin)
                yield()
                while bytesavailable(stdin) > 0
                    push!(buffered_input, read(stdin, UInt8))
                end
                try
                    while true
                        completed = @lock BG (BG.task !== task)
                        if completed || exit_requested[] || cancel_requested[] || interrupt_requested[]
                            break
                        end
                        Base.wait_readnb(stdin, 1)
                        completed = @lock BG (BG.task !== task)
                        if completed || exit_requested[] || cancel_requested[] || interrupt_requested[]
                            break
                        end
                        bytesavailable(stdin) > 0 || continue
                        c = read(stdin, Char)
                        # If waiting for confirmation, Enter confirms, anything else aborts
                        confirmed_action = @lock BG begin
                            prev = BG.confirming
                            BG.confirming = :none
                            (prev !== :none && c in ('\r', '\n')) ? prev : :none
                        end
                        if confirmed_action == :cancel
                            cancel_requested[] = true
                            @lock BG BG.cancel_requested = true
                            broadcast_signal(Base.SIGKILL)
                            break
                        elseif confirmed_action == :info
                            @lock BG BG.info_requested = true
                            broadcast_signal(Sys.isapple() ? Base.SIGINFO : Base.SIGUSR1)
                            continue
                        end
                        if c in ('c', 'C')
                            @lock BG begin
                                BG.confirming = :cancel
                                BG.confirm_deadline = time() + 5.0
                            end
                        elseif detachable && c in ('d', 'D', 'q', 'Q', ']')
                            exit_requested[] = true
                            break
                        elseif c == '\x03'  # Ctrl-C
                            interrupt_requested[] = true
                            println(io)  # newline after keypress
                            @lock BG BG.interrupt_requested = true
                            broadcast_signal(Base.SIGINT)
                            break
                        elseif c in ('i', 'I')
                            @lock BG begin
                                BG.confirming = :info
                                BG.confirm_deadline = time() + 5.0
                            end
                        elseif c in ('v', 'V')
                            @lock BG BG.verbose = !BG.verbose
                        elseif c in ('?', 'h', 'H')
                            @lock io begin
                                println(io, "  Keyboard shortcuts:", ansi_cleartoendofline)
                                println(io, "    c       Cancel precompilation via killing subprocesses (press Enter to confirm)", ansi_cleartoendofline)
                                if detachable
                                    println(io, "    d/q/]   Detach (precompilation continues in background)", ansi_cleartoendofline)
                                end
                                println(io, "    i       Send profiling signal to subprocesses (press Enter to confirm)", ansi_cleartoendofline)
                                fields = Sys.iswindows() ? "elapsed time and PID" : "elapsed time, PID, CPU% and memory"
                                println(io, "    v       Toggle verbose mode (show $(fields) for each worker)", ansi_cleartoendofline)
                                println(io, "    Ctrl-C  Interrupt (sends SIGINT, shows output)", ansi_cleartoendofline)
                                println(io, "    ?/h     Show this help", ansi_cleartoendofline)
                            end
                        end
                    end
                finally
                    Base.Terminals.raw!(term, false)
                end
            catch err
                err isa EOFError && return
                exit_requested[] = true
                rethrow()
            finally
                # Replay any buffered input back into stdin so the REPL
                # (or whatever reads stdin next) sees it as typed text.
                if !isempty(buffered_input)
                    lock(stdin.cond)
                    try
                        write(stdin.buffer, buffered_input)
                        notify(stdin.cond)
                    finally
                        unlock(stdin.cond)
                    end
                end
                Base.reseteof(stdin)
                @lock BG begin
                    BG.confirming = :none
                    BG.key_listening = false
                end
                unlock(stdin.raw_lock)
            end
        finally
            @lock BG.task_done notify(BG.task_done)
        end
    else
        nothing
    end

    # Wake up key_task by signaling EOF on stdin so wait_readnb returns
    wake_key_task = () -> begin
        if key_task !== nothing && !istaskdone(key_task)
            lock(stdin.cond)
            try
                stdin.status = Base.StatusEOF
                notify(stdin.cond)
            finally
                unlock(stdin.cond)
            end
        end
    end

    # If waiting for a specific package, spawn a watcher that exits when it's done
    if wait_for_pkg !== nothing
        Threads.@spawn :samepool begin
            @lock BG.pkg_done begin
                # Wait for the package to appear in pending_pkgids (it may not be
                # registered yet if the request was just injected via work_channel
                # and drain_work_channel! hasn't processed it).
                # Also check completed_pkgids in case the package was added and
                # removed before we started watching.
                while get(BG.pending_pkgids, wait_for_pkg, 0) == 0 && wait_for_pkg ∉ BG.completed_pkgids && BG.task === task
                    wait(BG.pkg_done)
                end
                # Now wait for it to finish
                while get(BG.pending_pkgids, wait_for_pkg, 0) > 0
                    wait(BG.pkg_done)
                end
            end
            exit_requested[] = true
            @lock BG.task_done notify(BG.task_done)
        end
    else
        nothing
    end

    counted = false
    return try
        if foreground
            @lock BG BG.foreground_monitors += 1
            counted = true
        end
        # Wait for task completion or user action
        @lock BG.task_done begin
            while !exit_requested[] && !cancel_requested[] && !interrupt_requested[]
                BG.task !== task && break
                wait(BG.task_done)
            end
        end

        # If user requested cancel, stop the background task
        if cancel_requested[]
            key_task !== nothing && wait(key_task)
            print(io, restore)
            printpkgstyle(io, :Info, "Canceling precompilation...$(clear)", color = Base.info_color())
            # Wait for the task to emit its final report before clearing
            # `BG.monitoring`, which gates that report's output.
            wait(task; throw=false)
            @lock BG BG.monitoring = false
            return
        end

        # If user requested interrupt, wait for background task to finish cleanly
        if interrupt_requested[]
            key_task !== nothing && wait(key_task)
            # Escalate to SIGKILL if background task doesn't finish promptly
            escalation = Timer(5) do _
                broadcast_signal(Base.SIGKILL)
            end
            wait(task; throw=false)
            close(escalation)
            return
        end

        # If we were waiting for a specific package and it finished, clean up silently
        if exit_requested[] && wait_for_pkg !== nothing
            # keep showing the run to a foreground task still waiting on it, but not over the
            # prompt this request returns to
            others = stop_monitoring_unless_waited_on(counted)
            if key_task !== nothing
                wake_key_task()
                wait(key_task)
            end
            others || print(io, restore)
            return
        end

        # If user requested exit, clean up and return
        if exit_requested[]
            @lock BG BG.monitoring = false
            key_task !== nothing && wait(key_task)
            print(io, restore)
            n_pending = @lock BG length(BG.pending_pkgids)
            progress = n_pending > 0 ? " ($n_pending packages remaining)." : "."
            printpkgstyle(io, :Precompiling, "detached$(progress) Precompilation will continue in the background. Monitor with `precompile --monitor`.$(clear)", color = Base.info_color())
            return
        end

        # Normal completion - signal key_task to exit and wait
        if key_task !== nothing
            wake_key_task()
            wait(key_task)
        end

        wait(task; throw=false)
    catch
        # Clean up on error
        stop_monitoring_unless_waited_on(counted)
        if key_task !== nothing
            exit_requested[] = true
            wake_key_task()
            try; wait(key_task); catch; end
        end
        rethrow()
    finally
        counted && @lock BG BG.foreground_monitors -= 1
    end
end

# Turn output off, unless a foreground task other than this monitor's is still waiting on
# the run. Checked and written under one lock, so a foreground request merging in meanwhile
# cannot be left with output off. Returns whether output stays on.
function stop_monitoring_unless_waited_on(counted::Bool)
    @lock BG begin
        others = BG.foreground_monitors > (counted ? 1 : 0)
        others || (BG.monitoring = false)
        others
    end
end

# Returns the task of the new run. The task returns the result of the run, and the exception that the
# call which started the run has to throw, or `nothing`.
function launch_background_precompile(pkgs::Union{Vector{String}, Vector{PkgId}},
                                       loading_cache::Base.LoadingCache,
                                       internal_call::Bool,
                                       strict::Bool,
                                       warn_loaded::Bool,
                                       timing::Bool,
                                       verbose::Bool,
                                       _from_loading::Bool,
                                       _reasons::Dict{Symbol,Int},
                                       configs::Vector{Config},
                                       io::IOContext,
                                       fancyprint::Bool,
                                       manifest::Bool,
                                       ignore_loaded::Bool,
                                       detachable::Bool,
                                       skip_dependents::Bool,
                                       force::Bool,
                                       force_stdlibs::Bool)
    # Wait for the previous task to complete. It takes no more requests, but can still be
    # precompiling for those that were merged into it, so don't interrupt it.
    old_task = @lock BG BG.task
    if old_task !== nothing
        wait(old_task)
    end

    @lock BG begin
        BG.interrupt_requested = false
        BG.cancel_requested = false
        BG.info_requested = false
        BG.verbose = verbose
        empty!(BG.signal_channels)
        BG.monitoring = true
        BG.key_controls = false
        BG.completed_at = nothing
        BG.result = nothing
        empty!(BG.pending_pkgids)
        empty!(BG.completed_pkgids)
        BG.work_channel = Channel{PrecompileRequest}(Inf)
    end

    # Register an atexit hook (once) that cancels a run which is still going on when Julia exits.
    register_atexit_hook()

    # Launch new background precompilation
    return @lock BG begin
        wc = BG.work_channel
        BG.task = Threads.@spawn :samepool begin
            try
                # pass the ids through: an extension has no name resolvable from `Main`
                ret = in_environment(loading_cache) do
                    do_precompile(pkgs, loading_cache.active_project, internal_call, strict, warn_loaded, timing,
                                  _from_loading, _reasons, configs, io, fancyprint, manifest, ignore_loaded, detachable,
                                  skip_dependents, force, force_stdlibs, wc)
                end
                (ret, nothing)
            catch e
                @lock BG begin
                    if BG.interrupt_requested || BG.cancel_requested
                        # keep the summary of what was done, if the run got to report it
                        BG.result === nothing && (BG.result = "Background precompilation was interrupted")
                        # loading must stop rather than compile the package again serially
                        (nothing, _from_loading ? e : nothing)
                    else
                        BG.result = "Background precompilation failed: $(sprint(showerror, e))"
                        (nothing, e)
                    end
                end
            finally
                # This task can be cancelled with the one that launched it. A `lock` that has to wait
                # would then throw and skip the rest, but others may still wait for this run to end.
                Base.ScopedValues.@with Base.CANCEL_TOKEN => nothing begin
                    close(wc)
                    # Drain pending requests with error
                    while isready(wc)
                        req = try; take!(wc); catch; break; end
                        try; put!(req.result, InterruptException()); catch; end
                    end
                    @lock BG begin
                        BG.task = nothing
                        BG.interrupt_requested = false
                        BG.cancel_requested = false
                        BG.info_requested = false
                        foreach(close, BG.signal_channels)
                        empty!(BG.signal_channels)
                        @lock BG.pkg_done begin
                            empty!(BG.pending_pkgids)
                            notify(BG.pkg_done)
                        end
                        BG.monitoring = false
                        BG.completed_at = time()
                        @lock BG.task_done notify(BG.task_done)
                    end
                end
            end
        end
    end
end

function _collect_reachable!(pkg_uuids::Set{UUID}, deps::Dict{UUID, Vector{UUID}}, uuid::UUID)
    uuid in pkg_uuids && return
    push!(pkg_uuids, uuid)
    for dep_uuid in get(Vector{UUID}, deps, uuid)
        _collect_reachable!(pkg_uuids, deps, dep_uuid)
    end
end

function _precompilepkgs(pkgs::Union{Vector{String}, Vector{PkgId}},
                         internal_call::Bool,
                         strict::Bool,
                         warn_loaded::Bool,
                         timing::Bool,
                         verbose::Bool,
                         _from_loading::Bool,
                         _reasons::Dict{Symbol,Int},
                         configs::Vector{Config},
                         io::IOContext,
                         fancyprint′::Bool,
                         manifest::Bool,
                         ignore_loaded::Bool,
                         detachable::Bool,
                         skip_dependents::Bool,
                         force::Bool,
                         force_stdlibs::Bool)
    # Try to inject into a running background task, else launch a new one, under
    # launch_lock so concurrent callers cannot spawn competing background tasks.
    local req = nothing
    # A request from loading is for the environment in which `require` looks the package up: that of
    # the cache that it installed, or the active one if there is none. Other requests are for the
    # active one, also if a package makes them while it is loaded.
    loading_cache = @lock Base.require_lock _from_loading ? Base.LoadingCache() : Base.LoadingCache(nothing)
    live_display = false
    local run_task
    injected = @lock launch_lock begin
        did_inject = @lock BG begin
            if BG.task !== nothing && !istaskdone(BG.task) &&
                    isopen(BG.work_channel)
                req = PrecompileRequest(copy(pkgs), internal_call, strict, warn_loaded, timing, _from_loading, _reasons,
                                        configs, io, fancyprint′, manifest, ignore_loaded, detachable,
                                        skip_dependents, force, force_stdlibs, Channel{Any}(1), loading_cache)
                run_task = BG.task
                try
                    # Enable verbose before enqueueing, and only ever turn it on so a
                    # non-verbose merge doesn't disable an already-verbose run.
                    verbose && (BG.verbose = true)
                    # not cancellable: if this fails, the run is interrupted to start a new one
                    put!(BG.work_channel, req; cancel=nothing)
                    # verbose output prints lines rather than a live display
                    live_display = BG.monitoring && !BG.verbose
                    true
                catch
                    req = nothing
                    false
                end
            else
                false
            end
        end
        if !did_inject
            run_task = launch_background_precompile(pkgs, loading_cache, internal_call, strict, warn_loaded, timing, verbose, _from_loading, _reasons,
                                                    configs, io, fancyprint′, manifest, ignore_loaded, detachable,
                                                    skip_dependents, force, force_stdlibs)
        end
        did_inject
    end
    # a live progress display already shows the merged packages, and a line printed into it
    # from here would be overwritten
    if injected && !(can_fancyprint(io) && live_display)
        printpkgstyle(io, :Precompiling, "Merging precompilation request into existing run...", color = Base.info_color())
    end

    if req !== nothing
        # Injected into existing task — monitor until our package finishes, then read result
        wait_for_pkg = if _from_loading && length(pkgs) == 1
            pkgs[1] isa PkgId ? pkgs[1] : Base.identify_package(pkgs[1])
        else
            nothing
        end
        try
            monitor_background_precompile(io, detachable, wait_for_pkg; run=run_task)
            # The monitor can return before the result is there, for example if the run has already
            # completed the package for another request. The run puts the result when the jobs of this
            # request are done.
            _from_loading && wait(req.result)
        finally
            # tells the run that nobody takes a later result, because this call was detached or interrupted
            close(req.result)
        end
        # If the result is ready, use it; if detached, return nothing
        if isready(req.result)
            result = take!(req.result)
            result isa Exception && throw(result)
            return result
        end
        return nothing
    end

    # Launched new task — wait for full completion
    monitor_background_precompile(io, detachable; run=run_task)

    (@lock BG BG.task === run_task) && return nothing # detached
    ret, ex = fetch(run_task)
    ex === nothing || throw(ex)
    return ret
end

## Session implementation

# Mach timebase info for converting Mach absolute time → nanoseconds on macOS.
# Queried once per process at runtime (not at sysimage build time).
@static if Sys.isapple()
    const _mach_timebase = Base.OncePerProcess{Tuple{UInt64,UInt64}}() do
        buf = zeros(UInt32, 2)
        ccall(:mach_timebase_info, Cvoid, (Ptr{UInt32},), buf)
        (UInt64(buf[1]), UInt64(buf[2]))
    end
end

# Read cumulative CPU time (user+system) in nanoseconds and RSS in bytes for a process.
# Returns (cpu_ns=0, rss_bytes=0) if the process no longer exists or on unsupported platforms.
function process_stats(pid::Int32)
    @static if Sys.islinux()
        try
            stat = read("/proc/$(pid)/stat", String)
            # Field 2 (comm) is in parens and may contain spaces; skip past it
            i = findlast(')', stat)
            i === nothing && return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
            fields = split(@view(stat[nextind(stat, i):end]))
            # fields[1] = state (field 3), so utime=field 14 is at index 12,
            # stime=field 15 at index 13, rss=field 24 at index 22
            length(fields) >= 22 || return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
            utime = parse(UInt64, fields[12])
            stime = parse(UInt64, fields[13])
            rss_pages = parse(UInt64, fields[22])
            # CLK_TCK is almost always 100 on Linux; 1 tick = 10ms = 10_000_000 ns
            cpu_ns = (utime + stime) * UInt64(10_000_000)
            rss_bytes = rss_pages * UInt64(ccall(:getpagesize, Cint, ()))
            return (; cpu_ns, rss_bytes)
        catch
            return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
        end
    elseif Sys.isapple()
        try
            buf = Vector{UInt8}(undef, 96)  # sizeof(struct proc_taskinfo)
            ret = ccall((:proc_pidinfo, "libproc"), Cint,
                        (Cint, Cint, UInt64, Ptr{UInt8}, Cint),
                        pid, Cint(4), UInt64(0), buf, Cint(96))
            ret <= 0 && return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
            # pti_resident_size at offset 8 (bytes)
            rss_bytes = GC.@preserve buf unsafe_load(Ptr{UInt64}(pointer(buf) + 8))
            # pti_total_user at offset 16, pti_total_system at offset 24 (Mach absolute time)
            user = GC.@preserve buf unsafe_load(Ptr{UInt64}(pointer(buf) + 16))
            sys  = GC.@preserve buf unsafe_load(Ptr{UInt64}(pointer(buf) + 24))
            # Convert Mach absolute time to nanoseconds via mach_timebase_info
            numer, denom = _mach_timebase()
            cpu_ns = div((user + sys) * numer, denom)
            return (; cpu_ns, rss_bytes)
        catch
            return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
        end
    else
        return (cpu_ns=UInt64(0), rss_bytes=UInt64(0))
    end
end

# Compute CPU% and RSS for all active PIDs since last poll.
# Mutates cpu_pcts and rss in place.
function poll_process_stats!(cpu_pcts::Dict{Int32, Float64}, rss::Dict{Int32, UInt64},
                             prev_cpu_times::Dict{Int32, UInt64}, jobs, dt::Float64)
    empty!(cpu_pcts)
    empty!(rss)
    @static if !(Sys.islinux() || Sys.isapple())
        return
    end
    for (_, job) in jobs
        has_pid(job) || continue
        pid = job.pid
        haskey(cpu_pcts, pid) && continue
        stats = process_stats(pid)
        stats.cpu_ns == 0 && continue
        prev = get(prev_cpu_times, pid, stats.cpu_ns)
        delta = stats.cpu_ns >= prev ? stats.cpu_ns - prev : UInt64(0)
        prev_cpu_times[pid] = stats.cpu_ns
        pct = dt > 0 ? (delta / 1.0e9) / dt * 100.0 : 0.0
        cpu_pcts[pid] = min(pct, 999.9)
        if stats.rss_bytes > 0
            rss[pid] = stats.rss_bytes
            stats.rss_bytes > job.peak_rss_bytes && (job.peak_rss_bytes = stats.rss_bytes)
        end
    end
    pids_set = Set(job.pid for (_, job) in jobs if has_pid(job))
    for pid in keys(prev_cpu_times)
        pid in pids_set || delete!(prev_cpu_times, pid)
    end
    return
end

# Lightweight peak-RSS-only sampler used in non-fancy verbose timing mode,
# where the live progress UI (which would otherwise drive `poll_process_stats!`)
# is not running but the per-package verbose timing column still wants peak RSS.
function sample_peak_rss!(jobs)
    @static if !(Sys.islinux() || Sys.isapple())
        return
    end
    seen = Set{Int32}()
    for (_, job) in jobs
        has_pid(job) || continue
        pid = job.pid
        pid in seen && continue
        push!(seen, pid)
        stats = process_stats(pid)
        if stats.rss_bytes > job.peak_rss_bytes
            job.peak_rss_bytes = stats.rss_bytes
        end
    end
    return
end

function should_stop(s::PrecompileSession)
    ir, cr = @lock BG begin
        BG.interrupt_requested, BG.cancel_requested
    end
    if ir || cr
        @lock s.print_lock begin
            s.interrupted = s.interrupted || ir
            s.canceled = s.canceled || cr
            if !s.interrupted_or_done
                s.interrupted_or_done = true
                foreach(((_, job),) -> notify(job.done), s.all_jobs)
                notify(s.first_started)
            end
        end
        return true
    end
    return s.interrupted_or_done
end

function make_signal_channel()
    ch = Channel{Int32}(32)
    @lock BG push!(BG.signal_channels, ch)
    return ch
end

function describe_pkg(s::PrecompileSession, pkg::PkgId, is_project_dep::Bool, is_serial_dep::Bool, flags::Cmd, cacheflags::Base.CacheFlags)
    name = full_name(s.ext_to_parent, pkg)
    name = is_project_dep ? name : color_string(name, :light_black, s.hascolor)
    if is_serial_dep
        name *= color_string(" (serial)", :light_black, s.hascolor)
    end
    if length(s.configs) > 1 && !isempty(flags)
        config_str = join(flags, " ")
        name *= color_string(" `$config_str`", :light_black, s.hascolor)
    end
    if length(s.configs) > 1
        config_str = join(Base.translate_cache_flags(cacheflags, Base.DefaultCacheFlags), " ")
        name *= color_string(" $config_str", :light_black, s.hascolor)
    end
    return name
end

# Up to five names, then how many more, as in "A, B, C, D, E, and 3 more".
function format_names_list(names::Vector{String}; max_names::Int=5)
    if length(names) > max_names
        return string(join(first(names, max_names), ", "), ", and ", length(names) - max_names, " more")
    end
    return join(names, ", ", " and ")
end

function print_header(s::PrecompileSession)
    printpkgstyle(s.logio, :Precompiling, s.target)
    s.header_printed = true
    explain_reasons!(s)
    BG.verbose && println(s.logio, format_verbose_timing_header())
end

# Explain, under the header, the reasons for precompiling during loading that a user
# can act on: a dependency loaded at another version, and compilation options that
# differ from the caches'. Printed while the session runs, so it can still be canceled,
# and again for requests merged in later, without repeating what was already said.
# Everything else is only in the loader's debug log.
function explain_reasons!(s::PrecompileSession, reasons::Dict{Symbol,Int}=s.reasons)
    s._from_loading || return
    pkgs = setdiff(s.requested_pkgids, s.explained_pkgids)
    union!(s.explained_pkgids, pkgs)
    conflicts = setdiff(loaded_version_conflicts(s, pkgs), s.explained_conflicts)
    if !isempty(conflicts)
        println(s.logio, loaded_conflicts_message(conflicts, s.hascolor; ongoing=true, cancelable=BG.key_controls))
        append!(s.explained_conflicts, conflicts)
    end
    for (dependents, deps, envdir) in stacked_version_conflicts(s, pkgs)
        println(s.logio, stacked_conflicts_message(dependents, deps, envdir, s.hascolor))
    end
    if !s.flags_explained && only_flags_mismatch(reasons)
        s.flags_explained = true
        println(s.logio, "  The existing caches were built with ",
            color_string("different compilation options", Base.warn_color(), s.hascolor),
            " (such as `--check-bounds` or `-O`), so packages are being precompiled for this session's options.")
    end
end

# Whether `pkg` is loaded at a different version than the active environment gives it.
function loaded_version_differs(pkg::PkgId)
    m = @lock Base.require_lock get(Base.loaded_modules, pkg, nothing)
    m === nothing && return false
    path = Base.locate_package(pkg)
    path === nothing && return false
    loaded_version = Base.pkgversion(m)
    env_version = Base.get_pkgversion_from_path(dirname(dirname(path)))
    return loaded_version !== nothing && env_version !== nothing && loaded_version != env_version
end

# The loaded dependencies of the requested packages whose version differs from the
# environment's. The loader's cache rejections cannot show this: an old cache built against
# another build of the same version is rejected too, and on first use there is no cache.
function loaded_version_conflicts(s::PrecompileSession, pkgs)
    deps = Set{PkgId}()
    for pkg in pkgs
        haskey(s.direct_deps, pkg) && collect_all_deps(s.direct_deps, pkg, deps)
    end
    conflicts = PkgId[pkg for pkg in deps if pkg in s.start_loaded_modules && loaded_version_differs(pkg)]
    return sort!([full_name(s.ext_to_parent, pkg) for pkg in conflicts])
end

# The version the loader uses for `pkg`: the loaded one, or else the one in the first
# environment in the load path that has it.
function resolved_version(pkg::PkgId)
    m = @lock Base.require_lock get(Base.loaded_modules, pkg, nothing)
    m === nothing || return Base.pkgversion(m)
    path = Base.locate_package(pkg)
    return path === nothing ? nothing : Base.get_pkgversion_from_path(dirname(dirname(path)))
end

# Requested packages from a later environment in the load path, such as the default
# environment, whose dependencies have other versions in the active environment. The
# loader takes each package from the first environment that has it, so these packages
# are built against those versions. Grouped by the environment they come from.
function stacked_version_conflicts(s::PrecompileSession, pkgs)
    found = Dict{String, Tuple{Set{String}, Set{String}}}()
    for pkg in pkgs
        (pkg in s.serial_deps && pkg.uuid !== nothing) || continue
        specenv = @lock Base.require_lock Base.locate_package_env(pkg)
        specenv === nothing && continue
        env = specenv[2]
        project_file = Base.env_project_file(env)
        project_file isa String || continue
        penv = ExplicitEnv(project_file)
        uuids = Set{UUID}()
        _collect_reachable!(uuids, penv.deps, pkg.uuid)
        for uuid in uuids
            uuid == pkg.uuid && continue
            dep = PkgId(uuid, get(penv.names, uuid, ""))
            Base.in_sysimage(dep) && continue
            spec = Base.manifest_uuid_load_spec(env, dep)
            spec isa Base.PkgLoadSpec || continue
            env_version = Base.get_pkgversion_from_path(dirname(dirname(spec.path)))
            version = resolved_version(dep)
            (env_version === nothing || version === nothing || env_version == version) && continue
            dependents, deps = get!(() -> (Set{String}(), Set{String}()), found, dirname(project_file))
            push!(dependents, pkg.name)
            push!(deps, dep.name)
        end
    end
    return [(sort!(collect(dependents)), sort!(collect(deps)), envdir) for (envdir, (dependents, deps)) in found]
end

# A depot environment by its `@name`, as the load path and the Pkg prompt show it.
function env_display_name(envdir::String)
    for depot in DEPOT_PATH
        normpath(dirname(envdir)) == normpath(joinpath(depot, "environments")) && return "@" * basename(envdir)
    end
    return Base.contractuser(envdir)
end

function stacked_conflicts_message(dependents::Vector{String}, deps::Vector{String}, envdir::String, hascolor::Bool)
    one_dependent = length(dependents) == 1
    one = length(deps) == 1
    string("  ", format_names_list(dependents), one_dependent ? " is" : " are", " from ", env_display_name(envdir),
        ", where ", format_names_list(deps), " ",
        color_string(one ? "has a different version" : "have different versions", Base.warn_color(), hascolor),
        " than in the active environment,\n  so ", one_dependent ? "it is" : "they are",
        " being precompiled against the active environment's version", one ? "" : "s", ".\n",
        "  Mixing versions may violate compat requirements and cause unexpected errors.\n",
        "  To avoid this, give ", format_names_list(deps), " the same version in both environments.")
end

# A cache left with other flags, such as one from `Pkg.test`, is also rejected when the
# real cause is something else, such as an edited source file, so require it to be alone.
function only_flags_mismatch(reasons::Dict{Symbol,Int})
    haskey(reasons, :flags_mismatch) || return false
    return all(k -> k === :flags_mismatch || first(Base.reject_reason(k)) !== :actionable, keys(reasons))
end

# Three lines: the cause, the risk of mixing versions, and how to get the manifest
# versions instead (cancel with `c` while the session is still running).
function loaded_conflicts_message(names::Vector{String}, hascolor::Bool; ongoing::Bool, cancelable::Bool,
                                  default_env::Bool=Base.active_project() == Base.load_path_expand("@v#.#"))
    one = length(names) == 1
    string("  ", format_names_list(names), " ",
        color_string(one ? "is loaded at a different version" : "are loaded at different versions", Base.warn_color(), hascolor),
        " than in the manifest, so ", one ? "its" : "their", " dependents ", ongoing ? "are being" : "were", " precompiled.\n",
        "  Mixing versions may violate compat requirements and cause unexpected errors.\n",
        "  To use the manifest version", one ? "" : "s", " instead, ",
        cancelable && ongoing ? "press `c` to cancel then " : "",
        # julia starts in the default environment, so it needs no `--project` to get back there
        default_env ? "restart julia." : "restart julia with `--project` set.")
end

function spawn_print_loop!(s::PrecompileSession)
    Threads.@spawn :samepool begin
        cursor_disabled = false
        t = nothing
        try
            wait(s.first_started)
            (isempty(s.pkg_queue) || s.interrupted_or_done) && return
            @lock s.print_lock begin
                BG.monitoring && print_header(s)
            end
            t = Timer(0; interval=1/10)
            anim_chars = ["◐","◓","◑","◒"]
            i = 1
            bar = MiniProgressBar(; indent=0, header = "Precompiling packages ", color = :green, percentage=false, always_reprint=true)
            bar.max = s.n_total - s.n_already_precomp
            final_loop = false
            last_poll_time = time()
            cpu_pcts = Dict{Int32, Float64}()
            rss_bytes = Dict{Int32, UInt64}()
            while !s.printloop_should_exit
                # Propagate cancel/interrupt requested via BG into the session so the loop exits.
                should_stop(s)
                @lock s.print_lock begin
                    verbose = BG.verbose
                    now_time = time()
                    dt = now_time - last_poll_time
                    if verbose && dt >= 0.5
                        poll_process_stats!(cpu_pcts, rss_bytes, s.prev_cpu_times, s.all_jobs, dt)
                        last_poll_time = now_time
                    end
                    term_size = displaysize(s.logio)::Tuple{Int, Int}
                    num_deps_show = max(term_size[1] - 3, 2) # show at least 2 deps
                    pkg_queue_show = if !s.interrupted_or_done && length(s.pkg_queue) > num_deps_show
                        last(s.pkg_queue, num_deps_show)
                    else
                        s.pkg_queue
                    end
                    i_local = i
                    final_loop_local = final_loop
                    tip, tip_color = @lock BG begin
                        if BG.confirming !== :none && time() >= BG.confirm_deadline
                            BG.confirming = :none
                        end
                        keyboard_tip(BG)
                    end
                    # clear each line as it is redrawn, not the whole display up front, to avoid flicker
                    str_ = sprint(; context=s.logio) do iostr
                        bar.header = verbose ? "Precompiling ($(s.num_tasks) tasks) " : "Precompiling packages "
                        # max(0,...) guards against a race where the print loop runs after
                        # n_already_precomp is incremented but before n_done is incremented,
                        # which would otherwise produce a negative value and crash repeat().
                        bar.current = max(0, s.n_done - s.n_already_precomp)
                        bar.max = max(0, s.n_total - s.n_already_precomp)
                        termwidth = (displaysize(s.logio)::Tuple{Int,Int})[2]
                        if !final_loop_local
                            tip_width = isempty(tip) ? 0 : textwidth(tip) + 1
                            bar_termwidth = termwidth - tip_width
                            s_bar = sprint(io -> show_progress(io, bar; termwidth=bar_termwidth, carriagereturn=false); context=s.logio)
                            if !isempty(tip)
                                s_bar = string(s_bar, " ", color_string(tip, tip_color, s.hascolor))
                            end
                            print(iostr, ansi_cleartoendofline, Base._truncate_at_width_or_chars(true, s_bar, termwidth), "\n")
                        end
                        for (pkg_config, job) in pkg_queue_show
                            dep, config = pkg_config
                            loaded = s.warn_loaded && (dep in s.start_loaded_modules)
                            flags, cacheflags = config
                            name = describe_pkg(s, dep, dep in s.project_deps, dep in s.serial_deps, flags, cacheflags)
                            line = if is_soft_error(job)
                                string(color_string("  ? ", Base.warn_color(), s.hascolor), name)
                            elseif is_failed(job)
                                string(color_string("  ✗ ", Base.error_color(), s.hascolor), name)
                            elseif is_dep_failed(job)
                                string(color_string("  ✗ ", Base.error_color(), s.hascolor), name,
                                       color_string(" (skipped, $(job.error_msg) failed to precompile)", :light_black, s.hascolor))
                            elseif is_recompiled(job)
                                !loaded && s.interrupted_or_done && continue
                                loaded || Base.errormonitor(Threads.@spawn :samepool begin
                                    sleep(1);
                                    @lock s.print_lock filter!(((_, j),) -> j !== job, s.pkg_queue)
                                end)
                                string(color_string("  ✓ ", loaded ? Base.warn_color() : :green, s.hascolor), name)
                            elseif is_started(job) && s.interrupted_or_done
                                # Cancel/interrupt: show a static marker for jobs that actually had
                                # a subprocess running, so the user sees what was in flight without
                                # it looking still-running. Skip jobs that hadn't reached subprocess
                                # spawn yet (e.g. still acquiring the parallel_limiter).
                                had_pid(job) || continue
                                string(color_string("  - ", :light_black, s.hascolor), name)
                            elseif is_started(job)
                                anim_char = anim_chars[(i_local + Int(dep.name[1])) % length(anim_chars) + 1]
                                anim_char_colored = dep in s.project_deps ? anim_char : color_string(anim_char, :light_black, s.hascolor)
                                waiting = if is_locked(job)
                                    color_string(" Being precompiled by $(job.lock_holder)", Base.info_color(), s.hascolor)
                                elseif is_waiting(job)
                                    color_string(" Waiting for background task / IO / timer. Interrupt to inspect", Base.warn_color(), s.hascolor)
                                else
                                    ""
                                end

                                pid_info = if verbose && has_pid(job)
                                    elapsed_str = string(round(Int, now_time - job.started_at), "s")
                                    pid = job.pid
                                    pct = get(cpu_pcts, pid, -1.0)
                                    pct_str = pct >= 0 ? string(" | cpu ", round(Int, pct), "%") : ""
                                    mem = get(rss_bytes, pid, UInt64(0))
                                    mem_str = mem > 0 ? string(" | ", Base.format_bytes(mem)) : ""
                                    color_string(" $(elapsed_str) | pid $(pid)$(pct_str)$(mem_str)", Base.info_color(), s.hascolor)
                                else
                                    ""
                                end
                                string("  ", anim_char_colored, " ", name, pid_info, waiting)
                            else
                                string("    ", name)
                            end
                            println(iostr, ansi_cleartoendofline, Base._truncate_at_width_or_chars(true, line, termwidth))
                        end
                        print(iostr, ansi_cleartoend)
                    end
                    n_print_rows = count("\n", str_)
                    s.printloop_should_exit = s.interrupted_or_done && final_loop
                    final_loop = s.interrupted_or_done
                    i += 1
                    if BG.monitoring
                        if s.fancyprint && !cursor_disabled
                            print(s.logio, ansi_disablecursor)
                            cursor_disabled = true
                        end
                        # terminals that support synchronized output draw the frame in one go
                        if s.printloop_should_exit
                            print(s.logio, ansi_beginsync, str_, ansi_endsync)
                        else
                            print(s.logio, ansi_beginsync, str_, ansi_moveup(n_print_rows), ansi_movecol1, ansi_endsync)
                        end
                    elseif cursor_disabled
                        print(s.logio, ansi_enablecursor)
                        cursor_disabled = false
                    end
                end
                wait(t)
            end
        finally
            t === nothing || close(t)
            # printing to a terminal throws in a cancelled task, but the cursor has to come back
            cursor_disabled && Base.ScopedValues.@with Base.CANCEL_TOKEN => nothing print(s.logio, ansi_enablecursor)
        end
    end
end

function precompilepkgs_monitor_std(s::PrecompileSession, pkg_config, job::PrecompileJob, pipe::Base.PipeEndpoint, single_requested_pkg::Bool)
    pkg, _ = pkg_config
    liveprinting = false
    thistaskwaiting = false
    relay = true
    try
        while !eof(pipe)
            str = readline(pipe, keep=true)
            # the marker may follow package output that lacks a trailing newline
            i = findfirst(Base.PRECOMPILE_VERBOSE_TIMING_MARKER, str)
            if i !== nothing
                job.verbose_timing = strip(SubString(str, first(i)))
                str = str[1:prevind(str, first(i))]
                isempty(str) && continue
            end
            write(job.output, str)
            waiting = !thistaskwaiting && occursin("Waiting for background task / IO / timer", str)
            if waiting
                thistaskwaiting = true
                job.waiting_for_bg = true
            end
            relay || continue
            try
                if single_requested_pkg && (liveprinting || !isempty(str))
                    BG.monitoring && @lock s.print_lock begin
                        if !liveprinting
                            liveprinting = true
                            s.pkg_liveprinted = pkg
                        end
                        # in fancy mode clear the progress bar residue from the line first
                        print(s.io, s.fancyprint ? ansi_cleartoendofline : "", str)
                    end
                end
                if waiting
                    !liveprinting && !s.fancyprint && BG.monitoring && @lock s.print_lock begin
                        println(s.io, full_name(s.ext_to_parent, pkg), color_string(str, Base.warn_color(), s.hascolor))
                    end
                elseif !thistaskwaiting
                    # XXX: don't just re-enable IO for random packages without printing the context for them first
                    !liveprinting && !s.fancyprint && BG.monitoring && @lock s.print_lock begin
                        print(s.io, str)
                    end
                end
            catch err
                err isa Union{InterruptException, Base.CancellationRequest} && rethrow()
                # keep draining so the worker cannot block on a full pipe,
                # and let the final report show the captured output instead
                relay = false
                @lock s.print_lock (s.pkg_liveprinted == pkg && (s.pkg_liveprinted = nothing))
            end
        end
    finally
        # closing the reader unblocks the worker's writes if draining stops early
        close(pipe)
    end
end

# Can be merged with `maybe_cachefile_lock` in loading?
# Wraps the precompilation function `f` with cachefile lock handling.
# Returns the result from `f()`, which can be:
#   - `nothing`: cache already existed
#   - `Tuple{String, Union{Nothing, String}}`: this process just compiled
#   - `Exception`: compilation failed
#   - `missing`: the session was stopped before `f` compiled. If that was during the wait for the
#     lock file, `f` was not called.
function precompile_pkgs_maybe_cachefile_lock(f, s::PrecompileSession, pkg_config, job::PrecompileJob, fullname)
    if !(isdefined(Base, :mkpidlock_hook) && isdefined(Base, :trymkpidlock_hook) && Base.isdefined(Base, :parse_pidfile_hook))
        return f()
    end
    pkg, config = pkg_config
    _, cacheflags = config
    stale_age = Base.compilecache_pidlock_stale_age
    pidfile = Base.compilecache_pidfile_path(pkg, flags=cacheflags)
    cachefile = @invokelatest Base.trymkpidlock_hook(f, pidfile; stale_age)
    if cachefile === false
        pid, hostname, _ = @invokelatest Base.parse_pidfile_hook(pidfile)
        job.lock_holder = if isempty(hostname) || hostname == gethostname()
            if pid == getpid()
                "an async task in this process (pidfile: $pidfile)"
            else
                "another process (pid: $pid, pidfile: $pidfile)"
            end
        else
            "another machine (hostname: $hostname, pid: $pid, pidfile: $pidfile)"
        end
        !s.fancyprint && !s.brief && BG.monitoring && @lock s.print_lock begin
            println(s.logio, "    ", fullname, color_string(" Being precompiled by $(job.lock_holder)", Base.info_color(), s.hascolor))
        end
        # `using` in a script leaves out the line above: `brief`, or `logcalls` is `Debug` with `-q`
        (s.brief || s.logcalls === CoreLogging.Debug) && @lock s.print_lock begin
            @debug "$fullname is being precompiled by $(job.lock_holder)" _group=:loading
        end
        Base.release(s.parallel_limiter) # release so other work can be done while waiting
        try
            # wait until the lock is available or this session is stopped
            started = next = time_ns() # monotonic, unlike time()
            while cachefile === false
                should_stop(s) && return missing
                sleep(0.1)
                # if the depot is on a network file system, each attempt goes to its server, so try
                # less often the longer it takes
                now = time_ns()
                now < next && continue
                next = now + clamp((now - started) ÷ 10, 200_000_000, 5_000_000_000)
                cachefile = @invokelatest Base.trymkpidlock_hook(() -> begin
                        job.lock_holder = ""
                        # this worker already had a slot before it waited for the lock, so take the next one
                        Base.acquire(f, s.parallel_limiter; priority=Inf, cancel=() -> should_stop(s))
                    end,
                    pidfile; stale_age)
            end
        finally
            Base.acquire(s.parallel_limiter; priority=Inf, cancel=() -> should_stop(s)) # re-acquire so the outer release is balanced
        end
    end
    return cachefile
end

# Rough proxy for how long a package takes to precompile, used only to order
# scheduling: the bytes of Julia source next to its entry file.
function precompile_cost_estimate(spec::Union{Nothing,Base.PkgLoadSpec})
    spec === nothing && return 1.0
    total = 0
    try
        for (root, _, files) in walkdir(dirname(spec.path))
            for f in files
                endswith(f, ".jl") && (total += filesize(joinpath(root, f)))
            end
        end
    catch
    end
    return max(1.0, Float64(total))
end

# Scheduling priority of each package: its own estimated cost plus that of the
# longest chain of packages that cannot start until it is done. Handing worker
# slots out in this order starts the environment's critical path as early as
# possible; in a cold precompile of a large environment the last package on that
# path, not the total amount of work, sets the wall-clock time.
# Computed on demand, so a run with little to compile doesn't read every package's source.
struct SchedulePriorities
    lock::ReentrantLock
    dependents::Dict{PkgId,Vector{PkgId}}
    sourcespecs::Dict{PkgId,Union{Nothing,Base.PkgLoadSpec}}
    cost::Dict{PkgId,Float64}
    height::Dict{PkgId,Float64}
    visiting::Set{PkgId}
end

function SchedulePriorities(direct_deps::Dict{PkgId,Vector{PkgId}},
                            sourcespecs::Dict{PkgId,Union{Nothing,Base.PkgLoadSpec}})
    dependents = Dict{PkgId,Vector{PkgId}}()
    for (pkg, deps) in direct_deps, dep in deps
        push!(get!(Vector{PkgId}, dependents, dep), pkg)
    end
    return SchedulePriorities(ReentrantLock(), dependents, sourcespecs,
                              Dict{PkgId,Float64}(), Dict{PkgId,Float64}(), Set{PkgId}())
end

schedule_priority(p::SchedulePriorities, pkg::PkgId) = @lock p.lock schedule_height!(p, pkg)

# A top-level function rather than a local one so the recursion does not box it.
function schedule_height!(p::SchedulePriorities, pkg::PkgId)
    haskey(p.height, pkg) && return p.height[pkg]
    pkg in p.visiting && return 0.0 # circular dependency, reported elsewhere
    push!(p.visiting, pkg)
    best = 0.0
    for d in get(p.dependents, pkg, PkgId[])
        best = max(best, schedule_height!(p, d))
    end
    delete!(p.visiting, pkg)
    cost = get!(() -> precompile_cost_estimate(get(p.sourcespecs, pkg, nothing)), p.cost, pkg)
    return p.height[pkg] = cost + best
end

# Standard libraries ship precompiled with julia, so `force` leaves them alone
# unless `force_stdlibs` is set.
is_stdlib_source(spec::Base.PkgLoadSpec) = startswith(spec.path, Sys.STDLIB)

# Name of the package whose failure means `deps` cannot be loaded: the first
# dependency whose worker ran and failed, or the root cause recorded on one that
# was itself skipped. A job that failed without a worker (no source file, e.g. a
# stdlib an old manifest does not list) may still load through the stdlib
# fallback, so its dependents are left to try.
function failed_dependency(s::PrecompileSession, jobs::Dict{PkgConfig, PrecompileJob},
                           deps::Vector{PkgId}, config::Config)
    for dep in deps
        job = jobs[(dep, config)]
        is_failed(job) && had_pid(job) && return full_name(s.ext_to_parent, dep)
        is_dep_failed(job) && return job.error_msg
    end
    return nothing
end

# Loading asks only after rejecting a cache, so its requests always read the files.
unverified_set(s::PrecompileSession, from_loading::Bool) = from_loading ? nothing : s.unverified

# Cache files in the order `require` tries them, so that a dependency is validated
# against the same build that loading picks.
cachefile_candidates(pkg::PkgId, sourcespec::Base.PkgLoadSpec) =
    collect(String, Base.lazy_cachefile_candidates(pkg, sourcespec.path))

function add_cachefile!(s::PrecompileSession, pkg::PkgId, job::PrecompileJob, cachefile::String)
    @lock s.cache_lock begin
        # The earlier requests for this version have to use this file, too, for their unfinished jobs
        # and as their result. The file that they had can be deleted.
        while job !== nothing
            job.cachefile = cachefile
            # the latest one first, since `preresolved_closure` takes that one
            pushfirst!(filter!(!=(cachefile), job.packages.cachepath_cache[pkg]), cachefile)
            job = job.replaces
        end
    end
end

# The cache files of the packages that were requested
requested_cachefiles(s::PrecompileSession, requested_pkgids::Vector{PkgId}, jobs::Dict{PkgConfig, PrecompileJob}) =
    @lock s.cache_lock String[job.cachefile for ((pkg, _), job) in jobs if pkg in requested_pkgids && job.cachefile !== nothing]

# Start the `new_jobs` of a request. Its other `jobs` are those of earlier requests that are still running.
function spawn_precompile_tasks!(s::PrecompileSession, packages::RequestedPackages;
        direct_deps, jobs, new_jobs, configs, circular_deps,
        requested_pkgids, pkg_names, requested_pkgs, from_loading)
    batch_tasks = Task[]
    (; sourcespecs, stale_cache, cachepath_cache) = packages
    priorities = SchedulePriorities(direct_deps, sourcespecs)
    for (pkg, deps) in direct_deps
        sourcespec = sourcespecs[pkg]
        single_requested_pkg = length(requested_pkgs) == 1 &&
            (pkg in requested_pkgids || pkg.name in pkg_names)
        for config in configs
            pkg_config = (pkg, config)
            job = get(new_jobs, pkg_config, nothing)
            job === nothing && continue
            if sourcespec === nothing
                parent = get(s.ext_to_parent, pkg, nothing)
                mark_failed!(job, "Error: " * Base.package_not_found_message(pkg, nothing, parent))
                mark_completed_pkgid!(pkg)
                @lock s.print_lock (s.n_done += 1)
                notify(job.done)
                continue
            end
            @lock BG @lock BG.pkg_done begin
                # tasks of a cancelled run can go on when the next one has started, which has its own counts
                BG.task === s.run && (BG.pending_pkgids[pkg] = get(BG.pending_pkgids, pkg, 0) + 1)
                notify(BG.pkg_done)
            end
            flags, cacheflags = config
            # What can fail belongs in the task. An exception out here would end the loop, and
            # the tasks already started would wait forever for the packages that are left.
            task = Threads.@spawn :samepool try
                if from_loading && single_requested_pkg && occursin(r"\b__precompile__\(\s*false\s*\)", read(sourcespec.path, String))
                    @lock s.print_lock begin
                        Base.@logmsg s.logcalls "Disabled precompiling $(repr(MIME"text/plain"(), pkg)) since the text `__precompile__(false)` was found in file."
                    end
                    job.unprecompilable = true
                    # The request ends only after these. If it was merged into a run, the monitor
                    # that shows the progress returns when this task ends, so wait for them here.
                    foreach(dep -> wait(jobs[(dep, config)].done), deps)
                    return
                end
                loaded = s.warn_loaded && (pkg in s.start_loaded_modules)
                for dep in deps
                    wait(jobs[(dep, config)].done)
                    if should_stop(s)
                        return
                    end
                end
                cachepaths = cachefile_candidates(pkg, sourcespec)
                circular = pkg in circular_deps
                forced = s.force && !circular && !(@lock s.print_lock pkg in s.unforced) && (s.force_stdlibs || !is_stdlib_source(sourcespec))
                freshpath = @lock s.cache_lock Base.compilecache_freshest_path(pkg; ignore_loaded=s.ignore_loaded,
                    stale_cache, cachepath_cache, cachepaths, sourcespec, flags=cacheflags, unverified=unverified_set(s, from_loading))
                is_stale = forced || freshpath === nothing
                # Loading keeps using the version that is already loaded, so a build of the
                # environment's version could not be used in this session.
                skip_loaded = is_stale && !forced && from_loading && !s.ignore_loaded && pkg in s.start_loaded_modules
                if is_stale && !forced && !circular && !skip_loaded && Base.CACHE_FETCH_HOOK[] !== nothing
                    # a cache-fetch hook gets one chance to materialize a
                    # cachefile before we schedule a local compile; this runs
                    # after the dep waits above, so dependency cachefiles are
                    # in place for the hook to key against
                    if Base.maybe_fetch_cache(pkg, sourcespec.path)
                        local fetched_cachepaths = cachefile_candidates(pkg, sourcespec)
                        freshpath = @lock s.cache_lock Base.compilecache_freshest_path(pkg; ignore_loaded=s.ignore_loaded,
                            stale_cache, cachepath_cache,
                            cachepaths=fetched_cachepaths, sourcespec, flags=cacheflags, unverified=unverified_set(s, from_loading))
                        is_stale = freshpath === nothing
                    end
                end
                if !is_stale
                    add_cachefile!(s, pkg, job, freshpath)
                end
                if !circular && is_stale && !skip_loaded
                    is_serial_dep = pkg in s.serial_deps
                    is_project_dep = pkg in s.project_deps
                    # an extension always loads its parent and triggers, so it can never
                    # be attempted when one of them failed; that is not worth reporting
                    is_ext = haskey(s.ext_to_parent, pkg)
                    root = (s.skip_dependents || is_ext) ? failed_dependency(s, jobs, deps, config) : nothing
                    if root !== nothing
                        # loading `root` would fail again, so do not spend a worker on it
                        @lock s.print_lock mark_dep_failed!(job, root)
                        # only project deps get a line; a failure low in the graph would otherwise
                        # list most of the environment, and the count in the summary covers the rest
                        (is_ext || !is_project_dep) && return
                        name = describe_pkg(s, pkg, is_project_dep, is_serial_dep, flags, cacheflags)
                        @lock s.print_lock begin
                            !s.fancyprint && isempty(s.pkg_queue) && BG.monitoring && print_header(s)
                            push!(s.pkg_queue, pkg_config => job)
                            !s.fancyprint && BG.monitoring && println(s.logio, " "^12,
                                color_string("  ✗ ", Base.error_color(), s.hascolor), name,
                                color_string(" (skipped, $root failed to precompile)", :light_black, s.hascolor))
                        end
                        return
                    end
                    name = describe_pkg(s, pkg, is_project_dep, is_serial_dep, flags, cacheflags)
                    Base.acquire(s.parallel_limiter; priority=schedule_priority(priorities, pkg), cancel=() -> should_stop(s))

                    # The worker gets the write end as a raw handle. Opening it here as well would
                    # bind it to our IOCP on Windows, after which every write in the worker takes a
                    # thread-pool round trip; with output-heavy packages under load that is minutes.
                    std_rd, std_wr = try
                        Base.link_pipe(true, true)
                    catch
                        Base.release(s.parallel_limiter)
                        rethrow()
                    end
                    std_out = try
                        Base.open_pipe!(Base.PipeEndpoint(), std_rd)
                    catch
                        Base.close_pipe_sync(std_rd)
                        Base.close_pipe_sync(std_wr)
                        Base.release(s.parallel_limiter)
                        rethrow()
                    end
                    t_monitor = Threads.@spawn :samepool precompilepkgs_monitor_std(s, pkg_config, job, std_out,
                        single_requested_pkg)

                    try
                        @lock s.print_lock begin
                            !s.fancyprint && isempty(s.pkg_queue) && BG.monitoring && print_header(s)
                            push!(s.pkg_queue, pkg_config => job)
                        end
                        mark_started!(job)
                        s.fancyprint && notify(s.first_started)
                        if should_stop(s)
                            return
                        end
                        loadable_exts = haskey(s.ext_to_parent, pkg) ? filter((dep)->haskey(s.ext_to_parent, dep), packages.triggers[pkg]) : nothing

                        flags_ = if !isempty(deps)
                            `$flags --compiled-modules=strict`
                        else
                            flags
                        end

                        pid_ch = Channel{Int32}(1)
                        fullname = full_name(s.ext_to_parent, pkg)
                        Base.errormonitor(Threads.@spawn :samepool begin
                            pid = try; take!(pid_ch); catch; Int32(0); end
                            pid > 0 && @lock s.print_lock set_pid!(job, pid)
                        end)
                        t = @elapsed ret = precompile_pkgs_maybe_cachefile_lock(s, pkg_config, job, fullname) do
                            should_stop(s) && return missing
                            local cachepaths = cachefile_candidates(pkg, sourcespec)
                            local freshpath = @lock s.cache_lock Base.compilecache_freshest_path(pkg; ignore_loaded=s.ignore_loaded,
                                stale_cache, cachepath_cache, cachepaths, sourcespec, flags=cacheflags, unverified=unverified_set(s, from_loading))
                            local is_stale = forced || freshpath === nothing
                            if !is_stale
                                add_cachefile!(s, pkg, job, freshpath)
                                return nothing
                            end
                            s.logcalls === CoreLogging.Debug && @lock s.print_lock begin
                                @debug "Precompiling $(repr(MIME"text/plain"(), pkg))"
                            end
                            Base.compilecache(pkg, sourcespec, std_wr, std_wr, !s.ignore_loaded;
                                              flags=flags_, cacheflags, loadable_exts, signal_channel=make_signal_channel(),
                                              pid_channel=pid_ch, report_timing=true,
                                              preresolved=preresolved_closure(s, packages, jobs, pkg_config),
                                              job.keep_old_builds)
                        end
                        if ret isa Exception
                            mark_soft_error!(job)
                            job.unprecompilable = Base.precompilableerror(ret)
                            !s.fancyprint && !s.brief && BG.monitoring && @lock s.print_lock begin
                                println(s.logio, timing_string(t), color_string("  ? ", Base.warn_color(), s.hascolor), name)
                            end
                        elseif ret !== missing # `missing` if the run was stopped before the job got to compile
                            cache_bytes = Int64(0)
                            if ret !== nothing
                                cf_jl, cf_so = ret::Tuple{String, Union{Nothing, String}}
                                cache_bytes = _precompile_cache_bytes(cf_jl, cf_so)
                            end
                            !s.fancyprint && !s.brief && BG.monitoring && @lock s.print_lock begin
                                verbose_prefix = BG.verbose ? format_verbose_timing(job.verbose_timing, t, cache_bytes, job.peak_rss_bytes, s.hascolor) : ""
                                println(s.logio, timing_string(t), verbose_prefix, color_string("  ✓ ", loaded ? Base.warn_color() : :green, s.hascolor), name)
                            end
                            if ret !== nothing
                                mark_recompiled!(job)
                                cachefile, _ = ret::Tuple{String, Union{Nothing, String}}
                                build_id, _ = Base.parse_cache_buildid(cachefile)
                                stale_cache_key = (pkg, build_id, sourcespec, cachefile, s.ignore_loaded, cacheflags)::StaleCacheKey
                                @lock s.cache_lock stale_cache[stale_cache_key] = false
                                add_cachefile!(s, pkg, job, cachefile)
                                if loaded && Base.module_build_id(Base.loaded_modules[pkg]) != build_id
                                    @lock s.print_lock begin
                                        s.n_loaded += 1
                                        push!(s.loaded_pkgs, pkg)
                                    end
                                end
                            elseif loaded
                                # another process compiled this package; conservatively warn
                                @lock s.print_lock begin
                                    s.n_loaded += 1
                                    push!(s.loaded_pkgs, pkg)
                                end
                            end
                            # Another process or another job has made the cache file, so stop showing this job.
                            # Without a live display, the header would be printed again if the queue gets empty.
                            ret === nothing && s.fancyprint && @lock s.print_lock filter!(((_, j),) -> j !== job, s.pkg_queue)
                        end
                    catch err
                        err isa InterruptException && rethrow()
                        # If cancel was requested, this failure is almost certainly the
                        # subprocess being SIGKILL'd by the cancel; don't report it as
                        # a precompile failure.
                        if !(@lock BG BG.cancel_requested)
                            mark_failed!(job, sprint(showerror, err))
                            !s.fancyprint && BG.monitoring && @lock s.print_lock begin
                                println(s.logio, " "^12, color_string("  ✗ ", Base.error_color(), s.hascolor), name)
                            end
                        end
                    finally
                        try
                            Base.close_pipe_sync(std_wr)
                            wait(t_monitor)
                        finally
                            try; close(pid_ch); catch; end
                            @lock s.print_lock clear_pid!(job)
                            Base.release(s.parallel_limiter)
                        end
                    end
                else
                    if !is_stale
                        @lock s.print_lock begin
                            s.n_already_precomp += 1
                            if loaded
                                fresh_build_id, _ = Base.parse_cache_buildid(freshpath)
                                if Base.module_build_id(Base.loaded_modules[pkg]) != fresh_build_id
                                    s.n_loaded += 1
                                    push!(s.loaded_pkgs, pkg)
                                end
                            end
                        end
                    end
                end
            catch err
                # not a failure of the worker, which is handled above
                (err isa Union{InterruptException, Base.CancellationRequest} || should_stop(s)) && rethrow()
                @lock s.print_lock mark_failed!(job, sprint(showerror, err))
            finally
                @lock BG @lock BG.pkg_done if BG.task === s.run
                    n = get(BG.pending_pkgids, pkg, 0) - 1
                    if n <= 0
                        delete!(BG.pending_pkgids, pkg)
                        push!(BG.completed_pkgids, pkg)
                    else
                        BG.pending_pkgids[pkg] = n
                    end
                    notify(BG.pkg_done)
                end
                @lock s.print_lock (s.n_done += 1)
                notify(job.done)
            end
            push!(batch_tasks, task)
        end
    end
    return batch_tasks
end

function drain_work_channel!(s::PrecompileSession, work_channel::Channel{PrecompileRequest})
    drainer = Threads.@spawn :samepool begin
        while true
            # when the channel is closed, there can still be requests in it
            (isopen(work_channel) || isready(work_channel)) || break
            should_stop(s) && break
            request = try; take!(work_channel); catch; break; end
            waiter_spawned = false
            try
                new_env = in_environment(() -> ExplicitEnv(request.loading_cache.active_project), request.loading_cache)
                req_pkgids = PkgId[]
                if request.pkgs isa Vector{PkgId}
                    append!(req_pkgids, request.pkgs)
                else
                    for name in request.pkgs
                        pkgid = in_environment(() -> Base.identify_package(name), request.loading_cache)
                        if pkgid !== nothing
                            push!(req_pkgids, pkgid)
                        elseif !request._from_loading
                            throw(PkgPrecompileError("Unknown package: $name"))
                        end
                    end
                end
                new_graph = build_dep_graph(new_env, request.manifest, request._from_loading, req_pkgids)
                # When no specific packages were requested, treat project deps as the requested set
                effective_pkgids = isempty(req_pkgids) ? new_graph.project_deps : req_pkgids
                @lock s.print_lock begin
                    merge!(s.direct_deps, new_graph.direct_deps)
                    merge!(s.ext_to_parent, new_graph.ext_to_parent)
                    merge!(s.parent_to_exts, new_graph.parent_to_exts)
                    union!(s.project_deps, new_graph.project_deps)
                    union!(s.serial_deps, new_graph.serial_deps)
                    union!(s.requested_pkgids, effective_pkgids)
                    mergewith!(+, s.reasons, request.reasons)
                    # a header already printed explained only the earlier requests
                    if request._from_loading && s.header_printed && BG.monitoring
                        # the cursor is at the top of the progress display, which is redrawn below
                        s.fancyprint && print(s.logio, ansi_cleartoend)
                        in_environment(() -> explain_reasons!(s, request.reasons), request.loading_cache)
                    end
                end
                new_pkg_names = String[pkg isa PkgId ? pkg.name : pkg for pkg in request.pkgs]
                new_dd = new_graph.direct_deps
                new_unforced = Set{PkgId}()
                in_environment(request.loading_cache) do
                    filter_dep_graph!(new_dd, new_pkg_names, new_graph.ext_to_parent, req_pkgids, !request._from_loading, new_unforced)
                end
                @lock s.print_lock union!(s.unforced, new_unforced)
                packages = in_environment(() -> RequestedPackages(new_env.path, new_graph), request.loading_cache)
                # Use the jobs of earlier requests that are still running and compile the same version. The
                # finished ones can have been for another state of the source files, so the package is
                # checked again.
                jobs = Dict{PkgConfig, PrecompileJob}()
                new_jobs = Dict{PkgConfig, PrecompileJob}()
                known = IdDict{RequestedPackages, Dict{PkgId, Bool}}() # results of `is_same_package`
                # the print loop and should_stop read s.all_jobs under this lock
                @lock s.print_lock for pkgid in keys(new_dd), config in request.configs
                    pkg_config = (pkgid, config)
                    job = get(s.jobs, pkg_config, nothing)
                    same = job !== nothing &&
                        is_same_package(job.packages, packages, pkgid, get!(Dict{PkgId, Bool}, known, job.packages))
                    if same && !(@atomic job.done.set)
                        # the jobs that depend on this one use the cache files that it makes
                        @lock s.cache_lock packages.cachepath_cache[pkgid] = job.packages.cachepath_cache[pkgid]
                    else
                        keep_old_builds = job === nothing ? Threads.Atomic{Bool}(false) : job.keep_old_builds
                        # the cache files of two versions can have the same slot, and other jobs can need either
                        job === nothing || same || (keep_old_builds[] = true)
                        job = PrecompileJob(packages, keep_old_builds, same ? job : nothing)
                        s.jobs[pkg_config] = new_jobs[pkg_config] = job
                        push!(s.all_jobs, pkg_config => job)
                    end
                    jobs[pkg_config] = job
                end
                new_circular = detect_circular_deps!(new_dd, new_graph.serial_deps, new_jobs, s.io, s.ext_to_parent)
                # not the same variable, since a closure above captures that
                compile_dd = filter(((pkgid, _),) -> any(config -> haskey(new_jobs, (pkgid, config)), request.configs), new_dd)
                # The job of another request may have accepted a cache file without reading it. If
                # `checked_now!` drops that file below, the list is empty, and loading would take the
                # package from source. So have loading search the caches again for such a package.
                recheck = request._from_loading &&
                    any(((pkgid, config),) -> pkgid in effective_pkgids && !haskey(new_jobs, (pkgid, config)), keys(jobs))
                if isempty(jobs)
                    try; put!(request.result, String[]); catch; end
                    continue
                end
                isempty(new_jobs) || @lock s.print_lock begin
                    s.n_total += length(new_jobs)
                    s.n_batches += 1
                end
                new_tasks = in_environment(request.loading_cache) do
                    spawn_precompile_tasks!(s, packages;
                        direct_deps=compile_dd, jobs, new_jobs, configs=request.configs,
                        circular_deps=new_circular, requested_pkgids=effective_pkgids,
                        pkg_names=new_pkg_names, requested_pkgs=request.pkgs,
                        from_loading=request._from_loading)
                end
                append!(s.injected_tasks, new_tasks)
                waiter = Threads.@spawn :samepool begin
                    try
                        waitall(new_tasks; failfast=false, throw=false)
                        # also wait for the jobs of other requests
                        foreach(job -> wait(job.done), values(jobs))
                        put_failures!(s, request, effective_pkgids, jobs) && return
                        paths = requested_cachefiles(s, effective_pkgids, jobs)
                        request._from_loading && filter!(p -> checked_now!(s, p), paths)
                        if request._from_loading && (recheck || isempty(paths)) && should_stop(s)
                            # an empty list would make loading take the package from source, and
                            # `nothing` could make it compile the package itself
                            paths = PkgPrecompileError("Precompilation was canceled, so the package was not loaded.")
                        elseif recheck
                            paths = nothing
                        end
                        try; put!(request.result, paths); catch; end
                    finally
                        isready(request.result) || try; put!(request.result, String[]; cancel=nothing); catch; end
                    end
                end
                push!(s.result_waiters, waiter)
                waiter_spawned = true
            catch e
                try; put!(request.result, e); catch; end
            finally
                # Only write the fallback here if no waiter was spawned — the waiter
                # has its own finally that writes a result after the tasks finish, if the call still waits.
                if !waiter_spawned && !isready(request.result)
                    try; put!(request.result, String[]; cancel=nothing); catch; end
                end
            end
        end
    end
    return drainer
end

has_failed((_, job)::Pair{PkgConfig, PrecompileJob}) = is_failed(job) || is_dep_failed(job)
has_failures(jobs::Dict{PkgConfig, PrecompileJob}, pkgids) = any(j -> has_failed(j) && first(first(j)) in pkgids, jobs)

# The error message for the failures among `jobs`
function failure_message(s::PrecompileSession, jobs::Dict{PkgConfig, PrecompileJob}; skip_dependents::Bool=true)
    n_failed = count(is_failed, values(jobs))
    # skipped extensions are implied by their parent or trigger failing, so only count packages
    n_dep_failed = count(((k, j),) -> is_dep_failed(j) && !haskey(s.ext_to_parent, first(k)), jobs)
    err_str = IOBuffer()
    for ((dep, config), job) in jobs
        is_failed(job) || continue
        write(err_str, "\n")
        print(err_str, "\n", full_name(s.ext_to_parent, dep), " ")
        join(err_str, config[1], " ")
        print(err_str, "\n", job.error_msg)
    end
    if n_dep_failed > 0
        # name only the skipped project deps; the rest are implied by them
        skipped = sort!(String[dep.name for ((dep, _), job) in jobs
                               if is_dep_failed(job) && dep in s.project_deps && !haskey(s.ext_to_parent, dep)])
        print(err_str, "\n\n", n_dep_failed, n_dep_failed == 1 ? " package was" : " packages were",
              " skipped because a dependency failed to precompile")
        if length(skipped) == n_dep_failed
            print(err_str, ": ", join(skipped, ", "))
        elseif !isempty(skipped)
            print(err_str, ", including ", join(skipped, ", "))
        end
        skip_dependents && print(err_str, "\nTo attempt them anyway, pass `skip_dependents=false` (`pkg> precompile --noskip`).")
    end
    pluraled = n_failed == 1 ? "" : "s"
    return "The following $n_failed package$(pluraled) failed to precompile:$(String(take!(err_str)))\n"
end

# Report the failures of a merged request when its `jobs` are done: make its call throw if one of the
# packages it asked for failed, or was skipped because a dependency failed (with `strict`, if any of the
# jobs failed). If the call can't throw, because it is an `internal_call` or no longer waits, add them to
# `s.unreported` for the end of the run. Returns whether the call throws.
function put_failures!(s::PrecompileSession, request::PrecompileRequest,
                       requested_pkgids::Vector{PkgId}, jobs::Dict{PkgConfig, PrecompileJob})
    # after Ctrl-C, the packages whose workers it ended are marked as failed as well
    should_stop(s) && return false
    @lock s.print_lock begin
        request.strict || has_failures(jobs, requested_pkgids) || return false
        any(is_failed, values(jobs)) || return false
        if !request.internal_call
            err = PkgPrecompileError(failure_message(s, jobs; request.skip_dependents))
            try
                put!(request.result, err)
                return true
            catch e
                e isa InvalidStateException || rethrow() # the call no longer waits
            end
        end
        merge!(s.unreported, filter(has_failed, jobs))
        return false
    end
end

# `requested_pkgids` are the packages that the session was started for, and `own_jobs` the jobs of that
# request. Returns the cache files of these packages, or throws.
function report_precompile_results!(s::PrecompileSession, requested_pkgids::Vector{PkgId},
                                    own_jobs::Dict{PkgConfig, PrecompileJob})
    # A later job can have replaced one whose failure is still to be reported.
    @lock s.print_lock merge!(s.jobs, s.unreported, filter(has_failed, own_jobs))
    notify(s.first_started) # in cases of no-op or !fancyprint
    # a cancel that lands while the last job runs is not seen by the job loop
    should_stop(s)

    quick_exit = any(t -> !istaskdone(t) || istaskfailed(t), s.tasks) || s.interrupted || s.canceled
    seconds_elapsed = round(Int, (s.time_start > 0 ? (time_ns() -% s.time_start) : 0) / 1e9)
    ndeps = count(((_, j),) -> is_recompiled(j), s.all_jobs)

    requested_errs = has_failures(s.jobs, s.requested_pkgids)
    own_errs = has_failures(own_jobs, requested_pkgids)
    if !s.strict && !requested_errs && !s.interrupted && !s.canceled
        for (_, job) in s.jobs
            (is_failed(job) || is_dep_failed(job)) && clear_failure!(job)
        end
    end
    if s.canceled && !(@lock BG BG.info_requested)
        # Drop captured stdout/stderr from jobs that didn't fail before cancel,
        # since their output is just truncated cancel-induced noise. If the user
        # asked for info (SIGINFO/SIGUSR1) at any point, keep the output so the
        # profiling info gets surfaced in the cancel report. Soft errors
        # (e.g. `?` packages) are completed jobs whose captured output is the
        # actual precompile error message, so preserve it as well.
        for (_, job) in s.all_jobs
            (is_failed(job) || is_soft_error(job)) && continue
            job.output.size > 0 && truncate(job.output, 0)
        end
    end
    n_failed = count(j -> is_failed(j), values(s.jobs))
    # skipped extensions are implied by their parent or trigger failing, so only count packages
    n_dep_failed = count(((k, j),) -> is_dep_failed(j) && !haskey(s.ext_to_parent, first(k)), s.jobs)
    if ndeps > 0 || n_failed > 0 || s.interrupted || s.canceled
        if !quick_exit
            logstr = sprint(context=s.logio) do iostr
                if s.fancyprint
                    # loading also requests the extensions it makes loadable, so leave them out
                    names = [p.name for p in s.requested_pkgids if !haskey(s.ext_to_parent, p)]
                    what = if s.n_batches > 1
                        "done."
                    elseif isempty(names) || s.requested_all
                        "packages finished."
                    else
                        "$(join(names, ", ", " and ")) finished."
                    end
                    printpkgstyle(iostr, :Precompiling, what)
                end
                plural = length(s.configs) > 1 ? "dependency configurations" : ndeps == 1 ? "dependency" : "dependencies"
                print(iostr, "  $(ndeps) $(plural) successfully precompiled in $(seconds_elapsed) seconds")
                if s.n_already_precomp > 0 || !isempty(s.circular_deps) || n_dep_failed > 0
                    s.n_already_precomp > 0 && (print(iostr, ". $(s.n_already_precomp) already precompiled"))
                    !isempty(s.circular_deps) && (print(iostr, ". $(length(s.circular_deps)) skipped due to circular dependency"))
                    n_dep_failed > 0 && (print(iostr, ". $(n_dep_failed) skipped because a dependency failed to precompile"))
                    print(iostr, ".")
                end
                if s.n_loaded > 0
                    loaded_names_vec = sort!([full_name(s.ext_to_parent, p) for p in s.loaded_pkgs])
                    if s._from_loading && !s.ignore_loaded
                        # loading compiles dependents for the loaded version, so the loaded
                        # package is the reason for this session rather than its result;
                        # say so here for those not already explained under the header
                        differing = sort!([full_name(s.ext_to_parent, p) for p in s.loaded_pkgs if loaded_version_differs(p)])
                        unexplained = setdiff(differing, s.explained_conflicts)
                        if !isempty(unexplained)
                            print(iostr, "\n", loaded_conflicts_message(unexplained, s.hascolor; ongoing=false, cancelable=false))
                        end
                    else
                        plural1 = length(s.configs) > 1 ? "dependency configurations" : s.n_loaded == 1 ? "dependency" : "dependencies"
                        plural2 = s.n_loaded == 1 ? "a different version is" : "different versions are"
                        plural3 = s.n_loaded == 1 ? "" : "s"
                        loaded_names = format_names_list(loaded_names_vec)
                        # compute how many precompiled packages transitively depend on the loaded packages
                        loaded_set = Set{PkgId}(s.loaded_pkgs)
                        n_affected = let reverse_deps = Dict{PkgId, Vector{PkgId}}()
                            for (p, deps) in s.direct_deps
                                for d in deps
                                    push!(get!(Vector{PkgId}, reverse_deps, d), p)
                                end
                            end
                            affected = Set{PkgId}()
                            frontier = PkgId[p for p in loaded_set]
                            while !isempty(frontier)
                                p = pop!(frontier)
                                for rdep in get(reverse_deps, p, PkgId[])
                                    if rdep ∉ affected && rdep ∉ loaded_set
                                        push!(affected, rdep)
                                        push!(frontier, rdep)
                                    end
                                end
                            end
                            length(affected)
                        end
                        print(iostr, "\n  ",
                            color_string(string(s.n_loaded), Base.warn_color(), s.hascolor),
                            " $(plural1) precompiled but ",
                            color_string("$(plural2) currently loaded", Base.warn_color(), s.hascolor),
                            " (", loaded_names, ")",
                            ". Restart julia to access the new version$(plural3)."
                        )
                        if n_affected > 0
                            affected_plural = length(s.configs) > 1 ? "dependency configurations" : n_affected == 1 ? "dependent" : "dependents"
                            print(iostr,
                                " Otherwise, $(n_affected) $(affected_plural) of ",
                                s.n_loaded == 1 ? "this package" : "these packages",
                                " may trigger further precompilation to work with the unexpected version$(plural3)."
                            )
                        end
                    end
                end
                n_soft_errors = count(((_, j),) -> is_soft_error(j), s.all_jobs)
                if n_soft_errors > 0
                    pluralpc = length(s.configs) > 1 ? "dependency configurations" : n_soft_errors == 1 ? "dependency" : "dependencies"
                    print(iostr, "\n  ",
                        color_string(string(n_soft_errors), Base.warn_color(), s.hascolor),
                        " $(pluralpc) failed but may be precompilable after restarting julia"
                    )
                end
            end
            @lock BG BG.result = logstr
            BG.monitoring && @lock s.print_lock begin
                println(s.logio, logstr)
            end
        elseif s.interrupted || s.canceled
            istr = sprint(context=s.logio) do iostr
                if s.fancyprint
                    printpkgstyle(iostr, :Precompiling, s.canceled && !s.interrupted ? "canceled." : "interrupted.")
                end
                # On cancel we don't mark in-flight jobs as failed (their subprocesses
                # were killed by the cancel itself), so report them as the "canceled" count.
                # Use the sticky `had_pid` flag so we count jobs that actually spawned a
                # subprocess, not ones that were just past mark_started!. Soft errors are
                # completed jobs that errored before cancel; report them separately.
                n_soft_errors = count(((_, j),) -> is_soft_error(j), s.all_jobs)
                n_canceled_i = s.canceled && !s.interrupted ?
                    count(((_, j),) -> had_pid(j) && !is_recompiled(j) && !is_soft_error(j), s.all_jobs) :
                    n_failed
                verb = s.canceled && !s.interrupted ? "canceled" : "interrupted"
                print(iostr, "  $(ndeps) dependenc$(ndeps == 1 ? "y" : "ies") precompiled, ")
                # a graceful stop lets running jobs finish, so none may have been cut short
                if n_canceled_i > 0
                    print(iostr, color_string("$(n_canceled_i)", Base.error_color(), s.hascolor), " ")
                else
                    print(iostr, "then ")
                end
                print(iostr, "$verb after $(seconds_elapsed) seconds")
                if n_soft_errors > 0
                    pluralpc = length(s.configs) > 1 ? "dependency configurations" : n_soft_errors == 1 ? "dependency" : "dependencies"
                    print(iostr, "\n  ",
                        color_string(string(n_soft_errors), Base.warn_color(), s.hascolor),
                        " $(pluralpc) failed but may be precompilable after restarting julia"
                    )
                end
            end
            @lock BG BG.result = istr
            BG.monitoring && @lock s.print_lock begin
                println(s.logio, istr)
            end
        end
    end
    if any(((_, j),) -> j.output.size > 0, s.all_jobs)
        str = sprint(context=s.io) do iostr
            let std_outputs = Tuple{PkgConfig,SubString{String}}[(pc, strip(String(take!(job.output)))) for (pc, job) in s.all_jobs]
                filter!(!isempty∘last, std_outputs)
                if !isempty(std_outputs)
                    plural1 = length(std_outputs) == 1 ? "y" : "ies"
                    print(iostr, "  ", color_string("$(length(std_outputs))", Base.warn_color(), s.hascolor), " dependenc$(plural1) had output during precompilation:")
                    for (pkg_config, err) in std_outputs
                        pkg, _ = pkg_config
                        err = if pkg == s.pkg_liveprinted
                            "[Output was shown above]"
                        else
                            join(split(err, "\n"), color_string("\n│  ", Base.warn_color(), s.hascolor))
                        end
                        name = full_name(s.ext_to_parent, pkg)
                        print(iostr, color_string("\n┌ ", Base.warn_color(), s.hascolor), name, color_string("\n│  ", Base.warn_color(), s.hascolor), err, color_string("\n└  ", Base.warn_color(), s.hascolor))
                    end
                end
            end
        end
        !isempty(str) && BG.monitoring && @lock s.print_lock begin
            println(s.io, str)
        end
    end
    if n_failed > 0
        if s.internal_call
            print(s.io, failure_message(s, s.jobs))
        elseif !s._from_loading
            throw(PkgPrecompileError(failure_message(s, s.jobs)))
        elseif own_errs
            throw(PkgPrecompileError(failure_message(s, merge(s.unreported, own_jobs))))
        elseif any(is_failed, values(s.unreported)) # the calls have thrown the others that were asked for
            # none of the packages that this `using` asked for failed, so let it go on
            err_msg = failure_message(s, s.unreported)
            @lock BG BG.result = string(something(BG.result, ""), "\n", err_msg)
            BG.monitoring && @lock s.print_lock print(s.io, err_msg)
        end
    end
    if s.interrupted
        throw(InterruptException())
    end
    if s.canceled && s._from_loading
        # otherwise the loader would load the package from source without a cache
        throw(PkgPrecompileError("Precompilation was canceled, so the package was not loaded."))
    end
    return requested_cachefiles(s, requested_pkgids, own_jobs)
end

# The actual precompilation implementation (mode-agnostic)
function do_precompile(pkgs::Union{Vector{String}, Vector{PkgId}},
                        active_project::Union{Nothing, String},
                        internal_call::Bool,
                        strict::Bool,
                        warn_loaded::Bool,
                        timing::Bool,
                        _from_loading::Bool,
                        _reasons::Dict{Symbol,Int},
                        configs::Vector{Config},
                        io::IOContext,
                        fancyprint′::Bool,
                        manifest::Bool,
                        ignore_loaded::Bool,
                        detachable::Bool,
                        skip_dependents::Bool,
                        force::Bool,
                        force_stdlibs::Bool,
                        work_channel::Channel{PrecompileRequest})
    requested_pkgs = copy(pkgs)
    pkg_names = pkgs isa Vector{String} ? copy(pkgs) : String[pkg.name for pkg in pkgs]
    if pkgs isa Vector{PkgId}
        requested_pkgids = copy(pkgs)
    else
        requested_pkgids = PkgId[]
        for name in pkgs
            pkgid = Base.identify_package(name)
            if pkgid === nothing
                _from_loading && return
                throw(PkgPrecompileError("Unknown package: $name"))
            end
            push!(requested_pkgids, pkgid)
        end
    end

    time_start = time_ns()
    env = ExplicitEnv(active_project)

    # Windows sometimes hits a ReadOnlyMemoryError, so we halve the default number of tasks. Pkg.jl#2323
    # TODO: Investigate why this happens in windows and restore the full task limit
    default_num_tasks = Sys.iswindows() ? div(Sys.EFFECTIVE_CPU_THREADS::Int, 2) + 1 : Sys.EFFECTIVE_CPU_THREADS::Int + 1
    default_num_tasks = min(default_num_tasks, 16) # limit for better stability on shared resource systems
    num_tasks = max(1, something(tryparse(Int, get(ENV, "JULIA_NUM_PRECOMPILE_TASKS", string(default_num_tasks))), 1))

    # When loading precompiles outside an interactive session, report only that it is
    # precompiling, why, and the result, in plain lines, so that a script does not look stuck
    # and a CI log shows unexpected precompilation without per-package noise. Progress
    # animation in the background can garble other output (#59599). `-q` silences it all.
    logio = io
    logcalls = !isinteractive() && Base.JLOptions().quiet != 0 ? CoreLogging.Debug : CoreLogging.Info
    brief = false
    if _from_loading && !isinteractive()
        fancyprint′ = false
        if Base.JLOptions().quiet != 0
            logio = IOContext{IO}(devnull)
        else
            brief = true
        end
    end
    fancyprint = fancyprint′
    hascolor = get(logio, :color, false)::Bool

    # Build dependency graph
    graph = build_dep_graph(env, manifest, _from_loading, requested_pkgids)

    # Return early if no deps
    if isempty(graph.direct_deps)
        isempty(pkgs) && return
        # a request for packages that are all in the sysimage has nothing to do
        all(Base.in_sysimage, requested_pkgids) && return
        error("No direct dependencies outside of the sysimage found matching $(pkgs)")
    end

    unforced = Set{PkgId}()
    if filter_dep_graph!(graph.direct_deps, pkg_names, graph.ext_to_parent, requested_pkgids, !_from_loading, unforced)
        @lock BG BG.result = ""
        return
    end

    packages = RequestedPackages(env.path, graph)
    jobs = Dict{PkgConfig, PrecompileJob}((pkgid, config) => PrecompileJob(packages) for config in configs for pkgid in keys(graph.direct_deps))
    circular_deps = detect_circular_deps!(graph.direct_deps, graph.serial_deps, jobs, io, graph.ext_to_parent)

    # When no specific packages were requested, treat project deps as the requested
    # set so direct-dep failures are reported and the returned paths cover the project.
    requested_all = isempty(requested_pkgids)
    requested_all && append!(requested_pkgids, graph.project_deps)

    nconfigs = length(configs)
    target = if nconfigs == 1
        flags = only(configs)[1]
        if !isempty(flags)
            "for configuration $(join(flags, " "))"
        elseif requested_all
            "project..."
        elseif brief
            # without a line per package, name what is being loaded
            "$(join((p.name for p in requested_pkgids), ", ", " and "))..."
        else
            "packages..."
        end
    else
        "for $nconfigs compilation configurations"
    end

    print_lock = io.io isa Base.LibuvStream ? io.io.lock::ReentrantLock : ReentrantLock()

    # Size the shared CPU-thread budget for the parallel workers. Defaults to
    # `EFFECTIVE_CPU_THREADS + 1` (one baseline per worker plus a spare so a lone
    # worker can fill every core during imaging); `JULIA_PRECOMPILE_THREADS`
    # overrides it. Skipped for a single task or when JULIA_IMAGE_THREADS pins a
    # per-worker count (a hard override that bypasses the shared budget), unless
    # `JULIA_PRECOMPILE_THREADS` is also set, in which case it takes precedence.
    # Examples:
    #   neither set                                      -> jobserver budget = EFFECTIVE_CPU_THREADS + 1
    #   JULIA_PRECOMPILE_THREADS=8                       -> jobserver budget = 8
    #   JULIA_IMAGE_THREADS=4                            -> no jobserver; each worker pinned to 4 threads
    #   JULIA_IMAGE_THREADS=4 JULIA_PRECOMPILE_THREADS=8 -> jobserver budget = 8 (JULIA_IMAGE_THREADS ignored here)
    precompile_jobserver = if num_tasks > 1 && (haskey(ENV, "JULIA_PRECOMPILE_THREADS") || !haskey(ENV, "JULIA_IMAGE_THREADS"))
        default_budget = Sys.EFFECTIVE_CPU_THREADS + 1
        budget = max(1, something(tryparse(Int, get(ENV, "JULIA_PRECOMPILE_THREADS", string(default_budget))), default_budget))
        setup_precompile_jobserver!(budget)
    else
        :none
    end

    s = PrecompileSession(;
        configs, io, logio, logcalls, fancyprint, brief, hascolor,
        warn_loaded, ignore_loaded, internal_call, strict, _from_loading,
        skip_dependents, force, force_stdlibs,
        reasons=copy(_reasons),
        time_start, print_lock,
        parallel_limiter=WorkerLimiter(num_tasks, precompile_jobserver !== :none), num_tasks,
        start_loaded_modules=Set{PkgId}(keys(Base.loaded_modules)),
        requested_pkgids=copy(requested_pkgids), requested_all,
        direct_deps=copy(graph.direct_deps),
        ext_to_parent=graph.ext_to_parent, parent_to_exts=graph.parent_to_exts,
        project_deps=graph.project_deps,
        serial_deps=graph.serial_deps, circular_deps, unforced,
        n_total=length(graph.direct_deps) * nconfigs,
        printloop_should_exit=!fancyprint, target,
        jobs=copy(jobs), all_jobs=collect(jobs), # merged requests add theirs
    )

    # Start print loop
    t_print = spawn_print_loop!(s)
    # In non-fancy mode the print loop exits immediately and so `poll_process_stats!`
    # never runs; sample peak RSS on a timer instead for the `~pk-rss` column.
    # Gated per tick since verbose can be enabled mid-run (injected request, `v` key).
    # Locks taken sequentially: the print loop nests BG inside print_lock.
    peak_rss_timer = if !fancyprint
        Timer(0.1; interval=0.5, spawn=true) do _
            verbose_now = @lock BG BG.verbose
            verbose_now && @lock s.print_lock sample_peak_rss!(s.all_jobs)
        end
    else
        nothing
    end

    try
        @debug "precompile: starting precompilation loop" graph.direct_deps graph.project_deps

        # Initial pass
        initial_tasks = spawn_precompile_tasks!(s, packages;
            direct_deps=graph.direct_deps, jobs, new_jobs=jobs, configs, circular_deps,
            requested_pkgids, pkg_names, requested_pkgs, from_loading=_from_loading)
        append!(s.tasks, initial_tasks)

        # Concurrent drainer for injected requests
        drainer = drain_work_channel!(s, work_channel)

        waitall(initial_tasks; failfast=false, throw=false)
        @lock BG close(work_channel)
        wait(drainer)
        append!(s.tasks, s.injected_tasks)
        waitall(s.injected_tasks; failfast=false, throw=false)
        waitall(s.result_waiters; failfast=false, throw=false)

        # Final output
        s.interrupted_or_done = true
        notify(s.first_started) # unblock print loop if nothing ever started (no-op case)
        fancyprint && wait(t_print)
        return report_precompile_results!(s, requested_pkgids, jobs)
    finally
        # `notify` throws in a cancelled task if it has to wait for the lock
        Base.ScopedValues.@with Base.CANCEL_TOKEN => nothing begin
            # Ensure print loop exits even on exception
            s.interrupted_or_done = true
            notify(s.first_started)
            peak_rss_timer === nothing || close(peak_rss_timer)
            precompile_jobserver === :created && teardown_precompile_jobserver!()
        end
    end
end

end
