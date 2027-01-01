# One trial of one workload. usage: julia [flags] workload.jl <outdir> key=value...
#
# mode=batch    fixed useful work on every default-pool thread, as fast as possible
# mode=service  foreground events read from a pipe (see loadgen.c) on the interactive thread,
#               while the default pool does background churn at an offered rate
#
# Everything is timed with CLOCK_MONOTONIC (`time_ns`), the clock the runtime trace uses.
using Random

const OUT = ARGS[1]
const OPT = Dict{String,String}(split(a, '='; limit=2) for a in ARGS[2:end])
opt(k, d::T) where {T<:Number} = haskey(OPT, k) ? parse(T, OPT[k]) : d
opt(k, d::String) = get(OPT, k, d)

# ---- Useful work --------------------------------------------------------------------------

mutable struct Node
    a::Union{Node,Nothing}
    b::Union{Node,Nothing}
    x::Int
    y::Int
end
const NODE_BYTES = 48          # 32 bytes of fields and a tag, in the 48-byte size class
const TREE_DEPTH = 10
const TREE_BYTES = (2^TREE_DEPTH - 1) * NODE_BYTES

build(d::Int, x::Int) = d == 0 ? nothing : Node(build(d - 1, 2x), build(d - 1, 2x + 1), x, 0)
total(::Nothing) = 0
total(n::Node) = n.x + total(n.a) + total(n.b)

function chain(n::Int)
    head = nothing
    for i in 1:n
        head = Node(head, nothing, i, 0)
    end
    return head
end

const Slots = Vector{Union{Node,Nothing}}

mutable struct Churner
    const slots::Slots         # this thread's share of the live set
    const rng::Xoshiro
    const survive::Float64     # chance that an op replaces a live tree
    const mutations::Int       # pointer swaps between live trees per op
    sum::Int
end

function make_churner(i, live_bytes, shape, survive, mutations, seed)
    if shape == "narrow"       # one long chain: marking cannot be split between workers
        slots = Slots([chain(max(1, live_bytes ÷ NODE_BYTES))])
    else
        slots = Slots([build(TREE_DEPTH, k) for k in 1:max(2, live_bytes ÷ TREE_BYTES)])
    end
    return Churner(slots, Xoshiro(seed + 1000i), survive, mutations, 0)
end

function swap_children!(c::Churner)
    p = c.slots[rand(c.rng, eachindex(c.slots))]::Node
    q = c.slots[rand(c.rng, eachindex(c.slots))]::Node
    p.a, q.a = q.a, p.a
    return nothing
end

# Build a tree, read all of it, then keep it or drop it.
function churn_op!(c::Churner)
    t = build(TREE_DEPTH, c.sum & 0xff)::Node
    c.sum = xor(c.sum, total(t))
    if c.survive > 0 && rand(c.rng) < c.survive
        c.slots[rand(c.rng, eachindex(c.slots))] = t
    end
    for _ in 1:c.mutations
        swap_children!(c)
    end
    return nothing
end

# JuliaLang/julia#65813: short-lived 1 MiB arrays and almost nothing live.
@noinline array_op!(::Churner) = (Base.donotdelete(Vector{UInt8}(undef, 1 << 20)); nothing)

# Mixed sizes and lifetimes, then a large request that needs contiguous space.
struct Fragmenter
    slots::Vector{Vector{UInt8}}
    rng::Xoshiro
    interleaved::Bool
    next::Base.RefValue{Int}
end
random_size(rng) = 1 << rand(rng, 4:13)
make_fragmenter(live_bytes, interleaved, rng) =
    Fragmenter([zeros(UInt8, random_size(rng)) for _ in 1:(live_bytes ÷ 1638)], rng, interleaved, Ref(0))
function fragment_op!(f::Fragmenter)
    n = length(f.slots)
    for _ in 1:256
        i = f.interleaved ? rand(f.rng, 1:n) : (f.next[] = f.next[] % n + 1)
        f.slots[i] = fill!(Vector{UInt8}(undef, random_size(f.rng)), 0x01)
    end
    Base.donotdelete(fill!(Vector{UInt8}(undef, 1 << 20), 0x01))
    return nothing
end

# A new function to infer, optimize, compile and run: what interactive use of Julia does.
function compile_op!(i::Int)
    body = Any[:(y = y * $(i + k) + sin(x + $k)) for k in 1:20]
    f = Core.eval(Module(), :(function (x); y = x; for j in 1:3; $(body...); end; return (y, string(y)); end))
    return Base.invokelatest(f, 1.5)
end

# ---- Recording ----------------------------------------------------------------------------

# A sleep that lets collections proceed.
@static if Sys.isapple()
    const PROBE = joinpath(@__DIR__, "libprobe.dylib")
    gettid() = Int(@ccall PROBE.probe_tid()::UInt64)
    keep_fast() = (@ccall PROBE.probe_keep_fast()::Cint) == 0 || error("no keeper thread")
    keeper_seconds() = (@ccall PROBE.probe_keeper_ns()::UInt64) / 1e9
    nap(ns) = @ccall gc_safe = true PROBE.probe_sleep_until((time_ns() + UInt64(max(ns, 1000)))::UInt64)::UInt64
else
    gettid() = Int(@ccall gettid()::Cint)
    keep_fast() = error("only needed on macOS")
    keeper_seconds() = 0.0
    nap(ns) = @ccall gc_safe = true usleep((max(ns, 1000) ÷ 1000)::Cuint)::Cint
end

function cpu_seconds()
    ru = zeros(Clong, 18)
    @ccall getrusage(0::Cint, ru::Ptr{Clong})::Cint
    usec(x) = (x % Int32) / 1e6  # 32 bits wide on macOS, with padding
    return (user=ru[1] + usec(ru[2]) - keeper_seconds(), sys=ru[3] + usec(ru[4]))
end

function thread_cpu()
    d = Dict{Int,Tuple{String,Int}}()
    Sys.isapple() && return d  # not available: `roles_ns` is then all zero
    for t in readdir("/proc/self/task")
        try
            d[parse(Int, t)] = (strip(read("/proc/self/task/$t/comm", String)),
                parse(Int, split(read("/proc/self/task/$t/schedstat", String))[1]))
        catch # the thread exited
        end
    end
    return d
end

mutator_tids() = begin
    tids = zeros(Int, Threads.nthreads(:default))
    Threads.@threads :static for i in eachindex(tids)
        tids[i] = gettid()
    end
    tids
end

json(x::AbstractString) = repr(String(x))
json(x::Real) = isfinite(x) ? string(x) : "null"
json(x::AbstractVector) = "[" * join(json.(x), ",") * "]"
json(x::Union{NamedTuple,AbstractDict}) = "{" * join((json(string(k)) * ":" * json(v) for (k, v) in pairs(x)), ",") * "}"

# Runs `f` as the measured phase and writes meta.json and trace.bin.
function measured(f, extra; background_tids, foreground_tid)
    if opt("trace", 1) == 1
        @ccall jl_gc_trace_start((1 << 22)::Csize_t)::Cvoid
    end
    g0, th0, c0, t0 = Base.gc_num(), thread_cpu(), cpu_seconds(), time_ns()
    result = f()
    t1, c1, th1, g1 = time_ns(), cpu_seconds(), thread_cpu(), Base.gc_num()
    lost = opt("trace", 1) == 1 ? @ccall(jl_gc_trace_dump(joinpath(OUT, "trace.bin")::Cstring)::Int64) : 0
    roles = Dict("foreground" => 0, "background" => 0, "collector" => 0, "other" => 0)
    for (tid, (name, ns)) in th1
        used = ns - (haskey(th0, tid) ? th0[tid][2] : 0)
        role = tid in background_tids ? "background" :
               tid == foreground_tid ? "foreground" :
               occursin("MMTk", name) || occursin("GC", uppercase(name)) || occursin("mark", name) ? "collector" : "other"
        roles[role] += used
    end
    meta = (; t0=Int(t0), t1=Int(t1), user_s=c1.user - c0.user, sys_s=c1.sys - c0.sys, trace_lost=lost,
        collector=unsafe_string(@ccall jl_gc_active_impl()::Ptr{UInt8}), version=string(VERSION),
        commit=Base.GIT_VERSION_INFO.commit_short, roles_ns=roles,
        threads=Dict(string(k) => v[1] for (k, v) in th1),
        foreground_tid, background_tids,
        allocd=Base.gc_total_bytes(g1) - Base.gc_total_bytes(g0), full_sweeps=Int(g1.full_sweep - g0.full_sweep),
        pauses=Int(g1.pause - g0.pause), extra..., result...)
    write(joinpath(OUT, "meta.json"), json(meta))
end

# ---- Modes --------------------------------------------------------------------------------

function run_ops(op!::F, state, n) where {F}
    for _ in 1:n
        op!(state)
    end
end

function batch()
    kind, nt = opt("workload", "churn"), Threads.nthreads(:default)
    ops, warm = opt("ops", 1000), opt("warm", 0.3)
    live, seed = round(Int, opt("live", 128.0) * 2^20), opt("seed", 1)
    op!, states = if kind == "churn" || kind == "arrays"
        s = [make_churner(i, live ÷ nt, opt("shape", "wide"), opt("survive", 0.1), opt("mutations", 0), seed) for i in 1:nt]
        (kind == "churn" ? churn_op! : array_op!), s
    elseif kind == "fragment"
        fragment_op!, [make_fragmenter(live ÷ nt, opt("deaths", "interleaved") == "interleaved", Xoshiro(seed + i)) for i in 1:nt]
    elseif kind == "compile"
        n = Ref(0)
        (_ -> compile_op!(n[] += 1)), [nothing]
    end
    share = cld(ops, length(states))
    pass(n) = if length(states) == 1
        run_ops(op!, states[1], n)
    else
        foreach(wait, [Threads.@spawn :default run_ops(op!, s, n) for s in states])
    end
    pass(max(1, round(Int, share * warm)))
    println("READY ", time_ns()); flush(stdout)
    # A single stream of work runs on the main thread, which is the interactive one.
    tids = mutator_tids()
    measured((; ops=share * length(states)); background_tids=tids, foreground_tid=gettid()) do
        pass(share)
        (;)
    end
    GC.@preserve states nothing
end

# "0:200,3:2000" = 200 from t=0 s, 2000 from t=3 s
parse_profile(s) = [(parse(Float64, a), parse(Float64, b)) for (a, b) in split.(split(s, ','), ':')]
function integral(profile, t)
    acc = 0.0
    for (i, (from, rate)) in enumerate(profile)
        t <= from && break
        upto = i < length(profile) ? min(t, profile[i+1][1]) : t
        acc += rate * (upto - from)
    end
    return acc
end

# Background churn that owes `integral(rate)` bytes by now. Logs (time, ops) for the work curve.
function background(c::Churner, profile, t0, stop_at, log)
    done = 0
    next_log = t0
    while true
        t = time_ns()
        if t >= next_log && length(log) < 100_000
            push!(log, (Int(t), done))
            next_log = t + 10_000_000
        end
        t >= stop_at && break
        owed = t <= t0 ? 0.0 : integral(profile, (t - t0) / 1e9) * 2^20 / TREE_BYTES
        if done < owed
            churn_op!(c)
            done += 1
        else
            nap(200_000)
        end
    end
    return done
end

struct Event
    due::UInt64
    id::UInt32
    class::UInt32
end

@noinline function compute(n)
    s = 0x9e3779b97f4a7c15
    for i in 1:n
        s = xor(s * 0xbf58476d1ce4e5b9, s >> 27) + i
    end
    return s
end

# Classes: 0 allocating, 1 pointer-mutating, 2 neither, 3 periodic frame (allocates and computes)
function handle!(c::Churner, class)
    if class == 0
        for _ in 1:12; churn_op!(c); end
    elseif class == 1
        for _ in 1:4000; swap_children!(c); end
    elseif class == 2
        Base.donotdelete(compute(150_000))
    else
        for _ in 1:24; churn_op!(c); end
        Base.donotdelete(compute(300_000))
    end
    return nothing
end

function serve!(c::Churner, started, finished, hard_stop)
    buf = Ref{Event}()
    fd = parse(Cint, ENV["GCPERF_EVENT_FD"])
    while time_ns() < hard_stop
        n = @ccall gc_safe = true read(fd::Cint, buf::Ref{Event}, 16::Csize_t)::Cssize_t
        n == 16 || break
        e = buf[]
        e.id == typemax(UInt32) && break
        started[e.id+1] = time_ns()
        handle!(c, e.class)
        finished[e.id+1] = time_ns()
    end
end

function service()
    nt, seconds, seed = Threads.nthreads(:default), opt("seconds", 4.0), opt("seed", 1)
    live = round(Int, opt("live", 128.0) * 2^20)
    survive, mutations = opt("survive", 0.1), opt("mutations", 0)
    profile = [(t, r / nt) for (t, r) in parse_profile(opt("demand", "0:400"))]
    fg = make_churner(0, 8 * 2^20, "wide", 0.1, 0, seed)
    bg = [make_churner(i, live ÷ nt, opt("shape", "wide"), survive, mutations, seed) for i in 1:nt]
    logs = [sizehint!(Tuple{Int,Int}[], 100_000) for _ in 1:nt]
    events = opt("events", 0)
    started, finished = zeros(UInt64, events), zeros(UInt64, events)
    # Warm up: compile everything and let the heap policy settle at the starting demand.
    w0 = time_ns()
    warm_end = w0 + round(Int, opt("warm", 1.0) * 1e9)
    warm = [Threads.@spawn :default background($(bg[i]), [(0.0, max(profile[1][2], 50.0))], w0, warm_end, Tuple{Int,Int}[]) for i in 1:nt]
    while time_ns() < warm_end
        for k in 0:3; handle!(fg, k); end
        nap(5_000_000)
    end
    foreach(wait, warm)
    tids = mutator_tids()
    costs = [minimum(@elapsed(handle!(fg, k)) for _ in 1:20) for k in 0:3]
    lead = round(Int, opt("lead", 0.1) * 1e9)  # time for the sender to start
    t0 = time_ns() + lead
    stop_at = t0 + round(Int, seconds * 1e9)
    println("READY ", t0); flush(stdout)
    lead > 100_000_000 && nap(lead - 100_000_000)
    measured((; events, class_cost_s=costs, sched_t0=Int(t0), seconds); background_tids=tids, foreground_tid=gettid()) do
        tasks = [Threads.@spawn :default background($(bg[i]), profile, t0, stop_at, $(logs[i])) for i in 1:nt]
        serve!(fg, started, finished, stop_at + 2_000_000_000)
        (; background_ops=sum(fetch, tasks))
    end
    write(joinpath(OUT, "events.bin"), [started finished])
    write(joinpath(OUT, "background.json"), json([[json_pair for json_pair in map(collect, l)] for l in logs]))
end

opt("keep", 0) == 1 && keep_fast()
opt("mode", "batch") == "service" ? service() : batch()
