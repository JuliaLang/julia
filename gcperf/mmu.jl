# Workers that always have work, beside one thread that answers requests. See MMU_SPEC.md.
#
# usage: julia --threads=<workers>,1 mmu.jl <outdir> key=value...
#   live=384      MiB of live trees, divided between all threads
#   kind=alloc    or compute: the workers read trees and allocate nothing (the control)
#   seconds, warm
#   fault=none    or gcstop, park: a planted interruption of `fault_ms` halfway through the run
#   raise=1       ask for fast cores for every thread of the process
#   trace=1, sample=1   switch the runtime trace and the self-sampling off to measure their cost
#
# Requests arrive on the socket GCPERF_EVENT_FD from loadgen, in another process.
const OUT = ARGS[1]
const OPT = Dict{String,String}(split(a, '='; limit=2) for a in ARGS[2:end])
opt(k, d::T) where {T<:Number} = haskey(OPT, k) ? parse(T, OPT[k]) : d
opt(k, d::String) = get(OPT, k, d)
const PROBE = joinpath(@__DIR__, "libprobe.dylib")

mutable struct Node
    a::Union{Node,Nothing}
    b::Union{Node,Nothing}
    x::Int
    y::Int
end
const DEPTH = 10
const TREE_BYTES = (2^DEPTH - 1) * 48
build(d::Int, x::Int)::Union{Node,Nothing} = d == 0 ? nothing : Node(build(d - 1, 2x), build(d - 1, 2x + 1), x, 0)
total(n::Union{Node,Nothing})::Int = n === nothing ? 0 : n.x + total(n.a) + total(n.b)

struct Sample
    time::UInt64
    cpu::UInt64
    instructions::UInt64
    cycles::UInt64
    core::UInt64
end

mutable struct Worker
    const slots::Vector{Union{Node,Nothing}}
    rng::UInt64
    sum::Int
    const samples::Ptr{Sample}   # not in the GC heap
    const capacity::Int
    n::Int
    ops::Int
    tid::UInt64
end
Worker(i, trees, capacity) = Worker(Union{Node,Nothing}[build(DEPTH, j) for j in 1:trees],
    0x9e3779b97f4a7c15 * UInt64(i), 0, @ccall(PROBE.probe_buffer(max(capacity, 1)::Csize_t)::Ptr{Sample}), capacity, 0, 0, 0)

function rnd(w::Worker, n::Int)::Int
    s = w.rng; s ⊻= s << 13; s ⊻= s >> 7; s ⊻= s << 17; w.rng = s
    return Int((s >> 1) % UInt64(n)) + 1
end
# Build a tree, read all of it, and keep one in five in place of an older one.
function alloc(w::Worker)
    t = build(DEPTH, w.sum & 0xff); w.sum ⊻= total(t)
    rnd(w, 1000) <= 200 && (w.slots[rnd(w, length(w.slots))] = t)
    return nothing
end
# About as long as `alloc`, and no garbage.
function compute(w::Worker)
    for _ in 1:4; w.sum ⊻= total(w.slots[1]); end
    return nothing
end

const STOP = Threads.Atomic{Bool}(false)
const PARK = Threads.Atomic{UInt64}(0)       # worker 1 parks until then
const PARKED = zeros(UInt64, 2)
const OPS_PER_SAMPLE = 2

now_until(t) = @ccall gc_safe = true PROBE.probe_sleep_until(t::UInt64)::UInt64
nap(ns) = now_until(time_ns() + UInt64(ns))

function background(w::Worker, doalloc::Bool, first::Bool)
    w.tid = @ccall PROBE.probe_tid()::UInt64
    sampling = w.capacity > 0
    while !STOP[]
        for _ in 1:OPS_PER_SAMPLE
            doalloc ? alloc(w) : compute(w)
        end
        w.ops += OPS_PER_SAMPLE
        GC.safepoint()
        if first && PARK[] != 0
            # exactly what a thread does that waits for the GC, as the trace sees it
            until = PARK[]; PARK[] = 0
            cpu() = @ccall jl_gc_trace_cputime()::UInt64
            PARKED[1] = time_ns()
            @ccall jl_gc_trace_event(8::Cint, 1::UInt64, cpu()::UInt64)::Cvoid
            PARKED[2] = now_until(until)
            @ccall jl_gc_trace_event(9::Cint, 1::UInt64, cpu()::UInt64)::Cvoid
        end
        if sampling
            w.n == w.capacity && error("sample buffer full")
            @ccall PROBE.probe_sample((w.samples + w.n * sizeof(Sample))::Ptr{Sample})::Cvoid
            w.n += 1
        end
    end
    return nothing
end

struct Event
    due::UInt64
    id::UInt32
    class::UInt32
end

function serve(w::Worker, started, finished, last)
    buf = Ref{Event}()
    fd = parse(Cint, ENV["GCPERF_EVENT_FD"])
    while time_ns() < last
        n = @ccall gc_safe = true read(fd::Cint, buf::Ref{Event}, 16::Csize_t)::Cssize_t
        n == 16 || break
        e = buf[]
        e.id == typemax(UInt32) && break
        started[e.id+1] = time_ns()
        for _ in 1:10; alloc(w); end
        finished[e.id+1] = time_ns()
    end
end

function plant(kind, at, ms)
    now_until(at)
    if kind == "park"
        PARK[] = at + round(UInt64, ms * 1e6)
    elseif kind == "gcstop"
        ns = round(UInt64, ms * 1e6)
        if occursin("MMTk", unsafe_string(@ccall jl_gc_active_impl()::Ptr{UInt8}))
            @ccall gc_safe = true PROBE.probe_mmtk_stop(ns::UInt64)::Cvoid
        else
            unsafe_store!(cglobal((:probe_stop_ns, PROBE), UInt64), ns)
            GC.gc(false)
        end
    end
end

json(x::AbstractString) = repr(String(x))
json(x::Real) = string(x)
json(x::AbstractVector) = "[" * join(json.(x), ",") * "]"
json(x::NamedTuple) = "{" * join((json(string(k)) * ":" * json(v) for (k, v) in pairs(x)), ",") * "}"

function main()
    nb, seconds, warm = Threads.nthreads(:default), opt("seconds", 20.0), opt("warm", 5.0)
    doalloc, tracing, fault = opt("kind", "alloc") == "alloc", opt("trace", 1) == 1, opt("fault", "none")
    trees = max(2, round(Int, opt("live", 1024.0) * 2^20 / TREE_BYTES) ÷ (nb + 1))
    capacity = opt("sample", 1) == 1 ? round(Int, (seconds + warm + 5) * 100_000) : 0
    ws = [Worker(i, trees, i == 1 ? 0 : capacity) for i in 1:nb+1]
    fg = ws[1]
    alloc(fg); compute(fg)
    if fault == "gcstop"
        cb = cglobal((:probe_hold_pause, PROBE))
        @ccall jl_gc_set_cb_pre_gc(cb::Ptr{Cvoid}, 1::Cint)::Cvoid
    end
    events = opt("events", 0)
    started, finished = zeros(UInt64, events), zeros(UInt64, events)
    tasks = map(1:nb) do i
        t = Task(() -> background(ws[i+1], doalloc, i == 1)); t.sticky = true
        # the main thread is the interactive one, so the workers are threads 1 to nb
        @ccall(jl_set_task_tid(t::Any, i::Cint)::Cint) == 1 || error("cannot pin task")
        errormonitor(t); schedule(t)
    end
    refused = Ref{Cint}(0)
    raised = opt("raise", 1) == 1 ? @ccall(PROBE.probe_raise_all(refused::Ref{Cint})::Cint) : Cint(0)
    w1 = time_ns() + round(UInt64, warm * 1e9)
    while time_ns() < w1
        for _ in 1:10; alloc(fg); end
        nap(3_000_000)
    end
    tracing && @ccall jl_gc_trace_start((1 << 20)::Csize_t)::Cvoid
    g0 = Base.gc_num()
    nap(20_000_000)                # a pause that was under way when tracing began is over by now
    # Far enough ahead for the sender to start in time even if the GC holds this thread while it prints
    t0 = time_ns() + 2_000_000_000
    t1 = t0 + round(UInt64, seconds * 1e9)
    println("READY ", t0); flush(stdout)
    now_until(t0)
    ops0 = [w.ops for w in ws[2:end]]; c0 = time_ns()
    if fault == "gcstop" || fault == "park"
        plant(fault, t0 + round(UInt64, seconds * 5e8), opt("fault_ms", 50.0))
    elseif events > 0
        serve(fg, started, finished, t1)
    end
    time_ns() < t1 && now_until(t1)
    ops1 = [w.ops for w in ws[2:end]]; c1 = time_ns()
    nap(20_000_000)                # so that every wait that began in the run has ended or is known not to have
    g1 = Base.gc_num()
    STOP[] = true
    foreach(wait, tasks)
    lost = tracing ? @ccall(jl_gc_trace_dump(joinpath(OUT, "trace.bin")::Cstring)::Int64) : 0
    for (i, w) in enumerate(ws[2:end])
        capacity > 0 && open(io -> unsafe_write(io, w.samples, w.n * sizeof(Sample)), joinpath(OUT, "worker$i.bin"), "w")
    end
    write(joinpath(OUT, "events.bin"), [started finished])
    write(joinpath(OUT, "meta.json"), json((; t0=Int(t0), t1=Int(t1), trace_lost=lost, sched_t0=Int(t0), events, threads_raised=Int(raised), threads_refused=Int(refused[]),
        foreground_tid=Int(@ccall PROBE.probe_tid()::UInt64), background_tids=[Int(w.tid) for w in ws[2:end]],
        ops=sum(ops1 .- ops0), ops_s=sum(ops1 .- ops0) / ((c1 - c0) / 1e9), ops_per_sample=OPS_PER_SAMPLE, probe_bytes=nb * capacity * sizeof(Sample),
        pauses=Int(g1.pause - g0.pause), full=Int(g1.full_sweep - g0.full_sweep), allocd=Int(Base.gc_total_bytes(g1) - Base.gc_total_bytes(g0)),
        collector=unsafe_string(@ccall jl_gc_active_impl()::Ptr{UInt8}), commit=Base.GIT_VERSION_INFO.commit_short,
        planted=fault == "park" ? Int.(PARKED) : fault == "gcstop" ? [Int(unsafe_load(cglobal((:probe_stopped, PROBE), UInt64), i)) for i in 1:2] : Int[])))
    GC.@preserve ws nothing
end
main()
