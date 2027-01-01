# sat.jl <trees> <alloc|compute> <seconds> <out>: the same program as main.go, with 3 background threads and 1 request thread.
mutable struct Node
    a::Union{Node,Nothing}
    b::Union{Node,Nothing}
    x::Int
    y::Int
end
build(d::Int, x::Int)::Union{Node,Nothing} = d == 0 ? nothing : Node(build(d - 1, 2x), build(d - 1, 2x + 1), x, 0)
total(n::Union{Node,Nothing})::Int = n === nothing ? 0 : n.x + total(n.a) + total(n.b)
mutable struct Worker
    const slots::Vector{Union{Node,Nothing}}
    rng::UInt64
    sum::Int
    const done::Vector{UInt64}   # end time of every operation
    n::Int
end
function rnd(w::Worker, n::Int)::Int
    s = w.rng; s ⊻= s << 13; s ⊻= s >> 7; s ⊻= s << 17; w.rng = s
    return Int((s >> 1) % UInt64(n)) + 1
end
function alloc(w::Worker)
    t = build(10, w.sum & 0xff); w.sum ⊻= total(t)
    rnd(w, 1000) <= 200 && (w.slots[rnd(w, length(w.slots))] = t)
    return nothing
end
function compute(w::Worker)
    for _ in 1:4; w.sum ⊻= total(w.slots[1]); end
    return nothing
end
const STOP = Threads.Atomic{Bool}(false)
function background(w::Worker, doalloc::Bool)
    while !STOP[] && w.n < length(w.done)
        doalloc ? alloc(w) : compute(w)
        w.n += 1; w.done[w.n] = time_ns()
        GC.safepoint()
    end
    return nothing
end
nap(us) = @ccall gc_safe = true usleep(us::Cuint)::Cint
function serve(w::Worker, due::Vector{UInt64}, lat::Vector{Float64}, svc::Vector{Float64})
    hold = 0.0; prev = UInt64(0)   # longest time this thread was kept from running, before or during a request
    for i in eachindex(due)
        t = time_ns(); t < due[i] && nap((due[i] - t) ÷ 1000)
        while time_ns() < due[i]; end
        s = time_ns(); for _ in 1:10; alloc(w); end
        e = time_ns(); lat[i] = (e - due[i]) / 1e6; svc[i] = (e - s) / 1e6
        hold = max(hold, (s - max(due[i], prev)) / 1e6, svc[i]); prev = e
    end
    return hold
end
function main()
    trees, secs = parse(Int, ARGS[1]), parse(Int, ARGS[3]); doalloc = ARGS[2] == "alloc"; n = trees ÷ 4
    ws = [Worker(Union{Node,Nothing}[build(10, j) for j in 1:n], 0x9e3779b97f4a7c15 * UInt64(i), 0, zeros(UInt64, 3_000_000), 0) for i in 1:4]
    alloc(ws[1]); compute(ws[1])
    now = time_ns(); serve(ws[1], UInt64[now + 10^6], [0.0], [0.0])
    ts = map(2:4) do i
        t = Task(() -> background(ws[i], doalloc)); t.sticky = true
        @ccall(jl_set_task_tid(t::Any, (i - 1)::Cint)::Cint) == 1 || error("cannot pin task"); schedule(t)
    end
    nap(3_000_000)
    @ccall jl_gc_trace_start((1 << 22)::Csize_t)::Cvoid
    GC.gc()
    t0 = time_ns(); due = UInt64[]; u = 0.0; s = 0x2545f4914f6cdd1d
    while true
        s ⊻= s << 13; s ⊻= s >> 7; s ⊻= s << 17
        u -= log((s >> 11) / 2.0^53) * 1e9 / 300
        u > secs * 1e9 && break
        push!(due, t0 + floor(UInt64, u))
    end
    lat, svc = zeros(length(due)), zeros(length(due)); hold = serve(ws[1], due, lat, svc)
    t1 = time_ns(); STOP[] = true
    @ccall jl_gc_trace_dump(joinpath(ARGS[4], "trace.bin")::Cstring)::Int64
    foreach(wait, ts)
    sort!(lat); sort!(svc); q(v, p) = v[min(end, 1 + floor(Int, p * length(v)))]
    write(joinpath(ARGS[4], "done.bin"), reduce(vcat, (w.done[1:w.n] for w in ws[2:4])))
    held = 0.0                     # longest gap between two operations of a thread that never sleeps
    for w in ws[2:4], i in 2:w.n
        t0 < w.done[i] && w.done[i-1] < t1 && (held = max(held, (min(t1, w.done[i]) - max(t0, w.done[i-1])) / 1e6))
    end
    rss = parse(Int, match(r"VmHWM:\s+(\d+)", read("/proc/self/status", String))[1]) ÷ 1024
    println("{\"t0\":$t0,\"t1\":$t1,\"p50\":$(q(lat, .5)),\"p99\":$(q(lat, .99)),\"p999\":$(q(lat, .999)),\"max\":$(lat[end]),\"svc50\":$(q(svc, .5)),\"svc99\":$(q(svc, .99)),\"mb\":$rss,\"hold\":$hold,\"held\":$held}")
end
main()
