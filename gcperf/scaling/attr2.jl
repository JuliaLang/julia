include("kernel.jl")
const trees,surv,secs = parse.(Int, ARGS[1:3]); const idle = haskey(ENV,"IDLE")
const FD = ccall(:open, Cint, (Cstring, Cint), "/proc/thread-self/schedstat", 0) # -1 on macOS: then no time is taken off for waiting
const B = zeros(UInt8, 96)
@noinline function sched()
    FD < 0 && return 0, 0
    n = ccall(:pread, Cssize_t, (Cint, Ptr{UInt8}, Csize_t, Clong), FD, B, 96, 0); a = 0; b = 0; k = 0
    for i in 1:n; c = B[i]; if c == 0x20; k += 1; k == 2 && break; elseif k == 0; a = 10a + (c - 0x30); else; b = 10b + (c - 0x30); end; end
    return a, b
end
function go(ns, d, w, r)
    n = 0; t0 = time_ns(); last = t0; r0, w0 = sched()
    while last < t0 + ns && n < length(d)
        if idle; x = time_ns(); while time_ns() - x < 25000; end; else; op(); end
        r1, w1 = sched(); t = time_ns(); n += 1; d[n] = (t - last)/1e6; w[n] = (w1 - w0)/1e6; r[n] = (r1 - r0)/1e6; last = t; r0 = r1; w0 = w1
    end
    return n, (last - t0)/1e9
end
setup(trees, surv); for _ in 1:8000; op(); end
const N = 1_000_000; d, w, r = ones(N), ones(N), ones(N); go(10^7, d, w, r); GC.gc(); g0 = Base.gc_num(); n, el = go(secs*10^9, d, w, r)
o = sortperm(view(d,1:n); rev=true)[1:3]; f(x) = round(x; digits=2)
g1 = Base.gc_num(); println("gcs ", g1.pause - g0.pause, " full ", g1.full_sweep - g0.full_sweep, "  ops/s ", round(Int,n/el), "  over1ms ", count(>(1), view(d,1:n)), "  max ", f(d[o[1]]), "  max without OS wait ", f(maximum(d[1:n] .- w[1:n])), "  slowest(total/run/oswait): ", join(["$(f(d[i]))/$(f(r[i]))/$(f(w[i]))" for i in o], "  "))

open(ENV["DUMP"],"w") do h; write(h, d[1:n]); write(h, d[1:n] .- w[1:n]); end
