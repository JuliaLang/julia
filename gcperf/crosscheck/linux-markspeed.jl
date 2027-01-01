# How fast one full, stopped collection goes through the same live data.   usage: julia --gcthreads=N linux-markspeed.jl [MiB] [collections]
# 48-byte objects (tag included), in binary trees of 1023 nodes under one array, built in order by one thread.
# Prints the pause less the same pause with the trees dropped, so the system image and fixed costs cancel.
mutable struct MNode
    l::Union{Nothing,MNode}
    r::Union{Nothing,MNode}
    a::Int; b::Int; c::Int
end
build(d) = d == 0 ? MNode(nothing, nothing, 1, 2, 3) : MNode(build(d - 1), build(d - 1), 1, 2, 3)
function pauses(n)
    GC.gc(true); GC.gc(true)
    return sort!([(t = time_ns(); GC.gc(true); (time_ns() - t) / 1e6) for _ in 1:n])
end
function main(mib, n)
    trees = MNode[build(9) for _ in 1:(mib * 2^20 ÷ 48 ÷ 1023)]
    objs = length(trees) * 1023
    full = GC.@preserve trees pauses(n)
    empty!(trees); sizehint!(trees, 0)
    none = pauses(n)
    m(v) = v[(end + 1) ÷ 2]
    println("sizeof=", sizeof(MNode), " objects=", objs, " with_ms=", round(m(full); digits=2), " (", round(full[1]; digits=2), "-", round(full[end]; digits=2), ")",
            " without_ms=", round(m(none); digits=2), " net_ns_per_object=", round((m(full) - m(none)) * 1e6 / objs; digits=2))
end
main(128, 2); main(parse(Int, get(ARGS, 1, "128")), parse(Int, get(ARGS, 2, "15")))
