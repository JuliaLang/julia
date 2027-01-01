mutable struct Node
    a::Union{Node,Nothing}
    b::Union{Node,Nothing}
    x::Int
    y::Int
end
const DEPTH = 10
build(d::Int, x::Int)::Union{Node,Nothing} = d == 0 ? nothing : Node(build(d - 1, 2x), build(d - 1, 2x + 1), x, 0)
total(n::Union{Node,Nothing})::Int = n === nothing ? 0 : n.x + total(n.a) + total(n.b)
mutable struct State
    slots::Vector{Union{Node,Nothing}}
    rng::UInt64
    survive::Int          # per 1000
    sum::Int
end
const ST = State(Union{Node,Nothing}[], 0x9e3779b97f4a7c15, 0, 0)
function rnd(n::Int)::Int
    s = ST.rng; s ⊻= s << 13; s ⊻= s >> 7; s ⊻= s << 17; ST.rng = s
    return Int((s >> 1) % UInt64(n)) + 1
end
function setup(trees::Int, survive::Int)::Int
    v = Vector{Union{Node,Nothing}}(undef, trees)
    for i in 1:trees; v[i] = build(DEPTH, i); end
    ST.slots = v; ST.survive = survive
    return trees
end
function op()::Int
    t = build(DEPTH, ST.sum & 0xff)
    ST.sum = xor(ST.sum, total(t))
    if rnd(1000) <= ST.survive
        ST.slots[rnd(length(ST.slots))] = t
    end
    return ST.sum
end
