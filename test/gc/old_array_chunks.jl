# This file is a part of Julia. License is MIT: https://julialang.org/license

# A young reference in any chunk must keep the old array in the remembered set.
struct Boxed
    x::Any
    i::Int
end

wrap(::Type{Any}, x) = x
wrap(::Type{Boxed}, x) = Boxed(x, 0)
unwrap(x) = x
unwrap(b::Boxed) = b.x

@noinline function store_young_ref!(a, i)
    x = Ref(i)
    a[i] = wrap(eltype(a), x)
    return WeakRef(x)
end

function test_young_refs(T)
    a = fill!(Vector{T}(undef, 65536), wrap(T, nothing))
    GC.gc(true)
    GC.gc(false)
    GC.gc(false)

    for i in (1, 4096, 4097, 32768, length(a))
        wr = store_young_ref!(a, i)
        GC.gc(false)
        GC.gc(false)
        wr.value === unwrap(a[i]) || error("young reference at index $i of Vector{$T} was freed")
        a[i] = wrap(T, nothing)
    end
end

test_young_refs(Any)   # objarray chunks
test_young_refs(Boxed) # ary8 chunks
