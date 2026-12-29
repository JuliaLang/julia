# This file is a part of Julia. License is MIT: https://julialang.org/license

module MSANHelpers

export msan_enabled, msan_unpoison

using Base.BinaryPlatforms: HostPlatform, tags

# Whether this Julia was built with MemorySanitizer
msan_enabled() = startswith(get(tags(HostPlatform()), "sanitize", ""), "memory")

# Tell MSAN that the contents of the array `a` are defined, for tests that read uninitialized
# memory on purpose. Does nothing in other builds.
function msan_unpoison(a::Array)
    if msan_enabled()
        GC.@preserve a ccall(:__msan_unpoison, Cvoid, (Ptr{Cvoid}, Csize_t), pointer(a), sizeof(a))
    end
    return a
end

end
