# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    memcpy(dst::Ptr, src::Ptr, n::Integer)::Ptr{Cvoid}

Call `memcpy` from the C standard library.

!!! compat "Julia 1.10"
    Support for `memcpy` requires at least Julia 1.10.

"""
function memcpy(dst::Ptr, src::Ptr, n::Integer)
    @_terminates_globally_meta
    @_ccall memcpy(dst::Ptr{Cvoid}, src::Ptr{Cvoid}, n::Csize_t)::Ptr{Cvoid}
end

"""
    memmove(dst::Ptr, src::Ptr, n::Integer)::Ptr{Cvoid}

Call `memmove` from the C standard library.

!!! compat "Julia 1.10"
    Support for `memmove` requires at least Julia 1.10.

"""
function memmove(dst::Ptr, src::Ptr, n::Integer)
    @_terminates_globally_meta
    @_ccall memmove(dst::Ptr{Cvoid}, src::Ptr{Cvoid}, n::Csize_t)::Ptr{Cvoid}
end

"""
    memset(dst::Ptr, val, n::Integer)::Ptr{Cvoid}

Call `memset` from the C standard library.

!!! compat "Julia 1.10"
    Support for `memset` requires at least Julia 1.10.

"""
function memset(p::Ptr, val, n::Integer)
    @_terminates_globally_meta
    @_ccall memset(p::Ptr{Cvoid}, val::Cint, n::Csize_t)::Ptr{Cvoid}
end

"""
    memcmp(a::Ptr, b::Ptr, n::Integer)::Int

Call `memcmp` from the C standard library.

!!! compat "Julia 1.10"
    Support for `memcmp` requires at least Julia 1.10.

"""
function memcmp(a::Ptr, b::Ptr, n::Integer)
    @_terminates_globally_meta
    @_ccall(memcmp(a::Ptr{Cvoid}, b::Ptr{Cvoid}, (n % Csize_t)::Csize_t)::Cint) % Int
end
