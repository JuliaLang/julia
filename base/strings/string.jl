# This file is a part of Julia. License is MIT: https://julialang.org/license

"""
    StringView{T <: AbstractVector{UInt8}} <: AbstractString

An `AbstractString` representation of any `vector` of `UInt8` data,
interpreted as UTF-8 encoded Unicode.
Similar to `String`, the underlying data may be invalid UTF-8.

`StringView(v::AbstractVector{UInt8})::StringView` does not make a copy of
or modify the `v`. Use `codeunits` to get `v` from the `StringView`.
After construction, `v` may be mutated, which will be reflected in
the resulting `StringView`.

!!! compat "Julia 1.14"
    The `StringView` type requires at least Julia 1.14.

# Examples
```jldoctest
julia> arr = [0x61, 0xf0, 0x63, 0x64];

julia> s = StringView(arr)
"a\\xf0cd"

julia> codeunits(s) === arr
true

julia> arr[2] = Int('b'); s
"abcd"
```
"""
struct StringView{T <: AbstractVector{UInt8}} <: AbstractString
    data::T

    function StringView{T}(data::T) where {T <: AbstractVector{UInt8}}
        # For now, StringViews code assumes one-based indexing
        require_one_based_indexing(data)

        # Prevent someone constructing e.g. a `StringView{AbstractVector{UInt8}}`,
        # the existence of which will complicate the implementation and provide
        # no usability benefit.
        if !isconcretetype(T)
            throw(ArgumentError("StringView must be parameterized with a concrete type"))
        end

        new{T}(data)
    end
end


"""
    StringIndexError(str, i)

An error occurred when trying to access `str` at index `i` that is not valid.
"""
struct StringIndexError <: Exception
    string::AbstractString
    index::Int
end
@noinline string_index_err((@nospecialize s::AbstractString), i::Integer) =
    throw(StringIndexError(s, Int(i)))
function showerror(io::IO, exc::StringIndexError)
    s = exc.string
    print(io, "StringIndexError: ", "invalid index [$(exc.index)]")
    if firstindex(s) <= exc.index <= ncodeunits(s)
        iprev = thisind(s, exc.index)
        inext = nextind(s, iprev)
        if isvalid(s, iprev)
            escprev = escape_string(s[iprev:iprev])
            if inext <= ncodeunits(s) && isvalid(s, inext)
                escnext = escape_string(s[inext:inext])
                print(io, ", valid nearby indices [$iprev]=>'$escprev', [$inext]=>'$escnext'")
            else
                print(io, ", valid nearby index [$iprev]=>'$escprev'")
            end
        end
    end
end

@inline between(b::T, lo::T, hi::T) where {T<:Integer} = (lo ≤ b) & (b ≤ hi)

"""
    String <: AbstractString

The default string type in Julia, used by e.g. string literals.

`String`s are immutable sequences of `Char`s. A `String` is stored internally as
a contiguous byte array, and while they are interpreted as being UTF-8 encoded,
they can be composed of any byte sequence. Use [`isvalid`](@ref) to validate
that the underlying byte sequence is valid as UTF-8.
"""
String

## constructors and conversions ##

# String constructor docstring from boot.jl, workaround for #16730
# and the unavailability of @doc in boot.jl context.
"""
    String(v::AbstractVector{UInt8})

Create a new `String` object using the data buffer from byte vector `v`.
If `v` is a `Vector{UInt8}` it will be truncated to zero length and future
modification of `v` cannot affect the contents of the resulting string.
To avoid truncation of `Vector{UInt8}` data, use `String(copy(v))`; for other
`AbstractVector` types, `String(v)` already makes a copy.

When possible, the memory of `v` will be used without copying when the `String`
object is created. This is guaranteed to be the case for byte vectors returned
by [`take!`](@ref) on a writable [`IOBuffer`](@ref) and by calls to
[`read(io, nb)`](@ref). This allows zero-copy conversion of I/O data to strings.
In other cases, `Vector{UInt8}` data may be copied, but `v` is truncated anyway
to guarantee consistent behavior.
"""
String(v::AbstractVector{UInt8}) = unsafe_takestring(copyto!(StringMemory(length(v)), v))

function String(v::Vector{UInt8})
    len = length(v)
    len == 0 && return ""
    ref = v.ref
    if ref.ptr_or_offset == ref.mem.ptr
        str = ccall(:jl_genericmemory_to_string, Ref{String}, (Any, Int), ref.mem, len)
    else
        str = ccall(:jl_pchar_to_string, Ref{String}, (Ptr{UInt8}, Int), ref, len)
    end
    # optimized empty!(v); sizehint!(v, 0) calls
    setfield!(v, :size, (0,))
    setfield!(v, :ref, memoryref(Memory{UInt8}()))
    return str
end

"""
    unsafe_takestring(m::Memory{UInt8})::String

Create a `String` from `m`, changing the interpretation of the contents of `m`.
This is done without copying, if possible. Thus, any access to `m` after
calling this function, either to read or to write, is undefined behavior.
"""
function unsafe_takestring(m::Memory{UInt8})
    isempty(m) ? "" : ccall(:jl_genericmemory_to_string, Ref{String}, (Any, Int), m, length(m))
end

"""
    takestring!(x)::AbstractString

Create a string from the content of `x`, emptying `x`.

# Examples
```jldoctest
julia> v = [0x61, 0x62, 0x63];

julia> s = takestring!(v)
"abc"

julia> isempty(v)
true
```

!!! compat "Julia 1.13"
    This function requires at least Julia 1.13.
"""
takestring!(v::Vector{UInt8}) = String(v)

"""
    unsafe_string(p::Ptr{UInt8}, [length::Integer])
    unsafe_string(p::Cstring)

Copy a string from the address of a C-style (NUL-terminated) string encoded as UTF-8.
(The pointer can be safely freed afterwards.) If `length` is specified
(the length of the data in bytes), the string does not have to be NUL-terminated.

This function is labeled "unsafe" because it will crash if `p` is not
a valid memory address to data of the requested length.
"""
function unsafe_string(p::Union{Ptr{UInt8},Ptr{Int8}}, len::Integer)
    p == C_NULL && throw(ArgumentError("cannot convert NULL to string"))
    ccall(:jl_pchar_to_string, Ref{String}, (Ptr{UInt8}, Int), p, len)
end
function unsafe_string(p::Union{Ptr{UInt8},Ptr{Int8}})
    p == C_NULL && throw(ArgumentError("cannot convert NULL to string"))
    ccall(:jl_cstr_to_string, Ref{String}, (Ptr{UInt8},), p)
end

# This is `@assume_effects :total !:consistent @ccall jl_alloc_string(n::Csize_t)::Ref{String}`,
# but the macro is not available at this time in bootstrap, so we write it manually.
const _string_n_override = 0x04ee
@eval _string_n(n::Integer) = $(Expr(:foreigncall, QuoteNode(:jl_alloc_string), Ref{String},
    :(Core.svec(Csize_t)), 1, QuoteNode((:ccall, _string_n_override, false)), :(convert(Csize_t, n))))

"""
    String(s::AbstractString)

Create a new `String` from an existing `AbstractString`.
"""
String(s::AbstractString) = print_to_string(s)
@assume_effects :total String(s::Symbol) = unsafe_string(unsafe_convert(Ptr{UInt8}, s))

unsafe_wrap(::Type{Memory{UInt8}}, s::String) = ccall(:jl_string_to_genericmemory, Ref{Memory{UInt8}}, (Any,), s)
unsafe_wrap(::Type{Vector{UInt8}}, s::String) = wrap(Array, unsafe_wrap(Memory{UInt8}, s))

Vector{UInt8}(s::CodeUnits{UInt8,String}) = copyto!(Vector{UInt8}(undef, length(s)), s)
Vector{UInt8}(s::String) = Vector{UInt8}(codeunits(s))
Array{UInt8}(s::String)  = Vector{UInt8}(codeunits(s))

String(s::CodeUnits{UInt8,String}) = s.s

## low-level functions ##

pointer(s::String) = unsafe_convert(Ptr{UInt8}, s)
pointer(s::String, i::Integer) = pointer(s) + Int(i)::Int - 1

ncodeunits(s::String) = Core.sizeof(s)
codeunit(s::String) = UInt8

codeunit(s::String, i::Integer) = codeunit(s, Int(i)::Int)
@assume_effects :foldable @inline function codeunit(s::String, i::Int)
    @boundscheck checkbounds(s, i)
    b = GC.@preserve s unsafe_load(pointer(s, i))
    return b
end

## comparison ##

@assume_effects :total _memcmp(a::String, b::String) = @invoke _memcmp(a::Union{Ptr{UInt8},AbstractString},b::Union{Ptr{UInt8},AbstractString})

_memcmp(a::Union{Ptr{UInt8},AbstractString}, b::Union{Ptr{UInt8},AbstractString}) = _memcmp(a, b, min(sizeof(a), sizeof(b)))
function _memcmp(a::Union{Ptr{UInt8},AbstractString}, b::Union{Ptr{UInt8},AbstractString}, len::Int)
    GC.@preserve a b begin
        pa = unsafe_convert(Ptr{UInt8}, a)
        pb = unsafe_convert(Ptr{UInt8}, b)
        memcmp(pa, pb, len % Csize_t) % Int
    end
end

function cmp(a::String, b::String)
    al, bl = sizeof(a), sizeof(b)
    c = _memcmp(a, b)
    return c < 0 ? -1 : c > 0 ? +1 : cmp(al,bl)
end

==(a::String, b::String) = a===b

typemin(::Type{String}) = ""
typemin(::String) = typemin(String)

## thisind, nextind ##

@propagate_inbounds thisind(s::String, i::Int) = _thisind_str(s, i)

# nothrow: i == ncodeunits(s) always satisfies the bounds check inside _thisind_str
# (it short-circuits when i == 0, otherwise 1 ≤ i ≤ n).
@assume_effects :nothrow lastindex(s::String) = thisind(s, ncodeunits(s)::Int)

# s should be String, StringView, or SubString{String}
@inline function _thisind_str(s, i::Int)
    i == 0 && return 0
    n = ncodeunits(s)
    i == n + 1 && return i
    @boundscheck between(i, 1, n) || throw(BoundsError(s, i))
    @inbounds b = codeunit(s, i)
    (b & 0xc0 == 0x80) & (i-1 > 0) || return i
    (@noinline function _thisind_continued(s, i) # mark the rest of the function as a slow-path
        local b
        @inbounds b = codeunit(s, i-1)
        between(b, 0b11000000, 0b11110111) && return i-1
        (b & 0xc0 == 0x80) & (i-2 > 0) || return i
        @inbounds b = codeunit(s, i-2)
        between(b, 0b11100000, 0b11110111) && return i-2
        (b & 0xc0 == 0x80) & (i-3 > 0) || return i
        @inbounds b = codeunit(s, i-3)
        between(b, 0b11110000, 0b11110111) && return i-3
        return i
    end)(s, i)
end

@propagate_inbounds nextind(s::String, i::Int) = _nextind_str(s, i)

# s should be String or SubString{String}
@inline function _nextind_str(s, i::Int)
    i == 0 && return 1
    n = ncodeunits(s)
    @boundscheck between(i, 1, n) || throw(BoundsError(s, i))
    @inbounds l = codeunit(s, i)
    between(l, 0x80, 0xf7) || return i+1
    (@noinline function _nextind_continued(s, i, n, l) # mark the rest of the function as a slow-path
        if l < 0xc0
            # handle invalid codeunit index by scanning back to the start of this index
            # (which may be the same as this index)
            i′ = @inbounds thisind(s, i)
            i′ >= i && return i+1
            i = i′
            @inbounds l = codeunit(s, i)
            (l < 0x80) | (0xf8 ≤ l) && return i+1
            @assert l >= 0xc0 "invalid codeunit"
        end
        # first continuation byte
        (i += 1) > n && return i
        @inbounds b = codeunit(s, i)
        b & 0xc0 ≠ 0x80 && return i
        ((i += 1) > n) | (l < 0xe0) && return i
        # second continuation byte
        @inbounds b = codeunit(s, i)
        b & 0xc0 ≠ 0x80 && return i
        ((i += 1) > n) | (l < 0xf0) && return i
        # third continuation byte
        @inbounds b = codeunit(s, i)
        return ifelse(b & 0xc0 ≠ 0x80, i, i+1)
    end)(s, i, n, l)
end

## checking UTF-8 & ASCII validity ##

# The UTF8 DFA code below is adapted from code by Orson Raphael Lennard Peters
# originally published at https://orlp.net/blog/utf8-dfa/ under zlib license,
# with slight modifications here.
# ┌────────────────────────────────────────────────────────────────────────────┐
# │  UTF-8 DFA State Diagram                                                   │
# │   ┌─80-BF─┐           ┌─00-7F─┐                                            │
# │  ┌▼───────┴┐         ┌▼───────┴┐                                           │
# │  │  SYNC   ├──00-7F──►   ACC   ◄────────────────────────────────────────┐  │
# │  └────┬────┘         └────┬────┘                                        │  │
# │       └─────────┬─────────┘                                             │  │
# │                 │              ┌─────┐                                  │  │
# │                 ├─C2-DF────────► 1/2 ├─80-BF────────────────────────────┤  │
# │                 │              ├─────┤                                  │  │
# │                 ├─E0───────────►  E0 ├─A0-BF─┐                          │  │
# │                 │              ├─────┤       │ ┌─────┐                  │  │
# │                 ├─E1-EC,EE-EF──► 1/3 ├─80-BF─┼─► 2/3 ├─80-BF────────────┤  │
# │                 │              ├─────┤       │ └─────┘                  │  │
# │                 ├─ED───────────►  ED ├─80-9F─┘                          │  │
# │                 │              ├─────┤                                  │  │
# │                 ├─F0───────────►  F0 ├─90-BF─┐                          │  │
# │                 │              ├─────┤       │ ┌─────┐       ┌─────┐    │  │
# │                 ├─F1-F3────────► 1/4 ├─80-BF─┼─► 2/4 ├─80-BF─► 3/4 ├────┘  │
# │                 │              ├─────┤       │ └─────┘       └─────┘       │
# │                 └─F4───────────►  F4 ├─80-8F─┘                             │
# │                                └─────┘                                     │
# │  Every edge not drawn leads to an error state.                             │
# └────────────────────────────────────────────────────────────────────────────┘
# ACC: Start state, and accept state (state at end of a valid codepoint)
# SYNC: Like ACC, but skips leading continuation bytes. If the first n-4 bytes
#   have been validated, you can validate from the n'th byte, not having to start
#   at the beginning, by starting at this state. Thus,
#   SYNC enables parallel validation.
# n/m: n bytes of an m byte codepoint has been read
# E0, ED, F0, F4: Lead bytes to limit overlong encodings, surrogates and
#   codepoints above U+10FFFF.

const UTF8_DFA = let
    m = Memory{UInt32}(undef, 256)
    for (span, value) in [
            (0x00:0x7f, 0xcae2bb8a),
            (0x80:0x8f, 0xaef05f22),
            (0x90:0x9f, 0xbff05f22),
            (0xa0:0xbf, 0xbf905f22),
            (0xc0:0xc1, 0xc6318cbb),
            (0xc2:0xdf, 0xcb8dc637),
            (0xe0:0xe0, 0xc6565dd9),
            (0xe1:0xec, 0xc8c7771d),
            (0xed:0xed, 0xc63318cc),
            (0xee:0xef, 0xc8c7771d),
            (0xf0:0xf0, 0xcbbaeeeb),
            (0xf1:0xf3, 0xc8c97725),
            (0xf4:0xf4, 0xc6546551),
            (0xf5:0xff, 0xc6318cbb),
        ]
        for b in span
            m[Int(b) + 1] = value
        end
    end
    m
end

const UTF8_DFA_ACCEPT = UInt32(2)
const UTF8_DFA_SYNC = UInt32(16)
const HIGH_BIT_MASK_U64 = 0x8080808080808080
const HIGH_BIT_MASK_U32 = HIGH_BIT_MASK_U64 % UInt32

utf8_dfa_step(state::UInt32, byte::UInt8) = @inbounds(UTF8_DFA[byte + 1]) >> (state & 31)
utf8_dfa_is_error(state::UInt32) = iseven(0x4459a285 >> (state & 31))

# Number of bytes of the current incomplete character. So e.g. if the fourth
# byte of a codepoint is bad, this returns 3. This is used to rewind back to
# the end of the last valid UTF8 character if the input stops midway through
# a character
utf8_dfa_partial(state::UInt32) = ((0x92283845 >> ((state + 0x0c) & 31)) & 3) % Int
utf8_dfa_is_accept(state::UInt32) = state & 31 == UTF8_DFA_ACCEPT

# Returns `(n, all_ascii)`, where `n` is the number of leading bytes of `v` that form
# valid, complete UTF-8 characters, and `all_ascii` is whether all of `v` is ASCII.
function n_valid_utf8_bytes(v::AbstractVector{UInt8})
    len = length(v)
    off = firstindex(v) - 1
    state = UTF8_DFA_ACCEPT
    # Scan ASCII first. Most text is ASCII and scanning to the end of
    # valid ASCII is much faster than using the full UTF8 checking.
    # We inline this call site because most strings are probably short
    # ASCII strings where this path needs to be super fast
    i = @inline ascii_until(v, 0)
    i == len && return (i, true)
    while i + 64 <= len
        # Process chunks of 64 bytes as overlapping streams: Bytes 1:34
        # in one stream and bytes 31:64 in the other.
        # This allows instruction level parallelism (two streams is enough
        # to saturate).
        # The second stream's UTF8_DFA_SYNC state is a more permissive state that
        # reports valid UTF8 even when starting partway through a character.
        # By overlapping with 4 bytes with the first stream, we detect cases
        # where the second stream incorrectly starts in the middle of a
        # character.
        (s1, s2) = (state, UTF8_DFA_SYNC)
        @inbounds for j in 0:33
            s1 = utf8_dfa_step(s1, v[off + i + j + 1])
            s2 = utf8_dfa_step(s2, v[off + i + j + 31])
        end
        (utf8_dfa_is_error(s1) | utf8_dfa_is_error(s2)) && break
        state = s2
        i += 64
        # Often, we have some non-ASCII text in otherwise mostly ASCII, e.g.
        # French or Norwegian, or English when using emoji or mathematical
        # notation. Do a cheap check here to see if we can enter the fast ASCII
        # path again: We must be in the accept state (not in the middle of a char),
        # and the next 8 bytes must be ASCII, checked via a cheap SWAR trick.
        # We check 8 bytes and not 1 to guard against single ASCII characters common
        # in e.g. Chinese or Russian, where the full ASCII path does not pay off.
        # The 8 bytes are checked first to help the branch predictor.
        if i + 8 <= len &&
            iszero(unsafe_load_u64(v, i) & HIGH_BIT_MASK_U64) &&
            utf8_dfa_is_accept(state)
            i = ascii_until(v, i)
        end
    end
    # Tail end of the loop for the fewer than 64 bytes remaining.
    while i < len
        new_state = utf8_dfa_step(state, @inbounds(v[off + i + 1]))
        utf8_dfa_is_error(new_state) && break
        state = new_state
        i += 1
    end
    return (i - utf8_dfa_partial(state), false)
end

# Does not check the first `offset` bytes, except on strings < 8 bytes.
# Hence, do not call this with nonzero offset for short strings.
function ascii_until(v::AbstractVector{UInt8}, offset::Int)
    i = offset
    len = length(v)
    off = firstindex(v) - 1
    # Fast vectorized loop. Length 128 is about as fast as larger chunks,
    # even with AVX-512, and making chunks larger results in this branch being
    # taken less often, for an overall speed loss.
    while i < len - 127
        # This boolean pattern is easier to vectorize for LLVM than
        # accumulating with OR in a UInt8 and checking top bit.
        acc = false
        for j in 0:127
            acc |= @inbounds v[off + i + j + 1] > 0x7f
        end
        acc && break
        i += 128
    end
    # Semi-fast path: Does not vectorize, but handles 8 bytes at a time using
    # SWAR. The trailing zeros trick avoids entering the last loop on a non-
    # ASCII char.
    while i < len - 7
        u64 = unsafe_load_u64(v, i) & HIGH_BIT_MASK_U64
        if !iszero(u64)
            return i + (trailing_zeros(u64) >> 3)
        end
        i += 8
    end
    # Handle ends of strings without a scalar loop. This is worth it
    # because most strings are short, and these may be hit even when
    # neither of the above fast loops are hit.
    return if len > 7
        u64 = unsafe_load_u64(v, len - 8) & HIGH_BIT_MASK_U64
        n_ascii = trailing_zeros(u64) >> 3
        len - 8 + n_ascii
    elseif len > 3
        a = unsafe_load_u32(v, 0) & HIGH_BIT_MASK_U32
        iszero(a) || return trailing_zeros(a) >> 3
        b = unsafe_load_u32(v, len - 4) & HIGH_BIT_MASK_U32
        len - 4 + (trailing_zeros(b) >> 3)
    else
        @inbounds while i < len
            iszero(v[off + i + 1] & 0x80) || return i
            i += 1
        end
        len
    end
end

@inline function unsafe_load_u64(v::AbstractVector{UInt8}, offset)
    off = firstindex(v) - 1 + offset
    ltoh(reinterpret(UInt64, ntuple(idx -> @inbounds(v[off + idx]), Val{8}())))
end

@inline function unsafe_load_u32(v::AbstractVector{UInt8}, offset)
    off = firstindex(v) - 1 + offset
    ltoh(reinterpret(UInt32, ntuple(idx -> @inbounds(v[off + idx]), Val{4}())))
end

# Classifications of string
    # 0: neither valid ASCII nor UTF-8
    # 1: valid ASCII
    # 2: valid UTF-8
function byte_string_classify(bytes::AbstractVector{UInt8})
    n, all_ascii = n_valid_utf8_bytes(bytes)
    all_ascii && return 1
    return n == length(bytes) ? 2 : 0
end
byte_string_classify(s::AbstractString) = byte_string_classify(codeunits(s))

isvalid(::Type{String}, bytes::AbstractVector{UInt8}) = first(@inline n_valid_utf8_bytes(bytes)) == length(bytes)
isvalid(::Type{String}, s::AbstractString) = @inline isvalid(String, codeunits(s))

# Type assert for inference when `s` is abstract, to reduce invalidations
@inline isvalid(s::AbstractString) = (@inline isvalid(String, codeunits(s)))::Bool

is_valid_continuation(c) = c & 0xc0 == 0x80

## required core functionality ##

@inline function iterate(s::Union{String, StringView}, i::Int=firstindex(s))
    (i % UInt) - 1 < ncodeunits(s) || return nothing
    b = @inbounds codeunit(s, i)
    u = UInt32(b) << 24
    between(b, 0x80, 0xf7) || return reinterpret(Char, u), i+1
    return @noinline iterate_continued(s, i, u)
end

# duck-type s so that external UTF-8 string packages like StringViews can hook in
function iterate_continued(s, i::Int, u::UInt32)
    @label begin
        u < 0xc0000000 && (i += 1; break)
        n = ncodeunits(s)
        # first continuation byte
        (i += 1) > n && break
        @inbounds b = codeunit(s, i)
        b & 0xc0 == 0x80 || break
        u |= UInt32(b) << 16
        # second continuation byte
        ((i += 1) > n) | (u < 0xe0000000) && break
        @inbounds b = codeunit(s, i)
        b & 0xc0 == 0x80 || break
        u |= UInt32(b) << 8
        # third continuation byte
        ((i += 1) > n) | (u < 0xf0000000) && break
        @inbounds b = codeunit(s, i)
        b & 0xc0 == 0x80 || break
        u |= UInt32(b); i += 1
    end
    return reinterpret(Char, u), i
end

@propagate_inbounds function getindex(s::Union{String, StringView}, i::Int)
    b = codeunit(s, i)
    u = UInt32(b) << 24
    between(b, 0x80, 0xf7) || return reinterpret(Char, u)
    return getindex_continued(s, i, u)
end

# duck-type s so that external UTF-8 string packages like StringViews can hook in
function getindex_continued(s, i::Int, u::UInt32)
    @label begin
        if u < 0xc0000000
            # called from `getindex` which checks bounds
            @inbounds isvalid(s, i) && break
            string_index_err(s, i)
        end
        n = ncodeunits(s)

        (i += 1) > n && break
        @inbounds b = codeunit(s, i) # cont byte 1
        b & 0xc0 == 0x80 || break
        u |= UInt32(b) << 16

        ((i += 1) > n) | (u < 0xe0000000) && break
        @inbounds b = codeunit(s, i) # cont byte 2
        b & 0xc0 == 0x80 || break
        u |= UInt32(b) << 8

        ((i += 1) > n) | (u < 0xf0000000) && break
        @inbounds b = codeunit(s, i) # cont byte 3
        b & 0xc0 == 0x80 || break
        u |= UInt32(b)
    end
    return reinterpret(Char, u)
end

function getindex(s::Union{String, StringView}, r::AbstractUnitRange{<:Integer})
    span = (Int(first(r))::Int):(Int(last(r)))::Int
    return s[span]
end

@inline function getindex(s::String, r::UnitRange{Int})
    isempty(r) && return ""
    i, j = first(r), last(r)
    @boundscheck begin
        checkbounds(s, r)
        @inbounds isvalid(s, i) || string_index_err(s, i)
        @inbounds isvalid(s, j) || string_index_err(s, j)
    end
    # Safety: The boundscheck checked r is inbounds in s,
    # and since we also checked r is not empty, j must be inbounds in s
    j = @inbounds nextind(s, j) - 1
    n = (j - i + 1) % UInt
    ss = _string_n(n)
    GC.@preserve s ss unsafe_copyto!(pointer(ss), pointer(s, i), n)
    return ss
end

# nothrow because we know the start and end indices are valid
@assume_effects :nothrow function length(s::String)
    return length_continued(s, 1, ncodeunits(s), ncodeunits(s))
end

function length(s::StringView)
    return length_continued(s, 1, ncodeunits(s), ncodeunits(s))
end

# effects needed because @inbounds
@assume_effects :consistent :effect_free @inline function length(s::String, i::Int, j::Int)
    _length(s, i, j)
end

@inline function length(s::StringView, i::Int, j::Int)
    _length(s, i, j)
end

@inline function _length(s::Union{String, StringView}, i::Int, j::Int)
    @boundscheck begin
        0 < i ≤ ncodeunits(s)+1 || throw(BoundsError(s, i))
        0 ≤ j < ncodeunits(s)+1 || throw(BoundsError(s, j))
    end
    j < i && return 0
    @inbounds i, k = thisind(s, i), i
    c = j - i + (i == k)
    @inbounds length_continued(s, i, j, c)
end

@assume_effects :terminates_globally @propagate_inbounds function length_continued(s::String, i::Int, n::Int, c::Int)
    _length_continued(s, i, n, c)
end

@propagate_inbounds function length_continued(s::StringView, i::Int, n::Int, c::Int)
    _length_continued(s, i, n, c)
end


@propagate_inbounds function _length_continued(s::Union{String, StringView}, i::Int, n::Int, c::Int)
    i < n || return c
    b = codeunit(s, i)
    while true
        while true
            (i += 1) ≤ n || return c
            0xc0 ≤ b ≤ 0xf7 && break
            b = codeunit(s, i)
        end
        l = b
        b = codeunit(s, i) # cont byte 1
        c -= (x = b & 0xc0 == 0x80)
        x & (l ≥ 0xe0) || continue

        (i += 1) ≤ n || return c
        b = codeunit(s, i) # cont byte 2
        c -= (x = b & 0xc0 == 0x80)
        x & (l ≥ 0xf0) || continue

        (i += 1) ≤ n || return c
        b = codeunit(s, i) # cont byte 3
        c -= (b & 0xc0 == 0x80)
    end
end

## overload methods for efficiency ##

isvalid(s::String, i::Int) = checkbounds(Bool, s, i) && thisind(s, i) == i

# `isascii(::AbstractVector)` reduces to `@inbounds codeunit(::String, ::Int)`, total.
isascii(s::String) = @assume_effects :nothrow :foldable isascii(codeunits(s))

# don't assume effects for general integers since we cannot know their implementation
@assume_effects :foldable repeat(c::Char, r::BitInteger) = @invoke repeat(c::Char, r::Integer)

"""
    repeat(c::AbstractChar, r::Integer)::String

Repeat a character `r` times. This can equivalently be accomplished by calling
[`c^r`](@ref :^(::Union{AbstractString, AbstractChar}, ::Integer)).

# Examples
```jldoctest
julia> repeat('A', 3)
"AAA"
```
"""
function repeat(c::AbstractChar, r::Integer)
    r < 0 && throw(ArgumentError(LazyString("can't repeat a character ", r, " times")))
    r = UInt(r)::UInt
    c = Char(c)::Char
    r == 0 && return ""
    u = bswap(reinterpret(UInt32, c))
    n = 4 - (leading_zeros(u | 0xff) >> 3)
    r > typemax(UInt) ÷ UInt(n) && throw(OutOfMemoryError())
    s = _string_n(n*r)
    p = pointer(s)
    GC.@preserve s if n == 1
        memset(p, u % UInt8, r)
    elseif n == 2
        p16 = reinterpret(Ptr{UInt16}, p)
        for i = 1:r
            unsafe_store!(p16, u % UInt16, i)
        end
    elseif n == 3
        b1 = (u >> 0) % UInt8
        b2 = (u >> 8) % UInt8
        b3 = (u >> 16) % UInt8
        for i = 0:r-1
            unsafe_store!(p, b1, 3i + 1)
            unsafe_store!(p, b2, 3i + 2)
            unsafe_store!(p, b3, 3i + 3)
        end
    elseif n == 4
        p32 = reinterpret(Ptr{UInt32}, p)
        for i = 1:r
            unsafe_store!(p32, u, i)
        end
    end
    return s
end
