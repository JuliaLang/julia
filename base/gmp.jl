# This file is a part of Julia. License is MIT: https://julialang.org/license

module GMP

export BigInt

import .Base: *, *%, +, +%, -, -%, /, <, <<, >>, >>>, <=, ==, >, >=, ^, ~, &, |, xor,
             binomial, cmp, convert, div, divrem, factorial, cld, fld, gcd, gcdx, lcm, mod,
             ndigits, promote_rule, rem, show, isqrt, string, powermod, sum, prod,
             trailing_zeros, trailing_ones, count_ones, count_zeros, tryparse_internal,
             invmod, _prevpow2, _nextpow2, ndigits0zpb,
             widen, signed, unsafe_trunc, iszero, isone, big, flipsign, signbit,
             sign, isodd, iseven, digits!, hash, hash_integer, top_set_bit, exponent,
             ispositive, isnegative, clamp

import Core: Signed, Float16, Float32, Float64

using .Base: IEEEFloat, uinttype, exponent_bias, exponent_max, significand_mask, ieee754_representation
using .Base.Rounding: rounds_to_nearest, rounds_away_from_zero, tie_breaker_is_to_even,
    tie_breaker_rounds_away_from_zero

if Clong == Int32
    const ClongMax = Union{Int8, Int16, Int32}
    const CulongMax = Union{UInt8, UInt16, UInt32}
else
    const ClongMax = Union{Int8, Int16, Int32, Int64}
    const CulongMax = Union{UInt8, UInt16, UInt32, UInt64}
end
const CdoubleMax = Union{Float16, Float32, Float64}

import .Base.Libc.Libdl: LazyLibrary, LazyLibraryCallback, BundledLazyLibraryPath

# Sets up GMP when `libgmp` is first loaded
struct GMPOnLoad <: LazyLibraryCallback end

# Needed by GMP and MPFR on Windows
const libgcc_s = LazyLibrary(
    BundledLazyLibraryPath(Sys.ARCH === :x86_64 ? "libgcc_s_seh-1.dll" : "libgcc_s_sjlj-1.dll"))

const libgmp = LazyLibrary(
    if Sys.iswindows()
        BundledLazyLibraryPath("libgmp-10.dll")
    elseif Sys.isapple()
        BundledLazyLibraryPath("libgmp.10.dylib")
    else
        BundledLazyLibraryPath("libgmp.so.10")
    end,
    dependencies = if Sys.iswindows() && Sys.WORD_SIZE == 32
        LazyLibrary[libgcc_s]
    else
        LazyLibrary[]
    end,
    on_load_callback = GMPOnLoad()
)

_version() = unsafe_string(unsafe_load(cglobal((:__gmp_version, libgmp), Ptr{Cchar})))
version() = VersionNumber(_version())
major_version() = _version()[1]
bits_per_limb() = Int(unsafe_load(cglobal((:__gmp_bits_per_limb, libgmp), Cint)))

"""
    ALLOC_OVERFLOW_FUNCTION

A reference that holds a boolean, if true, indicating julia is linked with a patched GMP that
does not abort on huge allocation and throws OutOfMemoryError instead.
"""
const ALLOC_OVERFLOW_FUNCTION = Ref(false)

function (::GMPOnLoad)()
    try
        # While Julia is built, the first load is what defines the version constants below
        if @isdefined(BITS_PER_LIMB) && (major_version() != MAJOR_VERSION || bits_per_limb() != BITS_PER_LIMB)
            msg = """The dynamically loaded GMP library (v\"$(version())\" with __gmp_bits_per_limb == $(bits_per_limb()))
                     does not correspond to the compile time version (v\"$VERSION\" with __gmp_bits_per_limb == $BITS_PER_LIMB).
                     Please rebuild Julia."""
            bits_per_limb() != BITS_PER_LIMB ? @error(msg) : @warn(msg)
        end

        @ccall libgmp.__gmp_set_memory_functions(
            cglobal(:jl_gc_counted_malloc)::Ptr{Cvoid},
            cglobal(:jl_gc_counted_realloc_with_old_size)::Ptr{Cvoid},
            cglobal(:jl_gc_counted_free_with_size)::Ptr{Cvoid})::Cvoid
    catch ex
        Base.showerror_nostdio(ex, "WARNING: Error during initialization of module GMP")
    end
    # This only works with a patched version of GMP, ignore otherwise
    try
        @ccall libgmp.__gmp_set_alloc_overflow_function(
            cglobal(:jl_throw_out_of_memory_error)::Ptr{Cvoid})::Cvoid
        ALLOC_OVERFLOW_FUNCTION[] = true
    catch ex
        # ErrorException("ccall: could not find function...")
        if typeof(ex) != ErrorException
            rethrow()
        end
    end
    return nothing
end

const VERSION = version()
const MAJOR_VERSION = major_version()
const BITS_PER_LIMB = bits_per_limb()

# GMP's mp_limb_t is by default a typedef of `unsigned long`, but can also be configured to be either
# `unsigned int` or `unsigned long long int`. The correct unsigned type is here named Limb, and must
# be used whenever mp_limb_t is in the signature of ccall'ed GMP functions.
if BITS_PER_LIMB == 32
    const Limb = UInt32
    const SLimbMax = Union{Int8, Int16, Int32}
    const ULimbMax = Union{UInt8, UInt16, UInt32}
elseif BITS_PER_LIMB == 64
    const Limb = UInt64
    const SLimbMax = Union{Int8, Int16, Int32, Int64}
    const ULimbMax = Union{UInt8, UInt16, UInt32, UInt64}
else
    error("GMP: cannot determine the type mp_limb_t (__gmp_bits_per_limb == $BITS_PER_LIMB)")
end

"""
    BigInt <: Signed

Arbitrary precision integer type.
"""
mutable struct BigInt <: Signed
    alloc::Cint
    size::Cint
    d::Ptr{Limb}

    function BigInt(; nbits::Integer=0)
        b = MPZ.init2!(new(), nbits)
        finalizer(cglobal((:__gmpz_clear, libgmp)), b)
        return b
    end
end

"""
    BigInt(x)

Create an arbitrary precision integer. `x` may be an `Int` (or anything that can be
converted to an `Int`). The usual mathematical operators are defined for this type, and
results are promoted to a [`BigInt`](@ref).

Instances can be constructed from strings via [`parse`](@ref), or using the `big`
string literal.

# Examples
```jldoctest
julia> parse(BigInt, "42")
42

julia> big"313"
313

julia> BigInt(10)^19
10000000000000000000
```
"""
BigInt(x)

function __init__()
    ZERO.alloc, ZERO.size, ZERO.d = 0, 0, C_NULL
    ONE.alloc, ONE.size, ONE.d = 1, 1, pointer(_ONE)
end


module MPZ
# wrapping of libgmp functions
# - "output parameters" are labeled x, y, z, and are returned when appropriate
# - constant input parameters are labeled a, b, c
# - a method modifying its input has a "!" appended to its name, according to Julia's conventions
# - some convenient methods are added (in addition to the pure MPZ ones), e.g. `add(a, b) = add!(BigInt(), a, b)`
#   and `add!(x, a) = add!(x, x, a)`.
using ..GMP: BigInt, Limb, BITS_PER_LIMB, libgmp

const mpz_t = Ref{BigInt}
const bitcnt_t = Culong

# Calls that may take time proportional to their operands are `gc_safe`, so that a collection
# does not wait for them; constant-time ones skip the GC state transitions.
gmpz(op::Symbol) = Expr(:., GlobalRef(MPZ, :libgmp), QuoteNode(Symbol(:__gmpz_, op)))

init!(x::BigInt) = (@ccall libgmp.__gmpz_init(x::mpz_t)::Cvoid; x)
init2!(x::BigInt, a) = (@ccall libgmp.__gmpz_init2(x::mpz_t, a::bitcnt_t)::Cvoid; x)

realloc2!(x, a) = (@ccall gc_safe=true libgmp.__gmpz_realloc2(x::mpz_t, a::bitcnt_t)::Cvoid; x)
realloc2(a) = realloc2!(BigInt(), a)

sizeinbase(a::BigInt, b) = Int(@ccall libgmp.__gmpz_sizeinbase(a::mpz_t, b::Cint)::Csize_t)

for (op, nbits) in (:add => :(BITS_PER_LIMB*(1 + max(abs(a.size), abs(b.size)))),
                    :sub => :(BITS_PER_LIMB*(1 + max(abs(a.size), abs(b.size)))),
                    :mul => 0, :fdiv_q => 0, :tdiv_q => 0, :cdiv_q => 0,
                    :fdiv_r => 0, :tdiv_r => 0, :cdiv_r => 0,
                    :gcd => 0, :lcm => 0, :and => 0, :ior => 0, :xor => 0)
    op! = Symbol(op, :!)
    @eval begin
        $op!(x::BigInt, a::BigInt, b::BigInt) = (@ccall gc_safe=true $(gmpz(op))(x::mpz_t, a::mpz_t, b::mpz_t)::Cvoid; x)
        $op(a::BigInt, b::BigInt) = $op!(BigInt(nbits=$nbits), a, b)
        $op!(x::BigInt, b::BigInt) = $op!(x, x, b)
    end
end

invert!(x::BigInt, a::BigInt, b::BigInt) =
    @ccall gc_safe=true libgmp.__gmpz_invert(x::mpz_t, a::mpz_t, b::mpz_t)::Cint
invert!(x::BigInt, b::BigInt) = invert!(x, x, b)
invert(a::BigInt, b::BigInt) = (ret=BigInt(); invert!(ret, a, b); ret)

for op in (:add_ui, :sub_ui, :mul_ui, :mul_2exp, :fdiv_q_2exp, :pow_ui, :bin_ui)
    op! = Symbol(op, :!)
    @eval begin
        $op!(x::BigInt, a::BigInt, b) = (@ccall gc_safe=true $(gmpz(op))(x::mpz_t, a::mpz_t, b::Culong)::Cvoid; x)
        $op(a::BigInt, b) = $op!(BigInt(), a, b)
        $op!(x::BigInt, b) = $op!(x, x, b)
    end
end

ui_sub!(x::BigInt, a, b::BigInt) = (@ccall gc_safe=true libgmp.__gmpz_ui_sub(x::mpz_t, a::Culong, b::mpz_t)::Cvoid; x)
ui_sub(a, b::BigInt) = ui_sub!(BigInt(), a, b)

for op in (:scan1, :scan0)
    # when there is no meaningful answer, ccall returns typemax(Culong), where Culong can
    # be UInt32 (Windows) or UInt64; we return -1 in this case for all architectures
    @eval $op(a::BigInt, b) = Int(signed(@ccall gc_safe=true $(gmpz(op))(a::mpz_t, b::Culong)::Culong))
end

mul_si!(x::BigInt, a::BigInt, b) = (@ccall gc_safe=true libgmp.__gmpz_mul_si(x::mpz_t, a::mpz_t, b::Clong)::Cvoid; x)
mul_si(a::BigInt, b) = mul_si!(BigInt(), a, b)
mul_si!(x::BigInt, b) = mul_si!(x, x, b)

for op in (:neg, :com, :sqrt, :set)
    op! = Symbol(op, :!)
    @eval begin
        $op!(x::BigInt, a::BigInt) = (@ccall gc_safe=true $(gmpz(op))(x::mpz_t, a::mpz_t)::Cvoid; x)
        $op(a::BigInt) = $op!(BigInt(), a)
    end
    op === :set && continue # MPZ.set!(x) would make no sense
    @eval $op!(x::BigInt) = $op!(x, x)
end

for (op, T, safe) in ((:fac_ui, Culong, true), (:set_ui, Culong, false), (:set_si, Clong, false), (:set_d, Cdouble, false))
    op! = Symbol(op, :!)
    @eval begin
        $op!(x::BigInt, a) = (@ccall gc_safe=$safe $(gmpz(op))(x::mpz_t, a::$T)::Cvoid; x)
        $op(a) = $op!(BigInt(), a)
    end
end

popcount(a::BigInt) = Int(signed(@ccall gc_safe=true libgmp.__gmpz_popcount(a::mpz_t)::Culong))

mpn_popcount(d::Ptr{Limb}, s::Integer) = Int(@ccall gc_safe=true libgmp.__gmpn_popcount(d::Ptr{Limb}, s::Csize_t)::Culong)
mpn_popcount(a::BigInt) = mpn_popcount(a.d, abs(a.size))

function tdiv_qr!(x::BigInt, y::BigInt, a::BigInt, b::BigInt)
    @ccall gc_safe=true libgmp.__gmpz_tdiv_qr(x::mpz_t, y::mpz_t, a::mpz_t, b::mpz_t)::Cvoid
    x, y
end
tdiv_qr(a::BigInt, b::BigInt) = tdiv_qr!(BigInt(), BigInt(), a, b)

powm!(x::BigInt, a::BigInt, b::BigInt, c::BigInt) =
    (@ccall gc_safe=true libgmp.__gmpz_powm(x::mpz_t, a::mpz_t, b::mpz_t, c::mpz_t)::Cvoid; x)
powm(a::BigInt, b::BigInt, c::BigInt) = powm!(BigInt(), a, b, c)
powm!(x::BigInt, b::BigInt, c::BigInt) = powm!(x, x, b, c)

function gcdext!(x::BigInt, y::BigInt, z::BigInt, a::BigInt, b::BigInt)
    @ccall gc_safe=true libgmp.__gmpz_gcdext(x::mpz_t, y::mpz_t, z::mpz_t, a::mpz_t, b::mpz_t)::Cvoid
    x, y, z
end
gcdext(a::BigInt, b::BigInt) = gcdext!(BigInt(), BigInt(), BigInt(), a, b)

cmp(a::BigInt, b::BigInt) = Int(@ccall gc_safe=true libgmp.__gmpz_cmp(a::mpz_t, b::mpz_t)::Cint)
cmp_si(a::BigInt, b) = Int(@ccall libgmp.__gmpz_cmp_si(a::mpz_t, b::Clong)::Cint)
cmp_ui(a::BigInt, b) = Int(@ccall libgmp.__gmpz_cmp_ui(a::mpz_t, b::Culong)::Cint)
cmp_d(a::BigInt, b) = Int(@ccall libgmp.__gmpz_cmp_d(a::mpz_t, b::Cdouble)::Cint)

mpn_cmp(a::Ptr{Limb}, b::Ptr{Limb}, c) = @ccall gc_safe=true libgmp.__gmpn_cmp(a::Ptr{Limb}, b::Ptr{Limb}, c::Clong)::Cint
mpn_cmp(a::BigInt, b::BigInt, c) = mpn_cmp(a.d, b.d, c)

get_str!(x, a, b::BigInt) = (@ccall gc_safe=true libgmp.__gmpz_get_str(x::Ptr{Cchar}, a::Cint, b::mpz_t)::Ptr{Cchar}; x)
set_str!(x::BigInt, a, b) = Int(@ccall gc_safe=true libgmp.__gmpz_set_str(x::mpz_t, a::Ptr{UInt8}, b::Cint)::Cint)
get_d(a::BigInt) = @ccall libgmp.__gmpz_get_d(a::mpz_t)::Cdouble

function export!(a::AbstractVector{T}, n::BigInt; order::Integer=-1, nails::Integer=0, endian::Integer=0) where {T<:Base.BitInteger}
    stride(a, 1) == 1 || throw(ArgumentError("a must have stride 1"))
    ndigits = cld(sizeinbase(n, 2), 8*sizeof(T) - nails)
    length(a) < ndigits && resize!(a, ndigits)
    fill!(a, zero(T))
    count = Ref{Csize_t}()
    @ccall gc_safe=true libgmp.__gmpz_export(
        a::Ptr{T}, count::Ref{Csize_t}, order::Cint, sizeof(T)::Csize_t, endian::Cint, nails::Csize_t, n::mpz_t)::Ptr{T}
    @assert count[] ≤ length(a) "count[] > length(a)"
    return a, Int(count[])
end

limbs_write!(x::BigInt, a) = @ccall gc_safe=true libgmp.__gmpz_limbs_write(x::mpz_t, a::Clong)::Ptr{Limb}
limbs_finish!(x::BigInt, a) = @ccall gc_safe=true libgmp.__gmpz_limbs_finish(x::mpz_t, a::Clong)::Cvoid

setbit!(x, a) = (@ccall gc_safe=true libgmp.__gmpz_setbit(x::mpz_t, a::bitcnt_t)::Cvoid; x)
tstbit(a::BigInt, b) = (@ccall gc_safe=true libgmp.__gmpz_tstbit(a::mpz_t, b::bitcnt_t)::Cint) % Bool

end # module MPZ

const ZERO = BigInt()
const ONE  = BigInt()
const _ONE = Limb[1]

widen(::Type{Int128})  = BigInt
widen(::Type{UInt128}) = BigInt
widen(::Type{BigInt})  = BigInt

signed(x::BigInt) = x

BigInt(x::BigInt) = x
Signed(x::BigInt) = x

function tryparse_internal(::Type{BigInt}, s::AbstractString, startpos::Int, endpos::Int, base_::Integer, raise::Bool)
    # don't make a copy in the common case where we are parsing a whole String
    bstr = startpos == firstindex(s) && endpos == lastindex(s) ? String(s) : String(SubString(s,startpos,endpos))

    sgn, base, i = Base.parseint_preamble(true,Int(base_),bstr,firstindex(bstr),ncodeunits(bstr))
    if sgn == 0
        raise && throw(ArgumentError("input string is empty or only contains whitespace"))
        return nothing
    end
    if !(2 <= base <= 62)
        raise && throw(ArgumentError("invalid base: base must be 2 ≤ base ≤ 62, got $base"))
        return nothing
    end
    if i == 0
        raise && throw(ArgumentError("premature end of integer: $(repr(bstr))"))
        return nothing
    end
    # GMP checks the digits, but skips whitespace between them, accepts another sign and stops
    # at a NUL. So make sure that none of these is left, except for whitespace at the end.
    j = Base.skipspace_back(bstr, i, ncodeunits(bstr))
    valid = i <= j
    for k in i:j # without an early exit, so that it vectorizes
        valid &= UInt8('0') <= @inbounds(codeunit(bstr, k)) <= UInt8('z')
    end
    z = BigInt()
    err = -1
    if valid
        str = j == ncodeunits(bstr) ? bstr : bstr[1:j]
        err = GC.@preserve str MPZ.set_str!(z, pointer(str, i), base)
    end
    if err != 0
        raise && throw(ArgumentError("invalid BigInt: $(repr(bstr))"))
        return nothing
    end
    flipsign!(z, sgn)
end

BigInt(x::Union{Clong,Int32}) = MPZ.set_si(x)
BigInt(x::Union{Culong,UInt32}) = MPZ.set_ui(x)
BigInt(x::Bool) = BigInt(UInt(x))

unsafe_trunc(::Type{BigInt}, x::Union{Float16,Float32,Float64}) = MPZ.set_d(x)

function BigInt(x::Float64)
    isinteger(x) || throw(InexactError(:BigInt, BigInt, x))
    unsafe_trunc(BigInt,x)
end

BigInt(x::Float16) = BigInt(Float64(x))
BigInt(x::Float32) = BigInt(Float64(x))

function BigInt(x::Integer)
    # On 64-bit Windows, `Clong` is `Int32`, not `Int64`, so construction of
    # `Int64` constants, e.g. `BigInt(3)`, uses this method.
    isbits(x) && typemin(Clong) <= x <= typemax(Clong) && return BigInt((x % Clong)::Clong)
    nd = ndigits(x, base=2)
    z = MPZ.realloc2(nd)
    ux = unsigned(x < 0 ? -%(x) : x)
    size = 0
    limbnbits = sizeof(Limb) << 3
    while nd > 0
        size += 1
        unsafe_store!(z.d, ux % Limb, size)
        ux >>= limbnbits
        nd -= limbnbits
    end
    z.size = x < 0 ? -size : size
    z
end


rem(x::BigInt, ::Type{Bool}) = !iszero(x) & unsafe_load(x.d) % Bool # never unsafe here

rem(x::BigInt, ::Type{T}) where T<:Union{SLimbMax,ULimbMax} =
    iszero(x) ? zero(T) : flipsign(unsafe_load(x.d) % T, x.size)

function rem(x::BigInt, ::Type{T}) where T<:Union{Base.BitUnsigned,Base.BitSigned}
    u = zero(T)
    for l = 1:min(abs(x.size), cld(sizeof(T), sizeof(Limb)))
        u += (unsafe_load(x.d, l) % T) << ((sizeof(Limb)<<3)*(l-1))
    end
    flipsign(u, x.size)
end

rem(x::Integer, ::Type{BigInt}) = BigInt(x)

clamp(x, ::Type{BigInt}) = convert(BigInt, x)

isodd(x::BigInt) = MPZ.tstbit(x, 0)
iseven(x::BigInt) = !isodd(x)

function (::Type{T})(x::BigInt) where T<:Base.BitUnsigned
    if sizeof(T) < sizeof(Limb)
        convert(T, convert(Limb,x))
    else
        0 <= x.size <= cld(sizeof(T),sizeof(Limb)) || throw(InexactError(nameof(T), T, x))
        x % T
    end
end

function (::Type{T})(x::BigInt) where T<:Base.BitSigned
    n = abs(x.size)
    if sizeof(T) < sizeof(Limb)
        SLimb = typeof(Signed(one(Limb)))
        convert(T, convert(SLimb, x))
    else
        0 <= n <= cld(sizeof(T),sizeof(Limb)) || throw(InexactError(nameof(T), T, x))
        y = x % T
        ispositive(x) ⊻ (y > 0) && throw(InexactError(nameof(T), T, x)) # catch overflow
        y
    end
end

# Correctly rounded conversion to `T` under any rounding mode. The result is computed
# directly from the limbs of `x` so that only a single rounding step ever happens.
function (::Type{T})(x::BigInt, r::RoundingMode) where T<:IEEEFloat
    xsize = abs(x.size)
    xsize == 0 && return zero(T)
    sb = isnegative(x)
    top = unsafe_load(x.d, xsize)
    s = top_set_bit(top)
    nbits = s + (xsize - 1) * BITS_PER_LIMB # abs(x) is in [2^(nbits-1), 2^nbits)
    if nbits > exponent_max(T) + 1
        # abs(x) ≥ 2^(exponent_max(T) + 1), which is beyond the finite range of T
        overflow = rounds_to_nearest(r)::Bool || rounds_away_from_zero(r, sb)::Bool
        u = overflow ? ieee754_representation(T, sb, Val(:inf)) : ieee754_representation(T, sb, Val(:omega))
        return reinterpret(T, u)
    end
    # Left-align the leading bits of abs(x) in the window m, and track whether any lower
    # bit is set. The window holds at least precision(T) + 1 bits and at least one limb.
    W = promote_type(Limb, uinttype(T))
    wbits = 8 * sizeof(W)
    m = top % W
    filled = s
    i = xsize - 1
    while i > 0 && filled + BITS_PER_LIMB <= wbits
        m = m << BITS_PER_LIMB | unsafe_load(x.d, i)
        filled += BITS_PER_LIMB
        i -= 1
    end
    sticky = false
    if i > 0 && filled < wbits
        l = unsafe_load(x.d, i)
        k = wbits - filled
        m = m << k | l >> (BITS_PER_LIMB - k)
        sticky = l << k != 0
        filled = wbits
        i -= 1
    end
    while !sticky && i > 0
        sticky = unsafe_load(x.d, i) != 0
        i -= 1
    end
    m <<= wbits - filled
    # round the leading precision(T) bits of m, using the bits below them
    p = precision(T)
    q = m >> (wbits - p)
    rest = m << p
    round_bit = rest >> (wbits - 1) != 0
    sticky |= rest << 1 != 0
    incr = if rounds_to_nearest(r)
        tie_up = tie_breaker_is_to_even(r) ? isodd(q) : tie_breaker_rounds_away_from_zero(r, sb)
        round_bit & (sticky | tie_up)
    else
        rounds_away_from_zero(r, sb)::Bool & (round_bit | sticky)
    end
    # a carry out of the significand correctly bumps the exponent, possibly up to infinity
    signif = q % uinttype(T) & significand_mask(T)
    u = ieee754_representation(T, sb, nbits - 1 + exponent_bias(T), signif) + incr
    return reinterpret(T, u)
end

Float64(n::BigInt) = Float64(n, RoundNearest)
Float32(n::BigInt) = Float32(n, RoundNearest)
Float16(n::BigInt) = Float16(n, RoundNearest)

promote_rule(::Type{BigInt}, ::Type{<:Integer}) = BigInt

"""
    big(x)

Convert a number to a maximum precision representation (typically [`BigInt`](@ref) or
`BigFloat`). See [`BigFloat`](@ref BigFloat(::Any, rounding::RoundingMode)) for
information about some pitfalls with floating-point numbers.

!!! note "big(x::BigFloat)"
    Unlike `BigFloat(x)`, `big(x)` is a no-op when `x` is already a `BigFloat`,
    ie. when doing `x = big(x)`, the precision of `x` remains unchanged even if the
    current `BigFloat` precision is different.
    ```
"""
function big end

big(::Type{<:Integer})  = BigInt
big(::Type{<:Rational}) = Rational{BigInt}

big(n::Integer) = convert(BigInt, n)

# Binary ops
for (fJ, fC) in ((:+, :add), (:-,:sub), (:*, :mul),
                 (:+%, :add), (:-%,:sub), (:*%, :mul),
                 (:mod, :fdiv_r), (:rem, :tdiv_r),
                 (:gcd, :gcd), (:lcm, :lcm),
                 (:&, :and), (:|, :ior), (:xor, :xor))
    @eval begin
        ($fJ)(x::BigInt, y::BigInt) = MPZ.$fC(x, y)
    end
end

for (r, f) in ((RoundToZero, :tdiv_q),
               (RoundDown, :fdiv_q),
               (RoundUp, :cdiv_q))
    @eval div(x::BigInt, y::BigInt, ::typeof($r)) = MPZ.$f(x, y)
end

# For compat only. Remove in 2.0.
div(x::BigInt, y::BigInt) = div(x, y, RoundToZero)
fld(x::BigInt, y::BigInt) = div(x, y, RoundDown)
cld(x::BigInt, y::BigInt) = div(x, y, RoundUp)

/(x::BigInt, y::BigInt) = float(x)/float(y)

function invmod(x::BigInt, y::BigInt)
    z = zero(BigInt)
    ya = abs(y)
    if ya == 1
        return z
    end
    if (y==0 || MPZ.invert!(z, x, ya) == 0)
        throw(DomainError(y))
    end
    # GMP always returns a positive inverse; we instead want to
    # normalize such that div(z, y) == 0, i.e. we want a negative z
    # when y is negative.
    if y < 0
        MPZ.add!(z, y)
    end
    # The postcondition is: mod(z * x, y) == mod(big(1), y) && div(z, y) == 0
    return z
end

# More efficient commutative operations
for (fJ, fC) in ((:+, :add), (:*, :mul), (:&, :and), (:|, :ior), (:xor, :xor))
    fC! = Symbol(fC, :!)
    @eval begin
        ($fJ)(a::BigInt, b::BigInt, c::BigInt) = MPZ.$fC!(MPZ.$fC(a, b), c)
        ($fJ)(a::BigInt, b::BigInt, c::BigInt, d::BigInt) = MPZ.$fC!(MPZ.$fC!(MPZ.$fC(a, b), c), d)
        ($fJ)(a::BigInt, b::BigInt, c::BigInt, d::BigInt, e::BigInt) =
            MPZ.$fC!(MPZ.$fC!(MPZ.$fC!(MPZ.$fC(a, b), c), d), e)
    end
end

# Basic arithmetic without promotion
+(x::BigInt, c::CulongMax) = MPZ.add_ui(x, c)
+(c::CulongMax, x::BigInt) = x + c

-(x::BigInt, c::CulongMax) = MPZ.sub_ui(x, c)
-(c::CulongMax, x::BigInt) = MPZ.ui_sub(c, x)

+(x::BigInt, c::ClongMax) = c < 0 ? -(x, -%(c % Culong)) : x + convert(Culong, c)
+(c::ClongMax, x::BigInt) = c < 0 ? -(x, -%(c % Culong)) : x + convert(Culong, c)
-(x::BigInt, c::ClongMax) = c < 0 ? +(x, -%(c % Culong)) : -(x, convert(Culong, c))
-(c::ClongMax, x::BigInt) = c < 0 ? -(x + -%(c % Culong)) : -(convert(Culong, c), x)

*(x::BigInt, c::CulongMax) = MPZ.mul_ui(x, c)
*(c::CulongMax, x::BigInt) = x * c
*(x::BigInt, c::ClongMax) = MPZ.mul_si(x, c)
*(c::ClongMax, x::BigInt) = x * c

/(x::BigInt, y::Union{ClongMax,CulongMax}) = float(x)/y
/(x::Union{ClongMax,CulongMax}, y::BigInt) = x/float(y)

# unary ops
(-)(x::BigInt) = MPZ.neg(x)
(-%)(x::BigInt) = MPZ.neg(x)
(~)(x::BigInt) = MPZ.com(x)

<<(x::BigInt, c::UInt) =
    c == 0 ? x : c > typemax(MPZ.bitcnt_t) ? shl_steps(x, c) : MPZ.mul_2exp(x, c)
>>(x::BigInt, c::UInt) =
    c == 0 ? x : c > typemax(MPZ.bitcnt_t) ? shr_steps(x, c) : MPZ.fdiv_q_2exp(x, c)
>>>(x::BigInt, c::UInt) = x >> c

# GMP counts bits in a `Culong`, which on Windows has fewer bits than a `UInt`, so a shift by a
# larger count takes several steps there.
function shl_steps(x::BigInt, c::UInt)
    iszero(x) && return x
    # the number of limbs is a `Cint`; GMP throws this error, too
    c ÷ BITS_PER_LIMB < typemax(Cint) || throw(OutOfMemoryError())
    step = typemax(MPZ.bitcnt_t)
    y = MPZ.mul_2exp(x, step)
    while (c -= step) > step
        MPZ.mul_2exp!(y, step)
    end
    return MPZ.mul_2exp!(y, c)
end
function shr_steps(x::BigInt, c::UInt)
    c = min(c, abs(x.size) % UInt * BITS_PER_LIMB) # this already shifts out all bits
    step = typemax(MPZ.bitcnt_t)
    y = MPZ.fdiv_q_2exp(x, min(c, step))
    while c > step
        c -= step
        MPZ.fdiv_q_2exp!(y, min(c, step))
    end
    return y
end

function trailing_zeros(x::BigInt)
    c = MPZ.scan1(x, 0)
    c == -1 && throw(DomainError(x, "`x` must be non-zero"))
    c
end

function trailing_ones(x::BigInt)
    c = MPZ.scan0(x, 0)
    c == -1 && throw(DomainError(x, "`x` must not be equal to -1"))
    c
end

function count_ones(x::BigInt)
    c = MPZ.popcount(x)
    c == -1 && throw(DomainError(x, "`x` cannot be negative"))
    c
end

# generic definition is not used to provide a better error message
function count_zeros(x::BigInt)
    c = MPZ.popcount(~x)
    c == -1 && throw(DomainError(x, "`x` must be negative"))
    c
end

"""
    count_ones_abs(x::BigInt)

Number of ones in the binary representation of abs(x).
"""
count_ones_abs(x::BigInt) = iszero(x) ? 0 : MPZ.mpn_popcount(x)

# all uses of _bit_magnitude MUST ensure at callsite that `x` is nonzero, otherwise it is UB
function _bit_magnitude(x::BigInt)
    n = abs(x.size)
    return n * sizeof(Limb) << 3 - leading_zeros(GC.@preserve x unsafe_load(x.d, n))
end

function exponent(x::BigInt)
    iszero(x) && throw(DomainError(x, "cannot be zero"))
    return _bit_magnitude(x) - 1
end

function top_set_bit(x::BigInt)
    isnegative(x) && throw(DomainError(x, "top_set_bit only supports negative arguments when they have type BitSigned."))
    iszero(x) && return 0
    return _bit_magnitude(x)
end

divrem(x::BigInt, y::BigInt,  ::typeof(RoundToZero) = RoundToZero) = MPZ.tdiv_qr(x, y)
divrem(x::BigInt, y::Integer, ::typeof(RoundToZero) = RoundToZero) = MPZ.tdiv_qr(x, BigInt(y))

cmp(x::BigInt, y::BigInt) = sign(MPZ.cmp(x, y))
cmp(x::BigInt, y::ClongMax) = sign(MPZ.cmp_si(x, y))
cmp(x::BigInt, y::CulongMax) = sign(MPZ.cmp_ui(x, y))
cmp(x::BigInt, y::Integer) = cmp(x, big(y))
cmp(x::Integer, y::BigInt) = -cmp(y, x)

cmp(x::BigInt, y::CdoubleMax) = isnan(y) ? -1 : sign(MPZ.cmp_d(x, y))
cmp(x::CdoubleMax, y::BigInt) = -cmp(y, x)

function isqrt(x::BigInt)
    isnegative(x) && throw(DomainError(x, "isqrt requires a nonnegative integer."))
    return MPZ.sqrt(x)
end

^(x::BigInt, y::Culong) = MPZ.pow_ui(x, y)

function bigint_pow(x::BigInt, y::Integer)
    x == 1 && return x
    x == -1 && return isodd(y) ? x : -x
    if y<0; throw(DomainError(y, "`y` cannot be negative.")); end
    @noinline throw1(y) =
        throw(OverflowError("exponent $y is too large and computation will overflow"))
    if y>typemax(Culong)
       x==0 && return x

       #At this point, x is not 1, 0 or -1 and it is not possible to use
       #gmpz_pow_ui to compute the answer. Note that the magnitude of the
       #answer is:
       #- at least 2^(2^32-1) ≈ 10^(1.3e9) (if Culong === UInt32).
       #- at least 2^(2^64-1) ≈ 10^(5.5e18) (if Culong === UInt64).
       #
       #Assume that the answer will definitely overflow.

       throw1(y)
    end
    return x^convert(Culong, y)
end

^(x::BigInt , y::BigInt ) = bigint_pow(x, y)
^(x::BigInt , y::Bool   ) = y ? x : one(x)
^(x::BigInt , y::Integer) = bigint_pow(x, y)
^(x::Integer, y::BigInt ) = bigint_pow(BigInt(x), y)
^(x::Bool   , y::BigInt ) = Base.power_by_squaring(x, y)

function powermod(x::BigInt, p::BigInt, m::BigInt)
    r = MPZ.powm(x, p, m)
    return m < 0 && r > 0 ? MPZ.add!(r, m) : r # choose sign consistent with mod(x^p, m)
end

powermod(x::Integer, p::Integer, m::BigInt) = powermod(big(x), big(p), m)

function gcdx(a::BigInt, b::BigInt)
    g, s, t = MPZ.gcdext(a, b)
    if t == 0
        # work around a difference in some versions of GMP
        if a == b
            return g, t, s
        elseif abs(a)==abs(b)
            return g, t, -s
        end
    end
    g, s, t
end

+(x::BigInt, y::BigInt, rest::BigInt...) = sum(tuple(x, y, rest...))
sum(arr::Union{AbstractArray{BigInt}, Tuple{BigInt, Vararg{BigInt}}}) =
    foldl(MPZ.add!, arr; init=BigInt(0))

function prod(arr::AbstractArray{BigInt})
    any(iszero, arr) && return zero(BigInt)
    _prod(arr, firstindex(arr), lastindex(arr))
end
function _prod(arr::AbstractArray{BigInt}, lo, hi)
    if hi - lo + 1 <= 16
        # compute first the needed number of bits for the result,
        # to avoid re-allocations
        nlimbs = 0
        for i in lo:hi
            nlimbs += abs(arr[i].size)
        end
        init = BigInt(; nbits=nlimbs*BITS_PER_LIMB)
        MPZ.set_si!(init, 1)
        for i in lo:hi
            MPZ.mul!(init, arr[i])
        end
        init
    else
        mid = (lo + hi) ÷ 2
        MPZ.mul!(_prod(arr, lo, mid), _prod(arr, mid+1, hi))
    end
end

factorial(n::BigInt) = !isnegative(n) ? MPZ.fac_ui(n) : throw(DomainError(n, "`n` must not be negative."))

function binomial(n::BigInt, k::Integer)
    k < 0 && return BigInt(0)
    k <= typemax(Culong) && return binomial(n, Culong(k))
    n < 0 && return isodd(k) ? -binomial(k - n - 1, k) : binomial(k - n - 1, k)
    κ = n - k
    κ < 0 && return BigInt(0)
    κ <= typemax(Culong) && return binomial(n, Culong(κ))
    throw(OverflowError("Computation would exceed memory"))
end
binomial(n::BigInt, k::Culong) = MPZ.bin_ui(n, k)

==(x::BigInt, y::BigInt) = cmp(x,y) == 0
==(x::BigInt, i::Integer) = cmp(x,i) == 0
==(i::Integer, x::BigInt) = cmp(x,i) == 0
==(x::BigInt, f::CdoubleMax) = isnan(f) ? false : cmp(x,f) == 0
==(f::CdoubleMax, x::BigInt) = isnan(f) ? false : cmp(x,f) == 0
iszero(x::BigInt) = x.size == 0
isone(x::BigInt) = x == Culong(1)

<=(x::BigInt, y::BigInt) = cmp(x,y) <= 0
<=(x::BigInt, i::Integer) = cmp(x,i) <= 0
<=(i::Integer, x::BigInt) = cmp(x,i) >= 0
<=(x::BigInt, f::CdoubleMax) = isnan(f) ? false : cmp(x,f) <= 0
<=(f::CdoubleMax, x::BigInt) = isnan(f) ? false : cmp(x,f) >= 0

<(x::BigInt, y::BigInt) = cmp(x,y) < 0
<(x::BigInt, i::Integer) = cmp(x,i) < 0
<(i::Integer, x::BigInt) = cmp(x,i) > 0
<(x::BigInt, f::CdoubleMax) = isnan(f) ? false : cmp(x,f) < 0
<(f::CdoubleMax, x::BigInt) = isnan(f) ? false : cmp(x,f) > 0
isnegative(x::BigInt) = x.size < 0
ispositive(x::BigInt) = x.size > 0

signbit(x::BigInt) = isnegative(x)
flipsign!(x::BigInt, y::Integer) = (signbit(y) && (x.size = -x.size); x)
flipsign( x::BigInt, y::Integer) = signbit(y) ? -x : x
function sign(x::BigInt)
    isnegative(x) && return -one(x)
    ispositive(x) && return one(x)
    return x
end

show(io::IO, x::BigInt) = print(io, string(x))

function string(n::BigInt; base::Integer = 10, pad::Integer = 1)
    base < 0 && return Base._base(Int(base), n, pad, (base>0) & (n.size<0))
    2 <= base <= 62 || throw(ArgumentError("base must be 2 ≤ base ≤ 62, got $base"))
    iszero(n) && pad < 1 && return ""
    nd1 = ndigits(n, base=base)
    nd  = max(nd1, pad)
    str = Base._string_n(nd + isnegative(n))
    GC.@preserve str begin
        p = pointer(str)
        MPZ.get_str!(p + nd - nd1, base, n)
        pad_len = nd - nd1
        if pad_len > 0
            Base.memset(p + isnegative(n), UInt8('0'), pad_len)
        end
        isnegative(n) && unsafe_store!(p, UInt8('-'))
    end
    return str
end

function digits!(a::AbstractVector{T}, n::BigInt; base::Integer = 10) where {T<:Integer}
    if base ≥ 2
        if base ≤ 62
            # fast path using mpz_get_str via string(n; base)
            s = codeunits(string(n; base))
            i, j = firstindex(a)-1, length(s)+1
            lasti = min(lastindex(a), firstindex(a) + length(s)-1 - isnegative(n))
            while i < lasti
                # base ≤ 36: 0-9, plus a-z for 10-35
                # base > 36: 0-9, plus A-Z for 10-35 and a-z for 36..61
                x = s[j -= 1]
                a[i += 1] = base ≤ 36 ? (x>0x39 ? x-0x57 : x-0x30) : (x>0x39 ? (x>0x60 ? x-0x3d : x-0x37) : x-0x30)
            end
            lasti = lastindex(a)
            while i < lasti; a[i+=1] = zero(T); end
            return isnegative(n) ? map!(-,a,a) : a
        elseif a isa StridedVector{<:Base.BitInteger} && stride(a,1) == 1 && ispow2(base) && base-1 ≤ typemax(T)
            # fast path using mpz_export
            origlen = length(a)
            _, writelen = MPZ.export!(a, n; nails = 8sizeof(T) - trailing_zeros(base))
            length(a) != origlen && resize!(a, origlen) # truncate to least-significant digits
            a[begin+writelen:end] .= zero(T)
            return isnegative(n) ? map!(-,a,a) : a
        end
    end
    return invoke(digits!, Tuple{typeof(a), Integer}, a, n; base) # slow generic fallback
end

function ndigits0zpb(x::BigInt, b::Integer)
    b < 2 && throw(DomainError(b, "`b` cannot be less than 2."))
    x.size == 0 && return 0 # for consistency with other ndigits0z methods
    if ispow2(b) && 2 <= b <= 62 # GMP assumes b is in this range
        MPZ.sizeinbase(x, b)
    else
        # non-base 2 mpz_sizeinbase might return an answer 1 too big
        # use property that log(b, x) < ndigits(x, base=b) <= log(b, x) + 1
        n = MPZ.sizeinbase(x, 2)
        lb = log2(b) # assumed accurate to <1ulp
        q,r = divrem(n,lb)
        iq = Int(q)
        maxerr = q*eps(lb) # maximum error in remainder
        if r-1.0 < maxerr
            abs(x) >= big(b)^iq ? iq+1 : iq
        elseif lb-r < maxerr
            abs(x) >= big(b)^(iq+1) ? iq+2 : iq+1
        else
            iq+1
        end
    end
end

# Fast paths for nextpow(2, x::BigInt)
# below, ONE is always left-shifted by at least one digit, so a new BigInt is
# allocated, which can be safely mutated
_prevpow2(x::BigInt) = -2 <= x <= 2 ? x : flipsign!(ONE << (ndigits(x, base=2) - 1), x)
_nextpow2(x::BigInt) = count_ones_abs(x) <= 1 ? x : flipsign!(ONE << ndigits(x, base=2), x)

Base.checked_abs(x::BigInt) = abs(x)
Base.checked_neg(x::BigInt) = -x
Base.checked_add(a::BigInt, b::BigInt) = a + b
Base.checked_sub(a::BigInt, b::BigInt) = a - b
Base.checked_mul(a::BigInt, b::BigInt) = a * b
Base.checked_div(a::BigInt, b::BigInt) = div(a, b)
Base.checked_rem(a::BigInt, b::BigInt) = rem(a, b)
Base.checked_fld(a::BigInt, b::BigInt) = fld(a, b)
Base.checked_mod(a::BigInt, b::BigInt) = mod(a, b)
Base.checked_cld(a::BigInt, b::BigInt) = cld(a, b)
Base.add_with_overflow(a::BigInt, b::BigInt) = a + b, false
Base.sub_with_overflow(a::BigInt, b::BigInt) = a - b, false
Base.mul_with_overflow(a::BigInt, b::BigInt) = a * b, false

# checked_pow doesn't follow the same promotion rules as the others, above.
Base.checked_pow(x::BigInt, p::Integer) = x^p
Base.checked_pow(x::Integer, p::BigInt) = x^p
Base.checked_pow(x::BigInt, p::BigInt) = x^p

Base.deepcopy_internal(x::BigInt, stackdict::IdDict) = get!(() -> MPZ.set(x), stackdict, x)::BigInt

if Limb === UInt64 === UInt
    # On 64 bit systems we can define
    # an optimized version for BigInt of hash_integer (used e.g. for Rational{BigInt}),
    # and of hash

    using .Base: HASH_SECRET, hash_bytes

    # UnsafeLimbView provides a safe iterator interface to BigInt limb data
    struct UnsafeLimbView <: AbstractVector{UInt8}
        bigint::BigInt
        start_byte::Int
        num_bytes::Int
    end

    function Base.size(view::UnsafeLimbView)
        return (view.num_bytes,)
    end

    function Base.getindex(view::UnsafeLimbView, i::Int)
        @boundscheck checkbounds(view, i)
        GC.@preserve view begin
            limb_index = div(view.start_byte + i - 2, 8) + 1
            byte_in_limb = (view.start_byte + i - 2) % 8
            limb = unsafe_load(view.bigint.d, limb_index)
            return UInt8((limb >> (8 * byte_in_limb)) & 0xff)
        end
    end

    function Base.iterate(view::UnsafeLimbView, state::Int = 1)
        state > view.num_bytes && return nothing
        return @inbounds(view[state]), state + 1
    end

    function Base.length(view::UnsafeLimbView)
        return view.num_bytes
    end

    function hash_integer(n::BigInt, h::UInt)
        iszero(n) && return hash_integer(0, h)
        s = n.size
        h ⊻= (s < 0)

        us = abs(s)
        leading_zero_bytes = div(leading_zeros(unsafe_load(n.d, us)), 8)
        num_bytes = 8 * us - leading_zero_bytes

        # Use UnsafeLimbView for safe iterator-based access
        limb_view = UnsafeLimbView(n, 1, num_bytes)
        return hash_bytes(limb_view, h, HASH_SECRET)
    end

    function hash(x::BigInt, h::UInt)
        GC.@preserve x begin
            sz = x.size
            sz == 0 && return hash(0, h)
            ptr = Ptr{UInt64}(x.d)
            if sz == 1
                return hash(unsafe_load(ptr), h)
            elseif sz == -1
                limb = unsafe_load(ptr)
                limb <= typemin(Int) % UInt && return hash(-%(limb % Int), h)
            end
            pow = trailing_zeros(x)
            nd = Base.ndigits0z(x, 2)
            idx = (pow >>> 6) + 1
            shift = (pow & 63) % UInt
            upshift = BITS_PER_LIMB - shift
            asz = abs(sz)
            if shift == 0
                limb = unsafe_load(ptr, idx)
            else
                limb1 = unsafe_load(ptr, idx)
                limb2 = idx < asz ? unsafe_load(ptr, idx+1) : UInt(0)
                limb = limb2 << upshift | limb1 >> shift
            end
            if nd <= 1024 && nd - pow <= 53
                return hash(ldexp(flipsign(Float64(limb), sz), pow), h)
            end
            h = hash_integer(pow, h)

            h ⊻= (sz < 0)
            leading_zero_bytes = div(leading_zeros(unsafe_load(x.d, asz)), 8)
            trailing_zero_bytes = div(pow, 8)
            num_bytes = 8 * asz - (leading_zero_bytes + trailing_zero_bytes)

            # Use UnsafeLimbView for safe iterator-based access
            limb_view = UnsafeLimbView(x, trailing_zero_bytes + 1, num_bytes)
            return hash_bytes(limb_view, h, HASH_SECRET)
        end
    end
end

module MPQ

# Rational{BigInt}
import .Base: unsafe_rational, __throw_rational_argerror_zero
import ..GMP: BigInt, MPZ, Limb, libgmp

gmpq(op::Symbol) = Expr(:., GlobalRef(MPZ, :libgmp), QuoteNode(Symbol(:__gmpq_, op)))

mutable struct _MPQ
    num_alloc::Cint
    num_size::Cint
    num_d::Ptr{Limb}
    den_alloc::Cint
    den_size::Cint
    den_d::Ptr{Limb}
    # to prevent GC
    rat::Rational{BigInt}
end

const mpq_t = Ref{_MPQ}

_MPQ(x::BigInt,y::BigInt) = _MPQ(x.alloc, x.size, x.d,
                                 y.alloc, y.size, y.d,
                                 unsafe_rational(BigInt, x, y))
_MPQ() = _MPQ(BigInt(), BigInt())
_MPQ(x::Rational{BigInt}) = _MPQ(x.num, x.den)

# GMP allows aliasing only via the same mpq_t, so copy BigInts `x` shares with the output (e.g. `x = inv(z)`)
function _MPQ(zq::_MPQ, x::Rational{BigInt})
    z = zq.rat
    x === z && return zq
    num = x.num === z.num || x.num === z.den ? MPZ.set(x.num) : x.num
    den = x.den === z.num || x.den === z.den ? MPZ.set(x.den) : x.den
    return _MPQ(num, den)
end

function sync_rational!(xq::_MPQ)
    xq.rat.num.alloc = xq.num_alloc
    xq.rat.num.size  = xq.num_size
    xq.rat.num.d     = xq.num_d
    xq.rat.den.alloc = xq.den_alloc
    xq.rat.den.size  = xq.den_size
    xq.rat.den.d     = xq.den_d
    return xq.rat
end

function Rational{BigInt}(num::BigInt, den::BigInt)
    if iszero(den)
        iszero(num) && __throw_rational_argerror_zero(BigInt)
        return set_si(flipsign(1, num), 0)
    end
    xq = _MPQ(MPZ.set(num), MPZ.set(den))
    @ccall gc_safe=true libgmp.__gmpq_canonicalize(xq::mpq_t)::Cvoid
    return sync_rational!(xq)
end

# define set, set_ui, set_si, set_z, and their inplace versions
function set!(z::Rational{BigInt}, x::Rational{BigInt})
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_set(zq::mpq_t, _MPQ(zq, x)::mpq_t)::Cvoid
    return sync_rational!(zq)
end

function set_z!(z::Rational{BigInt}, x::BigInt)
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_set_z(zq::mpq_t, x::MPZ.mpz_t)::Cvoid
    return sync_rational!(zq)
end

for (op, T) in ((:set, Rational{BigInt}), (:set_z, BigInt))
    op! = Symbol(op, :!)
    @eval $op(a::$T) = $op!(unsafe_rational(BigInt(), BigInt()), a)
end

# note that rationals returned from set_ui and set_si are not checked,
# set_ui(0, 0) will return 0//0 without errors, just like unsafe_rational
for (op, T1, T2) in ((:set_ui, Culong, Culong), (:set_si, Clong, Culong))
    op! = Symbol(op, :!)
    @eval begin
        function $op!(z::Rational{BigInt}, a, b)
            zq = _MPQ(z)
            @ccall gc_safe=true $(gmpq(op))(zq::mpq_t, a::$T1, b::$T2)::Cvoid
            return sync_rational!(zq)
        end
        $op(a, b) = $op!(unsafe_rational(BigInt(), BigInt()), a, b)
    end
end

# define add, sub, mul, div, and their inplace versions
function add!(z::Rational{BigInt}, x::Rational{BigInt}, y::Rational{BigInt})
    if iszero(x.den) || iszero(y.den)
        if iszero(x.den) && iszero(y.den) && isnegative(x.num) != isnegative(y.num)
            throw(DivideError())
        end
        return set!(z, iszero(x.den) ? x : y)
    end
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_add(
        zq::mpq_t, _MPQ(zq, x)::mpq_t, _MPQ(zq, y)::mpq_t)::Cvoid
    return sync_rational!(zq)
end

function sub!(z::Rational{BigInt}, x::Rational{BigInt}, y::Rational{BigInt})
    if iszero(x.den) || iszero(y.den)
        if iszero(x.den) && iszero(y.den) && isnegative(x.num) == isnegative(y.num)
            throw(DivideError())
        end
        iszero(x.den) && return set!(z, x)
        return set_si!(z, flipsign(-1, y.num), 0)
    end
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_sub(
        zq::mpq_t, _MPQ(zq, x)::mpq_t, _MPQ(zq, y)::mpq_t)::Cvoid
    return sync_rational!(zq)
end

function mul!(z::Rational{BigInt}, x::Rational{BigInt}, y::Rational{BigInt})
    if iszero(x.den) || iszero(y.den)
        if iszero(x.num) || iszero(y.num)
            throw(DivideError())
        end
        return set_si!(z, ifelse(xor(isnegative(x.num), isnegative(y.num)), -1, 1), 0)
    end
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_mul(
        zq::mpq_t, _MPQ(zq, x)::mpq_t, _MPQ(zq, y)::mpq_t)::Cvoid
    return sync_rational!(zq)
end

function div!(z::Rational{BigInt}, x::Rational{BigInt}, y::Rational{BigInt})
    if iszero(x.den)
        if iszero(y.den)
            throw(DivideError())
        end
        isnegative(y.num) || return set!(z, x)
        return set_si!(z, flipsign(-1, x.num), 0)
    elseif iszero(y.den)
        return set_si!(z, 0, 1)
    elseif iszero(y.num)
        if iszero(x.num)
            throw(DivideError())
        end
        return set_si!(z, flipsign(1, x.num), 0)
    end
    zq = _MPQ(z)
    @ccall gc_safe=true libgmp.__gmpq_div(
        zq::mpq_t, _MPQ(zq, x)::mpq_t, _MPQ(zq, y)::mpq_t)::Cvoid
    return sync_rational!(zq)
end

for (fJ, fC) in ((:+, :add), (:-, :sub), (:*, :mul), (://, :div))
    fC! = Symbol(fC, :!)
    @eval begin
        ($fC!)(x::Rational{BigInt}, y::Rational{BigInt}) = $fC!(x, x, y)
        (Base.$fJ)(x::Rational{BigInt}, y::Rational{BigInt}) = $fC!(unsafe_rational(BigInt(), BigInt()), x, y)
    end
end

function Base.cmp(x::Rational{BigInt}, y::Rational{BigInt})
    if iszero(x.den) || iszero(y.den)
        iszero(y.den) || return flipsign(1, x.num)
        iszero(x.den) || return flipsign(-1, y.num)
        return cmp(isnegative(y.num), isnegative(x.num))
    end
    sign(Int(@ccall gc_safe=true libgmp.__gmpq_cmp(_MPQ(x)::mpq_t, _MPQ(y)::mpq_t)::Cint))
end

end # MPQ module

end # module
