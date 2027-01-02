# This file is a part of Julia. License is MIT: https://julialang.org/license

# Remainders modulo multiples of π: rem_pio16 reduces by π/16 for the trigonometric kernels in
# trig.jl, and rem2pi is built on it. Arguments too large for the Cody-Waite reductions use
# Payne-Hanek, which reduces by π/16 directly.

# 16/π, and π/16 ≈ PIO16_HI + PIO16_LO
const INV_PIO16 = 0x1.45f306dc9c883p+2
const PIO16_HI = 0x1.921fb54442d18p-3
const PIO16_LO = 0x1.1a62633145c07p-57

# round(a*c) as a float and as an Int64, for |a*c| < 2^51 (Float64) or 2^21 (Float32), using
# MAGIC_ROUND_CONST: the integer is then also the low bits of the sum, which avoids separate round
# and float-to-int instructions.
@inline function roundmul(a::T, c::T) where T<:Union{Float32, Float64}
    t = muladd(a, c, MAGIC_ROUND_CONST(T))
    return t - MAGIC_ROUND_CONST(T), Int64(reinterpret(Signed, t) - reinterpret(Signed, MAGIC_ROUND_CONST(T)))
end

# x*y + z, rounded once like fma(x, y, z), for a z that nearly cancels x*y: z plus the rounded
# product must be exact. Without a hardware fma, where fma is a slow software emulation, the rounding
# error of the product comes from two_mul and is added last; for Float32, the product and the sum are
# exact in Float64.
@assume_effects :consistent @inline function fma_cancel(x::Float64, y::Float64, z::Float64)
    Core.Intrinsics.have_fma(Float64) && return fma_float(x, y, z)
    p, e = two_mul(x, y)
    return (z + p) + e
end
@assume_effects :consistent @inline function fma_cancel(x::Float32, y::Float32, z::Float32)
    Core.Intrinsics.have_fma(Float32) && return fma_float(x, y, z)
    return Float32(Float64(x)*Float64(y) + Float64(z))
end

## Payne-Hanek

# Bits of 1/2π, after a zero word that lets paynehanek read the word before the first one
#   1/2π == sum(x / 0x1p64^(i-1) for i,x = enumerate(INV_2PI))
# Can be obtained by:
#
#    setprecision(BigFloat, 4096)
#    I = 0.5/big(pi)
#    for i = 1:19
#        I *= 0x1p64
#        k = trunc(UInt64, I)
#        @printf "0x%016x,\n" k
#        I -= k
#    end

const INV_2PI = (
    0x0000_0000_0000_0000,
    0x28be_60db_9391_054a,
    0x7f09_d5f4_7d4d_3770,
    0x36d8_a566_4f10_e410,
    0x7f94_58ea_f7ae_f158,
    0x6dc9_1b8e_9093_74b8,
    0x0192_4bba_8274_6487,
    0x3f87_7ac7_2c4a_69cf,
    0xba20_8d7d_4bae_d121,
    0x3a67_1c09_ad17_df90,
    0x4e64_758e_60d4_ce7d,
    0x2721_17e2_ef7e_4a0e,
    0xc7fe_25ff_f781_6603,
    0xfbcb_c462_d682_9b47,
    0xdb4d_9fb3_c9f2_c26d,
    0xd3d1_8fd9_a797_fa8b,
    0x5d49_eeb1_faf9_7c5e,
    0xcf41_ce7d_e294_a4ba,
    0x9afe_d7ec_47e3_5742,
    0x1580_cc11_bf1e_daea)

# f/2^128 as a double-double (z_hi, z_lo): with |f| normalized by leading_zeros, z_hi holds its
# leading 53 bits and z_lo the next 53, so both conversions are exact, z_lo has the sign of z_hi and
# |z_lo| < ulp(z_hi). This avoids the slow software conversions between Int128 and Float64.
@inline function fromfraction(f::Int128)
    x = Base.uabs(f)
    lz = leading_zeros(x)
    y = x << (lz & 127) # lz == 128 only for f == 0
    scale = reinterpret(Float64, ((f < 0) % UInt64) << 63 | ((970 - lz) % UInt64) << 52) # ±2^(-53 - lz)
    return Float64((y >> 75) % Int64)*scale, Float64(((y << 53) >> 75) % Int64)*(scale*0x1p-53)
end

"""
    paynehanek(x::Float64)

Reduce `x >= 1` modulo π/16 for arbitrarily large `x`, using the Payne-Hanek algorithm. Returns
`(n, z_hi, z_lo)` with `0 <= n <= 32`, `|z_hi + z_lo| <= 1/2` and `|z_lo| < ulp(z_hi)`, such that
``x ≡ π/16*(n + z_{hi} + z_{lo}) \\pmod{2π}``.
"""
function paynehanek(x::Float64)
    # 1. Write x = X*2^k, where X is the 53-bit integer significand and k = exponent(x) - 52.
    u = reinterpret(UInt64, x)
    X = (u & significand_mask(Float64)) | (one(UInt64) << significand_bits(Float64))
    raw_exponent = ((u & exponent_mask(Float64)) >> significand_bits(Float64)) % Int
    k = raw_exponent - exponent_bias(Float64) - significand_bits(Float64)

    # 2. With α = 1/2π, α*x mod 1 ≡ [(α*2^k mod 1)*X] mod 1, so the first k bits of α can be
    # skipped: take the next three 64-bit words a1, a2, a3 of α from INV_2PI. k >= -64 for x >= 1,
    # so idx >= -1, and the leading zero word of INV_2PI covers idx == -1. Each word is
    # (hi << shift) | (lo >> (64 - shift)), with the right shift split in two so that neither shift
    # amount reaches 64, which avoids both a branch on shift == 0 and Julia's overshift checks.
    idx = k >> 6
    shift = (k & 63) % UInt8
    @assume_effects :nothrow :noub @inbounds begin
        a1 = (INV_2PI[idx+2] << shift) | ((INV_2PI[idx+3] >> 0x1) >> (0x3f - shift))
        a2 = (INV_2PI[idx+3] << shift) | ((INV_2PI[idx+4] >> 0x1) >> (0x3f - shift))
        a3 = (INV_2PI[idx+4] << shift) | ((INV_2PI[idx+5] >> 0x1) >> (0x3f - shift))
    end

    # 3. Multiply, keeping only the fraction w of α*x as a 128-bit fixed-point number
    # (the integer part and the lowest bits are dropped):
    #
    #      X.  0  0  0
    #   ×  0. a1 a2 a3
    #   ==============
    #      _.  w  w  _
    w1 = UInt128(X *% a1) << 64 # overflow becomes integer
    w2 = widemul(X, a2)
    w3 = widemul(X, a3) >> 64
    w = w1 +% w2 +% w3

    # 4. Round to the nearest multiple n of π/16, leaving the fraction f/2^128 in [-1/2, 1/2).
    n = (((w>>122)%Int64 + 1)>>1)
    f = (w<<5) % Int128
    return n, fromfraction(f)...
end

## rem_pio16

# rem_pio16(a) takes a = |x| < trig16_limit_hi(rem_pio16, a) (defined below) and returns
# n and the remainder z, with |z| <= 1/2 and a = π/16*(n + z); rem_pio16_large handles larger
# finite a. Float16 and Float32 return (z, n), with z in Float32 and Float64 respectively; Float64
# returns (rh, rl, n), with the reduced angle π/16*z = rh + rl in radians.

# Radians, Float16 (in Float32). 16/π ≈ Float32(INV_PIO16) + 2.0546042f-7, and fma_cancel subtracts
# n from the exact product of a with the first part, so only the small remainder is rounded.
@inline function rem_pio16(a::Float16)
    af = Float32(a)
    id, n = roundmul(af, Float32(INV_PIO16))
    return muladd(af, 2.0546042f-7, fma_cancel(af, Float32(INV_PIO16), -id)), n
end

# Radians, Float32 (in Float64). For a < 2^26, 16/π is split so that the high part times a is exact.
# n is rounded from the full product, so that |z| <= 1/2.
@inline function rem_pio16(a::Float32)
    ad = Float64(a)
    idh = 0x1.45f306ep+2*ad # exact: 25-bit constant times 24-bit a
    idl = -0x1.b1bbead603d8bp-29*ad
    id, n = roundmul(ad, INV_PIO16)
    return (idh - id) + idl, n
end
@inline function rem_pio16_large(a::Float32)
    n, z, _ = paynehanek(Float64(a))
    return z, n
end

# Radians, Float64. For a < 2^30, π/16 = PIO16_HI + PIO16_LO + P3: n*PIO16_HI is subtracted
# exactly with fma_cancel and n*PIO16_LO with Fast2Sum, keeping its rounding error and n*P3 in rl.
# Larger arguments use Payne-Hanek.
@inline function rem_pio16(a::Float64)
    n, k = roundmul(a, INV_PIO16)
    rh0 = fma_cancel(-n, PIO16_HI, a) # exact
    t, te = two_mul(n, PIO16_LO)
    rh = rh0 - t
    rl = ((rh0 - rh) - t) - muladd(n, -0x1.f1976b7ed8fbcp-113, te)
    return rh, rl, k
end
@inline function rem_pio16_large(a::Float64)
    n, z_hi, z_lo = paynehanek(a)
    # π/16*(z_hi + z_lo) as hi + lo
    rh, e = two_mul(z_hi, PIO16_HI)
    return rh, e + muladd(z_lo, PIO16_HI, z_hi*PIO16_LO), n
end

trig16_limit_hi(::typeof(rem_pio16), ::Float32) = Float32(0x1p26)
trig16_limit_hi(::typeof(rem_pio16), ::Float64) = 0x1p30
@inline trig16_large(::typeof(rem_pio16), a::Union{Float32, Float64}) = rem_pio16_large(a)

## rem2pi

# 2π as an unevaluated sum hi + lo
const pi4o2_h  = 6.283185307179586      # convert(Float64, pi * BigFloat(2))
const pi4o2_l  = 2.4492935982947064e-16 # convert(Float64, pi * BigFloat(2) - pi4o2_h)

# Returns (rh, rl, k) with x ≡ π/16*k + rh + rl (mod 2π), 0 <= k < 32 and |rh + rl| <= π/32.
@inline function rem2pi_kernel(x::Float64)
    a = abs(x)
    rh, rl, n = a < trig16_limit_hi(rem_pio16, a) ? rem_pio16(a) : @noinline rem_pio16_large(a)
    return flipsign(rh, x), flipsign(rl, x), flipsign(n, x) & 31
end

# π/16*k + rh + rl, rounded to Float64
@inline function add_kpio16(rh::Float64, rl::Float64, k::Int64)
    kf = Float64(k)
    kh, e = two_mul(kf, PIO16_HI)
    return add22condh(rh, rl, kh, muladd(kf, PIO16_LO, e))
end

function rem2pi(x::Float64, ::RoundingMode{:Nearest})
    isnan(x) && return x
    isinf(x) && return NaN

    abs(x) < pi && return x

    rh, rl, k = rem2pi_kernel(x)
    # result in [-π, π]
    k = (k > 16 || (k == 16 && rh > 0)) ? k - 32 : k
    return add_kpio16(rh, rl, k)
end
function rem2pi(x::Float64, ::RoundingMode{:ToZero})
    isnan(x) && return x
    isinf(x) && return NaN

    ax = abs(x)
    ax <= 2*Float64(pi,RoundDown) && return x

    return copysign(rem2pi(ax, RoundDown), x)
end
function rem2pi(x::Float64, ::RoundingMode{:Down})
    isnan(x) && return x
    isinf(x) && return NaN

    if x < pi4o2_h
        if x >= 0
            return x
        elseif x > -pi4o2_h
            return add22condh(x,0.0,pi4o2_h,pi4o2_l)
        end
    end

    rh, rl, k = rem2pi_kernel(x)
    # result in [0, 2π)
    k = (k == 0 && rh < 0) ? k + 32 : k
    return add_kpio16(rh, rl, k)
end
function rem2pi(x::Float64, ::RoundingMode{:Up})
    isnan(x) && return x
    isinf(x) && return NaN

    if x > -pi4o2_h
        if x <= 0
            return x
        elseif x < pi4o2_h
            return add22condh(x,0.0,-pi4o2_h,-pi4o2_l)
        end
    end

    rh, rl, k = rem2pi_kernel(x)
    # result in (-2π, 0]
    k = (k == 0 && rh < 0) ? k : k - 32
    return add_kpio16(rh, rl, k)
end

rem2pi(x::Float32, r::RoundingMode) = Float32(rem2pi(Float64(x), r))
rem2pi(x::Float16, r::RoundingMode) = Float16(rem2pi(Float64(x), r))
rem2pi(x::Int32, r::RoundingMode) = rem2pi(Float64(x), r)

# general fallback
function rem2pi(x::Integer, r::RoundingMode)
    fx = float(x)
    fx == x || throw(ArgumentError(LazyString(typeof(x), " argument to rem2pi is too large: ", x)))
    rem2pi(fx, r)
end
