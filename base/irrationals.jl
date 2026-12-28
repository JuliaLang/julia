# This file is a part of Julia. License is MIT: https://julialang.org/license

## general machinery for irrational mathematical constants

"""
    AbstractIrrational <: Real

Number type representing an exact irrational value, which is automatically rounded to the correct precision in
arithmetic operations with other numeric quantities.

Subtypes `MyIrrational <: AbstractIrrational` should implement at least `==(::MyIrrational, ::MyIrrational)`,
`hash(x::MyIrrational, h::UInt)`, and `convert(::Type{F}, x::MyIrrational) where {F <: Union{BigFloat,Float32,Float64}}`.

If a subtype is used to represent values that may occasionally be rational (e.g. a square-root type that represents `√n`
for integers `n` will give a rational result when `n` is a perfect square), then it should also implement
`isinteger`, `iszero`, `isone`, and `==` with `Real` values (since all of these default to `false` for
`AbstractIrrational` types), as well as defining [`hash`](@ref) to equal that of the corresponding `Rational`.
"""
abstract type AbstractIrrational <: Real end

"""
    Irrational{sym} <: AbstractIrrational

Number type representing an exact irrational value denoted by the
symbol `sym`, such as [`π`](@ref pi), [`ℯ`](@ref) and [`γ`](@ref Base.MathConstants.eulergamma).

See also [`AbstractIrrational`](@ref).
"""
struct Irrational{sym} <: AbstractIrrational end

typemin(::Type{T}) where {T<:Irrational} = T()
typemax(::Type{T}) where {T<:Irrational} = T()

show(io::IO, x::Irrational{sym}) where {sym} = print(io, sym)

function show(io::IO, ::MIME"text/plain", x::Irrational{sym}) where {sym}
    if get(io, :compact, false)::Bool
        print(io, sym)
    else
        print(io, sym, " = ", string(float(x))[1:min(end,15)], "...")
    end
end

promote_rule(::Type{<:AbstractIrrational}, ::Type{Float16}) = Float16
promote_rule(::Type{<:AbstractIrrational}, ::Type{Float32}) = Float32
promote_rule(::Type{<:AbstractIrrational}, ::Type{<:AbstractIrrational}) = Float64
promote_rule(::Type{<:AbstractIrrational}, ::Type{T}) where {T<:Real} = promote_type(Float64, T)

function promote_rule(::Type{S}, ::Type{T}) where {S<:AbstractIrrational,T<:Number}
    U = promote_type(S, real(T))
    if S <: U
        # prevent infinite recursion
        promote_type(Float64, T)
    else
        promote_type(U, T)
    end
end

AbstractFloat(x::AbstractIrrational) = Float64(x)::Float64
Float16(x::AbstractIrrational) = Float16(Float32(x)::Float32)
Complex{T}(x::AbstractIrrational) where {T<:Real} = Complex{T}(T(x))

function _irrational_to_rational_at_current_precision(::Type{T}, x::AbstractIrrational) where {T <: Integer}
    bx = BigFloat(x)
    r = rationalize(T, bx, tol = 0)
    if abs(BigFloat(r) - bx) > eps(bx)
        r
    else
        nothing  # Error is too small, repeat with greater precision.
    end
end
function _irrational_to_rational_at_precision(::Type{T}, x::AbstractIrrational, p::Int) where {T <: Integer}
    f = let x = x
        () -> _irrational_to_rational_at_current_precision(T, x)
    end
    setprecision(f, BigFloat, p)
end
function _irrational_to_rational_at_current_rounding_mode(::Type{T}, x::AbstractIrrational) where {T <: Integer}
    if T <: BigInt
        _throw_argument_error_irrational_to_rational_bigint()  # avoid infinite loop
    end
    p = 256
    while true
        r = _irrational_to_rational_at_precision(T, x, p)
        if r isa Number
            return r
        end
        p += 32
    end
end
function _irrational_to_rational(::Type{T}, x::AbstractIrrational) where {T <: Integer}
    f = let x = x
        () -> _irrational_to_rational_at_current_rounding_mode(T, x)
    end
    setrounding(f, BigFloat, RoundNearest)
end
Rational{T}(x::AbstractIrrational) where {T<:Integer} = _irrational_to_rational(T, x)
_throw_argument_error_irrational_to_rational_bigint() = throw(ArgumentError("Cannot convert an AbstractIrrational to a Rational{BigInt}: use rationalize(BigInt, x) instead"))
Rational{BigInt}(::AbstractIrrational) = _throw_argument_error_irrational_to_rational_bigint()

function _irrational_to_float(::Type{T}, x::AbstractIrrational, r::RoundingMode) where T<:Union{Float32,Float64}
    setprecision(BigFloat, 256) do
        T(BigFloat(x)::BigFloat, r)
    end
end
(::Type{T})(x::AbstractIrrational, r::RoundingMode) where {T<:Union{Float32,Float64}} = _irrational_to_float(T, x, r)

# The definition of `x` may round more than once, and in either direction, so evaluating it with the
# rounding mode `r` is not enough. Use extra bits, then round once. Constants that MPFR computes
# have a more specific method.
function Base.BigFloat(x::AbstractIrrational, r::MPFR.MPFRRoundingMode; precision::Integer=precision(BigFloat))
    y = setprecision(BigFloat, precision + 64) do
        BigFloat(x)::BigFloat
    end
    return BigFloat(y, r; precision)
end

float(::Type{<:AbstractIrrational}) = Float64

# `x - T(x)` would be computed in the precision of `T`, where it is zero
function _irrational_to_twiceprecision(::Type{T}, x::AbstractIrrational) where {T<:AbstractFloat}
    hi = T(x)
    lo = setprecision(BigFloat, 2*precision(T) + 32) do
        BigFloat(x)::BigFloat - hi
    end
    TwicePrecision{T}(hi, T(lo))
end
TwicePrecision{T}(x::AbstractIrrational) where {T<:AbstractFloat} = _irrational_to_twiceprecision(T, x)

==(::Irrational{s}, ::Irrational{s}) where {s} = true
==(::AbstractIrrational, ::AbstractIrrational) = false

<(::Irrational{s}, ::Irrational{s}) where {s} = false
function <(x::AbstractIrrational, y::AbstractIrrational)
    Float64(x) != Float64(y) || throw(MethodError(<, (x, y)))
    return Float64(x) < Float64(y)
end

<=(::Irrational{s}, ::Irrational{s}) where {s} = true
<=(x::AbstractIrrational, y::AbstractIrrational) = x==y || x<y

# Irrationals, by definition, can't have a finite representation equal them exactly
==(x::AbstractIrrational, y::Real) = false
==(x::Real, y::AbstractIrrational) = false

# Irrational vs AbstractFloat
<(x::AbstractIrrational, y::Float64) = Float64(x,RoundUp) <= y
<(x::Float64, y::AbstractIrrational) = x <= Float64(y,RoundDown)
<(x::AbstractIrrational, y::Float32) = Float32(x,RoundUp) <= y
<(x::Float32, y::AbstractIrrational) = x <= Float32(y,RoundDown)
<(x::AbstractIrrational, y::Float16) = Float32(x,RoundUp) <= y
<(x::Float16, y::AbstractIrrational) = x <= Float32(y,RoundDown)
<(x::AbstractIrrational, y::BigFloat) = setprecision(precision(y)+32) do
    big(x) < y
end
<(x::BigFloat, y::AbstractIrrational) = setprecision(precision(x)+32) do
    x < big(y)
end

<=(x::AbstractIrrational, y::AbstractFloat) = x < y
<=(x::AbstractFloat, y::AbstractIrrational) = x < y

# Irrational vs Rational
function _rationalize_irrational(::Type{T}, x::AbstractIrrational, tol::Real) where {T<:Integer}
    return rationalize(T, big(x), tol=tol)
end
function rationalize(::Type{T}, x::AbstractIrrational; tol::Real=0) where {T<:Integer}
    return _rationalize_irrational(T, x, tol)
end
function _lessrational(rx::Rational, x::AbstractIrrational)
    return rx < big(x)
end
function lessrational(rx::Rational, x::AbstractIrrational)
    return _lessrational(rx, x)
end
function <(x::AbstractIrrational, y::Rational{T}) where T
    T <: Unsigned && x < 0.0 && return true
    rx = rationalize(T, x)
    if lessrational(rx, x)
        return rx < y
    else
        return rx <= y
    end
end
function <(x::Rational{T}, y::AbstractIrrational) where T
    T <: Unsigned && y < 0.0 && return false
    ry = rationalize(T, y)
    if lessrational(ry, y)
        return x <= ry
    else
        return x < ry
    end
end
function <(x::AbstractIrrational, y::Rational{BigInt})
    Float64(x) != Float64(y) && return Float64(x) < Float64(y)
    p = precision(BigFloat) + 32
    @assume_effects :terminates_locally while true
        xf, yf = BigFloat(x; precision=p), BigFloat(y; precision=p)
        xf != yf && return xf < yf
        p *= 2
    end
end
<(x::Rational{BigInt}, y::AbstractIrrational) = !(y < x)

<=(x::AbstractIrrational, y::Rational) = x < y
<=(x::Rational, y::AbstractIrrational) = x < y

cmp(::Irrational{s}, ::Irrational{s}) where {s} = 0
cmp(x::AbstractIrrational, y::AbstractIrrational) = x < y ? -1 : 1
cmp(x::AbstractIrrational, y::Real) = x < y ? -1 : 1
cmp(x::Real, y::AbstractIrrational) = x < y ? -1 : 1

cmp(<, ::Irrational{s}, ::Irrational{s}) where {s} = 0
cmp(<, x::AbstractIrrational, y::AbstractIrrational) = x < y ? -1 : 1
cmp(<, x::AbstractIrrational, y::Real) = x < y ? -1 : 1
cmp(<, x::Real, y::AbstractIrrational) = x < y ? -1 : 1

isfinite(::AbstractIrrational) = true
isinteger(::AbstractIrrational) = false
iszero(::AbstractIrrational) = false
isone(::AbstractIrrational) = false

hash(x::Irrational, h::UInt) = 3 *% h -% objectid(x)

widen(::Type{T}) where {T<:Irrational} = T

zero(::AbstractIrrational) = false
zero(::Type{<:AbstractIrrational}) = false

one(::AbstractIrrational) = true
one(::Type{<:AbstractIrrational}) = true

sign(x::AbstractIrrational) = ifelse(x < zero(x), -1.0, 1.0)

-(x::AbstractIrrational) = -Float64(x)
for op in Symbol[:+, :-, :*, :/, :^, :rem, :mod, :fld, :cld]
    @eval $op(x::AbstractIrrational, y::AbstractIrrational) = $op(Float64(x),Float64(y))
end
div(x::AbstractIrrational, y::AbstractIrrational, r::RoundingMode) = div(Float64(x), Float64(y), r)
*(x::Bool, y::AbstractIrrational) = ifelse(x, Float64(y), 0.0)

^(x::AbstractIrrational, y::Integer) = float(x)^y

fma(x::AbstractIrrational, y::AbstractIrrational, z::AbstractIrrational) = fma(Float64(x), Float64(y), Float64(z))

round(x::Irrational, r::RoundingMode) = round(float(x), r)

# `:` promotes its arguments only if they differ in type, but the elements of a range from
# a constant to itself have to be floating point, too
(:)(start::T, stop::T) where {T<:AbstractIrrational} = Float64(start):Float64(stop)
_colon(start::T, step::Real, stop::T) where {T<:AbstractIrrational} = (:)(promote(start, step, stop)...)

"""
    @irrational sym [val] def

Define a new `Irrational` value, `sym`, with arbitrary-precision definition in terms
of `BigFloat`s given by the expression `def`.

Optionally provide a pre-computed `Float64` value `val` which must equal `Float64(def)`.
`val` will be computed automatically if omitted.

An `AssertionError` is thrown when either `big(def) isa BigFloat` or `Float64(val) == Float64(def)`
returns `false`.

!!! warning
    This macro should not be used outside of `Base` Julia.

    The macro creates a new type `Irrational{:sym}` regardless of where it's invoked. This can
    lead to conflicting definitions if two packages define an irrational number with the same
    name but different values.


# Examples
```jldoctest
julia> Base.@irrational twoπ 2*big(π)

julia> twoπ
twoπ = 6.2831853071795...

julia> Base.@irrational sqrt2 1.4142135623730950488 √big(2)

julia> sqrt2
sqrt2 = 1.4142135623730...

julia> Base.@irrational sqrt2 1.4142135623730950488 big(2)
ERROR: AssertionError: big($(Expr(:escape, :sqrt2))) isa BigFloat

julia> Base.@irrational sqrt2 1.41421356237309 √big(2)
ERROR: AssertionError: Float64($(Expr(:escape, :sqrt2))) == Float64(big($(Expr(:escape, :sqrt2))))
```
"""
macro irrational(sym, val, def)
    irrational(sym, val, def)
end
macro irrational(sym, def)
    irrational(sym, :(big($(esc(sym)))), def)
end
function irrational(sym, val, def)
    esym = esc(sym)
    qsym = esc(Expr(:quote, sym))
    bigconvert = isa(def,Symbol) ? quote
        function Base.BigFloat(::Irrational{$qsym}, r::MPFR.MPFRRoundingMode=Rounding.rounding_raw(BigFloat); precision=precision(BigFloat))
            c = BigFloat(;precision=precision)
            @ccall gc_safe=true Base.MPFR.libmpfr.$(Symbol("mpfr_const_", def))(
                c::Ref{BigFloat}, r::MPFR.MPFRRoundingMode)::Cint
            return c
        end
    end : quote
        function Base.BigFloat(::Irrational{$qsym}; precision=precision(BigFloat))
            setprecision(BigFloat, precision) do
                $(esc(def))
            end
        end
    end
    quote
        const $esym = Irrational{$qsym}()
        $bigconvert
        let v = $val, v64 = Float64(v), v32 = Float32(v)
            Base.Float64(::Irrational{$qsym}) = v64
            Base.Float32(::Irrational{$qsym}) = v32
        end
        @assert isa(big($esym), BigFloat)
        @assert Float64($esym) == Float64(big($esym))
        @assert Float32($esym) == Float32(big($esym))
        let tp64 = _irrational_to_twiceprecision(Float64, $esym)
            (::Type{TwicePrecision{Float64}})(::Irrational{$qsym}) = tp64
        end
    end
end

big(x::AbstractIrrational) = BigFloat(x)
big(::Type{<:AbstractIrrational}) = BigFloat

## ranges

# Ranges of `Float64` are computed in twice precision. Use twice the precision for the irrational
# as well, instead of rounding it to `Float64` before the range is made.
#
# The methods for ranges are limited to types from Base, to avoid ambiguities with the range and
# length types of packages. Ranges of an unsigned length are left out if `offset` could be more than
# 1, since indexing computes `i - offset` in the type of the length.

for op in (:+, :-, :*, :/)
    @eval $op(x::TwicePrecision{<:AbstractFloat}, y::AbstractIrrational) = $op(promote(x, y)...)
end

# `TwicePrecision` needs a signed integer type that can also hold the value rounded to a float
_widen_integer(x::BitInteger) = signed(widen(x))
_widen_integer(x::Real) = x
_steprangelen_hp(::Type{T}, ref::Real, step::Real, len::Integer, offset::Integer) where {T<:IEEEFloat} =
    steprangelen_hp(T, _widen_integer(ref), _widen_integer(step), nbitslen(T, len, offset), len, offset)

function _irrational_range(ref::Real, step::Real, len::Integer, offset::Integer)
    T = float(promote_type(typeof(ref), typeof(step)))
    T <: IEEEFloat && return _steprangelen_hp(T, ref, step, len, offset)
    StepRangeLen(promote(ref, step)..., len, offset)
end

range_start_length(a::AbstractIrrational, len::BitSigned) = range_start_step_length(a, 1, len)
range_stop_length(a::AbstractIrrational, len::BitSigned) = range_step_stop_length(1, a, len)

for (A, B) in ((AbstractIrrational, Union{AbstractIrrational,AbstractFloat,Integer}),
               (Union{AbstractFloat,Integer}, AbstractIrrational),
               # these two avoid ambiguities with the methods in twiceprecision.jl
               (AbstractIrrational, IEEEFloat), (IEEEFloat, AbstractIrrational))
    @eval begin
        range_start_step_length(a::$A, step::$B, len::BitSigned) =
            _irrational_range(a, step, len + 0, 1) # promote len with Int
        range_step_stop_length(step::$A, stop::$B, len::BitSigned) =
            _irrational_range(stop, step, len + 0, max(len + 0, 1))
    end
end

const _BitUnitRange = Union{OneTo{<:BitInteger}, UnitRange{<:BitInteger}}
const _BitStepRange = Union{StepRange{<:BitSigned,<:BitInteger}, StepRange{<:BitUnsigned,<:BitUnsigned}}

# Convert a range of integers to a range of `Float64` in twice precision. As in `floatrange`, `ref`
# is the element with the smallest magnitude. A zero then stays exact when the range is scaled.
function _twiceprecision_range(r::Union{_BitUnitRange,_BitStepRange})
    len = length(r) + 0 # promote with Int
    a, s = first(r), step(r)
    n = zero(len) # number of steps from a to ref
    if len > 1 && signbit(a) != signbit(s)
        n = min(div(uabs(a), uabs(s), RoundNearest), len - 1) % typeof(len)
    end
    ref = (a + n*s) % typeof(a)
    _steprangelen_hp(Float64, ref, s, len, n + 1)
end
_twiceprecision_range(r::StepRangeLen{Float64,TwicePrecision{Float64},TwicePrecision{Float64}}) = r

for R in (_BitUnitRange, _BitStepRange), op in (:+, :-)
    @eval begin
        Broadcast.broadcasted(style::Broadcast.DefaultArrayStyle{1}, ::typeof($op), r::$R, x::AbstractIrrational) =
            broadcasted(style, $op, _twiceprecision_range(r), x)
        Broadcast.broadcasted(style::Broadcast.DefaultArrayStyle{1}, ::typeof($op), x::AbstractIrrational, r::$R) =
            broadcasted(style, $op, x, _twiceprecision_range(r))
    end
end

# `*` and `/` split the new step for the length of the range, which broadcasting does not
for R in (Union{_BitUnitRange,_BitStepRange},
          StepRangeLen{Float64,TwicePrecision{Float64},TwicePrecision{Float64}})
    @eval begin
        Broadcast.broadcasted(::Broadcast.DefaultArrayStyle{1}, ::typeof(*), x::AbstractIrrational, r::$R) =
            x * _twiceprecision_range(r)
        Broadcast.broadcasted(::Broadcast.DefaultArrayStyle{1}, ::typeof(*), r::$R, x::AbstractIrrational) =
            _twiceprecision_range(r) * x
        Broadcast.broadcasted(::Broadcast.DefaultArrayStyle{1}, ::typeof(/), r::$R, x::AbstractIrrational) =
            _twiceprecision_range(r) / x
        Broadcast.broadcasted(::Broadcast.DefaultArrayStyle{1}, ::typeof(\), x::AbstractIrrational, r::$R) =
            _twiceprecision_range(r) / x
    end
end

# align along = for nice Array printing
function alignment(io::IO, x::AbstractIrrational)
    m = match(r"^(.*?)(=.*)$", sprint(show, x, context=io, sizehint=0))
    m === nothing ? (length(sprint(show, x, context=io, sizehint=0)), 0) :
    (length(something(m.captures[1])), length(something(m.captures[2])))
end

# inv
inv(x::AbstractIrrational) = 1/x
