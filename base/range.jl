# This file is a part of Julia. License is MIT: https://julialang.org/license

(:)(a::Real, b::Real) = (:)(promote(a, b)...)

(:)(start::T, stop::T) where {T<:Real} = UnitRange{T}(start, stop)

(:)(start::T, stop::T) where {T} = (:)(start, oftype(stop >= start ? stop - start : start - stop, 1), stop)

# promote start and stop, leaving step alone
(:)(start::A, step, stop::C) where {A<:Real, C<:Real} =
    (:)(convert(promote_type(A, C), start), step, convert(promote_type(A, C), stop))

# AbstractFloat specializations
(:)(a::T, b::T) where {T<:AbstractFloat} = (:)(a, T(1), b)

(:)(a::T, b::AbstractFloat, c::T) where {T<:Real} = (:)(promote(a, b, c)...)
(:)(a::T, b::AbstractFloat, c::T) where {T<:AbstractFloat} = (:)(promote(a, b, c)...)
(:)(a::T, b::Real, c::T) where {T<:AbstractFloat} = (:)(promote(a, b, c)...)

(:)(start::T, step::T, stop::T) where {T<:AbstractFloat} =
    _colon(OrderStyle(T), ArithmeticStyle(T), start, step, stop)
(:)(start::T, step::T, stop::T) where {T<:Real} =
    _colon(OrderStyle(T), ArithmeticStyle(T), start, step, stop)
_colon(::Ordered, ::Any, start::T, step, stop::T) where {T} = StepRange(start, step, stop)
# for T<:Union{Float16,Float32,Float64} see twiceprecision.jl
function _colon(::Ordered, ::ArithmeticRounds, start::T, step, stop::T) where {T}
    r = StepRangeLen(start, step, _colon_length(start, step, stop))
    return _colon_misses_stop(r, start, step, stop) ? StepRangeLen(start, step, length(r) + 1) : r
end
_colon(::Any, ::Any, start::T, step, stop::T) where {T} =
    StepRangeLen(start, step, _colon_length(start, step, stop))
function _colon_length(start, step, stop)
    # avoid computing `stop - start` for empty ranges, but keep the type of the length
    empty = _isemptyrange(start, step, stop)
    len = convert(Integer, fld((empty ? start : stop) - start, step)) + 1
    return empty ? zero(len) : len
end
# Whether `r`, the range for `start:step:stop`, leaves out `stop` although its next element would
# hit it. The length can be one too small because it is computed from rounded numbers. But if
# `start + n*step == stop`, it has to be `n + 1`, even if the last element isn't `stop` (#20373).
function _colon_misses_stop(r, start, step, stop)
    len = length(r)
    return len > 0 && unsafe_getindex(r, len + 1) == stop && last(r) != stop &&
        start + (len-1)*step != stop
end

const _RangeWrappingInteger = Union{
    Int8, UInt8, Int16, UInt16, Int32, UInt32, Int64, UInt64, Int128, UInt128}

_range_wrapping_add(x::_RangeWrappingInteger, y::_RangeWrappingInteger) = x +% y
_range_wrapping_add(x, y) = x + y
_range_wrapping_sub(x::_RangeWrappingInteger, y::_RangeWrappingInteger) = x -% y
_range_wrapping_sub(x, y) = x - y
# `x` is an element that `T` can represent, but may have wrapped around in an unsigned type
_range_wrapping_convert(::Type{T}, x::_RangeWrappingInteger) where {T<:_RangeWrappingInteger} = x % T
_range_wrapping_convert(::Type{T}, x) where {T} = convert(T, x)

# The absolute value of `x - y`. For integers of a fixed size, it always fits in the unsigned type
# of that size, but `x - y` can overflow, or be negative if they are unsigned.
_range_distance(x::T, y::T) where {T<:_RangeWrappingInteger} =
    x < y ? unsigned(y) -% unsigned(x) : unsigned(x) -% unsigned(y)
_range_distance(x, y) = x < y ? y - x : x - y

# `(i - j) * step` for two indices `i` and `j` of a range. An unsigned type can't represent a
# negative difference, so negate the product instead. (For floats, this compiles to code
# without branches, so that loops can be vectorized.)
function _range_offset(i::L, j::L, step) where {L<:Integer}
    L <: Unsigned || return (i - j) * step
    x = (i < j ? j - i : i - j) * step
    return i < j ? -x : x
end

# The same for a range with elements of type `T`, to be added to or subtracted from one of them.
# The result of that can be an element although the number of steps, or the product, doesn't fit
# in the type that it would have, so use types that are wide enough.
function _range_offset(::Type{T}, i::L, j::L, step::S) where {T, L<:Integer, S}
    if S <: AbstractFloat
        return _range_offset(i, j, step)
    elseif S <: Integer && T <: AbstractFloat
        # Multiply floats. Use at least a `Float64`, as in ranges made with `a:b:c`, because
        # `Float16` and `Float32` can be too narrow for the step or the number of steps.
        return _range_offset(i, j, _wide_step(T, step))
    end
    # If the elements are unsigned like the indices, they wrap around in the same way. Rational
    # numbers don't, but they only need a negative `n` if the step has a wider, signed type.
    if !(L <: Unsigned) || T <: Union{L, Complex{L}} ||
       (T <: Union{Rational{L}, Complex{Rational{L}}} && promote_type(T, S) === T)
        n = _range_wrapping_sub(i, j)
    else
        # An `L` can't represent a negative number of steps, nor its product with the step. A
        # wider signed type can, but use it only if it doesn't change the type of the elements.
        W = L === UInt128 ? BigInt : typeof(signed(widen(i)))
        if isconcretetype(T) && (promote_type(T, W) === T || T <: Rational)
            n = W(i) - W(j)
        else
            n = _range_wrapping_sub(signed(i + 0), signed(j + 0)) # promote with Int
        end
    end
    if n isa _RangeWrappingInteger && step isa _RangeWrappingInteger
        if T <: _RangeWrappingInteger
            # `P` is at least as wide as the elements, so if this wraps around, then so does the sum
            P = promote_type(T, typeof(n), S)
            return (n % P) *% (step % P)
        elseif T <: Union{Integer, Rational}
            # `n` can be wide enough for the product already
            x = sizeof(n) > max(sizeof(i), sizeof(step)) ? n * step : widemul(n, step)
            promote_type(T, typeof(x)) === T && return x
        end
    end
    return n * step
end

# `clamp(round(L, x), 1, len)` for `len::L`, but it only throws if `x` is not finite, and not if
# `L` can't represent `round(x)`
function _nearest_index(x::Real, len::L) where {L<:Integer}
    isfinite(x) || throw(InexactError(:round, L, x))
    x = round(x)
    return x > len ? len : x < 1 ? oneunit(L) : L(x)
end

"""
    (:)(start, [step], stop)

Range operator. `a:b` constructs a range from `a` to `b` with a step size
equal to +1, which produces:

* a [`UnitRange`](@ref) when `a` and `b` are integers, or
* a [`StepRange`](@ref) when `a` and `b` are characters, or
* a [`StepRangeLen`](@ref) when `a` and/or `b` are floating-point.

`a:s:b` is similar but uses a step size of `s` (a [`StepRange`](@ref) or
[`StepRangeLen`](@ref)). See also [`range`](@ref) for more control.

To create a descending range, use `reverse(a:b)` or a negative step size, e.g. `b:-1:a`.
Otherwise, when `b < a`, an empty range will be constructed and normalized to `a:a-1`.

The operator `:` is also used in indexing to select whole dimensions, e.g. in `A[:, 1]`.

`:` is also used to [`quote`](@ref) code, e.g. `:(x + y) isa Expr` and `:x isa Symbol`.
Since `:2 isa Int`, it does *not* create a range in indexing: `v[:2] == v[2] != v[begin:2]`.
"""
(:)(::Any, ::Any, ::Any)

(:)(start::T, step, stop::T) where {T} = _colon(start, step, stop)
(:)(start::T, step, stop::T) where {T<:Real} = _colon(start, step, stop)
# without the second method above, the first method above is ambiguous with
# (:)(start::A, step, stop::C) where {A<:Real,C<:Real}
function _colon(start::T, step, stop::T) where T
    T′ = typeof(start+zero(step))
    if step isa AbstractFloat
        # `StepRange` would throw too, but the caller never asked for one
        throw(ArgumentError(LazyString("cannot construct range from start::", typeof(start),
            ", step::", typeof(step), " and stop::", typeof(stop))))
    end
    StepRange(convert(T′,start), step, convert(T′,stop))
end

"""
    range(start, stop, length)
    range(start, stop; length, step)
    range(start; length, stop, step)
    range(;start, length, stop, step)

Construct a specialized array with evenly spaced elements and optimized storage (an [`AbstractRange`](@ref)) from the arguments.
Mathematically a range is uniquely determined by any three of `start`, `step`, `stop` and `length`.
Valid invocations of range are:
* Call `range` with any three of `start`, `step`, `stop`, `length`.
* Call `range` with two of `start`, `stop`, `length`. In this case `step` will be assumed
  to be positive one. If both arguments are Integers, a [`UnitRange`](@ref) will be returned.
* Call `range` with one of `stop` or `length`. `start` and `step` will be assumed to be positive one.

To construct a descending range, specify a negative step size, e.g. `range(5, 1; step = -1)` => [5,4,3,2,1]. Otherwise,
a `stop` value less than the `start` value, with the default `step` of `+1`, constructs an empty range. Empty ranges
are normalized such that the `stop` is one less than the `start`, e.g. `range(5, 1) == 5:4`.

See Extended Help for additional details on the returned type.
See also [`logrange`](@ref) for logarithmically spaced points.

# Examples
```jldoctest
julia> range(1, length=100)
1:100

julia> range(1, stop=100)
1:100

julia> range(1, step=5, length=100)
1:5:496

julia> range(1, step=5, stop=100)
1:5:96

julia> range(1, 10, length=101)
1.0:0.09:10.0

julia> range(1, 100, step=5)
1:5:96

julia> range(stop=10, length=5)
6:10

julia> range(stop=10, step=1, length=5)
6:1:10

julia> range(start=1, step=1, stop=10)
1:1:10

julia> range(; length = 10)
Base.OneTo(10)

julia> range(; stop = 6)
Base.OneTo(6)

julia> range(; stop = 6.5)
1.0:1.0:6.0
```
If `length` is not specified and `stop - start` is not an integer multiple of `step`, a range that ends before `stop` will be produced.
```jldoctest
julia> range(1, 3.5, step=2)
1.0:2.0:3.0
```

Special care is taken to ensure intermediate values are computed rationally.
To avoid this induced overhead, see the [`LinRange`](@ref) constructor.

!!! compat "Julia 1.1"
    `stop` as a positional argument requires at least Julia 1.1.

!!! compat "Julia 1.7"
    The versions without keyword arguments and `start` as a keyword argument
    require at least Julia 1.7.

!!! compat "Julia 1.8"
    The versions with `stop` as a sole keyword argument,
    or `length` as a sole keyword argument require at least Julia 1.8.


# Extended Help

`range` will produce a `Base.OneTo` when the arguments are Integers and
* Only `length` is provided
* Only `stop` is provided

`range` will produce a `UnitRange` when the arguments are Integers and
* Only `start`  and `stop` are provided
* Only `length` and `stop` are provided

A `UnitRange` is not produced if `step` is provided even if specified as one.
"""
function range end

range(start; stop=nothing, length::Union{Integer,Nothing}=nothing, step=nothing) =
    _range(start, step, stop, length)
range(start, stop; length::Union{Integer,Nothing}=nothing, step=nothing) = _range(start, step, stop, length)
range(start, stop, length::Integer) = _range(start, nothing, stop, length)

range(;start=nothing, stop=nothing, length::Union{Integer, Nothing}=nothing, step=nothing) =
    _range(start, step, stop, length)

_range(start::Nothing, step::Nothing, stop::Nothing, len::Nothing) = range_error(start, step, stop, len)
_range(start::Nothing, step::Nothing, stop::Nothing, len::Any    ) = range_length(len)
_range(start::Nothing, step::Nothing, stop::Any    , len::Nothing) = range_stop(stop)
_range(start::Nothing, step::Nothing, stop::Any    , len::Any    ) = range_stop_length(stop, len)
_range(start::Nothing, step::Any    , stop::Nothing, len::Nothing) = range_error(start, step, stop, len)
_range(start::Nothing, step::Any    , stop::Nothing, len::Any    ) = range_error(start, step, stop, len)
_range(start::Nothing, step::Any    , stop::Any    , len::Nothing) = range_error(start, step, stop, len)
_range(start::Nothing, step::Any    , stop::Any    , len::Any    ) = range_step_stop_length(step, stop, len)
_range(start::Any    , step::Nothing, stop::Nothing, len::Nothing) = range_error(start, step, stop, len)
_range(start::Any    , step::Nothing, stop::Nothing, len::Any    ) = range_start_length(start, len)
_range(start::Any    , step::Nothing, stop::Any    , len::Nothing) = range_start_stop(start, stop)
_range(start::Any    , step::Nothing, stop::Any    , len::Any    ) = range_start_stop_length(start, stop, len)
_range(start::Any    , step::Any    , stop::Nothing, len::Nothing) = range_error(start, step, stop, len)
_range(start::Any    , step::Any    , stop::Nothing, len::Any    ) = range_start_step_length(start, step, len)
_range(start::Any    , step::Any    , stop::Any    , len::Nothing) = range_start_step_stop(start, step, stop)
_range(start::Any    , step::Any    , stop::Any    , len::Any    ) = range_error(start, step, stop, len)

# Length as the only argument
range_length(len::Integer) = OneTo(len)

# Stop as the only argument
range_stop(stop) = range_start_stop(oftype(stop, 1), stop)
range_stop(stop::Integer) = range_length(stop)

function range_step_stop_length(step, a, len::Integer)
    T = promote_type(typeof(a), typeof(step), typeof(len))
    start = _range_wrapping_sub(a, _range_offset(T, len, oneunit(len), step))
    T <: Union{AbstractFloat, Complex} && (start = convert(T, start)) # the offset can be wider
    if start isa Signed
        # overflow in recomputing length from stop is okay
        return StepRange{typeof(start),typeof(step)}(start, step, convert(typeof(start), a))
    end
    return StepRangeLen{typeof(start),typeof(start),typeof(step)}(start, step, len)
end

# Stop and length as the only argument
function range_stop_length(a, len::Integer)
    step = oftype(a - a, 1) # assert that step is representable
    if len isa Unsigned && iszero(len)
        # `len - oneunit(len)` would wrap around
        start = _range_wrapping_add(_range_wrapping_sub(a, len), oneunit(len))
    else
        start = _range_wrapping_sub(a, len - oneunit(len))
    end
    if start isa Signed
        # overflow in recomputing length from stop is okay
        return UnitRange(start, oftype(start, a))
    end
    return StepRangeLen{typeof(start),typeof(start),typeof(step)}(start, step, len)
end

# Start and length as the only argument
function range_start_length(a, len::Integer)
    step = oftype(a - a, 1) # assert that step is representable
    # `len - oneunit(len)` would wrap around if `len` is an unsigned zero
    unsigned_zero = len isa Unsigned && iszero(len)
    stop = _range_wrapping_add(a, unsigned_zero ? len : len - oneunit(len))
    if stop isa Signed
        unsigned_zero && (stop = _range_wrapping_sub(stop, oneunit(len)))
        # overflow in recomputing length from stop is okay
        return UnitRange(oftype(stop, a), stop)
    end
    return StepRangeLen{typeof(stop),typeof(a),typeof(step)}(a, step, len)
end

range_start_stop(start, stop) = start:stop

function range_start_step_length(a, step, len::Integer)
    T = promote_type(typeof(a), typeof(step), typeof(len))
    stop = _range_wrapping_add(a, _range_offset(T, len, oneunit(len), step))
    T <: Union{AbstractFloat, Complex} && (stop = convert(T, stop)) # the offset can be wider
    if stop isa Signed
        # overflow in recomputing length from stop is okay
        return StepRange{typeof(stop),typeof(step)}(convert(typeof(stop), a), step, stop)
    end
    return StepRangeLen{typeof(stop),typeof(a),typeof(step)}(a, step, len)
end

range_start_step_stop(start, step, stop) = start:step:stop

function range_error(start, step, stop, length)
    hasstart  = start !== nothing
    hasstep   = step  !== nothing
    hasstop   = stop  !== nothing
    haslength = length !== nothing

    hint = if hasstart && hasstep && hasstop && haslength
        "Try specifying only three arguments"
    elseif !hasstop && !haslength
        "At least one of `length` or `stop` must be specified."
    elseif !hasstart && !haslength
        "At least one of `start` or `length` must be specified."
    elseif !hasstart && !hasstop
        "At least one of `start` or `stop` must be specified."
    else
        "Try specifying more arguments."
    end

    msg = """
    Cannot construct range from arguments:
    start = $start
    step = $step
    stop = $stop
    length = $length
    $hint
    """
    throw(ArgumentError(msg))
end

## 1-dimensional ranges ##

"""
    AbstractRange{T} <: AbstractVector{T}

Supertype for linear ranges with elements of type `T`.
[`UnitRange`](@ref), [`LinRange`](@ref) and other types are subtypes of this.

All subtypes must define [`step`](@ref).
Thus [`LogRange`](@ref Base.LogRange) is not a subtype of `AbstractRange`.
"""
abstract type AbstractRange{T} <: AbstractArray{T,1} end

RangeStepStyle(::Type{<:AbstractRange}) = RangeStepIrregular()
RangeStepStyle(::Type{<:AbstractRange{<:Integer}}) = RangeStepRegular()

convert(::Type{T}, r::AbstractRange) where {T<:AbstractRange} = r isa T ? r : T(r)::T

## ordinal ranges

"""
    OrdinalRange{T, S} <: AbstractRange{T}

Supertype for ordinal ranges with elements of type `T` with
spacing(s) of type `S`. The steps should be always-exact
multiples of [`oneunit`](@ref), and `T` should be a "discrete"
type, which cannot have values smaller than `oneunit`. For example,
`Integer` or `Date` types would qualify, whereas `Float64` would not (since this
type can represent values smaller than `oneunit(Float64)`.
[`UnitRange`](@ref), [`StepRange`](@ref), and other types are subtypes of this.
"""
abstract type OrdinalRange{T,S} <: AbstractRange{T} end

"""
    AbstractUnitRange{T} <: OrdinalRange{T, T}

Supertype for ranges with a step size of [`oneunit(T)`](@ref) with elements of type `T`.
[`UnitRange`](@ref) and other types are subtypes of this.
"""
abstract type AbstractUnitRange{T} <: OrdinalRange{T,T} end

"""
    StepRange{T, S} <: OrdinalRange{T, S}

Ranges with elements of type `T` with spacing of type `S`. The step
between each element is constant, and the range is defined in terms
of a `start` and `stop` of type `T` and a `step` of type `S`. Neither
`T` nor `S` should be floating point types. The syntax `a:b:c` with `b != 0`
and `a`, `b`, and `c` all integers creates a `StepRange`.

# Examples
```jldoctest
julia> collect(StepRange(1, Int8(2), 10))
5-element Vector{Int64}:
 1
 3
 5
 7
 9

julia> typeof(StepRange(1, Int8(2), 10))
StepRange{Int64, Int8}

julia> typeof(1:3:6)
StepRange{Int64, Int64}
```
"""
struct StepRange{T,S} <: OrdinalRange{T,S}
    start::T
    step::S
    stop::T

    function StepRange{T,S}(start, step, stop) where {T,S}
        start = convert(T, start)
        step = convert(S, step)
        stop = convert(T, stop)
        return new(start, step, steprange_last(start, step, stop))
    end
end

# whether `start:step:stop` is empty, without computing `stop - start`
_isemptyrange(start, step, stop) = (start != stop) & ((step > zero(step)) != (stop > start))

# to make StepRange constructor inlineable, so optimizer can see `step` value
function steprange_last(start, step, stop)::typeof(stop)
    if isa(start, AbstractFloat) || isa(step, AbstractFloat)
        throw(ArgumentError("StepRange should not be used with floating point"))
    end
    if isa(start, Integer) && !isinteger(start + step)
        throw(ArgumentError("StepRange{<:Integer} cannot have non-integer step"))
    end
    z = zero(step)
    step == z && throw(ArgumentError("step cannot be zero"))

    if stop == start
        last = stop
    else
        if _isemptyrange(start, step, stop)
            last = steprange_last_empty(start, step, stop)
        else
            # Compute absolute value of difference between `start` and `stop`
            # (to simplify handling both signed and unsigned T and checking for signed overflow):
            absdiff, absstep = stop > start ? (_range_wrapping_sub(stop, start), step) :
                                                (_range_wrapping_sub(start, stop), -step)

            # Compute remainder as a non-negative number:
            if absdiff isa Signed && absdiff < zero(absdiff)
                # unlikely, but handle the signed overflow case with unsigned rem
                function overflow_case(absdiff, absstep)
                    @noinline
                    uabsdiff = unsigned(absdiff)
                    # this can wrap around if `absstep` does not fit in the type of `absdiff`,
                    # and then `last` below wraps around back into the range
                    return oftype(uabsdiff, uabsdiff % absstep) % typeof(absdiff)
                end
                remain = overflow_case(absdiff, absstep)
            else
                remain = convert(typeof(absdiff), absdiff % absstep)
            end
            # Move `stop` closer to `start` if there is a remainder:
            last = stop > start ? _range_wrapping_sub(stop, remain) : _range_wrapping_add(stop, remain)
        end
    end
    return last
end

function steprange_last_empty(start::Integer, step, stop)::typeof(stop)
    # empty range has a special representation where stop = start-1,
    # which simplifies arithmetic for Signed numbers
    if start isa _RangeWrappingInteger && stop isa _RangeWrappingInteger
        # Use the type of the elements, since `step` can be unsigned even if they are not
        # (if their type is abstract, `start` and `stop` can have different types)
        start = start % typeof(stop)
        delta = oneunit(stop)
    else
        delta = oneunit(step)
    end
    if step > zero(step)
        last = _range_wrapping_sub(start, delta)
    else
        last = _range_wrapping_add(start, delta)
    end
    return last
end
steprange_last_empty(start::Bool, step, stop::Bool) = !start # start ± 1, without leaving `Bool`
# For types where x+oneunit(x) may not be well-defined use the user-given value for stop
steprange_last_empty(start, step, stop) = stop

StepRange{T}(start, step::S, stop) where {T,S} = StepRange{T,S}(start, step, stop)
StepRange(start::T, step::S, stop::T) where {T,S} = StepRange{T,S}(start, step, stop)

"""
    UnitRange{T<:Real}

A range parameterized by a `start` and `stop` of type `T`, filled
with elements spaced by `1` from `start` until `stop` is exceeded.
The syntax `a:b` with `a` and `b` both `Integer`s creates a `UnitRange`.

# Examples
```jldoctest
julia> collect(UnitRange(2.3, 5.2))
3-element Vector{Float64}:
 2.3
 3.3
 4.3

julia> typeof(1:10)
UnitRange{Int64}
```
"""
struct UnitRange{T<:Real} <: AbstractUnitRange{T}
    start::T
    stop::T
    UnitRange{T}(start::T, stop::T) where {T<:Real} = new(start, unitrange_last(start, stop))
end
UnitRange{T}(start, stop) where {T<:Real} = UnitRange{T}(convert(T, start), convert(T, stop))
UnitRange(start::T, stop::T) where {T<:Real} = UnitRange{T}(start, stop)
function UnitRange(start, stop)
    startstop_promoted = promote(start, stop)
    not_sametype((start, stop), startstop_promoted)
    UnitRange(startstop_promoted...)
end

# if stop and start are integral, we know that their difference is a multiple of 1
unitrange_last(start::Integer, stop::Integer) =
    stop >= start ? stop : convert(typeof(stop),
        _range_wrapping_sub(start, oneunit(_range_wrapping_sub(start, stop))))
# otherwise, use `floor` as a more efficient way to compute modulus with step=1
unitrange_last(start, stop) =
    stop >= start ? convert(typeof(stop), start + floor(stop - start)) :
                    convert(typeof(stop), start - oneunit(start - stop))

unitrange(x::AbstractUnitRange) = UnitRange(x) # convenience conversion for promoting the range type

if isdefined(Main, :Base)
    # Constant-fold-able indexing into tuples to functionally expose Base.tail and Base.front
    function getindex(@nospecialize(t::Tuple), r::AbstractUnitRange)
        @inline
        require_one_based_indexing(r)
        if length(r) <= 10
            return ntuple(i -> t[i + first(r) - 1], length(r))
        elseif first(r) == 1
            last(r) == length(t)   && return t
            last(r) == length(t)-1 && return front(t)
            last(r) == length(t)-2 && return front(front(t))
        elseif last(r) == length(t)
            first(r) == 2 && return tail(t)
            first(r) == 3 && return tail(tail(t))
        end
        return (eltype(t)[t[ri] for ri in r]...,)
    end
end

"""
    Base.AbstractOneTo

Abstract type for ranges that start at 1 and have a step size of 1.

!!! compat "Julia 1.13"
    This type requires at least Julia 1.13.
"""
abstract type AbstractOneTo{T} <: AbstractUnitRange{T} end

"""
    Base.OneTo(n)

Define an `AbstractUnitRange` that behaves like `1:n`, with the added
distinction that the lower limit is guaranteed (by the type system) to
be 1.
"""
struct OneTo{T<:Integer} <: AbstractOneTo{T}
    stop::T # invariant: stop >= zero(stop)
    function OneTo{T}(stop) where {T<:Integer}
        throwbool(r)  = (@noinline; throw(ArgumentError("invalid index: $r of type Bool")))
        T === Bool && throwbool(stop)
        return new(max(zero(T), stop))
    end

    function OneTo{T}(r::AbstractRange) where {T<:Integer}
        throwstart(r) = (@noinline; throw(ArgumentError("first element must be 1, got $(first(r))")))
        throwstep(r)  = (@noinline; throw(ArgumentError("step must be 1, got $(step(r))")))
        throwbool(r)  = (@noinline; throw(ArgumentError("invalid index: $r of type Bool")))
        first(r) == 1 || throwstart(r)
        step(r)  == 1 || throwstep(r)
        T === Bool && throwbool(r)
        return new(max(zero(T), last(r)))
    end

    global unchecked_oneto(stop::Integer) = new{typeof(stop)}(stop)
end
OneTo(stop::T) where {T<:Integer} = OneTo{T}(stop)
OneTo(r::AbstractRange{T}) where {T<:Integer} = OneTo{T}(r)
oneto(r) = OneTo(r)

## Step ranges parameterized by length

"""
    StepRangeLen(         ref::R, step::S, len, [offset=1]) where {  R,S}
    StepRangeLen{T,R,S}(  ref::R, step::S, len, [offset=1]) where {T,R,S}
    StepRangeLen{T,R,S,L}(ref::R, step::S, len, [offset=1]) where {T,R,S,L}

A range `r` where `r[i]` produces values of type `T` (in the first
form, `T` is deduced automatically), parameterized by a `ref`erence
value, a `step`, and the `len`gth. By default `ref` is the starting
value `r[1]`, but alternatively you can supply it as the value of
`r[offset]` for some other index `1 <= offset <= len`. The syntax `a:b`
or `a:b:c`, where any of `a`, `b`, or `c` are floating-point numbers, creates a
`StepRangeLen`.

!!! compat "Julia 1.7"
    The 4th type parameter `L` requires at least Julia 1.7.
"""
struct StepRangeLen{T,R,S,L<:Integer} <: AbstractRange{T}
    ref::R       # reference value (might be smallest-magnitude value in the range)
    step::S      # step value
    len::L       # length of the range
    offset::L    # the index of ref

    function StepRangeLen{T,R,S,L}(ref::R, step::S, len::Integer, offset::Integer = 1) where {T,R,S,L}
        if T <: Integer && !isinteger(ref + step)
            throw(ArgumentError("StepRangeLen{<:Integer} cannot have non-integer step"))
        end
        len = convert(L, len)
        len >= zero(len) || throw(ArgumentError("length cannot be negative, got $len"))
        offset = convert(L, offset)
        L1 = oneunit(typeof(len))
        L1 <= offset <= max(L1, len) || throw(ArgumentError("StepRangeLen: offset must be in [1,$len], got $offset"))
        return new(ref, step, len, offset)
    end
end

StepRangeLen{T,R,S}(ref::R, step::S, len::Integer, offset::Integer = 1) where {T,R,S} =
    StepRangeLen{T,R,S,promote_type(Int,typeof(len))}(ref, step, len, offset)
StepRangeLen(ref::R, step::S, len::Integer, offset::Integer = 1) where {R,S} =
    StepRangeLen{typeof(ref+zero(step)),R,S,promote_type(Int,typeof(len))}(ref, step, len, offset)
StepRangeLen{T}(ref::R, step::S, len::Integer, offset::Integer = 1) where {T,R,S} =
    StepRangeLen{T,R,S,promote_type(Int,typeof(len))}(ref, step, len, offset)

## range with computed step

"""
    LinRange{T,L}

A range with `len` linearly spaced elements between its `start` and `stop`.
The size of the spacing is controlled by `len`, which must
be an `Integer`.

# Examples
```jldoctest
julia> LinRange(1.5, 5.5, 9)
9-element LinRange{Float64, Int64}:
 1.5, 2.0, 2.5, 3.0, 3.5, 4.0, 4.5, 5.0, 5.5
```

Compared to using [`range`](@ref), directly constructing a `LinRange` should
have less overhead but won't try to correct for floating point errors:
```jldoctest
julia> collect(range(-0.1, 0.3, length=5))
5-element Vector{Float64}:
 -0.1
  0.0
  0.1
  0.2
  0.3

julia> collect(LinRange(-0.1, 0.3, 5))
5-element Vector{Float64}:
 -0.1
  0.0
  0.1
  0.20000000000000004
  0.3
```

See also [`Base.LogRange`](@ref Base.LogRange) for logarithmically spaced points.
"""
struct LinRange{T,L<:Integer} <: AbstractRange{T}
    start::T
    stop::T
    len::L
    lendiv::L

    function LinRange{T,L}(start::T, stop::T, len::L) where {T,L<:Integer}
        len >= 0 || throw(ArgumentError("range($start, stop=$stop, length=$len): negative length"))
        onelen = oneunit(typeof(len))
        if len == onelen
            start == stop || throw(ArgumentError("range($start, stop=$stop, length=$len): endpoints differ"))
            return new(start, stop, len, len)
        end
        lendiv = max(len - onelen, onelen)
        if T <: Integer && !iszero(mod(_range_distance(start, stop), lendiv))
            throw(ArgumentError("LinRange{<:Integer} cannot have non-integer step"))
        end
        return new(start, stop, len, lendiv)
    end
end

function LinRange{T,L}(start, stop, len::Integer) where {T,L}
    LinRange{T,L}(convert(T, start), convert(T, stop), convert(L, len))
end

function LinRange{T}(start, stop, len::Integer) where T
    LinRange{T,promote_type(Int,typeof(len))}(start, stop, len)
end

function LinRange(start, stop, len::Integer)
    T = typeof((zero(stop) - zero(start)) / oneunit(len))
    LinRange{T}(start, stop, len)
end

range_start_stop_length(start, stop, len::Integer) =
    range_start_stop_length(promote(start, stop)..., len)
range_start_stop_length(start::T, stop::T, len::Integer) where {T} = LinRange(start, stop, len)
range_start_stop_length(start::T, stop::T, len::Integer) where {T<:Integer} =
    _linspace(float(T), start, stop, len)
## for Float16, Float32, and Float64 we hit twiceprecision.jl to lift to higher precision StepRangeLen
# for all other types we fall back to a plain old LinRange
_linspace(::Type{T}, start::Integer, stop::Integer, len::Integer) where T = LinRange{T}(start, stop, len)

function show(io::IO, r::LinRange{T}) where {T}
    print(io, "LinRange{")
    show(io, T)
    print(io, "}(")
    ioc = IOContext(io, :typeinfo=>T)
    show(ioc, first(r))
    print(io, ", ")
    show(ioc, last(r))
    print(io, ", ")
    show(io, length(r))
    print(io, ')')
end

"""
`print_range(io, r)` prints out a nice looking range r in terms of its elements
as if it were `collect(r)`, dependent on the size of the
terminal, and taking into account whether compact numbers should be shown.
It figures out the width in characters of each element, and if they
end up too wide, it shows the first and last elements separated by a
horizontal ellipsis. Typical output will look like `1.0, 2.0, …, 5.0, 6.0`.

`print_range(io, r, pre, sep, post, hdots)` uses optional
parameters `pre` and `post` characters for each printed row,
`sep` separator string between printed elements,
`hdots` string for the horizontal ellipsis.
"""
function print_range(io::IO, r::AbstractArray,
                     pre::AbstractString = " ",
                     sep::AbstractString = ", ",
                     post::AbstractString = "",
                     hdots::AbstractString = ", \u2026, ") # horiz ellipsis
    # This function borrows from print_matrix() in show.jl
    # and should be called by show and display
    sz = displaysize(io)
    if !haskey(io, :compact)
        io = IOContext(io, :compact => true)
    end
    _, screenwidth = sz[1] - 4, sz[2]
    screenwidth -= length(pre) + length(post)
    sepsize = length(sep)
    m = 1 # treat the range as a one-row matrix
    n = length(r)
    # Figure out spacing alignments for r, but only need to examine the
    # left and right edge columns, as many as could conceivably fit on the
    # screen, with the middle columns summarized by horz, vert, or diag ellipsis
    maxpossiblecols = div(screenwidth, 1+sepsize) # assume each element is at least 1 char + 1 separator
    colsr = n <= maxpossiblecols ? (1:n) : [1:div(maxpossiblecols,2)+1; (n-div(maxpossiblecols,2)):n]
    rowmatrix = reshape(r[colsr], 1, length(colsr)) # treat the range as a one-row matrix for print_matrix_row
    nrow, idxlast = size(rowmatrix, 2), last(axes(rowmatrix, 2))
    A = alignment(io, rowmatrix, 1:m, 1:length(rowmatrix), screenwidth, screenwidth, sepsize, nrow) # how much space range takes
    if n <= length(A) # cols fit screen, so print out all elements
        print(io, pre) # put in pre chars
        print_matrix_row(io,rowmatrix,A,1,1:n,sep,idxlast) # the entire range
        print(io, post) # add the post characters
    else # cols don't fit so put horiz ellipsis in the middle
        # how many chars left after dividing width of screen in half
        # and accounting for the horiz ellipsis
        c = div(screenwidth-length(hdots)+1,2)+1 # chars remaining for each side of rowmatrix
        alignR = reverse(alignment(io, rowmatrix, 1:m, length(rowmatrix):-1:1, c, c, sepsize, nrow)) # which cols of rowmatrix to put on the right
        c = screenwidth - sum(map(sum,alignR)) - (length(alignR)-1)*sepsize - length(hdots)
        alignL = alignment(io, rowmatrix, 1:m, 1:length(rowmatrix), c, c, sepsize, nrow) # which cols of rowmatrix to put on the left
        print(io, pre)   # put in pre chars
        print_matrix_row(io, rowmatrix,alignL,1,1:length(alignL),sep,idxlast) # left part of range
        print(io, hdots) # horizontal ellipsis
        print_matrix_row(io, rowmatrix,alignR,1,length(rowmatrix)-length(alignR)+1:length(rowmatrix),sep,idxlast) # right part of range
        print(io, post)  # post chars
    end
end

## interface implementations

length(r::AbstractRange) = error("length implementation missing") # catch mistakes
size(r::AbstractRange) = (@inline; (length(r),))

isempty(r::StepRange) =
    # steprange_last(r.start, r.step, r.stop) == r.stop
    _isemptyrange(r.start, r.step, r.stop)
isempty(r::AbstractUnitRange) = first(r) > last(r)
isempty(r::UnitRange{<:AbstractFloat}) = !(r.start <= r.stop) # also if an end is NaN
isempty(r::StepRangeLen) = length(r) == 0
isempty(r::LinRange) = length(r) == 0

"""
    step(r)

Get the step size of an [`AbstractRange`](@ref) object.

# Examples
```jldoctest
julia> step(1:10)
1

julia> step(1:2:10)
2

julia> step(2.5:0.3:10.9)
0.3

julia> step(range(2.5, stop=10.9, length=85))
0.1
```
"""
step(r::StepRange) = r.step
step(r::AbstractUnitRange{T}) where {T} = oneunit(T) - zero(T)
step(r::AbstractUnitRange{Bool}) = true
step(r::StepRangeLen) = r.step
step(r::StepRangeLen{T}) where {T<:AbstractFloat} = T(r.step)
step(r::LinRange) = (last(r)-first(r))/r.lendiv
function step(r::LinRange{<:_RangeWrappingInteger})
    st = _range_distance(first(r), last(r))/r.lendiv
    return last(r) < first(r) ? -st : st
end
step(r::LinRange{Float16}) = Float16(_first_and_step(r)[2])

# `(f, step(r))` for `f = first(r)`, to find an element or to add up all of them. A `Float16` can't
# represent large indices, and the step of a long range isn't precise enough in one. The same holds
# for the indices of very long ranges of `Float32`s. The elements of these ranges are computed with
# `Float64`s and then rounded, so use `Float64`s that aren't rounded.
_first_and_step(r::AbstractRange, f=first(r)) = (f, step(r))
function _first_and_step(r::LinRange{Float16}, _=nothing)
    a, b = Float64(first(r)), Float64(last(r))
    return (a, (b - a)/r.lendiv)
end
const _NarrowStepRangeLen{T<:Union{Float16,Float32}} = StepRangeLen{T,<:Any,<:Union{Float64,Integer}}
function _first_and_step(r::_NarrowStepRangeLen, _=nothing)
    st = Float64(r.step)
    return (Float64(r.ref) + _range_offset(oneunit(r.offset), r.offset, st), st)
end

# high-precision step
step_hp(r::StepRangeLen) = r.step
step_hp(r::AbstractRange) = step(r)

# `r.step`, for a range with elements of type `T` that are those of `r` plus or minus a number.
# If the elements of `r` wrap around, a negative step can be unsigned, as in
# `(UInt(2) .* (1:3))[3:-1:1]`. Convert it to a signed number, unless a `T` wraps around in the
# same way.
unwrapped_step(::Type, r::StepRangeLen) = r.step
unwrapped_step(::Type{T}, r::StepRangeLen{<:Any,<:Any,<:Union{UInt32,UInt64,UInt128}}) where {T} =
    _unwrapped_step(T, r, real, T <: AbstractFloat ? promote_type(T, Float64) : T)
# This converts to `F` if that is the type of a float or a wider integer, and to the signed type
# of the same size if `F` is a `Signed` or `Unsigned` type of a package, unless that is like
# `BigInt`. Otherwise, it uses a signed integer that can represent every step.
function _unwrapped_step(::Type{T}, r::StepRangeLen{U}, part::P, ::Type{F}) where {T, U, P, F}
    st = part(r.step)
    # a step that is narrower than the elements or an index difference doesn't wrap around
    U <: _WrappingOrComplex && sizeof(st) >= max(sizeof(Int), sizeof(real(U))) || return st
    T <: _WrappingOrComplex && sizeof(real(T)) <= sizeof(st) && return st
    isconcretetype(T) || return st # like the elements, which may keep their type
    W = F <: Union{AbstractFloat,_RangeWrappingInteger} ? F :
        F <: Union{Signed,Unsigned} && isbitstype(F) ? typeof(signed(zero(F))) : typeof(signed(widen(st)))
    # A large positive step looks like a negative one, but the elements don't. A large negative step
    # looks like a positive one, but there can only be two elements then.
    negative = signed(st) < 0 ? part(last(r)) <= part(first(r)) :
        length(r) == 2 && part(last(r)) < part(first(r))
    return negative ? -convert(W, -st) : convert(W, st)
end

# The same without rounding it to a float, to convert `r` to a range with elements of type `T`
exact_step(::Type{T}, r::StepRangeLen) where {T} = unwrapped_step(T <: AbstractFloat ? BigInt : T, r)

# Whether `step(r)` is a negative number that wrapped around in an unsigned type, as in the example
# above. It looks like a positive one if it is large, but then there are only two elements. A step
# that is narrower than the elements or an index difference doesn't wrap around.
const _MaybeWrappedStepRange = StepRangeLen{<:_RangeWrappingInteger,<:Any,<:Union{UInt32,UInt64,UInt128}}
has_wrapped_step(r::AbstractRange) = false
has_wrapped_step(r::_MaybeWrappedStepRange) =
    sizeof(step(r)) >= max(sizeof(Int), sizeof(eltype(r))) && length(r) > 1 &&
    (signed(step(r)) < 0 || length(r) == 2) && last(r) < first(r)

# A step by which to divide the distance of two elements of `r`. That is `step(r)`, or its negative
# if it wrapped around.
step_divisor(r::AbstractRange) = has_wrapped_step(r) ? -step(r) : step(r)

# The step of a range of indices of an array. They fit in an `Int`, and so does their difference.
index_step(r::AbstractRange) = Int(step(r))
index_step(r::_MaybeWrappedStepRange) = step(r) % Int

# The step `st` of `r`, to compute the step of another range from it. Arithmetic on a step with
# a narrower integer type than the elements could overflow although the new elements all fit in
# theirs. So convert such a step to an integer type as wide as that of the elements, which is
# signed even if the elements are not, because the new step can be negative. If the elements
# are floats, convert an integer step to a float. That is a `Float64` even if the elements are
# narrower, as in ranges made with `a:b:c`, because they may not represent the integer.
wide_step(r::AbstractRange, st=step(r)) = _wide_step(eltype(r), st)
_wide_step(::Type, st) = st
_wide_step(::Type{T}, st::Integer) where {T<:Signed} =
    promote_type(T, typeof(st)) === T ? convert(T, st) : st
_wide_step(::Type{T}, st::_RangeWrappingInteger) where {T<:Union{UInt8, UInt16, UInt32, UInt64, UInt128}} =
    sizeof(st) < sizeof(T) ? st % signed(T) : st
_wide_step(::Type{T}, st::Integer) where {T<:AbstractFloat} =
    convert(promote_type(T, Float64) === Float64 ? Float64 : T, st)

# The same for the step of a range with elements of type `T` that are those of `r` multiplied or
# divided by a number. If they don't wrap around like those of `r`, a negative step must be signed.
wide_step(::Type, r::StepRangeLen) = wide_step(r, r.step)
wide_step(::Type{T}, r::StepRangeLen{<:Any,<:Any,<:Union{UInt32,UInt64,UInt128}}) where {T} =
    wide_step(r, _unwrapped_step(T, r, real, T <: Complex ? real(T) : T))

# `r.ref`, to compute that of another range from it. It can have another type than the elements, too,
# as in `range(UInt(7); step=big(0.5), length=3)`, so convert it in the same way as the step. But it
# is an element, so it can stay unsigned if they are.
wide_ref(r::StepRangeLen) = _wide_ref(eltype(r), r.ref)
_wide_ref(::Type{T}, ref) where {T} = _wide_step(T, ref)
_wide_ref(::Type{T}, ref::Integer) where {T<:Union{UInt8, UInt16, UInt32, UInt64, UInt128}} =
    ref isa Unsigned && promote_type(T, typeof(ref)) === T ? convert(T, ref) : ref

# The negative of the step `st` of `r`. An unsigned step can be a negative one that wrapped around
# if it is as wide as the elements and an index difference. Then so can its negative, and it doesn't
# have to fit in a signed type.
function negated_step(r::StepRangeLen, st=r.step)
    st = wide_step(r, st)
    wraps = eltype(r) <: _WrappingOrComplex && st isa Union{UInt32,UInt64,UInt128} && sizeof(st) >= sizeof(Int)
    return wraps ? -signed(st) : negate(st)
end

# The step `st`, to negate it. An unsigned step that is narrower than an `Int` doesn't wrap around,
# because its products with the index differences are `Int`s. So its negative can be one, too, while
# the signed type of its size can't represent all of them.
int_step(st) = st
int_step(st::Union{UInt8, UInt16, UInt32}) = sizeof(st) < sizeof(Int) ? Int(st) : st

# Needed to ensure `has_offset_axes` can constant-fold.
has_offset_axes(::StepRange) = false

# n.b. checked_length for these is defined iff checked_add and checked_sub are
# defined between the relevant types
function checked_length(r::OrdinalRange{T}) where T
    s = step(r)
    start = first(r)
    if isempty(r)
        return Integer(div(start - start, oneunit(s)))
    end
    stop = last(r)
    if isless(s, zero(s))
        diff = checked_sub(start, stop)
        s = -s
    else
        diff = checked_sub(stop, start)
    end
    a = div(diff, s)
    return Integer(checked_add(a, oneunit(a)))
end

function checked_length(r::AbstractUnitRange{T}) where T
    # compiler optimization: remove dead cases from above
    if isempty(r)
        return Integer(first(r) - first(r))
    end
    a = checked_sub(last(r), first(r))
    return Integer(checked_add(a, oneunit(a)))
end

function length(r::OrdinalRange{T}) where T
    s = step(r)
    start = first(r)
    if isempty(r)
        return Integer(div(start - start, oneunit(s)))
    end
    stop = last(r)
    if isless(s, zero(s))
        diff = start - stop
        s = -s
    else
        diff = stop - start
    end
    a = div(diff, s)
    return Integer(a + oneunit(a))
end

function length(r::AbstractUnitRange{T}) where T
    @inline
    start, stop = first(r), last(r)
    a = oneunit(zero(stop) - zero(start))
    if a isa Signed || stop >= start
        a += stop - start # Signed are allowed to go negative
    else
        a = zero(a) # Unsigned don't necessarily underflow
    end
    return Integer(a)
end

# The number of steps in a non-empty range. `r.stop` was rounded when the range was made,
# so that the difference need not be an integer.
unitrange_nsteps(r::UnitRange{<:AbstractFloat}) = round(r.stop - r.start)

function length(r::UnitRange{<:AbstractFloat})
    isempty(r) && return Integer(zero(r.stop))
    n = Integer(unitrange_nsteps(r))
    return n + oneunit(n)
end

length(r::OneTo) = Integer(r.stop - zero(r.stop))
length(r::StepRangeLen) = r.len
length(r::LinRange) = r.len

let bigints = Union{Int, UInt, Int64, UInt64, Int128, UInt128},
    smallints = (Int === Int64 ?
                Union{Int8, UInt8, Int16, UInt16, Int32, UInt32} :
                Union{Int8, UInt8, Int16, UInt16}),
    bitints = Union{bigints, smallints}
    global length, checked_length, firstindex
    # compile optimization for which promote_type(T, Int) == T
    length(r::OneTo{T}) where {T<:bigints} = r.stop
    # slightly more accurate length and checked_length in extreme cases
    # (near typemax) for types with known `unsigned` functions
    function length(r::OrdinalRange{T}) where T<:bigints
        s = step(r)
        diff = last(r) -% first(r)
        isempty(r) && return zero(diff)
        # Compute `(diff ÷ s) + 1` in a manner robust to signed overflow
        # by using the absolute values as unsigneds for non-empty ranges.
        # Note that `s` may be a different type from T and diff; it may not
        # even be a BitInteger that supports `unsigned`. Handle with care.
        a = div(unsigned(flipsign(diff, s)), s) % typeof(diff)
        return flipsign(a, s) + oneunit(a)
    end
    function checked_length(r::OrdinalRange{T}) where T<:bigints
        s = step(r)
        stop, start = last(r), first(r)
        ET = promote_type(typeof(stop), typeof(start))
        isempty(r) && return zero(ET)
        # n.b. !(s isa T)
        if s > 1
            diff = stop -% start
            a = convert(ET, div(unsigned(diff), s))
        elseif s < -1
            diff = start -% stop
            a = convert(ET, div(unsigned(diff), -s))
        elseif s > 0
            a = convert(ET, div(checked_sub(stop, start), s))
        else
            a = convert(ET, div(checked_sub(start, stop), -s))
        end
        return checked_add(a, oneunit(a))
    end
    firstindex(r::StepRange{<:bigints,<:bitints}) = one(last(r)-first(r))

    # some special cases to favor default Int type
    function length(r::OrdinalRange{<:smallints})
        s = step(r)
        isempty(r) && return 0
        # n.b. !(step isa T)
        return Int(div(Int(last(r)) - Int(first(r)), s)) + 1
    end
    length(r::AbstractUnitRange{<:smallints}) = Int(last(r)) - Int(first(r)) + 1
    length(r::OneTo{<:smallints}) = Int(r.stop)
    checked_length(r::OrdinalRange{<:smallints}) = length(r)
    checked_length(r::AbstractUnitRange{<:smallints}) = length(r)
    checked_length(r::OneTo{<:smallints}) = length(r)
    firstindex(::StepRange{<:smallints,<:bitints}) = 1
end

first(r::OrdinalRange{T}) where {T} = convert(T, r.start)
first(r::OneTo{T}) where {T} = oneunit(T)
first(r::StepRangeLen) = unsafe_getindex(r, 1)
first(r::LinRange) = r.start

function first(r::OneTo, n::Integer)
    n < 0 && throw(ArgumentError("Number of elements must be non-negative"))
    OneTo(oftype(r.stop, min(r.stop, n)))
end

last(r::OrdinalRange{T}) where {T} = convert(T, r.stop) # via steprange_last
last(r::StepRangeLen) = unsafe_getindex(r, length(r))
last(r::LinRange) = r.stop

minimum(r::AbstractUnitRange) = isempty(r) ? throw(ArgumentError("range must be non-empty")) : first(r)
maximum(r::AbstractUnitRange) = isempty(r) ? throw(ArgumentError("range must be non-empty")) : last(r)
minimum(r::AbstractRange)  = isempty(r) ? throw(ArgumentError("range must be non-empty")) : min(first(r), last(r))
maximum(r::AbstractRange)  = isempty(r) ? throw(ArgumentError("range must be non-empty")) : max(first(r), last(r))

"""
    argmin(r::AbstractRange)

Ranges can have multiple minimal elements. In that case
`argmin` will return a minimal index, but not necessarily the
first one.
"""
function argmin(r::AbstractRange)
    if isempty(r)
        throw(ArgumentError("range must be non-empty"))
    elseif step(r) > 0 && !has_wrapped_step(r)
        firstindex(r)
    else
        lastindex(r)
    end
end

"""
    argmax(r::AbstractRange)

Ranges can have multiple maximal elements. In that case
`argmax` will return a maximal index, but not necessarily the
first one.
"""
function argmax(r::AbstractRange)
    if isempty(r)
        throw(ArgumentError("range must be non-empty"))
    elseif step(r) > 0 && !has_wrapped_step(r)
        lastindex(r)
    else
        firstindex(r)
    end
end

extrema(r::AbstractRange) = (minimum(r), maximum(r))

# Ranges are immutable
copy(r::AbstractRange) = r


## iteration

function iterate(r::Union{StepRangeLen,LinRange}, i::Integer=zero(length(r)))
    @inline
    i += oneunit(i)
    length(r) < i && return nothing
    unsafe_getindex(r, i), i
end

iterate(r::OrdinalRange) = isempty(r) ? nothing : (first(r), first(r))

function iterate(r::OrdinalRange{T}, i) where {T}
    @inline
    i == last(r) && return nothing
    # if only the step is unsigned, the sum is too, and wraps around for elements below zero
    next = _range_wrapping_convert(T, _range_wrapping_add(i, step(r)))
    (next, next)
end

# Repeated addition of 1 accumulates rounding errors and may never give `last(r)`.
# Count the steps instead, so that there are `length(r)` elements, the same as with `getindex`.
function iterate(r::UnitRange{<:AbstractFloat})
    isempty(r) && return nothing
    n = unitrange_nsteps(r)
    # A range that ends at `Inf` has no `length`, but it can be iterated.
    nsteps = n < typemax(Int64) ? Int64(n) : typemax(Int64)
    return first(r), (nsteps, Int64(0))
end

function iterate(r::UnitRange{T}, (nsteps, i)::NTuple{2,Int64}) where {T<:AbstractFloat}
    @inline
    i < nsteps || return nothing
    i += 1
    return convert(T, r.start + i), (nsteps, i)
end

## indexing

function isassigned(r::AbstractRange, i::Integer)
    i isa Bool && throw(ArgumentError("invalid index: $i of type Bool"))
    firstindex(r) <= i <= lastindex(r)
end
function isassigned(r::AbstractRange, i1::Integer, i2::Integer, I::Integer...)
    @inline
    checkbounds(Bool, r, _to_range_indices(r, (i1, i2, I...))...)
end

# Like `to_indices`, but keep the integers that an `Int` cannot represent, because a range can
# have more than `typemax(Int)` elements.
_to_range_indices(r::AbstractRange, I::Tuple{Vararg{Integer}}) =
    map(i -> typemin(Int) <= i <= typemax(Int) ? to_index(r, i) : i, I)

# `_getindex` is like `getindex` but does not check if `i isa Bool`
function _getindex(v::AbstractRange, i::Integer)
    @boundscheck checkbounds(v, i)
    unsafe_getindex(v, i)
end

_in_unit_range(v::UnitRange, val, i::Integer) = i > 0 && val <= v.stop && val >= v.start

function _getindex(v::UnitRange{T}, i::Integer) where T
    val = convert(T, v.start + _index_offset(T, i, oneunit(i)))
    @boundscheck _in_unit_range(v, val, i) || throw_boundserror(v, i)
    val
end

const OverflowSafe = Union{Bool,Int8,Int16,Int32,Int64,Int128,
                           UInt8,UInt16,UInt32,UInt64,UInt128}

# The number of steps from index `i0` to index `i`, to compute an element of a range with
# arithmetic in type `T`. It is signed, because an unsigned offset would make the element
# unsigned too, and at least as wide as `Int`, because the product of a narrow offset and
# a narrow step could overflow. If `T` is a machine integer, a large unsigned offset can
# wrap around, but then the arithmetic does so as well, and the element is right.
_index_offset(::Type, i, i0) = i - i0
function _index_offset(::Type{T}, i::OverflowSafe, i0::OverflowSafe) where {T}
    I = promote_type(typeof(i), typeof(i0), Int)
    if isconcretetype(T) && T <: OverflowSafe
        S = signed(promote_type(T, I))
    else
        S = I <: Unsigned ? widen(signed(I)) : I
    end
    return _range_wrapping_sub(i % S, i0 % S)
end

function _getindex(v::UnitRange{T}, i::Integer) where {T<:OverflowSafe}
    val = v.start + _index_offset(T, i, oneunit(i))
    @boundscheck _in_unit_range(v, val, i) || throw_boundserror(v, i)
    val % T
end

let BitInteger64 = Union{Int8,Int16,Int32,Int64,UInt8,UInt16,UInt32,UInt64} # for bootstrapping
    global function checkbounds(::Type{Bool}, v::StepRange{<:BitInteger64, <:BitInteger64}, i::BitInteger64)
        # both are exact, even if the types of the step and the index are narrow or unsigned
        offset = widemul(step(v), i-oneunit(i))
        last_offset = signed(widen(last(v))) - signed(widen(first(v)))
        (0 < i) & ifelse(0 < step(v), offset <= last_offset, offset >= last_offset)
    end
end

# unsafe_getindex is separate to make it useful even when running with --check-bounds=yes
# it assumes the index is inbounds but does not segfault even if the index is out of bounds.
# it does not check if the index isa bool.
unsafe_getindex(v::OneTo{T}, i::Integer) where T = convert(T, i)
function unsafe_getindex(v::AbstractRange{T}, i::Integer) where T
    st = step_hp(v)
    convert(T, first(v) + _index_offset(promote_type(T, typeof(st)), i, oneunit(i))*st)
end
function unsafe_getindex(r::StepRangeLen{T}, i::Integer) where T
    offset = _range_offset(T, oftype(r.offset, i), r.offset, r.step)
    convert(T, _range_wrapping_add(r.ref, offset)) # round only the sum to `T`
end
unsafe_getindex(r::LinRange, i::Integer) = lerpi(i-oneunit(i), r.lendiv, r.start, r.stop)
# the product of a machine integer index and step can overflow, or be unsigned
function unsafe_getindex(r::StepRange{T,<:_RangeWrappingInteger}, i::_RangeWrappingInteger) where {T<:Number}
    offset = _range_offset(T, i, oneunit(i), step(r))
    _range_wrapping_convert(T, _range_wrapping_add(first(r), offset))
end

lerpi(j::Integer, d::Integer, a::T, b::T) where {T} = T(_lerpi(j, d, a, b))

# `lerpi` without the conversion to the element type. The method for arrays, which applies this
# to their elements, is in `broadcast.jl`.
_lerpi(j, d, a, b) = _lerp(j/d, a, b)

function _lerpi(j, d, a::T, b::T) where {T<:AbstractFloat}
    # `j/d` is normally a `Float64`, which is not enough if `T` is more precise
    F = promote_type(T, typeof(j/d))
    return _lerp(F(j)/d, a, b)
end

# An element can be anything that supports `+` and multiplication by a real number.
_lerp(t, a, b) = (one(t)-t)*a + t*b

function _lerp(t, a::Number, b::Number)
    s = one(t)
    a, b = s*a, s*b
    Δ = b - a
    x = ifelse(isfinite(Δ), a + t*Δ, (s-t)*a + t*b)
    return ifelse(t == s, b, x)
end

# non-scalar indexing

getindex(r::AbstractRange, ::Colon) = copy(r)

function _empty_stop(start, step)
    if step > zero(step)
        stop = start - oneunit(step)
        stop < start && return stop
    else
        stop = start + oneunit(step)
        stop > start && return stop
    end
    throw(OverflowError(LazyString("cannot represent an empty range starting at ", start)))
end

function getindex(r::AbstractUnitRange, s::AbstractUnitRange{T}) where {T<:Integer}
    @inline
    @boundscheck checkbounds(r, s)

    if T === Bool
        return range(first(s) ? first(r) : last(r), length = last(s))
    else
        f = first(r)
        start = oftype(f, f + _index_offset(typeof(f), first(s), firstindex(r)))
        stop = oftype(f, isempty(s) ? _empty_stop(start, step(r)) : f + _index_offset(typeof(f), last(s), firstindex(r)))
        return range(start, stop)
    end
end

function getindex(r::OneTo{T}, s::OneTo) where T
    @inline
    @boundscheck checkbounds(r, s)
    return OneTo(T(s.stop))
end

# An unsigned step that is at least as wide as `T` would make a slice of a range of signed
# integers unsigned. If the step is too large for the signed type, there is at most one index,
# and the value of the step does not matter.
_unit_range_slice_step(::Type, st) = st
function _unit_range_slice_step(::Type{T}, st::Union{UInt8,UInt16,UInt32,UInt64,UInt128}) where
        {T<:Union{Int8,Int16,Int32,Int64,Int128}}
    S = promote_type(T, typeof(st))
    return clamp(st, S <: Signed ? S : signed(promote_type(S, Int)))
end

function getindex(r::AbstractUnitRange, s::StepRange{T}) where {T<:Integer}
    @inline
    @boundscheck checkbounds(r, s)

    if T === Bool
        len = count(s)
        return range(first(s) ? first(r) : last(r), step=oneunit(eltype(r)), length=len)
    else
        f = first(r)
        start = oftype(f, f + _index_offset(typeof(f), first(s), firstindex(r)))
        st = _unit_range_slice_step(typeof(f), step(s))
        stop = oftype(f, isempty(s) ? _empty_stop(start, st) : f + _index_offset(typeof(f), last(s), firstindex(r)))
        return range(start, stop; step=st)
    end
end

function getindex(r::StepRange, s::AbstractRange{T}) where {T<:Integer}
    @inline
    @boundscheck checkbounds(r, s)

    if T === Bool
        # treat as a zero, one, or two-element vector, where at most one element is true
        # staying inbounds on the original range (preserving either start or
        # stop as either stop or start, depending on the length)
        st = step(s)
        nonempty = st > zero(st) ? last(s) : first(s)
        # n.b. isempty(r) implies isempty(r) which means !nonempty and !first(s)
        range((first(s) ⊻ nonempty) ⊻ isempty(r) ? last(r) : first(r), step=step(r), length=Int(nonempty))
    else
        f = r.start
        fs = first(s)
        st = r.step
        start = oftype(f, f + (fs - firstindex(r)) * st)
        st *= step(s)
        len = length(s)
        stop = oftype(f, isempty(s) ? _empty_stop(start, st) : start + _range_offset(typeof(f), len, oneunit(len), st))
        return range(start, stop; step=st)
    end
end

function getindex(r::StepRangeLen{T}, s::OrdinalRange{S}) where {T, S<:Integer}
    @inline
    @boundscheck checkbounds(r, s)

    len = length(s)
    sstep = step_hp(s)
    rstep = step_hp(r)
    L = typeof(len)
    if S === Bool
        rstep *= one(sstep)
        if len == 0
            return StepRangeLen{T}(first(r), rstep, zero(L), oneunit(L))
        elseif len == 1
            if first(s)
                return StepRangeLen{T}(first(r), rstep, oneunit(L), oneunit(L))
            else
                return StepRangeLen{T}(first(r), rstep, zero(L), oneunit(L))
            end
        else # len == 2
            return StepRangeLen{T}(last(r), rstep, oneunit(L), oneunit(L))
        end
    else
        # Find closest approach to offset by s
        offset = _nearest_index(round((float(r.offset) - float(first(s)))/sstep) + 1, len)
        offset = max(oneunit(L), offset)
        ref = _getindex_hiprec(r, first(s) + (offset - oneunit(offset)) * sstep)
        # an unsigned `sstep` would make a negative `rstep` unsigned, too
        sstep isa Unsigned && (sstep = signed(sstep + 0))
        # a unit range keeps the step, so it can't overflow
        s isa AbstractUnitRange || (rstep = wide_step(r, rstep))
        return StepRangeLen{T}(ref, rstep*sstep, len, offset)
    end
end

function _getindex_hiprec(r::StepRangeLen{T,R,S}, i::Integer) where {T,R,S}  # without rounding by T
    offset = _range_offset(T, oftype(r.offset, i), r.offset, r.step)
    x = _range_wrapping_add(r.ref, offset)
    # the offset can have a wider type than needed, but don't let that widen the result
    P = promote_type(R, typeof(signed(r.offset)), S)
    return promote_type(P, T) === P ? _range_wrapping_convert(P, x) : x
end

function getindex(r::LinRange{T}, s::OrdinalRange{S}) where {T, S<:Integer}
    @inline
    @boundscheck checkbounds(r, s)

    len = length(s)
    L = typeof(len)
    if S === Bool
        if len == 0
            return LinRange{T}(first(r), first(r), len)
        elseif len == 1
            if first(s)
                return LinRange{T}(first(r), first(r), len)
            else
                return LinRange{T}(first(r), first(r), zero(L))
            end
        else # length(s) == 2
            return LinRange{T}(last(r), last(r), oneunit(L))
        end
    else
        vfirst = unsafe_getindex(r, first(s))
        vlast  = unsafe_getindex(r, last(s))
        return LinRange{T}(vfirst, vlast, len)
    end
end

show(io::IO, r::AbstractRange) = print(io, repr(first(r)), ':', repr(step(r)), ':', repr(last(r)))
function show(io::IO, r::UnitRange)
    show(io, first(r))
    print(io, ':')
    show(io, last(r))
end
show(io::IO, r::OneTo) = print(io, "Base.OneTo(", r.stop, ")")
function show(io::IO, r::StepRangeLen)
    if !iszero(step(r))
        print(io, repr(first(r)), ':', repr(step(r)), ':', repr(last(r)))
    else
        # ugly temporary printing, to avoid 0:0:0 etc.
        print(io, "StepRangeLen(", repr(first(r)), ", ", repr(step(r)), ", ", repr(length(r)), ")")
    end
end

function ==(r::T, s::T) where {T<:AbstractRange}
    isempty(r) && return isempty(s)
    _has_length_one(r) && return _has_length_one(s) & (first(r) == first(s))
    (first(r) == first(s)) & (step(r) == step(s)) & (last(r) == last(s))
end

function ==(r::OrdinalRange, s::OrdinalRange)
    isempty(r) && return isempty(s)
    _has_length_one(r) && return _has_length_one(s) & (first(r) == first(s))
    (first(r) == first(s)) & (step(r) == step(s)) & (last(r) == last(s))
end

==(r::AbstractUnitRange, s::AbstractUnitRange) =
    (isempty(r) & isempty(s)) | ((first(r) == first(s)) & (last(r) == last(s)))

==(r::OneTo, s::OneTo) = last(r) == last(s)

==(r::T, s::T) where {T<:LinRange} =
    (isempty(r) & isempty(s)) | ((first(r) == first(s)) & (length(r) == length(s)) & (last(r) == last(s)))

function ==(r::StepRangeLen, s::StepRangeLen)
    if r === s && !isempty(r)
        # All elements are equal to themselves, unless they are NaN. An infinite step gives
        # NaN at the offset; if there is any other NaN, the first or the last element is one.
        return (first(r) == first(s)) &
               (unsafe_getindex(r, r.offset) == unsafe_getindex(s, s.offset)) &
               (last(r) == last(s))
    end
    # The elements are rounded after they are computed from the reference and the step, so
    # those in between can differ even if the first, the last and the rounded step are equal.
    return invoke(==, Tuple{AbstractRange,AbstractRange}, r, s)
end

# Integer elements are exact, so the ends and the step determine them
function ==(r::StepRange{T,S}, s::StepRangeLen{T,T,S}) where {T<:Integer,S<:Integer}
    (isempty(r) | isempty(s)) && return isempty(r) & isempty(s)
    _has_length_one(r) && return _has_length_one(s) & (first(r) == first(s))
    (first(r) == first(s)) & (step(r) == step(s)) & (last(r) == last(s))
end
==(r::StepRangeLen{T,T,S}, s::StepRange{T,S}) where {T<:Integer,S<:Integer} = s == r

# Other ranges have the same elements if they compute them from the same numbers. Only compare the
# elements if those differ, since there can be billions, for example in a range of dates.
function ==(r::StepRange{T,S}, s::StepRangeLen{T,T,S}) where {T,S}
    if isone(s.offset) && length(r) == length(s) && first(r) == s.ref && step(r) == step(s)
        return true
    end
    return invoke(==, Tuple{AbstractRange,AbstractRange}, r, s)
end
==(r::StepRangeLen{T,T,S}, s::StepRange{T,S}) where {T,S} = s == r

_has_length_one(r::OrdinalRange) = first(r) == last(r)
_has_length_one(r::AbstractRange) = isone(length(r))

function ==(r::AbstractRange, s::AbstractRange)
    lr = length(r)
    if lr != length(s)
        return false
    elseif iszero(lr)
        return true
    end
    yr, ys = iterate(r), iterate(s)
    while yr !== nothing
        yr[1] == ys[1] || return false
        yr, ys = iterate(r, yr[2]), iterate(s, ys[2])
    end
    return true
end

function cmp(r1::T, r2::T) where {T<:OrdinalRange}
    # The first element and the step determine all elements of an `OrdinalRange` up to its end.
    # That is not so for `StepRangeLen` and `LinRange`, whose `step` may be rounded.
    if firstindex(r1) == firstindex(r2) && isequal(first(r1), first(r2)) && isequal(step(r1), step(r2))
        return cmp(length(r1), length(r2))
    end
    # Usually finds a difference in the first two elements
    return invoke(cmp, Tuple{AbstractVector, AbstractVector}, r1, r2)
end

# The first two elements and the last one determine an integer range. Don't use `length` or
# `lastindex` here: they overflow for ranges such as `0:typemax(Int)`.
function cmp(r1::OrdinalRange{<:Integer}, r2::OrdinalRange{<:Integer})
    firstindex(r1) == firstindex(r2) || return cmp(firstindex(r1), firstindex(r2))
    (isempty(r1) || isempty(r2)) && return cmp(isempty(r2), isempty(r1))
    first(r1) == first(r2) || return cmp(first(r1), first(r2))
    one1, one2 = _has_length_one(r1), _has_length_one(r2)
    (one1 || one2) && return cmp(one2, one1)
    step(r1) == step(r2) || return cmp(step(r1), step(r2))
    # One range starts with the other, so the one that goes further is longer
    return step(r1) > zero(step(r1)) ? cmp(last(r1), last(r2)) : cmp(last(r2), last(r1))
end

intersect(r::OneTo, s::OneTo) = OneTo(min(r.stop,s.stop))
union(r::OneTo, s::OneTo) = OneTo(max(r.stop,s.stop))

function intersect(r::AbstractUnitRange{<:Integer}, s::AbstractUnitRange{<:Integer})
    lo = max(first(r), first(s))
    hi = min(last(r), last(s))
    if promote_typeof(lo, hi) <: Unsigned && hi < zero(hi)
        # No common element, but the type of the result can't represent `hi`, and neither
        # `lo - 1`, the stop of an empty range that starts at `lo`, if `lo` is zero.
        return max(lo, oneunit(lo)):zero(lo)
    end
    return lo:hi
end

intersect(i::Integer, r::AbstractUnitRange{<:Integer}) = range(max(i, first(r)), length=in(i, r))

intersect(r::AbstractUnitRange{<:Integer}, i::Integer) = intersect(i, r)

function intersect(r::AbstractUnitRange{<:Integer}, s::StepRange{<:Integer})
    if has_typemin_step(s)
        i = intersect_typemin_step(s, r)
        # Only a second element needs the negated step
        length(i) > 1 && throw(OverflowError("cannot negate a range step of typemin"))
        return StepRange(first(i), oneunit(step(i)), last(i))
    end
    T = promote_type(eltype(r), eltype(s))
    sta, ste, sto = first_step_last_ascending(s)
    if ste < zero(ste)
        # Negating a step of `typemin` overflowed. Only a second element needs the step.
        sta < sto && throw(OverflowError("cannot negate a range step of typemin"))
        ste = oneunit(ste)
    end
    lo = max(first(r), sta)
    hi = min(last(r), sto)
    if lo <= hi
        lo = convert(T, _range_wrapping_add(lo, _mod_difference(sta, lo, ste)))
    end
    if lo > hi
        # The stop of an empty range is `start - 1`, which an unsigned type needs to be >= 0.
        if T <: Unsigned || ste isa Unsigned
            lo = max(lo, oneunit(lo))
        end
        return StepRange{T}(lo, ste, lo - oneunit(lo))
    end
    hi = convert(T, _range_wrapping_sub(hi, _mod_difference(hi, sta, ste)))
    return StepRange{T}(lo, ste, hi)
end

# `mod(x - y, m)` for `m > 0`, also if `x - y` overflows
function _mod_difference(x::Integer, y::Integer, m)
    a, b = mod(x, m), mod(y, m)
    d = a >= b ? a - b : m - (b - a)
    # A signed type makes it possible to add it to a negative number, with wrapping
    return d isa Unsigned ? d % promote_typeof(x, y) : d
end

function first_step_last_ascending(r::StepRange)
    if step(r) < zero(step(r))
        last(r), -step(r), first(r)
    else
        first(r), +step(r), last(r)
    end
end

# whether the step cannot be negated, because that overflows
has_typemin_step(r::StepRange) = step(r) < zero(step(r)) && -step(r) < zero(step(r))

# `intersect(r, s)` for a step of `typemin`, without negating the step
function intersect_typemin_step(r::StepRange{E}, s::AbstractUnitRange{<:Integer}) where {E<:Integer}
    T = promote_type(E, eltype(s))
    lo = max(last(r), first(s))
    hi = min(first(r), last(s))
    if lo <= hi
        lo, hi = convert(E, lo), convert(E, hi)
        # The size of the step is a power of two, so the remainder of a difference
        # consists of its low bits, which are right even if the difference overflows.
        mask = ~step(r) % E
        lo += (first(r) - lo) & mask
        hi -= (hi - first(r)) & mask
        lo <= hi && return StepRange{T}(hi, step(r), lo)
    end
    return StepRange{T}(oneunit(T), oneunit(step(r)), zero(T))
end

function intersect(r::StepRange{<:Integer}, s::AbstractUnitRange{<:Integer})
    if has_typemin_step(r)
        intersect_typemin_step(r, s)
    elseif step(r) < 0
        reverse(intersect(s, reverse(r)))
    else
        intersect(s, r)
    end
end

function intersect(r::StepRange, s::StepRange)
    R = StepRange{promote_type(eltype(r), eltype(s)), promote_type(typeof(step(r)), typeof(step(s)))}
    # The steps don't matter then, and may not have a common multiple (`Month` and `Day`)
    (isempty(r) || isempty(s)) && return _empty_steprange(R, first(r), step(r))

    start1, step1, stop1 = first_step_last_ascending(r)
    start2, step2, stop2 = first_step_last_ascending(s)
    # If negating a step of `typemin` wrapped around, `abs` corrects that in a wider type
    step1, step2 = map(abs, promote(step1, step2))
    ste = step(r) < zero(step(r)) ? -lcm(step1, step2) : lcm(step1, step2)

    lo, hi = max(start1, start2), min(stop1, stop2)
    if lo <= hi
        g = gcd(step1, step2)
        # The range that starts last contains `lo`
        i, j = start1 < start2 ?
            _common_offsets(promote(step2, step1, g, lo - start1, hi - lo)...) :
            _common_offsets(promote(step1, step2, g, lo - start2, hi - lo)...)
        if i <= j
            x, y = lo + i, lo + j
            return ste < zero(ste) ? R(y, ste, x) : R(x, ste, y)
        end
    end
    return _empty_steprange(R, first(r), ste)
end

# The same, but without overflow if the numbers are close to the limits of their type
function intersect(r::StepRange{<:Integer}, s::StepRange{<:Integer})
    R = StepRange{promote_type(eltype(r), eltype(s)), promote_type(typeof(step(r)), typeof(step(s)))}
    step1, step2 = Integer(step(r)), Integer(step(s))
    start1, stop1 = step1 < zero(step1) ? (last(r), first(r)) : (first(r), last(r))
    start2, stop2 = step2 < zero(step2) ? (last(s), first(s)) : (first(s), last(s))
    S = promote_typeof(step1, step2)
    # The result can't be descending if the type of the step is unsigned
    descending = step1 < zero(step1) && !(S <: Unsigned)

    # The size of a step and the difference of two elements of a range always fit in an unsigned
    # type that is as wide as the widest type, even if the elements themselves wrap around in it
    U = promote_typeof(start1, step1, start2, step2)
    if U <: Union{Bool,BitInteger}
        U = unsigned(U)
    end
    a = step1 < zero(step1) ? -%(step1 % U) : step1 % U
    b = step2 < zero(step2) ? -%(step2 % U) : step2 % U
    g = gcd(a, b)

    # If the least common multiple doesn't fit in the type of the step, use some other step.
    # That is only wrong if there are two or more elements.
    l, overflow = mul_with_overflow(a, div(b, g))
    l = descending ? -%(l) : l
    ste = l % S
    fits = !overflow && ste % U == l && (ste < zero(ste)) == descending
    if !fits
        ste = descending ? -oneunit(S) : oneunit(S)
    end

    lo, hi = max(start1, start2), min(stop1, stop2)
    if lo <= hi
        i, j = start1 < start2 ?
            _common_offsets(b, a, g, lo % U -% start1 % U, hi % U -% lo % U) :
            _common_offsets(a, b, g, lo % U -% start2 % U, hi % U -% lo % U)
        if i <= j
            fits || i == j ||
                throw(OverflowError(LazyString("step of the intersection does not fit in ", S)))
            x, y = lo +% i % typeof(lo), lo +% j % typeof(lo)
            return descending ? R(y, ste, x) : R(x, ste, y)
        end
    end
    start = first(r) % eltype(R)
    if S <: Unsigned
        # `StepRange` computes the end of an empty range in this type, so it can't be negative
        start = max(start, oneunit(start))
    end
    stop = (descending ? start +% oneunit(start) : start -% oneunit(start)) % eltype(R)
    return _empty_steprange(R, start, ste, stop)
end

# Find the multiples of `a` in `0:len` that are a multiple of `b` if `d` is added to them.
# Return the first and the last one, or if there are none, a first one that is greater.
# `g` is `gcd(a, b)`.
function _common_offsets(a::T, b::T, g::T, d::T, len::T) where {T}
    iszero(rem(d, g)) || return a, zero(a)
    # `d + i*a` is a multiple of `b` for one `i` in `0:m-1`, and then for every `m`-th one
    m = div(b, g)
    i = _mulmod(m - rem(div(d, g), m), invmod(div(a, g), m), m)
    n = div(len, a)
    i <= n || return a, zero(a)
    return i * a, (n - rem(n - i, m)) * a
end

# `mod(x * y, m)`, also if `x * y` overflows
function _mulmod(x::T, y::T, m::T) where {T<:Integer}
    xy, overflow = mul_with_overflow(x, y)
    return overflow ? oftype(m, mod(widemul(x, y), m)) : mod(xy, m)
end

function _empty_steprange(::Type{R}, start, step) where {R<:StepRange}
    start = convert(eltype(R), start)
    stop = step < zero(step) ? start + oneunit(step) : start - oneunit(step)
    return _empty_steprange(R, start, step, stop)
end

# `start` and `stop` differ by one. They are swapped if `stop` wrapped around, so that the
# range is always empty.
function _empty_steprange(::Type{R}, start, step, stop) where {R<:StepRange}
    lo, hi = minmax(start, stop)
    return step < zero(step) ? R(lo, step, hi) : R(hi, step, lo)
end

function intersect(r1::AbstractRange, r2::AbstractRange)
    # To iterate over the shorter range
    length(r1) > length(r2) && return intersect(r2, r1)

    r1 = unique(r1)
    T = promote_eltype(r1, r2)

    return T[x for x in r1 if _in_set(x, r2)]
end

function intersect(r1::AbstractRange, r2::AbstractRange, r3::AbstractRange, r::AbstractRange...)
    i = intersect(intersect(r1, r2), r3)
    for t in r
        i = intersect(i, t)
    end
    i
end

# _findin (the index of intersection)
function _findin(r::AbstractRange{<:Integer}, span::AbstractUnitRange{<:Integer})
    fspan = first(span)
    lspan = last(span)
    fr = first(r)
    lr = last(r)
    if isempty(r) || isempty(span) || max(fr, lr) < fspan || min(fr, lr) > lspan
        ifirst, ilast = 1, 0
    else
        # `searchsortedfirst` and `searchsortedlast` need a range whose indices start at 1
        p = has_offset_axes(r) ? r[firstindex(r):lastindex(r)] : r
        if step(r) >= 0 && !has_wrapped_step(p)
            ifirst = searchsortedfirst(p, fspan)
            ilast = searchsortedlast(p, lspan)
        else
            ifirst = searchsortedfirst(p, lspan, Reverse)
            ilast = searchsortedlast(p, fspan, Reverse)
        end
        offset = Int(firstindex(r)) - 1
        ifirst += offset
        ilast += offset
    end
    r isa AbstractUnitRange ? (ifirst:ilast) : (ifirst:1:ilast)
end

issubset(r::OneTo, s::OneTo) = r.stop <= s.stop

issubset(r::AbstractUnitRange{<:Integer}, s::AbstractUnitRange{<:Integer}) =
    isempty(r) || (first(r) >= first(s) && last(r) <= last(s))

## linear operations on ranges ##

-(r::OrdinalRange) = check_negated_step(range(-first(r), step=negate(step(r)), length=length(r)), r, -)

# `s` should be `f.(r)`, and was made with the step `negate(step(r))`. For a step of `typemin`,
# this overflows to `typemin` again.
function check_negated_step(s::AbstractRange, r::OrdinalRange, f)
    @inline
    return r isa AbstractUnitRange || step(s) != step(r) ? s : check_typemin_step(s, r, f)
end
function check_typemin_step(s::AbstractRange, r::OrdinalRange, f)
    @noinline
    if isempty(r)
        return isempty(s) ? s : oftype(s, zero(first(s)):step(s):oneunit(first(s)))
    end
    # The wrong step does not matter for a single element, or if the elements wrap around as well
    n = length(r)
    n == length(s) && (n == 1 || unsafe_getindex(s, 2) == f(first(r) + step(r))) && return s
    throw(OverflowError(LazyString("negating the step of the range ", r, " overflows")))
end

function -(r::StepRangeLen{T,<:Any,<:Any,L}) where {T,L}
    ref, step = -wide_ref(r), negated_step(r, int_step(r.step))
    return StepRangeLen{T,typeof(ref),typeof(step),L}(ref, step, r.len, r.offset)
end
function -(r::LinRange)
    start = -r.start
    LinRange{typeof(start)}(start, -r.stop, length(r))
end

# promote eltype if at least one container wouldn't change, otherwise join container types.
el_same(::Type{T}, a::Type{<:AbstractArray{T,n}}, b::Type{<:AbstractArray{T,n}}) where {T,n}   = a # we assume a === b
el_same(::Type{T}, a::Type{<:AbstractArray{T,n}}, b::Type{<:AbstractArray{S,n}}) where {T,S,n} = a
el_same(::Type{T}, a::Type{<:AbstractArray{S,n}}, b::Type{<:AbstractArray{T,n}}) where {T,S,n} = b
el_same(::Type, a, b) = promote_typejoin(a, b)

promote_rule(a::Type{UnitRange{T1}}, b::Type{UnitRange{T2}}) where {T1,T2} =
    el_same(promote_type(T1, T2), a, b)
UnitRange{T}(r::UnitRange{T}) where {T<:Real} = r
UnitRange{T}(r::UnitRange) where {T<:Real} = UnitRange{T}(r.start, r.stop)

promote_rule(a::Type{OneTo{T1}}, b::Type{OneTo{T2}}) where {T1,T2} =
    el_same(promote_type(T1, T2), a, b)
OneTo{T}(r::OneTo{T}) where {T<:Integer} = r
OneTo{T}(r::OneTo) where {T<:Integer} = OneTo{T}(r.stop)

promote_rule(a::Type{OneTo{T1}}, ::Type{UR}) where {T1,UR<:AbstractUnitRange} =
    promote_rule(UnitRange{T1}, UR)

promote_rule(a::Type{UnitRange{T1}}, ::Type{UR}) where {T1,UR<:AbstractUnitRange} =
    promote_rule(a, UnitRange{eltype(UR)})
UnitRange{T}(r::AbstractUnitRange) where {T<:Real} = UnitRange{T}(first(r), last(r))
UnitRange(r::AbstractUnitRange) = UnitRange(first(r), last(r))

AbstractUnitRange{T}(r::AbstractUnitRange{T}) where {T} = r
AbstractUnitRange{T}(r::UnitRange) where {T} = UnitRange{T}(r)
AbstractUnitRange{T}(r::OneTo) where {T} = OneTo{T}(r)

OrdinalRange{T, S}(r::OrdinalRange) where {T, S} = StepRange{T, S}(r)
OrdinalRange{T, T}(r::AbstractUnitRange) where {T} = AbstractUnitRange{T}(r)

function promote_rule(::Type{StepRange{T1a,T1b}}, ::Type{StepRange{T2a,T2b}}) where {T1a,T1b,T2a,T2b}
    Tb = promote_type(T1b, T2b)
    # el_same only operates on array element type, so just promote second type parameter
    el_same(promote_type(T1a, T2a), StepRange{T1a,Tb}, StepRange{T2a,Tb})
end
StepRange{T1,T2}(r::StepRange{T1,T2}) where {T1,T2} = r
StepRange{T}(r::StepRange{T}) where {T} = r
StepRange(r::StepRange) = r

promote_rule(a::Type{StepRange{T1a,T1b}}, ::Type{UR}) where {T1a,T1b,UR<:AbstractUnitRange} =
    promote_rule(a, StepRange{eltype(UR), eltype(UR)})
StepRange{T1,T2}(r::AbstractRange) where {T1,T2} =
    StepRange{T1,T2}(convert(T1, first(r)), convert(T2, step(r)), convert(T1, last(r)))
StepRange(r::OrdinalRange{T,S}) where {T,S} = StepRange{T,S}(first(r), step(r), last(r))
StepRange{T}(r::OrdinalRange{<:Any,S}) where {T,S} = StepRange{T,S}(first(r), step(r), last(r))
(StepRange{T1,T2} where T1)(r::AbstractRange) where {T2} = StepRange{eltype(r),T2}(r)
StepRange(r::StepRangeLen) = StepRange{eltype(r)}(r)
StepRange{T}(r::StepRangeLen{<:Any,<:Any,S}) where {T,S} = StepRange{T,S}(r)

function promote_rule(::Type{StepRangeLen{T1,R1,S1,L1}},::Type{StepRangeLen{T2,R2,S2,L2}}) where {T1,T2,R1,R2,S1,S2,L1,L2}
    R, S, L = promote_type(R1, R2), promote_type(S1, S2), promote_type(L1, L2)
    el_same(promote_type(T1, T2), StepRangeLen{T1,R,S,L}, StepRangeLen{T2,R,S,L})
end
StepRangeLen{T,R,S,L}(r::StepRangeLen{T,R,S,L}) where {T,R,S,L} = r
StepRangeLen{T,R,S,L}(r::StepRangeLen) where {T,R,S,L} =
    StepRangeLen{T,R,S,L}(convert(R, r.ref), convert(S, exact_step(T, r)), convert(L, r.len), convert(L, r.offset))
function StepRangeLen{T}(r::StepRangeLen) where {T}
    ref = convert(T, r.ref)
    StepRangeLen(ref, convert(T, exact_step(typeof(ref), r)), r.len, r.offset)
end

promote_rule(a::Type{StepRangeLen{T,R,S,L}}, ::Type{OR}) where {T,R,S,L,OR<:AbstractRange} =
    promote_rule(a, StepRangeLen{eltype(OR), eltype(OR), eltype(OR), Int})
StepRangeLen{T,R,S,L}(r::AbstractRange) where {T,R,S,L} =
    StepRangeLen{T,R,S,L}(R(first(r)), S(step(r)), length(r))
StepRangeLen{T}(r::AbstractRange) where {T} =
    StepRangeLen(T(first(r)), T(step(r)), length(r))
StepRangeLen(r::AbstractRange) = StepRangeLen{eltype(r)}(r)

function promote_rule(a::Type{LinRange{T1,L1}}, b::Type{LinRange{T2,L2}}) where {T1,T2,L1,L2}
    L = promote_type(L1, L2)
    el_same(promote_type(T1, T2), LinRange{T1,L}, LinRange{T2,L})
end
LinRange{T,L}(r::LinRange{T,L}) where {T,L} = r
LinRange{T,L}(r::AbstractRange) where {T,L} = LinRange{T,L}(first(r), last(r), length(r))
LinRange{T}(r::AbstractRange) where {T} = LinRange{T,typeof(length(r))}(first(r), last(r), length(r))
LinRange(r::AbstractRange{T}) where {T} = LinRange{T}(r)

promote_rule(a::Type{LinRange{T,L}}, ::Type{OR}) where {T,L,OR<:OrdinalRange} =
    promote_rule(a, LinRange{eltype(OR),L})

promote_rule(::Type{LinRange{A,L}}, b::Type{StepRangeLen{T2,R2,S2,L2}}) where {A,L,T2,R2,S2,L2} =
    promote_rule(StepRangeLen{A,A,A,L}, b)

## concatenation ##

function vcat(rs::AbstractRange{T}...) where T
    n::Int = 0
    for ra in rs
        n = checked_add(n, length(ra))
    end
    a = Vector{T}(undef, n)
    i = 1
    for ra in rs
        i = store_range!(a, i, ra)::Int
    end
    return a
end

# Store the elements of `r` in `a`, the first one at index `i`. Return the index after the last one.
# The caller makes room for `length(r)` elements, but iteration can give more: that of an
# `OrdinalRange` only stops at `last(r)`, which it can miss if adding the step rounds.
function store_range!(a::Array{T,1}, i::Int, r::AbstractRange{T}) where {T}
    @inline
    n::Int = length(r)
    k = 1
    for x in r
        # unlike the bounds check of `setindex!`, this one lets LLVM vectorize ranges of floats
        k <= n || throw_boundserror(r, k)
        @inbounds a[i + k - 1] = x
        k += 1
    end
    return i + k - 1
end
# If inference doesn't know the type of `r`, don't look at the iteration of all kinds of ranges. It
# calls `*`, `+` and `>` with values of any type `T`, and packages add methods to these.
typeof(store_range!).name.concrete_only = true

# This method differs from that for AbstractArrays as it
# use iteration instead of indexing. This works even if certain
# non-standard ranges don't support indexing.
# See https://github.com/JuliaLang/julia/pull/27302
# Similarly, collect(r::AbstractRange) uses iteration
function Array{T,1}(r::AbstractRange{T}) where {T}
    # inference can't tell the type of `a` if it doesn't know that of the length
    a = Vector{T}(undef, length(r))::Vector{T}
    store_range!(a, 1, r)
    return a
end
collect(r::AbstractRange) = Array(r)

function _reverse(r::OrdinalRange, ::Colon)
    start, stop = last(r), first(r)
    revstep = negate(step(r))
    if revstep == step(r)
        # The step is `typemin`, so negating it overflows. This matters only if there is a second element.
        start < stop && throw_reverse_overflow(r)
        start, stop = stop, start
    end
    return (:)(start, revstep, stop)
end
function throw_reverse_overflow(r)
    @noinline
    throw(OverflowError(LazyString("cannot reverse the range ", r, " because negating its step overflows")))
end
function _reverse(r::StepRangeLen{T,R,<:Any,L}, ::Colon) where {T,R,L}
    # If `r` is empty, `length(r) - r.offset + 1 will be nonpositive hence
    # invalid. As `reverse(r)` is also empty, any offset would work so we keep
    # `r.offset`
    offset = isempty(r) ? r.offset : length(r)-r.offset+1
    step = negated_step(r, int_step(r.step))
    return StepRangeLen{T,R,typeof(step),L}(r.ref, step, length(r), offset)
end
_reverse(r::LinRange{T}, ::Colon) where {T} = typeof(r)(r.stop, r.start, length(r))

## sorting ##

issorted(r::AbstractUnitRange) = true
issorted(r::AbstractRange) = isempty(r) || _has_length_one(r) || step(r) >= zero(step(r))

issorted(r::_MaybeWrappedStepRange) = !has_wrapped_step(r)

sort(r::AbstractUnitRange) = r
sort!(r::AbstractUnitRange) = r

sort(r::AbstractRange) = issorted(r) ? r : reverse(r)

sortperm(r::AbstractUnitRange) = eachindex(r)
sortperm(r::AbstractRange) = issorted(r) ? (firstindex(r):1:lastindex(r)) : (lastindex(r):-1:firstindex(r))

function sum(r::AbstractRange{<:Real})
    l = length(r)
    a, st = _first_and_step(r)
    # the step of a `LinRange` of integers is a float, and `l * a` could wrap around
    st isa AbstractFloat && (a = float(a))
    # note that a little care is required to avoid overflow in l*(l-1)/2
    s = l * a + (iseven(l) ? (st * (l-1)) * (l>>1)
                           : (st * l) * ((l-1)>>1))
    # if only the step is unsigned, the sum is too, and wraps around if it is below zero
    eltype(r) <: Signed && s isa Unsigned && return signed(s)
    return eltype(r) === Float16 ? Float16(s) : s
end

function _in_range(x, r::AbstractRange)
    isempty(r) && return false
    f, l = first(r), last(r)
    # check for NaN, Inf, and large x that may overflow in the next calculation
    f <= x <= l || l <= x <= f || return false
    f, st = _first_and_step(r)
    iszero(st) && return true
    n = round(Integer, (x - f) / st) + 1
    n >= 1 && n <= length(r) && r[n] == x
end
function _in_range(x, r::_NarrowStepRangeLen{T}) where {T<:Union{Float16,Float32}}
    isempty(r) && return false
    f, l = first(r), last(r)
    f <= x <= l || l <= x <= f || return false
    f == l && return true # also if the step is so tiny that `x - f0` is a huge number of steps
    f0, st = _first_and_step(r)
    n = round(Integer, (x - f0) / st) + 1
    n >= 1 && n <= length(r) && r[n] == x && return true
    # If the step is about as small as the distance between two numbers, then an element next to
    # `r[n]` can round to `x` although `r[n]` doesn't, and `n` can be beyond the ends, which are
    # rounded, too.
    abs(st) > Float64(eps(T)) * max(abs(f), abs(l), floatmin(T)) && return false
    return any(i -> r[i] == x, clamp(n - 1, 1, length(r)):clamp(n + 1, 1, length(r)))
end
in(x::Real, r::AbstractRange{<:Real}) = _in_range(x, r)
# This method needs to be defined separately since -(::T, ::T) can be implemented
# even if -(::T, ::Real) is not
in(x::T, r::AbstractRange{T}) where {T} = _in_range(x, r)

in(x::Integer, r::AbstractUnitRange{<:Integer}) = (first(r) <= x) & (x <= last(r))

in(x::Real, r::AbstractRange{T}) where {T<:Integer} =
    isinteger(x) && !isempty(r) &&
    (iszero(step(r)) ? x == first(r) : (x >= minimum(r) && x <= maximum(r) &&
        (mod(convert(T,x),step_divisor(r))-mod(first(r),step_divisor(r)) == 0)))
in(x::AbstractChar, r::AbstractRange{<:AbstractChar}) =
    !isempty(r) &&
    (iszero(step(r)) ? x == first(r) : (x >= minimum(r) && x <= maximum(r) &&
        (mod(Int(x) - Int(first(r)), step(r)) == 0)))

# Addition/subtraction of ranges

function _define_range_op(@nospecialize f)
    @eval begin
        function $f(r1::OrdinalRange, r2::OrdinalRange)
            r1l = length(r1)
            (r1l == length(r2) ||
             throw(DimensionMismatch("argument dimensions must match: length of r1 is $r1l, length of r2 is $(length(r2))")))
            StepRangeLen($f(first(r1), first(r2)), $f(wide_step(r1), wide_step(r2)), r1l)
        end

        function $f(r1::LinRange{T}, r2::LinRange{T}) where T
            len = r1.len
            (len == r2.len ||
             throw(DimensionMismatch("argument dimensions must match: length of r1 is $len, length of r2 is $(r2.len)")))
            LinRange{T}(convert(T, $f(first(r1), first(r2))),
                        convert(T, $f(last(r1), last(r2))), len)
        end

        $f(r1::Union{StepRangeLen, OrdinalRange, LinRange},
           r2::Union{StepRangeLen, OrdinalRange, LinRange}) =
               $f(promote(r1, r2)...)
    end
end
_define_range_op(:+)
_define_range_op(:-)

function +(r1::StepRangeLen{T,S}, r2::StepRangeLen{T,S}) where {T,S}
    len = length(r1)
    (len == length(r2) ||
     throw(DimensionMismatch("argument dimensions must match: length of r1 is $len, length of r2 is $(length(r2))")))
    x, step = first(r1)+first(r2), wide_step(r1)+wide_step(r2)
    # a signed step can be wider than unsigned elements
    T <: _RationalOrComplex && return StepRangeLen{typeof(x)}(x, step, len)
    return StepRangeLen(x, step, len)
end

function +(r1::StepRangeLen, r2::StepRangeLen)
    _have_integer_steps(r1, r2) && return _add_integer_steps(+, r1, r2)
    return +(promote(r1, r2)...)
end

function -(r1::StepRangeLen, r2::StepRangeLen)
    _have_integer_steps(r1, r2) && return _add_integer_steps(-, r1, r2)
    if eltype(r2) <: _UnsignedOrComplex
        # `-r2` wraps around, so negate the converted range
        r1p, r2p = promote(r1, r2)
        return +(r1p, -r2p)
    end
    return +(r1, -r2)
end

_have_integer_steps(r1::StepRangeLen, r2::StepRangeLen) =
    r1.step isa _IntegerOrComplex && r2.step isa _IntegerOrComplex

# `r1 + r2` or `r1 - r2`. The common type of the two steps, or `-r2`, could wrap around although
# the elements of the result don't, so don't promote or negate the ranges.
function _add_integer_steps(f::F, r1::StepRangeLen, r2::StepRangeLen) where {F}
    len = length(r1)
    (len == length(r2) ||
     throw(DimensionMismatch("argument dimensions must match: length of r1 is $len, length of r2 is $(length(r2))")))
    x = f(first(r1), first(r2))
    st1, st2 = unwrapped_step(typeof(x), r1), unwrapped_step(typeof(x), r2)
    step = f(wide_step(r1, st1), wide_step(r2, st2))
    # a float step can be wider than the elements
    step isa _FloatOrComplex && return StepRangeLen{typeof(x)}(x, step, len)
    return StepRangeLen(x, step, len)
end

# Modular arithmetic on ranges

"""
    mod(x::Integer, r::AbstractUnitRange)

Find `y` in the range `r` such that `x` ≡ `y` (mod `n`), where `n = length(r)`,
i.e. `y = mod(x - first(r), n) + first(r)`.

See also [`mod1`](@ref).

# Examples
```jldoctest
julia> mod(0, Base.OneTo(3))  # mod1(0, 3)
3

julia> mod(3, 0:2)  # mod(3, 3)
0
```

!!! compat "Julia 1.3"
     This method requires at least Julia 1.3.
"""
mod(i::Integer, r::OneTo) = mod1(i, last(r))
mod(i::Integer, r::AbstractUnitRange{<:Integer}) = mod(i-first(r), length(r)) + first(r)


"""
    logrange(start, stop, length)
    logrange(start, stop; length)

Construct a specialized array whose elements are spaced logarithmically
between the given endpoints. That is, the ratio of successive elements is
a constant, calculated from the length.

This is similar to `geomspace` in Python. Unlike `PowerRange` in Mathematica,
you specify the number of elements not the ratio.
Unlike `logspace` in Python and Matlab, the `start` and `stop` arguments are
always the first and last elements of the result, not powers applied to some base.

# Examples
```jldoctest
julia> logrange(10, 4000, length=3)
3-element Base.LogRange{Float64, Base.TwicePrecision{Float64}}:
 10.0, 200.0, 4000.0

julia> ans[2] ≈ sqrt(10 * 4000)  # middle element is the geometric mean
true

julia> range(10, 40, length=3)[2] ≈ (10 + 40)/2  # arithmetic mean
true

julia> logrange(1f0, 32f0, 11)
11-element Base.LogRange{Float32, Float64}:
 1.0, 1.41421, 2.0, 2.82843, 4.0, 5.65685, 8.0, 11.3137, 16.0, 22.6274, 32.0

julia> logrange(1, 1000, length=4) ≈ 10 .^ (0:3)
true
```

See the [`LogRange`](@ref Base.LogRange) type for further details.

See also [`range`](@ref) for linearly spaced points.

!!! compat "Julia 1.11"
    This function requires at least Julia 1.11.
"""
logrange(start::Real, stop::Real, length::Integer) = LogRange(start, stop, Int(length))
logrange(start::Real, stop::Real; length::Integer) = logrange(start, stop, length)


"""
    LogRange{T}(start, stop, len) <: AbstractVector{T}

A range whose elements are spaced logarithmically between `start` and `stop`,
with spacing controlled by `len`. Returned by [`logrange`](@ref).

Like [`LinRange`](@ref), the first and last elements will be exactly those
provided, but intermediate values may have small floating-point errors.
These are calculated using the logs of the endpoints, which are
stored on construction, often in higher precision than `T`.

# Examples
```jldoctest
julia> logrange(1, 4, length=5)
5-element Base.LogRange{Float64, Base.TwicePrecision{Float64}}:
 1.0, 1.41421, 2.0, 2.82843, 4.0

julia> Base.LogRange{Float16}(1, 4, 5)
5-element Base.LogRange{Float16, Float64}:
 1.0, 1.414, 2.0, 2.828, 4.0

julia> logrange(1e-310, 1e-300, 11)[1:2:end]
6-element Vector{Float64}:
 1.0e-310
 9.999999999999974e-309
 9.999999999999981e-307
 9.999999999999988e-305
 9.999999999999994e-303
 1.0e-300

julia> prevfloat(1e-308, 5) == ans[2]
true
```

Note that integer eltype `T` is not allowed.
Use for instance `round.(Int, xs)`, or explicit powers of some integer base:

```jldoctest
julia> xs = logrange(1, 512, 4)
4-element Base.LogRange{Float64, Base.TwicePrecision{Float64}}:
 1.0, 8.0, 64.0, 512.0

julia> 2 .^ (0:3:9) |> println
[1, 8, 64, 512]
```

!!! compat "Julia 1.11"
    This type requires at least Julia 1.11.
"""
struct LogRange{T<:Real,X} <: AbstractArray{T,1}
    start::T
    stop::T
    len::Int
    extra::Tuple{X,X}
    function LogRange{T}(start::T, stop::T, len::Int) where {T<:Real}
        if T <: Integer
            # LogRange{Int}(1, 512, 4) produces InexactError: Int64(7.999999999999998)
            throw(ArgumentError("LogRange{T} does not support integer types"))
        end
        if iszero(start) || iszero(stop)
            throw(DomainError((start, stop),
                "LogRange cannot start or stop at zero"))
        elseif start < 0 || stop < 0
            # log would throw, but _log_twice64_unchecked does not
            throw(DomainError((start, stop),
                "LogRange does not accept negative numbers"))
        elseif !isfinite(start) || !isfinite(stop)
            throw(DomainError((start, stop),
                "LogRange is only defined for finite start & stop"))
        elseif len < 0
            throw(ArgumentError(LazyString(
                "LogRange(", start, ", ", stop, ", ", len, "): can't have negative length")))
        elseif len == 1 && start != stop
            throw(ArgumentError(LazyString(
                "LogRange(", start, ", ", stop, ", ", len, "): endpoints differ, while length is 1")))
        end
        ex = _logrange_extra(start, stop, len)
        new{T,typeof(ex[1])}(start, stop, len, ex)
    end
end

function LogRange{T}(start::Real, stop::Real, len::Integer) where {T}
    LogRange{T}(convert(T, start), convert(T, stop), convert(Int, len))
end
function LogRange(start::Real, stop::Real, len::Integer)
    T = float(promote_type(typeof(start), typeof(stop)))
    LogRange{T}(convert(T, start), convert(T, stop), convert(Int, len))
end

size(r::LogRange) = (r.len,)
length(r::LogRange) = r.len

first(r::LogRange) = r.start
last(r::LogRange) = r.stop

function _logrange_extra(a::Real, b::Real, len::Int)
    loga = log(1.0 * a)  # widen to at least Float64
    logb = log(1.0 * b)
    (loga/(len-1), logb/(len-1))
end
function _logrange_extra(a::Float64, b::Float64, len::Int)
    loga = _log_twice64_unchecked(a)
    logb = _log_twice64_unchecked(b)
    # The reason not to do linear interpolation on log(a)..log(b) in `getindex` is
    # that division of TwicePrecision is quite slow, so do it once on construction:
    (loga/(len-1), logb/(len-1))
end

function getindex(r::LogRange{T}, i::Int) where {T}
    @inline
    @boundscheck checkbounds(r, i)
    i == 1 && return r.start
    i == r.len && return r.stop
    # Main path uses Math.exp_impl for TwicePrecision, but is not perfectly
    # accurate, hence the special cases for endpoints above.
    logx = (r.len-i) * r.extra[1] + (i-1) * r.extra[2]
    x = _exp_allowing_twice64(logx)
    return T(x)
end

function show(io::IO, r::LogRange{T}) where {T}
    print(io, "LogRange{", T, "}(")
    ioc = IOContext(io, :typeinfo => T)
    show(ioc, first(r))
    print(io, ", ")
    show(ioc, last(r))
    print(io, ", ")
    show(io, length(r))
    print(io, ')')
end

# Implementation detail of @world
# The rest of this is defined in essentials.jl, but UnitRange is not available
function _resolve_in_world(worlds::UnitRange, gr::GlobalRef)
    # Validate that this binding's reference covers the entire world range
    bpart = lookup_binding_partition(UInt(first(worlds)), gr)
    if bpart.max_world < last(worlds)
        error("Binding does not cover the full world range")
    end
    _resolve_in_world(UInt(last(worlds)), gr)
end
