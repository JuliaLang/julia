# This file is a part of Julia. License is MIT: https://julialang.org/license

# The epochs used for date rounding are based on ISO 8601's "year zero" notation
const DATEEPOCH = value(Date(0))
const DATETIMEEPOCH = value(DateTime(0))

# According to ISO 8601, the first day of the first week of year 0000 is 0000-01-03
const WEEKEPOCH = value(Date(0, 1, 3))

const ConvertiblePeriod = Union{TimePeriod, Week, Day}
const TimeTypeOrPeriod = Union{TimeType, ConvertiblePeriod}

"""
    epochdays2date(days)::Date

Take the number of days since the rounding epoch (`0000-01-01T00:00:00`) and return the
corresponding `Date`.
"""
epochdays2date(i) = Date(UTD(DATEEPOCH + Int64(i)))

"""
    epochms2datetime(milliseconds)::DateTime

Take the number of milliseconds since the rounding epoch (`0000-01-01T00:00:00`) and
return the corresponding `DateTime`.
"""
epochms2datetime(i) = DateTime(UTM(DATETIMEEPOCH + Int64(i)))

"""
    date2epochdays(dt::Date)::Int64

Take the given `Date` and return the number of days since the rounding epoch
(`0000-01-01T00:00:00`) as an [`Int64`](@ref).
"""
date2epochdays(dt::Date) = value(dt) - DATEEPOCH

"""
    datetime2epochms(dt::DateTime)::Int64

Take the given `DateTime` and return the number of milliseconds since the rounding epoch
(`0000-01-01T00:00:00`) as an [`Int64`](@ref).
"""
datetime2epochms(dt::DateTime) = value(dt) - DATETIMEEPOCH

function Base.floor(dt::Date, p::Year)
    value(p) < 1 && throw(DomainError(p))
    years = year(dt)
    return Date(years - mod(years, value(p)))
end

function Base.floor(dt::Date, p::Month)
    value(p) < 1 && throw(DomainError(p))
    y, m = yearmonth(dt)
    months_since_epoch = y * 12 + m - 1
    month_offset = months_since_epoch - mod(months_since_epoch, value(p))
    target_month = mod(month_offset, 12) + 1
    target_year = div(month_offset, 12) - (month_offset < 0 && target_month != 1)
    return Date(target_year, target_month)
end

function Base.floor(dt::Date, p::Quarter)
    return floor(dt, Month(p))
end


function Base.floor(dt::Date, p::Week)
    value(p) < 1 && throw(DomainError(p))
    days = value(dt) - WEEKEPOCH
    days = days - mod(days, value(Day(p)))
    return Date(UTD(WEEKEPOCH + Int64(days)))
end

function Base.floor(dt::Date, p::Day)
    value(p) < 1 && throw(DomainError(p))
    days = date2epochdays(dt)
    return epochdays2date(days - mod(days, value(p)))
end

Base.floor(dt::DateTime, p::DatePeriod) = DateTime(Base.floor(Date(dt), p))

function Base.floor(dt::DateTime, p::TimePeriod)
    value(p) < 1 && throw(DomainError(p))
    milliseconds = datetime2epochms(dt)
    return epochms2datetime(milliseconds - mod(milliseconds, value(Millisecond(p))))
end

function Base.floor(t::Time, p::TimePeriod)
    value(p) < 1 && throw(DomainError(p))
    nanoseconds = value(t)
    return Time(Nanosecond(nanoseconds - mod(nanoseconds, value(Nanosecond(p)))))
end

# Timestamp rounding computes the floor and the ceiling of `dt` in exact nanoseconds since
# the Unix epoch (Int128, or a Rational below a nanosecond), so a bound past the range
# does not wrap. The chosen bound must fit in Timestamp{P}, or an InexactError is thrown.
# `upper = false` skips the ceiling. As for Date and DateTime, months count from 0000-01,
# weeks from Monday 0000-01-03, and other periods from 0000-01-01.
function timestamp_rounding_value(dt::Timestamp{P}, ns, op::Symbol) where {P}
    ticks, remainder = divrem(ns, timestamp_scale(P))
    iszero(remainder) && value(typemin(P)) <= ticks <= value(typemax(P)) ||
        throw(InexactError(op, Timestamp{P}, dt))
    return Timestamp{P}(UTInstant(P(ticks)))
end

# Rata Die day of the first day of month `m` of year `y`. A very large year or
# rounding period can require more than Int128 nanoseconds.
@inline function timestamp_rounding_days(y, m)
    if typemin(Int64) ÷ 366 + 1 <= y <= typemax(Int64) ÷ 366 - 1
        return Int128(totaldays(Int64(y), Int64(m), 1))
    end
    return totaldays(big(y), m, 1)
end

# `months` is the month of `dt`, counted from 0000-01, and `step` is the period in months
@inline function timestamp_month_bounds(dt::Timestamp, months, step, upper::Bool)
    lower = months - mod(months, step)
    fy, fm = fldmod(lower, 12)
    f = (timestamp_rounding_days(fy, fm + 1) - UNIXEPOCHDAYS) * NS_PER_DAY
    upper || return f, f
    x = widen(value(dt)) * timestamp_scale(typeof(dt))
    x == f && return f, f
    cy, cm = fldmod(lower + step, 12)
    c = (timestamp_rounding_days(cy, cm + 1) - UNIXEPOCHDAYS) * NS_PER_DAY
    return f, c
end

@inline function timestamp_rounding_bounds(dt::Timestamp, p::Union{Year,Quarter,Month}, upper::Bool)
    value(p) < 1 && throw(DomainError(p))
    y, m = yearmonth(dt)
    months = 12y + m - 1
    step = Int128(value(p)) * (p isa Year ? 12 : p isa Quarter ? 3 : 1)
    if step <= typemax(Int64)
        return timestamp_month_bounds(dt, months, Int64(step), upper)
    end
    return timestamp_month_bounds(dt, Int128(months), step, upper)
end

@inline function timestamp_rounding_bounds(dt::Timestamp, p::Union{FixedPeriod,TimePeriod}, upper::Bool)
    value(p) < 1 && throw(DomainError(p))
    epoch = p isa Week ? WEEKEPOCH : DATEEPOCH
    epochns = Int128(UNIXEPOCHDAYS - epoch) * NS_PER_DAY
    x = widen(value(dt)) * timestamp_scale(typeof(dt))
    step = widen(value(p)) * timestamp_period_scale(typeof(p))
    f = x - mod(x + epochns, step)
    return f, !upper || x == f ? f : f + step
end

Base.floor(dt::Timestamp, p::Period) =
    timestamp_rounding_value(dt, first(timestamp_rounding_bounds(dt, p, false)), :floor)
Base.ceil(dt::Timestamp, p::Period) =
    timestamp_rounding_value(dt, last(timestamp_rounding_bounds(dt, p, true)), :ceil)
function floorceil(dt::Timestamp, p::Period)
    f, c = timestamp_rounding_bounds(dt, p, true)
    return timestamp_rounding_value(dt, f, :floor), timestamp_rounding_value(dt, c, :ceil)
end
function Base.round(dt::Timestamp, p::Period, ::RoundingMode{:NearestTiesUp})
    f, c = timestamp_rounding_bounds(dt, p, true)
    x = widen(value(dt)) * timestamp_scale(typeof(dt))
    return timestamp_rounding_value(dt, x - f < c - x ? f : c, :round)
end

"""
    floor(x::Period, precision::T) where T <: Union{TimePeriod, Week, Day} -> T
    floor(::Type{T}, x::Period) where T <: Union{TimePeriod, Week, Day} -> T

Round `x` down to the nearest multiple of `precision`. If `x` and `precision` are different
subtypes of `Period`, the return value will have the same type as `precision`.

For convenience, `precision` may be a type instead of a value. When `precision` is a type,
pass it first: `floor(Dates.Hour, x)` is a shortcut for `floor(x, Dates.Hour(1))`.
When `precision` is a value, pass it second: `floor(Day(16), Week(1))`.

!!! compat "Julia 1.15"
    The `floor(::Type{<:Period}, x)` method was added in Julia 1.15.

```jldoctest
julia> floor(Week, Day(16))
2 weeks

julia> floor(Minute(44), Minute(15))
30 minutes

julia> floor(Day, Hour(36))
1 day
```

Rounding to a `precision` of `Month`s or `Year`s is not supported, as these `Period`s are of
inconsistent length.
"""
function Base.floor(x::ConvertiblePeriod, precision::T) where T <: ConvertiblePeriod
    value(precision) < 1 && throw(DomainError(precision))
    _x, _precision = promote(x, precision)
    return T(_x - mod(_x, _precision))
end

"""
    floor(p::Period, dt::TimeType)::TimeType
    floor(dt::TimeType, p::Period)::TimeType

Return the nearest `Date`, `DateTime`, or `Timestamp` less than or equal to `dt`
at resolution `p`.

For convenience, `p` may be a type instead of a value: `floor(Dates.Hour, dt)` is a shortcut
for `floor(Dates.Hour(1), dt)`. The legacy order `floor(dt, p)` is also supported.

!!! compat "Julia 1.15"
    The period-first argument order `floor(p, dt)` was added in Julia 1.15.

```jldoctest
julia> floor(Month, Date(1985, 8, 16))
1985-08-01

julia> floor(Minute(15), DateTime(2013, 2, 13, 0, 31, 20))
2013-02-13T00:30:00

julia> floor(Day, DateTime(2016, 8, 6, 12, 0, 0))
2016-08-06T00:00:00
```
"""
Base.floor(::Dates.TimeType, ::Dates.Period)

"""
    ceil(p::Period, dt::TimeType)::TimeType
    ceil(dt::TimeType, p::Period)::TimeType

Return the nearest `Date`, `DateTime`, or `Timestamp` greater than or equal to
`dt` at resolution `p`.

For convenience, `p` may be a type instead of a value: `ceil(Dates.Hour, dt)` is a shortcut
for `ceil(Dates.Hour(1), dt)`. The legacy order `ceil(dt, p)` is also supported.

!!! compat "Julia 1.15"
    The period-first argument order `ceil(p, dt)` was added in Julia 1.15.

```jldoctest
julia> ceil(Month, Date(1985, 8, 16))
1985-09-01

julia> ceil(Minute(15), DateTime(2013, 2, 13, 0, 31, 20))
2013-02-13T00:45:00

julia> ceil(Day, DateTime(2016, 8, 6, 12, 0, 0))
2016-08-07T00:00:00
```
"""
function Base.ceil(dt::TimeType, p::Period)
    f = floor(dt, p)
    return (dt == f) ? f : f + p
end

"""
    ceil(x::Period, precision::T) where T <: Union{TimePeriod, Week, Day} -> T
    ceil(::Type{T}, x::Period) where T <: Union{TimePeriod, Week, Day} -> T

Round `x` up to the nearest multiple of `precision`. If `x` and `precision` are different
subtypes of `Period`, the return value will have the same type as `precision`.

For convenience, `precision` may be a type instead of a value. When `precision` is a type,
pass it first: `ceil(Dates.Hour, x)` is a shortcut for `ceil(x, Dates.Hour(1))`.
When `precision` is a value, pass it second: `ceil(Day(16), Week(1))`.

!!! compat "Julia 1.15"
    The `ceil(::Type{<:Period}, x)` method was added in Julia 1.15.

```jldoctest
julia> ceil(Week, Day(16))
3 weeks

julia> ceil(Minute(44), Minute(15))
45 minutes

julia> ceil(Day, Hour(36))
2 days
```

Rounding to a `precision` of `Month`s or `Year`s is not supported, as these `Period`s are of
inconsistent length.
"""
function Base.ceil(x::ConvertiblePeriod, precision::ConvertiblePeriod)
    f = floor(x, precision)
    return (x == f) ? f : f + precision
end

"""
    floorceil(dt::TimeType, p::Period) -> (TimeType, TimeType)

Simultaneously return the `floor` and `ceil` of a `Date`, `DateTime`, or
`Timestamp` at resolution `p`. More efficient than calling both `floor` and
`ceil` individually.
"""
function floorceil(dt::TimeType, p::Period)
    f = floor(dt, p)
    return f, (dt == f) ? f : f + p
end

"""
    floorceil(x::Period, precision::T) where T <: Union{TimePeriod, Week, Day} -> (T, T)

Simultaneously return the `floor` and `ceil` of a `Period` at resolution `precision`.  More efficient
than calling both `floor` and `ceil` individually.
"""
function floorceil(x::ConvertiblePeriod, precision::ConvertiblePeriod)
    f = floor(x, precision)
    return f, (x == f) ? f : f + precision
end

"""
    round(p::Period, dt::TimeType, [r::RoundingMode]) -> TimeType
    round(dt::TimeType, p::Period, [r::RoundingMode]) -> TimeType

Return the `Date`, `DateTime`, or `Timestamp` nearest to `dt` at resolution `p`. By default
(`RoundNearestTiesUp`), ties (e.g., rounding 9:30 to the nearest hour) will be rounded up.

For convenience, `p` may be a type instead of a value: `round(Dates.Hour, dt)` is a shortcut
for `round(Dates.Hour(1), dt)`. The legacy order `round(dt, p)` is also supported.

!!! compat "Julia 1.15"
    The period-first argument order `round(p, dt)` was added in Julia 1.15.

```jldoctest
julia> round(Month, Date(1985, 8, 16))
1985-08-01

julia> round(Minute(15), DateTime(2013, 2, 13, 0, 31, 20))
2013-02-13T00:30:00

julia> round(Day, DateTime(2016, 8, 6, 12, 0, 0))
2016-08-07T00:00:00
```

Valid rounding modes for `round(::Period, ::TimeType, ::RoundingMode)` and
`round(::TimeType, ::Period, ::RoundingMode)` are `RoundNearestTiesUp` (default),
`RoundDown` (`floor`), and `RoundUp` (`ceil`).
"""
function Base.round(dt::TimeType, p::Period, ::RoundingMode{:NearestTiesUp})
    f, c = floorceil(dt, p)
    return (dt - f) < (c - dt) ? f : c
end

function Base.round(t::Time, p::TimePeriod, ::RoundingMode{:NearestTiesUp})
    f = floor(t, p)
    d = t - f
    return d < Nanosecond(p) - d ? f : f + p
end

"""
    round(x::Period, precision::T, [r::RoundingMode]) where T <: Union{TimePeriod, Week, Day} -> T
    round(::Type{T}, x::Period, [r::RoundingMode]) where T <: Union{TimePeriod, Week, Day} -> T

Round `x` to the nearest multiple of `precision`. If `x` and `precision` are different
subtypes of `Period`, the return value will have the same type as `precision`. By default
(`RoundNearestTiesUp`), ties (e.g., rounding 90 minutes to the nearest hour) will be rounded
up.

For convenience, `precision` may be a type instead of a value. When `precision` is a type,
pass it first: `round(Dates.Hour, x)` is a shortcut for `round(x, Dates.Hour(1))`.
When `precision` is a value, pass it second: `round(Day(16), Week(1))`.

!!! compat "Julia 1.15"
    The `round(::Type{<:Period}, x)` method was added in Julia 1.15.

```jldoctest
julia> round(Week, Day(16))
2 weeks

julia> round(Minute(44), Minute(15))
45 minutes

julia> round(Day, Hour(36))
2 days
```

Valid rounding modes for `round(::Period, ::T, ::RoundingMode)` are `RoundNearestTiesUp`
(default), `RoundDown` (`floor`), and `RoundUp` (`ceil`).

Rounding to a `precision` of `Month`s or `Year`s is not supported, as these `Period`s are of
inconsistent length.
"""
function Base.round(x::ConvertiblePeriod, precision::ConvertiblePeriod, ::RoundingMode{:NearestTiesUp})
    f, c = floorceil(x, precision)
    _x, _f, _c = promote(x, f, c)
    return (_x - _f) < (_c - _x) ? f : c
end

Base.round(x::TimeTypeOrPeriod, p::Period, ::RoundingMode{:Down}) = Base.floor(x, p)
Base.round(x::TimeTypeOrPeriod, p::Period, ::RoundingMode{:Up}) = Base.ceil(x, p)

# No implementation of other `RoundingMode`s: rounding to nearest "even" is skipped because
# "even" is not defined for Period; rounding toward/away from zero is skipped because ISO
# 8601's year 0000 is not really "zero".
Base.round(::TimeTypeOrPeriod, p::Period, ::RoundingMode) = throw(DomainError(p))

# Default to RoundNearestTiesUp.
Base.round(x::TimeTypeOrPeriod, p::Period) = Base.round(x, p, RoundNearestTiesUp)

# Make rounding functions callable using Period types in addition to values.
Base.floor(x::TimeTypeOrPeriod, ::Type{P}) where P <: Period = Base.floor(x, oneunit(P))
Base.ceil(x::TimeTypeOrPeriod, ::Type{P}) where P <: Period = Base.ceil(x, oneunit(P))
Base.floor(::Type{Date}, x::TimeTypeOrPeriod, ::Type{P}) where P <: Period = Base.floor(Date(x), oneunit(P))
Base.ceil(::Type{Date}, x::TimeTypeOrPeriod, ::Type{P}) where P <: Period = Base.ceil(Date(x), oneunit(P))

function Base.round(x::TimeTypeOrPeriod, ::Type{P}, r::RoundingMode=RoundNearestTiesUp) where P <: Period
    return Base.round(x, oneunit(P), r)
end

function Base.round(::Type{Date}, x::TimeTypeOrPeriod, ::Type{P}, r::RoundingMode=RoundNearestTiesUp) where P <: Period
    return Base.round(Date(x), oneunit(P), r)
end

# Standard argument order: period or period type first, value second.
Base.floor(p::Period, dt::TimeType) = Base.floor(dt, p)
Base.ceil(p::Period, dt::TimeType) = Base.ceil(dt, p)
Base.round(p::Period, dt::TimeType, r::RoundingMode=RoundNearestTiesUp) = Base.round(dt, p, r)

Base.floor(::Type{P}, x::TimeTypeOrPeriod) where P <: Period = Base.floor(x, oneunit(P))
Base.ceil(::Type{P}, x::TimeTypeOrPeriod) where P <: Period = Base.ceil(x, oneunit(P))
Base.round(::Type{P}, x::TimeTypeOrPeriod, r::RoundingMode=RoundNearestTiesUp) where P <: Period =
    Base.round(x, oneunit(P), r)
