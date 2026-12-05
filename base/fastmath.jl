# This file is a part of Julia. License is MIT: https://julialang.org/license

# Support for @fastmath

# This module provides versions of math functions that may violate
# strict IEEE semantics.

# This allows the following transformations. For more information see
# https://llvm.org/docs/LangRef.html#fast-math-flags:
# nnan: No NaNs - Allow optimizations to assume the arguments and
#       result are not NaN. Such optimizations are required to retain
#       defined behavior over NaNs, but the value of the result is
#       undefined.
# ninf: No Infs - Allow optimizations to assume the arguments and
#       result are not +/-Inf. Such optimizations are required to
#       retain defined behavior over +/-Inf, but the value of the
#       result is undefined.
# nsz:  No Signed Zeros - Allow optimizations to treat the sign of a
#       zero argument or result as insignificant.
# arcp: Allow Reciprocal - Allow optimizations to use the reciprocal
#       of an argument rather than perform division.
# fast: Fast - Allow algebraically equivalent transformations that may
#       dramatically change results in floating point (e.g.
#       reassociate). This flag implies all the others.

module FastMath

export @fastmath

import Core.Intrinsics: sqrt_llvm_fast, neg_float_fast,
    add_float_fast, sub_float_fast, mul_float_fast, div_float_fast, min_float_fast, max_float_fast,
    eq_float_fast, ne_float_fast, lt_float_fast, le_float_fast
import Base: afoldl

const fast_op =
    Dict(# basic arithmetic
         :+ => :add_fast,
         :- => :sub_fast,
         :* => :mul_fast,
         :/ => :div_fast,
         :(==) => :eq_fast,
         :!= => :ne_fast,
         :< => :lt_fast,
         :<= => :le_fast,
         :> => :gt_fast,
         :>= => :ge_fast,
         :abs => :abs_fast,
         :abs2 => :abs2_fast,
         :cmp => :cmp_fast,
         :conj => :conj_fast,
         :inv => :inv_fast,
         :rem => :rem_fast,
         :sign => :sign_fast,
         :isfinite => :isfinite_fast,
         :isinf => :isinf_fast,
         :isnan => :isnan_fast,
         :issubnormal => :issubnormal_fast,
         # math functions
         :^ => :pow_fast,
         :acos => :acos_fast,
         :acosh => :acosh_fast,
         :angle => :angle_fast,
         :asin => :asin_fast,
         :asinh => :asinh_fast,
         :atan => :atan_fast,
         :atanh => :atanh_fast,
         :cbrt => :cbrt_fast,
         :cis => :cis_fast,
         :cos => :cos_fast,
         :cosh => :cosh_fast,
         :exp10 => :exp10_fast,
         :exp2 => :exp2_fast,
         :exp => :exp_fast,
         :expm1 => :expm1_fast,
         :hypot => :hypot_fast,
         :log10 => :log10_fast,
         :log1p => :log1p_fast,
         :log2 => :log2_fast,
         :log => :log_fast,
         :max => :max_fast,
         :min => :min_fast,
         :minmax => :minmax_fast,
         :sin => :sin_fast,
         :sincos => :sincos_fast,
         :sinh => :sinh_fast,
         :sqrt => :sqrt_fast,
         :tan => :tan_fast,
         :tanh => :tanh_fast,
         # reductions
         :maximum => :maximum_fast,
         :minimum => :minimum_fast,
         :maximum! => :maximum!_fast,
         :minimum! => :minimum!_fast)

const rewrite_op =
    Dict(:+= => :+,
         :-= => :-,
         :*= => :*,
         :/= => :/,
         :^= => :^)

function make_fastmath(expr::Expr)
    if expr.head === :quote || is_fastmath_disable_macrocall(expr)
        return expr
    elseif expr.head === :call && expr.args[1] === :^
        ea = expr.args
        if length(ea) >= 3 && isa(ea[3], Int)
            # mimic Julia's literal_pow lowering of literal integer powers
            return Expr(:call, :(Base.FastMath.pow_fast), make_fastmath(ea[2]), Val(ea[3]))
        end
    end
    op = get(rewrite_op, expr.head, :nothing)
    if op !== :nothing
        var = expr.args[1]
        rhs = expr.args[2]
        if isa(var, Symbol)
            # simple assignment
            expr = :($var = $op($var, $rhs))
        end
        # It is hard to optimize array[i += 1] += 1
        # and array[end] += 1 without bugs. (#47241)
        # We settle for not optimizing the op= call.
    end
    Base.exprarray(make_fastmath(expr.head), Base.mapany(make_fastmath, expr.args))
end
function make_fastmath(symb::Symbol)
    fast_symb = get(fast_op, symb, :nothing)
    if fast_symb === :nothing
        return symb
    end
    :(Base.FastMath.$fast_symb)
end
make_fastmath(expr) = expr

# Fine-grained fast-math flags

# Flag bits, sync with JL_FASTMATH_* in src/julia_internal.h
const FLAG_REASSOC  = UInt32(1) << 0
const FLAG_NNAN     = UInt32(1) << 1
const FLAG_NINF     = UInt32(1) << 2
const FLAG_NSZ      = UInt32(1) << 3
const FLAG_ARCP     = UInt32(1) << 4
const FLAG_CONTRACT = UInt32(1) << 5
const FLAG_AFN      = UInt32(1) << 6
const FLAG_ALL      = (UInt32(1) << 7) - UInt32(1)

const FLAG_NAMES = (:reassoc => FLAG_REASSOC, :nnan => FLAG_NNAN, :ninf => FLAG_NINF,
                    :nsz => FLAG_NSZ, :arcp => FLAG_ARCP, :contract => FLAG_CONTRACT,
                    :afn => FLAG_AFN)

function flag_bit(name::Symbol)
    name === :fast && return FLAG_ALL
    for (n, b) in FLAG_NAMES
        n === name && return b
    end
    throw(ArgumentError("unknown fast-math flag :$name, expected one of :fast, " *
                        join((repr(n) for (n, _) in FLAG_NAMES), ", ")))
end

# The flag bits for the flags argument of `@fastmath`: `:name` or `(:name1, :name2, ...)`
# Marker for `@fastmath :disable` regions, sync with JL_FASTMATH_DISABLE
const FLAG_DISABLE = UInt32(1) << 7

function literal_flag_bits(flags)
    if isa(flags, QuoteNode) && isa(flags.value, Symbol)
        flags.value === :disable && return FLAG_DISABLE
        return flag_bit(flags.value)
    elseif isa(flags, Expr) && flags.head === :tuple &&
            all(a -> isa(a, QuoteNode) && isa(a.value, Symbol), flags.args)
        bits = UInt32(0)
        for a in flags.args
            # spelled out on its own, so that e.g. generated code cannot ask for it by accident
            a.value === :disable &&
                throw(ArgumentError("@fastmath: `:disable` cannot be combined with other flags"))
            bits |= flag_bit(a.value)
        end
        return bits
    end
    throw(ArgumentError("@fastmath: the flags must be a literal flag name like `:nsz`, " *
                        "a tuple of them, or `:disable`, got `$flags`"))
end

# Whether `ex` is a `@fastmath :disable` macro call, which the rewrite of plain `@fastmath`
# leaves alone
function is_fastmath_disable_macrocall(@nospecialize ex)
    isa(ex, Expr) && ex.head === :macrocall || return false
    name = ex.args[1]
    if isa(name, Expr) && name.head === :. && length(name.args) == 2 && isa(name.args[2], QuoteNode)
        name = name.args[2].value
    elseif isa(name, GlobalRef)
        name = name.name
    end
    return (name === Symbol("@fastmath") && length(ex.args) == 4 &&
            ex.args[3] == QuoteNode(:disable))
end

# Run `body` with the fast-math flags `bits`.
# The compiler sets the flags on the statements between the `:fastmath` markers.
function fastmath_region(body, bits::UInt32)
    val = gensym("fastmath_val")
    return Expr(:block, Expr(:fastmath, bits), Expr(:local, Expr(:(=), val, body)),
                Expr(:fastmath), val)
end

# Mark `ex` and the bodies of the functions (including closures and generators)
# defined in it as running with the fast-math flags `bits`.
function add_fastmath_regions(ex, bits::UInt32)
    ex = add_fastmath_regions_inner(ex, bits)
    Base.is_function_def(ex) && return ex
    return fastmath_region(ex, bits)
end
function add_fastmath_regions_inner(ex, bits::UInt32)
    isa(ex, Expr) || return ex
    ex.head === :quote && return ex
    if Base.is_function_def(ex) && length(ex.args) == 2
        body = add_fastmath_regions_inner(ex.args[2], bits)
        return Expr(ex.head, ex.args[1], fastmath_region(body, bits))
    elseif ex.head === :generator
        body = add_fastmath_regions_inner(ex.args[1], bits)
        return Expr(:generator, fastmath_region(body, bits),
                    Any[add_fastmath_regions_inner(a, bits) for a in ex.args[2:end]]...)
    end
    return Base.exprarray(ex.head, Base.mapany(a -> add_fastmath_regions_inner(a, bits), ex.args))
end

"""
    @fastmath expr
    @fastmath flags expr

Execute a transformed version of the expression, which calls functions that
may violate strict IEEE semantics. This allows the fastest possible operation,
but results are undefined -- be careful when doing this, as it may change numerical
results.

This sets the [LLVM Fast-Math flags](https://llvm.org/docs/LangRef.html#fast-math-flags),
and corresponds to the `-ffast-math` option in clang. See [the notes on performance
annotations](@ref man-performance-annotations) for more details.

Without `flags`, the transformation is syntactic: calls to supported functions and operators
such as `+` or `sin` in `expr` are replaced with calls to their counterparts in
`Base.FastMath` (e.g. `Base.FastMath.sin_fast`), regardless of what these names
refer to in the current scope. For arguments without a fast-math implementation,
these fall back to the `Base` functions (e.g. `Base.sin`). In addition, the methods marked
with [`@inherit_fastmath`](@ref Base.@inherit_fastmath) that are called in `expr` get all flags.

With a `flags` argument, only the given flags are allowed. `flags` is a literal flag name
(e.g. `:nsz`) or a tuple of them (e.g. `(:contract, :nsz)`). The names are those of the LLVM
fast-math flags: `:reassoc`, `:nnan`, `:ninf`, `:nsz`, `:arcp`, `:contract` and `:afn`.
`:fast` means all of them. Nested regions add their flags to those of the enclosing
regions. This form does not rewrite the expression. Instead, the compiler
passes the flags to the methods called in `expr` that are marked with
[`@inherit_fastmath`](@ref Base.@inherit_fastmath), such as the floating-point
arithmetic of `Base`, including when they are not inlined. Other methods do not get the flags.
The flags can also make checks unnecessary: e.g. `isnan` returns `false` when `:nnan` is
allowed, and functions like `log` skip their checks for NaN or infinite arguments. Arguments
outside of the domain of a function still throw a `DomainError`.

`@fastmath :disable expr` runs `expr` without any fast-math flags, i.e. without those of
enclosing `@fastmath` regions and without those a method marked with `@inherit_fastmath`
inherited from its caller. `@fastmath` regions inside `expr` add their flags again, and an
enclosing plain `@fastmath` does not rewrite `expr`. `:disable` cannot be combined with
other names.

!!! compat "Julia 1.15"
    The `flags` argument requires at least Julia 1.15.

# Examples
```jldoctest; filter = r"#\\d+"
julia> @fastmath 1+2
3

julia> @fastmath(sin(3))
0.1411200080598672

julia> @macroexpand @fastmath sin(x) + y
quote
    $(Expr(:fastmath, 0x0000007f))
    local var"##fastmath_val#1" = Base.FastMath.add_fast(Base.FastMath.sin_fast(x), y)
    $(Expr(:fastmath))
    var"##fastmath_val#1"
end

julia> @fastmath (:contract, :nsz) muladd(1.0, 2.0, -0.0)
2.0
```
"""
macro fastmath(expr)
    esc(add_fastmath_regions(make_fastmath(expr), FLAG_ALL))
end
macro fastmath(flags, expr)
    esc(add_fastmath_regions(expr, literal_flag_bits(flags)))
end

"""
    FastMath.@fastmath_flags()

Return the fast-math flags that the code at this point runs with, as a `UInt32` bit mask.
These are the flags of an enclosing `@fastmath flags` region, or the flags that a method
marked with [`@inherit_fastmath`](@ref Base.@inherit_fastmath) inherited from its caller.
The compiler knows them for each version of a method it compiles, so code that depends on
them is constant folded. Code that is not compiled sees no flags.

See also [`FastMath.@fastmath_allows`](@ref).

!!! compat "Julia 1.15"
    This macro requires at least Julia 1.15.
"""
macro fastmath_flags()
    return :(Core._fastmath_flags())
end

"""
    FastMath.@fastmath_allows(flags...)

Whether all the given fast-math flags (names as for [`@fastmath`](@ref), e.g. `:nnan`)
are allowed for the code at this point, see [`FastMath.@fastmath_flags`](@ref).
This lets a method marked with [`@inherit_fastmath`](@ref Base.@inherit_fastmath) skip work
that is only needed for the cases the flags exclude, e.g. a check for NaN arguments.

# Examples
```jldoctest
julia> Base.@inherit_fastmath function nan_to_zero(x)
           Base.FastMath.@fastmath_allows(:nnan) && return x
           return isnan(x) ? zero(x) : x
       end;

julia> nan_to_zero(NaN)
0.0

julia> f(x) = @fastmath :nnan nan_to_zero(x); # the version of `nan_to_zero` used here has no check
```

!!! compat "Julia 1.15"
    This macro requires at least Julia 1.15.
"""
macro fastmath_allows(flags...)
    bits = UInt32(0)
    for flag in flags
        (isa(flag, QuoteNode) && isa(flag.value, Symbol)) ||
            throw(ArgumentError("@fastmath_allows: expected flag names like `:nnan`, got `$flag`"))
        bits |= flag_bit(flag.value)
    end
    return :(Core.:(===)(Core.Intrinsics.and_int(Core._fastmath_flags(), $bits), $bits))
end


# Basic arithmetic

const FloatTypes = Union{Float16,Float32,Float64}

sub_fast(x::FloatTypes) = neg_float_fast(x)

add_fast(x::T, y::T) where {T<:FloatTypes} = add_float_fast(x, y)
sub_fast(x::T, y::T) where {T<:FloatTypes} = sub_float_fast(x, y)
mul_fast(x::T, y::T) where {T<:FloatTypes} = mul_float_fast(x, y)
div_fast(x::T, y::T) where {T<:FloatTypes} = div_float_fast(x, y)
max_fast(x::T, y::T) where {T<:FloatTypes} = max_float_fast(x, y)
min_fast(x::T, y::T) where {T<:FloatTypes} = min_float_fast(x, y)
minmax_fast(x::T, y::T) where {T<:FloatTypes} = (min_fast(x, y), max_fast(x, y))

@fastmath begin
    cmp_fast(x::T, y::T) where {T<:FloatTypes} = ifelse(x==y, 0, ifelse(x<y, -1, +1))
    log_fast(b::T, x::T) where {T<:FloatTypes} = log_fast(x)/log_fast(b)
end

eq_fast(x::T, y::T) where {T<:FloatTypes} = eq_float_fast(x, y)
ne_fast(x::T, y::T) where {T<:FloatTypes} = ne_float_fast(x, y)
lt_fast(x::T, y::T) where {T<:FloatTypes} = lt_float_fast(x, y)
le_fast(x::T, y::T) where {T<:FloatTypes} = le_float_fast(x, y)
gt_fast(x, y) = lt_fast(y, x)
ge_fast(x, y) = le_fast(y, x)

isinf_fast(x) = false
isfinite_fast(x) = true
isnan_fast(x) = false
issubnormal_fast(x) = false

# complex numbers

ComplexTypes = Union{ComplexF32, ComplexF64}

@fastmath begin
    abs_fast(x::ComplexTypes) = hypot(real(x), imag(x))
    abs2_fast(x::ComplexTypes) = real(x)*real(x) + imag(x)*imag(x)
    conj_fast(x::T) where {T<:ComplexTypes} = T(real(x), -imag(x))
    inv_fast(x::ComplexTypes) = conj(x) / abs2(x)
    sign_fast(x::ComplexTypes) = x == 0 ? float(zero(x)) : x/abs(x)

    add_fast(x::T, y::T) where {T<:ComplexTypes} =
        T(real(x)+real(y), imag(x)+imag(y))
    add_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        Complex{T}(real(x)+b, imag(x))
    add_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(a+real(y), imag(y))

    sub_fast(x::T, y::T) where {T<:ComplexTypes} =
        T(real(x)-real(y), imag(x)-imag(y))
    sub_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        Complex{T}(real(x)-b, imag(x))
    sub_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(a-real(y), -imag(y))

    mul_fast(x::T, y::T) where {T<:ComplexTypes} =
        T(real(x)*real(y) - imag(x)*imag(y),
          real(x)*imag(y) + imag(x)*real(y))
    mul_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        Complex{T}(real(x)*b, imag(x)*b)
    mul_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(a*real(y), a*imag(y))

    @inline div_fast(x::T, y::T) where {T<:ComplexTypes} =
        T(real(x)*real(y) + imag(x)*imag(y),
          imag(x)*real(y) - real(x)*imag(y)) / abs2(y)
    div_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        Complex{T}(real(x)/b, imag(x)/b)
    div_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(a*real(y), -a*imag(y)) / abs2(y)

    eq_fast(x::T, y::T) where {T<:ComplexTypes} =
        (real(x)==real(y)) & (imag(x)==imag(y))
    eq_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        (real(x)==b) & (imag(x)==T(0))
    eq_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        (a==real(y)) & (T(0)==imag(y))

    ne_fast(x::T, y::T) where {T<:ComplexTypes} = !(x==y)

end

# fall-back implementations and type promotion

for op in (:abs, :abs2, :conj, :inv, :sign)
    op_fast = fast_op[op]
    @eval begin
        # fall-back implementation for non-numeric types
        $op_fast(xs...) = $op(xs...)
    end
end

for op in (:-, :/, :(==), :!=, :<, :<=, :cmp, :rem, :minmax)
    op_fast = fast_op[op]
    @eval begin
        # fall-back implementation for non-numeric types
        $op_fast(xs...) = $op(xs...)
        # type promotion
        $op_fast(x::Number, y::Number, zs::Number...) =
            $op_fast(promote(x,y,zs...)...)
        # fall-back implementation that applies after promotion
        $op_fast(x::T,ys::T...) where {T<:Number} = $op(x,ys...)
    end
end

for op in (:+, :*, :min, :max)
    op_fast = fast_op[op]
    @eval begin
        $op_fast(x) = $op(x)
        # fall-back implementation for non-numeric types
        $op_fast(x, y) = $op(x, y)
        # type promotion
        $op_fast(x::Number, y::Number) =
            $op_fast(promote(x,y)...)
        # fall-back implementation that applies after promotion
        $op_fast(x::T,y::T) where {T<:Number} = $op(x,y)
        # note: these definitions must not cause a dispatch loop when +(a,b) is
        # not defined, and must only try to call 2-argument definitions, so
        # that defining +(a,b) is sufficient for full functionality.
        ($op_fast)(a, b, c, xs...) = (@inline; afoldl($op_fast, ($op_fast)(($op_fast)(a,b),c), xs...))
        # a further concern is that it's easy for a type like (Int,Int...)
        # to match many definitions, so we need to keep the number of
        # definitions down to avoid losing type information.
        # type promotion
        $op_fast(a::Number, b::Number, c::Number, xs::Number...) =
            $op_fast(promote(a,b,c,xs...)...)
        # fall-back implementation that applies after promotion
        $op_fast(a::T, b::T, c::T, xs::T...) where {T<:Number} = (@inline; afoldl($op_fast, ($op_fast)(($op_fast)(a,b),c), xs...))
    end
end

# Math functions
exp2_fast(x::Union{Float32,Float64})  = Base.Math.exp2_fast(x)
exp_fast(x::Union{Float32,Float64})   = Base.Math.exp_fast(x)
exp10_fast(x::Union{Float32,Float64}) = Base.Math.exp10_fast(x)

# builtins

@inline function pow_fast(x::T, y::Integer) where T <: Base.IEEEFloat
    z = y % Int32
    z == y ? pow_fast(x, z) : x^y
end
pow_fast(x::Float16, y::Int32) = ccall("llvm.powi", llvmcall, Float16, (Float16, Int32), x, y)
pow_fast(x::Float32, y::Int32) = ccall("llvm.powi", llvmcall, Float32, (Float32, Int32), x, y)
pow_fast(x::Float64, y::Int32) = ccall("llvm.powi", llvmcall, Float64, (Float64, Int32), x, y)
pow_fast(x::FloatTypes, ::Val{p}) where {p} = pow_fast(x, p) # inlines already via llvm.powi
@inline pow_fast(x, v::Val) = Base.literal_pow(^, x, v)

sqrt_fast(x::FloatTypes) = sqrt_llvm_fast(x)
sincos_fast(v::FloatTypes) = sincos(v)

@inline function sincos_fast(v::Float16)
    s, c = sincos_fast(Float32(v))
    return Float16(s), Float16(c)
end
sincos_fast(v::AbstractFloat) = (sin_fast(v), cos_fast(v))
sincos_fast(v::Real) = sincos_fast(float(v)::AbstractFloat)
sincos_fast(v) = (sin_fast(v), cos_fast(v))


function rem_fast(x::T, y::T) where {T<:FloatTypes}
    return @fastmath copysign(Base.rem_internal(abs(x), abs(y)), x)
end

@fastmath begin
    hypot_fast(x::T, y::T, xs::T...) where {T<:FloatTypes} =
        sqrt(+(map(v -> v*v, (x, y, xs...))...))

    # complex numbers

    function cis_fast(x::T) where {T<:FloatTypes}
        s, c = sincos_fast(x)
        Complex{T}(c, s)
    end

    # See <https://en.cppreference.com/w/cpp/numeric/complex>
    pow_fast(x::T, y::T) where {T<:ComplexTypes} = exp(y*log(x))
    pow_fast(x::T, y::Complex{T}) where {T<:FloatTypes} = exp(y*log(x))
    pow_fast(x::Complex{T}, y::T) where {T<:FloatTypes} = exp(y*log(x))
    acos_fast(x::T) where {T<:ComplexTypes} =
        convert(T,π)/2 + im*log(im*x + sqrt(1-x*x))
    acosh_fast(x::ComplexTypes) = log(x + sqrt(x+1) * sqrt(x-1))
    angle_fast(x::ComplexTypes) = atan(imag(x), real(x))
    asin_fast(x::ComplexTypes) = -im*asinh(im*x)
    asinh_fast(x::ComplexTypes) = log(x + sqrt(1+x*x))
    atan_fast(x::ComplexTypes) = -im*atanh(im*x)
    atanh_fast(x::T) where {T<:ComplexTypes} = convert(T,1)/2*(log(1+x) - log(1-x))
    cis_fast(x::ComplexTypes) = exp(-imag(x)) * cis(real(x))
    cos_fast(x::ComplexTypes) = cosh(im*x)
    cosh_fast(x::T) where {T<:ComplexTypes} = convert(T,1)/2*(exp(x) + exp(-x))
    exp10_fast(x::T) where {T<:ComplexTypes} =
        exp10(real(x)) * cis(imag(x)*log(convert(T,10)))
    exp2_fast(x::T) where {T<:ComplexTypes} =
        exp2(real(x)) * cis(imag(x)*log(convert(T,2)))
    exp_fast(x::ComplexTypes) = exp(real(x)) * cis(imag(x))
    expm1_fast(x::ComplexTypes) = exp(x)-1
    log10_fast(x::T) where {T<:ComplexTypes} = log(x) / log(convert(T,10))
    log1p_fast(x::ComplexTypes) = log(1+x)
    log2_fast(x::T) where {T<:ComplexTypes} = log(x) / log(convert(T,2))
    log_fast(x::T) where {T<:ComplexTypes} = T(log(abs2(x))/2, angle(x))
    log_fast(b::T, x::T) where {T<:ComplexTypes} = T(log(x)/log(b))
    sin_fast(x::ComplexTypes) = -im*sinh(im*x)
    sinh_fast(x::T) where {T<:ComplexTypes} = convert(T,1)/2*(exp(x) - exp(-x))
    sqrt_fast(x::ComplexTypes) = sqrt(abs(x)) * cis(angle(x)/2)
    tan_fast(x::ComplexTypes) = -im*tanh(im*x)
    tanh_fast(x::ComplexTypes) = (a=exp(x); b=exp(-x); (a-b)/(a+b))
end

# fall-back implementations and type promotion

for f in (:acos, :acosh, :angle, :asin, :asinh, :atan, :atanh, :cbrt,
          :cis, :cos, :cosh, :exp10, :exp2, :exp, :expm1,
          :log10, :log1p, :log2, :log, :sin, :sinh, :sqrt, :tan,
          :tanh)
    f_fast = fast_op[f]
    @eval begin
        $f_fast(x) = $f(x)
    end
end

for f in (:^, :atan, :log)
    f_fast = fast_op[f]
    @eval begin
        # fall-back implementation for non-numeric types
        $f_fast(x, y) = $f(x, y)
        # type promotion
        $f_fast(x::Number, y::Number) = $f_fast(promote(x, y)...)
        # fall-back implementation that applies after promotion
        $f_fast(x::T, y::T) where {T<:Number} = $f(x, y)
    end
    # Issue 53886 - avoid promotion of Int128 etc to be consistent with non-fastmath
    if f === :^
        @eval $f_fast(x::Number, y::Integer) = $f(x, y)
    end
end

# `hypot` accepts any number of arguments
hypot_fast(x) = hypot(x)
hypot_fast(x, y, xs...) = hypot(x, y, xs...)
hypot_fast(x::Number, y::Number, xs::Number...) = hypot_fast(promote(x, y, xs...)...)
hypot_fast(x::T, y::T, xs::T...) where {T<:Number} = hypot(x, y, xs...)

# Reductions

maximum_fast(a; kw...) = Base.reduce(max_fast, a; kw...)
minimum_fast(a; kw...) = Base.reduce(min_fast, a; kw...)

maximum_fast(f, a; kw...) = Base.mapreduce(f, max_fast, a; kw...)
minimum_fast(f, a; kw...) = Base.mapreduce(f, min_fast, a; kw...)

Base.reducedim_init(f, ::typeof(max_fast), A::AbstractArray, region) =
    Base.reducedim_init(f, max, A::AbstractArray, region)
Base.reducedim_init(f, ::typeof(min_fast), A::AbstractArray, region) =
    Base.reducedim_init(f, min, A::AbstractArray, region)

maximum!_fast(r::AbstractArray, A::AbstractArray; kw...) =
    maximum!_fast(identity, r, A; kw...)
minimum!_fast(r::AbstractArray, A::AbstractArray; kw...) =
    minimum!_fast(identity, r, A; kw...)

maximum!_fast(f::Function, r::AbstractArray, A::AbstractArray; init::Bool=true) =
    Base.mapreducedim!(f, max_fast, Base.initarray!(r, f, max, init, A), A)
minimum!_fast(f::Function, r::AbstractArray, A::AbstractArray; init::Bool=true) =
    Base.mapreducedim!(f, min_fast, Base.initarray!(r, f, min, init, A), A)

end
