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
    eq_float_fast, ne_float_fast, lt_float_fast, le_float_fast,
    sqrt_llvm_fmf, neg_float_fmf, add_float_fmf, sub_float_fmf, mul_float_fmf, div_float_fmf,
    min_float_fmf, max_float_fmf, muladd_float_fmf, eq_float_fmf, ne_float_fmf, lt_float_fmf,
    le_float_fmf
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
    if expr.head === :quote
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

"""
    FastMath.Flags(names::Symbol...)
    FastMath.Flags{bits}()

A set of floating-point fast-math flags, encoded in the type so that methods compiled
for it (inlined or not) use exactly these flags. `@fastmath flags expr` passes it as the
first argument of the `*_fast` functions.

The names are those of the [LLVM fast-math flags](https://llvm.org/docs/LangRef.html#fast-math-flags):
`:reassoc`, `:nnan`, `:ninf`, `:nsz`, `:arcp`, `:contract` and `:afn`. `:fast` means all of them.

Implementations that do not use the flags exactly drop some of them. Dropping a flag is
always valid since the flags only permit optimizations.
"""
struct Flags{F}
    function Flags{F}() where {F}
        (F isa UInt32 && F & ~FLAG_ALL == 0) || throw(ArgumentError("invalid fast-math flags $F"))
        return new{F}()
    end
end
Flags(bits::UInt32) = Flags{bits}()
Flags(fl::Flags) = fl
Flags(names::Symbol...) = Flags(flag_bits(names))
Flags(names::Tuple{Vararg{Symbol}}) = Flags(names...)

# foldable so that e.g. `Flags(:nsz)` is a constant in compiled code
Base.@assume_effects :foldable function flag_bit(name::Symbol)
    name === :fast && return FLAG_ALL
    for (n, b) in FLAG_NAMES
        n === name && return b
    end
    throw(ArgumentError("unknown fast-math flag :$name, expected one of :fast, " *
                        join((repr(n) for (n, _) in FLAG_NAMES), ", ")))
end
Base.@assume_effects :foldable function flag_bits(names::Tuple{Vararg{Symbol}})
    bits = UInt32(0)
    for name in names
        bits |= flag_bit(name)
    end
    return bits
end

const AllFlags = Flags{FLAG_ALL}

flag_bits(::Flags{F}) where {F} = F
# Whether all flags in `bits` are set
@inline has_flags(::Flags{F}, bits::UInt32) where {F} = F & bits == bits
Base.:|(a::Flags, b::Flags) = Flags(flag_bits(a) | flag_bits(b))
Base.:&(a::Flags, b::Flags) = Flags(flag_bits(a) & flag_bits(b))
Base.in(name::Symbol, fl::Flags) = has_flags(fl, flag_bit(name))
Base.broadcastable(fl::Flags) = Ref(fl)
function Base.show(io::IO, fl::Flags)
    print(io, "Base.FastMath.Flags(")
    join(io, (repr(n) for (n, b) in FLAG_NAMES if has_flags(fl, b)), ", ")
    print(io, ")")
end

"""
    FastMath.WithFlags(f_fast, flags::Flags)

The function `f_fast` (one of the `*_fast` functions) with the fast-math flags `flags`
passed as its first argument. `@fastmath flags expr` uses this for operators and
functions that are not called directly, e.g. `@fastmath :nsz reduce(+, x)`.
"""
struct WithFlags{Fn,Fl<:Flags} <: Function
    f::Fn
    flags::Fl
end
(w::WithFlags)(args...; kws...) = w.f(w.flags, args...; kws...)

# The function to use for `f` used as a value in `@fastmath flags expr`
flagged_function(fl::Flags, f, f_fast) = fl === AllFlags() ? f_fast : f

# Functions that are only rewritten by the fine-grained form `@fastmath flags expr`
# FIXME: should plain `@fastmath` rewrite these too? That would change what existing code does.
const fast_op_flags_only = Dict(:muladd => :muladd_fast)

function fast_symbol_flags(symb::Symbol)
    fast_symb = get(fast_op, symb, :nothing)
    fast_symb === :nothing || return fast_symb
    return get(fast_op_flags_only, symb, :nothing)
end

# Rewrite with explicit flags, `fl` is the expression for the `Flags` object
function make_fastmath(expr::Expr, fl)
    if expr.head === :quote
        return expr
    elseif expr.head === :call
        ea = expr.args
        f = ea[1]
        if f === :^ && length(ea) >= 3 && isa(ea[3], Int)
            # mimic Julia's literal_pow lowering of literal integer powers
            return Expr(:call, :(Base.FastMath.pow_fast), fl, make_fastmath(ea[2], fl), Val(ea[3]))
        end
        fast_symb = isa(f, Symbol) ? fast_symbol_flags(f) : :nothing
        if fast_symb !== :nothing
            args = Any[make_fastmath(a, fl) for a in ea[2:end]]
            if !isempty(args) && isa(args[1], Expr) && args[1].head === :parameters
                return Expr(:call, :(Base.FastMath.$fast_symb), args[1], fl, args[2:end]...)
            end
            return Expr(:call, :(Base.FastMath.$fast_symb), fl, args...)
        end
    elseif expr.head === :. && length(expr.args) == 2 && isa(expr.args[1], Symbol) &&
            isa(expr.args[2], Expr) && expr.args[2].head === :tuple
        # broadcast call `f.(args...)`
        fast_symb = fast_symbol_flags(expr.args[1])
        if fast_symb !== :nothing
            args = Any[make_fastmath(a, fl) for a in expr.args[2].args]
            return Expr(:., :(Base.FastMath.$fast_symb), Expr(:tuple, fl, args...))
        end
    end
    op = get(rewrite_op, expr.head, :nothing)
    if op !== :nothing
        var = expr.args[1]
        rhs = expr.args[2]
        if isa(var, Symbol)
            # simple assignment
            return make_fastmath(:($var = $op($var, $rhs)), fl)
        end
        # It is hard to optimize array[i += 1] += 1
        # and array[end] += 1 without bugs. (#47241)
        # We settle for not optimizing the op= call.
    end
    Base.exprarray(expr.head, Base.mapany(a -> make_fastmath(a, fl), expr.args))
end
function make_fastmath(symb::Symbol, fl)
    fast_symb = fast_symbol_flags(symb)
    fast_symb === :nothing && return symb
    # A function used as a value (e.g. `reduce(+, x)`) stays a plain function so that code
    # dispatching on it (e.g. on `typeof(+)` or `typeof(Base.FastMath.add_fast)`) still
    # works. This drops the flags unless all of them are requested.
    if isa(fl, Flags)
        return fl === AllFlags() ? :(Base.FastMath.$fast_symb) : symb
    end
    return :(Base.FastMath.flagged_function($fl, $symb, Base.FastMath.$fast_symb))
end
make_fastmath(expr, fl) = expr

# The `Flags` object for a literal flags argument of `@fastmath`
# (`:name` or `(:name1, :name2, ...)`), or `nothing` if it is not a literal.
function literal_flags(flags)
    if isa(flags, QuoteNode) && isa(flags.value, Symbol)
        return Flags(flags.value)
    elseif isa(flags, Expr) && flags.head === :tuple &&
            all(a -> isa(a, QuoteNode) && isa(a.value, Symbol), flags.args)
        return Flags(Symbol[a.value for a in flags.args]...)
    end
    return nothing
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

Without `flags`, the transformation is purely syntactic: calls to supported functions and
operators such as `+` or `sin` in `expr` are replaced with calls to their counterparts in
`Base.FastMath` (e.g. `Base.FastMath.sin_fast`), regardless of what these names
refer to in the current scope. For arguments without a fast-math implementation,
these fall back to the `Base` functions (e.g. `Base.sin`).

With a `flags` argument, only the given flags are allowed. `flags` is either a literal
flag name (e.g. `:nsz`), a tuple of them (e.g. `(:contract, :nsz)`), or an expression
evaluating to a [`FastMath.Flags`](@ref Base.FastMath.Flags) object. Each operation is
rewritten to the corresponding `*_fast` function with the `Flags` object as its first
argument, e.g. `x + y` becomes `Base.FastMath.add_fast(flags, x, y)`. Since the flags are
encoded in the type of that argument, a function can pass them on to code that is not
inlined, e.g. with `f(fl::FastMath.Flags, x) = @fastmath fl x * x + 1`.
Operations on types that do not support the given flags fall back to the IEEE
operations, unless all flags were requested.

!!! compat "Julia 1.15"
    The `flags` argument requires at least Julia 1.15.

# Examples
```jldoctest
julia> @fastmath 1+2
3

julia> @fastmath(sin(3))
0.1411200080598672

julia> @macroexpand @fastmath sin(x) + y
:(Base.FastMath.add_fast(Base.FastMath.sin_fast(x), y))

julia> @fastmath (:contract, :nsz) muladd(1.0, 2.0, -0.0)
2.0
```
"""
macro fastmath(expr)
    make_fastmath(esc(expr))
end
macro fastmath(flags, expr)
    fl = literal_flags(flags)
    fl === nothing || return make_fastmath(esc(expr), fl)
    # The flags are a value computed at runtime. It should be a constant or
    # computed from type information to get the corresponding code.
    isa(flags, Symbol) && return make_fastmath(esc(expr), flags)
    flvar = gensym("fastmath_flags")
    return Expr(:block, Expr(:(=), esc(flvar), :(Base.FastMath.Flags($(esc(flags))))),
                make_fastmath(esc(expr), flvar))
end

# Methods taking explicit flags as the first argument
#
# * Operations on IEEE floats use exactly the requested flags. With all flags, they call the
#   legacy methods so that code that overrides those (e.g. GPU method overlays) still applies.
# * Implementations that use a different algorithm than the IEEE function (e.g. the naive
#   complex division) are only used when some flags (usually `afn`) are given.
# * For other types, the flags are dropped: the legacy method (which allows all flags)
#   is used only if all flags were requested, and the IEEE function otherwise.

const ieee_op = Dict{Symbol,Symbol}(v => k for (k, v) in fast_op)

# Call the legacy `f_fast` if all flags are allowed, otherwise the IEEE `f`.
@inline drop_flags(fl::Flags, f_fast, f, args...) =
    fl === AllFlags() ? f_fast(args...) : f(args...)

flagged_argname(a::Symbol) = a
flagged_argname(a::Expr) = a.head === :(::) ? a.args[1] :
    a.head === :... ? Expr(:..., flagged_argname(a.args[1])) : error("unsupported argument $a")

function flagged_def(gate::UInt32, def::Expr)
    if def.head === :macrocall # e.g. `@inline`
        return Expr(:macrocall, def.args[1], def.args[2], flagged_def(gate, def.args[3]))
    end
    (def.head === :(=) || def.head === :function) || error("unsupported definition $def")
    sig, body = def.args
    call = sig.head === :where ? sig.args[1] : sig
    fname = call.args[1]::Symbol
    args = call.args[2:end]
    newcall = Expr(:call, fname, :(fl::Flags), args...)
    newsig = sig.head === :where ? Expr(:where, newcall, sig.args[2:end]...) : newcall
    newbody = make_fastmath(body, :fl)
    if gate != 0
        ieee = Expr(:call, ieee_op[fname], Any[flagged_argname(a) for a in args]...)
        newbody = :(has_flags(fl, $gate) ? $newbody : $ieee)
    end
    return Expr(def.head, newsig, Expr(:block, newbody))
end

# Define the methods in `block` written with `@fastmath` code, both the legacy version
# and the version taking the flags as its first argument. The latter calls the IEEE
# function unless all flags in `gate` are given.
macro fastmath_defs(gate, block)
    gate = Core.eval(__module__, gate)::UInt32
    out = Expr(:block)
    for def in block.args
        if isa(def, LineNumberNode)
            push!(out.args, def)
        else
            push!(out.args, make_fastmath(def), flagged_def(gate, def))
        end
    end
    return esc(out)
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

sub_fast(::Flags{F}, x::T) where {F,T<:FloatTypes} = F === FLAG_ALL ? sub_fast(x) : neg_float_fmf(x, F)
add_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? add_fast(x, y) : add_float_fmf(x, y, F)
sub_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? sub_fast(x, y) : sub_float_fmf(x, y, F)
mul_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? mul_fast(x, y) : mul_float_fmf(x, y, F)
div_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? div_fast(x, y) : div_float_fmf(x, y, F)
max_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? max_fast(x, y) : max_float_fmf(x, y, F)
min_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? min_fast(x, y) : min_float_fmf(x, y, F)
minmax_fast(fl::Flags, x::T, y::T) where {T<:FloatTypes} = (min_fast(fl, x, y), max_fast(fl, x, y))
muladd_fast(::Flags{F}, x::T, y::T, z::T) where {F,T<:FloatTypes} = muladd_float_fmf(x, y, z, F)

@fastmath_defs FLAG_NNAN|FLAG_NSZ begin
    cmp_fast(x::T, y::T) where {T<:FloatTypes} = ifelse(x==y, 0, ifelse(x<y, -1, +1))
end
@fastmath_defs UInt32(0) begin
    log_fast(b::T, x::T) where {T<:FloatTypes} = log(x)/log(b)
end

eq_fast(x::T, y::T) where {T<:FloatTypes} = eq_float_fast(x, y)
ne_fast(x::T, y::T) where {T<:FloatTypes} = ne_float_fast(x, y)
lt_fast(x::T, y::T) where {T<:FloatTypes} = lt_float_fast(x, y)
le_fast(x::T, y::T) where {T<:FloatTypes} = le_float_fast(x, y)
gt_fast(x, y) = lt_fast(y, x)
ge_fast(x, y) = le_fast(y, x)

eq_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? eq_fast(x, y) : eq_float_fmf(x, y, F)
ne_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? ne_fast(x, y) : ne_float_fmf(x, y, F)
lt_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? lt_fast(x, y) : lt_float_fmf(x, y, F)
le_fast(::Flags{F}, x::T, y::T) where {F,T<:FloatTypes} =
    F === FLAG_ALL ? le_fast(x, y) : le_float_fmf(x, y, F)
gt_fast(fl::Flags, x, y) = lt_fast(fl, y, x)
ge_fast(fl::Flags, x, y) = le_fast(fl, y, x)

isinf_fast(x) = false
isfinite_fast(x) = true
isnan_fast(x) = false
issubnormal_fast(x) = false

isinf_fast(fl::Flags, x) = has_flags(fl, FLAG_NINF) ? false : isinf(x)
isfinite_fast(fl::Flags, x) = has_flags(fl, FLAG_NINF | FLAG_NNAN) ? true : isfinite(x)
isnan_fast(fl::Flags, x) = has_flags(fl, FLAG_NNAN) ? false : isnan(x)
issubnormal_fast(fl::Flags, x) = drop_flags(fl, issubnormal_fast, issubnormal, x)

# complex numbers

ComplexTypes = Union{ComplexF32, ComplexF64}

@fastmath_defs UInt32(0) begin
    abs_fast(x::ComplexTypes) = hypot(real(x), imag(x))
    abs2_fast(x::ComplexTypes) = real(x)*real(x) + imag(x)*imag(x)
    conj_fast(x::T) where {T<:ComplexTypes} = T(real(x), -imag(x))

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

    div_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        Complex{T}(real(x)/b, imag(x)/b)

    eq_fast(x::T, y::T) where {T<:ComplexTypes} =
        (real(x)==real(y)) & (imag(x)==imag(y))
    eq_fast(x::Complex{T}, b::T) where {T<:FloatTypes} =
        (real(x)==b) & (imag(x)==T(0))
    eq_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        (a==real(y)) & (T(0)==imag(y))

    ne_fast(x::T, y::T) where {T<:ComplexTypes} = !(x==y)
end

# Same formula as the IEEE version except for the sign of zero
@fastmath_defs FLAG_NSZ begin
    sign_fast(x::ComplexTypes) = x == 0 ? float(zero(x)) : x/abs(x)
end

# Naive formulas that may overflow or underflow
@fastmath_defs FLAG_AFN begin
    inv_fast(x::ComplexTypes) = conj(x) / abs2(x)
    @inline div_fast(x::T, y::T) where {T<:ComplexTypes} =
        T(real(x)*real(y) + imag(x)*imag(y),
          imag(x)*real(y) - real(x)*imag(y)) / abs2(y)
    div_fast(a::T, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(a*real(y), -a*imag(y)) / abs2(y)
end

# muladd, which is only rewritten by `@fastmath flags expr`
@fastmath_defs UInt32(0) begin
    muladd_fast(z::T, w::T, x::T) where {T<:ComplexTypes} =
        T(muladd(real(z), real(w), -muladd(imag(z), imag(w), -real(x))),
          muladd(real(z), imag(w), muladd(imag(z), real(w), imag(x))))
    muladd_fast(z::Complex{T}, x::T, y::T) where {T<:FloatTypes} =
        Complex{T}(muladd(real(z), x, y), imag(z)*x)
    muladd_fast(z::Complex{T}, x::T, w::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(muladd(real(z), x, real(w)), muladd(imag(z), x, imag(w)))
    muladd_fast(x::T, z::Complex{T}, y::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(muladd(x, real(z), real(y)), muladd(x, imag(z), imag(y)))
    muladd_fast(x::T, y::T, z::Complex{T}) where {T<:FloatTypes} =
        Complex{T}(muladd(x, y, real(z)), imag(z))
end
muladd_fast(x, y, z) = muladd(x, y, z)
muladd_fast(fl::Flags, x, y, z) = drop_flags(fl, muladd_fast, muladd, x, y, z)
muladd_fast(fl::Flags, x::Number, y::Number, z::Number) = muladd_fast(fl, promote(x, y, z)...)
muladd_fast(fl::Flags, x::T, y::T, z::T) where {T<:Number} =
    drop_flags(fl, muladd_fast, muladd, x, y, z)

# fall-back implementations and type promotion

for op in (:abs, :abs2, :conj, :inv, :sign)
    op_fast = fast_op[op]
    @eval begin
        # fall-back implementation for non-numeric types
        $op_fast(xs...) = $op(xs...)
        $op_fast(fl::Flags, xs...) = drop_flags(fl, $op_fast, $op, xs...)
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

        # same with explicit flags
        $op_fast(fl::Flags, xs...) = drop_flags(fl, $op_fast, $op, xs...)
        $op_fast(fl::Flags, x::Number, y::Number, zs::Number...) =
            $op_fast(fl, promote(x,y,zs...)...)
        $op_fast(fl::Flags, x::T, ys::T...) where {T<:Number} =
            drop_flags(fl, $op_fast, $op, x, ys...)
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

        # same with explicit flags
        $op_fast(fl::Flags, x) = drop_flags(fl, $op_fast, $op, x)
        $op_fast(fl::Flags, x, y) = drop_flags(fl, $op_fast, $op, x, y)
        $op_fast(fl::Flags, x::Number, y::Number) = $op_fast(fl, promote(x,y)...)
        $op_fast(fl::Flags, x::T, y::T) where {T<:Number} = drop_flags(fl, $op_fast, $op, x, y)
        $op_fast(fl::Flags, a, b, c, xs...) =
            (@inline; afoldl(WithFlags($op_fast, fl), $op_fast(fl, $op_fast(fl, a, b), c), xs...))
        $op_fast(fl::Flags, a::Number, b::Number, c::Number, xs::Number...) =
            $op_fast(fl, promote(a,b,c,xs...)...)
        $op_fast(fl::Flags, a::T, b::T, c::T, xs::T...) where {T<:Number} =
            (@inline; afoldl(WithFlags($op_fast, fl), $op_fast(fl, $op_fast(fl, a, b), c), xs...))
    end
end

# Math functions
exp2_fast(x::Union{Float32,Float64})  = Base.Math.exp2_fast(x)
exp_fast(x::Union{Float32,Float64})   = Base.Math.exp_fast(x)
exp10_fast(x::Union{Float32,Float64}) = Base.Math.exp10_fast(x)
# These are approximations
exp2_fast(fl::Flags, x::Union{Float32,Float64})  = has_flags(fl, FLAG_AFN) ? exp2_fast(x) : exp2(x)
exp_fast(fl::Flags, x::Union{Float32,Float64})   = has_flags(fl, FLAG_AFN) ? exp_fast(x) : exp(x)
exp10_fast(fl::Flags, x::Union{Float32,Float64}) = has_flags(fl, FLAG_AFN) ? exp10_fast(x) : exp10(x)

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

# llvm.powi is less accurate than `^`
@inline pow_fast(fl::Flags, x::T, y::Integer) where {T<:Base.IEEEFloat} =
    has_flags(fl, FLAG_AFN) ? pow_fast(x, y) : x^y
# Small literal powers are the same multiplications as in `Base.literal_pow`
pow_fast(fl::Flags, x::FloatTypes, ::Val{0}) = one(x)
pow_fast(fl::Flags, x::FloatTypes, ::Val{1}) = x
pow_fast(fl::Flags, x::FloatTypes, ::Val{2}) = mul_fast(fl, x, x)
pow_fast(fl::Flags, x::FloatTypes, ::Val{3}) = mul_fast(fl, mul_fast(fl, x, x), x)
pow_fast(fl::Flags, x::FloatTypes, ::Val{p}) where {p} =
    has_flags(fl, FLAG_AFN) ? pow_fast(x, p) : Base.literal_pow(^, x, Val(p))
_literal_pow(x, v) = Base.literal_pow(^, x, v)
@inline pow_fast(fl::Flags, x, v::Val) = drop_flags(fl, pow_fast, _literal_pow, x, v)

sqrt_fast(x::FloatTypes) = sqrt_llvm_fast(x)
@inline function sqrt_fast(::Flags{F}, x::FloatTypes) where {F}
    # Like `sqrt`, throw for negative arguments with any flags
    x < zero(x) && Base.Math.throw_complex_domainerror(:sqrt, x)
    F === FLAG_ALL && return sqrt_fast(x)
    return sqrt_llvm_fmf(x, F)
end
sincos_fast(v::FloatTypes) = sincos(v)
sincos_fast(fl::Flags, v::FloatTypes) = sincos(v)
sincos_fast(fl::Flags, v::AbstractFloat) = (sin_fast(fl, v), cos_fast(fl, v))
sincos_fast(fl::Flags, v::Real) = sincos_fast(fl, float(v)::AbstractFloat)
sincos_fast(fl::Flags, v) = (sin_fast(fl, v), cos_fast(fl, v))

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
# This skips the checks for non-finite arguments
rem_fast(fl::Flags, x::T, y::T) where {T<:FloatTypes} =
    has_flags(fl, FLAG_NNAN | FLAG_NINF) ? rem_fast(x, y) : rem(x, y)

@fastmath_defs UInt32(0) begin
    function cis_fast(x::T) where {T<:FloatTypes}
        s, c = sincos(x)
        Complex{T}(c, s)
    end
    angle_fast(x::ComplexTypes) = atan(imag(x), real(x))
    cis_fast(x::ComplexTypes) = exp(-imag(x)) * cis(real(x))
end

@fastmath_defs FLAG_AFN begin
    hypot_fast(x::T, y::T, xs::T...) where {T<:FloatTypes} =
        sqrt(+(map(v -> v*v, (x, y, xs...))...))

    # complex numbers

    # See <https://en.cppreference.com/w/cpp/numeric/complex>
    pow_fast(x::T, y::T) where {T<:ComplexTypes} = exp(y*log(x))
    pow_fast(x::T, y::Complex{T}) where {T<:FloatTypes} = exp(y*log(x))
    pow_fast(x::Complex{T}, y::T) where {T<:FloatTypes} = exp(y*log(x))
    acos_fast(x::T) where {T<:ComplexTypes} =
        convert(T,π)/2 + im*log(im*x + sqrt(1-x*x))
    acosh_fast(x::ComplexTypes) = log(x + sqrt(x+1) * sqrt(x-1))
    asin_fast(x::ComplexTypes) = -im*asinh(im*x)
    asinh_fast(x::ComplexTypes) = log(x + sqrt(1+x*x))
    atan_fast(x::ComplexTypes) = -im*atanh(im*x)
    atanh_fast(x::T) where {T<:ComplexTypes} = convert(T,1)/2*(log(1+x) - log(1-x))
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
        $f_fast(fl::Flags, x) = drop_flags(fl, $f_fast, $f, x)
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

        # same with explicit flags
        $f_fast(fl::Flags, x, y) = drop_flags(fl, $f_fast, $f, x, y)
        $f_fast(fl::Flags, x::Number, y::Number) = $f_fast(fl, promote(x, y)...)
        $f_fast(fl::Flags, x::T, y::T) where {T<:Number} = drop_flags(fl, $f_fast, $f, x, y)
    end
    # Issue 53886 - avoid promotion of Int128 etc to be consistent with non-fastmath
    if f === :^
        @eval $f_fast(x::Number, y::Integer) = $f(x, y)
        @eval $f_fast(fl::Flags, x::Number, y::Integer) = drop_flags(fl, $f_fast, $f, x, y)
    end
end

# `hypot` accepts any number of arguments
hypot_fast(x) = hypot(x)
hypot_fast(x, y, xs...) = hypot(x, y, xs...)
hypot_fast(x::Number, y::Number, xs::Number...) = hypot_fast(promote(x, y, xs...)...)
hypot_fast(x::T, y::T, xs::T...) where {T<:Number} = hypot(x, y, xs...)
# same with explicit flags
hypot_fast(fl::Flags, x) = drop_flags(fl, hypot_fast, hypot, x)
hypot_fast(fl::Flags, x, y, xs...) = drop_flags(fl, hypot_fast, hypot, x, y, xs...)
hypot_fast(fl::Flags, x::Number, y::Number, xs::Number...) = hypot_fast(fl, promote(x, y, xs...)...)
hypot_fast(fl::Flags, x::T, y::T, xs::T...) where {T<:Number} =
    drop_flags(fl, hypot_fast, hypot, x, y, xs...)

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

maximum_fast(fl::Flags, a; kw...) = Base.reduce(WithFlags(max_fast, fl), a; kw...)
minimum_fast(fl::Flags, a; kw...) = Base.reduce(WithFlags(min_fast, fl), a; kw...)
maximum_fast(fl::Flags, f, a; kw...) = Base.mapreduce(f, WithFlags(max_fast, fl), a; kw...)
minimum_fast(fl::Flags, f, a; kw...) = Base.mapreduce(f, WithFlags(min_fast, fl), a; kw...)
Base.reducedim_init(f, ::WithFlags{typeof(max_fast)}, A::AbstractArray, region) =
    Base.reducedim_init(f, max, A::AbstractArray, region)
Base.reducedim_init(f, ::WithFlags{typeof(min_fast)}, A::AbstractArray, region) =
    Base.reducedim_init(f, min, A::AbstractArray, region)
maximum!_fast(fl::Flags, args...; kw...) =
    fl === AllFlags() ? maximum!_fast(args...; kw...) : maximum!(args...; kw...)
minimum!_fast(fl::Flags, args...; kw...) =
    fl === AllFlags() ? minimum!_fast(args...; kw...) : minimum!(args...; kw...)

end
